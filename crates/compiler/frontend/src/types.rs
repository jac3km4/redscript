use std::borrow::Cow;
use std::fmt::Display;
use std::hash::Hash;
use std::{fmt, ops};

use redscript_community_ast as ast;

use crate::utils::ScopedMap;
use crate::utils::fmt::{DisplayFn, sep_by};
use crate::{Shared, Symbols, TypeSchema};

mod identity;

pub use identity::{TypeId, TypeIndex, TypeInterner, predef};

pub(super) const MAX_FN_ARITY: usize = 8;
pub(super) const MAX_STATIC_ARRAY_SIZE: usize = u32::MAX as usize;

/// A fully monomorphized type application.
///
/// This is a nominal wrapper rather than a type alias because its arguments
/// refer back to the wrapper itself. It remains covariant in `'ctx`.
#[derive(Clone, PartialEq, Eq)]
pub struct MonoType<'ctx>(TypeApp<'ctx, MonoType<'ctx>>);

/// An immutable source type: either bottom (`Nothing`), a data application, or
/// an inference variable imported from a generic context.
///
/// Nested children are stored directly instead of behind a type-level
/// projection. Every field is covariant in `'ctx`, which makes [`crate::Symbols`]
/// covariant and lets a base symbol table shorten to a snapshot lifetime.
#[derive(Debug, Clone)]
pub enum Type<'ctx> {
    Nothing,
    Data(TypeApp<'ctx>),
    Ctx(Shared<TypeParamVar<'ctx>>),
}

impl<'ctx> Type<'ctx> {
    #[inline]
    pub fn nullary(id: TypeId<'ctx>) -> Self {
        Self::Data(TypeApp::nullary(id))
    }

    #[inline]
    pub fn app(id: TypeId<'ctx>, args: impl Into<Shared<[Type<'ctx>]>>) -> Self {
        Self::Data(TypeApp::new(id, args))
    }

    pub fn upper_bound(&self) -> Option<&TypeApp<'ctx>> {
        match self {
            Self::Ctx(v) => v.upper().and_then(Self::upper_bound),
            Self::Data(t) => Some(t),
            Self::Nothing => None,
        }
    }

    #[inline]
    pub fn unwrap_ref(&self) -> Option<&Type<'ctx>> {
        Some(self.strip_ref()?.1)
    }

    #[inline]
    pub fn strip_ref(&self) -> Option<(RefType, &Type<'ctx>)> {
        self.upper_bound().and_then(TypeApp::strip_ref)
    }

    #[inline]
    pub fn ref_type(&self) -> Option<RefType> {
        self.upper_bound().and_then(TypeApp::ref_type)
    }

    pub fn is_primitive(&self, symbols: &Symbols<'ctx>) -> bool {
        match self {
            Self::Data(typ) => matches!(
                symbols[typ.id()].schema(),
                TypeSchema::Primitive | TypeSchema::Enum(_)
            ),
            _ => false,
        }
    }

    #[inline]
    pub fn display_compact(&self) -> impl fmt::Display + use<'_, 'ctx> {
        self.display(true)
    }

    fn display(&self, compact: bool) -> impl fmt::Display + use<'_, 'ctx> {
        DisplayFn::new(move |f: &mut fmt::Formatter<'_>| match self {
            Self::Nothing => write!(f, "Nothing"),
            Self::Data(t) => t.display(compact).fmt(f),
            Self::Ctx(v) => write!(f, "{}", v.name),
        })
    }
}

impl<'ctx> Type<'ctx> {
    #[inline]
    pub fn unwrap_ref_or_self(&self) -> &Self {
        self.unwrap_ref().map_or(self, |t| t)
    }

    pub fn mono(
        &self,
        env: &ScopedMap<'_, &'ctx str, MonoType<'ctx>>,
    ) -> Result<MonoType<'ctx>, UnresolvedVar<'ctx>> {
        match self {
            Self::Ctx(var) => env
                .get(var.name())
                .ok_or_else(|| UnresolvedVar(var.name()))
                .cloned(),
            Self::Data(typ) => typ.mono(env),
            Self::Nothing => Ok(MonoType::nullary(predef::NOTHING)),
        }
    }

    #[inline]
    pub fn assume_mono(&self, env: &ScopedMap<'_, &'ctx str, MonoType<'ctx>>) -> MonoType<'ctx> {
        self.mono(env)
            .expect("all vars should be resolved at this point")
    }
}

impl<'ctx> From<(TypeId<'ctx>, Shared<[Type<'ctx>]>)> for Type<'ctx> {
    #[inline]
    fn from((id, args): (TypeId<'ctx>, Shared<[Type<'ctx>]>)) -> Self {
        Self::app(id, args)
    }
}

impl PartialEq for Type<'_> {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Nothing, Self::Nothing) => true,
            (Self::Data(a), Self::Data(b)) => a == b,
            (Self::Ctx(a), Self::Ctx(b)) => a.name == b.name,
            _ => false,
        }
    }
}

impl Eq for Type<'_> {}

impl<'ctx> From<(TypeId<'ctx>, Shared<[MonoType<'ctx>]>)> for MonoType<'ctx> {
    #[inline]
    fn from((id, args): (TypeId<'ctx>, Shared<[MonoType<'ctx>]>)) -> Self {
        Self::new(id, args)
    }
}

impl fmt::Display for Type<'_> {
    #[inline]
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.display(false).fmt(f)
    }
}

#[derive(Clone, PartialEq, Eq)]
pub struct TypeApp<'ctx, T = Type<'ctx>> {
    id: TypeId<'ctx>,
    args: Args<T>,
}

/// Type arguments with an allocation-free empty representation.
///
/// Most applications (`Int32`, `String`, non-generic classes) are nullary. Under
/// the `sync` feature every `Shared<[T]>` clone is an atomic refcount update, so
/// keeping the empty case as a tag avoids an allocation and two atomic
/// operations per clone for the common case.
#[derive(Clone, PartialEq, Eq)]
enum Args<T> {
    Empty,
    Filled(Shared<[T]>),
}

impl<T> Args<T> {
    #[inline]
    fn as_slice(&self) -> &[T] {
        match self {
            Self::Empty => &[],
            Self::Filled(args) => args,
        }
    }
}

impl<T> From<Shared<[T]>> for Args<T> {
    #[inline]
    fn from(args: Shared<[T]>) -> Self {
        if args.is_empty() {
            Self::Empty
        } else {
            Self::Filled(args)
        }
    }
}

impl<T: fmt::Debug> fmt::Debug for TypeApp<'_, T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("TypeApp")
            .field("id", &self.id)
            .field("args", &self.args.as_slice())
            .finish()
    }
}

impl<'ctx, T> TypeApp<'ctx, T> {
    #[inline]
    pub fn new(id: TypeId<'ctx>, args: impl Into<Shared<[T]>>) -> Self {
        Self {
            id,
            args: Args::from(args.into()),
        }
    }

    #[inline]
    pub fn nullary(id: TypeId<'ctx>) -> Self {
        Self {
            id,
            args: Args::Empty,
        }
    }

    #[inline]
    pub fn id(&self) -> TypeId<'ctx> {
        self.id
    }

    #[inline]
    pub fn args(&self) -> &[T] {
        self.args.as_slice()
    }

    #[inline]
    pub fn strip_ref(&self) -> Option<(RefType, &T)> {
        match (self.ref_type(), self.args.as_slice()) {
            (Some(rt), [arg]) => Some((rt, arg)),
            _ => None,
        }
    }

    pub fn ref_type(&self) -> Option<RefType> {
        match self.id {
            id if id == predef::REF => Some(RefType::Strong),
            id if id == predef::WREF => Some(RefType::Weak),
            id if id == predef::SCRIPT_REF => Some(RefType::Script),
            _ => None,
        }
    }
}

impl<'ctx, T: Clone> TypeApp<'ctx, T> {
    pub fn type_env<'scope>(&self, symbols: &Symbols<'ctx>) -> ScopedMap<'scope, &'ctx str, T> {
        symbols[self.id()]
            .vars()
            .zip(self.args().iter().cloned())
            .collect()
    }
}

/// Type arguments that can expose a reified static-array length for display.
pub(crate) trait TypeArgDisplay: fmt::Display {
    fn static_array_len(&self) -> Option<u32>;
}

impl TypeArgDisplay for Type<'_> {
    fn static_array_len(&self) -> Option<u32> {
        self.upper_bound()
            .filter(|app| app.id().is_size())
            .and_then(|app| app.id().size_value())
    }
}

impl TypeArgDisplay for MonoType<'_> {
    fn static_array_len(&self) -> Option<u32> {
        self.id().size_value()
    }
}

impl<'ctx, T: fmt::Display> TypeApp<'ctx, T> {
    pub(super) fn display(&self, compact: bool) -> impl fmt::Display + use<'_, 'ctx, T>
    where
        T: TypeArgDisplay,
    {
        let sep = if compact { "," } else { ", " };
        DisplayFn::new(move |f: &mut fmt::Formatter<'_>| {
            if self.id == predef::STATIC_ARRAY
                && let [size, element] = self.args.as_slice()
            {
                return match size.static_array_len() {
                    Some(size) => write!(f, "[{element}; {size}]"),
                    None => write!(f, "[{element}; _]"),
                };
            }
            write!(f, "{}", self.id)?;
            let args = self.args.as_slice();
            if !args.is_empty() {
                write!(f, "<{}>", sep_by(args, sep))?;
            }
            Ok(())
        })
    }
}

impl<'ctx> TypeApp<'ctx> {
    #[inline]
    pub fn into_type(self) -> Type<'ctx> {
        Type::Data(self)
    }

    pub fn mono(
        &self,
        env: &ScopedMap<'_, &'ctx str, MonoType<'ctx>>,
    ) -> Result<MonoType<'ctx>, UnresolvedVar<'ctx>> {
        let args = self
            .args()
            .iter()
            .map(|t| t.mono(env))
            .collect::<Result<Shared<_>, _>>()?;
        Ok(MonoType::new(self.id(), args))
    }

    pub fn assume_mono(&self, env: &ScopedMap<'_, &'ctx str, MonoType<'ctx>>) -> MonoType<'ctx> {
        self.mono(env)
            .expect("all vars should be resolved at this point")
    }
}

impl<'ctx> MonoType<'ctx> {
    #[inline]
    pub fn new(id: TypeId<'ctx>, args: impl Into<Shared<[MonoType<'ctx>]>>) -> Self {
        Self(TypeApp::new(id, args))
    }

    #[inline]
    pub fn nullary(id: TypeId<'ctx>) -> Self {
        Self::new(id, [])
    }

    pub fn instantiate_as(
        &self,
        target: TypeId<'ctx>,
        symbols: &Symbols<'ctx>,
    ) -> Option<Cow<'_, Self>> {
        let mut cur = Cow::Borrowed(self);
        while cur.id() != target {
            cur = Cow::Owned(cur.instantiate_base(symbols)?);
        }
        Some(cur)
    }

    pub fn instantiate_base(&self, symbols: &Symbols<'ctx>) -> Option<Self> {
        let class = &symbols[self.id()];
        assert_eq!(
            class.vars().len(),
            self.args().len(),
            "type args should match the underlying type"
        );
        let base = class.schema().base_type()?;
        let env = class.vars().zip(self.args().iter().cloned()).collect();
        Some(base.mono(&env).expect("env should be complete"))
    }
}

impl<'ctx> ops::Deref for MonoType<'ctx> {
    type Target = TypeApp<'ctx, MonoType<'ctx>>;

    #[inline]
    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl fmt::Debug for MonoType<'_> {
    #[inline]
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.0.fmt(f)
    }
}

impl fmt::Display for TypeApp<'_> {
    #[inline]
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.display(false).fmt(f)
    }
}

impl fmt::Display for MonoType<'_> {
    #[inline]
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.0.display(true).fmt(f)
    }
}

impl Hash for MonoType<'_> {
    #[inline]
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.0.id.hash(state);
        self.0.args().hash(state);
    }
}

#[derive(Debug)]
pub struct TypeParamVar<'ctx, B = Type<'ctx>> {
    name: &'ctx str,
    variance: Variance,
    lower: Option<B>,
    upper: Option<B>,
}

impl<'ctx, B> TypeParamVar<'ctx, B> {
    pub fn new(name: &'ctx str, variance: Variance, lower: Option<B>, upper: Option<B>) -> Self {
        Self {
            name,
            variance,
            lower,
            upper,
        }
    }

    #[inline]
    pub fn name(&self) -> &'ctx str {
        self.name
    }

    #[inline]
    pub fn variance(&self) -> Variance {
        self.variance
    }

    #[inline]
    pub fn lower(&self) -> Option<&B> {
        self.lower.as_ref()
    }

    #[inline]
    pub fn upper(&self) -> Option<&B> {
        self.upper.as_ref()
    }
}

impl<B> Hash for TypeParamVar<'_, B> {
    #[inline]
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.name.hash(state);
    }
}

impl<B> fmt::Display for TypeParamVar<'_, B> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.name)
    }
}

#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
pub enum Variance {
    #[default]
    Covariant,
    Contravariant,
    Invariant,
}

impl Variance {
    #[inline]
    pub fn combined(self, other: Self) -> Self {
        match (self, other) {
            (Variance::Covariant, Variance::Covariant) => Variance::Covariant,
            (Variance::Contravariant, Variance::Contravariant) => Variance::Contravariant,
            _ => Variance::Invariant,
        }
    }
}

impl ops::Not for Variance {
    type Output = Self;

    #[inline]
    fn not(self) -> Self::Output {
        match self {
            Self::Covariant => Self::Contravariant,
            Self::Contravariant => Self::Covariant,
            Self::Invariant => Self::Invariant,
        }
    }
}

impl ops::Mul<Variance> for Variance {
    type Output = Self;

    fn mul(self, rhs: Variance) -> Self::Output {
        match (self, rhs) {
            (Variance::Invariant, _) | (_, Variance::Invariant) => Variance::Invariant,
            (Variance::Covariant, Variance::Covariant)
            | (Variance::Contravariant, Variance::Contravariant) => Variance::Covariant,
            _ => Variance::Contravariant,
        }
    }
}

impl From<ast::Variance> for Variance {
    fn from(v: ast::Variance) -> Self {
        match v {
            ast::Variance::Covariant => Variance::Covariant,
            ast::Variance::Contravariant => Variance::Contravariant,
            ast::Variance::Invariant => Variance::Invariant,
        }
    }
}

impl fmt::Display for Variance {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Variance::Covariant => f.write_str("covariant"),
            Variance::Contravariant => f.write_str("contravariant"),
            Variance::Invariant => f.write_str("invariant"),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RefType {
    Strong,
    Weak,
    Script,
}

#[derive(Debug)]
pub struct UnresolvedVar<'ctx>(&'ctx str);

impl AsRef<str> for UnresolvedVar<'_> {
    fn as_ref(&self) -> &str {
        self.0
    }
}
