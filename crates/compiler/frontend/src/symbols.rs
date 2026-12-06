use std::borrow::{Borrow, Cow};
use std::hash::Hash;
use std::ops::Not;
use std::{fmt, iter, ops};

use bitfield_struct::bitfield;
use hashbrown::{HashMap, HashSet};
use identity_hash::BuildIdentityHasher;
use redscript_community_ast::Span;
use slab::Slab;
use smallvec::SmallVec;

use crate::types::{Type, TypeApp, TypeId, TypeParamVar};
use crate::utils::fmt::sep_by;
use crate::{IndexMap, MonoType, RefType, Shared, Variance, predef};

mod functions;

pub use functions::{FreeFunction, FunctionKind, FunctionType, Method, Param};

#[derive(Debug, Clone)]
pub struct Symbols<'ctx> {
    types: HashMap<TypeId<'ctx>, TypeDef<'ctx>, BuildIdentityHasher<usize>>,
    free_funcs: FreeFunctionMap<'ctx>,
}

impl<'ctx> Symbols<'ctx> {
    pub fn with_default_types() -> Self {
        macro_rules! primitives {
            ($(type <$($arg:ident: $var:ident),*> $id:ident;)*) => {
                [$((
                    paste::paste!(predef::[<$id:snake:upper>]),
                    TypeDef::new(
                        [$(TypeParamVar::new(stringify!($arg), Variance::$var, None, None).into()),*],
                        TypeSchema::Primitive,
                        [include_str!(concat!("../../../../docs/types/", stringify!($id), ".md"))],
                    )
                )),*]
                .into_iter()
                .collect::<HashMap<_, _, _>>()
            };
        }

        let mut types = primitives! {
            type<> String;
            type<> Cname;
            type<> ResRef;
            type<> TweakDbId;
            type<> NodeRef;
            type<> Cruid;
            type<> LocalizationString;
            type<> RedResourceReferenceScriptToken;
            type<> Float;
            type<> Double;
            type<> Int8;
            type<> Int16;
            type<> Int32;
            type<> Int64;
            type<> Uint8;
            type<> Uint16;
            type<> Uint32;
            type<> Uint64;
            type<> Bool;
            type<> Variant;
            type<> Void;
            type<> Nothing;

            type<T: Covariant> Ref;
            type<T: Covariant> Wref;
            type<T: Invariant> ScriptRef;
            type<T: Invariant> Array;
        };

        types.insert(
            predef::STATIC_ARRAY,
            TypeDef::new(
                [
                    TypeParamVar::new("Size", Variance::Invariant, None, None).into(),
                    TypeParamVar::new("T", Variance::Invariant, None, None).into(),
                ],
                TypeSchema::Primitive,
                ["A fixed-size array `[T; N]`."],
            ),
        );
        types.insert(
            predef::SIZE,
            TypeDef::new(
                [],
                TypeSchema::Primitive,
                ["Internal reified static-array length."],
            ),
        );

        // Synthetic top of the class hierarchy. It has no engine representation
        // and is abstract, so user code cannot instantiate it; coalescing rewrites
        // it to `ISerializable` (or `IScriptable` when the engine root is absent).
        // Inserting it as the root's base keeps every class a subtype of it
        // without special-casing the type relations.
        let mut any_ref = Aggregate::default();
        any_ref.set_flags(
            AggregateFlags::new()
                .with_is_synthetic(true)
                .with_is_abstract(true),
        );
        types.insert(
            predef::ANY_REF,
            TypeDef::new(
                [],
                TypeSchema::Aggregate(any_ref.into()),
                ["Internal: the common top of all heap-referenced classes."],
            ),
        );

        let mut scriptable = Aggregate::default();
        scriptable.set_base(Some(TypeApp::nullary(predef::ANY_REF)));
        types.insert(
            predef::ISCRIPTABLE,
            TypeDef::new(
                [],
                TypeSchema::Aggregate(scriptable.into()),
                ["The base type of all script classes."],
            ),
        );

        Self {
            types,
            free_funcs: FreeFunctionMap::default(),
        }
    }

    #[inline]
    pub fn get_type(&self, id: TypeId<'ctx>) -> Option<&TypeDef<'ctx>> {
        self.types
            .get(if id.is_size() { &predef::SIZE } else { &id })
    }

    /// The aggregate schema for `id`, if it is a class or struct.
    #[inline]
    pub fn aggregate(&self, id: TypeId<'ctx>) -> Option<&Aggregate<'ctx>> {
        self.get_type(id)?.schema().as_aggregate()
    }

    /// The aggregate flags for `id`, if it is a class or struct.
    #[inline]
    pub fn aggregate_flags(&self, id: TypeId<'ctx>) -> Option<AggregateFlags> {
        self.aggregate(id).map(Aggregate::flags)
    }

    /// Whether `id` is an ordinary class with an implicit strong handle.
    #[inline]
    pub fn is_class_handle(&self, id: TypeId<'ctx>) -> bool {
        self.aggregate_flags(id)
            .is_some_and(AggregateFlags::is_class_handle)
    }

    pub fn add_type(&mut self, id: TypeId<'ctx>, def: TypeDef<'ctx>) {
        debug_assert!(!id.is_size(), "size arguments are not type definitions");
        self.types.insert(id, def);
    }

    pub fn add_type_if_none(&mut self, id: TypeId<'ctx>, def: TypeDef<'ctx>) {
        debug_assert!(!id.is_size(), "size arguments are not type definitions");
        self.types.entry(id).or_insert(def);
    }

    /// Link the engine roots into the synthetic [`predef::ANY_REF`] top without
    /// replacing an existing path to a root or creating a cycle.
    pub fn ensure_serializable_base(&mut self) {
        let has_serializable = self
            .get_type(predef::ISERIALIZABLE)
            .and_then(|def| def.schema().as_aggregate())
            .is_some();

        if has_serializable {
            // The engine root sits directly below the synthetic top so that every
            // class reachable from it is a subtype of `AnyRef`.
            let root_needs_base = self[predef::ISERIALIZABLE]
                .schema()
                .as_aggregate()
                .is_some_and(|aggregate| aggregate.base().is_none());
            if root_needs_base
                && let Some(aggregate) = self[predef::ISERIALIZABLE].schema_mut().as_aggregate_mut()
            {
                aggregate.set_base(Some(TypeApp::nullary(predef::ANY_REF)));
            }
        }

        // Check the base chain before mutating `IScriptable`: once it reaches
        // `ISerializable`, re-setting the base would needlessly copy-on-write
        // the aggregate on every snapshot that reuses a base `Symbols`.
        let mut visited = HashSet::<TypeId<'ctx>, BuildIdentityHasher<usize>>::default();
        for (id, _) in self.base_iter_with_self(predef::ISCRIPTABLE) {
            if !visited.insert(id) || (!has_serializable && id == predef::ANY_REF) {
                return;
            }
            if has_serializable && id == predef::ISERIALIZABLE {
                return;
            }
        }
        let root = if has_serializable {
            predef::ISERIALIZABLE
        } else {
            predef::ANY_REF
        };
        if let Some(aggregate) = self[predef::ISCRIPTABLE].schema_mut().as_aggregate_mut() {
            aggregate.set_base(Some(TypeApp::nullary(root)));
        }
    }

    /// The concrete class that [`predef::ANY_REF`] materializes to. Bundles that
    /// expose the engine root use `ISerializable`; classic test symbols use
    /// `IScriptable`.
    #[inline]
    pub fn root_class(&self) -> TypeId<'ctx> {
        if self
            .get_type(predef::ISERIALIZABLE)
            .and_then(|def| def.schema().as_aggregate())
            .is_some()
        {
            predef::ISERIALIZABLE
        } else {
            predef::ISCRIPTABLE
        }
    }

    /// Whether `id` is a compiler-provided synthetic type with no engine
    /// representation (currently only [`predef::ANY_REF`]).
    #[inline]
    pub fn is_synthetic_type(&self, id: TypeId<'ctx>) -> bool {
        self.get_type(id)
            .and_then(|def| def.schema().as_aggregate())
            .is_some_and(|aggregate| aggregate.flags().is_synthetic())
    }

    /// Connect duplicated engine-root declarations after source annotations have
    /// added methods to the imported roots. Both declarations retain finality.
    pub(crate) fn link_serializable_methods(&mut self) {
        let Some(scriptable) = self[predef::ISCRIPTABLE].schema().as_aggregate() else {
            return;
        };
        let Some(serializable) = self
            .get_type(predef::ISERIALIZABLE)
            .and_then(|def| def.schema().as_aggregate())
        else {
            return;
        };
        if scriptable.is_user_defined()
            || serializable.is_user_defined()
            || !self
                .base_iter_with_self(predef::ISCRIPTABLE)
                .any(|(id, _)| id == predef::ISERIALIZABLE)
        {
            return;
        }

        let eligible = |method: &Method<'ctx>| {
            let flags = method.flags();
            method.type_().is_valid()
                && method.type_().type_params().is_empty()
                && flags.is_native()
                && !flags.is_static()
                && !flags.is_static_forwarder()
        };
        let mut links = vec![];
        for entry in scriptable.methods().iter() {
            let method = entry.func();
            if !eligible(method) || method.overridden().is_some() {
                continue;
            }
            let signature = method.type_();
            let mut candidates = serializable
                .methods()
                .by_name(**entry.name())
                .filter(|base| {
                    let base_method = base.func();
                    let base_signature = base_method.type_();
                    eligible(base_method)
                        && base_signature.param_types().eq(signature.param_types())
                        && self.compatible_override_return_with_const(
                            signature.return_type(),
                            signature.is_const_return(),
                            base_signature.return_type(),
                            base_signature.is_const_return(),
                        )
                });
            if let (Some(base), None) = (candidates.next(), candidates.next()) {
                links.push((
                    MethodId::new(predef::ISCRIPTABLE, *entry.key()),
                    MethodId::new(predef::ISERIALIZABLE, *base.key()),
                ));
            }
        }
        for (method, base) in links {
            self.get_method_mut(method)
                .expect("root method should exist")
                .1
                .set_overridden(base);
        }
    }

    #[inline]
    pub fn get_free_function(
        &self,
        index: FreeFunctionIndex,
    ) -> Option<(&QualifiedName<'ctx>, &FreeFunction<'ctx>)> {
        self.free_funcs.by_index(index.0)
    }

    pub fn add_free_function(
        &mut self,
        name: impl Into<QualifiedName<'ctx>>,
        func: FreeFunction<'ctx>,
    ) -> FreeFunctionIndex {
        let idx = self.free_funcs.add(name.into(), func);
        FreeFunctionIndex(idx)
    }

    pub fn set_free_function(&mut self, index: FreeFunctionIndex, func: FreeFunction<'ctx>) {
        let (_, slot) = self
            .free_funcs
            .by_index_mut(index.0)
            .expect("free function index should exist");
        *slot = func;
    }

    pub fn free_functions(
        &self,
    ) -> impl Iterator<Item = FunctionEntry<FreeFunctionIndex, &QualifiedName<'ctx>, &FreeFunction<'ctx>>>
    {
        self.free_funcs
            .iter()
            .map(|entry| entry.map_key(FreeFunctionIndex))
    }

    /// Look up only the overload family containing the resolved function.
    pub fn free_function_overloads(
        &self,
        index: FreeFunctionIndex,
    ) -> impl Iterator<Item = FunctionEntry<FreeFunctionIndex, &QualifiedName<'ctx>, &FreeFunction<'ctx>>>
    {
        self.get_free_function(index)
            .into_iter()
            .flat_map(|(name, _)| self.free_funcs.by_name(name))
            .map(|entry| entry.map_key(FreeFunctionIndex))
    }

    pub fn types(&self) -> impl Iterator<Item = (TypeId<'ctx>, &TypeDef<'ctx>)> {
        self.types.iter().map(|(id, def)| (*id, def))
    }

    pub fn get_field(&self, id: FieldId<'ctx>) -> Option<(&'ctx str, &Field<'ctx>)> {
        let def = self.get_type(id.parent)?;
        let agg = def.schema.as_aggregate()?;
        agg.fields.by_index(id.index)
    }

    pub fn get_method(&self, id: MethodId<'ctx>) -> Option<(&'ctx str, &Method<'ctx>)> {
        let def = self.get_type(id.parent)?;
        let agg = def.schema.as_aggregate()?;
        agg.methods
            .by_index(id.index)
            .map(|(&name, val)| (name, val))
    }

    /// The original virtual slot, retaining `Method::overridden` as the immediate
    /// predecessor for lookup, visibility inheritance and implementation tracking.
    pub fn override_slot(&self, mut id: MethodId<'ctx>) -> MethodId<'ctx> {
        while let Some(base) = self[id].overridden() {
            id = base;
        }
        id
    }

    /// Instantiate a declaration's return contract in the receiver's rigid type
    /// environment, including generic bases from another source dialect.
    pub fn override_return_type(
        &self,
        receiver: TypeId<'ctx>,
        method: MethodId<'ctx>,
    ) -> Option<Type<'ctx>> {
        let args = self[receiver]
            .params()
            .iter()
            .map(|var| crate::PolyType::from_type(&Type::Ctx(var.clone())))
            .collect::<Shared<_>>();
        let parent = crate::lower::InferredTypeApp::new(receiver, args)
            .instantiate_as::<AnyBaseType>(method.parent(), self)?;
        crate::PolyType::from_type_with_env(
            self[method].type_().return_type(),
            &parent.type_env(self),
        )
        .ok()?
        .coalesce(self)
        .ok()
    }

    /// Covariance is ABI-safe within the same strong/weak class-reference
    /// representation, or for `const` script-reference struct returns. Arrays,
    /// non-`const` script references, and representation changes require exact
    /// equality.
    pub fn compatible_override_return(&self, actual: &Type<'ctx>, contract: &Type<'ctx>) -> bool {
        self.compatible_override_return_with_const(actual, false, contract, false)
    }

    pub fn compatible_override_return_with_const(
        &self,
        actual: &Type<'ctx>,
        actual_const: bool,
        contract: &Type<'ctx>,
        contract_const: bool,
    ) -> bool {
        if actual == contract {
            return actual.ref_type() != Some(RefType::Script) || actual_const == contract_const;
        }
        // A bare mixed/never-ref class is not evidence of a strong-reference ABI.
        if [actual, contract].iter().any(|typ| {
            typ.strip_ref().is_none()
                && typ.upper_bound().is_some_and(|typ| {
                    self[typ.id()]
                        .schema()
                        .as_aggregate()
                        .is_some_and(|agg| agg.flags().is_bare_reference_class())
                })
        }) {
            return false;
        }
        // Ordinary classes erase explicit `ref<T>` in source resolution; mixed
        // reference classes retain it. Both denote the strong representation.
        let (actual_ref, actual) = actual.strip_ref().unwrap_or((RefType::Strong, actual));
        let (contract_ref, contract) = contract.strip_ref().unwrap_or((RefType::Strong, contract));
        if actual_ref != contract_ref {
            return false;
        }
        let (Type::Data(actual), Type::Data(contract)) = (actual, contract) else {
            return false;
        };
        let compatible_kinds = match actual_ref {
            RefType::Strong | RefType::Weak => [actual, contract].iter().all(|typ| {
                self[typ.id()]
                    .schema()
                    .as_aggregate()
                    .is_some_and(|agg| !agg.flags().is_struct())
            }),
            RefType::Script => {
                actual_const
                    && contract_const
                    && [actual, contract].iter().all(|typ| {
                        self[typ.id()]
                            .schema()
                            .as_aggregate()
                            .is_some_and(|agg| agg.flags().is_struct())
                    })
            }
        };
        if !compatible_kinds {
            return false;
        }
        crate::PolyType::from_type(&Type::Data(actual.clone())).satisfies_bound(
            &crate::PolyType::from_type(&Type::Data(contract.clone())),
            self,
        )
    }

    pub fn get_method_mut(&mut self, id: MethodId<'ctx>) -> Option<(&'ctx str, &mut Method<'ctx>)> {
        let def = self.types.get_mut(&id.parent)?;
        let agg = def.schema.as_aggregate_mut()?;
        agg.methods
            .by_index_mut(id.index)
            .map(|(&name, val)| (name, val))
    }

    pub fn get_enum_variant(&self, id: FieldId<'ctx>) -> Option<(&'ctx str, i64)> {
        let def = self.get_type(id.parent)?;
        let enm = def.schema.as_enum()?;
        let (name, &val) = enm.variants.get_index(id.index.0)?;
        Some((name, val))
    }

    pub(super) fn lub(&self, lhs: TypeId<'ctx>, rhs: TypeId<'ctx>) -> Option<TypeId<'ctx>> {
        if lhs == rhs {
            Some(lhs)
        } else {
            let count_left = self.class_supertype_iter_with_self(lhs).count();
            let count_right = self.class_supertype_iter_with_self(rhs).count();

            self.class_supertype_iter_with_self(lhs)
                .skip(count_left.saturating_sub(count_right))
                .zip(
                    self.class_supertype_iter_with_self(rhs)
                        .skip(count_right.saturating_sub(count_left)),
                )
                .find(|((l, _), (r, _))| l == r)
                .map(|((l, _), _)| l)
        }
    }

    pub(super) fn glb(&self, lhs: TypeId<'ctx>, rhs: TypeId<'ctx>) -> Option<TypeId<'ctx>> {
        if lhs == rhs || self.is_subtype(lhs, rhs) {
            Some(lhs)
        } else if self.is_subtype(rhs, lhs) {
            Some(rhs)
        } else {
            None
        }
    }

    pub(super) fn has_base_type(&self, lhs: TypeId<'ctx>, rhs: TypeId<'ctx>) -> bool {
        self.base_iter_with_self(lhs).any(|(t, _)| t == rhs)
    }

    pub(super) fn is_subtype(&self, lhs: TypeId<'ctx>, rhs: TypeId<'ctx>) -> bool {
        self.class_supertype_iter_with_self(lhs)
            .any(|(t, _)| t == rhs)
    }

    fn base_iter_with_self_with_mode<Mode: BaseMode>(
        &self,
        typ: TypeId<'ctx>,
    ) -> impl Iterator<Item = (TypeId<'ctx>, &Aggregate<'ctx>)> + Clone + use<'_, 'ctx, Mode> {
        let pair = |id| Some((id, self.get_type(id)?.schema.as_aggregate()?));
        iter::successors(pair(typ), move |(_, agg)| pair(Mode::base(agg)?.id()))
    }

    #[inline]
    pub fn base_iter_with_self(
        &self,
        typ: TypeId<'ctx>,
    ) -> impl Iterator<Item = (TypeId<'ctx>, &Aggregate<'ctx>)> + Clone + use<'_, 'ctx> {
        self.base_iter_with_self_with_mode::<AnyBaseType>(typ)
    }

    #[inline]
    pub fn class_supertype_iter_with_self(
        &self,
        typ: TypeId<'ctx>,
    ) -> impl Iterator<Item = (TypeId<'ctx>, &Aggregate<'ctx>)> + Clone + use<'_, 'ctx> {
        self.base_iter_with_self_with_mode::<ClassSupertype>(typ)
    }

    pub fn query_methods_by_name<'a>(
        &'a self,
        typ: TypeId<'ctx>,
        name: &'a str,
    ) -> impl Iterator<Item = MethodEntry<'a, 'ctx>> + Clone + use<'a, 'ctx> {
        self.base_iter_with_self(typ)
            .flat_map(|(id, agg)| {
                agg.methods().by_name(name).map(move |entry| {
                    MethodEntry::new(MethodId::new(id, *entry.key()), entry.name(), entry.func())
                })
            })
            .filter_map(method_dedup())
    }

    pub fn query_methods<'a>(
        &'a self,
        typ: TypeId<'ctx>,
    ) -> impl Iterator<Item = MethodEntry<'a, 'ctx>> + Clone + use<'a, 'ctx> {
        self.base_iter_with_self(typ)
            .flat_map(|(id, agg)| {
                agg.methods().iter().map(move |entry| {
                    MethodEntry::new(MethodId::new(id, *entry.key()), entry.name(), entry.func())
                })
            })
            .filter_map(method_dedup())
    }
}

impl<'ctx> ops::Index<TypeId<'ctx>> for Symbols<'ctx> {
    type Output = TypeDef<'ctx>;

    #[inline]
    fn index(&self, index: TypeId<'ctx>) -> &Self::Output {
        self.get_type(index).expect("type id not found")
    }
}

impl<'ctx> ops::IndexMut<TypeId<'ctx>> for Symbols<'ctx> {
    #[inline]
    fn index_mut(&mut self, index: TypeId<'ctx>) -> &mut Self::Output {
        self.types.get_mut(&index).expect("type id not found")
    }
}

impl<'ctx> ops::Index<FreeFunctionIndex> for Symbols<'ctx> {
    type Output = FreeFunction<'ctx>;

    #[inline]
    fn index(&self, index: FreeFunctionIndex) -> &Self::Output {
        self.free_funcs
            .by_index(index.0)
            .expect("free function index not found")
            .1
    }
}

impl<'ctx> ops::Index<MethodId<'ctx>> for Symbols<'ctx> {
    type Output = Method<'ctx>;

    #[inline]
    fn index(&self, index: MethodId<'ctx>) -> &Self::Output {
        self.get_method(index).expect("method id not found").1
    }
}

impl<'ctx> ops::Index<FieldId<'ctx>> for Symbols<'ctx> {
    type Output = Field<'ctx>;

    #[inline]
    fn index(&self, index: FieldId<'ctx>) -> &Self::Output {
        self.get_field(index).expect("field id not found").1
    }
}

#[derive(Debug, Clone)]
pub struct TypeDef<'ctx> {
    params: Box<[Shared<TypeParamVar<'ctx>>]>,
    schema: TypeSchema<'ctx>,
    doc: Box<[&'ctx str]>,
}

impl<'ctx> TypeDef<'ctx> {
    pub fn new_primitive(doc: impl Into<Box<[&'ctx str]>>) -> Self {
        Self {
            params: Box::default(),
            schema: TypeSchema::Primitive,
            doc: doc.into(),
        }
    }

    pub fn new(
        params: impl Into<Box<[Shared<TypeParamVar<'ctx>>]>>,
        schema: TypeSchema<'ctx>,
        doc: impl Into<Box<[&'ctx str]>>,
    ) -> Self {
        Self {
            params: params.into(),
            schema,
            doc: doc.into(),
        }
    }

    #[inline]
    pub fn params(&self) -> &[Shared<TypeParamVar<'ctx>>] {
        &self.params
    }

    #[inline]
    pub fn schema(&self) -> &TypeSchema<'ctx> {
        &self.schema
    }

    #[inline]
    pub fn schema_mut(&mut self) -> &mut TypeSchema<'ctx> {
        &mut self.schema
    }

    #[inline]
    pub fn doc(&self) -> &[&'ctx str] {
        &self.doc
    }

    pub fn vars(&self) -> impl ExactSizeIterator<Item = &'ctx str> + use<'_, 'ctx> {
        self.params.iter().map(|v| v.name())
    }

    pub fn span(&self) -> Option<Span> {
        match &self.schema {
            TypeSchema::Aggregate(aggregate) => aggregate.span(),
            TypeSchema::Enum(enm) => enm.span(),
            _ => None,
        }
    }
}

#[derive(Debug, Clone)]
pub enum TypeSchema<'ctx> {
    Aggregate(Shared<Aggregate<'ctx>>),
    Enum(Shared<Enum<'ctx>>),
    Primitive,
}

impl<'ctx> TypeSchema<'ctx> {
    #[inline]
    pub fn base_type(&self) -> Option<&TypeApp<'ctx>> {
        self.as_aggregate().and_then(|agg| agg.base.as_ref())
    }

    #[inline]
    pub fn as_aggregate(&self) -> Option<&Aggregate<'ctx>> {
        match self {
            Self::Aggregate(agg) => Some(agg),
            _ => None,
        }
    }

    #[inline]
    pub fn as_aggregate_mut(&mut self) -> Option<&mut Aggregate<'ctx>> {
        match self {
            Self::Aggregate(agg) => Some(Shared::make_mut(agg)),
            _ => None,
        }
    }

    #[inline]
    pub fn as_enum(&self) -> Option<&Enum<'ctx>> {
        match self {
            Self::Enum(enm) => Some(enm),
            _ => None,
        }
    }
}

#[derive(Debug, Default, Clone)]
pub struct Enum<'ctx> {
    variants: IndexMap<&'ctx str, i64>,
    storage: Option<redscript_community_ast::EnumStorage>,
    // Serialized enums retain width but erase declaration signedness.
    storage_size: Option<u8>,
    span: Option<Span>,
}

impl<'ctx> Enum<'ctx> {
    pub fn new(variants: impl Into<IndexMap<&'ctx str, i64>>, span: Option<Span>) -> Self {
        Self {
            variants: variants.into(),
            storage: None,
            storage_size: None,
            span,
        }
    }

    pub fn with_storage(mut self, storage: redscript_community_ast::EnumStorage) -> Self {
        self.storage = Some(storage);
        self.storage_size = Some(storage.size());
        self
    }

    pub fn with_storage_size(mut self, size: u8) -> Self {
        self.storage = None;
        self.storage_size = Some(size);
        self
    }

    pub fn storage(&self) -> Option<redscript_community_ast::EnumStorage> {
        self.storage
    }

    pub fn storage_size(&self) -> Option<u8> {
        self.storage_size
    }

    #[inline]
    pub fn variant_by_name(&self, name: &str) -> Option<(FieldIndex, i64)> {
        let (index, _, value) = self.variants.get_full(name)?;
        Some((FieldIndex(index), *value))
    }

    pub fn add_variant(&mut self, name: &'ctx str, value: i64) -> FieldIndex {
        FieldIndex(self.variants.insert_full(name, value).0)
    }

    pub fn variants(&self) -> impl ExactSizeIterator<Item = (&'ctx str, i64)> + use<'_, 'ctx> {
        self.variants.iter().map(|(&name, &value)| (name, value))
    }

    #[inline]
    pub fn span(&self) -> Option<Span> {
        self.span
    }
}

#[derive(Debug, Default, Clone)]
pub struct Aggregate<'ctx> {
    flags: AggregateFlags,
    base: Option<TypeApp<'ctx>>,
    fields: FieldMap<'ctx>,
    methods: MethodMap<'ctx>,
    implementations: HashMap<MonoType<'ctx>, QualifiedName<'ctx>>,
    constructor_hint: Option<Cow<'ctx, str>>,
    span: Option<Span>,
}

impl<'ctx> Aggregate<'ctx> {
    pub fn new(
        flags: AggregateFlags,
        base: Option<TypeApp<'ctx>>,
        fields: FieldMap<'ctx>,
        methods: MethodMap<'ctx>,
        implementations: HashMap<MonoType<'ctx>, QualifiedName<'ctx>>,
        span: Option<Span>,
    ) -> Self {
        Self {
            flags,
            base,
            fields,
            methods,
            implementations,
            constructor_hint: None,
            span,
        }
    }

    #[inline]
    pub fn flags(&self) -> AggregateFlags {
        self.flags
    }

    pub fn set_flags(&mut self, flags: AggregateFlags) {
        self.flags = flags;
    }

    #[inline]
    pub fn base(&self) -> Option<&TypeApp<'ctx>> {
        self.base.as_ref()
    }

    #[inline]
    pub fn class_supertype(&self) -> Option<&TypeApp<'ctx>> {
        self.base.as_ref().filter(|_| !self.flags.is_struct())
    }

    #[inline]
    pub fn set_base(&mut self, base: Option<TypeApp<'ctx>>) {
        self.base = base;
    }

    #[inline]
    pub fn fields(&self) -> &FieldMap<'ctx> {
        &self.fields
    }

    #[inline]
    pub fn fields_mut(&mut self) -> &mut FieldMap<'ctx> {
        &mut self.fields
    }

    #[inline]
    pub fn methods(&self) -> &MethodMap<'ctx> {
        &self.methods
    }

    #[inline]
    pub fn methods_mut(&mut self) -> &mut MethodMap<'ctx> {
        &mut self.methods
    }

    #[inline]
    pub fn named_implementation(&self, typ: &MonoType<'ctx>) -> Option<&QualifiedName<'ctx>> {
        self.implementations.get(typ)
    }

    #[inline]
    pub fn constructor_hint(&self) -> Option<&Cow<'ctx, str>> {
        self.constructor_hint.as_ref()
    }

    #[inline]
    pub fn set_constructor_hint(&mut self, hint: impl Into<Cow<'ctx, str>>) {
        self.constructor_hint = Some(hint.into());
    }

    #[inline]
    pub fn span(&self) -> Option<Span> {
        self.span
    }

    pub fn is_user_defined(&self) -> bool {
        self.span().is_some()
    }
}

#[derive(Debug, Default, Clone)]
pub struct FieldMap<'ctx> {
    map: IndexMap<&'ctx str, Field<'ctx>>,
}

impl<'ctx> FieldMap<'ctx> {
    #[inline]
    pub fn by_name(&self, name: &str) -> Option<(FieldIndex, &Field<'ctx>)> {
        let (index, _, field) = self.map.get_full(name)?;
        Some((FieldIndex(index), field))
    }

    #[inline]
    pub fn by_index(&self, index: FieldIndex) -> Option<(&'ctx str, &Field<'ctx>)> {
        self.map
            .get_index(index.0)
            .map(|(&name, field)| (name, field))
    }

    #[inline]
    pub fn add(
        &mut self,
        name: &'ctx str,
        field: Field<'ctx>,
    ) -> Result<FieldIndex, FieldRedefinition> {
        let (idx, prev) = self.map.insert_full(name, field);
        if prev.is_some() {
            Err(FieldRedefinition)
        } else {
            Ok(FieldIndex(idx))
        }
    }

    pub fn iter(&self) -> impl ExactSizeIterator<Item = FieldEntry<'_, 'ctx>> + Clone {
        self.map
            .iter()
            .enumerate()
            .map(|(i, (name, field))| FieldEntry {
                index: FieldIndex(i),
                name,
                field,
            })
    }

    pub fn len(&self) -> usize {
        self.map.len()
    }

    pub fn is_empty(&self) -> bool {
        self.map.is_empty()
    }
}

pub type MethodMap<'ctx> = FunctionMap<&'ctx str, Method<'ctx>>;
pub type FreeFunctionMap<'ctx> = FunctionMap<QualifiedName<'ctx>, FreeFunction<'ctx>>;

#[derive(Debug, Clone)]
pub struct FunctionMap<N, V> {
    map: IndexMap<N, Shared<Slab<V>>>,
}

impl<N, V> FunctionMap<N, V>
where
    N: Eq + Hash,
    V: Clone,
{
    pub fn by_name<Q>(
        &self,
        name: &Q,
    ) -> impl Iterator<Item = FunctionEntry<FunctionIndex, &N, &V>> + Clone
    where
        N: Borrow<Q>,
        Q: ?Sized + Hash + Eq,
    {
        self.map
            .get_full(name)
            .into_iter()
            .flat_map(|(item_index, name, slab)| {
                slab.iter().map(move |(overload_index, func)| {
                    FunctionEntry::new(FunctionIndex::new(item_index, overload_index), name, func)
                })
            })
    }

    #[inline]
    pub fn by_index(&self, index: FunctionIndex) -> Option<(&N, &V)> {
        let (name, slab) = self.map.get_index(index.item_index)?;
        Some((name, slab.get(index.overload_index)?))
    }

    #[inline]
    pub fn by_index_mut(&mut self, index: FunctionIndex) -> Option<(&N, &mut V)> {
        let (name, slab) = self.map.get_index_mut(index.item_index)?;
        let slab = Shared::make_mut(slab);
        Some((name, slab.get_mut(index.overload_index)?))
    }

    #[inline]
    pub fn add(&mut self, name: N, func: V) -> FunctionIndex {
        self.add_with(name, move |_| func)
    }

    pub fn add_with<F>(&mut self, name: N, f: F) -> FunctionIndex
    where
        F: FnOnce(FunctionIndex) -> V,
    {
        let entry = self.map.entry(name);
        let item_index = entry.index();
        let slab = Shared::make_mut(entry.or_default());
        let index = FunctionIndex {
            item_index,
            overload_index: slab.vacant_key(),
        };
        slab.insert(f(index));
        index
    }

    pub fn iter(
        &self,
    ) -> impl Iterator<Item = FunctionEntry<FunctionIndex, &N, &V>> + Clone + use<'_, N, V> {
        self.map
            .iter()
            .enumerate()
            .flat_map(|(item_index, (name, slab))| {
                slab.iter().map(move |(overload_index, func)| {
                    FunctionEntry::new(FunctionIndex::new(item_index, overload_index), name, func)
                })
            })
    }
}

impl<N, V> Default for FunctionMap<N, V> {
    fn default() -> Self {
        Self {
            map: IndexMap::default(),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct MethodId<'id> {
    parent: TypeId<'id>,
    index: FunctionIndex,
}

impl<'id> MethodId<'id> {
    #[inline]
    pub fn new(parent: TypeId<'id>, index: FunctionIndex) -> Self {
        Self { parent, index }
    }

    #[inline]
    pub fn parent(&self) -> TypeId<'id> {
        self.parent
    }

    #[inline]
    pub fn index(&self) -> FunctionIndex {
        self.index
    }
}

impl<'ctx> AsRef<TypeId<'ctx>> for MethodId<'ctx> {
    #[inline]
    fn as_ref(&self) -> &TypeId<'ctx> {
        &self.parent
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct FieldId<'id> {
    parent: TypeId<'id>,
    index: FieldIndex,
}

impl<'id> FieldId<'id> {
    #[inline]
    pub fn new(parent: TypeId<'id>, index: FieldIndex) -> Self {
        Self { parent, index }
    }

    #[inline]
    pub fn parent(&self) -> TypeId<'id> {
        self.parent
    }

    #[inline]
    pub fn index(&self) -> FieldIndex {
        self.index
    }
}

impl<'ctx> AsRef<TypeId<'ctx>> for FieldId<'ctx> {
    #[inline]
    fn as_ref(&self) -> &TypeId<'ctx> {
        &self.parent
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct FunctionIndex {
    item_index: usize,
    overload_index: usize,
}

impl FunctionIndex {
    #[inline]
    fn new(item_index: usize, overload_index: usize) -> Self {
        Self {
            item_index,
            overload_index,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct FieldIndex(usize);

impl From<FieldIndex> for usize {
    #[inline]
    fn from(index: FieldIndex) -> Self {
        index.0
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct FreeFunctionIndex(FunctionIndex);

pub type FreeFunctionIndexes = SmallVec<[FreeFunctionIndex; 1]>;

pub trait FunctionKey<'ctx> {
    fn parent(&self) -> Option<TypeId<'ctx>>;
}

impl<'ctx> FunctionKey<'ctx> for MethodId<'ctx> {
    #[inline]
    fn parent(&self) -> Option<TypeId<'ctx>> {
        Some(self.parent)
    }
}

impl<'ctx> FunctionKey<'ctx> for FreeFunctionIndex {
    #[inline]
    fn parent(&self) -> Option<TypeId<'ctx>> {
        None
    }
}

pub type MethodEntry<'sym, 'ctx> = FunctionEntry<MethodId<'ctx>, &'ctx str, &'sym Method<'ctx>>;

#[derive(Debug, Clone)]
pub struct FunctionEntry<K, N, V> {
    key: K,
    name: N,
    value: V,
}

impl<K, N, V> FunctionEntry<K, N, V> {
    #[inline]
    pub fn new(key: K, name: N, value: V) -> Self {
        Self { key, name, value }
    }

    #[inline]
    pub fn key(&self) -> &K {
        &self.key
    }

    #[inline]
    pub fn name(&self) -> &N {
        &self.name
    }

    #[inline]
    pub fn func(&self) -> &V {
        &self.value
    }

    #[inline]
    pub fn map_key<K2>(self, f: impl FnOnce(K) -> K2) -> FunctionEntry<K2, N, V> {
        FunctionEntry {
            key: f(self.key),
            name: self.name,
            value: self.value,
        }
    }
}

#[derive(Debug, Clone)]
pub struct Field<'ctx> {
    flags: FieldFlags,
    typ: Type<'ctx>,
    properties: Box<[(Cow<'ctx, str>, Cow<'ctx, str>)]>,
    hint: Option<Cow<'ctx, str>>,
    span: Option<Span>,
    doc: Box<[&'ctx str]>,
}

impl<'ctx> Field<'ctx> {
    pub fn new(
        flags: FieldFlags,
        typ: Type<'ctx>,
        properties: impl Into<Box<[(Cow<'ctx, str>, Cow<'ctx, str>)]>>,
        doc: impl Into<Box<[&'ctx str]>>,
        span: Option<Span>,
    ) -> Self {
        Self {
            flags,
            typ,
            properties: properties.into(),
            hint: None,
            doc: doc.into(),
            span,
        }
    }

    #[inline]
    pub fn flags(&self) -> FieldFlags {
        self.flags
    }

    #[inline]
    pub fn type_(&self) -> &Type<'ctx> {
        &self.typ
    }

    #[inline]
    pub fn properties(&self) -> &[(Cow<'ctx, str>, Cow<'ctx, str>)] {
        &self.properties
    }

    #[inline]
    pub fn hint(&self) -> Option<&Cow<'ctx, str>> {
        self.hint.as_ref()
    }

    #[inline]
    pub fn with_hint(mut self, hint: Option<Cow<'ctx, str>>) -> Self {
        self.hint = hint;
        self
    }

    #[inline]
    pub fn doc(&self) -> &[&'ctx str] {
        &self.doc
    }

    #[inline]
    pub fn span(&self) -> Option<Span> {
        self.span
    }
}

#[derive(Debug)]
pub struct FieldEntry<'sym, 'ctx> {
    index: FieldIndex,
    name: &'ctx str,
    field: &'sym Field<'ctx>,
}

impl<'ctx> FieldEntry<'_, 'ctx> {
    #[inline]
    pub fn index(&self) -> FieldIndex {
        self.index
    }

    #[inline]
    pub fn name(&self) -> &'ctx str {
        self.name
    }

    #[inline]
    pub fn field(&self) -> &Field<'ctx> {
        self.field
    }
}

#[bitfield(u16)]
pub struct AggregateFlags {
    pub is_native: bool,
    pub is_abstract: bool,
    pub is_final: bool,
    pub is_import_only: bool,
    pub is_struct: bool,
    pub is_never_ref: bool,
    pub is_mixed_ref: bool,
    pub is_fully_defined: bool,
    pub is_test_only: bool,
    /// Compiler-provided synthetic type that has no engine representation.
    pub is_synthetic: bool,
    #[bits(6)]
    __: u8,
}

/// How an aggregate participates in reference semantics. Classified once here so
/// the frontend, backend, REDmod adapter and transpiler agree on the exact flags.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ReferenceSemantics {
    /// Ordinary class: implicit strong class handle; `ref<T>`/`wref<T>` apply.
    ClassHandle,
    /// `@mixedRef` class: heap reference, but the strong wrapper is explicit.
    MixedRefClass,
    /// `@neverRef` class: value-like construction, no `ref<T>`/`wref<T>`.
    NeverRefClass,
    /// Value-typed struct.
    StructValue,
}

impl AggregateFlags {
    /// Classify the aggregate's reference semantics.
    #[inline]
    pub fn reference_semantics(self) -> ReferenceSemantics {
        if self.is_struct() {
            ReferenceSemantics::StructValue
        } else if self.is_never_ref() {
            ReferenceSemantics::NeverRefClass
        } else if self.is_mixed_ref() {
            ReferenceSemantics::MixedRefClass
        } else {
            ReferenceSemantics::ClassHandle
        }
    }

    /// An ordinary class with an implicit strong handle:
    /// `!struct && !neverRef && !mixedRef`.
    #[inline]
    pub fn is_class_handle(self) -> bool {
        matches!(self.reference_semantics(), ReferenceSemantics::ClassHandle)
    }

    /// A heap-referenced aggregate that `ref<T>`/`wref<T>` may target: an
    /// ordinary or `@mixedRef` class (`!struct && !neverRef`).
    #[inline]
    pub fn is_heap_reference(self) -> bool {
        !self.is_struct() && !self.is_never_ref()
    }

    /// A value-typed aggregate that cannot be a reference target:
    /// a struct or `@neverRef` class.
    #[inline]
    pub fn is_value_type(self) -> bool {
        self.is_struct() || self.is_never_ref()
    }

    /// A class annotated `@neverRef` (never a `ref<T>`/`wref<T>` target).
    #[inline]
    pub fn is_never_ref_class(self) -> bool {
        self.is_never_ref() && !self.is_struct()
    }

    /// A class that is neither a plain strong handle nor a struct
    /// (`@mixedRef` or `@neverRef`).
    #[inline]
    pub fn is_bare_reference_class(self) -> bool {
        self.is_mixed_ref() || self.is_never_ref()
    }
}

#[bitfield(u8)]
pub struct FreeFunctionFlags {
    pub is_exec: bool,
    pub is_native: bool,
    pub is_cast: bool,
    pub is_operator: bool,
    #[bits(4)]
    __: u8,
}

#[bitfield(u16)]
pub struct MethodFlags {
    #[bits(2)]
    pub visibility: Visibility,
    pub has_implicit_visibility: bool,
    pub is_static: bool,
    pub is_final: bool,
    pub is_native: bool,
    pub is_callback: bool,
    pub is_unimplemented: bool,
    pub is_static_forwarder: bool,
    pub is_const: bool,

    #[bits(6)]
    __: u16,
}

#[bitfield(u8)]
pub struct ParamFlags {
    pub is_optional: bool,
    pub is_out: bool,
    pub is_const: bool,
    pub is_short_circuit: bool,
    #[bits(4)]
    __: u8,
}

#[bitfield(u16)]
pub struct FieldFlags {
    #[bits(2)]
    pub visibility: Visibility,
    pub is_native: bool,
    pub is_editable: bool,
    pub is_inline: bool,
    pub is_const: bool,
    pub is_persistent: bool,
    pub is_instance_editable: bool,
    pub is_replicated: bool,
    pub is_test_only: bool,
    #[bits(6)]
    __: u8,
}

/// A module-qualified function or type name.
///
/// A single segment is stored inline; longer paths (and the empty path) live in
/// a heap slice. Keeping the representation covariant in `'ctx` is what lets
/// [`Symbols`] stay covariant, which a `SmallVec` would forfeit through the raw
/// pointer inside its inline variant. The variants are hidden so callers must go
/// through the constructors, keeping slice semantics the single source of truth.
#[derive(Clone)]
pub struct QualifiedName<'ctx>(NameRepr<'ctx>);

#[derive(Clone)]
enum NameRepr<'ctx> {
    Single(&'ctx str),
    Multi(Box<[&'ctx str]>),
}

impl<'ctx> Default for QualifiedName<'ctx> {
    #[inline]
    fn default() -> Self {
        Self(NameRepr::Multi(Box::default()))
    }
}

impl<'ctx> QualifiedName<'ctx> {
    pub fn from_base_and_name<I>(base: &I, name: &'ctx str) -> Self
    where
        I: ?Sized,
        for<'i> &'i I: IntoIterator<Item = &'i &'ctx str>,
    {
        base.into_iter()
            .copied()
            .chain([name])
            .collect::<QualifiedName<'ctx>>()
    }

    pub fn as_single_component(&self) -> Option<&'ctx str> {
        match self.as_ref() {
            [name] => Some(name),
            _ => None,
        }
    }
}

impl<'ctx> From<&'ctx str> for QualifiedName<'ctx> {
    #[inline]
    fn from(value: &'ctx str) -> Self {
        Self(NameRepr::Single(value))
    }
}

impl<'ctx> From<&QualifiedName<'ctx>> for Cow<'ctx, str> {
    fn from(value: &QualifiedName<'ctx>) -> Self {
        value
            .as_single_component()
            .map_or_else(|| value.to_string().into(), Cow::Borrowed)
    }
}

impl<'ctx> AsRef<[&'ctx str]> for QualifiedName<'ctx> {
    #[inline]
    fn as_ref(&self) -> &[&'ctx str] {
        match &self.0 {
            NameRepr::Single(name) => std::slice::from_ref(name),
            NameRepr::Multi(names) => names,
        }
    }
}

impl<'a, 'ctx> IntoIterator for &'a QualifiedName<'ctx> {
    type IntoIter = std::iter::Copied<std::slice::Iter<'a, &'ctx str>>;
    type Item = &'ctx str;

    fn into_iter(self) -> Self::IntoIter {
        self.as_ref().iter().copied()
    }
}

impl<'ctx> FromIterator<&'ctx str> for QualifiedName<'ctx> {
    fn from_iter<T: IntoIterator<Item = &'ctx str>>(iter: T) -> Self {
        let names = iter.into_iter().collect::<Box<[&'ctx str]>>();
        if names.len() == 1 {
            Self(NameRepr::Single(names[0]))
        } else {
            Self(NameRepr::Multi(names))
        }
    }
}

// Equality, ordering and hashing all delegate to the borrowed slice, so the
// inline and heap representations of the same path compare and hash identically.
impl PartialEq for QualifiedName<'_> {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        self.as_ref() == other.as_ref()
    }
}

impl Eq for QualifiedName<'_> {}

impl PartialOrd for QualifiedName<'_> {
    #[inline]
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for QualifiedName<'_> {
    #[inline]
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.as_ref().cmp(other.as_ref())
    }
}

impl Hash for QualifiedName<'_> {
    #[inline]
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.as_ref().hash(state);
    }
}

impl fmt::Debug for QualifiedName<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_tuple("QualifiedName")
            .field(&self.as_ref())
            .finish()
    }
}

impl fmt::Display for QualifiedName<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", sep_by(self.as_ref(), "."))
    }
}

#[derive(Debug)]
pub struct FieldRedefinition;

#[inline]
fn method_dedup<'ctx: 'a, 'a>()
-> impl FnMut(MethodEntry<'a, 'ctx>) -> Option<MethodEntry<'a, 'ctx>> + Clone {
    let mut dedup = HashSet::new();
    move |entry| {
        if let Some(overridden) = entry.func().overridden() {
            dedup.insert(overridden);
        }
        dedup.remove(entry.key()).not().then_some(entry)
    }
}

#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Visibility {
    #[default]
    Private,
    Protected,
    Public,
}

impl Visibility {
    const fn into_bits(self) -> u8 {
        match self {
            Self::Private => 0,
            Self::Protected => 1,
            Self::Public => 2,
        }
    }

    const fn from_bits(bits: u8) -> Self {
        match bits {
            0 => Self::Private,
            1 => Self::Protected,
            2 => Self::Public,
            _ => unreachable!(),
        }
    }
}

impl fmt::Display for Visibility {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Private => write!(f, "private"),
            Self::Protected => write!(f, "protected"),
            Self::Public => write!(f, "public"),
        }
    }
}

pub trait BaseMode {
    fn base<'a, 'ctx>(agg: &'a Aggregate<'ctx>) -> Option<&'a TypeApp<'ctx>>;
}

#[derive(Debug, Default, Clone, Copy)]
pub struct AnyBaseType;

impl BaseMode for AnyBaseType {
    #[inline]
    fn base<'a, 'ctx>(agg: &'a Aggregate<'ctx>) -> Option<&'a TypeApp<'ctx>> {
        agg.base.as_ref()
    }
}

pub struct ClassSupertype;

impl BaseMode for ClassSupertype {
    #[inline]
    fn base<'a, 'ctx>(agg: &'a Aggregate<'ctx>) -> Option<&'a TypeApp<'ctx>> {
        agg.class_supertype()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::TypeInterner;

    /// `Symbols<'ctx>` is covariant in `'ctx`: every borrowed field is stored
    /// directly rather than behind an associated-type projection, so a base
    /// table can be shortened to a snapshot lifetime without `unsafe`. This
    /// function is the compile-time proof: it only type-checks if
    /// `Symbols<'long>` coerces to `Symbols<'short>`.
    fn shorten_lifetime<'long: 'short, 'short>(symbols: Symbols<'long>) -> Symbols<'short> {
        symbols
    }

    #[test]
    fn symbols_are_covariant_in_their_context_lifetime() {
        let base = Symbols::with_default_types();
        let _shortened: Symbols<'_> = shorten_lifetime(base);
    }

    #[test]
    fn cloning_symbols_shares_aggregates_until_mutated() {
        let interner = TypeInterner::default();
        let id = interner.intern("Foo");
        let mut symbols = Symbols::with_default_types();
        symbols.add_type(
            id,
            TypeDef::new([], TypeSchema::Aggregate(Aggregate::default().into()), []),
        );

        let mut child = symbols.clone();
        let original = match symbols.get_type(id).unwrap().schema() {
            TypeSchema::Aggregate(agg) => agg.clone(),
            _ => panic!("expected an aggregate"),
        };
        let shared = match child.get_type(id).unwrap().schema() {
            TypeSchema::Aggregate(agg) => agg.clone(),
            _ => panic!("expected an aggregate"),
        };
        assert!(
            Shared::ptr_eq(&original, &shared),
            "clone must share storage"
        );

        child[id]
            .schema_mut()
            .as_aggregate_mut()
            .unwrap()
            .set_base(Some(TypeApp::nullary(predef::ISERIALIZABLE)));

        assert!(
            symbols[id]
                .schema()
                .as_aggregate()
                .unwrap()
                .base()
                .is_none()
        );
        assert!(child[id].schema().as_aggregate().unwrap().base().is_some());
        let after = match child.get_type(id).unwrap().schema() {
            TypeSchema::Aggregate(agg) => agg.clone(),
            _ => panic!("expected an aggregate"),
        };
        assert!(
            !Shared::ptr_eq(&original, &after),
            "mutation must copy-on-write"
        );
    }

    #[test]
    fn ensure_serializable_base_links_once_without_copying_free_functions() {
        let mut symbols = Symbols::with_default_types();
        symbols.add_type(
            predef::ISERIALIZABLE,
            TypeDef::new([], TypeSchema::Aggregate(Aggregate::default().into()), []),
        );
        symbols.add_free_function("Foo", FreeFunction::default());

        symbols.ensure_serializable_base();
        assert!(
            symbols[predef::ISCRIPTABLE]
                .schema()
                .as_aggregate()
                .unwrap()
                .base()
                .is_some()
        );

        let mut child = symbols.clone();
        let before = symbols.free_funcs.map.values().next().unwrap().clone();
        child.ensure_serializable_base();
        let after = child.free_funcs.map.values().next().unwrap();
        assert!(
            Shared::ptr_eq(&before, after),
            "an already-linked base must not copy free functions"
        );
    }

    #[test]
    fn ensure_serializable_base_links_roots_under_any_ref() {
        let mut symbols = Symbols::with_default_types();
        symbols.add_type(
            predef::ISERIALIZABLE,
            TypeDef::new([], TypeSchema::Aggregate(Aggregate::default().into()), []),
        );

        symbols.ensure_serializable_base();

        // The engine root sits directly below the synthetic top, and
        // `IScriptable` chains through it.
        assert_eq!(
            symbols[predef::ISERIALIZABLE]
                .schema()
                .as_aggregate()
                .unwrap()
                .base()
                .map(TypeApp::id),
            Some(predef::ANY_REF)
        );
        assert_eq!(
            symbols[predef::ISCRIPTABLE]
                .schema()
                .as_aggregate()
                .unwrap()
                .base()
                .map(TypeApp::id),
            Some(predef::ISERIALIZABLE)
        );
        assert!(symbols.has_base_type(predef::ISCRIPTABLE, predef::ANY_REF));

        // Linking is idempotent and does not copy the aggregate.
        let before = match symbols.get_type(predef::ISERIALIZABLE).unwrap().schema() {
            TypeSchema::Aggregate(agg) => agg.clone(),
            _ => panic!("expected an aggregate"),
        };
        symbols.ensure_serializable_base();
        let after = match symbols.get_type(predef::ISERIALIZABLE).unwrap().schema() {
            TypeSchema::Aggregate(agg) => agg.clone(),
            _ => panic!("expected an aggregate"),
        };
        assert!(Shared::ptr_eq(&before, &after));
    }

    #[test]
    fn any_ref_materializes_to_the_available_engine_root() {
        let mut symbols = Symbols::with_default_types();
        assert_eq!(symbols.root_class(), predef::ISCRIPTABLE);

        symbols.add_type(
            predef::ISERIALIZABLE,
            TypeDef::new([], TypeSchema::Aggregate(Aggregate::default().into()), []),
        );
        symbols.ensure_serializable_base();
        assert_eq!(symbols.root_class(), predef::ISERIALIZABLE);
    }

    #[test]
    fn qualified_names_store_single_segments_inline() {
        let single = QualifiedName::from("foo");
        assert!(matches!(&single.0, NameRepr::Single("foo")));
        assert_eq!(single.as_single_component(), Some("foo"));
        assert_eq!(single.as_ref(), ["foo"]);
        assert_eq!(single.to_string(), "foo");
        // The manual `Debug` keeps the previous newtype-over-slice rendering.
        assert_eq!(format!("{single:?}"), "QualifiedName([\"foo\"])");

        // The empty path and multi-segment paths take the heap representation.
        assert!(matches!(&QualifiedName::default().0, NameRepr::Multi(_)));
        assert!(QualifiedName::default().as_ref().is_empty());

        let multi = QualifiedName::from_base_and_name(&["a", "b"], "c");
        assert!(matches!(&multi.0, NameRepr::Multi(_)));
        assert_eq!(multi.as_single_component(), None);
        assert_eq!(multi.to_string(), "a.b.c");

        // A single base segment still collapses to the inline representation.
        let one = QualifiedName::from_base_and_name(&[] as &[&str], "solo");
        assert!(matches!(&one.0, NameRepr::Single("solo")));
        assert_eq!(one.as_ref(), ["solo"]);
    }

    #[test]
    fn qualified_name_representations_compare_and_hash_identically() {
        use std::hash::{Hash, Hasher};

        let hash = |name: &QualifiedName<'_>| {
            let mut hasher = std::collections::hash_map::DefaultHasher::new();
            name.hash(&mut hasher);
            hasher.finish()
        };

        let from = QualifiedName::from("solo");
        let collected = ["solo"].into_iter().collect::<QualifiedName<'_>>();
        assert!(matches!(&collected.0, NameRepr::Single("solo")));
        assert_eq!(from, collected);
        assert_eq!(hash(&from), hash(&collected));

        let empty = QualifiedName::default();
        let collected_empty = [].into_iter().collect::<QualifiedName<'_>>();
        assert_eq!(empty, collected_empty);
        assert_eq!(hash(&empty), hash(&collected_empty));

        // Ordering follows the borrowed slice, matching the previous `Box<[..]>`.
        let mut names = [
            QualifiedName::from("b"),
            QualifiedName::from_base_and_name(&["a"], "b"),
            QualifiedName::from("a"),
        ];
        names.sort();
        assert_eq!(
            names.iter().map(ToString::to_string).collect::<Vec<_>>(),
            ["a", "a.b", "b"]
        );
    }
}
