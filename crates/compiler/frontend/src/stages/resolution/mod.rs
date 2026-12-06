use std::borrow::Cow;
use std::collections::BTreeSet;
use std::ops::{BitAndAssign, Not};
use std::{fmt, mem};

use aggregate::extract_static_forwarder;
use constants::{annotation, ident};
use redscript_community_ast::{self as ast, BinOp, Span, Spanned, UnOp};

use super::TypeInference;
use super::infer::{FieldItem, FuncItem, FuncItemKind, InferStageModule};
use super::provenance::{DeclarationPath, ResolvedDeclaration};
use crate::cte::{self, Evaluator};
use crate::lower::TypeEnv;
use crate::modules::{Export, ImportError, ModuleMap};
use crate::symbols::{FreeFunctionIndexes, FunctionEntry, Visibility};
use crate::utils::{Lazy, ScopedMap};
use crate::{
    Aggregate, AggregateFlags, AnnotationUsage, Diagnostic, DiagnosticReporter, Enum, Field,
    FieldId, FreeFunction, FreeFunctionFlags, FreeFunctionIndex, FunctionType, IndexMap,
    LowerError, Method, MethodId, Param, ParamFlags, QualifiedName, Shared, Symbols, Type, TypeDef,
    TypeId, TypeInterner, TypeParamVar, TypeRef, TypeSchema, TypeScope, ir, predef,
};

mod aggregate;
mod annotations;
pub(super) mod constants;
mod derive_new;
mod enums;
mod functions;
mod validation;

use annotations::Annotations;

#[derive(Debug)]
pub struct NameResolution<'scope, 'ctx> {
    /// Modules grouped by their path. An `IndexMap` keeps resolution order
    /// deterministic and following source order; `HashMap` iteration order
    /// would make emission order vary between runs.
    modules: IndexMap<Option<ast::Path<'ctx>>, Vec<ResolutionStageModule<'ctx>>>,

    symbols: Symbols<'ctx>,
    module_map: ModuleMap<'ctx>,
    evaluator: Evaluator<'ctx>,
    reporter: &'scope mut DiagnosticReporter<'ctx>,
}

impl<'scope, 'ctx> NameResolution<'scope, 'ctx> {
    pub fn new(
        modules: impl IntoIterator<Item = ast::SourceModule<'ctx>>,
        evaluator: Evaluator<'ctx>,
        symbols: Symbols<'ctx>,
        reporter: &'scope mut DiagnosticReporter<'ctx>,
        interner: &'ctx TypeInterner,
    ) -> Self {
        let mut this = Self {
            modules: IndexMap::default(),

            symbols,
            module_map: ModuleMap::default(),
            evaluator,
            reporter,
        };
        for module in modules {
            this.add_module(module, interner);
        }
        this
    }

    fn add_module(&mut self, module: ast::SourceModule<'ctx>, interner: &'ctx TypeInterner) {
        let span = module.span();
        let path_root = module
            .path
            .as_ref()
            .map(|p| &p.segments[..])
            .unwrap_or_default();

        let mut imports = vec![];
        let mut classes = vec![];
        let mut structs = vec![];
        let mut functions = vec![];
        let mut enums = vec![];
        let mut lets = vec![];

        for (item_index, (decl, item_span)) in module.items.into_vec().into_iter().enumerate() {
            let ast::ItemDecl {
                mut annotations,
                visibility,
                qualifiers,
                item,
                doc,
            } = decl;
            let file = item_span.file;
            if !process_conditionals(&mut annotations, &self.evaluator, self.reporter) {
                continue;
            }

            let mut item_meta = ParsedMeta {
                annotations: Annotations::new(annotations),
                visibility,
                qualifiers,
                doc,
                span: item_span,
            };
            let is_public = matches!(item_meta.visibility, Some(ast::Visibility::Public));
            match item {
                ast::Item::Import(import) => {
                    item_meta.annotations.reject_remaining(self.reporter);
                    reject_unused_qualifiers(item_meta.qualifiers, item_span, self.reporter);
                    reject_unused_visibility(item_meta.visibility, item_span, self.reporter);
                    imports.push(ParsedImport {
                        import,
                        span: item_span,
                    });
                }
                ast::Item::Class(_) | ast::Item::Struct(_) => {
                    let is_struct = matches!(item, ast::Item::Struct(_));
                    let mut aggregate = match item {
                        ast::Item::Class(aggregate) | ast::Item::Struct(aggregate) => aggregate,
                        _ => unreachable!(),
                    };
                    let (name, name_span) = aggregate.name;
                    // Visibility is checked on the declaration name, like free
                    // functions and patches, rather than the whole item body.
                    if matches!(item_meta.visibility, Some(ast::Visibility::Protected)) {
                        self.reporter.report(Diagnostic::UnusedVisibility(
                            Visibility::Protected,
                            name_span,
                        ));
                    }
                    let members = mem::take(&mut aggregate.items)
                        .into_iter()
                        .enumerate()
                        .filter_map(|(member_index, (mut member, span))| {
                            process_conditionals(
                                &mut member.annotations,
                                &self.evaluator,
                                self.reporter,
                            )
                            .then_some((member_index, (member, span)))
                        })
                        .collect();

                    let path = QualifiedName::from_base_and_name(path_root, name);
                    let cls_id = interner.intern(Cow::from(&path));
                    if cls_id == predef::ANY_REF {
                        // `AnyRef` is the compiler-provided synthetic root; source
                        // declarations cannot replace it.
                        self.reporter
                            .report(Diagnostic::NameRedefinition(name, name_span));
                        continue;
                    }
                    let res = self
                        .module_map
                        .add_type(path, cls_id, is_public)
                        .map_err(|_| Diagnostic::NameRedefinition(name, name_span));
                    if self.reporter.unwrap_err(res).is_none() {
                        continue;
                    }

                    // we initialize and add a stub to enable the compiler to automatically
                    // resolve the ref type whenever the type is used
                    let mut flags = AggregateFlags::new();
                    if !is_struct {
                        let mut never_ref = None;
                        let mut mixed_ref = None;
                        let reference_annotations = item_meta
                            .annotations
                            .extract_if(|ann, _| {
                                matches!(ann.name, annotation::NEVER_REF | annotation::MIXED_REF)
                            })
                            .collect::<Vec<_>>();
                        for (ann, ann_span) in reference_annotations {
                            let ann_name = ann.name;
                            if !ann.args.is_empty() {
                                let usage = AnnotationUsage::try_from(ann_name)
                                    .expect("only reference annotations reach this branch");
                                self.reporter
                                    .report(Diagnostic::InvalidAnnotationUsage(usage, ann_span));
                                continue;
                            }
                            match ann_name {
                                annotation::NEVER_REF => {
                                    if never_ref.replace(ann_span).is_some() {
                                        self.reporter.report(Diagnostic::DuplicateAnnotation(
                                            annotation::NEVER_REF,
                                            ann_span,
                                        ));
                                    } else {
                                        flags.set_is_never_ref(true);
                                    }
                                }
                                annotation::MIXED_REF => {
                                    if mixed_ref.replace(ann_span).is_some() {
                                        self.reporter.report(Diagnostic::DuplicateAnnotation(
                                            annotation::MIXED_REF,
                                            ann_span,
                                        ));
                                    } else {
                                        flags.set_is_mixed_ref(true);
                                    }
                                }
                                _ => unreachable!(),
                            }
                        }
                        if let (Some(_), Some(mixed_span)) = (never_ref, mixed_ref) {
                            self.reporter
                                .report(Diagnostic::IncompatibleAnnotations(mixed_span));
                        }
                    }
                    let mut stub = Aggregate::default();
                    stub.set_flags(flags);
                    let schema = TypeSchema::Aggregate(stub.into());
                    self.symbols.add_type(cls_id, TypeDef::new([], schema, []));

                    let parsed = ParsedAggregate {
                        id: cls_id,
                        file,
                        path: DeclarationPath(vec![item_index]),
                        meta: item_meta,
                        aggregate,
                        items: members,
                    };
                    if is_struct {
                        structs.push(parsed);
                    } else {
                        classes.push(parsed);
                    }
                }
                ast::Item::Function(function) => {
                    // `@intrinsic` maps a declaration straight onto assembler
                    // instructions, so it stays reserved for the compiler-owned
                    // boot library. Rejecting the whole item keeps a half-built
                    // symbol out of `Symbols` and avoids cascading diagnostics.
                    if !file.is_boot()
                        && let Some((_, ann_span)) = item_meta
                            .annotations
                            .iter()
                            .find(|(ann, _)| ann.name == annotation::INTRINSIC)
                    {
                        self.reporter
                            .report(Diagnostic::IntrinsicOutsideBoot(*ann_span));
                        continue;
                    }
                    let (name, name_span) = function.name;
                    let path = QualifiedName::from_base_and_name(path_root, name);

                    let mut annotation: Option<FunctionAnnotation<'_>> = None;
                    // Any patch or intrinsic annotation, even a malformed one,
                    // disqualifies the declaration from being a free function.
                    let mut seen_annotation = false;
                    let patch_annotations = item_meta
                        .annotations
                        .extract_if(|ann, _| {
                            matches!(
                                ann.name,
                                annotation::INTRINSIC
                                    | annotation::WRAP_METHOD
                                    | annotation::REPLACE_METHOD
                                    | annotation::ADD_METHOD
                            )
                        })
                        .collect::<Vec<_>>();
                    for (ann, ann_span) in patch_annotations {
                        if seen_annotation {
                            self.reporter
                                .report(Diagnostic::IncompatibleAnnotations(ann_span));
                            continue;
                        }
                        seen_annotation = true;
                        match (ann.name, &ann.args[..]) {
                            (annotation::INTRINSIC, &[(ast::Expr::Ident(name), span)]) => {
                                let intrinsic = ir::Intrinsic::try_from(name).map_err(|name| {
                                    Diagnostic::UnknownIntrinsic(name.into(), span)
                                });
                                annotation = self
                                    .reporter
                                    .unwrap_err(intrinsic)
                                    .map(FunctionAnnotation::Intrinsic);
                            }
                            (annotation::REPLACE_METHOD, &[(ast::Expr::Ident(name), span)]) => {
                                annotation = Some(FunctionAnnotation::Replace((name, span)));
                            }
                            (annotation::ADD_METHOD, &[(ast::Expr::Ident(name), span)]) => {
                                annotation = Some(FunctionAnnotation::Add((name, span)));
                            }
                            (annotation::WRAP_METHOD, &[(ast::Expr::Ident(name), span)]) => {
                                annotation = Some(FunctionAnnotation::Wrap((name, span)));
                            }
                            _ => {
                                let usage = AnnotationUsage::try_from(ann.name)
                                    .expect("only patch annotations reach this branch");
                                self.reporter
                                    .report(Diagnostic::InvalidAnnotationUsage(usage, ann_span));
                            }
                        }
                    }

                    // The annotation was malformed and did not select a target,
                    // so keep the declaration out of `Symbols` and lowering. Its
                    // qualifiers are never classified, so they are not reported.
                    if seen_annotation && annotation.is_none() {
                        item_meta.annotations.reject_remaining(self.reporter);
                        continue;
                    }

                    // Only declarations that become free functions need a
                    // `FreeFunction` slot; method patches reuse the target.
                    let index =
                        if matches!(annotation, None | Some(FunctionAnnotation::Intrinsic(_))) {
                            let index = self
                                .symbols
                                .add_free_function(path.clone(), FreeFunction::default());
                            let res = self
                                .module_map
                                .add_function(path, index, is_public)
                                .map_err(|_| Diagnostic::NameRedefinition(name, name_span));
                            self.reporter.unwrap_err(res);
                            Some(index)
                        } else {
                            None
                        };

                    functions.push(ParsedFunction {
                        index,
                        file,
                        path: DeclarationPath(vec![item_index]),
                        meta: item_meta,
                        function,
                        annotation,
                    });
                }
                ast::Item::Enum(enum_) => {
                    let (name, name_span) = enum_.name;
                    // Visibility is checked on the declaration name, like free
                    // functions and patches, rather than the whole item body.
                    if matches!(item_meta.visibility, Some(ast::Visibility::Protected)) {
                        self.reporter.report(Diagnostic::UnusedVisibility(
                            Visibility::Protected,
                            name_span,
                        ));
                    }
                    let path = QualifiedName::from_base_and_name(path_root, name);
                    let id = interner.intern(Cow::from(&path));
                    if id == predef::ANY_REF {
                        // `AnyRef` is the compiler-provided synthetic root; source
                        // declarations cannot replace it.
                        self.reporter
                            .report(Diagnostic::NameRedefinition(name, name_span));
                        continue;
                    }
                    let res = self
                        .module_map
                        .add_type(path, id, is_public)
                        .map_err(|_| Diagnostic::NameRedefinition(name, name_span));
                    if self.reporter.unwrap_err(res).is_none() {
                        continue;
                    }

                    enums.push(ParsedEnum {
                        id,
                        file,
                        path: DeclarationPath(vec![item_index]),
                        meta: item_meta,
                        enum_,
                    });
                }
                ast::Item::Default(_) => {
                    item_meta.annotations.reject_remaining(self.reporter);
                    reject_unused_qualifiers(item_meta.qualifiers, item_span, self.reporter);
                    reject_unused_visibility(item_meta.visibility, item_span, self.reporter);
                    self.reporter.report(Diagnostic::UnexpectedItem(
                        "field defaults must be declared inside an aggregate",
                        item_span,
                    ));
                }
                ast::Item::Let(let_) => {
                    lets.push(ParsedLet {
                        file,
                        path: DeclarationPath(vec![item_index]),
                        meta: item_meta,
                        let_,
                    });
                }
            }
        }

        self.modules
            .entry(module.path)
            .or_default()
            .push(ResolutionStageModule {
                imports,
                classes,
                structs,
                functions,
                enums,
                lets,
                span,
            });
    }

    pub fn populate_globals(&mut self, scope: &mut Scope<'_, 'ctx>) {
        let funcs = scope.funcs.top_mut();
        for (name, export) in self
            .module_map
            .exports(&[])
            .expect("root should always exist")
        {
            match export {
                Export::FreeFunction { overloads, .. } => {
                    funcs
                        .entry(name)
                        .or_default()
                        .extend(overloads.iter().copied());
                }
                &Export::Type { id, .. } => {
                    scope.types.add(name, TypeRef::Id(id));
                }
            }
        }
    }

    pub fn progress<'a>(mut self, scope: &'a Scope<'_, 'ctx>) -> TypeInference<'a, 'ctx> {
        let mut results = vec![];
        let mut generated_variants = vec![];
        for (path, modules) in mem::take(&mut self.modules) {
            let mut type_scope = scope.types.introduce_scope();
            let mut func_scope = scope.funcs.introduce_scope();

            for module in &modules {
                if path.is_some() {
                    for ((name, _), id) in module
                        .classes
                        .iter()
                        .chain(&module.structs)
                        .map(|p| (p.aggregate.name, p.id))
                        .chain(module.enums.iter().map(|p| (p.enum_.name, p.id)))
                    {
                        type_scope.add(name, TypeRef::Id(id));
                    }

                    for entry in &module.functions {
                        if let Some(index) = entry.index {
                            let (name, _) = entry.function.name;
                            func_scope.top_mut().entry(name).or_default().push(index);
                        }
                    }
                }
            }

            for module in modules {
                let mut type_scope = type_scope.clone();
                let mut func_scope = func_scope.clone();

                // `AnyRef` is the compiler-internal root the boot library declares
                // its reference intrinsics over, so authored sources must not name
                // it. The boot module is resolved in the same pass, so gate it here
                // instead of dropping it from `Scope` entirely.
                if module.span.is_some_and(|span| span.file.is_boot()) {
                    type_scope.add("AnyRef", TypeRef::Id(predef::ANY_REF));
                }

                for entry in &module.imports {
                    self.module_map.visit_import(
                        &entry.import,
                        |name, typ| type_scope.add(name, TypeRef::Id(typ)),
                        |name, func| {
                            let entries = func_scope.top_mut().entry(name).or_default();
                            if !entries.contains(&func) {
                                entries.push(func);
                            }
                        },
                        |error| {
                            let error = match error {
                                ImportError::NotFound(name) => {
                                    Diagnostic::ImportNotFound(name, entry.span)
                                }
                                ImportError::Private(name) => {
                                    Diagnostic::ImportIsPrivate(name, entry.span)
                                }
                            };
                            self.reporter.report(error);
                        },
                    );
                }

                let mut declarations = vec![];
                let mut classes = vec![];
                for entry in module.classes {
                    classes.push(self.process_aggregate(
                        entry,
                        path.as_ref(),
                        &type_scope,
                        false,
                        &mut declarations,
                    ));
                }
                for entry in module.structs {
                    classes.push(self.process_aggregate(
                        entry,
                        path.as_ref(),
                        &type_scope,
                        true,
                        &mut declarations,
                    ));
                }

                let mut enums = vec![];
                for entry in module.enums {
                    enums.push(entry.id);
                    declarations.push((
                        entry.file,
                        entry.path.clone(),
                        ResolvedDeclaration::Type(entry.id),
                    ));
                    self.process_enum(entry);
                }

                let mut functions = vec![];
                for entry in module.functions {
                    if let Some(item) = self.process_free_function(
                        entry,
                        &type_scope,
                        &mut declarations,
                        &mut generated_variants,
                    ) {
                        functions.push(item);
                    }
                }

                let mut fields = vec![];
                for let_ in module.lets {
                    if let Some(item) =
                        self.process_free_field(let_, &type_scope, &mut declarations)
                    {
                        fields.push(item);
                    }
                }

                results.push(InferStageModule::new(
                    type_scope.pop_scope(),
                    func_scope.pop_scope(),
                    classes,
                    enums,
                    functions,
                    fields,
                    declarations,
                    module.span,
                ));
            }
        }

        // Generated variants are compiler-owned boot overloads, so make them
        // visible to every module's free-function scope after all modules have
        // been resolved (regardless of declaration order).
        for module in &mut results {
            for &variant in &generated_variants {
                if let Some((path, _)) = self.symbols.get_free_function(variant)
                    && let Some(name) = path.as_single_component()
                {
                    module.add_free_function(name, variant);
                }
            }
        }

        self.symbols.ensure_serializable_base();
        self.validate_inheritance(results.iter().flat_map(InferStageModule::classes));
        self.validate_function_signatures();
        self.symbols.link_serializable_methods();
        for module in &results {
            self.validate_module(module);
        }
        self.process_inheritance(
            results.iter().flat_map(InferStageModule::classes),
            &scope.types,
        );

        TypeInference::new(results, self.symbols)
    }
}

fn process_conditionals<'ctx>(
    annotations: &mut Vec<Spanned<ast::SourceAnnotation<'ctx>>>,
    evaluator: &Evaluator<'ctx>,
    reporter: &mut DiagnosticReporter<'ctx>,
) -> bool {
    let mut include = true;

    annotations.retain(|(ann, span)| match (ann.name, &*ann.args) {
        (annotation::IF, [arg]) => {
            let result = reporter.unwrap_err(evaluator.eval(arg));
            include = include && !matches!(result, Some(cte::Value::Bool(false)));
            false
        }
        (annotation::IF, _) => {
            reporter.report(Diagnostic::InvalidAnnotationUsage(
                AnnotationUsage::If,
                *span,
            ));
            // Consume the malformed annotation so it is not also reported as
            // unknown; the declaration itself keeps being checked.
            false
        }
        _ => true,
    });

    include
}

fn convert_visibility(visibility: ast::Visibility) -> Visibility {
    match visibility {
        ast::Visibility::Public => Visibility::Public,
        ast::Visibility::Private => Visibility::Private,
        ast::Visibility::Protected => Visibility::Protected,
    }
}

#[derive(Debug)]
struct ResolutionStageModule<'ctx> {
    imports: Vec<ParsedImport<'ctx>>,
    classes: Vec<ParsedAggregate<'ctx>>,
    structs: Vec<ParsedAggregate<'ctx>>,
    functions: Vec<ParsedFunction<'ctx>>,
    enums: Vec<ParsedEnum<'ctx>>,
    lets: Vec<ParsedLet<'ctx>>,
    span: Option<Span>,
}

#[derive(Debug)]
struct ParsedMeta<'ctx> {
    annotations: Annotations<'ctx>,
    visibility: Option<ast::Visibility>,
    qualifiers: ast::ItemQualifiers,
    doc: Box<[&'ctx str]>,
    span: Span,
}

#[derive(Debug)]
struct ParsedImport<'ctx> {
    import: ast::Import<'ctx>,
    span: Span,
}

#[derive(Debug)]
struct ParsedAggregate<'ctx> {
    id: TypeId<'ctx>,
    file: ast::FileId,
    path: DeclarationPath,
    meta: ParsedMeta<'ctx>,
    aggregate: ast::SourceAggregate<'ctx>,
    /// Members paired with their original index in `aggregate.items`, so
    /// `@if(false)` filtering never shifts `DeclarationPath` indices.
    items: Vec<(usize, Spanned<ast::SourceItemDecl<'ctx>>)>,
}

#[derive(Debug)]
struct ParsedFunction<'ctx> {
    /// Free-function slot, allocated only for declarations that become free
    /// functions. Method patches never populate one.
    index: Option<FreeFunctionIndex>,
    file: ast::FileId,
    path: DeclarationPath,
    meta: ParsedMeta<'ctx>,
    function: ast::SourceFunction<'ctx>,
    annotation: Option<FunctionAnnotation<'ctx>>,
}

#[derive(Debug)]
struct ParsedLet<'ctx> {
    file: ast::FileId,
    path: DeclarationPath,
    meta: ParsedMeta<'ctx>,
    let_: ast::SourceField<'ctx>,
}

#[derive(Debug)]
struct ParsedEnum<'ctx> {
    id: TypeId<'ctx>,
    file: ast::FileId,
    path: DeclarationPath,
    meta: ParsedMeta<'ctx>,
    enum_: ast::SourceEnum<'ctx>,
}

#[derive(Debug, Clone)]
pub enum FunctionAnnotation<'ctx> {
    Intrinsic(ir::Intrinsic),
    Replace(Spanned<&'ctx str>),
    Add(Spanned<&'ctx str>),
    Wrap(Spanned<&'ctx str>),
}

impl fmt::Display for FunctionAnnotation<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        use annotation::*;
        match self {
            FunctionAnnotation::Intrinsic(i) => {
                write!(f, "@{INTRINSIC}({})", <&str>::from(*i))
            }
            FunctionAnnotation::Replace((name, _)) => {
                write!(f, "@{REPLACE_METHOD}({name})")
            }
            FunctionAnnotation::Add((name, _)) => write!(f, "@{ADD_METHOD}({name})"),
            FunctionAnnotation::Wrap((name, _)) => write!(f, "@{WRAP_METHOD}({name})"),
        }
    }
}

#[derive(Debug)]
pub struct Scope<'scope, 'ctx> {
    pub(super) types: TypeEnv<'scope, 'ctx>,
    pub(super) funcs: ScopedMap<'scope, &'ctx str, FreeFunctionIndexes>,
}

impl<'scope, 'ctx> Scope<'scope, 'ctx> {
    pub fn new(symbols: &Symbols<'ctx>) -> Self {
        let mut types = TypeEnv::with_default_types();
        for (id, _) in symbols.types() {
            // Internal type constructors and the synthetic `AnyRef` root are not
            // source-visible. `AnyRef` is re-exposed to boot modules only.
            if id == predef::STATIC_ARRAY || id == predef::SIZE || id == predef::ANY_REF {
                continue;
            }
            if let Some(name) = id.as_name() {
                types.add(name, TypeRef::Id(id));
            }
        }

        let mut funcs = IndexMap::<&str, FreeFunctionIndexes>::default();
        for func in symbols.free_functions() {
            let key = func
                .name()
                .as_single_component()
                .expect("functions should not be scoped in base cache");
            funcs.entry(key).or_default().push(*func.key());
        }

        Self {
            types,
            funcs: funcs.into(),
        }
    }

    pub(crate) fn set_policies(
        &mut self,
        policies: &[(ast::FileId, Shared<crate::SemanticPolicy>)],
    ) {
        self.types.set_policies(policies);
    }

    pub fn push(
        &self,
        types: IndexMap<&'ctx str, TypeRef<'scope, 'ctx>>,
        funcs: IndexMap<&'ctx str, FreeFunctionIndexes>,
    ) -> Scope<'_, 'ctx> {
        let types = self.types.push_scope(types);
        let funcs = self.funcs.push_scope(funcs);
        Scope { types, funcs }
    }
}

fn reject_unused_qualifiers(
    qualifiers: ast::ItemQualifiers,
    span: Span,
    reporter: &mut DiagnosticReporter<'_>,
) {
    if !qualifiers.is_empty() {
        reporter.report(Diagnostic::UnusedItemQualifiers(qualifiers, span));
    }
}

fn reject_unused_visibility(
    visibility: Option<ast::Visibility>,
    span: Span,
    reporter: &mut DiagnosticReporter<'_>,
) {
    if let Some(visibility) = visibility {
        reporter.report(Diagnostic::UnusedVisibility(
            convert_visibility(visibility),
            span,
        ));
    }
}

trait BitStructOps {
    fn take_flag(&mut self, flag: Self) -> bool;
}

impl<A> BitStructOps for A
where
    A: Copy + PartialEq + Not<Output = A> + BitAndAssign,
{
    #[inline]
    fn take_flag(&mut self, flag: A) -> bool {
        let prev = *self;
        *self &= !flag;
        prev != *self
    }
}
