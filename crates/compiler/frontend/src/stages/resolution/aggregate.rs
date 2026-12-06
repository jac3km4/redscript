use std::mem;
use std::ops::Not;

use hashbrown::HashMap;
use redscript_community_ast::{self as ast, FileId, Span};

use super::constants::{annotation, ident};
use super::{
    Annotations, BitStructOps, NameResolution, ParsedAggregate, convert_visibility, derive_new,
    reject_unused_qualifiers, reject_unused_visibility,
};
use crate::lower::TypeEnv;
use crate::stages::infer::{ClassItem, FieldItem, FuncItem};
use crate::stages::provenance::{DeclarationPath, ResolvedDeclaration};
use crate::symbols::Visibility;
use crate::utils::ScopedMap;
use crate::{
    Aggregate, AggregateFlags, AnnotationUsage, Diagnostic, Field, FieldFlags, FieldId, FieldMap,
    FunctionType, Method, MethodFlags, MethodId, MethodMap, QualifiedName, RefType, Type, TypeApp,
    TypeDef, TypeId, TypeSchema, Variance, predef,
};

impl<'scope, 'ctx> NameResolution<'scope, 'ctx> {
    pub(super) fn process_aggregate<'a>(
        &mut self,
        ParsedAggregate {
            id,
            file,
            path: decl_path,
            mut meta,
            aggregate,
            items,
        }: ParsedAggregate<'ctx>,
        path: Option<&ast::Path<'ctx>>,
        types: &TypeEnv<'a, 'ctx>,
        is_struct: bool,
        declarations: &mut Vec<(FileId, DeclarationPath, ResolvedDeclaration<'ctx>)>,
    ) -> ClassItem<'a, 'ctx> {
        declarations.push((file, decl_path.clone(), ResolvedDeclaration::Type(id)));
        let (aggregate_name, name_span) = aggregate.name;
        let cls_span = meta.span;
        let mut qs = meta.qualifiers;

        let is_import_only = qs.take_flag(ast::ItemQualifiers::IMPORT_ONLY);
        let is_native = is_import_only || qs.take_flag(ast::ItemQualifiers::NATIVE);
        let cls_flags = self
            .symbols
            .get_type(id)
            .and_then(|def| def.schema().as_aggregate())
            .map(Aggregate::flags)
            .unwrap_or_default()
            .with_is_import_only(is_import_only)
            .with_is_native(is_native)
            .with_is_final(!is_struct && qs.take_flag(ast::ItemQualifiers::FINAL))
            .with_is_abstract(!is_struct && qs.take_flag(ast::ItemQualifiers::ABSTRACT))
            .with_is_test_only(qs.take_flag(ast::ItemQualifiers::TEST_ONLY))
            .with_is_struct(is_struct);

        reject_unused_qualifiers(qs, name_span, self.reporter);

        let mut implementations = HashMap::default();
        let mut derive_new = None;
        let mut private_constructor_hint = None;

        meta.annotations.reject_unmatched(
            |ann, _| {
                matches!(
                    ann.name,
                    annotation::NAME_IMPLEMENTATION
                        | annotation::DERIVE_NEW
                        | annotation::PRIVATE_CONSTRUCTOR
                )
            },
            self.reporter,
        );
        let header_annotations = meta.annotations.into_vec();
        for (mut ann, ann_span) in header_annotations {
            match (ann.name, &mut ann.args[..]) {
                (
                    annotation::NAME_IMPLEMENTATION,
                    [(ast::Expr::DynCast { expr, typ }, expr_span)],
                ) => {
                    let (typ, type_span) = typ.as_ref();
                    let Some(typ) =
                        self.reporter
                            .unwrap_err(types.resolve(typ, &self.symbols, *type_span))
                    else {
                        continue;
                    };
                    let Type::Data(typ) = typ else {
                        self.reporter
                            .report(Diagnostic::InvalidImplType(*type_span));
                        continue;
                    };
                    let &(ast::Expr::Ident(impl_name), name_span) = &**expr else {
                        self.reporter
                            .report(Diagnostic::InvalidImplName(*expr_span));
                        continue;
                    };
                    let base = path.map(AsRef::as_ref).unwrap_or_default();
                    let name = QualifiedName::from_base_and_name(base, impl_name);
                    if self.module_map.exists(&name) {
                        self.reporter
                            .report(Diagnostic::NameRedefinition(impl_name, name_span));
                        continue;
                    }

                    let Ok(typ) = typ.mono(&ScopedMap::default()) else {
                        self.reporter
                            .report(Diagnostic::InvalidImplType(*type_span));
                        continue;
                    };

                    if implementations.insert(typ, name).is_some() {
                        self.reporter.report(Diagnostic::DuplicateImpl(*type_span));
                    }
                }
                (annotation::DERIVE_NEW, []) => {
                    if derive_new.replace(ann_span).is_some() {
                        self.reporter.report(Diagnostic::DuplicateAnnotation(
                            annotation::DERIVE_NEW,
                            ann_span,
                        ));
                    }
                }
                (
                    annotation::PRIVATE_CONSTRUCTOR,
                    [(ast::Expr::Constant(ast::Constant::String(msg)), _)],
                ) => {
                    if private_constructor_hint.is_some() {
                        self.reporter.report(Diagnostic::DuplicateAnnotation(
                            annotation::PRIVATE_CONSTRUCTOR,
                            ann_span,
                        ));
                    } else {
                        private_constructor_hint = Some(mem::take(msg));
                    }
                }
                (annotation::DERIVE_NEW, _) => self.reporter.report(
                    Diagnostic::InvalidAnnotationUsage(AnnotationUsage::DeriveNew, ann_span),
                ),
                (annotation::NAME_IMPLEMENTATION, _) => {
                    self.reporter.report(Diagnostic::InvalidAnnotationUsage(
                        AnnotationUsage::NameImplementation,
                        ann_span,
                    ));
                }
                (annotation::PRIVATE_CONSTRUCTOR, _) => {
                    self.reporter.report(Diagnostic::InvalidAnnotationUsage(
                        AnnotationUsage::PrivateConstructor,
                        ann_span,
                    ));
                }
                _ => unreachable!(),
            }
        }

        let (types, vars) = self.create_scope_env(types, &aggregate.type_params);

        if cls_flags.is_struct() && vars.iter().any(|v| v.variance() != Variance::Invariant) {
            self.reporter
                .report(Diagnostic::InvalidStructVariance(name_span));
        }

        let mut fields = FieldMap::default();
        let mut methods = MethodMap::default();

        let mut method_items = vec![];
        let mut field_items = vec![];
        let mut defaults = vec![];

        let default_visibility = if cls_flags.is_struct() {
            Visibility::Public
        } else {
            Visibility::Private
        };

        for (member_index, (item, item_span)) in items {
            let visibility = item
                .visibility
                .map_or(default_visibility, convert_visibility);

            match item.item {
                ast::Item::Function(mut func) => {
                    let mut annotations = Annotations::new(item.annotations);
                    let (name, name_span) = func.name;

                    let flags = self
                        .process_method_flags(item.qualifiers, &func, cls_flags, name_span)
                        .with_visibility(visibility)
                        .with_has_implicit_visibility(item.visibility.is_none());

                    let profile_supported = func.body.is_some() && !flags.is_native();
                    annotations.reject_unmatched(
                        |ann, _| profile_supported && ann.name == annotation::PROFILE,
                        self.reporter,
                    );
                    let mut profile_seen = false;
                    for (ann, ann_span) in annotations.into_vec() {
                        let [(ast::Expr::Constant(ast::Constant::String(label)), _)] =
                            &ann.args[..]
                        else {
                            self.reporter.report(Diagnostic::InvalidAnnotationUsage(
                                AnnotationUsage::Profile,
                                ann_span,
                            ));
                            continue;
                        };
                        if profile_seen {
                            self.reporter.report(Diagnostic::DuplicateAnnotation(
                                annotation::PROFILE,
                                ann_span,
                            ));
                        } else {
                            func.properties.profile = Some(label.clone());
                            profile_seen = true;
                        }
                    }

                    let (func_t, type_scope) = self.create_function_env(&func, &types);
                    if func_t.conversion().is_some() {
                        self.reporter.report(Diagnostic::UnexpectedItem(
                            "conversion declarations must be free functions",
                            name_span,
                        ));
                    }
                    let callback_prototype =
                        cls_flags.is_native() && !cls_flags.is_import_only() && flags.is_callback();
                    if func.body.is_none()
                        && !flags.is_native()
                        && !callback_prototype
                        && (!cls_flags.is_abstract()
                            || !func_t.type_params().is_empty()
                            || flags.is_final()
                            || flags.is_static())
                    {
                        self.reporter
                            .report(Diagnostic::MissingFunctionBody(name_span));
                    };

                    let forwarder =
                        extract_static_forwarder(&func_t, id, flags, &meta.doc, name_span);
                    let method = Method::new(flags, func_t, None, item.doc, Some(name_span));
                    let func_idx = methods.add(name, method);
                    // Record every resolved method, including bodyless native,
                    // abstract and callback prototypes, so the transpiler never
                    // has to reconstruct the binding from source signatures.
                    declarations.push((
                        file,
                        DeclarationPath(vec![decl_path.0[0], member_index]),
                        ResolvedDeclaration::Method(MethodId::new(id, func_idx)),
                    ));
                    if let Some(forwarder) = forwarder {
                        methods.add(
                            name,
                            forwarder.with_forwarded_static_method(MethodId::new(id, func_idx)),
                        );
                    }
                    let params = func.param_names().collect::<Box<[_]>>();
                    let Some(body) = func.body else {
                        continue;
                    };
                    method_items.push(FuncItem::new(
                        func_idx, item_span, name_span, params, body, type_scope,
                    ));
                }
                ast::Item::Let(let_) => {
                    let (name, name_span) = let_.name;
                    let visibility =
                        if item.visibility.is_none() && types.policy(name_span).public_fields {
                            Visibility::Public
                        } else {
                            visibility
                        };

                    let mut annotations = Annotations::new(item.annotations);
                    annotations.reject_unmatched(
                        |ann, _| {
                            matches!(ann.name, annotation::RUNTIME_PROPERTY | annotation::HINT)
                        },
                        self.reporter,
                    );
                    let field_annotations = annotations.into_vec();

                    let mut properties = Vec::new();
                    let mut hint = None;
                    for (ann, ann_span) in field_annotations {
                        match (ann.name, &ann.args[..]) {
                            (
                                annotation::RUNTIME_PROPERTY,
                                [
                                    (ast::Expr::Constant(ast::Constant::String(key)), _),
                                    (ast::Expr::Constant(ast::Constant::String(value)), _),
                                ],
                            ) => properties.push((key.clone(), value.clone())),
                            (
                                annotation::HINT,
                                [(ast::Expr::Constant(ast::Constant::String(value)), _)],
                            ) => {
                                if hint.replace(value.clone()).is_some() {
                                    self.reporter.report(Diagnostic::DuplicateAnnotation(
                                        annotation::HINT,
                                        ann_span,
                                    ));
                                }
                            }
                            (annotation::RUNTIME_PROPERTY, _) => {
                                self.reporter.report(Diagnostic::InvalidAnnotationUsage(
                                    AnnotationUsage::RuntimeProperty,
                                    ann_span,
                                ));
                            }
                            (annotation::HINT, _) => {
                                self.reporter.report(Diagnostic::InvalidAnnotationUsage(
                                    AnnotationUsage::Hint,
                                    ann_span,
                                ));
                            }
                            _ => unreachable!(),
                        }
                    }

                    let (typ, span) = let_.typ.as_ref();
                    let Some(typ) =
                        self.reporter
                            .unwrap_err(types.resolve(typ, &self.symbols, *span))
                    else {
                        reject_unused_qualifiers(item.qualifiers, name_span, self.reporter);
                        continue;
                    };
                    let flags = self
                        .process_field_flags(item.qualifiers, cls_flags, &typ, name_span)
                        .with_visibility(visibility);

                    let field = Field::new(flags, typ, properties, item.doc, Some(name_span))
                        .with_hint(hint);
                    let res = fields
                        .add(name, field)
                        .map_err(|_| Diagnostic::NameRedefinition(name, name_span));
                    let field_idx = self.reporter.unwrap_err(res);

                    if let Some(field_idx) = field_idx {
                        // Valueless fields still need a binding for the transpiler.
                        declarations.push((
                            file,
                            DeclarationPath(vec![decl_path.0[0], member_index]),
                            ResolvedDeclaration::Field(FieldId::new(id, field_idx)),
                        ));
                        if let Some(default) = let_.default {
                            field_items.push(FieldItem::new(field_idx, Some(default)));
                        }
                    }
                }
                ast::Item::Default(default) => {
                    Annotations::new(item.annotations).reject_remaining(self.reporter);
                    reject_unused_qualifiers(item.qualifiers, item_span, self.reporter);
                    reject_unused_visibility(item.visibility, item_span, self.reporter);
                    defaults.push((default, item_span));
                }
                ast::Item::Import(_) => self.reporter.report(Diagnostic::UnexpectedItem(
                    if is_struct {
                        "imports cannot be declared inside a struct"
                    } else {
                        "imports cannot be declared inside a class"
                    },
                    item_span,
                )),
                ast::Item::Class(_) | ast::Item::Struct(_) | ast::Item::Enum(_) => {
                    self.reporter.report(Diagnostic::UnexpectedItem(
                        if is_struct {
                            "nested type declarations are not allowed inside a struct"
                        } else {
                            "nested type declarations are not allowed inside a class"
                        },
                        item_span,
                    ));
                }
            }
        }

        let base = aggregate
            .extends
            .as_deref()
            .and_then(|(name, span)| {
                let base_t = self
                    .reporter
                    .unwrap_err(types.resolve(name, &self.symbols, *span))?;
                Some((base_t, *span))
            })
            .and_then(|(base_t, span)| {
                let Type::Data(type_app) = base_t else {
                    self.reporter.report(Diagnostic::InvalidBaseType(span));
                    return None;
                };
                if self.symbols.is_synthetic_type(type_app.id()) {
                    // Synthetic roots have no engine representation; deriving
                    // from one directly would emit a class without a base.
                    self.reporter.report(Diagnostic::InvalidBaseType(span));
                    return None;
                }
                Some(type_app)
            })
            .or_else(|| {
                (is_struct.not() && id != predef::ISCRIPTABLE && id != predef::ISERIALIZABLE)
                    .then(|| TypeApp::nullary(predef::ISCRIPTABLE))
            });

        if let Some(derive_span) = derive_new {
            let method = derive_new::derive_new_method(id, &vars, fields.iter(), derive_span);
            let func_idx = methods.add(ident::NEW_METHOD, method);
            method_items.push(derive_new::derive_new_method_item(
                func_idx,
                aggregate_name,
                fields.iter(),
                derive_span,
            ));
        }

        let mut aggregate = Aggregate::new(
            cls_flags,
            base,
            fields,
            methods,
            implementations,
            Some(name_span),
        );
        if let Some(hint) = private_constructor_hint {
            aggregate.set_constructor_hint(hint);
        }

        let def = TypeDef::new(vars, TypeSchema::Aggregate(aggregate.into()), meta.doc);
        self.symbols.add_type(id, def);

        let type_scope = types
            .pop_scope()
            .into_iter()
            .filter_map(|(k, v)| Some((k, v.force()?)))
            .collect();
        ClassItem::new(
            id,
            cls_span,
            name_span,
            type_scope,
            method_items,
            field_items,
            defaults,
        )
    }

    pub(super) fn process_method_flags(
        &mut self,
        mut qs: ast::ItemQualifiers,
        func: &ast::SourceFunction<'ctx>,
        parent_flags: AggregateFlags,
        span: Span,
    ) -> MethodFlags {
        let is_native = qs.take_flag(ast::ItemQualifiers::NATIVE);
        let is_final = qs.take_flag(ast::ItemQualifiers::FINAL);
        let is_static = qs.take_flag(ast::ItemQualifiers::STATIC);
        let flags = MethodFlags::new()
            .with_is_native(is_native)
            .with_is_final(is_final)
            .with_is_static(is_static)
            .with_is_const(qs.take_flag(ast::ItemQualifiers::CONST))
            .with_is_callback(qs.take_flag(ast::ItemQualifiers::CALLBACK))
            .with_is_unimplemented(func.body.is_none() && !is_native && !is_final && !is_static);

        reject_unused_qualifiers(qs, span, self.reporter);

        if parent_flags.is_struct() && !flags.is_static() {
            self.reporter
                .report(Diagnostic::NonStaticStructMethod(span));
        }

        if !parent_flags.is_native() && flags.is_native() {
            self.reporter
                .report(Diagnostic::NativeMemberOfScriptedType(span));
        }

        flags
    }

    pub(super) fn process_field_flags(
        &mut self,
        mut qs: ast::ItemQualifiers,
        parent_flags: AggregateFlags,
        typ: &Type<'ctx>,
        span: Span,
    ) -> FieldFlags {
        fn can_be_persisted(app: &TypeApp<'_>) -> bool {
            match (app.id(), app.args()) {
                (_, args) if !args.is_empty() => args
                    .iter()
                    .all(|arg| matches!(arg, Type::Data(app) if can_be_persisted(app))),
                (id, _) => id != predef::STRING && id != predef::VARIANT && id != predef::RES_REF,
            }
        }

        let flags = FieldFlags::default()
            .with_is_native(qs.take_flag(ast::ItemQualifiers::NATIVE))
            .with_is_const(qs.take_flag(ast::ItemQualifiers::CONST))
            .with_is_editable(qs.take_flag(ast::ItemQualifiers::EDITABLE))
            .with_is_instance_editable(qs.take_flag(ast::ItemQualifiers::INSTANCE_EDITABLE))
            .with_is_inline(qs.take_flag(ast::ItemQualifiers::INLINE))
            .with_is_replicated(qs.take_flag(ast::ItemQualifiers::REPLICATED))
            .with_is_test_only(qs.take_flag(ast::ItemQualifiers::TEST_ONLY))
            .with_is_persistent(qs.take_flag(ast::ItemQualifiers::PERSISTENT));

        reject_unused_qualifiers(qs, span, self.reporter);

        if flags.is_persistent() && !matches!(typ, Type::Data(app) if can_be_persisted(app)) {
            self.reporter
                .report(Diagnostic::InvalidPersistentField(typ.clone().into(), span));
        }

        if !parent_flags.is_native() && flags.is_native() {
            self.reporter
                .report(Diagnostic::NativeMemberOfScriptedType(span));
        }

        flags
    }
}

pub(super) fn extract_static_forwarder<'ctx>(
    func_t: &FunctionType<'ctx>,
    parent_id: TypeId<'ctx>,
    flags: MethodFlags,
    doc: &[&'ctx str],
    span: Span,
) -> Option<Method<'ctx>> {
    if func_t.is_valid()
        && func_t.conversion().is_none()
        && flags.is_static()
        && func_t.type_params().is_empty()
        && let [fst, rem @ ..] = func_t.params()
        && (fst.type_() == &Type::nullary(parent_id)
            || fst.type_().strip_ref() == Some((RefType::Script, &Type::nullary(parent_id))))
    {
        let func_t = func_t.clone().with_params(rem);
        let flags = flags.with_is_static(false).with_is_static_forwarder(true);
        Some(Method::new(flags, func_t, None, doc, Some(span)))
    } else {
        None
    }
}
