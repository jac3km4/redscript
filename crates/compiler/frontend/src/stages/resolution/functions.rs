use super::*;

impl<'scope, 'ctx> NameResolution<'scope, 'ctx> {
    pub(super) fn process_free_function<'a>(
        &mut self,
        ParsedFunction {
            index,
            file,
            path,
            meta,
            mut function,
            annotation,
        }: ParsedFunction<'ctx>,
        types: &TypeEnv<'a, 'ctx>,
        declarations: &mut Vec<(ast::FileId, DeclarationPath, ResolvedDeclaration<'ctx>)>,
        variants: &mut Vec<FreeFunctionIndex>,
    ) -> Option<FuncItemKind<'a, 'ctx>> {
        let (name, name_span) = function.name;
        let param_names = function.param_names().collect::<Box<[_]>>();
        let span = meta.span;

        let mut annotations = meta.annotations;

        // `@acceptStaticArrays` is only meaningful on an `@intrinsic` (which is
        // itself restricted to the boot library). `@profile` is only consumed
        // by the monomorphizer for functions with bodies, so declarations that
        // cannot carry one must not swallow it. Patch declarations still claim
        // `@acceptStaticArrays` so the conflict is reported instead of the
        // annotation being called misplaced.
        let accepts_static_arrays_context = annotation.is_some();
        let profile_supported = function.body.is_some()
            && !meta.qualifiers.contains(ast::ItemQualifiers::NATIVE)
            && !matches!(annotation, Some(FunctionAnnotation::Intrinsic(_)));
        annotations.reject_unmatched(
            |ann, _| {
                (accepts_static_arrays_context && ann.name == annotation::ACCEPT_STATIC_ARRAYS)
                    || (profile_supported && ann.name == annotation::PROFILE)
            },
            self.reporter,
        );

        let is_intrinsic = matches!(annotation, Some(FunctionAnnotation::Intrinsic(_)));
        let mut accept_static_arrays = false;
        let mut accept_static_arrays_span = None;
        let mut profile_seen = false;
        for (ann, ann_span) in annotations.into_vec() {
            match ann.name {
                annotation::ACCEPT_STATIC_ARRAYS => {
                    if !is_intrinsic {
                        // A patch declaration can never generate a variant.
                        self.reporter
                            .report(Diagnostic::IncompatibleAnnotations(ann_span));
                    } else if !ann.args.is_empty() {
                        self.reporter.report(Diagnostic::InvalidAnnotationUsage(
                            AnnotationUsage::AcceptStaticArrays,
                            ann_span,
                        ));
                    } else if accept_static_arrays {
                        self.reporter.report(Diagnostic::DuplicateAnnotation(
                            annotation::ACCEPT_STATIC_ARRAYS,
                            ann_span,
                        ));
                    } else {
                        accept_static_arrays = true;
                        accept_static_arrays_span = Some(ann_span);
                    }
                }
                annotation::PROFILE => {
                    let [(ast::Expr::Constant(ast::Constant::String(label)), _)] = &ann.args[..]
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
                        function.properties.profile = Some(label.clone());
                        profile_seen = true;
                    }
                }
                _ => unreachable!(),
            }
        }

        let (func_t, type_scope) = self.create_function_env(&function, types);

        // `@addMethod` consumes the visibility when it builds the added method,
        // and patches are checked against their resolved target.
        let visibility_consumed = matches!(
            &annotation,
            Some(
                FunctionAnnotation::Add(_)
                    | FunctionAnnotation::Replace(_)
                    | FunctionAnnotation::Wrap(_)
            )
        );
        if !visibility_consumed && matches!(meta.visibility, Some(ast::Visibility::Protected)) {
            self.reporter.report(Diagnostic::UnusedVisibility(
                Visibility::Protected,
                name_span,
            ));
        }

        if annotation.is_some() && func_t.conversion().is_some() {
            self.reporter.report(Diagnostic::UnexpectedItem(
                "conversion declarations must be free functions",
                name_span,
            ));
        }

        let mut intrinsic: Option<ir::Intrinsic> = None;
        let mut replaced: Option<MethodId<'ctx>> = None;
        let mut wrapped: Option<MethodId<'ctx>> = None;

        match &annotation {
            &Some(FunctionAnnotation::Intrinsic(i)) => {
                intrinsic = Some(i);
            }
            Some(ann @ FunctionAnnotation::Replace(class)) => {
                let target = self.resolve_existing_annotated_method(
                    function.name,
                    *class,
                    &meta.qualifiers,
                    &func_t,
                    ann,
                    types,
                )?;
                if self.symbols[target].flags().is_native() {
                    self.reporter.report(Diagnostic::NativeMethodAnnotation(
                        FunctionAnnotation::Replace(*class),
                        class.1,
                    ));
                    return None;
                }
                if patch_has_ignored_modifiers(&func_t, self.symbols[target].type_()) {
                    self.reporter
                        .report(Diagnostic::IgnoredPatchModifiers(name_span));
                }
                self.check_patch_declaration(meta.qualifiers, meta.visibility, target, name_span);
                replaced = Some(target);
            }
            &Some(FunctionAnnotation::Add((cls_name, cls_span))) => {
                let cls_id = self.resolve_annotated_type(cls_name, types, cls_span)?;

                if !func_t.type_params().is_empty() {
                    self.reporter
                        .report(Diagnostic::GenericMethodAnnotation(name_span));
                }

                let base = self
                    .symbols
                    .query_methods_by_name(cls_id, name)
                    .find(|entry| {
                        func_t.is_valid()
                            && entry.func().type_().is_valid()
                            && entry.func().type_().param_types().eq(func_t.param_types())
                            && entry.func().type_().return_type() == func_t.return_type()
                    });
                let base = base.as_ref().map(FunctionEntry::key).copied();

                if base.is_some_and(|base| base.parent() == cls_id) {
                    self.reporter
                        .report(Diagnostic::DuplicateMethodAnnotation(name_span));
                    return None;
                }

                let TypeSchema::Aggregate(agg) = self.symbols[cls_id].schema() else {
                    self.reporter
                        .report(Diagnostic::InvalidAnnotationType(cls_name, cls_span));
                    return None;
                };

                let parent_flags = agg.flags();
                if agg.is_user_defined() {
                    self.reporter
                        .report(Diagnostic::UserSymbolAnnotation(name_span));
                }
                let qs = meta.qualifiers;
                let visibility = meta
                    .visibility
                    .map_or(Visibility::Private, convert_visibility);
                let flags = self
                    .process_method_flags(qs, &function, parent_flags, name_span)
                    .with_visibility(visibility)
                    .with_has_implicit_visibility(meta.visibility.is_none());

                if function.body.is_none() && !flags.is_native() {
                    self.reporter
                        .report(Diagnostic::MissingFunctionBody(name_span));
                    return None;
                };

                let forwarder =
                    extract_static_forwarder(&func_t, cls_id, flags, &meta.doc, name_span);
                let member = Method::new(flags, func_t, base, meta.doc.clone(), Some(name_span));
                let methods = self.symbols[cls_id]
                    .schema_mut()
                    .as_aggregate_mut()
                    .unwrap()
                    .methods_mut();
                let func_idx = methods.add(name, member);
                let method_id = MethodId::new(cls_id, func_idx);
                if let Some(forwarder) = forwarder {
                    methods.add(name, forwarder.with_forwarded_static_method(method_id));
                }

                let item = FuncItem::new(
                    method_id,
                    span,
                    name_span,
                    param_names,
                    function.body,
                    type_scope,
                )
                .with_declaration(file, path);
                return Some(FuncItemKind::AddMethod(item));
            }
            Some(ann @ FunctionAnnotation::Wrap(class)) => {
                let target = self.resolve_existing_annotated_method(
                    function.name,
                    *class,
                    &meta.qualifiers,
                    &func_t,
                    ann,
                    types,
                )?;
                if self.symbols[target].flags().is_native() {
                    self.reporter.report(Diagnostic::NativeMethodAnnotation(
                        FunctionAnnotation::Wrap(*class),
                        class.1,
                    ));
                    return None;
                }
                if patch_has_ignored_modifiers(&func_t, self.symbols[target].type_()) {
                    self.reporter
                        .report(Diagnostic::IgnoredPatchModifiers(name_span));
                }
                self.check_patch_declaration(meta.qualifiers, meta.visibility, target, name_span);
                wrapped = Some(target);
            }
            _ => {}
        }

        let mut qs = meta.qualifiers;
        // Build the static-array variant while the original signature is still
        // owned here; it is added as an overload after the primary function.
        let static_variant = accept_static_arrays
            .then(|| static_array_variant(&func_t))
            .flatten();
        if accept_static_arrays
            && static_variant.is_none()
            && let Some(ann_span) = accept_static_arrays_span
        {
            // The annotation only applies to signatures with an array parameter.
            self.reporter.report(Diagnostic::UnknownAnnotation(
                annotation::ACCEPT_STATIC_ARRAYS,
                ann_span,
            ));
        }
        let (free_func, body) = match (function.body, intrinsic, replaced, wrapped) {
            (None, Some(intrinsic), None, None) => {
                let intrinsic = FreeFunction::new_intrinsic(
                    func_t,
                    intrinsic,
                    meta.doc.clone(),
                    Some(name_span),
                );
                (intrinsic, None)
            }
            (body, None, None, None)
                if (body.is_some() && !qs.contains(ast::ItemQualifiers::NATIVE))
                    || (body.is_none() && qs.contains(ast::ItemQualifiers::NATIVE)) =>
            {
                let is_cast = name == ident::CAST && func_t.params().len() == 1;
                let is_operator = BinOp::from_name(name).is_some()
                    || UnOp::from_name(name).is_some()
                    || name == "OperatorArray";
                let flags = FreeFunctionFlags::default()
                    .with_is_exec(qs.take_flag(ast::ItemQualifiers::EXEC))
                    .with_is_native(qs.take_flag(ast::ItemQualifiers::NATIVE))
                    .with_is_cast(is_cast)
                    .with_is_operator(is_operator);
                let func = FreeFunction::new(flags, func_t, meta.doc.clone(), Some(name_span));
                (func, body)
            }
            (Some(body), None, Some(replaced), None) => {
                let func = FuncItem::new(replaced, span, name_span, param_names, body, type_scope)
                    .with_properties(func_t.properties().clone())
                    .with_declaration(file, path);
                return Some(FuncItemKind::ReplaceMethod(func));
            }
            (Some(body), None, None, Some(wrapped)) => {
                let func = FuncItem::new(wrapped, span, name_span, param_names, body, type_scope)
                    .with_properties(func_t.properties().clone())
                    .with_declaration(file, path);
                return Some(FuncItemKind::WrapMethod(func));
            }
            (Some(_), _, _, _) => {
                self.reporter
                    .report(Diagnostic::UnexpectedFunctionBody(name_span));
                return None;
            }
            (None, _, _, _) => {
                self.reporter
                    .report(Diagnostic::MissingFunctionBody(name_span));
                return None;
            }
        };

        if !qs.is_empty() {
            self.reporter
                .report(Diagnostic::UnusedItemQualifiers(qs, name_span));
        }

        let index = index.expect("free functions are registered before lowering");
        self.symbols.set_free_function(index, free_func);
        // `@acceptStaticArrays` duplicates the intrinsic as an overload whose
        // array parameters take a reified length. Fixed-size arrays select this
        // variant; `array<T>` keeps selecting the original overload. Boot is the
        // only place `@intrinsic` is allowed, so the variant is root-level and
        // public like its primary declaration.
        if let (Some(variant_t), Some(intrinsic)) = (static_variant, intrinsic) {
            let variant =
                FreeFunction::new_intrinsic(variant_t, intrinsic, meta.doc, Some(name_span));
            let qualified_path: QualifiedName<'ctx> = std::iter::once(name).collect();
            let variant_index = self
                .symbols
                .add_free_function(qualified_path.clone(), variant);
            variants.push(variant_index);
            let res = self
                .module_map
                .add_function(qualified_path, variant_index, true)
                .map_err(|_| Diagnostic::NameRedefinition(name, name_span));
            self.reporter.unwrap_err(res);
        }
        if let Some(body) = body {
            Some(FuncItemKind::FreeFunction(
                FuncItem::new(index, span, name_span, param_names, body, type_scope)
                    .with_declaration(file, path),
            ))
        } else {
            // Bodyless free functions (`native func`, `@intrinsic`) produce no
            // lowered item, so record their binding here directly.
            declarations.push((file, path, ResolvedDeclaration::Function(index)));
            None
        }
    }

    pub(super) fn process_free_field<'a>(
        &mut self,
        ParsedLet {
            file,
            path,
            meta,
            let_: field,
        }: ParsedLet<'ctx>,
        types: &TypeEnv<'a, 'ctx>,
        declarations: &mut Vec<(ast::FileId, DeclarationPath, ResolvedDeclaration<'ctx>)>,
    ) -> Option<FieldItem<'ctx, FieldId<'ctx>>> {
        let doc = meta.doc;
        let (name, name_span) = field.name;

        let mut annotations = meta.annotations;
        annotations.reject_unmatched(
            |ann, _| {
                matches!(
                    ann.name,
                    annotation::ADD_FIELD | annotation::RUNTIME_PROPERTY | annotation::HINT
                )
            },
            self.reporter,
        );
        let field_annotations = annotations.into_vec();

        let mut add_fields = Vec::new();
        let mut properties = Vec::new();
        let mut hint = None;
        let mut saw_add_field = false;
        for (ann, ann_span) in field_annotations {
            match (ann.name, &ann.args[..]) {
                (annotation::ADD_FIELD, [(ast::Expr::Ident(type_name), type_span)]) => {
                    if saw_add_field {
                        self.reporter.report(Diagnostic::DuplicateAnnotation(
                            annotation::ADD_FIELD,
                            ann_span,
                        ));
                    } else {
                        saw_add_field = true;
                        add_fields.push((*type_name, *type_span, ann_span));
                    }
                }
                (
                    annotation::RUNTIME_PROPERTY,
                    [
                        (ast::Expr::Constant(ast::Constant::String(key)), _),
                        (ast::Expr::Constant(ast::Constant::String(value)), _),
                    ],
                ) => properties.push((key.clone(), value.clone())),
                (annotation::HINT, [(ast::Expr::Constant(ast::Constant::String(value)), _)]) => {
                    if hint.replace(value.clone()).is_some() {
                        self.reporter
                            .report(Diagnostic::DuplicateAnnotation(annotation::HINT, ann_span));
                    }
                }
                (annotation::ADD_FIELD, _) => {
                    if saw_add_field {
                        self.reporter.report(Diagnostic::DuplicateAnnotation(
                            annotation::ADD_FIELD,
                            ann_span,
                        ));
                    } else {
                        saw_add_field = true;
                        self.reporter.report(Diagnostic::InvalidAnnotationUsage(
                            AnnotationUsage::AddField,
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

        let Some(&(type_name, type_span, _)) = add_fields.first() else {
            reject_unused_qualifiers(meta.qualifiers, name_span, self.reporter);
            // A rejected `@addField` already explains why the field is invalid;
            // adding the module-scope advice would be misleading and fatal.
            if !saw_add_field {
                self.reporter.report(Diagnostic::UnexpectedItem(
                    "fields cannot be declared at module scope",
                    name_span,
                ));
            }
            return None;
        };

        let Some((parent_t, agg)) = self.resolve_annotated_aggregate(type_name, types, type_span)
        else {
            reject_unused_qualifiers(meta.qualifiers, name_span, self.reporter);
            return None;
        };
        let flags = agg.flags();

        if agg.is_user_defined() {
            self.reporter
                .report(Diagnostic::UserSymbolAnnotation(name_span));
        }

        if flags.is_fully_defined() {
            self.reporter
                .report(Diagnostic::FullyDefinedNativeTypeFieldAddition(name_span));
        } else if flags.is_struct() && !flags.is_native() {
            self.reporter
                .report(Diagnostic::ScriptedStructFieldAddition(name_span));
        }

        let (typ, span) = field.typ.as_ref();
        let Some(typ) = self
            .reporter
            .unwrap_err(types.resolve(typ, &self.symbols, *span))
        else {
            reject_unused_qualifiers(meta.qualifiers, name_span, self.reporter);
            return None;
        };
        let visibility = meta
            .visibility
            .map_or(Visibility::Private, convert_visibility);
        let flags = self
            .process_field_flags(meta.qualifiers, flags, &typ, name_span)
            .with_visibility(visibility);

        let added_field = Field::new(flags, typ, properties, doc, Some(name_span)).with_hint(hint);

        let Ok(idx) = self.symbols[parent_t]
            .schema_mut()
            .as_aggregate_mut()
            .unwrap()
            .fields_mut()
            .add(name, added_field)
        else {
            self.reporter
                .report(Diagnostic::AddFieldConflict(name_span));
            return None;
        };
        let id = FieldId::new(parent_t, idx);
        // Record even valueless added fields; the transpiler still emits them.
        declarations.push((file, path, ResolvedDeclaration::Field(id)));

        Some(FieldItem::new(id, field.default))
    }

    pub(super) fn create_function_env<'a>(
        &mut self,
        func: &ast::SourceFunction<'ctx>,
        types: &TypeEnv<'_, 'ctx>,
    ) -> (FunctionType<'ctx>, TypeScope<'a, 'ctx>) {
        let mut invalid = false;
        for param in &func.type_params {
            if param.variance != ast::Variance::Invariant {
                invalid = true;
                let (_, span) = param.name;
                self.reporter.report(Diagnostic::NonDataVariance(span));
            }
        }

        let (types, vars) = self.create_scope_env(types, &func.type_params);

        invalid |= vars.len() != func.type_params.len();
        let params = func
            .params
            .iter()
            .map(|(param, span)| {
                let (typ, type_span) = param
                    .typ
                    .as_ref()
                    .expect("parameter type should always be present");
                let typ = self
                    .reporter
                    .unwrap_err(types.resolve(typ, &self.symbols, *type_span))
                    .unwrap_or_else(|| {
                        invalid = true;
                        Type::Nothing
                    });
                let qs = param.qualifiers;
                let flags = ParamFlags::default()
                    .with_is_short_circuit(qs.contains(ast::ParamQualifiers::SKIP))
                    .with_is_optional(qs.contains(ast::ParamQualifiers::OPTIONAL))
                    .with_is_out(qs.contains(ast::ParamQualifiers::OUT))
                    .with_is_const(qs.contains(ast::ParamQualifiers::CONST));
                Param::new(param.name, flags, typ, Some(*span))
            })
            .collect::<Vec<_>>();

        let return_t = match func.return_type.as_deref() {
            None => Type::nullary(predef::VOID),
            Some((ty, span)) => self
                .reporter
                .unwrap_err(types.resolve(ty, &self.symbols, *span))
                .unwrap_or_else(|| {
                    invalid = true;
                    Type::Nothing
                }),
        };

        let func_t = FunctionType::new(vars, params, return_t)
            .with_invalid_signature(invalid)
            .with_properties(func.properties.clone());

        let type_scope = types
            .pop_scope()
            .into_iter()
            .filter_map(|(k, v)| Some((k, v.force()?)))
            .collect();

        (func_t, type_scope)
    }

    pub(super) fn create_scope_env<'a>(
        &mut self,
        types: &'a TypeEnv<'a, 'ctx>,
        params: &'a [ast::SourceTypeParam<'ctx>],
    ) -> (TypeEnv<'a, 'ctx>, Box<[Shared<TypeParamVar<'ctx>>]>) {
        let mut types = types.introduce_scope();

        for param in params {
            let (name, name_span) = param.name;
            let typ = TypeRef::LazyVar(Shared::new(Lazy::new(Box::new(|(env, symbols)| {
                env.resolve_param(param, symbols).map(Shared::new)
            }))));
            if types.get(name).is_some() {
                self.reporter
                    .report(Diagnostic::NameRedefinition(name, name_span));
            }
            types.add(name, typ);
        }

        let vars = types
            .top()
            .iter()
            .zip(params)
            .filter_map(|((_, typ), param)| {
                let (_, span) = param.name;
                let TypeRef::LazyVar(lazy) = typ else {
                    unreachable!()
                };
                let res = lazy
                    .get((&types, &self.symbols))
                    .map_err(|_| LowerError::CyclicType(span))
                    .and_then(|res| res);
                self.reporter.unwrap_err(res)
            })
            .collect();

        (types, vars)
    }

    fn resolve_annotated_aggregate(
        &mut self,
        cls_name: &'ctx str,
        types: &TypeEnv<'_, 'ctx>,
        cls_span: Span,
    ) -> Option<(TypeId<'ctx>, &Aggregate<'ctx>)> {
        let cls_id = self.resolve_annotated_type(cls_name, types, cls_span)?;
        let TypeSchema::Aggregate(agg) = self.symbols[cls_id].schema() else {
            self.reporter
                .report(Diagnostic::InvalidAnnotationType(cls_name, cls_span));
            return None;
        };
        Some((cls_id, agg))
    }

    fn resolve_annotated_type(
        &mut self,
        cls_name: &'ctx str,
        types: &TypeEnv<'_, 'ctx>,
        cls_span: Span,
    ) -> Option<TypeId<'ctx>> {
        let target = types
            .get(cls_name)
            .ok_or(LowerError::UnresolvedType(cls_name, cls_span));
        let typ = self.reporter.unwrap_err(target)?;
        let &TypeRef::Id(id) = typ else {
            self.reporter
                .report(Diagnostic::InvalidAnnotationType(cls_name, cls_span));
            return None;
        };
        // Synthetic roots are compiler-provided and have no engine
        // representation, so they cannot carry added fields or methods.
        if self.symbols.is_synthetic_type(id) {
            self.reporter
                .report(Diagnostic::InvalidAnnotationType(cls_name, cls_span));
            return None;
        }
        Some(id)
    }

    fn resolve_existing_annotated_method(
        &mut self,
        (func_name, func_span): ast::Spanned<&'ctx str>,
        (cls_name, cls_span): ast::Spanned<&'ctx str>,
        qualifiers: &ast::ItemQualifiers,
        func_type: &FunctionType<'ctx>,
        annotation: &FunctionAnnotation<'ctx>,
        types: &TypeEnv<'_, 'ctx>,
    ) -> Option<MethodId<'ctx>> {
        if !func_type.is_valid() {
            return None;
        }
        let (cls_id, aggregate) = self.resolve_annotated_aggregate(cls_name, types, cls_span)?;
        let res = match Self::resolve_annotated_method(func_name, cls_id, aggregate, func_type) {
            Some(res) => Some(res),
            // Retry in case the user marked a cb method that returns Bool as Void.
            // This enables backward compatibility for some mods.
            None if qualifiers.contains(ast::ItemQualifiers::CALLBACK)
                && func_type.return_type() == &Type::nullary(predef::VOID) =>
            {
                let fallback = func_type
                    .clone()
                    .with_return_type(Type::nullary(predef::BOOL));
                Self::resolve_annotated_method(func_name, cls_id, aggregate, &fallback)
            }
            _ => None,
        };

        let Some((id, method)) = res else {
            self.reporter.report(Diagnostic::AnnotatedMethodNotFound(
                annotation.clone(),
                func_span,
            ));
            return None;
        };
        if method.is_user_defined() {
            self.reporter
                .report(Diagnostic::UserSymbolAnnotation(cls_span));
            return None;
        }
        Some(id)
    }

    fn resolve_annotated_method<'a>(
        func_name: &str,
        id: TypeId<'ctx>,
        agg: &'a Aggregate<'ctx>,
        func_type: &FunctionType<'ctx>,
    ) -> Option<(MethodId<'ctx>, &'a Method<'ctx>)> {
        let entry = agg.methods().by_name(func_name).find(|entry| {
            // Static forwarders synthesized for `Self`/`script_ref<Self>`
            // receivers are call sugar, not patchable declarations.
            !entry.func().flags().is_static_forwarder()
                && entry.func().type_().is_valid()
                && entry
                    .func()
                    .type_()
                    .param_types()
                    .eq(func_type.param_types())
                && entry.func().type_().return_type() == func_type.return_type()
        })?;
        Some((MethodId::new(id, *entry.key()), *entry.func()))
    }

    /// Reports qualifiers and visibility on a patch declaration that the target
    /// method does not already provide.
    ///
    /// Replacements and wrappers reuse the target method's flags, so a modifier
    /// the target has is honoured, while any other one is ignored. `cb` stays
    /// accepted: it is needed by the legacy `Void`-to-`Bool` callback lookup
    /// fallback and by REDmod `event` declarations.
    fn check_patch_declaration(
        &mut self,
        qualifiers: ast::ItemQualifiers,
        visibility: Option<ast::Visibility>,
        target: MethodId<'ctx>,
        span: Span,
    ) {
        let target_flags = self.symbols[target].flags();
        let mut qs = qualifiers;
        qs.take_flag(ast::ItemQualifiers::CALLBACK);
        if target_flags.is_static() {
            qs.take_flag(ast::ItemQualifiers::STATIC);
        }
        if target_flags.is_const() {
            qs.take_flag(ast::ItemQualifiers::CONST);
        }
        if target_flags.is_final() {
            qs.take_flag(ast::ItemQualifiers::FINAL);
        }
        reject_unused_qualifiers(qs, span, self.reporter);
        let target_visibility = self.symbols[target]
            .authored_visibility()
            .unwrap_or(target_flags.visibility());
        if let Some(visibility) = visibility
            && convert_visibility(visibility) != target_visibility
        {
            self.reporter.report(Diagnostic::UnusedVisibility(
                convert_visibility(visibility),
                span,
            ));
        }
    }
}

/// Checks whether a patch declaration authors parameter or return modifiers
/// that the target method does not have.
///
/// Such modifiers are ignored because lowering uses the target signature.
fn patch_has_ignored_modifiers(decl: &FunctionType<'_>, target: &FunctionType<'_>) -> bool {
    if decl.is_const_return() && !target.is_const_return() {
        return true;
    }
    decl.params()
        .iter()
        .zip(target.params())
        .any(|(decl, target)| {
            let decl = decl.flags();
            let target = target.flags();
            (decl.is_optional() && !target.is_optional())
                || (decl.is_out() && !target.is_out())
                || (decl.is_const() && !target.is_const())
                || (decl.is_short_circuit() && !target.is_short_circuit())
        })
}

/// Builds the `@acceptStaticArrays` variant of an intrinsic: each top-level
/// `array<T>` parameter becomes `static_array<T; N>` for a fresh trailing size
/// parameter `N`. Returns `None` when the signature has no array parameter.
fn static_array_variant<'ctx>(func_t: &FunctionType<'ctx>) -> Option<FunctionType<'ctx>> {
    let size_var: crate::Shared<TypeParamVar<'ctx>> =
        TypeParamVar::new("ArraySize", crate::Variance::Invariant, None, None).into();
    let size_ty = Type::Ctx(size_var.clone());
    let mut rewrote = false;
    let params = func_t
        .params()
        .iter()
        .map(|param| {
            let typ = match param.type_() {
                Type::Data(app) if app.id() == predef::ARRAY && app.args().len() == 1 => {
                    rewrote = true;
                    Type::app(
                        predef::STATIC_ARRAY,
                        [size_ty.clone(), app.args()[0].clone()],
                    )
                }
                other => other.clone(),
            };
            Param::new(param.name(), param.flags(), typ, param.span())
        })
        .collect::<Box<[_]>>();
    if !rewrote {
        return None;
    }
    // The size parameter is trailing so explicit user type arguments for the
    // element keep lining up.
    let type_params = func_t
        .type_params()
        .iter()
        .cloned()
        .chain(std::iter::once(size_var))
        .collect::<Box<[_]>>();
    Some(
        FunctionType::new(type_params, params, func_t.return_type().clone())
            .with_properties(func_t.properties().clone())
            .with_accepts_static_arrays(true),
    )
}
