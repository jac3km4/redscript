use std::collections::BTreeSet;

use hashbrown::HashSet;
use redscript_community_ast::{self as ast, Item, ItemQualifiers as Q, SourceItemDecl, Span};
use redscript_compiler_frontend::{
    FunctionType, LoweredCompilationUnit, Symbols, Type, TypeSchema, ir, predef,
};

use crate::body::Body;
use crate::names::TargetNamePlan;
use crate::{
    DeclarationPath, ResolvedDeclaration as R, Result, SourceMapping, TranspileInput,
    TranspiledModule, error, target,
};

pub fn emit<'ctx>(
    module: &TranspileInput<'_, 'ctx>,
    unit: &LoweredCompilationUnit<'ctx>,
    symbols: &Symbols<'ctx>,
    symbol_names: &HashSet<String>,
    target_modules: &HashSet<String>,
    plan: &TargetNamePlan,
) -> Result<TranspiledModule> {
    let mut emitter = Emitter {
        module,
        unit,
        symbols,
        symbol_names,
        target_modules,
        plan,
        output: TranspiledModule {
            text: String::new(),
            mappings: Vec::new(),
        },
        used: HashSet::new(),
        depth: 0,
    };
    if let Some(path) = &module.source.path {
        emitter.output.text.push_str(&format!(
            "@module {}\n\n",
            target::string(target::path(&path.segments.join("."))?)?
        ));
    }
    let mut saw_declaration = false;
    for (i, (decl, span)) in module.source.items.iter().enumerate() {
        if matches!(decl.item, Item::Import(_)) {
            if saw_declaration {
                return Err(error(
                    "imports must precede source declarations",
                    Some(*span),
                ));
            }
        } else {
            saw_declaration = true;
        }
        if i > 0 && separates_declarations(&module.source.items[i - 1].0, decl) {
            emitter.output.text.push('\n');
        }
        emitter.decl(decl, *span, vec![i], false)?;
    }
    if emitter.used.len() != module.bindings.len() {
        return Err(error(
            "unused declaration binding (wrong structural path)",
            None,
        ));
    }
    Ok(emitter.output)
}

type FunctionBinding<'a, 'ctx> = (
    &'ctx str,
    &'a FunctionType<'ctx>,
    Option<&'a redscript_compiler_frontend::LoweredFunction<'ctx>>,
    bool,
    Option<redscript_compiler_frontend::MethodId<'ctx>>,
);

struct Emitter<'a, 'ctx> {
    module: &'a TranspileInput<'a, 'ctx>,
    unit: &'a LoweredCompilationUnit<'ctx>,
    symbols: &'a Symbols<'ctx>,
    symbol_names: &'a HashSet<String>,
    target_modules: &'a HashSet<String>,
    plan: &'a TargetNamePlan,
    output: TranspiledModule,
    used: HashSet<DeclarationPath>,
    depth: usize,
}

impl<'a, 'ctx> Emitter<'a, 'ctx> {
    fn type_text(&self, typ: &Type<'ctx>) -> Result<String> {
        target::typ_planned(typ, self.symbols, Some(self.plan))
    }

    fn decl(
        &mut self,
        decl: &SourceItemDecl<'ctx>,
        span: Span,
        indices: Vec<usize>,
        member: bool,
    ) -> Result<()> {
        let path = DeclarationPath(indices);
        let start = self.output.text.len();
        let result = self.decl_inner(decl, span, &path, member);
        if result.is_ok() {
            self.output.mappings.push(SourceMapping {
                generated: start..self.output.text.len(),
                source: span,
            });
        }
        result.map_err(|mut e| {
            if e.span.is_none() {
                e.span = Some(span);
            }
            if e.declaration.is_none() {
                e.declaration = Some(path);
            }
            e
        })
    }

    fn decl_inner(
        &mut self,
        decl: &SourceItemDecl<'ctx>,
        span: Span,
        path: &DeclarationPath,
        member: bool,
    ) -> Result<()> {
        if let Item::Import(import) = &decl.item {
            if member
                || !decl.annotations.is_empty()
                || !decl.qualifiers.is_empty()
                || decl.visibility.is_some()
            {
                return Err(error(
                    "imports cannot have annotations, modifiers, or visibility",
                    None,
                ));
            }
            for name in self.import_paths(import)? {
                self.output
                    .text
                    .push_str(&format!("@using {}\n", target::string(&name)?));
            }
            return Ok(());
        }
        let resolved = *self.module.bindings.get(path).ok_or_else(|| error("missing explicit declaration binding; inactive/ambiguous declarations cannot use span guessing", None))?;
        self.used.insert(path.clone());

        self.validate_binding(decl, path, resolved, member)?;
        if decl.qualifiers.intersects(
            Q::EDITABLE | Q::INSTANCE_EDITABLE | Q::INLINE | Q::REPLICATED | Q::TEST_ONLY,
        ) {
            return Err(error(
                "editable, instanceeditable, inlined, replicated and testonly modifiers are not supported by the transpiler",
                Some(span),
            ));
        }
        let pad = "    ".repeat(self.depth);
        self.metadata(decl)?;
        if let Item::Function(function) = &decl.item
            && let Some(label) = &function.properties.profile
        {
            self.output
                .text
                .push_str(&format!("{pad}[profile = {}]\n", target::string(label)?));
        }
        self.output.text.push_str(&pad);
        let patch = decl.annotations.iter().any(|(a, _)| {
            matches!(
                a.name,
                "addField" | "addMethod" | "wrapMethod" | "replaceMethod"
            )
        });
        let callback = decl.qualifiers.contains(Q::CALLBACK);
        // Official REDmod accepts visibility on members, not free functions or enums.
        if !patch
            && !callback
            && (member || !matches!(decl.item, Item::Function(_) | Item::Enum(_)))
            && let Some(vis) = decl.visibility
        {
            self.output.text.push_str(match vis {
                ast::Visibility::Public => "public ",
                ast::Visibility::Private => "private ",
                ast::Visibility::Protected => "protected ",
            });
        }
        for (flag, text) in [
            (Q::ABSTRACT, "abstract "),
            (Q::CONST, "const "),
            (Q::EXEC, "exec "),
            (Q::FINAL, "final "),
            (Q::IMPORT_ONLY, "importonly "),
            (Q::NATIVE, "import "),
            (Q::PERSISTENT, "persistent "),
            (Q::QUEST, "quest "),
            (Q::STATIC, "static "),
        ] {
            if decl.qualifiers.contains(flag) {
                self.output.text.push_str(text);
            }
        }
        match &decl.item {
            Item::Class(source) | Item::Struct(source) => {
                let R::Type(id) = resolved else {
                    return Err(error("class binding must identify a resolved type", None));
                };
                if id.simple_name() != source.name.0 {
                    return Err(error("type binding name mismatch", None));
                }
                let def = self
                    .symbols
                    .get_type(id)
                    .ok_or_else(|| error("missing bound type", None))?;
                let agg = def
                    .schema()
                    .as_aggregate()
                    .ok_or_else(|| error("bound type is not an aggregate", None))?;
                if !source.type_params.is_empty() || !def.params().is_empty() {
                    return Err(error(
                        "custom generic declarations are not supported; use concrete parameter and field types",
                        None,
                    ));
                }
                target::typ_planned(&Type::nullary(id), self.symbols, Some(self.plan))?;
                self.output
                    .text
                    .push_str(if matches!(decl.item, Item::Struct(_)) {
                        "struct "
                    } else {
                        "class "
                    });
                self.output.text.push_str(target::ident(source.name.0)?);
                if let Some(base) = agg.base() {
                    self.output.text.push_str(&format!(
                        " extends {}",
                        self.type_text(&base.clone().into_type())?
                    ));
                }
                self.output.text.push_str(" {\n");
                self.depth += 1;
                for (i, (item, span)) in source.items.iter().enumerate() {
                    if i > 0 && separates_declarations(&source.items[i - 1].0, item) {
                        self.output.text.push('\n');
                    }
                    let mut indices = path.0.clone();
                    indices.push(i);
                    self.decl(item, *span, indices, true)?;
                }
                self.depth -= 1;
                self.output.text.push_str(&format!("{pad}}}\n"));
            }
            Item::Enum(source) => {
                let R::Type(id) = resolved else {
                    return Err(error("enum binding must identify a type", None));
                };
                let def = self
                    .symbols
                    .get_type(id)
                    .ok_or_else(|| error("missing enum type", None))?;
                let TypeSchema::Enum(enm) = def.schema() else {
                    return Err(error("enum binding kind mismatch", None));
                };
                if id.simple_name() != source.name.0 {
                    return Err(error("enum binding name mismatch", None));
                }
                self.output
                    .text
                    .push_str(&format!("enum {}", target::ident(source.name.0)?));
                if let Some(storage) = enm.storage() {
                    self.output.text.push_str(&format!(": {}", storage.name()));
                }
                self.output.text.push_str(" {\n");
                for (variant, _) in &source.variants {
                    let value = enm
                        .variants()
                        .find(|(name, _)| *name == variant.name)
                        .map(|(_, value)| value)
                        .ok_or_else(|| error("missing resolved enum variant", None))?;
                    if value == i64::MIN
                        || (enm.storage().is_none() && i32::try_from(value).is_err())
                    {
                        return Err(error(
                            "enum declaration literal outside verified target range",
                            None,
                        ));
                    }
                    self.output.text.push_str(&format!(
                        "{pad}    {} = {value},\n",
                        target::ident(variant.name)?
                    ));
                }
                self.output.text.push_str(&format!("{pad}}}\n"));
            }
            Item::Let(source) => {
                let R::Field(id) = resolved else {
                    return Err(error("field binding must identify a field", None));
                };
                let (name, def) = self
                    .symbols
                    .get_field(id)
                    .ok_or_else(|| error("missing bound field", None))?;
                if name != source.name.0 {
                    return Err(error("field binding name mismatch", None));
                }
                if patch {
                    self.validate_patch(id.parent())?;
                }
                self.output.text.push_str(&format!(
                    "var {}: {}",
                    target::ident(name)?,
                    self.type_text(def.type_())?
                ));
                if source.default.is_some() {
                    let value = self
                        .unit
                        .classes
                        .get(&id.parent())
                        .and_then(|c| c.fields.get(&id.index()))
                        .or_else(|| self.unit.added_fields.get(&id).and_then(|v| v.as_deref()))
                        .ok_or_else(|| {
                            error("field initializer has no retained typed constant", None)
                        })?;
                    // Native field defaults have a literal-only grammar: casts,
                    // arithmetic and other expression forms are rejected.
                    let value =
                        target::field_default_literal(value, self.symbols, Some(self.plan))?;
                    self.output.text.push_str(&format!(" = {value}"));
                }
                self.output.text.push_str(";\n");
            }
            Item::Function(source) => {
                crate::const_locals::check_const_locals(source)?;
                if !source.type_params.is_empty() {
                    return Err(error(
                        "custom generic declarations are not supported; use concrete parameter and field types",
                        None,
                    ));
                }
                let (name, signature, body, override_, wrapper) = self.function(resolved)?;
                if name != source.name.0 {
                    return Err(error("function binding name mismatch", None));
                }
                if override_ && !member {
                    return Err(error("override binding outside class", None));
                }
                if let R::AddedMethod(id) | R::Replacement(id) | R::Wrapper(id, _) = resolved {
                    self.validate_patch(id.parent())?;
                }
                if !signature.type_params().is_empty() {
                    return Err(error(
                        "custom generic declarations are not supported; use concrete parameter and field types",
                        None,
                    ));
                }
                if callback && !member && !patch {
                    return Err(error("callbacks must be declared inside a class", None));
                }
                if callback
                    && (*signature.return_type() != Type::nullary(predef::BOOL)
                        || signature.is_const_return())
                {
                    return Err(error(
                        "callbacks must return Bool without const; Void callbacks are not supported",
                        Some(span),
                    ));
                }
                let parent_members: HashSet<&str> = match resolved {
                    R::Method(id) | R::AddedMethod(id) | R::Replacement(id) | R::Wrapper(id, _) => {
                        self.symbols
                            .get_type(id.parent())
                            .and_then(|def| def.schema().as_aggregate())
                            .map(|agg| agg.fields().iter().map(|f| f.name()).collect())
                            .unwrap_or_default()
                    }
                    _ => HashSet::new(),
                };
                let body = body
                    .map(|body| {
                        Body::new(
                            body,
                            self.symbols,
                            signature,
                            self.symbol_names,
                            &parent_members,
                            wrapper,
                        )
                        .map(|body| body.with_plan(self.plan))
                    })
                    .transpose()?;
                if override_ && !callback {
                    self.output.text.push_str("override ");
                }
                self.output
                    .text
                    .push_str(if callback { "event " } else { "function " });
                self.output.text.push_str(target::ident(name)?);
                self.output.text.push('(');
                for (i, param) in signature.params().iter().enumerate() {
                    if i > 0 {
                        self.output.text.push_str(", ");
                    }
                    let flags = param.flags();
                    if flags.is_optional() {
                        self.output.text.push_str("optional ");
                    }
                    if flags.is_out() {
                        self.output.text.push_str("out ");
                    }
                    if flags.is_const() {
                        self.output.text.push_str("const ");
                    }
                    if flags.is_short_circuit() {
                        self.output.text.push_str("skip ");
                    }
                    let local = ir::Local::Param(
                        u16::try_from(i).map_err(|_| error("too many parameters", None))?,
                    );
                    let name = if let Some(body) = &body {
                        body.local(local)?
                    } else {
                        target::ident(param.name())?
                    };
                    self.output
                        .text
                        .push_str(&format!("{name}: {}", self.type_text(param.type_())?));
                }
                self.output.text.push(')');
                if !callback {
                    self.output.text.push_str(&format!(
                        " -> {}{}",
                        if signature.is_const_return() {
                            "const "
                        } else {
                            ""
                        },
                        self.type_text(signature.return_type())?
                    ));
                }
                if source.body.is_some() != body.is_some() {
                    return Err(error(
                        "declaration/body binding mismatch (inactive variant or wrong identity)",
                        Some(span),
                    ));
                }
                if let Some(body) = body {
                    let (text, mappings) = body.emit_at(self.depth)?;
                    self.output.text.push(' ');
                    let offset = self.output.text.len();
                    self.output.text.push_str(&text);
                    self.output
                        .mappings
                        .extend(mappings.into_iter().map(|m| SourceMapping {
                            generated: m.generated.start + offset..m.generated.end + offset,
                            source: m.source,
                        }));
                } else {
                    self.output.text.push_str(";\n");
                }
            }
            Item::Default(_) => {
                return Err(error(
                    "field default directives are not supported by the transpiler",
                    Some(span),
                ));
            }
            Item::Import(_) => unreachable!(),
        }
        Ok(())
    }

    fn import_paths(&self, import: &ast::Import<'ctx>) -> Result<Vec<String>> {
        let (module, selected) = match import {
            ast::Import::All(path) => {
                let name = path.segments.join(".");
                target::path(&name)?;
                return Ok(vec![name]);
            }
            ast::Import::Exact(path) => {
                let Some((name, module)) = path.segments.split_last() else {
                    return Err(error("empty exact import", None));
                };
                (module, BTreeSet::from([*name]))
            }
            ast::Import::Select(path, names) => {
                (&path.segments[..], names.iter().copied().collect())
            }
        };
        let name = module.join(".");
        target::path(&name)?;
        for selected in &selected {
            target::ident(selected)?;
        }
        if selected.is_empty() {
            return Err(error("empty select import", None));
        }
        // Native @using accepts a full symbol path and imports its overload
        // family without exposing the rest of the module. Do not replace it
        // with a module-level @using, even though typed IR uses qualified names.
        let mut paths = Vec::new();
        for selected in selected {
            let full = format!("{name}.{selected}");
            // The same @using also exposes a module with this exact path.
            // A symbol/module prefix overlap would silently widen the import.
            if self.target_modules.contains(&full) {
                return Err(error(
                    format!(
                        "exact/select import `{full}` overlaps a module and would widen target scope"
                    ),
                    None,
                ));
            }
            paths.push(full);
        }
        Ok(paths)
    }

    fn validate_binding(
        &self,
        decl: &SourceItemDecl<'ctx>,
        path: &DeclarationPath,
        resolved: R<'ctx>,
        member: bool,
    ) -> Result<()> {
        let mut patches = decl.annotations.iter().filter(|(a, _)| {
            matches!(
                a.name,
                "addField" | "addMethod" | "replaceMethod" | "wrapMethod"
            )
        });
        let patch = patches.next();
        if patches.next().is_some() {
            return Err(error(
                "use only one of @addField, @addMethod, @wrapMethod, or @replaceMethod per declaration",
                None,
            ));
        }
        let expected = match resolved {
            R::AddedMethod(id) => Some(("addMethod", id.parent())),
            R::Replacement(id) => Some(("replaceMethod", id.parent())),
            R::Wrapper(id, _) => Some(("wrapMethod", id.parent())),
            R::Field(id) if !member => Some(("addField", id.parent())),
            _ => None,
        };
        match (expected, patch) {
            (Some((kind, parent)), Some((annotation, _))) if annotation.name == kind && !member => {
                let [(ast::Expr::Ident(name), _)] = &annotation.args[..] else {
                    return Err(error(
                        "patch annotations require one class name, for example @addMethod(PlayerPuppet)",
                        None,
                    ));
                };
                if *name != parent.simple_name() && *name != parent.as_str() {
                    return Err(error("patch annotation and resolved parent disagree", None));
                }
            }
            (None, None) => {}
            _ => {
                return Err(error(
                    "patch annotation and resolved binding kind disagree",
                    None,
                ));
            }
        }
        if member {
            let parent_path = DeclarationPath(path.0[..path.0.len() - 1].to_vec());
            let Some(R::Type(parent)) = self.module.bindings.get(&parent_path) else {
                return Err(error("member has no containing resolved type", None));
            };
            let actual = match resolved {
                R::Field(id) => id.parent(),
                R::Method(id) => id.parent(),
                _ => return Err(error("invalid member binding kind", None)),
            };
            if *parent != actual {
                return Err(error("member binding belongs to a different class", None));
            }
        } else if matches!(resolved, R::Method(_)) {
            return Err(error("ordinary method binding outside a class", None));
        }
        Ok(())
    }

    fn validate_patch(&self, parent: redscript_compiler_frontend::TypeId<'ctx>) -> Result<()> {
        let agg = self
            .symbols
            .get_type(parent)
            .and_then(|d| d.schema().as_aggregate())
            .ok_or_else(|| error("patch target is not an aggregate", None))?;
        if agg.flags().is_import_only() {
            return Err(error(
                "cannot add, wrap, or replace members of an importonly class",
                None,
            ));
        }
        if self.unit.classes.contains_key(&parent) {
            return Err(error(
                "cannot patch a class declared in these sources; edit its declaration instead",
                None,
            ));
        }
        Ok(())
    }

    fn function(&self, resolved: R<'ctx>) -> Result<FunctionBinding<'a, 'ctx>> {
        if let R::Function(id) = resolved {
            let (name, def) = self
                .symbols
                .get_free_function(id)
                .ok_or_else(|| error("missing bound function", None))?;
            // A declaration name is unqualified; calls retain the resolved full path.
            return Ok((
                name.as_single_component()
                    .unwrap_or_else(|| name.into_iter().last().unwrap_or("")),
                def.type_(),
                self.unit.functions.get(&id),
                false,
                None,
            ));
        }
        let id = match resolved {
            R::Method(id) | R::AddedMethod(id) | R::Replacement(id) | R::Wrapper(id, _) => id,
            _ => return Err(error("function binding kind mismatch", None)),
        };
        let (name, def) = self
            .symbols
            .get_method(id)
            .ok_or_else(|| error("missing bound method", None))?;
        let body = match resolved {
            R::Method(_) => self
                .unit
                .classes
                .get(&id.parent())
                .and_then(|c| c.methods.get(&id.index())),
            R::AddedMethod(_) => self.unit.added_methods.get(&id).and_then(Option::as_ref),
            R::Replacement(_) => self.unit.method_replacements.get(&id),
            R::Wrapper(_, i) => self.unit.method_wrappers.get(&id).and_then(|v| v.get(i)),
            _ => unreachable!(),
        };
        Ok((
            name,
            def.type_(),
            body,
            matches!(resolved, R::Method(_)) && def.overridden().is_some(),
            matches!(resolved, R::Wrapper(..)).then_some(id),
        ))
    }

    fn metadata(&mut self, decl: &SourceItemDecl<'ctx>) -> Result<()> {
        let pad = "    ".repeat(self.depth);
        for doc in &decl.doc {
            if !doc.starts_with("///") || doc.contains(['\n', '\r']) {
                return Err(error("invalid documentation comment", None));
            }
            self.output.text.push_str(&pad);
            self.output.text.push_str(doc);
            self.output.text.push('\n');
        }
        for (a, span) in &decl.annotations {
            if a.name == "profile"
                && matches!(decl.item, Item::Function(_))
                && let [(ast::Expr::Constant(ast::Constant::String(label)), _)] = &*a.args
            {
                self.output
                    .text
                    .push_str(&format!("{pad}[profile = {}]\n", target::string(label)?));
                continue;
            }
            if a.name == "mixedRef" {
                return Err(error(
                    "mixedRef types are not supported by the transpiler",
                    Some(*span),
                ));
            }
            if !matches!(
                a.name,
                "if" | "runtimeProperty"
                    | "addField"
                    | "addMethod"
                    | "replaceMethod"
                    | "wrapMethod"
            ) {
                return Err(error(
                    format!("annotation @{} is not supported by the transpiler", a.name),
                    Some(*span),
                ));
            }
            self.output.text.push_str(&format!(
                "{pad}@{}({})\n",
                a.name,
                a.args
                    .iter()
                    .map(|(e, _)| metadata_expr(e))
                    .collect::<Result<Vec<_>>>()?
                    .join(", ")
            ));
        }
        Ok(())
    }
}

fn separates_declarations(previous: &SourceItemDecl<'_>, next: &SourceItemDecl<'_>) -> bool {
    !matches!(
        (&previous.item, &next.item),
        (Item::Import(_), Item::Import(_)) | (Item::Let(_), Item::Let(_))
    )
}

fn metadata_expr(expr: &ast::SourceExpr<'_>) -> Result<String> {
    match expr {
        ast::Expr::Ident(name) => target::path(name).map(str::to_owned),
        ast::Expr::Constant(ast::Constant::String(s)) => Ok(target::string(s)?.to_string()),
        ast::Expr::Constant(ast::Constant::Bool(v)) => Ok(v.to_string()),
        ast::Expr::UnOp {
            op: ast::UnOp::Not,
            expr,
        } => Ok(format!("!{}", metadata_expr(&expr.0)?)),
        ast::Expr::Call {
            expr,
            type_args,
            args,
        } if type_args.is_empty() => Ok(format!(
            "{}({})",
            metadata_expr(&expr.0)?,
            args.iter()
                .map(|(e, _)| metadata_expr(e))
                .collect::<Result<Vec<_>>>()?
                .join(", ")
        )),
        _ => Err(error(
            "annotation arguments must be supported literal values or names",
            None,
        )),
    }
}
