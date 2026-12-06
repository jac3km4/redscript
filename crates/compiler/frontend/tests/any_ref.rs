use redscript_community_ast::SourceMap;
use redscript_compiler_api::SourceMapExt;
use redscript_compiler_frontend::{
    Aggregate, AggregateFlags, DiagnosticReporter, Symbols, Type, TypeApp, TypeDef, TypeInterner,
    TypeSchema, expr_type, infer_from_sources, ir, predef,
};

/// Analyzes `source` against symbols that model the engine hierarchy: a native
/// `CResource` deriving from `ISerializable` but *not* from `IScriptable`.
fn diagnostic_codes(source: &str) -> Vec<String> {
    let sources = SourceMap::new();
    sources.populate_boot_lib();
    sources.push_back("any_ref.reds", source);
    let interner = TypeInterner::default();

    let mut symbols = Symbols::with_default_types();
    let serializable = TypeDef::new([], TypeSchema::Aggregate(Aggregate::default().into()), []);
    symbols.add_type(predef::ISERIALIZABLE, serializable);

    let resource = interner.intern("CResource");
    let mut aggregate = Aggregate::default();
    aggregate.set_flags(AggregateFlags::new().with_is_native(true));
    aggregate.set_base(Some(TypeApp::nullary(predef::ISERIALIZABLE)));
    symbols.add_type(
        resource,
        TypeDef::new([], TypeSchema::Aggregate(aggregate.into()), []),
    );

    let mut reporter = DiagnosticReporter::default();
    drop(infer_from_sources(
        &sources,
        symbols,
        &mut reporter,
        &interner,
    ));
    reporter
        .reported()
        .iter()
        .map(|diagnostic| diagnostic.code().to_owned())
        .collect()
}

#[test]
fn refs_to_non_scriptable_classes_interconvert_and_accept_null() {
    let codes = diagnostic_codes(
        r#"
        func ToWeak(n: ref<CResource>) -> wref<CResource> { return n; }
        func FromWeak(w: wref<CResource>) -> ref<CResource> { return w; }
        func NullStrong() -> ref<CResource> { return null; }
        func NullWeak() -> wref<CResource> { return null; }
        "#,
    );
    assert!(codes.is_empty(), "{codes:?}");
}

#[test]
fn any_ref_cannot_be_redeclared() {
    for source in [
        "class AnyRef {}",
        "struct AnyRef {}",
        "enum AnyRef { A = 0 }",
    ] {
        let codes = diagnostic_codes(source);
        assert_eq!(codes, ["SYM_REDEFINITION"], "{source}");
    }
}

#[test]
fn any_ref_cannot_be_used_as_a_base_class() {
    let sources = SourceMap::new();
    sources.populate_boot_lib();
    sources.push_back("any_ref.reds", "class Child extends AnyRef {}");
    let interner = TypeInterner::default();
    let mut reporter = DiagnosticReporter::default();
    let (_, symbols) = infer_from_sources(
        &sources,
        Symbols::with_default_types(),
        &mut reporter,
        &interner,
    );
    let codes = reporter
        .reported()
        .iter()
        .map(redscript_compiler_frontend::Diagnostic::code)
        .collect::<Vec<_>>();
    assert_eq!(codes, ["UNRESOLVED_TYPE"], "{codes:?}");
    assert_eq!(
        symbols[interner.intern("Child")]
            .schema()
            .base_type()
            .unwrap()
            .id(),
        predef::ISCRIPTABLE
    );
    // The rejected declaration leaves the synthetic, abstract root alone.
    let any_ref = symbols[predef::ANY_REF].schema().as_aggregate().unwrap();
    assert!(any_ref.flags().is_synthetic());
    assert!(any_ref.flags().is_abstract());
}

#[test]
fn null_still_rejects_non_class_targets() {
    let codes = diagnostic_codes("func Bad() -> Int32 { return null; }");
    assert_eq!(codes, ["TYPE_ERR"], "{codes:?}");
}

#[test]
fn any_ref_is_not_source_visible() {
    for source in [
        "func Bad(value: AnyRef) {}",
        "func Bad() -> wref<AnyRef> { return null; }",
        "func Bad() { let value = new AnyRef(); value; }",
    ] {
        let codes = diagnostic_codes(source);
        assert!(
            codes.iter().any(|code| code == "UNRESOLVED_TYPE"),
            "{source}: {codes:?}"
        );
    }
}

#[test]
fn unconstrained_null_types_materialize_to_the_serializable_root() {
    let sources = SourceMap::new();
    sources.populate_boot_lib();
    sources.push_back(
        "any_ref.reds",
        "
        func Local() { let value = null; value; }
        func Array() { let values = [null]; values; }
        ",
    );
    let interner = TypeInterner::default();

    let mut symbols = Symbols::with_default_types();
    symbols.add_type(
        predef::ISERIALIZABLE,
        TypeDef::new([], TypeSchema::Aggregate(Aggregate::default().into()), []),
    );

    let mut reporter = DiagnosticReporter::default();
    let (unit, symbols) = infer_from_sources(&sources, symbols, &mut reporter, &interner);
    let diagnostics = reporter.into_reported();
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
    assert_eq!(symbols.root_class(), predef::ISERIALIZABLE);

    let trailing_type = |name: &str| {
        let entry = symbols
            .free_functions()
            .find(|entry| entry.name().to_string() == name)
            .unwrap();
        let function = &unit.functions[entry.key()];
        let ir::Stmt::Expr(expr) = function.block.stmts.back().unwrap() else {
            panic!("expected an expression statement");
        };
        expr_type(expr, function, &symbols).unwrap()
    };

    assert_eq!(trailing_type("Local"), Type::nullary(predef::ISERIALIZABLE));
    // An array literal with no element hint keeps `Nothing` as its element
    // type; the synthetic `AnyRef` upper bound never reaches the query result.
    assert_eq!(
        trailing_type("Array"),
        Type::app(predef::ARRAY, [Type::Nothing])
    );
}

#[test]
fn null_conditional_joins_a_strong_sibling_and_coerces_to_weak() {
    let codes = diagnostic_codes(
        r#"
        func Weak(flag: Bool, value: CResource) -> wref<CResource> {
            return flag ? value : null;
        }
        func WeakReverse(flag: Bool, value: CResource) -> wref<CResource> {
            return flag ? null : value;
        }
        func Strong(flag: Bool, value: CResource) -> CResource {
            return flag ? value : null;
        }
        "#,
    );
    assert!(codes.is_empty(), "{codes:?}");
}

#[test]
fn null_conditional_stays_weak_next_to_a_weak_sibling() {
    let codes = diagnostic_codes(
        r#"
        func Both(flag: Bool, value: wref<CResource>) -> wref<CResource> {
            return flag ? value : null;
        }
        func BothReverse(flag: Bool, value: wref<CResource>) -> wref<CResource> {
            return flag ? null : value;
        }
        "#,
    );
    assert!(codes.is_empty(), "{codes:?}");
}

#[test]
fn patch_annotations_cannot_target_any_ref() {
    // `AnyRef` is compiler-internal and has no engine representation, so user
    // code cannot even name it as a patch target.
    for source in [
        "@addField(AnyRef) let value: Int32;",
        "@addMethod(AnyRef) func Value() {}",
        "@wrapMethod(AnyRef) func Value() {}",
        "@replaceMethod(AnyRef) func Value() {}",
    ] {
        let codes = diagnostic_codes(source);
        assert_eq!(codes, ["UNRESOLVED_TYPE"], "{source}");
    }
}
