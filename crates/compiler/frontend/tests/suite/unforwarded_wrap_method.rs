use redscript_community_ast::SourceMap;
use redscript_compiler_api::SourceMapExt;
use redscript_compiler_frontend::pass::UnforwardedWrapMethod;
use redscript_compiler_frontend::{
    Aggregate, AggregateFlags, CompileErrorReporter, FieldMap, FunctionType, Method, MethodFlags,
    MethodMap, Symbols, Type, TypeDef, TypeInterner, TypeSchema, infer_from_sources, predef,
};

/// Compiles `source` with a synthetic native `HostClass` that declares
/// `HelloWorld`, then runs [`UnforwardedWrapMethod`] and returns
/// `(code, source text)` for the fixture file.
///
/// `@wrapMethod` may only target imported (non-source) classes, so the class is
/// injected into `Symbols` instead of being declared in the fixture.
fn run(source: &str) -> Vec<(String, String)> {
    let sources = SourceMap::new();
    sources.populate_boot_lib();
    let file = sources.push_back("wrapped.reds", source);
    let interner = TypeInterner::default();

    let class_id = interner.intern("HostClass");
    let mut symbols = Symbols::with_default_types();
    let mut methods = MethodMap::default();
    methods.add(
        "HelloWorld",
        Method::new(
            MethodFlags::default().with_is_native(true),
            FunctionType::new([], [], Type::nullary(predef::VOID)),
            None,
            [],
            None,
        ),
    );
    // The `implementations` map type is not re-exported, so its default cannot
    // be spelled by type here.
    #[allow(clippy::default_trait_access)]
    let aggregate = Aggregate::new(
        AggregateFlags::default().with_is_native(true),
        None,
        FieldMap::default(),
        methods,
        Default::default(),
        None,
    );
    symbols.add_type(
        class_id,
        TypeDef::new([], TypeSchema::Aggregate(aggregate.into()), []),
    );

    let mut reporter = CompileErrorReporter::default();
    let (unit, symbols) = infer_from_sources(&sources, symbols, &mut reporter, &interner);
    assert!(
        reporter.reported().is_empty(),
        "unexpected compile diagnostics: {:?}",
        reporter.reported()
    );

    let mut reporter = CompileErrorReporter::default();
    unit.run_diagnostics(&symbols, &[&UnforwardedWrapMethod], &mut reporter);
    let source_file = sources.get(file).expect("fixture source is registered");
    reporter
        .reported()
        .iter()
        .filter(|diagnostic| diagnostic.span().file == file)
        .map(|diagnostic| {
            (
                diagnostic.code().to_owned(),
                source_file.span_contents(diagnostic.span()).to_owned(),
            )
        })
        .collect()
}

#[test]
fn reports_wrapper_without_forward() {
    let diagnostics = run("@wrapMethod(HostClass)\nfunc HelloWorld() {\n}");
    assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
    assert_eq!(diagnostics[0].0, "UNFORWARDED_WRAP_METHOD");
    assert!(
        diagnostics[0].1.contains("func HelloWorld"),
        "{diagnostics:?}"
    );
}

#[test]
fn allows_wrapper_that_forwards() {
    let diagnostics = run("@wrapMethod(HostClass)\nfunc HelloWorld() {\n    wrappedMethod();\n}");
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}

#[test]
fn allows_wrapper_forwarding_from_closure() {
    let diagnostics = run(
        "@wrapMethod(HostClass)\nfunc HelloWorld() {\n    let forwarded: () -> Void = () -> { wrappedMethod(); };\n    forwarded();\n}",
    );
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}

#[test]
fn ignores_replace_method() {
    let diagnostics = run("@replaceMethod(HostClass)\nfunc HelloWorld() {\n}");
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}
