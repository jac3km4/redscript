use redscript_community_ast::SourceMap;
use redscript_compiler_api::SourceMapExt;
use redscript_compiler_frontend::{CompileErrorReporter, Symbols, TypeInterner, infer_from_sources};

fn diagnostic_codes(files: &[(&str, &str)]) -> Vec<String> {
    let sources = SourceMap::new();
    sources.populate_boot_lib();
    for (path, source) in files {
        sources.push_back(*path, *source);
    }
    let interner = TypeInterner::default();
    let mut reporter = CompileErrorReporter::default();
    drop(infer_from_sources(
        &sources,
        Symbols::with_default_types(),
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
fn importing_your_own_module_does_not_duplicate_functions() {
    let codes = diagnostic_codes(&[
        (
            "a.reds",
            "module M\nimport M.*\npublic func Foo() -> Int32 { return 1; }",
        ),
        (
            "b.reds",
            "module M\nimport M.*\npublic func G() -> Int32 { return Foo(); }",
        ),
    ]);
    assert!(codes.is_empty(), "{codes:?}");
}

#[test]
fn importing_the_same_module_twice_does_not_duplicate_functions() {
    let codes = diagnostic_codes(&[
        (
            "a.reds",
            "module M\npublic func Foo() -> Int32 { return 1; }",
        ),
        (
            "b.reds",
            "module N\nimport M.*\nimport M.*\npublic func G() -> Int32 { return Foo(); }",
        ),
    ]);
    assert!(codes.is_empty(), "{codes:?}");
}
