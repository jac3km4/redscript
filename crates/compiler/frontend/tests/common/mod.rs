use redscript_community_ast::{FileId, SourceMap};
use redscript_compiler_api::SourceMapExt;
use redscript_compiler_frontend::pass::DiagnosticPass;
use redscript_compiler_frontend::{
    CompileErrorReporter, LoweredCompilationUnit, Symbols, TypeInterner, infer_from_sources,
};

pub mod ir_shape;

pub fn analyze(
    path: &str,
    source: &str,
    check: impl for<'ctx> FnOnce(
        FileId,
        &LoweredCompilationUnit<'ctx>,
        &Symbols<'ctx>,
        &CompileErrorReporter<'ctx>,
    ),
) {
    let sources = SourceMap::new();
    sources.populate_boot_lib();
    let file = sources.push_back(path, source);
    let interner = TypeInterner::default();
    let mut reporter = CompileErrorReporter::default();
    let (unit, symbols) = infer_from_sources(
        &sources,
        Symbols::with_default_types(),
        &mut reporter,
        &interner,
    );
    check(file, &unit, &symbols, &reporter);
}

/// Runs diagnostic `passes` over a single file and returns `(code, source text)`
/// for each reported diagnostic that belongs to that file, in report order.
///
/// The boot library is compiled alongside the fixture but its diagnostics are
/// filtered out so tests only assert on the fixture itself.
pub fn pass_diagnostics(
    path: &str,
    source: &str,
    passes: &[&'static dyn DiagnosticPass],
) -> Vec<(String, String)> {
    let sources = SourceMap::new();
    sources.populate_boot_lib();
    let file = sources.push_back(path, source);
    let interner = TypeInterner::default();
    let mut reporter = CompileErrorReporter::default();
    let (unit, symbols) = infer_from_sources(
        &sources,
        Symbols::with_default_types(),
        &mut reporter,
        &interner,
    );
    assert!(
        reporter.reported().is_empty(),
        "unexpected compile diagnostics: {:?}",
        reporter.reported()
    );

    let mut reporter = CompileErrorReporter::default();
    unit.run_diagnostics(&symbols, passes, &mut reporter);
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
