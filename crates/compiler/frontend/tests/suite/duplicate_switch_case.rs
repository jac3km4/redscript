use redscript_compiler_frontend::pass::DuplicateSwitchCase;

#[path = "../common/mod.rs"]
mod common;

#[test]
fn reports_duplicate_integer_case() {
    let source = "func Foo(x: Int32) -> Void {\n    switch x {\n        case 1: break;\n        case 1: break;\n    }\n}";
    let diagnostics =
        common::pass_diagnostics("duplicate.reds", source, &[&DuplicateSwitchCase]);
    assert_eq!(
        diagnostics,
        vec![("DUPLICATE_SWITCH_CASE".to_owned(), "1".to_owned())]
    );
}

#[test]
fn reports_duplicate_enum_case() {
    let source = "enum Example { A = 0, B = 1 }\nfunc Foo(x: Example) -> Void {\n    switch x {\n        case Example.A: break;\n        case Example.A: break;\n    }\n}";
    let diagnostics =
        common::pass_diagnostics("duplicate.reds", source, &[&DuplicateSwitchCase]);
    assert_eq!(
        diagnostics,
        vec![("DUPLICATE_SWITCH_CASE".to_owned(), "Example.A".to_owned())]
    );
}

#[test]
fn allows_distinct_cases() {
    let source = "func Foo(x: Int32) -> Void {\n    switch x {\n        case 1: break;\n        case 2: break;\n    }\n}";
    let diagnostics =
        common::pass_diagnostics("duplicate.reds", source, &[&DuplicateSwitchCase]);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}
