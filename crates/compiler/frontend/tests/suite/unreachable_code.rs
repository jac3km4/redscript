use redscript_compiler_frontend::pass::UnreachableCode;

#[path = "../common/mod.rs"]
mod common;

#[test]
fn reports_statement_after_return() {
    let source = "func Foo() -> Int32 {\n    return 1;\n    let dead = 2;\n}";
    let diagnostics =
        common::pass_diagnostics("unreachable.reds", source, &[&UnreachableCode]);
    assert_eq!(
        diagnostics,
        vec![("UNREACHABLE_CODE".to_owned(), "let dead = 2;".to_owned())]
    );
}

#[test]
fn reports_statement_after_break_in_loop() {
    let source = "func Foo() -> Void {\n    while true {\n        break;\n        let dead = 1;\n    }\n}";
    let diagnostics =
        common::pass_diagnostics("unreachable.reds", source, &[&UnreachableCode]);
    assert_eq!(
        diagnostics,
        vec![("UNREACHABLE_CODE".to_owned(), "let dead = 1;".to_owned())]
    );
}

#[test]
fn does_not_report_code_after_switch() {
    // `break` exits the `switch`, so the trailing `return` is reachable.
    let source = "func Foo(x: Int32) -> Int32 {\n    switch x {\n        case 1: break;\n    }\n    return x;\n}";
    let diagnostics =
        common::pass_diagnostics("unreachable.reds", source, &[&UnreachableCode]);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}

#[test]
fn reports_statement_after_exhaustive_if() {
    let source = "func Foo(flag: Bool) -> Int32 {\n    if flag { return 1; } else { return 2; }\n    return 3;\n}";
    let diagnostics =
        common::pass_diagnostics("unreachable.reds", source, &[&UnreachableCode]);
    assert_eq!(
        diagnostics,
        vec![("UNREACHABLE_CODE".to_owned(), "return 3;".to_owned())]
    );
}
