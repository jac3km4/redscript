use redscript_compiler_frontend::pass::{EmptyBranch, NoOpStatement};

#[path = "../common/mod.rs"]
mod common;

#[test]
fn reports_empty_if() {
    let source = "func Foo(flag: Bool) -> Void {\n    if flag { }\n}";
    let diagnostics = common::pass_diagnostics("branches.reds", source, &[&EmptyBranch]);
    assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
    assert_eq!(diagnostics[0].0, "EMPTY_BRANCH");
}

#[test]
fn reports_empty_else() {
    let source = "func Foo(flag: Bool) -> Void {\n    if flag { } else { }\n}";
    let diagnostics = common::pass_diagnostics("branches.reds", source, &[&EmptyBranch]);
    assert_eq!(
        diagnostics,
        vec![("EMPTY_BRANCH".to_owned(), "if flag { } else { }".to_owned())]
    );
}

#[test]
fn allows_empty_then_with_non_empty_else() {
    let source = "func Foo(flag: Bool) -> Void {\n    if flag { } else { let x = 1; }\n}";
    let diagnostics = common::pass_diagnostics("branches.reds", source, &[&EmptyBranch]);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}

#[test]
fn reports_empty_while() {
    let source = "func Foo() -> Void {\n    while true { }\n}";
    let diagnostics = common::pass_diagnostics("branches.reds", source, &[&EmptyBranch]);
    assert_eq!(
        diagnostics,
        vec![("EMPTY_BRANCH".to_owned(), "while true { }".to_owned())]
    );
}

#[test]
fn allows_empty_call_condition_while() {
    let source = "native func Poll() -> Bool;\nfunc Foo() -> Void {\n    while Poll() { }\n}";
    let diagnostics = common::pass_diagnostics("branches.reds", source, &[&EmptyBranch]);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}

#[test]
fn reports_local_no_op_statement() {
    let source = "func Foo(x: Int32) -> Void {\n    x;\n}";
    let diagnostics = common::pass_diagnostics("branches.reds", source, &[&NoOpStatement]);
    assert_eq!(
        diagnostics,
        vec![("NO_OP_STATEMENT".to_owned(), "x".to_owned())]
    );
}

#[test]
fn reports_constant_no_op_statement() {
    let source = "func Foo() -> Void {\n    42;\n}";
    let diagnostics = common::pass_diagnostics("branches.reds", source, &[&NoOpStatement]);
    assert_eq!(
        diagnostics,
        vec![("NO_OP_STATEMENT".to_owned(), "42".to_owned())]
    );
}

#[test]
fn allows_call_statement() {
    let source = "func Bar() -> Int32 { return 1; }\nfunc Foo() -> Void {\n    Bar();\n}";
    let diagnostics = common::pass_diagnostics("branches.reds", source, &[&NoOpStatement]);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}
