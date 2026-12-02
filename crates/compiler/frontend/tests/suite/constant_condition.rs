use redscript_compiler_frontend::pass::ConstantCondition;

#[path = "../common/mod.rs"]
mod common;

#[test]
fn reports_always_true_if() {
    let source = "func Foo() -> Void {\n    if true { let x = 1; }\n}";
    let diagnostics =
        common::pass_diagnostics("constant.reds", source, &[&ConstantCondition]);
    assert_eq!(
        diagnostics,
        vec![("CONSTANT_CONDITION".to_owned(), "true".to_owned())]
    );
}

#[test]
fn reports_always_false_if() {
    let source = "func Foo() -> Void {\n    if false { let x = 1; }\n}";
    let diagnostics =
        common::pass_diagnostics("constant.reds", source, &[&ConstantCondition]);
    assert_eq!(
        diagnostics,
        vec![("CONSTANT_CONDITION".to_owned(), "false".to_owned())]
    );
}

#[test]
fn reports_always_false_while() {
    let source = "func Foo() -> Void {\n    while false { let x = 1; }\n}";
    let diagnostics =
        common::pass_diagnostics("constant.reds", source, &[&ConstantCondition]);
    assert_eq!(
        diagnostics,
        vec![("CONSTANT_CONDITION".to_owned(), "false".to_owned())]
    );
}

#[test]
fn allows_while_true() {
    let source = "func Foo() -> Void {\n    while true { break; }\n}";
    let diagnostics =
        common::pass_diagnostics("constant.reds", source, &[&ConstantCondition]);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}

#[test]
fn reports_constant_ternary_condition() {
    let source = "func Foo() -> Int32 {\n    let x = true ? 1 : 2;\n    return x;\n}";
    let diagnostics =
        common::pass_diagnostics("constant.reds", source, &[&ConstantCondition]);
    assert_eq!(
        diagnostics,
        vec![("CONSTANT_CONDITION".to_owned(), "true".to_owned())]
    );
}
