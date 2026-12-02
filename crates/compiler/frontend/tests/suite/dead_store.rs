use redscript_compiler_frontend::pass::DeadStore;

#[path = "../common/mod.rs"]
mod common;

#[test]
fn reports_overwritten_initializer() {
    let source = "func Foo() -> Int32 {\n    let x = 1;\n    x = 2;\n    return x;\n}";
    let diagnostics = common::pass_diagnostics("dead_store.reds", source, &[&DeadStore]);
    assert_eq!(
        diagnostics,
        vec![("DEAD_STORE".to_owned(), "let x = 1;".to_owned())]
    );
}

#[test]
fn reports_overwritten_assignment_after_declaration() {
    let source =
        "func Foo() -> Int32 {\n    let x: Int32;\n    x = 1;\n    x = 2;\n    return x;\n}";
    let diagnostics = common::pass_diagnostics("dead_store.reds", source, &[&DeadStore]);
    assert_eq!(
        diagnostics,
        vec![("DEAD_STORE".to_owned(), "x = 1".to_owned())]
    );
}

#[test]
fn allows_self_assignment() {
    let source = "func Foo() -> Int32 {\n    let x = 1;\n    x = x;\n    return x;\n}";
    let diagnostics = common::pass_diagnostics("dead_store.reds", source, &[&DeadStore]);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}

#[test]
fn allows_writes_across_a_branch() {
    let source = "func Foo(flag: Bool) -> Int32 {\n    let x = 1;\n    if flag { x = 2; }\n    x = 3;\n    return x;\n}";
    let diagnostics = common::pass_diagnostics("dead_store.reds", source, &[&DeadStore]);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}

#[test]
fn allows_writes_across_a_loop() {
    let source = "func Foo() -> Void {\n    let x = 1;\n    while true { x = 2; break; }\n}";
    let diagnostics = common::pass_diagnostics("dead_store.reds", source, &[&DeadStore]);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}

#[test]
fn skips_locals_captured_by_closure() {
    let source = "func Foo() -> Void {\n    let x = 1;\n    let f = () -> { return x; };\n    x = 2;\n    f();\n}";
    let diagnostics = common::pass_diagnostics("dead_store.reds", source, &[&DeadStore]);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}

#[test]
fn allows_read_before_overwrite() {
    let source = "func Bar(value: Int32) -> Void {}\nfunc Foo() -> Void {\n    let x = 1;\n    Bar(x);\n    x = 2;\n    Bar(x);\n}";
    let diagnostics = common::pass_diagnostics("dead_store.reds", source, &[&DeadStore]);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}
