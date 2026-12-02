use redscript_compiler_frontend::pass::MissingReturn;

#[path = "../common/mod.rs"]
mod common;

#[test]
fn reports_missing_else_path() {
    let source = "func Foo(flag: Bool) -> Int32 {\n    if flag { return 1; }\n}";
    let diagnostics = common::pass_diagnostics("missing_return.reds", source, &[&MissingReturn]);
    assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
    assert_eq!(diagnostics[0].0, "MISSING_RETURN");
    assert!(diagnostics[0].1.starts_with("func Foo"), "{diagnostics:?}");
}

#[test]
fn allows_exhaustive_if() {
    let source = "func Foo(flag: Bool) -> Int32 {\n    if flag { return 1; } else { return 2; }\n}";
    let diagnostics = common::pass_diagnostics("missing_return.reds", source, &[&MissingReturn]);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}

#[test]
fn allows_void_functions() {
    let source = "func Foo() {\n    let x = 1;\n}";
    let diagnostics = common::pass_diagnostics("missing_return.reds", source, &[&MissingReturn]);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}

#[test]
fn reports_switch_with_breaking_case() {
    let source = "enum Example { A = 0, B = 1 }\nfunc Foo(x: Example) -> Int32 {\n    switch x {\n        case Example.A: return 1;\n        case Example.B: break;\n    }\n}";
    let diagnostics = common::pass_diagnostics("missing_return.reds", source, &[&MissingReturn]);
    assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
    assert_eq!(diagnostics[0].0, "MISSING_RETURN");
}

#[test]
fn allows_infinite_returning_loop() {
    let source = "func Foo() -> Int32 {\n    while true { return 1; }\n}";
    let diagnostics = common::pass_diagnostics("missing_return.reds", source, &[&MissingReturn]);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}

#[test]
fn reports_breakable_infinite_loop() {
    let source = "func Foo() -> Int32 {\n    while true { break; }\n}";
    let diagnostics = common::pass_diagnostics("missing_return.reds", source, &[&MissingReturn]);
    assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
    assert_eq!(diagnostics[0].0, "MISSING_RETURN");
}

#[test]
fn allows_shared_case_bodies_that_return() {
    let source = "enum Example { A = 0, B = 1, C = 2 }\nfunc Foo(x: Example) -> Bool {\n    switch x {\n        case Example.A:\n        case Example.B:\n            return true;\n        default:\n            return false;\n    }\n}";
    let diagnostics = common::pass_diagnostics("missing_return.reds", source, &[&MissingReturn]);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}

#[test]
fn reports_switch_with_breaking_default() {
    let source = "func Foo(x: Int32) -> Bool {\n    switch x {\n        case 0: return true;\n        default: break;\n    }\n}";
    let diagnostics = common::pass_diagnostics("missing_return.reds", source, &[&MissingReturn]);
    assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
    assert_eq!(diagnostics[0].0, "MISSING_RETURN");
}

#[test]
fn allows_callback_with_implicit_bool_return() {
    let source = "class Listener {\n    protected cb func OnEvent() -> Bool {\n        let value = 1;\n    }\n}";
    let diagnostics = common::pass_diagnostics("missing_return.reds", source, &[&MissingReturn]);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}
