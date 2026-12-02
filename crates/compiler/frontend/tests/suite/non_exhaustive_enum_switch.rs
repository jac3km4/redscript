use redscript_compiler_frontend::pass::NonExhaustiveEnumSwitch;

#[path = "../common/mod.rs"]
mod common;

#[test]
fn reports_missing_variant() {
    let source = "enum Example { A = 0, B = 1 }\nfunc Foo(x: Example) -> Void {\n    switch x {\n        case Example.A: break;\n    }\n}";
    let diagnostics =
        common::pass_messages("non_exhaustive.reds", source, &[&NonExhaustiveEnumSwitch]);
    assert_eq!(
        diagnostics,
        vec![(
            "NON_EXHAUSTIVE_SWITCH".to_owned(),
            "this switch does not handle every enum variant; missing: B (add a `default:` branch if this is intentional)".to_owned()
        )]
    );
}

#[test]
fn allows_exhaustive_switch_without_default() {
    let source = "enum Example { A = 0, B = 1 }\nfunc Foo(x: Example) -> Void {\n    switch x {\n        case Example.A: break;\n        case Example.B: break;\n    }\n}";
    let diagnostics =
        common::pass_messages("non_exhaustive.reds", source, &[&NonExhaustiveEnumSwitch]);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}

#[test]
fn allows_missing_variant_when_default_present() {
    let source = "enum Example { A = 0, B = 1 }\nfunc Foo(x: Example) -> Void {\n    switch x {\n        case Example.A: break;\n        default: break;\n    }\n}";
    let diagnostics =
        common::pass_messages("non_exhaustive.reds", source, &[&NonExhaustiveEnumSwitch]);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}

#[test]
fn lists_multiple_missing_variants() {
    let source = "enum Example { A = 0, B = 1, C = 2 }\nfunc Foo(x: Example) -> Void {\n    switch x {\n        case Example.A: break;\n    }\n}";
    let diagnostics =
        common::pass_messages("non_exhaustive.reds", source, &[&NonExhaustiveEnumSwitch]);
    assert_eq!(
        diagnostics,
        vec![(
            "NON_EXHAUSTIVE_SWITCH".to_owned(),
            "this switch does not handle every enum variant; missing: B, C (add a `default:` branch if this is intentional)".to_owned()
        )]
    );
}
