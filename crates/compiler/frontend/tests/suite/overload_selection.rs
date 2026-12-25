use redscript_compiler_frontend::ir;

use crate::common;

fn analyze(source: &str, check: impl FnOnce(&[String], &[String])) {
    common::analyze("selection.reds", source, |file, unit, symbols, reporter| {
        let codes = reporter
            .reported()
            .iter()
            .map(|d| d.code().to_owned())
            .collect::<Vec<_>>();
        let targets = symbols
            .free_functions()
            .filter(|entry| {
                entry
                    .name()
                    .as_single_component()
                    .is_some_and(|name| name.starts_with("Run"))
                    && entry.func().span().is_some_and(|span| span.file == file)
            })
            .filter_map(|entry| {
                let function = unit.functions.get(entry.key())?;
                let ir::Stmt::Return(Some(expr), _) = function.block.stmts.back()? else {
                    return None;
                };
                let ir::Expr::Call { call, .. } = &**expr else {
                    return None;
                };
                Some(match &**call {
                    ir::Call::FreeFunction { function, .. } => {
                        format!(
                            "free({})",
                            symbols[*function]
                                .type_()
                                .param_types()
                                .map(ToString::to_string)
                                .collect::<Vec<_>>()
                                .join(",")
                        )
                    }
                    ir::Call::Instance { method, .. } | ir::Call::Static { method, .. } => {
                        let kind = if matches!(&**call, ir::Call::Instance { .. }) {
                            "instance"
                        } else {
                            "static"
                        };
                        format!(
                            "{kind} {}({})",
                            method.parent(),
                            symbols[*method]
                                .type_()
                                .param_types()
                                .map(ToString::to_string)
                                .collect::<Vec<_>>()
                                .join(",")
                        )
                    }
                    ir::Call::Closure { .. } => panic!("unexpected closure"),
                })
            })
            .collect::<Vec<_>>();
        check(&codes, &targets);
    });
}

#[test]
fn unique_reference_signature_wins_in_either_order() {
    for declarations in [
        "func Pick(value: Base) -> Int32 = 1; func Pick(value: Child) -> Int32 = 2;",
        "func Pick(value: Child) -> Int32 = 2; func Pick(value: Base) -> Int32 = 1;",
    ] {
        analyze(
            &format!(
                "class Base {{}} class Child extends Base {{}} {declarations} func Run(value: Child) -> Int32 {{ return Pick(value); }}"
            ),
            |codes, targets| {
                assert!(codes.is_empty(), "{codes:?}");
                assert_eq!(targets, ["free(Child)"]);
            },
        );
    }
}

#[test]
fn null_argument_respects_the_upper_bound_when_ranking_overloads() {
    analyze(
        "class Base {} func Pick(value: Base) -> Int32 = 1; func Pick(value: Int32) -> Int32 = 2; func Run() -> Int32 { return Pick(null); }",
        |codes, targets| {
            assert!(codes.is_empty(), "{codes:?}");
            assert_eq!(targets, ["free(Base)"], "{targets:?}");
        },
    );
    analyze(
        "func Run() -> Bool { return IsDefined(null); }",
        |codes, targets| {
            assert!(codes.is_empty(), "{codes:?}");
            assert_eq!(targets, ["free(AnyRef)"], "{targets:?}");
        },
    );
    analyze(
        "class Base {} func Pick<T extends Int32>(out value: T) -> Int32 = 1; func Pick(value: Base) -> Int32 = 2; func Run() -> Int32 { return Pick(null); }",
        |codes, targets| {
            assert!(codes.is_empty(), "{codes:?}");
            assert_eq!(targets, ["free(Base)"], "{targets:?}");
        },
    );
}

#[test]
fn crossing_preferences_null_holes_and_optional_overlap_stay_ambiguous() {
    for (declarations, call) in [
        (
            "func Pick(a: Child, b: Base) {} func Pick(a: Base, b: Child) {}",
            "Pick(value, value)",
        ),
        ("func Pick(a: Base) {} func Pick(a: Child) {}", "Pick(null)"),
        (
            "func Pick(opt a: Base, b: Int32) {} func Pick(opt a: Child, b: Int32) {}",
            "Pick(, 1)",
        ),
        (
            "func Pick(a: Base) {} func Pick(a: Child, opt b: Int32) {}",
            "Pick(value)",
        ),
        (
            "func Pick(a: Int32) {} func Pick(a: Int32, opt b: Float) {}",
            "Pick(1)",
        ),
        (
            "func Pick(a: Variant) {} func Pick(a: Child) {}",
            "Pick(value)",
        ),
        (
            "func Pick(a: wref<Base>) {} func Pick(a: wref<Child>) {}",
            "Pick(weakValue)",
        ),
        (
            "func Pick(a: script_ref<Base>) {} func Pick(a: script_ref<Child>) {}",
            "Pick(value)",
        ),
    ] {
        analyze(
            &format!(
                "class Base {{}} class Child extends Base {{}} {declarations} func Run(value: Child, weakValue: wref<Child>) {{ {call}; }}"
            ),
            |codes, _| {
                assert_eq!(codes, ["MULTIPLE_MATCHING_OVERLOADS"], "{call}: {codes:?}");
            },
        );
    }
}

#[test]
fn deepest_reference_signature_wins_among_multiple_candidates() {
    for declarations in [
        "func Pick(value: Base) -> Int32 = 1; func Pick(value: Middle) -> Int32 = 2; func Pick(value: Child) -> Int32 = 3;",
        "func Pick(value: Child) -> Int32 = 3; func Pick(value: Middle) -> Int32 = 2; func Pick(value: Base) -> Int32 = 1;",
    ] {
        analyze(
            &format!(
                "class Base {{}} class Middle extends Base {{}} class Child extends Middle {{}} {declarations} func Run(value: Child) -> Int32 {{ return Pick(value); }}"
            ),
            |codes, targets| {
                assert!(codes.is_empty(), "{codes:?}");
                assert_eq!(targets, ["free(Child)"]);
            },
        );
    }
}

#[test]
fn unequal_reference_scores_do_not_resolve_crossing_preferences() {
    for declarations in [
        "func Pick(a: Child, b: Base) {} func Pick(a: Base, b: Middle) {}",
        "func Pick(a: Base, b: Middle) {} func Pick(a: Child, b: Base) {}",
    ] {
        analyze(
            &format!(
                "class Base {{}} class Middle extends Base {{}} class Child extends Middle {{}} {declarations} func Run(value: Child) {{ Pick(value, value); }}"
            ),
            |codes, _| assert_eq!(codes, ["MULTIPLE_MATCHING_OVERLOADS"]),
        );
    }
}

#[test]
fn out_parameters_remain_invariant() {
    analyze(
        "class Base {} class Child extends Base {} func Pick(out value: Base) -> Int32 = 1; func Pick(out value: Child) -> Int32 = 2; func Run(value: Child) -> Int32 { return Pick(value); }",
        |codes, targets| {
            assert!(codes.is_empty(), "{codes:?}");
            assert_eq!(targets, ["free(Child)"]);
        },
    );
}

#[test]
fn forwarder_is_fallback_in_either_declaration_order() {
    for declarations in [
        "public static func Pick(self: Host, value: Int32) -> Int32 = 1; public func Pick(value: Int32) -> Int32 = 2;",
        "public func Pick(value: Int32) -> Int32 = 2; public static func Pick(self: Host, value: Int32) -> Int32 = 1;",
    ] {
        analyze(
            &format!(
                "class Root {{}} class Host extends Root {{ {declarations} public static func Other(self: Host, value: String) -> Int32 = 3; }} func Run(host: Host) -> Int32 {{ return host.Pick(1); }} func RunAlias(host: Host) -> Int32 {{ return host.Other(\"x\"); }} func RunStatic(host: Host) -> Int32 {{ return Host.Pick(host, 1); }}"
            ),
            |codes, targets| {
                assert!(codes.is_empty(), "{codes:?}");
                assert!(
                    targets.contains(&"instance Host(Int32)".into()),
                    "{targets:?}"
                );
                assert!(
                    targets.contains(&"static Host(Host,String)".into()),
                    "{targets:?}"
                );
                assert!(
                    targets.contains(&"static Host(Host,Int32)".into()),
                    "{targets:?}"
                );
            },
        );
    }
}

#[test]
fn inherited_real_method_beats_child_forwarder() {
    analyze(
        "class Base { public func Pick(value: Int32) -> Int32 = 1; } class Child extends Base { public static func Pick(self: Child, value: Int32) -> Int32 = 2; } func Run(value: Child) -> Int32 { return value.Pick(1); }",
        |codes, targets| {
            assert!(codes.is_empty(), "{codes:?}");
            assert_eq!(targets, ["instance Base(Int32)"]);
        },
    );
}

#[test]
fn scope_priority_precedes_specificity_but_only_for_viable_methods() {
    for declarations in [
        "public func Pick(value: Base) -> Int32 = 1; public static func Pick(self: Host, value: Child) -> Int32 = 2;",
        "public static func Pick(self: Host, value: Child) -> Int32 = 2; public func Pick(value: Base) -> Int32 = 1;",
    ] {
        analyze(
            &format!(
                "class Base {{}} class Child extends Base {{}} class Root {{}} class Host extends Root {{ {declarations} public func Other(value: Int32) -> Int32 = 3; public static func Other(self: Host, value: String) -> Int32 = 4; }} func Run(host: Host, value: Child) -> Int32 {{ return host.Pick(value); }} func RunFallback(host: Host) -> Int32 {{ return host.Other(\"x\"); }}"
            ),
            |codes, targets| {
                assert!(codes.is_empty(), "{codes:?}");
                assert!(
                    targets.contains(&"instance Host(Base)".into()),
                    "{targets:?}"
                );
                assert!(
                    targets.contains(&"static Host(Host,String)".into()),
                    "{targets:?}"
                );
            },
        );
    }
}

#[test]
fn static_lookup_collects_ancestry_and_hides_only_matching_signatures() {
    analyze(
        "class Base { public static func Pick(value: Int32) -> Int32 = 1; public static func Same(value: Int32) -> Int32 = 1; } class Middle extends Base { public static func Pick(value: String) -> Int32 = 2; public static func Same(value: Int32) -> Int32 = 2; } class Child extends Middle { public func Pick(value: Bool) -> Int32 = 3; } func Run() -> Int32 { return Child.Pick(1); } func RunSame() -> Int32 { return Child.Same(1); }",
        |codes, targets| {
            assert_eq!(
                codes,
                ["CALLING_BASE_STATIC_METHOD", "CALLING_BASE_STATIC_METHOD"]
            );
            assert!(
                targets.contains(&"static Base(Int32)".into()),
                "{targets:?}"
            );
            assert!(
                targets.contains(&"static Middle(Int32)".into()),
                "{targets:?}"
            );
        },
    );
}

#[test]
fn ambiguity_does_not_freeze_argument_inference() {
    analyze(
        "class Base {} class Child extends Base {} func Pick(a: Child, b: Base) {} func Pick(a: Base, b: Child) {} func Run() { let value; Pick(value, value); value = new Base(); }",
        |codes, _| assert_eq!(codes, ["MULTIPLE_MATCHING_OVERLOADS"]),
    );
}

#[test]
fn fresh_local_does_not_supply_reference_specificity_evidence() {
    for declarations in [
        "func Pick(value: Base) {} func Pick(value: Child) {}",
        "func Pick(value: Child) {} func Pick(value: Base) {}",
    ] {
        analyze(
            &format!(
                "class Base {{}} class Child extends Base {{}} {declarations} func Run() {{ let value; Pick(value); value = new Base(); }}"
            ),
            |codes, _| assert_eq!(codes, ["MULTIPLE_MATCHING_OVERLOADS"]),
        );
    }
}

#[test]
fn lazy_source_checks_ignore_safe_eager_arguments() {
    for overload in [
        "",
        "native func Choose(values: [Int32], skip value: Int32);",
    ] {
        analyze(
            &format!(
                "native func Choose(values: [Int32], skip value: Bool); {overload} func Run() {{ Choose([1], true); }}"
            ),
            |codes, _| assert!(codes.is_empty(), "{codes:?}"),
        );
        analyze(
            &format!(
                "native func Effect() -> Int32; native func Read(values: [Int32]) -> Bool; native func Choose(values: [Int32], skip value: Bool); {overload} func Run() {{ Choose([1], Read([Effect()])); }}"
            ),
            |codes, _| assert_eq!(codes, ["UNSAFE_ARRAY_EVALUATION"]),
        );
    }
}

#[test]
fn lazy_forwarder_receiver_rejects_nested_array_initialization() {
    analyze(
        "native func Effect() -> Int32; class Host { public static func Get(values: [Int32]) -> Host = null; public static func Pick(skip self: Host) {} } func Run() { Host.Get([Effect()]).Pick(); }",
        |codes, _| assert_eq!(codes, ["UNSAFE_ARRAY_EVALUATION"]),
    );
    for values in ["[]", "[1]"] {
        analyze(
            &format!(
                "class Host {{ public static func Get(values: [Int32]) -> Host = null; public static func Pick(skip self: Host) {{}} }} func Run() {{ Host.Get({values}).Pick(); }}"
            ),
            |codes, _| assert!(codes.is_empty(), "{values}: {codes:?}"),
        );
    }
    analyze(
        "class Host { public static func Get() -> Host = null; public static func Pick(skip self: Host) {} } func Run() { Host.Get().Pick(); } func RunLocal(host: Host) { host.Pick(); }",
        |codes, _| assert!(codes.is_empty(), "{codes:?}"),
    );
}

#[test]
fn lazy_source_checks_use_only_the_selected_overload() {
    for declarations in [
        "native func Choose(value: [Int32]); native func Choose(skip value: Bool);",
        "native func Choose(skip value: Bool); native func Choose(value: [Int32]);",
    ] {
        analyze(
            &format!("{declarations} func Run() {{ Choose([1]); }}"),
            |codes, _| assert!(codes.is_empty(), "{codes:?}"),
        );
    }
}

#[test]
fn lazy_source_checks_reject_side_effectful_arrays() {
    for value in ["[Effect()]", "Read([Effect()])"] {
        let parameter = if value.starts_with("Read") {
            "Bool"
        } else {
            "[Int32]"
        };
        analyze(
            &format!(
                "native func Effect() -> Int32; native func Read(values: [Int32]) -> Bool; native func Choose(skip value: {parameter}); native func Choose(skip value: String); func Run() {{ Choose({value}); }}"
            ),
            |codes, _| assert_eq!(codes, ["UNSAFE_ARRAY_EVALUATION"], "{value}: {codes:?}"),
        );
    }
    for value in ["[]", "[1]", "Read([1])"] {
        let parameter = if value.starts_with("Read") {
            "Bool"
        } else {
            "[Int32]"
        };
        analyze(
            &format!(
                "native func Read(values: [Int32]) -> Bool; native func Choose(skip value: {parameter}); native func Choose(skip value: String); func Run() {{ Choose({value}); }}"
            ),
            |codes, _| assert!(codes.is_empty(), "{value}: {codes:?}"),
        );
    }
}

#[test]
fn numeric_overloads_do_not_gain_an_unprobed_preference() {
    analyze(
        "func Pick(value: Int32) -> Int32 = 1; func Pick(value: Int64) -> Int32 = 2; func Run() -> Int32 { return Pick(1); }",
        |codes, targets| {
            assert!(codes.is_empty(), "{codes:?}");
            assert_eq!(targets, ["free(Int32)"]);
        },
    );
}

#[test]
fn static_hiding_retains_visibility_and_same_class_duplicates() {
    analyze(
        "class Base { public static func Pick(value: Int32) {} } class Child extends Base { private static func Pick(value: Int32) {} } func Run() { Child.Pick(1); }",
        |codes, _| assert_eq!(codes, ["INACCESSIBLE_METHOD"]),
    );
    analyze(
        "class Host { public static func Pick(value: Int32) -> Int32 = 1; public static func Pick(value: Int32) -> Bool = true; } func Run() -> Int32 { return Host.Pick(1); }",
        |codes, _| assert_eq!(codes, ["MULTIPLE_MATCHING_OVERLOADS"]),
    );
}

#[test]
fn return_only_duplicates_are_not_ranked_by_expected_result() {
    analyze(
        "class Root {} class Host extends Root { public func Pick(value: Int32) -> Int32 = 1; public func Pick(value: Int32) -> Bool = true; } func Run(host: Host) -> Int32 { return host.Pick(1); }",
        |codes, _| {
            assert!(codes.iter().any(|code| code == "DUP_METHOD"), "{codes:?}");
            assert!(
                codes
                    .iter()
                    .any(|code| code == "MULTIPLE_MATCHING_OVERLOADS"),
                "{codes:?}"
            );
        },
    );
}

// A generic receiver parameter must be instantiated before candidate
// applicability: `Child extends Base<Int32>` makes the inherited `Base<T>.Pick(T)`
// take an `Int32`, so it is not a viable competitor for `Pick(true)`.
#[test]
fn inherited_generic_parameter_uses_receiver_substitution_for_applicability() {
    let prelude = "class Base<T> { public func Pick(value: T) -> Int32 { return 1; } }
                   class Child extends Base<Int32> { public func Pick(value: Bool) -> Int32 { return 2; } }";
    for (arg, expected_parent, expected_param) in [("true", "Child", "Bool"), ("1", "Base", "T")] {
        common::analyze(
            "instantiated_generic.reds",
            &format!("{prelude} func Run(child: Child) -> Int32 {{ return child.Pick({arg}); }}"),
            |_, unit, symbols, reporter| {
                assert!(reporter.reported().is_empty(), "{arg}: {reporter:?}");
                let entry = symbols
                    .free_functions()
                    .find(|entry| entry.name().as_single_component() == Some("Run"))
                    .unwrap();
                let ir::Stmt::Return(Some(expr), _) =
                    unit.functions[entry.key()].block.stmts.back().unwrap()
                else {
                    panic!("missing return")
                };
                let ir::Expr::Call { call, .. } = &**expr else {
                    panic!("{expr:?}")
                };
                let ir::Call::Instance { method, .. } = &**call else {
                    panic!("{call:?}")
                };
                assert_eq!(method.parent().simple_name(), expected_parent, "{arg}");
                assert_eq!(
                    symbols[*method].type_().params()[0].type_().to_string(),
                    expected_param,
                    "{arg}"
                );
            },
        );
    }
}

#[test]
fn strong_parameter_dominates_weak_parameter_for_a_strong_argument() {
    analyze(
        "class Base {
           public static func Pick(value: Base) -> Int32 = 1;
           public static func Pick(value: wref<Base>) -> Int32 = 2;
         }
         class Child extends Base {}
         func Run(value: Child) -> Int32 { return Child.Pick(value); }",
        |codes, targets| {
            assert_eq!(codes, ["CALLING_BASE_STATIC_METHOD"], "{codes:?}");
            assert_eq!(targets, ["static Base(Base)"], "{targets:?}");
        },
    );
}

#[test]
fn weak_parameter_stays_ambiguous_for_a_weak_argument() {
    analyze(
        "class Base {
           public static func Pick(value: Base) -> Int32 = 1;
           public static func Pick(value: wref<Base>) -> Int32 = 2;
         }
         class Child extends Base {}
         func Run(value: wref<Child>) -> Int32 { return Child.Pick(value); }",
        |codes, _| {
            assert_eq!(codes, ["MULTIPLE_MATCHING_OVERLOADS"], "{codes:?}");
        },
    );
}

#[test]
fn weak_parameter_stays_ambiguous_through_an_inferred_element() {
    // Element types surface as inference variables, whose evidence lives in the
    // lower bound; a weak element must still block the strong parameter.
    analyze(
        "class Base {
           public static func Pick(value: Base) -> Int32 = 1;
           public static func Pick(value: wref<Base>) -> Int32 = 2;
         }
         class Child extends Base {}
         func Run(weakValue: wref<Child>) -> Int32 {
           let values = [weakValue];
           return Child.Pick(values[0]);
         }",
        |codes, _| {
            assert_eq!(codes, ["MULTIPLE_MATCHING_OVERLOADS"], "{codes:?}");
        },
    );
}

#[test]
fn strong_parameter_dominates_for_an_explicit_ref_argument() {
    analyze(
        "class Base {
           public static func Pick(value: Base) -> Int32 = 1;
           public static func Pick(value: wref<Base>) -> Int32 = 2;
         }
         class Child extends Base {}
         func Run(value: ref<Child>) -> Int32 { return Child.Pick(value); }",
        |codes, targets| {
            assert_eq!(codes, ["CALLING_BASE_STATIC_METHOD"], "{codes:?}");
            assert_eq!(targets, ["static Base(Base)"], "{targets:?}");
        },
    );
}

#[test]
fn strong_parameter_dominates_for_an_inferred_strong_local() {
    analyze(
        "class Base {
           public static func Pick(value: Base) -> Int32 = 1;
           public static func Pick(value: wref<Base>) -> Int32 = 2;
         }
         class Child extends Base {}
         func Run() -> Int32 { let value = new Child(); return Child.Pick(value); }",
        |codes, targets| {
            assert_eq!(codes, ["CALLING_BASE_STATIC_METHOD"], "{codes:?}");
            assert_eq!(targets, ["static Base(Base)"], "{targets:?}");
        },
    );
}

#[test]
fn explicit_strong_reference_dominates_a_class_handle_by_covariance() {
    // `ref<T>` is erased to `T` for ordinary classes, so the explicit strong
    // form only survives for `@mixedRef` classes. A strong argument then prefers
    // the more specific strong reference, just like a bare class handle.
    analyze(
        "@mixedRef() class Base {}
         @mixedRef() class Child extends Base {}
         class Host {
           public static func Pick(value: ref<Child>) -> Int32 = 1;
           public static func Pick(value: Base) -> Int32 = 2;
         }
         func Run(value: ref<Child>) -> Int32 { return Host.Pick(value); }",
        |codes, targets| {
            assert!(codes.is_empty(), "{codes:?}");
            assert_eq!(targets, ["static Host(ref<Child>)"], "{targets:?}");
        },
    );
}

#[test]
fn equal_strong_forms_stay_ambiguous_in_either_order() {
    for declarations in [
        "public static func Pick(value: ref<Child>) -> Int32 = 1;
         public static func Pick(value: Child) -> Int32 = 2;",
        "public static func Pick(value: Child) -> Int32 = 2;
         public static func Pick(value: ref<Child>) -> Int32 = 1;",
    ] {
        analyze(
            &format!(
                "@mixedRef() class Child {{}}
                 class Host {{ {declarations} }}
                 func Run(value: ref<Child>) -> Int32 {{ return Host.Pick(value); }}"
            ),
            |codes, _| {
                assert_eq!(codes, ["MULTIPLE_MATCHING_OVERLOADS"], "{codes:?}");
            },
        );
    }
}
