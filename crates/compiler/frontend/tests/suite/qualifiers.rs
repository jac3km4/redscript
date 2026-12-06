use redscript_community_ast::{ItemQualifiers, SourceMap};
use redscript_compiler_frontend::{
    Aggregate, Diagnostic, DiagnosticReporter, FunctionType, Method, MethodFlags, Symbols, Type,
    TypeDef, TypeInterner, TypeSchema, Visibility, infer_from_sources, predef,
};

#[test]
fn qualifiers_are_checked_per_declaration() {
    for (spelling, qualifier) in [
        ("editable", ItemQualifiers::EDITABLE),
        ("instanceeditable", ItemQualifiers::INSTANCE_EDITABLE),
        ("inlined", ItemQualifiers::INLINE),
        ("replicated", ItemQualifiers::REPLICATED),
        ("testonly", ItemQualifiers::TEST_ONLY),
        ("const", ItemQualifiers::CONST),
    ] {
        for declaration in [
            "class Invalid {}",
            "struct Invalid {}",
            "enum Invalid { A = 0 }",
            "func Invalid() {}",
            "class Owner { QUALIFIER func Invalid() {} }",
            "import Missing",
        ] {
            if (qualifier == ItemQualifiers::TEST_ONLY
                && matches!(declaration, "class Invalid {}" | "struct Invalid {}"))
                || (qualifier == ItemQualifiers::CONST
                    && declaration == "class Owner { QUALIFIER func Invalid() {} }")
            {
                continue;
            }
            let code = if declaration.contains("QUALIFIER") {
                declaration.replace("QUALIFIER", spelling)
            } else {
                format!("{spelling} {declaration}")
            };
            let sources = SourceMap::new();
            sources.push_back("invalid.reds", code);
            let interner = TypeInterner::default();
            let mut reporter = DiagnosticReporter::default();
            infer_from_sources(
                &sources,
                Symbols::with_default_types(),
                &mut reporter,
                &interner,
            );
            let unused = reporter
                .reported()
                .iter()
                .filter_map(|diagnostic| match diagnostic {
                    Diagnostic::UnusedItemQualifiers(flags, _) => Some(*flags),
                    _ => None,
                })
                .collect::<Vec<_>>();
            assert_eq!(unused, [qualifier], "{spelling} {declaration}");
        }
    }
}

fn run_diagnostics(source: &str) -> Vec<(String, String)> {
    let sources = SourceMap::new();
    sources.push_back("invalid.reds", source);
    let interner = TypeInterner::default();
    let mut reporter = DiagnosticReporter::default();
    infer_from_sources(
        &sources,
        Symbols::with_default_types(),
        &mut reporter,
        &interner,
    );
    reporter
        .into_reported()
        .into_iter()
        .map(|diagnostic| (diagnostic.code().to_owned(), diagnostic.to_string()))
        .collect()
}

/// Runs diagnostics against a scripted `Owner.Value` method carrying `target`,
/// so patch declarations resolve to a real target instead of an unknown class.
fn run_patch_diagnostics(source: &str, target: MethodFlags) -> Vec<(String, String)> {
    let sources = SourceMap::new();
    sources.push_back("invalid.reds", source);
    let interner = TypeInterner::default();
    let mut symbols = Symbols::with_default_types();
    let mut aggregate = Aggregate::default();
    aggregate.methods_mut().add(
        "Value",
        Method::new(
            target,
            FunctionType::new([], [], Type::nullary(predef::VOID)),
            None,
            [],
            None,
        ),
    );
    symbols.add_type(
        interner.intern("Owner"),
        TypeDef::new([], TypeSchema::Aggregate(aggregate.into()), []),
    );
    let mut reporter = DiagnosticReporter::default();
    infer_from_sources(&sources, symbols, &mut reporter, &interner);
    reporter
        .into_reported()
        .into_iter()
        .map(|diagnostic| (diagnostic.code().to_owned(), diagnostic.to_string()))
        .collect()
}

#[test]
fn unknown_annotations_are_rejected_on_every_item_kind() {
    for source in [
        "@unknown() import Missing",
        "@unknown() enum Invalid { A = 0 }",
        "@unknown() class Invalid {}",
        "@unknown() struct Invalid {}",
        "@unknown() func Invalid() {}",
        "@unknown() class Owner { @unknown() func Invalid() {} }",
        "@unknown() class Owner { @unknown() let value: Int32; }",
        "@unknown() class Owner { @unknown() default value = 1; let value: Int32; }",
        "@unknown() default value = 1;",
    ] {
        let diagnostics = run_diagnostics(source);
        assert!(
            diagnostics
                .iter()
                .any(|(code, message)| code == "INVALID_ANN_USE" && message.contains("`unknown`")),
            "{source}: {diagnostics:?}"
        );
    }
}

#[test]
fn known_annotations_are_rejected_on_incompatible_items() {
    for (source, name) in [
        ("@addMethod(A) import Missing", "addMethod"),
        ("@neverRef() enum Invalid { A = 0 }", "neverRef"),
        (
            "class Owner { @addMethod(Owner) func Invalid() {} }",
            "addMethod",
        ),
        (
            "class Owner { @runtimeProperty(\"a\", \"b\") func Invalid() {} }",
            "runtimeProperty",
        ),
        ("class Owner { @hint(\"x\") func Invalid() {} }", "hint"),
        ("@hint(\"x\") func Invalid() {}", "hint"),
    ] {
        let diagnostics = run_diagnostics(source);
        assert!(
            diagnostics.iter().any(|(code, message)| {
                code == "INVALID_ANN_USE" && message.contains(&format!("`{name}`"))
            }),
            "{source}: {diagnostics:?}"
        );
    }
}

#[test]
fn reference_annotations_only_apply_to_classes() {
    for annotation in ["neverRef", "mixedRef"] {
        let source = format!("@{annotation}() struct Value {{}}");
        let diagnostics = run_diagnostics(&source);
        assert!(
            diagnostics.iter().any(|(code, message)| {
                code == "INVALID_ANN_USE" && message.contains(&format!("`{annotation}`"))
            }),
            "{source}: {diagnostics:?}"
        );
    }

    let diagnostics = run_diagnostics("@neverRef() @mixedRef() class Value {}");
    assert!(
        diagnostics
            .iter()
            .any(|(code, _)| code == "INVALID_ANN_USE"),
        "{diagnostics:?}"
    );
}

#[test]
fn profile_is_only_consumed_for_bodied_functions() {
    let diagnostics = run_diagnostics("@profile(\"x\") func Test() {}");
    assert!(
        !diagnostics
            .iter()
            .any(|(_, message)| message.contains("`profile`")),
        "{diagnostics:?}"
    );

    for source in [
        "@profile(\"x\") native func Native() -> Int32;",
        "native class Owner { @profile(\"x\") native func Native(); }",
        "abstract class Owner { @profile(\"x\") func Abstract(); }",
    ] {
        let diagnostics = run_diagnostics(source);
        assert!(
            diagnostics
                .iter()
                .any(|(_, message)| message.contains("`profile`")),
            "{source}: {diagnostics:?}"
        );
    }
}

#[test]
fn duplicate_consumed_annotations_are_reported() {
    for source in [
        "@profile(\"a\") @profile(\"b\") func Test() {}",
        "class Owner { @hint(\"a\") @hint(\"b\") let value: Int32; }",
        "@neverRef() @neverRef() class Value {}",
        "@deriveNew() @deriveNew() class Value {}",
        "@addField(Unknown) @addField(Other) let value: Int32;",
    ] {
        let diagnostics = run_diagnostics(source);
        assert!(
            diagnostics.iter().any(|(code, _)| code == "DUP_ANNOTATION"),
            "{source}: {diagnostics:?}"
        );
    }
}

#[test]
fn patch_methods_report_unused_item_qualifiers() {
    for (source, target, keyword) in [
        (
            "@replaceMethod(Owner) static func Value() {}",
            MethodFlags::new(),
            Some("`static`"),
        ),
        (
            "@wrapMethod(Owner) final func Value() {}",
            MethodFlags::new(),
            Some("`final`"),
        ),
        (
            "@replaceMethod(Owner) editable func Value() {}",
            MethodFlags::new(),
            Some("`editable`"),
        ),
        (
            "@replaceMethod(Owner) static func Value() {}",
            MethodFlags::new().with_is_static(true),
            None,
        ),
        (
            "@wrapMethod(Owner) final func Value() {}",
            MethodFlags::new().with_is_final(true),
            None,
        ),
        (
            "@replaceMethod(Owner) const func Value() {}",
            MethodFlags::new().with_is_const(true),
            None,
        ),
    ] {
        let diagnostics = run_patch_diagnostics(source, target);
        match keyword {
            Some(keyword) => assert!(
                diagnostics
                    .iter()
                    .any(|(code, message)| code == "UNUSED_ITEM_QUALIFIERS"
                        && message.contains(keyword)),
                "{source}: {diagnostics:?}"
            ),
            None => assert!(
                !diagnostics
                    .iter()
                    .any(|(code, _)| code == "UNUSED_ITEM_QUALIFIERS"),
                "{source}: {diagnostics:?}"
            ),
        }
    }
}

#[test]
fn patch_visibility_is_checked_against_the_target() {
    for (source, target, unused) in [
        (
            "@replaceMethod(Owner) public func Value() {}",
            MethodFlags::new().with_visibility(Visibility::Public),
            false,
        ),
        (
            "@wrapMethod(Owner) private func Value() {}",
            MethodFlags::new().with_visibility(Visibility::Private),
            false,
        ),
        (
            "@replaceMethod(Owner) public func Value() {}",
            MethodFlags::new().with_visibility(Visibility::Private),
            true,
        ),
        (
            "@wrapMethod(Owner) protected func Value() {}",
            MethodFlags::new().with_visibility(Visibility::Public),
            true,
        ),
    ] {
        let diagnostics = run_patch_diagnostics(source, target);
        assert_eq!(
            diagnostics
                .iter()
                .any(|(code, _)| code == "UNUSED_VISIBILITY"),
            unused,
            "{source}: {diagnostics:?}"
        );
    }
}

#[test]
fn accept_static_arrays_requires_an_intrinsic() {
    let diagnostics = run_diagnostics("@acceptStaticArrays() func Test() {}");
    assert!(
        diagnostics.iter().any(|(code, message)| {
            code == "INVALID_ANN_USE"
                && message == "`acceptStaticArrays` is not a valid annotation in this context"
        }),
        "{diagnostics:?}"
    );

    // A lone misplaced annotation must not claim the surrounding annotations
    // conflict with each other.
    let diagnostics = run_diagnostics("@acceptStaticArrays(1) func Test() {}");
    assert!(
        diagnostics.iter().any(|(code, message)| {
            code == "INVALID_ANN_USE" && message.contains("`acceptStaticArrays`")
        }),
        "{diagnostics:?}"
    );
}

#[test]
fn accept_static_arrays_with_a_patch_annotation_is_a_conflict() {
    let diagnostics =
        run_diagnostics("@acceptStaticArrays() @replaceMethod(Unknown) func Value() {}");
    assert!(
        diagnostics.iter().any(|(code, message)| {
            code == "INVALID_ANN_USE"
                && message == "the annotations on this declaration are incompatible with each other"
        }),
        "{diagnostics:?}"
    );
}

#[test]
fn patch_methods_reject_conversion_intent() {
    for source in [
        "@replaceMethod(Unknown) explicit func Value() {}",
        "@wrapMethod(Unknown) implicit func Value() {}",
        "@addMethod(Unknown) explicit func Value() {}",
    ] {
        let diagnostics = run_diagnostics(source);
        assert!(
            diagnostics
                .iter()
                .any(|(_, message)| message
                    .contains("conversion declarations must be free functions")),
            "{source}: {diagnostics:?}"
        );
    }
}

#[test]
fn visibility_is_reported_when_it_has_no_effect() {
    for source in [
        "public import Missing",
        "protected import Missing",
        "protected class Invalid {}",
        "protected struct Invalid {}",
        "protected enum Invalid { A = 0 }",
        "protected func Invalid() {}",
        "public default value = 1;",
        "class Owner { public default value = 1; let value: Int32; }",
    ] {
        let diagnostics = run_diagnostics(source);
        assert!(
            diagnostics
                .iter()
                .any(|(code, _)| code == "UNUSED_VISIBILITY"),
            "{source}: {diagnostics:?}"
        );
    }

    let diagnostics = run_diagnostics("public class Valid {}");
    assert!(
        !diagnostics
            .iter()
            .any(|(code, _)| code == "UNUSED_VISIBILITY"),
        "{diagnostics:?}"
    );
}

#[test]
fn visibility_is_consumed_by_add_method() {
    let diagnostics =
        run_diagnostics("native class Owner {}\nprotected @addMethod(Owner) func Value() {}");
    assert!(
        !diagnostics
            .iter()
            .any(|(code, _)| code == "UNUSED_VISIBILITY"),
        "{diagnostics:?}"
    );
}

#[test]
fn hints_require_one_string_argument_and_a_field() {
    for code in [
        "class Invalid { @hint() let value: Int32; }",
        "class Invalid { @hint(1) let value: Int32; }",
        "class Invalid { @hint(\"a\", \"b\") let value: Int32; }",
        "@hint(\"text\") class Invalid {}",
        "@hint(\"text\") struct Invalid {}",
        "@hint(\"text\") enum Invalid { A = 0 }",
        "@hint(\"text\") func Invalid() {}",
        "@hint(\"text\") import Missing",
        "class Owner { @hint(\"text\") func Invalid() {} }",
    ] {
        let sources = SourceMap::new();
        sources.push_back("invalid.reds", code);
        let interner = TypeInterner::default();
        let mut reporter = DiagnosticReporter::default();
        infer_from_sources(
            &sources,
            Symbols::with_default_types(),
            &mut reporter,
            &interner,
        );
        assert!(
            reporter
                .reported()
                .iter()
                .any(|d| matches!(d, Diagnostic::UnknownAnnotation("hint", _))),
            "{code}: {:?}",
            reporter.reported(),
        );
    }
}
