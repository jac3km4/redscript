use redscript_community_ast::{ItemQualifiers, SourceMap};
use redscript_compiler_frontend::{
    Aggregate, AnnotationUsage, Diagnostic, DiagnosticReporter, FunctionType, Method, MethodFlags,
    Symbols, Type, TypeDef, TypeInterner, TypeSchema, Visibility, infer_from_sources, predef,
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
    run_patch_diagnostics_with_authored(source, target, None)
}

/// Variant of [`run_patch_diagnostics`] that models a bundle-loaded target with
/// an authored visibility distinct from the normalized one.
fn run_patch_diagnostics_with_authored(
    source: &str,
    target: MethodFlags,
    authored_visibility: Option<Visibility>,
) -> Vec<(String, String)> {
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
        )
        .with_authored_visibility(authored_visibility),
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
fn patch_visibility_uses_bundle_authored_visibility() {
    for (source, authored, unused) in [
        (
            "@replaceMethod(Owner) protected func Value() {}",
            Visibility::Protected,
            false,
        ),
        (
            "@wrapMethod(Owner) private func Value() {}",
            Visibility::Private,
            false,
        ),
        (
            "@replaceMethod(Owner) protected func Value() {}",
            Visibility::Private,
            true,
        ),
        (
            "@wrapMethod(Owner) private func Value() {}",
            Visibility::Protected,
            true,
        ),
    ] {
        let diagnostics = run_patch_diagnostics_with_authored(
            source,
            MethodFlags::new().with_visibility(Visibility::Public),
            Some(authored),
        );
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

    // A context error is reported even when the arguments are malformed.
    let diagnostics = run_diagnostics("@acceptStaticArrays(1) func Test() {}");
    assert!(
        diagnostics.iter().any(|(code, message)| {
            code == "INVALID_ANN_USE"
                && message == "`acceptStaticArrays` is not a valid annotation in this context"
        }),
        "{diagnostics:?}"
    );
}

#[test]
fn accept_static_arrays_with_a_patch_annotation_is_a_conflict() {
    for source in [
        "@acceptStaticArrays() @replaceMethod(Unknown) func Value() {}",
        "@acceptStaticArrays(1) @replaceMethod(Unknown) func Value() {}",
    ] {
        let diagnostics = run_diagnostics(source);
        assert!(
            diagnostics.iter().any(|(code, message)| {
                code == "INVALID_ANN_USE"
                    && message
                        == "the annotations on this declaration are incompatible with each other"
            }),
            "{source}: {diagnostics:?}"
        );
        // The conflict is reported instead of a usage error for the argument.
        assert!(
            !diagnostics
                .iter()
                .any(|(_, message)| message == &AnnotationUsage::AcceptStaticArrays.to_string()),
            "{source}: {diagnostics:?}"
        );
    }
}

#[test]
fn accept_static_arrays_requires_an_array_signature() {
    let sources = SourceMap::new();
    sources.push_boot(
        "boot.reds",
        "@acceptStaticArrays()
@intrinsic(IsDefined)
func Fake(value: AnyRef) -> Bool",
    );
    let interner = TypeInterner::default();
    let mut reporter = DiagnosticReporter::default();
    infer_from_sources(
        &sources,
        Symbols::with_default_types(),
        &mut reporter,
        &interner,
    );
    assert!(
        reporter.reported().iter().any(|diagnostic| matches!(
            diagnostic,
            Diagnostic::UnknownAnnotation("acceptStaticArrays", _)
        )),
        "{:?}",
        reporter.reported(),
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
fn malformed_patch_annotations_do_not_become_free_functions() {
    for source in [
        "@addMethod(1) func Value() {}",
        "@replaceMethod() func Value() {}",
        "@wrapMethod(1) func Value() { wrappedMethod(); }",
    ] {
        let diagnostics = run_diagnostics(source);
        assert_eq!(
            diagnostics
                .iter()
                .filter(|(code, _)| code == "INVALID_ANN_USE")
                .count(),
            1,
            "{source}: {diagnostics:?}"
        );
        // A malformed patch must not be lowered as an ordinary free function,
        // so no unresolved `wrappedMethod` or duplicate symbol can follow.
        assert_eq!(diagnostics.len(), 1, "{source}: {diagnostics:?}");
    }
}

#[test]
fn a_malformed_patch_annotation_still_conflicts_with_a_valid_one() {
    let diagnostics = run_patch_diagnostics(
        "@addMethod(1) @replaceMethod(Owner) func Value() {}",
        MethodFlags::new(),
    );
    assert_eq!(
        diagnostics
            .iter()
            .filter(|(code, _)| code == "INVALID_ANN_USE")
            .count(),
        2,
        "{diagnostics:?}"
    );
}

#[test]
fn module_scoped_patches_do_not_define_free_functions() {
    let diagnostics = run_diagnostics(
        "module M
@addMethod(IScriptable) func Added() {}
func Use() { Added(); }",
    );
    // The added method lives on `IScriptable`, so an unqualified call must not
    // resolve against a leftover module-scoped free-function slot.
    assert!(
        diagnostics.iter().any(|(code, _)| code == "UNRESOLVED_REF"),
        "{diagnostics:?}"
    );
}

#[test]
fn malformed_add_field_does_not_report_a_module_scope_error() {
    let diagnostics = run_diagnostics("@addField(\"Owner\") let value: Int32;");
    assert!(
        diagnostics
            .iter()
            .any(|(code, _)| code == "INVALID_ANN_USE"),
        "{diagnostics:?}"
    );
    // The rejected annotation already explains the failure; the module-scope
    // advice would be misleading and is a fatal diagnostic.
    assert!(
        !diagnostics
            .iter()
            .any(|(code, _)| code == "UNEXPECTED_ITEM"),
        "{diagnostics:?}"
    );
}

#[test]
fn fields_without_add_field_still_report_a_module_scope_error() {
    let diagnostics = run_diagnostics("let value: Int32;");
    assert!(
        diagnostics
            .iter()
            .any(|(code, _)| code == "UNEXPECTED_ITEM"),
        "{diagnostics:?}"
    );
}

#[test]
fn a_malformed_add_field_still_conflicts_with_a_valid_one() {
    let diagnostics = run_diagnostics("@addField(1) @addField(Owner) let value: Int32;");
    assert!(
        diagnostics.iter().any(|(code, _)| code == "DUP_ANNOTATION"),
        "{diagnostics:?}"
    );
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
    ] {
        let diagnostics = run_diagnostics(code);
        assert!(
            diagnostics
                .iter()
                .any(|(code, message)| code == "INVALID_ANN_USE"
                    && message == &AnnotationUsage::Hint.to_string()),
            "{code}: {diagnostics:?}",
        );
    }

    for code in [
        "@hint(\"text\") class Invalid {}",
        "@hint(\"text\") struct Invalid {}",
        "@hint(\"text\") enum Invalid { A = 0 }",
        "@hint(\"text\") func Invalid() {}",
        "@hint(\"text\") import Missing",
        "class Owner { @hint(\"text\") func Invalid() {} }",
    ] {
        let diagnostics = run_diagnostics(code);
        assert!(
            diagnostics
                .iter()
                .any(|(code, message)| code == "INVALID_ANN_USE"
                    && message == "`hint` is not a valid annotation in this context"),
            "{code}: {diagnostics:?}",
        );
    }
}

#[test]
fn malformed_annotation_arguments_explain_the_expected_form() {
    for (source, usage) in [
        ("@if() func Test() {}", AnnotationUsage::If),
        ("@if(true, false) func Test() {}", AnnotationUsage::If),
        (
            "@wrapMethod(1) func Value() {}",
            AnnotationUsage::WrapMethod,
        ),
        (
            "@replaceMethod() func Value() {}",
            AnnotationUsage::ReplaceMethod,
        ),
        ("@addMethod(1) func Value() {}", AnnotationUsage::AddMethod),
        (
            "@addField(\"Owner\") let value: Int32;",
            AnnotationUsage::AddField,
        ),
        ("@neverRef(1) class Value {}", AnnotationUsage::NeverRef),
        ("@mixedRef(\"a\") class Value {}", AnnotationUsage::MixedRef),
        (
            "@nameImplementation(Foo) class Value {}",
            AnnotationUsage::NameImplementation,
        ),
        (
            "class Owner { @runtimeProperty(\"onlyOne\") let value: Int32; }",
            AnnotationUsage::RuntimeProperty,
        ),
        ("@profile(1) func Test() {}", AnnotationUsage::Profile),
        ("@deriveNew(1) class Value {}", AnnotationUsage::DeriveNew),
        (
            "@privateConstructor() class Value {}",
            AnnotationUsage::PrivateConstructor,
        ),
    ] {
        let diagnostics = run_diagnostics(source);
        assert!(
            diagnostics
                .iter()
                .any(|(code, message)| code == "INVALID_ANN_USE" && message == &usage.to_string()),
            "{source}: {diagnostics:?}",
        );
    }
}

#[test]
fn malformed_intrinsic_arguments_are_explained_in_the_boot_library() {
    // `@intrinsic` outside boot is rejected as a whole item, so the argument
    // shape is only checked in the compiler-provided boot library.
    let sources = SourceMap::new();
    sources.push_boot("boot.reds", "@intrinsic()\nfunc Fake()");
    let interner = TypeInterner::default();
    let mut reporter = DiagnosticReporter::default();
    infer_from_sources(
        &sources,
        Symbols::with_default_types(),
        &mut reporter,
        &interner,
    );
    assert!(
        reporter.reported().iter().any(|diagnostic| matches!(
            diagnostic,
            Diagnostic::InvalidAnnotationUsage(AnnotationUsage::Intrinsic, _)
        )),
        "{:?}",
        reporter.reported(),
    );
}

#[test]
fn abstract_and_final_are_consumed_by_structs() {
    for source in [
        "abstract struct Value {}",
        "final struct Value {}",
        "abstract final struct Value {}",
        "abstract native struct Value {}",
        "final native struct Value {}",
    ] {
        let diagnostics = run_diagnostics(source);
        assert!(
            !diagnostics
                .iter()
                .any(|(code, _)| code == "UNUSED_ITEM_QUALIFIERS"),
            "{source}: {diagnostics:?}"
        );
    }
}

#[test]
fn abstract_struct_cannot_be_instantiated() {
    let diagnostics = run_diagnostics("abstract struct Value {} func Test() { new Value(); }");
    assert_eq!(
        diagnostics,
        [(
            "INVALID_NEW_USE".into(),
            "`Value` is abstract and cannot be instantiated".into(),
        )]
    );
}

#[test]
fn abstract_class_message_stays_structural() {
    let diagnostics = run_diagnostics("abstract class Value {} func Test() { new Value(); }");
    assert_eq!(
        diagnostics,
        [(
            "INVALID_NEW_USE".into(),
            "`Value` is abstract and cannot be instantiated".into(),
        )]
    );
}

#[test]
fn abstract_struct_constructor_cannot_be_used() {
    let diagnostics = run_diagnostics("abstract struct Value {} func Test() { Value(); }");
    assert_eq!(
        diagnostics,
        [(
            "INVALID_NEW_USE".into(),
            "`Value` is abstract and cannot be instantiated".into(),
        )]
    );
}

#[test]
fn abstract_never_ref_class_constructor_cannot_be_used() {
    let diagnostics =
        run_diagnostics("@neverRef() abstract class Value {} func Test() { Value(); }");
    assert_eq!(
        diagnostics,
        [(
            "INVALID_NEW_USE".into(),
            "`Value` is abstract and cannot be instantiated".into(),
        )]
    );
}

#[test]
fn abstract_struct_default_values_are_allowed() {
    // Structs cannot be inherited, so an abstract struct still needs to work as
    // the type of a default-valued local or field; only explicit `new` and
    // constructor calls are rejected.
    let diagnostics = run_diagnostics("abstract struct Value {} func Test() { let value: Value; }");
    assert!(
        !diagnostics
            .iter()
            .any(|(code, _)| code == "INVALID_NEW_USE"),
        "{diagnostics:?}"
    );
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}

#[test]
fn failed_resolution_does_not_report_qualifiers_as_unused() {
    // Qualifiers are classified only after the declaration resolves, so a type
    // or annotation error must not add a misleading unused-qualifier warning.
    for source in [
        "class Owner { editable let value: Missing; }",
        "@addField(Missing) editable let value: Int32;",
        "@addField(1) static let value: Int32;",
        "static @wrapMethod(Missing) func Value() {}",
        "static @replaceMethod(1) func Value() {}",
        "static let value: Int32;",
    ] {
        let diagnostics = run_diagnostics(source);
        assert!(
            !diagnostics
                .iter()
                .any(|(code, _)| code == "UNUSED_ITEM_QUALIFIERS"),
            "{source}: {diagnostics:?}"
        );
    }
}

#[test]
fn unused_visibility_underlines_the_declaration_name() {
    for (source, expected) in [
        ("protected class Value {\n  let field: Int32;\n}", "Value"),
        ("protected struct Value {\n  let field: Int32;\n}", "Value"),
        ("protected enum Value {\n  A = 0,\n}", "Value"),
    ] {
        let sources = SourceMap::new();
        let file = sources.push_back("invalid.reds", source);
        let interner = TypeInterner::default();
        let mut reporter = DiagnosticReporter::default();
        infer_from_sources(
            &sources,
            Symbols::with_default_types(),
            &mut reporter,
            &interner,
        );
        let span = reporter
            .reported()
            .iter()
            .find_map(|diagnostic| match diagnostic {
                Diagnostic::UnusedVisibility(_, span) => Some(*span),
                _ => None,
            })
            .unwrap_or_else(|| panic!("{source}: {:?}", reporter.reported()));
        assert_eq!(span.file, file, "{source}");
        assert_eq!(
            &source[span.start as usize..span.end as usize],
            expected,
            "{source}"
        );
    }
}
