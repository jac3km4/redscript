use redscript_compiler_api::ast::SourceMap;
use redscript_compiler_api::{DiagnosticReporter, SourceMapExt, TypeFlagRegistry};
use redscript_compiler_backend::CompilationInputs;
use redscript_compiler_frontend::{TypeInterner, infer_from_sources, ir};
use redscript_io::{
    Class, ClassFlags, Function, FunctionFlags, Parameter, ParameterFlags, ScriptBundle, Type,
    TypeIndex, TypeKind, Visibility,
};

/// Defines a native struct with static methods whose first parameter is
/// `script_ref<Struct>`, so loading it generates an instance forwarder per
/// overload.
fn native_bundle(argument_types: &[&'static str]) -> ScriptBundle<'static> {
    let mut bundle = ScriptBundle::default();
    let name = bundle.cnames_mut().add("IScriptable");
    bundle.define(Class::new(name, Visibility::Public, ClassFlags::default()));

    let name = bundle.cnames_mut().add("inkWidgetRef");
    let class = bundle.define(Class::new(
        name,
        Visibility::Public,
        ClassFlags::default().with_is_struct(true),
    ));
    let class_type = bundle.define(Type::new(name, TypeKind::Class));
    let script_ref: TypeIndex = bundle.define(Type::new(name, TypeKind::ScriptRef(class_type)));
    let int_name = bundle.cnames_mut().add("Int32");
    let int_type = bundle.define(Type::new(int_name, TypeKind::Primitive));

    for (index, argument_type) in argument_types.iter().enumerate() {
        let argument_name = ["argument0", "argument1"][index];
        let argument_type_name = bundle.cnames_mut().add(*argument_type);
        let argument_type = bundle.define(Type::new(argument_type_name, TypeKind::Primitive));
        let method_name = bundle.cnames_mut().add("SetTintColor");
        let function = Function::new(
            method_name,
            Visibility::Public,
            FunctionFlags::default()
                .with_is_native(true)
                .with_is_static(true),
        )
        .with_class(Some(class))
        .with_return_type(Some(int_type))
        .with_source(None);
        let function = bundle.define_and_init(function, |bundle, function_index, function| {
            let argument = bundle.cnames_mut().add(argument_name);
            let receiver = bundle.cnames_mut().add("self");
            let parameters = [
                Parameter::new(
                    receiver,
                    function_index,
                    script_ref,
                    ParameterFlags::default(),
                ),
                Parameter::new(
                    argument,
                    function_index,
                    argument_type,
                    ParameterFlags::default(),
                ),
            ]
            .map(|parameter| bundle.define(parameter));
            function.with_parameters(parameters)
        });
        bundle[class].add_method(function);
    }
    bundle
}

fn forwarder_count(bundle: &ScriptBundle<'static>) -> usize {
    let interner = TypeInterner::default();
    let symbols =
        CompilationInputs::load_without_mapping(bundle, &interner, &TypeFlagRegistry::default())
            .unwrap();
    let aggregate = symbols[interner.intern("inkWidgetRef")]
        .schema()
        .as_aggregate()
        .unwrap();
    aggregate
        .methods()
        .by_name("SetTintColor")
        .filter(|entry| entry.func().flags().is_static_forwarder())
        .count()
}

#[test]
fn overloaded_static_script_ref_methods_get_a_forwarder_each() {
    assert_eq!(forwarder_count(&native_bundle(&["Int32", "Bool"])), 2);
}

#[test]
fn a_single_static_script_ref_method_still_gets_a_forwarder() {
    assert_eq!(forwarder_count(&native_bundle(&["Int32"])), 1);
}

#[test]
fn patches_do_not_target_synthetic_static_forwarders() {
    let bundle = native_bundle(&["Int32"]);
    let interner = TypeInterner::default();
    let symbols =
        CompilationInputs::load_without_mapping(&bundle, &interner, &TypeFlagRegistry::default())
            .unwrap();

    let sources = SourceMap::new();
    sources.populate_boot_lib();
    sources.push_back(
        "patch.reds",
        "@replaceMethod(inkWidgetRef)
func SetTintColor(value: Int32) -> Int32 { return value; }",
    );
    let mut reporter = DiagnosticReporter::default();
    drop(infer_from_sources(
        &sources,
        symbols,
        &mut reporter,
        &interner,
    ));
    let diagnostics = reporter.into_reported();
    assert!(
        diagnostics
            .iter()
            .any(|diagnostic| diagnostic.code() == "INVALID_ANN_USE"),
        "{diagnostics:?}"
    );
}

#[test]
fn member_style_calls_resolve_to_an_overloaded_forwarder() {
    let bundle = native_bundle(&["Int32", "Bool"]);
    let interner = TypeInterner::default();
    let symbols =
        CompilationInputs::load_without_mapping(&bundle, &interner, &TypeFlagRegistry::default())
            .unwrap();

    let sources = SourceMap::new();
    sources.populate_boot_lib();
    sources.push_back(
        "forwarders.reds",
        "func Use(w: inkWidgetRef) -> Int32 { return w.SetTintColor(true); }",
    );
    let mut reporter = DiagnosticReporter::default();
    let (unit, symbols) = infer_from_sources(&sources, symbols, &mut reporter, &interner);
    let diagnostics = reporter.into_reported();
    assert!(
        diagnostics.iter().all(|diagnostic| !diagnostic.is_error()),
        "{diagnostics:?}"
    );

    let entry = symbols
        .free_functions()
        .find(|entry| entry.name().to_string() == "Use")
        .unwrap();
    let function = &unit.functions[entry.key()];
    let ir::Stmt::Return(Some(expr), _) = function.block.stmts.back().unwrap() else {
        panic!("expected a return");
    };
    let ir::Expr::Call { call, .. } = &**expr else {
        panic!("expected a call");
    };
    let ir::Call::Static { method, args, .. } = &**call else {
        panic!("expected a forwarded static call");
    };
    assert!(symbols[*method].flags().is_static());
    assert_eq!(symbols[*method].type_().params().len(), 2);
    assert_eq!(args.len(), 2);
}
