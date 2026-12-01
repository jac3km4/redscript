use std::borrow::Cow;

use redscript_compiler_api::ast::SourceMap;
use redscript_compiler_api::{SourceMapExt, TypeFlagRegistry, TypeId};
use redscript_compiler_backend::CompilationInputs;
use redscript_compiler_frontend::{CompileErrorReporter, TypeInterner, infer_from_sources};
use redscript_io::{Class, ClassFlags, Definition, Function, ScriptBundle, Visibility};

/// Reproduces the order-dependent duplicate class from issue reports: the
/// subclass is declared before its base and the base refers back to it.
#[test]
fn subclass_before_base_with_ref_return_is_emitted_once() {
    let bundle = compile(&[(
        "repro.reds",
        "public class Child extends Base {
           public func Hello() -> Int32 { return 1; }
         }
         public class Base extends IScriptable {
           public func Hello() -> Int32 { return 0; }
           public func Get() -> ref<Child> { return null; }
         }",
    )]);

    let child = single_class(&bundle, "Child");
    let hello = method(&bundle, child, "Hello");
    assert!(
        !hello.body().is_empty(),
        "the emitted Child.Hello must keep its body"
    );
}

#[test]
fn subclass_before_base_with_ref_field_is_emitted_once() {
    let bundle = compile(&[(
        "field.reds",
        "public class Child extends Base {}
         public class Base extends IScriptable {
           public let m_child: ref<Child>;
         }",
    )]);

    single_class(&bundle, "Child");
}

#[test]
fn subclass_before_base_through_another_class_is_emitted_once() {
    let bundle = compile(&[(
        "chain.reds",
        "public class Child extends Base {}
         public class System extends IScriptable {
           public let m_child: ref<Child>;
         }
         public class Base extends IScriptable {
           public func GetSystem() -> ref<System> { return null; }
         }",
    )]);

    single_class(&bundle, "Child");
}

#[test]
fn recursive_reference_field_emits_single_type_definitions() {
    // `Holder` is emitted before `Node` and is the first thing to request
    // `ref:Node`, so `Node`'s own self-reference is resolved while the outer
    // reference type is still being emitted.
    for (keyword, mangled) in [("ref", "ref:Node"), ("wref", "wref:Node")] {
        let source = format!(
            "public class Holder extends IScriptable {{
               public let node: {keyword}<Node>;
             }}
             public class Node extends IScriptable {{
               public let next: {keyword}<Node>;
             }}"
        );
        let bundle = compile(&[("recursive.reds", source.as_str())]);
        for name in ["Node", mangled] {
            let count = bundle
                .definitions()
                .filter(|def| matches!(def, Definition::Type(typ) if &*bundle[typ.name()] == name))
                .count();
            assert_eq!(count, 1, "expected exactly one type {name}");
        }
    }
}

const MODULE_BASE: &str = "module M
import M.Remote.*

public class Base extends IScriptable {
  public func Hello() -> Int32 { return 0; }
  public func Get() -> ref<Child> { return null; }
}";

const MODULE_CHILD: &str = "module M.Remote
import M.*

public class Child extends Base {
  public func Hello() -> Int32 { return 1; }
}";

#[test]
fn cross_module_subclass_is_emitted_once() {
    for files in [
        [("base.reds", MODULE_BASE), ("child.reds", MODULE_CHILD)],
        [("child.reds", MODULE_CHILD), ("base.reds", MODULE_BASE)],
    ] {
        let bundle = compile(&files);
        let child = single_class(&bundle, "M.Remote.Child");
        assert!(!method(&bundle, child, "Hello").body().is_empty());
    }
}

#[test]
fn cross_module_resolution_order_follows_source_order() {
    for (files, expected) in [
        (
            [("base.reds", MODULE_BASE), ("child.reds", MODULE_CHILD)],
            ["M.Base", "M.Remote.Child"],
        ),
        (
            [("child.reds", MODULE_CHILD), ("base.reds", MODULE_BASE)],
            ["M.Remote.Child", "M.Base"],
        ),
    ] {
        let expected = expected.map(str::to_owned).to_vec();
        for _ in 0..20 {
            assert_eq!(
                resolved_class_names(&files),
                expected,
                "resolution order must not depend on hash map iteration order"
            );
        }
    }
}

fn resolved_class_names(files: &[(&str, &str)]) -> Vec<String> {
    let sources = source_map(files);
    let interner = TypeInterner::default();
    let mut bundle = ScriptBundle::default();
    let name = bundle.cnames_mut().add("IScriptable");
    bundle.define(Class::new(name, Visibility::Public, ClassFlags::default()));

    let (symbols, _) = CompilationInputs::load(&bundle, &interner, &TypeFlagRegistry::default())
        .unwrap()
        .into_inner();
    let mut reporter = CompileErrorReporter::default();
    let (unit, _) = infer_from_sources(&sources, symbols, &mut reporter, &interner);
    assert!(reporter.reported().is_empty(), "{:?}", reporter.reported());

    unit.classes
        .keys()
        .map(TypeId::as_str)
        .filter(|name| name.starts_with("M."))
        .map(Cow::into_owned)
        .collect()
}

fn compile(files: &[(&str, &str)]) -> ScriptBundle<'static> {
    let sources = source_map(files);

    let interner = TypeInterner::default();
    let mut bundle = ScriptBundle::default();
    let name = bundle.cnames_mut().add("IScriptable");
    bundle.define(Class::new(name, Visibility::Public, ClassFlags::default()));

    let (symbols, mappings) =
        CompilationInputs::load(&bundle, &interner, &TypeFlagRegistry::default())
            .unwrap()
            .into_inner();
    let mut reporter = CompileErrorReporter::default();
    let (unit, symbols) = infer_from_sources(&sources, symbols, &mut reporter, &interner);
    assert!(reporter.reported().is_empty(), "{:?}", reporter.reported());

    mappings
        .into_monomorphizer(&sources)
        .monomorphize(&unit, &symbols, &mut bundle)
        .unwrap();
    bundle.into_owned()
}

fn source_map(files: &[(&str, &str)]) -> SourceMap {
    let sources = SourceMap::new();
    sources.populate_boot_lib();
    for (name, source) in files {
        sources.push_back(*name, *source);
    }
    sources
}

/// Asserts exactly one class definition is named `name` and returns it.
fn single_class<'a>(bundle: &'a ScriptBundle<'a>, name: &str) -> &'a Class {
    let classes = bundle
        .definitions()
        .filter_map(|def| match def {
            Definition::Class(class) if &*bundle[class.name()] == name => Some(class),
            _ => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(classes.len(), 1, "expected exactly one class {name}");
    classes[0]
}

fn method<'a>(bundle: &'a ScriptBundle<'a>, class: &Class, name: &str) -> &'a Function<'a> {
    class
        .methods()
        .iter()
        .map(|&index| &bundle[index])
        .find(|func| bundle[func.name()].starts_with(name))
        .unwrap_or_else(|| panic!("missing method {name}"))
}
