use std::borrow::Cow;

use redscript_compiler_api::ast::SourceMap;
use redscript_compiler_api::{SourceMapExt, TypeFlagRegistry, TypeId};
use redscript_compiler_backend::CompilationInputs;
use redscript_compiler_frontend::{CompileErrorReporter, TypeInterner, infer_from_sources};
use redscript_io::{
    Class, ClassFlags, Definition, Function, IndexedDefinition, ScriptBundle, Type, TypeIndex,
    TypeKind, Visibility,
};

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
fn recursive_type_fields_emit_single_type_definitions() {
    // `Holder` is emitted before `Node` and is the first thing to request the
    // outer type, so `Node`'s own self-reference is resolved while that outer
    // type is still being emitted.
    for (field, mangled, kind, element) in [
        ("ref<Node>", "ref:Node", "ref", "Node"),
        ("wref<Node>", "wref:Node", "weak_ref", "Node"),
        ("array<Node>", "array:ref:Node", "array", "ref:Node"),
        (
            "script_ref<Node>",
            "script_ref:ref:Node",
            "script_ref",
            "ref:Node",
        ),
        ("[Node; 2]", "ref:Node[2]", "static_array", "ref:Node"),
    ] {
        let source = format!(
            "public class Holder extends IScriptable {{
               public let node: {field};
             }}
             public class Node extends IScriptable {{
               public let next: {field};
             }}"
        );
        let bundle = compile(&[("recursive.reds", source.as_str())]);
        for name in ["Node", mangled] {
            assert_eq!(
                count_types(&bundle, name),
                1,
                "expected exactly one type {name}"
            );
        }

        // Every wrapper/collection type must appear after its inner element
        // type in the pool: the game resolves pool types in index order and
        // crashes if a collection (especially StaticArray) precedes its
        // element type.
        let (index, typ) = single_indexed_type(&bundle, mangled);
        assert_eq!(kind_name(typ.kind()), kind, "{mangled}");
        let inner = match typ.kind() {
            TypeKind::Ref(inner)
            | TypeKind::WeakRef(inner)
            | TypeKind::Array(inner)
            | TypeKind::ScriptRef(inner) => inner,
            TypeKind::StaticArray { element_type, size } => {
                assert_eq!(size, 2, "{mangled}");
                element_type
            }
            other => panic!("unexpected kind {other:?} for {mangled}"),
        };
        assert_ne!(inner, TypeIndex::UNDEFINED, "{mangled} element type");
        assert!(
            u32::from(inner) < u32::from(index),
            "{mangled} ({index:?}) must follow its element type {element} ({inner:?})"
        );
        assert_eq!(&*bundle[bundle[inner].name()], element, "{mangled}");
    }
}

#[test]
fn collection_types_follow_their_element_types_in_pool() {
    // Nested collections and static arrays of composite types must always be
    // emitted after their element types (including across recursive cycles),
    // with no duplicate type definitions.
    let bundle = compile(&[(
        "collections.reds",
        "public class Elem extends IScriptable {}
         public class Holder extends IScriptable {
           public let matParams: [array<ref<Elem>>; 3];
           public let weakArr: [wref<Elem>; 4];
           public let nestedStatic: [[Float; 7]; 3];
           public let nestedDyn: array<array<ref<Elem>>>;
           public let dynOfStatic: array<[Int32; 4]>;
           public let cyclic: [array<ref<Node>>; 3];
           public let mutual: [array<ref<Alpha>>; 2];
         }
         public class Node extends IScriptable {
           public let next: [array<ref<Node>>; 3];
         }
         public class Alpha extends IScriptable {
           public let betas: [array<ref<Beta>>; 2];
         }
         public class Beta extends IScriptable {
           public let alphas: [array<ref<Alpha>>; 2];
         }",
    )]);

    for name in [
        "array:ref:Elem[3]",
        "array:ref:Elem",
        "wref:Elem[4]",
        "Float[7][3]",
        "array:array:ref:Elem",
        "array:Int32[4]",
        "array:ref:Node[3]",
        "array:ref:Node",
        "array:ref:Alpha[2]",
        "array:ref:Beta[2]",
    ] {
        assert_eq!(
            count_types(&bundle, name),
            1,
            "expected exactly one type {name}"
        );
    }

    for def in bundle.indexed_definitions() {
        let IndexedDefinition::Type(index, typ) = def else {
            continue;
        };
        let inner = match typ.kind() {
            TypeKind::Ref(inner)
            | TypeKind::WeakRef(inner)
            | TypeKind::Array(inner)
            | TypeKind::ScriptRef(inner)
            | TypeKind::StaticArray {
                element_type: inner,
                ..
            } => inner,
            TypeKind::Primitive | TypeKind::Class => continue,
        };
        assert_ne!(inner, TypeIndex::UNDEFINED);
        assert!(
            u32::from(inner) < u32::from(index),
            "type {} ({index:?}) references forward element {} ({inner:?})",
            bundle[typ.name()],
            bundle[bundle[inner].name()],
        );
    }
}

#[test]
fn ref_and_weak_ref_share_one_class_type_definition() {
    // Both `ref<T>` and `wref<T>` need a `Class`-kinded definition of `T`
    // alongside their own reference type.
    for (strong, weak) in [("ref<Node>", "wref<Node>"), ("wref<Node>", "ref<Node>")] {
        let source = format!(
            "public class Node extends IScriptable {{
               public let strong: {strong};
               public let weak: {weak};
             }}"
        );
        let bundle = compile(&[("refs.reds", source.as_str())]);

        for name in ["Node", "ref:Node", "wref:Node"] {
            assert_eq!(
                count_types(&bundle, name),
                1,
                "expected exactly one type {name}"
            );
        }

        let strong = single_type(&bundle, "ref:Node");
        let weak = single_type(&bundle, "wref:Node");
        let (TypeKind::Ref(strong_class), TypeKind::WeakRef(weak_class)) =
            (strong.kind(), weak.kind())
        else {
            panic!("expected ref and weak_ref kinds");
        };
        assert_eq!(
            strong_class, weak_class,
            "ref:Node and wref:Node must share the class type"
        );
        assert_eq!(kind_name(bundle[strong_class].kind()), "class");
        assert_eq!(&*bundle[bundle[strong_class].name()], "Node");
    }
}

#[test]
fn existing_class_types_are_reused_by_references() {
    // A bundle that already defines `NativeThing` must not gain another
    // definition of it when scripts reference the class, whichever definitions
    // it holds and in whichever order they were emitted.
    for definitions in [
        NativeDefinitions::ClassOnly,
        NativeDefinitions::ClassThenReferences,
        NativeDefinitions::ReferencesThenClass,
    ] {
        let mut seeded_class = TypeIndex::UNDEFINED;
        let bundle = compile_with(
            &[(
                "use.reds",
                "public class Holder extends IScriptable {
                   public let strong: ref<NativeThing>;
                   public let weak: wref<NativeThing>;
                   public func Echo(t: NativeThing) -> NativeThing { return t; }
                 }",
            )],
            |bundle| seeded_class = define_native_class(bundle, definitions),
        );

        let (classes, refs, weak_refs) = class_definitions(&bundle, "NativeThing");
        assert_eq!(classes, [seeded_class], "{definitions:?}: classes");
        assert_eq!(refs, [seeded_class], "{definitions:?}: refs");
        assert_eq!(weak_refs, [seeded_class], "{definitions:?}: weak_refs");
    }
}

/// Collects the `Class` type indices for `name`, alongside the target indices
/// of every `ref` and `wref` definition referencing it.
fn class_definitions(
    bundle: &ScriptBundle<'_>,
    name: &str,
) -> (Vec<TypeIndex>, Vec<TypeIndex>, Vec<TypeIndex>) {
    let mut classes = Vec::new();
    let mut refs = Vec::new();
    let mut weak_refs = Vec::new();
    for def in bundle.indexed_definitions() {
        let IndexedDefinition::Type(index, typ) = def else {
            continue;
        };
        match typ.kind() {
            TypeKind::Class if &*bundle[typ.name()] == name => classes.push(index),
            TypeKind::Ref(inner) if &*bundle[bundle[inner].name()] == name => refs.push(inner),
            TypeKind::WeakRef(inner) if &*bundle[bundle[inner].name()] == name => {
                weak_refs.push(inner);
            }
            _ => {}
        }
    }
    (classes, refs, weak_refs)
}

/// The definitions a loaded bundle may already hold for a native class.
#[derive(Debug, Clone, Copy)]
enum NativeDefinitions {
    ClassOnly,
    ClassThenReferences,
    ReferencesThenClass,
}

/// Defines `NativeThing` as a class plus the given type definitions, returning
/// its `Class`-kinded `TypeIndex`.
fn define_native_class(bundle: &mut ScriptBundle<'_>, definitions: NativeDefinitions) -> TypeIndex {
    let name = bundle.cnames_mut().add("NativeThing");
    bundle.define(Class::new(name, Visibility::Public, ClassFlags::default()));
    match definitions {
        NativeDefinitions::ClassOnly => bundle.define(Type::new(name, TypeKind::Class)),
        NativeDefinitions::ClassThenReferences => {
            let class = bundle.define(Type::new(name, TypeKind::Class));
            bundle.define(Type::new(name, TypeKind::Ref(class)));
            bundle.define(Type::new(name, TypeKind::WeakRef(class)));
            class
        }
        NativeDefinitions::ReferencesThenClass => {
            // Reserved first so the references can point at the class type
            // emitted after them.
            let strong = bundle.define(Type::new(name, TypeKind::Ref(TypeIndex::UNDEFINED)));
            let weak = bundle.define(Type::new(name, TypeKind::WeakRef(TypeIndex::UNDEFINED)));
            let class = bundle.define(Type::new(name, TypeKind::Class));
            bundle[strong] = Type::new(name, TypeKind::Ref(class));
            bundle[weak] = Type::new(name, TypeKind::WeakRef(class));
            class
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
    compile_with(files, |_| {})
}

/// Compiles `files` against a bundle seeded with native definitions.
fn compile_with(
    files: &[(&str, &str)],
    seed: impl FnOnce(&mut ScriptBundle<'_>),
) -> ScriptBundle<'static> {
    let sources = source_map(files);

    let interner = TypeInterner::default();
    let mut bundle = ScriptBundle::default();
    let name = bundle.cnames_mut().add("IScriptable");
    bundle.define(Class::new(name, Visibility::Public, ClassFlags::default()));
    seed(&mut bundle);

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

/// Asserts exactly one type definition is named `name` and returns it.
fn single_type<'a>(bundle: &'a ScriptBundle<'a>, name: &str) -> &'a Type {
    single_indexed_type(bundle, name).1
}

/// Asserts exactly one type definition is named `name` and returns its index and definition.
fn single_indexed_type<'a>(bundle: &'a ScriptBundle<'a>, name: &str) -> (TypeIndex, &'a Type) {
    let types = bundle
        .indexed_definitions()
        .filter_map(|def| match def {
            IndexedDefinition::Type(index, typ) if &*bundle[typ.name()] == name => {
                Some((index, typ))
            }
            _ => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(types.len(), 1, "expected exactly one type {name}");
    types[0]
}

fn count_types(bundle: &ScriptBundle<'_>, name: &str) -> usize {
    bundle
        .definitions()
        .filter(|def| matches!(def, Definition::Type(typ) if &*bundle[typ.name()] == name))
        .count()
}

fn kind_name(kind: TypeKind) -> &'static str {
    match kind {
        TypeKind::Primitive => "primitive",
        TypeKind::Class => "class",
        TypeKind::Ref(_) => "ref",
        TypeKind::WeakRef(_) => "weak_ref",
        TypeKind::Array(_) => "array",
        TypeKind::StaticArray { .. } => "static_array",
        TypeKind::ScriptRef(_) => "script_ref",
    }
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
