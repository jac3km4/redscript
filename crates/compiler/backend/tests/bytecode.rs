use std::cell::RefCell;
use std::fmt;
use std::path::Path;

use indexmap::IndexSet;
use redscript_compiler_api::ast::SourceMap;
use redscript_compiler_api::{
    DiagnosticReporter, Diagnostics, SourceMapExt, TypeFlagRegistry, TypeInterner,
};
use redscript_compiler_backend::CompilationInputs;
use redscript_compiler_frontend::infer_from_sources;
use redscript_io::{
    CNameIndex, Class, ClassFlags, ClassIndex, Definition, EnumIndex, EnumValueIndex, FieldIndex,
    Function, FunctionFlags, FunctionIndex, IndexedDefinition, Instr, LocalIndex, Parameter,
    ParameterFlags, ParameterIndex, ResourceIndex, ScriptBundle, StringIndex, TweakDbIndex, Type,
    TypeIndex, TypeKind, Visibility,
};

#[test]
fn bytecode() {
    insta::glob!("data/*.reds", |path| {
        insta::assert_snapshot!(compile(path, |_| {}));
    });
}

#[test]
fn short_circuit() {
    let path =
        Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/data/short-circuit/operators.reds");
    let bytecode = compile(&path, |bundle| {
        let name = bundle.cnames_mut().add("Bool");
        let bool_type = bundle.define(Type::new(name, TypeKind::Primitive));
        for name in ["OperatorLogicAnd", "OperatorLogicOr"] {
            let name = bundle.cnames_mut().add(name);
            let flags = FunctionFlags::default()
                .with_is_native(true)
                .with_is_static(true)
                .with_is_final(true);
            let function = Function::new(name, Visibility::Public, flags)
                .with_source(None)
                .with_return_type(Some(bool_type));
            bundle.define_and_init(function, |bundle, index, function| {
                let parameters = [("lhs", false), ("rhs", true)].map(|(name, short_circuit)| {
                    let name = bundle.cnames_mut().add(name);
                    let flags = ParameterFlags::default().with_is_short_circuit(short_circuit);
                    bundle.define(Parameter::new(name, index, bool_type, flags))
                });
                function.with_parameters(parameters)
            });
        }
    });
    insta::assert_snapshot!(bytecode);
}

#[test]
fn source_short_circuit() {
    let path = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/data/short-circuit/source.reds");
    insta::assert_snapshot!(compile(&path, |_| {}));
}

#[test]
fn lazy_intrinsics_fail_closed() {
    // `@intrinsic` is reserved for the boot library, so the fixture is
    // registered as compiler-provided declarations rather than as a source file.
    let path =
        Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/data/short-circuit/intrinsic.reds");
    let sources = SourceMap::new();
    sources.push_boot("intrinsic.reds", std::fs::read_to_string(&path).unwrap());
    assert!(
        compile_sources(&sources, |_| {}, &path)
            .starts_with("assembly error: cannot generate code for intrinsic `Equals`")
    );
}

#[test]
fn loop_empty_array_literal_clears_each_iteration() {
    let path = data_path("loop-empty-array.reds");
    let output = compile(&path, |_| {});
    assert!(!output.contains("assembly error"), "{output}");
    assert!(output.contains("array.clear"), "{output}");
}

#[test]
fn array_default_initialization_clears_only_when_repeated() {
    // The VM default-constructs function-local storage as an empty array, so an
    // entry-only declaration needs no reset. A declaration that can run again on
    // a loop back edge must clear the previous iteration's contents.
    let entry = compile(&data_path("entry-array-default.reds"), |_| {});
    assert!(!entry.contains("assembly error"), "{entry}");
    assert!(entry.contains("array.push"), "{entry}");
    assert!(!entry.contains("array.clear"), "{entry}");

    let looped = compile(&data_path("loop-array-default.reds"), |_| {});
    assert!(!looped.contains("assembly error"), "{looped}");
    assert!(looped.contains("array.clear"), "{looped}");
}

#[test]
fn fixed_size_array_intrinsics_emit_static_instructions() {
    let sources = SourceMap::new();
    sources.populate_boot_lib();
    sources.push_back(
        "static-arrays.reds",
        "
        func Use(a: [Int32; 3]) -> Int32 {
            let size = ArraySize(a);
            let first = ArrayFindFirst(a, 2);
            let last = ArrayFindLast(a, 2);
            let contains = ArrayContains(a, 2);
            let count = ArrayCount(a, 2);
            let tail = ArrayLast(a);
            return 0;
        }
        ",
    );
    let output = compile_sources(&sources, |_| {}, Path::new("static-arrays.reds"));
    assert!(!output.contains("assembly error"), "{output}");
    for instruction in [
        "static_array.size",
        "static_array.find_first",
        "static_array.find_last",
        "static_array.contains",
        "static_array.count",
        "static_array.last",
    ] {
        assert!(
            output.contains(instruction),
            "missing {instruction}\n{output}"
        );
    }
    assert!(output.contains("Int32[3]"), "{output}");
}

#[test]
fn intermediate_wrappers_preserve_const() {
    let sources = SourceMap::new();
    sources.populate_boot_lib();
    sources.push_back(
        "wrappers.reds",
        "
        @wrapMethod(Host) public const func Read() -> Int32 { return wrappedMethod(); }
        @wrapMethod(Host) public const func Read() -> Int32 { return wrappedMethod(); }
        @wrapMethod(Host) public const func Read() -> Int32 { return wrappedMethod(); }
        ",
    );

    let interner = TypeInterner::default();
    let mut bundle = ScriptBundle::default();
    let name = bundle.cnames_mut().add("IScriptable");
    bundle.define(Class::new(name, Visibility::Public, ClassFlags::default()));
    let name = bundle.cnames_mut().add("Int32");
    let int_t = bundle.define(Type::new(name, TypeKind::Primitive));
    let name = bundle.cnames_mut().add("Host");
    let host = bundle.define(Class::new(name, Visibility::Public, ClassFlags::default()));
    let name = bundle.cnames_mut().add("Read");
    let method = bundle.define(
        Function::new(
            name,
            Visibility::Public,
            FunctionFlags::default().with_is_const(true),
        )
        .with_class(Some(host))
        .with_return_type(Some(int_t)),
    );
    bundle[host] = bundle[host].clone().with_methods([method]);

    let (symbols, mappings) =
        CompilationInputs::load(&bundle, &interner, &TypeFlagRegistry::default())
            .unwrap()
            .into_inner();
    let mut reporter = DiagnosticReporter::default();
    let (unit, symbols) = infer_from_sources(&sources, symbols, &mut reporter, &interner);
    let diagnostics = reporter.into_reported();
    assert_eq!(
        diagnostics.iter().filter(|d| d.is_error()).count(),
        0,
        "{}",
        Diagnostics::from(diagnostics)
    );

    mappings
        .into_monomorphizer(&sources)
        .monomorphize(&unit, &symbols, &mut bundle)
        .unwrap();

    let wrappers = bundle
        .definitions()
        .filter_map(|definition| match definition {
            Definition::Function(function)
                if bundle[function.name()].starts_with("Read$wrapper") =>
            {
                Some((
                    bundle[function.name()].to_string(),
                    function.flags().is_const(),
                ))
            }
            _ => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(wrappers.len(), 3, "{wrappers:?}");
    assert!(
        wrappers.iter().all(|(_, is_const)| *is_const),
        "{wrappers:?}"
    );
}

fn data_path(relative: &str) -> std::path::PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/data")
        .join(relative)
}

#[test]
fn callback_overrides_added_method_and_reentrant_base() {
    let sources = SourceMap::new();
    sources.populate_boot_lib();
    sources.push_back(
        "callbacks.reds",
        "
        @addMethod(IScriptable)
        protected cb func OnAdded() -> Bool {
            return true;
        }

        class Base extends IScriptable {
            let child: ref<Derived>;

            protected cb func OnBase() -> Bool {
                return false;
            }
        }

        class Derived extends Base {
            protected cb func OnAdded() -> Bool {
                return false;
            }

            protected cb func OnBase() -> Bool {
                return true;
            }
        }
        ",
    );

    let interner = TypeInterner::default();
    let mut bundle = ScriptBundle::default();
    let name = bundle.cnames_mut().add("IScriptable");
    bundle.define(Class::new(name, Visibility::Public, ClassFlags::default()));

    let (symbols, mappings) =
        CompilationInputs::load(&bundle, &interner, &TypeFlagRegistry::default())
            .unwrap()
            .into_inner();
    let mut reporter = DiagnosticReporter::default();
    let (unit, symbols) = infer_from_sources(&sources, symbols, &mut reporter, &interner);
    let diagnostics = reporter.into_reported();
    assert_eq!(
        diagnostics.iter().filter(|d| d.is_error()).count(),
        0,
        "{}",
        Diagnostics::from(diagnostics),
    );

    mappings
        .into_monomorphizer(&sources)
        .monomorphize(&unit, &symbols, &mut bundle)
        .unwrap();

    let find_method = |cls_name: &str, method_name: &str| {
        bundle
            .indexed_definitions()
            .find_map(|def| match def {
                IndexedDefinition::Function(idx, func)
                    if func
                        .class()
                        .is_some_and(|cls| &*bundle[bundle[cls].name()] == cls_name)
                        && &*bundle[func.name()] == method_name =>
                {
                    Some((idx, func))
                }
                _ => None,
            })
            .unwrap()
    };

    let (added_base_idx, _) = find_method("IScriptable", "OnAdded");
    let (_, added_derived) = find_method("Derived", "OnAdded");
    assert_eq!(added_derived.base_method(), Some(added_base_idx));

    let (on_base_idx, _) = find_method("Base", "OnBase");
    let (_, on_base_derived) = find_method("Derived", "OnBase");
    assert_eq!(on_base_derived.base_method(), Some(on_base_idx));
}

#[test]
fn wrapped_callback_helpers_are_not_callbacks() {
    // The game invokes every callback on a class that accepts an event, so a
    // generated `$wrapperN` helper flagged as a callback runs the wrapped body
    // a second time.
    let sources = SourceMap::new();
    sources.populate_boot_lib();
    sources.push_back(
        "wrappers.reds",
        "
        @wrapMethod(Native)
        protected cb func OnWrap() -> Bool {
            return wrappedMethod();
        }

        @wrapMethod(Native)
        protected cb func OnWrap() -> Bool {
            return wrappedMethod();
        }
        ",
    );

    let interner = TypeInterner::default();
    let mut bundle = ScriptBundle::default();
    let name = bundle.cnames_mut().add("IScriptable");
    bundle.define(Class::new(name, Visibility::Public, ClassFlags::default()));
    let name = bundle.cnames_mut().add("Bool");
    let bool_t = bundle.define(Type::new(name, TypeKind::Primitive));
    let name = bundle.cnames_mut().add("Native");
    let native = bundle.define(Class::new(
        name,
        Visibility::Public,
        ClassFlags::default().with_is_native(true),
    ));
    let name = bundle.cnames_mut().add("OnWrap");
    let method = bundle.define(
        Function::new(
            name,
            Visibility::Protected,
            FunctionFlags::default().with_is_callback(true),
        )
        .with_class(Some(native))
        .with_return_type(Some(bool_t)),
    );
    bundle[native] = bundle[native].clone().with_methods([method]);

    let (symbols, mappings) =
        CompilationInputs::load(&bundle, &interner, &TypeFlagRegistry::default())
            .unwrap()
            .into_inner();
    let mut reporter = DiagnosticReporter::default();
    let (unit, symbols) = infer_from_sources(&sources, symbols, &mut reporter, &interner);
    let diagnostics = reporter.into_reported();
    assert_eq!(
        diagnostics.iter().filter(|d| d.is_error()).count(),
        0,
        "{}",
        Diagnostics::from(diagnostics),
    );

    mappings
        .into_monomorphizer(&sources)
        .monomorphize(&unit, &symbols, &mut bundle)
        .unwrap();

    let methods: Vec<_> = bundle
        .indexed_definitions()
        .filter_map(|def| match def {
            IndexedDefinition::Function(_, func) if bundle[func.name()].starts_with("OnWrap") => {
                Some((bundle[func.name()].to_string(), func))
            }
            _ => None,
        })
        .collect();
    assert_eq!(methods.len(), 3);
    for (name, func) in methods {
        if name == "OnWrap" {
            assert!(func.flags().is_callback());
        } else {
            assert!(!func.flags().is_callback(), "{name} is a callback");
            assert_eq!(func.base_method(), None, "{name} has a base method");
        }
    }
}

fn compile(path: &Path, seed: impl FnOnce(&mut ScriptBundle<'_>)) -> String {
    let sources = SourceMap::from_files([path]).unwrap();
    sources.populate_boot_lib();
    compile_sources(&sources, seed, path)
}

fn compile_sources(
    sources: &SourceMap,
    seed: impl FnOnce(&mut ScriptBundle<'_>),
    path: &Path,
) -> String {
    let interner = TypeInterner::default();
    let mut bundle = ScriptBundle::default();
    seed(&mut bundle);
    let name = bundle.cnames_mut().add("IScriptable");
    bundle.define(Class::new(name, Visibility::Public, ClassFlags::default()));

    let (symbols, mappings) =
        CompilationInputs::load(&bundle, &interner, &TypeFlagRegistry::default())
            .unwrap()
            .into_inner();
    let mut reporter = DiagnosticReporter::default();
    let (unit, symbols) = infer_from_sources(sources, symbols, &mut reporter, &interner);
    let diagnostics = reporter.into_reported();
    assert_eq!(
        diagnostics.iter().filter(|d| d.is_error()).count(),
        0,
        "{}: {}",
        Diagnostics::from(diagnostics),
        path.display()
    );

    let bundle_len = bundle.definitions().len();
    match mappings
        .into_monomorphizer(sources)
        .monomorphize(&unit, &symbols, &mut bundle)
    {
        Ok(()) => BytecodePrinter::new(&bundle, bundle_len).to_string(),
        Err(error) => {
            let mut output = format!("assembly error: {error}\n");
            if let Some(span) = error.span() {
                let file = sources.get(span.file).unwrap();
                let (line, line_start) = file.line_and_offset(span.start);
                output.push_str(&format!(
                    "at {}:{}: {:?}\n",
                    line + 1,
                    span.start - line_start + 1,
                    file.span_contents(span)
                ));
            }
            output
        }
    }
}

#[derive(Debug)]
struct BytecodePrinter<'a> {
    bundle: &'a ScriptBundle<'a>,
    offset: usize,
    indices: RefCell<Indices<'a>>,
}

impl<'a> BytecodePrinter<'a> {
    fn new(bundle: &'a ScriptBundle<'a>, offset: usize) -> Self {
        Self {
            bundle,
            offset,
            indices: RefCell::new(Indices::new(bundle)),
        }
    }
}

impl fmt::Display for BytecodePrinter<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let mut indices = self.indices.borrow_mut();

        for def in self.bundle.indexed_definitions().skip(self.offset) {
            let IndexedDefinition::Function(i, func) = def else {
                continue;
            };

            write!(f, "// ")?;
            if let Some(class) = func.class() {
                write!(f, "{}::", self.bundle[self.bundle[class].name()])?;
            }
            writeln!(
                f,
                "{} (f{})",
                self.bundle[func.name()],
                indices.functions.insert_full(i).0
            )?;

            for instr in func.body().code_iter() {
                match instr.unwrap() {
                    Instr::CNameConst(idx) => {
                        writeln!(
                            f,
                            "cname.const {} {:?}",
                            indices.names.insert_full(idx).0,
                            self.bundle[idx]
                        )?;
                    }
                    Instr::EnumConst { enum_, value } => {
                        writeln!(
                            f,
                            "enum.const {} {}",
                            indices.enum_(enum_),
                            indices.enum_value(value)
                        )?;
                    }
                    Instr::StringConst(idx) => {
                        writeln!(
                            f,
                            "string.const {} {:?}",
                            indices.string(idx),
                            self.bundle[idx]
                        )?;
                    }
                    Instr::TweakDbIdConst(idx) => {
                        writeln!(
                            f,
                            "tweakdb.const {} {:?}",
                            indices.tweakdb(idx),
                            self.bundle[idx]
                        )?;
                    }
                    Instr::ResourceConst(idx) => {
                        writeln!(
                            f,
                            "resource.const {} {:?}",
                            indices.resource(idx),
                            self.bundle[idx]
                        )?;
                    }
                    Instr::Local(idx) => {
                        writeln!(f, "local {}", indices.local(idx))?;
                    }
                    Instr::Param(idx) => {
                        writeln!(f, "param {}", indices.param(idx))?;
                    }
                    Instr::ObjectField(idx) => {
                        writeln!(f, "object.field {}", indices.field(idx))?;
                    }
                    Instr::Switch(switch) => {
                        writeln!(
                            f,
                            "{} j{}",
                            Instr::Switch(switch.clone()),
                            switch.first_case()
                        )?;
                    }
                    Instr::Construct { arg_count, class } => {
                        writeln!(f, "struct.new {} {}", arg_count, indices.class(class))?;
                    }
                    Instr::InvokeStatic {
                        exit,
                        line,
                        function,
                        flags,
                    } => {
                        writeln!(
                            f,
                            "invoke.static j{} l{} f{} {}",
                            exit.target(),
                            line,
                            indices.function(function),
                            flags
                        )?;
                    }
                    Instr::InvokeVirtual {
                        exit,
                        line,
                        function,
                        flags,
                    } => {
                        writeln!(
                            f,
                            "invoke.virtual j{} l{} f{} {}",
                            exit.target(),
                            line,
                            indices.name(function),
                            flags
                        )?;
                    }
                    Instr::StructField(idx) => {
                        writeln!(f, "struct.field {}", indices.field(idx))?;
                    }
                    Instr::Equals(idx) => {
                        writeln!(f, "eq {}", indices.type_(idx))?;
                    }
                    Instr::RefStringEqualsString(idx) => {
                        writeln!(f, "refstr.eq {}", indices.type_(idx))?;
                    }
                    Instr::StringEqualsRefString(idx) => {
                        writeln!(f, "str.eq {}", indices.type_(idx))?;
                    }
                    Instr::NotEquals(idx) => {
                        writeln!(f, "neq {}", indices.type_(idx))?;
                    }
                    Instr::RefStringNotEqualsString(idx) => {
                        writeln!(f, "refstr.neq {}", indices.type_(idx))?;
                    }
                    Instr::StringNotEqualsRefString(idx) => {
                        writeln!(f, "str.neq {}", indices.type_(idx))?;
                    }
                    Instr::New(idx) => {
                        writeln!(f, "object.new {}", indices.class(idx))?;
                    }
                    Instr::ArrayClear(idx) => writeln!(f, "array.clear {}", indices.type_(idx))?,
                    Instr::ArraySize(idx) => writeln!(f, "array.size {}", indices.type_(idx))?,
                    Instr::ArrayResize(idx) => writeln!(f, "array.resize {}", indices.type_(idx))?,
                    Instr::ArrayFindFirst(idx) => {
                        writeln!(f, "array.find_first {}", indices.type_(idx))?;
                    }
                    Instr::ArrayFindFirstFast(idx) => {
                        writeln!(f, "array.find_first_fast {}", indices.type_(idx))?;
                    }
                    Instr::ArrayFindLast(idx) => {
                        writeln!(f, "array.find_last {}", indices.type_(idx))?;
                    }
                    Instr::ArrayFindLastFast(idx) => {
                        writeln!(f, "array.find_last_fast {}", indices.type_(idx))?;
                    }
                    Instr::ArrayContains(idx) => {
                        writeln!(f, "array.contains {}", indices.type_(idx))?;
                    }
                    Instr::ArrayContainsFast(idx) => {
                        writeln!(f, "array.contains_fast {}", indices.type_(idx))?;
                    }
                    Instr::ArrayCount(idx) => writeln!(f, "array.count {}", indices.type_(idx))?,
                    Instr::ArrayCountFast(idx) => {
                        writeln!(f, "array.count_fast {}", indices.type_(idx))?;
                    }
                    Instr::ArrayPush(idx) => writeln!(f, "array.push {}", indices.type_(idx))?,
                    Instr::ArrayPop(idx) => writeln!(f, "array.pop {}", indices.type_(idx))?,
                    Instr::ArrayInsert(idx) => writeln!(f, "array.insert {}", indices.type_(idx))?,
                    Instr::ArrayRemove(idx) => writeln!(f, "array.remove {}", indices.type_(idx))?,
                    Instr::ArrayRemoveFast(idx) => {
                        writeln!(f, "array.remove_fast {}", indices.type_(idx))?;
                    }
                    Instr::ArrayGrow(idx) => writeln!(f, "array.grow {}", indices.type_(idx))?,
                    Instr::ArrayErase(idx) => writeln!(f, "array.erase {}", indices.type_(idx))?,
                    Instr::ArrayEraseFast(idx) => {
                        writeln!(f, "array.erase_fast {}", indices.type_(idx))?;
                    }
                    Instr::ArrayLast(idx) => writeln!(f, "array.last {}", indices.type_(idx))?,
                    Instr::ArrayElement(idx) => {
                        writeln!(f, "array.element {}", indices.type_(idx))?;
                    }
                    Instr::ArraySort(idx) => writeln!(f, "array.sort {}", indices.type_(idx))?,
                    Instr::ArraySortByPredicate(idx) => {
                        writeln!(f, "array.sort_by {}", indices.type_(idx))?;
                    }
                    Instr::StaticArraySize(idx) => {
                        writeln!(f, "static_array.size {}", indices.type_(idx))?;
                    }
                    Instr::StaticArrayFindFirst(idx) => {
                        writeln!(f, "static_array.find_first {}", indices.type_(idx))?;
                    }
                    Instr::StaticArrayFindFirstFast(idx) => {
                        writeln!(f, "static_array.find_first_fast {}", indices.type_(idx))?;
                    }
                    Instr::StaticArrayFindLast(idx) => {
                        writeln!(f, "static_array.find_last {}", indices.type_(idx))?;
                    }
                    Instr::StaticArrayFindLastFast(idx) => {
                        writeln!(f, "static_array.find_last_fast {}", indices.type_(idx))?;
                    }
                    Instr::StaticArrayContains(idx) => {
                        writeln!(f, "static_array.contains {}", indices.type_(idx))?;
                    }
                    Instr::StaticArrayContainsFast(idx) => {
                        writeln!(f, "static_array.contains_fast {}", indices.type_(idx))?;
                    }
                    Instr::StaticArrayCount(idx) => {
                        writeln!(f, "static_array.count {}", indices.type_(idx))?;
                    }
                    Instr::StaticArrayCountFast(idx) => {
                        writeln!(f, "static_array.count_fast {}", indices.type_(idx))?;
                    }
                    Instr::StaticArrayLast(idx) => {
                        writeln!(f, "static_array.last {}", indices.type_(idx))?;
                    }
                    Instr::StaticArrayElement(idx) => {
                        writeln!(f, "static_array.element {}", indices.type_(idx))?;
                    }
                    Instr::EnumToInt { enum_type, size } => {
                        writeln!(f, "enum.to_int {} {}", indices.type_(enum_type), size)?;
                    }
                    Instr::IntToEnum { enum_type, size } => {
                        writeln!(f, "enum.from_int {} {}", indices.type_(enum_type), size)?;
                    }
                    Instr::DynamicCast { class, is_weak } if is_weak => {
                        writeln!(f, "wref.dyncast {}", indices.class(class))?;
                    }
                    Instr::DynamicCast { class, .. } => {
                        writeln!(f, "ref.dyncast {}", indices.class(class))?;
                    }
                    Instr::ToString(idx) => {
                        writeln!(f, "to_string {}", indices.type_(idx))?;
                    }
                    Instr::ToVariant(idx) => {
                        writeln!(f, "variant.new {}", indices.type_(idx))?;
                    }
                    Instr::FromVariant(idx) => {
                        writeln!(f, "variant.extract {}", indices.type_(idx))?;
                    }
                    Instr::AsRef(idx) => {
                        writeln!(f, "as_ref {}", indices.type_(idx))?;
                    }
                    Instr::Deref(idx) => {
                        writeln!(f, "deref {}", indices.type_(idx))?;
                    }
                    other => writeln!(f, "{other}")?,
                }
            }

            writeln!(f)?;
        }

        Ok(())
    }
}

#[derive(Debug)]
struct Indices<'a> {
    bundle: &'a ScriptBundle<'a>,
    names: IndexSet<CNameIndex>,
    enums: IndexSet<EnumIndex>,
    enum_values: IndexSet<EnumValueIndex>,
    strings: IndexSet<StringIndex>,
    tweakdb_ids: IndexSet<TweakDbIndex>,
    resouces: IndexSet<ResourceIndex>,
    locals: IndexSet<LocalIndex>,
    params: IndexSet<ParameterIndex>,
    fields: IndexSet<FieldIndex>,
    classes: IndexSet<ClassIndex>,
    functions: IndexSet<FunctionIndex>,
    types: IndexSet<TypeIndex>,
}

impl<'a> Indices<'a> {
    fn new(bundle: &'a ScriptBundle<'a>) -> Self {
        Self {
            bundle,
            names: IndexSet::default(),
            enums: IndexSet::default(),
            enum_values: IndexSet::default(),
            strings: IndexSet::default(),
            tweakdb_ids: IndexSet::default(),
            resouces: IndexSet::default(),
            locals: IndexSet::default(),
            params: IndexSet::default(),
            fields: IndexSet::default(),
            classes: IndexSet::default(),
            functions: IndexSet::default(),
            types: IndexSet::default(),
        }
    }

    fn name(&mut self, index: CNameIndex) -> String {
        format!(
            "{} {:?}",
            self.names.insert_full(index).0,
            self.bundle[index]
        )
    }

    fn enum_(&mut self, index: EnumIndex) -> String {
        format!(
            "{} {:?}",
            self.enums.insert_full(index).0,
            self.bundle[self.bundle[index].name()]
        )
    }

    fn enum_value(&mut self, index: EnumValueIndex) -> String {
        let member = &self.bundle[index];
        format!(
            "{} {:?}::{} = {}",
            self.enum_values.insert_full(index).0,
            self.bundle[self.bundle[member.enum_()].name()],
            self.bundle[member.name()],
            member.value()
        )
    }

    fn string(&mut self, index: StringIndex) -> usize {
        self.strings.insert_full(index).0
    }

    fn tweakdb(&mut self, index: TweakDbIndex) -> usize {
        self.tweakdb_ids.insert_full(index).0
    }

    fn resource(&mut self, index: ResourceIndex) -> usize {
        self.resouces.insert_full(index).0
    }

    fn local(&mut self, index: LocalIndex) -> String {
        let local = &self.bundle[index];
        format!(
            "{} {:?}: {:?}",
            self.locals.insert_full(index).0,
            self.bundle[local.name()],
            self.bundle[self.bundle[local.type_()].name()]
        )
    }

    fn param(&mut self, index: ParameterIndex) -> String {
        let param = &self.bundle[index];
        format!(
            "{} {:?}: {:?}",
            self.params.insert_full(index).0,
            self.bundle[param.name()],
            self.bundle[self.bundle[param.type_()].name()]
        )
    }

    fn field(&mut self, index: FieldIndex) -> String {
        let field = &self.bundle[index];
        format!(
            "{} {}::{}: {:?}",
            self.fields.insert_full(index).0,
            self.bundle[self.bundle[field.class()].name()],
            self.bundle[field.name()],
            self.bundle[self.bundle[field.type_()].name()]
        )
    }

    fn class(&mut self, index: ClassIndex) -> String {
        format!(
            "{} {:?}",
            self.classes.insert_full(index).0,
            self.bundle[self.bundle[index].name()]
        )
    }

    fn function(&mut self, index: FunctionIndex) -> String {
        let function = &self.bundle[index];
        let owner = function
            .class()
            .map(|class| format!("{}::", self.bundle[self.bundle[class].name()]))
            .unwrap_or_default();
        format!(
            "{} {}{}",
            self.functions.insert_full(index).0,
            owner,
            self.bundle[function.name()]
        )
    }

    fn type_(&mut self, index: TypeIndex) -> String {
        format!(
            "{} {:?}",
            self.types.insert_full(index).0,
            self.bundle[self.bundle[index].name()]
        )
    }
}

fn monomorphize(sources: &SourceMap, path: &Path) -> ScriptBundle<'static> {
    let interner = TypeInterner::default();
    let mut bundle = ScriptBundle::default();
    let name = bundle.cnames_mut().add("IScriptable");
    bundle.define(Class::new(name, Visibility::Public, ClassFlags::default()));

    let (symbols, mappings) =
        CompilationInputs::load(&bundle, &interner, &TypeFlagRegistry::default())
            .unwrap()
            .into_inner();
    let mut reporter = DiagnosticReporter::default();
    let (unit, symbols) = infer_from_sources(sources, symbols, &mut reporter, &interner);
    let diagnostics = reporter.into_reported();
    assert_eq!(
        diagnostics.iter().filter(|d| d.is_error()).count(),
        0,
        "{}: {}",
        Diagnostics::from(diagnostics),
        path.display()
    );

    mappings
        .into_monomorphizer(sources)
        .monomorphize(&unit, &symbols, &mut bundle)
        .unwrap();
    bundle.into_owned()
}

fn bundle_function<'a>(bundle: &'a ScriptBundle<'static>, name: &str) -> &'a Function<'static> {
    bundle
        .indexed_definitions()
        .find_map(|def| match def {
            IndexedDefinition::Function(_, func)
                if bundle[func.name()].split(';').next() == Some(name) =>
            {
                Some(func)
            }
            _ => None,
        })
        .unwrap_or_else(|| panic!("missing function {name}"))
}

#[test]
fn any_ref_materializes_to_the_engine_root_in_bundles() {
    let sources = SourceMap::new();
    sources.populate_boot_lib();
    sources.push_back(
        "any-ref.reds",
        "
        func Local() -> IScriptable { let x = null; return x; }
        func Array() { let values = [null]; }
        func Variant() -> Variant { return ToVariant(null); }
        ",
    );
    let bundle = monomorphize(&sources, Path::new("any-ref.reds"));
    for def in bundle.definitions() {
        let name = &*bundle[def.name()];
        assert_ne!(name, "AnyRef", "synthetic AnyRef leaked into the bundle");
        assert_ne!(
            name, "ref:AnyRef",
            "synthetic AnyRef leaked into the bundle"
        );
    }
}

#[test]
fn fixed_size_array_intrinsics_define_static_array_types() {
    let sources = SourceMap::new();
    sources.populate_boot_lib();
    sources.push_back(
        "static-arrays.reds",
        "
        func Use(a: [Int32; 3]) -> Int32 {
            let size = ArraySize(a);
            let first = ArrayFindFirst(a, 2);
            let last = ArrayFindLast(a, 2);
            let contains = ArrayContains(a, 2);
            let count = ArrayCount(a, 2);
            let tail = ArrayLast(a);
            return 0;
        }
        func UseDynamic(a: array<Int32>) -> Int32 {
            let size = ArraySize(a);
            return 0;
        }
        ",
    );
    let bundle = monomorphize(&sources, Path::new("static-arrays.reds"));

    let (static_idx, _) = bundle
        .indexed_definitions()
        .find_map(|def| match def {
            IndexedDefinition::Type(idx, typ)
                if matches!(typ.kind(), TypeKind::StaticArray { size: 3, .. }) =>
            {
                Some((idx, typ))
            }
            _ => None,
        })
        .expect("missing static array type");
    let TypeKind::StaticArray { element_type, size } = bundle[static_idx].kind() else {
        unreachable!()
    };
    assert_eq!(size, 3);
    assert_eq!(&*bundle[bundle[element_type].name()], "Int32");

    let instrs = bundle_function(&bundle, "Use")
        .body()
        .code_iter()
        .map(Result::unwrap)
        .collect::<Vec<_>>();
    assert!(
        instrs
            .iter()
            .any(|instr| matches!(instr, Instr::StaticArraySize(idx) if *idx == static_idx)),
        "{instrs:?}"
    );
    assert!(
        instrs
            .iter()
            .any(|instr| matches!(instr, Instr::StaticArrayFindFirst(idx) if *idx == static_idx)),
        "{instrs:?}"
    );
    assert!(
        instrs
            .iter()
            .any(|instr| matches!(instr, Instr::StaticArrayFindLast(idx) if *idx == static_idx)),
        "{instrs:?}"
    );
    assert!(
        instrs
            .iter()
            .any(|instr| matches!(instr, Instr::StaticArrayContains(idx) if *idx == static_idx)),
        "{instrs:?}"
    );
    assert!(
        instrs
            .iter()
            .any(|instr| matches!(instr, Instr::StaticArrayCount(idx) if *idx == static_idx)),
        "{instrs:?}"
    );
    assert!(
        instrs
            .iter()
            .any(|instr| matches!(instr, Instr::StaticArrayLast(idx) if *idx == static_idx)),
        "{instrs:?}"
    );

    let dynamic = bundle_function(&bundle, "UseDynamic")
        .body()
        .code_iter()
        .map(Result::unwrap)
        .collect::<Vec<_>>();
    assert!(
        dynamic
            .iter()
            .any(|instr| matches!(instr, Instr::ArraySize(_))),
        "{dynamic:?}"
    );
}

#[test]
fn int_enum_emits_the_operand_width() {
    let sources = SourceMap::new();
    sources.populate_boot_lib();
    sources.push_back(
        "int-enum.reds",
        "
        enum Color { A = 0, B = 1 }
        func FromInt8(value: Int8) -> Color { return IntEnum<Color>(value); }
        func FromUint8(value: Uint8) -> Color { return IntEnum<Color>(value); }
        func FromInt16(value: Int16) -> Color { return IntEnum<Color>(value); }
        func FromUint16(value: Uint16) -> Color { return IntEnum<Color>(value); }
        func FromInt32(value: Int32) -> Color { return IntEnum<Color>(value); }
        func FromUint32(value: Uint32) -> Color { return IntEnum<Color>(value); }
        func FromInt64(value: Int64) -> Color { return IntEnum<Color>(value); }
        func FromUint64(value: Uint64) -> Color { return IntEnum<Color>(value); }
        func FromLiteral() -> Color { return IntEnum<Color>(0); }
        func FromLongLiteral() -> Color { return IntEnum<Color>(1l); }
        ",
    );
    let bundle = monomorphize(&sources, Path::new("int-enum.reds"));
    for (name, expected) in [
        ("FromInt8", 1),
        ("FromUint8", 1),
        ("FromInt16", 2),
        ("FromUint16", 2),
        ("FromInt32", 4),
        ("FromUint32", 4),
        ("FromInt64", 8),
        ("FromUint64", 8),
        ("FromLiteral", 4),
        ("FromLongLiteral", 8),
    ] {
        let sizes = bundle_function(&bundle, name)
            .body()
            .code_iter()
            .filter_map(|instr| match instr.unwrap() {
                Instr::IntToEnum { size, .. } => Some(size),
                _ => None,
            })
            .collect::<Vec<_>>();
        assert_eq!(sizes, [expected], "{name}");
    }
}
