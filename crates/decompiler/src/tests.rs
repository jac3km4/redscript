use hashbrown::HashMap;
use redscript_community_ast as ast;
use redscript_community_formatter::{FormatCtx, FormatSettings, SyntaxOps};
use redscript_io::{
    Class, ClassFlags, CodeIter, Function, FunctionFlags, Instr, InvokeFlags, Jump, Local,
    LocalFlags, Offset, ScriptBundle, Switch, SwitchLabel, Type, TypeKind, Visibility,
};

use crate::control_flow::{BlockType, build_control_flow};
use crate::decompiler::{Verbosity, decompile_block};
use crate::location::{Bounds, Location};

// Labels are instruction indices, including one-past-the-end. map_labels expects
// offsets relative to the instruction; opcode-specific accessors account for
// the positions of serialized offset fields.
fn resolve_labels(code: Vec<Instr<usize>>) -> Vec<Instr> {
    let mut offsets = vec![0i16];
    for instr in &code {
        offsets.push(offsets.last().unwrap() + instr.virtual_size() as i16);
    }
    code.into_iter()
        .enumerate()
        .map(|(i, instr)| {
            instr
                .map_labels(|label| Some((offsets[label] - offsets[i]).into()))
                .unwrap()
        })
        .collect()
}

fn function(bundle: &mut ScriptBundle<'_>) -> Function<'static> {
    let name = bundle.cnames_mut().add("Test");
    Function::new(name, Visibility::Public, FunctionFlags::default())
}

fn decompile<'ctx: 'i, 'i>(
    bundle: &'ctx ScriptBundle<'i>,
    function: &'ctx Function<'i>,
    code: &[Instr],
) -> ast::Block<'i> {
    let cf = build_control_flow(CodeIter::new(code)).unwrap();
    decompile_block(function, bundle, code, &cf, Verbosity::Quiet).unwrap()
}

fn format_block(block: &ast::Block<'_>) -> String {
    block
        .as_fmt(FormatCtx::new(
            &FormatSettings::default(),
            &HashMap::default(),
        ))
        .to_string()
}

#[test]
fn enum_decompilation_preserves_width_without_inventing_signedness() {
    for (size, value, expected) in [
        (1, 127, "Int8"),
        (1, 255, "Uint8"),
        (2, 0, "Int16"),
        (4, 4_294_967_295, "Uint32"),
        (8, 0, "Int64"),
    ] {
        let mut bundle = ScriptBundle::default();
        let name = bundle.cnames_mut().add("Choice");
        let idx = bundle.define_and_init(
            redscript_io::Enum::new(name, Visibility::Public, size),
            |bundle, idx, enm| {
                let name = bundle.cnames_mut().add("A");
                let value = bundle.define(redscript_io::EnumMember::new(name, idx, value));
                enm.with_values(vec![value])
            },
        );
        let decl = crate::decompile_enum(&bundle[idx], &bundle).unwrap();
        let ast::Item::Enum(enm) = decl.item else {
            panic!()
        };
        assert_eq!(enm.storage, Some(ast::Type::plain(expected)));
        let formatted = enm
            .as_fmt(FormatCtx::new(
                &FormatSettings::default(),
                &HashMap::default(),
            ))
            .to_string();
        assert!(formatted.starts_with(&format!("enum Choice: {expected} {{")));
    }
}

#[test]
fn static_instance_calls_preserve_receivers() {
    let mut bundle = ScriptBundle::default();
    let name = bundle.cnames_mut().add("Base");
    let base = bundle.define(Class::new(name, Visibility::Public, ClassFlags::default()));
    let name = bundle.cnames_mut().add("Middle");
    let middle = bundle
        .define(Class::new(name, Visibility::Public, ClassFlags::default()).with_base(Some(base)));
    let name = bundle.cnames_mut().add("Derived");
    let derived = bundle.define(
        Class::new(name, Visibility::Public, ClassFlags::default()).with_base(Some(middle)),
    );
    let name = bundle.cnames_mut().add("Other");
    let other = bundle.define(Class::new(name, Visibility::Public, ClassFlags::default()));
    let name = bundle.cnames_mut().add("G;");
    let function =
        Function::new(name, Visibility::Public, FunctionFlags::default()).with_class(Some(derived));
    for (owner, method_name, context, expected) in [
        (base, "F;", None, "super"),
        (base, "F;", Some(Instr::This), "super"),
        (middle, "F;", Some(Instr::This), "super"),
        (base, "G;", Some(Instr::This), "super"),
        (derived, "G;", None, "this"),
        (derived, "F;", Some(Instr::This), "this"),
        (other, "G;", None, "this"),
        (base, "F;", Some(Instr::Null), "null"),
    ] {
        let name = bundle.cnames_mut().add(method_name);
        let target = bundle.define(
            Function::new(name, Visibility::Public, FunctionFlags::default())
                .with_class(Some(owner)),
        );
        let mut code = vec![];
        if let Some(context) = context {
            code.push(Instr::Context(Jump::new(4)));
            code.push(context);
        }
        let exit = code.len() + 2;
        code.push(Instr::InvokeStatic {
            function: target,
            exit: Jump::new(exit),
            line: 0,
            flags: InvokeFlags::default(),
        });
        code.extend([Instr::ParamEnd, Instr::Return, Instr::Nop]);
        let block = decompile(&bundle, &function, &resolve_labels(code));
        let ast::Stmt::Expr(expr) = &block.stmts[0] else {
            panic!("expected a call statement: {block:?}");
        };
        let ast::Expr::Call { expr, .. } = expr.as_ref() else {
            panic!("expected a call: {expr:?}");
        };
        let ast::Expr::Member { expr, .. } = expr.as_ref() else {
            panic!("expected a method receiver: {expr:?}");
        };
        let receiver = match expr.as_ref() {
            ast::Expr::Super => "super",
            ast::Expr::This => "this",
            ast::Expr::Null => "null",
            other => panic!("unexpected receiver: {other:?}"),
        };
        assert_eq!(receiver, expected);
    }
}

#[test]
fn initialized_locals_preserve_declared_types() {
    for (type_name, value) in [
        ("Int8", Instr::I8Const(1)),
        ("Int16", Instr::I16Const(1)),
        ("Uint8", Instr::U8Const(1)),
        ("Uint16", Instr::U16Const(1)),
        ("Foo", Instr::Null),
    ] {
        let mut bundle = ScriptBundle::default();
        let mut function = function(&mut bundle);
        let function_idx = bundle.define(function.clone());
        let name = bundle.cnames_mut().add(type_name);
        let inner = bundle.define(Type::new(name, TypeKind::Primitive));
        let typ = if type_name == "Foo" {
            let name = bundle.cnames_mut().add("ref:Foo");
            bundle.define(Type::new(name, TypeKind::Ref(inner)))
        } else {
            inner
        };
        let name = bundle.cnames_mut().add("x");
        let local = bundle.define(Local::new(name, function_idx, typ, LocalFlags::default()));
        function.set_locals([local]);
        let code = vec![
            Instr::Assign,
            Instr::Local(local),
            value,
            Instr::Return,
            Instr::Nop,
        ];
        let block = decompile(&bundle, &function, &code);
        assert_eq!(block.stmts.len(), 2);
        let ast::Stmt::Let {
            typ: Some(typ),
            value: Some(_),
            ..
        } = &block.stmts[0]
        else {
            panic!("expected a typed initialized local: {block:?}");
        };
        assert_eq!(typ.as_ref(), &ast::Type::plain(type_name));
    }
}

#[test]
fn const_locals_emit_community_syntax() {
    for initialized in [false, true] {
        let mut bundle = ScriptBundle::default();
        let mut function = function(&mut bundle);
        let function_idx = bundle.define(function.clone());
        let name = bundle.cnames_mut().add("Int32");
        let typ = bundle.define(Type::new(name, TypeKind::Primitive));
        let name = bundle.cnames_mut().add("x");
        let local = bundle.define(Local::new(
            name,
            function_idx,
            typ,
            LocalFlags::default().with_is_const(true),
        ));
        function.set_locals([local]);
        let code = if initialized {
            vec![
                Instr::Assign,
                Instr::Local(local),
                Instr::I32One,
                Instr::Return,
                Instr::Nop,
            ]
        } else {
            vec![Instr::Return, Instr::Nop]
        };
        let block = decompile(&bundle, &function, &code);
        let output = format_block(&block);
        let expected = if initialized {
            "const x: Int32 = 1;"
        } else {
            "const x: Int32;"
        };
        assert!(output.contains(expected), "{output}");
    }
}

#[test]
fn const_assignment_expression_falls_back_to_mutable_local() {
    let mut bundle = ScriptBundle::default();
    let mut function = function(&mut bundle);
    let function_idx = bundle.define(function.clone());
    let name = bundle.cnames_mut().add("Int32");
    let typ = bundle.define(Type::new(name, TypeKind::Primitive));
    let name = bundle.cnames_mut().add("x");
    let local = bundle.define(Local::new(
        name,
        function_idx,
        typ,
        LocalFlags::default().with_is_const(true),
    ));
    function.set_locals([local]);
    for code in [
        vec![
            Instr::Return,
            Instr::Assign,
            Instr::Local(local),
            Instr::I32One,
        ],
        resolve_labels(vec![
            Instr::JumpIfFalse(Jump::new(5)),
            Instr::TrueConst,
            Instr::Assign,
            Instr::Local(local),
            Instr::I32One,
            Instr::Return,
            Instr::Local(local),
        ]),
    ] {
        let cf = build_control_flow(CodeIter::new(&code)).unwrap();
        for verbosity in [Verbosity::Quiet, Verbosity::Verbose] {
            let block = decompile_block(&function, &bundle, &code, &cf, verbosity).unwrap();
            let output = format_block(&block);
            assert!(output.contains("let x: Int32;"), "{output}");
            assert!(!output.contains("const x:"), "{output}");
            assert!(output.contains("x = 1"), "{output}");
        }
    }
}

#[test]
fn wrapped_const_array_mutations_fall_back_in_both_verbosity_modes() {
    let mut bundle = ScriptBundle::default();
    let mut function = function(&mut bundle);
    let function_idx = bundle.define(function.clone());
    let name = bundle.cnames_mut().add("Int32");
    let element = bundle.define(Type::new(name, TypeKind::Primitive));
    let name = bundle.cnames_mut().add("array:Int32");
    let array = bundle.define(Type::new(name, TypeKind::Array(element)));
    let name = bundle.cnames_mut().add("c");
    let local = bundle.define(Local::new(
        name,
        function_idx,
        array,
        LocalFlags::default().with_is_const(true),
    ));
    function.set_locals([local]);
    for wrappers in [
        vec![Instr::Deref(array)],
        vec![Instr::AsRef(array)],
        vec![Instr::WeakRefToRef],
        vec![Instr::RefToWeakRef],
        vec![Instr::Deref(array), Instr::AsRef(array)],
    ] {
        let mut code = vec![Instr::ArrayClear(array)];
        code.extend(wrappers);
        code.extend([Instr::Local(local), Instr::Return, Instr::Nop]);
        let cf = build_control_flow(CodeIter::new(&code)).unwrap();
        for verbosity in [Verbosity::Quiet, Verbosity::Verbose] {
            let block = decompile_block(&function, &bundle, &code, &cf, verbosity).unwrap();
            let output = format_block(&block);
            assert!(output.contains("let c: [Int32];"), "{output}");
            assert!(!output.contains("const c:"), "{output}");
            assert!(output.contains("ArrayClear("), "{output}");
        }
    }
}

#[test]
fn assignment_expression_keeps_hoisted_local_type() {
    let mut bundle = ScriptBundle::default();
    let mut function = function(&mut bundle);
    let function_idx = bundle.define(function.clone());
    let name = bundle.cnames_mut().add("Int8");
    let typ = bundle.define(Type::new(name, TypeKind::Primitive));
    let name = bundle.cnames_mut().add("x");
    let local = bundle.define(Local::new(name, function_idx, typ, LocalFlags::default()));
    function.set_locals([local]);
    let code = vec![
        Instr::Return,
        Instr::Assign,
        Instr::Local(local),
        Instr::I8Const(1),
    ];
    let block = decompile(&bundle, &function, &code);
    assert_eq!(block.stmts.len(), 2);
    assert!(
        matches!(&block.stmts[0], ast::Stmt::Let { typ: Some(typ), value: None, .. }
        if typ.as_ref() == &ast::Type::plain("Int8"))
    );
    assert!(matches!(&block.stmts[1], ast::Stmt::Return(Some(expr))
        if matches!(expr.as_ref(), ast::Expr::Assign { .. })));
}

#[test]
fn adjacent_conditionals_without_shared_exit_remain_separate() {
    let mut bundle = ScriptBundle::default();
    let function = function(&mut bundle);
    let code = resolve_labels(vec![
        Instr::JumpIfFalse(Jump::new(3)),
        Instr::TrueConst,
        Instr::I32One,
        Instr::JumpIfFalse(Jump::new(7)),
        Instr::FalseConst,
        Instr::Return,
        Instr::I32Zero,
        Instr::Return,
        Instr::I32Const(2),
    ]);
    let block = decompile(&bundle, &function, &code);
    insta::assert_snapshot!(format_block(&block));
}

#[test]
fn adjacent_conditionals_with_no_op_exits_remain_separate() {
    let mut bundle = ScriptBundle::default();
    let function = function(&mut bundle);
    let code = resolve_labels(vec![
        Instr::JumpIfFalse(Jump::new(4)),
        Instr::TrueConst,
        Instr::I32One,
        Instr::Jump(Jump::new(4)),
        Instr::JumpIfFalse(Jump::new(8)),
        Instr::FalseConst,
        Instr::I32Zero,
        Instr::Jump(Jump::new(8)),
        Instr::Return,
        Instr::Nop,
    ]);
    let block = decompile(&bundle, &function, &code);
    insta::assert_snapshot!(format_block(&block));
}

#[test]
fn conditional_chain_with_shared_exit_remains_combined() {
    let mut bundle = ScriptBundle::default();
    let function = function(&mut bundle);
    let code = resolve_labels(vec![
        Instr::JumpIfFalse(Jump::new(4)),
        Instr::TrueConst,
        Instr::I32One,
        Instr::Jump(Jump::new(9)),
        Instr::JumpIfFalse(Jump::new(8)),
        Instr::FalseConst,
        Instr::I32Zero,
        Instr::Jump(Jump::new(9)),
        Instr::I32Const(2),
        Instr::Return,
        Instr::Nop,
    ]);
    let block = decompile(&bundle, &function, &code);
    insta::assert_snapshot!(format_block(&block));
}

#[test]
fn returning_switch_cases_preserve_remaining_cases_and_default() {
    let mut bundle = ScriptBundle::default();
    let function = function(&mut bundle);
    let name = bundle.cnames_mut().add("Int32");
    let typ = bundle.define(Type::new(name, TypeKind::Primitive));
    let code = resolve_labels(vec![
        Instr::Switch(Switch::new(typ, 2)),
        Instr::I32Zero,
        Instr::SwitchLabel(SwitchLabel::new(7, 4)),
        Instr::I32Zero,
        Instr::Return,
        Instr::I32Zero,
        Instr::Jump(Jump::new(15)),
        Instr::SwitchLabel(SwitchLabel::new(12, 9)),
        Instr::I32One,
        Instr::Return,
        Instr::I32One,
        Instr::Jump(Jump::new(15)),
        Instr::SwitchDefault,
        Instr::Return,
        Instr::I32Const(2),
        Instr::I32Const(3),
        Instr::Return,
        Instr::Nop,
    ]);
    let block = decompile(&bundle, &function, &code);
    insta::assert_snapshot!(format_block(&block));
}

#[test]
fn returning_conditional_consumes_structural_jump() {
    let mut bundle = ScriptBundle::default();
    let function = function(&mut bundle);
    let code = resolve_labels(vec![
        Instr::JumpIfFalse(Jump::new(5)),
        Instr::TrueConst,
        Instr::Return,
        Instr::I32One,
        Instr::Jump(Jump::new(7)),
        Instr::Return,
        Instr::I32Zero,
        Instr::Return,
        Instr::I32Const(2),
    ]);
    let block = decompile(&bundle, &function, &code);
    insta::assert_snapshot!(format_block(&block));
}

#[test]
fn switch_fallthrough_preserves_default_body() {
    let mut bundle = ScriptBundle::default();
    let function = function(&mut bundle);
    let name = bundle.cnames_mut().add("Int32");
    let typ = bundle.define(Type::new(name, TypeKind::Primitive));
    let code = resolve_labels(vec![
        Instr::Switch(Switch::new(typ, 2)),
        Instr::I32Zero,
        Instr::SwitchLabel(SwitchLabel::new(5, 4)),
        Instr::I32Zero,
        Instr::Jump(Jump::new(11)),
        Instr::SwitchLabel(SwitchLabel::new(8, 7)),
        Instr::I32One,
        Instr::I32One,
        Instr::SwitchDefault,
        Instr::I32Const(2),
        Instr::I32Const(3),
        Instr::I32Const(4),
        Instr::Return,
        Instr::Nop,
    ]);
    let block = decompile(&bundle, &function, &code);
    insta::assert_snapshot!(format_block(&block));
}

#[test]
fn no_op_jump_preserves_conditional_boundary() {
    let code = resolve_labels(vec![
        Instr::JumpIfFalse(Jump::new(4)),
        Instr::TrueConst,
        Instr::I32One,
        Instr::Jump(Jump::new(4)),
        Instr::I32Zero,
        Instr::Return,
        Instr::Nop,
    ]);
    let cf = build_control_flow(CodeIter::new(&code)).unwrap();
    let end = CodeIter::new(&code).with_offsets().nth(4).unwrap().0;
    let conditional = cf.get_block(Bounds::new(Location::ZERO, end.into()));
    assert_eq!(conditional.type_(), BlockType::Conditional);
    assert_eq!(conditional.exit(), None);

    let mut bundle = ScriptBundle::default();
    let function = function(&mut bundle);
    let block = decompile(&bundle, &function, &code);
    insta::assert_snapshot!(format_block(&block));
}

#[test]
fn truncated_conditional_branch_returns_error() {
    let code = [
        Instr::JumpIfFalse(Jump::new_with_offset(7i16.into())),
        Instr::TrueConst,
        Instr::Jump(Jump::new_with_offset(100i16.into())),
    ];
    assert!(matches!(
        build_control_flow(CodeIter::new(&code)),
        Err(crate::error::Error::UnexpectedEndOfCode)
    ));
}

#[test]
fn nested_local_used_in_outer_block_is_hoisted() {
    let mut bundle = ScriptBundle::default();
    let mut function = function(&mut bundle);
    let function_idx = bundle.define(function.clone());
    let name = bundle.cnames_mut().add("Int32");
    let typ = bundle.define(Type::new(name, TypeKind::Primitive));
    let name = bundle.cnames_mut().add("x");
    let local = bundle.define(Local::new(name, function_idx, typ, LocalFlags::default()));
    function.set_locals([local]);
    let code = resolve_labels(vec![
        Instr::JumpIfFalse(Jump::new(10)),
        Instr::TrueConst,
        Instr::JumpIfFalse(Jump::new(7)),
        Instr::FalseConst,
        Instr::Assign,
        Instr::Local(local),
        Instr::I32One,
        Instr::Local(local),
        Instr::I32Zero,
        Instr::Jump(Jump::new(10)),
        Instr::Return,
        Instr::Nop,
    ]);
    let cf = build_control_flow(CodeIter::new(&code)).unwrap();
    let offsets = CodeIter::new(&code)
        .with_offsets()
        .map(|(pos, _)| pos)
        .collect::<Vec<_>>();
    let (bounds, _) = cf.get_containing(offsets[5].into());
    assert_eq!(bounds, Bounds::new(offsets[2].into(), offsets[7].into()));
    let (bounds, _) = cf.get_containing(offsets[7].into());
    assert_eq!(bounds, Bounds::new(offsets[0].into(), offsets[10].into()));

    let block = decompile(&bundle, &function, &code);
    insta::assert_snapshot!(format_block(&block));
}

#[test]
fn no_op_jump_preserves_empty_conditional_boundary() {
    let code = resolve_labels(vec![
        Instr::JumpIfFalse(Jump::new(3)),
        Instr::TrueConst,
        Instr::Jump(Jump::new(3)),
        Instr::I32One,
        Instr::Return,
        Instr::Nop,
    ]);
    let mut bundle = ScriptBundle::default();
    let function = function(&mut bundle);
    let block = decompile(&bundle, &function, &code);
    insta::assert_snapshot!(format_block(&block));
}

#[test]
fn unsupported_instruction_in_expression_position_returns_error() {
    let mut bundle = ScriptBundle::default();
    let function = function(&mut bundle);
    let code = resolve_labels(vec![
        Instr::Profile(Box::new(redscript_io::Profile::new(false))),
        Instr::Return,
        Instr::Nop,
    ]);
    let cf = build_control_flow(CodeIter::new(&code)).unwrap();
    match decompile_block(&function, &bundle, &code, &cf, Verbosity::Quiet) {
        Err(crate::error::Error::UnsupportedInstruction(_)) => {}
        _ => panic!("expected unsupported instruction error"),
    }
}

#[test]
fn negative_jump_if_false_offset_is_rejected() {
    let code = [Instr::JumpIfFalse(Jump::new_with_offset((-1i16).into()))];
    assert!(matches!(
        build_control_flow(CodeIter::new(&code)),
        Err(crate::error::Error::InvalidOffset)
    ));
}

#[test]
fn overflowing_jump_header_is_rejected() {
    let code = [Instr::Jump(Jump::new(Offset::from(i16::MAX)))];
    assert!(matches!(
        build_control_flow(CodeIter::new(&code)),
        Err(crate::error::Error::InvalidOffset)
    ));
}

#[test]
fn cyclic_pool_types_are_rejected() {
    let mut bundle = ScriptBundle::default();
    let name = bundle.cnames_mut().add("Cycle");
    let cyclic = bundle
        .define_and_try_init(Type::new(name, TypeKind::Primitive), |_, index, _| {
            Ok::<_, ()>(Type::new(name, TypeKind::Array(index)))
        })
        .unwrap();
    assert!(matches!(
        crate::extract_type(cyclic, &bundle),
        Err(crate::error::Error::CyclicType(_))
    ));
}

#[test]
fn owned_pool_strings_are_rejected() {
    let mut bundle = ScriptBundle::default();
    let name = bundle
        .cnames_mut()
        .add(redscript_io::Str::Owned("Owned".to_owned()));
    let typ = bundle.define(Type::new(name, TypeKind::Primitive));
    assert!(matches!(
        crate::extract_type(typ, &bundle),
        Err(crate::error::Error::OwnedPoolString)
    ));
}
