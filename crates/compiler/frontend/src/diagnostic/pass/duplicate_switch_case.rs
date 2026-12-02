use hashbrown::HashMap;
use redscript_community_ast::Span;

use super::{DiagnosticContext, DiagnosticPass};
use crate::visitor::Visitor;
use crate::{CompileErrorReporter, Diagnostic, FieldId, LoweredFunction, ir};

#[derive(Debug, Default)]
pub struct DuplicateSwitchCase;

impl DiagnosticPass for DuplicateSwitchCase {
    fn run<'ctx>(
        &self,
        _ctx: &DiagnosticContext<'_, 'ctx>,
        func: &LoweredFunction<'ctx>,
        reporter: &mut CompileErrorReporter<'ctx>,
    ) {
        let mut visitor = DuplicateSwitchCaseVisitor { reporter };
        visitor.visit_block(&func.block);
    }
}

struct DuplicateSwitchCaseVisitor<'a, 'ctx> {
    reporter: &'a mut CompileErrorReporter<'ctx>,
}

/// Hashable identity of a constant case label. Floats are compared by their
/// bit pattern because they do not implement `Eq`/`Hash`; enum variants keep
/// their resolved identity.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum ConstKey<'a, 'ctx> {
    Str(&'a str),
    CName(&'a str),
    ResRef(&'a str),
    TweakDbId(&'a str),
    EnumVariant(FieldId<'ctx>),
    F32(u32),
    F64(u64),
    I8(i8),
    I16(i16),
    I32(i32),
    I64(i64),
    U8(u8),
    U16(u16),
    U32(u32),
    U64(u64),
    Bool(bool),
}

impl<'a, 'ctx> From<&'a ir::Const<'ctx>> for ConstKey<'a, 'ctx> {
    fn from(constant: &'a ir::Const<'ctx>) -> Self {
        match constant {
            ir::Const::Str(value) => Self::Str(value.as_ref()),
            ir::Const::CName(value) => Self::CName(value.as_ref()),
            ir::Const::ResRef(value) => Self::ResRef(value.as_ref()),
            ir::Const::TweakDbId(value) => Self::TweakDbId(value.as_ref()),
            ir::Const::EnumVariant(field) => Self::EnumVariant(*field),
            ir::Const::F32(value) => Self::F32(value.to_bits()),
            ir::Const::F64(value) => Self::F64(value.to_bits()),
            ir::Const::I8(value) => Self::I8(*value),
            ir::Const::I16(value) => Self::I16(*value),
            ir::Const::I32(value) => Self::I32(*value),
            ir::Const::I64(value) => Self::I64(*value),
            ir::Const::U8(value) => Self::U8(*value),
            ir::Const::U16(value) => Self::U16(*value),
            ir::Const::U32(value) => Self::U32(*value),
            ir::Const::U64(value) => Self::U64(*value),
            ir::Const::Bool(value) => Self::Bool(*value),
        }
    }
}

impl<'ctx> Visitor<'ctx> for DuplicateSwitchCaseVisitor<'_, 'ctx> {
    fn visit_switch(
        &mut self,
        scrutinee: &ir::Expr<'ctx>,
        _scrutinee_type: &ir::Type<'ctx>,
        branches: &[ir::Case<'ctx>],
        _default_index: usize,
        default: Option<&ir::Block<'ctx>>,
        _span: Span,
    ) {
        self.visit_expr(scrutinee);
        let mut seen: HashMap<ConstKey<'_, 'ctx>, Span> = HashMap::default();
        for branch in branches {
            if let ir::Expr::Const(constant, span) = &branch.matcher {
                let key = ConstKey::from(constant);
                if let Some(previous) = seen.get(&key).copied() {
                    self.reporter
                        .report(Diagnostic::DuplicateSwitchCase(*span, Some(previous)));
                } else {
                    seen.insert(key, *span);
                }
            }
            self.visit_expr(&branch.matcher);
            self.visit_block(&branch.block);
        }
        if let Some(block) = default {
            self.visit_block(block);
        }
    }
}
