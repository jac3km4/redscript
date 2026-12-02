use redscript_community_ast::Span;

use super::{DiagnosticContext, DiagnosticPass};
use crate::visitor::Visitor;
use crate::{CompileErrorReporter, Diagnostic, LoweredFunction, ir};

#[derive(Debug, Default)]
pub struct ConstantCondition;

impl DiagnosticPass for ConstantCondition {
    fn run<'ctx>(
        &self,
        _ctx: &DiagnosticContext<'_, 'ctx>,
        func: &LoweredFunction<'ctx>,
        reporter: &mut CompileErrorReporter<'ctx>,
    ) {
        let mut visitor = ConstantConditionVisitor { reporter };
        visitor.visit_block(&func.block);
    }
}

struct ConstantConditionVisitor<'a, 'ctx> {
    reporter: &'a mut CompileErrorReporter<'ctx>,
}

impl<'ctx> ConstantConditionVisitor<'_, 'ctx> {
    fn report(&mut self, condition: &ir::Expr<'ctx>) {
        if let ir::Expr::Const(ir::Const::Bool(value), span) = condition {
            self.reporter
                .report(Diagnostic::ConstantCondition(*value, *span));
        }
    }
}

impl<'ctx> Visitor<'ctx> for ConstantConditionVisitor<'_, 'ctx> {
    fn visit_if(
        &mut self,
        branches: &[ir::ConditionalBlock<'ctx>],
        default: Option<&ir::Block<'ctx>>,
        _span: Span,
    ) {
        for branch in branches {
            self.report(&branch.condition);
            self.visit_expr(&branch.condition);
            self.visit_block(&branch.block);
        }
        if let Some(block) = default {
            self.visit_block(block);
        }
    }

    fn visit_while(&mut self, while_loop: &ir::ConditionalBlock<'ctx>, _span: Span) {
        // `while true` is an idiomatic infinite loop, and the lowering of a
        // hoisted prefix rewrites the authored condition to a synthetic `true`
        // carrying the whole statement span. Never flag either case.
        if let ir::Expr::Const(ir::Const::Bool(false), span) = &*while_loop.condition {
            self.reporter
                .report(Diagnostic::ConstantCondition(false, *span));
        }
        self.visit_expr(&while_loop.condition);
        self.visit_block(&while_loop.block);
    }

    fn visit_conditional(
        &mut self,
        condition: &ir::Expr<'ctx>,
        then: &ir::Expr<'ctx>,
        else_: &ir::Expr<'ctx>,
        _span: Span,
    ) {
        self.report(condition);
        self.visit_expr(condition);
        self.visit_expr(then);
        self.visit_expr(else_);
    }
}
