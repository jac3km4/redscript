use redscript_community_ast::Span;

use super::{DiagnosticContext, DiagnosticPass};
use crate::visitor::Visitor;
use crate::{CompileErrorReporter, Diagnostic, LoweredFunction, ir};

#[derive(Debug, Default)]
pub struct EmptyBranch;

impl DiagnosticPass for EmptyBranch {
    fn run<'ctx>(
        &self,
        _ctx: &DiagnosticContext<'_, 'ctx>,
        func: &LoweredFunction<'ctx>,
        reporter: &mut CompileErrorReporter<'ctx>,
    ) {
        let mut visitor = BranchVisitor {
            reporter,
            mode: Mode::EmptyBranch,
        };
        visitor.visit_block(&func.block);
    }
}

#[derive(Debug, Default)]
pub struct NoOpStatement;

impl DiagnosticPass for NoOpStatement {
    fn run<'ctx>(
        &self,
        _ctx: &DiagnosticContext<'_, 'ctx>,
        func: &LoweredFunction<'ctx>,
        reporter: &mut CompileErrorReporter<'ctx>,
    ) {
        let mut visitor = BranchVisitor {
            reporter,
            mode: Mode::NoOpStatement,
        };
        visitor.visit_block(&func.block);
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Mode {
    EmptyBranch,
    NoOpStatement,
}

struct BranchVisitor<'a, 'ctx> {
    reporter: &'a mut CompileErrorReporter<'ctx>,
    mode: Mode,
}

/// Expressions that are valid as a value but meaningless as a standalone
/// statement, such as `x;`, `42;`, or a stray `this`.
fn is_no_op(expr: &ir::Expr<'_>) -> bool {
    matches!(
        expr,
        ir::Expr::Local(..) | ir::Expr::Capture(..) | ir::Expr::Const(..) | ir::Expr::Null { .. }
    )
}

impl<'ctx> BranchVisitor<'_, 'ctx> {
    fn report_empty(&mut self, span: Span) {
        if self.mode == Mode::EmptyBranch {
            self.reporter.report(Diagnostic::EmptyBranch(span));
        }
    }
}

impl<'ctx> Visitor<'ctx> for BranchVisitor<'_, 'ctx> {
    fn visit_block(&mut self, block: &ir::Block<'ctx>) {
        for stmt in &block.stmts {
            if self.mode == Mode::NoOpStatement
                && let ir::Stmt::Expr(expr) = stmt
                && is_no_op(expr)
            {
                self.reporter.report(Diagnostic::NoOpStatement(expr.span()));
            }
            self.visit_stmt(stmt);
        }
    }

    fn visit_if(
        &mut self,
        branches: &[ir::ConditionalBlock<'ctx>],
        default: Option<&ir::Block<'ctx>>,
        span: Span,
    ) {
        for branch in branches {
            self.visit_expr(&branch.condition);
            self.visit_block(&branch.block);
        }
        // An empty `then` with an `else` is a common intentional placeholder,
        // so only a lone empty `if` is reported.
        if branches.len() == 1 && default.is_none() && branches[0].block.stmts.is_empty() {
            self.report_empty(span);
        }
        if let Some(block) = default {
            if block.stmts.is_empty() {
                self.report_empty(span);
            } else {
                self.visit_block(block);
            }
        }
    }

    fn visit_while(&mut self, while_loop: &ir::ConditionalBlock<'ctx>, span: Span) {
        self.visit_expr(&while_loop.condition);
        // `while <call>() {}` is the idiomatic drain/probe loop; only an empty
        // loop with a literal `true` condition is suspicious.
        let literal_true = matches!(
            &*while_loop.condition,
            ir::Expr::Const(ir::Const::Bool(true), _)
        );
        if literal_true && while_loop.block.stmts.is_empty() {
            self.report_empty(span);
        } else {
            self.visit_block(&while_loop.block);
        }
    }
}
