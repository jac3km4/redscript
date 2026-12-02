use super::{DiagnosticContext, DiagnosticPass};
use crate::{CompileErrorReporter, Diagnostic, LoweredFunction, Type, ir, predef};

#[derive(Debug, Default)]
pub struct MissingReturn;

impl DiagnosticPass for MissingReturn {
    fn run<'ctx>(
        &self,
        ctx: &DiagnosticContext<'_, 'ctx>,
        func: &LoweredFunction<'ctx>,
        reporter: &mut CompileErrorReporter<'ctx>,
    ) {
        // Only bodies that exist are lowered, so native declarations never
        // reach this pass.
        let return_type = ctx.id.function_type(ctx.symbols).return_type();
        if is_void(return_type) {
            return;
        }
        if block_never_falls_through(&func.block) {
            return;
        }
        reporter.report(Diagnostic::MissingReturn(func.span));
    }
}

fn is_void(typ: &Type<'_>) -> bool {
    matches!(typ, Type::Data(app) if app.id() == predef::VOID)
}

fn is_true(expr: &ir::Expr<'_>) -> bool {
    matches!(expr, ir::Expr::Const(ir::Const::Bool(true), _))
}

/// Whether executing `block` from its start can never continue past its end.
fn block_never_falls_through(block: &ir::Block<'_>) -> bool {
    block.stmts.iter().any(stmt_never_falls_through)
}

fn stmt_never_falls_through(stmt: &ir::Stmt<'_>) -> bool {
    match stmt {
        ir::Stmt::Return(..) => true,
        ir::Stmt::Block(block, _) => block_never_falls_through(block),
        ir::Stmt::If {
            branches,
            default,
            ..
        } => {
            default
                .as_ref()
                .is_some_and(block_never_falls_through)
                && branches
                    .iter()
                    .all(|branch| block_never_falls_through(&branch.block))
        }
        ir::Stmt::Switch {
            branches,
            default,
            ..
        } => {
            default
                .as_ref()
                .is_some_and(block_never_falls_through)
                && branches
                    .iter()
                    .all(|case| block_never_falls_through(&case.block))
        }
        // A literal `while true` only reaches the end of the function when a
        // `break` can leave the loop. Breaks inside nested loops or switches
        // bind to those constructs, not this one.
        ir::Stmt::While(while_loop, _) => {
            is_true(&while_loop.condition) && !block_breaks_current(&while_loop.block)
        }
        _ => false,
    }
}

fn block_breaks_current(block: &ir::Block<'_>) -> bool {
    block.stmts.iter().any(stmt_breaks_current)
}

fn stmt_breaks_current(stmt: &ir::Stmt<'_>) -> bool {
    match stmt {
        ir::Stmt::Break(_) => true,
        ir::Stmt::Block(block, _) => block_breaks_current(block),
        ir::Stmt::If {
            branches,
            default,
            ..
        } => {
            branches
                .iter()
                .any(|branch| block_breaks_current(&branch.block))
                || default.as_ref().is_some_and(block_breaks_current)
        }
        // Nested loops and switches consume their own `break`.
        ir::Stmt::While(..) | ir::Stmt::Switch { .. } => false,
        _ => false,
    }
}
