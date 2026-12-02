use super::{DiagnosticContext, DiagnosticPass};
use crate::visitor::Visitor;
use crate::{CompileErrorReporter, Diagnostic, LoweredFunction, ir};

#[derive(Debug, Default)]
pub struct UnreachableCode;

impl DiagnosticPass for UnreachableCode {
    fn run<'ctx>(
        &self,
        _ctx: &DiagnosticContext<'_, 'ctx>,
        func: &LoweredFunction<'ctx>,
        reporter: &mut CompileErrorReporter<'ctx>,
    ) {
        let mut visitor = UnreachableCodeVisitor { reporter };
        visitor.visit_block(&func.block);
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Termination {
    None,
    /// Leaves the enclosing loop iteration or `switch` case.
    BreakOrContinue,
    /// Leaves the enclosing function or closure.
    Return,
}

struct UnreachableCodeVisitor<'a, 'ctx> {
    reporter: &'a mut CompileErrorReporter<'ctx>,
}

impl<'a, 'ctx> UnreachableCodeVisitor<'a, 'ctx> {
    /// Whether a statement represents authored code worth pointing at. The
    /// hoisting pass injects `InitDefault` prologue entries for explicitly
    /// typed locals; those are structural and never unreachable in practice,
    /// but skipping them keeps the report anchored to the author's statement.
    fn reportable(stmt: &ir::Stmt<'ctx>) -> bool {
        !matches!(
            stmt,
            ir::Stmt::InitDefault {
                source_binding: None,
                ..
            }
        )
    }
}

/// The strongest termination guaranteed by executing `block` from its start.
fn block_termination(block: &ir::Block<'_>) -> Termination {
    for stmt in &block.stmts {
        let termination = stmt_termination(stmt);
        if termination != Termination::None {
            return termination;
        }
    }
    Termination::None
}

fn stmt_termination(stmt: &ir::Stmt<'_>) -> Termination {
    match stmt {
        ir::Stmt::Return(..) => Termination::Return,
        ir::Stmt::Break(_) | ir::Stmt::Continue(_) => Termination::BreakOrContinue,
        ir::Stmt::Block(block, _) => block_termination(block),
        ir::Stmt::If {
            branches,
            default,
            ..
        } => {
            // Without an `else`, the falling-through path keeps the statement reachable.
            let Some(default) = default else {
                return Termination::None;
            };
            let default = block_termination(default);
            if default == Termination::None {
                return Termination::None;
            }
            let mut all_return = default == Termination::Return;
            for branch in branches {
                match block_termination(&branch.block) {
                    Termination::None => return Termination::None,
                    Termination::BreakOrContinue => all_return = false,
                    Termination::Return => {}
                }
            }
            if all_return {
                Termination::Return
            } else {
                Termination::BreakOrContinue
            }
        }
        ir::Stmt::Switch {
            branches,
            default,
            ..
        } => {
            // A `break` inside a case only exits the `switch`, so code after it
            // stays reachable. Only an exhaustive all-returning switch escapes.
            let Some(default) = default else {
                return Termination::None;
            };
            if branches
                .iter()
                .all(|case| block_termination(&case.block) == Termination::Return)
                && block_termination(default) == Termination::Return
            {
                Termination::Return
            } else {
                Termination::None
            }
        }
        ir::Stmt::While(..)
        | ir::Stmt::InitArray { .. }
        | ir::Stmt::InitDefault { .. }
        | ir::Stmt::Expr(_) => Termination::None,
    }
}

impl<'ctx> Visitor<'ctx> for UnreachableCodeVisitor<'_, 'ctx> {
    fn visit_block(&mut self, block: &ir::Block<'ctx>) {
        let mut terminated = false;
        for stmt in &block.stmts {
            if terminated {
                if Self::reportable(stmt) {
                    self.reporter.report(Diagnostic::UnreachableCode(stmt.span()));
                    // One report per dead tail is enough; the tail itself is
                    // already unreachable and its nested blocks are dead too.
                    return;
                }
            } else if stmt_termination(stmt) != Termination::None {
                terminated = true;
            }
            self.visit_stmt(stmt);
        }
    }
}
