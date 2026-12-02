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
        // `cb` callbacks declare a native `Bool` contract but routinely leave
        // the return implicit; flagging them drowns out real findings.
        if ctx
            .id
            .as_method()
            .is_some_and(|method| ctx.symbols[method].flags().is_callback())
        {
            return;
        }
        if block_flow(&func.block) != Flow::FallsThrough {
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

/// The guaranteed exit of a block, if it cannot continue to the next statement.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Flow {
    /// Every path returns from the function.
    Returns,
    /// Every path leaves the construct without returning (break/continue).
    Exits,
    /// Execution can continue past the statement or block.
    FallsThrough,
}

fn block_flow(block: &ir::Block<'_>) -> Flow {
    for stmt in &block.stmts {
        let flow = stmt_flow(stmt);
        if flow != Flow::FallsThrough {
            return flow;
        }
    }
    Flow::FallsThrough
}

fn stmt_flow(stmt: &ir::Stmt<'_>) -> Flow {
    match stmt {
        ir::Stmt::Return(..) => Flow::Returns,
        ir::Stmt::Break(_) | ir::Stmt::Continue(_) => Flow::Exits,
        ir::Stmt::Block(block, _) => block_flow(block),
        ir::Stmt::If {
            branches, default, ..
        } => {
            let Some(default) = default else {
                return Flow::FallsThrough;
            };
            merge_flows(
                branches
                    .iter()
                    .map(|branch| block_flow(&branch.block))
                    .chain([block_flow(default)]),
            )
        }
        ir::Stmt::Switch {
            branches,
            default,
            default_index,
            ..
        } => {
            if switch_always_returns(branches, *default_index, default.as_ref()) {
                Flow::Returns
            } else {
                // A `break` in a case only leaves the switch; execution then
                // continues after it.
                Flow::FallsThrough
            }
        }
        // A literal `while true` only reaches the end of the function when a
        // `break` can leave the loop. Breaks inside nested loops or switches
        // bind to those constructs, not this one.
        ir::Stmt::While(while_loop, _) => {
            if is_true(&while_loop.condition) && !block_breaks_current(&while_loop.block) {
                Flow::Exits
            } else {
                Flow::FallsThrough
            }
        }
        _ => Flow::FallsThrough,
    }
}

fn merge_flows(flows: impl IntoIterator<Item = Flow>) -> Flow {
    let mut merged = Flow::Returns;
    let mut any = false;
    for flow in flows {
        any = true;
        merged = match (merged, flow) {
            (_, Flow::FallsThrough) => return Flow::FallsThrough,
            (Flow::Returns, Flow::Returns) => Flow::Returns,
            _ => Flow::Exits,
        };
    }
    if any { merged } else { Flow::FallsThrough }
}

/// Whether every label of a `switch` returns. Labels with empty or falling
/// through bodies share the body of the next label, matching source order
/// (including the `default` label positioned at `default_index`).
fn switch_always_returns(
    branches: &[ir::Case<'_>],
    default_index: usize,
    default: Option<&ir::Block<'_>>,
) -> bool {
    let Some(default) = default else {
        return false;
    };
    let mut labels = Vec::with_capacity(branches.len() + 1);
    for (index, case) in branches.iter().enumerate() {
        if index == default_index {
            labels.push(block_flow(default));
        }
        labels.push(block_flow(&case.block));
    }
    if default_index == branches.len() {
        labels.push(block_flow(default));
    }

    let mut next_returns = false;
    let mut all_return = true;
    for flow in labels.into_iter().rev() {
        let returns = match flow {
            Flow::Returns => true,
            Flow::Exits => false,
            Flow::FallsThrough => next_returns,
        };
        if !returns {
            all_return = false;
        }
        next_returns = returns;
    }
    all_return
}

fn block_breaks_current(block: &ir::Block<'_>) -> bool {
    block.stmts.iter().any(stmt_breaks_current)
}

fn stmt_breaks_current(stmt: &ir::Stmt<'_>) -> bool {
    match stmt {
        ir::Stmt::Break(_) => true,
        ir::Stmt::Block(block, _) => block_breaks_current(block),
        ir::Stmt::If {
            branches, default, ..
        } => {
            branches
                .iter()
                .any(|branch| block_breaks_current(&branch.block))
                || default.as_ref().is_some_and(block_breaks_current)
        }
        // A `break` inside a nested loop or switch binds to that construct, so
        // it cannot leave the current loop.
        _ => false,
    }
}
