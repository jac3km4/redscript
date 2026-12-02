use hashbrown::{HashMap, HashSet};
use redscript_community_ast::Span;

use super::{DiagnosticContext, DiagnosticPass};
use crate::visitor::Visitor;
use crate::{CompileErrorReporter, Diagnostic, LoweredFunction, ir};

#[derive(Debug, Default)]
pub struct DeadStore;

impl DiagnosticPass for DeadStore {
    fn run<'ctx>(
        &self,
        _ctx: &DiagnosticContext<'_, 'ctx>,
        func: &LoweredFunction<'ctx>,
        reporter: &mut CompileErrorReporter<'ctx>,
    ) {
        let mut collector = LocalCollector::default();
        for local in &func.locals {
            collector.add(local);
        }
        collector.visit_block(&func.block);

        DeadStoreVisitor {
            reporter,
            user_locals: collector.user_locals,
            captured: collector.captured,
            names: collector.names,
        }
        .analyze_block(&func.block);
    }
}

/// Local writes awaiting a read, keyed by destination. Cleared at every
/// control-flow boundary so the pass can never report across a branch, loop,
/// or closure boundary.
type Pending = HashMap<ir::Local, Span>;

#[derive(Debug, Default)]
struct LocalCollector<'ctx> {
    names: HashMap<ir::Local, Option<&'ctx str>>,
    user_locals: HashSet<ir::Local>,
    captured: HashSet<ir::Local>,
}

impl<'ctx> LocalCollector<'ctx> {
    fn add(&mut self, local: &ir::LocalInfo<'ctx>) {
        self.names.insert(local.id, local.name);
        if local.name_span.is_some() && local.temporary_purpose.is_none() {
            self.user_locals.insert(local.id);
        }
    }
}

impl<'ctx> Visitor<'ctx> for LocalCollector<'ctx> {
    fn visit_new_closure(&mut self, closure: &ir::Closure<'ctx>, _span: Span) {
        for local in &closure.locals {
            self.add(local);
        }
        self.captured.extend(closure.captures.iter().copied());
        self.visit_block(&closure.block);
    }
}

struct DeadStoreVisitor<'a, 'ctx> {
    reporter: &'a mut CompileErrorReporter<'ctx>,
    user_locals: HashSet<ir::Local>,
    captured: HashSet<ir::Local>,
    names: HashMap<ir::Local, Option<&'ctx str>>,
}

impl<'ctx> DeadStoreVisitor<'_, 'ctx> {
    fn analyze_block(&mut self, block: &ir::Block<'ctx>) {
        let mut pending = Pending::default();
        for stmt in &block.stmts {
            self.analyze_stmt(stmt, &mut pending);
        }
    }

    fn analyze_stmt(&mut self, stmt: &ir::Stmt<'ctx>, pending: &mut Pending) {
        match stmt {
            ir::Stmt::Expr(expr) => self.analyze_expr(expr, pending),
            ir::Stmt::Block(block, _) => {
                pending.clear();
                self.analyze_block(block);
            }
            ir::Stmt::While(while_loop, _) => {
                self.reads_expr(&while_loop.condition, pending);
                pending.clear();
                self.analyze_block(&while_loop.block);
            }
            ir::Stmt::If {
                branches,
                default,
                ..
            } => {
                for branch in branches {
                    self.reads_expr(&branch.condition, pending);
                }
                pending.clear();
                for branch in branches {
                    self.analyze_block(&branch.block);
                }
                if let Some(default) = default {
                    self.analyze_block(default);
                }
            }
            ir::Stmt::Switch {
                scrutinee,
                branches,
                default,
                ..
            } => {
                self.reads_expr(scrutinee, pending);
                for case in branches {
                    self.reads_expr(&case.matcher, pending);
                }
                pending.clear();
                for case in branches {
                    self.analyze_block(&case.block);
                }
                if let Some(default) = default {
                    self.analyze_block(default);
                }
            }
            ir::Stmt::InitArray {
                local,
                elements,
                span,
                ..
            } => {
                // `source_binding` is query-only and never evaluated.
                for element in elements {
                    self.reads_expr(element, pending);
                }
                self.write_local(*local, *span, pending);
            }
            // Default initialization is not an authored store.
            ir::Stmt::InitDefault { .. } => {}
            ir::Stmt::Return(expr, _) => {
                if let Some(expr) = expr {
                    self.reads_expr(expr, pending);
                }
                pending.clear();
            }
            ir::Stmt::Break(_) | ir::Stmt::Continue(_) => pending.clear(),
        }
    }

    fn analyze_expr(&mut self, expr: &ir::Expr<'ctx>, pending: &mut Pending) {
        if let ir::Expr::Assign {
            place, expr, span, ..
        } = expr
        {
            // The destination's projections and the value are evaluated before
            // the store, so `x = x` reads `x` and is not a dead store.
            self.reads_place(place, pending);
            self.reads_expr(expr, pending);
            if let ir::Expr::Local(local, _) = &**place {
                self.write_local(*local, *span, pending);
            }
        } else {
            self.reads_expr(expr, pending);
        }
    }

    fn reads_place(&mut self, place: &ir::Expr<'ctx>, pending: &mut Pending) {
        match place {
            ir::Expr::Local(..) | ir::Expr::Capture(..) => {}
            ir::Expr::Field { receiver, .. } => self.reads_expr(receiver, pending),
            ir::Expr::Index { array, index, .. } => {
                self.reads_expr(array, pending);
                self.reads_expr(index, pending);
            }
            other => self.reads_expr(other, pending),
        }
    }

    fn reads_expr(&mut self, expr: &ir::Expr<'ctx>, pending: &mut Pending) {
        match expr {
            ir::Expr::Local(local, _) | ir::Expr::Capture(local, _) => {
                pending.remove(local);
            }
            ir::Expr::Const(..) | ir::Expr::Null { .. } | ir::Expr::Nop(_) => {}
            ir::Expr::NewInstance { .. } => {}
            ir::Expr::Construct { args, .. } => {
                for arg in args {
                    self.reads_expr(arg, pending);
                }
            }
            ir::Expr::NewClosure { closure, .. } => {
                // Creating a closure reads the locals it captures. Its body has
                // its own execution order, so analyze it separately.
                for capture in &closure.captures {
                    pending.remove(capture);
                }
                self.analyze_block(&closure.block);
            }
            ir::Expr::Call { call, .. } => {
                if let Some(receiver) = call.receiver() {
                    self.reads_expr(receiver, pending);
                }
                for arg in call.args() {
                    self.reads_expr(arg, pending);
                }
            }
            ir::Expr::Assign { place, expr, .. } => {
                self.reads_place(place, pending);
                self.reads_expr(expr, pending);
            }
            ir::Expr::Field { receiver, .. } => self.reads_expr(receiver, pending),
            ir::Expr::Index { array, index, .. } => {
                self.reads_expr(array, pending);
                self.reads_expr(index, pending);
            }
            ir::Expr::Conditional {
                condition,
                then,
                else_,
                ..
            } => {
                self.reads_expr(condition, pending);
                self.reads_expr(then, pending);
                self.reads_expr(else_, pending);
            }
            ir::Expr::DynCast { expr, .. } => self.reads_expr(expr, pending),
        }
    }

    fn write_local(&mut self, local: ir::Local, span: Span, pending: &mut Pending) {
        if self.captured.contains(&local) || !self.user_locals.contains(&local) {
            return;
        }
        if let Some(previous) = pending.insert(local, span) {
            self.reporter.report(Diagnostic::DeadStore(
                self.names.get(&local).copied().flatten(),
                previous,
                Some(span),
            ));
        }
    }
}
