use redscript_community_ast::Span;

use super::{DiagnosticContext, DiagnosticPass};
use crate::visitor::Visitor;
use crate::{CompileErrorReporter, Diagnostic, FunctionId, LoweredFunction, Symbols, ir};

#[derive(Debug, Default)]
pub struct UnforwardedWrapMethod;

impl DiagnosticPass for UnforwardedWrapMethod {
    fn run<'ctx>(
        &self,
        ctx: &DiagnosticContext<'_, 'ctx>,
        func: &LoweredFunction<'ctx>,
        reporter: &mut CompileErrorReporter<'ctx>,
    ) {
        // `@replaceMethod` and ordinary methods intentionally skip the original.
        if !matches!(ctx.id, FunctionId::Wrapper(_)) {
            return;
        }

        let mut visitor = ForwardVisitor {
            symbols: ctx.symbols,
            found: false,
        };
        visitor.visit_block(&func.block);
        if !visitor.found {
            reporter.report(Diagnostic::UnforwardedWrapMethod(func.span));
        }
    }
}

struct ForwardVisitor<'a, 'ctx> {
    symbols: &'a Symbols<'ctx>,
    found: bool,
}

impl<'ctx> Visitor<'ctx> for ForwardVisitor<'_, 'ctx> {
    fn visit_call(&mut self, call: &ir::Call<'ctx>, _span: Span) {
        // The synthesized `wrappedMethod` binding is the only free function
        // carrying a wrap target.
        if let ir::Call::FreeFunction { function, .. } = call
            && self.symbols[*function].wrap_target().is_some()
        {
            self.found = true;
        }
        if let Some(receiver) = call.receiver() {
            self.visit_expr(receiver);
        }
        for arg in call.args() {
            self.visit_expr(arg);
        }
    }
}
