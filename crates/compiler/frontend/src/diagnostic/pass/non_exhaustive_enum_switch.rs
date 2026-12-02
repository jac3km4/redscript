use hashbrown::HashSet;
use redscript_community_ast::Span;

use super::{DiagnosticContext, DiagnosticPass};
use crate::visitor::Visitor;
use crate::{CompileErrorReporter, Diagnostic, LoweredFunction, Symbols, ir, types};

#[derive(Debug, Default)]
pub struct NonExhaustiveEnumSwitch;

impl DiagnosticPass for NonExhaustiveEnumSwitch {
    fn run<'ctx>(
        &self,
        ctx: &DiagnosticContext<'_, 'ctx>,
        func: &LoweredFunction<'ctx>,
        reporter: &mut CompileErrorReporter<'ctx>,
    ) {
        let mut visitor = EnumSwitchVisitor {
            symbols: ctx.symbols,
            reporter,
        };
        visitor.visit_block(&func.block);
    }
}

struct EnumSwitchVisitor<'a, 'ctx> {
    symbols: &'a Symbols<'ctx>,
    reporter: &'a mut CompileErrorReporter<'ctx>,
}

impl<'ctx> EnumSwitchVisitor<'_, 'ctx> {
    fn enum_variant_value(
        &self,
        enum_: &crate::Enum<'ctx>,
        field: crate::FieldId<'ctx>,
    ) -> Option<i64> {
        // Enum variants are interned in declaration order, which `variants()`
        // preserves, so the field index addresses the same entry.
        enum_
            .variants()
            .nth(usize::from(field.index()))
            .map(|(_, value)| value)
    }
}

impl<'ctx> Visitor<'ctx> for EnumSwitchVisitor<'_, 'ctx> {
    fn visit_switch(
        &mut self,
        scrutinee: &ir::Expr<'ctx>,
        scrutinee_type: &ir::Type<'ctx>,
        branches: &[ir::Case<'ctx>],
        _default_index: usize,
        default: Option<&ir::Block<'ctx>>,
        span: Span,
    ) {
        self.visit_expr(scrutinee);
        for branch in branches {
            self.visit_expr(&branch.matcher);
            self.visit_block(&branch.block);
        }
        if let Some(block) = default {
            self.visit_block(block);
            // An explicit `default` branch makes the switch exhaustive.
            return;
        }

        // Pattern-based switches lower to a synthetic `Bool` scrutinee, so this
        // check only applies to genuine enum-typed expression switches.
        let Ok(types::Type::Data(app)) = scrutinee_type.coalesced(self.symbols) else {
            return;
        };
        let Some(enum_) = self.symbols[app.id()].schema().as_enum() else {
            return;
        };

        let mut covered: HashSet<i64> = HashSet::default();
        for branch in branches {
            if let ir::Expr::Const(ir::Const::EnumVariant(field), _) = &branch.matcher
                && let Some(value) = self.enum_variant_value(enum_, *field)
            {
                covered.insert(value);
            }
        }

        // Report one name per distinct missing value so aliases do not
        // multiply the message.
        let mut missing = Vec::new();
        let mut seen_values: HashSet<i64> = HashSet::default();
        for (name, value) in enum_.variants() {
            if covered.contains(&value) {
                continue;
            }
            if seen_values.insert(value) {
                missing.push(name);
            }
        }

        if !missing.is_empty() {
            self.reporter.report(Diagnostic::NonExhaustiveEnumSwitch(
                missing.into_boxed_slice(),
                span,
            ));
        }
    }
}
