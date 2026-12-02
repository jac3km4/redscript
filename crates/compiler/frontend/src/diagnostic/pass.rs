use crate::{CompileErrorReporter, FunctionId, LoweredFunction, Symbols};

mod constant_condition;
mod dead_store;
mod duplicate_switch_case;
mod empty_branch;
mod missing_return;
mod non_exhaustive_enum_switch;
mod unforwarded_wrap_method;
mod unreachable_code;
mod unused_locals;

pub use constant_condition::ConstantCondition;
pub use dead_store::DeadStore;
pub use duplicate_switch_case::DuplicateSwitchCase;
pub use empty_branch::{EmptyBranch, NoOpStatement};
pub use missing_return::MissingReturn;
pub use non_exhaustive_enum_switch::NonExhaustiveEnumSwitch;
pub use unforwarded_wrap_method::UnforwardedWrapMethod;
pub use unreachable_code::UnreachableCode;
pub use unused_locals::UnusedLocals;

/// Per-function context available to diagnostic passes.
///
/// `id` identifies the resolved declaration being inspected and `symbols`
/// exposes the resolved program (type schemas, function signatures, enum
/// variants) needed by passes that reason beyond the lowered IR alone.
#[derive(Debug, Clone, Copy)]
pub struct DiagnosticContext<'a, 'ctx> {
    pub id: FunctionId<'ctx>,
    pub symbols: &'a Symbols<'ctx>,
}

#[cfg(not(feature = "sync"))]
pub trait DiagnosticPass {
    fn run<'ctx>(
        &self,
        ctx: &DiagnosticContext<'_, 'ctx>,
        func: &LoweredFunction<'ctx>,
        reporter: &mut CompileErrorReporter<'ctx>,
    );
}

#[cfg(feature = "sync")]
pub trait DiagnosticPass: Sync {
    fn run<'ctx>(
        &self,
        ctx: &DiagnosticContext<'_, 'ctx>,
        func: &LoweredFunction<'ctx>,
        reporter: &mut CompileErrorReporter<'ctx>,
    );
}
