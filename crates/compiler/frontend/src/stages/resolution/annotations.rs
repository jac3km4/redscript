use redscript_community_ast::{self as ast, Span, Spanned};

use crate::{CompileErrorReporter, Diagnostic};

/// Parsed annotations with drain-based consumption.
///
/// Callers either extract the annotations they understand with
/// [`Self::extract_if`], or reject everything outside a supported set with
/// [`Self::reject_unmatched`] and then consume the rest with
/// [`Self::into_vec`]. Unsupported annotations can never be silently ignored.
#[derive(Debug, Default)]
pub(super) struct Annotations<'ctx>(Vec<Spanned<ast::SourceAnnotation<'ctx>>>);

impl<'ctx> Annotations<'ctx> {
    pub(super) fn new(annotations: Vec<Spanned<ast::SourceAnnotation<'ctx>>>) -> Self {
        Self(annotations)
    }

    pub(super) fn iter(&self) -> impl Iterator<Item = &Spanned<ast::SourceAnnotation<'ctx>>> {
        self.0.iter()
    }

    /// Removes and yields every annotation accepted by `predicate`.
    ///
    /// The iterator must be fully consumed for all matching annotations to be
    /// removed. Unmatched annotations keep their relative order.
    pub(super) fn extract_if<'a>(
        &'a mut self,
        mut predicate: impl FnMut(&ast::SourceAnnotation<'ctx>, Span) -> bool + 'a,
    ) -> impl Iterator<Item = Spanned<ast::SourceAnnotation<'ctx>>> + 'a {
        self.0
            .extract_if(.., move |(annotation, span)| predicate(annotation, *span))
    }

    /// Reports every annotation for which `keep` returns `false`.
    ///
    /// Use this when a code path supports a known set of annotations, then
    /// consume the remaining ones with [`Self::into_vec`].
    pub(super) fn reject_unmatched(
        &mut self,
        mut keep: impl FnMut(&ast::SourceAnnotation<'ctx>, Span) -> bool,
        reporter: &mut CompileErrorReporter<'ctx>,
    ) {
        for (annotation, span) in self
            .0
            .extract_if(.., |(annotation, span)| !keep(annotation, *span))
        {
            reporter.report(Diagnostic::UnknownAnnotation(annotation.name, span));
        }
    }

    /// Consumes the collection, returning the annotations left for the caller.
    pub(super) fn into_vec(self) -> Vec<Spanned<ast::SourceAnnotation<'ctx>>> {
        self.0
    }

    /// Reports every remaining annotation.
    pub(super) fn reject_remaining(self, reporter: &mut CompileErrorReporter<'ctx>) {
        for (annotation, span) in self.0 {
            reporter.report(Diagnostic::UnknownAnnotation(annotation.name, span));
        }
    }
}
