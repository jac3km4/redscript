use std::borrow::Cow;

use redscript_community_ast::{self as ast, Span, Spanned};

use super::constants::annotation;
use crate::{AnnotationUsage, Diagnostic, DiagnosticReporter};

/// A field's `@runtimeProperty` key/value pairs, in source order.
type FieldProperties<'ctx> = Vec<(Cow<'ctx, str>, Cow<'ctx, str>)>;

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
        reporter: &mut DiagnosticReporter<'ctx>,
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

    /// Drains `@profile` annotations, keeping the first valid label.
    ///
    /// Malformed arguments and later duplicates are reported, so callers only
    /// need to decide whether the annotation is allowed here.
    pub(super) fn extract_profile(
        &mut self,
        reporter: &mut DiagnosticReporter<'ctx>,
    ) -> Option<Cow<'ctx, str>> {
        let mut profile = None;
        for (ann, span) in self.extract_if(|ann, _| ann.name == annotation::PROFILE) {
            let [(ast::Expr::Constant(ast::Constant::String(label)), _)] = &ann.args[..] else {
                reporter.report(Diagnostic::InvalidAnnotationUsage(
                    AnnotationUsage::Profile,
                    span,
                ));
                continue;
            };
            if profile.replace(label.clone()).is_some() {
                reporter.report(Diagnostic::DuplicateAnnotation(annotation::PROFILE, span));
            }
        }
        profile
    }

    /// Drains `@runtimeProperty` and `@hint` annotations from a field.
    ///
    /// Returns the runtime properties in source order and the first hint.
    /// Malformed arguments and a second `@hint` are reported.
    pub(super) fn extract_field_metadata(
        &mut self,
        reporter: &mut DiagnosticReporter<'ctx>,
    ) -> (FieldProperties<'ctx>, Option<Cow<'ctx, str>>) {
        let mut properties = Vec::new();
        let mut hint = None;
        for (ann, span) in self.extract_if(|ann, _| {
            matches!(ann.name, annotation::RUNTIME_PROPERTY | annotation::HINT)
        }) {
            match (ann.name, &ann.args[..]) {
                (
                    annotation::RUNTIME_PROPERTY,
                    [
                        (ast::Expr::Constant(ast::Constant::String(key)), _),
                        (ast::Expr::Constant(ast::Constant::String(value)), _),
                    ],
                ) => properties.push((key.clone(), value.clone())),
                (annotation::HINT, [(ast::Expr::Constant(ast::Constant::String(value)), _)]) => {
                    if hint.replace(value.clone()).is_some() {
                        reporter.report(Diagnostic::DuplicateAnnotation(annotation::HINT, span));
                    }
                }
                (annotation::RUNTIME_PROPERTY, _) => reporter.report(
                    Diagnostic::InvalidAnnotationUsage(AnnotationUsage::RuntimeProperty, span),
                ),
                (annotation::HINT, _) => reporter.report(Diagnostic::InvalidAnnotationUsage(
                    AnnotationUsage::Hint,
                    span,
                )),
                _ => unreachable!(),
            }
        }
        (properties, hint)
    }

    /// Reports every remaining annotation.
    pub(super) fn reject_remaining(self, reporter: &mut DiagnosticReporter<'ctx>) {
        for (annotation, span) in self.0 {
            reporter.report(Diagnostic::UnknownAnnotation(annotation.name, span));
        }
    }
}
