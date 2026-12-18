use std::borrow::Cow;

use anyhow::Context;
use redscript_compiler_api::ast::{FileId, SourceMap, Span};
use redscript_compiler_api::{Diagnostic, FieldId, LowerError, MethodId, Symbols, TypeId};

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum CodeEdit<'ctx> {
    FixStructNewConstructor(TypeId<'ctx>, Span),
    MakeMethodPublic(MethodId<'ctx>),
    MakeFieldPublic(FieldId<'ctx>),
    MakeTypePublic(TypeId<'ctx>),
}

impl<'ctx> CodeEdit<'ctx> {
    pub fn from_diagnostic(diagnostic: &Diagnostic<'ctx>) -> Option<Self> {
        match diagnostic {
            Diagnostic::LoweringError(error) => match error {
                &LowerError::NewWithConstructible { type_id, span } => {
                    Some(Self::FixStructNewConstructor(type_id, span))
                }
                LowerError::InaccessibleMethod(inaccessible_member, _) => {
                    Some(Self::MakeMethodPublic(*inaccessible_member.id()))
                }
                LowerError::InaccessibleField(inaccessible_member, _) => {
                    Some(Self::MakeFieldPublic(*inaccessible_member.id()))
                }
                _ => None,
            },
            _ => None,
        }
    }
}

#[derive(Debug)]
pub struct TextEdit<'ctx> {
    pub file: FileId,
    pub start: usize,
    pub end: usize,
    pub expected: Cow<'ctx, str>,
    pub content: Cow<'ctx, str>,
}

impl<'ctx> TextEdit<'ctx> {
    pub fn apply(&self, source: &mut String) -> bool {
        if source.get(self.start..self.end) != Some(&self.expected) {
            return false;
        }
        source.replace_range(self.start..self.end, &self.content);
        true
    }

    pub fn apply_many(edits: impl IntoIterator<Item = Self>, source: &mut String) -> usize {
        let mut edits: Vec<_> = edits.into_iter().collect();
        let Some(first) = edits.first() else {
            return 0;
        };
        let file = first.file;
        if edits.iter().any(|edit| edit.file != file) {
            return 0;
        }
        edits.sort_by_key(|edit| (edit.start, edit.end));
        let mut boundary = source.len();
        let mut last_insertion = None;
        let mut applied = 0;
        for edit in edits.into_iter().rev() {
            if edit.start > edit.end || edit.end > boundary {
                continue;
            }
            if edit.start == edit.end && last_insertion == Some(edit.start) {
                continue;
            }
            if source.get(edit.start..edit.end) != Some(edit.expected.as_ref()) {
                continue;
            }
            source.replace_range(edit.start..edit.end, &edit.content);
            boundary = edit.start;
            last_insertion = (edit.start == edit.end).then_some(edit.start);
            applied += 1;
        }
        applied
    }

    pub fn from_code_edit(
        edit: &CodeEdit<'ctx>,
        symbols: &Symbols<'ctx>,
        sources: &'ctx SourceMap,
    ) -> anyhow::Result<TextEdit<'ctx>> {
        match edit {
            CodeEdit::FixStructNewConstructor(type_id, span) => {
                fix_struct_new_constructor(*type_id, *span, sources)
            }
            CodeEdit::MakeMethodPublic(method) => {
                let (name, method) = symbols.get_method(*method).context("method not found")?;
                let span = method.span().context("method has no source location")?;
                make_item_public(name, span, sources)
            }
            CodeEdit::MakeFieldPublic(field) => {
                let (name, field) = symbols.get_field(*field).context("field not found")?;
                let span = field.span().context("field has no source location")?;
                make_item_public(name, span, sources)
            }
            CodeEdit::MakeTypePublic(id) => {
                let def = symbols.get_type(*id).context("type not found")?;
                let span = def.span().context("type has no source location")?;
                make_item_public(&id.simple_name(), span, sources)
            }
        }
    }
}

fn fix_struct_new_constructor<'ctx>(
    type_id: TypeId<'ctx>,
    span: Span,
    sources: &'ctx SourceMap,
) -> anyhow::Result<TextEdit<'ctx>> {
    let name = type_id.simple_name();

    let file = sources.get(span.file).context("file not found for span")?;
    let source = file.source();

    let slice = source
        .get(span.start as usize..)
        .context("span out of bounds")?;
    let rem = slice
        .strip_prefix("new")
        .context("missing 'new'")?
        .trim_start()
        .strip_prefix(&*name)
        .context("missing struct name")?;

    let start = span.start as usize;
    let end = start + (slice.len() - rem.len());
    Ok(TextEdit {
        file: span.file,
        start,
        end,
        expected: source[start..end].into(),
        content: name,
    })
}

fn make_item_public<'ctx>(
    name: &str,
    name_span: Span,
    sources: &'ctx SourceMap,
) -> anyhow::Result<TextEdit<'ctx>> {
    let file = sources
        .get(name_span.file)
        .context("file not found for span")?;
    let source = file.source();
    let slice = source
        .get(..name_span.end as usize)
        .context("span out of bounds")?;
    let prefix = slice.strip_suffix(name).context("missing item name")?;

    let mut cursor = prefix.len();
    let mut first_modifier = None;
    let mut visibility = None;
    loop {
        let trimmed = prefix[..cursor].trim_end_matches(char::is_whitespace);
        let token_end = trimmed.len();
        let mut token_start = token_end;
        while let Some(ch) = prefix[..token_start].chars().next_back() {
            if ch.is_ascii_alphanumeric() || ch == '_' {
                token_start -= ch.len_utf8();
            } else {
                break;
            }
        }
        if token_start == token_end {
            break;
        }
        let token = &prefix[token_start..token_end];
        if !is_item_modifier(token) {
            break;
        }
        first_modifier = Some(token_start);
        if matches!(token, "public" | "private" | "protected") {
            visibility = Some(token_start..token_end);
        }
        cursor = token_start;
    }

    if let Some(range) = visibility {
        let expected = source
            .get(range.clone())
            .context("visibility out of bounds")?;
        Ok(TextEdit {
            file: name_span.file,
            start: range.start,
            end: range.end,
            expected: expected.into(),
            content: "public".into(),
        })
    } else {
        let start = first_modifier.unwrap_or(prefix.len());
        Ok(TextEdit {
            file: name_span.file,
            start,
            end: start,
            expected: "".into(),
            content: "public ".into(),
        })
    }
}

fn is_item_modifier(token: &str) -> bool {
    matches!(
        token,
        "public"
            | "private"
            | "protected"
            | "abstract"
            | "cb"
            | "const"
            | "editable"
            | "exec"
            | "explicit"
            | "final"
            | "func"
            | "implicit"
            | "importonly"
            | "inlined"
            | "instanceeditable"
            | "native"
            | "persistent"
            | "quest"
            | "replicated"
            | "static"
            | "testonly"
            | "class"
            | "struct"
            | "enum"
            | "let"
            | "var"
            | "event"
    )
}

#[cfg(test)]
mod tests {
    use redscript_compiler_api::ast::{FileId, SourceMap, Span};

    use super::*;

    fn apply_public(source: &str, name: &str) -> String {
        let sources = SourceMap::new();
        let file = sources.push_back("test.reds", source);
        let start = source.find(name).unwrap() as u32;
        let span = Span::new(start, start + name.len() as u32, file);
        let edit = make_item_public(name, span, &sources).unwrap();
        let mut output = source.to_owned();
        assert_eq!(TextEdit::apply_many([edit], &mut output), 1);
        output
    }

    #[test]
    fn make_item_public_handles_unicode_whitespace_and_newlines() {
        assert_eq!(
            apply_public("private\u{a0}func Foo() {}", "Foo"),
            "public\u{a0}func Foo() {}"
        );
        assert_eq!(
            apply_public("private\nfunc Foo() {}", "Foo"),
            "public\nfunc Foo() {}"
        );
        assert_eq!(apply_public("func Foo() {}", "Foo"), "public func Foo() {}");
        assert_eq!(
            apply_public("protected func Foo() {}", "Foo"),
            "public func Foo() {}"
        );
        assert_eq!(
            apply_public("public func Foo() {}", "Foo"),
            "public func Foo() {}"
        );
    }

    fn edit(
        file: FileId,
        start: usize,
        end: usize,
        expected: &str,
        content: &str,
    ) -> TextEdit<'static> {
        TextEdit {
            file,
            start,
            end,
            expected: expected.to_owned().into(),
            content: content.to_owned().into(),
        }
    }

    #[test]
    fn apply_many_sorts_edits_and_rejects_overlaps() {
        let sources = SourceMap::new();
        let file = sources.push_back("test.reds", "abc def ghi");
        let mut source = "abc def ghi".to_owned();
        let edits = [
            edit(file, 4, 7, "def", "DEF"),
            edit(file, 0, 3, "abc", "ABC"),
        ];
        assert_eq!(TextEdit::apply_many(edits, &mut source), 2);
        assert_eq!(source, "ABC DEF ghi");

        let mut source = "abc def".to_owned();
        let edits = [
            edit(file, 0, 4, "abc ", "X"),
            edit(file, 2, 7, "c def", "Y"),
        ];
        assert_eq!(TextEdit::apply_many(edits, &mut source), 1);
        assert_eq!(source, "abY");

        let mut source = "abc".to_owned();
        assert_eq!(
            TextEdit::apply_many([edit(file, 3, 1, "", "X")], &mut source),
            0
        );
        assert_eq!(source, "abc");

        let mut source = "abc".to_owned();
        let edits = [edit(file, 1, 1, "", "X"), edit(file, 1, 1, "", "X")];
        assert_eq!(TextEdit::apply_many(edits, &mut source), 1);
        assert_eq!(source, "aXbc");
    }

    #[test]
    fn apply_many_rejects_mixed_files() {
        let sources = SourceMap::new();
        let file0 = sources.push_back("a.reds", "a");
        let file1 = sources.push_back("b.reds", "b");
        let mut source = "abc".to_owned();
        let edits = [edit(file0, 0, 1, "a", "A"), edit(file1, 1, 2, "b", "B")];
        assert_eq!(TextEdit::apply_many(edits, &mut source), 0);
        assert_eq!(source, "abc");
    }

    #[test]
    fn from_code_edit_handles_types_and_reports_errors() {
        let sources = SourceMap::new();
        let source = "private class Foo {}";
        let file = sources.push_back("test.reds", source);
        let interner = redscript_compiler_api::TypeInterner::default();
        let mut reporter = redscript_compiler_api::DiagnosticReporter::default();
        let (_, symbols) = redscript_compiler_api::infer_from_sources(
            &sources,
            redscript_compiler_api::Symbols::with_default_types(),
            &mut reporter,
            &interner,
        );
        let (id, _) = symbols
            .types()
            .find(|(id, _)| id.simple_name() == "Foo")
            .unwrap();
        let edit =
            TextEdit::from_code_edit(&CodeEdit::MakeTypePublic(id), &symbols, &sources).unwrap();
        let mut output = source.to_owned();
        assert_eq!(TextEdit::apply_many([edit], &mut output), 1);
        assert_eq!(output, "public class Foo {}");

        let edit = CodeEdit::<'_>::FixStructNewConstructor(id, Span::new(0, 3, file));
        assert!(TextEdit::from_code_edit(&edit, &symbols, &sources).is_err());

        let empty_sources = SourceMap::new();
        assert!(TextEdit::from_code_edit(&edit, &symbols, &empty_sources).is_err());
    }
}
