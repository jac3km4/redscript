use std::fs;

use anyhow::Context;
use hashbrown::{HashMap, HashSet};
use redscript_code_edit::{CodeEdit, TextEdit};
use redscript_compiler_api::ast::{FileId, SourceMap};
use redscript_compiler_api::{Diagnostic, Enum, LowerError, Symbols};

pub const MIGRATION_MESSAGE: &str = "REDscript has detected scripts that require migration. This \
     means that you either just upgraded REDscript or installed an outdated mod. REDscript will \
     migrate them for you automatically when you click OK.";

pub fn migrate_if_needed<'ctx>(
    diagnostics: &[Diagnostic<'ctx>],
    symbols: &Symbols<'ctx>,
    sources: &'ctx SourceMap,
    show_ui: bool,
    hooks: &mut dyn crate::UiHooks,
) -> anyhow::Result<bool> {
    let edits = generate_edits(diagnostics, symbols);
    if edits.is_empty() {
        return Ok(false);
    }

    let mut edits_by_file = HashMap::<FileId, Vec<TextEdit<'_>>>::new();
    for edit in &edits {
        let Ok(edit) = TextEdit::from_code_edit(edit, symbols, sources) else {
            continue;
        };
        edits_by_file.entry(edit.file).or_default().push(edit);
    }
    if edits_by_file.is_empty() {
        return Ok(false);
    }

    if !show_ui || !hooks.confirm_migration(MIGRATION_MESSAGE) {
        return Ok(false);
    }

    for (file_id, mut edits) in edits_by_file {
        edits.sort_by_key(|edit| edit.start);

        let Some(file) = sources.get(file_id) else {
            log::warn!("skipping migration for missing source file {file_id:?}");
            continue;
        };
        let mut contents = fs::read_to_string(file.path())
            .context("failed to read a script file for migration")?;
        let applied = TextEdit::apply_many(edits, &mut contents);
        fs::write(file.path(), contents).context("failed to write a migrated script file")?;
        log::info!(
            "Applied {applied} migration changes to '{}'",
            file.path().display()
        );
    }

    Ok(true)
}

fn generate_edits<'ctx>(
    diagnostics: &[Diagnostic<'ctx>],
    symbols: &Symbols<'ctx>,
) -> HashSet<CodeEdit<'ctx>> {
    let enum_map = symbols
        .types()
        .filter(|(_, def)| def.schema().as_enum().and_then(Enum::span).is_some())
        .map(|(id, _)| (id.simple_name(), id))
        .collect::<HashMap<_, _>>();

    diagnostics
        .iter()
        .filter_map(|diagnostic| match diagnostic {
            Diagnostic::LoweringError(error) => match error {
                &LowerError::NewWithConstructible { type_id, span } => {
                    Some(CodeEdit::FixStructNewConstructor(type_id, span))
                }
                LowerError::UnresolvedVar(name, _) | LowerError::UnresolvedType(name, _) => {
                    if let Some(&id) = enum_map.get(*name) {
                        Some(CodeEdit::MakeTypePublic(id))
                    } else {
                        None
                    }
                }
                _ => None,
            },
            _ => None,
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use redscript_compiler_api::ast::Span;

    use super::*;
    use crate::UiHooks;

    struct RecordingHooks {
        prompts: usize,
        accept: bool,
    }

    impl UiHooks for RecordingHooks {
        fn show_error(&mut self, _: &str, _: &str) {}

        fn confirm_migration(&mut self, _: &str) -> bool {
            self.prompts += 1;
            self.accept
        }
    }

    #[test]
    fn empty_edits_do_not_prompt() {
        let sources = SourceMap::new();
        let symbols = Symbols::with_default_types();
        let mut hooks = RecordingHooks {
            prompts: 0,
            accept: true,
        };

        let migrated = migrate_if_needed(&[], &symbols, &sources, true, &mut hooks).unwrap();

        assert!(!migrated);
        assert_eq!(hooks.prompts, 0);
    }

    #[test]
    fn disabled_ui_does_not_prompt_for_edits() {
        let symbols = Symbols::with_default_types();
        let type_id = symbols.types().next().unwrap().0;
        let sources = SourceMap::new();
        let file = sources.push_back("script.reds", format!("new {};", type_id.simple_name()));
        let span = Span::new(0, 4, file);
        let diagnostic =
            Diagnostic::LoweringError(LowerError::NewWithConstructible { type_id, span });
        let mut hooks = RecordingHooks {
            prompts: 0,
            accept: true,
        };

        let migrated =
            migrate_if_needed(&[diagnostic], &symbols, &sources, false, &mut hooks).unwrap();

        assert!(!migrated);
        assert_eq!(hooks.prompts, 0);
    }
}
