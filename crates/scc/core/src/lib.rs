use std::borrow::Cow;
use std::path::PathBuf;
use std::{env, fs, io};

use anyhow::Context;
use output::extract_refs;
pub use output::{SccOutput, SourceRef, SourceRefType};
use redscript_compiler_api::ast::SourceMap;
use redscript_compiler_api::{
    Compilation, Diagnostic, DiagnosticFilter, DiagnosticLevel, Diagnostics, FlushError, SaveError,
    SourceMapExt, Symbols, TypeInterner,
};
use report::{CompilationFailure, ErrorReport};
pub use settings::SccSettings;
use settings::{BACKUP_FILE_EXT, TIMESTAMP_FILE_EXT};
use timestamp::CompileTimestamp;
use vmap::Map;

use crate::lock::FileLock;

mod hints;
mod lock;
mod logger;
mod migration;
mod output;
mod report;
mod settings;
#[cfg(test)]
mod test_support;
mod timestamp;

const FATAL_DIAGNOSTIC_LEVEL: DiagnosticLevel = DiagnosticLevel::Error;

pub(crate) trait UiHooks {
    fn show_error(&mut self, title: &str, message: &str);
    fn confirm_migration(&mut self, message: &str) -> bool;
}

struct TfdUiHooks;

impl UiHooks for TfdUiHooks {
    fn show_error(&mut self, title: &str, message: &str) {
        tfd::MessageBox::new(title, message)
            .with_icon(tfd::MessageBoxIcon::Error)
            .run_modal();
    }

    fn confirm_migration(&mut self, message: &str) -> bool {
        matches!(
            tfd::MessageBox::new("REDscript migration", message)
                .with_icon(tfd::MessageBoxIcon::Info)
                .run_modal_ok_cancel(tfd::OkCancel::Ok),
            tfd::OkCancel::Ok
        )
    }
}

pub fn compile(settings: &SccSettings) -> anyhow::Result<SccOutput> {
    logger::setup(settings.root_dir());
    log::info!("Running REDscript {}", env!("CARGO_PKG_VERSION"));
    compile_with_hooks(settings, &mut TfdUiHooks)
}

pub(crate) fn compile_with_hooks(
    settings: &SccSettings,
    hooks: &mut dyn UiHooks,
) -> anyhow::Result<SccOutput> {
    compile_impl(settings, hooks)
}

fn compile_impl(
    settings: &SccSettings,
    hooks: &mut dyn UiHooks,
) -> Result<SccOutput, anyhow::Error> {
    #[derive(Debug, PartialEq, Eq)]
    enum State {
        Uninitialized,
        Retry,
        Retrying,
    }

    let mut state = State::Uninitialized;

    loop {
        match lock_and_compile(settings, |diagnostics, symbols, sources| {
            if state == State::Uninitialized
                && migration::migrate_if_needed(
                    diagnostics.as_ref(),
                    &symbols,
                    sources,
                    settings.should_show_error_report(),
                    hooks,
                )?
            {
                state = State::Retry;
                Ok(true)
            } else {
                diagnostics.dump(
                    sources,
                    DiagnosticFilter::Predicate(Box::new(diagnostic_filter)),
                )?;
                Ok(false)
            }
        }) {
            Ok(output) => {
                log::info!("Compilation successful");
                return Ok(output);
            }
            Err(err) => {
                if state == State::Retry {
                    log::info!("Retrying compilation after a migration");
                    state = State::Retrying;
                    continue;
                }

                log::error!("Compilation failed: {err:#}");
                if settings.should_show_error_report() {
                    let report = ErrorReport::new(&err, settings).to_string();
                    hooks.show_error("REDscript error", &report);
                }
                return Err(err);
            }
        }
    }
}

fn lock_and_compile(
    settings: &SccSettings,
    mut on_error: impl for<'ctx> FnMut(
        &Diagnostics<'ctx>,
        Symbols<'ctx>,
        &'ctx SourceMap,
    ) -> anyhow::Result<bool>,
) -> anyhow::Result<SccOutput> {
    let cache_file = settings.cache_file_path();
    if let Some(cache_dir) = cache_file
        .parent()
        .filter(|dir| !dir.as_os_str().is_empty())
    {
        fs::create_dir_all(cache_dir).with_context(|| {
            format!("failed to create cache directory '{}'", cache_dir.display())
        })?;
    }

    let ts_path = cache_file.with_extension(TIMESTAMP_FILE_EXT);
    let mut ts_file = FileLock::new(
        fs::OpenOptions::new()
            .read(true)
            .write(true)
            .create(true)
            .truncate(false)
            .open(&ts_path)
            .with_context(|| format!("failed to open timestamp file '{}'", ts_path.display()))?,
    )
    .with_context(|| {
        format!(
            "failed to acquire a write lock on timestamp file '{}'",
            ts_path.display()
        )
    })?;

    let input_file = prepare_input_cache(settings, &mut ts_file)?;
    let output_file = settings.output_cache_file_path();
    if settings.has_separate_output_cache()?
        && let Some(output_dir) = output_file
            .parent()
            .filter(|dir| !dir.as_os_str().is_empty())
    {
        fs::create_dir_all(output_dir).with_context(|| {
            format!(
                "failed to create output cache directory '{}'",
                output_dir.display()
            )
        })?;
    }

    let sources = SourceMap::from_paths_recursively(settings.script_paths())?;
    log::info!(
        "Compiling {} files:\n{}",
        sources.len(),
        sources.display_at(settings.root_dir())
    );
    sources.populate_boot_lib();

    let interner = TypeInterner::default();
    let (mmap, _f) = Map::with_options()
        .open(&input_file)
        .with_context(|| format!("failed to map input cache file '{}'", input_file.display()))?;

    let refs = match Compilation::builder()
        .bundle(&mmap)
        .sources(&sources)
        .type_interner(&interner)
        .diagnostics(&[])
        .type_flags(Cow::Borrowed(settings.type_flags()))
        .fatal_diagnostic_level(FATAL_DIAGNOSTIC_LEVEL)
        .analyze()?
        .flush(&output_file)
    {
        Err(FlushError::Write(SaveError::Mmap(err)))
            if err.kind() == io::ErrorKind::PermissionDenied =>
        {
            return Err(anyhow::Error::new(err).context(format!(
                "could not write to '{}', make sure the file is not read-only",
                output_file.display()
            )));
        }
        Err(FlushError::FatalErrors(diagnostics, symbols)) => {
            if on_error(&diagnostics, symbols, &sources)? {
                return Err(anyhow::anyhow!("retrying compilation after a migration"));
            }
            return Err(CompilationFailure::new(diagnostics, &sources, settings)?.into());
        }
        Err(FlushError::Write(err)) => {
            return Err(anyhow::Error::new(err).context(format!(
                "failed to write output cache file '{}'",
                output_file.display()
            )));
        }
        Err(err) => anyhow::bail!("{err}"),
        Ok((syms, diagnostics)) => {
            diagnostics.dump(
                &sources,
                DiagnosticFilter::Predicate(Box::new(diagnostic_filter)),
            )?;

            log::info!("Successfully written '{}'", output_file.display());
            extract_refs(&syms, &interner)
        }
    };

    if !settings.has_separate_output_cache()? {
        let metadata = output_file.metadata().with_context(|| {
            format!(
                "failed to read output cache metadata '{}'",
                output_file.display()
            )
        })?;
        CompileTimestamp::try_from(&metadata)
            .with_context(|| {
                format!(
                    "failed to obtain a timestamp of '{}'",
                    output_file.display()
                )
            })?
            .write(&mut ts_file)
            .with_context(|| format!("failed to write timestamp file '{}'", ts_path.display()))?;
    }

    Ok(SccOutput::new(sources, interner, refs))
}

fn prepare_input_cache(settings: &SccSettings, ts_file: &mut fs::File) -> anyhow::Result<PathBuf> {
    let cache_file = settings.cache_file_path();
    if !cache_file.exists() {
        if let Some(cache_dir) = cache_file
            .parent()
            .filter(|dir| !dir.as_os_str().is_empty())
        {
            fs::create_dir_all(cache_dir).with_context(|| {
                format!("failed to create cache directory '{}'", cache_dir.display())
            })?;
        }

        let base = settings.unmodified_cache_file_path();
        fs::copy(&base, &cache_file).with_context(|| {
            format!(
                "could not copy base cache file '{}' to '{}'",
                base.display(),
                cache_file.display()
            )
        })?;
    }

    let backup_file = cache_file.with_extension(BACKUP_FILE_EXT);
    if !backup_file.exists() {
        let base = settings.default_backup_cache_file_path();
        if base.exists() {
            log::info!("Re-initializing the backup file from '{}'", base.display());

            fs::copy(&base, &backup_file).with_context(|| {
                format!(
                    "could not copy base redscript backup file '{}' to '{}'",
                    base.display(),
                    backup_file.display()
                )
            })?;
        }
    }

    let write_ts = cache_file
        .metadata()
        .and_then(|meta| CompileTimestamp::try_from(&meta))
        .with_context(|| {
            format!(
                "failed to obtain a timestamp of cache file '{}'",
                cache_file.display()
            )
        })?;
    let saved_ts = CompileTimestamp::read(&mut *ts_file).with_context(|| {
        format!(
            "failed to read existing timestamp file '{}'",
            cache_file.with_extension(TIMESTAMP_FILE_EXT).display()
        )
    })?;

    if settings.has_separate_output_cache().with_context(|| {
        format!(
            "failed to compare output cache '{}' with input cache '{}'",
            settings.output_cache_file_path().display(),
            cache_file.display()
        )
    })? {
        match saved_ts {
            saved_ts if saved_ts != Some(write_ts) && backup_file.exists() => {
                log::info!(
                    "Removing a stale backup file at '{}'",
                    backup_file.display()
                );

                fs::remove_file(&backup_file).with_context(|| {
                    format!(
                        "failed to remove stale backup file '{}'",
                        backup_file.display()
                    )
                })?;
            }
            _ if backup_file.exists() => {
                log::info!("Restoring the backup file to '{}'", cache_file.display());

                fs::rename(&backup_file, &cache_file).with_context(|| {
                    format!(
                        "failed to restore backup file '{}' to '{}'",
                        backup_file.display(),
                        cache_file.display()
                    )
                })?;
            }
            _ => {}
        }
        Ok(cache_file.into_owned())
    } else {
        match saved_ts {
            None if backup_file.exists() => {
                log::info!("Previous cache backup file found");
            }
            saved_ts if saved_ts != Some(write_ts) => {
                log::info!(
                    "The final.redscripts file is not ours, copying it to '{}'",
                    backup_file.display()
                );

                fs::copy(&cache_file, &backup_file).with_context(|| {
                    format!(
                        "failed to copy cache file '{}' to '{}'",
                        cache_file.display(),
                        backup_file.display()
                    )
                })?;
            }
            Some(_) if !backup_file.exists() => {
                anyhow::bail!(
                    "a compilation timestamp was found, but backup files are missing, your \
                     installation might be corrupted, you should remove the contents of 'r6/cache/'
                     directory and verify game files with Steam/GOG"
                );
            }
            _ => {}
        }
        Ok(backup_file)
    }
}

/// `ErrorAllowedAtRuntime` diagnostics do not abort in-game compilation, but
/// they should still reach the log instead of silently disappearing.
fn diagnostic_filter(dia: &Diagnostic<'_>) -> bool {
    dia.level() >= DiagnosticLevel::Warning
}

#[cfg(test)]
mod tests {
    use std::io::Write;

    use super::test_support::TempDir;
    use super::*;

    #[test]
    fn missing_cache_directory_is_created_before_cache_preparation() {
        let dir = TempDir::new("missing-cache");
        let settings = SccSettings::new(dir.path().to_path_buf());
        let error = lock_and_compile(&settings, |_, _, _| Ok(false))
            .err()
            .expect("missing base cache should fail");
        let cache_file = settings.cache_file_path();
        assert!(cache_file.parent().expect("cache file has parent").is_dir());
        assert!(
            error
                .to_string()
                .starts_with("could not copy base cache file"),
            "{error:#}"
        );
    }

    #[test]
    fn prepare_input_cache_creates_custom_cache_directory() {
        let dir = TempDir::new("cache-dir");
        let root = dir.path().join("game");
        fs::create_dir_all(root.join("r6/cache")).unwrap();
        fs::write(root.join("r6/cache/final.redscripts"), b"BASE").unwrap();
        let custom = dir.path().join("custom/nested/final.redscripts");
        let mut settings = SccSettings::new(root);
        settings.set_custom_cache_file(custom.clone());
        let mut ts_file = fs::OpenOptions::new()
            .read(true)
            .write(true)
            .create(true)
            .truncate(false)
            .open(dir.path().join("timestamp"))
            .unwrap();

        let input = prepare_input_cache(&settings, &mut ts_file).unwrap();

        assert_eq!(fs::read(&custom).unwrap(), b"BASE");
        assert_eq!(input, custom.with_extension(BACKUP_FILE_EXT));
        assert_eq!(ts_file.metadata().unwrap().len(), 0);
    }

    #[test]
    fn separate_output_removes_stale_backup() {
        let dir = TempDir::new("stale-backup");
        let root = dir.path().join("game");
        let cache = root.join("r6/cache/final.redscripts");
        let backup = cache.with_extension(BACKUP_FILE_EXT);
        let output = dir.path().join("output.redscripts");
        fs::create_dir_all(cache.parent().unwrap()).unwrap();
        fs::write(&cache, b"CACHE").unwrap();
        fs::write(&backup, b"BACKUP").unwrap();
        fs::write(&output, b"OUTPUT").unwrap();
        let mut settings = SccSettings::new(root);
        settings.set_output_cache_file(output);
        let mut ts_file = fs::OpenOptions::new()
            .read(true)
            .write(true)
            .create(true)
            .truncate(false)
            .open(dir.path().join("timestamp"))
            .unwrap();
        ts_file.write_all(&0u128.to_le_bytes()).unwrap();

        let input = prepare_input_cache(&settings, &mut ts_file).unwrap();

        assert_eq!(input, cache);
        assert!(!backup.exists());
    }

    #[test]
    fn separate_output_restores_backup_when_timestamp_matches() {
        let dir = TempDir::new("restore-backup");
        let root = dir.path().join("game");
        let cache = root.join("r6/cache/final.redscripts");
        let backup = cache.with_extension(BACKUP_FILE_EXT);
        let output = dir.path().join("output.redscripts");
        fs::create_dir_all(cache.parent().unwrap()).unwrap();
        fs::write(&cache, b"CACHE").unwrap();
        fs::write(&backup, b"BACKUP").unwrap();
        fs::write(&output, b"OUTPUT").unwrap();
        let mut settings = SccSettings::new(root);
        settings.set_output_cache_file(output);
        let mut ts_file = fs::OpenOptions::new()
            .read(true)
            .write(true)
            .create(true)
            .truncate(false)
            .open(dir.path().join("timestamp"))
            .unwrap();
        let write_ts = CompileTimestamp::try_from(&cache.metadata().unwrap()).unwrap();
        write_ts.write(&mut ts_file).unwrap();

        let input = prepare_input_cache(&settings, &mut ts_file).unwrap();

        assert_eq!(input, cache);
        assert_eq!(fs::read(&cache).unwrap(), b"BACKUP");
        assert!(!backup.exists());
    }

    #[test]
    fn runtime_tolerated_diagnostics_are_still_dumped() {
        let span =
            redscript_compiler_api::ast::Span::new(0, 1, redscript_compiler_api::ast::FileId::BOOT);
        assert!(diagnostic_filter(&Diagnostic::MissingReturn(span)));
        assert!(diagnostic_filter(&Diagnostic::ImportIsPrivate(
            "name", span
        )));
        assert!(!diagnostic_filter(&Diagnostic::EmptyBranch(span)));
    }
}
