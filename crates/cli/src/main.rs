use std::fs::{self, File};
use std::io::{BufWriter, Write};
use std::path::{Path, PathBuf};
use std::process::ExitCode;
use std::str::FromStr;

use anyhow::Context;
use argh::FromArgs;
use hashbrown::HashMap;
use mimalloc::MiMalloc;
use redscript_community_formatter::{FormatCtx, FormatSettings, SyntaxOps, format_document};
use redscript_compiler_api::ast::SourceMap;
use redscript_compiler_api::{
    Compilation, DiagnosticLevel, FlushError, ScriptBundle, SourceMapExt, TypeInterner, pass,
};
use redscript_decompiler::{Settings, decompile_all};
use redscript_dotfile::{Dotfile, FormatConfig};
use vmap::Map;

mod redmod;

#[global_allocator]
static GLOBAL: MiMalloc = MiMalloc;

/// redscript command line interface
#[derive(Debug, FromArgs)]
struct Args {
    #[argh(subcommand)]
    command: Command,
}

#[derive(Debug, FromArgs)]
#[argh(subcommand)]
enum Command {
    Decompile(DecompileOpts),
    Compile(CompileOpts),
    Lint(LintOpts),
    Format(FormatOpts),
    TranspileRedmod(redmod::TranspileOpts),
}

/// decompile a .redscripts file
#[derive(Debug, FromArgs)]
#[argh(subcommand, name = "decompile")]
struct DecompileOpts {
    /// path to an input .redscripts file
    #[argh(option, short = 'b')]
    bundle: PathBuf,
    /// path to an output file
    #[argh(option, short = 'o')]
    output: PathBuf,
    /// include implicit operations in the output (conversions etc.)
    #[argh(switch, short = 'v')]
    verbose: bool,
    /// size of the indentation
    #[argh(option)]
    indent: Option<u16>,
    /// max line width
    #[argh(option)]
    max_width: Option<u16>,
    /// max fields in a chain
    #[argh(option)]
    max_chain_fields: Option<u8>,
    /// max calls in a chain
    #[argh(option)]
    max_chain_calls: Option<u8>,
    /// max operators in a chain
    #[argh(option)]
    max_chain_operators: Option<u8>,
    /// max total chain length
    #[argh(option)]
    max_chain_total: Option<u8>,
    /// max significant digits in floating point numbers
    #[argh(option)]
    max_sig_digits: Option<u8>,
}

/// compile redscript source code into a .redscripts file
#[derive(Debug, FromArgs)]
#[argh(subcommand, name = "compile")]
struct CompileOpts {
    /// path to an input source file or directory
    #[argh(option, short = 's')]
    src: Vec<PathBuf>,
    /// path to a .redscripts file to use for incremental compilation
    #[argh(option, short = 'b')]
    bundle: PathBuf,
    /// path to an output .redscripts file
    #[argh(option, short = 'o')]
    output: PathBuf,
    /// enable a warning (accepted: unused_locals, unreachable_code, constant_condition, duplicate_switch_case, empty_branch, no_op_statement, dead_store, missing_return, non_exhaustive_switch, unforwarded_wrap_method; default: none; repeatable)
    #[argh(option, short = 'W')]
    warn_on: Vec<WarnOn>,
    /// minimum diagnostic level (accepted: pedantic, warning; default: warning)
    #[argh(option, short = 'L', default = "WarnOnLevel::Warning")]
    warn_level: WarnOnLevel,
    /// match SCC: allow runtime-tolerated diagnostics; hard errors still prevent output
    #[argh(switch)]
    runtime_compatible: bool,
}

/// lint redscript source code
#[derive(Debug, FromArgs)]
#[argh(subcommand, name = "lint")]
struct LintOpts {
    /// path to an input source file or directory
    #[argh(option, short = 's')]
    src: Vec<PathBuf>,
    /// path to a .redscripts file to use for incremental compilation
    #[argh(option, short = 'b')]
    bundle: PathBuf,
    /// enable a warning (accepted: unused_locals, unreachable_code, constant_condition, duplicate_switch_case, empty_branch, no_op_statement, dead_store, missing_return, non_exhaustive_switch, unforwarded_wrap_method; default: none; repeatable)
    #[argh(option, short = 'W')]
    warn_on: Vec<WarnOn>,
    /// minimum diagnostic level (accepted: pedantic, warning; default: warning)
    #[argh(option, short = 'L', default = "WarnOnLevel::Warning")]
    warn_level: WarnOnLevel,
    /// match SCC: allow runtime-tolerated diagnostics; hard errors still fail lint
    #[argh(switch)]
    runtime_compatible: bool,
}

/// format redscript source code
#[derive(Debug, FromArgs)]
#[argh(subcommand, name = "format")]
struct FormatOpts {
    /// path to an input source file or directory
    #[argh(option, short = 's')]
    src: PathBuf,
    /// write the formatted source code to the input files
    #[argh(switch)]
    save: bool,
    /// return exit code 1 if the source code is not formatted correctly
    #[argh(switch, short = 'c')]
    check: bool,
    /// size of the indentation
    #[argh(option)]
    indent: Option<u16>,
    /// max line width
    #[argh(option)]
    max_width: Option<u16>,
    /// max fields in a chain
    #[argh(option)]
    max_chain_fields: Option<u8>,
    /// max calls in a chain
    #[argh(option)]
    max_chain_calls: Option<u8>,
    /// max operators in a chain
    #[argh(option)]
    max_chain_operators: Option<u8>,
    /// max total chain length
    #[argh(option)]
    max_chain_total: Option<u8>,
    /// max significant digits in floating point numbers
    #[argh(option)]
    max_sig_digits: Option<u8>,
}

/// The formatting flags shared by `decompile` and `format`.
///
/// argh 0.1 does not provide `#[argh(flatten)]`, so the flags are declared on
/// each subcommand; this type gathers them so `FormatSettings` handling (and the
/// dotfile fallback for `format`) is shared.
#[derive(Debug, Default)]
struct FormatArgs {
    indent: Option<u16>,
    max_width: Option<u16>,
    max_chain_fields: Option<u8>,
    max_chain_calls: Option<u8>,
    max_chain_operators: Option<u8>,
    max_chain_total: Option<u8>,
    max_sig_digits: Option<u8>,
}

impl FormatArgs {
    /// Applies every provided option to `settings`, leaving the rest unchanged.
    fn apply_to(&self, settings: &mut FormatSettings) {
        if let Some(indent) = self.indent {
            settings.indent = indent;
        }
        if let Some(max_width) = self.max_width {
            settings.max_width = max_width;
        }
        if let Some(max_chain_calls) = self.max_chain_calls {
            settings.max_chain_calls = max_chain_calls;
        }
        if let Some(max_chain_fields) = self.max_chain_fields {
            settings.max_chain_fields = max_chain_fields;
        }
        if let Some(max_chain_operators) = self.max_chain_operators {
            settings.max_chain_operators = max_chain_operators;
        }
        if let Some(max_chain_total) = self.max_chain_total {
            settings.max_chain_total = max_chain_total;
        }
        if let Some(max_sig_digits) = self.max_sig_digits {
            settings.trunc_sig_digits = Some(max_sig_digits);
        }
    }

    /// Fills unset options from a dotfile, preferring explicitly provided ones.
    fn or_dotfile(self, config: &FormatConfig) -> Self {
        Self {
            indent: self.indent.or(config.indent),
            max_width: self.max_width.or(config.max_width),
            max_chain_fields: self.max_chain_fields.or(config.max_chain_fields),
            max_chain_calls: self.max_chain_calls.or(config.max_chain_calls),
            max_chain_operators: self.max_chain_operators.or(config.max_chain_operators),
            max_chain_total: self.max_chain_total.or(config.max_chain_total),
            max_sig_digits: self.max_sig_digits,
        }
    }
}

impl From<&DecompileOpts> for FormatArgs {
    fn from(opts: &DecompileOpts) -> Self {
        Self {
            indent: opts.indent,
            max_width: opts.max_width,
            max_chain_fields: opts.max_chain_fields,
            max_chain_calls: opts.max_chain_calls,
            max_chain_operators: opts.max_chain_operators,
            max_chain_total: opts.max_chain_total,
            max_sig_digits: opts.max_sig_digits,
        }
    }
}

impl From<&FormatOpts> for FormatArgs {
    fn from(opts: &FormatOpts) -> Self {
        Self {
            indent: opts.indent,
            max_width: opts.max_width,
            max_chain_fields: opts.max_chain_fields,
            max_chain_calls: opts.max_chain_calls,
            max_chain_operators: opts.max_chain_operators,
            max_chain_total: opts.max_chain_total,
            max_sig_digits: opts.max_sig_digits,
        }
    }
}

/// Declares every `-W/--warn-on` pass from one list, deriving the enum, the
/// pass lookup, and parsing/name reporting together.
macro_rules! warn_on_passes {
    ($($variant:ident => $name:literal => $pass:path),* $(,)?) => {
        #[derive(Debug, Clone, Copy, PartialEq, Eq)]
        enum WarnOn {
            $($variant),*
        }

        impl WarnOn {
            pub fn to_pass(self) -> &'static dyn pass::DiagnosticPass {
                match self {
                    $(Self::$variant => &$pass),*
                }
            }
        }

        /// Accepted `-W/--warn-on` names, in display order.
        const WARN_ON_NAMES: &[&str] = &[$($name),*];

        impl FromStr for WarnOn {
            type Err = String;

            fn from_str(s: &str) -> Result<Self, Self::Err> {
                match s {
                    $($name => Ok(Self::$variant),)*
                    _ => Err(format!(
                        "unknown warning {s:?}; accepted values for -W/--warn-on: {}",
                        WARN_ON_NAMES.join(", ")
                    )),
                }
            }
        }
    };
}

warn_on_passes! {
    UnusedLocals => "unused_locals" => pass::UnusedLocals,
    UnreachableCode => "unreachable_code" => pass::UnreachableCode,
    ConstantCondition => "constant_condition" => pass::ConstantCondition,
    DuplicateSwitchCase => "duplicate_switch_case" => pass::DuplicateSwitchCase,
    EmptyBranch => "empty_branch" => pass::EmptyBranch,
    NoOpStatement => "no_op_statement" => pass::NoOpStatement,
    DeadStore => "dead_store" => pass::DeadStore,
    MissingReturn => "missing_return" => pass::MissingReturn,
    NonExhaustiveEnumSwitch => "non_exhaustive_switch" => pass::NonExhaustiveEnumSwitch,
    UnforwardedWrapMethod => "unforwarded_wrap_method" => pass::UnforwardedWrapMethod,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum WarnOnLevel {
    Pedantic,
    Warning,
}

impl From<WarnOnLevel> for DiagnosticLevel {
    fn from(level: WarnOnLevel) -> Self {
        match level {
            WarnOnLevel::Pedantic => DiagnosticLevel::Pedantic,
            WarnOnLevel::Warning => DiagnosticLevel::Warning,
        }
    }
}

impl FromStr for WarnOnLevel {
    type Err = String;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        match s {
            "pedantic" => Ok(Self::Pedantic),
            "warning" => Ok(Self::Warning),
            _ => Err(format!(
                "unknown warning level {s:?}; accepted values for -L/--warn-level: pedantic, warning (default: warning)"
            )),
        }
    }
}

fn main() -> anyhow::Result<ExitCode> {
    let colors = fern::colors::ColoredLevelConfig::default();
    fern::Dispatch::new()
        .format(move |out, message, record| {
            if record.target() == "redscript::diagnostic" {
                out.finish(format_args!("{message}"));
            } else {
                let level = colors.color(record.level());
                out.finish(format_args!("[{level}] {message}"));
            }
        })
        .chain(std::io::stderr())
        .apply()?;

    let args: Args = argh::from_env();

    match args.command {
        Command::Decompile(opts) => decompile(opts),
        Command::Compile(opts) => compile(opts),
        Command::Lint(opts) => lint(opts),
        Command::Format(opts) => format(opts),
        Command::TranspileRedmod(opts) => redmod::transpile(opts),
    }
}

fn fatal_diagnostic_level(runtime_compatible: bool) -> DiagnosticLevel {
    if runtime_compatible {
        DiagnosticLevel::Error
    } else {
        DiagnosticLevel::ErrorAllowedAtRuntime
    }
}

/// Sources, memory-mapped baseline bundle and interner shared by `compile` and
/// `lint`, together with the compilation they feed.
struct CompilationInputs {
    bundle: PathBuf,
    sources: SourceMap,
    map: Map,
    interner: TypeInterner,
}

impl CompilationInputs {
    fn load(src: &[PathBuf], bundle: &Path) -> anyhow::Result<Self> {
        let sources = load_sources(src)?;
        let (map, _file) = Map::with_options()
            .open(bundle)
            .with_context(|| format!("failed to read baseline bundle {}", bundle.display()))?;
        Ok(Self {
            bundle: bundle.to_path_buf(),
            sources,
            map,
            interner: TypeInterner::default(),
        })
    }

    /// Builds the compilation, reporting failures as `failed to {action}`.
    fn compile<'a>(
        &'a self,
        warn_on: &[WarnOn],
        runtime_compatible: bool,
        action: &str,
    ) -> anyhow::Result<Compilation<'a>> {
        let passes = warn_on
            .iter()
            .copied()
            .map(WarnOn::to_pass)
            .collect::<Vec<_>>();

        Compilation::builder()
            .bundle(&self.map)
            .sources(&self.sources)
            .type_interner(&self.interner)
            .diagnostics(&passes)
            .fatal_diagnostic_level(fatal_diagnostic_level(runtime_compatible))
            .analyze()
            .with_context(|| {
                format!(
                    "failed to {action} with baseline bundle {}",
                    self.bundle.display()
                )
            })
    }
}

fn compile(opts: CompileOpts) -> anyhow::Result<ExitCode> {
    let inputs = CompilationInputs::load(&opts.src, &opts.bundle)?;

    match inputs
        .compile(&opts.warn_on, opts.runtime_compatible, "compile")?
        .flush(&opts.output)
    {
        Ok((_, diagnostics)) => {
            diagnostics.dump(&inputs.sources, DiagnosticLevel::from(opts.warn_level))?;
            log::info!("Compilation successful");
            Ok(ExitCode::SUCCESS)
        }
        Err(FlushError::FatalErrors(diagnostics, _)) => {
            diagnostics.dump(&inputs.sources, DiagnosticLevel::from(opts.warn_level))?;
            log::info!("Compilation failed");
            Ok(ExitCode::FAILURE)
        }
        Err(FlushError::Write(err)) => Err(anyhow::Error::new(err).context(format!(
            "failed to write output bundle {}",
            opts.output.display()
        ))),
        Err(err) => anyhow::bail!("{err}"),
    }
}

fn lint(opts: LintOpts) -> anyhow::Result<ExitCode> {
    let inputs = CompilationInputs::load(&opts.src, &opts.bundle)?;
    let comp = inputs.compile(&opts.warn_on, opts.runtime_compatible, "lint")?;

    comp.diagnostics()
        .dump(&inputs.sources, DiagnosticLevel::from(opts.warn_level))?;

    if comp.has_fatal_errors() {
        log::info!("Compilation failed");
        Ok(ExitCode::FAILURE)
    } else {
        log::info!("Compilation successful");
        Ok(ExitCode::SUCCESS)
    }
}

fn decompile(opts: DecompileOpts) -> anyhow::Result<ExitCode> {
    let mut settings = FormatSettings::default();
    FormatArgs::from(&opts).apply_to(&mut settings);

    let prefix_map = HashMap::default();
    let ctx = FormatCtx::new(&settings, &prefix_map);

    let (map, _f) = Map::with_options()
        .open(&opts.bundle)
        .with_context(|| format!("failed to read input bundle {}", opts.bundle.display()))?;
    let bundle = ScriptBundle::from_bytes(&map)
        .with_context(|| format!("failed to decode input bundle {}", opts.bundle.display()))?;

    let mut output = BufWriter::new(File::create(&opts.output).with_context(|| {
        format!(
            "failed to create decompiled output {}",
            opts.output.display()
        )
    })?);
    let settings = Settings::default();
    let settings = if opts.verbose {
        settings.verbose()
    } else {
        settings
    };
    for item in decompile_all(&bundle, &settings) {
        writeln!(output, "{}", item?.as_fmt(ctx)).with_context(|| {
            format!(
                "failed to write decompiled output {}",
                opts.output.display()
            )
        })?;
    }
    output.flush().with_context(|| {
        format!(
            "failed to write decompiled output {}",
            opts.output.display()
        )
    })?;

    Ok(ExitCode::SUCCESS)
}

fn format(opts: FormatOpts) -> anyhow::Result<ExitCode> {
    anyhow::ensure!(
        !(opts.check && opts.save),
        "--check and --save cannot be used together"
    );
    let dotfile_dir = if opts.src.is_file() {
        opts.src
            .parent()
            .filter(|parent| !parent.as_os_str().is_empty())
            .unwrap_or(Path::new("."))
    } else {
        opts.src.as_path()
    };
    let dotfile = Dotfile::load_or_default(dotfile_dir).with_context(|| {
        format!(
            "failed to load source configuration for {}",
            opts.src.display()
        )
    })?;

    let mut settings = FormatSettings::default();
    FormatArgs::from(&opts)
        .or_dotfile(&dotfile.format)
        .apply_to(&mut settings);

    let mut errors = vec![];
    let mut failed = false;

    let map = SourceMap::from_paths_recursively([opts.src])?;
    for (id, file) in map.files() {
        let (module, e) = format_document(file.source(), id, &settings);
        if !e.is_empty() {
            errors.extend(e);
            failed = true;
            continue;
        }
        let Some(module) = module else {
            continue;
        };

        let formatted = module.to_string();

        if opts.check {
            if formatted.trim() != file.source().trim() {
                failed = true;
                eprintln!("[ERROR] At {}", file.path().display());
                eprintln!(
                    "file is not formatted correctly; run `format --save -s \"{}\"` to fix it",
                    file.path().display()
                );
            }
            continue;
        }

        if opts.save {
            fs::write(file.path(), formatted).with_context(|| {
                format!("failed to save formatted source {}", file.path().display())
            })?;
        } else {
            println!("{module}");
        }
    }

    for err in &errors {
        eprintln!("{}", err.display(&map).context("unknown source")?);
    }

    if failed {
        Ok(ExitCode::FAILURE)
    } else {
        Ok(ExitCode::SUCCESS)
    }
}

fn load_sources(src: &[PathBuf]) -> anyhow::Result<SourceMap> {
    anyhow::ensure!(
        !src.is_empty(),
        "no source paths provided; use -s/--src <file-or-directory> (repeatable)"
    );
    let mut roots = vec![];
    for src in src {
        let metadata = fs::metadata(src)
            .with_context(|| format!("failed to access source root {}", src.display()))?;
        if metadata.is_file() {
            roots.push(src.clone());
            continue;
        }
        let dotfile = Dotfile::load_or_default(src).with_context(|| {
            format!("failed to load source configuration for {}", src.display())
        })?;
        roots.extend(
            dotfile
                .expanded_source_roots()
                .into_iter()
                .map(|p| src.join(p)),
        );
    }
    let sources = SourceMap::from_paths_recursively(&roots)?;
    sources.populate_boot_lib();
    Ok(sources)
}
