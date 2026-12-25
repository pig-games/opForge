// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Command-line interface parsing and argument validation.

#[cfg(test)]
use std::cell::Cell;
use std::env;
use std::fs;
use std::path::{Path, PathBuf};
#[cfg(test)]
use std::sync::{Mutex, OnceLock};

use api::diagnostics::{AsmError, AsmErrorKind, AsmRunError};
use clap::{ArgAction, Parser, ValueEnum};

#[cfg(test)]
fn env_lock() -> &'static Mutex<()> {
    static ENV_LOCK: OnceLock<Mutex<()>> = OnceLock::new();
    ENV_LOCK.get_or_init(|| Mutex::new(()))
}

#[cfg(test)]
thread_local! {
    static ENV_LOCK_HELD: Cell<bool> = const { Cell::new(false) };
}

#[cfg(test)]
struct EnvLockReset;

#[cfg(test)]
impl Drop for EnvLockReset {
    fn drop(&mut self) {
        ENV_LOCK_HELD.with(|held| held.set(false));
    }
}

#[cfg(test)]
fn with_env_lock<T>(action: impl FnOnce() -> T) -> T {
    let already_held = ENV_LOCK_HELD.with(|held| {
        if held.get() {
            true
        } else {
            held.set(true);
            false
        }
    });

    if already_held {
        return action();
    }

    let _guard = env_lock().lock().expect("lock env mutex");
    let _reset = EnvLockReset;
    action()
}

pub const VERSION: &str = env!("CARGO_PKG_VERSION");

macro_rules! define_build_profile_strings {
    ($summary:literal) => {
        pub const BUILD_PROFILE_SUMMARY: &str = $summary;
        const LONG_VERSION: &str = concat!(env!("CARGO_PKG_VERSION"), " | ", $summary);
        const HELP_BUILD_PROFILE: &str = concat!(
            "Build profile: v",
            env!("CARGO_PKG_VERSION"),
            " | ",
            $summary
        );
    };
}

#[cfg(all(
    feature = "vm-runtime-only",
    feature = "vm-runtime-opasm-unbundled",
    feature = "vm-runtime-opasm-artifact"
))]
define_build_profile_strings!("vm-only | unbundled (artifact default)");
#[cfg(all(
    feature = "vm-runtime-only",
    feature = "vm-runtime-opasm-unbundled",
    not(feature = "vm-runtime-opasm-artifact")
))]
define_build_profile_strings!("vm-only | unbundled (external package required)");
#[cfg(all(
    feature = "vm-runtime-only",
    not(feature = "vm-runtime-opasm-unbundled")
))]
define_build_profile_strings!("vm-only | bundled");
#[cfg(not(feature = "vm-runtime-only"))]
define_build_profile_strings!("full-runtime | bundled");

const LONG_ABOUT: &str =
    "Multi-CPU assembler supporting Intel 8080/8085, Zilog Z80, Motorola 6809/Hitachi 6309, MOS 6502, WDC 65C02, WDC 65816, and CSG 45GS02.

CLI outputs are opt-in: use -l/--list, -x/--hex, -s/--srec, --hunk, or -b/--bin.
Output files are emitted only when requested by CLI flags or source directives.
With no output requests, assembly validates the inputs without emitting files.
Use -o/--outfile to set the output base name when filenames are omitted.
For -b, ranges are optional: ssss:eeee (4-8 hex digits each).
If a range is omitted, the binary spans the emitted output.
With multiple -b ranges and no filenames, outputs are named <base>-ssss.bin.
With multiple inputs, -o must be a directory and explicit output filenames are not allowed.
Use opforge link --help for Amiga Hunk object and static library linking.";

const DEFAULT_MAX_LOOP_ITERATIONS: u32 = 65_536;

#[derive(Parser, Debug)]
#[command(
    name = "opForge",
    version = LONG_VERSION,
    about = "Multi-CPU assembler (8080/8085/Z80/6809/6309/6502/65C02/65816/45GS02) with expressions, directives and macro support",
    long_about = LONG_ABOUT,
    after_help = HELP_BUILD_PROFILE
)]
pub struct Cli {
    #[arg(
        long = "format",
        value_enum,
        default_value_t = OutputFormat::Text,
        long_help = "Select global CLI output format. text is default; json enables machine-readable output where supported."
    )]
    pub format: OutputFormat,
    #[arg(
        long = "diagnostics-style",
        value_enum,
        default_value_t = DiagnosticsStyle::Rustc,
        long_help = "Select text diagnostics rendering style. rustc enables multi-span note/help/suggestion layout (default); classic preserves the legacy V1 layout."
    )]
    pub diagnostics_style: DiagnosticsStyle,
    #[arg(
        long = "fixits-dry-run",
        action = ArgAction::SetTrue,
        conflicts_with = "apply_fixits",
        long_help = "Plan machine-applicable fixits without writing files."
    )]
    pub fixits_dry_run: bool,
    #[arg(
        long = "apply-fixits",
        action = ArgAction::SetTrue,
        conflicts_with = "fixits_dry_run",
        long_help = "Apply machine-applicable fixits after diagnostics are produced."
    )]
    pub apply_fixits: bool,
    #[arg(
        long = "fixits-output",
        value_name = "FILE",
        long_help = "Write structured fixit plan JSON to FILE."
    )]
    pub fixits_output: Option<PathBuf>,
    #[arg(
        short = 'q',
        long = "quiet",
        action = ArgAction::SetTrue,
        long_help = "Suppress diagnostic output for successful assembly runs. Errors are still reported unless --no-error is set."
    )]
    pub quiet: bool,
    #[arg(
        short = 'E',
        long = "error",
        value_name = "FILE",
        long_help = "Write diagnostics to FILE instead of stderr."
    )]
    pub error_file: Option<PathBuf>,
    #[arg(
        long = "error-append",
        action = ArgAction::SetTrue,
        requires = "error_file",
        long_help = "Append diagnostics to --error FILE instead of truncating it."
    )]
    pub error_append: bool,
    #[arg(
        long = "no-error",
        action = ArgAction::SetTrue,
        conflicts_with_all = ["error_file", "error_append"],
        long_help = "Disable all diagnostic output routing."
    )]
    pub no_error: bool,
    #[arg(
        short = 'w',
        long = "no-warn",
        action = ArgAction::SetTrue,
        conflicts_with_all = ["warn_all", "warn_error"],
        long_help = "Suppress warning diagnostics."
    )]
    pub no_warn: bool,
    #[arg(
        long = "Wall",
        action = ArgAction::SetTrue,
        conflicts_with = "no_warn",
        long_help = "Enable all warning classes (reserved for future warning groups)."
    )]
    pub warn_all: bool,
    #[arg(
        long = "Werror",
        action = ArgAction::SetTrue,
        conflicts_with = "no_warn",
        long_help = "Treat warnings as errors (non-zero exit status)."
    )]
    pub warn_error: bool,
    #[arg(
        long = "print-capabilities",
        action = ArgAction::SetTrue,
        long_help = "Print deterministic capability metadata and exit."
    )]
    pub print_capabilities: bool,
    #[arg(
        long = "print-cpusupport",
        action = ArgAction::SetTrue,
        long_help = "Print deterministic CPU support metadata and exit."
    )]
    pub print_cpusupport: bool,
    #[arg(
        long = "fmt",
        action = ArgAction::SetTrue,
        conflicts_with_all = ["fmt_check", "fmt_write", "fmt_stdout"],
        long_help = "Format input files in place. For folder inputs and root source-file inputs, opForge resolves the root module and formats linked module files as well. This is shorthand for --fmt-write."
    )]
    pub fmt: bool,
    #[arg(
        long = "fmt-check",
        action = ArgAction::SetTrue,
        conflicts_with_all = ["fmt", "fmt_write", "fmt_stdout"],
        long_help = "Check formatting for input files without writing changes. For folder inputs and root source-file inputs, linked module files are included."
    )]
    pub fmt_check: bool,
    #[arg(
        long = "fmt-write",
        action = ArgAction::SetTrue,
        conflicts_with_all = ["fmt", "fmt_check", "fmt_stdout"],
        long_help = "Apply formatter changes in place for input files. For folder inputs and root source-file inputs, linked module files are included."
    )]
    pub fmt_write: bool,
    #[arg(
        long = "fmt-stdout",
        action = ArgAction::SetTrue,
        conflicts_with_all = ["fmt", "fmt_check", "fmt_write"],
        long_help = "Format a single input file and write result to stdout."
    )]
    pub fmt_stdout: bool,
    #[arg(
        long = "fmt-config",
        value_name = "FILE",
        long_help = "Formatter config file path (used with formatter mode flags)."
    )]
    pub fmt_config: Option<PathBuf>,
    #[arg(
        long = "cpu",
        value_name = "ID",
        long_help = "Select initial CPU profile before parsing source directives. In-source .cpu directives can still override later."
    )]
    pub cpu: Option<String>,
    /// Default physical source syntax. A file header can override it.
    #[arg(long, value_name = "mot|opforge")]
    pub syntax: Option<api::SourceSyntax>,
    /// Select a family-approved statement alias in matching source files. Repeatable.
    #[arg(long = "syntax-alias", value_name = "STATEMENT=KEYWORD")]
    pub syntax_aliases: Vec<String>,
    /// Select a family-defined group of size-changing aliases instead of --syntax-alias.
    #[arg(long, value_name = "NAME", conflicts_with = "syntax_aliases")]
    pub syntax_optimizations: Option<String>,
    /// Ignore opForge configuration environment variables.
    #[arg(long)]
    pub no_env: bool,
    #[arg(
        long = "opasm-package",
        value_name = "FILE",
        long_help = "Load VM runtime package (.opasm) from FILE and prefer it over bundled/artifact package sources."
    )]
    pub opasm_package: Option<PathBuf>,
    #[arg(
        short = 'P',
        long = "package-path",
        value_name = "DIR",
        conflicts_with = "opasm_package",
        long_help = "Load external VM runtime packages by CPU family from DIR."
    )]
    pub package_path: Option<PathBuf>,
    #[arg(
        short = 'l',
        long = "list",
        value_name = "FILE",
        num_args = 0..=1,
        default_missing_value = "",
        long_help = "Emit a listing file. FILE is optional; when omitted, the output base is used and a .lst extension is added."
    )]
    pub list_name: Option<String>,
    #[arg(
        short = 'x',
        long = "hex",
        value_name = "FILE",
        num_args = 0..=1,
        default_missing_value = "",
        long_help = "Emit an Intel Hex file. FILE is optional; when omitted, the output base is used and a .hex extension is added."
    )]
    pub hex_name: Option<String>,
    #[arg(
        short = 's',
        long = "srec",
        value_name = "FILE",
        num_args = 0..=1,
        default_missing_value = "",
        long_help = "Emit a Motorola S-record file. FILE is optional; when omitted, the output base is used and a .srec extension is added."
    )]
    pub srec_name: Option<String>,
    #[arg(
        long = "hunk",
        value_name = "FILE",
        num_args = 0..=1,
        default_missing_value = "",
        long_help = "Emit an AmigaOS Hunk executable file. FILE is optional; when omitted, the output base is used and a .hunk extension is added."
    )]
    pub hunk_name: Option<String>,
    #[arg(
        long = "hunk-object",
        value_name = "FILE",
        num_args = 0..=1,
        value_parser = clap::builder::NonEmptyStringValueParser::new(),
        conflicts_with = "hunk_name",
        long_help = "Emit a linkable AmigaOS Hunk object. FILE is optional; when omitted, the output base is used with a .o extension. Put the input first: opforge main.s --hunk-object. Explicit filenames keep their extension."
    )]
    pub hunk_object_name: Option<Option<String>>,
    #[arg(
        short = 'o',
        long = "outfile",
        value_name = "BASE",
        long_help = "Output filename base when -l/-x/-s/--hunk/--hunk-object omit filenames, and for -b when a filename is omitted. Defaults to the input base. With multiple inputs, BASE must be a directory."
    )]
    pub outfile: Option<String>,
    #[arg(
        long = "dependencies",
        value_name = "FILE",
        long_help = "Write Makefile-compatible dependency rules to FILE."
    )]
    pub dependencies_file: Option<PathBuf>,
    #[arg(
        long = "labels",
        value_name = "FILE",
        long_help = "Write assembled symbol labels to FILE."
    )]
    pub labels_file: Option<PathBuf>,
    #[arg(
        long = "vice-labels",
        action = ArgAction::SetTrue,
        requires = "labels_file",
        conflicts_with = "ctags_labels",
        long_help = "Write --labels output in VICE-compatible format."
    )]
    pub vice_labels: bool,
    #[arg(
        long = "ctags-labels",
        action = ArgAction::SetTrue,
        requires = "labels_file",
        conflicts_with = "vice_labels",
        long_help = "Write --labels output in ctags-compatible format."
    )]
    pub ctags_labels: bool,
    #[arg(
        long = "dependencies-append",
        action = ArgAction::SetTrue,
        requires = "dependencies_file",
        long_help = "Append dependency rules to --dependencies FILE instead of truncating it."
    )]
    pub dependencies_append: bool,
    #[arg(
        long = "make-phony",
        action = ArgAction::SetTrue,
        requires = "dependencies_file",
        long_help = "Emit phony targets for each dependency path in the generated dependency file."
    )]
    pub make_phony: bool,
    #[arg(
        short = 'b',
        long = "bin",
        value_name = "[FILE:]ssss:eeee|FILE",
        num_args = 0..=1,
        default_missing_value = "",
        action = ArgAction::Append,
        long_help = "Emit a binary image file (repeatable). Ranges are optional: ssss:eeee (4-8 hex digits each). Use ssss:eeee to use the output base, or FILE:ssss:eeee to override the filename. If FILE has no extension, .bin is added. If no range is supplied, the binary spans the emitted output. If multiple -b ranges are provided without filenames, outputs are named <base>-ssss.bin."
    )]
    pub bin_outputs: Vec<String>,
    #[arg(
        short = 'f',
        long = "fill",
        value_name = "hh",
        long_help = "Fill byte for binary output (2 hex digits). Defaults to FF."
    )]
    pub fill_byte: Option<String>,
    #[arg(
        short = 'g',
        long = "go",
        value_name = "aaaa",
        long_help = "Set execution start address (4-8 hex digits). Adds a Start Address record to hex output or sets the S-record termination address. Requires hex or S-record output."
    )]
    pub go_addr: Option<String>,
    #[arg(
        short = 'c',
        long = "cond-debug",
        action = ArgAction::SetTrue,
        long_help = "Append conditional assembly state to listing lines."
    )]
    pub debug_conditionals: bool,
    #[arg(
        long = "line-numbers",
        action = ArgAction::SetTrue,
        long_help = "Compatibility flag for listing output line-number column (enabled by default)."
    )]
    pub line_numbers: bool,
    #[arg(
        long = "tab-size",
        value_name = "N",
        long_help = "Expand tab characters in listing source text using N spaces."
    )]
    pub tab_size: Option<usize>,
    #[arg(
        long = "verbose-list",
        action = ArgAction::SetTrue,
        long_help = "Enable verbose listing mode (compatibility flag; reserved for expanded listing sections)."
    )]
    pub verbose_list: bool,
    #[arg(
        short = 'D',
        long = "define",
        value_name = "NAME[=VAL]",
        action = ArgAction::Append,
        long_help = "Predefine a macro (repeatable). If VAL is omitted, defaults to 1."
    )]
    pub defines: Vec<String>,
    #[arg(
        short = 'i',
        long = "infile",
        value_name = "FILE|FOLDER",
        action = ArgAction::Append,
        long_help = "Input assembly file or folder (repeatable). By default, files end in .s or .asm and folders contain exactly one main.s, main.asm, main.i or main.inc. Omitted input selects the current folder."
    )]
    pub infiles: Vec<PathBuf>,
    #[arg(
        value_name = "INPUT",
        action = ArgAction::Append,
        long_help = "Optional migration-friendly positional input. Exactly one positional INPUT is accepted and treated like -i INPUT. Multiple positional inputs require explicit -i/--infile. Omitted input defaults to . (the current folder)."
    )]
    pub positional_inputs: Vec<PathBuf>,
    #[arg(
        short = 'I',
        long = "include-path",
        value_name = "DIR",
        action = ArgAction::Append,
        long_help = "Additional include search root (repeatable). Include resolution order is: including file directory, then include roots in command-line order."
    )]
    pub include_paths: Vec<PathBuf>,
    #[arg(
        short = 'M',
        long = "module-path",
        value_name = "DIR",
        action = ArgAction::Append,
        long_help = "Additional module search root (repeatable). Module roots are searched in this order: input root directory, then module roots in command-line order."
    )]
    pub module_paths: Vec<PathBuf>,
    #[arg(
        long = "pp-macro-depth",
        value_name = "N",
        default_value_t = 64,
        long_help = "Maximum preprocessor macro expansion depth. Defaults to 64."
    )]
    pub pp_macro_depth: usize,
    #[arg(
        long = "max-loop-iterations",
        value_name = "N",
        default_value_t = DEFAULT_MAX_LOOP_ITERATIONS,
        long_help = "Maximum compile-time loop iterations for .for/.while variants. Defaults to 65536."
    )]
    pub max_loop_iterations: u32,
    #[arg(
        long = "input-asm-ext",
        value_name = "EXT",
        action = ArgAction::Append,
        long_help = "Set accepted assembly extensions (repeatable). Replaces the defaults asm and s."
    )]
    pub input_asm_exts: Vec<String>,
    #[arg(
        long = "input-inc-ext",
        value_name = "EXT",
        action = ArgAction::Append,
        long_help = "Set accepted include extensions for folder inputs (repeatable). Replaces the defaults inc and i."
    )]
    pub input_inc_exts: Vec<String>,
}

#[derive(Debug, Clone)]
pub enum DiagnosticsSinkConfig {
    Stderr,
    File { path: PathBuf, append: bool },
    Disabled,
}

#[derive(Debug, Clone, Copy, Default)]
pub struct WarningPolicy {
    pub emit_warnings: bool,
    pub enable_all_warnings: bool,
    pub treat_warnings_as_errors: bool,
}

#[derive(Debug, Clone, Default)]
pub struct InputExtensionPolicy {
    pub asm_exts: Vec<String>,
    pub inc_exts: Vec<String>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, ValueEnum)]
pub enum OutputFormat {
    #[default]
    Text,
    Json,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, ValueEnum)]
pub enum DiagnosticsStyle {
    #[default]
    Classic,
    Rustc,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FormatterMode {
    Check,
    Write,
    Stdout,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FormatterOptions {
    pub mode: FormatterMode,
    pub config_path: Option<PathBuf>,
}

pub fn is_valid_hex_4(s: &str) -> bool {
    s.len() == 4 && s.chars().all(|c| c.is_ascii_hexdigit())
}

fn is_valid_hex_4_to_8(s: &str) -> bool {
    (4..=8).contains(&s.len()) && s.chars().all(|c| c.is_ascii_hexdigit())
}

pub fn is_valid_hex_2(s: &str) -> bool {
    s.len() == 2 && s.chars().all(|c| c.is_ascii_hexdigit())
}

pub use api::asm::{
    parse_bin_output_arg, parse_bin_range_str, resolve_bin_path, resolve_output_path,
    BinOutputSpec, BinRange, DependencyOutputPolicy, LabelOutputFormat,
};

pub fn input_base_from_path(
    path: &Path,
    ext_policy: &InputExtensionPolicy,
) -> Result<(String, String), AsmRunError> {
    // Dot and parent-directory paths have no file name. Resolve them before
    // applying the same extension and root-module rules as named folders.
    let resolved_path;
    let path = if path.is_dir() && path.file_name().is_none() {
        resolved_path = fs::canonicalize(path).map_err(|err| {
            AsmRunError::new(
                AsmError::new(AsmErrorKind::Io, "Error resolving input folder", None),
                Vec::new(),
                vec![err.to_string()],
            )
        })?;
        resolved_path.as_path()
    } else {
        path
    };
    let file_name = match path.file_name().and_then(|s| s.to_str()) {
        Some(name) => name,
        None => {
            return Err(AsmRunError::new(
                AsmError::new(AsmErrorKind::Cli, "Invalid input file name", None),
                Vec::new(),
                Vec::new(),
            ))
        }
    };

    let ext = path.extension().and_then(|s| s.to_str()).unwrap_or("");
    if ext_policy
        .asm_exts
        .iter()
        .any(|allowed| allowed.eq_ignore_ascii_case(ext))
    {
        if path.is_dir() {
            return Err(AsmRunError::new(
                AsmError::new(
                    AsmErrorKind::Cli,
                    "Input path has an accepted source extension but is a folder",
                    None,
                ),
                Vec::new(),
                Vec::new(),
            ));
        }
        if !path.is_file() {
            return Err(AsmRunError::new(
                AsmError::new(AsmErrorKind::Cli, "Input source file not found", None),
                Vec::new(),
                Vec::new(),
            ));
        }
        let asm_name = path.to_string_lossy().to_string();
        let base = path
            .file_stem()
            .and_then(|s| s.to_str())
            .unwrap_or(file_name);
        return Ok((asm_name, base.to_string()));
    }

    if path.is_dir() {
        return resolve_root_module_from_dir(path, ext_policy);
    }

    if path.is_file() || !path.exists() {
        let accepted = ext_policy
            .asm_exts
            .iter()
            .map(|ext| format!(".{ext}"))
            .collect::<Vec<_>>()
            .join(", ");
        return Err(AsmRunError::new(
            AsmError::new(
                AsmErrorKind::Cli,
                &format!("Input file must use one of these source extensions: {accepted}"),
                None,
            ),
            Vec::new(),
            Vec::new(),
        ));
    }

    Err(AsmRunError::new(
        AsmError::new(AsmErrorKind::Cli, "Invalid input path", None),
        Vec::new(),
        Vec::new(),
    ))
}

/// Resolve source files targeted by formatter mode.
///
/// File inputs map to their resolved root source file.
/// Directory inputs expand to the root module plus all linked module/include
/// source files discovered through the module graph loader.
pub fn resolve_formatter_input_paths(config: &CliConfig) -> Result<Vec<PathBuf>, AsmRunError> {
    resolve_formatter_input_paths_with_mode(config, false)
}

/// Resolve source files for formatter project modes.
///
/// Both root source files and directory inputs expand to the full linked
/// module/include file set discovered through the module graph loader.
pub fn resolve_formatter_project_paths(config: &CliConfig) -> Result<Vec<PathBuf>, AsmRunError> {
    resolve_formatter_input_paths_with_mode(config, true)
}

fn resolve_formatter_input_paths_with_mode(
    config: &CliConfig,
    expand_file_roots: bool,
) -> Result<Vec<PathBuf>, AsmRunError> {
    let mut resolved = Vec::new();
    for input_path in &config.input_paths {
        if input_path.is_dir() || expand_file_roots {
            resolved.extend(resolve_formatter_module_paths(input_path, config)?);
            continue;
        }
        let (asm_name, _) = input_base_from_path(input_path, &config.input_extensions)?;
        resolved.push(PathBuf::from(asm_name));
    }
    Ok(resolved)
}

fn resolve_formatter_module_paths(
    input_path: &Path,
    config: &CliConfig,
) -> Result<Vec<PathBuf>, AsmRunError> {
    let (asm_name, _) = input_base_from_path(input_path, &config.input_extensions)?;
    let root_path = PathBuf::from(asm_name);
    engine::resolve_formatter_module_paths(engine::FormatterPathResolutionRequest {
        root_path: &root_path,
        asm_exts: &config.input_extensions.asm_exts,
        inc_exts: &config.input_extensions.inc_exts,
        defines: &config.defines,
        include_paths: &config.include_paths,
        module_paths: &config.module_paths,
        pp_macro_depth: config.pp_macro_depth,
    })
}

fn resolve_root_module_from_dir(
    path: &Path,
    ext_policy: &InputExtensionPolicy,
) -> Result<(String, String), AsmRunError> {
    let dir_name = path
        .file_name()
        .and_then(|s| s.to_str())
        .ok_or_else(|| {
            AsmRunError::new(
                AsmError::new(AsmErrorKind::Cli, "Invalid input folder name", None),
                Vec::new(),
                Vec::new(),
            )
        })?
        .to_string();

    let mut matches = Vec::new();
    let entries = fs::read_dir(path).map_err(|err| {
        AsmRunError::new(
            AsmError::new(AsmErrorKind::Io, "Error reading input folder", None),
            vec![],
            vec![err.to_string()],
        )
    })?;
    for entry in entries {
        let entry = entry.map_err(|err| {
            AsmRunError::new(
                AsmError::new(AsmErrorKind::Io, "Error reading input folder", None),
                vec![],
                vec![err.to_string()],
            )
        })?;
        let path = entry.path();
        if !path.is_file() {
            continue;
        }
        let stem = path.file_stem().and_then(|s| s.to_str()).unwrap_or("");
        if !stem.eq_ignore_ascii_case("main") {
            continue;
        }
        let ext = path.extension().and_then(|s| s.to_str()).unwrap_or("");
        let is_allowed = ext_policy
            .asm_exts
            .iter()
            .chain(ext_policy.inc_exts.iter())
            .any(|allowed| allowed.eq_ignore_ascii_case(ext));
        if !is_allowed {
            continue;
        }
        matches.push(path);
    }

    if matches.is_empty() {
        return Err(AsmRunError::new(
            AsmError::new(
                AsmErrorKind::Cli,
                "Input folder must contain exactly one main.* root module",
                None,
            ),
            Vec::new(),
            Vec::new(),
        ));
    }
    if matches.len() > 1 {
        return Err(AsmRunError::new(
            AsmError::new(
                AsmErrorKind::Cli,
                "Input folder contains multiple main.* root modules",
                None,
            ),
            Vec::new(),
            Vec::new(),
        ));
    }

    let asm_name = matches[0].to_string_lossy().to_string();
    Ok((asm_name, dir_name))
}

fn normalize_extension_list(
    input: &[String],
    default: &[&str],
    flag_name: &str,
) -> Result<Vec<String>, AsmRunError> {
    let raw_values: Vec<String> = if input.is_empty() {
        default.iter().map(|value| value.to_string()).collect()
    } else {
        input.to_vec()
    };

    let mut normalized = Vec::new();
    for value in raw_values {
        let value = value.trim().trim_start_matches('.').to_ascii_lowercase();
        if value.is_empty() {
            return Err(AsmRunError::new(
                AsmError::new(
                    AsmErrorKind::Cli,
                    &format!("{flag_name} expects a non-empty extension"),
                    None,
                ),
                Vec::new(),
                Vec::new(),
            ));
        }
        if !normalized.iter().any(|ext: &String| ext == &value) {
            normalized.push(value);
        }
    }
    Ok(normalized)
}

fn cli_error(message: impl Into<String>) -> AsmRunError {
    AsmRunError::new(
        AsmError::new(AsmErrorKind::Cli, &message.into(), None),
        Vec::new(),
        Vec::new(),
    )
}

fn parse_env_bool(var_name: &str) -> Result<Option<bool>, AsmRunError> {
    let Some(raw) = env::var_os(var_name) else {
        return Ok(None);
    };
    let value = raw.to_string_lossy().trim().to_ascii_lowercase();
    let parsed = match value.as_str() {
        "1" | "true" | "yes" | "on" => Some(true),
        "0" | "false" | "no" | "off" => Some(false),
        "" => None,
        _ => {
            return Err(cli_error(format!(
                "Invalid boolean value for {var_name}: {value}"
            )))
        }
    };
    Ok(parsed)
}

fn parse_env_path(var_name: &str) -> Result<Option<PathBuf>, AsmRunError> {
    let Some(raw) = env::var_os(var_name) else {
        return Ok(None);
    };
    let value = raw.to_string_lossy().trim().to_string();
    if value.is_empty() {
        return Ok(None);
    }
    Ok(Some(PathBuf::from(value)))
}

fn parse_env_path_list(var_name: &str) -> Result<Vec<PathBuf>, AsmRunError> {
    let Some(raw) = env::var_os(var_name) else {
        return Ok(Vec::new());
    };
    let values: Vec<PathBuf> = env::split_paths(&raw)
        .filter(|path| !path.as_os_str().is_empty())
        .collect();
    Ok(values)
}

fn parse_env_csv_list(var_name: &str) -> Result<Vec<String>, AsmRunError> {
    let Some(raw) = env::var_os(var_name) else {
        return Ok(Vec::new());
    };
    let value = raw.to_string_lossy();
    Ok(value
        .split(',')
        .map(str::trim)
        .filter(|part| !part.is_empty())
        .map(ToString::to_string)
        .collect())
}

fn parse_env_usize(var_name: &str) -> Result<Option<usize>, AsmRunError> {
    let Some(raw) = env::var_os(var_name) else {
        return Ok(None);
    };
    let value = raw.to_string_lossy().trim().to_string();
    if value.is_empty() {
        return Ok(None);
    }
    value
        .parse::<usize>()
        .map(Some)
        .map_err(|_| cli_error(format!("Invalid integer value for {var_name}: {value}")))
}

fn parse_env_u32(var_name: &str) -> Result<Option<u32>, AsmRunError> {
    let Some(raw) = env::var_os(var_name) else {
        return Ok(None);
    };
    let value = raw.to_string_lossy().trim().to_string();
    if value.is_empty() {
        return Ok(None);
    }
    value
        .parse::<u32>()
        .map(Some)
        .map_err(|_| cli_error(format!("Invalid integer value for {var_name}: {value}")))
}

fn parse_env_string(var_name: &str) -> Result<Option<String>, AsmRunError> {
    let Some(raw) = env::var_os(var_name) else {
        return Ok(None);
    };
    let value = raw.to_string_lossy().trim().to_string();
    if value.is_empty() {
        return Ok(None);
    }
    Ok(Some(value))
}

fn validate_package_file(path: &Path) -> Result<(), AsmRunError> {
    if !path.is_file() {
        return Err(cli_error(format!(
            "--opasm-package path does not exist or is not a file: {}",
            path.display()
        )));
    }
    Ok(())
}

impl Cli {
    /// Validate an explicitly selected package file or package directory.
    pub fn validated_explicit_package_path(&self) -> Result<Option<&Path>, AsmRunError> {
        if let Some(path) = self.package_path.as_deref() {
            if !path.is_dir() {
                return Err(cli_error(format!(
                    "--package-path does not exist or is not a directory: {}",
                    path.display()
                )));
            }
            return Ok(Some(path));
        }
        if let Some(path) = self.opasm_package.as_deref() {
            validate_package_file(path)?;
        }
        Ok(self.opasm_package.as_deref())
    }
}

/// Validate CLI arguments and return parsed configuration.
pub fn validate_cli(cli: &Cli) -> Result<CliConfig, AsmRunError> {
    #[cfg(test)]
    {
        with_env_lock(|| validate_cli_inner(cli))
    }

    #[cfg(not(test))]
    {
        validate_cli_inner(cli)
    }
}

/// Configuration access is disabled before reading or validating any value.
struct ConfigEnvironment {
    enabled: bool,
}

impl ConfigEnvironment {
    fn read<T: Default>(
        &self,
        name: &str,
        parse: impl FnOnce(&str) -> Result<T, AsmRunError>,
    ) -> Result<T, AsmRunError> {
        if self.enabled {
            parse(name)
        } else {
            Ok(T::default())
        }
    }
}

fn validate_cli_inner(cli: &Cli) -> Result<CliConfig, AsmRunError> {
    let environment = ConfigEnvironment {
        enabled: !cli.no_env,
    };
    let env_cpu = environment.read("OPFORGE_CPU", parse_env_string)?;
    let env_include_paths = environment.read("OPFORGE_INCLUDE_PATHS", parse_env_path_list)?;
    let env_module_paths = environment.read("OPFORGE_MODULE_PATHS", parse_env_path_list)?;
    let env_input_asm_exts = environment.read("OPFORGE_INPUT_ASM_EXTS", parse_env_csv_list)?;
    let env_input_inc_exts = environment.read("OPFORGE_INPUT_INC_EXTS", parse_env_csv_list)?;
    let env_defines = environment.read("OPFORGE_DEFINES", parse_env_csv_list)?;

    let env_quiet = environment.read("OPFORGE_QUIET", parse_env_bool)?;
    let env_no_warn = environment.read("OPFORGE_NO_WARN", parse_env_bool)?;
    let env_warn_all = environment.read("OPFORGE_WALL", parse_env_bool)?;
    let env_warn_error = environment.read("OPFORGE_WERROR", parse_env_bool)?;

    let env_error_file = environment.read("OPFORGE_ERROR_FILE", parse_env_path)?;
    let env_error_append = environment.read("OPFORGE_ERROR_APPEND", parse_env_bool)?;
    let env_no_error = environment.read("OPFORGE_NO_ERROR", parse_env_bool)?;

    let env_dependencies_file = environment.read("OPFORGE_DEPENDENCIES_FILE", parse_env_path)?;
    let env_dependencies_append =
        environment.read("OPFORGE_DEPENDENCIES_APPEND", parse_env_bool)?;
    let env_make_phony = environment.read("OPFORGE_MAKE_PHONY", parse_env_bool)?;

    let env_labels_file = environment.read("OPFORGE_LABELS_FILE", parse_env_path)?;
    let env_labels_format = environment.read("OPFORGE_LABELS_FORMAT", parse_env_string)?;

    let env_tab_size = environment.read("OPFORGE_TAB_SIZE", parse_env_usize)?;
    let env_line_numbers = environment.read("OPFORGE_LINE_NUMBERS", parse_env_bool)?;
    let env_verbose_list = environment.read("OPFORGE_VERBOSE_LIST", parse_env_bool)?;
    let env_cond_debug = environment.read("OPFORGE_COND_DEBUG", parse_env_bool)?;

    let env_fill_byte = environment.read("OPFORGE_FILL_BYTE", parse_env_string)?;
    let env_pp_macro_depth = environment.read("OPFORGE_PP_MACRO_DEPTH", parse_env_usize)?;
    let env_max_loop_iterations = environment.read("OPFORGE_MAX_LOOP_ITERATIONS", parse_env_u32)?;

    let mut effective_asm_exts = env_input_asm_exts;
    effective_asm_exts.extend(cli.input_asm_exts.clone());
    let mut effective_inc_exts = env_input_inc_exts;
    effective_inc_exts.extend(cli.input_inc_exts.clone());

    let mut effective_include_paths = env_include_paths;
    effective_include_paths.extend(cli.include_paths.clone());
    let mut effective_module_paths = env_module_paths;
    effective_module_paths.extend(cli.module_paths.clone());

    let mut effective_defines: Vec<String> = env_defines
        .into_iter()
        .filter(|definition| {
            let name = definition.split('=').next().unwrap_or(definition);
            !cli.defines.iter().any(|explicit| {
                explicit
                    .split('=')
                    .next()
                    .is_some_and(|explicit_name| explicit_name.eq_ignore_ascii_case(name))
            })
        })
        .collect();
    effective_defines.extend(cli.defines.clone());

    let effective_cpu = cli.cpu.clone().or(env_cpu);
    let effective_syntax = match cli.syntax {
        Some(syntax) => syntax,
        None => match environment.read("OPFORGE_SYNTAX", parse_env_string)? {
            Some(value) => value.parse().map_err(|error| {
                cli_error(format!("Invalid OPFORGE_SYNTAX value: {value}. {error}"))
            })?,
            None => api::SourceSyntax::default(),
        },
    };
    let syntax_aliases = match cli.syntax_optimizations.as_deref() {
        Some(name) => api::registry::default_asm_registry()
            .syntax_preset_choice(name)
            .map_err(cli_error)?,
        None if cli.syntax_aliases.iter().any(|a| a.starts_with('@')) => {
            return Err(cli_error("Expected --syntax-alias STATEMENT=KEYWORD"));
        }
        None => cli.syntax_aliases.clone(),
    };
    let effective_opasm_package = match cli.validated_explicit_package_path()? {
        Some(path) => Some(path.to_path_buf()),
        None => {
            let package = environment.read("OPFORGE_OPASM_PACKAGE", parse_env_path)?;
            if let Some(path) = &package {
                validate_package_file(path)?;
            }
            package
        }
    };

    let effective_quiet = if cli.quiet {
        true
    } else {
        env_quiet.unwrap_or(false)
    };

    let effective_no_warn = if cli.no_warn {
        true
    } else if cli.warn_all || cli.warn_error {
        false
    } else {
        env_no_warn.unwrap_or(false)
    };

    let effective_warn_all = if cli.warn_all {
        true
    } else if effective_no_warn {
        false
    } else {
        env_warn_all.unwrap_or(false)
    };

    let effective_warn_error = if cli.warn_error {
        true
    } else if effective_no_warn {
        false
    } else {
        env_warn_error.unwrap_or(false)
    };

    let effective_error_file = if cli.error_file.is_some() {
        cli.error_file.clone()
    } else {
        env_error_file
    };

    let effective_error_append = if cli.error_append {
        true
    } else {
        env_error_append.unwrap_or(false)
    };

    let effective_no_error = if cli.no_error {
        true
    } else if cli.error_file.is_some() {
        false
    } else {
        env_no_error.unwrap_or(false)
    };

    let effective_dependencies_file = if cli.dependencies_file.is_some() {
        cli.dependencies_file.clone()
    } else {
        env_dependencies_file
    };

    let effective_dependencies_append = if cli.dependencies_append {
        true
    } else {
        env_dependencies_append.unwrap_or(false)
    };

    let effective_make_phony = if cli.make_phony {
        true
    } else {
        env_make_phony.unwrap_or(false)
    };

    let effective_labels_file = if cli.labels_file.is_some() {
        cli.labels_file.clone()
    } else {
        env_labels_file
    };

    let env_label_output_format = match env_labels_format
        .as_deref()
        .map(str::to_ascii_lowercase)
        .as_deref()
    {
        Some("default") | None => LabelOutputFormat::Default,
        Some("vice") => LabelOutputFormat::Vice,
        Some("ctags") => LabelOutputFormat::Ctags,
        Some(other) => {
            return Err(cli_error(format!(
            "Invalid OPFORGE_LABELS_FORMAT value: {other}. Expected one of: default, vice, ctags"
        )))
        }
    };

    let effective_label_output_format = if cli.vice_labels {
        LabelOutputFormat::Vice
    } else if cli.ctags_labels {
        LabelOutputFormat::Ctags
    } else {
        env_label_output_format
    };

    let effective_tab_size = if cli.tab_size.is_some() {
        cli.tab_size
    } else {
        env_tab_size
    };

    let effective_line_numbers = if cli.line_numbers {
        true
    } else {
        env_line_numbers.unwrap_or(true)
    };

    let effective_verbose_list = if cli.verbose_list {
        true
    } else {
        env_verbose_list.unwrap_or(false)
    };

    let effective_cond_debug = if cli.debug_conditionals {
        true
    } else {
        env_cond_debug.unwrap_or(false)
    };

    let effective_fill_byte = if cli.fill_byte.is_some() {
        cli.fill_byte.clone()
    } else {
        env_fill_byte
    };

    let formatter_mode = if cli.fmt {
        Some(FormatterMode::Write)
    } else if cli.fmt_check {
        Some(FormatterMode::Check)
    } else if cli.fmt_write {
        Some(FormatterMode::Write)
    } else if cli.fmt_stdout {
        Some(FormatterMode::Stdout)
    } else {
        None
    };

    let effective_pp_macro_depth = if cli.pp_macro_depth != 64 {
        cli.pp_macro_depth
    } else {
        env_pp_macro_depth.unwrap_or(cli.pp_macro_depth)
    };
    let effective_max_loop_iterations = if cli.max_loop_iterations != DEFAULT_MAX_LOOP_ITERATIONS {
        cli.max_loop_iterations
    } else {
        env_max_loop_iterations.unwrap_or(cli.max_loop_iterations)
    };

    let input_extensions = InputExtensionPolicy {
        asm_exts: normalize_extension_list(
            &effective_asm_exts,
            engine::DEFAULT_ASM_EXTENSIONS,
            "--input-asm-ext",
        )?,
        inc_exts: normalize_extension_list(
            &effective_inc_exts,
            engine::DEFAULT_INC_EXTENSIONS,
            "--input-inc-ext",
        )?,
    };

    if cli.infiles.is_empty() && cli.positional_inputs.is_empty() {
        if let Some(Some(name)) = &cli.hunk_object_name {
            let ext = Path::new(name).extension().and_then(|ext| ext.to_str());
            if Path::new(name).is_dir()
                || ext.is_some_and(|ext| {
                    input_extensions
                        .asm_exts
                        .iter()
                        .any(|allowed| allowed.eq_ignore_ascii_case(ext))
                })
            {
                return Err(cli_error(
                    "Ambiguous --hunk-object filename; put the input first: opforge main.s --hunk-object, or use -i/--infile",
                ));
            }
        }
    }

    let input_paths = if !cli.infiles.is_empty() {
        if !cli.positional_inputs.is_empty() {
            return Err(AsmRunError::new(
                AsmError::new(
                    AsmErrorKind::Cli,
                    "Do not mix positional input with -i/--infile; use one style",
                    None,
                ),
                Vec::new(),
                Vec::new(),
            ));
        }
        cli.infiles.clone()
    } else if cli.positional_inputs.len() == 1 {
        cli.positional_inputs.clone()
    } else if cli.positional_inputs.len() > 1 {
        return Err(AsmRunError::new(
            AsmError::new(
                AsmErrorKind::Cli,
                "Multiple positional inputs are not supported; use repeatable -i/--infile",
                None,
            ),
            Vec::new(),
            Vec::new(),
        ));
    } else {
        vec![PathBuf::from(".")]
    };

    if cli.fmt_config.is_some() && formatter_mode.is_none() {
        return Err(cli_error(
            "--fmt-config requires --fmt, --fmt-check, --fmt-write, or --fmt-stdout",
        ));
    }

    if formatter_mode.is_some() {
        if cli.apply_fixits || cli.fixits_dry_run || cli.fixits_output.is_some() {
            return Err(cli_error(
                "Formatter mode cannot be combined with fixit options",
            ));
        }
        if cli.list_name.is_some()
            || cli.hex_name.is_some()
            || cli.srec_name.is_some()
            || cli.hunk_name.is_some()
            || cli.hunk_object_name.is_some()
            || !syntax_aliases.is_empty()
            || !cli.bin_outputs.is_empty()
            || cli.go_addr.is_some()
            || cli.outfile.is_some()
            || cli.fill_byte.is_some()
            || cli.dependencies_file.is_some()
            || cli.dependencies_append
            || cli.make_phony
            || cli.labels_file.is_some()
            || cli.vice_labels
            || cli.ctags_labels
        {
            return Err(cli_error(
                "Formatter mode cannot be combined with assembler output options",
            ));
        }
        if formatter_mode == Some(FormatterMode::Stdout) && input_paths.len() != 1 {
            return Err(cli_error("--fmt-stdout requires exactly one input"));
        }
        return Ok(CliConfig {
            input_paths,
            input_extensions,
            cpu_override: effective_cpu,
            opasm_package: effective_opasm_package,
            defines: effective_defines,
            go_addr: None,
            bin_specs: Vec::new(),
            srec_name: None,
            hunk_name: None,
            hunk_object_name: None,
            fill_byte: 0xff,
            fill_byte_set: false,
            out_dir: None,
            include_paths: effective_include_paths,
            module_paths: effective_module_paths,
            quiet: effective_quiet,
            line_numbers: effective_line_numbers,
            tab_size: effective_tab_size,
            verbose_list: effective_verbose_list,
            debug_conditionals: effective_cond_debug,
            output_format: cli.format,
            diagnostics_style: cli.diagnostics_style,
            fixits_dry_run: false,
            apply_fixits: false,
            fixits_output: None,
            diagnostics_sink: if effective_no_error {
                DiagnosticsSinkConfig::Disabled
            } else if let Some(path) = &effective_error_file {
                DiagnosticsSinkConfig::File {
                    path: path.clone(),
                    append: effective_error_append,
                }
            } else {
                DiagnosticsSinkConfig::Stderr
            },
            warning_policy: WarningPolicy {
                emit_warnings: !effective_no_warn,
                enable_all_warnings: effective_warn_all,
                treat_warnings_as_errors: effective_warn_error,
            },
            labels_file: None,
            label_output_format: LabelOutputFormat::Default,
            dependency_output: None,
            syntax: effective_syntax,
            syntax_aliases,
            pp_macro_depth: effective_pp_macro_depth,
            max_loop_iterations: effective_max_loop_iterations,
            formatter: formatter_mode.map(|mode| FormatterOptions {
                mode,
                config_path: cli.fmt_config.clone(),
            }),
        });
    }

    if input_paths.len() > 1 {
        if let Some(list_name) = cli.list_name.as_deref() {
            if !list_name.is_empty() {
                return Err(AsmRunError::new(
                    AsmError::new(
                        AsmErrorKind::Cli,
                        "Explicit -l/--list filenames are not allowed with multiple inputs",
                        None,
                    ),
                    Vec::new(),
                    Vec::new(),
                ));
            }
        }
        if let Some(hex_name) = cli.hex_name.as_deref() {
            if !hex_name.is_empty() {
                return Err(AsmRunError::new(
                    AsmError::new(
                        AsmErrorKind::Cli,
                        "Explicit -x/--hex filenames are not allowed with multiple inputs",
                        None,
                    ),
                    Vec::new(),
                    Vec::new(),
                ));
            }
        }
        if let Some(srec_name) = cli.srec_name.as_deref() {
            if !srec_name.is_empty() {
                return Err(AsmRunError::new(
                    AsmError::new(
                        AsmErrorKind::Cli,
                        "Explicit -s/--srec filenames are not allowed with multiple inputs",
                        None,
                    ),
                    Vec::new(),
                    Vec::new(),
                ));
            }
        }
        if cli.hunk_object_name.is_some() {
            return Err(cli_error("--hunk-object requires exactly one input"));
        }
        if let Some(hunk_name) = cli.hunk_name.as_deref() {
            if !hunk_name.is_empty() {
                return Err(AsmRunError::new(
                    AsmError::new(
                        AsmErrorKind::Cli,
                        "Explicit --hunk filenames are not allowed with multiple inputs",
                        None,
                    ),
                    Vec::new(),
                    Vec::new(),
                ));
            }
        }
    }

    let go_addr = match cli.go_addr.as_deref() {
        Some(go) => {
            if !is_valid_hex_4_to_8(go) {
                return Err(AsmRunError::new(
                    AsmError::new(
                        AsmErrorKind::Cli,
                        "Invalid -g/--go address; must be 4-8 hex digits",
                        None,
                    ),
                    Vec::new(),
                    Vec::new(),
                ));
            }
            Some(go.to_string())
        }
        None => None,
    };

    let mut bin_specs = Vec::new();
    for arg in &cli.bin_outputs {
        let spec = parse_bin_output_arg(arg).map_err(|msg| {
            AsmRunError::new(
                AsmError::new(AsmErrorKind::Cli, msg, None),
                Vec::new(),
                Vec::new(),
            )
        })?;
        bin_specs.push(spec);
    }
    if input_paths.len() > 1 && bin_specs.iter().any(|spec| spec.name.is_some()) {
        return Err(AsmRunError::new(
            AsmError::new(
                AsmErrorKind::Cli,
                "Explicit -b/--bin filenames are not allowed with multiple inputs",
                None,
            ),
            Vec::new(),
            Vec::new(),
        ));
    }

    let fill_byte_set = effective_fill_byte.is_some();
    let fill_byte = match effective_fill_byte.as_deref() {
        Some(fill) => {
            if !is_valid_hex_2(fill) {
                return Err(AsmRunError::new(
                    AsmError::new(
                        AsmErrorKind::Cli,
                        "Invalid -f/--fill byte; must be 2 hex digits",
                        None,
                    ),
                    Vec::new(),
                    Vec::new(),
                ));
            }
            match u8::from_str_radix(fill, 16) {
                Ok(b) => b,
                Err(_) => {
                    return Err(AsmRunError::new(
                        AsmError::new(
                            AsmErrorKind::Cli,
                            "Invalid -f/--fill byte; must be 2 hex digits",
                            None,
                        ),
                        Vec::new(),
                        Vec::new(),
                    ))
                }
            }
        }
        None => 0xff,
    };

    let out_dir = if input_paths.len() > 1 {
        if let Some(out) = cli.outfile.as_deref() {
            let out_path = PathBuf::from(out);
            if out_path.exists() && !out_path.is_dir() {
                return Err(AsmRunError::new(
                    AsmError::new(
                        AsmErrorKind::Cli,
                        "-o/--outfile must be a directory when multiple inputs are provided",
                        None,
                    ),
                    Vec::new(),
                    Vec::new(),
                ));
            }
            if let Err(err) = fs::create_dir_all(&out_path) {
                return Err(AsmRunError::new(
                    AsmError::new(AsmErrorKind::Io, &err.to_string(), Some(out)),
                    Vec::new(),
                    Vec::new(),
                ));
            }
            Some(out_path)
        } else {
            None
        }
    } else {
        None
    };

    if effective_pp_macro_depth == 0 {
        return Err(AsmRunError::new(
            AsmError::new(
                AsmErrorKind::Cli,
                "--pp-macro-depth must be at least 1",
                None,
            ),
            Vec::new(),
            Vec::new(),
        ));
    }
    if effective_max_loop_iterations == 0 {
        return Err(AsmRunError::new(
            AsmError::new(
                AsmErrorKind::Cli,
                "--max-loop-iterations must be at least 1",
                None,
            ),
            Vec::new(),
            Vec::new(),
        ));
    }

    if matches!(effective_tab_size, Some(0)) {
        return Err(AsmRunError::new(
            AsmError::new(AsmErrorKind::Cli, "--tab-size must be at least 1", None),
            Vec::new(),
            Vec::new(),
        ));
    }

    if (effective_dependencies_append || effective_make_phony)
        && effective_dependencies_file.is_none()
    {
        return Err(cli_error(
            "--dependencies-append/--make-phony requires --dependencies",
        ));
    }

    if effective_label_output_format != LabelOutputFormat::Default
        && effective_labels_file.is_none()
    {
        return Err(cli_error("--vice-labels/--ctags-labels requires --labels"));
    }

    if cli.apply_fixits && cli.fixits_dry_run {
        return Err(cli_error("--apply-fixits conflicts with --fixits-dry-run"));
    }

    // Protect every root up front, even if an earlier input fails. The engine
    // checks includes and resolved output paths once it discovers them.
    if !effective_no_error {
        if let (Some(error), Some(report)) = (&effective_error_file, &cli.fixits_output) {
            if engine::same_destination(error, report) {
                return Err(cli_error("CLI destination conflicts with another report"));
            }
        }
    }
    for path in effective_error_file
        .iter()
        .filter(|_| !effective_no_error)
        .chain(cli.fixits_output.iter())
    {
        for input in &input_paths {
            let root = if input.is_dir() {
                input_base_from_path(input, &input_extensions)
                    .ok()
                    .map(|(root, _)| PathBuf::from(root))
            } else {
                None
            };
            if engine::same_destination(path, root.as_deref().unwrap_or(input)) {
                return Err(cli_error("CLI destination conflicts with an input file"));
            }
        }
    }

    Ok(CliConfig {
        input_paths,
        input_extensions,
        cpu_override: effective_cpu,
        opasm_package: effective_opasm_package,
        go_addr,
        bin_specs,
        srec_name: cli.srec_name.clone(),
        hunk_name: cli.hunk_name.clone(),
        hunk_object_name: cli.hunk_object_name.clone().map(Option::unwrap_or_default),
        fill_byte,
        fill_byte_set,
        out_dir,
        defines: effective_defines,
        include_paths: effective_include_paths,
        module_paths: effective_module_paths,
        quiet: effective_quiet,
        line_numbers: effective_line_numbers,
        tab_size: effective_tab_size,
        verbose_list: effective_verbose_list,
        debug_conditionals: effective_cond_debug,
        output_format: cli.format,
        diagnostics_style: cli.diagnostics_style,
        fixits_dry_run: cli.fixits_dry_run,
        apply_fixits: cli.apply_fixits,
        fixits_output: cli.fixits_output.clone(),
        diagnostics_sink: if effective_no_error {
            DiagnosticsSinkConfig::Disabled
        } else if let Some(path) = &effective_error_file {
            DiagnosticsSinkConfig::File {
                path: path.clone(),
                append: effective_error_append,
            }
        } else {
            DiagnosticsSinkConfig::Stderr
        },
        warning_policy: WarningPolicy {
            emit_warnings: !effective_no_warn,
            enable_all_warnings: effective_warn_all,
            treat_warnings_as_errors: effective_warn_error,
        },
        labels_file: effective_labels_file,
        label_output_format: effective_label_output_format,
        dependency_output: effective_dependencies_file.as_ref().map(|path| {
            DependencyOutputPolicy {
                path: path.clone(),
                append: effective_dependencies_append,
                make_phony: effective_make_phony,
            }
        }),
        syntax: effective_syntax,
        syntax_aliases,
        pp_macro_depth: effective_pp_macro_depth,
        max_loop_iterations: effective_max_loop_iterations,
        formatter: None,
    })
}

/// Validated CLI configuration.
#[derive(Debug)]
pub struct CliConfig {
    pub syntax: api::SourceSyntax,
    pub syntax_aliases: Vec<String>,
    pub input_paths: Vec<PathBuf>,
    pub input_extensions: InputExtensionPolicy,
    pub cpu_override: Option<String>,
    pub opasm_package: Option<PathBuf>,
    pub defines: Vec<String>,
    pub go_addr: Option<String>,
    pub bin_specs: Vec<BinOutputSpec>,
    pub srec_name: Option<String>,
    pub hunk_name: Option<String>,
    pub hunk_object_name: Option<String>,
    pub fill_byte: u8,
    pub fill_byte_set: bool,
    pub out_dir: Option<PathBuf>,
    pub include_paths: Vec<PathBuf>,
    pub module_paths: Vec<PathBuf>,
    pub quiet: bool,
    pub line_numbers: bool,
    pub tab_size: Option<usize>,
    pub verbose_list: bool,
    pub debug_conditionals: bool,
    pub output_format: OutputFormat,
    pub diagnostics_style: DiagnosticsStyle,
    pub fixits_dry_run: bool,
    pub apply_fixits: bool,
    pub fixits_output: Option<PathBuf>,
    pub diagnostics_sink: DiagnosticsSinkConfig,
    pub warning_policy: WarningPolicy,
    pub labels_file: Option<PathBuf>,
    pub label_output_format: LabelOutputFormat,
    pub dependency_output: Option<DependencyOutputPolicy>,
    pub pp_macro_depth: usize,
    pub max_loop_iterations: u32,
    pub formatter: Option<FormatterOptions>,
}

#[cfg(test)]
mod tests {
    use super::*;
    use clap::{error::ErrorKind, CommandFactory, Parser};
    use std::env;
    use std::ffi::OsString;
    use std::fs;
    use std::process;
    use std::time::{SystemTime, UNIX_EPOCH};

    fn range_0000_ffff() -> BinRange {
        parse_bin_range_str("0000:ffff").expect("valid range")
    }

    fn default_input_extensions() -> InputExtensionPolicy {
        InputExtensionPolicy {
            asm_exts: engine::DEFAULT_ASM_EXTENSIONS
                .iter()
                .map(|s| s.to_string())
                .collect(),
            inc_exts: engine::DEFAULT_INC_EXTENSIONS
                .iter()
                .map(|s| s.to_string())
                .collect(),
        }
    }

    fn with_env_vars(vars: &[(&str, Option<&str>)], test: impl FnOnce()) {
        with_env_lock(|| {
            let saved: Vec<(String, Option<OsString>)> = vars
                .iter()
                .map(|(key, _)| (key.to_string(), env::var_os(key)))
                .collect();

            for (key, value) in vars {
                match value {
                    Some(value) => {
                        // SAFETY: tests serialize env access via ENV_LOCK.
                        unsafe { env::set_var(key, value) }
                    }
                    None => {
                        // SAFETY: tests serialize env access via ENV_LOCK.
                        unsafe { env::remove_var(key) }
                    }
                }
            }

            test();

            for (key, value) in saved {
                match value {
                    Some(value) => {
                        // SAFETY: tests serialize env access via ENV_LOCK.
                        unsafe { env::set_var(key, value) }
                    }
                    None => {
                        // SAFETY: tests serialize env access via ENV_LOCK.
                        unsafe { env::remove_var(key) }
                    }
                }
            }
        });
    }

    #[test]
    fn cli_parses_outputs_and_inputs() {
        let cli = Cli::parse_from([
            "opForge",
            "--format",
            "json",
            "-i",
            "prog.asm",
            "-I",
            "inc",
            "-M",
            "modules",
            "-q",
            "-E",
            "diag.log",
            "--error-append",
            "--Wall",
            "--cpu",
            "m6502",
            "--labels",
            "symbols.lbl",
            "--dependencies",
            "deps.mk",
            "--dependencies-append",
            "--make-phony",
            "--line-numbers",
            "--tab-size",
            "4",
            "--verbose-list",
            "--pp-macro-depth",
            "80",
            "-l",
            "-x",
            "-s",
            "--hunk",
            "-b",
            "0000:ffff",
            "-o",
            "out",
            "-f",
            "aa",
        ]);
        assert_eq!(cli.infiles, vec![PathBuf::from("prog.asm")]);
        assert_eq!(cli.format, OutputFormat::Json);
        assert_eq!(cli.include_paths, vec![PathBuf::from("inc")]);
        assert_eq!(cli.module_paths, vec![PathBuf::from("modules")]);
        assert!(cli.quiet);
        assert_eq!(cli.error_file, Some(PathBuf::from("diag.log")));
        assert!(cli.error_append);
        assert!(cli.warn_all);
        assert!(!cli.print_capabilities);
        assert!(!cli.print_cpusupport);
        assert_eq!(cli.cpu.as_deref(), Some("m6502"));
        assert!(cli.line_numbers);
        assert_eq!(cli.tab_size, Some(4));
        assert!(cli.verbose_list);
        assert_eq!(cli.labels_file, Some(PathBuf::from("symbols.lbl")));
        assert_eq!(cli.dependencies_file, Some(PathBuf::from("deps.mk")));
        assert!(cli.dependencies_append);
        assert!(cli.make_phony);
        assert_eq!(cli.list_name, Some(String::new()));
        assert_eq!(cli.hex_name, Some(String::new()));
        assert_eq!(cli.srec_name, Some(String::new()));
        assert_eq!(cli.hunk_name, Some(String::new()));
        assert_eq!(cli.outfile, Some("out".to_string()));
        assert_eq!(cli.bin_outputs, vec!["0000:ffff".to_string()]);
        assert_eq!(cli.fill_byte, Some("aa".to_string()));
        assert_eq!(cli.pp_macro_depth, 80);
    }

    #[test]
    fn version_flag_reports_build_profile() {
        let err = Cli::try_parse_from(["opForge", "-V"]).expect_err("-V should short-circuit");
        assert_eq!(err.kind(), ErrorKind::DisplayVersion);
        let rendered = err.to_string();
        assert!(rendered.contains(env!("CARGO_PKG_VERSION")));
        assert!(rendered.contains(BUILD_PROFILE_SUMMARY));
    }

    #[test]
    fn clap_command_version_contains_build_profile() {
        let cmd = Cli::command();
        let rendered = cmd.render_version().to_string();
        assert!(rendered.contains(env!("CARGO_PKG_VERSION")));
        assert!(rendered.contains(BUILD_PROFILE_SUMMARY));
    }

    #[test]
    fn build_profile_banner_strings_match_summary_variant() {
        assert_eq!(
            LONG_VERSION,
            format!("{} | {}", env!("CARGO_PKG_VERSION"), BUILD_PROFILE_SUMMARY)
        );
        assert_eq!(
            HELP_BUILD_PROFILE,
            format!(
                "Build profile: v{} | {}",
                env!("CARGO_PKG_VERSION"),
                BUILD_PROFILE_SUMMARY
            )
        );
    }

    #[cfg(not(feature = "vm-runtime-only"))]
    #[test]
    fn build_profile_summary_matches_full_runtime_variant() {
        assert_eq!(BUILD_PROFILE_SUMMARY, "full-runtime | bundled");
    }

    #[cfg(all(
        feature = "vm-runtime-only",
        not(feature = "vm-runtime-opasm-unbundled"),
        not(feature = "vm-runtime-opasm-artifact")
    ))]
    #[test]
    fn build_profile_summary_matches_vm_only_bundled_variant() {
        assert_eq!(BUILD_PROFILE_SUMMARY, "vm-only | bundled");
    }

    #[cfg(all(
        feature = "vm-runtime-only",
        not(feature = "vm-runtime-opasm-unbundled"),
        feature = "vm-runtime-opasm-artifact"
    ))]
    #[test]
    fn build_profile_summary_matches_vm_only_bundled_artifact_variant() {
        assert_eq!(BUILD_PROFILE_SUMMARY, "vm-only | bundled");
    }

    #[cfg(all(
        feature = "vm-runtime-only",
        feature = "vm-runtime-opasm-unbundled",
        not(feature = "vm-runtime-opasm-artifact")
    ))]
    #[test]
    fn build_profile_summary_matches_vm_only_unbundled_variant() {
        assert_eq!(
            BUILD_PROFILE_SUMMARY,
            "vm-only | unbundled (external package required)"
        );
    }

    #[cfg(all(
        feature = "vm-runtime-only",
        feature = "vm-runtime-opasm-unbundled",
        feature = "vm-runtime-opasm-artifact"
    ))]
    #[test]
    fn build_profile_summary_matches_vm_only_unbundled_artifact_variant() {
        assert_eq!(
            BUILD_PROFILE_SUMMARY,
            "vm-only | unbundled (artifact default)"
        );
    }

    #[test]
    fn cli_defaults_pp_macro_depth() {
        let cli = Cli::parse_from(["opForge", "-i", "prog.asm", "-l"]);
        assert_eq!(cli.format, OutputFormat::Text);
        assert_eq!(cli.pp_macro_depth, 64);
        assert_eq!(cli.max_loop_iterations, DEFAULT_MAX_LOOP_ITERATIONS);
        assert!(cli.positional_inputs.is_empty());
    }

    #[test]
    fn cli_parses_capability_introspection_flags() {
        let cli = Cli::parse_from(["opForge", "--print-capabilities", "--print-cpusupport"]);
        assert!(cli.print_capabilities);
        assert!(cli.print_cpusupport);
    }

    #[test]
    fn validate_cli_accepts_single_positional_input() {
        let cli = Cli::parse_from(["opForge", "prog.asm", "-l"]);
        let config = validate_cli(&cli).expect("validate cli");
        assert_eq!(config.input_paths, vec![PathBuf::from("prog.asm")]);
    }

    #[test]
    fn validate_cli_defaults_omitted_input_to_current_folder() {
        let cli = Cli::parse_from(["opForge"]);
        let config = validate_cli(&cli).expect("validate cli without input");
        assert_eq!(config.input_paths, vec![PathBuf::from(".")]);
    }

    #[test]
    fn validate_cli_accepts_current_folder_input() {
        for args in [vec!["opForge", "."], vec!["opForge", "-i", "."]] {
            let cli = Cli::parse_from(args);
            let config = validate_cli(&cli).expect("validate current folder input");
            assert_eq!(config.input_paths, vec![PathBuf::from(".")]);
        }
    }

    #[test]
    fn validate_cli_rejects_multiple_positional_inputs() {
        let cli = Cli::parse_from(["opForge", "a.asm", "b.asm", "-l"]);
        let err = validate_cli(&cli).expect_err("should reject multiple positionals");
        assert_eq!(
            err.to_string(),
            "Multiple positional inputs are not supported; use repeatable -i/--infile"
        );
    }

    #[test]
    fn validate_cli_rejects_mixed_positional_and_infile() {
        let cli = Cli::parse_from(["opForge", "legacy.asm", "-i", "modern.asm", "-l"]);
        let err = validate_cli(&cli).expect_err("should reject mixed input styles");
        assert_eq!(
            err.to_string(),
            "Do not mix positional input with -i/--infile; use one style"
        );
    }

    #[test]
    fn validate_cli_sets_diagnostics_and_warning_policy() {
        let cli = Cli::parse_from([
            "opForge",
            "-i",
            "prog.asm",
            "-l",
            "--format",
            "json",
            "--cpu",
            "m6502",
            "--labels",
            "symbols.lbl",
            "-E",
            "diag.log",
            "--error-append",
            "--dependencies",
            "deps.mk",
            "--dependencies-append",
            "--make-phony",
            "--Werror",
        ]);
        let config = validate_cli(&cli).expect("validate cli");
        assert_eq!(config.output_format, OutputFormat::Json);
        assert_eq!(config.cpu_override.as_deref(), Some("m6502"));
        assert_eq!(config.labels_file, Some(PathBuf::from("symbols.lbl")));
        match config.diagnostics_sink {
            DiagnosticsSinkConfig::File { path, append } => {
                assert_eq!(path, PathBuf::from("diag.log"));
                assert!(append);
            }
            other => panic!("unexpected diagnostics sink: {other:?}"),
        }
        assert!(config.warning_policy.emit_warnings);
        assert!(config.warning_policy.treat_warnings_as_errors);
        let dep = config
            .dependency_output
            .as_ref()
            .expect("dependency policy present");
        assert_eq!(dep.path, PathBuf::from("deps.mk"));
        assert!(dep.append);
        assert!(dep.make_phony);
    }

    #[test]
    fn validate_cli_no_warn_disables_warnings() {
        let cli = Cli::parse_from(["opForge", "-i", "prog.asm", "-l", "-w"]);
        let config = validate_cli(&cli).expect("validate cli");
        assert!(!config.warning_policy.emit_warnings);
    }

    #[test]
    fn validate_cli_allows_no_outputs_for_single_input() {
        let cli = Cli::parse_from(["opForge", "-i", "prog.asm"]);
        let config = validate_cli(&cli).expect("validate cli");
        assert_eq!(config.input_paths, vec![PathBuf::from("prog.asm")]);
    }

    #[test]
    fn validate_cli_rejects_zero_pp_macro_depth() {
        let cli = Cli::parse_from(["opForge", "-i", "prog.asm", "-l", "--pp-macro-depth", "0"]);
        let err = validate_cli(&cli).unwrap_err();
        assert_eq!(err.to_string(), "--pp-macro-depth must be at least 1");
    }

    #[test]
    fn validate_cli_rejects_zero_max_loop_iterations() {
        let cli = Cli::parse_from([
            "opForge",
            "-i",
            "prog.asm",
            "-l",
            "--max-loop-iterations",
            "0",
        ]);
        let err = validate_cli(&cli).unwrap_err();
        assert_eq!(err.to_string(), "--max-loop-iterations must be at least 1");
    }

    #[test]
    fn validate_cli_rejects_zero_tab_size() {
        let cli = Cli::parse_from(["opForge", "-i", "prog.asm", "-l", "--tab-size", "0"]);
        let err = validate_cli(&cli).unwrap_err();
        assert_eq!(err.to_string(), "--tab-size must be at least 1");
    }

    #[test]
    fn validate_cli_applies_env_defaults_when_cli_not_set() {
        let include_paths = env::join_paths(["inc", "shared"]).expect("join test include paths");
        with_env_vars(
            &[
                ("OPFORGE_CPU", Some("m65816")),
                (
                    "OPFORGE_INCLUDE_PATHS",
                    Some(include_paths.to_str().unwrap()),
                ),
                ("OPFORGE_MODULE_PATHS", Some("mods")),
                ("OPFORGE_DEFINES", Some("BUILD=1,MODE=test")),
                ("OPFORGE_TAB_SIZE", Some("8")),
                ("OPFORGE_COND_DEBUG", Some("true")),
                ("OPFORGE_MAX_LOOP_ITERATIONS", Some("123")),
            ],
            || {
                let cli = Cli::parse_from(["opForge", "-i", "prog.asm", "-l"]);
                let config = validate_cli(&cli).expect("validate cli");
                assert_eq!(config.cpu_override.as_deref(), Some("m65816"));
                assert_eq!(
                    config.include_paths,
                    vec![PathBuf::from("inc"), PathBuf::from("shared")]
                );
                assert_eq!(config.module_paths, vec![PathBuf::from("mods")]);
                assert_eq!(
                    config.defines,
                    vec!["BUILD=1".to_string(), "MODE=test".to_string()]
                );
                assert_eq!(config.tab_size, Some(8));
                assert!(config.debug_conditionals);
                assert_eq!(config.max_loop_iterations, 123);
            },
        );
    }

    #[test]
    fn validate_cli_cli_values_override_env_values() {
        with_env_vars(
            &[
                ("OPFORGE_CPU", Some("m65816")),
                ("OPFORGE_QUIET", Some("true")),
                ("OPFORGE_TAB_SIZE", Some("8")),
                ("OPFORGE_MAX_LOOP_ITERATIONS", Some("123")),
            ],
            || {
                let cli = Cli::parse_from([
                    "opForge",
                    "-i",
                    "prog.asm",
                    "-l",
                    "--cpu",
                    "m6502",
                    "--tab-size",
                    "4",
                    "--max-loop-iterations",
                    "42",
                ]);
                let config = validate_cli(&cli).expect("validate cli");
                assert_eq!(config.cpu_override.as_deref(), Some("m6502"));
                assert_eq!(config.tab_size, Some(4));
                assert_eq!(config.max_loop_iterations, 42);
                assert!(config.quiet);
            },
        );
    }

    #[test]
    fn package_directory_overrides_environment_with_listing_output() {
        let directory = create_temp_dir("package-path");
        let package_file = directory.join("combined.opasm");
        fs::write(&package_file, []).expect("create package file");
        with_env_vars(&[("OPFORGE_OPASM_PACKAGE", package_file.to_str())], || {
            let mut cli = Cli::parse_from(["opForge", "-i", "prog.asm", "--list"]);
            assert_eq!(
                validate_cli(&cli)
                    .expect("validate file from environment")
                    .opasm_package,
                Some(package_file.clone())
            );
            cli.package_path = Some(directory.clone());
            assert_eq!(
                validate_cli(&cli)
                    .expect("validate directory override")
                    .opasm_package,
                Some(directory.clone())
            );
            cli.package_path = Some(package_file.clone());
            assert!(validate_cli(&cli)
                .unwrap_err()
                .to_string()
                .contains("--package-path does not exist or is not a directory"));
        });
        fs::remove_dir_all(directory).expect("remove package path fixture");
    }

    #[test]
    fn package_directory_and_file_options_conflict() {
        let cli = Cli::parse_from(["opForge", "-P", "packages", "--list", "-i", "prog.asm"]);
        assert_eq!(cli.package_path.as_deref(), Some(Path::new("packages")));
        let err = Cli::try_parse_from([
            "opForge",
            "--package-path",
            "packages",
            "--opasm-package",
            "combined.opasm",
        ])
        .unwrap_err();
        assert_eq!(err.kind(), clap::error::ErrorKind::ArgumentConflict);
    }

    #[test]
    fn validate_cli_rejects_invalid_env_boolean_value() {
        with_env_vars(&[("OPFORGE_WERROR", Some("maybe"))], || {
            let cli = Cli::parse_from(["opForge", "-i", "prog.asm", "-l"]);
            let err = validate_cli(&cli).expect_err("invalid env bool should fail");
            assert!(err
                .to_string()
                .contains("Invalid boolean value for OPFORGE_WERROR"));
        });
    }

    #[test]
    fn validate_cli_rejects_label_format_without_labels_file() {
        with_env_vars(&[("OPFORGE_LABELS_FORMAT", Some("vice"))], || {
            let cli = Cli::parse_from(["opForge", "-i", "prog.asm", "-l"]);
            let err = validate_cli(&cli).expect_err("labels format without labels should fail");
            assert_eq!(
                err.to_string(),
                "--vice-labels/--ctags-labels requires --labels"
            );
        });
    }

    #[test]
    fn validate_cli_rejects_dependency_append_without_dependency_file() {
        with_env_vars(&[("OPFORGE_DEPENDENCIES_APPEND", Some("1"))], || {
            let cli = Cli::parse_from(["opForge", "-i", "prog.asm", "-l"]);
            let err = validate_cli(&cli).expect_err("dependency append without file should fail");
            assert_eq!(
                err.to_string(),
                "--dependencies-append/--make-phony requires --dependencies"
            );
        });
    }

    #[test]
    fn parse_bin_allows_name_only() {
        let spec = parse_bin_output_arg("out.bin").expect("name only");
        assert_eq!(spec.name.as_deref(), Some("out.bin"));
        assert!(spec.range.is_none());
    }

    #[test]
    fn parse_bin_allows_empty() {
        let spec = parse_bin_output_arg("").expect("empty");
        assert!(spec.name.is_none());
        assert!(spec.range.is_none());
    }

    #[test]
    fn parse_bin_range_only() {
        let spec = parse_bin_output_arg("0100:01ff").expect("range only");
        assert!(spec.name.is_none());
        let range = spec.range.expect("range");
        assert_eq!(range.start, 0x0100);
        assert_eq!(range.end, 0x01ff);
    }

    #[test]
    fn parse_bin_named_range() {
        let spec = parse_bin_output_arg("out.bin:1000:10ff").expect("name + range");
        assert_eq!(spec.name.as_deref(), Some("out.bin"));
        let range = spec.range.expect("range");
        assert_eq!(range.start, 0x1000);
        assert_eq!(range.end, 0x10ff);
    }

    #[test]
    fn parse_bin_wide_range_only() {
        let spec = parse_bin_output_arg("010000:01ffff").expect("wide range only");
        assert!(spec.name.is_none());
        let range = spec.range.expect("range");
        assert_eq!(range.start, 0x010000);
        assert_eq!(range.end, 0x01ffff);
    }

    #[test]
    fn parse_bin_named_wide_range() {
        let spec = parse_bin_output_arg("out.bin:123456:1234ff").expect("name + wide range");
        assert_eq!(spec.name.as_deref(), Some("out.bin"));
        let range = spec.range.expect("range");
        assert_eq!(range.start, 0x123456);
        assert_eq!(range.end, 0x1234ff);
    }

    #[test]
    fn parse_bin_range_rejects_descending_bounds() {
        let err = parse_bin_output_arg("1000:0fff").expect_err("descending range should fail");
        assert_eq!(
            err,
            "Invalid -b/--bin range; must be ssss:eeee (4-8 hex digits, start <= end)"
        );
    }

    #[test]
    fn parse_bin_named_range_rejects_descending_bounds() {
        let err = parse_bin_output_arg("out.bin:2000:1fff")
            .expect_err("descending named range should fail");
        assert_eq!(
            err,
            "Invalid -b/--bin range; must be ssss:eeee (4-8 hex digits, start <= end)"
        );
    }

    #[test]
    fn validate_cli_accepts_wide_go() {
        let cli = Cli::parse_from(["opForge", "-i", "prog.asm", "-x", "-g", "123456"]);
        let config = validate_cli(&cli).expect("validate cli");
        assert_eq!(config.go_addr.as_deref(), Some("123456"));
    }

    #[test]
    fn validate_cli_accepts_srec_output() {
        let cli = Cli::parse_from(["opForge", "-i", "prog.asm", "-s", "out.srec", "-g", "1234"]);
        let config = validate_cli(&cli).expect("validate cli");
        assert_eq!(config.srec_name.as_deref(), Some("out.srec"));
        assert_eq!(config.go_addr.as_deref(), Some("1234"));
    }

    #[test]
    fn validate_cli_accepts_hunk_output() {
        let cli = Cli::parse_from(["opForge", "-i", "prog.asm", "--hunk", "out.hunk"]);
        let config = validate_cli(&cli).expect("validate cli");
        assert_eq!(config.hunk_name.as_deref(), Some("out.hunk"));
    }

    #[test]
    fn validate_cli_rejects_short_go() {
        let cli = Cli::parse_from(["opForge", "-i", "prog.asm", "-x", "-g", "123"]);
        let err = validate_cli(&cli).expect_err("should reject short go");
        assert_eq!(
            err.to_string(),
            "Invalid -g/--go address; must be 4-8 hex digits"
        );
    }

    #[test]
    fn validate_cli_accepts_fmt_check_mode() {
        let cli = Cli::parse_from(["opForge", "-i", "prog.asm", "--fmt-check"]);
        let config = validate_cli(&cli).expect("validate cli");
        let formatter = config.formatter.expect("formatter config");
        assert_eq!(formatter.mode, FormatterMode::Check);
        assert!(formatter.config_path.is_none());
    }

    #[test]
    fn validate_cli_accepts_fmt_default_write_mode_with_infile() {
        let cli = Cli::parse_from(["opForge", "-i", "prog.asm", "--fmt"]);
        let config = validate_cli(&cli).expect("validate cli");
        let formatter = config.formatter.expect("formatter config");
        assert_eq!(formatter.mode, FormatterMode::Write);
        assert_eq!(config.input_paths, vec![PathBuf::from("prog.asm")]);
    }

    #[test]
    fn validate_cli_accepts_fmt_default_write_mode_with_positional_input() {
        let cli = Cli::parse_from(["opForge", "--fmt", "prog.asm"]);
        let config = validate_cli(&cli).expect("validate cli");
        let formatter = config.formatter.expect("formatter config");
        assert_eq!(formatter.mode, FormatterMode::Write);
        assert_eq!(config.input_paths, vec![PathBuf::from("prog.asm")]);
    }

    #[test]
    fn validate_cli_rejects_fmt_config_without_formatter_mode() {
        let cli = Cli::parse_from(["opForge", "-i", "prog.asm", "--fmt-config", "fmt.toml"]);
        let err = validate_cli(&cli).expect_err("fmt-config without mode should fail");
        assert_eq!(
            err.to_string(),
            "--fmt-config requires --fmt, --fmt-check, --fmt-write, or --fmt-stdout"
        );
    }

    #[test]
    fn validate_cli_rejects_fmt_stdout_for_multiple_inputs() {
        let cli = Cli::parse_from(["opForge", "-i", "a.asm", "-i", "b.asm", "--fmt-stdout"]);
        let err = validate_cli(&cli).expect_err("fmt-stdout requires one input");
        assert_eq!(err.to_string(), "--fmt-stdout requires exactly one input");
    }

    #[test]
    fn validate_cli_rejects_formatter_mode_with_assembler_outputs() {
        let cli = Cli::parse_from(["opForge", "-i", "prog.asm", "--fmt-check", "-l"]);
        let err = validate_cli(&cli).expect_err("fmt mode with output flags should fail");
        assert_eq!(
            err.to_string(),
            "Formatter mode cannot be combined with assembler output options"
        );
    }

    #[test]
    fn resolve_output_path_uses_base_on_empty_name() {
        assert_eq!(
            resolve_output_path("prog", Some(String::new()), "lst"),
            Some("prog.lst".to_string())
        );
    }

    #[test]
    fn resolve_output_path_preserves_extension() {
        assert_eq!(
            resolve_output_path("prog", Some("out.hex".to_string()), "hex"),
            Some("out.hex".to_string())
        );
    }

    #[test]
    fn resolve_output_path_appends_extension() {
        assert_eq!(
            resolve_output_path("prog", Some("out".to_string()), "hex"),
            Some("out.hex".to_string())
        );
    }

    #[test]
    fn resolve_output_path_relative_name_is_anchored_to_input_directory() {
        assert_eq!(
            resolve_output_path("src/main", Some("out".to_string()), "hex"),
            Some(Path::new("src").join("out.hex").display().to_string())
        );
    }

    #[test]
    fn resolve_bin_path_single_range_uses_base() {
        let range = range_0000_ffff();
        assert_eq!(
            resolve_bin_path("forth", None, Some(&range), 1, 0),
            "forth.bin"
        );
    }

    #[test]
    fn resolve_bin_path_multiple_ranges_adds_suffix() {
        let range = range_0000_ffff();
        assert_eq!(
            resolve_bin_path("forth", None, Some(&range), 2, 0),
            "forth-0000.bin"
        );
    }

    #[test]
    fn resolve_bin_path_multiple_no_ranges_adds_index() {
        assert_eq!(resolve_bin_path("forth", None, None, 2, 0), "forth-1.bin");
        assert_eq!(resolve_bin_path("forth", None, None, 2, 1), "forth-2.bin");
    }

    #[test]
    fn input_base_from_path_requires_asm_extension() {
        let err = input_base_from_path(&PathBuf::from("prog.txt"), &default_input_extensions())
            .unwrap_err();
        assert_eq!(
            err.to_string(),
            "Input file must use one of these source extensions: .asm, .s"
        );
    }

    #[test]
    fn input_base_from_current_folder_uses_directory_rules() {
        let current_dir = fs::canonicalize(".").expect("resolve current folder");
        let expected = input_base_from_path(&current_dir, &default_input_extensions());
        let actual = input_base_from_path(Path::new("."), &default_input_extensions());
        match (actual, expected) {
            (Ok(actual), Ok(expected)) => assert_eq!(actual, expected),
            (Err(actual), Err(expected)) => assert_eq!(actual.to_string(), expected.to_string()),
            _ => panic!("dot input must resolve like the current folder"),
        }
    }

    #[test]
    fn input_base_from_parent_directory_resolves_main_module() {
        let dir = create_temp_dir("input-parent-dir");
        let child = dir.join("child");
        fs::create_dir(&child).expect("create child folder");
        let main_path = dir.join("main.asm");
        fs::write(&main_path, "; main").expect("write root module");
        let (asm_name, base) = input_base_from_path(&child.join(".."), &default_input_extensions())
            .expect("resolve parent folder root module");
        assert_eq!(
            PathBuf::from(asm_name),
            fs::canonicalize(main_path).unwrap()
        );
        assert_eq!(base, dir.file_name().unwrap().to_string_lossy());
        fs::remove_dir_all(dir).expect("remove parent-directory fixture");
    }

    #[test]
    fn input_base_from_path_requires_existing_asm_file() {
        let err = input_base_from_path(&PathBuf::from("missing.asm"), &default_input_extensions())
            .unwrap_err();
        assert_eq!(err.to_string(), "Input source file not found");
    }

    #[test]
    fn input_base_from_path_rejects_folder_named_asm() {
        let dir = create_temp_dir("input-folder-named-asm");
        let fake_file_dir = dir.join("my.asm");
        fs::create_dir_all(&fake_file_dir).expect("create folder named .asm");
        let err = input_base_from_path(&fake_file_dir, &default_input_extensions()).unwrap_err();
        assert_eq!(
            err.to_string(),
            "Input path has an accepted source extension but is a folder"
        );
    }

    #[test]
    fn input_base_from_dir_requires_main_module() {
        let dir = create_temp_dir("input-dir-missing");
        fs::write(dir.join("util.asm"), "; util").expect("write file");
        let err = input_base_from_path(&dir, &default_input_extensions()).unwrap_err();
        assert_eq!(
            err.to_string(),
            "Input folder must contain exactly one main.* root module"
        );
    }

    #[test]
    fn input_base_from_dir_rejects_multiple_main_modules() {
        let dir = create_temp_dir("input-dir-multiple");
        fs::write(dir.join("main.asm"), "; main").expect("write file");
        fs::write(dir.join("main.inc"), "; main inc").expect("write file");
        let err = input_base_from_path(&dir, &default_input_extensions()).unwrap_err();
        assert_eq!(
            err.to_string(),
            "Input folder contains multiple main.* root modules"
        );
    }

    #[test]
    fn input_base_from_dir_resolves_main_module() {
        let dir = create_temp_dir("input-dir-ok");
        let main_path = dir.join("main.asm");
        fs::write(&main_path, "; main").expect("write file");
        let (asm_name, base) =
            input_base_from_path(&dir, &default_input_extensions()).expect("resolve main");
        assert_eq!(PathBuf::from(asm_name), main_path);
        assert_eq!(base, dir.file_name().unwrap().to_string_lossy());
    }

    #[test]
    fn input_base_from_path_accepts_configured_asm_extensions_case_insensitive() {
        let dir = create_temp_dir("input-ext-custom");
        let src = dir.join("prog.S");
        fs::write(&src, "; src").expect("write custom extension file");
        let ext_policy = InputExtensionPolicy {
            asm_exts: vec!["asm".to_string(), "s".to_string()],
            inc_exts: vec!["inc".to_string(), "h".to_string()],
        };

        let (asm_name, base) = input_base_from_path(&src, &ext_policy).expect("resolve custom");
        assert_eq!(PathBuf::from(asm_name), src);
        assert_eq!(base, "prog");
    }

    #[test]
    fn input_base_from_dir_accepts_configured_inc_extensions_case_insensitive() {
        let dir = create_temp_dir("input-dir-custom-inc");
        let main_path = dir.join("main.H");
        fs::write(&main_path, "; main header style root").expect("write custom root");
        let ext_policy = InputExtensionPolicy {
            asm_exts: vec!["asm".to_string(), "s".to_string()],
            inc_exts: vec!["inc".to_string(), "h".to_string()],
        };

        let (asm_name, base) =
            input_base_from_path(&dir, &ext_policy).expect("resolve custom root module");
        assert_eq!(PathBuf::from(asm_name), main_path);
        assert_eq!(base, dir.file_name().unwrap().to_string_lossy());
    }

    #[test]
    fn formatter_discovers_short_module_and_include_extensions() {
        let dir = create_temp_dir("short-formatter");
        let root = dir.join("main.s");
        let module = dir.join("math.i");
        fs::write(&root, ".module main\n.use math\n.endmodule\n").unwrap();
        fs::write(&module, ".module math\n.endmodule\n").unwrap();
        let config = formatter_test_cli_config(vec![dir.clone()], dir);
        let files = resolve_formatter_project_paths(&config).unwrap();
        let mut expected = [root.canonicalize().unwrap(), module.canonicalize().unwrap()];
        expected.sort();
        assert_eq!(files, expected);
    }

    #[test]
    fn resolve_formatter_project_paths_expands_root_source_file_dependencies() {
        let dir = create_temp_dir("formatter-project-file-root");
        let root_path = dir.join("app.asm");
        let dep_path = dir.join("util.asm");
        fs::write(&root_path, ".module app\n    .use util\n.endmodule\n").expect("write root");
        fs::write(&dep_path, ".module util\nVALUE .const 1\n.endmodule\n").expect("write dep");

        let config = formatter_test_cli_config(vec![root_path.clone()], dir.clone());
        let files = resolve_formatter_project_paths(&config).expect("resolve formatter project");

        assert!(files.iter().any(|path| path.ends_with("app.asm")));
        assert!(files.iter().any(|path| path.ends_with("util.asm")));
    }

    fn create_temp_dir(label: &str) -> PathBuf {
        let nanos = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap_or_default()
            .as_nanos();
        let dir = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .join("target")
            .join(format!("test-{label}-{}-{nanos}", process::id()));
        fs::create_dir_all(&dir).expect("Create temp dir");
        dir
    }

    fn formatter_test_cli_config(input_paths: Vec<PathBuf>, include_dir: PathBuf) -> CliConfig {
        CliConfig {
            input_paths,
            input_extensions: default_input_extensions(),
            cpu_override: None,
            opasm_package: None,
            defines: Vec::new(),
            go_addr: None,
            bin_specs: Vec::new(),
            srec_name: None,
            hunk_name: None,
            hunk_object_name: None,
            fill_byte: 0,
            fill_byte_set: false,
            out_dir: None,
            include_paths: vec![include_dir],
            module_paths: Vec::new(),
            quiet: false,
            line_numbers: false,
            tab_size: None,
            verbose_list: false,
            debug_conditionals: false,
            output_format: OutputFormat::Text,
            diagnostics_style: DiagnosticsStyle::Classic,
            fixits_dry_run: false,
            apply_fixits: false,
            fixits_output: None,
            diagnostics_sink: DiagnosticsSinkConfig::Stderr,
            warning_policy: WarningPolicy::default(),
            labels_file: None,
            label_output_format: LabelOutputFormat::default(),
            dependency_output: None,
            syntax: Default::default(),
            syntax_aliases: Vec::new(),
            pp_macro_depth: 32,
            max_loop_iterations: 10_000,
            formatter: None,
        }
    }
}
