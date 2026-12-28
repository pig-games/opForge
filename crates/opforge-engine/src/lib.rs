// SPDX-License-Identifier: GPL-3.0-or-later

//! Assembly session orchestration for libopforge.

#[cfg(test)]
mod active_include_tests;
mod archive_build;
mod destination;
mod io;
mod object_outputs;
pub use destination::same_destination;
mod processing;
mod source_graph;
#[cfg(test)]
mod source_graph_tests;

use std::collections::{HashMap, HashSet};
use std::fmt;
use std::io::{BufWriter, Write};
use std::ops::{Deref, DerefMut};
use std::path::{Component, Path, PathBuf};
use std::rc::Rc;
use std::sync::{Arc, Mutex, OnceLock};
use std::time::Instant;

use asm::engine::Assembler;
use asm::error::{AsmError, AsmErrorKind, AsmRunError, AsmRunReport, Diagnostic, Severity};
use asm::line::RuntimeLineRouter;
use asm::output::{
    anchor_relative_output_path, format_addr, resolve_bin_path_checked, resolve_output_base,
    resolve_output_path_checked, BinOutputSpec, BinRange, DependencyOutputPolicy,
    ExportSectionsDirective, LinkerOutputDirective, LinkerOutputFormat, MapFileDirective,
    RegionState, RootMetadata, SectionState,
};
use asm::phase_profile::{self, PhaseBucket};
use families::BUILTIN_FAMILY_STACKS;
use opcore::parser::{LineAst, ParseError};
use opcore::preprocess::{PreprocessFileLoader, Preprocessor};
use opcore::tokenizer::{Span, Token};
use registry::cpu::CpuType;
pub use registry::registry::AsmRegistry;
use registry::syntax::{register_checker_none, RegisterChecker};
use serde_json::json;
pub use types::artifacts::{LabelOutputFormat, OutputFormat};
use types::source_map::SourceMap;
use types::symbol::{SymbolTable, SymbolVisibility};
#[cfg(not(feature = "vm-runtime-only"))]
use vm::builder::build_hierarchy_package_from_registry;
use vm::builder::{
    build_hierarchy_chunks_from_registry, build_hierarchy_package_for_export, HierarchyBuildError,
};
use vm::output_components::{OutputView, BUILTIN_OUTPUTS};
#[cfg(any(
    not(feature = "vm-runtime-only"),
    feature = "vm-runtime-opasm-artifact"
))]
use vm::runtime_bootstrap;
use vm::vm_opasm::{
    build_bin_output_payload as build_bin_payload_with_vm,
    build_export_sections_payloads as build_export_sections_payloads_with_vm,
    build_hex_output_payload as build_hex_payload_with_vm,
    build_mapfile_text as build_mapfile_text_with_vm,
    build_srec_output_payload as build_srec_payload_with_vm,
    parse_statement_line_with_model as parse_line_with_vm_model,
    render_dependencies as render_dependencies_with_vm, render_labels as render_labels_with_vm,
    tokenize_statement_line_with_model as tokenize_with_vm_model,
    tokenize_statement_line_with_model_and_profile as tokenize_with_vm_model_and_profile,
    HierarchyExecutionModel, ListingWriter,
};

/// CLI entry defaults. Explicit extension lists replace the corresponding default.
pub const DEFAULT_ASM_EXTENSIONS: &[&str] = &["asm", "s"];
pub const DEFAULT_INC_EXTENSIONS: &[&str] = &["inc", "i"];

/// Module discovery uses both sets independently of CLI entry restrictions.
pub fn default_module_extensions() -> impl Iterator<Item = &'static str> {
    DEFAULT_ASM_EXTENSIONS
        .iter()
        .chain(DEFAULT_INC_EXTENSIONS)
        .copied()
}

pub use io::{
    FsOutputSink, FsSourceProvider, MemoryOutputSink, MemorySourceProvider, OutputSink,
    SourceProvider,
};
pub use processing::{
    editor_route_line, editor_route_line_with_model, editor_route_line_with_model_in_mode,
    editor_route_line_with_model_in_mode_with_trace, process_opcore_expression_request,
    process_opcore_expression_request_with_mode, route_module_item_line,
    route_module_item_line_with_model, EngineError,
};
pub use source_graph::{
    load_module_graph, load_module_graph_with_provider, module_search_root_for_path,
    ModuleGraphResult,
};
pub use types::lockstep::{
    ContinuationHead, ExecutionMode, LockstepCheckpoint, LockstepComparisonCategory,
    LockstepDivergence, LockstepMatch, LockstepReport, LockstepStage,
};
pub use types::processing::{
    LineProcessingTrace, OpcoreRequestKind, ProcessingOutcome, ProcessingRequestKind,
    ProcessingReturn,
};

pub const DEFAULT_CPU: CpuType = CpuType::new("8085");
pub const DEFAULT_TOKENIZER_CPU_ID: &str = "m6502";

#[cfg(all(feature = "vm-runtime-only", feature = "vm-runtime-opasm-artifact"))]
fn default_runtime_artifact_path_for_dir(base_dir: &Path) -> PathBuf {
    runtime_bootstrap::runtime_package_artifact_path_for_dir(base_dir)
}

struct EngineRuntimeLineRouter {
    execution_mode: ExecutionMode,
}

fn core_error_into_parse_error(err: opcore::CoreError, fallback_line: u32) -> ParseError {
    match err {
        opcore::CoreError::Parse(err) => err,
        opcore::CoreError::ModuleItem(err) => ParseError {
            message: err.message,
            span: err.span,
        },
        opcore::CoreError::LineParse(err) => ParseError {
            message: err.message,
            span: err.span,
        },
        opcore::CoreError::Tokenize(err) => ParseError {
            message: err.message,
            span: err.span,
        },
        opcore::CoreError::Expr(err) => ParseError {
            message: err.message,
            span: err.span.unwrap_or(Span {
                line: fallback_line,
                col_start: 1,
                col_end: 1,
            }),
        },
        opcore::CoreError::Macro(err) => ParseError {
            message: err.message().to_string(),
            span: Span {
                line: err.line().unwrap_or(fallback_line),
                col_start: err.column().unwrap_or(1),
                col_end: err.column().unwrap_or(1),
            },
        },
        opcore::CoreError::Preprocess(err) => ParseError {
            message: err.message().to_string(),
            span: Span {
                line: err.line().unwrap_or(fallback_line),
                col_start: err.column().unwrap_or(1),
                col_end: err.column().unwrap_or(1),
            },
        },
        other => ParseError {
            message: other.summary().to_string(),
            span: Span {
                line: fallback_line,
                col_start: 1,
                col_end: 1,
            },
        },
    }
}

impl RuntimeLineRouter for EngineRuntimeLineRouter {
    fn cache_key(&self) -> Option<String> {
        Some(format!("engine:{:?}", self.execution_mode))
    }

    fn parse_line(
        &self,
        model: &HierarchyExecutionModel,
        cpu_id: &str,
        line: &str,
        line_num: u32,
        register_checker: &RegisterChecker,
        collect_runtime_trace: bool,
    ) -> Result<
        (
            LineAst,
            Span,
            Option<String>,
            Option<LineProcessingTrace>,
            Option<LockstepReport>,
        ),
        ParseError,
    > {
        let profile_tokenize = phase_profile::path_profile_is_enabled();
        let tokenize_started_at = profile_tokenize.then(Instant::now);
        let (tokens, end_span, end_token_text) = if profile_tokenize {
            tokenize_with_vm_model_and_profile(
                model,
                cpu_id,
                None,
                line,
                line_num,
                register_checker,
                |label, elapsed| {
                    phase_profile::record_execution_path_for_active_scope(label, elapsed);
                },
            )?
        } else {
            tokenize_with_vm_model(model, cpu_id, None, line, line_num, register_checker)?
        };
        if let Some(started_at) = tokenize_started_at {
            phase_profile::record_execution_path_for_active_scope(
                "vm.parse.router.tokenize",
                started_at.elapsed(),
            );
        }
        let tokenized = asm::opasm::TokenizedStatement {
            tokens,
            end_span,
            end_token_text,
        };
        let route_started_at = Instant::now();
        let (parsed, trace, lockstep_report) =
            processing::editor_route_statement_with_model_in_mode_with_trace(
                model,
                cpu_id,
                None,
                line,
                line_num,
                register_checker,
                self.execution_mode,
                collect_runtime_trace,
                Some(tokenized),
            )
            .map_err(|err| match err {
                EngineError::Core(err) => core_error_into_parse_error(err, line_num),
                EngineError::Processor(err) => ParseError {
                    message: err.summary().to_string(),
                    span: Span {
                        line: line_num,
                        col_start: 1,
                        col_end: 1,
                    },
                },
            })?;
        phase_profile::record_execution_path_for_active_scope(
            "vm.parse.router.route",
            route_started_at.elapsed(),
        );
        Ok((
            parsed.ast,
            parsed.end_span,
            parsed.end_token_text,
            collect_runtime_trace.then_some(trace),
            Some(lockstep_report),
        ))
    }
}

pub fn make_runtime_line_router(execution_mode: ExecutionMode) -> Rc<dyn RuntimeLineRouter> {
    Rc::new(EngineRuntimeLineRouter { execution_mode })
}

fn module_id_from_path(path: &Path) -> Result<String, AsmRunError> {
    let stem = path.file_stem().and_then(|s| s.to_str()).ok_or_else(|| {
        AsmRunError::new(
            AsmError::new(AsmErrorKind::Cli, "Invalid module filename", None),
            Vec::new(),
            Vec::new(),
        )
    })?;
    // An implicit module must also be nameable by .use and by the generated
    // .module statement. Keep existing identifiers; make numeric stems legal.
    Ok(if stem.as_bytes().first().is_some_and(u8::is_ascii_digit) {
        format!("_{stem}")
    } else {
        stem.to_string()
    })
}

struct SourceProviderFileLoader<'a> {
    source_provider: &'a dyn SourceProvider,
}

impl fmt::Debug for SourceProviderFileLoader<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("SourceProviderFileLoader(..)")
    }
}

impl PreprocessFileLoader for SourceProviderFileLoader<'_> {
    fn read_to_string(&self, path: &Path) -> std::io::Result<String> {
        self.source_provider.read_string(path)
    }

    fn read_bytes(&self, path: &Path) -> std::io::Result<Vec<u8>> {
        self.source_provider.read_bytes(path)
    }

    fn is_file(&self, path: &Path) -> bool {
        self.source_provider.is_file(path).unwrap_or(false)
    }

    fn canonicalize(&self, path: &Path) -> std::io::Result<PathBuf> {
        self.source_provider.canonicalize(path)
    }
}

pub fn root_module_id_from_lines(
    root_path: &Path,
    root_lines: &[String],
) -> Result<String, AsmRunError> {
    source_graph::PreparedRootSource::new(root_lines, &[]).module_id(root_path)
}

/// Expand textual includes and preprocessing directives.
///
/// `.incbin` remains in the returned source: binary assets are acquired only by
/// active assembly statements. Flat text does not retain resource origins or an
/// owned reader; use [`prepare_assembly_session`] for resource-aware assembly.
pub fn expand_source_file(
    path: &Path,
    defines: &[String],
    include_roots: &[std::path::PathBuf],
    pp_macro_depth: usize,
) -> Result<Vec<String>, AsmRunError> {
    let (lines, _) =
        expand_source_file_with_dependencies(path, defines, include_roots, pp_macro_depth)?;
    Ok(lines)
}

/// Expand text and report source/include dependencies observed during preparation.
///
/// Binary dependencies are deferred until active assembly, so they are absent
/// from this result. See [`expand_source_file`] for the flat-text resource limit.
pub fn expand_source_file_with_dependencies(
    path: &Path,
    defines: &[String],
    include_roots: &[std::path::PathBuf],
    pp_macro_depth: usize,
) -> Result<(Vec<String>, Vec<std::path::PathBuf>), AsmRunError> {
    let source_provider = FsSourceProvider;
    expand_source_file_with_dependencies_with_provider(
        path,
        defines,
        include_roots,
        pp_macro_depth,
        &source_provider,
    )
}

/// Provider-backed variant of [`expand_source_file_with_dependencies`], with the
/// same deferred binary behavior and flat-text resource limit.
pub fn expand_source_file_with_dependencies_with_provider(
    path: &Path,
    defines: &[String],
    include_roots: &[std::path::PathBuf],
    pp_macro_depth: usize,
    source_provider: &dyn SourceProvider,
) -> Result<(Vec<String>, Vec<std::path::PathBuf>), AsmRunError> {
    expand_source_file_with_context(
        path,
        defines,
        include_roots,
        pp_macro_depth,
        Default::default(),
        source_provider,
    )
    .map(|(lines, files, _)| (lines, files))
}

pub(crate) type ExpandedSourceFile = (
    Vec<String>,
    Vec<PathBuf>,
    Vec<types::source_map::SourceOrigin>,
);

pub(crate) fn expand_source_file_with_context(
    path: &Path,
    defines: &[String],
    include_roots: &[PathBuf],
    pp_macro_depth: usize,
    syntax: types::source_map::SourceSyntax,
    source_provider: &dyn SourceProvider,
) -> Result<ExpandedSourceFile, AsmRunError> {
    let mut pp = Preprocessor::with_max_depth(pp_macro_depth);
    pp.default_syntax = syntax;
    if let Some(parent) = path.parent() {
        pp.add_include_root(parent.to_path_buf());
    }
    for root in include_roots {
        pp.add_include_root(root.clone());
    }
    for def in defines {
        if let Some((name, value)) = def.split_once('=') {
            pp.define(name, value);
        } else {
            pp.define(def, "1");
        }
    }
    let loader = SourceProviderFileLoader { source_provider };
    if let Err(err) = pp.process_file_with_loader(path.to_string_lossy().as_ref(), &loader) {
        let err_msg = AsmError::new(AsmErrorKind::Preprocess, err.message(), None);
        let mut diagnostics = Vec::new();
        let mut source_lines = Vec::new();
        if let (Some(line), Some(file)) = (err.line(), err.file()) {
            if let Ok(contents) = source_provider.read_string(Path::new(file)) {
                source_lines = contents.lines().map(|s| s.to_string()).collect();
            }
            let source_override = if source_lines.is_empty() {
                err.source().map(|s| s.to_string())
            } else {
                None
            };
            diagnostics.push(
                Diagnostic::new(line, Severity::Error, err_msg.clone())
                    .with_column(err.column())
                    .with_file(Some(file.to_string()))
                    .with_source(source_override),
            );
        }
        return Err(AsmRunError::new(err_msg, diagnostics, source_lines));
    }
    let files = pp.seen_files();
    let (lines, origins) = pp.into_lines_with_origins();
    Ok((lines, files, origins))
}

pub fn build_default_asm_registry() -> AsmRegistry {
    families::BUILTIN_REGISTRY.instantiate()
}

#[doc(hidden)]
pub fn build_default_registry() -> AsmRegistry {
    build_default_asm_registry()
}

pub fn build_default_runtime_package_bytes() -> Option<Vec<u8>> {
    build_hierarchy_package_for_export(&build_default_asm_registry()).ok()
}

/// Build common portable data and separate canonical CPU payloads for each built-in family.
pub fn build_cpu_support_packages(
) -> Result<Vec<(&'static str, package::CpuSupportPackages)>, HierarchyBuildError> {
    let mut packages = Vec::new();
    for (family, register_stack) in BUILTIN_FAMILY_STACKS {
        let mut registry = AsmRegistry::new();
        register_stack(&mut registry);
        if !registry
            .cpu_ids()
            .into_iter()
            .any(|cpu| registry.supports_package_export(cpu))
        {
            continue;
        }
        let chunks = build_hierarchy_chunks_from_registry(&registry)?;
        let family = family.as_str();
        packages.push((family, package::encode_cpu_support(&chunks, family)?));
    }
    Ok(packages)
}

#[cfg(all(feature = "vm-runtime-only", feature = "vm-runtime-opasm-artifact"))]
fn default_runtime_model() -> Option<&'static HierarchyExecutionModel> {
    let base_dir = std::env::current_dir().ok()?;
    editor_default_runtime_model_for_dir(base_dir.as_path())
}

#[cfg(all(feature = "vm-runtime-only", feature = "vm-runtime-opasm-artifact"))]
fn editor_default_runtime_model_for_dir(
    base_dir: &Path,
) -> Option<&'static HierarchyExecutionModel> {
    let artifact_path = default_runtime_artifact_path_for_dir(base_dir);
    default_runtime_model_for_artifact_path(artifact_path.as_path())
}

#[cfg(all(feature = "vm-runtime-only", feature = "vm-runtime-opasm-artifact"))]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct RuntimeArtifactFingerprint {
    len: u64,
    modified: Option<std::time::SystemTime>,
}

#[cfg(all(feature = "vm-runtime-only", feature = "vm-runtime-opasm-artifact"))]
impl RuntimeArtifactFingerprint {
    fn from_path(path: &Path) -> Option<Self> {
        let metadata = std::fs::metadata(path).ok()?;
        Some(Self {
            len: metadata.len(),
            modified: metadata.modified().ok(),
        })
    }
}

#[cfg(all(feature = "vm-runtime-only", feature = "vm-runtime-opasm-artifact"))]
#[derive(Debug, Clone, Copy)]
struct CachedRuntimeModel {
    fingerprint: RuntimeArtifactFingerprint,
    model: &'static HierarchyExecutionModel,
}

#[cfg(all(feature = "vm-runtime-only", feature = "vm-runtime-opasm-artifact"))]
fn default_runtime_model_for_artifact_path(
    artifact_path: &Path,
) -> Option<&'static HierarchyExecutionModel> {
    static MODEL_CACHE: OnceLock<Mutex<HashMap<PathBuf, CachedRuntimeModel>>> = OnceLock::new();

    let fingerprint = RuntimeArtifactFingerprint::from_path(artifact_path)?;
    let cache = MODEL_CACHE.get_or_init(|| Mutex::new(HashMap::new()));
    if let Some(cached) = cache
        .lock()
        .expect("runtime model cache lock")
        .get(artifact_path)
        .copied()
    {
        if cached.fingerprint == fingerprint {
            return Some(cached.model);
        }
    }

    let model = runtime_bootstrap::bootstrap_execution_model(Some(artifact_path), None, false)?;

    let mut cache = cache.lock().expect("runtime model cache lock");
    if let Some(cached) = cache.get(artifact_path).copied() {
        if cached.fingerprint == fingerprint {
            return Some(cached.model);
        }
    }

    let leaked: &'static HierarchyExecutionModel = Box::leak(Box::new(model));
    cache.insert(
        artifact_path.to_path_buf(),
        CachedRuntimeModel {
            fingerprint,
            model: leaked,
        },
    );
    Some(leaked)
}

#[cfg(not(all(feature = "vm-runtime-only", feature = "vm-runtime-opasm-artifact")))]
fn default_runtime_model() -> Option<&'static HierarchyExecutionModel> {
    static MODEL: OnceLock<Option<HierarchyExecutionModel>> = OnceLock::new();
    MODEL.get_or_init(build_default_runtime_model).as_ref()
}

#[cfg_attr(
    all(feature = "vm-runtime-only", feature = "vm-runtime-opasm-artifact"),
    allow(dead_code)
)]
fn build_default_runtime_model() -> Option<HierarchyExecutionModel> {
    #[cfg(feature = "vm-runtime-only")]
    {
        #[cfg(feature = "vm-runtime-opasm-artifact")]
        {
            if let Ok(base_dir) = std::env::current_dir() {
                if let Some(model) = build_default_runtime_model_for_dir(base_dir.as_path()) {
                    return Some(model);
                }
            }
        }
        None
    }

    #[cfg(not(feature = "vm-runtime-only"))]
    {
        let registry = build_default_asm_registry();
        let package_bytes = build_hierarchy_package_from_registry(&registry).ok()?;
        runtime_bootstrap::bootstrap_execution_model(None, Some(package_bytes.as_slice()), false)
    }
}

#[cfg(all(feature = "vm-runtime-only", feature = "vm-runtime-opasm-artifact"))]
#[allow(dead_code)]
fn build_default_runtime_model_for_dir(base_dir: &Path) -> Option<HierarchyExecutionModel> {
    let path = default_runtime_artifact_path_for_dir(base_dir);
    runtime_bootstrap::bootstrap_execution_model(Some(path.as_path()), None, false)
}

pub fn editor_default_runtime_model() -> Option<&'static HierarchyExecutionModel> {
    default_runtime_model()
}

pub fn editor_parse_line(line: &str, line_num: u32) -> Result<LineAst, ParseError> {
    let model = default_runtime_model().ok_or_else(|| ParseError {
        message: "VM tokenizer runtime model is unavailable".to_string(),
        span: Span {
            line: line_num,
            col_start: 1,
            col_end: 1,
        },
    })?;
    let register_checker = register_checker_none();
    let (line_ast, _, _) = parse_line_with_vm_model(
        model,
        DEFAULT_TOKENIZER_CPU_ID,
        None,
        line,
        line_num,
        &register_checker,
    )?;
    Ok(line_ast)
}

pub fn editor_parse_line_with_model(
    model: &HierarchyExecutionModel,
    cpu_id: &str,
    dialect_override: Option<&str>,
    line: &str,
    line_num: u32,
    register_checker: &RegisterChecker,
) -> Result<(LineAst, Span, Option<String>), ParseError> {
    parse_line_with_vm_model(
        model,
        cpu_id,
        dialect_override,
        line,
        line_num,
        register_checker,
    )
}

pub fn editor_tokenize_line(line: &str, line_num: u32) -> Result<Vec<Token>, ParseError> {
    let model = default_runtime_model().ok_or_else(|| ParseError {
        message: "VM tokenizer runtime model is unavailable".to_string(),
        span: Span {
            line: line_num,
            col_start: 1,
            col_end: 1,
        },
    })?;
    let register_checker = register_checker_none();
    let (tokens, _, _) = tokenize_with_vm_model(
        model,
        DEFAULT_TOKENIZER_CPU_ID,
        None,
        line,
        line_num,
        &register_checker,
    )?;
    Ok(tokens)
}

pub fn editor_tokenize_line_with_model(
    model: &HierarchyExecutionModel,
    cpu_id: &str,
    dialect_override: Option<&str>,
    line: &str,
    line_num: u32,
    register_checker: &RegisterChecker,
) -> Result<(Vec<Token>, Span, Option<String>), ParseError> {
    tokenize_with_vm_model(
        model,
        cpu_id,
        dialect_override,
        line,
        line_num,
        register_checker,
    )
}

fn anchor_in_output_dir(dir: &Path, path: &Path) -> Result<PathBuf, String> {
    // Both \file and C:file can replace the selected directory on Windows,
    // even though neither is an absolute path.
    if matches!(
        path.components().next(),
        Some(Component::RootDir | Component::Prefix(_))
    ) {
        return Err("Output path escapes resolved output root".to_string());
    }
    anchor_relative_output_path(dir, path)
}

fn resolve_artifact_output_path(path: &str, out_dir: Option<&Path>) -> Result<PathBuf, AsmError> {
    let Some(dir) = out_dir else {
        return Ok(PathBuf::from(path));
    };
    anchor_in_output_dir(dir, Path::new(path))
        .map_err(|err| AsmError::new(AsmErrorKind::Directive, &err, Some(path)))
}

fn ensure_parent_dir(sink: &dyn OutputSink, path: &Path) -> Result<(), AsmError> {
    if let Some(parent) = path.parent() {
        if !parent.as_os_str().is_empty() {
            if let Err(err) = sink.create_dir_all(parent) {
                let path_text = path.to_string_lossy().to_string();
                return Err(AsmError::new(
                    AsmErrorKind::Io,
                    &err.to_string(),
                    Some(&path_text),
                ));
            }
        }
    }
    Ok(())
}

fn output_io_error(err: std::io::Error) -> AsmError {
    AsmError::new(AsmErrorKind::Io, &err.to_string(), None)
}

// Preserve file creation before VM rendering, including empty binary ranges.
fn emit_image_output(
    sink: &dyn OutputSink,
    path: &str,
    build: impl FnOnce() -> std::io::Result<Option<Vec<u8>>>,
) -> Result<(), AsmError> {
    let started_at = Instant::now();
    ensure_parent_dir(sink, Path::new(path))?;
    let mut file = sink
        .create_file(Path::new(path))
        .map_err(|_| AsmError::new(AsmErrorKind::Io, "Error opening file for write", Some(path)))?;
    if let Some(payload) = build().map_err(output_io_error)? {
        file.write_all(&payload).map_err(output_io_error)?;
    }
    phase_profile::record_direct(PhaseBucket::PostOutputEmission, started_at.elapsed());
    Ok(())
}

pub fn emit_linker_outputs(
    outputs: &[asm::output::LinkerOutputDirective],
    sections: &HashMap<String, SectionState>,
    out_dir: Option<&Path>,
    output_sink: &dyn OutputSink,
) -> Result<(), AsmError> {
    emit_linked_outputs(outputs, sections, out_dir, output_sink, &[])
}

// Materialize a validated output for emission to the caller's sink.
fn linked_output_payload(
    output: &asm::output::LinkerOutputDirective,
    sections: &HashMap<String, SectionState>,
    archives: &[vm::output_model::HunkLibraryInput],
) -> Result<Vec<u8>, AsmError> {
    BUILTIN_OUTPUTS
        .plan(output)
        .and_then(|plan| {
            plan.emit(OutputView {
                sections,
                libraries: archives,
            })
        })
        .map_err(|err| AsmError::new(AsmErrorKind::Directive, err.message(), err.subject()))
}

fn emit_linked_outputs(
    outputs: &[asm::output::LinkerOutputDirective],
    sections: &HashMap<String, SectionState>,
    out_dir: Option<&Path>,
    output_sink: &dyn OutputSink,
    archives: &[vm::output_model::HunkLibraryInput],
) -> Result<(), AsmError> {
    for output in outputs {
        let payload = linked_output_payload(output, sections, archives)?;
        let output_path = resolve_artifact_output_path(&output.path, out_dir)?;
        if !archives.is_empty() {
            let resolved = output_path
                .canonicalize()
                .unwrap_or_else(|_| output_path.clone());
            if archives.iter().any(|archive| archive.path == resolved) {
                return Err(AsmError::new(
                    AsmErrorKind::Directive,
                    "Hunk output path would replace a library input",
                    Some(&output.path),
                ));
            }
        }
        ensure_parent_dir(output_sink, &output_path)?;
        let mut file = match output_sink.create_file(&output_path) {
            Ok(file) => file,
            Err(err) => {
                let path_text = output_path.to_string_lossy().to_string();
                return Err(AsmError::new(
                    AsmErrorKind::Io,
                    &err.to_string(),
                    Some(&path_text),
                ));
            }
        };
        if let Err(err) = file.write_all(&payload) {
            let path_text = output_path.to_string_lossy().to_string();
            return Err(AsmError::new(
                AsmErrorKind::Io,
                &err.to_string(),
                Some(&path_text),
            ));
        }
    }
    Ok(())
}

fn synthetic_hunk_output(
    path: &str,
    format: LinkerOutputFormat,
    assembler: &Assembler,
) -> LinkerOutputDirective {
    let mut output = LinkerOutputDirective {
        path: path.to_string(),
        format_id: format.format_id().to_string(),
        options: Default::default(),
        relocation_disposition: Default::default(),
    };
    output.relocation_disposition = assembler.hunk_output_relocation_disposition_for(&output);
    output
}

pub fn emit_export_sections(
    directives: &[ExportSectionsDirective],
    sections: &HashMap<String, SectionState>,
    out_dir: Option<&Path>,
    output_sink: &dyn OutputSink,
) -> Result<(), AsmError> {
    for directive in directives {
        let target_dir = resolve_artifact_output_path(&directive.dir, out_dir)?;
        if let Err(err) = output_sink.create_dir_all(&target_dir) {
            let dir_text = target_dir.to_string_lossy().to_string();
            return Err(AsmError::new(
                AsmErrorKind::Io,
                &err.to_string(),
                Some(&dir_text),
            ));
        }
        for (filename, payload) in build_export_sections_payloads_with_vm(directive, sections) {
            let path = target_dir.join(filename);
            let mut file = match output_sink.create_file(&path) {
                Ok(file) => file,
                Err(err) => {
                    let path_text = path.to_string_lossy().to_string();
                    return Err(AsmError::new(
                        AsmErrorKind::Io,
                        &err.to_string(),
                        Some(&path_text),
                    ));
                }
            };
            if let Err(err) = file.write_all(&payload) {
                let path_text = path.to_string_lossy().to_string();
                return Err(AsmError::new(
                    AsmErrorKind::Io,
                    &err.to_string(),
                    Some(&path_text),
                ));
            }
        }
    }
    Ok(())
}

pub fn emit_mapfiles(
    directives: &[MapFileDirective],
    regions: &HashMap<String, RegionState>,
    sections: &HashMap<String, SectionState>,
    symbols: &SymbolTable,
    out_dir: Option<&Path>,
    output_sink: &dyn OutputSink,
) -> Result<(), AsmError> {
    for directive in directives {
        let map_text = build_mapfile_text_with_vm(directive, regions, sections, symbols);
        let output_path = resolve_artifact_output_path(&directive.path, out_dir)?;
        ensure_parent_dir(output_sink, &output_path)?;
        if let Err(err) = output_sink.write_text(&output_path, &map_text) {
            let path_text = output_path.to_string_lossy().to_string();
            return Err(AsmError::new(
                AsmErrorKind::Io,
                &err.to_string(),
                Some(&path_text),
            ));
        }
    }
    Ok(())
}

pub fn emit_labels_file(
    path: &Path,
    format: LabelOutputFormat,
    output_format: OutputFormat,
    symbols: &SymbolTable,
    source_lines: std::sync::Arc<Vec<String>>,
    output_sink: &dyn OutputSink,
) -> Result<(), AsmRunError> {
    let output = render_labels_with_vm(format, output_format, symbols);
    ensure_parent_dir(output_sink, path)
        .map_err(|err| AsmRunError::new(err, Vec::new(), source_lines.clone()))?;
    output_sink.write_text(path, &output).map_err(|err| {
        AsmRunError::new(
            AsmError::new(
                AsmErrorKind::Io,
                &format!("Error writing labels file: {err}"),
                Some(path.to_string_lossy().as_ref()),
            ),
            Vec::new(),
            source_lines,
        )
    })
}

pub fn emit_dependency_file(
    policy: &DependencyOutputPolicy,
    output_format: OutputFormat,
    targets: &[String],
    dependencies: Vec<PathBuf>,
    source_lines: std::sync::Arc<Vec<String>>,
    output_sink: &dyn OutputSink,
) -> Result<(), AsmRunError> {
    let Some(body) =
        render_dependencies_with_vm(output_format, targets, &dependencies, policy.make_phony)
    else {
        return Ok(());
    };
    ensure_parent_dir(output_sink, &policy.path)
        .map_err(|err| AsmRunError::new(err, Vec::new(), source_lines.clone()))?;
    let write = if policy.append {
        output_sink.append_text(&policy.path, &body)
    } else {
        output_sink.write_text(&policy.path, &body)
    };
    write.map_err(|err| {
        AsmRunError::new(
            AsmError::new(
                AsmErrorKind::Io,
                &format!("Error writing dependency file: {err}"),
                Some(policy.path.to_string_lossy().as_ref()),
            ),
            Vec::new(),
            source_lines,
        )
    })
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CpuResolutionError {
    requested: String,
    known: Vec<String>,
}

impl CpuResolutionError {
    pub fn requested(&self) -> &str {
        self.requested.as_str()
    }

    pub fn known(&self) -> &[String] {
        &self.known
    }
}

impl std::fmt::Display for CpuResolutionError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "Unknown CPU: {}. Known CPUs: {}",
            self.requested,
            self.known.join(", ")
        )
    }
}

impl std::error::Error for CpuResolutionError {}

pub struct AssemblerSessionConfig {
    cpu: CpuType,
    registry: AsmRegistry,
    max_loop_iterations: u32,
}

pub struct PreparedAssemblySession {
    session: AssemblerSessionConfig,
    root_module_id: String,
    expanded_lines: Vec<String>,
    source_map: SourceMap,
    dependency_files: Vec<PathBuf>,
    module_macro_names: HashMap<String, HashMap<String, SymbolVisibility>>,
    module_template_seeds: HashMap<String, opcore::macro_processor::MacroProcessor>,
    module_parameters: types::asm_value::ModuleParameters,
}

pub struct PreparedAssemblyExecutionRequest<'a> {
    pub input_base: &'a str,
    pub cpu: CpuType,
    pub registry: Arc<Mutex<AsmRegistry>>,
    pub max_loop_iterations: u32,
    pub opasm_package_path: Option<&'a Path>,
    pub root_module_id: String,
    pub prepared_lines: Vec<String>,
    pub source_map: SourceMap,
    pub dependency_files: Vec<PathBuf>,
    pub module_macro_names: HashMap<String, HashMap<String, SymbolVisibility>>,
    pub module_template_seeds: HashMap<String, opcore::macro_processor::MacroProcessor>,
    pub module_parameters: types::asm_value::ModuleParameters,
    pub out_dir: Option<&'a Path>,
    pub debug_conditionals: bool,
    pub tab_size: Option<usize>,
    pub output_format: OutputFormat,
    pub go_addr: Option<&'a str>,
    pub bin_specs: &'a [BinOutputSpec],
    pub fill_byte: u8,
    pub fill_byte_set: bool,
    pub default_outputs: bool,
    pub labels_file: Option<&'a Path>,
    pub label_output_format: LabelOutputFormat,
    pub dependency_output: Option<&'a DependencyOutputPolicy>,
    pub outfile_override: Option<&'a str>,
    pub list_name_override: Option<&'a str>,
    pub hex_name_override: Option<&'a str>,
    pub srec_name_override: Option<&'a str>,
    pub hunk_name_override: Option<&'a str>,
    pub hunk_object_name_override: Option<&'a str>,
    pub header_title: &'a str,
    pub output_sink: Option<&'a dyn OutputSink>,
    pub execution_mode: ExecutionMode,
    pub collect_runtime_traces: bool,
    pub suppress_outputs: bool,
}

struct PreparedAssemblyRuntime {
    discover_during_layout: bool,
    cpu: CpuType,
    registry: AsmRegistry,
    max_loop_iterations: u32,
    opasm_package_path: Option<PathBuf>,
    root_module_id: String,
    expanded_lines: Arc<Vec<String>>,
    source_map: SourceMap,
    dependency_files: Vec<PathBuf>,
    module_macro_names: HashMap<String, HashMap<String, SymbolVisibility>>,
    module_template_seeds: HashMap<String, opcore::macro_processor::MacroProcessor>,
    module_parameters: types::asm_value::ModuleParameters,
}

struct AssemblerExecutionGuard<'a> {
    assembler: Option<Assembler>,
    registry_slot: Option<&'a mut AsmRegistry>,
}

impl<'a> AssemblerExecutionGuard<'a> {
    fn new(assembler: Assembler, registry_slot: Option<&'a mut AsmRegistry>) -> Self {
        Self {
            assembler: Some(assembler),
            registry_slot,
        }
    }
}

impl Deref for AssemblerExecutionGuard<'_> {
    type Target = Assembler;

    fn deref(&self) -> &Self::Target {
        self.assembler
            .as_ref()
            .expect("assembler guard should hold assembler")
    }
}

impl DerefMut for AssemblerExecutionGuard<'_> {
    fn deref_mut(&mut self) -> &mut Self::Target {
        self.assembler
            .as_mut()
            .expect("assembler guard should hold assembler")
    }
}

impl Drop for AssemblerExecutionGuard<'_> {
    fn drop(&mut self) {
        if let (Some(registry_slot), Some(assembler)) =
            (self.registry_slot.as_deref_mut(), self.assembler.take())
        {
            *registry_slot = assembler.registry;
        }
    }
}

#[derive(Debug, Clone)]
pub struct ResolvedBinOutput {
    pub path: String,
    pub range: Option<BinRange>,
}

pub struct OutputPlanningRequest<'a> {
    pub input_base: &'a str,
    pub source_lines: &'a [String],
    pub out_dir: Option<&'a Path>,
    pub metadata: &'a RootMetadata,
    pub cpu_name: &'a str,
    pub outfile_override: Option<&'a str>,
    pub list_name_override: Option<&'a str>,
    pub hex_name_override: Option<&'a str>,
    pub srec_name_override: Option<&'a str>,
    pub hunk_name_override: Option<&'a str>,
    pub hunk_object_name_override: Option<&'a str>,
    pub bin_specs_override: &'a [BinOutputSpec],
    pub fill_byte: u8,
    pub fill_byte_set: bool,
    pub default_outputs: bool,
    pub go_addr: Option<&'a str>,
    pub pass1_errors: u32,
    pub suppress_outputs: bool,
}

pub struct ResolvedOutputPlan {
    out_base: String,
    list_path: Option<String>,
    hex_path: Option<String>,
    srec_path: Option<String>,
    hunk_path: Option<(String, LinkerOutputFormat)>,
    effective_bin_specs: Vec<BinOutputSpec>,
    effective_fill_byte: u8,
}

pub struct FormatterPathResolutionRequest<'a> {
    pub root_path: &'a Path,
    pub asm_exts: &'a [String],
    pub inc_exts: &'a [String],
    pub defines: &'a [String],
    pub include_paths: &'a [PathBuf],
    pub module_paths: &'a [PathBuf],
    pub pp_macro_depth: usize,
}

pub type PreparedAssemblySessionParts = (
    AssemblerSessionConfig,
    String,
    Vec<String>,
    SourceMap,
    Vec<PathBuf>,
    HashMap<String, HashMap<String, SymbolVisibility>>,
    HashMap<String, opcore::macro_processor::MacroProcessor>,
    types::asm_value::ModuleParameters,
);

pub struct AssemblyPreparationRequest<'a> {
    pub root_path: &'a Path,
    pub defines: &'a [String],
    pub include_roots: &'a [PathBuf],
    pub module_paths: &'a [PathBuf],
    pub syntax: types::source_map::SourceSyntax,
    pub syntax_aliases: &'a [String],
    pub pp_macro_depth: usize,
    pub registry: AsmRegistry,
    pub cpu_override: Option<&'a str>,
    pub default_cpu: CpuType,
    pub max_loop_iterations: u32,
    pub source_provider: Option<&'a dyn SourceProvider>,
}

#[derive(Clone, Copy)]
pub struct AssemblyExecutionRequest<'a> {
    pub root_path: &'a Path,
    pub input_base: &'a str,
    pub defines: &'a [String],
    pub include_paths: &'a [PathBuf],
    pub module_paths: &'a [PathBuf],
    pub syntax: types::source_map::SourceSyntax,
    pub syntax_aliases: &'a [String],
    pub pp_macro_depth: usize,
    pub cpu_override: Option<&'a str>,
    pub default_cpu: CpuType,
    pub max_loop_iterations: u32,
    pub opasm_package_path: Option<&'a Path>,
    pub out_dir: Option<&'a Path>,
    pub debug_conditionals: bool,
    pub tab_size: Option<usize>,
    pub output_format: OutputFormat,
    pub go_addr: Option<&'a str>,
    pub bin_specs: &'a [BinOutputSpec],
    pub fill_byte: u8,
    pub fill_byte_set: bool,
    pub default_outputs: bool,
    pub labels_file: Option<&'a Path>,
    pub label_output_format: LabelOutputFormat,
    pub dependency_output: Option<&'a DependencyOutputPolicy>,
    pub outfile_override: Option<&'a str>,
    pub list_name_override: Option<&'a str>,
    pub hex_name_override: Option<&'a str>,
    pub srec_name_override: Option<&'a str>,
    pub hunk_name_override: Option<&'a str>,
    pub hunk_object_name_override: Option<&'a str>,
    pub header_title: &'a str,
    pub output_sink: Option<&'a dyn OutputSink>,
    pub source_provider: Option<&'a dyn SourceProvider>,
    pub execution_mode: ExecutionMode,
    pub collect_runtime_traces: bool,
    pub suppress_outputs: bool,
}

pub fn default_cpu() -> CpuType {
    DEFAULT_CPU
}

pub struct AsmRegistryContext {
    registry: AsmRegistry,
    snapshot: CapabilitySnapshot,
}

impl AsmRegistryContext {
    pub fn new(registry: AsmRegistry) -> Self {
        let snapshot = CapabilitySnapshot::from_registry(&registry);
        Self { registry, snapshot }
    }

    pub fn registry(&self) -> &AsmRegistry {
        &self.registry
    }

    pub fn snapshot(&self) -> &CapabilitySnapshot {
        &self.snapshot
    }

    pub fn set_syntax_aliases(&mut self, choices: &[String]) -> Result<(), String> {
        self.registry.set_syntax_aliases(choices)
    }

    pub fn rebuild_snapshot(&mut self) {
        self.snapshot = CapabilitySnapshot::from_registry(&self.registry);
    }
}

#[doc(hidden)]
pub type AssemblyRegistryContext = AsmRegistryContext;

impl AssemblerSessionConfig {
    pub fn resolve(
        registry: AsmRegistry,
        cpu_override: Option<&str>,
        default_cpu: CpuType,
        max_loop_iterations: u32,
    ) -> Result<Self, CpuResolutionError> {
        let cpu = resolve_target_cpu(&registry, cpu_override, default_cpu)?;
        Ok(Self {
            cpu,
            registry,
            max_loop_iterations,
        })
    }

    pub fn cpu(&self) -> CpuType {
        self.cpu
    }

    pub fn max_loop_iterations(&self) -> u32 {
        self.max_loop_iterations
    }

    pub fn into_parts(self) -> (CpuType, AsmRegistry, u32) {
        (self.cpu, self.registry, self.max_loop_iterations)
    }
}

impl PreparedAssemblySession {
    pub fn root_module_id(&self) -> &str {
        self.root_module_id.as_str()
    }

    pub fn expanded_lines(&self) -> &[String] {
        &self.expanded_lines
    }

    pub fn source_map(&self) -> &SourceMap {
        &self.source_map
    }

    pub fn dependency_files(&self) -> &[PathBuf] {
        &self.dependency_files
    }

    pub fn module_macro_names(&self) -> &HashMap<String, HashMap<String, SymbolVisibility>> {
        &self.module_macro_names
    }

    pub fn module_parameters(&self) -> &types::asm_value::ModuleParameters {
        &self.module_parameters
    }

    pub fn into_parts(self) -> PreparedAssemblySessionParts {
        (
            self.session,
            self.root_module_id,
            self.expanded_lines,
            self.source_map,
            self.dependency_files,
            self.module_macro_names,
            self.module_template_seeds,
            self.module_parameters,
        )
    }
}

impl ResolvedOutputPlan {
    pub fn out_base(&self) -> &str {
        self.out_base.as_str()
    }

    pub fn list_path(&self) -> Option<&str> {
        self.list_path.as_deref()
    }

    pub fn hex_path(&self) -> Option<&str> {
        self.hex_path.as_deref()
    }

    pub fn srec_path(&self) -> Option<&str> {
        self.srec_path.as_deref()
    }

    pub fn hunk_path(&self) -> Option<&str> {
        self.hunk_path.as_ref().map(|(path, _)| path.as_str())
    }

    pub fn effective_fill_byte(&self) -> u8 {
        self.effective_fill_byte
    }

    pub fn dependency_targets(&self) -> Vec<String> {
        let mut targets = Vec::new();
        if let Some(path) = &self.list_path {
            targets.push(path.clone());
        }
        if let Some(path) = &self.hex_path {
            targets.push(path.clone());
        }
        if let Some(path) = &self.srec_path {
            targets.push(path.clone());
        }
        if let Some((path, _)) = &self.hunk_path {
            targets.push(path.clone());
        }
        targets
    }

    pub fn resolve_bin_outputs(
        &self,
        auto_output_range: Option<(u32, u32)>,
    ) -> Result<Vec<ResolvedBinOutput>, String> {
        let bin_count = self.effective_bin_specs.len();
        self.effective_bin_specs
            .iter()
            .enumerate()
            .map(|(index, spec)| {
                let range = spec.range.clone().or_else(|| {
                    auto_output_range.map(|(start, end)| BinRange {
                        start_str: format_addr(start),
                        start,
                        end,
                    })
                });
                let path = resolve_bin_path_checked(
                    &self.out_base,
                    spec.name.as_deref(),
                    range.as_ref(),
                    bin_count,
                    index,
                )?;
                Ok(ResolvedBinOutput { path, range })
            })
            .collect()
    }
}

fn linker_output_targets(
    outputs: &[asm::output::LinkerOutputDirective],
    out_dir: Option<&Path>,
) -> Result<Vec<String>, AsmError> {
    outputs
        .iter()
        .map(|output| {
            resolve_artifact_output_path(&output.path, out_dir)
                .map(|path| path.to_string_lossy().to_string())
        })
        .collect()
}

fn export_sections_targets(
    directives: &[ExportSectionsDirective],
    sections: &HashMap<String, SectionState>,
    out_dir: Option<&Path>,
) -> Result<Vec<String>, AsmError> {
    let mut targets = Vec::new();
    for directive in directives {
        let target_dir = resolve_artifact_output_path(&directive.dir, out_dir)?;
        for (filename, _) in build_export_sections_payloads_with_vm(directive, sections) {
            targets.push(target_dir.join(filename).to_string_lossy().to_string());
        }
    }
    Ok(targets)
}

fn mapfile_targets(
    directives: &[MapFileDirective],
    out_dir: Option<&Path>,
) -> Result<Vec<String>, AsmError> {
    directives
        .iter()
        .map(|directive| {
            resolve_artifact_output_path(&directive.path, out_dir)
                .map(|path| path.to_string_lossy().to_string())
        })
        .collect()
}

pub fn prepare_assembly_session(
    request: AssemblyPreparationRequest<'_>,
) -> Result<PreparedAssemblySession, AsmRunError> {
    prepare_session(request, false, &destination::HostDestinations::default())
        .map(|(prepared, _)| prepared)
}

fn prepare_session(
    mut request: AssemblyPreparationRequest<'_>,
    allow_deferred_discovery: bool,
    reservations: &destination::HostDestinations<'_>,
) -> Result<(PreparedAssemblySession, bool), AsmRunError> {
    if !request.syntax_aliases.is_empty() {
        request
            .registry
            .set_syntax_aliases(request.syntax_aliases)
            .map_err(|message| {
                AsmRunError::new(
                    AsmError::new(AsmErrorKind::Cli, &message, None),
                    Vec::new(),
                    Vec::new(),
                )
            })?;
    }
    let fs_source_provider = FsSourceProvider;
    let source_provider: &dyn SourceProvider =
        request.source_provider.unwrap_or(&fs_source_provider);
    let decode = resolve_target_cpu(&request.registry, request.cpu_override, request.default_cpu)
        .ok()
        .and_then(|cpu| request.registry.source_decoder(cpu));
    let profile = crate::io::ProfileSource {
        provider: source_provider,
        syntax: request.syntax,
        decode,
        reservations,
    };
    let source_provider: &dyn SourceProvider = if decode.is_some() || !reservations.paths.is_empty()
    {
        &profile
    } else {
        source_provider
    };
    let source_load_started_at = Instant::now();
    let (root_lines, root_dependency_files, root_origins) = expand_source_file_with_context(
        request.root_path,
        request.defines,
        request.include_roots,
        request.pp_macro_depth,
        request.syntax,
        source_provider,
    )?;
    phase_profile::record_direct(
        PhaseBucket::PrepareSourceModuleLoading,
        source_load_started_at.elapsed(),
    );
    let root_source = source_graph::PreparedRootSource::new(&root_lines, &root_origins);
    let root_module_id = root_source.module_id(request.root_path)?;
    let module_graph_started_at = Instant::now();
    let mut session = AssemblerSessionConfig::resolve(
        request.registry,
        request.cpu_override,
        request.default_cpu,
        request.max_loop_iterations,
    )
    .map_err(|err| {
        AsmRunError::new(
            AsmError::new(AsmErrorKind::Cli, &err.to_string(), None),
            Vec::new(),
            root_lines.clone(),
        )
    })?;
    let load_graph = |acquired: &asm::engine::AcquiredModuleGraph| {
        source_graph::load_module_graph_contextual(
            request.root_path,
            &root_source,
            source_graph::ModuleSourceOptions {
                defines: request.defines,
                include_roots: request.include_roots,
                module_roots: request.module_paths,
                pp_macro_depth: request.pp_macro_depth,
                syntax: request.syntax,
                source_provider,
            },
            acquired,
            true,
        )
    };
    let mut acquired = asm::engine::AcquiredModuleGraph::default();
    let mut graph = load_graph(&acquired)?;
    const MAX_GRAPH_DISCOVERY_PASSES: usize = 64;
    // A one-shot build can observe generated imports during its first real
    // layout. Prepared sessions must have a complete graph before handoff.
    let may_acquire =
        !graph.module_template_seeds.is_empty() && graph.source_map.binary_reader.is_some();
    let discover_during_layout =
        allow_deferred_discovery && may_acquire && graph.deferred_missing.is_none();
    if may_acquire && !discover_during_layout {
        for attempt in 0..MAX_GRAPH_DISCOVERY_PASSES {
            let registry = std::mem::take(&mut session.registry);
            let mut probe = Assembler::with_cpu_and_registry(session.cpu, registry);
            probe.max_loop_iterations = session.max_loop_iterations;
            probe.root_metadata.root_module_id = Some(root_module_id.clone());
            probe.module_parameters = graph.module_parameters.clone();
            probe.module_template_seeds = graph.module_template_seeds.clone();
            probe.set_source_resources(graph.source_map.clone());
            let observed = probe.probe_acquired_module_graph(&graph.lines);
            session.registry = probe.registry;
            if observed == acquired {
                break;
            }
            if attempt == MAX_GRAPH_DISCOVERY_PASSES - 1 {
                return Err(AsmRunError::new(
                    AsmError::new(
                        AsmErrorKind::Directive,
                        "acquired module graph did not stabilize",
                        None,
                    ),
                    Vec::new(),
                    graph.lines,
                ));
            }
            acquired = observed;
            graph = load_graph(&acquired)?;
        }
    }
    if let Some(error) = graph.deferred_missing.take() {
        return Err(error);
    }
    graph.source_map.acquired_graph_sites = Some(Arc::new(acquired.sites));
    phase_profile::record_direct(
        PhaseBucket::PrepareSourceModuleLoading,
        module_graph_started_at.elapsed(),
    );

    let mut dependency_files: HashSet<PathBuf> = root_dependency_files.into_iter().collect();
    for path in graph.dependency_files {
        dependency_files.insert(path);
    }
    let mut dependency_files: Vec<PathBuf> = dependency_files.into_iter().collect();
    dependency_files.sort();

    Ok((
        PreparedAssemblySession {
            session,
            root_module_id,
            expanded_lines: graph.lines,
            source_map: graph.source_map,
            dependency_files,
            module_macro_names: graph.module_macro_names,
            module_template_seeds: graph.module_template_seeds,
            module_parameters: graph.module_parameters,
        },
        discover_during_layout,
    ))
}

pub fn effective_include_paths_for_root(
    root_path: &Path,
    include_paths: &[PathBuf],
) -> Vec<PathBuf> {
    let mut effective = Vec::new();
    if let Some(parent) = root_path.parent() {
        effective.push(parent.to_path_buf());
    }
    effective.extend_from_slice(include_paths);
    effective
}

fn is_formatter_source_path(path: &Path, asm_exts: &[String], inc_exts: &[String]) -> bool {
    let ext = path.extension().and_then(|s| s.to_str()).unwrap_or("");
    asm_exts
        .iter()
        .chain(inc_exts.iter())
        .any(|allowed| allowed.eq_ignore_ascii_case(ext))
}

pub fn resolve_formatter_module_paths(
    request: FormatterPathResolutionRequest<'_>,
) -> Result<Vec<PathBuf>, AsmRunError> {
    let effective_include_paths =
        effective_include_paths_for_root(request.root_path, request.include_paths);
    let (root_lines, root_dependency_files) = expand_source_file_with_dependencies(
        request.root_path,
        request.defines,
        &effective_include_paths,
        request.pp_macro_depth,
    )?;
    let graph = load_module_graph(
        request.root_path,
        root_lines,
        request.defines,
        &effective_include_paths,
        request.module_paths,
        request.pp_macro_depth,
    )?;

    let mut files = HashSet::new();
    for path in root_dependency_files {
        if is_formatter_source_path(&path, request.asm_exts, request.inc_exts) {
            files.insert(path.canonicalize().unwrap_or(path));
        }
    }
    for path in graph.dependency_files {
        if is_formatter_source_path(&path, request.asm_exts, request.inc_exts) {
            files.insert(path.canonicalize().unwrap_or(path));
        }
    }
    files.insert(
        request
            .root_path
            .canonicalize()
            .unwrap_or_else(|_| request.root_path.to_path_buf()),
    );

    let mut sorted: Vec<PathBuf> = files.into_iter().collect();
    sorted.sort();
    Ok(sorted)
}

pub fn resolve_output_plan(
    request: OutputPlanningRequest<'_>,
) -> Result<ResolvedOutputPlan, AsmRunError> {
    if request.suppress_outputs {
        return Ok(ResolvedOutputPlan {
            out_base: request.input_base.to_string(),
            list_path: None,
            hex_path: None,
            srec_path: None,
            hunk_path: None,
            effective_bin_specs: Vec::new(),
            effective_fill_byte: request.fill_byte,
        });
    }

    let output_config = request.metadata.output_config_for_cpu(request.cpu_name);
    let metadata_output = output_config.name.as_deref();
    let meta_outputs_requested = output_config.list_name.is_some()
        || output_config.hex_name.is_some()
        || !output_config.bin_specs.is_empty();
    let effective_default_outputs = request.default_outputs && !meta_outputs_requested;
    let base_is_resolved = metadata_output.is_some()
        || request.outfile_override.is_some()
        || request.out_dir.is_some()
        || !request.input_base.is_empty();
    if request.pass1_errors == 0 && effective_default_outputs && !base_is_resolved {
        return Err(AsmRunError::new(
            AsmError::new(
                AsmErrorKind::Cli,
                "No outputs selected. Provide .meta.output.name (or -o) or specify output flags",
                None,
            ),
            Vec::new(),
            request.source_lines.to_vec(),
        ));
    }

    let out_base = resolve_output_base(
        request.input_base,
        request.out_dir,
        request.metadata,
        request.cpu_name,
        request.outfile_override,
    );
    let list_path = match request.list_name_override {
        Some(name) => resolve_output_path_checked(&out_base, Some(name.to_string()), "lst"),
        None if effective_default_outputs => {
            resolve_output_path_checked(&out_base, Some(String::new()), "lst")
        }
        None => resolve_output_path_checked(&out_base, output_config.list_name.clone(), "lst"),
    }
    .map_err(|err| {
        AsmRunError::new(
            AsmError::new(AsmErrorKind::Cli, &err, None),
            Vec::new(),
            request.source_lines.to_vec(),
        )
    })?;
    let hex_path = match request.hex_name_override {
        Some(name) => resolve_output_path_checked(&out_base, Some(name.to_string()), "hex"),
        None if effective_default_outputs => {
            resolve_output_path_checked(&out_base, Some(String::new()), "hex")
        }
        None => resolve_output_path_checked(&out_base, output_config.hex_name.clone(), "hex"),
    }
    .map_err(|err| {
        AsmRunError::new(
            AsmError::new(AsmErrorKind::Cli, &err, None),
            Vec::new(),
            request.source_lines.to_vec(),
        )
    })?;
    let srec_path = request
        .srec_name_override
        .map(|name| resolve_output_path_checked(&out_base, Some(name.to_string()), "srec"))
        .transpose()
        .map_err(|err| {
            AsmRunError::new(
                AsmError::new(AsmErrorKind::Cli, &err, None),
                Vec::new(),
                request.source_lines.to_vec(),
            )
        })?
        .flatten();
    let hunk_path = match (
        request.hunk_name_override,
        request.hunk_object_name_override,
    ) {
        (Some(_), Some(_)) => Err("Choose either --hunk or --hunk-object".to_string()),
        (Some(name), None) => {
            resolve_output_path_checked(&out_base, Some(name.to_string()), "hunk")
                .map(|path| path.map(|path| (path, LinkerOutputFormat::Hunk)))
        }
        (None, Some(name)) => {
            object_outputs::cli_path(&out_base, name, request.out_dir).map(|path| {
                Some((
                    path.to_string_lossy().into_owned(),
                    LinkerOutputFormat::HunkObject,
                ))
            })
        }
        (None, None) => Ok(None),
    }
    .map_err(|err| {
        AsmRunError::new(
            AsmError::new(AsmErrorKind::Cli, &err, None),
            Vec::new(),
            request.source_lines.to_vec(),
        )
    })?;
    if request.pass1_errors == 0
        && request.go_addr.is_some()
        && hex_path.is_none()
        && srec_path.is_none()
    {
        return Err(AsmRunError::new(
            AsmError::new(
                AsmErrorKind::Cli,
                "-g/--go requires hex or S-record output (-x/--hex, -s/--srec, or output metadata)",
                None,
            ),
            Vec::new(),
            request.source_lines.to_vec(),
        ));
    }

    let effective_bin_specs = if request.bin_specs_override.is_empty() {
        output_config.bin_specs
    } else {
        request.bin_specs_override.to_vec()
    };
    if request.fill_byte_set && effective_bin_specs.is_empty() {
        return Err(AsmRunError::new(
            AsmError::new(
                AsmErrorKind::Cli,
                "-f/--fill requires binary output (-b/--bin or output metadata)",
                None,
            ),
            Vec::new(),
            request.source_lines.to_vec(),
        ));
    }
    let effective_fill_byte = if request.fill_byte_set {
        request.fill_byte
    } else {
        output_config.fill_byte.unwrap_or(request.fill_byte)
    };

    Ok(ResolvedOutputPlan {
        out_base,
        list_path,
        hex_path,
        srec_path,
        hunk_path,
        effective_bin_specs,
        effective_fill_byte,
    })
}

// This audit covers VM bridge callbacks, not the independent Rust execution route.
fn install_target_callback_audit(
    execution_mode: ExecutionMode,
) -> Result<Option<types::target_callbacks::Session>, AsmRunError> {
    let Some(value) = std::env::var_os("OPFORGE_TARGET_CALLBACKS") else {
        return Ok(None);
    };
    let install = || -> Result<_, String> {
        let mode = types::target_callbacks::Mode::parse(&value.to_string_lossy())?;
        if !cfg!(feature = "vm-runtime-only") || execution_mode != ExecutionMode::Vm {
            return Err(
                "target callback audit requires a vm-runtime-only build and VM execution".into(),
            );
        }
        let mut session = types::target_callbacks::install(mode);
        session.emit_on_drop = true;
        Ok(Some(session))
    };
    install().map_err(|message| {
        AsmRunError::new(
            AsmError::new(AsmErrorKind::Cli, &message, None),
            Vec::new(),
            Vec::new(),
        )
    })
}

pub fn run_assembly(request: AssemblyExecutionRequest<'_>) -> Result<AsmRunReport, AsmRunError> {
    let _target_callbacks = install_target_callback_audit(request.execution_mode)?;
    let _phase_profile = phase_profile::install_for_current_thread_if_enabled();
    let assembly_started_at = Instant::now();
    let result = archive_build::run(request);
    phase_profile::record_direct(PhaseBucket::AssemblyTotal, assembly_started_at.elapsed());
    phase_profile::emit_summary_if_active();
    result
}

fn run_assembly_once(
    request: AssemblyExecutionRequest<'_>,
    archive: Option<&mut archive_build::Attempt<'_>>,
) -> Result<AsmRunReport, AsmRunError> {
    // A caller-supplied provider may be stateful. Preserve its read sequence.
    run_assembly_attempt(request, archive, request.source_provider.is_none())
}

fn run_assembly_attempt(
    request: AssemblyExecutionRequest<'_>,
    archive: Option<&mut archive_build::Attempt<'_>>,
    allow_deferred_discovery: bool,
) -> Result<AsmRunReport, AsmRunError> {
    let fs_output_sink = FsOutputSink;
    let output_sink: &dyn OutputSink = request.output_sink.unwrap_or(&fs_output_sink);
    let effective_include_paths =
        effective_include_paths_for_root(request.root_path, request.include_paths);
    let reservations = destination::HostDestinations {
        paths: output_sink.reserved_paths(),
        ..Default::default()
    };
    let preparation = prepare_session(
        AssemblyPreparationRequest {
            root_path: request.root_path,
            defines: request.defines,
            include_roots: &effective_include_paths,
            module_paths: request.module_paths,
            syntax: request.syntax,
            syntax_aliases: request.syntax_aliases,
            pp_macro_depth: request.pp_macro_depth,
            registry: build_default_asm_registry(),
            cpu_override: request.cpu_override,
            default_cpu: request.default_cpu,
            max_loop_iterations: request.max_loop_iterations,
            source_provider: request.source_provider,
        },
        allow_deferred_discovery,
        &reservations,
    );
    // Failed preprocessing has no output plan. Protect the CLI name that can
    // already be derived without source metadata from being used as a report.
    if preparation.is_err() && !reservations.paths.is_empty() {
        let base = request.outfile_override.unwrap_or(request.input_base);
        if let Some(path) = request
            .hunk_object_name_override
            .and_then(|name| object_outputs::cli_path(base, name, request.out_dir).ok())
        {
            let _ = reservations.check(&path);
        }
    }
    if let Some(path) = reservations.conflict.get() {
        return Err(AsmRunError::new(
            AsmError::new(
                AsmErrorKind::OutputConflict,
                "CLI destination conflicts with an input or another output",
                path.to_str(),
            ),
            Vec::new(),
            Vec::new(),
        ));
    }
    let (prepared, discover_during_layout) = preparation?;
    let (
        session,
        root_module_id,
        prepared_lines,
        source_map,
        dependency_files,
        module_macro_names,
        module_template_seeds,
        module_parameters,
    ) = prepared.into_parts();
    let expanded_lines = Arc::new(prepared_lines);
    let (cpu, registry, max_loop_iterations) = session.into_parts();
    run_assembly_with_prepared(
        PreparedAssemblyRuntime {
            discover_during_layout,
            cpu,
            registry,
            max_loop_iterations,
            opasm_package_path: request.opasm_package_path.map(Path::to_path_buf),
            root_module_id,
            expanded_lines,
            source_map,
            dependency_files,
            module_macro_names,
            module_template_seeds,
            module_parameters,
        },
        output_sink,
        request,
        None,
        archive,
    )
}

pub fn run_prepared_assembly(
    request: PreparedAssemblyExecutionRequest<'_>,
) -> Result<AsmRunReport, AsmRunError> {
    let _target_callbacks = install_target_callback_audit(request.execution_mode)?;
    let _phase_profile = phase_profile::install_for_current_thread_if_enabled();
    let assembly_started_at = Instant::now();
    let fs_output_sink = FsOutputSink;
    let output_sink: &dyn OutputSink = request.output_sink.unwrap_or(&fs_output_sink);
    let mut registry_guard = request.registry.lock().expect("prepared registry lock");
    let prepared_registry = std::mem::replace(&mut *registry_guard, AsmRegistry::new());
    let syntax = request.source_map.default_syntax;
    let result = run_assembly_with_prepared(
        PreparedAssemblyRuntime {
            discover_during_layout: false,
            cpu: request.cpu,
            registry: prepared_registry,
            max_loop_iterations: request.max_loop_iterations,
            opasm_package_path: request.opasm_package_path.map(Path::to_path_buf),
            root_module_id: request.root_module_id,
            expanded_lines: Arc::new(request.prepared_lines),
            source_map: request.source_map,
            dependency_files: request.dependency_files,
            module_macro_names: request.module_macro_names,
            module_template_seeds: request.module_template_seeds,
            module_parameters: request.module_parameters,
        },
        output_sink,
        AssemblyExecutionRequest {
            root_path: Path::new(request.input_base),
            input_base: request.input_base,
            defines: &[],
            include_paths: &[],
            module_paths: &[],
            syntax,
            syntax_aliases: &[], // The prepared registry already owns the resolved choices.
            pp_macro_depth: 0,
            cpu_override: None,
            default_cpu: request.cpu,
            max_loop_iterations: request.max_loop_iterations,
            opasm_package_path: request.opasm_package_path,
            out_dir: request.out_dir,
            debug_conditionals: request.debug_conditionals,
            tab_size: request.tab_size,
            output_format: request.output_format,
            go_addr: request.go_addr,
            bin_specs: request.bin_specs,
            fill_byte: request.fill_byte,
            fill_byte_set: request.fill_byte_set,
            default_outputs: request.default_outputs,
            labels_file: request.labels_file,
            label_output_format: request.label_output_format,
            dependency_output: request.dependency_output,
            outfile_override: request.outfile_override,
            list_name_override: request.list_name_override,
            hex_name_override: request.hex_name_override,
            srec_name_override: request.srec_name_override,
            hunk_name_override: request.hunk_name_override,
            hunk_object_name_override: request.hunk_object_name_override,
            header_title: request.header_title,
            output_sink: request.output_sink,
            source_provider: None,
            execution_mode: request.execution_mode,
            collect_runtime_traces: request.collect_runtime_traces,
            suppress_outputs: request.suppress_outputs,
        },
        Some(&mut *registry_guard),
        None,
    );
    phase_profile::record_direct(PhaseBucket::AssemblyTotal, assembly_started_at.elapsed());
    phase_profile::emit_summary_if_active();
    result
}

// Scope scaffolding participates in execution and convergence, but it has no
// user listing row. Adjust only the presentation copy of the pass statistics.
fn listing_counts(
    counts: &types::assembler::PassCounts,
    source_map: &SourceMap,
) -> types::assembler::PassCounts {
    let generated = source_map
        .origins()
        .iter()
        .filter(|origin| origin.is_generated())
        .count();
    types::assembler::PassCounts {
        lines: counts
            .lines
            .saturating_sub(u32::try_from(generated).unwrap_or(u32::MAX)),
        ..*counts
    }
}

fn run_assembly_with_prepared(
    runtime: PreparedAssemblyRuntime,
    output_sink: &dyn OutputSink,
    request: AssemblyExecutionRequest<'_>,
    registry_slot: Option<&mut AsmRegistry>,
    mut archive: Option<&mut archive_build::Attempt<'_>>,
) -> Result<AsmRunReport, AsmRunError> {
    let PreparedAssemblyRuntime {
        discover_during_layout,
        cpu,
        registry,
        max_loop_iterations,
        opasm_package_path,
        root_module_id,
        expanded_lines,
        source_map,
        dependency_files,
        module_macro_names,
        module_template_seeds,
        module_parameters,
    } = runtime;
    // Reports expose physical root text; execution retains the expanded stream.
    let report_lines = Arc::new(
        source_map
            .root_file
            .as_ref()
            .and_then(|file| source_map.source_files.get(file))
            .cloned()
            .unwrap_or_else(|| {
                expanded_lines
                    .iter()
                    .enumerate()
                    .filter(|(index, _)| {
                        !source_map
                            .origins()
                            .get(*index)
                            .is_some_and(|origin| origin.is_generated())
                    })
                    .map(|(_, line)| line.clone())
                    .collect()
            }),
    );
    let mut assembler = AssemblerExecutionGuard::new(
        Assembler::with_cpu_and_registry(cpu, registry),
        registry_slot,
    );
    assembler.set_runtime_line_router(Some(make_runtime_line_router(request.execution_mode)));
    assembler.set_collect_runtime_traces(request.collect_runtime_traces);
    assembler.max_loop_iterations = max_loop_iterations;
    assembler.opasm_package_path = opasm_package_path;
    if request.cpu_override.is_some() {
        assembler
            .validate_initial_family_package()
            .map_err(|message| {
                AsmRunError::new(
                    AsmError::new(AsmErrorKind::Directive, &message, None),
                    Vec::new(),
                    report_lines.clone(),
                )
            })?;
    }
    assembler.root_metadata.root_module_id = Some(root_module_id);
    assembler.module_macro_names = module_macro_names;
    assembler.module_template_seeds = module_template_seeds;
    assembler.module_parameters = module_parameters;
    let cli_object = request.hunk_object_name_override.is_some();
    assembler
        .set_implicit_hunk_output_requested(request.hunk_name_override.is_some() || cli_object);
    let remap_diags = |assembler: &mut Assembler| {
        let mut diagnostics = assembler.take_diagnostics();
        if diagnostics.is_empty() {
            return diagnostics;
        }
        if let Some(map) = assembler.acquired_source_map() {
            remap_diagnostics_with_source_map(&mut diagnostics, &map);
        } else {
            remap_diagnostics_with_source_map(&mut diagnostics, &source_map);
        }
        diagnostics
    };

    assembler.clear_diagnostics();
    assembler.set_source_resources(source_map.clone());
    let pass1 = assembler.layout_for_emission(&expanded_lines, discover_during_layout);
    // Refusals remain fatal even if candidate selection or parser recovery consumed
    // the immediate error. Check before opening any output files.
    types::target_callbacks::check().map_err(|message| {
        AsmRunError::new(
            AsmError::new(AsmErrorKind::Instruction, &message, None),
            remap_diags(&mut assembler),
            report_lines.clone(),
        )
    })?;
    let Some(pass1) = pass1 else {
        // No output has been opened. Only this first attempt can defer.
        drop(assembler);
        return run_assembly_attempt(request, archive, false);
    };
    if let Some(attempt) = archive.as_deref_mut() {
        if let Some(missing) = assembler.take_archive_build_request() {
            attempt.missing = Some(missing);
            return Err(AsmRunError::new(
                AsmError::new(
                    AsmErrorKind::Io,
                    "Static archive must be built before assembly",
                    None,
                ),
                remap_diags(&mut assembler),
                report_lines.clone(),
            ));
        }
    }
    let output_plan = resolve_output_plan(OutputPlanningRequest {
        input_base: request.input_base,
        source_lines: &report_lines,
        out_dir: request.out_dir,
        metadata: &assembler.root_metadata,
        cpu_name: assembler.cpu().as_str(),
        outfile_override: request.outfile_override,
        list_name_override: request.list_name_override,
        hex_name_override: request.hex_name_override,
        srec_name_override: request.srec_name_override,
        hunk_name_override: request.hunk_name_override,
        hunk_object_name_override: request.hunk_object_name_override,
        bin_specs_override: request.bin_specs,
        fill_byte: request.fill_byte,
        fill_byte_set: request.fill_byte_set,
        default_outputs: request.default_outputs,
        go_addr: request.go_addr,
        pass1_errors: pass1.errors,
        suppress_outputs: request.suppress_outputs,
    })?;
    let mut dependency_targets = output_plan.dependency_targets();
    let building_archive = archive
        .as_ref()
        .is_some_and(|attempt| attempt.producer.is_some());
    let requested_outputs = &assembler.root_metadata.linker_outputs;
    let has_flat_output = output_plan.hex_path().is_some()
        || output_plan.srec_path().is_some()
        || !output_plan.effective_bin_specs.is_empty()
        || !assembler.root_metadata.export_sections.is_empty();
    let has_object = cli_object
        || requested_outputs
            .iter()
            .any(|output| output.format() == Some(LinkerOutputFormat::HunkObject));
    if (has_object || !output_sink.reserved_paths().is_empty()) && !request.suppress_outputs {
        if let Err(error) = object_outputs::check_destinations(
            &request,
            &output_plan,
            &assembler,
            &dependency_files,
        ) {
            return Err(AsmRunError::new(
                error,
                remap_diags(&mut assembler),
                report_lines.clone(),
            ));
        }
    }
    if !assembler.root_metadata.object_imports.is_empty()
        && (!has_object
            || has_flat_output
            || request.hunk_name_override.is_some()
            || requested_outputs
                .iter()
                .any(|out| out.format() != Some(LinkerOutputFormat::HunkObject)))
    {
        return Err(AsmRunError::new(
            AsmError::new(
                AsmErrorKind::Directive,
                ".extern requires exclusively Hunk object output",
                None,
            ),
            remap_diags(&mut assembler),
            report_lines.clone(),
        ));
    }
    if !assembler.root_metadata.object_exports.is_empty()
        && !has_object
        && !request.suppress_outputs
        && (has_flat_output || output_plan.hunk_path().is_some() || !requested_outputs.is_empty())
    {
        return Err(AsmRunError::new(
            AsmError::new(
                AsmErrorKind::Directive,
                ".export requires Hunk object output (--hunk-object [FILE] or format=hunk-object)",
                None,
            ),
            remap_diags(&mut assembler),
            report_lines.clone(),
        ));
    }
    if !assembler.root_metadata.hunk_libraries.is_empty()
        && (!request.suppress_outputs || building_archive || cli_object)
        && (has_flat_output
            || cli_object
            || requested_outputs
                .iter()
                .any(|output| !BUILTIN_OUTPUTS.requirements(output).external_libraries)
            || (requested_outputs.is_empty() && output_plan.hunk_path().is_none()))
    {
        return Err(AsmRunError::new(
            AsmError::new(
                AsmErrorKind::Directive,
                ".linklib requires Hunk executable output",
                None,
            ),
            remap_diags(&mut assembler),
            report_lines.clone(),
        ));
    }

    if cli_object
        && pass1.errors == 0
        && !assembler
            .sections()
            .contains_key(vm::output_model::IMPLICIT_HUNK_CODE_SECTION_NAME)
    {
        return Err(AsmRunError::new(
            AsmError::new(
                AsmErrorKind::Cli,
                "--hunk-object requires implicit CODE; for explicit .section declarations use .output \"file.o\",format=hunk-object,sections=NAME",
                None,
            ),
            remap_diags(&mut assembler),
            report_lines.clone(),
        ));
    }

    let listing_requested = output_plan.list_path().is_some();
    let list_output: Box<dyn Write> = if let Some(path) = output_plan.list_path() {
        ensure_parent_dir(output_sink, Path::new(path))
            .map_err(|err| AsmRunError::new(err, Vec::new(), Vec::new()))?;
        output_sink.create_file(Path::new(path)).map_err(|_| {
            AsmRunError::new(
                AsmError::new(AsmErrorKind::Io, "Error opening file for write", Some(path)),
                Vec::new(),
                Vec::new(),
            )
        })?
    } else {
        Box::new(std::io::sink())
    };
    let mut list_output = BufWriter::new(list_output);
    let pass2;
    {
        let mut listing = if listing_requested {
            ListingWriter::new_with_options(
                &mut list_output,
                request.debug_conditionals,
                request.tab_size,
            )
        } else {
            ListingWriter::disabled_with_options(
                &mut list_output,
                request.debug_conditionals,
                request.tab_size,
            )
        };
        let listing_header_started_at = Instant::now();
        if let Err(err) = listing.header(request.header_title) {
            let traces = assembler.runtime_processing_traces().to_vec();
            return Err(AsmRunError::new_with_traces(
                AsmError::new(AsmErrorKind::Io, &err.to_string(), None),
                assembler.take_diagnostics(),
                report_lines.clone(),
                traces,
            ));
        }
        phase_profile::record_direct(
            PhaseBucket::Pass2ListingGeneration,
            listing_header_started_at.elapsed(),
        );
        pass2 = match assembler.pass2(&expanded_lines, &mut listing) {
            Ok(counts) => counts,
            Err(err) => {
                let traces = assembler.runtime_processing_traces().to_vec();
                return Err(AsmRunError::new_with_traces(
                    AsmError::new(AsmErrorKind::Io, &err.to_string(), None),
                    remap_diags(&mut assembler),
                    report_lines.clone(),
                    traces,
                ));
            }
        };
        types::target_callbacks::check().map_err(|message| {
            AsmRunError::new(
                AsmError::new(AsmErrorKind::Instruction, &message, None),
                remap_diags(&mut assembler),
                report_lines.clone(),
            )
        })?;
        let entries = if listing_requested {
            assembler.listing_output_entries()
        } else {
            // Keep image errors ahead of source and output errors. A disabled
            // footer needs no address/byte pairs, even for placed sections.
            assembler.image().check_readable().map(|()| Vec::new())
        };
        let generated_output = entries.map_err(|err| {
            let traces = assembler.runtime_processing_traces().to_vec();
            AsmRunError::new_with_traces(
                AsmError::new(AsmErrorKind::Io, &err.to_string(), None),
                remap_diags(&mut assembler),
                report_lines.clone(),
                traces,
            )
        })?;
        let listing_footer_started_at = Instant::now();
        if let Err(err) = listing.footer_with_generated_output(
            &listing_counts(&pass2, &source_map),
            assembler.symbols(),
            assembler.image().num_entries(),
            &generated_output,
        ) {
            let traces = assembler.runtime_processing_traces().to_vec();
            return Err(AsmRunError::new_with_traces(
                AsmError::new(AsmErrorKind::Io, &err.to_string(), None),
                remap_diags(&mut assembler),
                report_lines.clone(),
                traces,
            ));
        }
        phase_profile::record_direct(
            PhaseBucket::Pass2ListingGeneration,
            listing_footer_started_at.elapsed(),
        );
    }
    list_output.flush().map_err(|err| {
        AsmRunError::new_with_traces(
            AsmError::new(AsmErrorKind::Io, &err.to_string(), None),
            remap_diags(&mut assembler),
            report_lines.clone(),
            assembler.runtime_processing_traces().to_vec(),
        )
    })?;

    let had_source_errors = pass1.errors > 0 || pass2.errors > 0;

    if had_source_errors {
        let traces = assembler.runtime_processing_traces().to_vec();
        return Err(AsmRunError::new_with_traces(
            AsmError::new(AsmErrorKind::Assembler, "Errors detected in source.", None),
            remap_diags(&mut assembler),
            report_lines.clone(),
            traces,
        ));
    }

    if has_object {
        object_outputs::check_exports(&request, &assembler).map_err(|err| {
            AsmRunError::new(err, remap_diags(&mut assembler), report_lines.clone())
        })?;
    }

    if let Some(dependency) = archive.and_then(|attempt| attempt.producer) {
        archive_build::publish(
            dependency,
            &assembler.root_metadata.linker_outputs,
            assembler.sections(),
            request.out_dir,
        )
        .map_err(|error| {
            AsmRunError::new(error, remap_diags(&mut assembler), report_lines.clone())
        })?;
    }

    // Capture everything that still depends on acquired sources before
    // allocating output payloads alongside the assembled image or sections.
    let mut diagnostics = remap_diags(&mut assembler);
    let mut dependency_files = dependency_files;
    dependency_files.extend(assembler.binary_resource_dependencies());
    dependency_files.sort();
    dependency_files.dedup();
    assembler.release_source_resources();
    drop((expanded_lines, source_map));

    let mut output_error = |err| {
        AsmRunError::new_with_traces(
            err,
            std::mem::take(&mut diagnostics),
            report_lines.clone(),
            assembler.runtime_processing_traces().to_vec(),
        )
    };
    if let Some(path) = output_plan.hex_path() {
        emit_image_output(output_sink, path, || {
            build_hex_payload_with_vm(assembler.image(), request.go_addr).map(Some)
        })
        .map_err(&mut output_error)?;
    }

    if let Some(path) = output_plan.srec_path() {
        emit_image_output(output_sink, path, || {
            build_srec_payload_with_vm(assembler.image(), request.go_addr).map(Some)
        })
        .map_err(&mut output_error)?;
    }

    let auto_output_range = assembler
        .image()
        .output_range()
        .map_err(output_io_error)
        .map_err(&mut output_error)?;
    let bins = output_plan
        .resolve_bin_outputs(auto_output_range)
        .map_err(|err| output_error(AsmError::new(AsmErrorKind::Cli, &err, None)))?;
    for bin_output in bins {
        dependency_targets.push(bin_output.path.clone());
        emit_image_output(output_sink, &bin_output.path, || {
            let Some(range) = bin_output.range else {
                return Ok(None);
            };
            build_bin_payload_with_vm(
                assembler.image(),
                range.start,
                range.end,
                output_plan.effective_fill_byte(),
            )
            .map(Some)
        })
        .map_err(&mut output_error)?;
    }

    if let Some(path) = request.labels_file {
        dependency_targets.push(path.to_string_lossy().to_string());
    }
    dependency_targets.extend(
        linker_output_targets(&assembler.root_metadata.linker_outputs, request.out_dir)
            .map_err(&mut output_error)?,
    );
    dependency_targets.extend(
        export_sections_targets(
            &assembler.root_metadata.export_sections,
            assembler.sections(),
            request.out_dir,
        )
        .map_err(&mut output_error)?,
    );
    dependency_targets.extend(
        mapfile_targets(&assembler.root_metadata.mapfiles, request.out_dir)
            .map_err(&mut output_error)?,
    );

    if request.suppress_outputs && !building_archive {
        let object = request
            .hunk_object_name_override
            .map(|path| synthetic_hunk_output(path, LinkerOutputFormat::HunkObject, &assembler));
        let validation = assembler
            .root_metadata
            .linker_outputs
            .iter()
            .chain(object.iter())
            .try_for_each(|output| {
                BUILTIN_OUTPUTS
                    .plan(output)
                    .and_then(|plan| {
                        plan.check(OutputView {
                            sections: assembler.sections(),
                            libraries: &assembler.root_metadata.hunk_libraries,
                        })
                    })
                    .map_err(|err| {
                        AsmError::new(AsmErrorKind::Directive, err.message(), err.subject())
                    })
            });
        if let Err(err) = validation {
            let line = report_lines.len().saturating_add(1) as u32;
            diagnostics.push(
                Diagnostic::new(line, Severity::Error, err.clone())
                    .with_file(Some(request.root_path.to_string_lossy().into_owned())),
            );
            return Err(AsmRunError::new_with_traces(
                err,
                diagnostics,
                report_lines.clone(),
                assembler.runtime_processing_traces().to_vec(),
            ));
        }
    }

    if !request.suppress_outputs {
        let output_started_at = Instant::now();
        emit_linked_outputs(
            &assembler.root_metadata.linker_outputs,
            assembler.sections(),
            request.out_dir,
            output_sink,
            &assembler.root_metadata.hunk_libraries,
        )
        .map_err(&mut output_error)?;
        if let Some((path, format)) = &output_plan.hunk_path {
            let output = synthetic_hunk_output(path, *format, &assembler);
            emit_linked_outputs(
                std::slice::from_ref(&output),
                assembler.sections(),
                None,
                output_sink,
                &assembler.root_metadata.hunk_libraries,
            )
            .map_err(&mut output_error)?;
        }
        emit_export_sections(
            &assembler.root_metadata.export_sections,
            assembler.sections(),
            request.out_dir,
            output_sink,
        )
        .map_err(&mut output_error)?;
        emit_mapfiles(
            &assembler.root_metadata.mapfiles,
            assembler.regions(),
            assembler.sections(),
            assembler.symbols(),
            request.out_dir,
            output_sink,
        )
        .map_err(output_error)?;

        if let Some(path) = request.labels_file {
            emit_labels_file(
                path,
                request.label_output_format,
                request.output_format,
                assembler.symbols(),
                report_lines.clone(),
                output_sink,
            )?;
        }

        if let Some(policy) = request.dependency_output {
            emit_dependency_file(
                policy,
                request.output_format,
                &dependency_targets,
                dependency_files.clone(),
                report_lines.clone(),
                output_sink,
            )?;
        }
        phase_profile::record_direct(PhaseBucket::PostOutputEmission, output_started_at.elapsed());
    }

    Ok(AsmRunReport::new(
        diagnostics,
        report_lines,
        assembler.runtime_processing_traces().to_vec(),
    )
    .with_lockstep_report(assembler.runtime_lockstep_report().clone())
    .with_assembly_metadata(
        std::mem::take(&mut assembler.symbols).into_entries(),
        dependency_files,
    ))
}

pub fn remap_diagnostics_with_source_map(diagnostics: &mut [Diagnostic], source_map: &SourceMap) {
    for diagnostic in diagnostics {
        remap_primary_diagnostic_span(diagnostic, source_map);
        if let Some(source) = diagnostic
            .file
            .as_ref()
            // Root context comes from the report. The graph stores its key
            // with stable separators, but origins keep the provider spelling.
            .filter(|file| {
                source_map.root_file.as_ref().is_none_or(|root| {
                    root != *file && *root != types::path_display::stable_path_text(file)
                })
            })
            .and_then(|file| source_map.source_files.get(file))
            .and_then(|lines| {
                diagnostic
                    .line
                    .checked_sub(1)
                    .and_then(|line| lines.get(line as usize))
            })
        {
            diagnostic.source = Some(source.clone());
        }
        for span in &mut diagnostic.related_spans {
            remap_span_line_file(&mut span.file, &mut span.line, source_map);
        }
        for fixit in &mut diagnostic.fixits {
            remap_span_line_file(&mut fixit.file, &mut fixit.line, source_map);
        }
    }
}

pub fn warnings_as_errors(reports: &[AsmRunReport]) -> Option<AsmRunError> {
    let mut warning_diags = Vec::new();
    let mut source_lines = Vec::new();
    for report in reports {
        if source_lines.is_empty() {
            source_lines = report.source_lines().to_vec();
        }
        for diag in report.diagnostics() {
            if diag.severity == Severity::Warning {
                let mut warning = diag.clone();
                warning.severity = Severity::Error;
                warning_diags.push(warning);
            }
        }
    }
    if warning_diags.is_empty() {
        return None;
    }
    Some(AsmRunError::new(
        AsmError::new(
            AsmErrorKind::Assembler,
            "Warnings treated as errors (-Werror)",
            None,
        ),
        warning_diags,
        source_lines,
    ))
}

fn remap_primary_diagnostic_span(diagnostic: &mut Diagnostic, source_map: &SourceMap) {
    remap_span_line_file(&mut diagnostic.file, &mut diagnostic.line, source_map);
}

fn remap_span_line_file(file: &mut Option<String>, line: &mut u32, source_map: &SourceMap) {
    if file.is_some() || *line == 0 {
        return;
    }
    if let Some(origin) = source_map.origin_for_line(*line) {
        if let Some(origin_file) = &origin.file {
            *file = Some(origin_file.clone());
        }
        *line = origin.line;
    }
}

#[derive(Debug, Clone, Default)]
pub struct CpuCapabilityView {
    pub family_id: String,
    pub dialect_id: String,
    pub mnemonics: Vec<String>,
    pub registers: Vec<String>,
    pub runtime_directives: Vec<String>,
    pub mnemonic_owner: HashMap<String, String>,
}

#[derive(Debug, Clone, Default)]
pub struct CapabilitySnapshot {
    pub cpu_name_aliases: Vec<String>,
    pub family_ids: Vec<String>,
    pub cpu_ids: Vec<String>,
    pub dialect_ids: Vec<String>,
    pub directive_keywords: Vec<String>,
    pub cpu_views: HashMap<String, CpuCapabilityView>,
}

impl CapabilitySnapshot {
    pub fn from_registry(registry: &AsmRegistry) -> Self {
        let cpu_name_aliases = registry.cpu_name_list();
        let family_ids = registry
            .family_ids()
            .into_iter()
            .map(|f| f.as_str().to_string())
            .collect();
        let cpu_ids = registry
            .cpu_ids()
            .into_iter()
            .map(|c| c.as_str().to_string())
            .collect();

        let mut dialect_ids = HashSet::new();
        for family in registry.family_ids() {
            for dialect in registry.dialect_ids_for_family(family) {
                dialect_ids.insert(dialect);
            }
        }
        let dialect_ids = {
            let mut items: Vec<String> = dialect_ids.into_iter().collect();
            items.sort();
            items
        };

        let mut snapshot = Self {
            cpu_name_aliases,
            family_ids,
            cpu_ids,
            dialect_ids,
            ..Self::default()
        };

        for cpu in registry.cpu_ids() {
            let cpu_key = cpu.as_str().to_string();
            if let Some(view) = cpu_capability_view(registry, cpu) {
                snapshot.cpu_views.insert(cpu_key, view);
            }
        }

        snapshot.directive_keywords = collect_global_directives(&snapshot.cpu_views);
        snapshot
    }

    pub fn view_for_cpu(&self, cpu: CpuType) -> Option<&CpuCapabilityView> {
        self.cpu_views.get(cpu.as_str())
    }
}

pub fn scan_cpu_transitions(lines: &[String], registry: &AsmRegistry) -> Vec<(u32, CpuType)> {
    let mut out = Vec::new();
    for (idx, line) in lines.iter().enumerate() {
        let line_num = (idx + 1) as u32;
        let Some(name) = parse_cpu_directive_name(line) else {
            continue;
        };
        if let Some(cpu) = registry.resolve_cpu_name(&name) {
            out.push((line_num, cpu));
        }
    }
    out
}

pub fn resolve_cpu_for_line(
    line: u32,
    transitions: &[(u32, CpuType)],
    workspace_default_cpu: Option<CpuType>,
) -> CpuType {
    let mut selected = None;
    for (transition_line, cpu) in transitions {
        if *transition_line <= line {
            selected = Some(*cpu);
        } else {
            break;
        }
    }
    selected.or(workspace_default_cpu).unwrap_or(DEFAULT_CPU)
}

fn canonical_m68k_cpu_name(cpu: &str) -> Option<&'static str> {
    let lower = cpu.to_ascii_lowercase();
    let canonical = if let Some(rest) = lower.strip_prefix("mc") {
        rest
    } else if let Some(rest) = lower.strip_prefix('m') {
        rest
    } else {
        lower.as_str()
    };

    match canonical {
        "68000" => Some("68000"),
        "68010" => Some("68010"),
        "68020" => Some("68020"),
        "68030" => Some("68030"),
        "68040" => Some("68040"),
        "68080" => Some("68080"),
        _ => None,
    }
}

type M68kCpuScope = (
    &'static [&'static str],
    &'static [&'static str],
    &'static [&'static str],
    &'static str,
);

fn m68k_cpu_scope(cpu: &str) -> Option<M68kCpuScope> {
    match canonical_m68k_cpu_name(cpu)? {
        "68000" => Some((&["none"], &["none"], &[], "baseline-integer")),
        "68010" => Some((
            &["none"],
            &["none"],
            &[],
            "baseline-integer-plus-68010-delta",
        )),
        "68020" => Some((
            &["none"],
            &["none", "68881", "68882"],
            &[],
            "full-extension-addressing",
        )),
        "68030" => Some((
            &["pflush"],
            &["none", "68881", "68882"],
            &[],
            "full-extension-addressing",
        )),
        "68040" => Some((
            &["movec-registers", "pflush"],
            &["none", "68040"],
            &[],
            "full-extension-addressing,move16",
        )),
        "68080" => Some((
            &["movec-registers", "pflush"],
            &["none", "68080"],
            &["apollo", "ammx", "fpu68080"],
            "full-extension-addressing,move16,68080-full-extension-contract",
        )),
        _ => None,
    }
}

fn cpu_support_json_entry(registry: &AsmRegistry, cpu: CpuType) -> serde_json::Value {
    let family = registry
        .cpu_family_id(cpu)
        .map(|id| id.as_str().to_string());
    let default_dialect = registry.cpu_default_dialect(cpu).map(str::to_string);
    let runtime_directives = registry.cpu_runtime_directive_ids(cpu);
    let (mmu_surface, fpu_targets, extension_surfaces, scope_note) =
        match m68k_cpu_scope(cpu.as_str()) {
            Some((mmu_surface, fpu_targets, extension_surfaces, scope_note)) => (
                mmu_surface
                    .iter()
                    .map(|value| (*value).to_string())
                    .collect::<Vec<_>>(),
                fpu_targets
                    .iter()
                    .map(|value| (*value).to_string())
                    .collect::<Vec<_>>(),
                extension_surfaces
                    .iter()
                    .map(|value| (*value).to_string())
                    .collect::<Vec<_>>(),
                Some(scope_note.to_string()),
            ),
            None => (Vec::new(), Vec::new(), Vec::new(), None),
        };

    json!({
        "cpu": cpu.as_str(),
        "family": family,
        "default_dialect": default_dialect,
        "runtime_directives": runtime_directives,
        "mmu_surface": mmu_surface,
        "fpu_targets": fpu_targets,
        "extension_surfaces": extension_surfaces,
        "scope_note": scope_note,
    })
}

pub fn parse_cpu_directive_name(line: &str) -> Option<String> {
    let trimmed = line.trim_start();
    if !trimmed.to_ascii_lowercase().starts_with(".cpu") {
        return None;
    }
    let rest = trimmed.get(4..)?.trim_start();
    if rest.is_empty() {
        return None;
    }
    let token = rest
        .split(|ch: char| ch.is_whitespace() || ch == ';' || ch == ',')
        .next()
        .unwrap_or_default()
        .trim_matches('"')
        .trim_matches('\'');
    if token.is_empty() {
        None
    } else {
        Some(token.to_string())
    }
}

pub fn cpusupport_report(registry: &AsmRegistry) -> String {
    let mut lines = vec!["opforge-cpusupport-v1".to_string()];
    let mut cpu_ids = registry.cpu_ids();
    cpu_ids.sort_by_key(|cpu| cpu.as_str());

    for cpu in cpu_ids {
        let family = registry
            .cpu_family_id(cpu)
            .map(|id| id.as_str().to_string())
            .unwrap_or_else(|| "unknown".to_string());
        let dialect = registry.cpu_default_dialect(cpu).unwrap_or("none");
        let runtime_directives = registry.cpu_runtime_directive_ids(cpu).join(",");
        let (mmu_surface, fpu_targets, extension_surfaces, scope_note) =
            match m68k_cpu_scope(cpu.as_str()) {
                Some((mmu_surface, fpu_targets, extension_surfaces, scope_note)) => (
                    mmu_surface.join(","),
                    fpu_targets.join(","),
                    extension_surfaces.join(","),
                    scope_note,
                ),
                None => (String::new(), String::new(), String::new(), ""),
            };
        lines.push(format!(
            "cpu={};family={};default_dialect={};runtime_directives={};mmu_surface={};fpu_targets={};extension_surfaces={};scope_note={}",
            cpu.as_str(),
            family,
            dialect,
            runtime_directives,
            mmu_surface,
            fpu_targets,
            extension_surfaces,
            scope_note,
        ));
    }

    lines.join("\n")
}

pub fn cpusupport_report_json(registry: &AsmRegistry) -> serde_json::Value {
    let mut cpu_ids = registry.cpu_ids();
    cpu_ids.sort_by_key(|cpu| cpu.as_str());

    let cpus: Vec<serde_json::Value> = cpu_ids
        .into_iter()
        .map(|cpu| cpu_support_json_entry(registry, cpu))
        .collect();

    json!({
        "schema": "opforge-cpusupport-v1",
        "cpus": cpus,
    })
}

pub fn capabilities_report(registry: &AsmRegistry, version: &str, build_profile: &str) -> String {
    let mut lines = vec![
        "opforge-capabilities-v1".to_string(),
        format!("version={version}"),
        format!("build_profile={build_profile}"),
        "feature=include-path".to_string(),
        "feature=module-path".to_string(),
        "feature=input-extension-policy".to_string(),
        "feature=diagnostics-routing".to_string(),
        "feature=warning-policy".to_string(),
        "feature=cpu-override".to_string(),
        "feature=dependency-output".to_string(),
    ];

    let mut family_ids = registry.family_ids();
    family_ids.sort_by_key(|family| family.as_str());
    for family in family_ids {
        lines.push(format!("family={}", family.as_str()));
    }

    lines.extend(
        cpusupport_report(registry)
            .lines()
            .map(|line| line.to_string()),
    );
    format!("{}\n", lines.join("\n"))
}

pub fn capabilities_report_json(
    registry: &AsmRegistry,
    version: &str,
    build_profile: &str,
) -> String {
    let mut family_ids = registry.family_ids();
    family_ids.sort_by_key(|family| family.as_str());
    let families: Vec<String> = family_ids
        .into_iter()
        .map(|family| family.as_str().to_string())
        .collect();
    let features = vec![
        "include-path",
        "module-path",
        "input-extension-policy",
        "diagnostics-routing",
        "warning-policy",
        "cpu-override",
        "dependency-output",
    ];

    json!({
        "schema": "opforge-capabilities-v1",
        "version": version,
        "build_profile": build_profile,
        "features": features,
        "families": families,
        "cpusupport": cpusupport_report_json(registry),
    })
    .to_string()
}

fn cpu_capability_view(registry: &AsmRegistry, cpu: CpuType) -> Option<CpuCapabilityView> {
    let pipeline = registry.resolve_pipeline(cpu, None).ok()?;
    let family = pipeline.family_id;
    let dialect_id = pipeline.dialect_id.to_ascii_lowercase();
    let family_id = family.as_str().to_string();

    let mut mnemonic_owner = HashMap::new();
    let mut mnemonics = Vec::new();

    for mnemonic in registry.dialect_form_mnemonics(family, &dialect_id) {
        let key = mnemonic.to_ascii_lowercase();
        if !mnemonics
            .iter()
            .any(|m: &String| m.eq_ignore_ascii_case(&key))
        {
            mnemonics.push(key.clone());
        }
        mnemonic_owner.insert(key, format!("dialect:{dialect_id}"));
    }
    for mnemonic in registry.cpu_form_mnemonics(cpu) {
        let key = mnemonic.to_ascii_lowercase();
        if !mnemonics
            .iter()
            .any(|m: &String| m.eq_ignore_ascii_case(&key))
        {
            mnemonics.push(key.clone());
        }
        mnemonic_owner
            .entry(key)
            .or_insert_with(|| format!("cpu:{}", cpu.as_str().to_ascii_lowercase()));
    }
    for mnemonic in registry.family_form_mnemonics(family) {
        let key = mnemonic.to_ascii_lowercase();
        if !mnemonics
            .iter()
            .any(|m: &String| m.eq_ignore_ascii_case(&key))
        {
            mnemonics.push(key.clone());
        }
        mnemonic_owner
            .entry(key)
            .or_insert_with(|| format!("family:{family_id}"));
    }
    mnemonics.sort();

    let mut registers = registry.cpu_register_ids(cpu);
    registers.extend(registry.family_register_ids(family));
    registers.sort_by_key(|name| name.to_ascii_lowercase());
    registers.dedup_by(|left, right| left.eq_ignore_ascii_case(right));

    let mut runtime_directives: Vec<String> = registry
        .cpu_runtime_directive_ids(cpu)
        .into_iter()
        .map(|name| format!(".{}", name.to_ascii_lowercase()))
        .chain(
            pipeline
                .dialect
                .directive_aliases()
                .iter()
                .map(|name| name.to_ascii_lowercase()),
        )
        .collect();
    runtime_directives.sort();
    runtime_directives.dedup();

    Some(CpuCapabilityView {
        family_id,
        dialect_id,
        mnemonics,
        registers,
        runtime_directives,
        mnemonic_owner,
    })
}

fn collect_global_directives(cpu_views: &HashMap<String, CpuCapabilityView>) -> Vec<String> {
    // Public shared directive vocabulary, including accepted aliases and fixed
    // metadata paths. CPU-owned directives are supplied by their package views.
    let mut out: Vec<String> = [
        ".org",
        ".align",
        ".region",
        ".place",
        ".pack",
        ".section",
        ".endsection",
        ".cpu",
        ".syntax",
        ".end",
        ".encoding",
        ".enc",
        ".encode",
        ".endencode",
        ".cdef",
        ".tdef",
        ".edef",
        ".byte",
        ".db",
        ".word",
        ".dw",
        ".long",
        ".text",
        ".null",
        ".ptext",
        ".ds",
        ".emit",
        ".res",
        ".fill",
        ".const",
        ".var",
        ".set",
        ".if",
        ".elseif",
        ".else",
        ".endif",
        ".match",
        ".case",
        ".default",
        ".endmatch",
        ".for",
        ".bfor",
        ".endfor",
        ".while",
        ".bwhile",
        ".endwhile",
        ".struct",
        ".endstruct",
        ".ifdef",
        ".ifndef",
        ".include",
        ".incbin",
        ".module",
        ".endmodule",
        ".use",
        ".linklib",
        ".pub",
        ".priv",
        ".block",
        ".endblock",
        ".bend",
        ".namespace",
        ".endn",
        ".endnamespace",
        ".macro",
        ".endmacro",
        ".endm",
        ".segment",
        ".endsegment",
        ".ends",
        ".statement",
        ".endstatement",
        ".meta",
        ".endmeta",
        ".name",
        ".version",
        ".output",
        ".endoutput",
        ".list",
        ".hex",
        ".bin",
        ".mapfile",
        ".exportsections",
        ".meta.name",
        ".meta.version",
        ".meta.output.name",
        ".meta.output.list",
        ".meta.output.hex",
        ".meta.output.bin",
        ".meta.output.fill",
        ".let",
        ".assign",
        ".iflet",
        ".guardlet",
        ".splice",
        ".guard",
        ".endguard",
        ".error",
        ".warning",
    ]
    .into_iter()
    .map(str::to_string)
    .collect();
    for view in cpu_views.values() {
        out.extend(view.runtime_directives.iter().cloned());
    }
    out.sort();
    out.dedup();
    out
}

pub fn resolve_target_cpu(
    registry: &AsmRegistry,
    cpu_override: Option<&str>,
    default_cpu: CpuType,
) -> Result<CpuType, CpuResolutionError> {
    match cpu_override {
        Some(cpu_name) => registry
            .resolve_cpu_name(cpu_name)
            .ok_or_else(|| CpuResolutionError {
                requested: cpu_name.to_string(),
                known: registry.cpu_name_list(),
            }),
        None => Ok(default_cpu),
    }
}

#[cfg(test)]
mod tests {
    use super::{
        build_default_asm_registry, capabilities_report, capabilities_report_json,
        cpusupport_report, cpusupport_report_json, emit_export_sections, emit_linker_outputs,
        emit_mapfiles, export_sections_targets, linker_output_targets, make_runtime_line_router,
        mapfile_targets, parse_cpu_directive_name, prepare_assembly_session, resolve_cpu_for_line,
        resolve_formatter_module_paths, resolve_output_plan, resolve_target_cpu,
        root_module_id_from_lines, run_assembly, run_prepared_assembly, scan_cpu_transitions,
        AssemblerSessionConfig, AssemblyExecutionRequest, AssemblyPreparationRequest,
        CapabilitySnapshot, CpuResolutionError, ExecutionMode, FormatterPathResolutionRequest,
        MemoryOutputSink, MemorySourceProvider, OutputPlanningRequest,
        PreparedAssemblyExecutionRequest,
    };
    use asm::engine::Assembler;
    use asm::error::AsmErrorKind;
    use asm::output::{
        BinOutputSpec, ExportSectionsDirective, ExportSectionsFormat, ExportSectionsInclude,
        LabelOutputFormat, LinkerOutputDirective, LinkerOutputFormat, LinkerOutputOptionValue,
        LinkerOutputRelocationDisposition, MapFileDirective, MapSymbolsMode, OutputFormat,
        RootMetadata, SectionState,
    };
    use opcore::parser::Expr;
    use registry::cpu::{CpuFamily, CpuType};
    use registry::family::{AssemblerContext, EncodeResult, FamilyParseError};
    use registry::registry::{
        AsmRegistry, CpuHandlerDyn, CpuModule, DialectModule, FamilyHandlerDyn, FamilyModule,
        FamilyOperandSet, OperandSet,
    };
    use std::collections::BTreeMap;
    use std::path::{Path, PathBuf};
    #[cfg(all(feature = "vm-runtime-only", feature = "vm-runtime-opasm-artifact"))]
    use std::sync::atomic::{AtomicU64, Ordering};
    #[cfg(all(feature = "vm-runtime-only", feature = "vm-runtime-opasm-artifact"))]
    use std::time::{SystemTime, UNIX_EPOCH};
    use types::processing::{OpcoreRequestKind, ProcessingRequestKind};
    use types::symbol::SymbolTable;

    const TEST_FAMILY: CpuFamily = CpuFamily::new("test-family");
    const TEST_CPU: CpuType = CpuType::new("test-cpu");
    #[cfg(all(feature = "vm-runtime-only", feature = "vm-runtime-opasm-artifact"))]
    static TEMP_DIR_SEQ: AtomicU64 = AtomicU64::new(1);

    #[test]
    fn default_registry_includes_riscv32_family_stack() {
        let registry = build_default_asm_registry();

        assert_eq!(
            registry.resolve_cpu_name("riscv32"),
            Some(CpuType::new("rv32i"))
        );
        assert!(registry
            .family_ids()
            .into_iter()
            .any(|family| family.as_str() == "riscv32"));
    }

    #[test]
    fn default_runtime_package_contains_riscv32_and_its_aliases() {
        let bytes = super::build_default_runtime_package_bytes().expect("build runtime package");
        let model = vm::runtime_bootstrap::bootstrap_execution_model(None, Some(&bytes), false)
            .expect("load runtime package");

        assert!(model.canonical_cpu_id_for_input("6502").is_some());
        for cpu in ["rv32i", "riscv32", "risc-v32"] {
            assert_eq!(
                model.canonical_cpu_id_for_input(cpu).as_deref(),
                Some("rv32i")
            );
        }
    }

    #[cfg(all(feature = "vm-runtime-only", feature = "vm-runtime-opasm-artifact"))]
    fn unique_temp_dir(prefix: &str) -> PathBuf {
        let now = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .expect("clock")
            .as_nanos();
        let seq = TEMP_DIR_SEQ.fetch_add(1, Ordering::Relaxed);
        let dir = std::env::temp_dir().join(format!("{prefix}-{now}-{seq}"));
        std::fs::create_dir_all(&dir).expect("create temp dir");
        dir
    }

    #[cfg(all(feature = "vm-runtime-only", feature = "vm-runtime-opasm-artifact"))]
    #[test]
    fn runtime_model_artifact_path_matches_shared_bootstrap_helper() {
        let temp_dir = unique_temp_dir("engine-runtime-path-parity");
        let engine_path = super::default_runtime_artifact_path_for_dir(temp_dir.as_path());
        let shared_path =
            vm::runtime_bootstrap::runtime_package_artifact_path_for_dir(temp_dir.as_path());

        assert_eq!(engine_path, shared_path);
    }

    #[cfg(all(feature = "vm-runtime-only", feature = "vm-runtime-opasm-artifact"))]
    #[test]
    fn default_runtime_model_for_dir_returns_none_without_artifact() {
        let temp_dir = unique_temp_dir("engine-runtime-missing-artifact");
        assert!(
            super::build_default_runtime_model_for_dir(temp_dir.as_path()).is_none(),
            "expected vm-runtime-only artifact lookup to fail without artifact bytes"
        );
    }

    #[cfg(all(feature = "vm-runtime-only", feature = "vm-runtime-opasm-artifact"))]
    #[test]
    fn default_runtime_model_for_dir_loads_present_artifact() {
        let temp_dir = unique_temp_dir("engine-runtime-present-artifact");
        let artifact_path = super::default_runtime_artifact_path_for_dir(temp_dir.as_path());
        let package_bytes = super::build_default_runtime_package_bytes()
            .expect("build default runtime package bytes");
        std::fs::create_dir_all(artifact_path.parent().expect("artifact parent"))
            .expect("create artifact parent");
        std::fs::write(&artifact_path, package_bytes).expect("write runtime artifact");

        assert!(
            super::build_default_runtime_model_for_dir(temp_dir.as_path()).is_some(),
            "expected vm-runtime-only artifact lookup to load the default runtime model"
        );
        assert!(
            vm::runtime_bootstrap::bootstrap_execution_model(
                Some(artifact_path.as_path()),
                None,
                false
            )
            .is_some(),
            "shared bootstrap should load the same runtime artifact"
        );
    }

    #[cfg(all(feature = "vm-runtime-only", feature = "vm-runtime-opasm-artifact"))]
    #[test]
    fn editor_default_runtime_model_for_dir_recovers_after_artifact_is_created() {
        let temp_dir = unique_temp_dir("engine-runtime-recovers-after-miss");

        assert!(
            super::editor_default_runtime_model_for_dir(temp_dir.as_path()).is_none(),
            "expected no editor runtime model before artifact exists"
        );

        let artifact_path = super::default_runtime_artifact_path_for_dir(temp_dir.as_path());
        let package_bytes = super::build_default_runtime_package_bytes()
            .expect("build default runtime package bytes");
        std::fs::create_dir_all(artifact_path.parent().expect("artifact parent"))
            .expect("create artifact parent");
        std::fs::write(artifact_path, package_bytes).expect("write runtime artifact");

        assert!(
            super::editor_default_runtime_model_for_dir(temp_dir.as_path()).is_some(),
            "expected editor runtime model lookup to recover after artifact is created"
        );
    }

    #[cfg(all(feature = "vm-runtime-only", feature = "vm-runtime-opasm-artifact"))]
    #[test]
    fn editor_default_runtime_model_for_dir_invalidates_replaced_artifact() {
        let temp_dir = unique_temp_dir("engine-runtime-invalidates-replaced-artifact");
        let artifact_path = super::default_runtime_artifact_path_for_dir(temp_dir.as_path());
        let package_bytes = super::build_default_runtime_package_bytes()
            .expect("build default runtime package bytes");
        std::fs::create_dir_all(artifact_path.parent().expect("artifact parent"))
            .expect("create artifact parent");
        std::fs::write(&artifact_path, package_bytes).expect("write runtime artifact");

        assert!(
            super::editor_default_runtime_model_for_dir(temp_dir.as_path()).is_some(),
            "expected initial artifact lookup to succeed"
        );

        std::fs::write(&artifact_path, b"not-a-valid-runtime-package")
            .expect("replace runtime artifact with invalid bytes");

        assert!(
            super::editor_default_runtime_model_for_dir(temp_dir.as_path()).is_none(),
            "expected replaced artifact to invalidate the cached runtime model"
        );
    }

    #[test]
    fn resolve_output_plan_requires_a_resolved_base_for_default_outputs() {
        let source_lines = Vec::new();
        let result = resolve_output_plan(OutputPlanningRequest {
            input_base: "",
            source_lines: &source_lines,
            out_dir: None,
            metadata: &RootMetadata::default(),
            cpu_name: "8085",
            outfile_override: None,
            list_name_override: None,
            hex_name_override: None,
            srec_name_override: None,
            hunk_name_override: None,
            hunk_object_name_override: None,
            bin_specs_override: &[],
            fill_byte: 0,
            fill_byte_set: false,
            default_outputs: true,
            go_addr: None,
            pass1_errors: 0,
            suppress_outputs: false,
        });

        let error = match result {
            Ok(_) => panic!("default outputs without a resolved base should fail"),
            Err(error) => error,
        };

        assert!(
            error.to_string().contains(
                "No outputs selected. Provide .meta.output.name (or -o) or specify output flags"
            ),
            "unexpected error: {error}"
        );
    }

    #[test]
    fn resolve_output_plan_rewrites_default_outputs_into_out_dir_for_absolute_input_base() {
        let source_lines = Vec::new();
        let out_dir = PathBuf::from("/virtual/out");
        let plan = resolve_output_plan(OutputPlanningRequest {
            input_base: "/virtual/main",
            source_lines: &source_lines,
            out_dir: Some(&out_dir),
            metadata: &RootMetadata::default(),
            cpu_name: "8085",
            outfile_override: None,
            list_name_override: None,
            hex_name_override: None,
            srec_name_override: None,
            hunk_name_override: None,
            hunk_object_name_override: None,
            bin_specs_override: &[],
            fill_byte: 0,
            fill_byte_set: false,
            default_outputs: true,
            go_addr: None,
            pass1_errors: 0,
            suppress_outputs: false,
        })
        .expect("out_dir plus absolute input_base should resolve default outputs");

        assert_eq!(plan.out_base(), out_dir.join("main").to_str().unwrap());
        assert_eq!(plan.list_path(), out_dir.join("main.lst").to_str());
        assert_eq!(plan.hex_path(), out_dir.join("main.hex").to_str());
    }

    #[test]
    fn resolve_output_plan_rejects_list_name_escape() {
        let source_lines = Vec::new();
        let result = resolve_output_plan(OutputPlanningRequest {
            input_base: "/virtual/main",
            source_lines: &source_lines,
            out_dir: Some(Path::new("/virtual/out")),
            metadata: &RootMetadata::default(),
            cpu_name: "8085",
            outfile_override: None,
            list_name_override: Some("../escape"),
            hex_name_override: None,
            srec_name_override: None,
            hunk_name_override: None,
            hunk_object_name_override: None,
            bin_specs_override: &[],
            fill_byte: 0,
            fill_byte_set: false,
            default_outputs: false,
            go_addr: None,
            pass1_errors: 0,
            suppress_outputs: false,
        });

        let error = match result {
            Ok(_) => panic!("list path escape should be rejected"),
            Err(error) => error,
        };

        assert!(error.to_string().contains("escapes resolved output root"));
    }

    #[test]
    fn resolved_output_plan_rejects_bin_name_escape() {
        let source_lines = Vec::new();
        let plan = resolve_output_plan(OutputPlanningRequest {
            input_base: "/virtual/main",
            source_lines: &source_lines,
            out_dir: Some(Path::new("/virtual/out")),
            metadata: &RootMetadata::default(),
            cpu_name: "8085",
            outfile_override: None,
            list_name_override: None,
            hex_name_override: None,
            srec_name_override: None,
            hunk_name_override: None,
            hunk_object_name_override: None,
            bin_specs_override: &[BinOutputSpec {
                name: Some("../escape".to_string()),
                range: None,
            }],
            fill_byte: 0,
            fill_byte_set: false,
            default_outputs: false,
            go_addr: None,
            pass1_errors: 0,
            suppress_outputs: false,
        })
        .expect("plan creation should succeed before bin path resolution");

        let error = plan
            .resolve_bin_outputs(Some((0, 1)))
            .expect_err("bin path escape should be rejected");

        assert!(error.contains("escapes resolved output root"));
    }

    #[test]
    fn resolve_artifact_output_path_rejects_out_dir_escape() {
        let error =
            super::resolve_artifact_output_path("../escape.map", Some(Path::new("/virtual/out")))
                .expect_err("directive path escape should be rejected");

        assert_eq!(error.kind(), AsmErrorKind::Directive);
        assert!(error.to_string().contains("escapes resolved output root"));
    }

    #[cfg(windows)]
    #[test]
    fn output_directory_rejects_windows_root_and_drive_overrides() {
        let out = Some(Path::new(r"C:\project\out"));
        let base = r"C:\project\out\main";
        for name in [
            r"\file.o",
            "/file.o",
            "C:file.o",
            r"C:\file.o",
            r"\\server\share\file.o",
        ] {
            let err = super::resolve_artifact_output_path(name, out).unwrap_err();
            assert_eq!(err.kind(), AsmErrorKind::Directive);
            assert!(err.to_string().contains("escapes resolved output root"));
            let err = super::object_outputs::cli_path(base, name, out).unwrap_err();
            assert!(err.contains("escapes resolved output root"));
            // With no output directory an explicit name remains usable.
            assert_eq!(
                super::resolve_artifact_output_path(name, None).unwrap(),
                Path::new(name)
            );
            assert_eq!(
                super::object_outputs::cli_path(base, name, None).unwrap(),
                Path::new(name)
            );
        }
    }

    fn directive_test_sections() -> std::collections::HashMap<String, SectionState> {
        let mut sections = std::collections::HashMap::new();
        sections.insert(
            "code".to_string(),
            SectionState {
                base_addr: Some(0x2000),
                layout_placed: true,
                bytes: vec![0xaa, 0xbb],
                max_pc: 2,
                ..SectionState::default()
            },
        );
        sections
    }

    #[test]
    fn linker_output_targets_reject_absolute_directive_path_under_out_dir() {
        let outputs = vec![LinkerOutputDirective {
            path: "/tmp/output.bin".to_string(),
            format_id: LinkerOutputFormat::Bin.format_id().to_string(),
            options: BTreeMap::from([(
                "sections".to_string(),
                LinkerOutputOptionValue::TextList(vec!["code".to_string()]),
            )]),
            relocation_disposition: LinkerOutputRelocationDisposition::Unknown,
        }];

        let error = linker_output_targets(&outputs, Some(Path::new("/virtual/out")))
            .expect_err("absolute directive path should be rejected under out_dir");

        assert_eq!(error.kind(), AsmErrorKind::Directive);
        assert!(error.to_string().contains("escapes resolved output root"));
    }

    #[test]
    fn emit_linker_outputs_rejects_parent_escape_under_out_dir() {
        let outputs = vec![LinkerOutputDirective {
            path: "../escape.bin".to_string(),
            format_id: LinkerOutputFormat::Bin.format_id().to_string(),
            options: BTreeMap::from([(
                "sections".to_string(),
                LinkerOutputOptionValue::TextList(vec!["code".to_string()]),
            )]),
            relocation_disposition: LinkerOutputRelocationDisposition::Unknown,
        }];
        let sink = MemoryOutputSink::new();

        let error = emit_linker_outputs(
            &outputs,
            &directive_test_sections(),
            Some(Path::new("/virtual/out")),
            &sink,
        )
        .expect_err("parent escape should be rejected during linker output emission");

        assert_eq!(error.kind(), AsmErrorKind::Directive);
        assert!(error.to_string().contains("escapes resolved output root"));
        assert!(sink.files().is_empty());
    }

    #[test]
    fn emit_linker_outputs_writes_hunk_payload_when_relocation_is_proven() {
        let outputs = vec![LinkerOutputDirective {
            path: "build/out.hunk".to_string(),
            format_id: LinkerOutputFormat::Hunk.format_id().to_string(),
            options: BTreeMap::from([(
                "sections".to_string(),
                LinkerOutputOptionValue::TextList(vec!["code".to_string()]),
            )]),
            relocation_disposition: LinkerOutputRelocationDisposition::ProvenRelocationFree,
        }];
        let sink = MemoryOutputSink::new();

        emit_linker_outputs(&outputs, &directive_test_sections(), None, &sink)
            .expect("proven hunk output should be written");

        let files = sink.files();
        let (_, payload) = files
            .iter()
            .find(|(path, _)| path == Path::new("build/out.hunk"))
            .expect("written hunk payload");
        assert_eq!(
            payload,
            &vec![
                0x00, 0x00, 0x03, 0xf3, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x01, 0x00, 0x00,
                0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x01, 0x00, 0x00, 0x03, 0xe9,
                0x00, 0x00, 0x00, 0x01, 0xaa, 0xbb, 0x00, 0x00, 0x00, 0x00, 0x03, 0xf2,
            ]
        );
    }

    #[test]
    fn export_sections_targets_reject_absolute_directive_path_under_out_dir() {
        let directives = vec![ExportSectionsDirective {
            dir: "/tmp/export".to_string(),
            format: ExportSectionsFormat::Bin,
            include: ExportSectionsInclude::NoBss,
        }];

        let error = export_sections_targets(
            &directives,
            &directive_test_sections(),
            Some(Path::new("/virtual/out")),
        )
        .expect_err("absolute export-sections path should be rejected under out_dir");

        assert_eq!(error.kind(), AsmErrorKind::Directive);
        assert!(error.to_string().contains("escapes resolved output root"));
    }

    #[test]
    fn emit_export_sections_rejects_parent_escape_under_out_dir() {
        let directives = vec![ExportSectionsDirective {
            dir: "../escape".to_string(),
            format: ExportSectionsFormat::Bin,
            include: ExportSectionsInclude::NoBss,
        }];
        let sink = MemoryOutputSink::new();

        let error = emit_export_sections(
            &directives,
            &directive_test_sections(),
            Some(Path::new("/virtual/out")),
            &sink,
        )
        .expect_err("parent escape should be rejected during export-sections emission");

        assert_eq!(error.kind(), AsmErrorKind::Directive);
        assert!(error.to_string().contains("escapes resolved output root"));
        assert!(sink.files().is_empty());
    }

    #[test]
    fn mapfile_targets_reject_absolute_directive_path_under_out_dir() {
        let directives = vec![MapFileDirective {
            path: "/tmp/output.map".to_string(),
            symbols: MapSymbolsMode::None,
        }];

        let error = mapfile_targets(&directives, Some(Path::new("/virtual/out")))
            .expect_err("absolute mapfile path should be rejected under out_dir");

        assert_eq!(error.kind(), AsmErrorKind::Directive);
        assert!(error.to_string().contains("escapes resolved output root"));
    }

    #[test]
    fn emit_mapfiles_rejects_parent_escape_under_out_dir() {
        let directives = vec![MapFileDirective {
            path: "../escape.map".to_string(),
            symbols: MapSymbolsMode::None,
        }];
        let sink = MemoryOutputSink::new();

        let error = emit_mapfiles(
            &directives,
            &std::collections::HashMap::new(),
            &directive_test_sections(),
            &SymbolTable::new(),
            Some(Path::new("/virtual/out")),
            &sink,
        )
        .expect_err("parent escape should be rejected during mapfile emission");

        assert_eq!(error.kind(), AsmErrorKind::Directive);
        assert!(error.to_string().contains("escapes resolved output root"));
        assert!(sink.files().is_empty());
    }

    #[test]
    fn directive_artifact_targets_anchor_rooted_relative_paths_under_out_dir() {
        let linker_outputs = vec![LinkerOutputDirective {
            path: "nested/output.bin".to_string(),
            format_id: LinkerOutputFormat::Bin.format_id().to_string(),
            options: BTreeMap::from([(
                "sections".to_string(),
                LinkerOutputOptionValue::TextList(vec!["code".to_string()]),
            )]),
            relocation_disposition: LinkerOutputRelocationDisposition::Unknown,
        }];
        let export_directives = vec![ExportSectionsDirective {
            dir: "nested/export".to_string(),
            format: ExportSectionsFormat::Bin,
            include: ExportSectionsInclude::NoBss,
        }];
        let mapfile_directives = vec![MapFileDirective {
            path: "nested/output.map".to_string(),
            symbols: MapSymbolsMode::None,
        }];
        let sections = directive_test_sections();

        let nested = Path::new("/virtual").join("out").join("nested");
        assert_eq!(
            linker_output_targets(&linker_outputs, Some(Path::new("/virtual/out")))
                .expect("relative linker output should be anchored"),
            vec![nested.join("output.bin").to_str().unwrap()]
        );
        assert_eq!(
            export_sections_targets(
                &export_directives,
                &sections,
                Some(Path::new("/virtual/out")),
            )
            .expect("relative export-sections path should be anchored"),
            vec![nested.join("export").join("code.bin").to_str().unwrap()]
        );
        assert_eq!(
            mapfile_targets(&mapfile_directives, Some(Path::new("/virtual/out")))
                .expect("relative mapfile path should be anchored"),
            vec![nested.join("output.map").to_str().unwrap()]
        );
    }

    #[derive(Clone)]
    struct StubOperands;

    impl FamilyOperandSet for StubOperands {
        fn as_any(&self) -> &dyn std::any::Any {
            self
        }

        fn clone_box(&self) -> Box<dyn FamilyOperandSet> {
            Box::new(self.clone())
        }
    }

    impl OperandSet for StubOperands {
        fn as_any(&self) -> &dyn std::any::Any {
            self
        }

        fn clone_box(&self) -> Box<dyn OperandSet> {
            Box::new(self.clone())
        }
    }

    struct StubFamilyHandler;

    impl FamilyHandlerDyn for StubFamilyHandler {
        fn family_id(&self) -> CpuFamily {
            TEST_FAMILY
        }

        fn parse_operands(
            &self,
            _mnemonic: &str,
            _exprs: &[Expr],
        ) -> Result<Box<dyn FamilyOperandSet>, FamilyParseError> {
            Ok(Box::new(StubOperands))
        }

        fn encode_instruction(
            &self,
            _mnemonic: &str,
            _operands: &dyn OperandSet,
            _ctx: &dyn AssemblerContext,
        ) -> EncodeResult<Vec<u8>> {
            EncodeResult::NotFound
        }

        fn is_register(&self, _name: &str) -> bool {
            false
        }

        fn is_condition(&self, _name: &str) -> bool {
            false
        }
    }

    struct StubCpuHandler;

    impl CpuHandlerDyn for StubCpuHandler {
        fn cpu_id(&self) -> CpuType {
            TEST_CPU
        }

        fn family_id(&self) -> CpuFamily {
            TEST_FAMILY
        }

        fn resolve_operands(
            &self,
            _mnemonic: &str,
            _family_operands: &dyn FamilyOperandSet,
            _ctx: &dyn AssemblerContext,
        ) -> Result<Box<dyn OperandSet>, String> {
            Ok(Box::new(StubOperands))
        }

        fn encode_instruction(
            &self,
            _mnemonic: &str,
            _operands: &dyn OperandSet,
            _ctx: &dyn AssemblerContext,
        ) -> EncodeResult<Vec<u8>> {
            EncodeResult::NotFound
        }

        fn supports_mnemonic(&self, _mnemonic: &str) -> bool {
            false
        }
    }

    struct StubDialect;

    impl DialectModule for StubDialect {
        fn dialect_id(&self) -> &'static str {
            "stub"
        }

        fn family_id(&self) -> CpuFamily {
            TEST_FAMILY
        }

        fn map_mnemonic(
            &self,
            _mnemonic: &str,
            _operands: &dyn FamilyOperandSet,
        ) -> Option<(String, Box<dyn FamilyOperandSet>)> {
            None
        }
    }

    struct StubFamilyModule;

    impl FamilyModule for StubFamilyModule {
        fn family_id(&self) -> CpuFamily {
            TEST_FAMILY
        }

        fn canonical_dialect(&self) -> &'static str {
            "stub"
        }

        fn dialects(&self) -> Vec<Box<dyn DialectModule>> {
            vec![Box::new(StubDialect)]
        }

        fn handler(&self) -> Box<dyn FamilyHandlerDyn> {
            Box::new(StubFamilyHandler)
        }
    }

    struct StubCpuModule;

    impl CpuModule for StubCpuModule {
        fn cpu_id(&self) -> CpuType {
            TEST_CPU
        }

        fn family_id(&self) -> CpuFamily {
            TEST_FAMILY
        }

        fn cpu_name(&self) -> &'static str {
            "stubcpu"
        }

        fn cpu_aliases(&self) -> &'static [&'static str] {
            &["stubalias"]
        }

        fn default_dialect(&self) -> &'static str {
            "stub"
        }

        fn handler(&self) -> Box<dyn CpuHandlerDyn> {
            Box::new(StubCpuHandler)
        }
    }

    #[test]
    fn default_registry_contains_expected_aliases() {
        let registry = build_default_asm_registry();
        assert_eq!(
            registry.resolve_cpu_name("8080"),
            Some(CpuType::new("8085"))
        );
        assert_eq!(
            registry.resolve_cpu_name("6502"),
            Some(CpuType::new("m6502"))
        );
        assert_eq!(
            registry.resolve_cpu_name("65c816"),
            Some(CpuType::new("65816"))
        );
        assert_eq!(
            registry.resolve_cpu_name("mega65"),
            Some(CpuType::new("45gs02"))
        );
        assert_eq!(
            registry.resolve_cpu_name("68000"),
            Some(CpuType::new("m68000"))
        );
        assert_eq!(
            registry.resolve_cpu_name("mc68000"),
            Some(CpuType::new("m68000"))
        );
        assert_eq!(
            registry.resolve_cpu_name("68010"),
            Some(CpuType::new("m68010"))
        );
        assert_eq!(
            registry.resolve_cpu_name("mc68010"),
            Some(CpuType::new("m68010"))
        );
        assert_eq!(
            registry.resolve_cpu_name("68020"),
            Some(CpuType::new("m68020"))
        );
        assert_eq!(
            registry.resolve_cpu_name("mc68020"),
            Some(CpuType::new("m68020"))
        );
        assert_eq!(
            registry.resolve_cpu_name("68030"),
            Some(CpuType::new("m68030"))
        );
        assert_eq!(
            registry.resolve_cpu_name("mc68030"),
            Some(CpuType::new("m68030"))
        );
        assert_eq!(
            registry.resolve_cpu_name("68040"),
            Some(CpuType::new("m68040"))
        );
        assert_eq!(
            registry.resolve_cpu_name("mc68040"),
            Some(CpuType::new("m68040"))
        );
        assert_eq!(
            registry.resolve_cpu_name("68080"),
            Some(CpuType::new("m68080"))
        );
        assert_eq!(
            registry.resolve_cpu_name("mc68080"),
            Some(CpuType::new("m68080"))
        );
    }

    #[test]
    fn root_module_id_prefers_matching_explicit_module() {
        let lines = vec![".module main".to_string(), "lda #$01".to_string()];
        let module_id = root_module_id_from_lines(Path::new("main.asm"), &lines)
            .expect("root module id should resolve");
        assert_eq!(module_id, "main");
    }

    #[test]
    fn root_module_id_prefixes_numeric_filename_without_changing_explicit_identity() {
        for (filename, expected) in [
            ("6502_simple.asm", "_6502_simple"),
            ("68000_basic_moves.asm", "_68000_basic_moves"),
            ("main.asm", "main"),
            ("_6502_simple.asm", "_6502_simple"),
            ("mforth.base.asm", "mforth.base"),
        ] {
            assert_eq!(
                root_module_id_from_lines(Path::new(filename), &[]).unwrap(),
                expected
            );
        }
        let lines = vec![".module project.main".into(), ".endmodule".into()];
        assert_eq!(
            root_module_id_from_lines(Path::new("6502_simple.asm"), &lines).unwrap(),
            "project.main"
        );
    }

    #[test]
    fn root_module_id_ignores_inactive_conditional_modules() {
        let lines = vec![
            ".if 0".to_string(),
            ".module dead".to_string(),
            ".endif".to_string(),
            ".module main".to_string(),
        ];
        let module_id = root_module_id_from_lines(Path::new("main.asm"), &lines)
            .expect("root module id should resolve");
        assert_eq!(module_id, "main");
    }

    #[test]
    fn resolve_target_cpu_uses_default_without_override() {
        let registry = AsmRegistry::new();
        let resolved = resolve_target_cpu(&registry, None, TEST_CPU).expect("default cpu");
        assert_eq!(resolved, TEST_CPU);
    }

    #[test]
    fn resolve_target_cpu_accepts_registered_aliases() {
        let mut registry = AsmRegistry::new();
        registry.register_family(Box::new(StubFamilyModule));
        registry.register_cpu(Box::new(StubCpuModule));

        let resolved = resolve_target_cpu(&registry, Some("stubalias"), CpuType::new("fallback"))
            .expect("registered alias");
        assert_eq!(resolved, TEST_CPU);
    }

    #[test]
    fn resolve_target_cpu_reports_requested_and_known_names() {
        let mut registry = AsmRegistry::new();
        registry.register_family(Box::new(StubFamilyModule));
        registry.register_cpu(Box::new(StubCpuModule));

        let err = resolve_target_cpu(&registry, Some("missing"), TEST_CPU)
            .expect_err("unknown cpu should fail");
        assert_eq!(
            err,
            CpuResolutionError {
                requested: "missing".to_string(),
                known: vec!["stubalias".to_string(), "stubcpu".to_string()],
            }
        );
        assert_eq!(
            err.to_string(),
            "Unknown CPU: missing. Known CPUs: stubalias, stubcpu"
        );
    }

    #[test]
    fn assembler_session_config_resolves_and_preserves_inputs() {
        let mut registry = AsmRegistry::new();
        registry.register_family(Box::new(StubFamilyModule));
        registry.register_cpu(Box::new(StubCpuModule));

        let config = AssemblerSessionConfig::resolve(
            registry,
            Some("stubalias"),
            CpuType::new("fallback"),
            42,
        )
        .expect("session config");
        assert_eq!(config.cpu(), TEST_CPU);
        assert_eq!(config.max_loop_iterations(), 42);

        let (cpu, registry, max_loop_iterations) = config.into_parts();
        assert_eq!(cpu, TEST_CPU);
        assert_eq!(max_loop_iterations, 42);
        assert_eq!(registry.resolve_cpu_name("stubcpu"), Some(TEST_CPU));
    }

    #[test]
    fn cpu_directive_parser_handles_quotes_and_comments() {
        assert_eq!(
            parse_cpu_directive_name("  .cpu \"stubalias\" ; comment"),
            Some("stubalias".to_string())
        );
        assert_eq!(parse_cpu_directive_name("lda #1"), None);
    }

    #[test]
    fn scan_and_resolve_cpu_transitions_track_nearest_prior_directive() {
        let mut registry = AsmRegistry::new();
        registry.register_family(Box::new(StubFamilyModule));
        registry.register_cpu(Box::new(StubCpuModule));

        let lines = vec![
            ".cpu stubcpu".to_string(),
            "nop".to_string(),
            ".cpu stubalias".to_string(),
            "nop".to_string(),
        ];
        let transitions = scan_cpu_transitions(&lines, &registry);
        assert_eq!(transitions, vec![(1, TEST_CPU), (3, TEST_CPU)]);
        assert_eq!(
            resolve_cpu_for_line(2, &transitions, Some(CpuType::new("fallback"))),
            TEST_CPU
        );
        assert_eq!(
            resolve_cpu_for_line(99, &[], Some(CpuType::new("fallback"))),
            CpuType::new("fallback")
        );
        assert_eq!(resolve_cpu_for_line(99, &[], None), CpuType::new("8085"));
    }

    #[test]
    fn report_builders_emit_expected_shapes() {
        let mut registry = AsmRegistry::new();
        registry.register_family(Box::new(StubFamilyModule));
        registry.register_cpu(Box::new(StubCpuModule));

        let text = cpusupport_report(&registry);
        assert!(text.starts_with("opforge-cpusupport-v1\n"));
        assert!(text.contains("cpu=test-cpu;family=test-family;default_dialect=stub"));

        let json = cpusupport_report_json(&registry);
        assert_eq!(json["schema"], "opforge-cpusupport-v1");

        let capabilities = capabilities_report(&registry, "1.2.3", "dev");
        assert!(capabilities.contains("version=1.2.3"));
        assert!(capabilities.contains("build_profile=dev"));
        assert!(capabilities.contains("family=test-family"));

        let capabilities_json = capabilities_report_json(&registry, "1.2.3", "dev");
        assert!(capabilities_json.contains("\"schema\":\"opforge-capabilities-v1\""));
    }

    #[test]
    fn capability_snapshot_contains_runtime_directives() {
        let mut registry = AsmRegistry::new();
        registry.register_family(Box::new(StubFamilyModule));
        registry.register_cpu(Box::new(StubCpuModule));

        let snapshot = CapabilitySnapshot::from_registry(&registry);
        assert!(snapshot.directive_keywords.iter().any(|d| d == ".struct"));
        assert!(snapshot.directive_keywords.iter().any(|d| d == ".for"));
        assert!(snapshot.directive_keywords.iter().any(|d| d == ".while"));
        let view = snapshot
            .view_for_cpu(TEST_CPU)
            .expect("snapshot should contain cpu view");
        assert_eq!(view.family_id, "test-family");
        assert_eq!(view.dialect_id, "stub");
    }

    #[test]
    fn prepare_assembly_session_builds_project_root_graph() {
        let repo_root = Path::new(env!("CARGO_MANIFEST_DIR")).join("..").join("..");
        let root_path = repo_root
            .join("examples")
            .join("opcore")
            .join("project_root")
            .join("main.asm");
        let include_roots = vec![root_path.parent().expect("root parent").to_path_buf()];
        let prepared = prepare_assembly_session(AssemblyPreparationRequest {
            root_path: &root_path,
            defines: &[],
            include_roots: &include_roots,
            module_paths: &[],
            syntax: Default::default(),
            syntax_aliases: &[],
            pp_macro_depth: 32,
            registry: build_default_asm_registry(),
            cpu_override: None,
            default_cpu: CpuType::new("8085"),
            max_loop_iterations: 1000,
            source_provider: None,
        })
        .expect("session should prepare");

        assert_eq!(prepared.root_module_id(), "main");
        assert!(prepared
            .expanded_lines()
            .iter()
            .any(|line| line.contains(".module util")));
        assert!(prepared
            .dependency_files()
            .iter()
            .any(|path| path.ends_with("util.asm")));
        assert!(prepared
            .source_map()
            .origins()
            .iter()
            .filter_map(|origin| origin.file.as_deref())
            .any(|file| file.ends_with("util.asm")));
    }

    #[test]
    fn prepare_assembly_session_supports_in_memory_source_provider() {
        let source_provider = MemorySourceProvider::default()
            .with_file(
                "/virtual/main.asm",
                ".include \"inc.asm\"\n.module main\n.byte VALUE\n",
            )
            .with_file("/virtual/inc.asm", "VALUE .const 7\n");
        let include_roots = vec![PathBuf::from("/virtual")];

        let prepared = prepare_assembly_session(AssemblyPreparationRequest {
            root_path: Path::new("/virtual/main.asm"),
            defines: &[],
            include_roots: &include_roots,
            module_paths: &[],
            syntax: Default::default(),
            syntax_aliases: &[],
            pp_macro_depth: 32,
            registry: build_default_asm_registry(),
            cpu_override: None,
            default_cpu: CpuType::new("8085"),
            max_loop_iterations: 1000,
            source_provider: Some(&source_provider),
        })
        .expect("session should prepare from memory");

        assert_eq!(prepared.root_module_id(), "main");
        assert_eq!(
            prepared.source_map().root_file.as_deref(),
            Some("/virtual/main.asm")
        );
        assert_eq!(
            prepared.source_map().source_files["/virtual/main.asm"],
            vec![".include \"inc.asm\"", ".module main", ".byte VALUE"]
        );
        assert!(prepared
            .expanded_lines()
            .iter()
            .any(|line| line.contains("VALUE .const 7")));
        assert!(prepared
            .dependency_files()
            .iter()
            .any(|path| path == &PathBuf::from("/virtual/inc.asm")));
    }

    #[test]
    fn prepare_assembly_session_retains_owned_binary_reader_without_asset_lookup() {
        let provider = MemorySourceProvider::default()
            .with_file("/virtual/main.asm", ".module main\n.if 0\n.incbin \"missing.bin\"\n.endif\n.incbin \"data.bin\"\n.endmodule\n")
            .with_file("/virtual/data.bin", "\0asset");
        let prepared = prepare_assembly_session(AssemblyPreparationRequest {
            root_path: Path::new("/virtual/main.asm"),
            defines: &[],
            include_roots: &[],
            module_paths: &[],
            syntax: Default::default(),
            syntax_aliases: &[],
            pp_macro_depth: 32,
            registry: build_default_asm_registry(),
            cpu_override: Some("m6502"),
            default_cpu: CpuType::new("m6502"),
            max_loop_iterations: 1000,
            source_provider: Some(&provider),
        })
        .unwrap();
        drop(provider);
        assert!(!prepared
            .dependency_files()
            .iter()
            .any(|path| path.ends_with("data.bin") || path.ends_with("missing.bin")));
        let reader = prepared.source_map().binary_reader.as_ref().unwrap();
        assert_eq!(
            reader.read_bytes(Path::new("/virtual/data.bin")).unwrap(),
            b"\0asset"
        );
        let origin = prepared
            .source_map()
            .origins()
            .iter()
            .find(|origin| origin.line == 5)
            .unwrap();
        assert_eq!(
            origin.binary_context.as_ref().unwrap().base_dir,
            PathBuf::from("/virtual")
        );
    }

    fn memory_request<'a>(
        provider: &'a MemorySourceProvider,
        sink: &'a dyn super::OutputSink,
    ) -> AssemblyExecutionRequest<'a> {
        AssemblyExecutionRequest {
            root_path: Path::new("/virtual/main.asm"),
            execution_mode: ExecutionMode::Vm,
            input_base: "/virtual/main",
            defines: &[],
            include_paths: &[],
            module_paths: &[],
            syntax: Default::default(),
            syntax_aliases: &[],
            pp_macro_depth: 32,
            cpu_override: None,
            default_cpu: CpuType::new("8085"),
            max_loop_iterations: 1000,
            opasm_package_path: None,
            out_dir: None,
            debug_conditionals: false,
            tab_size: None,
            output_format: OutputFormat::Text,
            go_addr: None,
            bin_specs: &[],
            fill_byte: 0,
            fill_byte_set: false,
            default_outputs: true,
            labels_file: None,
            label_output_format: LabelOutputFormat::Vice,
            dependency_output: None,
            outfile_override: None,
            list_name_override: None,
            hex_name_override: None,
            srec_name_override: Some(""),
            hunk_name_override: None,
            hunk_object_name_override: None,
            header_title: "test",
            output_sink: Some(sink),
            source_provider: Some(provider),
            collect_runtime_traces: true,
            suppress_outputs: false,
        }
    }

    #[test]
    fn output_keeps_acquired_warnings_traces_and_binary_dependencies() {
        let provider = MemorySourceProvider::default()
            .with_file(
                "/virtual/main.asm",
                ".module main\n.if 1\n.include \"leaf.inc\"\n.endif\n.endmodule\n",
            )
            .with_file(
                "/virtual/leaf.inc",
                "; from include\n.warning \"leaf warning\"\n.incbin \"payload.dat\"\n",
            )
            .with_file("/virtual/payload.dat", "abc");
        let policy = super::DependencyOutputPolicy {
            path: "/virtual/main.d".into(),
            append: false,
            make_phony: false,
        };
        let assemble = |sink: &dyn super::OutputSink| {
            let mut request = memory_request(&provider, sink);
            request.dependency_output = Some(&policy);
            run_assembly(request)
        };
        let sink = MemoryOutputSink::default();
        let report = assemble(&sink).unwrap();
        let dependencies = sink.text("/virtual/main.d").unwrap().unwrap();
        for path in ["/virtual/leaf.inc", "/virtual/payload.dat"] {
            assert_eq!(dependencies.matches(path).count(), 1, "{dependencies}");
            assert!(report.dependency_files().contains(&PathBuf::from(path)));
        }
        let append = super::DependencyOutputPolicy {
            append: true,
            ..policy.clone()
        };
        let mut request = memory_request(&provider, &sink);
        request.dependency_output = Some(&append);
        run_assembly(request).unwrap();
        assert_eq!(
            sink.text("/virtual/main.d").unwrap().unwrap(),
            dependencies.repeat(2)
        );
        let leaf = Path::new("/virtual").join("leaf.inc");
        let warning = report
            .diagnostics()
            .iter()
            .find(|diag| diag.file.as_deref() == leaf.to_str())
            .expect("include warning");
        assert_eq!(warning.line, 2);
        assert_eq!(warning.source.as_deref(), Some(".warning \"leaf warning\""));
        assert!(!report.runtime_processing_traces().is_empty());

        struct FailHex;
        impl super::OutputSink for FailHex {
            fn create_dir_all(&self, _: &Path) -> std::io::Result<()> {
                Ok(())
            }
            fn create_file(&self, path: &Path) -> std::io::Result<Box<dyn std::io::Write>> {
                if path == Path::new("/virtual/main.hex") {
                    return Err(std::io::ErrorKind::PermissionDenied.into());
                }
                Ok(Box::new(std::io::sink()))
            }
            fn write_text(&self, _: &Path, _: &str) -> std::io::Result<()> {
                panic!("unexpected text write")
            }
            fn write_bytes(&self, _: &Path, _: &[u8]) -> std::io::Result<()> {
                panic!("unexpected binary write")
            }
        }
        let error = assemble(&FailHex).err().expect("hex open failure");
        assert_eq!(error.error().kind(), AsmErrorKind::Io);
        assert!(error
            .error()
            .message()
            .contains("Error opening file for write"));
        assert!(error.error().message().contains("/virtual/main.hex"));
        assert_eq!(
            error.runtime_processing_traces().len(),
            report.runtime_processing_traces().len()
        );
        assert_eq!(error.diagnostics().len(), report.diagnostics().len());
        let failed = &error.diagnostics()[0];
        assert_eq!(failed.file, warning.file);
        assert_eq!(failed.line, warning.line);
        assert_eq!(failed.source, warning.source);
        assert_eq!(failed.error.message(), warning.error.message());
    }

    #[test]
    fn run_assembly_supports_in_memory_io_boundaries() {
        let source_provider = MemorySourceProvider::default()
            .with_file("/virtual/main.asm", ".module main\n nop\n.endmodule\n");
        let output_sink = MemoryOutputSink::default();

        let assemble =
            |sink: &MemoryOutputSink| run_assembly(memory_request(&source_provider, sink));
        let report = assemble(&output_sink).expect("assembly should run from memory");
        {
            let refused_sink = MemoryOutputSink::default();
            let _audit = types::target_callbacks::install(types::target_callbacks::Mode::Refuse);
            let error = assemble(&refused_sink)
                .err()
                .expect("refusal must survive assembly recovery");
            assert!(error.to_string().contains("target callback refused"));
            assert!(refused_sink.text("/virtual/main.lst").unwrap().is_none());
            assert!(refused_sink.text("/virtual/main.hex").unwrap().is_none());
        }

        assert_eq!(
            report.error_count(),
            0,
            "unexpected diagnostics: {:?}",
            report.diagnostics()
        );
        assert!(
            !report.runtime_processing_traces().is_empty(),
            "expected partitioned runtime traces in assembly report"
        );
        assert!(report
            .runtime_processing_traces()
            .iter()
            .any(|(_, _, trace)| {
                trace.requests().iter().any(|request| {
                    matches!(
                        request,
                        ProcessingRequestKind::Processor { processor, kind }
                        if processor == "asm" && kind == "statement"
                    )
                })
            }));
        let listing = output_sink
            .text("/virtual/main.lst")
            .expect("utf8 output")
            .expect("listing output should be captured");
        let hex = output_sink
            .text("/virtual/main.hex")
            .expect("utf8 output")
            .expect("hex output should be captured");
        let srec = output_sink
            .text("/virtual/main.srec")
            .expect("utf8 output")
            .expect("S-record output should be captured");
        assert!(listing.contains("nop"));
        assert!(!hex.trim().is_empty(), "hex:\n{hex}");
        assert!(hex.contains(":00000001FF"), "hex:\n{hex}");
        assert!(srec.contains("S9"), "srec:\n{srec}");
    }

    #[test]
    fn run_assembly_can_disable_runtime_trace_collection() {
        let source_provider = MemorySourceProvider::default()
            .with_file("/virtual/main.asm", ".module main\nnop\n.endmodule\n");
        let output_sink = MemoryOutputSink::default();

        let report = run_assembly(AssemblyExecutionRequest {
            root_path: Path::new("/virtual/main.asm"),
            execution_mode: ExecutionMode::Vm,
            input_base: "/virtual/main",
            defines: &[],
            include_paths: &[],
            module_paths: &[],
            syntax: Default::default(),
            syntax_aliases: &[],
            pp_macro_depth: 32,
            cpu_override: None,
            default_cpu: CpuType::new("8085"),
            max_loop_iterations: 1000,
            opasm_package_path: None,
            out_dir: None,
            debug_conditionals: false,
            tab_size: None,
            output_format: OutputFormat::Text,
            go_addr: None,
            bin_specs: &[],
            fill_byte: 0,
            fill_byte_set: false,
            default_outputs: false,
            labels_file: None,
            label_output_format: LabelOutputFormat::Vice,
            dependency_output: None,
            outfile_override: None,
            list_name_override: None,
            hex_name_override: None,
            srec_name_override: None,
            hunk_name_override: None,
            hunk_object_name_override: None,
            header_title: "test",
            output_sink: Some(&output_sink),
            source_provider: Some(&source_provider),
            collect_runtime_traces: false,
            suppress_outputs: true,
        })
        .expect("assembly should run from memory");

        assert_eq!(report.error_count(), 0, "{:?}", report.diagnostics());
        assert!(report.runtime_processing_traces().is_empty());
    }

    #[test]
    fn run_assembly_supports_cli_hunk_output_for_flat_source() {
        let source_provider = MemorySourceProvider::default().with_file(
            "/virtual/main.asm",
            "start: MOVE.L #target,D1\n RTS\ntarget: RTS\n",
        );
        let output_sink = MemoryOutputSink::default();

        let report = run_assembly(AssemblyExecutionRequest {
            root_path: Path::new("/virtual/main.asm"),
            execution_mode: ExecutionMode::Vm,
            input_base: "/virtual/main",
            defines: &[],
            include_paths: &[],
            module_paths: &[],
            syntax: Default::default(),
            syntax_aliases: &[],
            pp_macro_depth: 32,
            cpu_override: Some("68000"),
            default_cpu: CpuType::new("8085"),
            max_loop_iterations: 1000,
            opasm_package_path: None,
            out_dir: None,
            debug_conditionals: false,
            tab_size: None,
            output_format: OutputFormat::Text,
            go_addr: None,
            bin_specs: &[],
            fill_byte: 0,
            fill_byte_set: false,
            default_outputs: false,
            labels_file: None,
            label_output_format: LabelOutputFormat::Vice,
            dependency_output: None,
            outfile_override: None,
            list_name_override: None,
            hex_name_override: None,
            srec_name_override: None,
            hunk_name_override: Some("/virtual/main.hunk"),
            hunk_object_name_override: None,
            header_title: "test",
            output_sink: Some(&output_sink),
            source_provider: Some(&source_provider),
            collect_runtime_traces: true,
            suppress_outputs: false,
        })
        .expect("flat hunk assembly should run from memory");

        assert_eq!(
            report.error_count(),
            0,
            "unexpected diagnostics: {:?}",
            report.diagnostics()
        );
        let hunk = output_sink
            .bytes("/virtual/main.hunk")
            .expect("hunk output should be captured");
        assert!(
            hunk.starts_with(&[0x00, 0x00, 0x03, 0xf3]),
            "expected HUNK_HEADER payload: {hunk:02X?}"
        );
    }

    #[test]
    fn run_prepared_assembly_preserves_prepare_time_registry() {
        let source_provider = MemorySourceProvider::default().with_file(
            "/virtual/main.asm",
            ".module main\n.cpu \"stubalias\"\n.endmodule\n",
        );
        let include_roots = vec![PathBuf::from("/virtual")];
        let mut registry = AsmRegistry::new();
        registry.register_family(Box::new(StubFamilyModule));
        registry.register_cpu(Box::new(StubCpuModule));

        let prepared = prepare_assembly_session(AssemblyPreparationRequest {
            root_path: Path::new("/virtual/main.asm"),
            defines: &[],
            include_roots: &include_roots,
            module_paths: &[],
            syntax: Default::default(),
            syntax_aliases: &[],
            pp_macro_depth: 32,
            registry,
            cpu_override: None,
            default_cpu: TEST_CPU,
            max_loop_iterations: 1000,
            source_provider: Some(&source_provider),
        })
        .expect("session should prepare with custom registry");

        let (
            session,
            root_module_id,
            prepared_lines,
            source_map,
            dependency_files,
            module_macro_names,
            module_template_seeds,
            module_parameters,
        ) = prepared.into_parts();
        let (cpu, registry, max_loop_iterations) = session.into_parts();
        let report = run_prepared_assembly(PreparedAssemblyExecutionRequest {
            input_base: "/virtual/main",
            cpu,
            registry: std::sync::Arc::new(std::sync::Mutex::new(registry)),
            max_loop_iterations,
            opasm_package_path: None,
            root_module_id,
            prepared_lines,
            source_map,
            dependency_files,
            module_macro_names,
            module_template_seeds,
            module_parameters,
            out_dir: None,
            debug_conditionals: false,
            tab_size: None,
            output_format: OutputFormat::Text,
            go_addr: None,
            bin_specs: &[],
            fill_byte: 0,
            fill_byte_set: false,
            default_outputs: false,
            labels_file: None,
            label_output_format: LabelOutputFormat::Vice,
            dependency_output: None,
            outfile_override: None,
            list_name_override: None,
            hex_name_override: None,
            srec_name_override: None,
            hunk_name_override: None,
            hunk_object_name_override: None,
            header_title: "test",
            output_sink: None,
            execution_mode: ExecutionMode::Rust,
            collect_runtime_traces: true,
            suppress_outputs: true,
        })
        .expect("prepared execution should preserve custom registry");

        assert_eq!(report.error_count(), 0, "{:?}", report.diagnostics());
    }

    #[test]
    fn resolve_formatter_module_paths_collects_project_root_sources() {
        let repo_root = Path::new(env!("CARGO_MANIFEST_DIR")).join("..").join("..");
        let root_path = repo_root
            .join("examples")
            .join("opcore")
            .join("project_root")
            .join("main.asm");
        let include_paths = vec![root_path.parent().expect("root parent").to_path_buf()];
        let files = resolve_formatter_module_paths(FormatterPathResolutionRequest {
            root_path: &root_path,
            asm_exts: &["asm".to_string()],
            inc_exts: &["inc".to_string()],
            defines: &[],
            include_paths: &include_paths,
            module_paths: &[],
            pp_macro_depth: 32,
        })
        .expect("formatter paths should resolve");

        assert_eq!(files.len(), 2);
        assert!(files.iter().any(|path| path.ends_with("main.asm")));
        assert!(files.iter().any(|path| path.ends_with("util.asm")));
    }

    #[test]
    fn live_assembly_path_records_opcore_trace_for_use_directive() {
        let mut assembler =
            Assembler::with_cpu_and_registry(CpuType::new("8085"), build_default_asm_registry());
        assembler.set_runtime_line_router(Some(make_runtime_line_router(ExecutionMode::Vm)));

        let lines = vec![
            ".module main".to_string(),
            ".use math as m".to_string(),
            ".endmodule".to_string(),
        ];

        let _counts = assembler.pass1(&lines);

        let use_trace = assembler
            .runtime_processing_traces()
            .iter()
            .find(|(pass, line_num, _)| *pass == 1 && *line_num == 2)
            .map(|(_, _, trace)| trace)
            .expect("trace for .use line should be recorded");

        assert_eq!(
            use_trace.requests(),
            &[ProcessingRequestKind::Opcore(OpcoreRequestKind::Statement)]
        );
    }

    #[test]
    fn live_assembly_path_records_opcore_trace_for_module_directive() {
        let mut assembler =
            Assembler::with_cpu_and_registry(CpuType::new("8085"), build_default_asm_registry());
        assembler.set_runtime_line_router(Some(make_runtime_line_router(ExecutionMode::Vm)));

        let lines = vec![".module main".to_string(), ".endmodule".to_string()];

        let counts = assembler.pass1(&lines);
        assert_eq!(counts.errors, 0);

        let module_trace = assembler
            .runtime_processing_traces()
            .iter()
            .find(|(pass, line_num, _)| *pass == 1 && *line_num == 1)
            .map(|(_, _, trace)| trace)
            .expect("trace for .module line should be recorded");

        assert_eq!(
            module_trace.requests(),
            &[ProcessingRequestKind::Opcore(OpcoreRequestKind::Statement)]
        );
    }

    #[test]
    fn live_assembly_path_records_asm_fallback_and_expr_handoff_for_instruction() {
        let mut assembler =
            Assembler::with_cpu_and_registry(CpuType::new("8085"), build_default_asm_registry());
        assembler.set_runtime_line_router(Some(make_runtime_line_router(ExecutionMode::Vm)));

        let lines = vec!["    MVI A,1+2".to_string()];

        let counts = assembler.pass1(&lines);
        assert_eq!(counts.errors, 0);

        let trace = assembler
            .runtime_processing_traces()
            .iter()
            .find(|(pass, line_num, _)| *pass == 1 && *line_num == 1)
            .map(|(_, _, trace)| trace)
            .expect("trace for instruction line should be recorded");

        assert_eq!(
            trace.requests(),
            &[
                ProcessingRequestKind::Opcore(OpcoreRequestKind::Statement),
                ProcessingRequestKind::Processor {
                    processor: "asm".to_string(),
                    kind: "statement".to_string(),
                },
                ProcessingRequestKind::Opcore(OpcoreRequestKind::Expr),
                ProcessingRequestKind::Opcore(OpcoreRequestKind::Expr),
            ]
        );
    }

    struct StubContext {
        symbols: SymbolTable,
    }

    impl AssemblerContext for StubContext {
        fn eval_expr(&self, _expr: &Expr) -> Result<i64, String> {
            Ok(0)
        }

        fn symbols(&self) -> &SymbolTable {
            &self.symbols
        }

        fn has_symbol(&self, _name: &str) -> bool {
            false
        }

        fn symbol_is_finalized(&self, _name: &str) -> Option<bool> {
            None
        }

        fn current_address(&self) -> u32 {
            0
        }

        fn pass(&self) -> u8 {
            1
        }
    }

    #[test]
    fn stub_handlers_link_cleanly_for_registry_test_modules() {
        let ctx = StubContext {
            symbols: SymbolTable::new(),
        };
        let family = StubFamilyHandler;
        let cpu = StubCpuHandler;
        let operands = StubOperands;
        assert!(matches!(
            family.encode_instruction("noop", &operands, &ctx),
            EncodeResult::NotFound
        ));
        assert!(matches!(
            cpu.encode_instruction("noop", &operands, &ctx),
            EncodeResult::NotFound
        ));
        assert!(family.parse_operands("noop", &[]).is_ok());
        assert!(cpu.resolve_operands("noop", &operands, &ctx).is_ok());
    }
}
