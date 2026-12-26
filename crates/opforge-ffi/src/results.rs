// SPDX-License-Identifier: GPL-3.0-or-later
//! Owned projections. Returned pointers are formed only when queried, so
//! cloning a failed preparation report cannot leave dangling views.
use super::*;

#[repr(C)]
#[derive(Default)]
pub struct OpforgeOutputViewV2 {
    pub path: *const c_char,
    pub data: *const u8,
    pub len: usize,
}

#[repr(C)]
#[derive(Default)]
pub struct OpforgeSymbolViewV2 {
    pub name: *const c_char,
    pub module_id: *const c_char,
    pub value: u32,
    pub is_variable: u8,
    pub is_public: u8,
    pub updated: u8,
}

#[repr(C)]
#[derive(Default)]
pub struct OpforgeOriginViewV2 {
    pub file: *const c_char,
    pub unexpanded: *const c_char,
    pub line: u32,
    pub syntax: u32,
    pub generated: u8,
    pub continuation: u8,
    pub macro_scope: u8,
    pub caller_relative: u8,
}

#[repr(C)]
#[derive(Default)]
pub struct OpforgeTraceViewV2 {
    pub trace: *const OpforgeProcessingTrace,
    pub line: u32,
    pub pass: u8,
}

fn ptr(text: Option<&CString>) -> *const c_char {
    text.map_or(std::ptr::null(), |s| s.as_ptr())
}
fn paths(files: &[PathBuf]) -> Vec<CString> {
    files.iter().map(|p| cstring(p.to_string_lossy())).collect()
}
fn lines(source: &[String]) -> Vec<CString> {
    source.iter().map(|s| cstring(s.as_str())).collect()
}

#[derive(Clone)]
struct Symbol {
    name: CString,
    module: Option<CString>,
    value: u32,
    variable: bool,
    public: bool,
    updated: bool,
}

#[derive(Default, Clone)]
pub(super) struct RunData {
    previews: Vec<(CString, CString, u32, bool)>,
    sources: Vec<CString>,
    dependencies: Vec<CString>,
    symbols: Vec<Symbol>,
    traces: Vec<(u8, u32, OpforgeProcessingTrace)>,
    lockstep: Option<OpforgeLockstepReport>,
}

impl RunData {
    fn new(
        source: &[String],
        traces: &[(u8, u32, api::processing::LineProcessingTrace)],
        lockstep: &api::lockstep::LockstepReport,
    ) -> Self {
        Self {
            sources: lines(source),
            traces: traces
                .iter()
                .map(|(pass, line, t)| (*pass, *line, OpforgeProcessingTrace::from_trace(t)))
                .collect(),
            lockstep: Some(OpforgeLockstepReport::from_report(lockstep)),
            ..Default::default()
        }
    }
}

pub(super) fn asm_report_from_workflow_result(
    result: Result<api::diagnostics::AsmRunReport, api::asm::AssemblerWorkflowError>,
) -> OpforgeAsmReport {
    match result {
        Ok(r) => {
            let mut report = OpforgeAsmReport::ok(
                r.diagnostics().to_vec(),
                r.error_count(),
                r.warning_count(),
                r.lockstep_report().matches().len(),
                r.lockstep_report().divergences().len(),
            );
            report.run = RunData::new(
                r.source_lines(),
                r.runtime_processing_traces(),
                r.lockstep_report(),
            );
            report.run.dependencies = paths(r.dependency_files());
            report.run.symbols = r
                .symbols()
                .iter()
                .map(|s| Symbol {
                    name: cstring(s.name.as_str()),
                    module: s.module_id.as_deref().map(cstring),
                    value: s.val,
                    variable: s.rw,
                    public: s.visibility == api::diagnostics::SymbolVisibility::Public,
                    updated: s.updated,
                })
                .collect();
            report
        }
        Err(err) => {
            use api::asm::AssemblerWorkflowErrorKind::*;
            let status = match err.kind() {
                InvalidRequest | InvalidArgument => OpforgeStatus::InvalidRequest,
                _ => OpforgeStatus::AssembleError,
            };
            let mut report = if let Some(e) = err.as_assemble() {
                let (errors, warnings) = diagnostic_counts(e.diagnostics());
                let mut report = OpforgeAsmReport::error(
                    status,
                    e.diagnostics().to_vec(),
                    errors,
                    warnings,
                    e.lockstep_report().matches().len(),
                    e.lockstep_report().divergences().len(),
                    e.to_string(),
                );
                report.run = RunData::new(
                    e.source_lines(),
                    e.runtime_processing_traces(),
                    e.lockstep_report(),
                );
                report
            } else {
                OpforgeAsmReport::error(status, Vec::new(), 0, 0, 0, 0, err.to_string())
            };
            report.code = Some(cstring(err.code()));
            report
        }
    }
}

#[derive(Default)]
pub(super) struct PreparedData {
    path: CString,
    module: CString,
    cpu: CString,
    root: Option<CString>,
    dependencies: Vec<CString>,
    origins: Vec<(Option<CString>, Option<CString>)>,
    files: Vec<(CString, Vec<CString>)>,
}

impl PreparedData {
    pub(super) fn new(p: &api::asm::PreparedAssemblySession) -> Self {
        let map = p.source_map();
        let mut files: Vec<_> = map
            .source_files
            .iter()
            .map(|(file, source)| (cstring(file.as_str()), lines(source)))
            .collect();
        files.sort_by(|a, b| a.0.cmp(&b.0));
        Self {
            path: cstring(p.root_path().to_string_lossy()),
            module: cstring(p.root_module_id()),
            cpu: cstring(p.cpu_name()),
            root: map.root_file.as_deref().map(cstring),
            dependencies: paths(p.dependency_files()),
            origins: map
                .origins()
                .iter()
                .map(|o| {
                    (
                        o.file.as_deref().map(cstring),
                        o.unexpanded.as_deref().map(cstring),
                    )
                })
                .collect(),
            files,
        }
    }
}

fn metadata<'a>(handle: *const OpforgePreparedAsmSession) -> Option<&'a PreparedData> {
    prepared_asm_session_ref(handle)?.metadata.as_ref()
}

macro_rules! query {
    ($name:ident, $ty:ty, $get:ident, $owner:ident $(, $index:ident)* => $result:ty, $value:expr) => {
        #[no_mangle]
        /// # Safety
        /// Pass null or a live matching handle. Returned pointers borrow this handle.
        pub unsafe extern "C" fn $name(handle: *const $ty, $($index: usize),*) -> $result {
            $get(handle).map(|$owner| $value).unwrap_or_default()
        }
    }
}
query!(opforge_asm_report_code, OpforgeAsmReport, report_ref, r => *const c_char, ptr(r.code.as_ref()));
query!(opforge_diag_source_from_asm_report, OpforgeAsmReport, report_ref, r,i => *const c_char, ptr(r.diagnostic_details.get(i).and_then(|d| d.source.as_ref())));
query!(opforge_asm_report_source_line_count, OpforgeAsmReport, report_ref, r => usize, r.run.sources.len());
query!(opforge_asm_report_source_line, OpforgeAsmReport, report_ref, r,i => *const c_char, ptr(r.run.sources.get(i)));
query!(opforge_asm_report_output_count, OpforgeAsmReport, report_ref, r => usize, r.outputs.len());
query!(opforge_asm_report_output, OpforgeAsmReport, report_ref, r,i => OpforgeOutputViewV2,
    r.outputs.get(i).map(|(path,data)| OpforgeOutputViewV2 { path: path.as_ptr(), data: data.as_ptr(), len: data.len() }).unwrap_or_default());
query!(opforge_asm_report_symbol_count, OpforgeAsmReport, report_ref, r => usize, r.run.symbols.len());
query!(opforge_asm_report_symbol, OpforgeAsmReport, report_ref, r,i => OpforgeSymbolViewV2,
    r.run.symbols.get(i).map(|s| OpforgeSymbolViewV2 { name: s.name.as_ptr(), module_id: ptr(s.module.as_ref()), value: s.value, is_variable: s.variable.into(), is_public: s.public.into(), updated: s.updated.into() }).unwrap_or_default());
query!(opforge_asm_report_dependency_count, OpforgeAsmReport, report_ref, r => usize, r.run.dependencies.len());
query!(opforge_asm_report_dependency, OpforgeAsmReport, report_ref, r,i => *const c_char, ptr(r.run.dependencies.get(i)));
query!(opforge_asm_report_trace_count, OpforgeAsmReport, report_ref, r => usize, r.run.traces.len());
query!(opforge_asm_report_trace, OpforgeAsmReport, report_ref, r,i => OpforgeTraceViewV2,
    r.run.traces.get(i).map(|(pass,line,trace)| OpforgeTraceViewV2 { trace, line: *line, pass: *pass }).unwrap_or_default());
query!(opforge_asm_report_lockstep, OpforgeAsmReport, report_ref, r => *const OpforgeLockstepReport, r.run.lockstep.as_ref().map_or(std::ptr::null(), std::ptr::from_ref));
query!(opforge_prepared_error, OpforgePreparedAsmSession, prepared_asm_session_ref, p => *const OpforgeAsmReport, p.failure.as_ref().map_or(std::ptr::null(),std::ptr::from_ref));
query!(opforge_prepared_root_path, OpforgePreparedAsmSession, metadata, m => *const c_char, m.path.as_ptr());
query!(opforge_prepared_root_module_id, OpforgePreparedAsmSession, metadata, m => *const c_char, m.module.as_ptr());
query!(opforge_prepared_cpu_name, OpforgePreparedAsmSession, metadata, m => *const c_char, m.cpu.as_ptr());
query!(opforge_prepared_root_file, OpforgePreparedAsmSession, metadata, m => *const c_char, ptr(m.root.as_ref()));
query!(opforge_prepared_dependency_count, OpforgePreparedAsmSession, metadata, m => usize, m.dependencies.len());
query!(opforge_prepared_dependency, OpforgePreparedAsmSession, metadata, m,i => *const c_char, ptr(m.dependencies.get(i)));
query!(opforge_prepared_origin_count, OpforgePreparedAsmSession, metadata, m => usize, m.origins.len());
query!(opforge_prepared_file_count, OpforgePreparedAsmSession, metadata, m => usize, m.files.len());
query!(opforge_prepared_file_path, OpforgePreparedAsmSession, metadata, m,i => *const c_char, ptr(m.files.get(i).map(|f| &f.0)));
query!(opforge_prepared_file_line_count, OpforgePreparedAsmSession, metadata, m,i => usize, m.files.get(i).map_or(0, |f| f.1.len()));
query!(opforge_prepared_file_line, OpforgePreparedAsmSession, metadata, m,i,j => *const c_char, ptr(m.files.get(i).and_then(|f| f.1.get(j))));

#[no_mangle]
/// # Safety
/// Pass null or a live prepared handle. Returned strings borrow the handle.
pub unsafe extern "C" fn opforge_prepared_origin(
    handle: *const OpforgePreparedAsmSession,
    index: usize,
) -> OpforgeOriginViewV2 {
    prepared_asm_session_ref(handle)
        .and_then(|p| {
            let o = p.prepared.as_ref()?.source_map().origins().get(index)?;
            let (file, unexpanded) = p.metadata.as_ref()?.origins.get(index)?;
            Some(OpforgeOriginViewV2 {
                file: ptr(file.as_ref()),
                unexpanded: ptr(unexpanded.as_ref()),
                line: o.line,
                syntax: match o.syntax {
                    api::SourceSyntax::Opforge => OPFORGE_SYNTAX_OPFORGE,
                    api::SourceSyntax::Mot => OPFORGE_SYNTAX_MOT,
                },
                generated: o.is_generated().into(),
                continuation: o.is_continuation().into(),
                macro_scope: o.is_macro_scope().into(),
                caller_relative: o.is_caller_relative().into(),
            })
        })
        .unwrap_or_default()
}

#[repr(C)]
#[derive(Default)]
pub struct OpforgeExpansionViewV2 {
    pub definition: *const c_char,
    pub replacement: *const c_char,
    pub body_line: u32,
    pub bundled: u8,
}

#[no_mangle]
/// # Safety
/// Pass a live prepared handle and count readable u32 line numbers.
pub unsafe extern "C" fn opforge_prepared_preview_statements(
    handle: *const OpforgePreparedAsmSession,
    lines: *const u32,
    count: usize,
) -> *mut OpforgeAsmReport {
    ffi_report_boundary("opforge_prepared_preview_statements", || {
        let Some(p) = prepared_asm_session_ref(handle) else {
            return into_report_handle(invalid_request_asm_report("null prepared handle"));
        };
        if let Some(error) = &p.failure {
            return into_report_handle(error.clone());
        }
        let Some(prepared) = &p.prepared else {
            return into_report_handle(invalid_request_asm_report("missing prepared session"));
        };
        if lines.is_null()
            || count == 0
            || count > isize::MAX as usize / std::mem::size_of::<api::asm::StatementExpansion>()
        {
            return into_report_handle(invalid_request_asm_report("invalid preview line array"));
        }
        let lines = unsafe { std::slice::from_raw_parts(lines, count) };
        let mut report = OpforgeAsmReport::ok(Vec::new(), 0, 0, 0, 0);
        match prepared.preview_statements(lines) {
            Ok(Some(items)) => {
                for item in items {
                    let (definition, bundled) = match item.definition {
                        api::asm::StatementDefinition::File(path) => (cstring(path), false),
                        api::asm::StatementDefinition::Bundled(source) => (cstring(source), true),
                    };
                    report.run.previews.push((
                        definition,
                        cstring(item.replacement),
                        item.body_line,
                        bundled,
                    ));
                }
            }
            Ok(None) => {}
            Err(err) => return into_report_handle(asm_report_from_workflow_result(Err(err))),
        }
        into_report_handle(report)
    })
}
query!(opforge_asm_report_expansion_count, OpforgeAsmReport, report_ref, r => usize, r.run.previews.len());
query!(opforge_asm_report_expansion, OpforgeAsmReport, report_ref, r,i => OpforgeExpansionViewV2,
    r.run.previews.get(i).map(|(def, text, line, bundled)| OpforgeExpansionViewV2 {
        definition: def.as_ptr(), replacement: text.as_ptr(), body_line: *line, bundled: (*bundled).into()
    }).unwrap_or_default());
