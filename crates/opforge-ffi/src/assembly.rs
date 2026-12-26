// SPDX-License-Identifier: GPL-3.0-or-later
//! Frozen v2 request and synchronous source and output adapters.
use super::*;
use api::io::{BinaryResourceReader, SourceProvider};
use std::io;
use std::sync::Arc;

pub const OPFORGE_SYNTAX_OPFORGE: u32 = 0;
pub const OPFORGE_SYNTAX_MOT: u32 = 1;
pub const OPFORGE_SOURCE_READ: u32 = 1;
pub const OPFORGE_SOURCE_STAT: u32 = 2;
pub const OPFORGE_SOURCE_LIST: u32 = 3;
pub const OPFORGE_SOURCE_CANONICALIZE: u32 = 4;
pub const OPFORGE_SOURCE_MISSING: u32 = 0;
pub const OPFORGE_SOURCE_OK: u32 = 1;
pub const OPFORGE_SOURCE_DIRECTORY: u32 = 2;
pub const OPFORGE_SOURCE_ERROR: u32 = 3;

#[repr(C)]
pub struct OpforgeSourceReply {
    pub data: *const u8,
    pub len: usize,
    pub entries: OpforgeStringList,
}

pub type OpforgeSourceCallback = unsafe extern "C" fn(
    operation: u32,
    path: *const c_char,
    reply: *mut OpforgeSourceReply,
    user_data: *mut c_void,
) -> u32;

#[repr(C)]
pub struct OpforgeAsmRequestV2 {
    pub base: OpforgeAsmRequest,
    pub syntax: u32,
    pub syntax_aliases: OpforgeStringList,
    pub srec_name_override: *const c_char,
    pub hunk_name_override: *const c_char,
    pub hunk_object_name_override: *const c_char,
    pub disable_runtime_traces: u8,
    pub source: Option<OpforgeSourceCallback>,
    pub source_user_data: *mut c_void,
    pub outputs: *const OpforgeOutputCallbacks,
    pub capture_outputs: u8,
}

#[derive(Clone, Debug)]
struct Provider {
    callback: OpforgeSourceCallback,
    context: *mut c_void,
}

// SAFETY: the C contract keeps the context alive and serializes each session
// family. The facade uses synchronous callbacks and never owns the context.
unsafe impl Send for Provider {}
unsafe impl Sync for Provider {}

impl Provider {
    fn request(&self, op: u32, path: &Path) -> io::Result<(bool, OpforgeSourceReply)> {
        let path = CString::new(path.to_str().ok_or(io::ErrorKind::InvalidInput)?)?;
        let mut reply = OpforgeSourceReply {
            data: std::ptr::null(),
            len: 0,
            entries: OpforgeStringList {
                items: std::ptr::null(),
                count: 0,
            },
        };
        // SAFETY: path and reply live across the call. The host retains its
        // reply storage until the next call or the end of this operation.
        match unsafe { (self.callback)(op, path.as_ptr(), &mut reply, self.context) } {
            OPFORGE_SOURCE_OK => Ok((false, reply)),
            OPFORGE_SOURCE_DIRECTORY if op == OPFORGE_SOURCE_STAT => Ok((true, reply)),
            OPFORGE_SOURCE_MISSING => Err(io::Error::new(
                io::ErrorKind::NotFound,
                format!("source not found: {}", path.to_string_lossy()),
            )),
            status => Err(io::Error::other(format!(
                "source callback failed for {} (operation {op}, status {status})",
                path.to_string_lossy()
            ))),
        }
    }

    fn bytes(&self, op: u32, path: &Path) -> io::Result<Vec<u8>> {
        let (_, reply) = self.request(op, path)?;
        if reply.len == 0 {
            return Ok(Vec::new());
        }
        if reply.data.is_null() || reply.len > isize::MAX as usize {
            return Err(io::Error::other("invalid source callback buffer"));
        }
        // SAFETY: the host promises len readable bytes. Copy before any more callbacks.
        Ok(unsafe { std::slice::from_raw_parts(reply.data, reply.len) }.to_vec())
    }
}

impl SourceProvider for Provider {
    fn owned_binary_reader(&self) -> Option<Arc<dyn BinaryResourceReader>> {
        Some(Arc::new(self.clone()))
    }
    fn read_string(&self, path: &Path) -> io::Result<String> {
        String::from_utf8(self.bytes(OPFORGE_SOURCE_READ, path)?)
            .map_err(|e| io::Error::new(io::ErrorKind::InvalidData, e))
    }
    fn read_bytes(&self, path: &Path) -> io::Result<Vec<u8>> {
        self.bytes(OPFORGE_SOURCE_READ, path)
    }
    fn is_file(&self, path: &Path) -> io::Result<bool> {
        self.request(OPFORGE_SOURCE_STAT, path).map(|(dir, _)| !dir)
    }
    fn is_dir(&self, path: &Path) -> io::Result<bool> {
        self.request(OPFORGE_SOURCE_STAT, path).map(|(dir, _)| dir)
    }
    fn read_dir(&self, path: &Path) -> io::Result<Vec<PathBuf>> {
        let (_, reply) = self.request(OPFORGE_SOURCE_LIST, path)?;
        let mut paths =
            parse_path_list(reply.entries, "source entries").map_err(io::Error::other)?;
        paths.sort();
        Ok(paths)
    }
    fn canonicalize(&self, path: &Path) -> io::Result<PathBuf> {
        let bytes = self.bytes(OPFORGE_SOURCE_CANONICALIZE, path)?;
        if bytes.is_empty() || bytes.contains(&0) {
            return Err(io::ErrorKind::InvalidData.into());
        }
        Ok(String::from_utf8(bytes).map_err(io::Error::other)?.into())
    }
}
impl BinaryResourceReader for Provider {
    fn read_bytes(&self, path: &Path) -> io::Result<Vec<u8>> {
        SourceProvider::read_bytes(self, path)
    }
    fn is_file(&self, path: &Path) -> bool {
        SourceProvider::is_file(self, path).unwrap_or(false)
    }
    fn canonicalize(&self, path: &Path) -> io::Result<PathBuf> {
        SourceProvider::canonicalize(self, path)
    }
}

#[derive(Clone, Default)]
pub(super) struct Delivery {
    sink: Option<MemoryOutputSink>,
    callbacks: Option<OpforgeOutputCallbacks>,
    capture: bool,
}

impl Delivery {
    pub(super) fn run(
        &self,
        run: impl FnOnce() -> Result<api::diagnostics::AsmRunReport, api::asm::AssemblerWorkflowError>,
    ) -> OpforgeAsmReport {
        // Also discard abandoned files after a caught panic. Prepared sessions
        // can share the sink, but never a report's owned bytes.
        if let Some(sink) = &self.sink {
            sink.clear();
        }
        let mut report = asm_report_from_workflow_result(run());
        if let Some(sink) = &self.sink {
            if report.status == OpforgeStatus::Ok {
                if self.capture {
                    report.outputs = sink
                        .files()
                        .into_iter()
                        .map(|(path, bytes)| (cstring(path.to_string_lossy()), bytes))
                        .collect();
                }
                if let Some(callbacks) = &self.callbacks {
                    if let Err(message) = emit_memory_outputs_to_callbacks(callbacks, sink) {
                        report.status = OpforgeStatus::AssembleError;
                        report.message = Some(cstring(message));
                        report.code = Some(cstring("asm.workflow.io"));
                    }
                }
            }
            sink.clear();
        }
        report
    }
}

fn build(request: *const OpforgeAsmRequestV2) -> Result<OpforgeAsmSession, FfiAsmReportError> {
    let req =
        unsafe { request.as_ref() }.ok_or_else(|| invalid_request_report("null v2 request"))?;
    let (path, mut config) = build_grouped_high_level_config(&req.base)?;
    if path.as_os_str().is_empty() {
        return Err(invalid_request_report("empty source.root_path"));
    }
    config.source.syntax = match req.syntax {
        OPFORGE_SYNTAX_OPFORGE => api::SourceSyntax::Opforge,
        OPFORGE_SYNTAX_MOT => api::SourceSyntax::Mot,
        _ => return Err(invalid_request_report("invalid source syntax")),
    };
    config.source.syntax_aliases =
        parse_string_list(req.syntax_aliases, "syntax_aliases").map_err(invalid_request_report)?;
    config.execution.collect_runtime_traces = req.disable_runtime_traces == 0;
    let name = |ptr| {
        opt_c_str(ptr)
            .map(|s| s.map(str::to_owned))
            .map_err(invalid_request_report)
    };
    config.output.list_name_override = name(req.base.output.list_name_override)?;
    config.output.hex_name_override = name(req.base.output.hex_name_override)?;
    config.output.srec_name_override = name(req.srec_name_override)?;
    config.output.hunk_name_override = name(req.hunk_name_override)?;
    config.output.hunk_object_name_override = name(req.hunk_object_name_override)?;
    if let Some(callback) = req.source {
        config.source.source_provider = Some(Arc::new(Provider {
            callback,
            context: req.source_user_data,
        }));
    }
    let callbacks = unsafe { req.outputs.as_ref() }.copied();
    if callbacks.is_some_and(|c| c.write_file.is_none()) {
        return Err(invalid_request_report("missing write_file callback"));
    }
    let capture = req.capture_outputs != 0;
    let sink = (capture || callbacks.is_some()).then(MemoryOutputSink::new);
    if let Some(sink) = &sink {
        config.output.output_sink = Some(Arc::new(sink.clone()));
    }
    Ok(OpforgeAsmSession {
        session: api::asm::AssemblerSession::with_config(path, config),
        delivery: Delivery {
            sink,
            callbacks,
            capture,
        },
    })
}

#[no_mangle]
/// # Safety
/// request is null or writable for one full v2 request.
pub unsafe extern "C" fn opforge_asm_request_v2_init(request: *mut OpforgeAsmRequestV2) {
    if !request.is_null() {
        // All fields are integers, raw pointers or nullable function pointers.
        unsafe { request.write_bytes(0, 1) };
    }
}

fn one_shot(
    request: *const OpforgeAsmRequestV2,
    check: bool,
    name: &'static str,
) -> *mut OpforgeAsmReport {
    ffi_report_boundary(name, || {
        ffi_test_maybe_panic(name);
        into_ffi_asm_report(build(request).map(|s| {
            s.delivery.run(|| {
                if check {
                    s.session.check()
                } else {
                    s.session.assemble()
                }
            })
        }))
    })
}

#[no_mangle]
/// # Safety
/// All request storage and callbacks must satisfy the v2 contract in opforge.h.
pub unsafe extern "C" fn opforge_asm_assemble_v2(
    request: *const OpforgeAsmRequestV2,
) -> *mut OpforgeAsmReport {
    one_shot(request, false, "opforge_asm_assemble_v2")
}
#[no_mangle]
/// # Safety
/// All request storage and callbacks must satisfy the v2 contract in opforge.h.
pub unsafe extern "C" fn opforge_asm_check_v2(
    request: *const OpforgeAsmRequestV2,
) -> *mut OpforgeAsmReport {
    one_shot(request, true, "opforge_asm_check_v2")
}
#[no_mangle]
/// # Safety
/// out must be writable. Keep callbacks and contexts valid for all descendants.
pub unsafe extern "C" fn opforge_asm_session_create_v2(
    request: *const OpforgeAsmRequestV2,
    out: *mut *mut OpforgeAsmSession,
) -> *mut OpforgeAsmReport {
    ffi_report_boundary("opforge_asm_session_create_v2", || {
        if out.is_null() {
            return into_report_handle(invalid_request_asm_report("null out_session"));
        }
        unsafe { out.write(std::ptr::null_mut()) };
        into_ffi_asm_report(build(request).map(|session| {
            let report = OpforgeAsmReport::ok(Vec::new(), 0, 0, 0, 0);
            unsafe { out.write(into_session_handle(session)) };
            report
        }))
    })
}

#[cfg(feature = "panic-test-hooks")]
#[no_mangle]
pub extern "C" fn opforge_test_force_next_assemble_v2_panic() {
    ffi_test_hooks::arm("opforge_asm_assemble_v2");
}
