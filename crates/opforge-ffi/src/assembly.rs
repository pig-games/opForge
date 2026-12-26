// SPDX-License-Identifier: GPL-3.0-or-later
//! Assembly request and synchronous source and output adapters.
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

fn emit_memory_outputs_to_callbacks(
    callbacks: &OpforgeOutputCallbacks,
    directories: &[PathBuf],
    files: &[(PathBuf, Vec<u8>)],
) -> Result<(), String> {
    if directories.is_empty() && files.is_empty() {
        return Ok(());
    }

    let write_file = callbacks.write_file.ok_or_else(|| {
        "write_file callback must not be null when output callbacks are provided".to_string()
    })?;

    for dir in directories {
        if let Some(create_dir) = callbacks.create_dir {
            let dir = CString::new(dir.to_string_lossy().replace('\0', " "))
                .expect("sanitized output directory should not contain NULs");
            let ok = unsafe { create_dir(dir.as_ptr(), callbacks.user_data) };
            if ok == 0 {
                return Err(format!(
                    "create_dir callback rejected output directory {}",
                    dir.to_string_lossy()
                ));
            }
        }
    }

    for (path, bytes) in files {
        let path = CString::new(path.to_string_lossy().replace('\0', " "))
            .expect("sanitized output path should not contain NULs");
        let ok = unsafe {
            write_file(
                path.as_ptr(),
                bytes.as_ptr(),
                bytes.len(),
                callbacks.user_data,
            )
        };
        if ok == 0 {
            return Err(format!(
                "write_file callback rejected output path {}",
                path.to_string_lossy()
            ));
        }
    }

    Ok(())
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
        let Some(sink) = &self.sink else {
            return report;
        };
        if report.status != OpforgeStatus::Ok {
            sink.clear();
            return report;
        }

        // Snapshot once. Never hold a sink lock while calling the host.
        let directories = sink.directories();
        let files = sink.files();
        let has_outputs = !(directories.is_empty() && files.is_empty());
        sink.clear();
        if let Some(callbacks) = &self.callbacks {
            if let Err(message) = emit_memory_outputs_to_callbacks(callbacks, &directories, &files)
            {
                report.status = OpforgeStatus::AssembleError;
                report.message = Some(cstring(message));
                report.code = Some(cstring("asm.workflow.io"));
            }
        } else if !self.capture && has_outputs {
            report.status = OpforgeStatus::InvalidRequest;
            report.message = Some(cstring(
                "memory input produced outputs without capture or callbacks",
            ));
            report.code = Some(cstring("asm.workflow.invalid_request"));
        }
        if self.capture {
            report.outputs = files
                .into_iter()
                .map(|(path, bytes)| (cstring(path.to_string_lossy()), bytes))
                .collect();
        }
        report
    }
}

fn build(request: *const OpforgeAsmRequest) -> Result<OpforgeAsmSession, FfiAsmReportError> {
    if request.is_null()
        || unsafe { request.cast::<usize>().read() } != size_of::<OpforgeAsmRequest>()
    {
        return Err(invalid_request_report(
            "null request or incorrect struct_size",
        ));
    }
    // SAFETY: the caller supplies an initialized request of the checked size.
    let req = unsafe { &*request };
    let (path, mut config) = assembly_config(req).map_err(invalid_request_report)?;
    let text = opt_c_str(req.source.text).map_err(invalid_request_report)?;
    match (req.source.provider, text) {
        (Some(_), Some(_)) => {
            return Err(invalid_request_report(
                "set only one of source.text and source.provider",
            ))
        }
        (Some(callback), None) => {
            config.source.source_provider = Some(Arc::new(Provider {
                callback,
                context: req.source.user_data,
            }))
        }
        (None, Some(text)) => {
            config.source.source_provider = Some(Arc::from(
                MemorySourceProvider::new()
                    .with_file(path.clone(), text.to_owned())
                    .with_fs_fallback(),
            ))
        }
        (None, None) => {}
    }
    let callbacks = unsafe { req.output.callbacks.as_ref() }.copied();
    let capture = req.output.capture_outputs != 0;
    let sink = (capture || callbacks.is_some() || config.source.source_provider.is_some())
        .then(MemoryOutputSink::new);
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
/// For a matching size, request must be null or writable for one request.
pub unsafe extern "C" fn opforge_asm_request_init(
    request: *mut OpforgeAsmRequest,
    size: usize,
) -> OpforgeStatus {
    if request.is_null() || size != size_of::<OpforgeAsmRequest>() {
        return OpforgeStatus::InvalidRequest;
    }
    unsafe { request.write(OpforgeAsmRequest::default()) };
    OpforgeStatus::Ok
}

fn one_shot(
    request: *const OpforgeAsmRequest,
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
/// All request storage and callbacks must satisfy the contract in opforge.h.
pub unsafe extern "C" fn opforge_asm_assemble(
    request: *const OpforgeAsmRequest,
) -> *mut OpforgeAsmReport {
    one_shot(request, false, "opforge_asm_assemble")
}
#[no_mangle]
/// # Safety
/// All request storage and callbacks must satisfy the contract in opforge.h.
pub unsafe extern "C" fn opforge_asm_check(
    request: *const OpforgeAsmRequest,
) -> *mut OpforgeAsmReport {
    one_shot(request, true, "opforge_asm_check")
}
#[no_mangle]
/// # Safety
/// out must be writable. Keep callbacks and contexts valid for all descendants.
pub unsafe extern "C" fn opforge_asm_session_create(
    request: *const OpforgeAsmRequest,
    out: *mut *mut OpforgeAsmSession,
) -> *mut OpforgeAsmReport {
    ffi_report_boundary("opforge_asm_session_create", || {
        if out.is_null() {
            return into_report_handle(invalid_request_asm_report("null out_session"));
        }
        unsafe { out.write(std::ptr::null_mut()) };
        ffi_test_maybe_panic("opforge_asm_session_create");
        into_ffi_asm_report(build(request).map(|session| {
            let report = OpforgeAsmReport::ok(Vec::new(), 0, 0, 0, 0);
            unsafe { out.write(into_session_handle(session)) };
            report
        }))
    })
}
