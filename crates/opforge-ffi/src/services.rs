// SPDX-License-Identifier: GPL-3.0-or-later
//! In-memory host services over the stable Rust facade.
use super::*;
use api::formatter::{
    CaseStyle, FormatterConfig, FormatterEngine, IndentChar, LabelCaseStyle, LabelColonStyle,
};

#[repr(C)]
#[derive(Clone, Copy)]
pub struct OpforgeFormatterConfig {
    pub struct_size: usize,
    pub preserve_line_endings: u8,
    pub preserve_final_newline: u8,
    pub align_unlabeled_instructions: u8,
    pub split_long_label_instructions: u8,
    pub label_alignment_column: usize,
    pub max_consecutive_blank_lines: usize,
    pub indent_char: u32,
    pub label_colon_style: u32,
    pub directive_case: u32,
    pub mnemonic_case: u32,
    pub register_case: u32,
    pub hex_literal_case: u32,
    pub label_case: u32,
    pub routine_label_case: u32,
    pub data_label_case: u32,
    pub constant_label_case: u32,
}

fn case_value(style: CaseStyle) -> u32 {
    match style {
        CaseStyle::Keep => 0,
        CaseStyle::Upper => 1,
        CaseStyle::Lower => 2,
    }
}
fn label_case_value(style: LabelCaseStyle) -> u32 {
    match style {
        LabelCaseStyle::Keep => 0,
        LabelCaseStyle::Upper => 1,
        LabelCaseStyle::Lower => 2,
        LabelCaseStyle::LowerCamel => 3,
        LabelCaseStyle::UpperCamel => 4,
        LabelCaseStyle::UpperSnake => 5,
    }
}
fn case(value: u32) -> Result<CaseStyle, String> {
    match value {
        0 => Ok(CaseStyle::Keep),
        1 => Ok(CaseStyle::Upper),
        2 => Ok(CaseStyle::Lower),
        _ => Err("invalid case style".into()),
    }
}
fn label_case(value: u32) -> Result<LabelCaseStyle, String> {
    match value {
        0 => Ok(LabelCaseStyle::Keep),
        1 => Ok(LabelCaseStyle::Upper),
        2 => Ok(LabelCaseStyle::Lower),
        3 => Ok(LabelCaseStyle::LowerCamel),
        4 => Ok(LabelCaseStyle::UpperCamel),
        5 => Ok(LabelCaseStyle::UpperSnake),
        _ => Err("invalid label case style".into()),
    }
}

impl Default for OpforgeFormatterConfig {
    fn default() -> Self {
        let c = FormatterConfig::default();
        Self {
            struct_size: std::mem::size_of::<Self>(),
            preserve_line_endings: u8::from(c.preserve_line_endings),
            preserve_final_newline: u8::from(c.preserve_final_newline),
            align_unlabeled_instructions: u8::from(c.align_unlabeled_instructions),
            split_long_label_instructions: u8::from(c.split_long_label_instructions),
            label_alignment_column: c.label_alignment_column,
            max_consecutive_blank_lines: c.max_consecutive_blank_lines,
            indent_char: match c.indent_char {
                IndentChar::Space => 0,
                IndentChar::Tab => 1,
            },
            label_colon_style: match c.label_colon_style {
                LabelColonStyle::Keep => 0,
                LabelColonStyle::With => 1,
                LabelColonStyle::Without => 2,
            },
            directive_case: case_value(c.directive_case),
            mnemonic_case: case_value(c.mnemonic_case),
            register_case: case_value(c.register_case),
            hex_literal_case: case_value(c.hex_literal_case),
            label_case: label_case_value(c.label_case),
            routine_label_case: label_case_value(c.routine_label_case),
            data_label_case: label_case_value(c.data_label_case),
            constant_label_case: label_case_value(c.constant_label_case),
        }
    }
}

impl OpforgeFormatterConfig {
    fn checked(self) -> Result<FormatterConfig, String> {
        if self.label_alignment_column == 0 {
            return Err("label_alignment_column must be positive".into());
        }
        Ok(FormatterConfig {
            preserve_line_endings: match self.preserve_line_endings {
                0 => false,
                1 => true,
                _ => return Err("invalid preserve_line_endings".into()),
            },
            preserve_final_newline: match self.preserve_final_newline {
                0 => false,
                1 => true,
                _ => return Err("invalid preserve_final_newline".into()),
            },
            align_unlabeled_instructions: match self.align_unlabeled_instructions {
                0 => false,
                1 => true,
                _ => return Err("invalid align_unlabeled_instructions".into()),
            },
            split_long_label_instructions: match self.split_long_label_instructions {
                0 => false,
                1 => true,
                _ => return Err("invalid split_long_label_instructions".into()),
            },
            label_alignment_column: self.label_alignment_column,
            max_consecutive_blank_lines: self.max_consecutive_blank_lines,
            indent_char: match self.indent_char {
                0 => IndentChar::Space,
                1 => IndentChar::Tab,
                _ => return Err("invalid indent_char".into()),
            },
            label_colon_style: match self.label_colon_style {
                0 => LabelColonStyle::Keep,
                1 => LabelColonStyle::With,
                2 => LabelColonStyle::Without,
                _ => return Err("invalid label_colon_style".into()),
            },
            directive_case: case(self.directive_case)?,
            mnemonic_case: case(self.mnemonic_case)?,
            register_case: case(self.register_case)?,
            hex_literal_case: case(self.hex_literal_case)?,
            label_case: label_case(self.label_case)?,
            routine_label_case: label_case(self.routine_label_case)?,
            data_label_case: label_case(self.data_label_case)?,
            constant_label_case: label_case(self.constant_label_case)?,
        })
    }
}

/// Owned text result. Pointers returned by accessors live until free.
pub struct OpforgeServiceReport {
    status: OpforgeStatus,
    text: CString,
    message: Option<CString>,
    diagnostics: Vec<(usize, CString)>,
}
fn service_result(
    f: impl FnOnce() -> Result<OpforgeServiceReport, String>,
) -> *mut OpforgeServiceReport {
    let result = panic::catch_unwind(AssertUnwindSafe(f));
    let report = match result {
        Ok(Ok(report)) => report,
        Ok(Err(message)) => OpforgeServiceReport {
            status: OpforgeStatus::InvalidRequest,
            text: cstring(""),
            message: Some(cstring(message)),
            diagnostics: Vec::new(),
        },
        Err(_) => OpforgeServiceReport {
            status: OpforgeStatus::InvalidRequest,
            text: cstring(""),
            message: Some(cstring("internal panic in host service")),
            diagnostics: Vec::new(),
        },
    };
    Box::into_raw(Box::new(report))
}
fn text_result(text: String) -> OpforgeServiceReport {
    OpforgeServiceReport {
        status: OpforgeStatus::Ok,
        text: cstring(text),
        message: None,
        diagnostics: Vec::new(),
    }
}

/// Initialize every setting to the Rust formatter defaults.
/// # Safety
/// `config` must point to writable storage for this complete struct.
#[no_mangle]
pub unsafe extern "C" fn opforge_formatter_config_init(
    config: *mut OpforgeFormatterConfig,
    size: usize,
) -> OpforgeStatus {
    if config.is_null() || size != size_of::<OpforgeFormatterConfig>() {
        return OpforgeStatus::InvalidRequest;
    }
    unsafe {
        config.write(OpforgeFormatterConfig::default());
    }
    OpforgeStatus::Ok
}

/// Format UTF-8 source entirely in memory. Null config selects defaults.
/// # Safety
/// Non-null inputs must be valid for reads; source must be NUL-terminated UTF-8.
#[no_mangle]
pub unsafe extern "C" fn opforge_formatter_format_source(
    source: *const c_char,
    config: *const OpforgeFormatterConfig,
) -> *mut OpforgeServiceReport {
    service_result(|| {
        let source = opt_c_str(source)?.ok_or("source is required")?;
        let config = if config.is_null() {
            FormatterConfig::default()
        } else {
            if unsafe { config.cast::<usize>().read() } != size_of::<OpforgeFormatterConfig>() {
                return Err("formatter config size mismatch".into());
            }
            unsafe { *config }.checked()?
        };
        let output = FormatterEngine::new(config).format_source_with_diagnostics(source);
        let mut report = text_result(output.rendered);
        report.diagnostics = output
            .diagnostics
            .into_iter()
            .map(|d| (d.line_number, cstring(d.message)))
            .collect();
        Ok(report)
    })
}

/// Render builtin CPU support or capability reports with the Rust facade.
/// kind: 0 CPU support, 1 capabilities. format: 0 text, 1 JSON.
#[no_mangle]
pub extern "C" fn opforge_registry_report(kind: u32, format: u32) -> *mut OpforgeServiceReport {
    service_result(|| {
        let registry = api::registry::default_asm_registry();
        let profile = if cfg!(debug_assertions) {
            "debug"
        } else {
            "release"
        };
        let text = match (kind, format) {
            (0, 0) => api::registry::cpusupport_report(&registry),
            (0, 1) => api::registry::cpusupport_report_json(&registry).to_string(),
            (1, 0) => {
                api::registry::capabilities_report(&registry, env!("CARGO_PKG_VERSION"), profile)
            }
            (1, 1) => api::registry::capabilities_report_json(
                &registry,
                env!("CARGO_PKG_VERSION"),
                profile,
            ),
            _ => return Err("invalid registry report kind or format".into()),
        };
        Ok(text_result(text))
    })
}

/// Resolve an optional CPU override using the facade's default CPU.
/// # Safety
/// Non-null name must be NUL-terminated UTF-8.
#[no_mangle]
pub unsafe extern "C" fn opforge_registry_resolve_target(
    name: *const c_char,
) -> *mut OpforgeServiceReport {
    service_result(|| {
        let registry = api::registry::default_asm_registry();
        let cpu = api::registry::resolve_target_cpu(
            &registry,
            opt_c_str(name)?,
            api::registry::default_cpu(),
        )
        .map_err(|e| e.to_string())?;
        Ok(text_result(cpu.as_str().to_string()))
    })
}

/// Scan source directives and resolve the selected line through the facade.
/// # Safety
/// Lines and optional default CPU must satisfy the header's UTF-8 contract.
#[no_mangle]
pub unsafe extern "C" fn opforge_registry_cpu_for_line(
    lines: OpforgeStringList,
    line: u32,
    default_cpu: *const c_char,
) -> *mut OpforgeServiceReport {
    service_result(|| {
        if line == 0 || lines.count > u32::MAX as usize {
            return Err("invalid CPU scan line or count".into());
        }
        let registry = api::registry::default_asm_registry();
        let fallback = api::registry::resolve_target_cpu(
            &registry,
            opt_c_str(default_cpu)?,
            api::registry::default_cpu(),
        )
        .map_err(|e| e.to_string())?;
        let lines = parse_string_list(lines, "lines")?;
        let transitions = api::registry::scan_cpu_transitions(&lines, &registry);
        let cpu = api::registry::resolve_cpu_for_line(line, &transitions, Some(fallback));
        Ok(text_result(cpu.as_str().to_string()))
    })
}

/// Route a line through the facade editor boundary with the default runtime.
/// The result uses the existing opasm process-report accessors and free function.
/// # Safety
/// Non-null line must be NUL-terminated UTF-8.
#[no_mangle]
pub unsafe extern "C" fn opforge_editor_route_line(
    line: *const c_char,
    line_num: u32,
) -> *mut OpforgeOpasmProcessReport {
    let result = panic::catch_unwind(AssertUnwindSafe(|| {
        let line = opt_c_str(line)?.ok_or("line is required")?;
        let (ast, trace) = api::processing::editor_route_line(line, line_num)
            .map_err(|error| error.to_string())?;
        Ok::<_, String>(OpforgeOpasmProcessReport {
            parsed: OpforgeOpasmParseReport::ok(
                api::opcore::portable::PortableLineAst::from_core_line_ast(&ast),
            ),
            processing_trace: OpforgeProcessingTrace::from_trace(&trace),
            lockstep_report: OpforgeLockstepReport {
                matches: Vec::new(),
                divergences: Vec::new(),
            },
            trace_request_count: trace.requests().len(),
            lockstep_match_count: 0,
            lockstep_divergence_count: 0,
        })
    }));
    let report = match result {
        Ok(Ok(report)) => report,
        Ok(Err(message)) => OpforgeOpasmProcessReport::error(message, line_num, 0, 0),
        Err(_) => {
            OpforgeOpasmProcessReport::error("internal panic in editor routing", line_num, 0, 0)
        }
    };
    Box::into_raw(Box::new(report))
}

/// Read a service report; null returns the empty/invalid default.
/// # Safety
/// Non-null report must be a live service report.
#[no_mangle]
pub unsafe extern "C" fn opforge_service_report_status(
    report: *const OpforgeServiceReport,
) -> OpforgeStatus {
    unsafe { report.as_ref() }.map_or(OpforgeStatus::InvalidRequest, |r| r.status)
}

/// Read a service report; null returns the empty/invalid default.
/// # Safety
/// Non-null report must be a live service report.
#[no_mangle]
pub unsafe extern "C" fn opforge_service_report_text(
    report: *const OpforgeServiceReport,
) -> *const c_char {
    unsafe { report.as_ref() }.map_or(std::ptr::null(), |r| r.text.as_ptr())
}

/// Read a service report; null returns the empty/invalid default.
/// # Safety
/// Non-null report must be a live service report.
#[no_mangle]
pub unsafe extern "C" fn opforge_service_report_message(
    report: *const OpforgeServiceReport,
) -> *const c_char {
    unsafe { report.as_ref() }.map_or(std::ptr::null(), |r| {
        r.message.as_ref().map_or(std::ptr::null(), |m| m.as_ptr())
    })
}

/// Read a service report; null returns the empty/invalid default.
/// # Safety
/// Non-null report must be a live service report.
#[no_mangle]
pub unsafe extern "C" fn opforge_service_report_diagnostic_count(
    report: *const OpforgeServiceReport,
) -> usize {
    unsafe { report.as_ref() }.map_or(0, |r| r.diagnostics.len())
}

/// Read formatter diagnostics; null or invalid index returns an empty value.
/// # Safety
/// Non-null report must be a live service report.
#[no_mangle]
pub unsafe extern "C" fn opforge_service_report_diagnostic_line(
    report: *const OpforgeServiceReport,
    index: usize,
) -> usize {
    unsafe { report.as_ref() }
        .and_then(|r| r.diagnostics.get(index))
        .map_or(0, |d| d.0)
}

/// Read formatter diagnostics; null or invalid index returns an empty value.
/// # Safety
/// Non-null report must be a live service report.
#[no_mangle]
pub unsafe extern "C" fn opforge_service_report_diagnostic_message(
    report: *const OpforgeServiceReport,
    index: usize,
) -> *const c_char {
    unsafe { report.as_ref() }
        .and_then(|r| r.diagnostics.get(index))
        .map_or(std::ptr::null(), |d| d.1.as_ptr())
}

/// Free a service report. Null is accepted.
/// # Safety
/// A non-null pointer must be an unfreed service report returned by this library.
#[no_mangle]
pub unsafe extern "C" fn opforge_service_report_free(report: *mut OpforgeServiceReport) {
    if !report.is_null() {
        drop(unsafe { Box::from_raw(report) });
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn formatter_matches_facade_and_preserves_diagnostics() {
        let source = CString::new("start:  lda #$10,x ; comment\n.+bad\n").unwrap();
        let expected = FormatterEngine::new(FormatterConfig::default())
            .format_source_with_diagnostics(source.to_str().unwrap());
        unsafe {
            let report = opforge_formatter_format_source(source.as_ptr(), std::ptr::null());
            assert_eq!(opforge_service_report_status(report), OpforgeStatus::Ok);
            assert_eq!(
                CStr::from_ptr(opforge_service_report_text(report))
                    .to_str()
                    .unwrap(),
                expected.rendered
            );
            assert_eq!(
                opforge_service_report_diagnostic_count(report),
                expected.diagnostics.len()
            );
            assert_eq!(opforge_service_report_diagnostic_line(report, 0), 2);
            opforge_service_report_free(report);
        }
    }
    #[test]
    fn editor_routes_module_items_and_rejects_missing_input() {
        unsafe {
            let line = CString::new(".use math as m").unwrap();
            let report = opforge_editor_route_line(line.as_ptr(), 7);
            assert_eq!(
                opforge_opasm_process_report_status(report),
                OpforgeProcessorStatus::Ok
            );
            assert_eq!(
                opforge_opasm_process_report_kind(report),
                OpforgeLineAstKind::Use
            );
            opforge_opasm_process_report_free(report);
            let report = opforge_editor_route_line(std::ptr::null(), 7);
            assert_ne!(
                opforge_opasm_process_report_status(report),
                OpforgeProcessorStatus::Ok
            );
            opforge_opasm_process_report_free(report);
        }
    }

    #[test]
    fn formatter_config_defaults_and_custom_settings_match_rust() {
        let config = OpforgeFormatterConfig::default();
        assert_eq!(config.checked().unwrap(), FormatterConfig::default());
        let config = OpforgeFormatterConfig {
            mnemonic_case: 1,
            ..config
        };
        let source = CString::new("start:  lda #1\n").unwrap();
        let expected = FormatterEngine::new(config.checked().unwrap())
            .format_source_with_diagnostics(source.to_str().unwrap());
        unsafe {
            let report = opforge_formatter_format_source(source.as_ptr(), &config);
            assert_eq!(
                CStr::from_ptr(opforge_service_report_text(report))
                    .to_str()
                    .unwrap(),
                expected.rendered
            );
            opforge_service_report_free(report);
        }
        let wrong_size = OpforgeFormatterConfig {
            struct_size: 0,
            ..config
        };
        unsafe {
            let report = opforge_formatter_format_source(source.as_ptr(), &wrong_size);
            assert_eq!(
                opforge_service_report_status(report),
                OpforgeStatus::InvalidRequest
            );
            opforge_service_report_free(report);
        }
    }

    #[test]
    fn services_validate_inputs_and_resolve_targets() {
        unsafe {
            let config = OpforgeFormatterConfig {
                mnemonic_case: 99,
                ..Default::default()
            };
            let source = CString::new("nop").unwrap();
            let report = opforge_formatter_format_source(source.as_ptr(), &config);
            assert_eq!(
                opforge_service_report_status(report),
                OpforgeStatus::InvalidRequest
            );
            opforge_service_report_free(report);
            let name = CString::new("8085").unwrap();
            let report = opforge_registry_resolve_target(name.as_ptr());
            assert_eq!(
                CStr::from_ptr(opforge_service_report_text(report))
                    .to_str()
                    .unwrap(),
                "8085"
            );
            opforge_service_report_free(report);
            let report = opforge_registry_report(1, 1);
            assert_eq!(opforge_service_report_status(report), OpforgeStatus::Ok);
            assert!(CStr::from_ptr(opforge_service_report_text(report))
                .to_str()
                .unwrap()
                .contains("opforge-capabilities-v1"));
            opforge_service_report_free(report);
        }
    }
}
