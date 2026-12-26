// SPDX-License-Identifier: GPL-3.0-or-later
use super::*;
use api::asm::{FragmentRequirement, MAX_INSTRUCTION_BYTES};

pub const OPFORGE_FRAGMENT_INVALID: u32 = 0;
pub const OPFORGE_FRAGMENT_COMPLETE: u32 = 1;
pub const OPFORGE_FRAGMENT_UNRESOLVED_SYMBOL: u32 = 2;
pub const OPFORGE_FRAGMENT_NEEDS_LAYOUT: u32 = 3;
pub const OPFORGE_FRAGMENT_NEEDS_FIXUP: u32 = 4;

#[repr(C)]
#[derive(Default)]
pub struct OpforgeFragmentView {
    pub data: *const u8,
    pub len: usize,
    pub state: u32,
}

/// # Safety
/// A non-null source must denote len readable bytes for this call.
#[no_mangle]
pub unsafe extern "C" fn opforge_asm_encode_68080_instruction(
    source: *const c_char,
    len: usize,
) -> *mut OpforgeAsmReport {
    ffi_report_boundary("opforge_asm_encode_68080_instruction", || {
        ffi_test_maybe_panic("opforge_asm_encode_68080_instruction");
        if source.is_null() || !(1..=MAX_INSTRUCTION_BYTES).contains(&len) {
            return into_report_handle(invalid_request_asm_report(
                "expected 1..256 instruction bytes",
            ));
        }
        // SAFETY: the length is bounded above and the caller owns the input.
        let bytes = unsafe { std::slice::from_raw_parts(source.cast::<u8>(), len) };
        let Ok(source) = std::str::from_utf8(bytes) else {
            return into_report_handle(invalid_request_asm_report("invalid UTF-8 instruction"));
        };
        let report = match api::asm::encode_68080_instruction(source) {
            Ok(bytes) => {
                let mut report = OpforgeAsmReport::ok(Vec::new(), 0, 0, 0, 0);
                report.fragment = Some(Ok(bytes));
                report
            }
            Err(err) => {
                let code = cstring(&err.diagnostic.code);
                let message = err.diagnostic.message().to_owned();
                let mut report = OpforgeAsmReport::error(
                    OpforgeStatus::AssembleError,
                    vec![*err.diagnostic],
                    1,
                    0,
                    0,
                    0,
                    message,
                );
                report.run.error_kind = Some(api::diagnostics::AsmErrorKind::Instruction);
                report.code = Some(code);
                report.fragment = Some(Err(err.requirement));
                report
            }
        };
        into_report_handle(report)
    })
}

#[no_mangle]
pub extern "C" fn opforge_asm_report_fragment(
    report: *const OpforgeAsmReport,
) -> OpforgeFragmentView {
    match report_ref(report).and_then(|r| r.fragment.as_ref()) {
        Some(Ok(bytes)) => OpforgeFragmentView {
            data: bytes.as_ptr(),
            len: bytes.len(),
            state: OPFORGE_FRAGMENT_COMPLETE,
        },
        Some(Err(reason)) => OpforgeFragmentView {
            state: match reason {
                FragmentRequirement::None => OPFORGE_FRAGMENT_INVALID,
                FragmentRequirement::UnresolvedSymbol => OPFORGE_FRAGMENT_UNRESOLVED_SYMBOL,
                FragmentRequirement::Layout => OPFORGE_FRAGMENT_NEEDS_LAYOUT,
                FragmentRequirement::Fixup => OPFORGE_FRAGMENT_NEEDS_FIXUP,
            },
            ..Default::default()
        },
        None => OpforgeFragmentView::default(),
    }
}

#[test]
fn fragment_boundary_catches_panics_without_exposing_bytes() {
    ffi_test_hooks::arm("opforge_asm_encode_68080_instruction");
    // SAFETY: the source is static and we release the returned report once.
    unsafe {
        let report = opforge_asm_encode_68080_instruction(c"nop".as_ptr(), 3);
        assert_eq!(
            opforge_asm_report_status(report),
            OpforgeStatus::AssembleError
        );
        assert_eq!(
            opforge_asm_report_fragment(report).state,
            OPFORGE_FRAGMENT_INVALID
        );
        opforge_asm_report_free(report);
    }
}
