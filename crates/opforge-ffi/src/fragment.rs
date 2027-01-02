// SPDX-License-Identifier: GPL-3.0-or-later
use super::*;
use api::asm::{FragmentFixup, FragmentRequirement, InstructionFragment, MAX_INSTRUCTION_BYTES};

pub const OPFORGE_FRAGMENT_FIXED: u32 = 0;
pub const OPFORGE_FRAGMENT_ABSOLUTE: u32 = 1;
pub const OPFORGE_FRAGMENT_RELAXABLE: u32 = 2;
pub const OPFORGE_FRAGMENT_INTERNAL_ERROR: u32 = 6;
pub const OPFORGE_FRAGMENT_INVALID: u32 = 0;
pub const OPFORGE_FRAGMENT_COMPLETE: u32 = 1;
pub const OPFORGE_FRAGMENT_UNRESOLVED_SYMBOL: u32 = 2;
pub const OPFORGE_FRAGMENT_NEEDS_LAYOUT: u32 = 3;
pub const OPFORGE_FRAGMENT_NEEDS_FIXUP: u32 = 4;
pub const OPFORGE_FRAGMENT_RELOCATABLE: u32 = 5;
pub const OPFORGE_FIXUP_NONE: u32 = 0;
pub const OPFORGE_FIXUP_ABS32_BE: u32 = 1;
pub const OPFORGE_FIXUP_PC16_BE: u32 = 2;
pub const OPFORGE_FIXUP_BRANCH_BE: u32 = 3;
pub const OPFORGE_FIXUP_BRANCH_WL_BE: u32 = 4;
pub const OPFORGE_FIXUP_BRANCH_FIXED_BE: u32 = 5;
pub const OPFORGE_FIXUP_COUNTER_BE: u32 = 6;
pub const OPFORGE_FIXUP_COUNTER_FIXED_BE: u32 = 7;

#[derive(Clone)]
pub(super) struct CachedFragment {
    bytes: Vec<u8>,
    widths: u32,
    fixup: Option<CachedFixup>,
}

#[derive(Clone)]
struct CachedFixup {
    kind: u32,
    symbol: CString,
    offset: u32,
    addend: u32,
}

impl From<FragmentFixup> for CachedFixup {
    fn from(field: FragmentFixup) -> Self {
        let (kind, symbol, offset, addend) = match field {
            FragmentFixup::Absolute32Be {
                symbol,
                offset,
                addend,
            } => (OPFORGE_FIXUP_ABS32_BE, symbol, offset, addend),
            FragmentFixup::PcRelative16Be {
                symbol,
                offset,
                addend,
            } => (OPFORGE_FIXUP_PC16_BE, symbol, offset, addend as u32),
            FragmentFixup::BranchBe {
                symbol,
                offset,
                addend,
            } => (OPFORGE_FIXUP_BRANCH_BE, symbol, offset, addend as u32),
            FragmentFixup::WordLongBranchBe {
                symbol,
                offset,
                addend,
            } => (OPFORGE_FIXUP_BRANCH_WL_BE, symbol, offset, addend as u32),
            FragmentFixup::FixedBranchBe {
                symbol,
                offset,
                addend,
            } => (OPFORGE_FIXUP_BRANCH_FIXED_BE, symbol, offset, addend as u32),
            FragmentFixup::CounterBranchBe {
                symbol,
                offset,
                addend,
            } => (OPFORGE_FIXUP_COUNTER_BE, symbol, offset, addend as u32),
            FragmentFixup::FixedCounterBe {
                symbol,
                offset,
                addend,
            } => (
                OPFORGE_FIXUP_COUNTER_FIXED_BE,
                symbol,
                offset,
                addend as u32,
            ),
        };
        Self {
            kind,
            symbol: cstring(symbol),
            offset,
            addend,
        }
    }
}

#[repr(C)]
#[derive(Default)]
pub struct OpforgeFragmentFixupView {
    pub symbol: *const c_char,
    pub kind: u32,
    pub offset: u32,
    pub addend: u32,
}

#[repr(C)]
#[derive(Default)]
pub struct OpforgeFragmentView {
    pub data: *const u8,
    pub len: usize,
    pub state: u32,
}

/// # Safety
/// cpu must be a readable C string and source readable for len bytes.
#[no_mangle]
pub unsafe extern "C" fn opforge_asm_encode_fragment(
    cpu: *const c_char,
    mode: u32,
    source: *const c_char,
    len: usize,
) -> *mut OpforgeAsmReport {
    const ENTRY: &str = "opforge_asm_encode_fragment";
    ffi_report_boundary(ENTRY, || {
        ffi_test_maybe_panic(ENTRY);
        let Ok(Some(cpu)) = opt_c_str(cpu) else {
            return into_report_handle(invalid_request_asm_report("expected UTF-8 CPU name"));
        };
        use api::asm::FragmentMode;
        let mode = match mode {
            OPFORGE_FRAGMENT_FIXED => FragmentMode::Fixed,
            OPFORGE_FRAGMENT_ABSOLUTE => FragmentMode::Absolute,
            OPFORGE_FRAGMENT_RELAXABLE => FragmentMode::Relaxable,
            _ => return into_report_handle(invalid_request_asm_report("unknown fragment mode")),
        };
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
        let report = match api::asm::encode_fragment(cpu, mode, source) {
            Ok(InstructionFragment {
                bytes,
                fixup,
                widths,
            }) => {
                let mut report = OpforgeAsmReport::ok(Vec::new(), 0, 0, 0, 0);
                report.fragment = Some(Ok(CachedFragment {
                    bytes,
                    widths,
                    fixup: fixup.map(CachedFixup::from),
                }));
                report
            }
            Err(err) if err.requirement == FragmentRequirement::UnsupportedCpu => {
                invalid_request_asm_report(err.diagnostic.message())
            }
            Err(err) => {
                let kind = err.diagnostic.error.kind();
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
                report.run.error_kind = Some(kind);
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
        Some(Ok(fragment)) => OpforgeFragmentView {
            data: fragment.bytes.as_ptr(),
            len: fragment.bytes.len(),
            state: if fragment.fixup.is_some() {
                OPFORGE_FRAGMENT_RELOCATABLE
            } else {
                OPFORGE_FRAGMENT_COMPLETE
            },
        },
        Some(Err(reason)) => OpforgeFragmentView {
            state: match reason {
                FragmentRequirement::None => OPFORGE_FRAGMENT_INVALID,
                FragmentRequirement::UnresolvedSymbol => OPFORGE_FRAGMENT_UNRESOLVED_SYMBOL,
                FragmentRequirement::Layout => OPFORGE_FRAGMENT_NEEDS_LAYOUT,
                FragmentRequirement::Fixup => OPFORGE_FRAGMENT_NEEDS_FIXUP,
                FragmentRequirement::Internal | FragmentRequirement::UnsupportedCpu => {
                    OPFORGE_FRAGMENT_INTERNAL_ERROR
                }
            },
            ..Default::default()
        },
        None => OpforgeFragmentView::default(),
    }
}

#[no_mangle]
pub extern "C" fn opforge_asm_report_fragment_fixup(
    report: *const OpforgeAsmReport,
) -> OpforgeFragmentFixupView {
    let Some(Ok(fragment)) = report_ref(report).and_then(|r| r.fragment.as_ref()) else {
        return OpforgeFragmentFixupView::default();
    };
    match &fragment.fixup {
        Some(field) => OpforgeFragmentFixupView {
            symbol: field.symbol.as_ptr(),
            kind: field.kind,
            offset: field.offset,
            addend: field.addend,
        },
        None => OpforgeFragmentFixupView::default(),
    }
}

#[no_mangle]
pub extern "C" fn opforge_asm_report_fragment_widths(report: *const OpforgeAsmReport) -> u32 {
    match report_ref(report).and_then(|r| r.fragment.as_ref()) {
        Some(Ok(fragment)) => fragment.widths,
        _ => 0,
    }
}

#[test]
fn fragment_boundary_catches_panics_without_exposing_bytes() {
    for mode in [
        OPFORGE_FRAGMENT_FIXED,
        OPFORGE_FRAGMENT_ABSOLUTE,
        OPFORGE_FRAGMENT_RELAXABLE,
    ] {
        ffi_test_hooks::arm("opforge_asm_encode_fragment");
        // SAFETY: the inputs are static and we release the returned report once.
        unsafe {
            let report = opforge_asm_encode_fragment(c"68080".as_ptr(), mode, c"nop".as_ptr(), 3);
            assert_eq!(opforge_asm_report_fragment_widths(report), 0);
            assert_eq!(
                opforge_asm_report_status(report),
                OpforgeStatus::AssembleError
            );
            assert_eq!(
                opforge_asm_report_fragment(report).state,
                OPFORGE_FRAGMENT_INVALID
            );
            assert_eq!(
                opforge_asm_report_fragment_fixup(report).kind,
                OPFORGE_FIXUP_NONE
            );
            opforge_asm_report_free(report);
        }
    }
}
