// SPDX-License-Identifier: GPL-3.0-or-later
use super::*;
use api::asm::{FragmentFixup, FragmentRequirement, InstructionFragment, MAX_INSTRUCTION_BYTES};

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
/// A non-null source must denote len readable bytes for this call.
#[no_mangle]
pub unsafe extern "C" fn opforge_asm_encode_68080_instruction(
    source: *const c_char,
    len: usize,
) -> *mut OpforgeAsmReport {
    // SAFETY: the caller supplies the input slice for this call.
    unsafe {
        encode(
            source,
            len,
            "opforge_asm_encode_68080_instruction",
            |source| {
                api::asm::encode_68080_instruction(source)
                    .map(|bytes| InstructionFragment { bytes, fixup: None })
            },
        )
    }
}

/// # Safety
/// A non-null source must denote len readable bytes for this call.
#[no_mangle]
pub unsafe extern "C" fn opforge_asm_encode_68080_fragment(
    source: *const c_char,
    len: usize,
) -> *mut OpforgeAsmReport {
    // SAFETY: the caller supplies the input slice for this call.
    unsafe {
        encode(
            source,
            len,
            "opforge_asm_encode_68080_fragment",
            api::asm::encode_68080_fragment,
        )
    }
}

/// # Safety
/// A non-null source must denote len readable bytes for this call.
#[no_mangle]
pub unsafe extern "C" fn opforge_asm_encode_68080_relaxable_fragment(
    source: *const c_char,
    len: usize,
) -> *mut OpforgeAsmReport {
    // SAFETY: the caller supplies the input slice for this call.
    unsafe {
        encode(
            source,
            len,
            "opforge_asm_encode_68080_relaxable_fragment",
            api::asm::encode_68080_relaxable_fragment,
        )
    }
}

unsafe fn encode(
    source: *const c_char,
    len: usize,
    entry: &'static str,
    encoder: fn(&str) -> Result<InstructionFragment, api::asm::FragmentError>,
) -> *mut OpforgeAsmReport {
    ffi_report_boundary(entry, || {
        ffi_test_maybe_panic(entry);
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
        let report = match encoder(source) {
            Ok(InstructionFragment { bytes, fixup }) => {
                let mut report = OpforgeAsmReport::ok(Vec::new(), 0, 0, 0, 0);
                report.fragment = Some(Ok(CachedFragment {
                    bytes,
                    fixup: fixup.map(CachedFixup::from),
                }));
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

#[test]
fn fragment_boundary_catches_panics_without_exposing_bytes() {
    for (name, encoder) in [
        (
            "opforge_asm_encode_68080_instruction",
            opforge_asm_encode_68080_instruction
                as unsafe extern "C" fn(*const c_char, usize) -> *mut OpforgeAsmReport,
        ),
        (
            "opforge_asm_encode_68080_fragment",
            opforge_asm_encode_68080_fragment,
        ),
        (
            "opforge_asm_encode_68080_relaxable_fragment",
            opforge_asm_encode_68080_relaxable_fragment,
        ),
    ] {
        ffi_test_hooks::arm(name);
        // SAFETY: the source is static and we release the returned report once.
        unsafe {
            let report = encoder(c"nop".as_ptr(), 3);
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
