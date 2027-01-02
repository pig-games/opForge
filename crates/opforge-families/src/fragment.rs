// SPDX-License-Identifier: GPL-3.0-or-later
//! Fragment target selection and the host-facing layout contract.
pub use crate::m68k::fragment::{analyze, prepare, Instruction, Mode, Rejection};
use registry::cpu::CpuType;

/// A registry entry alone does not establish a fragment encoding contract.
pub fn supports(cpu: CpuType) -> bool {
    cpu == crate::m68080::module::CPU_ID
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InstructionFragment {
    pub bytes: Vec<u8>,
    pub fixup: Option<FragmentFixup>,
    /// Mask of permitted field widths in bytes (1, 2 and/or 4).
    /// For an absolute long, 2 permits conversion to PC-relative addressing.
    pub widths: u32,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum FragmentFixup {
    /// Replace the four big-endian bytes at this instruction-relative byte
    /// offset with the absolute symbol address plus the two's-complement
    /// addend modulo 2^32. No PC bias.
    Absolute32Be {
        offset: u32,
        symbol: String,
        addend: u32,
    },
    /// A d16(PC) template. The host resolves symbol + addend relative to
    /// the address of the displacement word, checking range or widening
    /// the instruction before use. The template length is provisional.
    PcRelative16Be {
        offset: u32,
        symbol: String,
        addend: i32,
    },
    /// An automatically sized relative branch. The provisional big-endian
    /// word at offset is relative to that address. The host must select a
    /// legal branch form and check the final signed displacement.
    BranchBe {
        offset: u32,
        symbol: String,
        addend: i32,
    },
    /// A provisional word branch that may grow to a long displacement.
    WordLongBranchBe {
        offset: u32,
        symbol: String,
        addend: i32,
    },
    /// Fixed signed field from offset to end. PC is at offset, or 2 for a byte.
    /// A byte displacement cannot be zero or minus one.
    FixedBranchBe {
        offset: u32,
        symbol: String,
        addend: i32,
    },
    /// An aligned signed word at offset. The host may expand a distant loop.
    CounterBranchBe {
        offset: u32,
        symbol: String,
        addend: i32,
    },
    /// An aligned signed word at offset. Preserve bit zero as the counter width.
    FixedCounterBe {
        offset: u32,
        symbol: String,
        addend: i32,
    },
}
