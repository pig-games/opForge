// SPDX-License-Identifier: GPL-3.0-or-later

//! RV32I register and instruction grammar data.

pub const REGISTER_IDS: &[&str] = &[
    "x0", "x1", "x2", "x3", "x4", "x5", "x6", "x7", "x8", "x9", "x10", "x11", "x12", "x13", "x14",
    "x15", "x16", "x17", "x18", "x19", "x20", "x21", "x22", "x23", "x24", "x25", "x26", "x27",
    "x28", "x29", "x30", "x31",
];

pub(super) const ABI_REGISTER_ALIASES: &[(&str, u8)] = &[
    ("zero", 0),
    ("ra", 1),
    ("sp", 2),
    ("gp", 3),
    ("tp", 4),
    ("t0", 5),
    ("t1", 6),
    ("t2", 7),
    ("s0", 8),
    ("fp", 8),
    ("s1", 9),
    ("a0", 10),
    ("a1", 11),
    ("a2", 12),
    ("a3", 13),
    ("a4", 14),
    ("a5", 15),
    ("a6", 16),
    ("a7", 17),
    ("s2", 18),
    ("s3", 19),
    ("s4", 20),
    ("s5", 21),
    ("s6", 22),
    ("s7", 23),
    ("s8", 24),
    ("s9", 25),
    ("s10", 26),
    ("s11", 27),
    ("t3", 28),
    ("t4", 29),
    ("t5", 30),
    ("t6", 31),
];

const fn register_names() -> [&'static str; REGISTER_IDS.len() + ABI_REGISTER_ALIASES.len()] {
    let mut names = [""; REGISTER_IDS.len() + ABI_REGISTER_ALIASES.len()];
    let mut index = 0;
    while index < REGISTER_IDS.len() {
        names[index] = REGISTER_IDS[index];
        index += 1;
    }
    let mut alias = 0;
    while alias < ABI_REGISTER_ALIASES.len() {
        names[index] = ABI_REGISTER_ALIASES[alias].0;
        index += 1;
        alias += 1;
    }
    names
}

pub(super) const REGISTER_NAMES: &[&str] = &register_names();

pub fn register_number(name: &str) -> Option<u8> {
    let lower = name.to_ascii_lowercase();
    if let Some(index) = lower
        .strip_prefix('x')
        .and_then(|value| value.parse::<u8>().ok())
    {
        return (index < 32).then_some(index);
    }
    ABI_REGISTER_ALIASES
        .iter()
        .find_map(|(alias, index)| (*alias == lower).then_some(*index))
}

pub fn is_register(name: &str) -> bool {
    register_number(name).is_some()
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum InstructionClass {
    UpperImmediate,
    Jump,
    Branch,
    Load,
    Store,
    OpImmediate,
    Op,
    Fence,
    System,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum OperandShape {
    None,
    RdImmediate,
    RdTarget,
    RdRs1Immediate,
    RdRs1Rs2,
    Rs1Rs2Target,
    RdMemory,
    Rs2Memory,
    Fence,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct InstructionDescriptor {
    pub mnemonic: &'static str,
    pub class: InstructionClass,
    pub operands: OperandShape,
    pub base: u32,
}

impl InstructionDescriptor {
    pub(super) fn uses_shift_amount(&self) -> bool {
        matches!(self.mnemonic, "slli" | "srli" | "srai")
    }
}

use InstructionClass::{Branch, Fence, Jump, Load, Op, OpImmediate, Store, System, UpperImmediate};
use OperandShape::{
    Fence as FenceOperands, None, RdImmediate, RdMemory, RdRs1Immediate, RdRs1Rs2, RdTarget,
    Rs1Rs2Target, Rs2Memory,
};

pub const RV32IM_INSTRUCTION_TABLE: &[InstructionDescriptor] = &[
    InstructionDescriptor {
        mnemonic: "lui",
        class: UpperImmediate,
        operands: RdImmediate,
        base: 0x00000037,
    },
    InstructionDescriptor {
        mnemonic: "auipc",
        class: UpperImmediate,
        operands: RdImmediate,
        base: 0x00000017,
    },
    InstructionDescriptor {
        mnemonic: "jal",
        class: Jump,
        operands: RdTarget,
        base: 0x0000006f,
    },
    InstructionDescriptor {
        mnemonic: "jalr",
        class: Jump,
        operands: RdMemory,
        base: 0x00000067,
    },
    InstructionDescriptor {
        mnemonic: "beq",
        class: Branch,
        operands: Rs1Rs2Target,
        base: 0x00000063,
    },
    InstructionDescriptor {
        mnemonic: "bne",
        class: Branch,
        operands: Rs1Rs2Target,
        base: 0x00001063,
    },
    InstructionDescriptor {
        mnemonic: "blt",
        class: Branch,
        operands: Rs1Rs2Target,
        base: 0x00004063,
    },
    InstructionDescriptor {
        mnemonic: "bge",
        class: Branch,
        operands: Rs1Rs2Target,
        base: 0x00005063,
    },
    InstructionDescriptor {
        mnemonic: "bltu",
        class: Branch,
        operands: Rs1Rs2Target,
        base: 0x00006063,
    },
    InstructionDescriptor {
        mnemonic: "bgeu",
        class: Branch,
        operands: Rs1Rs2Target,
        base: 0x00007063,
    },
    InstructionDescriptor {
        mnemonic: "lb",
        class: Load,
        operands: RdMemory,
        base: 0x00000003,
    },
    InstructionDescriptor {
        mnemonic: "lh",
        class: Load,
        operands: RdMemory,
        base: 0x00001003,
    },
    InstructionDescriptor {
        mnemonic: "lw",
        class: Load,
        operands: RdMemory,
        base: 0x00002003,
    },
    InstructionDescriptor {
        mnemonic: "lbu",
        class: Load,
        operands: RdMemory,
        base: 0x00004003,
    },
    InstructionDescriptor {
        mnemonic: "lhu",
        class: Load,
        operands: RdMemory,
        base: 0x00005003,
    },
    InstructionDescriptor {
        mnemonic: "sb",
        class: Store,
        operands: Rs2Memory,
        base: 0x00000023,
    },
    InstructionDescriptor {
        mnemonic: "sh",
        class: Store,
        operands: Rs2Memory,
        base: 0x00001023,
    },
    InstructionDescriptor {
        mnemonic: "sw",
        class: Store,
        operands: Rs2Memory,
        base: 0x00002023,
    },
    InstructionDescriptor {
        mnemonic: "addi",
        class: OpImmediate,
        operands: RdRs1Immediate,
        base: 0x00000013,
    },
    InstructionDescriptor {
        mnemonic: "slti",
        class: OpImmediate,
        operands: RdRs1Immediate,
        base: 0x00002013,
    },
    InstructionDescriptor {
        mnemonic: "sltiu",
        class: OpImmediate,
        operands: RdRs1Immediate,
        base: 0x00003013,
    },
    InstructionDescriptor {
        mnemonic: "xori",
        class: OpImmediate,
        operands: RdRs1Immediate,
        base: 0x00004013,
    },
    InstructionDescriptor {
        mnemonic: "ori",
        class: OpImmediate,
        operands: RdRs1Immediate,
        base: 0x00006013,
    },
    InstructionDescriptor {
        mnemonic: "andi",
        class: OpImmediate,
        operands: RdRs1Immediate,
        base: 0x00007013,
    },
    InstructionDescriptor {
        mnemonic: "slli",
        class: OpImmediate,
        operands: RdRs1Immediate,
        base: 0x00001013,
    },
    InstructionDescriptor {
        mnemonic: "srli",
        class: OpImmediate,
        operands: RdRs1Immediate,
        base: 0x00005013,
    },
    InstructionDescriptor {
        mnemonic: "srai",
        class: OpImmediate,
        operands: RdRs1Immediate,
        base: 0x40005013,
    },
    InstructionDescriptor {
        mnemonic: "add",
        class: Op,
        operands: RdRs1Rs2,
        base: 0x00000033,
    },
    InstructionDescriptor {
        mnemonic: "sub",
        class: Op,
        operands: RdRs1Rs2,
        base: 0x40000033,
    },
    InstructionDescriptor {
        mnemonic: "sll",
        class: Op,
        operands: RdRs1Rs2,
        base: 0x00001033,
    },
    InstructionDescriptor {
        mnemonic: "slt",
        class: Op,
        operands: RdRs1Rs2,
        base: 0x00002033,
    },
    InstructionDescriptor {
        mnemonic: "sltu",
        class: Op,
        operands: RdRs1Rs2,
        base: 0x00003033,
    },
    InstructionDescriptor {
        mnemonic: "xor",
        class: Op,
        operands: RdRs1Rs2,
        base: 0x00004033,
    },
    InstructionDescriptor {
        mnemonic: "srl",
        class: Op,
        operands: RdRs1Rs2,
        base: 0x00005033,
    },
    InstructionDescriptor {
        mnemonic: "sra",
        class: Op,
        operands: RdRs1Rs2,
        base: 0x40005033,
    },
    InstructionDescriptor {
        mnemonic: "or",
        class: Op,
        operands: RdRs1Rs2,
        base: 0x00006033,
    },
    InstructionDescriptor {
        mnemonic: "and",
        class: Op,
        operands: RdRs1Rs2,
        base: 0x00007033,
    },
    InstructionDescriptor {
        mnemonic: "mul",
        class: Op,
        operands: RdRs1Rs2,
        base: 0x02000033,
    },
    InstructionDescriptor {
        mnemonic: "mulh",
        class: Op,
        operands: RdRs1Rs2,
        base: 0x02001033,
    },
    InstructionDescriptor {
        mnemonic: "mulhsu",
        class: Op,
        operands: RdRs1Rs2,
        base: 0x02002033,
    },
    InstructionDescriptor {
        mnemonic: "mulhu",
        class: Op,
        operands: RdRs1Rs2,
        base: 0x02003033,
    },
    InstructionDescriptor {
        mnemonic: "div",
        class: Op,
        operands: RdRs1Rs2,
        base: 0x02004033,
    },
    InstructionDescriptor {
        mnemonic: "divu",
        class: Op,
        operands: RdRs1Rs2,
        base: 0x02005033,
    },
    InstructionDescriptor {
        mnemonic: "rem",
        class: Op,
        operands: RdRs1Rs2,
        base: 0x02006033,
    },
    InstructionDescriptor {
        mnemonic: "remu",
        class: Op,
        operands: RdRs1Rs2,
        base: 0x02007033,
    },
    InstructionDescriptor {
        mnemonic: "fence",
        class: Fence,
        operands: FenceOperands,
        base: 0x0000000f,
    },
    InstructionDescriptor {
        mnemonic: "ecall",
        class: System,
        operands: None,
        base: 0x00000073,
    },
    InstructionDescriptor {
        mnemonic: "ebreak",
        class: System,
        operands: None,
        base: 0x00100073,
    },
];

pub fn instruction_descriptor(mnemonic: &str) -> Option<&'static InstructionDescriptor> {
    RV32IM_INSTRUCTION_TABLE
        .iter()
        .find(|descriptor| descriptor.mnemonic.eq_ignore_ascii_case(mnemonic))
}

#[cfg(test)]
mod tests {
    use super::{instruction_descriptor, is_register, register_number, InstructionClass};

    #[test]
    fn register_numbers_accept_canonical_and_abi_names() {
        assert_eq!(register_number("x0"), Some(0));
        assert_eq!(register_number("X31"), Some(31));
        assert_eq!(register_number("zero"), Some(0));
        assert_eq!(register_number("fp"), Some(8));
        assert_eq!(register_number("a7"), Some(17));
    }

    #[test]
    fn register_numbers_reject_unknown_or_out_of_range_names() {
        assert!(!is_register("x32"));
        assert!(!is_register("r0"));
        assert!(!is_register("not_a_register"));
    }

    #[test]
    fn instruction_table_covers_every_rv32im_instruction_class() {
        let classes = [
            InstructionClass::UpperImmediate,
            InstructionClass::Jump,
            InstructionClass::Branch,
            InstructionClass::Load,
            InstructionClass::Store,
            InstructionClass::OpImmediate,
            InstructionClass::Op,
            InstructionClass::Fence,
            InstructionClass::System,
        ];

        for class in classes {
            assert!(super::RV32IM_INSTRUCTION_TABLE
                .iter()
                .any(|descriptor| descriptor.class == class));
        }
        assert!(instruction_descriptor("SRAI").is_some());
        assert!(instruction_descriptor("fence.i").is_none());
    }

    #[test]
    fn instruction_table_enumerates_the_complete_rv32im_set() {
        let actual: Vec<_> = super::RV32IM_INSTRUCTION_TABLE
            .iter()
            .map(|descriptor| descriptor.mnemonic)
            .collect();
        let expected = [
            "lui", "auipc", "jal", "jalr", "beq", "bne", "blt", "bge", "bltu", "bgeu", "lb", "lh",
            "lw", "lbu", "lhu", "sb", "sh", "sw", "addi", "slti", "sltiu", "xori", "ori", "andi",
            "slli", "srli", "srai", "add", "sub", "sll", "slt", "sltu", "xor", "srl", "sra", "or",
            "and", "mul", "mulh", "mulhsu", "mulhu", "div", "divu", "rem", "remu", "fence",
            "ecall", "ebreak",
        ];

        assert_eq!(actual.as_slice(), expected);
    }
}
