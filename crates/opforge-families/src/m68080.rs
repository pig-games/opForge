// SPDX-License-Identifier: GPL-3.0-or-later

//! Motorola 68080 CPU implementation.

pub mod module;
pub mod package_programs;

mod handler;

pub use handler::M68080CpuHandler;

// Second-word opcode fields from the Apollo 68080 PRM masked-store tables.
const AMMX_STOREM_OPCODE: u16 = 0x05;
const AMMX_STOREILM_OPCODE: u16 = 0x25;
const AMMX_STOREM3_OPCODE: u16 = 0x26;

// November 2026 PRM MOVE2 extension word.
const MOVE2_EXTENSION_OPCODE: u16 = 0x0011;
const MOVE2_STORE_BIT: u16 = 1 << 11;
const MOVEH_EXTENSION_OPCODE: u16 = 0x0013;

// November 2026 PRM variable-stride texture transfers, introduced in Core 12540.
const TEXTURE_OPCODE_WORD: u16 = 0xfe30;
const TEXTURE_LOAD_OPCODE: u16 = 0x003e;
const TEXTURE_STORE_OPCODE: u16 = 0x003f;
const TEXTURE_COORDINATE_WORD: u16 = 0x8008;

// November 2026 PRM coprocessor ID 6 floating-point operations.
const DIRECT_FPU_OPCODES: &[(&str, u16)] = &[
    ("FADD", 0x08),
    ("FSUB", 0x09),
    ("FMUL", 0x0b),
    ("FDIV", 0x0c),
    ("FSQRT", 0x0d),
];
const DIRECT_FPU_SIZES: &[(&str, u16)] = &[("L", 0), ("S", 1), ("D", 2)];
const DIRECT_FPU_FIRST_WORD: u16 = 0xfc00;
