// SPDX-License-Identifier: GPL-3.0-or-later

//! RISC-V 32-bit family and CPU registration.

use opcore::parser::Expr;
use opcore::tokenizer::Span;
use registry::cpu::{CpuFamily, CpuType};
use registry::family::{AssemblerContext, EncodeResult, FamilyParseError};
use registry::registry::{
    CpuHandlerDyn, CpuModule, DialectModule, FamilyHandlerDyn, FamilyModule, FamilyOperandSet,
    OperandSet,
};

pub const FAMILY_ID: CpuFamily = CpuFamily::new("riscv32");
pub const CPU_ID: CpuType = CpuType::new("rv32i");
pub const DIALECT_RISCV: &str = "riscv";
const CPU_ALIASES: &[&str] = &["riscv32", "risc-v32"];

pub struct Riscv32FamilyModule;

impl FamilyModule for Riscv32FamilyModule {
    fn family_id(&self) -> CpuFamily {
        FAMILY_ID
    }

    fn family_cpu_id(&self) -> Option<CpuType> {
        Some(CPU_ID)
    }

    fn family_cpu_name(&self) -> Option<&'static str> {
        Some("rv32i")
    }

    fn canonical_dialect(&self) -> &'static str {
        DIALECT_RISCV
    }

    fn dialects(&self) -> Vec<Box<dyn DialectModule>> {
        vec![Box::new(RiscvDialect)]
    }

    fn handler(&self) -> Box<dyn FamilyHandlerDyn> {
        Box::new(Riscv32UnsupportedHandler)
    }
}

pub struct Rv32iCpuModule;

impl CpuModule for Rv32iCpuModule {
    fn cpu_id(&self) -> CpuType {
        CPU_ID
    }

    fn family_id(&self) -> CpuFamily {
        FAMILY_ID
    }

    fn cpu_name(&self) -> &'static str {
        CPU_ID.as_str()
    }

    fn cpu_aliases(&self) -> &'static [&'static str] {
        CPU_ALIASES
    }

    fn default_dialect(&self) -> &'static str {
        DIALECT_RISCV
    }

    fn handler(&self) -> Box<dyn CpuHandlerDyn> {
        Box::new(Riscv32UnsupportedHandler)
    }
}

struct RiscvDialect;

impl DialectModule for RiscvDialect {
    fn dialect_id(&self) -> &'static str {
        DIALECT_RISCV
    }

    fn family_id(&self) -> CpuFamily {
        FAMILY_ID
    }

    fn map_mnemonic(
        &self,
        _mnemonic: &str,
        _operands: &dyn FamilyOperandSet,
    ) -> Option<(String, Box<dyn FamilyOperandSet>)> {
        None
    }
}

struct Riscv32UnsupportedHandler;

impl FamilyHandlerDyn for Riscv32UnsupportedHandler {
    fn family_id(&self) -> CpuFamily {
        FAMILY_ID
    }

    fn parse_operands(
        &self,
        _mnemonic: &str,
        _exprs: &[Expr],
    ) -> Result<Box<dyn FamilyOperandSet>, FamilyParseError> {
        Err(FamilyParseError::new(
            "RISC-V operand parsing is not implemented",
            Span {
                line: 1,
                col_start: 1,
                col_end: 1,
            },
        ))
    }

    fn encode_instruction(
        &self,
        _mnemonic: &str,
        _operands: &dyn OperandSet,
        _ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        EncodeResult::error("RISC-V instruction encoding is not implemented")
    }

    fn is_register(&self, _name: &str) -> bool {
        false
    }

    fn is_condition(&self, _name: &str) -> bool {
        false
    }
}

impl CpuHandlerDyn for Riscv32UnsupportedHandler {
    fn cpu_id(&self) -> CpuType {
        CPU_ID
    }

    fn family_id(&self) -> CpuFamily {
        FAMILY_ID
    }

    fn resolve_operands(
        &self,
        _mnemonic: &str,
        _family_operands: &dyn FamilyOperandSet,
        _ctx: &dyn AssemblerContext,
    ) -> Result<Box<dyn OperandSet>, String> {
        Err("RISC-V operand resolution is not implemented".to_string())
    }

    fn encode_instruction(
        &self,
        _mnemonic: &str,
        _operands: &dyn OperandSet,
        _ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        EncodeResult::error("RISC-V instruction encoding is not implemented")
    }

    fn supports_mnemonic(&self, _mnemonic: &str) -> bool {
        false
    }

    fn max_program_address(&self) -> u32 {
        u32::MAX
    }

    fn native_word_size_bytes(&self) -> u32 {
        4
    }
}
