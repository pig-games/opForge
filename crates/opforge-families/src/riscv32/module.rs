// SPDX-License-Identifier: GPL-3.0-or-later

//! RISC-V 32-bit family and CPU registration.

use opcore::parser::Expr;
use registry::cpu::{CpuFamily, CpuType};
use registry::family::{AssemblerContext, EncodeResult, FamilyEncodeResult, FamilyParseError};
use registry::registry::{
    CpuHandlerDyn, CpuModule, DialectModule, FamilyHandlerDyn, FamilyModule, FamilyOperandSet,
    OperandSet,
};

use super::operand::{parse_operands, FamilyOperand};
use super::{package_programs, table};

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

    fn register_ids(&self) -> &'static [&'static str] {
        table::REGISTER_NAMES
    }

    fn register_encodings(&self) -> Vec<package::RegisterEncodingDescriptor> {
        package_programs::register_encodings()
    }

    fn diagnostics(&self) -> Vec<package::DiagnosticDescriptor> {
        package_programs::diagnostics()
    }

    fn form_mnemonics(&self) -> Vec<String> {
        table::RV32IM_INSTRUCTION_TABLE
            .iter()
            .map(|instruction| instruction.mnemonic.into())
            .collect()
    }

    fn instruction_programs(
        &self,
    ) -> Result<Vec<package::VmProgramDescriptor>, package::OpcpuCodecError> {
        Ok(package_programs::instruction_programs())
    }

    fn mode_selectors(
        &self,
    ) -> Result<Vec<package::ModeSelectorDescriptor>, package::OpcpuCodecError> {
        Ok(package_programs::mode_selectors())
    }

    fn value_programs(
        &self,
    ) -> Result<Vec<package::ValueProgramDescriptor>, package::OpcpuCodecError> {
        package_programs::value_programs()
    }

    fn semantic_programs(
        &self,
    ) -> Result<Vec<package::SemanticProgramDescriptor>, package::OpcpuCodecError> {
        package_programs::semantic_programs()
    }

    fn dialects(&self) -> Vec<Box<dyn DialectModule>> {
        vec![Box::new(RiscvDialect)]
    }

    fn handler(&self) -> Box<dyn FamilyHandlerDyn> {
        Box::new(Riscv32FamilyHandler)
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

#[derive(Clone)]
struct Riscv32FamilyOperands {
    operands: Vec<FamilyOperand>,
}

impl FamilyOperandSet for Riscv32FamilyOperands {
    fn as_any(&self) -> &dyn std::any::Any {
        self
    }

    fn clone_box(&self) -> Box<dyn FamilyOperandSet> {
        Box::new(self.clone())
    }
}

struct Riscv32FamilyHandler;

impl FamilyHandlerDyn for Riscv32FamilyHandler {
    fn family_id(&self) -> CpuFamily {
        FAMILY_ID
    }

    fn parse_operands(
        &self,
        mnemonic: &str,
        exprs: &[Expr],
    ) -> Result<Box<dyn FamilyOperandSet>, FamilyParseError> {
        let operands = parse_operands(mnemonic, exprs)?;
        Ok(Box::new(Riscv32FamilyOperands { operands }))
    }

    fn encode_family_operands(
        &self,
        canonical_mnemonic: &str,
        _display_mnemonic: &str,
        operands: &dyn FamilyOperandSet,
        ctx: &dyn AssemblerContext,
    ) -> FamilyEncodeResult<Vec<u8>> {
        let Some(riscv_operands) = operands.as_any().downcast_ref::<Riscv32FamilyOperands>() else {
            return FamilyEncodeResult::error(
                Vec::new(),
                "expected RISC-V 32-bit family operands",
                None,
                None,
            );
        };
        super::handler::encode_instruction(canonical_mnemonic, &riscv_operands.operands, ctx)
    }

    fn encode_instruction(
        &self,
        _mnemonic: &str,
        _operands: &dyn OperandSet,
        _ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        EncodeResult::error("RISC-V instruction encoding is not implemented")
    }

    fn is_register(&self, name: &str) -> bool {
        table::is_register(name)
    }

    fn is_condition(&self, _name: &str) -> bool {
        false
    }
}

struct Riscv32UnsupportedHandler;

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
