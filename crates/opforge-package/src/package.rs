// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Binary CPU package (`*.opasm`) container support for hierarchy chunks.
//!
//! This module currently implements read/write for:
//! - `META` (package metadata)
//! - `STRS` (string pool)
//! - `DIAG` (diagnostic catalog)
//! - `TOKS` (token policy hints)
//! - `FAMS` (family descriptors)
//! - `CPUS` (cpu descriptors)
//! - `CPEX` (optional canonical CPU execution properties)
//! - `CALS` (compact, losslessly representable canonical-CPU aliases for state-capable packages)
//! - `DIAL` (dialect descriptors)
//! - `REGS` (scoped register descriptors)
//! - `FORM` (scoped form descriptors)
//! - `TABL` (scoped VM instruction program descriptors)
//! - `SEMV` (versioned scoped semantic VM program descriptors)
//! - `VALP` (versioned scoped scalar-value program descriptors)
//! - `OPRD` (versioned scoped operand-record program descriptors)
//! - `OSFM` (scoped operand source-form descriptors)
//! - `STVM` (versioned scoped state/capability program descriptors)
//! - `TKVM` (scoped tokenizer VM program descriptors)
//! - `PARS` (scoped parser/AST contract descriptors)
//! - `PRVM` (scoped parser VM program descriptors)
//! - `EXPR` (scoped expression VM contract descriptors)

use std::collections::HashMap;

use types::hierarchy::{
    CpuDescriptor, CpuExecutionProperties, DialectDescriptor, FamilyDescriptor, HierarchyError,
    HierarchyPackage, ScopedFormDescriptor, ScopedOwner, ScopedRegisterDescriptor,
};

mod operand_source;
pub use operand_source::*;
mod branch_program;
mod canonicalize;
mod cpu_support;
mod encoding_program;
mod fixup_program;
mod state_program;
mod structured_encoding_program;
#[cfg(test)]
mod tests;

pub use branch_program::*;
use canonicalize::canonicalize_package_support_chunks;
pub use canonicalize::{
    canonicalize_expr_contracts, canonicalize_expr_parser_contracts,
    canonicalize_hierarchy_metadata, canonicalize_operand_record_programs,
    canonicalize_parser_contracts, canonicalize_parser_vm_programs,
    canonicalize_register_encodings, canonicalize_selector_programs,
    canonicalize_semantic_programs, canonicalize_state_programs, canonicalize_token_policies,
    canonicalize_tokenizer_vm_programs, canonicalize_value_programs,
};
pub use cpu_support::*;
pub use encoding_program::*;
pub use fixup_program::*;
pub use state_program::*;

/// Validate a present CPEX contract against the package's CPU descriptors.
pub fn validate_cpu_execution_properties_contract(
    properties: &[CpuExecutionProperties],
    cpus: &[CpuDescriptor],
) -> Result<(), OpcpuCodecError> {
    codec::validate_cpu_execution_properties(properties, cpus)
}
pub use structured_encoding_program::*;

pub const OPASM_MAGIC: [u8; 4] = *b"OPCP";
pub const OPASM_VERSION: u16 = 0x0002;
pub const OPASM_ENDIAN_MARKER: u16 = 0x1234;

const HEADER_SIZE: usize = 12;
const TOC_ENTRY_SIZE: usize = 12;
const MAX_DECODE_ENTRY_COUNT: usize = 100_000;
const COMPACT_MODE_SELECTOR_CHUNK_VERSION_V1: u16 = 1;
const COMPACT_MODE_SELECTOR_CHUNK_VERSION_V2: u16 = 2;
const COMPACT_MODE_SELECTOR_CHUNK_VERSION_V3: u16 = 3;
const COMPACT_MODE_SELECTOR_CHUNK_VERSION_V4: u16 = 4;
const COMPACT_MODE_SELECTOR_CHUNK_VERSION_V5: u16 = 5;
const COMPACT_MODE_SELECTOR_CHUNK_VERSION_V6: u16 = 6;
const COMPACT_MODE_SELECTOR_CHUNK_VERSION_V7: u16 = 7;
const COMPACT_MODE_SELECTOR_CHUNK_VERSION_V8: u16 = 8;
const COMPACT_MODE_SELECTOR_CHUNK_VERSION_V9: u16 = 9;
const COMPACT_MODE_SELECTOR_MAX_INFLATED_BYTES: usize = 16 * 1024 * 1024;
const COMPACT_MODE_SELECTOR_THRESHOLD_BYTES: usize = 128 * 1024;
const COMPACT_FORM_CHUNK_VERSION_V1: u16 = 1;
const COMPACT_FORM_THRESHOLD_BYTES: usize = 8 * 1024;
const COMPACT_TABLE_CHUNK_VERSION_V1: u16 = 1;
const COMPACT_TABLE_THRESHOLD_BYTES: usize = 8 * 1024;
const COMPACT_SEMANTIC_PROGRAM_CHUNK_VERSION_V1: u16 = 1;
const COMPACT_SEMANTIC_PROGRAM_THRESHOLD_BYTES: usize = 8 * 1024;

const CHUNK_META: [u8; 4] = *b"META";
const CHUNK_STRS: [u8; 4] = *b"STRS";
const CHUNK_DIAG: [u8; 4] = *b"DIAG";
const CHUNK_TOKS: [u8; 4] = *b"TOKS";
const CHUNK_FAMS: [u8; 4] = *b"FAMS";
const CHUNK_CPUS: [u8; 4] = *b"CPUS";
const CHUNK_CPEX: [u8; 4] = *b"CPEX";
const CHUNK_DIAL: [u8; 4] = *b"DIAL";
const CHUNK_REGS: [u8; 4] = *b"REGS";
const CHUNK_RENC: [u8; 4] = *b"RENC";
const CHUNK_FORM: [u8; 4] = *b"FORM";
const CHUNK_CFOR: [u8; 4] = *b"CFOR";
const CHUNK_TABL: [u8; 4] = *b"TABL";
const CHUNK_CTBL: [u8; 4] = *b"CTBL";
const CHUNK_SEMV: [u8; 4] = *b"SEMV";
const CHUNK_CSEM: [u8; 4] = *b"CSEM";
const CHUNK_VALP: [u8; 4] = *b"VALP";
const CHUNK_OSFM: [u8; 4] = *b"OSFM";
const CHUNK_OPRD: [u8; 4] = *b"OPRD";
const CHUNK_CPRD: [u8; 4] = *b"CPRD";
const CHUNK_SLCT: [u8; 4] = *b"SLCT";
const CHUNK_STVM: [u8; 4] = *b"STVM";
const CHUNK_CALS: [u8; 4] = *b"CALS";
const CHUNK_MSEL: [u8; 4] = *b"MSEL";
const CHUNK_CMSE: [u8; 4] = *b"CMSE";
const CHUNK_TKVM: [u8; 4] = *b"TKVM";
const CHUNK_PARS: [u8; 4] = *b"PARS";
const CHUNK_PRVM: [u8; 4] = *b"PRVM";
const CHUNK_EXPR: [u8; 4] = *b"EXPR";
const CHUNK_EXVM: [u8; 4] = *b"EXVM";

pub const DIAG_OPTHREAD_MISSING_VM_PROGRAM: &str = "OTR001";
pub const DIAG_OPTHREAD_INVALID_FORCE_OVERRIDE: &str = "OTR002";
pub const DIAG_OPTHREAD_FORCE_UNSUPPORTED_65C02: &str = "OTR003";
pub const DIAG_OPTHREAD_FORCE_UNSUPPORTED_6502: &str = "OTR004";
pub const DIAG_TOKENIZER_INVALID_CHAR: &str = "ott001";
pub const DIAG_TOKENIZER_UNTERMINATED_STRING: &str = "ott002";
pub const DIAG_TOKENIZER_STEP_LIMIT_EXCEEDED: &str = "ott003";
pub const DIAG_TOKENIZER_TOKEN_LIMIT_EXCEEDED: &str = "ott004";
pub const DIAG_TOKENIZER_LEXEME_LIMIT_EXCEEDED: &str = "ott005";
pub const DIAG_TOKENIZER_ERROR_LIMIT_EXCEEDED: &str = "ott006";
pub const DIAG_PARSER_UNEXPECTED_TOKEN: &str = "otp001";
pub const DIAG_PARSER_EXPECTED_EXPRESSION: &str = "otp002";
pub const DIAG_PARSER_EXPECTED_OPERAND: &str = "otp003";
pub const DIAG_PARSER_INVALID_STATEMENT: &str = "otp004";
pub const DIAG_PARSER_OPASM_ENTRY_BOUNDARY_VIOLATION: &str =
    "parser.opasm.entry_boundary_violation";
pub const DIAG_PARSER_OPASM_FORBIDDEN_CROSS_CONTRACT_OPCODE: &str =
    "parser.opasm.forbidden_cross_contract_opcode";
pub const DIAG_PARSER_OPASM_UNKNOWN_SUBCALL_CONTRACT: &str =
    "parser.opasm.unknown_subcall_contract";
pub const DIAG_PARSER_OPASM_SUBCALL_VERSION_MISMATCH: &str =
    "parser.opasm.subcall_version_mismatch";
pub const DIAG_PARSER_OPASM_MISROUTED_OPCORE_DIRECTIVE: &str =
    "parser.opasm.misrouted_opcore_directive";
pub const DIAG_PARSER_OPASM_CHECKPOINT_DEPTH_EXCEEDED: &str =
    "parser.opasm.checkpoint_depth_exceeded";
pub const DIAG_ASM_GENERIC_ERRORS_DETECTED: &str = "asm001";
pub const DIAG_ASM_PREPROCESS_ERROR: &str = "asm102";
pub const DIAG_ASM_CLI_ERROR: &str = "asm101";
pub const DIAG_ASM_CONDITIONAL_STRUCTURE: &str = "asm201";
pub const DIAG_ASM_DIRECTIVE_STRUCTURE: &str = "asm202";
pub const DIAG_ASM_SYMBOL_ERROR: &str = "asm301";
pub const DIAG_ASM_EXPRESSION_ERROR: &str = "asm401";
pub const DIAG_ASM_INSTRUCTION_ERROR: &str = "asm402";
pub const DIAG_ASM_IO_ERROR: &str = "asm501";

/// VM opcode-version compatibility matrix for package-scoped contracts/programs.
///
/// - `TOKENIZER_VM_OPCODE_VERSION_V1`: tokenizer VM (`TKVM`) payloads.
/// - `PARSER_VM_OPCODE_VERSION_V1`: `.opasm` statement PRVM payloads.
/// - `EXVM_OPCODE_VERSION`: expression parser VM (`EXVM`) payloads.
/// - `EXPR_VM_OPCODE_VERSION_V1`: expression evaluator VM contracts (`EXPR`),
///   sourced from `core::expr_vm` to keep runtime/package compatibility strict.
/// - `VALUE_VM_OPCODE_VERSION_V1`: scalar value materialization (`VALP`)
///   payloads, including neutral packed-field projections.
/// - `OPERAND_RECORD_VM_VERSION_V1`: neutral operand-record construction
///   (`OPRD`) payloads, including nested addresses, register pairs/ranges/lists,
///   fields and composites.
/// - `STATE_VM_OPCODE_VERSION_V1`: neutral profile/state/capability matrices
///   (`STVM`) payloads.
///
/// Decode/validation policy for all versioned VM payloads:
/// - exact version match required for the active decoder.
/// - unknown versions must produce deterministic errors.
pub const TOKENIZER_VM_OPCODE_VERSION_V1: u16 = 0x0001;
pub const SEMANTIC_VM_OPCODE_VERSION_V1: u16 = 0x0001;
pub const ENCODING_VM_OPCODE_VERSION_V1: u16 = 0x0001;
pub const STRUCTURED_ENCODING_VM_OPCODE_VERSION_V1: u16 = 0x0001;
pub const FIXUP_VM_OPCODE_VERSION_V1: u16 = 0x0001;
pub const BRANCH_VM_OPCODE_VERSION_V1: u16 = 0x0001;
pub const COMPACT_OPERAND_RECORD_CHUNK_VERSION_V1: u16 = 0x0001;
pub const SEMANTIC_VM_OP_EMIT_U8: u8 = 0x01;
pub const SEMANTIC_VM_OP_EMIT_OPERAND: u8 = 0x02;
pub const SEMANTIC_VM_OP_END: u8 = 0xFF;
pub const VALUE_VM_OPCODE_VERSION_V1: u16 = 0x0001;
pub const VALUE_VM_OP_PUSH_LITERAL_I64: u8 = 0x01;
pub const VALUE_VM_OP_PUSH_INPUT: u8 = 0x02;
pub const VALUE_VM_OP_NORMALIZE_TWOS_COMPLEMENT: u8 = 0x03;
pub const VALUE_VM_OP_REQUIRE_SIGNED_BITS: u8 = 0x04;
pub const VALUE_VM_OP_REQUIRE_UNSIGNED_BITS: u8 = 0x05;
pub const VALUE_VM_OP_REQUIRE_RANGE_I64: u8 = 0x06;
pub const VALUE_VM_OP_ENCODE_UPPER_BOUND_AS_ZERO: u8 = 0x07;
pub const VALUE_VM_OP_SUBTRACT_INPUT_FIELD: u8 = 0x08;
pub const VALUE_VM_OP_TRUNCATE_LOW_BITS: u8 = 0x09;
pub const VALUE_VM_OP_EXTRACT_BITS: u8 = 0x0A;
pub const VALUE_VM_OP_REQUIRE_ALIGNMENT: u8 = 0x0B;
pub const VALUE_VM_MAX_TRUNCATION_BITS: u8 = 31;
pub const VALUE_VM_OP_END: u8 = 0xFF;
pub const OPERAND_RECORD_VM_VERSION_V1: u16 = 0x0001;
pub const OPERAND_RECORD_OP_REGISTER: u8 = 0x01;
pub const OPERAND_RECORD_OP_INDIRECT: u8 = 0x02;
pub const OPERAND_RECORD_OP_DISPLACEMENT: u8 = 0x03;
pub const OPERAND_RECORD_OP_INDEXED: u8 = 0x04;
pub const OPERAND_RECORD_OP_ABSOLUTE: u8 = 0x05;
pub const OPERAND_RECORD_OP_IMMEDIATE: u8 = 0x06;
pub const OPERAND_RECORD_OP_NESTED_ADDRESS: u8 = 0x07;
pub const OPERAND_RECORD_OP_REGISTER_PAIR: u8 = 0x08;
pub const OPERAND_RECORD_OP_REGISTER_RANGE: u8 = 0x09;
pub const OPERAND_RECORD_OP_REGISTER_LIST: u8 = 0x0A;
pub const OPERAND_RECORD_OP_FIELD: u8 = 0x0B;
pub const OPERAND_RECORD_OP_COMPOSITE: u8 = 0x0C;
pub const OPERAND_RECORD_OP_END: u8 = 0xFF;
pub const SELECTOR_VM_OPCODE_VERSION_V1: u16 = 0x0001;
pub const SELECTOR_VM_OP_MATCH_EXACT: u8 = 0x01;
pub const SELECTOR_VM_OP_MATCH_PREFIX: u8 = 0x02;
pub const SELECTOR_VM_OP_SELECT_TARGET: u8 = 0x03;
pub const SELECTOR_VM_OP_SELECT_DIAGNOSTIC: u8 = 0x04;
pub const SELECTOR_VM_OP_MAP_EXACT: u8 = 0x05;
pub const SELECTOR_VM_OP_REWRITE_SUFFIX: u8 = 0x06;
pub const SELECTOR_VM_OP_END: u8 = 0xFF;
pub const PARSER_VM_OPCODE_VERSION_V1: u16 = 0x0001;
pub const EXVM_OPCODE_VERSION: u16 = 0x0001;
pub const PARSER_GRAMMAR_ID_LINE_V1: &str = "opforge.line.v1";
pub const PARSER_AST_SCHEMA_ID_LINE_V1: &str = "opforge.ast.line.v1";
pub const EXPR_VM_OPCODE_VERSION_V1: u16 = super::expr_vm_compat::EXPR_VM_OPCODE_VERSION_V1;
pub const DIAG_EXPR_INVALID_OPCODE: &str = super::expr_vm_compat::DIAG_EXPR_INVALID_OPCODE;
pub const DIAG_EXPR_STACK_UNDERFLOW: &str = super::expr_vm_compat::DIAG_EXPR_STACK_UNDERFLOW;
pub const DIAG_EXPR_STACK_DEPTH_EXCEEDED: &str =
    super::expr_vm_compat::DIAG_EXPR_STACK_DEPTH_EXCEEDED;
pub const DIAG_EXPR_UNKNOWN_SYMBOL: &str = super::expr_vm_compat::DIAG_EXPR_UNKNOWN_SYMBOL;
pub const DIAG_EXPR_EVAL_FAILURE: &str = super::expr_vm_compat::DIAG_EXPR_EVAL_FAILURE;
pub const DIAG_EXPR_UNSUPPORTED_FEATURE: &str =
    super::expr_vm_compat::DIAG_EXPR_UNSUPPORTED_FEATURE;
pub const DIAG_EXPR_BUDGET_EXCEEDED: &str = super::expr_vm_compat::DIAG_EXPR_BUDGET_EXCEEDED;
pub const DIAG_EXPR_INVALID_PROGRAM: &str = super::expr_vm_compat::DIAG_EXPR_INVALID_PROGRAM;

/// Package metadata descriptor (`META` chunk).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PackageMetaDescriptor {
    pub package_id: String,
    pub package_version: String,
    pub capability_flags: u32,
}

impl Default for PackageMetaDescriptor {
    fn default() -> Self {
        Self {
            package_id: "opforge.generated".to_string(),
            package_version: "0.1.0".to_string(),
            capability_flags: 0,
        }
    }
}

/// Diagnostic descriptor (`DIAG` chunk).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DiagnosticDescriptor {
    pub code: String,
    pub message_template: String,
}

/// Scoped VM program descriptor for one mnemonic + mode-key encode template.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct VmProgramDescriptor {
    pub owner: ScopedOwner,
    pub mnemonic: String,
    pub mode_key: String,
    pub program: Vec<u8>,
}

/// Independently versioned, package-owned semantic bytecode selected by scope and id.
///
/// This descriptor is intentionally CPU-neutral. Families define the meaning and
/// contents of programs; the shared package/runtime only validate and execute the
/// portable byte-emission contract.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
#[repr(u16)]
pub enum SemanticProgramKind {
    Fixed = 1,
    Encoding = 2,
    StructuredEncoding = 3,
    Fixup = 4,
    Branch = 5,
}

impl SemanticProgramKind {
    pub fn from_wire(kind: u16, revision: u16) -> Result<Self, OpcpuCodecError> {
        let kind = match kind {
            1 => Self::Fixed,
            2 => Self::Encoding,
            3 => Self::StructuredEncoding,
            4 => Self::Fixup,
            5 => Self::Branch,
            _ => {
                return Err(OpcpuCodecError::InvalidChunkFormat {
                    chunk: "SEMV".to_string(),
                    detail: format!("unsupported semantic VM program kind {kind}"),
                })
            }
        };
        if revision != kind.opcode_version() {
            return Err(OpcpuCodecError::InvalidChunkFormat {
                chunk: "SEMV".to_string(),
                detail: format!("unsupported {kind:?} VM opcode revision {revision}"),
            });
        }
        Ok(kind)
    }

    pub fn opcode_version(self) -> u16 {
        match self {
            Self::Fixed => SEMANTIC_VM_OPCODE_VERSION_V1,
            Self::Encoding => ENCODING_VM_OPCODE_VERSION_V1,
            Self::StructuredEncoding => STRUCTURED_ENCODING_VM_OPCODE_VERSION_V1,
            Self::Fixup => FIXUP_VM_OPCODE_VERSION_V1,
            Self::Branch => BRANCH_VM_OPCODE_VERSION_V1,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SemanticProgramDescriptor {
    pub owner: ScopedOwner,
    pub id: String,
    pub kind: SemanticProgramKind,
    pub program: Vec<u8>,
}

/// Independently versioned scalar materialization selected by scope and id.
///
/// Programs consume only literal values or already-evaluated scalar inputs. CPU
/// families own program construction; the package and runtime own only the
/// portable numeric operations and their deterministic bounds behavior.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ValueProgramDescriptor {
    pub owner: ScopedOwner,
    pub id: String,
    pub opcode_version: u16,
    pub program: Vec<u8>,
}

/// Independently versioned constructor for one CPU-neutral operand record.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct OperandRecordProgramDescriptor {
    pub owner: ScopedOwner,
    pub id: String,
    pub schema_version: u16,
    pub program: Vec<u8>,
}

/// Independently versioned, CPU-neutral selector choice program.
///
/// Programs match an input key by exact spelling or prefix and select either
/// an opaque package-owned target id or a declared diagnostic code. The shared
/// package/runtime assigns no CPU-specific meaning to either string.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SelectorProgramDescriptor {
    pub owner: ScopedOwner,
    pub id: String,
    pub opcode_version: u16,
    pub priority: u16,
    pub cpu_allow_list: Option<Vec<String>>,
    pub program: Vec<u8>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum SelectorProgramMatcher {
    Exact(Vec<String>),
    Prefix(Vec<String>),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum SelectorProgramOutcome {
    Target(String),
    Diagnostic(String),
}

pub fn compile_selector_program(
    matcher: SelectorProgramMatcher,
    outcome: SelectorProgramOutcome,
) -> Result<Vec<u8>, OpcpuCodecError> {
    fn push_strings(program: &mut Vec<u8>, values: &[String]) -> Result<(), OpcpuCodecError> {
        let count = u8::try_from(values.len()).map_err(|_| OpcpuCodecError::CountOutOfRange {
            context: "selector VM matcher count exceeds u8".to_string(),
        })?;
        if count == 0 {
            return Err(OpcpuCodecError::InvalidChunkFormat {
                chunk: "SLCT".to_string(),
                detail: "selector VM matcher list must not be empty".to_string(),
            });
        }
        program.push(count);
        for value in values {
            let bytes = value.as_bytes();
            let len = u8::try_from(bytes.len()).map_err(|_| OpcpuCodecError::CountOutOfRange {
                context: "selector VM string length exceeds u8".to_string(),
            })?;
            if len == 0 {
                return Err(OpcpuCodecError::InvalidChunkFormat {
                    chunk: "SLCT".to_string(),
                    detail: "selector VM strings must not be empty".to_string(),
                });
            }
            program.push(len);
            program.extend_from_slice(bytes);
        }
        Ok(())
    }

    let mut program = Vec::new();
    match matcher {
        SelectorProgramMatcher::Exact(values) => {
            program.push(SELECTOR_VM_OP_MATCH_EXACT);
            push_strings(&mut program, &values)?;
        }
        SelectorProgramMatcher::Prefix(values) => {
            program.push(SELECTOR_VM_OP_MATCH_PREFIX);
            push_strings(&mut program, &values)?;
        }
    }
    match outcome {
        SelectorProgramOutcome::Target(value) => {
            program.push(SELECTOR_VM_OP_SELECT_TARGET);
            push_strings(&mut program, &[value])?;
        }
        SelectorProgramOutcome::Diagnostic(value) => {
            program.push(SELECTOR_VM_OP_SELECT_DIAGNOSTIC);
            push_strings(&mut program, &[value])?;
        }
    }
    program.push(SELECTOR_VM_OP_END);
    validate_selector_program(SELECTOR_VM_OPCODE_VERSION_V1, &program)?;
    Ok(program)
}

/// Compile a compact exact-key mapping table. This is semantically equivalent
/// to several equal-priority exact-match/target programs, without repeating
/// scoped descriptor metadata for every alias.
pub fn compile_selector_map_program(
    mappings: &[(String, String)],
) -> Result<Vec<u8>, OpcpuCodecError> {
    let count = u8::try_from(mappings.len()).map_err(|_| OpcpuCodecError::CountOutOfRange {
        context: "selector VM mapping count exceeds u8".to_string(),
    })?;
    if count == 0 {
        return Err(OpcpuCodecError::InvalidChunkFormat {
            chunk: "SLCT".to_string(),
            detail: "selector VM mapping table must not be empty".to_string(),
        });
    }
    let mut program = vec![SELECTOR_VM_OP_MAP_EXACT, count];
    for (input, target) in mappings {
        for value in [input, target] {
            let bytes = value.as_bytes();
            let len = u8::try_from(bytes.len()).map_err(|_| OpcpuCodecError::CountOutOfRange {
                context: "selector VM mapping string length exceeds u8".to_string(),
            })?;
            if len == 0 {
                return Err(OpcpuCodecError::InvalidChunkFormat {
                    chunk: "SLCT".to_string(),
                    detail: "selector VM mapping strings must not be empty".to_string(),
                });
            }
            program.push(len);
            program.extend_from_slice(bytes);
        }
    }
    program.push(SELECTOR_VM_OP_END);
    validate_selector_program(SELECTOR_VM_OPCODE_VERSION_V1, &program)?;
    Ok(program)
}

/// Compile a compact qualified-name rewrite table. Exact `base + from_suffix`
/// inputs select `target_base + to_suffix`; another qualifier on a declared
/// base selects the supplied package diagnostic.
pub fn compile_selector_suffix_program(
    base_mappings: &[(String, String)],
    qualifier_prefix: &str,
    from_suffix: &str,
    to_suffix: &str,
    diagnostic: &str,
) -> Result<Vec<u8>, OpcpuCodecError> {
    let count =
        u8::try_from(base_mappings.len()).map_err(|_| OpcpuCodecError::CountOutOfRange {
            context: "selector VM suffix mapping count exceeds u8".to_string(),
        })?;
    if count == 0 {
        return Err(OpcpuCodecError::InvalidChunkFormat {
            chunk: "SLCT".to_string(),
            detail: "selector VM suffix mapping table must not be empty".to_string(),
        });
    }
    let mut program = vec![SELECTOR_VM_OP_REWRITE_SUFFIX, count];
    for (input, target) in base_mappings {
        push_one_selector_string(&mut program, input)?;
        push_one_selector_string(&mut program, target)?;
    }
    for value in [qualifier_prefix, from_suffix, to_suffix, diagnostic] {
        push_one_selector_string(&mut program, value)?;
    }
    program.push(SELECTOR_VM_OP_END);
    validate_selector_program(SELECTOR_VM_OPCODE_VERSION_V1, &program)?;
    Ok(program)
}

fn push_one_selector_string(program: &mut Vec<u8>, value: &str) -> Result<(), OpcpuCodecError> {
    let bytes = value.as_bytes();
    let len = u8::try_from(bytes.len()).map_err(|_| OpcpuCodecError::CountOutOfRange {
        context: "selector VM string length exceeds u8".to_string(),
    })?;
    if len == 0 {
        return Err(OpcpuCodecError::InvalidChunkFormat {
            chunk: "SLCT".to_string(),
            detail: "selector VM strings must not be empty".to_string(),
        });
    }
    program.push(len);
    program.extend_from_slice(bytes);
    Ok(())
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum OperandRecordBaseSource {
    Register(u8),
    ProgramCounter,
    Suppressed,
}

#[repr(u8)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum OperandRecordUpdate {
    None,
    Postincrement,
    Predecrement,
}

#[repr(u8)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum OperandRecordIndirection {
    None,
    Preindexed,
    Postindexed,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum OperandRecordOptionalValueSource {
    None,
    Input { index: u8, width_bits: u8 },
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum OperandRecordOptionalIndexSource {
    None,
    Input {
        index: u8,
        width_bits: u8,
        scale: u8,
    },
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum OperandRecordFieldSource {
    Register(u8),
    Value(u8),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum OperandRecordProgram {
    Register {
        register_input: u8,
    },
    Indirect {
        register_input: u8,
        update: OperandRecordUpdate,
    },
    Displacement {
        base: OperandRecordBaseSource,
        value_input: u8,
    },
    Indexed {
        base: OperandRecordBaseSource,
        index_register_input: u8,
        index_width_bits: u8,
        scale: u8,
        value_input: u8,
    },
    Absolute {
        value_input: u8,
        width_bits: u8,
    },
    Immediate {
        value_input: u8,
    },
    NestedAddress {
        base: OperandRecordBaseSource,
        base_displacement: OperandRecordOptionalValueSource,
        index: OperandRecordOptionalIndexSource,
        indirection: OperandRecordIndirection,
        outer_displacement: OperandRecordOptionalValueSource,
    },
    RegisterPair {
        left_register_input: u8,
        right_register_input: u8,
        indirect: bool,
    },
    RegisterRange {
        start_register_input: u8,
        end_register_input: u8,
    },
    RegisterList {
        first_register_input: u8,
    },
    Field {
        record_input: u8,
        offset: OperandRecordFieldSource,
        width: OperandRecordFieldSource,
    },
    Composite {
        format: u16,
        first_record_input: Option<u8>,
    },
}

/// Compile one neutral operand-record constructor.
pub fn compile_operand_record_program(
    record: OperandRecordProgram,
) -> Result<Vec<u8>, OpcpuCodecError> {
    let mut program = Vec::new();
    let push_base = |program: &mut Vec<u8>, base: OperandRecordBaseSource| match base {
        OperandRecordBaseSource::Register(input) => program.extend_from_slice(&[0, input]),
        OperandRecordBaseSource::ProgramCounter => program.extend_from_slice(&[1, 0]),
        OperandRecordBaseSource::Suppressed => program.extend_from_slice(&[2, 0]),
    };
    let push_optional_value =
        |program: &mut Vec<u8>, source: OperandRecordOptionalValueSource| match source {
            OperandRecordOptionalValueSource::None => program.extend_from_slice(&[u8::MAX, 0]),
            OperandRecordOptionalValueSource::Input { index, width_bits } => {
                program.extend_from_slice(&[index, width_bits]);
            }
        };
    let push_field = |program: &mut Vec<u8>, source: OperandRecordFieldSource| match source {
        OperandRecordFieldSource::Register(index) => program.extend_from_slice(&[0, index]),
        OperandRecordFieldSource::Value(index) => program.extend_from_slice(&[1, index]),
    };
    match record {
        OperandRecordProgram::Register { register_input } => {
            program.extend_from_slice(&[OPERAND_RECORD_OP_REGISTER, register_input]);
        }
        OperandRecordProgram::Indirect {
            register_input,
            update,
        } => {
            program.extend_from_slice(&[OPERAND_RECORD_OP_INDIRECT, register_input, update as u8]);
        }
        OperandRecordProgram::Displacement { base, value_input } => {
            program.push(OPERAND_RECORD_OP_DISPLACEMENT);
            push_base(&mut program, base);
            program.push(value_input);
        }
        OperandRecordProgram::Indexed {
            base,
            index_register_input,
            index_width_bits,
            scale,
            value_input,
        } => {
            program.push(OPERAND_RECORD_OP_INDEXED);
            push_base(&mut program, base);
            program.extend_from_slice(&[
                index_register_input,
                index_width_bits,
                scale,
                value_input,
            ]);
        }
        OperandRecordProgram::Absolute {
            value_input,
            width_bits,
        } => program.extend_from_slice(&[OPERAND_RECORD_OP_ABSOLUTE, value_input, width_bits]),
        OperandRecordProgram::Immediate { value_input } => {
            program.extend_from_slice(&[OPERAND_RECORD_OP_IMMEDIATE, value_input]);
        }
        OperandRecordProgram::NestedAddress {
            base,
            base_displacement,
            index,
            indirection,
            outer_displacement,
        } => {
            program.push(OPERAND_RECORD_OP_NESTED_ADDRESS);
            push_base(&mut program, base);
            push_optional_value(&mut program, base_displacement);
            match index {
                OperandRecordOptionalIndexSource::None => {
                    program.extend_from_slice(&[u8::MAX, 0, 0]);
                }
                OperandRecordOptionalIndexSource::Input {
                    index,
                    width_bits,
                    scale,
                } => program.extend_from_slice(&[index, width_bits, scale]),
            }
            program.push(indirection as u8);
            push_optional_value(&mut program, outer_displacement);
        }
        OperandRecordProgram::RegisterPair {
            left_register_input,
            right_register_input,
            indirect,
        } => program.extend_from_slice(&[
            OPERAND_RECORD_OP_REGISTER_PAIR,
            left_register_input,
            right_register_input,
            u8::from(indirect),
        ]),
        OperandRecordProgram::RegisterRange {
            start_register_input,
            end_register_input,
        } => program.extend_from_slice(&[
            OPERAND_RECORD_OP_REGISTER_RANGE,
            start_register_input,
            end_register_input,
        ]),
        OperandRecordProgram::RegisterList {
            first_register_input,
        } => program.extend_from_slice(&[OPERAND_RECORD_OP_REGISTER_LIST, first_register_input]),
        OperandRecordProgram::Field {
            record_input,
            offset,
            width,
        } => {
            program.extend_from_slice(&[OPERAND_RECORD_OP_FIELD, record_input]);
            push_field(&mut program, offset);
            push_field(&mut program, width);
        }
        OperandRecordProgram::Composite {
            format,
            first_record_input,
        } => {
            program.push(OPERAND_RECORD_OP_COMPOSITE);
            program.extend_from_slice(&format.to_le_bytes());
            program.push(first_record_input.unwrap_or(u8::MAX));
        }
    }
    program.push(OPERAND_RECORD_OP_END);
    validate_operand_record_program(OPERAND_RECORD_VM_VERSION_V1, &program)?;
    Ok(program)
}

/// Validate one operand-record constructor without interpreting family meaning.
pub fn validate_operand_record_program(
    schema_version: u16,
    program: &[u8],
) -> Result<(), OpcpuCodecError> {
    fn invalid(detail: impl Into<String>) -> OpcpuCodecError {
        OpcpuCodecError::InvalidChunkFormat {
            chunk: "OPRD".to_string(),
            detail: detail.into(),
        }
    }
    if schema_version != OPERAND_RECORD_VM_VERSION_V1 {
        return Err(invalid(format!(
            "unsupported operand-record schema version {schema_version}"
        )));
    }
    let opcode = *program
        .first()
        .ok_or_else(|| invalid("operand-record program is empty"))?;
    let payload_len = match opcode {
        OPERAND_RECORD_OP_REGISTER | OPERAND_RECORD_OP_IMMEDIATE => 1,
        OPERAND_RECORD_OP_INDIRECT | OPERAND_RECORD_OP_ABSOLUTE => 2,
        OPERAND_RECORD_OP_DISPLACEMENT => 3,
        OPERAND_RECORD_OP_INDEXED => 6,
        OPERAND_RECORD_OP_NESTED_ADDRESS => 10,
        OPERAND_RECORD_OP_REGISTER_PAIR => 3,
        OPERAND_RECORD_OP_REGISTER_RANGE => 2,
        OPERAND_RECORD_OP_REGISTER_LIST => 1,
        OPERAND_RECORD_OP_FIELD => 5,
        OPERAND_RECORD_OP_COMPOSITE => 3,
        other => {
            return Err(invalid(format!(
                "unknown operand-record opcode {other:#04x}"
            )))
        }
    };
    if program.len() != payload_len + 2 || program.last() != Some(&OPERAND_RECORD_OP_END) {
        return Err(invalid(
            "operand-record program has a truncated or trailing payload",
        ));
    }
    match opcode {
        OPERAND_RECORD_OP_INDIRECT if program[2] > OperandRecordUpdate::Predecrement as u8 => {
            return Err(invalid("operand-record update mode is invalid"));
        }
        OPERAND_RECORD_OP_DISPLACEMENT | OPERAND_RECORD_OP_INDEXED if program[1] > 1 => {
            return Err(invalid("operand-record base kind is invalid"));
        }
        OPERAND_RECORD_OP_DISPLACEMENT | OPERAND_RECORD_OP_INDEXED
            if program[1] == 1 && program[2] != 0 =>
        {
            return Err(invalid(
                "operand-record program-counter base has a nonzero reserved byte",
            ));
        }
        OPERAND_RECORD_OP_INDEXED => {
            if !matches!(program[4], 8 | 16 | 32 | 64) {
                return Err(invalid("operand-record index width is invalid"));
            }
            if !program[5].is_power_of_two() {
                return Err(invalid(
                    "operand-record index scale must be a nonzero power of two",
                ));
            }
        }
        OPERAND_RECORD_OP_ABSOLUTE if !matches!(program[2], 8 | 16 | 24 | 32 | 64) => {
            return Err(invalid("operand-record absolute width is invalid"));
        }
        OPERAND_RECORD_OP_NESTED_ADDRESS => {
            if program[1] > 2 || (program[1] != 0 && program[2] != 0) {
                return Err(invalid("operand-record nested base is invalid"));
            }
            for (index, width) in [(program[3], program[4]), (program[9], program[10])] {
                if (index == u8::MAX) != (width == 0)
                    || (index != u8::MAX && !matches!(width, 16 | 32))
                {
                    return Err(invalid("operand-record optional displacement is invalid"));
                }
            }
            if (program[5] == u8::MAX) != (program[6] == 0 && program[7] == 0)
                || (program[5] != u8::MAX
                    && (!matches!(program[6], 16 | 32) || !program[7].is_power_of_two()))
            {
                return Err(invalid("operand-record optional index is invalid"));
            }
            if program[8] > OperandRecordIndirection::Postindexed as u8 {
                return Err(invalid("operand-record indirection kind is invalid"));
            }
        }
        OPERAND_RECORD_OP_REGISTER_PAIR if program[3] > 1 => {
            return Err(invalid("operand-record pair indirect flag is invalid"));
        }
        OPERAND_RECORD_OP_FIELD if !matches!(program[2], 0 | 1) || !matches!(program[4], 0 | 1) => {
            return Err(invalid("operand-record field source kind is invalid"));
        }
        _ => {}
    }
    Ok(())
}

/// Validate one selector choice program without interpreting target ids or
/// diagnostic codes.
pub fn validate_selector_program(
    opcode_version: u16,
    program: &[u8],
) -> Result<(), OpcpuCodecError> {
    fn invalid(detail: impl Into<String>) -> OpcpuCodecError {
        OpcpuCodecError::InvalidChunkFormat {
            chunk: "SLCT".to_string(),
            detail: detail.into(),
        }
    }
    fn read_strings<'a>(
        program: &'a [u8],
        pc: &mut usize,
        label: &str,
    ) -> Result<Vec<&'a str>, OpcpuCodecError> {
        let count = *program
            .get(*pc)
            .ok_or_else(|| invalid(format!("selector VM {label} count is truncated")))?;
        *pc += 1;
        if count == 0 {
            return Err(invalid(format!(
                "selector VM {label} list must not be empty"
            )));
        }
        let mut values = Vec::with_capacity(count as usize);
        for _ in 0..count {
            values.push(read_one_string(program, pc, label)?);
        }
        Ok(values)
    }
    fn read_one_string<'a>(
        program: &'a [u8],
        pc: &mut usize,
        label: &str,
    ) -> Result<&'a str, OpcpuCodecError> {
        let len = *program
            .get(*pc)
            .ok_or_else(|| invalid(format!("selector VM {label} length is truncated")))?
            as usize;
        *pc += 1;
        if len == 0 {
            return Err(invalid(format!(
                "selector VM {label} string must not be empty"
            )));
        }
        let end = pc
            .checked_add(len)
            .filter(|end| *end <= program.len())
            .ok_or_else(|| invalid(format!("selector VM {label} string is truncated")))?;
        let value = std::str::from_utf8(&program[*pc..end])
            .map_err(|_| invalid(format!("selector VM {label} string is not UTF-8")))?;
        *pc = end;
        Ok(value)
    }

    if opcode_version != SELECTOR_VM_OPCODE_VERSION_V1 {
        return Err(invalid(format!(
            "unsupported selector VM opcode version {opcode_version}"
        )));
    }
    let mut pc = 0usize;
    let matcher = *program
        .get(pc)
        .ok_or_else(|| invalid("selector VM program is empty"))?;
    pc += 1;
    if matcher == SELECTOR_VM_OP_MAP_EXACT {
        let count = *program
            .get(pc)
            .ok_or_else(|| invalid("selector VM mapping count is truncated"))?;
        pc += 1;
        if count == 0 {
            return Err(invalid("selector VM mapping table must not be empty"));
        }
        let mut inputs = std::collections::HashSet::new();
        for _ in 0..count {
            let input = read_one_string(program, &mut pc, "mapping input")?;
            let _target = read_one_string(program, &mut pc, "mapping target")?;
            if !inputs.insert(input.to_ascii_lowercase()) {
                return Err(invalid("selector VM mapping contains a duplicate input"));
            }
        }
        if program.get(pc) != Some(&SELECTOR_VM_OP_END) || pc + 1 != program.len() {
            return Err(invalid("selector VM mapping has an invalid END"));
        }
        return Ok(());
    }
    if matcher == SELECTOR_VM_OP_REWRITE_SUFFIX {
        let count = *program
            .get(pc)
            .ok_or_else(|| invalid("selector VM suffix mapping count is truncated"))?;
        pc += 1;
        if count == 0 {
            return Err(invalid(
                "selector VM suffix mapping table must not be empty",
            ));
        }
        let mut inputs = std::collections::HashSet::new();
        for _ in 0..count {
            let input = read_one_string(program, &mut pc, "suffix mapping input")?;
            let _target = read_one_string(program, &mut pc, "suffix mapping target")?;
            if !inputs.insert(input.to_ascii_lowercase()) {
                return Err(invalid(
                    "selector VM suffix mapping contains a duplicate input",
                ));
            }
        }
        for label in [
            "qualifier prefix",
            "input suffix",
            "output suffix",
            "suffix diagnostic",
        ] {
            let _ = read_one_string(program, &mut pc, label)?;
        }
        if program.get(pc) != Some(&SELECTOR_VM_OP_END) || pc + 1 != program.len() {
            return Err(invalid("selector VM suffix mapping has an invalid END"));
        }
        return Ok(());
    }
    if !matches!(
        matcher,
        SELECTOR_VM_OP_MATCH_EXACT | SELECTOR_VM_OP_MATCH_PREFIX
    ) {
        return Err(invalid(format!(
            "selector VM program has invalid matcher opcode {matcher:#04x}"
        )));
    }
    let _ = read_strings(program, &mut pc, "matcher")?;

    let outcome = *program
        .get(pc)
        .ok_or_else(|| invalid("selector VM program is truncated before outcome"))?;
    pc += 1;
    if !matches!(
        outcome,
        SELECTOR_VM_OP_SELECT_TARGET | SELECTOR_VM_OP_SELECT_DIAGNOSTIC
    ) {
        return Err(invalid(format!(
            "selector VM program has invalid outcome opcode {outcome:#04x}"
        )));
    }
    let values = read_strings(program, &mut pc, "outcome")?;
    if values.len() != 1 {
        return Err(invalid(
            "selector VM program must select exactly one target or diagnostic",
        ));
    }
    if program.get(pc) != Some(&SELECTOR_VM_OP_END) {
        return Err(invalid("selector VM program is truncated before END"));
    }
    pc += 1;
    if pc != program.len() {
        return Err(invalid("selector VM program has trailing bytes after END"));
    }
    Ok(())
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ValueProgramSource {
    Literal(i64),
    Input(u8),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ValueConstraint {
    NormalizeTwosComplement(u8),
    SignedBits(u8),
    UnsignedBits(u8),
    InclusiveRange {
        min: i64,
        max: i64,
    },
    EncodeUpperBoundAsZero(u8),
    SubtractInputField(ValueInputField),
    /// Keep the unsigned low bits, yielding a value representable by native scalar transport.
    TruncateLowBits(u8),
    /// Extract bits from the low 32 bits. A full-width result is a signed 32-bit pattern.
    ExtractBits {
        lsb: u8,
        bits: u8,
    },
    /// Require an integer multiple of a nonzero power of two.
    Aligned(u32),
}

/// Subtract a positioned field of another input, keeping `wrap_width` low bits.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ValueInputField {
    pub input: u8,
    pub source_lsb: u8,
    pub field_width: u8,
    pub destination_lsb: u8,
    pub wrap_width: u8,
}

impl ValueInputField {
    pub const OPERAND_BYTES: usize = 5;

    fn encode(self) -> [u8; Self::OPERAND_BYTES] {
        [
            self.input,
            self.source_lsb,
            self.field_width,
            self.destination_lsb,
            self.wrap_width,
        ]
    }

    pub fn decode(bytes: &[u8]) -> Result<Self, &'static str> {
        let [input, source_lsb, field_width, destination_lsb, wrap_width] = bytes else {
            return Err("value VM input-field subtraction is truncated");
        };
        if !(1..=31).contains(wrap_width) {
            return Err("value VM input-field wrap width is outside 1..=31");
        }
        if *field_width == 0 || u16::from(*source_lsb) + u16::from(*field_width) > 32 {
            return Err("value VM input field is outside the 32-bit scalar input");
        }
        if u16::from(*destination_lsb) + u16::from(*field_width) > u16::from(*wrap_width) {
            return Err("value VM input field does not fit the wrapping result");
        }
        Ok(Self {
            input: *input,
            source_lsb: *source_lsb,
            field_width: *field_width,
            destination_lsb: *destination_lsb,
            wrap_width: *wrap_width,
        })
    }
}

/// Compile a CPU-neutral scalar program from one source and ordered constraints.
pub fn compile_value_program(
    source: ValueProgramSource,
    constraints: &[ValueConstraint],
) -> Result<Vec<u8>, OpcpuCodecError> {
    let mut program = Vec::new();
    match source {
        ValueProgramSource::Literal(value) => {
            program.push(VALUE_VM_OP_PUSH_LITERAL_I64);
            program.extend_from_slice(&value.to_le_bytes());
        }
        ValueProgramSource::Input(index) => {
            program.push(VALUE_VM_OP_PUSH_INPUT);
            program.push(index);
        }
    }
    for constraint in constraints {
        match *constraint {
            ValueConstraint::NormalizeTwosComplement(bits) => {
                program.push(VALUE_VM_OP_NORMALIZE_TWOS_COMPLEMENT);
                program.push(bits);
            }
            ValueConstraint::SignedBits(bits) => {
                program.push(VALUE_VM_OP_REQUIRE_SIGNED_BITS);
                program.push(bits);
            }
            ValueConstraint::UnsignedBits(bits) => {
                program.push(VALUE_VM_OP_REQUIRE_UNSIGNED_BITS);
                program.push(bits);
            }
            ValueConstraint::InclusiveRange { min, max } => {
                program.push(VALUE_VM_OP_REQUIRE_RANGE_I64);
                program.extend_from_slice(&min.to_le_bytes());
                program.extend_from_slice(&max.to_le_bytes());
            }
            ValueConstraint::EncodeUpperBoundAsZero(bits) => {
                program.push(VALUE_VM_OP_ENCODE_UPPER_BOUND_AS_ZERO);
                program.push(bits);
            }
            ValueConstraint::TruncateLowBits(bits) => {
                program.push(VALUE_VM_OP_TRUNCATE_LOW_BITS);
                program.push(bits);
            }
            ValueConstraint::ExtractBits { lsb, bits } => {
                program.extend_from_slice(&[VALUE_VM_OP_EXTRACT_BITS, lsb, bits]);
            }
            ValueConstraint::Aligned(alignment) => {
                if !alignment.is_power_of_two() {
                    return Err(OpcpuCodecError::InvalidChunkFormat {
                        chunk: "VALP".to_string(),
                        detail: "value VM alignment must be a nonzero power of two".to_string(),
                    });
                }
                program.extend_from_slice(&[
                    VALUE_VM_OP_REQUIRE_ALIGNMENT,
                    alignment.trailing_zeros() as u8,
                ]);
            }
            ValueConstraint::SubtractInputField(field) => {
                program.push(VALUE_VM_OP_SUBTRACT_INPUT_FIELD);
                program.extend_from_slice(&field.encode());
            }
        }
    }
    program.push(VALUE_VM_OP_END);
    validate_value_program(VALUE_VM_OPCODE_VERSION_V1, &program)?;
    Ok(program)
}

/// Validate one scalar-value program without interpreting family semantics.
pub fn validate_value_program(opcode_version: u16, program: &[u8]) -> Result<(), OpcpuCodecError> {
    fn invalid(detail: impl Into<String>) -> OpcpuCodecError {
        OpcpuCodecError::InvalidChunkFormat {
            chunk: "VALP".to_string(),
            detail: detail.into(),
        }
    }

    if opcode_version != VALUE_VM_OPCODE_VERSION_V1 {
        return Err(invalid(format!(
            "unsupported value VM opcode version {opcode_version}"
        )));
    }

    let mut pc = 0usize;
    let mut has_value = false;
    loop {
        let opcode = *program
            .get(pc)
            .ok_or_else(|| invalid("value VM program is truncated before END"))?;
        pc += 1;
        match opcode {
            VALUE_VM_OP_PUSH_LITERAL_I64 => {
                if has_value {
                    return Err(invalid("value VM program defines more than one source"));
                }
                pc = pc
                    .checked_add(8)
                    .filter(|end| *end <= program.len())
                    .ok_or_else(|| invalid("value VM literal is truncated"))?;
                has_value = true;
            }
            VALUE_VM_OP_PUSH_INPUT => {
                if has_value {
                    return Err(invalid("value VM program defines more than one source"));
                }
                pc = pc
                    .checked_add(1)
                    .filter(|end| *end <= program.len())
                    .ok_or_else(|| invalid("value VM input index is truncated"))?;
                has_value = true;
            }
            VALUE_VM_OP_NORMALIZE_TWOS_COMPLEMENT
            | VALUE_VM_OP_REQUIRE_SIGNED_BITS
            | VALUE_VM_OP_REQUIRE_UNSIGNED_BITS => {
                if !has_value {
                    return Err(invalid("value VM constraint precedes its source"));
                }
                let bits = *program
                    .get(pc)
                    .ok_or_else(|| invalid("value VM bit width is truncated"))?;
                pc += 1;
                if !(1..=64).contains(&bits) {
                    return Err(invalid(format!(
                        "value VM bit width {bits} is outside 1..=64"
                    )));
                }
            }
            VALUE_VM_OP_REQUIRE_RANGE_I64 => {
                if !has_value {
                    return Err(invalid("value VM constraint precedes its source"));
                }
                let end = pc
                    .checked_add(16)
                    .filter(|end| *end <= program.len())
                    .ok_or_else(|| invalid("value VM inclusive range is truncated"))?;
                let min = i64::from_le_bytes(program[pc..pc + 8].try_into().expect("8 bytes"));
                let max = i64::from_le_bytes(program[pc + 8..end].try_into().expect("8 bytes"));
                if min > max {
                    return Err(invalid(format!(
                        "value VM inclusive range minimum {min} exceeds maximum {max}"
                    )));
                }
                pc = end;
            }
            VALUE_VM_OP_ENCODE_UPPER_BOUND_AS_ZERO => {
                if !has_value {
                    return Err(invalid("value VM projection precedes its source"));
                }
                let bits = *program
                    .get(pc)
                    .ok_or_else(|| invalid("value VM packed-field width is truncated"))?;
                pc += 1;
                if !(1..=62).contains(&bits) {
                    return Err(invalid(format!(
                        "value VM packed-field width {bits} is outside 1..=62"
                    )));
                }
            }
            VALUE_VM_OP_TRUNCATE_LOW_BITS => {
                if !has_value {
                    return Err(invalid("value VM projection precedes its source"));
                }
                let bits = *program
                    .get(pc)
                    .ok_or_else(|| invalid("value VM truncation width is truncated"))?;
                pc += 1;
                if !(1..=VALUE_VM_MAX_TRUNCATION_BITS).contains(&bits) {
                    return Err(invalid(format!(
                        "value VM truncation width {bits} is outside 1..={VALUE_VM_MAX_TRUNCATION_BITS}"
                    )));
                }
            }
            VALUE_VM_OP_EXTRACT_BITS => {
                if !has_value {
                    return Err(invalid("value VM bit extraction precedes its source"));
                }
                let Some(&[lsb, bits]) = program.get(pc..pc + 2) else {
                    return Err(invalid("value VM bit extraction is truncated"));
                };
                pc += 2;
                if bits == 0 || u16::from(lsb) + u16::from(bits) > 32 {
                    return Err(invalid(
                        "value VM bit extraction is outside the 32-bit scalar",
                    ));
                }
            }
            VALUE_VM_OP_REQUIRE_ALIGNMENT => {
                if !has_value {
                    return Err(invalid("value VM alignment constraint precedes its source"));
                }
                let exponent = *program
                    .get(pc)
                    .ok_or_else(|| invalid("value VM alignment exponent is truncated"))?;
                pc += 1;
                if exponent > 31 {
                    return Err(invalid("value VM alignment exponent is outside 0..=31"));
                }
            }
            VALUE_VM_OP_SUBTRACT_INPUT_FIELD => {
                if !has_value {
                    return Err(invalid(
                        "value VM input-field subtraction precedes its source",
                    ));
                }
                let end = pc + ValueInputField::OPERAND_BYTES;
                let bytes = program
                    .get(pc..end)
                    .ok_or_else(|| invalid("value VM input-field subtraction is truncated"))?;
                ValueInputField::decode(bytes).map_err(invalid)?;
                pc = end;
            }
            VALUE_VM_OP_END if !has_value => {
                return Err(invalid("value VM program ends without a source"));
            }
            VALUE_VM_OP_END if pc == program.len() => return Ok(()),
            VALUE_VM_OP_END => {
                return Err(invalid("value VM program has trailing bytes after END"));
            }
            _ => {
                return Err(invalid(format!(
                    "invalid value VM opcode 0x{opcode:02X} at pc={}",
                    pc - 1
                )));
            }
        }
    }
}

/// Build the v1 semantic bytecode for a fixed byte sequence.
pub fn compile_fixed_semantic_program(bytes: &[u8]) -> Vec<u8> {
    let mut program = Vec::with_capacity(bytes.len().saturating_mul(2).saturating_add(1));
    for byte in bytes {
        program.push(SEMANTIC_VM_OP_EMIT_U8);
        program.push(*byte);
    }
    program.push(SEMANTIC_VM_OP_END);
    program
}

/// Validate one portable semantic program without interpreting CPU semantics.
pub fn validate_semantic_program(
    kind: SemanticProgramKind,
    program: &[u8],
) -> Result<(), OpcpuCodecError> {
    match kind {
        SemanticProgramKind::Encoding => {
            return validate_encoding_program(ENCODING_VM_OPCODE_VERSION_V1, program)
        }
        SemanticProgramKind::StructuredEncoding => {
            return validate_structured_encoding_program(
                STRUCTURED_ENCODING_VM_OPCODE_VERSION_V1,
                program,
            )
        }
        SemanticProgramKind::Fixup => {
            return validate_fixup_program(FIXUP_VM_OPCODE_VERSION_V1, program)
        }
        SemanticProgramKind::Branch => {
            return validate_branch_program(BRANCH_VM_OPCODE_VERSION_V1, program)
        }
        SemanticProgramKind::Fixed => {}
    }

    let mut pc = 0usize;
    loop {
        let opcode = *program
            .get(pc)
            .ok_or_else(|| OpcpuCodecError::InvalidChunkFormat {
                chunk: "SEMV".to_string(),
                detail: "semantic VM program is truncated before END".to_string(),
            })?;
        pc += 1;
        match opcode {
            SEMANTIC_VM_OP_EMIT_U8 | SEMANTIC_VM_OP_EMIT_OPERAND => {
                if program.get(pc).is_none() {
                    return Err(OpcpuCodecError::InvalidChunkFormat {
                        chunk: "SEMV".to_string(),
                        detail: format!("semantic VM opcode 0x{opcode:02X} is truncated"),
                    });
                }
                pc += 1;
            }
            SEMANTIC_VM_OP_END if pc == program.len() => return Ok(()),
            SEMANTIC_VM_OP_END => {
                return Err(OpcpuCodecError::InvalidChunkFormat {
                    chunk: "SEMV".to_string(),
                    detail: "semantic VM program has trailing bytes after END".to_string(),
                });
            }
            _ => {
                return Err(OpcpuCodecError::InvalidChunkFormat {
                    chunk: "SEMV".to_string(),
                    detail: format!("invalid semantic VM opcode 0x{opcode:02X} at pc={}", pc - 1),
                });
            }
        }
    }
}

/// Scoped mode selector descriptor for Expr/family-operand to VM mode candidate mapping.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ModeSelectorDescriptor {
    pub owner: ScopedOwner,
    pub mnemonic: String,
    pub shape_key: String,
    pub mode_key: String,
    pub operand_plan: String,
    pub priority: u16,
    pub unstable_widen: bool,
    pub width_rank: u8,
}

/// Operand-plan prefix for executing a scoped SEMV scalar program and passing
/// its emitted bytes as one TABL operand.
pub const MODE_SELECTOR_PLAN_SEMANTIC_SCALAR_PREFIX: &str = "semv.scalar.v1:";
/// Runs a semantic encoding program from a declarative list of expression and
/// package-register inputs, for example `semv.inputs:enc.id@expr0,reg1.class0`.
pub const MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX: &str = "semv.inputs.v1:";
/// Runs a candidate-width semantic branch program from package-owned opcode,
/// target-expression, explicit/automatic candidate, and automatic-class data.
pub const MODE_SELECTOR_PLAN_SEMANTIC_BRANCH_PREFIX: &str = "semv.branch.v1:";
/// Parse the target slot shared by selector validation and both branch binders.
/// Only a mandatory scalar check on the original expression may wrap the target.
pub fn branch_target_value_program(source: &str) -> Result<Option<&str>, &'static str> {
    if source == "expr0" {
        return Ok(None);
    }
    source
        .strip_prefix(MODE_SELECTOR_PLAN_REQUIRED_VALUE_PROGRAM_PREFIX)
        .and_then(|spec| spec.split_once(MODE_SELECTOR_PLAN_VALUE_PROGRAM_SEPARATOR))
        .filter(|(program, expression)| !program.is_empty() && *expression == "expr0")
        .map(|(program, _)| Some(program))
        .ok_or("semantic branch requires expr0 or a required value program on expr0")
}

/// Versioned CPU-neutral composition of ordered encoding and fixup programs.
pub const MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX: &str = "semv.sequence.v1:";
/// Versioned CPU-neutral structural rejection. The package supplies the
/// diagnostic code and the operand sources that must match.
pub const MODE_SELECTOR_PLAN_SEMANTIC_REJECT_PREFIX: &str = "semv.reject.v1:";
/// Shape used by structural reject selectors after ordinary selection fails.
/// Matching diagnostic rows are considered in ascending priority order.
pub const MODE_SELECTOR_DIAGNOSTIC_SHAPE: &str = "diagnostic";
/// An optional family-specific template used for unsupported source mnemonics.
pub const UNKNOWN_MNEMONIC_DIAGNOSTIC_PREFIX: &str = "instruction.unknown_mnemonic.";

/// Source operand matched by a structural diagnostic predicate.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum StructuralDiagnosticOperand {
    Direct(u8),
    Indirect(u8),
    /// Item in a parenthesized two-item tuple.
    TupleItem {
        operand: u8,
        item: u8,
    },
}

/// One predicate or capture in a diagnostic selector's semantic rejection plan.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum StructuralDiagnosticSource<'a> {
    Arity { count: u8, matches: bool },
    Span(u8),
    InvalidRegister(StructuralDiagnosticOperand),
    NonIdentifier(StructuralDiagnosticOperand),
    Projection(&'a str),
}

/// Parses a structural diagnostic input, leaving ordinary projections intact.
pub fn structural_diagnostic_source(source: &str) -> Option<StructuralDiagnosticSource<'_>> {
    use StructuralDiagnosticSource::*;

    fn operand(path: &str) -> Option<StructuralDiagnosticOperand> {
        use StructuralDiagnosticOperand::*;

        if let Some((operand, item)) = path.split_once(".item") {
            return Some(TupleItem {
                operand: operand.parse().ok()?,
                item: item.parse().ok()?,
            });
        }
        if let Some(index) = path.strip_suffix(".indirect") {
            return Some(Indirect(index.parse().ok()?));
        }
        Some(Direct(path.parse().ok()?))
    }

    if let Some(count) = source.strip_prefix("operands_not") {
        return Some(Arity {
            count: count.parse().ok()?,
            matches: false,
        });
    }
    if let Some(count) = source.strip_prefix("operands") {
        return Some(Arity {
            count: count.parse().ok()?,
            matches: true,
        });
    }
    if let Some(index) = source.strip_prefix("span") {
        return Some(Span(index.parse().ok()?));
    }
    if let Some(path) = source.strip_prefix("invalid_register") {
        return Some(InvalidRegister(operand(path)?));
    }
    if let Some(path) = source.strip_prefix("non_identifier") {
        return Some(NonIdentifier(operand(path)?));
    }
    (!source.is_empty()).then_some(Projection(source))
}

/// CPU-neutral runtime-state guard wrapped around another operand plan.
/// Syntax: `state.require.v1:<key>=<value>[+<value>...][?<diagnostic>];<nested-plan>`.
pub const MODE_SELECTOR_PLAN_STATE_REQUIRE_PREFIX: &str = "state.require.v1:";
/// CPU-neutral structural projection from one operand expression.
///
/// Syntax: `xp1:<operand>/<step>/.../<terminal>`. The compact tokens describe
/// generic expression containers and scalar projections; packages own both the
/// paths and their architectural meaning.
pub const MODE_SELECTOR_PLAN_EXPR_PATH_PREFIX: &str = "xp1:";
pub const MODE_SELECTOR_PLAN_INPUT_SEPARATOR: char = '@';
/// Separates alternative structural shape keys represented by one serialized
/// selector row. The runtime expands them into ordinary lookup keys.
pub const MODE_SELECTOR_SHAPE_ALTERNATIVE_SEPARATOR: char = '|';
/// Structural semantic-input source for an expression shaped as a member
/// applied to an indirect wrapper, for example `member_indirect0.fieldW`.
/// The package owns the expected member spelling; the VM only matches the AST
/// shape and evaluates the wrapped expression.
pub const MODE_SELECTOR_PLAN_MEMBER_INDIRECT_PREFIX: &str = "member_indirect";
pub const MODE_SELECTOR_PLAN_MEMBER_PREFIX: &str = "member";
pub const MODE_SELECTOR_PLAN_MEMBER_SHAPE_PREFIX: &str = "member_shape";
pub const MODE_SELECTOR_PLAN_CALL_ARG_REGISTER_PREFIX: &str = "call_arg_register";
/// Structural source that validates two call arguments as a same-class,
/// consecutive register sequence and projects the first opaque index.
/// Syntax: `call_arg_register_sequenceN.argA.argB.classC.alignK`.
/// An optional `.callee=name` requires that dotted binary call and exact arity.
/// Alternatively, `.distinct.callee=name` requires distinct physical indices
/// in the same class and projects the first index.
pub const MODE_SELECTOR_PLAN_CALL_ARG_REGISTER_SEQUENCE_PREFIX: &str = "call_arg_register_sequence";
pub const MODE_SELECTOR_PLAN_CALL_ARG_VALUE_PREFIX: &str = "call_arg_value";
pub const MODE_SELECTOR_PLAN_CALL_ARG_MEMBER_PREFIX: &str = "call_arg_member";
pub const MODE_SELECTOR_PLAN_CALL_ARG_INDIRECT_REGISTER_PREFIX: &str = "call_arg_indirect_register";
pub const MODE_SELECTOR_PLAN_CALL_ARG_INDIRECT_TUPLE_REGISTER_PREFIX: &str =
    "call_arg_indirect_tuple_register";
pub const MODE_SELECTOR_PLAN_MEMBER_FIELD_SEPARATOR: &str = ".field";
/// Structural semantic-input source for a package register inside an indirect
/// AST wrapper, for example `indirect_reg1.class0`.
pub const MODE_SELECTOR_PLAN_INDIRECT_REGISTER_PREFIX: &str = "indirect_reg";
/// Structural semantic-input source for an immediate AST wrapper.
pub const MODE_SELECTOR_PLAN_IMMEDIATE_PREFIX: &str = "immediate";
/// Maximum number of top-level source operands carried by register projections.
pub const SOURCE_OPERAND_LIMIT: usize = 4;
/// Structural semantic-input sources for a register or scalar tuple item
/// nested inside an indirect wrapper. Tuple position and expected register
/// class remain package data.
pub const MODE_SELECTOR_PLAN_INDIRECT_TUPLE_REGISTER_PREFIX: &str = "indirect_tuple_reg";
pub const MODE_SELECTOR_PLAN_SIGNED_SCALAR_PREFIX: &str = "signed_i32:";
pub const MODE_SELECTOR_PLAN_DEFAULT_SCALAR_EXPR0: &str = "default_scalar_expr0";
pub const MODE_SELECTOR_PLAN_SCALAR_EXPR_PREFIX: &str = "scalar_expr";
/// Fixed PC+3 relative word with a package fixup for packed-source lowering.
pub const MODE_SELECTOR_PLAN_RELATIVE_WORD_FIXUP_PREFIX: &str = "rel16:";
pub const MODE_SELECTOR_PLAN_INDIRECT_VALUE_PREFIX: &str = "indirect_value";
pub const MODE_SELECTOR_PLAN_INDIRECT_TUPLE_NAMED_REGISTER_PREFIX: &str =
    "indirect_tuple_named_register";
pub const MODE_SELECTOR_PLAN_INDIRECT_TUPLE_VALUE_PREFIX: &str = "indirect_tuple_value";
pub const MODE_SELECTOR_PLAN_INDIRECT_TUPLE_QUALIFIED_REGISTER_PREFIX: &str =
    "indirect_tuple_qualified_reg";
pub const MODE_SELECTOR_PLAN_REGISTER_QUALIFIER_SEPARATOR: &str = ".qualifier";
pub const MODE_SELECTOR_PLAN_INDIRECT_TUPLE_ARITY_PREFIX: &str = "indirect_tuple_arity";
pub const MODE_SELECTOR_PLAN_TUPLE_ITEM_SEPARATOR: &str = ".item";
/// Structural source that accepts a tuple item scaled by the neutral identity
/// value and projects that value. Syntax: `indirect_tuple_identity_scaleN.itemM`.
pub const MODE_SELECTOR_PLAN_INDIRECT_TUPLE_IDENTITY_SCALE_PREFIX: &str =
    "indirect_tuple_identity_scale";
/// Structural semantic-input source for a package-defined register-list mask.
/// Class-to-bit offsets and optional bit reversal remain package data.
pub const MODE_SELECTOR_PLAN_REGISTER_MASK_PREFIX: &str = "register_mask";
/// Structural source that validates a top-level register range as a same-class,
/// fixed-count consecutive sequence with an aligned start, then projects the
/// first opaque index. Syntax: `register_sequenceN.classC.countK.alignA`.
pub const MODE_SELECTOR_PLAN_REGISTER_SEQUENCE_PREFIX: &str = "register_sequence";
/// Structural source that XORs the opaque indices of two top-level package
/// registers after validating their independently package-owned classes.
/// Syntax: `register_index_xorN.classC.withM.classD[.shrS][.andK]`.
pub const MODE_SELECTOR_PLAN_REGISTER_INDEX_XOR_PREFIX: &str = "register_index_xor";
/// Structural source for a top-level register whose opaque package index must
/// fall in an inclusive range. Syntax: `bounded_regN.classC.minL.maxH`.
pub const MODE_SELECTOR_PLAN_BOUNDED_REGISTER_PREFIX: &str = "bounded_reg";
pub const MODE_SELECTOR_PLAN_DUPLICATE_REGISTER_PREFIX: &str = "duplicate_register";
pub const MODE_SELECTOR_PLAN_DISTINCT_REGISTER_PREFIX: &str = "distinct_register";
pub const MODE_SELECTOR_PLAN_OUT_OF_RANGE_PREFIX: &str = "out_of_range";
pub const MODE_SELECTOR_PLAN_NAMED_REGISTER_PREFIX: &str = "named_register";
/// Structural source for an identifier/register spelling composed from a
/// package-owned prefix and a bounded decimal suffix.
/// Syntax: `named_register_rangeN.prefixP.minL.maxH`.
pub const MODE_SELECTOR_PLAN_NAMED_REGISTER_RANGE_PREFIX: &str = "named_register_range";
/// Structural source accepting either a register in one of the package-owned
/// classes or an identifier matching a package-owned prefix/range.
pub const MODE_SELECTOR_PLAN_REGISTER_OR_NAMED_RANGE_PREFIX: &str = "register_or_named_range";
/// Structural source requiring at least a package-owned count of operands to
/// match one prefix/range.
pub const MODE_SELECTOR_PLAN_NAMED_REGISTER_RANGE_COUNT_PREFIX: &str = "named_register_range_count";
pub const MODE_SELECTOR_PLAN_INDIRECT_TUPLE_NONIDENTITY_SCALE_PREFIX: &str =
    "indirect_tuple_nonidentity_scale";
/// Structural semantic-input source for a register nested under unary plus or
/// minus and an indirect wrapper. The package owns the meaning of the unary
/// operator; the VM only validates and projects the AST shape.
pub const MODE_SELECTOR_PLAN_UNARY_PLUS_INDIRECT_REGISTER_PREFIX: &str = "unary_plus_indirect_reg";
pub const MODE_SELECTOR_PLAN_UNARY_MINUS_INDIRECT_REGISTER_PREFIX: &str =
    "unary_minus_indirect_reg";
/// Package-owned scalar constant supplied to a semantic encoding program.
pub const MODE_SELECTOR_PLAN_LITERAL_PREFIX: &str = "literal:";
/// Optional suffix on a qualified register source that projects its opaque
/// package index by shifting right before passing it to a semantic program.
pub const MODE_SELECTOR_PLAN_REGISTER_INDEX_SHIFT_SUFFIX: &str = ".shr";
/// Optional suffix on a qualified register source that projects its opaque
/// package index with an unsigned mask before passing it to a semantic program.
pub const MODE_SELECTOR_PLAN_REGISTER_INDEX_MASK_SUFFIX: &str = ".and";
/// Apply a resolved package value program to a projected scalar source. The
/// v1 grammar is `value_program:<program-id>:<source>`. Append `~pc` or
/// `~state=<key>` to supply a second input from the logical address or active
/// package state.
pub const MODE_SELECTOR_PLAN_VALUE_PROGRAM_PREFIX: &str = "value_program:";
/// Apply a value program whose constraint violation is a selected-candidate
/// error rather than a structural non-match.
pub const MODE_SELECTOR_PLAN_REQUIRED_VALUE_PROGRAM_PREFIX: &str = "required_value_program:";
pub const MODE_SELECTOR_PLAN_VALUE_PROGRAM_SEPARATOR: char = ':';
/// Separates a semantic program from its optional package-owned diagnostics.
pub const MODE_SELECTOR_PLAN_DIAGNOSTIC_SEPARATOR: char = '|';

/// Parses `value:<range-code>[:<alignment-code>]` for required value constraints
/// in a semantic inputs selector.
pub fn value_diagnostic_codes(spec: &str) -> Option<(&str, Option<&str>)> {
    let spec = spec.strip_prefix("value:")?;
    let (range, alignment) = spec
        .split_once(':')
        .map_or((spec, None), |(range, alignment)| (range, Some(alignment)));
    if range.is_empty() || alignment.is_some_and(|code| code.is_empty() || code.contains(':')) {
        return None;
    }
    Some((range, alignment))
}

/// Independently versioned register-to-portable-encoding metadata.
pub const REGISTER_ENCODING_CHUNK_VERSION_V1: u16 = 1;

/// Package-owned mapping from a scoped register spelling to the neutral
/// class/index pair consumed by operand-record and structured-encoding VMs.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RegisterEncodingDescriptor {
    pub owner: ScopedOwner,
    pub id: String,
    pub class: u16,
    pub index: u16,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct TokenizerVmLimits {
    pub max_steps_per_line: u32,
    pub max_tokens_per_line: u32,
    pub max_lexeme_bytes: u32,
    pub max_errors_per_line: u32,
}

impl Default for TokenizerVmLimits {
    fn default() -> Self {
        Self {
            max_steps_per_line: 2048,
            max_tokens_per_line: 256,
            max_lexeme_bytes: 4096,
            max_errors_per_line: 16,
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct TokenizerVmDiagnosticMap {
    pub invalid_char: String,
    pub unterminated_string: String,
    pub step_limit_exceeded: String,
    pub token_limit_exceeded: String,
    pub lexeme_limit_exceeded: String,
    pub error_limit_exceeded: String,
}

pub const TOKENIZER_VM_STREAM_VERSION_V1: u16 = 1;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u8)]
pub enum TokenizerVmStreamMode {
    LineInputBytes = 0x01,
}

impl TokenizerVmStreamMode {
    pub fn from_u8(value: u8) -> Option<Self> {
        match value {
            0x01 => Some(Self::LineInputBytes),
            _ => None,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct TokenizerVmStreamDescriptor {
    pub version: u16,
    pub mode: TokenizerVmStreamMode,
}

impl Default for TokenizerVmStreamDescriptor {
    fn default() -> Self {
        Self {
            version: TOKENIZER_VM_STREAM_VERSION_V1,
            mode: TokenizerVmStreamMode::LineInputBytes,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u8)]
pub enum TokenizerVmOpcode {
    End = 0x00,
    ReadChar = 0x01,
    Advance = 0x02,
    StartLexeme = 0x03,
    PushChar = 0x04,
    EmitToken = 0x05,
    SetState = 0x06,
    Jump = 0x07,
    JumpIfEol = 0x08,
    JumpIfByteEq = 0x09,
    JumpIfClass = 0x0A,
    Fail = 0x0B,
    EmitDiag = 0x0C,
    DelegateCore = 0x0D,
    ScanCoreToken = 0x0E,
    ScanIdentifier = 0x0F,
    ScanNumber = 0x10,
    ScanString = 0x11,
    ScanSymbol = 0x12,
    /// Normalize emitted number spellings using the inline radix rules.
    NormalizeNumbers = 0x13,
    /// Compile composed identifier recipes using the inline placeholder policy.
    ComposeNames = 0x14,
}

impl TokenizerVmOpcode {
    pub fn from_u8(value: u8) -> Option<Self> {
        match value {
            0x00 => Some(Self::End),
            0x01 => Some(Self::ReadChar),
            0x02 => Some(Self::Advance),
            0x03 => Some(Self::StartLexeme),
            0x04 => Some(Self::PushChar),
            0x05 => Some(Self::EmitToken),
            0x06 => Some(Self::SetState),
            0x07 => Some(Self::Jump),
            0x08 => Some(Self::JumpIfEol),
            0x09 => Some(Self::JumpIfByteEq),
            0x0A => Some(Self::JumpIfClass),
            0x0B => Some(Self::Fail),
            0x0C => Some(Self::EmitDiag),
            0x0D => Some(Self::DelegateCore),
            0x0E => Some(Self::ScanCoreToken),
            0x0F => Some(Self::ScanIdentifier),
            0x10 => Some(Self::ScanNumber),
            0x11 => Some(Self::ScanString),
            0x12 => Some(Self::ScanSymbol),
            0x13 => Some(Self::NormalizeNumbers),
            0x14 => Some(Self::ComposeNames),
            _ => None,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TokenizerVmProgramDescriptor {
    pub owner: ScopedOwner,
    pub opcode_version: u16,
    pub start_state: u16,
    pub state_entry_offsets: Vec<u32>,
    pub stream: TokenizerVmStreamDescriptor,
    pub limits: TokenizerVmLimits,
    pub diagnostics: TokenizerVmDiagnosticMap,
    pub program: Vec<u8>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct ParserDiagnosticMap {
    pub unexpected_token: String,
    pub expected_expression: String,
    pub expected_operand: String,
    pub invalid_statement: String,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ParserContractDescriptor {
    pub owner: ScopedOwner,
    pub grammar_id: String,
    pub ast_schema_id: String,
    pub opcode_version: u16,
    pub max_ast_nodes_per_line: u32,
    pub diagnostics: ParserDiagnosticMap,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u8)]
pub enum ParserVmOpcode {
    End = 0x00,
    Jump = 0x01,
    JumpIfTrue = 0x02,
    JumpIfFalse = 0x03,
    Checkpoint = 0x04,
    Rollback = 0x05,
    Commit = 0x06,
    PeekKind = 0x10,
    PeekIdentifier = 0x11,
    PeekOperator = 0x12,
    IsEol = 0x13,
    PeekAssignmentOperator = 0x14,
    PeekStarOrg = 0x15,
    Advance = 0x20,
    ConsumeKind = 0x21,
    ConsumeOperator = 0x22,
    LoadIdentifier = 0x30,
    LoadSpan = 0x31,
    LoadTokenText = 0x32,
    LoadInlineText = 0x33,
    ParseOptionalLeadingLabel = 0x40,
    ScanTopLevelCommaBoundaries = 0x41,
    RequireNoTrailingTokens = 0x42,
    ParseOperandExprRange = 0x50,
    BeginStatement = 0x60,
    SetLabel = 0x61,
    SetMnemonic = 0x62,
    PushOperand = 0x63,
    FinishLine = 0x64,
    SetDotMnemonic = 0x65,
    FinishAssignment = 0x66,
    EmitDiag = 0x70,
    EmitDiagIfNoResult = 0x71,
    Fail = 0x72,
}

impl ParserVmOpcode {
    pub fn from_u8(value: u8) -> Option<Self> {
        match value {
            0x00 => Some(Self::End),
            0x01 => Some(Self::Jump),
            0x02 => Some(Self::JumpIfTrue),
            0x03 => Some(Self::JumpIfFalse),
            0x04 => Some(Self::Checkpoint),
            0x05 => Some(Self::Rollback),
            0x06 => Some(Self::Commit),
            0x10 => Some(Self::PeekKind),
            0x11 => Some(Self::PeekIdentifier),
            0x12 => Some(Self::PeekOperator),
            0x13 => Some(Self::IsEol),
            0x14 => Some(Self::PeekAssignmentOperator),
            0x15 => Some(Self::PeekStarOrg),
            0x20 => Some(Self::Advance),
            0x21 => Some(Self::ConsumeKind),
            0x22 => Some(Self::ConsumeOperator),
            0x30 => Some(Self::LoadIdentifier),
            0x31 => Some(Self::LoadSpan),
            0x32 => Some(Self::LoadTokenText),
            0x33 => Some(Self::LoadInlineText),
            0x40 => Some(Self::ParseOptionalLeadingLabel),
            0x41 => Some(Self::ScanTopLevelCommaBoundaries),
            0x42 => Some(Self::RequireNoTrailingTokens),
            0x50 => Some(Self::ParseOperandExprRange),
            0x60 => Some(Self::BeginStatement),
            0x61 => Some(Self::SetLabel),
            0x62 => Some(Self::SetMnemonic),
            0x63 => Some(Self::PushOperand),
            0x64 => Some(Self::FinishLine),
            0x65 => Some(Self::SetDotMnemonic),
            0x66 => Some(Self::FinishAssignment),
            0x70 => Some(Self::EmitDiag),
            0x71 => Some(Self::EmitDiagIfNoResult),
            0x72 => Some(Self::Fail),
            _ => None,
        }
    }
}

/// Initial macro descriptor service shares PRVM version 1, with explicit entry 2.
pub const PARSER_VM_MACRO_ENTRY: u16 = 2;
pub const PARSER_VM_MACRO_FRAGMENT_ENTRY: u16 = 4;
pub const PARSER_VM_PACKED_FILE_ENTRY: u16 = 5;
pub const PARSER_VM_PACKED_DATA_ENTRY: u16 = 6;

pub const PARSER_VM_PACKED_METADATA_ENTRY: u16 = 7;
pub const PARSER_VM_TARGET_BOOTSTRAP_ENTRY: u16 = 8;
pub const PARSER_VM_PACKED_DECLARATION_ENTRY: u16 = 9;
pub const PARSER_VM_PACKED_TEXT_ENTRY: u16 = 10;

pub const PACKED_TEXT_HEAD_COUNT: usize = 10;
pub const PACKED_TEXT_PROGRAM_HEADER: usize = 2;
pub const PACKED_TEXT_DIRECTIVE_BYTES: usize = 3;
pub const PACKED_TEXT_DIRECTIVE_ID: usize = 0;
pub const PACKED_TEXT_DIRECTIVE_ACTION: usize = 2;
pub const PACKED_TEXT_PROGRAM_BYTES: usize =
    PACKED_TEXT_PROGRAM_HEADER + PACKED_TEXT_HEAD_COUNT * PACKED_TEXT_DIRECTIVE_BYTES + 2;

/// Shared text directive grammar. IDs are tokenizer-interned names, in order:
/// enc, encoding, encode, endencode, cdef, tdef, edef, text, null, ptext.
pub fn packed_text_program(heads: [u16; PACKED_TEXT_HEAD_COUNT]) -> Vec<u8> {
    let mut program = vec![
        MacroDescriptorOpcode::TextDirectives as u8,
        PACKED_TEXT_HEAD_COUNT as u8,
    ];
    for (head, action) in heads.into_iter().zip([1, 1, 2, 3, 4, 5, 6, 7, 8, 9]) {
        program.extend(head.to_be_bytes());
        program.push(action);
    }
    program.extend([0x83, 0]);
    program
}

/// Numeric declaration policy, including bounded compound-update token recipes.
pub const PACKED_DECLARATION_OPERATORS: usize = 13;
pub const PACKED_DECLARATION_RECIPES: usize = 24;
pub const PACKED_DECLARATION_RECIPE_BYTES: usize = 5;
pub const PACKED_DECLARATION_UPDATE_RECIPES: [[u8; 5]; 18] = [
    [0, 2, 18, 34, 0],
    [1, 2, 19, 34, 0],
    [2, 2, 20, 34, 0],
    [3, 2, 22, 34, 0],
    [4, 2, 23, 34, 0],
    [5, 2, 21, 34, 0],
    [6, 2, 29, 34, 0],
    [7, 2, 30, 34, 0],
    [8, 2, 28, 34, 0],
    [9, 2, 32, 34, 0],
    [10, 2, 31, 34, 0],
    [11, 2, 24, 34, 0],
    [12, 2, 25, 34, 0],
    [13, 1, 17, 0, 0],
    [13, 3, 7, 7, 34],
    [14, 3, 39, 9, 34],
    [15, 3, 37, 9, 34],
    [16, 2, 7, 34, 0],
];
pub fn packed_declaration_program(heads: [u16; 3], repeat_name: u16) -> Vec<u8> {
    let mut program = vec![0x98, 3];
    for (head, role) in heads.into_iter().zip([1, 2, 2]) {
        program.extend(head.to_be_bytes());
        program.push(role);
    }
    program.extend(repeat_name.to_be_bytes());
    program.extend([2, 2, 2, 5, 34, 3, 3, 5, 9, 34]);
    program.push(PACKED_DECLARATION_UPDATE_RECIPES.len() as u8);
    for row in PACKED_DECLARATION_UPDATE_RECIPES {
        program.extend(row);
    }
    program.extend([0x83, 0]);
    program
}

/// Numeric shared conditional policy: expression openings/branches and operandless controls.
pub const PACKED_BRANCH_OPCODE: u8 = 0x9a;
pub const PACKED_BRANCH_HEAD_COUNT: usize = 10;
pub const PACKED_BRANCH_PROGRAM_BYTES: usize = 2 + PACKED_BRANCH_HEAD_COUNT * 4 + 2;
pub fn packed_branch_program(heads: [u16; PACKED_BRANCH_HEAD_COUNT]) -> Vec<u8> {
    let mut program = vec![PACKED_BRANCH_OPCODE, PACKED_BRANCH_HEAD_COUNT as u8];
    for (index, head) in heads.into_iter().enumerate() {
        program.extend(head.to_be_bytes());
        program.extend([
            index as u8 + 1,
            u8::from(matches!(index, 0 | 1 | 4 | 5 | 8)),
        ]);
    }
    program.extend([
        MacroDescriptorOpcode::Publish as u8,
        MacroDescriptorOpcode::End as u8,
    ]);
    program
}

/// Shared packed `.for` envelope: numeric directive and grammar-name identities.
pub fn packed_loop_program(
    for_directive: u16,
    in_name: u16,
    endfor: u16,
    while_directive: u16,
    endwhile: u16,
    bfor: u16,
    bwhile: u16,
) -> Vec<u8> {
    let mut program = vec![MacroDescriptorOpcode::LoopHeader as u8];
    program.extend_from_slice(&for_directive.to_be_bytes());
    program.extend_from_slice(&in_name.to_be_bytes());
    program.extend_from_slice(&endfor.to_be_bytes());
    program.extend_from_slice(&while_directive.to_be_bytes());
    program.extend_from_slice(&endwhile.to_be_bytes());
    program.extend_from_slice(&bfor.to_be_bytes());
    program.extend_from_slice(&bwhile.to_be_bytes());
    program.extend_from_slice(&[
        MacroDescriptorOpcode::Publish as u8,
        MacroDescriptorOpcode::End as u8,
    ]);
    program
}

/// Shared PRVM prefix policy for binding an inline statement head.
/// The cursor skips a column-one label or an indented label with an adjacent colon.
/// FinishLine deliberately accepts trailing tokens; the writer handles their roles.
pub fn inline_head_policy_program() -> Vec<u8> {
    vec![
        ParserVmOpcode::BeginStatement as u8,
        ParserVmOpcode::ParseOptionalLeadingLabel as u8,
        ParserVmOpcode::FinishLine as u8,
        ParserVmOpcode::End as u8,
    ]
}

/// Roles in the shared initial-target bootstrap policy rows.
pub const TARGET_BOOTSTRAP_ROLE_MODULE: u8 = 1;
pub const TARGET_BOOTSTRAP_ROLE_CPU: u8 = 2;
pub const TARGET_BOOTSTRAP_ROLE_INCLUDE: u8 = 3;
pub const TARGET_BOOTSTRAP_ROLE_ENTER_CONDITIONAL: u8 = 4;
pub const TARGET_BOOTSTRAP_ROLE_LEAVE_CONDITIONAL: u8 = 5;
pub const TARGET_BOOTSTRAP_ROLE_TEMPLATE_BARRIER: u8 = 6;

/// Shared initial-target grammar over unbound TKVM tokens. Names are policy
/// operands, never CPU identifiers; consumers return decoded lexeme spans.
pub fn target_bootstrap_program() -> Vec<u8> {
    let rows = [
        (TARGET_BOOTSTRAP_ROLE_MODULE, "module"),
        (TARGET_BOOTSTRAP_ROLE_CPU, "cpu"),
        (TARGET_BOOTSTRAP_ROLE_INCLUDE, "include"),
        (TARGET_BOOTSTRAP_ROLE_ENTER_CONDITIONAL, "if"),
        (TARGET_BOOTSTRAP_ROLE_ENTER_CONDITIONAL, "ifdef"),
        (TARGET_BOOTSTRAP_ROLE_ENTER_CONDITIONAL, "ifndef"),
        (TARGET_BOOTSTRAP_ROLE_LEAVE_CONDITIONAL, "endif"),
        (TARGET_BOOTSTRAP_ROLE_TEMPLATE_BARRIER, "macro"),
        (TARGET_BOOTSTRAP_ROLE_TEMPLATE_BARRIER, "segment"),
        (TARGET_BOOTSTRAP_ROLE_TEMPLATE_BARRIER, "statement"),
    ];
    let mut program = vec![0x97, rows.len() as u8];
    for (role, name) in rows {
        program.extend([role, name.len() as u8]);
        program.extend_from_slice(name.as_bytes());
    }
    program.extend([0x83, 0]);
    program
}

// Latest packed metadata selector: counted numeric rows over a shared context.
pub const METADATA_OP_SELECT: u8 = 0x96;
pub const METADATA_OP_PUBLISH: u8 = FILE_OP_PUBLISH;
pub const METADATA_OP_END: u8 = FILE_OP_END;
pub const METADATA_HEAD_COUNT: usize = 7;
pub const METADATA_PROGRAM_COUNT: usize = 2;
pub const METADATA_PROGRAM_SELECTED_TARGET: usize = 4;
pub const METADATA_PROGRAM_TARGET_COUNT: usize = 6;
pub const METADATA_PROGRAM_ROWS: usize = 8;
pub const METADATA_ROW_HEAD: usize = 0;
pub const METADATA_ROW_CONTEXT: usize = 2;
pub const METADATA_ROW_ROLE: usize = 3;
pub const METADATA_ROW_KEY: usize = 4;
pub const METADATA_ROW_OPERAND: usize = 5;
pub const METADATA_ROW_TARGET: usize = 6;
pub const METADATA_ROW_BYTES: usize = 8;
pub const METADATA_ROLE_OUTPUT: u8 = 1;
pub const METADATA_ROLE_DESCRIPTIVE: u8 = 2;
pub const METADATA_ROLE_META_OPEN: u8 = 3;
pub const METADATA_ROLE_META_CLOSE: u8 = 4;
pub const METADATA_ROLE_OUTPUT_OPEN: u8 = 5;
pub const METADATA_ROLE_OUTPUT_CLOSE: u8 = 6;
pub const METADATA_ROLE_TARGET_OPEN: u8 = 7;
pub const METADATA_ROLE_TARGET_CLOSE: u8 = 8;
pub const METADATA_ROLE_DELEGATE: u8 = 9;
pub const METADATA_CONTEXT_NONE: u16 = 0;
pub const METADATA_CONTEXT_META: u16 = 1;
pub const METADATA_CONTEXT_OUTPUT: u16 = 2;
pub const METADATA_CONTEXT_TARGET: u16 = 3;
pub const METADATA_KEY_NAME: u8 = 1;
pub const METADATA_KEY_HEX: u8 = 2;
pub const METADATA_KEY_BIN: u8 = 3;
pub const METADATA_KEY_FILL: u8 = 4;
pub const METADATA_KEY_VERSION: u8 = 5;
pub const METADATA_KEY_LIST: u8 = 6;
pub const METADATA_OPERAND_REQUIRED: u8 = 0;
pub const METADATA_OPERAND_OPTIONAL: u8 = 1;
pub const METADATA_OPERAND_BIN: u8 = 3;
pub const METADATA_OPERAND_FILL: u8 = 4;
pub const METADATA_OPERAND_NONE: u8 = 5;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct MetadataRow {
    pub head: u16,
    pub contexts: u8,
    pub role: u8,
    pub key: u8,
    pub operand: u8,
    pub target: u16,
}

/// Construct the single current metadata contract, with checked BE16 extents.
pub fn metadata_program(
    rows: &[MetadataRow],
    selected: u16,
    targets: u16,
) -> Result<Vec<u8>, String> {
    if rows.is_empty() || rows.len() > u16::MAX as usize || selected > targets {
        return Err("invalid metadata program extent or selected target".into());
    }
    let mut rows = rows.to_vec();
    rows.sort_unstable_by_key(|row| (row.head, row.contexts));
    rows.dedup();
    let mut previous = None;
    let mut contexts = 0;
    for row in &rows {
        if previous != Some(row.head) {
            contexts = 0;
        }
        if contexts & row.contexts != 0 {
            return Err("overlapping metadata head contexts".into());
        }
        contexts |= row.contexts;
        previous = Some(row.head);
    }
    let mut program = vec![METADATA_OP_SELECT, 0];
    program.extend((rows.len() as u16).to_be_bytes());
    program.extend(selected.to_be_bytes());
    program.extend(targets.to_be_bytes());
    for row in rows {
        program.extend(row.head.to_be_bytes());
        program.extend([row.contexts, row.role, row.key, row.operand]);
        program.extend(row.target.to_be_bytes());
    }
    program.extend([METADATA_OP_PUBLISH, METADATA_OP_END]);
    Ok(program)
}

/// Default dotted forms still use the same current counted/contextual contract.
pub fn packed_metadata_program(heads: [u16; METADATA_HEAD_COUNT]) -> Vec<u8> {
    let entries = [
        (
            METADATA_ROLE_OUTPUT,
            METADATA_KEY_NAME,
            METADATA_OPERAND_REQUIRED,
        ),
        (
            METADATA_ROLE_OUTPUT,
            METADATA_KEY_HEX,
            METADATA_OPERAND_OPTIONAL,
        ),
        (METADATA_ROLE_OUTPUT, METADATA_KEY_BIN, METADATA_OPERAND_BIN),
        (
            METADATA_ROLE_OUTPUT,
            METADATA_KEY_FILL,
            METADATA_OPERAND_FILL,
        ),
        (
            METADATA_ROLE_DESCRIPTIVE,
            METADATA_KEY_NAME,
            METADATA_OPERAND_REQUIRED,
        ),
        (
            METADATA_ROLE_DESCRIPTIVE,
            METADATA_KEY_VERSION,
            METADATA_OPERAND_REQUIRED,
        ),
        (
            METADATA_ROLE_OUTPUT,
            METADATA_KEY_LIST,
            METADATA_OPERAND_OPTIONAL,
        ),
    ];
    let rows = heads
        .into_iter()
        .zip(entries)
        .map(|(head, (role, key, operand))| MetadataRow {
            head,
            contexts: 1,
            role,
            key,
            operand,
            target: 0,
        })
        .collect::<Vec<_>>();
    metadata_program(&rows, 0, 0).expect("fixed metadata rows fit")
}

pub const FILE_ACTION_BINARY: u8 = 1;
pub const FILE_ACTION_SOURCE: u8 = 2;
pub const FILE_OP_ENVELOPE: u8 = 0x90;
pub const FILE_OP_SELECT: u8 = 0x91;
pub const FILE_OP_OPERAND: u8 = 0x92;
pub const FILE_OP_PUBLISH: u8 = 0x83;
pub const FILE_OP_END: u8 = 0;
pub const FILE_PROGRAM_SELECT: usize = 2;
pub const FILE_PROGRAM_FLAGS: usize = 1;
pub const FILE_PROGRAM_COUNT: usize = 3;
pub const FILE_PROGRAM_ROWS: usize = 4;
pub const FILE_PROGRAM_ROW_BYTES: usize = 3;
pub const FILE_ROW_DIRECTIVE: usize = 0;
pub const FILE_ROW_ACTION: usize = 2;
pub const FILE_PROGRAM_FIXED_BYTES: usize = 7;

/// Package-owned numeric directive/action table for decoded file operands.
pub fn packed_file_program(directives: &[(u16, u8)]) -> Vec<u8> {
    assert!(!directives.is_empty() && directives.len() <= u8::MAX as usize);
    let mut program = vec![FILE_OP_ENVELOPE, 1, FILE_OP_SELECT, directives.len() as u8];
    for &(directive, action) in directives {
        program.extend(directive.to_be_bytes());
        program.push(action);
    }
    program.extend([FILE_OP_OPERAND, FILE_OP_PUBLISH, FILE_OP_END]);
    program
}

/// Shared built-in data directive grammar; identities and word width are package inputs.
pub fn packed_data_program(
    emit: u16,
    fill: u16,
    byte: u16,
    word: u16,
    long: u16,
    word_bytes: u16,
) -> Vec<u8> {
    let mut program = vec![0x93, 1, 0x94];
    program.extend(emit.to_be_bytes());
    program.extend(fill.to_be_bytes());
    program.push(0x95);
    for value in [byte, word, long, word_bytes] {
        program.extend(value.to_be_bytes());
    }
    program.extend([0x83, 0]);
    program
}

/// Operands select envelope grammar and delimiter/default policy; never ignored.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u8)]
pub enum MacroDescriptorOpcode {
    End = 0x00,
    Envelope = 0x80, // mode:u8 (1 call, 2 header), flags:u8
    Split = 0x81,    // policy:u8 (1 saturating), separator:u8
    Formals = 0x82,  // policy:u8 (1 first raw equals)
    Publish = 0x83,
    FragmentScan = 0x86,  // policy1, positional/dot markers, digit bounds, braces
    FileEnvelope = 0x90,  // flags:u8 (optional normalized label prefix)
    FileDirective = 0x91, // selected numeric directive:u16 big-endian
    FileOperand = 0x92,   // one nonempty decoded string
    DataEnvelope = 0x93,  // flags:u8 (optional normalized label prefix)
    DataDirective = 0x94, // emit/fill IDs:u16 big-endian
    DataOperands = 0x95,  // byte/word/long IDs:u16, word bytes:u16
    LoopHeader = 0x99,    // for directive:u16, contextual in name:u16
    TextDirectives = 0xa5, // count:u8, numeric head:u16/action:u8 rows
}

/// Raw generated-call substitution grammar: ASCII alphanumeric/underscore names.
pub fn macro_fragment_program() -> Vec<u8> {
    vec![0x86, 1, b'@', b'.', b'1', b'9', b'{', b'}', 0x83, 0]
}

pub fn macro_descriptor_program(header: bool) -> Vec<u8> {
    descriptor_program(header, if header { 11 } else { 15 })
}

/// Selected directive operands share the lexical envelope/split executor.
/// Parentheses belong to expressions; no call-style wrapper or leading comma
/// is removed. Expression validity and directive semantics remain downstream.
pub fn directive_operand_descriptor_program() -> Vec<u8> {
    descriptor_program(false, 9)
}

fn descriptor_program(header: bool, flags: u8) -> Vec<u8> {
    let mut bytes = vec![
        MacroDescriptorOpcode::Envelope as u8,
        if header { 2 } else { 1 },
        flags,
        MacroDescriptorOpcode::Split as u8,
        1,
        b',',
    ];
    if header {
        bytes.extend([MacroDescriptorOpcode::Formals as u8, 1]);
    }
    bytes.extend([
        MacroDescriptorOpcode::Publish as u8,
        MacroDescriptorOpcode::End as u8,
    ]);
    bytes
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u8)]
pub enum ExvmOpcode {
    End = 0x00,
    Jump = 0x01,
    JumpIfTrue = 0x02,
    Call = 0x03,
    Return = 0x04,
    PeekKind = 0x10,
    PeekOperator = 0x11,
    Advance = 0x20,
    ConsumeOperator = 0x21,
    ConsumeKind = 0x22,
    LoadTokenText = 0x32,
    BuildUnary = 0x40,
    BuildBinary = 0x41,
    BuildTernary = 0x42,
    BuildRange = 0x43,
    BuildIdentifier = 0x60,
    BuildNumber = 0x61,
    BuildCurrentAddress = 0x62,
    ParseGrouping = 0x63,
    ParseList = 0x64,
    ParseStructLiteralIfPresent = 0x65,
    ParsePostfixChain = 0x66,
    BuildString = 0x67,
    BuildPlaceholder = 0x68,
    BuildRegister = 0x69,
    ParseCall = 0x6A,
    EmitDiag = 0x70,
    Fail = 0x72,
}

impl ExvmOpcode {
    pub fn from_u8(value: u8) -> Option<Self> {
        match value {
            0x00 => Some(Self::End),
            0x01 => Some(Self::Jump),
            0x02 => Some(Self::JumpIfTrue),
            0x03 => Some(Self::Call),
            0x04 => Some(Self::Return),
            0x10 => Some(Self::PeekKind),
            0x11 => Some(Self::PeekOperator),
            0x20 => Some(Self::Advance),
            0x21 => Some(Self::ConsumeOperator),
            0x22 => Some(Self::ConsumeKind),
            0x32 => Some(Self::LoadTokenText),
            0x40 => Some(Self::BuildUnary),
            0x41 => Some(Self::BuildBinary),
            0x42 => Some(Self::BuildTernary),
            0x43 => Some(Self::BuildRange),
            0x60 => Some(Self::BuildIdentifier),
            0x61 => Some(Self::BuildNumber),
            0x62 => Some(Self::BuildCurrentAddress),
            0x63 => Some(Self::ParseGrouping),
            0x64 => Some(Self::ParseList),
            0x65 => Some(Self::ParseStructLiteralIfPresent),
            0x66 => Some(Self::ParsePostfixChain),
            0x67 => Some(Self::BuildString),
            0x68 => Some(Self::BuildPlaceholder),
            0x69 => Some(Self::BuildRegister),
            0x6A => Some(Self::ParseCall),
            0x70 => Some(Self::EmitDiag),
            0x72 => Some(Self::Fail),
            _ => None,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u8)]
pub enum ExvmOperatorKind {
    Plus = 0x01,
    Minus = 0x02,
    Multiply = 0x03,
    Divide = 0x04,
    Mod = 0x05,
    Power = 0x06,
    BitNot = 0x07,
    LogicNot = 0x08,
    Lt = 0x09,
    Gt = 0x0A,
    Shl = 0x0B,
    Shr = 0x0C,
    Eq = 0x0D,
    Ne = 0x0E,
    Ge = 0x0F,
    Le = 0x10,
    BitAnd = 0x11,
    BitOr = 0x12,
    BitXor = 0x13,
    LogicAnd = 0x14,
    LogicOr = 0x15,
    LogicXor = 0x16,
    Range = 0x17,
    RangeInclusive = 0x18,
}

impl ExvmOperatorKind {
    pub fn from_u8(value: u8) -> Option<Self> {
        match value {
            0x01 => Some(Self::Plus),
            0x02 => Some(Self::Minus),
            0x03 => Some(Self::Multiply),
            0x04 => Some(Self::Divide),
            0x05 => Some(Self::Mod),
            0x06 => Some(Self::Power),
            0x07 => Some(Self::BitNot),
            0x08 => Some(Self::LogicNot),
            0x09 => Some(Self::Lt),
            0x0A => Some(Self::Gt),
            0x0B => Some(Self::Shl),
            0x0C => Some(Self::Shr),
            0x0D => Some(Self::Eq),
            0x0E => Some(Self::Ne),
            0x0F => Some(Self::Ge),
            0x10 => Some(Self::Le),
            0x11 => Some(Self::BitAnd),
            0x12 => Some(Self::BitOr),
            0x13 => Some(Self::BitXor),
            0x14 => Some(Self::LogicAnd),
            0x15 => Some(Self::LogicOr),
            0x16 => Some(Self::LogicXor),
            0x17 => Some(Self::Range),
            0x18 => Some(Self::RangeInclusive),
            _ => None,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u8)]
pub enum ExvmTokenKind {
    Number = 0x01,
    Identifier = 0x02,
    Dollar = 0x03,
    OpenParen = 0x04,
    CloseParen = 0x05,
    Question = 0x06,
    Colon = 0x07,
    OpenBrace = 0x08,
    String = 0x09,
    Register = 0x0A,
    Dot = 0x0B,
}

impl ExvmTokenKind {
    pub fn from_u8(value: u8) -> Option<Self> {
        match value {
            0x01 => Some(Self::Number),
            0x02 => Some(Self::Identifier),
            0x03 => Some(Self::Dollar),
            0x04 => Some(Self::OpenParen),
            0x05 => Some(Self::CloseParen),
            0x06 => Some(Self::Question),
            0x07 => Some(Self::Colon),
            0x08 => Some(Self::OpenBrace),
            0x09 => Some(Self::String),
            0x0A => Some(Self::Register),
            0x0B => Some(Self::Dot),
            _ => None,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ParserVmProgramDescriptor {
    pub owner: ScopedOwner,
    pub opcode_version: u16,
    pub program: Vec<u8>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct ExprDiagnosticMap {
    pub invalid_opcode: String,
    pub stack_underflow: String,
    pub stack_depth_exceeded: String,
    pub unknown_symbol: String,
    pub eval_failure: String,
    pub unsupported_feature: String,
    pub budget_exceeded: String,
    pub invalid_program: String,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ExprContractDescriptor {
    pub owner: ScopedOwner,
    pub opcode_version: u16,
    pub max_program_bytes: u32,
    pub max_stack_depth: u32,
    pub max_symbol_refs: u32,
    pub max_eval_steps: u32,
    pub diagnostics: ExprDiagnosticMap,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct ExprParserDiagnosticMap {
    pub invalid_expression_program: String,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ExprParserContractDescriptor {
    pub owner: ScopedOwner,
    pub opcode_version: u16,
    pub diagnostics: ExprParserDiagnosticMap,
}

/// Case-folding behavior for tokenizer/literal matching policy.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum TokenCaseRule {
    Preserve = 0,
    AsciiLower = 1,
    AsciiUpper = 2,
}

impl TokenCaseRule {
    fn from_u8(value: u8, chunk: &str) -> Result<Self, OpcpuCodecError> {
        match value {
            0 => Ok(Self::Preserve),
            1 => Ok(Self::AsciiLower),
            2 => Ok(Self::AsciiUpper),
            other => Err(OpcpuCodecError::InvalidChunkFormat {
                chunk: chunk.to_string(),
                detail: format!("invalid token case rule: {}", other),
            }),
        }
    }
}

/// Bit flags describing allowed identifier characters for tokenizer policy hints.
pub mod token_identifier_class {
    pub const ASCII_ALPHA: u32 = 1 << 0;
    pub const ASCII_DIGIT: u32 = 1 << 1;
    pub const UNDERSCORE: u32 = 1 << 2;
    pub const DOLLAR: u32 = 1 << 3;
    pub const AT_SIGN: u32 = 1 << 4;
    pub const DOT: u32 = 1 << 5;
}

const TOKS_EXT_MARKER: u8 = 0xFF;
const TOKS_DEFAULT_COMMENT_PREFIX: &str = ";";
const TOKS_DEFAULT_QUOTE_CHARS: &str = "\"'";
const TOKS_DEFAULT_NUMBER_PREFIX_CHARS: &str = "$%@";
const TOKS_DEFAULT_NUMBER_SUFFIX_BINARY: &str = "bB";
const TOKS_DEFAULT_NUMBER_SUFFIX_OCTAL: &str = "oOqQ";
const TOKS_DEFAULT_NUMBER_SUFFIX_DECIMAL: &str = "dD";
const TOKS_DEFAULT_NUMBER_SUFFIX_HEX: &str = "hH";
const TOKS_DEFAULT_OPERATOR_CHARS: &str = "+-*/%~!&|^<>=?";
const TOKS_DEFAULT_MULTI_CHAR_OPERATORS: [&str; 11] = [
    "**", "==", "!=", "&&", "||", "^^", "<<", ">>", "<=", ">=", "<>",
];

/// Token policy descriptor (`TOKS` chunk), scoped by family/cpu/dialect owner.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TokenPolicyDescriptor {
    pub owner: ScopedOwner,
    pub case_rule: TokenCaseRule,
    pub identifier_start_class: u32,
    pub identifier_continue_class: u32,
    pub punctuation_chars: String,
    pub comment_prefix: String,
    pub quote_chars: String,
    pub escape_char: Option<char>,
    pub number_prefix_chars: String,
    pub number_suffix_binary: String,
    pub number_suffix_octal: String,
    pub number_suffix_decimal: String,
    pub number_suffix_hex: String,
    pub operator_chars: String,
    pub multi_char_operators: Vec<String>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TokenPolicyLexicalDefaults {
    pub comment_prefix: String,
    pub quote_chars: String,
    pub escape_char: Option<char>,
    pub number_prefix_chars: String,
    pub number_suffix_binary: String,
    pub number_suffix_octal: String,
    pub number_suffix_decimal: String,
    pub number_suffix_hex: String,
    pub operator_chars: String,
    pub multi_char_operators: Vec<String>,
}

pub fn default_token_policy_lexical_defaults() -> TokenPolicyLexicalDefaults {
    TokenPolicyLexicalDefaults {
        comment_prefix: TOKS_DEFAULT_COMMENT_PREFIX.to_string(),
        quote_chars: TOKS_DEFAULT_QUOTE_CHARS.to_string(),
        escape_char: Some('\\'),
        number_prefix_chars: TOKS_DEFAULT_NUMBER_PREFIX_CHARS.to_string(),
        number_suffix_binary: TOKS_DEFAULT_NUMBER_SUFFIX_BINARY.to_string(),
        number_suffix_octal: TOKS_DEFAULT_NUMBER_SUFFIX_OCTAL.to_string(),
        number_suffix_decimal: TOKS_DEFAULT_NUMBER_SUFFIX_DECIMAL.to_string(),
        number_suffix_hex: TOKS_DEFAULT_NUMBER_SUFFIX_HEX.to_string(),
        operator_chars: TOKS_DEFAULT_OPERATOR_CHARS.to_string(),
        multi_char_operators: TOKS_DEFAULT_MULTI_CHAR_OPERATORS
            .iter()
            .map(|value| value.to_string())
            .collect(),
    }
}

/// Decoded hierarchy-chunk payload set.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct HierarchyChunks {
    pub metadata: PackageMetaDescriptor,
    pub strings: Vec<String>,
    pub diagnostics: Vec<DiagnosticDescriptor>,
    pub token_policies: Vec<TokenPolicyDescriptor>,
    pub tokenizer_vm_programs: Vec<TokenizerVmProgramDescriptor>,
    pub parser_contracts: Vec<ParserContractDescriptor>,
    pub parser_vm_programs: Vec<ParserVmProgramDescriptor>,
    pub expr_contracts: Vec<ExprContractDescriptor>,
    pub expr_parser_contracts: Vec<ExprParserContractDescriptor>,
    pub families: Vec<FamilyDescriptor>,
    pub cpus: Vec<CpuDescriptor>,
    /// `None` means the optional CPEX contract was absent from a legacy package.
    pub cpu_execution_properties: Option<Vec<CpuExecutionProperties>>,
    pub dialects: Vec<DialectDescriptor>,
    pub registers: Vec<ScopedRegisterDescriptor>,
    pub register_encodings: Vec<RegisterEncodingDescriptor>,
    pub forms: Vec<ScopedFormDescriptor>,
    pub tables: Vec<VmProgramDescriptor>,
    pub semantic_programs: Vec<SemanticProgramDescriptor>,
    pub value_programs: Vec<ValueProgramDescriptor>,
    pub operand_record_programs: Vec<OperandRecordProgramDescriptor>,
    pub operand_source_forms: Vec<OperandSourceFormDescriptor>,
    pub selector_programs: Vec<SelectorProgramDescriptor>,
    pub state_programs: Vec<StateProgramDescriptor>,
    pub selectors: Vec<ModeSelectorDescriptor>,
}

/// Deterministic package codec errors for malformed container/schema data.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum OpcpuCodecError {
    InvalidMagic {
        found: [u8; 4],
    },
    UnsupportedVersion {
        found: u16,
    },
    InvalidEndiannessMarker {
        found: u16,
    },
    UnexpectedEof {
        context: String,
    },
    DuplicateChunk {
        chunk: String,
    },
    MissingRequiredChunk {
        chunk: String,
    },
    ChunkOutOfBounds {
        chunk: String,
        offset: u32,
        length: u32,
        file_len: usize,
    },
    CountOutOfRange {
        context: String,
    },
    InvalidChunkFormat {
        chunk: String,
        detail: String,
    },
    InvalidUtf8 {
        chunk: String,
    },
    Hierarchy(HierarchyError),
}

impl OpcpuCodecError {
    pub fn code(&self) -> &'static str {
        match self {
            Self::InvalidMagic { .. } => "OPC001",
            Self::UnsupportedVersion { .. } => "OPC002",
            Self::InvalidEndiannessMarker { .. } => "OPC003",
            Self::UnexpectedEof { .. } => "OPC004",
            Self::DuplicateChunk { .. } => "OPC005",
            Self::MissingRequiredChunk { .. } => "OPC006",
            Self::ChunkOutOfBounds { .. } => "OPC007",
            Self::CountOutOfRange { .. } => "OPC008",
            Self::InvalidChunkFormat { .. } => "OPC009",
            Self::InvalidUtf8 { .. } => "OPC010",
            Self::Hierarchy(_) => "OPC011",
        }
    }
}

impl std::fmt::Display for OpcpuCodecError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::InvalidMagic { found } => write!(
                f,
                "[{}] invalid package magic: found {:?}",
                self.code(),
                found
            ),
            Self::UnsupportedVersion { found } => write!(
                f,
                "[{}] unsupported package version: {}",
                self.code(),
                found
            ),
            Self::InvalidEndiannessMarker { found } => write!(
                f,
                "[{}] invalid endianness marker: 0x{:04X}",
                self.code(),
                found
            ),
            Self::UnexpectedEof { context } => {
                write!(f, "[{}] unexpected end of file: {}", self.code(), context)
            }
            Self::DuplicateChunk { chunk } => {
                write!(f, "[{}] duplicate chunk '{}'", self.code(), chunk)
            }
            Self::MissingRequiredChunk { chunk } => {
                write!(f, "[{}] missing required chunk '{}'", self.code(), chunk)
            }
            Self::ChunkOutOfBounds {
                chunk,
                offset,
                length,
                file_len,
            } => write!(
                f,
                "[{}] chunk '{}' out of bounds (offset={}, length={}, file_len={})",
                self.code(),
                chunk,
                offset,
                length,
                file_len
            ),
            Self::CountOutOfRange { context } => {
                write!(f, "[{}] count out of range: {}", self.code(), context)
            }
            Self::InvalidChunkFormat { chunk, detail } => write!(
                f,
                "[{}] invalid chunk '{}' format: {}",
                self.code(),
                chunk,
                detail
            ),
            Self::InvalidUtf8 { chunk } => {
                write!(f, "[{}] invalid UTF-8 in chunk '{}'", self.code(), chunk)
            }
            Self::Hierarchy(err) => {
                write!(f, "[{}] hierarchy validation error: {}", self.code(), err)
            }
        }
    }
}

impl std::error::Error for OpcpuCodecError {}

impl From<HierarchyError> for OpcpuCodecError {
    fn from(value: HierarchyError) -> Self {
        Self::Hierarchy(value)
    }
}

mod codec;

#[cfg(test)]
#[allow(unused_imports)]
use codec::*;

pub fn encode_hierarchy_chunks(
    families: &[FamilyDescriptor],
    cpus: &[CpuDescriptor],
    dialects: &[DialectDescriptor],
    registers: &[ScopedRegisterDescriptor],
    forms: &[ScopedFormDescriptor],
    tables: &[VmProgramDescriptor],
) -> Result<Vec<u8>, OpcpuCodecError> {
    codec::encode_hierarchy_chunks(families, cpus, dialects, registers, forms, tables)
}

pub fn encode_hierarchy_chunks_full(
    families: &[FamilyDescriptor],
    cpus: &[CpuDescriptor],
    dialects: &[DialectDescriptor],
    registers: &[ScopedRegisterDescriptor],
    forms: &[ScopedFormDescriptor],
    tables: &[VmProgramDescriptor],
    selectors: &[ModeSelectorDescriptor],
) -> Result<Vec<u8>, OpcpuCodecError> {
    codec::encode_hierarchy_chunks_full(
        families, cpus, dialects, registers, forms, tables, selectors,
    )
}

pub fn encode_hierarchy_chunks_from_chunks(
    chunks: &HierarchyChunks,
) -> Result<Vec<u8>, OpcpuCodecError> {
    codec::encode_hierarchy_chunks_from_chunks(chunks)
}

pub fn default_runtime_diagnostic_catalog() -> Vec<DiagnosticDescriptor> {
    codec::default_runtime_diagnostic_catalog()
}

pub fn decode_hierarchy_chunks(bytes: &[u8]) -> Result<HierarchyChunks, OpcpuCodecError> {
    codec::decode_hierarchy_chunks(bytes)
}

pub fn load_hierarchy_package(bytes: &[u8]) -> Result<HierarchyPackage, OpcpuCodecError> {
    codec::load_hierarchy_package(bytes)
}
