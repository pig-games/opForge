// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Shared runtime model state and package/chunk loading.

use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use opcore::expr_vm::PortableExprBudgets;
use opcore::tokenizer::{RegisterChecker, Tokenizer};
use package::{
    decode_hierarchy_chunks, decode_state_program, DecodedStateProgram, EncodingEndian,
    HierarchyChunks, ModeSelectorDescriptor, OpcpuCodecError, SelectorProgramDescriptor,
    SemanticProgramKind, TokenCaseRule, TokenizerVmDiagnosticMap, TokenizerVmLimits,
    TokenizerVmOpcode, TokenizerVmStreamMode, DIAG_PARSER_OPASM_SUBCALL_VERSION_MISMATCH,
    DIAG_PARSER_OPASM_UNKNOWN_SUBCALL_CONTRACT, ENCODING_VM_OPCODE_VERSION_V1,
    EXPR_VM_OPCODE_VERSION_V1, EXVM_OPCODE_VERSION, PARSER_AST_SCHEMA_ID_LINE_V1,
    PARSER_GRAMMAR_ID_LINE_V1, PARSER_VM_OPCODE_VERSION_V1, TOKENIZER_VM_OPCODE_VERSION_V1,
    TOKENIZER_VM_STREAM_VERSION_V1, VALUE_VM_OPCODE_VERSION_V1,
};
use registry::registry::ModuleRegistry;
use registry::registry::VmEncodeCandidate;
use types::hierarchy::{
    CpuExecutionProperties, HierarchyError, HierarchyPackage, ResolvedHierarchy, ScopedOwner,
    ScopedRegisterDescriptor,
};
use types::vm_work::ProgramRun;

use crate::branch_vm::{
    execute_branch_program, PortableBranchContext, PortableBranchRequest, PortableBranchResult,
};
use crate::builder::{build_hierarchy_package_from_registry, HierarchyBuildError};
use crate::bytecode::execute_program;
use crate::encoding_vm::execute_encoding_program;
use crate::fixup_vm::{
    execute_fixup_program, PortableFixupContext, PortableFixupInput, PortableFixupResult,
};
use crate::operand_record_vm::{
    execute_operand_record_program_with_records as execute_operand_record_program_bytes,
    PortableOperandRecord, PortableRegisterRef,
};
use crate::portable_contract::PortableToken;
use crate::rollout::{
    family_expr_parser_rollout_policy, parser_certification_checklists_for_family,
};
use crate::runtime_bridge::{HierarchyRuntimeBridge, HierarchyRuntimeBridgeError};
use crate::runtime_contract_types::{
    RuntimeExprContract, RuntimeExprDiagnosticMap, RuntimeExprParserContract,
    RuntimeExprParserDiagnosticMap, RuntimeParserCertificationChecklists,
};
use crate::runtime_diagnostics::RuntimeBridgeDiagnostic;
use crate::runtime_error::RuntimeBridgeError;
use crate::runtime_model_types::{
    RuntimeBudgetLimits, RuntimeBudgetProfile, RuntimeParserContract, RuntimeParserDiagnosticMap,
    RuntimeParserVmProgram, RuntimeTokenPolicy, RuntimeTokenizerMode, RuntimeTokenizerVmProgram,
};

pub(crate) const RELOCATION_FREE_CANDIDATE_MARKER: &[u8] = &[0xff, b'O', b'F', 1];
pub(crate) const UNREPRESENTED_RELOCATION_CANDIDATE_MARKER: &[u8] = &[0xff, b'O', b'F', 3];
const OUTPUT_FIXUP_CANDIDATE_MARKER_PREFIX: &[u8] = &[0xff, b'O', b'F', 2];
const OUTPUT_FIXUP_CANDIDATE_HEADER_BYTES: usize = 15;
const MAX_OUTPUT_FIXUP_TARGET_BYTES: usize = 1024;

pub(crate) fn output_fixup_candidate_marker(
    fixup: &crate::fixup_vm::PortableOutputFixup,
) -> Result<Vec<u8>, String> {
    if fixup.target.len() > MAX_OUTPUT_FIXUP_TARGET_BYTES {
        return Err("portable output fixup target exceeds runtime limit".to_string());
    }
    let mut marker = Vec::with_capacity(OUTPUT_FIXUP_CANDIDATE_HEADER_BYTES + fixup.target.len());
    marker.extend_from_slice(OUTPUT_FIXUP_CANDIDATE_MARKER_PREFIX);
    marker.extend_from_slice(&fixup.offset.to_be_bytes());
    marker.push(fixup.width);
    marker.push(match fixup.kind {
        crate::fixup_vm::PortableOutputFixupKind::Absolute => 0,
    });
    marker.push(match fixup.endian {
        EncodingEndian::Big => 0,
        EncodingEndian::Little => 1,
    });
    marker.extend_from_slice(&fixup.encoded_addend.to_be_bytes());
    marker.extend_from_slice(fixup.target.as_bytes());
    Ok(marker)
}

fn decode_output_fixup_candidate_marker(
    marker: &[u8],
) -> Result<Option<crate::fixup_vm::PortableOutputFixup>, RuntimeBridgeError> {
    if !marker.starts_with(OUTPUT_FIXUP_CANDIDATE_MARKER_PREFIX) {
        return Ok(None);
    }
    if marker.len() < OUTPUT_FIXUP_CANDIDATE_HEADER_BYTES
        || marker.len() - OUTPUT_FIXUP_CANDIDATE_HEADER_BYTES > MAX_OUTPUT_FIXUP_TARGET_BYTES
    {
        return Err(RuntimeBridgeError::Resolve(
            "malformed portable output fixup effect".to_string(),
        ));
    }
    let offset = u32::from_be_bytes(marker[4..8].try_into().expect("fixed slice"));
    let width = marker[8];
    let kind = match marker[9] {
        0 => crate::fixup_vm::PortableOutputFixupKind::Absolute,
        _ => {
            return Err(RuntimeBridgeError::Resolve(
                "unsupported portable output fixup kind".to_string(),
            ))
        }
    };
    let endian = match marker[10] {
        0 => EncodingEndian::Big,
        1 => EncodingEndian::Little,
        _ => {
            return Err(RuntimeBridgeError::Resolve(
                "unsupported portable output fixup byte order".to_string(),
            ))
        }
    };
    let encoded_addend = u32::from_be_bytes(marker[11..15].try_into().expect("fixed slice"));
    let target = std::str::from_utf8(&marker[OUTPUT_FIXUP_CANDIDATE_HEADER_BYTES..])
        .map_err(|_| {
            RuntimeBridgeError::Resolve("invalid portable output fixup target".to_string())
        })?
        .to_string();
    if target.is_empty() {
        return Err(RuntimeBridgeError::Resolve(
            "portable output fixup target is empty".to_string(),
        ));
    }
    Ok(Some(crate::fixup_vm::PortableOutputFixup {
        offset,
        width,
        kind,
        endian,
        target,
        encoded_addend,
    }))
}

fn is_candidate_effect_marker(bytes: &[u8]) -> bool {
    bytes == RELOCATION_FREE_CANDIDATE_MARKER
        || bytes == UNREPRESENTED_RELOCATION_CANDIDATE_MARKER
        || bytes.starts_with(OUTPUT_FIXUP_CANDIDATE_MARKER_PREFIX)
}
use crate::runtime_portable_types::{PortableTokenizeOutput, PortableTokenizeRequest};
use crate::selector_vm::{execute_selector_program, PortableSelectorOutcome};
use crate::state_vm::{self, PortableStateDirectiveOutcome, StateVmError};
use crate::structured_encoding_vm::execute_structured_encoding_program;
use crate::tokenizer_runtime_utils::{
    self, AsciiCaseRule, TokenizerDiagCodes, VmTokenizerInputStream,
};
use crate::value_vm::execute_value_program as execute_value_program_bytes;

pub type VmProgramKey = (u8, u32, u32, u32);
pub type SemanticProgramKey = (u8, u32, u32);
pub type ValueProgramKey = (u8, u32, u32);
pub type OperandRecordProgramKey = (u8, u32, u32);
pub type SelectorProgramKey = (u8, u32);
pub type StateProgramKey = (u8, u32, u32);
pub type ModeSelectorKey = (u8, u32, u32, u32);
pub type RegisterEncodingKey = (u8, u32, u32);
pub type TokenPolicyKey = (u8, u32);
pub type ParserContractKey = (u8, u32);
pub type ParserVmProgramKey = (u8, u32);
pub type ExprContractKey = (u8, u32);
type ScopedSymbolMap = HashMap<String, HashSet<String>>;
type ScopedSymbolMaps = (ScopedSymbolMap, ScopedSymbolMap, ScopedSymbolMap);

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum RuntimeModelLoadError {
    Build(HierarchyBuildError),
    Package(OpcpuCodecError),
    Hierarchy(HierarchyError),
}

impl std::fmt::Display for RuntimeModelLoadError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Build(err) => write!(f, "runtime model build error: {}", err),
            Self::Package(err) => write!(f, "runtime package error: {}", err),
            Self::Hierarchy(err) => write!(f, "hierarchy resolution error: {}", err),
        }
    }
}

impl std::error::Error for RuntimeModelLoadError {}

impl From<HierarchyBuildError> for RuntimeModelLoadError {
    fn from(value: HierarchyBuildError) -> Self {
        Self::Build(value)
    }
}

impl From<OpcpuCodecError> for RuntimeModelLoadError {
    fn from(value: OpcpuCodecError) -> Self {
        Self::Package(value)
    }
}

impl From<HierarchyError> for RuntimeModelLoadError {
    fn from(value: HierarchyError) -> Self {
        Self::Hierarchy(value)
    }
}

#[derive(Debug)]
pub struct RuntimeModelCore {
    pub bridge: HierarchyRuntimeBridge,
    pub cpu_execution_properties: Option<HashMap<String, CpuExecutionProperties>>,
    pub family_forms: HashMap<String, HashSet<String>>,
    pub cpu_forms: HashMap<String, HashSet<String>>,
    pub dialect_forms: HashMap<String, HashSet<String>>,
    pub family_registers: ScopedSymbolMap,
    pub cpu_registers: ScopedSymbolMap,
    pub dialect_registers: ScopedSymbolMap,
    pub register_encodings: HashMap<RegisterEncodingKey, PortableRegisterRef>,
    pub vm_programs: HashMap<VmProgramKey, Vec<u8>>,
    pub semantic_programs: HashMap<SemanticProgramKey, (SemanticProgramKind, Vec<u8>)>,
    pub value_programs: HashMap<ValueProgramKey, (u16, Vec<u8>)>,
    pub operand_source_forms: Vec<package::OperandSourceFormDescriptor>,
    pub operand_record_programs: HashMap<OperandRecordProgramKey, (u16, Vec<u8>)>,
    pub selector_programs: HashMap<SelectorProgramKey, Vec<SelectorProgramDescriptor>>,
    pub state_programs: HashMap<StateProgramKey, DecodedStateProgram>,
    pub mode_selectors: HashMap<ModeSelectorKey, Vec<ModeSelectorDescriptor>>,
    pub token_policies: HashMap<TokenPolicyKey, RuntimeTokenPolicy>,
    pub tokenizer_vm_programs: HashMap<TokenPolicyKey, RuntimeTokenizerVmProgram>,
    pub parser_contracts: HashMap<ParserContractKey, RuntimeParserContract>,
    pub parser_vm_programs: HashMap<ParserVmProgramKey, RuntimeParserVmProgram>,
    pub expr_contracts: HashMap<ExprContractKey, RuntimeExprContract>,
    pub expr_parser_contracts: HashMap<ParserContractKey, RuntimeExprParserContract>,
    pub interned_ids: HashMap<String, u32>,
    pub selector_gate_only_expr_runtime_cpus: HashSet<String>,
    pub diag_templates: HashMap<String, String>,
    pub tokenizer_mode: RuntimeTokenizerMode,
    pub budget_profile: RuntimeBudgetProfile,
    pub budget_limits: RuntimeBudgetLimits,
}

impl RuntimeModelCore {
    pub fn from_registry(registry: &ModuleRegistry) -> Result<Self, RuntimeModelLoadError> {
        let package_bytes = build_hierarchy_package_from_registry(registry)?;
        Self::from_package_bytes(package_bytes.as_slice())
    }

    pub fn from_package_bytes(bytes: &[u8]) -> Result<Self, RuntimeModelLoadError> {
        let chunks = decode_hierarchy_chunks(bytes)?;
        Self::from_chunks(chunks)
    }

    pub fn from_chunks(chunks: HierarchyChunks) -> Result<Self, RuntimeModelLoadError> {
        let HierarchyChunks {
            metadata: _,
            strings: _,
            diagnostics,
            token_policies,
            tokenizer_vm_programs,
            parser_contracts,
            parser_vm_programs,
            expr_contracts,
            expr_parser_contracts,
            families,
            cpus,
            cpu_execution_properties,
            dialects,
            registers,
            register_encodings,
            forms,
            tables,
            semantic_programs,
            value_programs,
            operand_record_programs,
            operand_source_forms,
            selector_programs,
            selectors,
            state_programs,
        } = chunks;
        let mut operand_source_forms = operand_source_forms;
        package::canonicalize_operand_source_forms(&mut operand_source_forms);
        package::validate_operand_source_forms(&operand_source_forms)?;
        if let Some(properties) = cpu_execution_properties.as_deref() {
            package::validate_cpu_execution_properties_contract(properties, &cpus)?;
        }
        let package = HierarchyPackage::new(families, cpus, dialects)?;
        let cpu_execution_properties = cpu_execution_properties.map(|properties| {
            properties
                .into_iter()
                .map(|property| (property.cpu_id.to_ascii_lowercase(), property))
                .collect()
        });
        let mut interner = LowercaseIdInterner::default();
        let mut scoped_register_encodings = HashMap::new();
        for entry in register_encodings {
            let (owner_tag, owner_id) = owner_key_parts(&entry.owner);
            let owner_id = interner.intern(owner_id.as_str());
            let register_id = interner.intern(entry.id.as_str());
            scoped_register_encodings.insert(
                (owner_tag, owner_id, register_id),
                PortableRegisterRef {
                    class: entry.class,
                    index: entry.index,
                },
            );
        }
        let mut vm_programs = HashMap::new();
        for entry in tables {
            let (owner_tag, owner_id) = owner_key_parts(&entry.owner);
            let owner_id = interner.intern(owner_id.as_str());
            let mnemonic_id = interner.intern(entry.mnemonic.as_str());
            let mode_id = interner.intern(entry.mode_key.as_str());
            vm_programs.insert((owner_tag, owner_id, mnemonic_id, mode_id), entry.program);
        }
        let mut scoped_semantic_programs = HashMap::new();
        for entry in semantic_programs {
            let (owner_tag, owner_id) = owner_key_parts(&entry.owner);
            let owner_id = interner.intern(owner_id.as_str());
            let program_id = interner.intern(entry.id.as_str());
            scoped_semantic_programs.insert(
                (owner_tag, owner_id, program_id),
                (entry.kind, entry.program),
            );
        }
        let mut scoped_value_programs = HashMap::new();
        for entry in value_programs {
            let (owner_tag, owner_id) = owner_key_parts(&entry.owner);
            let owner_id = interner.intern(owner_id.as_str());
            let program_id = interner.intern(entry.id.as_str());
            scoped_value_programs.insert(
                (owner_tag, owner_id, program_id),
                (entry.opcode_version, entry.program),
            );
        }
        let mut scoped_operand_record_programs = HashMap::new();
        for entry in operand_record_programs {
            let (owner_tag, owner_id) = owner_key_parts(&entry.owner);
            let owner_id = interner.intern(owner_id.as_str());
            let program_id = interner.intern(entry.id.as_str());
            scoped_operand_record_programs.insert(
                (owner_tag, owner_id, program_id),
                (entry.schema_version, entry.program),
            );
        }
        let mut scoped_selector_programs: HashMap<
            SelectorProgramKey,
            Vec<SelectorProgramDescriptor>,
        > = HashMap::new();
        for entry in selector_programs {
            let (owner_tag, owner_id) = owner_key_parts(&entry.owner);
            let owner_id = interner.intern(owner_id.as_str());
            scoped_selector_programs
                .entry((owner_tag, owner_id))
                .or_default()
                .push(entry);
        }
        for entries in scoped_selector_programs.values_mut() {
            entries.sort_by(|left, right| {
                left.priority
                    .cmp(&right.priority)
                    .then_with(|| left.id.cmp(&right.id))
            });
        }
        let mut scoped_state_programs = HashMap::new();
        for entry in state_programs {
            let (owner_tag, owner_id) = owner_key_parts(&entry.owner);
            let owner_id = interner.intern(owner_id.as_str());
            let program_id = interner.intern(entry.id.as_str());
            scoped_state_programs.insert(
                (owner_tag, owner_id, program_id),
                decode_state_program(entry.opcode_version, &entry.program)?,
            );
        }
        let mut mode_selectors: HashMap<ModeSelectorKey, Vec<ModeSelectorDescriptor>> =
            HashMap::new();
        let mut selector_gate_only_expr_runtime_cpus: HashSet<String> = HashSet::new();
        for entry in selectors {
            if matches!(entry.owner, ScopedOwner::Cpu(_)) && entry.shape_key.contains("force_") {
                let (_, owner_id) = owner_key_parts(&entry.owner);
                selector_gate_only_expr_runtime_cpus.insert(owner_id.to_ascii_lowercase());
            }
            let (owner_tag, owner_id) = owner_key_parts(&entry.owner);
            let owner_id = interner.intern(owner_id.as_str());
            let mnemonic_id = interner.intern(entry.mnemonic.as_str());
            let shape_keys = entry
                .shape_key
                .split(package::MODE_SELECTOR_SHAPE_ALTERNATIVE_SEPARATOR)
                .map(str::trim)
                .filter(|shape| !shape.is_empty())
                .map(str::to_string)
                .collect::<Vec<_>>();
            for shape_key in shape_keys {
                let shape_id = interner.intern(shape_key.as_str());
                mode_selectors
                    .entry((owner_tag, owner_id, mnemonic_id, shape_id))
                    .or_default()
                    .push(entry.clone());
            }
        }
        for entries in mode_selectors.values_mut() {
            entries.sort_by_key(|entry| (entry.priority, entry.width_rank, entry.mode_key.clone()));
        }

        let mut scoped_token_policies = HashMap::new();
        for entry in token_policies {
            let (owner_tag, owner_id) = owner_key_parts(&entry.owner);
            let owner_id = interner.intern(owner_id.as_str());
            scoped_token_policies.insert(
                (owner_tag, owner_id),
                RuntimeTokenPolicy {
                    case_rule: entry.case_rule,
                    identifier_start_class: entry.identifier_start_class,
                    identifier_continue_class: entry.identifier_continue_class,
                    punctuation_chars: entry.punctuation_chars,
                    comment_prefix: entry.comment_prefix,
                    quote_chars: entry.quote_chars,
                    escape_char: entry.escape_char,
                    number_prefix_chars: entry.number_prefix_chars,
                    number_suffix_binary: entry.number_suffix_binary,
                    number_suffix_octal: entry.number_suffix_octal,
                    number_suffix_decimal: entry.number_suffix_decimal,
                    number_suffix_hex: entry.number_suffix_hex,
                    operator_chars: entry.operator_chars,
                    multi_char_operators: entry.multi_char_operators,
                },
            );
        }

        let mut scoped_tokenizer_vm_programs = HashMap::new();
        for entry in tokenizer_vm_programs {
            let (owner_tag, owner_id) = owner_key_parts(&entry.owner);
            let owner_id = interner.intern(owner_id.as_str());
            scoped_tokenizer_vm_programs.insert(
                (owner_tag, owner_id),
                RuntimeTokenizerVmProgram {
                    opcode_version: entry.opcode_version,
                    start_state: entry.start_state,
                    state_entry_offsets: entry.state_entry_offsets,
                    stream: entry.stream,
                    limits: entry.limits,
                    diagnostics: entry.diagnostics,
                    program: entry.program,
                },
            );
        }

        let mut scoped_parser_contracts = HashMap::new();
        for entry in parser_contracts {
            let (owner_tag, owner_id) = owner_key_parts(&entry.owner);
            let owner_id = interner.intern(owner_id.as_str());
            scoped_parser_contracts.insert(
                (owner_tag, owner_id),
                RuntimeParserContract {
                    grammar_id: entry.grammar_id,
                    ast_schema_id: entry.ast_schema_id,
                    opcode_version: entry.opcode_version,
                    max_ast_nodes_per_line: entry.max_ast_nodes_per_line,
                    diagnostics: RuntimeParserDiagnosticMap {
                        unexpected_token: entry.diagnostics.unexpected_token,
                        expected_expression: entry.diagnostics.expected_expression,
                        expected_operand: entry.diagnostics.expected_operand,
                        invalid_statement: entry.diagnostics.invalid_statement,
                    },
                },
            );
        }

        let mut scoped_parser_vm_programs = HashMap::new();
        for entry in parser_vm_programs {
            let (owner_tag, owner_id) = owner_key_parts(&entry.owner);
            let owner_id = interner.intern(owner_id.as_str());
            scoped_parser_vm_programs.insert(
                (owner_tag, owner_id),
                RuntimeParserVmProgram {
                    opcode_version: entry.opcode_version,
                    program: entry.program,
                },
            );
        }

        let mut scoped_expr_contracts = HashMap::new();
        for entry in expr_contracts {
            let (owner_tag, owner_id) = owner_key_parts(&entry.owner);
            let owner_id = interner.intern(owner_id.as_str());
            scoped_expr_contracts.insert(
                (owner_tag, owner_id),
                RuntimeExprContract {
                    opcode_version: entry.opcode_version,
                    max_program_bytes: entry.max_program_bytes,
                    max_stack_depth: entry.max_stack_depth,
                    max_symbol_refs: entry.max_symbol_refs,
                    max_eval_steps: entry.max_eval_steps,
                    diagnostics: RuntimeExprDiagnosticMap {
                        invalid_opcode: entry.diagnostics.invalid_opcode,
                        stack_underflow: entry.diagnostics.stack_underflow,
                        stack_depth_exceeded: entry.diagnostics.stack_depth_exceeded,
                        unknown_symbol: entry.diagnostics.unknown_symbol,
                        eval_failure: entry.diagnostics.eval_failure,
                        unsupported_feature: entry.diagnostics.unsupported_feature,
                        budget_exceeded: entry.diagnostics.budget_exceeded,
                        invalid_program: entry.diagnostics.invalid_program,
                    },
                },
            );
        }

        let mut scoped_expr_parser_contracts = HashMap::new();
        for entry in expr_parser_contracts {
            let (owner_tag, owner_id) = owner_key_parts(&entry.owner);
            let owner_id = interner.intern(owner_id.as_str());
            scoped_expr_parser_contracts.insert(
                (owner_tag, owner_id),
                RuntimeExprParserContract {
                    opcode_version: entry.opcode_version,
                    diagnostics: RuntimeExprParserDiagnosticMap {
                        invalid_expression_program: entry.diagnostics.invalid_expression_program,
                    },
                },
            );
        }

        let mut family_forms: HashMap<String, HashSet<String>> = HashMap::new();
        let mut cpu_forms: HashMap<String, HashSet<String>> = HashMap::new();
        let mut dialect_forms: HashMap<String, HashSet<String>> = HashMap::new();
        for form in forms {
            let mnemonic = form.mnemonic.to_ascii_lowercase();
            match form.owner {
                ScopedOwner::Family(owner) => {
                    family_forms
                        .entry(owner.to_ascii_lowercase())
                        .or_default()
                        .insert(mnemonic);
                }
                ScopedOwner::Cpu(owner) => {
                    cpu_forms
                        .entry(owner.to_ascii_lowercase())
                        .or_default()
                        .insert(mnemonic);
                }
                ScopedOwner::Dialect(owner) => {
                    dialect_forms
                        .entry(owner.to_ascii_lowercase())
                        .or_default()
                        .insert(mnemonic);
                }
            }
        }
        let (family_registers, cpu_registers, dialect_registers) =
            collect_scoped_registers(registers);

        let mut diag_templates = HashMap::new();
        for entry in diagnostics {
            diag_templates.insert(
                entry.code.to_ascii_lowercase(),
                entry.message_template.to_string(),
            );
        }

        Ok(Self {
            bridge: HierarchyRuntimeBridge::new(package),
            cpu_execution_properties,
            family_forms,
            cpu_forms,
            dialect_forms,
            family_registers,
            cpu_registers,
            dialect_registers,
            register_encodings: scoped_register_encodings,
            vm_programs,
            semantic_programs: scoped_semantic_programs,
            value_programs: scoped_value_programs,
            operand_record_programs: scoped_operand_record_programs,
            operand_source_forms,
            selector_programs: scoped_selector_programs,
            state_programs: scoped_state_programs,
            mode_selectors,
            token_policies: scoped_token_policies,
            tokenizer_vm_programs: scoped_tokenizer_vm_programs,
            parser_contracts: scoped_parser_contracts,
            parser_vm_programs: scoped_parser_vm_programs,
            expr_contracts: scoped_expr_contracts,
            expr_parser_contracts: scoped_expr_parser_contracts,
            interned_ids: interner.into_ids(),
            selector_gate_only_expr_runtime_cpus,
            diag_templates,
            tokenizer_mode: RuntimeTokenizerMode::Auto,
            budget_profile: RuntimeBudgetProfile::HostDefault,
            budget_limits: RuntimeBudgetProfile::HostDefault.limits(),
        })
    }

    pub fn package(&self) -> &HierarchyPackage {
        self.bridge.package()
    }

    pub fn set_active_cpu(&mut self, cpu_id: &str) -> Result<(), HierarchyRuntimeBridgeError> {
        self.bridge.set_active_cpu(cpu_id)
    }

    pub fn resolve_pipeline(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
    ) -> Result<ResolvedHierarchy, HierarchyRuntimeBridgeError> {
        self.bridge.resolve_pipeline(cpu_id, dialect_override)
    }

    pub fn cpu_execution_properties(
        &self,
        cpu_id: &str,
    ) -> Result<Option<&CpuExecutionProperties>, HierarchyRuntimeBridgeError> {
        let resolved = self.resolve_pipeline(cpu_id, None)?;
        Ok(self
            .cpu_execution_properties
            .as_ref()
            .and_then(|properties| properties.get(&resolved.cpu_id.to_ascii_lowercase())))
    }

    pub fn supports_mnemonic(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
        mnemonic: &str,
    ) -> Result<bool, HierarchyRuntimeBridgeError> {
        let resolved = self.resolve_pipeline(cpu_id, dialect_override)?;
        let needle = mnemonic.to_ascii_lowercase();

        if contains_form(&self.dialect_forms, &resolved.dialect_id, &needle) {
            return Ok(true);
        }
        if contains_form(&self.cpu_forms, &resolved.cpu_id, &needle) {
            return Ok(true);
        }
        Ok(contains_form(
            &self.family_forms,
            &resolved.family_id,
            &needle,
        ))
    }

    pub fn register_checker_for_resolved(&self, resolved: &ResolvedHierarchy) -> RegisterChecker {
        let mut names = HashSet::new();
        extend_scoped_symbols(&mut names, &self.family_registers, &resolved.family_id);
        extend_scoped_symbols(&mut names, &self.cpu_registers, &resolved.cpu_id);
        extend_scoped_symbols(&mut names, &self.dialect_registers, &resolved.dialect_id);
        let names = Arc::new(names);
        Arc::new(move |ident: &str| names.contains(&ident.to_ascii_lowercase()))
    }

    pub fn register_encoding_for_resolved(
        &self,
        resolved: &ResolvedHierarchy,
        register_id: &str,
    ) -> Option<PortableRegisterRef> {
        let register_id = self.interned_id(register_id.to_ascii_lowercase().as_str())?;
        self.scoped_owner_lookup_order(resolved)
            .into_iter()
            .filter_map(|(owner_tag, owner_id)| owner_id.map(|id| (owner_tag, id)))
            .find_map(|(owner_tag, owner_id)| {
                self.register_encodings
                    .get(&(owner_tag, owner_id, register_id))
                    .copied()
            })
    }

    pub fn supported_family_ids(&self) -> Vec<String> {
        self.package().family_ids()
    }

    pub fn supported_cpus(&self) -> Vec<(String, String, Option<String>)> {
        self.package()
            .cpu_descriptors()
            .into_iter()
            .map(|cpu| (cpu.id, cpu.family_id, cpu.default_dialect))
            .collect()
    }

    pub fn canonical_cpu_id_for_input(&self, requested: &str) -> Option<String> {
        let requested = requested.trim();
        if requested.is_empty() {
            return None;
        }

        self.package()
            .cpu_descriptors()
            .iter()
            .find(|cpu| cpu.id.eq_ignore_ascii_case(requested))
            .map(|cpu| {
                cpu.canonical_cpu_id
                    .clone()
                    .unwrap_or_else(|| cpu.id.clone())
            })
    }

    pub fn token_policy_for_resolved(&self, resolved: &ResolvedHierarchy) -> RuntimeTokenPolicy {
        self.lookup_scoped(&self.token_policies, resolved)
            .cloned()
            .unwrap_or_default()
    }

    pub fn resolve_token_policy(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
    ) -> Result<RuntimeTokenPolicy, RuntimeBridgeError> {
        let resolved = self.resolve_pipeline(cpu_id, dialect_override)?;
        Ok(self.token_policy_for_resolved(&resolved))
    }

    pub fn tokenizer_vm_program_for_resolved(
        &self,
        resolved: &ResolvedHierarchy,
    ) -> Option<&RuntimeTokenizerVmProgram> {
        self.lookup_scoped(&self.tokenizer_vm_programs, resolved)
    }

    pub fn resolve_tokenizer_vm_program(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
    ) -> Result<Option<RuntimeTokenizerVmProgram>, RuntimeBridgeError> {
        let resolved = self.resolve_pipeline(cpu_id, dialect_override)?;
        Ok(self.tokenizer_vm_program_for_resolved(&resolved).cloned())
    }

    pub fn resolve_tokenizer_vm_limits(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
    ) -> Result<TokenizerVmLimits, RuntimeBridgeError> {
        let resolved = self.resolve_pipeline(cpu_id, dialect_override)?;
        Ok(self
            .tokenizer_vm_program_for_resolved(&resolved)
            .map(|entry| entry.limits)
            .unwrap_or_default())
    }

    pub fn ensure_tokenizer_vm_program_compatible_for_assembler(
        &self,
        vm_program: &RuntimeTokenizerVmProgram,
    ) -> Result<(), RuntimeBridgeError> {
        let error_code = tokenizer_vm_error_code(vm_program);
        if vm_program.opcode_version != TOKENIZER_VM_OPCODE_VERSION_V1 {
            return Err(RuntimeBridgeError::Resolve(format!(
                "{}: unsupported tokenizer VM opcode version {}",
                error_code, vm_program.opcode_version
            )));
        }
        if vm_program.stream.version != TOKENIZER_VM_STREAM_VERSION_V1 {
            return Err(RuntimeBridgeError::Resolve(format!(
                "{}: unsupported tokenizer VM stream version {}",
                error_code, vm_program.stream.version
            )));
        }
        if vm_program.stream.mode != TokenizerVmStreamMode::LineInputBytes {
            return Err(RuntimeBridgeError::Resolve(format!(
                "{}: unsupported tokenizer VM stream mode {:?}",
                error_code, vm_program.stream.mode
            )));
        }
        for (field_name, value) in [
            ("invalid_char", vm_program.diagnostics.invalid_char.as_str()),
            (
                "unterminated_string",
                vm_program.diagnostics.unterminated_string.as_str(),
            ),
            (
                "step_limit_exceeded",
                vm_program.diagnostics.step_limit_exceeded.as_str(),
            ),
            (
                "token_limit_exceeded",
                vm_program.diagnostics.token_limit_exceeded.as_str(),
            ),
            (
                "lexeme_limit_exceeded",
                vm_program.diagnostics.lexeme_limit_exceeded.as_str(),
            ),
            (
                "error_limit_exceeded",
                vm_program.diagnostics.error_limit_exceeded.as_str(),
            ),
        ] {
            if value.trim().is_empty() {
                return Err(RuntimeBridgeError::Resolve(format!(
                    "{}: missing tokenizer VM diagnostic mapping for '{}'",
                    error_code, field_name
                )));
            }
            self.ensure_diag_code_declared_in_package_catalog(error_code, "tokenizer VM", value)?;
        }
        Ok(())
    }

    pub fn resolve_selector_choice(
        &self,
        resolved: &ResolvedHierarchy,
        input: &str,
    ) -> Result<Option<PortableSelectorOutcome>, RuntimeBridgeError> {
        for (owner_tag, owner_id) in self.scoped_owner_lookup_order(resolved) {
            let Some(owner_id) = owner_id else {
                continue;
            };
            let Some(programs) = self.selector_programs.get(&(owner_tag, owner_id)) else {
                continue;
            };
            let mut matches = Vec::new();
            let mut matched_priority = None;
            for entry in programs {
                if entry.cpu_allow_list.as_ref().is_some_and(|allowed| {
                    !allowed
                        .iter()
                        .any(|cpu_id| cpu_id.eq_ignore_ascii_case(&resolved.cpu_id))
                }) {
                    continue;
                }
                if matched_priority.is_some_and(|priority| entry.priority > priority) {
                    break;
                }
                let outcome =
                    execute_selector_program(entry.opcode_version, entry.program.as_slice(), input)
                        .map_err(|err| RuntimeBridgeError::Resolve(err.to_string()))?;
                if let Some(outcome) = outcome {
                    matched_priority.get_or_insert(entry.priority);
                    matches.push((entry.id.as_str(), outcome));
                }
            }
            match matches.as_slice() {
                [] => continue,
                [(_, PortableSelectorOutcome::Diagnostic(code))] => {
                    if !self.diag_templates.contains_key(&code.to_ascii_lowercase()) {
                        return Err(RuntimeBridgeError::Resolve(format!(
                            "selector program selected undeclared diagnostic code '{code}'"
                        )));
                    }
                    return Ok(Some(PortableSelectorOutcome::Diagnostic(code.clone())));
                }
                [(_, outcome)] => return Ok(Some(outcome.clone())),
                [(first_id, first), (second_id, second), ..] if first == second => {
                    return Err(RuntimeBridgeError::Resolve(format!(
                        "selector programs '{first_id}' and '{second_id}' select duplicate target at the same priority"
                    )));
                }
                [(first_id, _), (second_id, _), ..] => {
                    return Err(RuntimeBridgeError::Resolve(format!(
                        "selector programs '{first_id}' and '{second_id}' are ambiguous at the same priority"
                    )));
                }
            }
        }
        Ok(None)
    }

    pub fn encode_candidates(
        &self,
        resolved: &ResolvedHierarchy,
        mnemonic: &str,
        candidates: &[VmEncodeCandidate],
    ) -> Result<Option<Vec<u8>>, RuntimeBridgeError> {
        self.encode_candidates_with_effects(resolved, mnemonic, candidates)
            .map(|result| result.map(|(bytes, _)| bytes))
    }

    pub fn encode_candidates_with_effects(
        &self,
        resolved: &ResolvedHierarchy,
        mnemonic: &str,
        candidates: &[VmEncodeCandidate],
    ) -> Result<
        Option<(Vec<u8>, crate::runtime_model_types::VmInstructionEffects)>,
        RuntimeBridgeError,
    > {
        let normalized_mnemonic = mnemonic.to_ascii_lowercase();
        let Some(mnemonic_id) = self.interned_id(&normalized_mnemonic) else {
            return Ok(None);
        };
        let owner_order = self.scoped_owner_lookup_order(resolved);

        for candidate in candidates {
            let mode_key = candidate.mode_key.to_ascii_lowercase();
            let Some(mode_id) = self.interned_id(&mode_key) else {
                continue;
            };
            let relocation_free = candidate
                .operand_bytes
                .iter()
                .any(|operand| operand.as_slice() == RELOCATION_FREE_CANDIDATE_MARKER);
            let unrepresented_relocation = candidate
                .operand_bytes
                .iter()
                .any(|operand| operand.as_slice() == UNREPRESENTED_RELOCATION_CANDIDATE_MARKER);
            let mut output_fixups = Vec::new();
            for operand in &candidate.operand_bytes {
                if let Some(fixup) = decode_output_fixup_candidate_marker(operand)? {
                    output_fixups.push(fixup);
                }
            }
            let operand_views: Vec<&[u8]> = candidate
                .operand_bytes
                .iter()
                .map(Vec::as_slice)
                .filter(|operand| !is_candidate_effect_marker(operand))
                .collect();
            for (owner_tag, owner_id) in owner_order {
                let Some(owner_id) = owner_id else {
                    continue;
                };
                let key = (owner_tag, owner_id, mnemonic_id, mode_id);
                if let Some(program) = self.vm_programs.get(&key) {
                    self.enforce_vm_program_budget(program.len())?;
                    return execute_program(program, operand_views.as_slice())
                        .map(|bytes| {
                            Some((
                                bytes,
                                crate::runtime_model_types::VmInstructionEffects {
                                    relocation_free,
                                    unrepresented_relocation,
                                    output_fixups,
                                },
                            ))
                        })
                        .map_err(Into::into);
                }
            }
        }
        Ok(None)
    }

    pub fn enforce_candidate_budget(
        &self,
        candidates: &[VmEncodeCandidate],
    ) -> Result<(), RuntimeBridgeError> {
        if candidates.len() > self.budget_limits.max_candidate_count {
            return Err(Self::budget_error(
                "candidate_count",
                self.budget_limits.max_candidate_count,
                candidates.len(),
            ));
        }
        for candidate in candidates {
            let encoded_operand_count = candidate
                .operand_bytes
                .iter()
                .filter(|operand| !is_candidate_effect_marker(operand))
                .count();
            if encoded_operand_count > self.budget_limits.max_operand_count_per_candidate {
                return Err(Self::budget_error(
                    "operand_count_per_candidate",
                    self.budget_limits.max_operand_count_per_candidate,
                    encoded_operand_count,
                ));
            }
            for operand_bytes in &candidate.operand_bytes {
                if is_candidate_effect_marker(operand_bytes) {
                    decode_output_fixup_candidate_marker(operand_bytes)?;
                    continue;
                }
                if operand_bytes.len() > self.budget_limits.max_operand_bytes_per_operand {
                    return Err(Self::budget_error(
                        "operand_bytes_per_operand",
                        self.budget_limits.max_operand_bytes_per_operand,
                        operand_bytes.len(),
                    ));
                }
            }
        }
        Ok(())
    }

    pub fn enforce_vm_program_budget(&self, program_len: usize) -> Result<(), RuntimeBridgeError> {
        if program_len > self.budget_limits.max_vm_program_bytes {
            return Err(Self::budget_error(
                "vm_program_bytes",
                self.budget_limits.max_vm_program_bytes,
                program_len,
            ));
        }
        Ok(())
    }

    pub fn budget_error(name: &str, limit: usize, observed: usize) -> RuntimeBridgeError {
        RuntimeBridgeError::Resolve(format!(
            "VM runtime budget exceeded ({name}): observed {observed}, limit {limit}"
        ))
    }

    pub fn tokenize_with_vm_core(
        &self,
        request: &PortableTokenizeRequest<'_>,
        vm_program: &RuntimeTokenizerVmProgram,
    ) -> Result<Vec<PortableToken>, RuntimeBridgeError> {
        self.tokenize_with_vm_core_output(request, vm_program)
            .map(|output| output.tokens)
    }

    pub fn tokenize_with_vm_core_output(
        &self,
        request: &PortableTokenizeRequest<'_>,
        vm_program: &RuntimeTokenizerVmProgram,
    ) -> Result<PortableTokenizeOutput, RuntimeBridgeError> {
        self.ensure_tokenizer_vm_program_compatible_for_assembler(vm_program)?;
        self.tokenize_with_prevalidated_vm_core_output(request, vm_program)
    }

    pub fn tokenize_with_prevalidated_vm_core(
        &self,
        request: &PortableTokenizeRequest<'_>,
        vm_program: &RuntimeTokenizerVmProgram,
    ) -> Result<Vec<PortableToken>, RuntimeBridgeError> {
        self.tokenize_with_prevalidated_vm_core_output(request, vm_program)
            .map(|output| output.tokens)
    }

    pub fn tokenize_with_prevalidated_vm_core_output(
        &self,
        request: &PortableTokenizeRequest<'_>,
        vm_program: &RuntimeTokenizerVmProgram,
    ) -> Result<PortableTokenizeOutput, RuntimeBridgeError> {
        if vm_program.state_entry_offsets.is_empty() {
            return Err(RuntimeBridgeError::Resolve(format!(
                "{}: tokenizer VM state table is empty",
                vm_program.diagnostics.invalid_char
            )));
        }
        let start_state = usize::from(vm_program.start_state);
        let Some(start_offset) = vm_program.state_entry_offsets.get(start_state).copied() else {
            return Err(RuntimeBridgeError::Resolve(format!(
                "{}: tokenizer VM start state {} out of range",
                vm_program.diagnostics.invalid_char, vm_program.start_state
            )));
        };

        if request.source_stream.contract != vm_program.stream {
            return Err(RuntimeBridgeError::Resolve(format!(
                "{}: tokenizer VM request stream contract {:?} does not match program contract {:?}",
                vm_program.diagnostics.invalid_char,
                request.source_stream.contract,
                vm_program.stream
            )));
        }
        if request.source_stream.bytes != request.source_line.as_bytes() {
            return Err(RuntimeBridgeError::Resolve(format!(
                "{}: tokenizer VM request source bytes do not match source line",
                vm_program.diagnostics.invalid_char
            )));
        }

        let bytes = request.source_stream.bytes;
        let max_steps_per_line = vm_program
            .limits
            .max_steps_per_line
            .min(self.budget_limits.max_tokenizer_steps_per_line);
        let max_tokens_per_line = vm_program
            .limits
            .max_tokens_per_line
            .min(self.budget_limits.max_tokenizer_tokens_per_line);
        let max_lexeme_bytes = vm_program
            .limits
            .max_lexeme_bytes
            .min(self.budget_limits.max_tokenizer_lexeme_bytes);
        let max_errors_per_line = vm_program
            .limits
            .max_errors_per_line
            .min(self.budget_limits.max_tokenizer_errors_per_line);
        let max_lexeme_bytes_usize = usize::try_from(max_lexeme_bytes).unwrap_or(usize::MAX);
        let max_tokens_per_line_usize = usize::try_from(max_tokens_per_line).unwrap_or(usize::MAX);
        let mut stream = VmTokenizerInputStream::new(bytes, vm_program.stream.mode);
        let lexeme_capacity = max_lexeme_bytes_usize.min(stream.len());
        let token_capacity = max_tokens_per_line_usize.min(stream.len().saturating_add(1));
        let mut pc = vm_offset_to_pc(
            vm_program.program.as_slice(),
            start_offset,
            vm_program.diagnostics.invalid_char.as_str(),
            "start state offset",
        )?;
        let mut current_byte: Option<u8> = None;
        let mut lexeme = Vec::with_capacity(lexeme_capacity);
        let mut lexeme_start = 0usize;
        let mut lexeme_end = 0usize;
        let mut tokens = Vec::with_capacity(token_capacity);
        let mut emitted_errors = 0u32;
        let mut step_count = 0u32;
        let mut core_tokenizer: Option<Tokenizer<'_>> = None;
        let work = ProgramRun::new(
            "tokenizer",
            vm_program.opcode_version,
            vm_program.program.as_slice(),
        );
        let push_token = |tokens: &mut Vec<PortableToken>,
                          token: PortableToken|
         -> Result<(), RuntimeBridgeError> {
            if tokens.len() >= max_tokens_per_line_usize {
                return Err(RuntimeBridgeError::Resolve(format!(
                    "{}: tokenizer VM token budget exceeded ({}/{})",
                    vm_program.diagnostics.token_limit_exceeded,
                    tokens.len().saturating_add(1),
                    max_tokens_per_line
                )));
            }
            let lexeme_len = token.span.col_end.saturating_sub(token.span.col_start);
            if lexeme_len > max_lexeme_bytes_usize {
                return Err(RuntimeBridgeError::Resolve(format!(
                    "{}: tokenizer VM lexeme budget exceeded ({}/{})",
                    vm_program.diagnostics.lexeme_limit_exceeded, lexeme_len, max_lexeme_bytes
                )));
            }
            tokens.push(apply_token_policy_to_token(token, &request.token_policy));
            Ok(())
        };

        loop {
            step_count = step_count.saturating_add(1);
            if step_count > max_steps_per_line {
                return Err(RuntimeBridgeError::Resolve(format!(
                    "{}: tokenizer VM step budget exceeded ({}/{})",
                    vm_program.diagnostics.step_limit_exceeded, step_count, max_steps_per_line
                )));
            }

            let opcode_offset = pc;
            let opcode_byte = vm_read_u8(
                vm_program.program.as_slice(),
                &mut pc,
                vm_program.diagnostics.invalid_char.as_str(),
                "opcode",
            )?;
            let Some(opcode) = TokenizerVmOpcode::from_u8(opcode_byte) else {
                return Err(RuntimeBridgeError::Resolve(format!(
                    "{}: unknown tokenizer VM opcode 0x{:02X}",
                    vm_program.diagnostics.invalid_char, opcode_byte
                )));
            };
            work.step(opcode_offset, opcode_byte);

            match opcode {
                TokenizerVmOpcode::End => break,
                TokenizerVmOpcode::ComposeNames => {
                    let policy = crate::tokenizer_composite::read_policy(
                        &vm_program.program,
                        &mut pc,
                        &vm_program.diagnostics.invalid_char,
                    )
                    .map_err(RuntimeBridgeError::Resolve)?;
                    crate::tokenizer_composite::compose_names(&mut tokens, &policy);
                }
                TokenizerVmOpcode::NormalizeNumbers => {
                    let (flags, rules) = tokenizer_runtime_utils::read_numeric_rules(
                        &vm_program.program,
                        &mut pc,
                        &vm_program.diagnostics.invalid_char,
                    )
                    .map_err(RuntimeBridgeError::Resolve)?;
                    tokenizer_runtime_utils::normalize_token_numbers(&mut tokens, flags, &rules);
                }
                TokenizerVmOpcode::ReadChar => {
                    current_byte = stream.current_byte();
                }
                TokenizerVmOpcode::Advance => {
                    stream.advance();
                }
                TokenizerVmOpcode::StartLexeme => {
                    lexeme.clear();
                    lexeme_start = stream.cursor();
                    lexeme_end = stream.cursor();
                }
                TokenizerVmOpcode::PushChar => {
                    let Some(byte) = current_byte else {
                        return Err(RuntimeBridgeError::Resolve(format!(
                            "{}: PushChar requires ReadChar at non-EOL",
                            vm_program.diagnostics.invalid_char
                        )));
                    };
                    if lexeme.len() >= max_lexeme_bytes_usize {
                        return Err(RuntimeBridgeError::Resolve(format!(
                            "{}: tokenizer VM lexeme budget exceeded ({}/{})",
                            vm_program.diagnostics.lexeme_limit_exceeded,
                            lexeme.len().saturating_add(1),
                            max_lexeme_bytes
                        )));
                    }
                    lexeme.push(byte);
                    lexeme_end = stream.cursor().saturating_add(1);
                }
                TokenizerVmOpcode::EmitToken => {
                    let token_kind = vm_read_u8(
                        vm_program.program.as_slice(),
                        &mut pc,
                        vm_program.diagnostics.invalid_char.as_str(),
                        "emit token kind",
                    )?;
                    let token = vm_build_token(
                        token_kind,
                        lexeme.as_slice(),
                        request.line_num,
                        lexeme_start,
                        lexeme_end,
                        stream.cursor(),
                    )?;
                    push_token(&mut tokens, token)?;
                }
                TokenizerVmOpcode::SetState => {
                    let state = usize::from(vm_read_u16(
                        vm_program.program.as_slice(),
                        &mut pc,
                        vm_program.diagnostics.invalid_char.as_str(),
                        "state index",
                    )?);
                    let Some(offset) = vm_program.state_entry_offsets.get(state).copied() else {
                        return Err(RuntimeBridgeError::Resolve(format!(
                            "{}: state index {} out of range",
                            vm_program.diagnostics.invalid_char, state
                        )));
                    };
                    pc = vm_offset_to_pc(
                        vm_program.program.as_slice(),
                        offset,
                        vm_program.diagnostics.invalid_char.as_str(),
                        "state entry offset",
                    )?;
                }
                TokenizerVmOpcode::Jump => {
                    let target = vm_read_u32(
                        vm_program.program.as_slice(),
                        &mut pc,
                        vm_program.diagnostics.invalid_char.as_str(),
                        "jump target",
                    )?;
                    pc = vm_offset_to_pc(
                        vm_program.program.as_slice(),
                        target,
                        vm_program.diagnostics.invalid_char.as_str(),
                        "jump target",
                    )?;
                }
                TokenizerVmOpcode::JumpIfEol => {
                    let target = vm_read_u32(
                        vm_program.program.as_slice(),
                        &mut pc,
                        vm_program.diagnostics.invalid_char.as_str(),
                        "conditional jump target",
                    )?;
                    if stream.is_eol() {
                        pc = vm_offset_to_pc(
                            vm_program.program.as_slice(),
                            target,
                            vm_program.diagnostics.invalid_char.as_str(),
                            "conditional jump target",
                        )?;
                    }
                }
                TokenizerVmOpcode::JumpIfByteEq => {
                    let expected = vm_read_u8(
                        vm_program.program.as_slice(),
                        &mut pc,
                        vm_program.diagnostics.invalid_char.as_str(),
                        "expected byte",
                    )?;
                    let target = vm_read_u32(
                        vm_program.program.as_slice(),
                        &mut pc,
                        vm_program.diagnostics.invalid_char.as_str(),
                        "conditional jump target",
                    )?;
                    if current_byte.is_some_and(|byte| byte == expected) {
                        pc = vm_offset_to_pc(
                            vm_program.program.as_slice(),
                            target,
                            vm_program.diagnostics.invalid_char.as_str(),
                            "conditional jump target",
                        )?;
                    }
                }
                TokenizerVmOpcode::JumpIfClass => {
                    let class = vm_read_u8(
                        vm_program.program.as_slice(),
                        &mut pc,
                        vm_program.diagnostics.invalid_char.as_str(),
                        "character class",
                    )?;
                    let target = vm_read_u32(
                        vm_program.program.as_slice(),
                        &mut pc,
                        vm_program.diagnostics.invalid_char.as_str(),
                        "conditional jump target",
                    )?;
                    if vm_char_class_matches(current_byte, class, &request.token_policy) {
                        pc = vm_offset_to_pc(
                            vm_program.program.as_slice(),
                            target,
                            vm_program.diagnostics.invalid_char.as_str(),
                            "conditional jump target",
                        )?;
                    }
                }
                TokenizerVmOpcode::Fail => {
                    let reason = vm_read_u8(
                        vm_program.program.as_slice(),
                        &mut pc,
                        vm_program.diagnostics.invalid_char.as_str(),
                        "failure reason",
                    )?;
                    return Err(RuntimeBridgeError::Resolve(format!(
                        "{}: tokenizer VM failure reason {}",
                        vm_program.diagnostics.invalid_char, reason
                    )));
                }
                TokenizerVmOpcode::EmitDiag => {
                    let slot = vm_read_u8(
                        vm_program.program.as_slice(),
                        &mut pc,
                        vm_program.diagnostics.invalid_char.as_str(),
                        "diagnostic slot",
                    )?;
                    emitted_errors = emitted_errors.saturating_add(1);
                    if emitted_errors > max_errors_per_line {
                        return Err(RuntimeBridgeError::Resolve(format!(
                            "{}: tokenizer VM diagnostic budget exceeded ({}/{})",
                            vm_program.diagnostics.error_limit_exceeded,
                            emitted_errors,
                            max_errors_per_line
                        )));
                    }
                    let code = vm_diag_code_for_slot(&vm_program.diagnostics, slot);
                    return Err(RuntimeBridgeError::Resolve(format!(
                        "{}: tokenizer VM emitted diagnostic slot {}",
                        code, slot
                    )));
                }
                TokenizerVmOpcode::DelegateCore => {
                    return Err(RuntimeBridgeError::Resolve(format!(
                        "{}: tokenizer VM DelegateCore opcode is forbidden in VM tokenizer execution mode",
                        vm_program.diagnostics.invalid_char
                    )));
                }
                TokenizerVmOpcode::ScanCoreToken => {
                    match vm_scan_next_core_token(request, stream.cursor(), &mut core_tokenizer)? {
                        (Some((portable, next_cursor)), _) => {
                            push_token(&mut tokens, portable)?;
                            stream.set_cursor(next_cursor);
                            current_byte = stream.current_byte();
                        }
                        (None, code_end) => {
                            stream.record_code_end(code_end);
                            stream.set_cursor(stream.len());
                            current_byte = None;
                        }
                    }
                }
                TokenizerVmOpcode::ScanIdentifier => {
                    let token = vm_scan_identifier_token(
                        &mut stream,
                        request.line_num,
                        request.token_policy.identifier_continue_class,
                    )?;
                    current_byte = stream.current_byte();
                    push_token(&mut tokens, token)?;
                }
                TokenizerVmOpcode::ScanNumber => {
                    let token = vm_scan_number_token(
                        &mut stream,
                        request.line_num,
                        request.token_policy.number_suffix_binary.as_str(),
                        request.token_policy.number_suffix_octal.as_str(),
                        request.token_policy.number_suffix_decimal.as_str(),
                        request.token_policy.number_suffix_hex.as_str(),
                    )?;
                    current_byte = stream.current_byte();
                    push_token(&mut tokens, token)?;
                }
                TokenizerVmOpcode::ScanString => {
                    let token = vm_scan_string_token(
                        &mut stream,
                        request.line_num,
                        request.token_policy.escape_char,
                    )?;
                    current_byte = stream.current_byte();
                    push_token(&mut tokens, token)?;
                }
                TokenizerVmOpcode::ScanSymbol => {
                    let token = vm_scan_symbol_token(
                        &mut stream,
                        request.line_num,
                        request.token_policy.comment_prefix.as_str(),
                        request.token_policy.identifier_continue_class,
                    )?;
                    current_byte = stream.current_byte();
                    if let Some(token) = token {
                        push_token(&mut tokens, token)?;
                    }
                }
            }
        }

        Ok(PortableTokenizeOutput {
            tokens,
            code_end: stream.code_end(),
        })
    }

    pub fn is_default_dispatch_tokenizer_vm_program(
        &self,
        vm_program: &RuntimeTokenizerVmProgram,
    ) -> bool {
        vm_program.start_state == 0
            && vm_program.state_entry_offsets.as_slice() == [0]
            && vm_program.stream.mode == TokenizerVmStreamMode::LineInputBytes
            && vm_program.program == default_dispatch_tokenizer_vm_program_bytes()
    }

    pub fn tokenize_with_default_dispatch_core(
        &self,
        source_line: &str,
        line_num: u32,
        token_policy: &RuntimeTokenPolicy,
        vm_program: &RuntimeTokenizerVmProgram,
    ) -> Result<Vec<PortableToken>, RuntimeBridgeError> {
        self.tokenize_with_default_dispatch_core_output(
            source_line,
            line_num,
            token_policy,
            vm_program,
        )
        .map(|output| output.tokens)
    }

    pub fn tokenize_with_default_dispatch_core_output(
        &self,
        source_line: &str,
        line_num: u32,
        token_policy: &RuntimeTokenPolicy,
        vm_program: &RuntimeTokenizerVmProgram,
    ) -> Result<PortableTokenizeOutput, RuntimeBridgeError> {
        let bytes = source_line.as_bytes();
        let max_steps_per_line = vm_program
            .limits
            .max_steps_per_line
            .min(self.budget_limits.max_tokenizer_steps_per_line);
        let max_tokens_per_line = vm_program
            .limits
            .max_tokens_per_line
            .min(self.budget_limits.max_tokenizer_tokens_per_line);
        let max_lexeme_bytes = vm_program
            .limits
            .max_lexeme_bytes
            .min(self.budget_limits.max_tokenizer_lexeme_bytes);
        let max_tokens_per_line_usize = usize::try_from(max_tokens_per_line).unwrap_or(usize::MAX);
        let max_lexeme_bytes_usize = usize::try_from(max_lexeme_bytes).unwrap_or(usize::MAX);
        let mut stream = VmTokenizerInputStream::new(bytes, vm_program.stream.mode);
        let token_capacity = max_tokens_per_line_usize.min(stream.len().saturating_add(1));
        let mut tokens = Vec::with_capacity(token_capacity);
        let mut step_count = 0u32;

        let work = ProgramRun::new(
            "tokenizer.fast",
            vm_program.opcode_version,
            &vm_program.program,
        );
        work.event("tokenizer.fast.input_bytes", bytes.len() as u64);
        let mut consume_steps = |count: u32| -> Result<(), RuntimeBridgeError> {
            work.event("tokenizer.fast.logical_budget_steps", u64::from(count));
            for _ in 0..count {
                step_count = step_count.saturating_add(1);
                if step_count > max_steps_per_line {
                    return Err(RuntimeBridgeError::Resolve(format!(
                        "{}: tokenizer VM step budget exceeded ({}/{})",
                        vm_program.diagnostics.step_limit_exceeded, step_count, max_steps_per_line
                    )));
                }
            }
            Ok(())
        };
        let push_token = |tokens: &mut Vec<PortableToken>,
                          token: PortableToken|
         -> Result<(), RuntimeBridgeError> {
            if tokens.len() >= max_tokens_per_line_usize {
                return Err(RuntimeBridgeError::Resolve(format!(
                    "{}: tokenizer VM token budget exceeded ({}/{})",
                    vm_program.diagnostics.token_limit_exceeded,
                    tokens.len().saturating_add(1),
                    max_tokens_per_line
                )));
            }
            let lexeme_len = token.span.col_end.saturating_sub(token.span.col_start);
            if lexeme_len > max_lexeme_bytes_usize {
                return Err(RuntimeBridgeError::Resolve(format!(
                    "{}: tokenizer VM lexeme budget exceeded ({}/{})",
                    vm_program.diagnostics.lexeme_limit_exceeded, lexeme_len, max_lexeme_bytes
                )));
            }
            tokens.push(apply_token_policy_to_token(token, token_policy));
            Ok(())
        };

        loop {
            consume_steps(1)?; // ReadChar
            let current_byte = stream.current_byte();
            consume_steps(1)?; // JumpIfEol
            if stream.is_eol() {
                consume_steps(1)?; // NormalizeNumbers
                let payload = crate::builder::default_numeric_normalization_payload();
                let (flags, rules) = tokenizer_runtime_utils::read_numeric_rules(
                    &payload,
                    &mut 0,
                    &vm_program.diagnostics.invalid_char,
                )
                .map_err(RuntimeBridgeError::Resolve)?;
                tokenizer_runtime_utils::normalize_token_numbers(&mut tokens, flags, &rules);
                consume_steps(1)?; // ComposeNames
                let payload = crate::builder::default_composed_name_payload();
                let policy = crate::tokenizer_composite::read_policy(
                    &payload,
                    &mut 0,
                    &vm_program.diagnostics.invalid_char,
                )
                .map_err(RuntimeBridgeError::Resolve)?;
                crate::tokenizer_composite::compose_names(&mut tokens, &policy);
                consume_steps(1)?; // End
                break;
            }

            consume_steps(1)?; // JumpIfClass whitespace
            if vm_char_class_matches(current_byte, 1, token_policy) {
                consume_steps(1)?; // Advance
                stream.advance();
                consume_steps(1)?; // Jump loop
                continue;
            }

            consume_steps(1)?; // JumpIfByteEq '.'
            if current_byte == Some(b'.') {
                consume_steps(1)?; // ScanSymbol
                if let Some(token) = vm_scan_symbol_token(
                    &mut stream,
                    line_num,
                    token_policy.comment_prefix.as_str(),
                    token_policy.identifier_continue_class,
                )? {
                    push_token(&mut tokens, token)?;
                }
                consume_steps(1)?; // Jump loop
                continue;
            }

            consume_steps(1)?; // JumpIfClass identifier
            if vm_char_class_matches(current_byte, 2, token_policy) {
                consume_steps(1)?; // ScanIdentifier
                let token = vm_scan_identifier_token(
                    &mut stream,
                    line_num,
                    token_policy.identifier_continue_class,
                )?;
                push_token(&mut tokens, token)?;
                consume_steps(1)?; // Jump loop
                continue;
            }

            consume_steps(1)?; // JumpIfClass number
            if vm_char_class_matches(current_byte, 4, token_policy) {
                consume_steps(1)?; // ScanNumber
                let token = vm_scan_number_token(
                    &mut stream,
                    line_num,
                    token_policy.number_suffix_binary.as_str(),
                    token_policy.number_suffix_octal.as_str(),
                    token_policy.number_suffix_decimal.as_str(),
                    token_policy.number_suffix_hex.as_str(),
                )?;
                push_token(&mut tokens, token)?;
                consume_steps(1)?; // Jump loop
                continue;
            }

            consume_steps(1)?; // JumpIfClass string
            if vm_char_class_matches(current_byte, 5, token_policy) {
                consume_steps(1)?; // ScanString
                let token = vm_scan_string_token(&mut stream, line_num, token_policy.escape_char)?;
                push_token(&mut tokens, token)?;
                consume_steps(1)?; // Jump loop
                continue;
            }

            consume_steps(1)?; // ScanSymbol fallback
            if let Some(token) = vm_scan_symbol_token(
                &mut stream,
                line_num,
                token_policy.comment_prefix.as_str(),
                token_policy.identifier_continue_class,
            )? {
                push_token(&mut tokens, token)?;
            }
            consume_steps(1)?; // Jump loop
        }

        Ok(PortableTokenizeOutput {
            tokens,
            code_end: stream.code_end(),
        })
    }

    pub fn parser_contract_for_resolved(
        &self,
        resolved: &ResolvedHierarchy,
    ) -> Option<&RuntimeParserContract> {
        self.lookup_scoped(&self.parser_contracts, resolved)
    }

    pub fn resolve_parser_contract(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
    ) -> Result<Option<RuntimeParserContract>, RuntimeBridgeError> {
        let resolved = self.resolve_pipeline(cpu_id, dialect_override)?;
        Ok(self.parser_contract_for_resolved(&resolved).cloned())
    }

    pub fn validate_parser_contract_for_assembler(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
        estimated_ast_nodes: usize,
    ) -> Result<RuntimeParserContract, RuntimeBridgeError> {
        let resolved = self.resolve_pipeline(cpu_id, dialect_override)?;
        let contract = self
            .parser_contract_for_resolved(&resolved)
            .ok_or_else(|| {
                RuntimeBridgeError::Resolve(format!(
                    "missing VM parser contract for family '{}'",
                    resolved.family_id
                ))
            })?;
        self.ensure_parser_contract_compatible_for_assembler(contract)?;
        let error_code = parser_contract_error_code(contract);
        let parser_token_budget = self.budget_limits.max_parser_tokens_per_line;
        if estimated_ast_nodes > parser_token_budget {
            return Err(RuntimeBridgeError::Diagnostic(
                RuntimeBridgeDiagnostic::new(
                    error_code,
                    format!(
                        "parser token budget exceeded ({} > {})",
                        estimated_ast_nodes, parser_token_budget
                    ),
                    None,
                ),
            ));
        }
        let max_nodes = (contract.max_ast_nodes_per_line as usize)
            .min(self.budget_limits.max_parser_ast_nodes_per_line);
        if estimated_ast_nodes > max_nodes {
            return Err(RuntimeBridgeError::Diagnostic(
                RuntimeBridgeDiagnostic::new(
                    error_code,
                    format!(
                        "parser AST node budget exceeded ({} > {})",
                        estimated_ast_nodes, max_nodes
                    ),
                    None,
                ),
            ));
        }
        Ok(contract.clone())
    }

    pub fn parser_vm_program_for_resolved(
        &self,
        resolved: &ResolvedHierarchy,
    ) -> Option<&RuntimeParserVmProgram> {
        self.lookup_scoped(&self.parser_vm_programs, resolved)
    }

    pub fn resolve_parser_vm_program(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
    ) -> Result<Option<RuntimeParserVmProgram>, RuntimeBridgeError> {
        let resolved = self.resolve_pipeline(cpu_id, dialect_override)?;
        Ok(self.parser_vm_program_for_resolved(&resolved).cloned())
    }

    pub fn enforce_parser_vm_program_budget_for_assembler(
        &self,
        parser_contract: &RuntimeParserContract,
        parser_vm_program: &RuntimeParserVmProgram,
    ) -> Result<(), RuntimeBridgeError> {
        let max_bytes = self.budget_limits.max_parser_vm_program_bytes;
        let actual = parser_vm_program.program.len();
        if actual > max_bytes {
            return Err(RuntimeBridgeError::Diagnostic(
                RuntimeBridgeDiagnostic::new(
                    parser_contract_error_code(parser_contract),
                    format!(
                        "parser VM program byte budget exceeded ({} > {})",
                        actual, max_bytes
                    ),
                    None,
                ),
            ));
        }
        Ok(())
    }

    pub fn expr_contract_for_resolved(
        &self,
        resolved: &ResolvedHierarchy,
    ) -> Option<&RuntimeExprContract> {
        self.lookup_scoped(&self.expr_contracts, resolved)
    }

    pub fn resolve_expr_contract(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
    ) -> Result<Option<RuntimeExprContract>, RuntimeBridgeError> {
        let resolved = self.resolve_pipeline(cpu_id, dialect_override)?;
        Ok(self.expr_contract_for_resolved(&resolved).cloned())
    }

    pub fn expr_parser_contract_for_resolved(
        &self,
        resolved: &ResolvedHierarchy,
    ) -> Option<&RuntimeExprParserContract> {
        self.lookup_scoped(&self.expr_parser_contracts, resolved)
    }

    pub fn resolve_expr_parser_contract(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
    ) -> Result<Option<RuntimeExprParserContract>, RuntimeBridgeError> {
        let resolved = self.resolve_pipeline(cpu_id, dialect_override)?;
        Ok(self.expr_parser_contract_for_resolved(&resolved).cloned())
    }

    pub(crate) fn resolve_expr_settings(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
    ) -> Result<(u16, PortableExprBudgets), RuntimeBridgeError> {
        let resolved = self.resolve_pipeline(cpu_id, dialect_override)?;
        let Some(contract) = self.expr_contract_for_resolved(&resolved) else {
            return Ok((EXPR_VM_OPCODE_VERSION_V1, PortableExprBudgets::default()));
        };
        let budgets = PortableExprBudgets {
            max_program_bytes: contract.max_program_bytes as usize,
            max_stack_depth: contract.max_stack_depth as usize,
            max_symbol_refs: contract.max_symbol_refs as usize,
            max_eval_steps: contract.max_eval_steps as usize,
        };
        Ok((contract.opcode_version, budgets))
    }

    pub fn resolve_expr_budgets(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
    ) -> Result<PortableExprBudgets, RuntimeBridgeError> {
        let (version, budgets) = self.resolve_expr_settings(cpu_id, dialect_override)?;
        if version != EXPR_VM_OPCODE_VERSION_V1 {
            return Err(RuntimeBridgeError::Resolve(format!(
                "unsupported VM expression contract opcode version {version}"
            )));
        }
        Ok(budgets)
    }

    pub fn interned_id(&self, value_lower: &str) -> Option<u32> {
        crate::prepared_event!("package.name_lookup", 1);
        self.interned_ids.get(value_lower).copied()
    }

    pub fn ensure_parser_contract_compatible_for_assembler(
        &self,
        contract: &RuntimeParserContract,
    ) -> Result<(), RuntimeBridgeError> {
        self.ensure_parser_diagnostic_map_compatible_for_assembler(contract)?;
        let error_code = parser_contract_error_code(contract);
        if contract.max_ast_nodes_per_line == 0 {
            return Err(RuntimeBridgeError::Diagnostic(
                RuntimeBridgeDiagnostic::new(
                    error_code,
                    "parser contract max_ast_nodes_per_line must be > 0",
                    None,
                ),
            ));
        }
        if contract.opcode_version != PARSER_VM_OPCODE_VERSION_V1 {
            return Err(RuntimeBridgeError::Diagnostic(
                RuntimeBridgeDiagnostic::new(
                    error_code,
                    format!(
                        "unsupported parser contract opcode version {}",
                        contract.opcode_version
                    ),
                    None,
                ),
            ));
        }
        if !contract
            .grammar_id
            .eq_ignore_ascii_case(PARSER_GRAMMAR_ID_LINE_V1)
        {
            return Err(RuntimeBridgeError::Diagnostic(
                RuntimeBridgeDiagnostic::new(
                    error_code,
                    format!("unsupported parser grammar id '{}'", contract.grammar_id),
                    None,
                ),
            ));
        }
        if !contract
            .ast_schema_id
            .eq_ignore_ascii_case(PARSER_AST_SCHEMA_ID_LINE_V1)
        {
            return Err(RuntimeBridgeError::Diagnostic(
                RuntimeBridgeDiagnostic::new(
                    error_code,
                    format!(
                        "unsupported parser AST schema id '{}'",
                        contract.ast_schema_id
                    ),
                    None,
                ),
            ));
        }
        Ok(())
    }

    fn ensure_parser_diagnostic_map_compatible_for_assembler(
        &self,
        contract: &RuntimeParserContract,
    ) -> Result<(), RuntimeBridgeError> {
        let error_code = parser_contract_error_code(contract);
        for (field_name, value) in [
            (
                "unexpected_token",
                contract.diagnostics.unexpected_token.as_str(),
            ),
            (
                "expected_expression",
                contract.diagnostics.expected_expression.as_str(),
            ),
            (
                "expected_operand",
                contract.diagnostics.expected_operand.as_str(),
            ),
            (
                "invalid_statement",
                contract.diagnostics.invalid_statement.as_str(),
            ),
        ] {
            if value.trim().is_empty() {
                return Err(RuntimeBridgeError::Diagnostic(
                    RuntimeBridgeDiagnostic::new(
                        error_code,
                        format!(
                            "missing parser contract diagnostic mapping for '{}'",
                            field_name
                        ),
                        None,
                    ),
                ));
            }
            self.ensure_diag_code_declared_in_package_catalog(
                error_code,
                "parser contract",
                value,
            )?;
        }
        Ok(())
    }

    pub fn ensure_expr_parser_contract_compatible_for_assembler(
        &self,
        contract: &RuntimeExprParserContract,
    ) -> Result<(), RuntimeBridgeError> {
        let error_code = if contract
            .diagnostics
            .invalid_expression_program
            .trim()
            .is_empty()
        {
            "vm-runtime"
        } else {
            contract.diagnostics.invalid_expression_program.as_str()
        };

        if contract.opcode_version != EXVM_OPCODE_VERSION {
            return Err(RuntimeBridgeError::Resolve(format!(
                "{}: unsupported expression parser contract opcode version {}",
                error_code, contract.opcode_version
            )));
        }

        if contract
            .diagnostics
            .invalid_expression_program
            .trim()
            .is_empty()
        {
            return Err(RuntimeBridgeError::Resolve(format!(
                "{}: missing diagnostics.invalid_expression_program code",
                error_code
            )));
        }

        self.ensure_diag_code_declared_in_package_catalog(
            error_code,
            "expression parser contract diagnostics.invalid_expression_program",
            contract.diagnostics.invalid_expression_program.as_str(),
        )
    }

    pub fn ensure_statement_parser_vm_expr_subcall_contract_for_assembler(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
    ) -> Result<(), RuntimeBridgeError> {
        let resolved = self.resolve_pipeline(cpu_id, dialect_override)?;
        let Some(contract) = self.expr_parser_contract_for_resolved(&resolved) else {
            return Err(RuntimeBridgeError::Diagnostic(
                RuntimeBridgeDiagnostic::new(
                    DIAG_PARSER_OPASM_UNKNOWN_SUBCALL_CONTRACT,
                    "opasm could not resolve an opcore expression parser contract",
                    None,
                ),
            ));
        };
        if contract.opcode_version != EXVM_OPCODE_VERSION {
            return Err(RuntimeBridgeError::Diagnostic(
                RuntimeBridgeDiagnostic::new(
                    DIAG_PARSER_OPASM_SUBCALL_VERSION_MISMATCH,
                    format!(
                        "opasm expression sub-call opcode version mismatch ({} unsupported)",
                        contract.opcode_version
                    ),
                    None,
                ),
            ));
        }
        Ok(())
    }

    pub fn ensure_diag_code_declared_in_package_catalog(
        &self,
        error_code: &str,
        context: &str,
        code: &str,
    ) -> Result<(), RuntimeBridgeError> {
        if self.diag_templates.contains_key(&code.to_ascii_lowercase()) {
            return Ok(());
        }
        Err(RuntimeBridgeError::Diagnostic(
            RuntimeBridgeDiagnostic::new(
                error_code,
                format!(
                    "{} diagnostic code '{}' is not declared in package DIAG catalog",
                    context, code
                ),
                None,
            ),
        ))
    }

    pub fn resolve_tokenizer_vm_parity_checklist(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
    ) -> Result<Option<&'static str>, RuntimeBridgeError> {
        let resolved = self.resolve_pipeline(cpu_id, dialect_override)?;
        Ok(tokenizer_vm_parity_checklist_for_family(
            resolved.family_id.as_str(),
        ))
    }

    pub fn resolve_expr_parser_vm_parity_checklist(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
    ) -> Result<Option<&'static str>, RuntimeBridgeError> {
        let resolved = self.resolve_pipeline(cpu_id, dialect_override)?;
        if family_expr_parser_rollout_policy(resolved.family_id.as_str()).is_none() {
            return Ok(None);
        }
        Ok(expr_parser_vm_parity_checklist_for_family(
            resolved.family_id.as_str(),
        ))
    }

    pub fn resolve_parser_certification_checklists(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
    ) -> Result<RuntimeParserCertificationChecklists, RuntimeBridgeError> {
        let resolved = self.resolve_pipeline(cpu_id, dialect_override)?;
        let checklists = parser_certification_checklists_for_family(resolved.family_id.as_str());
        Ok(RuntimeParserCertificationChecklists {
            expression_parser_checklist: checklists.expression_parser_checklist,
            instruction_parse_encode_checklist: checklists.instruction_parse_encode_checklist,
        })
    }

    pub fn has_declared_diagnostic_code(&self, code: &str) -> bool {
        self.diag_templates.contains_key(&code.to_ascii_lowercase())
    }

    pub fn diag_message(&self, code: &str, fallback: &str, args: &[(&str, &str)]) -> String {
        let Some(template) = self.diag_templates.get(&code.to_ascii_lowercase()) else {
            return fallback.to_string();
        };
        render_diag_template(template, args)
    }

    pub(crate) fn scoped_owner_lookup_order(
        &self,
        resolved: &ResolvedHierarchy,
    ) -> [(u8, Option<u32>); 3] {
        let dialect_id = resolved.dialect_id.to_ascii_lowercase();
        let cpu_id = resolved.cpu_id.to_ascii_lowercase();
        let family_id = resolved.family_id.to_ascii_lowercase();
        [
            (2u8, self.interned_id(&dialect_id)),
            (1u8, self.interned_id(&cpu_id)),
            (0u8, self.interned_id(&family_id)),
        ]
    }

    fn state_program_for_resolved(
        &self,
        resolved: &ResolvedHierarchy,
        program_id: &str,
    ) -> Result<&DecodedStateProgram, StateVmError> {
        let normalized_id = program_id.to_ascii_lowercase();
        let Some(program_id) = self.interned_id(&normalized_id) else {
            return Err(StateVmError::UnknownProgram(normalized_id));
        };
        for (owner_tag, owner_id) in self.scoped_owner_lookup_order(resolved) {
            let Some(owner_id) = owner_id else {
                continue;
            };
            if let Some(program) = self.state_programs.get(&(owner_tag, owner_id, program_id)) {
                return Ok(program);
            }
        }
        Err(StateVmError::UnknownProgram(normalized_id))
    }

    pub fn initial_package_state(
        &self,
        resolved: &ResolvedHierarchy,
        program_id: &str,
        profile: &str,
    ) -> Result<HashMap<String, u32>, StateVmError> {
        state_vm::initial_state(
            self.state_program_for_resolved(resolved, program_id)?,
            profile,
        )
    }

    pub fn initial_unique_package_state(
        &self,
        resolved: &ResolvedHierarchy,
        profile: &str,
    ) -> Result<Option<HashMap<String, u32>>, StateVmError> {
        for (owner_tag, owner_id) in self.scoped_owner_lookup_order(resolved) {
            let Some(owner_id) = owner_id else {
                continue;
            };
            let mut programs = self.state_programs.iter().filter_map(
                |((candidate_tag, candidate_owner, _), program)| {
                    (*candidate_tag == owner_tag && *candidate_owner == owner_id).then_some(program)
                },
            );
            let Some(program) = programs.next() else {
                continue;
            };
            if programs.next().is_some() {
                return Ok(None);
            }
            return state_vm::initial_state(program, profile).map(Some);
        }
        Ok(None)
    }

    pub fn apply_unique_package_state_directive(
        &self,
        resolved: &ResolvedHierarchy,
        profile: &str,
        directive: &str,
        arguments: &[String],
        state: &mut HashMap<String, u32>,
    ) -> Result<Option<PortableStateDirectiveOutcome>, StateVmError> {
        for (owner_tag, owner_id) in self.scoped_owner_lookup_order(resolved) {
            let Some(owner_id) = owner_id else {
                continue;
            };
            let mut programs = self.state_programs.iter().filter_map(
                |((candidate_tag, candidate_owner, _), program)| {
                    (*candidate_tag == owner_tag && *candidate_owner == owner_id).then_some(program)
                },
            );
            let Some(program) = programs.next() else {
                continue;
            };
            if programs.next().is_some() {
                return Ok(None);
            }
            return state_vm::apply_directive(program, profile, directive, arguments, state)
                .map(Some);
        }
        Ok(None)
    }

    pub fn apply_package_state_directive(
        &self,
        resolved: &ResolvedHierarchy,
        program_id: &str,
        profile: &str,
        directive: &str,
        arguments: &[String],
        state: &mut HashMap<String, u32>,
    ) -> Result<PortableStateDirectiveOutcome, StateVmError> {
        state_vm::apply_directive(
            self.state_program_for_resolved(resolved, program_id)?,
            profile,
            directive,
            arguments,
            state,
        )
    }

    pub fn package_capability_allowed(
        &self,
        resolved: &ResolvedHierarchy,
        program_id: &str,
        profile: &str,
        capability: &str,
        state: &HashMap<String, u32>,
    ) -> Result<Option<bool>, StateVmError> {
        state_vm::capability_allowed(
            self.state_program_for_resolved(resolved, program_id)?,
            profile,
            capability,
            state,
        )
    }

    pub fn execute_semantic_program(
        &self,
        resolved: &ResolvedHierarchy,
        program_id: &str,
        operands: &[&[u8]],
    ) -> Result<Vec<u8>, RuntimeBridgeError> {
        let normalized_id = program_id.to_ascii_lowercase();
        let program_id = self.interned_id(&normalized_id).ok_or_else(|| {
            RuntimeBridgeError::Resolve(format!("unknown semantic program '{normalized_id}'"))
        })?;
        for (owner_tag, owner_id) in self.scoped_owner_lookup_order(resolved) {
            let Some(owner_id) = owner_id else {
                continue;
            };
            let Some((kind, program)) = self
                .semantic_programs
                .get(&(owner_tag, owner_id, program_id))
            else {
                continue;
            };
            if *kind != SemanticProgramKind::Fixed {
                return Err(RuntimeBridgeError::Resolve(
                    "semantic program is not a fixed semantic VM program".into(),
                ));
            }
            return Ok(execute_program(program, operands)?);
        }
        Err(RuntimeBridgeError::Resolve(format!(
            "semantic program '{normalized_id}' is not defined for the resolved hierarchy"
        )))
    }

    pub fn execute_encoding_program(
        &self,
        resolved: &ResolvedHierarchy,
        program_id: &str,
        inputs: &[i64],
    ) -> Result<Vec<u8>, RuntimeBridgeError> {
        let normalized_id = program_id.to_ascii_lowercase();
        let program_id = self.interned_id(&normalized_id).ok_or_else(|| {
            RuntimeBridgeError::Resolve(format!("unknown encoding program '{normalized_id}'"))
        })?;
        for (owner_tag, owner_id) in self.scoped_owner_lookup_order(resolved) {
            let Some(owner_id) = owner_id else {
                continue;
            };
            let Some((kind, program)) = self
                .semantic_programs
                .get(&(owner_tag, owner_id, program_id))
            else {
                continue;
            };
            if *kind != SemanticProgramKind::Encoding {
                return Err(RuntimeBridgeError::Resolve(format!(
                    "semantic program '{normalized_id}' is not an encoding VM program"
                )));
            }
            return Ok(execute_encoding_program(
                ENCODING_VM_OPCODE_VERSION_V1,
                program,
                inputs,
            )?);
        }
        Err(RuntimeBridgeError::Resolve(format!(
            "encoding program '{normalized_id}' is not defined for the resolved hierarchy"
        )))
    }

    pub fn execute_structured_encoding_program(
        &self,
        resolved: &ResolvedHierarchy,
        program_id: &str,
        records: &[PortableOperandRecord],
    ) -> Result<Vec<u8>, RuntimeBridgeError> {
        let normalized_id = program_id.to_ascii_lowercase();
        let program_id = self.interned_id(&normalized_id).ok_or_else(|| {
            RuntimeBridgeError::Resolve(format!(
                "unknown structured encoding program '{normalized_id}'"
            ))
        })?;
        for (owner_tag, owner_id) in self.scoped_owner_lookup_order(resolved) {
            let Some(owner_id) = owner_id else {
                continue;
            };
            let Some((kind, program)) = self
                .semantic_programs
                .get(&(owner_tag, owner_id, program_id))
            else {
                continue;
            };
            if *kind != SemanticProgramKind::StructuredEncoding {
                return Err(RuntimeBridgeError::Resolve(format!(
                    "semantic program '{normalized_id}' is not a structured encoding VM program"
                )));
            }
            return Ok(execute_structured_encoding_program(program, records)?);
        }
        Err(RuntimeBridgeError::Resolve(format!(
            "structured encoding program '{normalized_id}' is not defined for the resolved hierarchy"
        )))
    }

    pub fn execute_fixup_program(
        &self,
        resolved: &ResolvedHierarchy,
        program_id: &str,
        inputs: &[PortableFixupInput],
        context: PortableFixupContext,
    ) -> Result<PortableFixupResult, RuntimeBridgeError> {
        let normalized_id = program_id.to_ascii_lowercase();
        let program_id = self.interned_id(&normalized_id).ok_or_else(|| {
            RuntimeBridgeError::Resolve(format!("unknown fixup program '{normalized_id}'"))
        })?;
        for (owner_tag, owner_id) in self.scoped_owner_lookup_order(resolved) {
            let Some(owner_id) = owner_id else {
                continue;
            };
            let Some((kind, program)) = self
                .semantic_programs
                .get(&(owner_tag, owner_id, program_id))
            else {
                continue;
            };
            if *kind != SemanticProgramKind::Fixup {
                return Err(RuntimeBridgeError::Resolve(format!(
                    "semantic program '{normalized_id}' is not a supported fixup VM program"
                )));
            }
            return Ok(execute_fixup_program(program, inputs, context)?);
        }
        Err(RuntimeBridgeError::Resolve(format!(
            "fixup program '{normalized_id}' is not defined for the resolved hierarchy"
        )))
    }

    pub fn execute_branch_program(
        &self,
        resolved: &ResolvedHierarchy,
        program_id: &str,
        scalar_inputs: &[i64],
        target_inputs: &[crate::fixup_vm::PortableDeferredValue],
        request: PortableBranchRequest,
        context: PortableBranchContext,
    ) -> Result<PortableBranchResult, RuntimeBridgeError> {
        let program = self.branch_program(resolved, program_id)?;
        Ok(execute_branch_program(
            program,
            scalar_inputs,
            target_inputs,
            request,
            context,
        )?)
    }

    pub(crate) fn branch_program(
        &self,
        resolved: &ResolvedHierarchy,
        program_id: &str,
    ) -> Result<&[u8], RuntimeBridgeError> {
        let normalized_id = program_id.to_ascii_lowercase();
        let program_id = self.interned_id(&normalized_id).ok_or_else(|| {
            RuntimeBridgeError::Resolve(format!("unknown branch program '{normalized_id}'"))
        })?;
        for (owner_tag, owner_id) in self.scoped_owner_lookup_order(resolved) {
            let Some(owner_id) = owner_id else {
                continue;
            };
            let Some((kind, program)) = self
                .semantic_programs
                .get(&(owner_tag, owner_id, program_id))
            else {
                continue;
            };
            if *kind != SemanticProgramKind::Branch {
                return Err(RuntimeBridgeError::Resolve(format!(
                    "semantic program '{normalized_id}' is not a branch VM program"
                )));
            }
            return Ok(program);
        }
        Err(RuntimeBridgeError::Resolve(format!(
            "branch program '{normalized_id}' is not defined for the resolved hierarchy"
        )))
    }

    pub fn execute_value_program(
        &self,
        resolved: &ResolvedHierarchy,
        program_id: &str,
        inputs: &[i64],
    ) -> Result<i64, RuntimeBridgeError> {
        let normalized_id = program_id.to_ascii_lowercase();
        let program_id = self.interned_id(&normalized_id).ok_or_else(|| {
            RuntimeBridgeError::Resolve(format!("unknown value program '{normalized_id}'"))
        })?;
        for (owner_tag, owner_id) in self.scoped_owner_lookup_order(resolved) {
            let Some(owner_id) = owner_id else {
                continue;
            };
            let Some((opcode_version, program)) =
                self.value_programs.get(&(owner_tag, owner_id, program_id))
            else {
                continue;
            };
            if *opcode_version != VALUE_VM_OPCODE_VERSION_V1 {
                return Err(RuntimeBridgeError::Resolve(format!(
                    "unsupported value VM opcode version {opcode_version}"
                )));
            }
            return Ok(execute_value_program_bytes(
                *opcode_version,
                program,
                inputs,
            )?);
        }
        Err(RuntimeBridgeError::Resolve(format!(
            "value program '{normalized_id}' is not defined for the resolved hierarchy"
        )))
    }

    pub fn execute_operand_record_program(
        &self,
        resolved: &ResolvedHierarchy,
        program_id: &str,
        registers: &[PortableRegisterRef],
        values: &[i64],
    ) -> Result<PortableOperandRecord, RuntimeBridgeError> {
        self.execute_operand_record_program_with_records(
            resolved,
            program_id,
            registers,
            values,
            &[],
        )
    }

    pub fn execute_operand_record_program_with_records(
        &self,
        resolved: &ResolvedHierarchy,
        program_id: &str,
        registers: &[PortableRegisterRef],
        values: &[i64],
        records: &[PortableOperandRecord],
    ) -> Result<PortableOperandRecord, RuntimeBridgeError> {
        let normalized_id = program_id.to_ascii_lowercase();
        let program_id = self.interned_id(&normalized_id).ok_or_else(|| {
            RuntimeBridgeError::Resolve(format!("unknown operand-record program '{normalized_id}'"))
        })?;
        for (owner_tag, owner_id) in self.scoped_owner_lookup_order(resolved) {
            let Some(owner_id) = owner_id else { continue };
            let Some((schema_version, program)) = self
                .operand_record_programs
                .get(&(owner_tag, owner_id, program_id))
            else {
                continue;
            };
            return Ok(execute_operand_record_program_bytes(
                *schema_version,
                program,
                registers,
                values,
                records,
            )?);
        }
        Err(RuntimeBridgeError::Resolve(format!(
            "operand-record program '{normalized_id}' is not defined for the resolved hierarchy"
        )))
    }

    fn lookup_scoped<'a, T>(
        &self,
        map: &'a HashMap<(u8, u32), T>,
        resolved: &ResolvedHierarchy,
    ) -> Option<&'a T> {
        for (owner_tag, owner_id) in self.scoped_owner_lookup_order(resolved) {
            let Some(owner_id) = owner_id else {
                continue;
            };
            if let Some(value) = map.get(&(owner_tag, owner_id)) {
                return Some(value);
            }
        }
        None
    }
}

#[derive(Debug, Default)]
struct LowercaseIdInterner {
    ids: HashMap<String, u32>,
}

impl LowercaseIdInterner {
    fn intern(&mut self, value: &str) -> u32 {
        let key = value.to_ascii_lowercase();
        if let Some(id) = self.ids.get(&key) {
            return *id;
        }
        let next = self.ids.len();
        let Ok(id) = u32::try_from(next) else {
            return u32::MAX;
        };
        self.ids.insert(key, id);
        id
    }

    fn into_ids(self) -> HashMap<String, u32> {
        self.ids
    }
}

fn owner_key_parts(owner: &ScopedOwner) -> (u8, String) {
    owner.key_parts_lowercase()
}

fn contains_form(map: &HashMap<String, HashSet<String>>, owner_id: &str, mnemonic: &str) -> bool {
    map.get(&owner_id.to_ascii_lowercase())
        .is_some_and(|forms| forms.contains(mnemonic))
}

fn collect_scoped_registers(registers: Vec<ScopedRegisterDescriptor>) -> ScopedSymbolMaps {
    let mut family_registers = HashMap::new();
    let mut cpu_registers = HashMap::new();
    let mut dialect_registers = HashMap::new();
    for register in registers {
        let name = register.id.to_ascii_lowercase();
        match register.owner {
            ScopedOwner::Family(owner) => {
                family_registers
                    .entry(owner.to_ascii_lowercase())
                    .or_insert_with(HashSet::new)
                    .insert(name);
            }
            ScopedOwner::Cpu(owner) => {
                cpu_registers
                    .entry(owner.to_ascii_lowercase())
                    .or_insert_with(HashSet::new)
                    .insert(name);
            }
            ScopedOwner::Dialect(owner) => {
                dialect_registers
                    .entry(owner.to_ascii_lowercase())
                    .or_insert_with(HashSet::new)
                    .insert(name);
            }
        }
    }
    (family_registers, cpu_registers, dialect_registers)
}

fn extend_scoped_symbols(symbols: &mut HashSet<String>, map: &ScopedSymbolMap, owner_id: &str) {
    if let Some(scoped) = map.get(&owner_id.to_ascii_lowercase()) {
        symbols.extend(scoped.iter().cloned());
    }
}

fn tokenizer_vm_parity_checklist_for_family(family_id: &str) -> Option<&'static str> {
    match family_id.to_ascii_lowercase().as_str() {
        "mos6502" => Some("Phase 6 tokenizer VM parity matrix (full corpus)"),
        "intel8080" => Some("Phase 6 tokenizer VM parity matrix (full corpus)"),
        "motorola6800" => Some("Phase 6 tokenizer VM parity matrix (full corpus)"),
        "motorola68000" => Some(
            "Phase 6 tokenizer VM parity matrix (staged Rust corpus + opt-in native family corpus)",
        ),
        _ => None,
    }
}

fn expr_parser_vm_parity_checklist_for_family(family_id: &str) -> Option<&'static str> {
    match family_id.to_ascii_lowercase().as_str() {
        "mos6502" => {
            Some("Phase 8 expression parser VM parity corpus and deterministic diff gates")
        }
        "intel8080" => {
            Some("Phase 8 expression parser VM parity corpus and deterministic diff gates")
        }
        "motorola6800" => {
            Some("Phase 8 expression parser VM parity corpus and deterministic diff gates")
        }
        "motorola68000" => {
            Some("Phase 8 expression parser VM parity corpus and deterministic diff gates for staged motorola68000 support")
        }
        _ => None,
    }
}

fn parser_contract_error_code(contract: &RuntimeParserContract) -> &str {
    let code = contract.diagnostics.invalid_statement.trim();
    if code.is_empty() {
        "vm-runtime"
    } else {
        code
    }
}

fn render_diag_template(template: &str, args: &[(&str, &str)]) -> String {
    let mut rendered = template.to_string();
    for (key, value) in args {
        rendered = rendered.replace(&format!("{{{}}}", key), value);
    }
    rendered
}

fn tokenizer_vm_error_code(program: &RuntimeTokenizerVmProgram) -> &str {
    tokenizer_runtime_utils::tokenizer_vm_error_code(program.diagnostics.invalid_char.as_str())
}

#[allow(dead_code)]
fn vm_diag_code_for_slot(diagnostics: &TokenizerVmDiagnosticMap, slot: u8) -> &str {
    let mapped = TokenizerDiagCodes {
        invalid_char: diagnostics.invalid_char.as_str(),
        unterminated_string: diagnostics.unterminated_string.as_str(),
        step_limit_exceeded: diagnostics.step_limit_exceeded.as_str(),
        token_limit_exceeded: diagnostics.token_limit_exceeded.as_str(),
        lexeme_limit_exceeded: diagnostics.lexeme_limit_exceeded.as_str(),
        error_limit_exceeded: diagnostics.error_limit_exceeded.as_str(),
    };
    tokenizer_runtime_utils::vm_diag_code_for_slot(&mapped, slot)
}

fn vm_read_u8(
    program: &[u8],
    pc: &mut usize,
    diag_code: &str,
    context: &str,
) -> Result<u8, RuntimeBridgeError> {
    tokenizer_runtime_utils::vm_read_u8(program, pc, diag_code, context)
        .map_err(RuntimeBridgeError::Resolve)
}

fn vm_read_u16(
    program: &[u8],
    pc: &mut usize,
    diag_code: &str,
    context: &str,
) -> Result<u16, RuntimeBridgeError> {
    tokenizer_runtime_utils::vm_read_u16(program, pc, diag_code, context)
        .map_err(RuntimeBridgeError::Resolve)
}

fn vm_read_u32(
    program: &[u8],
    pc: &mut usize,
    diag_code: &str,
    context: &str,
) -> Result<u32, RuntimeBridgeError> {
    tokenizer_runtime_utils::vm_read_u32(program, pc, diag_code, context)
        .map_err(RuntimeBridgeError::Resolve)
}

fn vm_offset_to_pc(
    program: &[u8],
    offset: u32,
    diag_code: &str,
    context: &str,
) -> Result<usize, RuntimeBridgeError> {
    tokenizer_runtime_utils::vm_offset_to_pc(program, offset, diag_code, context)
        .map_err(RuntimeBridgeError::Resolve)
}

fn vm_scan_next_core_token<'a>(
    request: &PortableTokenizeRequest<'a>,
    cursor: usize,
    tokenizer: &mut Option<Tokenizer<'a>>,
) -> Result<(Option<(PortableToken, usize)>, usize), RuntimeBridgeError> {
    tokenizer_runtime_utils::vm_scan_next_core_token_with_end(
        request.source_line,
        request.line_num,
        cursor,
        tokenizer,
    )
    .map_err(RuntimeBridgeError::Resolve)
}

fn vm_char_class_matches(byte: Option<u8>, class: u8, policy: &RuntimeTokenPolicy) -> bool {
    tokenizer_runtime_utils::vm_char_class_matches(
        byte,
        class,
        policy.identifier_start_class,
        policy.identifier_continue_class,
        policy.quote_chars.as_str(),
        policy.punctuation_chars.as_str(),
        policy.operator_chars.as_str(),
    )
}

fn vm_build_token(
    kind_code: u8,
    lexeme: &[u8],
    line_num: u32,
    lexeme_start: usize,
    lexeme_end: usize,
    cursor: usize,
) -> Result<PortableToken, RuntimeBridgeError> {
    tokenizer_runtime_utils::vm_build_token(
        kind_code,
        lexeme,
        line_num,
        lexeme_start,
        lexeme_end,
        cursor,
    )
    .map_err(RuntimeBridgeError::Resolve)
}

fn vm_scan_identifier_token(
    stream: &mut VmTokenizerInputStream<'_>,
    line_num: u32,
    identifier_continue_class: u32,
) -> Result<PortableToken, RuntimeBridgeError> {
    tokenizer_runtime_utils::vm_scan_identifier_token(stream, line_num, identifier_continue_class)
        .map_err(RuntimeBridgeError::Resolve)
}

fn vm_scan_number_token(
    stream: &mut VmTokenizerInputStream<'_>,
    line_num: u32,
    number_suffix_binary: &str,
    number_suffix_octal: &str,
    number_suffix_decimal: &str,
    number_suffix_hex: &str,
) -> Result<PortableToken, RuntimeBridgeError> {
    tokenizer_runtime_utils::vm_scan_number_token(
        stream,
        line_num,
        number_suffix_binary,
        number_suffix_octal,
        number_suffix_decimal,
        number_suffix_hex,
    )
    .map_err(RuntimeBridgeError::Resolve)
}

fn vm_scan_string_token(
    stream: &mut VmTokenizerInputStream<'_>,
    line_num: u32,
    escape_char: Option<char>,
) -> Result<PortableToken, RuntimeBridgeError> {
    tokenizer_runtime_utils::vm_scan_string_token(stream, line_num, escape_char)
        .map_err(RuntimeBridgeError::Resolve)
}

fn vm_scan_symbol_token(
    stream: &mut VmTokenizerInputStream<'_>,
    line_num: u32,
    comment_prefix: &str,
    identifier_continue_class: u32,
) -> Result<Option<PortableToken>, RuntimeBridgeError> {
    tokenizer_runtime_utils::vm_scan_symbol_token(
        stream,
        line_num,
        comment_prefix,
        identifier_continue_class,
    )
    .map_err(RuntimeBridgeError::Resolve)
}

fn apply_token_policy_to_token(token: PortableToken, policy: &RuntimeTokenPolicy) -> PortableToken {
    let mapped = match policy.case_rule {
        TokenCaseRule::Preserve => AsciiCaseRule::Preserve,
        TokenCaseRule::AsciiLower => AsciiCaseRule::AsciiLower,
        TokenCaseRule::AsciiUpper => AsciiCaseRule::AsciiUpper,
    };
    tokenizer_runtime_utils::apply_token_case_rule(token, mapped)
}

fn default_dispatch_tokenizer_vm_program_bytes() -> Vec<u8> {
    crate::builder::shared_tokenizer_vm_program_bytes()
}

#[cfg(test)]
mod numeric_vm_tests {
    use super::*;
    use crate::portable_contract::{PortableNormalizedNumber, PortableTokenKind};
    use crate::runtime_portable_types::PortableTokenizerByteStream;

    #[test]
    fn composed_names_are_explicit_recipes_and_policy_selected() {
        use crate::portable_contract::PortableComposedName;
        let model = RuntimeModelCore::from_registry(&ModuleRegistry::new()).unwrap();
        let policy = RuntimeTokenPolicy {
            identifier_start_class: (1 << 0) | (1 << 2),
            identifier_continue_class: (1 << 6) - 1,
            ..RuntimeTokenPolicy::default()
        };
        let mut program = RuntimeTokenizerVmProgram {
            opcode_version: TOKENIZER_VM_OPCODE_VERSION_V1,
            start_state: 0,
            state_entry_offsets: vec![0],
            stream: Default::default(),
            limits: Default::default(),
            diagnostics: Default::default(),
            program: default_dispatch_tokenizer_vm_program_bytes(),
        };
        for (source, expected) in [
            (
                "@1tail",
                Some(PortableComposedName::Recipe {
                    consumed_tokens: 2,
                    packed_payload: vec![0, 2, 1, 0, 4, b't', b'a', b'i', b'l'],
                }),
            ),
            (
                "name@1",
                Some(PortableComposedName::Recipe {
                    consumed_tokens: 1,
                    packed_payload: vec![0, 2, 0, 4, b'n', b'a', b'm', b'e', 1],
                }),
            ),
            (
                "name@1tail@2",
                Some(PortableComposedName::Recipe {
                    consumed_tokens: 1,
                    packed_payload: vec![
                        0, 4, 0, 4, b'n', b'a', b'm', b'e', 1, 0, 4, b't', b'a', b'i', b'l', 2,
                    ],
                }),
            ),
            ("@1", None),
            ("@0tail", Some(PortableComposedName::Invalid)),
            ("name@1@", Some(PortableComposedName::Invalid)),
            ("name@", None),
            ("name@word", None),
            ("@1 tail", None),
        ] {
            let request = PortableTokenizeRequest {
                family_id: "",
                cpu_id: "",
                dialect_id: "",
                source_line: source,
                source_stream: PortableTokenizerByteStream::from_source_line(source),
                line_num: 1,
                token_policy: policy.clone(),
            };
            let tokens = model
                .tokenize_with_prevalidated_vm_core(&request, &program)
                .unwrap();
            assert_eq!(tokens[0].composed_name, expected, "{source}");
            assert_eq!(
                tokens,
                model
                    .tokenize_with_default_dispatch_core(source, 1, &policy, &program)
                    .unwrap(),
                "{source}"
            );
        }
        let tail =
            program.program.len() - crate::builder::default_composed_name_payload().len() - 2;
        program.program.truncate(tail);
        program.program.extend([
            TokenizerVmOpcode::ComposeNames as u8,
            b'@',
            2,
            3,
            1,
            b'a',
            TokenizerVmOpcode::End as u8,
        ]);
        for (source, valid) in [("@2a", true), ("@1a", false), ("@2b", false)] {
            let request = PortableTokenizeRequest {
                family_id: "",
                cpu_id: "",
                dialect_id: "",
                source_line: source,
                source_stream: PortableTokenizerByteStream::from_source_line(source),
                line_num: 1,
                token_policy: policy.clone(),
            };
            let tokens = model
                .tokenize_with_prevalidated_vm_core(&request, &program)
                .unwrap();
            assert_eq!(
                matches!(
                    tokens[0].composed_name,
                    Some(PortableComposedName::Recipe { .. })
                ),
                valid,
                "{source}"
            );
        }
        let tail = program.program.len() - 7;
        program.program.truncate(tail);
        program.program.extend([
            TokenizerVmOpcode::ComposeNames as u8,
            b'$',
            1,
            9,
            1,
            b'a',
            TokenizerVmOpcode::End as u8,
        ]);
        for (source, expected) in [
            (
                "foo.bar$2a",
                Some(PortableComposedName::Recipe {
                    consumed_tokens: 1,
                    packed_payload: vec![
                        0, 3, 0, 7, b'f', b'o', b'o', b'.', b'b', b'a', b'r', 2, 0, 1, b'a',
                    ],
                }),
            ),
            ("@2a", None),
            ("foo$2b", Some(PortableComposedName::Invalid)),
        ] {
            let request = PortableTokenizeRequest {
                family_id: "",
                cpu_id: "",
                dialect_id: "",
                source_line: source,
                source_stream: PortableTokenizerByteStream::from_source_line(source),
                line_num: 1,
                token_policy: policy.clone(),
            };
            let tokens = model
                .tokenize_with_prevalidated_vm_core(&request, &program)
                .unwrap();
            assert_eq!(tokens[0].composed_name, expected, "{source}");
        }
    }

    #[test]
    fn numeric_package_rules_select_radix_markers_and_case_policy() {
        let model = RuntimeModelCore::from_registry(&ModuleRegistry::new()).unwrap();
        for (source, marker, flags, expected) in [
            ("12!", b'!', 0, PortableNormalizedNumber::Value(5)),
            ("12Z", b'z', 0, PortableNormalizedNumber::Invalid),
            ("12Z", b'z', 2, PortableNormalizedNumber::Value(5)),
        ] {
            let mut bytes = vec![TokenizerVmOpcode::StartLexeme as u8];
            for _ in source.bytes() {
                bytes.extend_from_slice(&[
                    TokenizerVmOpcode::ReadChar as u8,
                    TokenizerVmOpcode::PushChar as u8,
                    TokenizerVmOpcode::Advance as u8,
                ]);
            }
            bytes.extend_from_slice(&[
                TokenizerVmOpcode::EmitToken as u8,
                2,
                TokenizerVmOpcode::NormalizeNumbers as u8,
                flags,
                2,
                0,
                1,
                3,
                1,
                marker,
                0,
                0,
                10,
                1,
                TokenizerVmOpcode::End as u8,
            ]);
            let program = RuntimeTokenizerVmProgram {
                opcode_version: TOKENIZER_VM_OPCODE_VERSION_V1,
                start_state: 0,
                state_entry_offsets: vec![0],
                stream: Default::default(),
                limits: Default::default(),
                diagnostics: Default::default(),
                program: bytes,
            };
            let request = PortableTokenizeRequest {
                family_id: "",
                cpu_id: "",
                dialect_id: "",
                source_line: source,
                source_stream: PortableTokenizerByteStream::from_source_line(source),
                line_num: 1,
                token_policy: RuntimeTokenPolicy::default(),
            };
            let tokens = model
                .tokenize_with_prevalidated_vm_core(&request, &program)
                .unwrap();
            assert!(
                matches!(&tokens[0].kind, PortableTokenKind::Number { normalized: Some(value), text, base: 10 } if *value == expected && text == source)
            );
        }
    }

    #[test]
    fn numeric_opcode_is_explicit_and_fast_dispatch_matches_generic() {
        let model = RuntimeModelCore::from_registry(&ModuleRegistry::new()).unwrap();
        let policy = RuntimeTokenPolicy::default();
        let mut program = RuntimeTokenizerVmProgram {
            opcode_version: TOKENIZER_VM_OPCODE_VERSION_V1,
            start_state: 0,
            state_entry_offsets: vec![0],
            stream: Default::default(),
            limits: Default::default(),
            diagnostics: Default::default(),
            program: default_dispatch_tokenizer_vm_program_bytes(),
        };
        for source in [
            "",
            "18446744073709551615 18446744073709551616 $FF 9B 0B8H",
            "@1suffix 12z",
            "0_x_FF 12_h_",
            "0b1b 0b9b 0B8H",
        ] {
            let request = PortableTokenizeRequest {
                family_id: "",
                cpu_id: "",
                dialect_id: "",
                source_line: source,
                source_stream: PortableTokenizerByteStream::from_source_line(source),
                line_num: 1,
                token_policy: policy.clone(),
            };
            let generic = model
                .tokenize_with_prevalidated_vm_core(&request, &program)
                .unwrap();
            let fast = model
                .tokenize_with_default_dispatch_core(source, 1, &policy, &program)
                .unwrap();
            assert_eq!(generic, fast, "{source}");
        }
        let tail = program.program.len()
            - crate::builder::default_numeric_normalization_payload().len()
            - crate::builder::default_composed_name_payload().len()
            - 3;
        program.program.truncate(tail);
        program.program.push(TokenizerVmOpcode::End as u8);
        let request = PortableTokenizeRequest {
            family_id: "",
            cpu_id: "",
            dialect_id: "",
            source_line: "42",
            source_stream: PortableTokenizerByteStream::from_source_line("42"),
            line_num: 1,
            token_policy: policy,
        };
        let raw = model
            .tokenize_with_prevalidated_vm_core(&request, &program)
            .unwrap();
        assert!(matches!(
            raw[0].kind,
            PortableTokenKind::Number {
                normalized: None,
                ..
            }
        ));
        program.program = default_dispatch_tokenizer_vm_program_bytes();
        let normalized = model
            .tokenize_with_prevalidated_vm_core(&request, &program)
            .unwrap();
        assert!(matches!(
            normalized[0].kind,
            PortableTokenKind::Number {
                normalized: Some(PortableNormalizedNumber::Value(42)),
                ..
            }
        ));
        for steps in 1..=5 {
            program.limits.max_steps_per_line = steps;
            let empty = PortableTokenizeRequest {
                source_line: "",
                source_stream: PortableTokenizerByteStream::from_source_line(""),
                ..request.clone()
            };
            assert_eq!(
                model
                    .tokenize_with_prevalidated_vm_core(&empty, &program)
                    .is_ok(),
                model
                    .tokenize_with_default_dispatch_core("", 1, &empty.token_policy, &program)
                    .is_ok()
            );
        }
    }
}
