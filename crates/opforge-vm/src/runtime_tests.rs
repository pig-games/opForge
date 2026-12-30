use package::SemanticProgramKind;
mod indexed_package;
mod operand_routing;
mod prepared_encoding;
mod target_callback_audit;
mod tokenizer_fast_equivalence;

use crate::branch_vm::{BranchVmError, PortableBranchContext, PortableBranchRequest};
use crate::builder::{
    build_hierarchy_chunks_from_registry, build_hierarchy_package_from_registry,
    FAMILY_RUNTIME_PACKAGE_MAX_BYTES,
};
use crate::bytecode::{OP_EMIT_OPERAND, OP_EMIT_U8, OP_END};
use crate::execution_model::{
    apply_token_policy_to_token, FamilyExprResolver, HierarchyExecutionModel,
    CORE_EXPR_PARSER_FAILPOINT,
};
use crate::exvm_runtime::{run_exvm_expression_parser_program_with_backend, ExvmRuntimeBackend};
use crate::fixup_vm::{
    FixupVmError, PortableDeferredValue, PortableFixupContext, PortableFixupInput,
    PortableOutputFixupKind,
};
use crate::hierarchy::{
    CpuDescriptor, CpuExecutionProperties, DialectDescriptor, FamilyDescriptor, HierarchyError,
    HierarchyPackage, ResolvedHierarchy, ScopedOwner,
};
use crate::intel8080_vm::{mode_key_for_instruction_entry, mode_key_for_z80_ld_indirect};
use crate::native6502::{
    Native6502ControlBlockV1, Native6502Harness, Native6502HarnessOutput, Native6502HarnessRequest,
    NATIVE_6502_STATUS_OK_V1, NATIVE_6502_STATUS_RUNTIME_ERROR_V1,
};
use crate::native6502_abi::*;
use crate::native_prvm::{
    NativePrvmBridgeError, NativePrvmExprRequest, NativePrvmHostExpressionBridge,
    NativePrvmHostExpressionEvaluation, NATIVE_PRVM_EXPR_RESULT_SLOT_SIZE,
    NATIVE_PRVM_EXPR_SLOT_READY,
};
use crate::operand_record_vm::{
    OperandRecordVmError, PortableAddressBase, PortableAddressIndex, PortableAddressUpdate,
    PortableFieldSelector, PortableMemoryIndirection, PortableOperandRecord, PortableRegisterRef,
    PortableSizedValue,
};
use crate::portable_contract::*;
use crate::rollout::{family_runtime_mode, FamilyRuntimeMode};
use crate::runtime_bridge::{HierarchyRuntimeBridge, HierarchyRuntimeBridgeError};
use crate::runtime_error::RuntimeBridgeError;
use crate::runtime_model_types::*;
use crate::runtime_portable_types::*;
use crate::selector_vm::PortableSelectorOutcome;
use crate::state_vm::{PortableStateDirectiveOutcome, StateVmError};
use crate::structured_encoding_vm::StructuredEncodingVmError;
use crate::vm_opasm::{build_bin_output_payload, build_hex_output_payload};
use crate::vm_opasm_parse::tokenize_parser_tokens_with_model;
use crate::vm_opcore::{
    compile_expression_tokens_to_portable_program_with_opcode_versions,
    evaluate_expression_for_assembler, expression_has_unstable_symbols_for_assembler,
    run_exvm_expression_parser_program, ExvmExecutionBudgets,
};
use families::{
    intel8080::{
        candidate_from_resolved_operands as intel8080_candidate_from_resolved,
        ld_indirect_candidate as intel8080_ld_indirect_candidate,
        package_programs as intel8080_package_programs, Operand as IntelOperand,
    },
    m65816::state,
    m6800::{
        package_programs as m6800_package_programs, M6800FamilyHandler, Operand as M6800Operand,
    },
    m68020::M68020CpuHandler,
    m68080::package_programs as m68080_record_programs,
    m68k::{
        operand::{AbsoluteSize, BitFieldSelector, RegisterListRegister},
        package_programs as m68k_value_programs, state as m68k_state, M68KFamilyHandler,
        Operand as M68KOperand,
    },
    mos6502::{
        module::{M6502CpuModule, MOS6502FamilyModule, MOS6502Operands},
        package_programs as mos6502_value_programs, MOS6502FamilyHandler, Operand,
    },
    register_intel8080_family_stack, register_mos6502_family_stack,
    register_motorola68000_family_stack, register_motorola6800_family_stack, BUILTIN_FAMILY_STACKS,
};
use opcore::expr_vm::compile_core_expr_to_portable_program;
use opcore::expr_vm::set_legacy_expr_compiler_failpoint_for_tests;
use opcore::parser::{
    AssignOp, BinaryOp, Expr, Label, LineAst, ParseError, SignatureAtom, StatementSignature,
    UnaryOp, UseItem, UseParam,
};
use opcore::tokenizer::{ConditionalKind, Span, Token, TokenKind, Tokenizer};
use package::{
    compile_branch_program, compile_encoding_program, compile_fixed_semantic_program,
    compile_fixup_program, compile_selector_program, compile_structured_encoding_program,
    default_token_policy_lexical_defaults, encode_hierarchy_chunks_from_chunks,
    token_identifier_class, BranchCandidateSpec, BranchProgramSpec, DiagnosticDescriptor,
    EncodingEndian, EncodingFieldSpec, EncodingStep, ExprContractDescriptor, ExprDiagnosticMap,
    ExprParserContractDescriptor, ExprParserDiagnosticMap, FixupBase, FixupEncodingStep,
    FixupRange, HierarchyChunks, ParserContractDescriptor, ParserDiagnosticMap, ParserVmOpcode,
    ParserVmProgramDescriptor, PortableRelocationKind, RegisterClassProjection,
    SelectorProgramDescriptor, SelectorProgramMatcher, SelectorProgramOutcome,
    SemanticProgramDescriptor, StructuredEncodingStep, TokenCaseRule, TokenPolicyDescriptor,
    TokenizerVmDiagnosticMap, TokenizerVmLimits, TokenizerVmOpcode, TokenizerVmProgramDescriptor,
    TokenizerVmStreamDescriptor, UnresolvedValuePolicy, VmProgramDescriptor,
    DIAG_EXPR_BUDGET_EXCEEDED, DIAG_EXPR_EVAL_FAILURE, DIAG_EXPR_INVALID_OPCODE,
    DIAG_EXPR_INVALID_PROGRAM, DIAG_EXPR_STACK_DEPTH_EXCEEDED, DIAG_EXPR_STACK_UNDERFLOW,
    DIAG_EXPR_UNKNOWN_SYMBOL, DIAG_EXPR_UNSUPPORTED_FEATURE, DIAG_OPTHREAD_MISSING_VM_PROGRAM,
    DIAG_PARSER_OPASM_SUBCALL_VERSION_MISMATCH, DIAG_PARSER_OPASM_UNKNOWN_SUBCALL_CONTRACT,
    EXPR_VM_OPCODE_VERSION_V1, EXVM_OPCODE_VERSION, PARSER_VM_OPCODE_VERSION_V1,
    TOKENIZER_VM_OPCODE_VERSION_V1,
};
use registry::cpu::{CpuFamily, CpuType};
use registry::family::{AssemblerContext, CpuHandler, EncodeResult, FamilyHandler};
use registry::registry::{
    CpuModule, FamilyOperandSet, ModuleRegistry, OperandSet, VmEncodeCandidate,
};
use registry::syntax::register_checker_none;
use std::collections::HashMap;
use std::fs;
use std::path::{Path, PathBuf};
use types::asm_value::{AsmValue, StructDef, StructField};
use types::image::ImageStore;
use types::line_ast::{ConditionalAst, PackAst, PlaceAst, UseAst};
use types::symbol::{SymbolTable, SymbolVisibility};

const VM_TOKEN_KIND_IDENTIFIER: u8 = 0;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct TokenizerVmCertification {
    family_id: &'static str,
    parity_checklist: &'static str,
}

const TOKENIZER_VM_CERTIFICATIONS: &[TokenizerVmCertification] = &[
    TokenizerVmCertification {
        family_id: "mos6502",
        parity_checklist: "Phase 5 tokenizer parity corpus and deterministic fuzz gates",
    },
    TokenizerVmCertification {
        family_id: "intel8080",
        parity_checklist: "Phase 5 tokenizer parity corpus and deterministic fuzz gates",
    },
    TokenizerVmCertification {
        family_id: "motorola6800",
        parity_checklist: "Phase 5 tokenizer parity corpus and deterministic fuzz gates",
    },
];

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct ExprParserVmCertification {
    family_id: &'static str,
    parity_checklist: &'static str,
}

const EXPR_PARSER_VM_CERTIFICATIONS: &[ExprParserVmCertification] = &[
    ExprParserVmCertification {
        family_id: "mos6502",
        parity_checklist: "Phase 8 expression parser VM parity corpus and deterministic diff gates",
    },
    ExprParserVmCertification {
        family_id: "intel8080",
        parity_checklist: "Phase 8 expression parser VM parity corpus and deterministic diff gates",
    },
    ExprParserVmCertification {
        family_id: "motorola6800",
        parity_checklist: "Phase 8 expression parser VM parity corpus and deterministic diff gates",
    },
];

fn tokenizer_vm_parity_checklist_for_family(family_id: &str) -> Option<&'static str> {
    TOKENIZER_VM_CERTIFICATIONS
        .iter()
        .find(|entry| entry.family_id.eq_ignore_ascii_case(family_id))
        .map(|entry| entry.parity_checklist)
}

fn expr_parser_vm_parity_checklist_for_family(family_id: &str) -> Option<&'static str> {
    EXPR_PARSER_VM_CERTIFICATIONS
        .iter()
        .find(|entry| entry.family_id.eq_ignore_ascii_case(family_id))
        .map(|entry| entry.parity_checklist)
}

#[test]
fn vm_core_loader_is_shared_by_opcore_and_opasm_heads() {
    let registry = mos6502_family_registry();

    let opcore_model = crate::vm_opcore::load_model_from_registry(&registry)
        .expect("opcore vm head should load through vm_core");
    let opasm_model = crate::vm_opasm::load_model_from_registry(&registry)
        .expect("opasm vm head should load through vm_core");

    assert_eq!(
        opcore_model.supported_family_ids(),
        opasm_model.supported_family_ids()
    );
    assert_eq!(opcore_model.supported_cpus(), opasm_model.supported_cpus());
}

fn tokenize_host_line(line: &str, line_num: u32) -> Result<Vec<PortableToken>, String> {
    let mut tokenizer = Tokenizer::new(line, line_num);
    let mut tokens = Vec::new();
    loop {
        let token = tokenizer.next_token().map_err(|err| err.message)?;
        if matches!(token.kind, TokenKind::End) {
            break;
        }
        if let Some(portable) = PortableToken::from_core_token(token) {
            tokens.push(portable);
        }
    }
    Ok(tokens)
}

// Core tokens expose lexical kind, spelling, radix and span, but have no
// normalization metadata. Host parity covers this complete lexical projection;
// numeric opcode and fast/generic tests compare normalization independently.
fn lexical_token_projection(tokens: &[PortableToken]) -> Vec<Token> {
    tokens.iter().map(PortableToken::to_core_token).collect()
}

fn lexical_token_result_projection(
    tokens: Result<Vec<PortableToken>, String>,
) -> Result<Vec<Token>, String> {
    tokens.map(|tokens| lexical_token_projection(&tokens))
}

fn tokenize_core_expr_tokens(expr: &str, line_num: u32) -> (Vec<Token>, Span) {
    let mut tokenizer = Tokenizer::new(expr, line_num);
    let mut tokens = Vec::new();
    let end_span = loop {
        let token = tokenizer.next_token().expect("expression tokenization");
        if matches!(token.kind, TokenKind::End) {
            break token.span;
        }
        tokens.push(token);
    };
    (tokens, end_span)
}

fn evaluate_native_prvm_expression_for_test(
    source: &str,
    operand_text: &str,
    mnemonic: Option<&str>,
    assembler_ctx: &dyn AssemblerContext,
) -> Result<NativePrvmHostExpressionEvaluation, NativePrvmBridgeError> {
    let registry = mos6502_family_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let register_checker = register_checker_none();
    let operand_start = source
        .find(operand_text)
        .unwrap_or_else(|| panic!("source does not contain operand text {operand_text}"));
    let operand_col_start = operand_start + 1;
    let operand_col_end = operand_col_start + operand_text.len();
    let (tokens, _, _) =
        tokenize_parser_tokens_with_model(&model, "m6502", None, source, 1, &register_checker)
            .expect("native PRVM expression bridge should tokenize source");
    let start_token = tokens
        .iter()
        .position(|token| token.span.col_start >= operand_col_start)
        .expect("operand start token should exist");
    let end_token = tokens
        .iter()
        .position(|token| token.span.col_start >= operand_col_end)
        .unwrap_or(tokens.len());
    let mut bridge = NativePrvmHostExpressionBridge::from_source_line(
        &model,
        "m6502",
        None,
        source,
        1,
        &register_checker,
        mnemonic,
    )
    .expect("native PRVM expression bridge should tokenize source");
    let request = NativePrvmExprRequest {
        mode: crate::native_prvm::NativePrvmExprRequestMode::StaticRange,
        operand_index: 0,
        expr_slot_index: 0,
        start_token: start_token as u32,
        end_token: end_token as u32,
        boundary_span: Span {
            line: 1,
            col_start: operand_col_start,
            col_end: operand_col_end,
        },
    };
    let mut result_slot = [0u8; NATIVE_PRVM_EXPR_RESULT_SLOT_SIZE];
    let result =
        bridge.handle_and_evaluate_expression_request(request, &mut result_slot, assembler_ctx)?;
    assert_eq!(
        u16::from_be_bytes([result_slot[0], result_slot[1]]),
        NATIVE_PRVM_EXPR_SLOT_READY
    );
    assert_eq!(
        u32::from_be_bytes(result_slot[4..8].try_into().expect("slot index")),
        0
    );
    Ok(result.evaluation)
}

fn tokenize_host_line_with_policy(
    model: &HierarchyExecutionModel,
    cpu_id: &str,
    dialect_override: Option<&str>,
    line: &str,
    line_num: u32,
) -> Result<Vec<PortableToken>, String> {
    let policy = model
        .resolve_token_policy(cpu_id, dialect_override)
        .map_err(|err| err.to_string())?;
    Ok(tokenize_host_line(line, line_num)?
        .into_iter()
        .map(|token| apply_token_policy_to_token(token, &policy))
        .collect())
}

fn parity_registry() -> ModuleRegistry {
    let mut registry = ModuleRegistry::new();
    register_intel8080_family_stack(&mut registry);
    register_mos6502_family_stack(&mut registry);
    register_motorola6800_family_stack(&mut registry);
    registry
}

fn mos6502_family_registry() -> ModuleRegistry {
    let mut registry = ModuleRegistry::new();
    register_mos6502_family_stack(&mut registry);
    registry
}

fn native6502_m6502_registry() -> ModuleRegistry {
    let mut registry = ModuleRegistry::new();
    registry.register_family(Box::new(MOS6502FamilyModule));
    registry.register_cpu(Box::new(M6502CpuModule));
    registry
}

struct ThreeByteM6502CpuModule;

impl CpuModule for ThreeByteM6502CpuModule {
    fn cpu_id(&self) -> CpuType {
        M6502CpuModule.cpu_id()
    }

    fn family_id(&self) -> CpuFamily {
        M6502CpuModule.family_id()
    }

    fn cpu_name(&self) -> &'static str {
        M6502CpuModule.cpu_name()
    }

    fn cpu_aliases(&self) -> &'static [&'static str] {
        &["three-byte-word"]
    }

    fn default_dialect(&self) -> &'static str {
        M6502CpuModule.default_dialect()
    }

    fn handler(&self) -> Box<dyn registry::registry::CpuHandlerDyn> {
        Box::new(ThreeByteCpuHandler {
            inner: M6502CpuModule.handler(),
        })
    }
}

struct ThreeByteCpuHandler {
    inner: Box<dyn registry::registry::CpuHandlerDyn>,
}

impl registry::registry::CpuHandlerDyn for ThreeByteCpuHandler {
    fn cpu_id(&self) -> CpuType {
        self.inner.cpu_id()
    }

    fn family_id(&self) -> CpuFamily {
        self.inner.family_id()
    }

    fn resolve_operands(
        &self,
        mnemonic: &str,
        family_operands: &dyn FamilyOperandSet,
        ctx: &dyn AssemblerContext,
    ) -> Result<Box<dyn OperandSet>, String> {
        self.inner.resolve_operands(mnemonic, family_operands, ctx)
    }

    fn encode_instruction(
        &self,
        mnemonic: &str,
        operands: &dyn OperandSet,
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        self.inner.encode_instruction(mnemonic, operands, ctx)
    }

    fn supports_mnemonic(&self, mnemonic: &str) -> bool {
        self.inner.supports_mnemonic(mnemonic)
    }

    fn native_word_size_bytes(&self) -> u32 {
        3
    }

    fn max_program_address(&self) -> u32 {
        0x01ff_ffff
    }

    fn is_little_endian(&self) -> bool {
        false
    }
}

fn mos6502_and_motorola68000_registry() -> ModuleRegistry {
    let mut registry = ModuleRegistry::new();
    register_mos6502_family_stack(&mut registry);
    register_motorola68000_family_stack(&mut registry);
    registry
}

fn tokenize_with_mode(
    model: &mut HierarchyExecutionModel,
    mode: RuntimeTokenizerMode,
    cpu_id: &str,
    line: &str,
    line_num: u32,
) -> Result<Vec<PortableToken>, String> {
    model.set_tokenizer_mode(mode);
    model
        .tokenize_portable_statement(cpu_id, None, line, line_num)
        .map_err(|err| err.to_string())
}

fn tokenize_with_vm_program(
    model: &HierarchyExecutionModel,
    cpu_id: &str,
    line: &str,
    line_num: u32,
    vm_program: &RuntimeTokenizerVmProgram,
) -> Result<Vec<PortableToken>, RuntimeBridgeError> {
    let resolved = model.resolve_pipeline(cpu_id, None)?;
    let request = PortableTokenizeRequest {
        family_id: resolved.family_id.as_str(),
        cpu_id: resolved.cpu_id.as_str(),
        dialect_id: resolved.dialect_id.as_str(),
        source_line: line,
        source_stream: PortableTokenizerByteStream::from_source_line(line),
        line_num,
        token_policy: model.token_policy_for_resolved(&resolved),
    };
    model.tokenize_with_vm_core(&request, vm_program)
}

fn tokenizer_edge_case_lines() -> Vec<String> {
    vec![
        "LDA #$42".to_string(),
        "label: .byte \"A\\n\"".to_string(),
        "A && B || C".to_string(),
        "BBR0 $12,$0005".to_string(),
        ".if 1".to_string(),
        "%1010 + $1f".to_string(),
        "DB \"unterminated".to_string(),
        "DB \"bad\\xZZ\"".to_string(),
        "MOV A,B ; trailing comment".to_string(),
        "  ".to_string(),
    ]
}

fn tokenizer_example_lines() -> Vec<String> {
    fn should_skip_example_dir(path: &Path) -> bool {
        matches!(
            path.file_name().and_then(|name| name.to_str()),
            Some("reference" | "vm" | "opthread" | "project_root" | "lib")
        )
    }

    fn collect_asm_files(dir: &Path, files: &mut Vec<PathBuf>) {
        for entry in fs::read_dir(dir)
            .unwrap_or_else(|err| panic!("read example directory {}: {err}", dir.display()))
            .filter_map(Result::ok)
        {
            let path = entry.path();
            if path.is_dir() {
                if should_skip_example_dir(&path) {
                    continue;
                }
                collect_asm_files(&path, files);
                continue;
            }
            if path.extension().and_then(|ext| ext.to_str()) == Some("asm") {
                files.push(path);
            }
        }
    }

    let repo_root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("..")
        .join("..")
        .canonicalize()
        .expect("workspace root");
    let examples_dir = repo_root.join("examples");
    let mut asm_files = Vec::new();
    collect_asm_files(&examples_dir, &mut asm_files);
    asm_files.sort();

    let mut lines = Vec::new();
    for path in asm_files {
        let source = fs::read_to_string(&path).expect("read example source");
        lines.extend(source.lines().map(|line| line.to_string()));
    }
    lines
}

fn motorola68000_example_tokenizer_cases() -> Vec<(String, String, u32, String)> {
    fn motorola68000_cpu_id_for_source(path: &Path, source: &str) -> String {
        for line in source.lines() {
            let trimmed = line.trim();
            let Some(rest) = trimmed.strip_prefix(".cpu") else {
                continue;
            };
            let cpu_name = rest.trim();
            return match cpu_name {
                "68000" => "m68000".to_string(),
                "68010" => "m68010".to_string(),
                "68020" => "m68020".to_string(),
                "68030" => "m68030".to_string(),
                "68040" => "m68040".to_string(),
                "68080" => "m68080".to_string(),
                _ => panic!(
                    "unsupported motorola68000 example cpu '{}' in {}",
                    cpu_name,
                    path.display()
                ),
            };
        }

        panic!(
            "missing .cpu directive in motorola68000 example {}",
            path.display()
        );
    }

    let repo_root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("..")
        .join("..")
        .canonicalize()
        .expect("workspace root");
    let examples_dir = repo_root.join("examples").join("motorola68000");
    let mut asm_files = fs::read_dir(&examples_dir)
        .unwrap_or_else(|err| panic!("read example directory {}: {err}", examples_dir.display()))
        .filter_map(Result::ok)
        .map(|entry| entry.path())
        .filter(|path| path.extension().and_then(|ext| ext.to_str()) == Some("asm"))
        .collect::<Vec<_>>();
    asm_files.sort();

    let mut cases = Vec::new();
    for path in asm_files {
        let source = fs::read_to_string(&path).expect("read motorola68000 example source");
        let cpu_id = motorola68000_cpu_id_for_source(&path, &source);
        let relative_path = path
            .strip_prefix(&repo_root)
            .unwrap_or(&path)
            .display()
            .to_string();
        for (index, line) in source.lines().enumerate() {
            cases.push((
                relative_path.clone(),
                cpu_id.clone(),
                (index + 1) as u32,
                line.to_string(),
            ));
        }
    }

    cases
}

fn motorola68000_example_line(relative_path: &str, line_num: u32) -> String {
    let repo_root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("..")
        .join("..")
        .canonicalize()
        .expect("workspace root");
    let path = repo_root.join(relative_path);
    let source = fs::read_to_string(&path)
        .unwrap_or_else(|err| panic!("read motorola68000 example {}: {err}", path.display()));
    source
        .lines()
        .nth(line_num.saturating_sub(1) as usize)
        .unwrap_or_else(|| {
            panic!(
                "missing motorola68000 example line {} in {}",
                line_num,
                path.display()
            )
        })
        .to_string()
}

fn motorola68000_expression_parser_parity_cases(
) -> Vec<(&'static str, &'static str, u32, &'static str)> {
    let cases = vec![
        (
            "examples/motorola68000/68000_immediate_unary.asm",
            "m68000",
            8,
            "1",
        ),
        (
            "examples/motorola68000/68000_control_addressing.asm",
            "m68000",
            6,
            "4",
        ),
        (
            "examples/motorola68000/68080_full_additional_surface.asm",
            "m68080",
            10,
            "$1020",
        ),
        (
            "examples/motorola68000/68080_full_additional_surface.asm",
            "m68080",
            19,
            "branchExtLoop",
        ),
        (
            "examples/motorola68000/68080_ammx_addressing_matrix.asm",
            "m68080",
            9,
            "3",
        ),
        (
            "examples/motorola68000/68080_fpu_surface.asm",
            "m68080",
            10,
            "11",
        ),
    ];

    for (relative_path, _, line_num, expr_source) in &cases {
        let line = motorola68000_example_line(relative_path, *line_num);
        assert!(
            line.contains(expr_source),
            "audited motorola68000 expression fragment {:?} missing from {}:{} line {:?}",
            expr_source,
            relative_path,
            line_num,
            line
        );
    }

    cases
}

fn deterministic_fuzz_lines(seed: u64, count: usize, max_len: usize) -> Vec<String> {
    const ALPHABET: &str =
            "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789_,$#:+-*/()[]{}'\";<>|&^%!~.\\ \t";
    let alphabet = ALPHABET.as_bytes();
    let mut state = seed;
    let mut out = Vec::with_capacity(count);
    for _ in 0..count {
        state = state.wrapping_mul(6364136223846793005).wrapping_add(1);
        let len = ((state >> 24) as usize) % (max_len.saturating_add(1));
        let mut line = String::with_capacity(len);
        for _ in 0..len {
            state = state.wrapping_mul(6364136223846793005).wrapping_add(1);
            let idx = (state as usize) % alphabet.len();
            line.push(alphabet[idx] as char);
        }
        out.push(line);
    }
    out
}

fn token_policy_for_test(
    owner: ScopedOwner,
    case_rule: TokenCaseRule,
    identifier_start_class: u32,
    identifier_continue_class: u32,
    punctuation_chars: &str,
) -> TokenPolicyDescriptor {
    let defaults = default_token_policy_lexical_defaults();
    TokenPolicyDescriptor {
        owner,
        case_rule,
        identifier_start_class,
        identifier_continue_class,
        punctuation_chars: punctuation_chars.to_string(),
        comment_prefix: defaults.comment_prefix,
        quote_chars: defaults.quote_chars,
        escape_char: defaults.escape_char,
        number_prefix_chars: defaults.number_prefix_chars,
        number_suffix_binary: defaults.number_suffix_binary,
        number_suffix_octal: defaults.number_suffix_octal,
        number_suffix_decimal: defaults.number_suffix_decimal,
        number_suffix_hex: defaults.number_suffix_hex,
        operator_chars: defaults.operator_chars,
        multi_char_operators: defaults.multi_char_operators,
    }
}

fn tokenizer_vm_program_for_test(owner: ScopedOwner) -> TokenizerVmProgramDescriptor {
    TokenizerVmProgramDescriptor {
        owner,
        opcode_version: TOKENIZER_VM_OPCODE_VERSION_V1,
        start_state: 0,
        state_entry_offsets: vec![0],
        stream: TokenizerVmStreamDescriptor::default(),
        limits: TokenizerVmLimits {
            max_steps_per_line: 1024,
            max_tokens_per_line: 64,
            max_lexeme_bytes: 48,
            max_errors_per_line: 4,
        },
        diagnostics: TokenizerVmDiagnosticMap {
            invalid_char: "ott001".to_string(),
            unterminated_string: "ott002".to_string(),
            step_limit_exceeded: "ott003".to_string(),
            token_limit_exceeded: "ott004".to_string(),
            lexeme_limit_exceeded: "ott005".to_string(),
            error_limit_exceeded: "ott006".to_string(),
        },
        program: vec![TokenizerVmOpcode::End as u8],
    }
}

fn parser_contract_for_test(owner: ScopedOwner) -> ParserContractDescriptor {
    ParserContractDescriptor {
        owner,
        grammar_id: "opforge.line.v1".to_string(),
        ast_schema_id: "opforge.ast.line.v1".to_string(),
        opcode_version: PARSER_VM_OPCODE_VERSION_V1,
        max_ast_nodes_per_line: 512,
        diagnostics: ParserDiagnosticMap {
            unexpected_token: "otp001".to_string(),
            expected_expression: "otp002".to_string(),
            expected_operand: "otp003".to_string(),
            invalid_statement: "otp004".to_string(),
        },
    }
}

fn parser_vm_program_for_test(owner: ScopedOwner) -> ParserVmProgramDescriptor {
    ParserVmProgramDescriptor {
        owner,
        opcode_version: PARSER_VM_OPCODE_VERSION_V1,
        program: vec![
            ParserVmOpcode::BeginStatement as u8,
            ParserVmOpcode::ParseOptionalLeadingLabel as u8,
            ParserVmOpcode::IsEol as u8,
            ParserVmOpcode::JumpIfFalse as u8,
            8,
            0,
            ParserVmOpcode::FinishLine as u8,
            ParserVmOpcode::End as u8,
            ParserVmOpcode::PeekAssignmentOperator as u8,
            ParserVmOpcode::JumpIfFalse as u8,
            14,
            0,
            ParserVmOpcode::FinishAssignment as u8,
            ParserVmOpcode::End as u8,
            ParserVmOpcode::PeekStarOrg as u8,
            ParserVmOpcode::JumpIfFalse as u8,
            36,
            0,
            ParserVmOpcode::LoadInlineText as u8,
            4,
            b'.',
            b'o',
            b'r',
            b'g',
            ParserVmOpcode::SetMnemonic as u8,
            ParserVmOpcode::Advance as u8,
            ParserVmOpcode::ConsumeOperator as u8,
            0x02,
            ParserVmOpcode::ScanTopLevelCommaBoundaries as u8,
            ParserVmOpcode::ParseOperandExprRange as u8,
            0xFF,
            0xFF,
            0xFF,
            0xFF,
            ParserVmOpcode::FinishLine as u8,
            ParserVmOpcode::End as u8,
            ParserVmOpcode::PeekKind as u8,
            0x03,
            ParserVmOpcode::JumpIfFalse as u8,
            48,
            0,
            ParserVmOpcode::Advance as u8,
            ParserVmOpcode::LoadIdentifier as u8,
            ParserVmOpcode::SetDotMnemonic as u8,
            ParserVmOpcode::Advance as u8,
            ParserVmOpcode::Jump as u8,
            51,
            0,
            ParserVmOpcode::LoadIdentifier as u8,
            ParserVmOpcode::SetMnemonic as u8,
            ParserVmOpcode::Advance as u8,
            ParserVmOpcode::ScanTopLevelCommaBoundaries as u8,
            ParserVmOpcode::ParseOperandExprRange as u8,
            0xFF,
            0xFF,
            0xFF,
            0xFF,
            ParserVmOpcode::FinishLine as u8,
            ParserVmOpcode::End as u8,
        ],
    }
}

fn expr_contract_for_test(owner: ScopedOwner) -> ExprContractDescriptor {
    ExprContractDescriptor {
        owner,
        opcode_version: EXPR_VM_OPCODE_VERSION_V1,
        max_program_bytes: 2048,
        max_stack_depth: 64,
        max_symbol_refs: 128,
        max_eval_steps: 2048,
        diagnostics: ExprDiagnosticMap {
            invalid_opcode: DIAG_EXPR_INVALID_OPCODE.to_string(),
            stack_underflow: DIAG_EXPR_STACK_UNDERFLOW.to_string(),
            stack_depth_exceeded: DIAG_EXPR_STACK_DEPTH_EXCEEDED.to_string(),
            unknown_symbol: DIAG_EXPR_UNKNOWN_SYMBOL.to_string(),
            eval_failure: DIAG_EXPR_EVAL_FAILURE.to_string(),
            unsupported_feature: DIAG_EXPR_UNSUPPORTED_FEATURE.to_string(),
            budget_exceeded: DIAG_EXPR_BUDGET_EXCEEDED.to_string(),
            invalid_program: DIAG_EXPR_INVALID_PROGRAM.to_string(),
        },
    }
}

fn expr_parser_contract_for_test(owner: ScopedOwner) -> ExprParserContractDescriptor {
    ExprParserContractDescriptor {
        owner,
        opcode_version: EXVM_OPCODE_VERSION,
        diagnostics: ExprParserDiagnosticMap {
            invalid_expression_program: "otp004".to_string(),
        },
    }
}

fn runtime_vm_program_for_test(
    program: Vec<u8>,
    limits: TokenizerVmLimits,
) -> RuntimeTokenizerVmProgram {
    RuntimeTokenizerVmProgram {
        opcode_version: TOKENIZER_VM_OPCODE_VERSION_V1,
        start_state: 0,
        state_entry_offsets: vec![0],
        stream: TokenizerVmStreamDescriptor::default(),
        limits,
        diagnostics: tokenizer_vm_program_for_test(ScopedOwner::Cpu("m6502".to_string()))
            .diagnostics,
        program,
    }
}

struct TestAssemblerContext {
    values: HashMap<String, i64>,
    value_symbols: HashMap<String, AsmValue>,
    symbols: SymbolTable,
    finalized: HashMap<String, bool>,
    cpu_flags: HashMap<String, u32>,
    addr: u32,
    pass: u8,
    fail_eval_expr: bool,
}

impl TestAssemblerContext {
    fn new() -> Self {
        Self {
            values: HashMap::new(),
            value_symbols: HashMap::new(),
            symbols: SymbolTable::new(),
            finalized: HashMap::new(),
            cpu_flags: HashMap::new(),
            addr: 0,
            pass: 2,
            fail_eval_expr: false,
        }
    }
}

impl AssemblerContext for TestAssemblerContext {
    fn eval_expr(&self, expr: &Expr) -> Result<i64, String> {
        if self.fail_eval_expr {
            return Err("forced test eval failure".to_string());
        }
        match expr {
            Expr::Number(text, _) => text
                .parse::<i64>()
                .map_err(|_| format!("invalid test number '{}'", text)),
            Expr::String(bytes, _) => match bytes.as_slice() {
                [single] => Ok(*single as i64),
                [hi, lo] => Ok(((*hi as i64) << 8) | (*lo as i64)),
                _ => Err("Multi-character string not allowed in expression.".to_string()),
            },
            Expr::Identifier(name, _) | Expr::Register(name, _) => {
                if let Some(value) = self.value_symbols.get(name) {
                    return match value {
                        AsmValue::Scalar(value) | AsmValue::RelocatableScalar { value, .. } => {
                            Ok(*value)
                        }
                        AsmValue::String(bytes) => {
                            self.eval_expr(&Expr::String(bytes.clone(), Span::default()))
                        }
                        AsmValue::Record { scalar, .. } => scalar
                            .as_scalar()
                            .ok_or_else(|| "record has no scalar projection".to_string()),
                        AsmValue::List(_) | AsmValue::Values(_) => {
                            Err("List cannot be evaluated as scalar expression".to_string())
                        }
                        AsmValue::Range { .. } => {
                            Err("Range cannot be evaluated as scalar expression".to_string())
                        }
                        AsmValue::Struct(_) => {
                            Err("Struct cannot be evaluated as scalar expression".to_string())
                        }
                        AsmValue::StructInstance(_) => {
                            Err("Struct instance cannot be evaluated as scalar expression"
                                .to_string())
                        }
                    };
                }
                self.values
                    .get(name)
                    .copied()
                    .or_else(|| self.symbols.entry(name).map(|entry| i64::from(entry.val)))
                    .map(Ok)
                    .unwrap_or_else(|| {
                        if self.pass == 1 {
                            Ok(0)
                        } else {
                            Err(format!("Label not found: {}", name))
                        }
                    })
            }
            Expr::Immediate(inner, _) => self.eval_expr(inner),
            _ => Err("unsupported test expression".to_string()),
        }
    }

    fn symbols(&self) -> &types::symbol::SymbolTable {
        &self.symbols
    }

    fn has_symbol(&self, name: &str) -> bool {
        self.values.contains_key(name)
            || self.value_symbols.contains_key(name)
            || self.symbols.entry(name).is_some()
    }

    fn symbol_is_finalized(&self, name: &str) -> Option<bool> {
        self.finalized.get(name).copied()
    }

    fn current_address(&self) -> u32 {
        self.addr
    }

    fn pass(&self) -> u8 {
        self.pass
    }

    fn value_symbol(&self, name: &str) -> Option<AsmValue> {
        self.value_symbols
            .get(name)
            .cloned()
            .or_else(|| self.values.get(name).copied().map(AsmValue::Scalar))
    }

    fn cpu_state_flag(&self, key: &str) -> Option<u32> {
        self.cpu_flags.get(key).copied()
    }
}

fn point_struct_value() -> AsmValue {
    AsmValue::Struct(StructDef {
        name: "Point".to_string(),
        fields: vec![
            StructField {
                name: "x".to_string(),
                offset: 0,
                size: 1,
            },
            StructField {
                name: "y".to_string(),
                offset: 1,
                size: 1,
            },
        ],
        size: 2,
    })
}

fn sample_package() -> HierarchyPackage {
    HierarchyPackage::new(
        vec![
            FamilyDescriptor {
                id: "intel8080".to_string(),
                canonical_dialect: "intel".to_string(),
            },
            FamilyDescriptor {
                id: "mos6502".to_string(),
                canonical_dialect: "mos".to_string(),
            },
        ],
        vec![
            CpuDescriptor {
                id: "8085".to_string(),
                family_id: "intel8080".to_string(),
                default_dialect: Some("intel".to_string()),
                canonical_cpu_id: None,
            },
            CpuDescriptor {
                id: "z80".to_string(),
                family_id: "intel8080".to_string(),
                default_dialect: Some("zilog".to_string()),
                canonical_cpu_id: None,
            },
            CpuDescriptor {
                id: "6502".to_string(),
                family_id: "mos6502".to_string(),
                default_dialect: Some("mos".to_string()),
                canonical_cpu_id: None,
            },
        ],
        vec![
            DialectDescriptor {
                id: "intel".to_string(),
                family_id: "intel8080".to_string(),
                cpu_allow_list: None,
            },
            DialectDescriptor {
                id: "zilog".to_string(),
                family_id: "intel8080".to_string(),
                cpu_allow_list: Some(vec!["z80".to_string()]),
            },
            DialectDescriptor {
                id: "mos".to_string(),
                family_id: "mos6502".to_string(),
                cpu_allow_list: None,
            },
        ],
    )
    .expect("sample package should validate")
}

fn intel_only_chunks() -> HierarchyChunks {
    HierarchyChunks {
        metadata: package::PackageMetaDescriptor::default(),
        strings: Vec::new(),
        diagnostics: Vec::new(),
        token_policies: Vec::new(),
        tokenizer_vm_programs: Vec::new(),
        parser_contracts: Vec::new(),
        parser_vm_programs: Vec::new(),
        expr_contracts: Vec::new(),
        expr_parser_contracts: Vec::new(),
        families: vec![FamilyDescriptor {
            id: "intel8080".to_string(),
            canonical_dialect: "intel".to_string(),
        }],
        cpus: vec![CpuDescriptor {
            id: "8085".to_string(),
            family_id: "intel8080".to_string(),
            default_dialect: Some("intel".to_string()),
            canonical_cpu_id: None,
        }],
        cpu_execution_properties: None,
        dialects: vec![DialectDescriptor {
            id: "intel".to_string(),
            family_id: "intel8080".to_string(),
            cpu_allow_list: None,
        }],
        registers: Vec::new(),
        register_encodings: Vec::new(),
        forms: Vec::new(),
        tables: vec![VmProgramDescriptor {
            owner: ScopedOwner::Family("intel8080".to_string()),
            mnemonic: "MVI".to_string(),
            mode_key: "immediate".to_string(),
            program: vec![OP_EMIT_U8, 0x3E, OP_EMIT_OPERAND, 0x00, OP_END],
        }],
        semantic_programs: Vec::new(),
        value_programs: Vec::new(),
        operand_record_programs: Vec::new(),
        operand_source_forms: Vec::new(),
        selector_programs: Vec::new(),
        state_programs: Vec::new(),
        selectors: Vec::new(),
    }
}

#[test]
fn pipeline_settings_follow_requested_cpu_and_dialect_even_for_aliases() {
    let mut chunks = intel_only_chunks();
    chunks.cpus.push(CpuDescriptor {
        id: "Alternate".into(),
        family_id: "intel8080".into(),
        default_dialect: None,
        canonical_cpu_id: Some("8085".into()),
    });
    chunks.dialects[0].cpu_allow_list = Some(vec!["alternate".into()]);
    chunks.dialects.push(DialectDescriptor {
        id: "other".into(),
        family_id: "intel8080".into(),
        cpu_allow_list: None,
    });
    let mut base = expr_contract_for_test(ScopedOwner::Family("intel8080".into()));
    base.max_stack_depth = 31;
    let mut selected = expr_contract_for_test(ScopedOwner::Dialect("intel".into()));
    selected.max_stack_depth = 17;
    chunks.expr_contracts = vec![base, selected];
    let model = HierarchyExecutionModel::from_chunks(chunks).unwrap();
    // The allow-list names the alias, even though its resolved CPU is canonical.
    for (cpu, dialect, depth) in [
        ("Alternate", None, 17),
        ("alternate", Some("INTEL"), 17),
        ("ALTERNATE", Some("Other"), 31),
        ("8085", Some("other"), 31),
    ] {
        let pipeline = model.resolve_pipeline(cpu, dialect).unwrap();
        assert_eq!(pipeline.cpu_id, "8085");
        assert_eq!(
            pipeline.dialect_id,
            dialect.unwrap_or("intel").to_ascii_lowercase()
        );
        let (_, settings) = model.resolve_expr_settings(cpu, dialect).unwrap();
        assert_eq!(settings.max_stack_depth, depth);
        assert_eq!(settings, model.resolve_expr_budgets(cpu, dialect).unwrap());
    }
    for (cpu, dialect) in [
        ("8085", None),
        ("8085", Some("INTEL")),
        ("Alternate", Some("missing")),
        ("missing", None),
    ] {
        let error = model.resolve_pipeline(cpu, dialect).unwrap_err();
        assert_eq!(
            model.resolve_expr_settings(cpu, dialect).unwrap_err(),
            error
        );
        assert_eq!(model.resolve_expr_budgets(cpu, dialect).unwrap_err(), error);
    }
}

#[test]
fn package_cpu_execution_properties_resolve_alias_without_legacy_fallback() {
    let legacy =
        HierarchyExecutionModel::from_chunks(intel_only_chunks()).expect("load legacy chunks");
    assert_eq!(
        legacy
            .cpu_execution_properties("8085")
            .expect("resolve legacy CPU"),
        None
    );

    let mut chunks = intel_only_chunks();
    chunks.cpus.push(CpuDescriptor {
        id: "three-byte-alias".to_string(),
        family_id: "intel8080".to_string(),
        default_dialect: None,
        canonical_cpu_id: Some("8085".to_string()),
    });
    chunks.cpu_execution_properties = Some(vec![CpuExecutionProperties {
        cpu_id: "8085".to_string(),
        word_size_bytes: 3,
        max_program_address: 0x01ff_ffff,
        data_little_endian: true,
    }]);
    let encoded =
        package::encode_hierarchy_chunks_from_chunks(&chunks).expect("encode execution properties");
    let model =
        HierarchyExecutionModel::from_package_bytes(&encoded).expect("load execution properties");
    let property = model
        .cpu_execution_properties("THREE-BYTE-ALIAS")
        .expect("resolve alias")
        .expect("CPEX property");
    assert_eq!(property.cpu_id, "8085");
    assert_eq!(property.word_size_bytes, 3);
    assert_eq!(property.max_program_address, 0x01ff_ffff);
    assert!(property.data_little_endian);
}

#[test]
fn from_chunks_rejects_present_but_invalid_cpu_execution_properties() {
    let mut missing = intel_only_chunks();
    missing.cpu_execution_properties = Some(Vec::new());
    assert!(HierarchyExecutionModel::from_chunks(missing).is_err());

    let mut zero_word = intel_only_chunks();
    zero_word.cpu_execution_properties = Some(vec![CpuExecutionProperties {
        cpu_id: "8085".to_string(),
        word_size_bytes: 0,
        max_program_address: 0,
        data_little_endian: true,
    }]);
    assert!(HierarchyExecutionModel::from_chunks(zero_word).is_err());
}

#[test]
fn registry_builder_captures_authoritative_cpu_execution_properties() {
    let mut registry = ModuleRegistry::new();
    registry.register_family(Box::new(MOS6502FamilyModule));
    registry.register_cpu(Box::new(ThreeByteM6502CpuModule));
    let chunks = build_hierarchy_chunks_from_registry(&registry).expect("build registry chunks");
    let properties = chunks
        .cpu_execution_properties
        .expect("registry builds CPEX properties");
    assert_eq!(properties.len(), 1);
    assert_eq!(properties[0].word_size_bytes, 3);
    assert_eq!(properties[0].max_program_address, 0x01ff_ffff);
    assert!(!properties[0].data_little_endian);

    let encoded =
        build_hierarchy_package_from_registry(&registry).expect("encode registry package");
    let model =
        HierarchyExecutionModel::from_package_bytes(&encoded).expect("load registry package");
    let property = model
        .cpu_execution_properties("THREE-BYTE-WORD")
        .expect("resolve package alias")
        .expect("CPEX property");
    assert_eq!(property.word_size_bytes, 3);
    assert_eq!(property.max_program_address, 0x01ff_ffff);
    assert!(!property.data_little_endian);
}

fn intel_test_expr_resolver(
    _model: &HierarchyExecutionModel,
    _resolved: &ResolvedHierarchy,
    mnemonic: &str,
    operands: &[Expr],
    ctx: &dyn AssemblerContext,
) -> Result<Option<Vec<VmEncodeCandidate>>, RuntimeBridgeError> {
    if !mnemonic.eq_ignore_ascii_case("mvi") || operands.len() != 1 {
        return Ok(None);
    }
    let value = ctx
        .eval_expr(&operands[0])
        .map_err(RuntimeBridgeError::Resolve)?;
    if !(0..=255).contains(&value) {
        return Err(RuntimeBridgeError::Resolve(format!(
            "Immediate value {} out of range (0-255)",
            value
        )));
    }
    Ok(Some(vec![VmEncodeCandidate {
        mode_key: "immediate".to_string(),
        operand_bytes: vec![vec![value as u8]],
    }]))
}

#[derive(Debug)]
struct IntelDynResolver;

impl FamilyExprResolver for IntelDynResolver {
    fn family_id(&self) -> &str {
        "intel8080"
    }

    fn resolve_candidates(
        &self,
        _model: &HierarchyExecutionModel,
        _resolved: &ResolvedHierarchy,
        mnemonic: &str,
        operands: &[Expr],
        ctx: &dyn AssemblerContext,
    ) -> Result<Option<Vec<VmEncodeCandidate>>, RuntimeBridgeError> {
        if !mnemonic.eq_ignore_ascii_case("mvi") || operands.len() != 1 {
            return Ok(None);
        }
        let value = ctx
            .eval_expr(&operands[0])
            .map_err(RuntimeBridgeError::Resolve)?;
        if !(0..=255).contains(&value) {
            return Err(RuntimeBridgeError::Resolve(format!(
                "Immediate value {} out of range (0-255)",
                value
            )));
        }
        Ok(Some(vec![VmEncodeCandidate {
            mode_key: "immediate".to_string(),
            operand_bytes: vec![vec![value as u8]],
        }]))
    }
}

#[test]
fn active_cpu_selection_and_resolution_work() {
    let mut bridge = HierarchyRuntimeBridge::new(sample_package());

    assert!(matches!(
        bridge.resolve_active_pipeline(),
        Err(HierarchyRuntimeBridgeError::ActiveCpuNotSet)
    ));

    bridge.set_active_cpu("z80").expect("set active cpu");
    let resolved = bridge
        .resolve_active_pipeline()
        .expect("active cpu should resolve");
    assert_eq!(resolved.family_id, "intel8080");
    assert_eq!(resolved.dialect_id, "zilog");
}

#[test]
fn explicit_resolve_pipeline_supports_override() {
    let bridge = HierarchyRuntimeBridge::new(sample_package());

    let resolved = bridge
        .resolve_pipeline("8085", Some("intel"))
        .expect("explicit resolve should succeed");
    assert_eq!(resolved.cpu_id, "8085");
    assert_eq!(resolved.dialect_id, "intel");
}

#[test]
fn override_validation_uses_active_cpu_context() {
    let mut bridge = HierarchyRuntimeBridge::new(sample_package());
    bridge.set_active_cpu("8085").expect("set active cpu");

    let err = bridge
        .set_dialect_override(Some("zilog"))
        .expect_err("zilog should be blocked for 8085");
    assert!(matches!(
        err,
        HierarchyRuntimeBridgeError::Hierarchy(HierarchyError::CpuBlockedByDialectAllowList { .. })
    ));

    bridge
        .set_dialect_override(Some("intel"))
        .expect("intel override should pass");
    assert_eq!(bridge.dialect_override(), Some("intel"));
}

#[test]
fn execution_model_supports_family_and_cpu_forms() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    assert!(model
        .supports_mnemonic("m6502", None, "lda")
        .expect("resolve lda"));
    assert!(!model
        .supports_mnemonic("m6502", None, "bra")
        .expect("resolve bra"));
    assert!(model
        .supports_mnemonic("65c02", None, "bra")
        .expect("resolve bra for 65c02"));
}

#[test]
fn execution_model_defaults_to_host_budget_profile() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    assert_eq!(
        model.runtime_budget_profile(),
        RuntimeBudgetProfile::HostDefault
    );
    assert_eq!(
        model.runtime_budget_limits(),
        RuntimeBudgetProfile::HostDefault.limits()
    );
}

#[test]
fn execution_model_budget_profile_can_switch_to_retro_constrained() {
    let registry = mos6502_family_registry();

    let mut model =
        HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    model.set_runtime_budget_profile(RuntimeBudgetProfile::RetroConstrained);
    assert_eq!(
        model.runtime_budget_profile(),
        RuntimeBudgetProfile::RetroConstrained
    );
    assert_eq!(
        model.runtime_budget_limits(),
        RuntimeBudgetProfile::RetroConstrained.limits()
    );
}

#[test]
fn execution_model_defaults_to_auto_tokenizer_rollout_mode() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    assert_eq!(model.tokenizer_mode(), RuntimeTokenizerMode::Auto);
}

#[test]
fn execution_model_budget_rejects_candidate_overflow() {
    let registry = mos6502_family_registry();

    let mut model =
        HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let mut limits = model.runtime_budget_limits();
    limits.max_candidate_count = 1;
    model.set_runtime_budget_limits_for_tests(limits);

    let operands = MOS6502Operands(vec![Operand::ZeroPage(0x10, Span::default())]);
    let err = model
        .encode_instruction("m6502", None, "LDA", &operands)
        .expect_err("candidate budget should reject promoted alternatives");
    assert!(err.to_string().contains("candidate_count"));
}

#[test]
fn execution_model_budget_rejects_operand_byte_overflow() {
    let registry = mos6502_family_registry();

    let mut model =
        HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let mut limits = model.runtime_budget_limits();
    limits.max_operand_bytes_per_operand = 0;
    model.set_runtime_budget_limits_for_tests(limits);

    let operands = MOS6502Operands(vec![Operand::Immediate(0x42, Span::default())]);
    let err = model
        .encode_instruction("m6502", None, "LDA", &operands)
        .expect_err("operand byte budget should reject immediate bytes");
    assert!(err.to_string().contains("operand_bytes_per_operand"));
}

#[test]
fn execution_model_profiles_accept_bounded_long_operand_encodings() {
    for profile in [
        RuntimeBudgetProfile::HostDefault,
        RuntimeBudgetProfile::RetroConstrained,
    ] {
        assert_eq!(profile.limits().max_operand_bytes_per_operand, 32);
    }
}

#[test]
fn execution_model_budget_rejects_vm_program_byte_overflow() {
    let registry = mos6502_family_registry();

    let mut model =
        HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let mut limits = model.runtime_budget_limits();
    limits.max_vm_program_bytes = 1;
    model.set_runtime_budget_limits_for_tests(limits);

    let operands = MOS6502Operands(vec![Operand::Immediate(0x42, Span::default())]);
    let err = model
        .encode_instruction("m6502", None, "LDA", &operands)
        .expect_err("vm program size budget should reject oversized program");
    assert!(err.to_string().contains("vm_program_bytes"));
}

#[test]
fn vm_opasm_encode_instruction_stage_runs() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let operands = MOS6502Operands(vec![Operand::Immediate(0x42, Span::default())]);

    let bytes = crate::vm_opasm::encode_instruction(&model, "m6502", None, "LDA", &operands)
        .expect("vm_opasm encode should succeed")
        .expect("vm_opasm encode should emit bytes");
    assert_eq!(bytes, vec![0xA9, 0x42]);
}

#[test]
fn execution_model_budget_rejects_selector_scan_overflow() {
    let registry = mos6502_family_registry();

    let mut model =
        HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let mut limits = model.runtime_budget_limits();
    limits.max_selectors_scanned_per_instruction = 0;
    model.set_runtime_budget_limits_for_tests(limits);

    let span = Span::default();
    let operands = vec![Expr::Immediate(
        Box::new(Expr::Number("66".to_string(), span)),
        span,
    )];
    let ctx = TestAssemblerContext::new();
    let err = model
        .encode_instruction_from_exprs("m6502", None, "LDA", &operands, &ctx)
        .expect_err("selector scan budget should reject evaluation");
    assert!(err.to_string().contains("selector_scan_count"));
}

#[test]
fn vm_opasm_encode_instruction_from_exprs_stage_runs() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let span = Span::default();
    let operands = vec![Expr::Immediate(
        Box::new(Expr::Number("$42".to_string(), span)),
        span,
    )];
    let ctx = TestAssemblerContext::new();

    let bytes = crate::vm_opasm::encode_instruction_from_exprs(
        &model, "m6502", None, "LDA", &operands, &ctx,
    )
    .expect("vm_opasm expr encode should succeed")
    .expect("vm_opasm expr encode should emit bytes");
    assert_eq!(bytes, vec![0xA9, 0x42]);
}

#[test]
fn generated_rv32im_package_encodes_every_field_layout() {
    let mut registry = registry::ModuleRegistry::new();
    families::register_riscv32_family_stack(&mut registry);
    let model = HierarchyExecutionModel::from_registry(&registry).unwrap();
    let span = Span::default();
    let reg = |name: &str| Expr::Identifier(name.into(), span);
    let number = |value: i64| Expr::Number(value.to_string(), span);
    let memory = |offset, base| {
        Expr::Indirect(
            Box::new(Expr::Tuple(vec![number(offset), reg(base)], span)),
            span,
        )
    };
    let ctx = TestAssemblerContext::new();
    for (mnemonic, operands, expected) in [
        ("lui", vec![reg("fp"), number(-524288)], 0x8000_0437_u32),
        (
            "addi",
            vec![reg("a0"), reg("a1"), number(-2048)],
            0x8005_8513,
        ),
        ("srai", vec![reg("a0"), reg("a1"), number(31)], 0x41f5_d513),
        ("mul", vec![reg("a2"), reg("a0"), reg("a1")], 0x02b5_0633),
        ("lw", vec![reg("a0"), memory(-2048, "sp")], 0x8001_2503),
        ("sw", vec![reg("x31"), memory(2047, "sp")], 0x7ff1_2fa3),
        (
            "beq",
            vec![reg("fp"), reg("s0"), number(-4096)],
            0x8084_0063,
        ),
        ("jal", vec![reg("ra"), number(-1048576)], 0x8000_00ef),
        ("fence", vec![number(0), number(15)], 0x00f0_000f),
        ("ecall", vec![], 0x0000_0073),
    ] {
        let output = model
            .encode_source_instruction_from_exprs_with_effects(
                "rv32i", None, mnemonic, &operands, &ctx,
            )
            .unwrap_or_else(|error| panic!("{mnemonic}: {error}"))
            .unwrap_or_else(|| panic!("package has no instruction for {mnemonic}"));
        assert_eq!(output.0, expected.to_le_bytes(), "{mnemonic}");
    }
}

#[test]
fn generated_rv32im_package_reports_structural_diagnostics() {
    let mut registry = registry::ModuleRegistry::new();
    families::register_riscv32_family_stack(&mut registry);
    let model = HierarchyExecutionModel::from_registry(&registry).unwrap();
    let first = Span {
        line: 4,
        col_start: 10,
        col_end: 12,
    };
    let second = Span {
        line: 4,
        col_start: 14,
        col_end: 16,
    };
    let base = Span {
        line: 4,
        col_start: 18,
        col_end: 22,
    };
    let reg = |name: &str, span| Expr::Identifier(name.into(), span);
    let number = |value: &str, span| Expr::Number(value.into(), span);
    let scaled_base = Expr::Binary {
        op: opcore::parser::BinaryOp::Multiply,
        left: Box::new(reg("sp", base)),
        right: Box::new(number("1", base)),
        span: base,
    };
    let scaled_memory = Expr::Indirect(
        Box::new(Expr::Tuple(vec![number("4", second), scaled_base], second)),
        second,
    );
    for (mnemonic, operands, expected, span) in [
        (
            "lw",
            vec![reg("a0", first), reg("sp", second)],
            "expected offset(base-register) memory operand for lw",
            second,
        ),
        (
            "lw",
            vec![reg("a0", first), scaled_memory],
            "expected RV32I register for lw",
            base,
        ),
        (
            "mul",
            vec![reg("x32", first), reg("a0", second), reg("a1", base)],
            "invalid RV32I register x32 for mul",
            first,
        ),
        (
            "mul",
            vec![reg("a0", first), reg("a1", second)],
            "mul requires 3 operands",
            first,
        ),
        (
            "ecall",
            vec![number("1", first)],
            "ecall does not accept operands",
            first,
        ),
        (
            "amoadd.w",
            vec![reg("a0", first)],
            "unsupported RV32I mnemonic amoadd.w",
            first,
        ),
    ] {
        let error = model
            .encode_source_instruction_from_exprs_with_effects(
                "rv32i",
                None,
                mnemonic,
                &operands,
                &TestAssemblerContext::new(),
            )
            .expect_err("malformed RV32IM instruction must fail");
        assert_eq!(error.to_string(), expected);
        let crate::runtime_error::RuntimeBridgeError::InstructionDiagnostic(diagnostic) = error
        else {
            panic!("expected an instruction diagnostic");
        };
        assert_eq!(diagnostic.span, Some(span));
    }
}

#[test]
fn vm_runtime_mos6502_native_prvm_bridge_evaluates_literal_expressions() {
    let ctx = TestAssemblerContext::new();

    for (source, operand_text, mnemonic, expected) in [
        ("    .org $0800", "$0800", Some(".org"), 0x0800),
        ("    sta $0200", "$0200", Some("sta"), 0x0200),
        ("    .byte 42", "42", Some(".byte"), 42),
        ("    .byte -1", "-1", Some(".byte"), -1),
        ("    lda #$42", "#$42", Some("lda"), 0x42),
    ] {
        let evaluation =
            evaluate_native_prvm_expression_for_test(source, operand_text, mnemonic, &ctx)
                .expect("native PRVM expression should evaluate");
        assert_eq!(
            evaluation,
            NativePrvmHostExpressionEvaluation::Concrete { value: expected },
            "unexpected native PRVM expression evaluation for {operand_text}"
        );
    }
}

#[test]
fn vm_runtime_mos6502_native_prvm_bridge_uses_symbol_and_current_pc_callbacks() {
    let mut ctx = TestAssemblerContext::new();
    ctx.addr = 0x0800;
    ctx.values.insert("done".to_string(), 0x0805);
    ctx.finalized.insert("done".to_string(), true);

    for (source, operand_text, mnemonic, expected) in [
        ("    jmp done", "done", Some("jmp"), 0x0805),
        ("    .word $", "$", Some(".word"), 0x0800),
    ] {
        let evaluation =
            evaluate_native_prvm_expression_for_test(source, operand_text, mnemonic, &ctx)
                .expect("native PRVM expression should evaluate through callbacks");
        assert_eq!(
            evaluation,
            NativePrvmHostExpressionEvaluation::Concrete { value: expected },
            "unexpected native PRVM callback evaluation for {operand_text}"
        );
    }
}

#[test]
fn vm_runtime_mos6502_native_prvm_bridge_evaluates_branch_offset_expressions() {
    let mut ctx = TestAssemblerContext::new();
    ctx.addr = 0x0800;
    ctx.values.insert("done".to_string(), 0x0805);
    ctx.finalized.insert("done".to_string(), true);

    let evaluation = evaluate_native_prvm_expression_for_test(
        "    beq done - $ - 2",
        "done - $ - 2",
        Some("beq"),
        &ctx,
    )
    .expect("native PRVM bridge should evaluate branch-offset expressions");
    assert_eq!(
        evaluation,
        NativePrvmHostExpressionEvaluation::Concrete { value: 3 }
    );
}

#[test]
fn vm_runtime_mos6502_native_prvm_bridge_defers_unresolved_branch_offset_symbols_in_pass1() {
    let mut pass1_ctx = TestAssemblerContext::new();
    pass1_ctx.addr = 0x0800;
    pass1_ctx.pass = 1;

    let pass1 = evaluate_native_prvm_expression_for_test(
        "    beq done - $ - 2",
        "done - $ - 2",
        Some("beq"),
        &pass1_ctx,
    )
    .expect("pass 1 unresolved branch-offset symbol should defer");
    assert_eq!(
        pass1,
        NativePrvmHostExpressionEvaluation::DeferredUnresolved {
            message: "expression depends on unresolved symbols".to_string(),
        }
    );
}

#[test]
fn vm_runtime_mos6502_native_prvm_bridge_defers_then_diagnoses_unresolved_symbols() {
    let mut pass1_ctx = TestAssemblerContext::new();
    pass1_ctx.pass = 1;
    let pass1 =
        evaluate_native_prvm_expression_for_test("    jmp done", "done", Some("jmp"), &pass1_ctx)
            .expect("pass 1 unresolved symbol should defer");
    assert_eq!(
        pass1,
        NativePrvmHostExpressionEvaluation::DeferredUnresolved {
            message: "expression depends on unresolved symbols".to_string(),
        }
    );

    let mut pass2_ctx = TestAssemblerContext::new();
    pass2_ctx.pass = 2;
    let pass2 =
        evaluate_native_prvm_expression_for_test("    jmp done", "done", Some("jmp"), &pass2_ctx)
            .expect_err("pass 2 unresolved symbol should diagnose");
    match pass2 {
        NativePrvmBridgeError::ExpressionEvaluation { message, .. } => {
            assert!(
                message.to_ascii_lowercase().contains("symbol")
                    || message.to_ascii_lowercase().contains("label"),
                "unexpected unresolved-symbol diagnostic: {message}"
            );
        }
        other => panic!("unexpected native PRVM bridge error: {other:?}"),
    }
}

#[test]
fn vm_opasm_hex_and_bin_output_stages_run() {
    let mut image = ImageStore::new();
    image.store_slice(0x1000, &[0x01, 0x02, 0x03]);

    let hex = build_hex_output_payload(&image, None).expect("hex payload");
    let bin = build_bin_output_payload(&image, 0x1000, 0x1002, 0xff).expect("bin payload");

    assert!(String::from_utf8_lossy(&hex).contains(":03100000010203"));
    assert_eq!(bin, vec![0x01, 0x02, 0x03]);
}

#[test]
fn execution_model_budget_rejects_parser_token_overflow() {
    let registry = mos6502_family_registry();

    let mut model =
        HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let mut limits = model.runtime_budget_limits();
    limits.max_parser_tokens_per_line = 1;
    model.set_runtime_budget_limits_for_tests(limits);

    let (tokens, end_span) = tokenize_core_expr_tokens("1+2", 1);
    let err = model
        .parse_expression_for_assembler("m6502", None, tokens, end_span, None)
        .expect_err("parser token budget should reject oversized expression token stream");
    assert!(err.message.contains("parser token budget exceeded"));
}

#[test]
fn execution_model_budget_rejects_parser_ast_node_overflow() {
    let registry = mos6502_family_registry();

    let mut model =
        HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let mut limits = model.runtime_budget_limits();
    limits.max_parser_ast_nodes_per_line = 1;
    model.set_runtime_budget_limits_for_tests(limits);

    let err = model
        .validate_parser_contract_for_assembler("m6502", None, 2)
        .expect_err("runtime parser AST budget should cap estimated nodes");
    assert!(err.to_string().contains("parser AST node budget exceeded"));
}

#[test]
fn execution_model_budget_rejects_parser_vm_program_byte_overflow() {
    let registry = mos6502_family_registry();

    let mut model =
        HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let mut limits = model.runtime_budget_limits();
    limits.max_parser_vm_program_bytes = 1;
    model.set_runtime_budget_limits_for_tests(limits);

    let contract = model
        .validate_parser_contract_for_assembler("m6502", None, 0)
        .expect("parser contract should validate");
    let program = model
        .resolve_parser_vm_program("m6502", None)
        .expect("parser VM program resolution should succeed")
        .expect("parser VM program should exist");
    let err = model
        .enforce_parser_vm_program_budget_for_assembler(&contract, &program)
        .expect_err("runtime parser VM program budget should reject oversized program");
    assert!(err
        .to_string()
        .contains("parser VM program byte budget exceeded"));
}

#[test]
fn execution_model_parser_token_budget_overflow_is_deterministic() {
    let registry = mos6502_family_registry();

    let mut model =
        HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let mut limits = model.runtime_budget_limits();
    limits.max_parser_tokens_per_line = 1;
    model.set_runtime_budget_limits_for_tests(limits);

    let (tokens_a, end_span_a) = tokenize_core_expr_tokens("1+2", 1);
    let first = model
        .parse_expression_for_assembler("m6502", None, tokens_a, end_span_a, None)
        .expect_err("parser token budget should reject oversized expression token stream");
    let (tokens_b, end_span_b) = tokenize_core_expr_tokens("1+2", 1);
    let second = model
        .parse_expression_for_assembler("m6502", None, tokens_b, end_span_b, None)
        .expect_err("parser token budget should reject oversized expression token stream");

    assert_eq!(first.message, second.message);
    assert_eq!(first.span, second.span);
}

#[test]
fn execution_model_encodes_base_6502_instruction_via_vm() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let operands = MOS6502Operands(vec![Operand::Immediate(0x42, Span::default())]);
    let bytes = model
        .encode_instruction("m6502", None, "LDA", &operands)
        .expect("vm encode should succeed");
    assert_eq!(bytes, Some(vec![0xA9, 0x42]));
}

#[test]
fn execution_model_encodes_portable_request_via_vm() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let request = PortableInstructionRequest {
        cpu_id: "m6502".to_string(),
        dialect_override: None,
        mnemonic: "LDA".to_string(),
        candidates: vec![VmEncodeCandidate {
            mode_key: "immediate".to_string(),
            operand_bytes: vec![vec![0x42]],
        }],
    };
    let bytes = model
        .encode_portable_instruction(&request)
        .expect("portable request encode should succeed");
    assert_eq!(bytes, Some(vec![0xA9, 0x42]));
}

#[test]
fn execution_model_portable_request_respects_candidate_budget() {
    let registry = mos6502_family_registry();

    let mut model =
        HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let mut limits = model.runtime_budget_limits();
    limits.max_candidate_count = 0;
    model.set_runtime_budget_limits_for_tests(limits);

    let request = PortableInstructionRequest {
        cpu_id: "m6502".to_string(),
        dialect_override: None,
        mnemonic: "LDA".to_string(),
        candidates: vec![VmEncodeCandidate {
            mode_key: "immediate".to_string(),
            operand_bytes: vec![vec![0x42]],
        }],
    };
    let err = model
        .encode_portable_instruction(&request)
        .expect_err("portable request should respect candidate budget");
    assert!(err.to_string().contains("candidate_count"));
}

#[test]
fn execution_model_tokenizer_vm_policy_parity_matches_host_tokens_mos6502() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let line = "lda #$42";
    let host_tokens = tokenize_host_line(line, 12).expect("host tokenization should succeed");
    let vm_tokens = model
        .tokenize_portable_statement("m6502", None, line, 12)
        .expect("portable tokenization should succeed");
    assert_eq!(
        lexical_token_projection(&vm_tokens),
        lexical_token_projection(&host_tokens)
    );
}

#[test]
fn execution_model_tokenizer_vm_policy_parity_matches_host_tokens_with_cpu_override() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.token_policies.push(token_policy_for_test(
        ScopedOwner::Cpu("m6502".to_string()),
        TokenCaseRule::Preserve,
        token_identifier_class::ASCII_ALPHA | token_identifier_class::UNDERSCORE,
        token_identifier_class::ASCII_ALPHA
            | token_identifier_class::ASCII_DIGIT
            | token_identifier_class::UNDERSCORE,
        ",()[]{}+-*/#<>:=.&|^%!~;",
    ));

    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let policy = model
        .resolve_token_policy("m6502", None)
        .expect("token policy resolution");
    assert_eq!(policy.case_rule, TokenCaseRule::Preserve);

    let line = "LDA #$42";
    let host_tokens = tokenize_host_line(line, 14).expect("host tokenization should succeed");
    let vm_tokens = model
        .tokenize_portable_statement("m6502", None, line, 14)
        .expect("portable tokenization should succeed");
    assert_eq!(
        lexical_token_projection(&vm_tokens),
        lexical_token_projection(&host_tokens)
    );
}

#[test]
fn execution_model_tokenizer_applies_package_case_policy_hints() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let tokens = model
        .tokenize_portable_statement("m6502", None, "LDA #$42", 1)
        .expect("portable tokenization should succeed");
    assert!(matches!(
        &tokens[0].kind,
        PortableTokenKind::Identifier(name) if name == "lda"
    ));
}

#[test]
fn portable_token_contract_round_trips_core_token_model() {
    let mut tokenizer = Tokenizer::new("LDA #$42", 3);
    let mut core_tokens = Vec::new();
    loop {
        let token = tokenizer.next_token().expect("token");
        if matches!(token.kind, TokenKind::End) {
            break;
        }
        core_tokens.push(token);
    }
    let portable_tokens: Vec<PortableToken> = core_tokens
        .iter()
        .cloned()
        .filter_map(PortableToken::from_core_token)
        .collect();
    let round_trip: Vec<Token> = portable_tokens
        .iter()
        .map(PortableToken::to_core_token)
        .collect();
    assert_eq!(core_tokens, round_trip);
}

#[test]
fn portable_line_ast_contract_round_trips_core_line_model() {
    let span = Span {
        line: 7,
        col_start: 3,
        col_end: 9,
    };
    let num_expr = Expr::Number("42".to_string(), span);
    let id_expr = Expr::Identifier("value".to_string(), span);
    let unary_expr = Expr::Unary {
        op: UnaryOp::Minus,
        expr: Box::new(num_expr.clone()),
        span,
    };
    let binary_expr = Expr::Binary {
        op: BinaryOp::Add,
        left: Box::new(id_expr.clone()),
        right: Box::new(unary_expr.clone()),
        span,
    };
    let line_cases = vec![
        LineAst::Empty,
        LineAst::Conditional(ConditionalAst {
            label: Some(Label {
                name: "control_pc".to_string(),
                span,
            }),
            kind: ConditionalKind::If,
            exprs: vec![binary_expr.clone()],
            span,
        }),
        LineAst::Place(PlaceAst {
            section: "code".to_string(),
            region: "rom".to_string(),
            align: Some(num_expr.clone()),
            span,
        }),
        LineAst::Pack(PackAst {
            region: "rom".to_string(),
            sections: vec!["code".to_string(), "data".to_string()],
            span,
        }),
        LineAst::Use(UseAst {
            module_id: "math".to_string(),
            alias: Some("m".to_string()),
            items: vec![UseItem {
                name: "add".to_string(),
                alias: Some("sum".to_string()),
                span,
            }],
            params: vec![UseParam {
                name: "width".to_string(),
                value: num_expr.clone(),
                span,
            }],
            section_maps: Vec::new(),
            span,
        }),
        LineAst::StatementDef(types::line_ast::StatementDefAst {
            keyword: "op".to_string(),
            signature: StatementSignature::new(vec![
                SignatureAtom::Literal(b"op".to_vec(), span),
                SignatureAtom::Capture {
                    type_name: "word".to_string(),
                    name: "arg".to_string(),
                    span,
                },
                SignatureAtom::Boundary {
                    atoms: vec![SignatureAtom::Literal(b",".to_vec(), span)],
                    span,
                },
            ]),
            span,
        }),
        LineAst::StatementEnd(types::line_ast::StatementEndAst { span }),
        LineAst::Assignment(types::line_ast::AssignmentAst {
            label: Label {
                name: "foo".to_string(),
                span,
            },
            op: AssignOp::Add,
            expr: binary_expr.clone(),
            span,
        }),
        LineAst::Statement(types::line_ast::StatementAst {
            label: Some(Label {
                name: "start".to_string(),
                span,
            }),
            mnemonic: Some("lda".to_string()),
            operands: vec![
                Expr::Immediate(Box::new(num_expr.clone()), span),
                Expr::IndirectLong(Box::new(id_expr.clone()), span),
                Expr::Tuple(vec![id_expr, num_expr], span),
            ],
        }),
    ];

    for (idx, line) in line_cases.iter().enumerate() {
        let portable = PortableLineAst::from_core_line_ast(line);
        let round_trip = portable.to_core_line_ast();
        assert_eq!(
            format!("{line:?}"),
            format!("{round_trip:?}"),
            "line ast round-trip mismatch at index {idx}"
        );
    }
}

#[test]
fn execution_model_token_policy_resolution_prefers_dialect_then_cpu_then_family() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.token_policies.push(token_policy_for_test(
        ScopedOwner::Family("mos6502".to_string()),
        TokenCaseRule::AsciiLower,
        token_identifier_class::ASCII_ALPHA,
        token_identifier_class::ASCII_ALPHA,
        ",",
    ));
    chunks.token_policies.push(token_policy_for_test(
        ScopedOwner::Cpu("m6502".to_string()),
        TokenCaseRule::Preserve,
        token_identifier_class::ASCII_ALPHA,
        token_identifier_class::ASCII_ALPHA,
        ",",
    ));
    chunks.token_policies.push(token_policy_for_test(
        ScopedOwner::Dialect("transparent".to_string()),
        TokenCaseRule::AsciiUpper,
        token_identifier_class::ASCII_ALPHA,
        token_identifier_class::ASCII_ALPHA,
        ",",
    ));
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let policy = model
        .resolve_token_policy("m6502", None)
        .expect("policy should resolve");
    assert_eq!(policy.case_rule, TokenCaseRule::AsciiUpper);

    let tokens = model
        .tokenize_portable_statement("m6502", None, "lda", 1)
        .expect("tokenization should succeed");
    assert!(matches!(
        &tokens[0].kind,
        PortableTokenKind::Identifier(name) if name == "LDA"
    ));
}

#[test]
fn execution_model_tokenizer_vm_program_resolution_prefers_dialect_then_cpu_then_family() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks
        .tokenizer_vm_programs
        .push(tokenizer_vm_program_for_test(ScopedOwner::Family(
            "mos6502".to_string(),
        )));
    chunks
        .tokenizer_vm_programs
        .push(tokenizer_vm_program_for_test(ScopedOwner::Cpu(
            "m6502".to_string(),
        )));
    let mut dialect_program =
        tokenizer_vm_program_for_test(ScopedOwner::Dialect("transparent".to_string()));
    dialect_program.limits.max_tokens_per_line = 7;
    chunks.tokenizer_vm_programs.push(dialect_program);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let program = model
        .resolve_tokenizer_vm_program("m6502", None)
        .expect("tokenizer vm program resolution")
        .expect("tokenizer vm program should resolve");
    assert_eq!(program.limits.max_tokens_per_line, 7);
    assert!(program
        .diagnostics
        .invalid_char
        .eq_ignore_ascii_case("OTT001"));
}

#[test]
fn execution_model_tokenizer_vm_limits_default_when_program_missing() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let limits = model
        .resolve_tokenizer_vm_limits("m6502", None)
        .expect("tokenizer vm limits should resolve");
    assert_eq!(limits, TokenizerVmLimits::default());
}

#[test]
fn execution_model_parser_contract_resolution_prefers_dialect_then_cpu_then_family() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.parser_contracts.clear();
    chunks
        .parser_contracts
        .push(parser_contract_for_test(ScopedOwner::Family(
            "mos6502".to_string(),
        )));
    chunks
        .parser_contracts
        .push(parser_contract_for_test(ScopedOwner::Cpu(
            "m6502".to_string(),
        )));
    let mut dialect_contract =
        parser_contract_for_test(ScopedOwner::Dialect("transparent".to_string()));
    dialect_contract.max_ast_nodes_per_line = 42;
    chunks.parser_contracts.push(dialect_contract);

    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let contract = model
        .resolve_parser_contract("m6502", None)
        .expect("parser contract resolution")
        .expect("parser contract should resolve");
    assert_eq!(contract.max_ast_nodes_per_line, 42);
    assert_eq!(contract.diagnostics.unexpected_token, "otp001");
}

#[test]
fn execution_model_from_registry_exposes_default_family_parser_contract() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let contract = model
        .resolve_parser_contract("m6502", None)
        .expect("parser contract resolution")
        .expect("parser contract should resolve");
    assert_eq!(contract.grammar_id, "opforge.line.v1");
    assert_eq!(contract.ast_schema_id, "opforge.ast.line.v1");
    assert_eq!(contract.opcode_version, PARSER_VM_OPCODE_VERSION_V1);
}

#[test]
fn execution_model_expr_contract_resolution_prefers_dialect_then_cpu_then_family() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_contracts.clear();
    chunks
        .expr_contracts
        .push(expr_contract_for_test(ScopedOwner::Family(
            "mos6502".to_string(),
        )));
    let mut cpu_contract = expr_contract_for_test(ScopedOwner::Cpu("m6502".to_string()));
    cpu_contract.max_program_bytes = 111;
    chunks.expr_contracts.push(cpu_contract);
    let mut dialect_contract =
        expr_contract_for_test(ScopedOwner::Dialect("transparent".to_string()));
    dialect_contract.max_program_bytes = 42;
    chunks.expr_contracts.push(dialect_contract);

    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let contract = model
        .resolve_expr_contract("m6502", None)
        .expect("expr contract resolution")
        .expect("expr contract should resolve");
    assert_eq!(contract.max_program_bytes, 42);
    assert_eq!(contract.diagnostics.invalid_opcode, "ope001");
}

#[test]
fn execution_model_from_registry_exposes_default_family_expr_contract() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let contract = model
        .resolve_expr_contract("m6502", None)
        .expect("expr contract resolution")
        .expect("expr contract should resolve");
    assert_eq!(contract.opcode_version, EXPR_VM_OPCODE_VERSION_V1);
    assert_eq!(contract.max_program_bytes, 2048);

    let budgets = model
        .resolve_expr_budgets("m6502", None)
        .expect("expr budgets should resolve");
    assert_eq!(budgets.max_program_bytes, 2048);
    assert_eq!(budgets.max_stack_depth, 64);
}

#[test]
fn execution_model_expr_contract_budgets_apply_to_portable_eval() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_contracts.clear();
    let mut contract = expr_contract_for_test(ScopedOwner::Cpu("m6502".to_string()));
    contract.max_program_bytes = 1;
    chunks.expr_contracts.push(contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let expr = Expr::Binary {
        op: BinaryOp::Add,
        left: Box::new(Expr::Number("1".to_string(), Span::default())),
        right: Box::new(Expr::Number("2".to_string(), Span::default())),
        span: Span::default(),
    };
    let program = compile_core_expr_to_portable_program(&expr).expect("compile should work");
    let ctx = TestAssemblerContext::new();

    let err = model
        .evaluate_portable_expression_program_with_contract_for_assembler(
            "m6502", None, &program, &ctx,
        )
        .expect_err("contract budget should reject eval");
    assert!(err.to_string().contains("ope007"));
}

#[test]
fn execution_model_expr_contract_unstable_check_uses_resolved_budgets() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let expr = Expr::Identifier("forward_label".to_string(), Span::default());
    let program = compile_core_expr_to_portable_program(&expr).expect("compile should work");
    let ctx = TestAssemblerContext::new();

    let unstable = model
        .portable_expression_has_unstable_symbols_with_contract_for_assembler(
            "m6502", None, &program, &ctx,
        )
        .expect("unstable-symbol scan should succeed");
    assert!(unstable);
}

#[test]
fn vm_opcore_expression_evaluation_stage_runs_with_contracts() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let expr = Expr::Binary {
        op: BinaryOp::Add,
        left: Box::new(Expr::Number("1".to_string(), Span::default())),
        right: Box::new(Expr::Number("2".to_string(), Span::default())),
        span: Span::default(),
    };
    let ctx = TestAssemblerContext::new();

    let value = evaluate_expression_for_assembler(&model, "m6502", None, &expr, &ctx)
        .expect("vm_opcore eval should succeed");
    assert_eq!(value, 3);
}

#[test]
fn assembler_expression_stages_observe_the_same_dialect_budget() {
    let registry = mos6502_family_registry();
    let mut chunks = build_hierarchy_chunks_from_registry(&registry).unwrap();
    chunks.expr_contracts.clear();
    let mut contract = expr_contract_for_test(ScopedOwner::Dialect("transparent".into()));
    contract.max_program_bytes = 1;
    let default_model = HierarchyExecutionModel::from_chunks(chunks.clone()).unwrap();
    chunks.expr_contracts.push(contract);
    let limited = HierarchyExecutionModel::from_chunks(chunks).unwrap();
    let ctx = TestAssemblerContext::new();
    let number = Expr::Number("42".into(), Span::default());
    let dialect = Some("TRANSPARENT");

    assert_eq!(
        evaluate_expression_for_assembler(&default_model, "m6502", dialect, &number, &ctx),
        Ok(42)
    );
    for error in [
        evaluate_expression_for_assembler(&limited, "m6502", dialect, &number, &ctx).unwrap_err(),
        crate::vm_opcore::evaluate_expression_value_for_assembler(
            &limited, "m6502", dialect, &number, &ctx,
        )
        .unwrap_err(),
        expression_has_unstable_symbols_for_assembler(
            &limited,
            "m6502",
            dialect,
            &Expr::Identifier("forward".into(), Span::default()),
            &ctx,
        )
        .unwrap_err(),
    ] {
        assert!(error.contains("ope007"), "{error}");
    }
}

#[test]
fn vm_opcore_expression_unstable_scan_stage_runs_with_contracts() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let expr = Expr::Identifier("forward_label".to_string(), Span::default());
    let ctx = TestAssemblerContext::new();

    let unstable =
        expression_has_unstable_symbols_for_assembler(&model, "m6502", None, &expr, &ctx)
            .expect("vm_opcore unstable scan should succeed");
    assert!(unstable);
}

#[test]
fn execution_model_parser_vm_program_resolution_prefers_dialect_then_cpu_then_family() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.parser_vm_programs.clear();
    chunks
        .parser_vm_programs
        .push(parser_vm_program_for_test(ScopedOwner::Family(
            "mos6502".to_string(),
        )));
    chunks
        .parser_vm_programs
        .push(parser_vm_program_for_test(ScopedOwner::Cpu(
            "m6502".to_string(),
        )));
    let mut dialect_program =
        parser_vm_program_for_test(ScopedOwner::Dialect("transparent".to_string()));
    dialect_program.program = vec![ParserVmOpcode::Fail as u8, ParserVmOpcode::End as u8];
    chunks.parser_vm_programs.push(dialect_program);

    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let program = model
        .resolve_parser_vm_program("m6502", None)
        .expect("parser vm program resolution")
        .expect("parser vm program should resolve");
    assert_eq!(
        program.program,
        vec![ParserVmOpcode::Fail as u8, ParserVmOpcode::End as u8]
    );
}

#[test]
fn execution_model_from_registry_exposes_default_family_parser_vm_program() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let program = model
        .resolve_parser_vm_program("m6502", None)
        .expect("parser vm program resolution")
        .expect("parser vm program should resolve");
    assert_eq!(program.opcode_version, PARSER_VM_OPCODE_VERSION_V1);
    assert_eq!(
        program.program,
        vec![
            ParserVmOpcode::BeginStatement as u8,
            ParserVmOpcode::ParseOptionalLeadingLabel as u8,
            ParserVmOpcode::IsEol as u8,
            ParserVmOpcode::JumpIfFalse as u8,
            8,
            0,
            ParserVmOpcode::FinishLine as u8,
            ParserVmOpcode::End as u8,
            ParserVmOpcode::PeekAssignmentOperator as u8,
            ParserVmOpcode::JumpIfFalse as u8,
            14,
            0,
            ParserVmOpcode::FinishAssignment as u8,
            ParserVmOpcode::End as u8,
            ParserVmOpcode::PeekStarOrg as u8,
            ParserVmOpcode::JumpIfFalse as u8,
            36,
            0,
            ParserVmOpcode::LoadInlineText as u8,
            4,
            b'.',
            b'o',
            b'r',
            b'g',
            ParserVmOpcode::SetMnemonic as u8,
            ParserVmOpcode::Advance as u8,
            ParserVmOpcode::ConsumeOperator as u8,
            0x02,
            ParserVmOpcode::ScanTopLevelCommaBoundaries as u8,
            ParserVmOpcode::ParseOperandExprRange as u8,
            0xFF,
            0xFF,
            0xFF,
            0xFF,
            ParserVmOpcode::FinishLine as u8,
            ParserVmOpcode::End as u8,
            ParserVmOpcode::PeekKind as u8,
            0x03,
            ParserVmOpcode::JumpIfFalse as u8,
            48,
            0,
            ParserVmOpcode::Advance as u8,
            ParserVmOpcode::LoadIdentifier as u8,
            ParserVmOpcode::SetDotMnemonic as u8,
            ParserVmOpcode::Advance as u8,
            ParserVmOpcode::Jump as u8,
            51,
            0,
            ParserVmOpcode::LoadIdentifier as u8,
            ParserVmOpcode::SetMnemonic as u8,
            ParserVmOpcode::Advance as u8,
            ParserVmOpcode::ScanTopLevelCommaBoundaries as u8,
            ParserVmOpcode::ParseOperandExprRange as u8,
            0xFF,
            0xFF,
            0xFF,
            0xFF,
            ParserVmOpcode::FinishLine as u8,
            ParserVmOpcode::End as u8
        ]
    );
}

#[test]
fn execution_model_validate_parser_contract_for_assembler_enforces_budget() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    let mut cpu_contract = parser_contract_for_test(ScopedOwner::Cpu("m6502".to_string()));
    cpu_contract.max_ast_nodes_per_line = 1;
    chunks.parser_contracts.push(cpu_contract);

    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let err = model
        .validate_parser_contract_for_assembler("m6502", None, 2)
        .expect_err("parser budget should be enforced");
    match err {
        RuntimeBridgeError::Diagnostic(diag) => {
            assert_eq!(diag.code.to_ascii_lowercase(), "otp004");
            assert!(diag.message.contains("parser AST node budget exceeded"));
        }
        other => panic!("expected typed runtime diagnostic, got: {other:?}"),
    }
}

#[test]
fn execution_model_validate_parser_contract_for_assembler_rejects_zero_ast_budget() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    let mut cpu_contract = parser_contract_for_test(ScopedOwner::Cpu("m6502".to_string()));
    cpu_contract.max_ast_nodes_per_line = 0;
    chunks.parser_contracts.push(cpu_contract);

    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let err = model
        .validate_parser_contract_for_assembler("m6502", None, 0)
        .expect_err("zero parser AST node budget should fail");
    assert!(err
        .to_string()
        .contains("parser contract max_ast_nodes_per_line must be > 0"));
}

#[test]
fn execution_model_validate_parser_contract_for_assembler_rejects_missing_diag_mapping() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    let mut cpu_contract = parser_contract_for_test(ScopedOwner::Cpu("m6502".to_string()));
    cpu_contract.diagnostics.expected_expression.clear();
    chunks.parser_contracts.push(cpu_contract);

    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let err = model
        .validate_parser_contract_for_assembler("m6502", None, 0)
        .expect_err("missing parser diagnostic mapping should fail");
    assert!(err
        .to_string()
        .contains("missing parser contract diagnostic mapping for 'expected_expression'"));
}

#[test]
fn execution_model_validate_parser_contract_for_assembler_rejects_unknown_diag_code() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    let mut cpu_contract = parser_contract_for_test(ScopedOwner::Cpu("m6502".to_string()));
    cpu_contract.diagnostics.expected_operand = "otp999".to_string();
    chunks.parser_contracts.push(cpu_contract);

    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let err = model
        .validate_parser_contract_for_assembler("m6502", None, 0)
        .expect_err("unknown parser diagnostic code should fail");
    assert!(err.to_string().contains(
        "parser contract diagnostic code 'otp999' is not declared in package DIAG catalog"
    ));
}

#[test]
fn execution_model_validate_parser_contract_for_assembler_errors_when_missing() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.parser_contracts.clear();
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let err = model
        .validate_parser_contract_for_assembler("m6502", None, 0)
        .expect_err("missing parser contract should fail");
    assert!(
        err.to_string()
            .to_ascii_lowercase()
            .contains("missing vm parser contract"),
        "expected missing contract error, got: {err}"
    );
}

#[test]
fn execution_model_validate_parser_contract_for_assembler_rejects_incompatible_grammar() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    let mut cpu_contract = parser_contract_for_test(ScopedOwner::Cpu("m6502".to_string()));
    cpu_contract.grammar_id = "opforge.line.v0".to_string();
    chunks.parser_contracts.push(cpu_contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let err = model
        .validate_parser_contract_for_assembler("m6502", None, 0)
        .expect_err("incompatible parser grammar should fail");
    assert!(err.to_string().contains("unsupported parser grammar id"));
}

#[test]
fn execution_model_validate_parser_contract_for_assembler_rejects_incompatible_ast_schema() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    let mut cpu_contract = parser_contract_for_test(ScopedOwner::Cpu("m6502".to_string()));
    cpu_contract.ast_schema_id = "opforge.ast.line.v0".to_string();
    chunks.parser_contracts.push(cpu_contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let err = model
        .validate_parser_contract_for_assembler("m6502", None, 0)
        .expect_err("incompatible parser AST schema should fail");
    assert!(err.to_string().contains("unsupported parser AST schema id"));
}

#[test]
fn execution_model_validate_parser_contract_for_assembler_rejects_incompatible_opcode_version() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    let mut cpu_contract = parser_contract_for_test(ScopedOwner::Cpu("m6502".to_string()));
    cpu_contract.opcode_version = PARSER_VM_OPCODE_VERSION_V1.saturating_add(1);
    chunks.parser_contracts.push(cpu_contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let err = model
        .validate_parser_contract_for_assembler("m6502", None, 0)
        .expect_err("incompatible parser opcode version should fail");
    assert!(err
        .to_string()
        .contains("unsupported parser contract opcode version"));
}

#[test]
fn execution_model_parse_expression_for_assembler_uses_contract_entrypoint() {
    let registry = mos6502_family_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");

    let (tokens, end_span) = tokenize_core_expr_tokens("1+2", 1);
    let expr = model
        .parse_expression_for_assembler("m6502", None, tokens, end_span, None)
        .expect("expression parsing should succeed through runtime entrypoint");
    assert!(matches!(
        expr,
        Expr::Binary {
            op: BinaryOp::Add,
            ..
        }
    ));
}

#[test]
fn execution_model_parse_expression_for_assembler_certified_path_bypasses_core_parser_failpoint() {
    struct FailpointReset;

    impl Drop for FailpointReset {
        fn drop(&mut self) {
            CORE_EXPR_PARSER_FAILPOINT.with(|flag| flag.set(false));
        }
    }

    let _reset = FailpointReset;
    CORE_EXPR_PARSER_FAILPOINT.with(|flag| flag.set(true));

    let registry = mos6502_family_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");

    let (tokens, end_span) = tokenize_core_expr_tokens("1+2", 1);
    let expr = model
        .parse_expression_for_assembler("m6502", None, tokens, end_span, None)
        .expect("certified parser path should bypass core parser failpoint");
    assert!(matches!(
        expr,
        Expr::Binary {
            op: BinaryOp::Add,
            ..
        }
    ));
}

#[test]
fn statement_parser_vm_parity_exvm_operand_expr_range_preserves_wrappers_with_core_failpoint() {
    struct FailpointReset;

    impl Drop for FailpointReset {
        fn drop(&mut self) {
            CORE_EXPR_PARSER_FAILPOINT.with(|flag| flag.set(false));
        }
    }

    let _reset = FailpointReset;
    CORE_EXPR_PARSER_FAILPOINT.with(|flag| flag.set(true));

    let registry = mos6502_and_motorola68000_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let register_checker = register_checker_none();
    let (mos_line, _, _) = crate::vm_opasm::parse_statement_line_with_model(
        &model,
        "m6502",
        None,
        "    LDA #(1+2)",
        1,
        &register_checker,
    )
    .expect("mos6502 operand expression should parse through EXVM");
    match mos_line {
        LineAst::Statement(statement) => {
            assert_eq!(statement.mnemonic.as_deref(), Some("LDA"));
            assert_eq!(statement.operands.len(), 1);
            assert_eq!(
                expression_contract_shape(&statement.operands[0]),
                "Immediate(Binary(Add,Number,Number))"
            );
        }
        other => panic!("expected mos6502 statement, got {other:?}"),
    }

    let (m68k_line, _, _) = crate::vm_opasm::parse_statement_line_with_model(
        &model,
        "m68000",
        None,
        "    MOVE.W 1+2(A0),D0",
        1,
        &register_checker,
    )
    .expect("m68k operand expression should parse through EXVM");
    match m68k_line {
        LineAst::Statement(statement) => {
            assert_eq!(statement.mnemonic.as_deref(), Some("MOVE.W"));
            assert_eq!(statement.operands.len(), 2);
            assert_eq!(
                expression_contract_shape(&statement.operands[0]),
                "Indirect(Tuple(Binary(Add,Number,Number),Identifier))"
            );
            assert_eq!(
                expression_contract_shape(&statement.operands[1]),
                "Identifier"
            );
        }
        other => panic!("expected m68k statement, got {other:?}"),
    }
}

#[test]
fn execution_model_expr_parser_vm_routes_m68k_postincrement_through_family_surface_hook() {
    let registry = mos6502_and_motorola68000_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let register_checker = register_checker_none();
    let (line, _, _) = crate::vm_opasm::parse_statement_line_with_model(
        &model,
        "m68000",
        None,
        "    MOVE.B (A0)+,D0",
        1,
        &register_checker,
    )
    .expect("m68k postincrement operand should parse through family surface hook");

    match line {
        LineAst::Statement(statement) => {
            assert_eq!(statement.mnemonic.as_deref(), Some("MOVE.B"));
            assert_eq!(statement.operands.len(), 2);
            assert_eq!(
                expression_contract_shape(&statement.operands[0]),
                "Unary(Plus,Indirect(Identifier))"
            );
            assert_eq!(
                expression_contract_shape(&statement.operands[1]),
                "Identifier"
            );
        }
        other => panic!("expected m68k statement, got {other:?}"),
    }
}

#[test]
fn execution_model_compile_expression_program_vm_opt_in_bypasses_core_parser_failpoint() {
    struct FailpointReset;

    impl Drop for FailpointReset {
        fn drop(&mut self) {
            CORE_EXPR_PARSER_FAILPOINT.with(|flag| flag.set(false));
        }
    }

    let _reset = FailpointReset;
    CORE_EXPR_PARSER_FAILPOINT.with(|flag| flag.set(true));

    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let (tokens, end_span) = tokenize_core_expr_tokens("1+2*3", 1);
    let program = model
        .compile_expression_program_with_parser_vm_opt_in_for_assembler(
            "m6502",
            None,
            tokens,
            end_span,
            None,
            Some(EXVM_OPCODE_VERSION),
        )
        .expect("vm opt-in compile should bypass core parser failpoint");
    assert!(!program.code.is_empty());
}

#[test]
fn execution_model_parse_expression_program_v2_direct_leaf_bypasses_legacy_expr_compiler_failpoint()
{
    struct FailpointReset;

    impl Drop for FailpointReset {
        fn drop(&mut self) {
            set_legacy_expr_compiler_failpoint_for_tests(false);
        }
    }

    let _reset = FailpointReset;
    set_legacy_expr_compiler_failpoint_for_tests(true);

    let registry = mos6502_family_registry();
    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_parser_contracts.clear();
    chunks.expr_contracts.clear();
    let mut parser_contract =
        expr_parser_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    parser_contract.opcode_version = EXVM_OPCODE_VERSION;
    chunks.expr_parser_contracts.push(parser_contract);
    let mut expr_contract = expr_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    expr_contract.opcode_version = EXPR_VM_OPCODE_VERSION_V1;
    chunks.expr_contracts.push(expr_contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let (tokens, end_span) = tokenize_core_expr_tokens("target", 1);
    let program = model
        .parse_expression_program_for_assembler("m6502", None, tokens, end_span, None)
        .expect("direct leaf compile should bypass legacy expression compiler failpoint");

    assert_eq!(program.opcode_version, EXPR_VM_OPCODE_VERSION_V1);
    assert_eq!(program.symbols, vec!["target".to_string()]);

    let mut ctx = TestAssemblerContext::new();
    ctx.values.insert("target".to_string(), 42);
    let evaluation = model
        .evaluate_portable_expression_program_with_contract_for_assembler(
            "m6502", None, &program, &ctx,
        )
        .expect("direct leaf program should evaluate through EXPR");
    assert_eq!(evaluation.value, 42);
}

#[test]
fn execution_model_parse_expression_program_v2_scalar_grammar_bypasses_legacy_expr_compiler_failpoint(
) {
    struct FailpointReset;

    impl Drop for FailpointReset {
        fn drop(&mut self) {
            set_legacy_expr_compiler_failpoint_for_tests(false);
        }
    }

    let _reset = FailpointReset;
    set_legacy_expr_compiler_failpoint_for_tests(true);

    let registry = mos6502_family_registry();
    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_parser_contracts.clear();
    chunks.expr_contracts.clear();
    let mut parser_contract =
        expr_parser_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    parser_contract.opcode_version = EXVM_OPCODE_VERSION;
    chunks.expr_parser_contracts.push(parser_contract);
    let mut expr_contract = expr_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    expr_contract.opcode_version = EXPR_VM_OPCODE_VERSION_V1;
    chunks.expr_contracts.push(expr_contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let mut ctx = TestAssemblerContext::new();
    ctx.values.insert("target".to_string(), 42);
    ctx.addr = 7;

    let cases = [
        ("1+2*3", 7),
        ("-(1+2)", -3),
        ("1<<2==4&&1", 1),
        ("0?1:target", 42),
        ("$+1", 8),
        ("\"A\"", 0x41),
    ];

    for (source, expected_value) in cases {
        let (tokens, end_span) = tokenize_core_expr_tokens(source, 1);
        let program = model
            .parse_expression_program_for_assembler("m6502", None, tokens, end_span, None)
            .unwrap_or_else(|err| {
                panic!("{source} should bypass legacy compiler failpoint: {err:?}")
            });

        assert_eq!(
            program.opcode_version, EXPR_VM_OPCODE_VERSION_V1,
            "{source}"
        );

        let evaluation = model
            .evaluate_portable_expression_program_with_contract_for_assembler(
                "m6502", None, &program, &ctx,
            )
            .unwrap_or_else(|err| panic!("{source} should evaluate through EXPR: {err:?}"));
        assert_eq!(evaluation.value, expected_value, "{source}");
    }
}

#[test]
fn execution_model_parse_expression_program_v2_structural_constructors_bypass_legacy_expr_compiler_failpoint(
) {
    struct FailpointReset;

    impl Drop for FailpointReset {
        fn drop(&mut self) {
            set_legacy_expr_compiler_failpoint_for_tests(false);
        }
    }

    let _reset = FailpointReset;
    set_legacy_expr_compiler_failpoint_for_tests(true);

    let registry = mos6502_family_registry();
    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_parser_contracts.clear();
    chunks.expr_contracts.clear();
    let mut parser_contract =
        expr_parser_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    parser_contract.opcode_version = EXVM_OPCODE_VERSION;
    chunks.expr_parser_contracts.push(parser_contract);
    let mut expr_contract = expr_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    expr_contract.opcode_version = EXPR_VM_OPCODE_VERSION_V1;
    chunks.expr_contracts.push(expr_contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let mut ctx = TestAssemblerContext::new();
    ctx.value_symbols
        .insert("Point".to_string(), point_struct_value());

    let cases = [
        ("{1,2}", "List cannot be evaluated as scalar expression"),
        ("1..4:2", "Range cannot be evaluated as scalar expression"),
        (
            "Point{x:1,y:2}",
            "Struct instance cannot be evaluated as scalar expression",
        ),
    ];

    for (source, expected_message) in cases {
        let (tokens, end_span) = tokenize_core_expr_tokens(source, 1);
        let program = model
            .parse_expression_program_for_assembler("m6502", None, tokens, end_span, None)
            .unwrap_or_else(|err| {
                panic!("{source} should bypass legacy compiler failpoint: {err:?}")
            });

        assert_eq!(
            program.opcode_version, EXPR_VM_OPCODE_VERSION_V1,
            "{source}"
        );

        let err = model
            .evaluate_portable_expression_program_with_contract_for_assembler(
                "m6502", None, &program, &ctx,
            )
            .expect_err("structural constructor root should fail only at the scalar boundary");
        assert!(
            err.to_string().contains(expected_message),
            "{source}: {err}"
        );
    }
}

#[test]
fn execution_model_parse_expression_program_v2_member_index_bypasses_legacy_expr_compiler_failpoint(
) {
    struct FailpointReset;

    impl Drop for FailpointReset {
        fn drop(&mut self) {
            set_legacy_expr_compiler_failpoint_for_tests(false);
        }
    }

    let _reset = FailpointReset;
    set_legacy_expr_compiler_failpoint_for_tests(true);

    let registry = mos6502_family_registry();
    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_parser_contracts.clear();
    chunks.expr_contracts.clear();
    let mut parser_contract =
        expr_parser_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    parser_contract.opcode_version = EXVM_OPCODE_VERSION;
    chunks.expr_parser_contracts.push(parser_contract);
    let mut expr_contract = expr_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    expr_contract.opcode_version = EXPR_VM_OPCODE_VERSION_V1;
    chunks.expr_contracts.push(expr_contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let mut ctx = TestAssemblerContext::new();
    ctx.value_symbols
        .insert("Point".to_string(), point_struct_value());

    let cases = [("{1,2}[0]", 1), ("Point{x:1,y:2}.x", 1)];

    for (source, expected_value) in cases {
        let (tokens, end_span) = tokenize_core_expr_tokens(source, 1);
        let program = model
            .parse_expression_program_for_assembler("m6502", None, tokens, end_span, None)
            .unwrap_or_else(|err| {
                panic!("{source} should bypass legacy compiler failpoint: {err:?}")
            });
        assert_eq!(
            program.opcode_version, EXPR_VM_OPCODE_VERSION_V1,
            "{source}"
        );

        let evaluation = model
            .evaluate_portable_expression_program_with_contract_for_assembler(
                "m6502", None, &program, &ctx,
            )
            .unwrap_or_else(|err| panic!("{source} should evaluate through EXPR: {err:?}"));
        assert_eq!(evaluation.value, expected_value, "{source}");
    }
}

#[test]
fn exvm_runtime_portable_program_backend_bypasses_legacy_expr_compiler_failpoint() {
    struct FailpointReset;

    impl Drop for FailpointReset {
        fn drop(&mut self) {
            set_legacy_expr_compiler_failpoint_for_tests(false);
        }
    }

    let _reset = FailpointReset;
    set_legacy_expr_compiler_failpoint_for_tests(true);

    let cases = [
        "target",
        "$+1",
        "1+2*3",
        "0?1:target",
        "{1,2}",
        "1..4:2",
        "{1,2}[0]",
        "Point{x:1,y:2}",
        "Point{x:1,y:2}.x",
    ];

    for (index, source) in cases.iter().enumerate() {
        let (tokens, end_span) =
            tokenize_core_expr_tokens(source, (index as u32).saturating_add(1));
        let program = compile_expression_tokens_to_portable_program_with_opcode_versions(
            tokens,
            end_span,
            None,
            EXVM_OPCODE_VERSION,
            EXPR_VM_OPCODE_VERSION_V1,
        )
        .unwrap_or_else(|err| {
            panic!(
                "{source} should bypass legacy compiler failpoint through runtime backend: {err:?}"
            )
        });

        assert_eq!(
            program.opcode_version, EXPR_VM_OPCODE_VERSION_V1,
            "{source}"
        );
    }
}

#[test]
fn execution_model_parse_expression_program_v2_matches_runtime_backend_for_covered_corpus() {
    let registry = mos6502_family_registry();
    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_parser_contracts.clear();
    chunks.expr_contracts.clear();

    let mut parser_contract =
        expr_parser_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    parser_contract.opcode_version = EXVM_OPCODE_VERSION;
    chunks.expr_parser_contracts.push(parser_contract);

    let mut expr_contract = expr_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    expr_contract.opcode_version = EXPR_VM_OPCODE_VERSION_V1;
    chunks.expr_contracts.push(expr_contract);

    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let cases = [
        "target",
        "$+1",
        "1+2*3",
        "0?1:target",
        "{1,2}",
        "1..4:2",
        "{1,2}[0]",
        "Point{x:1,y:2}",
        "Point{x:1,y:2}.x",
    ];

    for (index, source) in cases.iter().enumerate() {
        let line_num = (index as u32).saturating_add(1);
        let (runtime_tokens, runtime_end_span) = tokenize_core_expr_tokens(source, line_num);
        let (helper_tokens, helper_end_span) = tokenize_core_expr_tokens(source, line_num);

        let runtime_program = compile_expression_tokens_to_portable_program_with_opcode_versions(
            runtime_tokens,
            runtime_end_span,
            None,
            EXVM_OPCODE_VERSION,
            EXPR_VM_OPCODE_VERSION_V1,
        )
        .unwrap_or_else(|err| panic!("runtime backend should compile {source}: {err:?}"));

        let assembler_program = model
            .parse_expression_program_for_assembler(
                "m6502",
                None,
                helper_tokens,
                helper_end_span,
                None,
            )
            .unwrap_or_else(|err| {
                panic!("assembler program-returning path should compile {source}: {err:?}")
            });

        assert_eq!(runtime_program, assembler_program, "{source}");
    }
}

#[test]
fn execution_model_parse_expression_for_assembler_rejects_incompatible_contract() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    for contract in &mut chunks.parser_contracts {
        if matches!(
            contract.owner,
            ScopedOwner::Family(ref family_id)
                if family_id.eq_ignore_ascii_case("mos6502")
        ) {
            contract.grammar_id = "opforge.line.v0".to_string();
        }
    }
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let (tokens, end_span) = tokenize_core_expr_tokens("1", 1);
    let err = model
        .parse_expression_for_assembler("m6502", None, tokens, end_span, None)
        .expect_err("incompatible expression contract should fail");
    assert!(err.message.contains("unsupported parser grammar id"));
    assert!(
        err.message.to_ascii_lowercase().contains("otp004"),
        "expected parser invalid-statement diagnostic code, got: {}",
        err.message
    );
}

#[test]
fn execution_model_parse_expression_for_assembler_rejects_unclosed_parenthesis() {
    let registry = mos6502_family_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");

    let (tokens, end_span) = tokenize_core_expr_tokens("(1+2", 1);
    let err = model
        .parse_expression_for_assembler("m6502", None, tokens, end_span, None)
        .expect_err("unclosed parenthesis should fail");
    assert!(
        err.message.contains("Unexpected")
            || err.message.contains("expected ')'")
            || err.message.contains("Missing ')'"),
        "unexpected message: {}",
        err.message
    );
}

#[test]
fn execution_model_parse_expression_for_assembler_rejects_trailing_operator() {
    let registry = mos6502_family_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");

    let (tokens, end_span) = tokenize_core_expr_tokens("1+", 1);
    let err = model
        .parse_expression_for_assembler("m6502", None, tokens, end_span, None)
        .expect_err("trailing operator should fail");
    assert!(
        err.message.contains("Unexpected end of expression")
            || err.message.contains("Expected expression"),
        "unexpected message: {}",
        err.message
    );
}

fn expression_contract_shape(expr: &Expr) -> String {
    match expr {
        Expr::Number(_, _) => "Number".to_string(),
        Expr::Identifier(_, _) => "Identifier".to_string(),
        Expr::Register(_, _) => "Register".to_string(),
        Expr::List(elements, _) => format!(
            "List({})",
            elements
                .iter()
                .map(expression_contract_shape)
                .collect::<Vec<_>>()
                .join(",")
        ),
        Expr::Index { base, index, .. } => format!(
            "Index({},{})",
            expression_contract_shape(base),
            expression_contract_shape(index)
        ),
        Expr::Member { base, field, .. } => {
            format!("Member({},{})", expression_contract_shape(base), field)
        }
        Expr::StructLiteral {
            type_name, fields, ..
        } => format!(
            "StructLiteral({},{})",
            type_name,
            fields
                .iter()
                .map(|(field_name, field_expr)| {
                    format!("{}:{}", field_name, expression_contract_shape(field_expr))
                })
                .collect::<Vec<_>>()
                .join(",")
        ),
        Expr::Call { name, args, .. } => format!(
            "Call({},{})",
            name,
            args.iter()
                .map(expression_contract_shape)
                .collect::<Vec<_>>()
                .join(",")
        ),
        Expr::Placeholder(_) => "Placeholder".to_string(),
        Expr::Indirect(inner_expr, _) => {
            format!("Indirect({})", expression_contract_shape(inner_expr))
        }
        Expr::Immediate(inner_expr, _) => {
            format!("Immediate({})", expression_contract_shape(inner_expr))
        }
        Expr::IndirectLong(inner_expr, _) => {
            format!("IndirectLong({})", expression_contract_shape(inner_expr))
        }
        Expr::Tuple(elements, _) => format!(
            "Tuple({})",
            elements
                .iter()
                .map(expression_contract_shape)
                .collect::<Vec<_>>()
                .join(",")
        ),
        Expr::Dollar(_) => "Dollar".to_string(),
        Expr::String(_, _) => "String".to_string(),
        Expr::Error(_, _) => "Error".to_string(),
        Expr::Ternary {
            cond,
            then_expr,
            else_expr,
            ..
        } => format!(
            "Ternary({},{},{})",
            expression_contract_shape(cond),
            expression_contract_shape(then_expr),
            expression_contract_shape(else_expr)
        ),
        Expr::Unary {
            op,
            expr: inner_expr,
            ..
        } => format!("Unary({op:?},{})", expression_contract_shape(inner_expr)),
        Expr::Binary {
            op, left, right, ..
        } => format!(
            "Binary({op:?},{},{})",
            expression_contract_shape(left),
            expression_contract_shape(right)
        ),
        Expr::Range {
            start,
            end,
            step,
            inclusive,
            ..
        } => format!(
            "Range({},{},{},{})",
            if *inclusive { "inclusive" } else { "exclusive" },
            expression_contract_shape(start),
            expression_contract_shape(end),
            step.as_ref()
                .map(|step_expr| expression_contract_shape(step_expr))
                .unwrap_or_else(|| "None".to_string())
        ),
    }
}

const EXVM_COVERED_EXPRESSION_CONTRACT_CORPUS: &[(&str, &str)] = &[
    ("42", "Number"),
    ("label", "Identifier"),
    ("$", "Dollar"),
    (
        "(1+2)*3",
        "Binary(Multiply,Binary(Add,Number,Number),Number)",
    ),
    ("<addr", "Unary(Low,Identifier)"),
    (">addr", "Unary(High,Identifier)"),
    (
        "~mask && !flag",
        "Binary(LogicAnd,Unary(BitNot,Identifier),Unary(LogicNot,Identifier))",
    ),
    (
        "1 + 2 * 3 ** 4",
        "Binary(Add,Number,Binary(Multiply,Number,Binary(Power,Number,Number)))",
    ),
    (
        "1 << 2 == 4 || 0",
        "Binary(LogicOr,Binary(Eq,Binary(Shl,Number,Number),Number),Number)",
    ),
    ("a ? b : c", "Ternary(Identifier,Identifier,Identifier)"),
    ("1..4:2", "Range(exclusive,Number,Number,Number)"),
    ("1..=4", "Range(inclusive,Number,Number,None)"),
    ("{1,2,label}", "List(Number,Number,Identifier)"),
    ("Point{x:1,y:2}", "StructLiteral(Point,x:Number,y:Number)"),
    ("arr[2].len", "Member(Index(Identifier,Number),len)"),
];

const EXVM_SCALAR_ARITHMETIC_CONTRACT_CORPUS: &[(&str, &str)] = &[
    ("42", "Number"),
    ("\"ok\"", "String"),
    ("label", "Identifier"),
    ("$", "Dollar"),
    (
        "(1+2)*3",
        "Binary(Multiply,Binary(Add,Number,Number),Number)",
    ),
    ("+value", "Unary(Plus,Identifier)"),
    ("-value", "Unary(Minus,Identifier)"),
    ("<addr", "Unary(Low,Identifier)"),
    (">addr", "Unary(High,Identifier)"),
    ("~mask", "Unary(BitNot,Identifier)"),
    ("!flag", "Unary(LogicNot,Identifier)"),
    (
        "1 + 2 * 3 ** 4",
        "Binary(Add,Number,Binary(Multiply,Number,Binary(Power,Number,Number)))",
    ),
    (
        "2 ** 3 ** 2",
        "Binary(Power,Number,Binary(Power,Number,Number))",
    ),
    (
        "9 / 3 + 7 % 4",
        "Binary(Add,Binary(Divide,Number,Number),Binary(Mod,Number,Number))",
    ),
];

const EXVM_OPERATOR_CONTRACT_CORPUS: &[(&str, &str)] = &[
    (
        "1 << 2 == 4 || 0",
        "Binary(LogicOr,Binary(Eq,Binary(Shl,Number,Number),Number),Number)",
    ),
    (
        "8 >> 1 != 3",
        "Binary(Ne,Binary(Shr,Number,Number),Number)",
    ),
    ("a < b", "Binary(Lt,Identifier,Identifier)"),
    ("a <= b", "Binary(Le,Identifier,Identifier)"),
    ("a > b", "Binary(Gt,Identifier,Identifier)"),
    ("a >= b", "Binary(Ge,Identifier,Identifier)"),
    (
        "mask & flag | extra ^ invert",
        "Binary(BitOr,Binary(BitAnd,Identifier,Identifier),Binary(BitXor,Identifier,Identifier))",
    ),
    (
        "a && b || c ^^ d",
        "Binary(LogicXor,Binary(LogicOr,Binary(LogicAnd,Identifier,Identifier),Identifier),Identifier)",
    ),
    (
        "1 + 2 << 3 & 4 == 4 && ok",
        "Binary(LogicAnd,Binary(BitAnd,Binary(Shl,Binary(Add,Number,Number),Number),Binary(Eq,Number,Number)),Identifier)",
    ),
];

const EXVM_TERNARY_CONTRACT_CORPUS: &[(&str, &str)] = &[
    ("a ? b : c", "Ternary(Identifier,Identifier,Identifier)"),
    (
        "flag ? 1 + 2 : 3 * 4",
        "Ternary(Identifier,Binary(Add,Number,Number),Binary(Multiply,Number,Number))",
    ),
    (
        "a && b ? c | d : e ^ f",
        "Ternary(Binary(LogicAnd,Identifier,Identifier),Binary(BitOr,Identifier,Identifier),Binary(BitXor,Identifier,Identifier))",
    ),
    (
        "a ? b ? c : d : e",
        "Ternary(Identifier,Ternary(Identifier,Identifier,Identifier),Identifier)",
    ),
];

const EXVM_RANGE_LIST_CONTRACT_CORPUS: &[(&str, &str)] = &[
    ("1..4:2", "Range(exclusive,Number,Number,Number)"),
    ("1..=4", "Range(inclusive,Number,Number,None)"),
    (
        "start + 1..end - 1:step + 1",
        "Range(exclusive,Binary(Add,Identifier,Number),Binary(Subtract,Identifier,Number),Binary(Add,Identifier,Number))",
    ),
    ("{}", "List()"),
    ("{1,2,label}", "List(Number,Number,Identifier)"),
    (
        "{1..4, flag ? 2 : 3, value + 1}",
        "List(Range(exclusive,Number,Number,None),Ternary(Identifier,Number,Number),Binary(Add,Identifier,Number))",
    ),
];

const EXVM_STRUCT_ACCESS_CONTRACT_CORPUS: &[(&str, &str)] = &[
    ("Point{x:1,y:2}", "StructLiteral(Point,x:Number,y:Number)"),
    (
        "Point{x:1,y:{2,3}}",
        "StructLiteral(Point,x:Number,y:List(Number,Number))",
    ),
    ("arr[2]", "Index(Identifier,Number)"),
    ("arr[2].len", "Member(Index(Identifier,Number),len)"),
    (
        "Point{x:1,y:2}.x",
        "Member(StructLiteral(Point,x:Number,y:Number),x)",
    ),
    ("matrix[1][2]", "Index(Index(Identifier,Number),Number)"),
    (
        "items[flag ? 1 : 2].value",
        "Member(Index(Identifier,Ternary(Identifier,Number,Number)),value)",
    ),
];

fn parse_exvm_current(source: &str) -> Result<Expr, ParseError> {
    let (tokens, end_span) = tokenize_core_expr_tokens(source, 1);
    crate::vm_opcore::parse_expression_tokens(tokens, end_span, None)
}

#[test]
fn runtime_expression_parser_locks_covered_exvm_expression_corpus_directly() {
    for (source, expected_shape) in EXVM_COVERED_EXPRESSION_CONTRACT_CORPUS {
        let expr = parse_exvm_current(source)
            .unwrap_or_else(|err| panic!("parse covered expression {source}: {}", err.message));

        assert_eq!(
            expression_contract_shape(&expr),
            *expected_shape,
            "covered EXVM expression shape changed for {source}"
        );
    }
}

#[test]
fn execution_model_parse_expression_for_assembler_locks_exvm_contract_corpus() {
    let registry = mos6502_family_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");

    for (source, expected_shape) in EXVM_COVERED_EXPRESSION_CONTRACT_CORPUS {
        let (tokens, end_span) = tokenize_core_expr_tokens(source, 1);
        let expr = model
            .parse_expression_for_assembler("m6502", None, tokens, end_span, None)
            .unwrap_or_else(|err| {
                panic!("parse EXVM contract expression {source}: {}", err.message)
            });

        assert_eq!(
            expression_contract_shape(&expr),
            *expected_shape,
            "assembler EXVM contract expression shape changed for {source}"
        );
    }
}

#[test]
fn runtime_expression_parser_locks_malformed_covered_expression_diagnostics() {
    let cases = [
        ("(1+2", "Missing ')'"),
        ("1 ? 2", "Missing ':' in conditional expression"),
        ("{1,2", "Missing '}' in list literal"),
        (
            "Point{x 1}",
            "Expected ':' after field name in struct literal",
        ),
        ("Point{x:1", "Missing '}' in struct literal"),
        ("arr[2", "Missing ']' in index expression"),
        ("arr[2].", "Expected member name after '.'"),
        ("1..", "Unexpected end of expression"),
    ];

    for (source, expected_message) in cases {
        let err = parse_exvm_current(source).expect_err("malformed covered expression should fail");

        assert_eq!(
            err.message, expected_message,
            "malformed covered EXVM diagnostic changed for {source}"
        );
    }
}

#[test]
fn runtime_expression_parser_locks_operand_shape_guardrail_rejections() {
    let cases = [
        ("#1", "Unexpected token in expression"),
        ("[$20,X]", "Unexpected token in expression"),
        ("(A0,D0)", "Unexpected token in expression"),
        ("4(A0,D1.W)", "Unexpected trailing tokens"),
        ("(A0)+", "Unexpected end of expression"),
        ("D0:D1", "Unexpected trailing tokens"),
        ("D0{0:3}", "Expected field name in struct literal"),
    ];

    for (source, expected_message) in cases {
        let err = parse_exvm_current(source)
            .expect_err("operand-shape guardrail should reject expression parsing");

        assert_eq!(
            err.message, expected_message,
            "operand-shape guardrail changed for {source}"
        );
    }
}

#[test]
fn runtime_expression_parser_locks_predecrement_tokens_as_math_unary_not_operand_shape() {
    let expr = parse_exvm_current("-(A0)")
        .expect("predecrement token sequence should remain math-unary compatible");

    assert_eq!(expression_contract_shape(&expr), "Unary(Minus,Identifier)");
}

#[test]
fn exvm_remaining_value_out_of_scope_compatibility_path_preserves_call_and_placeholder_nodes() {
    let cases = [
        (
            "?",
            "Placeholder",
            "Placeholder cannot be evaluated as scalar expression",
            DIAG_EXPR_UNSUPPORTED_FEATURE,
        ),
        (
            ".pick({1,2},?)",
            "Call(.pick,List(Number,Number),Placeholder)",
            "Unknown compile-time function call",
            DIAG_EXPR_EVAL_FAILURE,
        ),
    ];

    for (source, expected_shape, expected_compile_message, expected_code) in cases {
        let expr = parse_exvm_current(source).unwrap_or_else(|err| {
            panic!("parse current shared expression {source}: {}", err.message)
        });

        assert_eq!(
            expression_contract_shape(&expr),
            expected_shape,
            "current compound shape changed for {source}"
        );

        let err = compile_core_expr_to_portable_program(&expr)
            .expect_err("out-of-scope compatibility expression should reject scalar compilation");
        assert_eq!(err.code, expected_code);
        assert_eq!(err.message, expected_compile_message);
    }
}

#[test]
fn exvm_remaining_value_current_grammar_accepts_placeholders() {
    assert_eq!(
        expression_contract_shape(&parse_exvm_current("?").unwrap()),
        "Placeholder"
    );
    assert_eq!(
        expression_contract_shape(&parse_exvm_current("flag ? ? : value").unwrap()),
        "Ternary(Identifier,Placeholder,Identifier)"
    );
}

#[test]
fn exvm_remaining_value_current_grammar_preserves_calls() {
    assert_eq!(
        expression_contract_shape(&parse_exvm_current(".pick({1,2},?)").unwrap()),
        "Call(.pick,List(Number,Number),Placeholder)"
    );
    assert_eq!(
        expression_contract_shape(&parse_exvm_current("value + .pick(1,2)").unwrap()),
        "Binary(Add,Identifier,Call(.pick,Number,Number))"
    );
}

#[test]
fn exvm_interpreter_default_program_parses_expression() {
    let (tokens, end_span) = tokenize_core_expr_tokens("1+2*3", 1);
    let expr = run_exvm_expression_parser_program(
        tokens,
        end_span,
        None,
        crate::vm_opcore::expression_parser_program(),
        ExvmExecutionBudgets::for_tokens(5),
    )
    .expect("EXVM default skeleton should parse expression");

    assert_eq!(
        expression_contract_shape(&expr),
        "Binary(Add,Number,Binary(Multiply,Number,Number))"
    );
}

struct ExvmShapeBackend;

impl ExvmRuntimeBackend for ExvmShapeBackend {
    type Value = String;
    type FinalOutput = String;

    fn build_identifier(&mut self, name: String, _span: Span) -> Result<Self::Value, ParseError> {
        Ok(format!("Identifier({name})"))
    }

    fn build_number(&mut self, text: String, _span: Span) -> Result<Self::Value, ParseError> {
        Ok(format!("Number({text})"))
    }

    fn build_string(&mut self, bytes: Vec<u8>, _span: Span) -> Result<Self::Value, ParseError> {
        Ok(format!("String({bytes:?})"))
    }
    fn build_register(&mut self, name: String, _span: Span) -> Result<Self::Value, ParseError> {
        Ok(format!("Register({name})"))
    }
    fn build_placeholder(&mut self, _span: Span) -> Result<Self::Value, ParseError> {
        Ok("Placeholder".to_owned())
    }
    fn build_call(
        &mut self,
        name: String,
        args: Vec<Self::Value>,
        _span: Span,
    ) -> Result<Self::Value, ParseError> {
        Ok(format!("Call({name},{})", args.join(",")))
    }

    fn build_current_address(&mut self, _span: Span) -> Result<Self::Value, ParseError> {
        Ok("Dollar".to_string())
    }

    fn build_unary(
        &mut self,
        operator: package::ExvmOperatorKind,
        expr: Self::Value,
        _span: Span,
    ) -> Result<Self::Value, ParseError> {
        Ok(format!("Unary({operator:?},{expr})"))
    }

    fn build_binary(
        &mut self,
        operator: package::ExvmOperatorKind,
        left: Self::Value,
        right: Self::Value,
        _span: Span,
    ) -> Result<Self::Value, ParseError> {
        Ok(format!("Binary({operator:?},{left},{right})"))
    }

    fn build_ternary(
        &mut self,
        cond: Self::Value,
        then_expr: Self::Value,
        else_expr: Self::Value,
        _span: Span,
    ) -> Result<Self::Value, ParseError> {
        Ok(format!("Ternary({cond},{then_expr},{else_expr})"))
    }

    fn build_range(
        &mut self,
        start: Self::Value,
        end: Self::Value,
        step: Option<Self::Value>,
        inclusive: bool,
        _span: Span,
    ) -> Result<Self::Value, ParseError> {
        Ok(format!(
            "Range({},{},{},{})",
            if inclusive { "inclusive" } else { "exclusive" },
            start,
            end,
            step.unwrap_or_else(|| "None".to_string())
        ))
    }

    fn build_list(
        &mut self,
        elements: Vec<Self::Value>,
        _span: Span,
    ) -> Result<Self::Value, ParseError> {
        Ok(format!("List({})", elements.join(",")))
    }

    fn struct_literal_type_name(&self, value: &Self::Value) -> Option<(String, Span)> {
        for prefix in ["Identifier(", "Register("] {
            if let Some(rest) = value.strip_prefix(prefix) {
                let name = rest.strip_suffix(')')?.to_string();
                return Some((
                    name,
                    Span {
                        line: 0,
                        col_start: 0,
                        col_end: 0,
                    },
                ));
            }
        }
        None
    }

    fn build_struct_literal(
        &mut self,
        type_name: String,
        fields: Vec<(String, Self::Value)>,
        _span: Span,
    ) -> Result<Self::Value, ParseError> {
        let fields = fields
            .into_iter()
            .map(|(name, value)| format!("{name}:{value}"))
            .collect::<Vec<_>>()
            .join(",");
        Ok(format!("StructLiteral({type_name},{fields})"))
    }

    fn value_span(&self, _value: &Self::Value) -> Span {
        Span {
            line: 0,
            col_start: 0,
            col_end: 0,
        }
    }

    fn build_index(
        &mut self,
        base: Self::Value,
        index: Self::Value,
        _span: Span,
    ) -> Result<Self::Value, ParseError> {
        Ok(format!("Index({base},{index})"))
    }

    fn build_member(
        &mut self,
        base: Self::Value,
        field: String,
        _span: Span,
    ) -> Result<Self::Value, ParseError> {
        Ok(format!("Member({base},{field})"))
    }

    fn finish_value(&mut self, value: Self::Value) -> Result<Self::FinalOutput, ParseError> {
        Ok(value)
    }
}

#[test]
fn exvm_runtime_backend_abstraction_can_emit_non_expr_values() {
    let (tokens, end_span) = tokenize_core_expr_tokens("1+2*3", 1);
    let shape = run_exvm_expression_parser_program_with_backend(
        tokens,
        end_span,
        None,
        &[
            package::ExvmOpcode::BuildNumber as u8,
            package::ExvmOpcode::Advance as u8,
            package::ExvmOpcode::ConsumeOperator as u8,
            package::ExvmOperatorKind::Plus as u8,
            package::ExvmOpcode::BuildNumber as u8,
            package::ExvmOpcode::Advance as u8,
            package::ExvmOpcode::ConsumeOperator as u8,
            package::ExvmOperatorKind::Multiply as u8,
            package::ExvmOpcode::BuildNumber as u8,
            package::ExvmOpcode::Advance as u8,
            package::ExvmOpcode::BuildBinary as u8,
            package::ExvmOperatorKind::Multiply as u8,
            package::ExvmOpcode::BuildBinary as u8,
            package::ExvmOperatorKind::Plus as u8,
            package::ExvmOpcode::End as u8,
        ],
        ExvmExecutionBudgets::for_tokens(5),
        ExvmShapeBackend,
    )
    .expect("backend abstraction should support non-Expr emission");

    assert_eq!(
        shape,
        "Binary(Plus,Number(1),Binary(Multiply,Number(2),Number(3)))"
    );
}

#[test]
fn exvm_scalar_parser_owns_core_arithmetic_with_core_failpoint() {
    struct FailpointReset;

    impl Drop for FailpointReset {
        fn drop(&mut self) {
            CORE_EXPR_PARSER_FAILPOINT.with(|flag| flag.set(false));
        }
    }

    let _reset = FailpointReset;
    CORE_EXPR_PARSER_FAILPOINT.with(|flag| flag.set(true));

    for (source, expected_shape) in EXVM_SCALAR_ARITHMETIC_CONTRACT_CORPUS {
        let expr = parse_exvm_current(source)
            .unwrap_or_else(|err| panic!("strict EXVM scalar parse {source}: {}", err.message));

        assert_eq!(
            expression_contract_shape(&expr),
            *expected_shape,
            "strict EXVM scalar expression shape changed for {source}"
        );
    }
}

#[test]
fn exvm_operator_parser_owns_scalar_operator_tiers_with_core_failpoint() {
    struct FailpointReset;

    impl Drop for FailpointReset {
        fn drop(&mut self) {
            CORE_EXPR_PARSER_FAILPOINT.with(|flag| flag.set(false));
        }
    }

    let _reset = FailpointReset;
    CORE_EXPR_PARSER_FAILPOINT.with(|flag| flag.set(true));

    for (source, expected_shape) in EXVM_OPERATOR_CONTRACT_CORPUS {
        let expr = parse_exvm_current(source)
            .unwrap_or_else(|err| panic!("strict EXVM operator parse {source}: {}", err.message));

        assert_eq!(
            expression_contract_shape(&expr),
            *expected_shape,
            "strict EXVM operator expression shape changed for {source}"
        );
    }
}

#[test]
fn exvm_ternary_parser_owns_mathematical_conditionals_with_core_failpoint() {
    struct FailpointReset;

    impl Drop for FailpointReset {
        fn drop(&mut self) {
            CORE_EXPR_PARSER_FAILPOINT.with(|flag| flag.set(false));
        }
    }

    let _reset = FailpointReset;
    CORE_EXPR_PARSER_FAILPOINT.with(|flag| flag.set(true));

    for (source, expected_shape) in EXVM_TERNARY_CONTRACT_CORPUS {
        let expr = parse_exvm_current(source)
            .unwrap_or_else(|err| panic!("strict EXVM ternary parse {source}: {}", err.message));

        assert_eq!(
            expression_contract_shape(&expr),
            *expected_shape,
            "strict EXVM ternary expression shape changed for {source}"
        );
    }
}

#[test]
fn exvm_ternary_parser_preserves_missing_colon_diagnostic() {
    let err = parse_exvm_current("1 ? 2")
        .expect_err("strict EXVM ternary parser should reject missing colon");
    assert_eq!(err.message, "Missing ':' in conditional expression");
}

#[test]
fn exvm_ternary_parser_preserves_call_and_placeholder_nodes() {
    assert_eq!(
        expression_contract_shape(&parse_exvm_current("flag ? ? : value").unwrap()),
        "Ternary(Identifier,Placeholder,Identifier)"
    );
    assert_eq!(
        expression_contract_shape(&parse_exvm_current("flag ? .pick(1,2) : value").unwrap()),
        "Ternary(Identifier,Call(.pick,Number,Number),Identifier)"
    );
}

#[test]
fn exvm_range_list_parser_owns_nodes_with_core_failpoint() {
    struct FailpointReset;

    impl Drop for FailpointReset {
        fn drop(&mut self) {
            CORE_EXPR_PARSER_FAILPOINT.with(|flag| flag.set(false));
        }
    }

    let _reset = FailpointReset;
    CORE_EXPR_PARSER_FAILPOINT.with(|flag| flag.set(true));

    for (source, expected_shape) in EXVM_RANGE_LIST_CONTRACT_CORPUS {
        let expr = parse_exvm_current(source)
            .unwrap_or_else(|err| panic!("strict EXVM range/list parse {source}: {}", err.message));

        assert_eq!(
            expression_contract_shape(&expr),
            *expected_shape,
            "strict EXVM range/list expression shape changed for {source}"
        );
    }
}

#[test]
fn exvm_range_list_parser_preserves_malformed_diagnostics() {
    let list_err = parse_exvm_current("{1,2")
        .expect_err("strict EXVM list parser should reject missing close brace");
    assert_eq!(list_err.message, "Missing '}' in list literal");

    let range_err = parse_exvm_current("1..")
        .expect_err("strict EXVM range parser should reject missing range end");
    assert_eq!(range_err.message, "Unexpected end of expression");
}

#[test]
fn exvm_struct_access_parser_owns_nodes_with_core_failpoint() {
    struct FailpointReset;

    impl Drop for FailpointReset {
        fn drop(&mut self) {
            CORE_EXPR_PARSER_FAILPOINT.with(|flag| flag.set(false));
        }
    }

    let _reset = FailpointReset;
    CORE_EXPR_PARSER_FAILPOINT.with(|flag| flag.set(true));

    for (source, expected_shape) in EXVM_STRUCT_ACCESS_CONTRACT_CORPUS {
        let expr = parse_exvm_current(source).unwrap_or_else(|err| {
            panic!("strict EXVM struct/access parse {source}: {}", err.message)
        });

        assert_eq!(
            expression_contract_shape(&expr),
            *expected_shape,
            "strict EXVM struct/access expression shape changed for {source}"
        );
    }
}

#[test]
fn exvm_struct_access_parser_preserves_malformed_diagnostics() {
    let missing_colon = parse_exvm_current("Point{x 1}")
        .expect_err("strict EXVM struct parser should reject missing colon");
    assert_eq!(
        missing_colon.message,
        "Expected ':' after field name in struct literal"
    );

    let missing_struct_close = parse_exvm_current("Point{x:1")
        .expect_err("strict EXVM struct parser should reject missing close brace");
    assert_eq!(
        missing_struct_close.message,
        "Missing '}' in struct literal"
    );

    let missing_index_close = parse_exvm_current("arr[2")
        .expect_err("strict EXVM index parser should reject missing close bracket");
    assert_eq!(
        missing_index_close.message,
        "Missing ']' in index expression"
    );

    let missing_member = parse_exvm_current("arr[2].")
        .expect_err("strict EXVM member parser should reject missing member name");
    assert_eq!(missing_member.message, "Expected member name after '.'");
}

#[test]
fn exvm_struct_access_parser_preserves_call_and_placeholder_nodes() {
    assert_eq!(
        expression_contract_shape(&parse_exvm_current("items[?]").unwrap()),
        "Index(Identifier,Placeholder)"
    );
    assert_eq!(
        expression_contract_shape(&parse_exvm_current("item[0].value + .pick(1,2)").unwrap()),
        "Binary(Add,Member(Index(Identifier,Number),value),Call(.pick,Number,Number))"
    );
}

#[test]
fn exvm_interpreter_rejects_reserved_opcode_byte() {
    let (tokens, end_span) = tokenize_core_expr_tokens("1", 1);
    let err = run_exvm_expression_parser_program(
        tokens,
        end_span,
        None,
        &[0x80],
        ExvmExecutionBudgets::for_tokens(1),
    )
    .expect_err("reserved EXVM opcode should fail deterministically");

    assert_eq!(err.message, "invalid EXVM opcode 0x80 at pc=0");
}

#[test]
fn exvm_interpreter_rejects_unassigned_active_range_opcode_byte() {
    let (tokens, end_span) = tokenize_core_expr_tokens("1", 1);
    let err = run_exvm_expression_parser_program(
        tokens,
        end_span,
        None,
        &[0x05],
        ExvmExecutionBudgets::for_tokens(1),
    )
    .expect_err("unassigned EXVM opcode should fail deterministically");

    assert_eq!(err.message, "invalid EXVM opcode 0x05 at pc=0");
}

#[test]
fn exvm_interpreter_enforces_token_step_and_stack_budgets() {
    let (tokens, end_span) = tokenize_core_expr_tokens("1", 1);
    let token_err = run_exvm_expression_parser_program(
        tokens.clone(),
        end_span,
        None,
        &[package::ExvmOpcode::BuildNumber as u8],
        ExvmExecutionBudgets {
            max_steps: 64,
            max_token_count: 0,
            max_stack_depth: 1,
        },
    )
    .expect_err("EXVM token budget should fail");
    assert_eq!(token_err.message, "EXVM token budget exceeded (1/0)");

    let step_err = run_exvm_expression_parser_program(
        tokens.clone(),
        end_span,
        None,
        crate::vm_opcore::expression_parser_program(),
        ExvmExecutionBudgets {
            max_steps: 1,
            max_token_count: 1,
            max_stack_depth: 1,
        },
    )
    .expect_err("EXVM step budget should fail");
    assert_eq!(step_err.message, "EXVM step budget exceeded (1/1)");

    let stack_err = run_exvm_expression_parser_program(
        tokens,
        end_span,
        None,
        &[package::ExvmOpcode::BuildNumber as u8],
        ExvmExecutionBudgets {
            max_steps: 64,
            max_token_count: 1,
            max_stack_depth: 0,
        },
    )
    .expect_err("EXVM output stack budget should fail");
    assert_eq!(stack_err.message, "EXVM output stack depth exceeded (1/0)");
}

#[test]
fn exvm_interpreter_bounds_expression_recursion() {
    let source = format!("{}1{}", "(".repeat(64), ")".repeat(64));
    let error = parse_exvm_current(&source).expect_err("nested syntax must be bounded");
    assert_eq!(
        error.message,
        "EXVM expression recursion depth exceeded (64)"
    );
    assert_eq!(error.span.line, 1);
}

#[test]
fn exvm_interpreter_rejects_return_without_call_and_missing_end() {
    let (tokens, end_span) = tokenize_core_expr_tokens("1", 1);
    let return_err = run_exvm_expression_parser_program(
        tokens.clone(),
        end_span,
        None,
        &[0x04],
        ExvmExecutionBudgets::for_tokens(1),
    )
    .expect_err("EXVM Return without Call should fail deterministically");
    assert_eq!(return_err.message, "EXVM return without call");

    let missing_end_err = run_exvm_expression_parser_program(
        tokens,
        end_span,
        None,
        &[package::ExvmOpcode::BuildNumber as u8],
        ExvmExecutionBudgets::for_tokens(1),
    )
    .expect_err("EXVM missing End should fail deterministically");
    assert_eq!(missing_end_err.message, "EXVM program missing End opcode");
}

#[test]
fn runtime_expression_parser_rejects_missing_ternary_colon_directly() {
    let err = parse_exvm_current("1 ? 2").expect_err("missing ternary ':' should fail");
    assert!(
        err.message
            .contains("Missing ':' in conditional expression"),
        "unexpected message: {}",
        err.message
    );
}

#[test]
fn runtime_expression_parser_rejects_unexpected_primary_token_directly() {
    let err = parse_exvm_current(",1").expect_err("unexpected leading comma should fail");
    assert!(
        err.message.contains("Unexpected token in expression"),
        "unexpected message: {}",
        err.message
    );
}

#[test]
fn runtime_expression_parser_honors_operator_precedence_directly() {
    let expr = parse_exvm_current("1+2*3").expect("direct runtime parser should parse expression");

    match expr {
        Expr::Binary {
            op: BinaryOp::Add,
            left,
            right,
            ..
        } => {
            assert!(matches!(*left, Expr::Number(_, _)));
            assert!(matches!(
                *right,
                Expr::Binary {
                    op: BinaryOp::Multiply,
                    ..
                }
            ));
        }
        other => panic!("expected add-with-multiply-right AST, got {other:?}"),
    }
}

#[test]
fn runtime_expression_parser_rejects_bracket_tuple_indirect_long_forms() {
    let err = parse_exvm_current("[$20,X]")
        .expect_err("direct runtime parser should reject bracket operand forms");

    assert_eq!(err.message, "Unexpected token in expression");
    assert_eq!(err.span.col_start, 1);
}

#[test]
fn runtime_expression_parser_parses_index_member_postfix_chain() {
    let expr =
        parse_exvm_current("arr[2].len").expect("direct runtime parser should parse postfix chain");

    match expr {
        Expr::Member { base, field, .. } => {
            assert_eq!(field, "len");
            assert!(matches!(*base, Expr::Index { .. }));
        }
        other => panic!("expected member expression, got {other:?}"),
    }
}

#[test]
fn runtime_expression_parser_rejects_postfix_indirect_tuple_for_68k_addressing() {
    let err = parse_exvm_current("4(A0,D1.W)")
        .expect_err("direct runtime parser should reject m68k postfix operand forms");

    assert_eq!(err.message, "Unexpected trailing tokens");
    assert_eq!(err.span.col_start, 2);
}

#[test]
fn runtime_expression_parser_rejects_postincrement_indirect_for_68k_addressing() {
    let err = parse_exvm_current("(A0)+")
        .expect_err("direct runtime parser should reject m68k postincrement operands");

    assert_eq!(err.message, "Unexpected end of expression");
    assert_eq!(err.span.col_start, 6);
}

#[test]
fn runtime_expression_parser_parses_call_with_list_and_placeholder_args() {
    let expr = parse_exvm_current(".pick({1,2},?)").expect("current EXVM should parse call");

    match expr {
        Expr::Call { name, args, .. } => {
            assert_eq!(name, ".pick");
            assert_eq!(args.len(), 2);
            assert!(matches!(args[0], Expr::List(_, _)));
            assert!(matches!(args[1], Expr::Placeholder(_)));
        }
        other => panic!("expected call expression, got {other:?}"),
    }
}

#[test]
fn runtime_expression_parser_parses_struct_literal_expression() {
    let expr = parse_exvm_current("Point{x:1,y:2}.x")
        .expect("direct runtime parser should parse struct literal");

    match expr {
        Expr::Member { base, field, .. } => {
            assert_eq!(field, "x");
            assert!(matches!(*base, Expr::StructLiteral { .. }));
        }
        other => panic!("expected struct-literal member expression, got {other:?}"),
    }
}

#[test]
fn runtime_expression_parser_directly_parses_string_literal_expression() {
    let expr = parse_exvm_current("\"ok\"").expect("current EXVM should parse string literal");

    assert_eq!(expression_contract_shape(&expr), "String");
}

#[test]
fn runtime_expression_generic_value_nodes_parse_but_reject_scalar_vm_compile() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_parser_contracts.clear();
    chunks.expr_contracts.clear();
    let mut parser_contract =
        expr_parser_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    parser_contract.opcode_version = EXVM_OPCODE_VERSION;
    chunks.expr_parser_contracts.push(parser_contract);
    let mut expr_contract = expr_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    expr_contract.opcode_version = EXPR_VM_OPCODE_VERSION_V1;
    chunks.expr_contracts.push(expr_contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let mut ctx = TestAssemblerContext::new();
    ctx.value_symbols
        .insert("arr".to_string(), AsmValue::List(vec![10, 20, 30]));
    ctx.value_symbols
        .insert("Point".to_string(), point_struct_value());

    let boundary_cases = [
        ("{1,2}", "List cannot be evaluated as scalar expression"),
        (
            "Point{x:1,y:2}",
            "Struct instance cannot be evaluated as scalar expression",
        ),
        ("1..4", "Range cannot be evaluated as scalar expression"),
    ];

    for (source, message) in boundary_cases {
        let (tokens, end_span) = tokenize_core_expr_tokens(source, 1);
        let program = model
            .parse_expression_program_for_assembler("m6502", None, tokens, end_span, None)
            .unwrap_or_else(|err| {
                panic!("generic value program compile {source}: {}", err.message)
            });
        let err = model
            .evaluate_portable_expression_program_with_contract_for_assembler(
                "m6502", None, &program, &ctx,
            )
            .expect_err(
                "irreducible structural scalar value should fail at the RequireScalar boundary",
            );
        assert!(
            err.to_string().contains(message),
            "unexpected boundary diagnostic for {source}: {err}"
        );
    }

    let reduction_cases = [("arr[2]", 30), ("Point{x:1,y:2}.x", 1)];

    for (source, expected_value) in reduction_cases {
        let (tokens, end_span) = tokenize_core_expr_tokens(source, 1);
        let program = model
            .parse_expression_program_for_assembler("m6502", None, tokens, end_span, None)
            .unwrap_or_else(|err| {
                panic!("generic value program compile {source}: {}", err.message)
            });
        let evaluation = model
            .evaluate_portable_expression_program_with_contract_for_assembler(
                "m6502", None, &program, &ctx,
            )
            .unwrap_or_else(|err| panic!("generic value scalar reduction {source}: {err}"));
        assert_eq!(evaluation.value, expected_value);
    }
}

#[test]
fn execution_model_expr_parser_contract_resolution_prefers_dialect_then_cpu_then_family() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_parser_contracts.clear();
    chunks
        .expr_parser_contracts
        .push(expr_parser_contract_for_test(ScopedOwner::Family(
            "mos6502".to_string(),
        )));
    let mut cpu_contract = expr_parser_contract_for_test(ScopedOwner::Cpu("m6502".to_string()));
    cpu_contract.opcode_version = EXVM_OPCODE_VERSION;
    chunks.expr_parser_contracts.push(cpu_contract);
    let mut dialect_contract =
        expr_parser_contract_for_test(ScopedOwner::Dialect("transparent".to_string()));
    dialect_contract.diagnostics.invalid_expression_program = "otp003".to_string();
    chunks.expr_parser_contracts.push(dialect_contract);

    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let contract = model
        .resolve_expr_parser_contract("m6502", None)
        .expect("expr parser contract resolution")
        .expect("expr parser contract should resolve");
    assert_eq!(contract.opcode_version, EXVM_OPCODE_VERSION);
    assert_eq!(contract.diagnostics.invalid_expression_program, "otp003");
}

#[test]
fn execution_model_statement_parser_vm_expr_subcall_contract_validation_is_runtime_mediated() {
    let registry = mos6502_family_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    model
        .ensure_statement_parser_vm_expr_subcall_contract_for_assembler("m6502", None)
        .expect("default expression parser contract should support opasm subcalls");

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_parser_contracts.clear();
    let missing_model =
        HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let err = missing_model
        .ensure_statement_parser_vm_expr_subcall_contract_for_assembler("m6502", None)
        .expect_err("missing expression parser contract should reject v2 subcall");
    assert!(err
        .to_string()
        .contains(DIAG_PARSER_OPASM_UNKNOWN_SUBCALL_CONTRACT));

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_parser_contracts.clear();
    let mut contract = expr_parser_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    contract.opcode_version = EXVM_OPCODE_VERSION.saturating_add(1);
    chunks.expr_parser_contracts.push(contract);
    let mismatch_model =
        HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let err = mismatch_model
        .ensure_statement_parser_vm_expr_subcall_contract_for_assembler("m6502", None)
        .expect_err("expression parser contract version mismatch should reject v2 subcall");
    assert!(err
        .to_string()
        .contains(DIAG_PARSER_OPASM_SUBCALL_VERSION_MISMATCH));
}

#[test]
fn execution_model_parse_expression_program_for_assembler_uses_expr_parser_contract() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_parser_contracts.clear();
    let mut contract = expr_parser_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    contract.opcode_version = EXVM_OPCODE_VERSION.saturating_add(1);
    chunks.expr_parser_contracts.push(contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let (tokens, end_span) = tokenize_core_expr_tokens("1+2", 1);
    let err = model
        .parse_expression_program_for_assembler("m6502", None, tokens, end_span, None)
        .expect_err("unsupported expr parser contract version should fail");
    assert!(err
        .message
        .contains("unsupported expression parser contract opcode version"));
}

#[test]
fn execution_model_compile_expression_program_parser_vm_opt_in_matches_host_semantics() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let (host_tokens, host_end_span) = tokenize_core_expr_tokens("1 ? $+1 : target", 1);
    let (opt_in_tokens, opt_in_end_span) = tokenize_core_expr_tokens("1 ? $+1 : target", 1);

    let host_program = model
        .compile_expression_program_for_assembler("m6502", None, host_tokens, host_end_span, None)
        .expect("host compile should succeed");
    let opt_in_program = model
        .compile_expression_program_with_parser_vm_opt_in_for_assembler(
            "m6502",
            None,
            opt_in_tokens,
            opt_in_end_span,
            None,
            Some(EXVM_OPCODE_VERSION),
        )
        .expect("opt-in compile should succeed");

    assert_eq!(opt_in_program, host_program);

    let mut ctx = TestAssemblerContext::new();
    ctx.addr = 0x2000;
    ctx.values.insert("target".to_string(), 7);

    let host_eval = model
        .evaluate_portable_expression_program_with_contract_for_assembler(
            "m6502",
            None,
            &host_program,
            &ctx,
        )
        .expect("host eval should succeed");
    let opt_in_eval = model
        .evaluate_portable_expression_program_with_contract_for_assembler(
            "m6502",
            None,
            &opt_in_program,
            &ctx,
        )
        .expect("opt-in eval should succeed");

    assert_eq!(host_eval.value, 0x2001);
    assert_eq!(opt_in_eval, host_eval);
}

#[test]
fn execution_model_compile_expression_program_parser_vm_opt_in_matches_host_semantics_corpus() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let corpus = [
        "1+2*3",
        "$+1",
        "1 ? $2A : $55",
        "(<$1234) + (>$1234)",
        "target-1",
        "((1 << 3) | 2) & $ff",
    ];

    let mut ctx = TestAssemblerContext::new();
    ctx.addr = 0x2000;
    ctx.values.insert("target".to_string(), 7);

    for (index, expr) in corpus.iter().enumerate() {
        let line_num = (index as u32).saturating_add(1);
        let (host_tokens, host_end_span) = tokenize_core_expr_tokens(expr, line_num);
        let (opt_in_tokens, opt_in_end_span) = tokenize_core_expr_tokens(expr, line_num);

        let host_program = model
            .compile_expression_program_for_assembler(
                "m6502",
                None,
                host_tokens,
                host_end_span,
                None,
            )
            .expect("host compile should succeed");
        let opt_in_program = model
            .compile_expression_program_with_parser_vm_opt_in_for_assembler(
                "m6502",
                None,
                opt_in_tokens,
                opt_in_end_span,
                None,
                Some(EXVM_OPCODE_VERSION),
            )
            .expect("opt-in compile should succeed");

        assert_eq!(
            opt_in_program, host_program,
            "program mismatch for expression {expr:?}"
        );

        let host_eval = model
            .evaluate_portable_expression_program_with_contract_for_assembler(
                "m6502",
                None,
                &host_program,
                &ctx,
            )
            .expect("host eval should succeed");
        let opt_in_eval = model
            .evaluate_portable_expression_program_with_contract_for_assembler(
                "m6502",
                None,
                &opt_in_program,
                &ctx,
            )
            .expect("opt-in eval should succeed");

        assert_eq!(
            opt_in_eval, host_eval,
            "evaluation mismatch for expression {expr:?}"
        );
    }
}

#[test]
fn execution_model_compile_expression_program_parser_vm_opt_in_rejects_unknown_opcode_version() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let (tokens, end_span) = tokenize_core_expr_tokens("1+2*3", 1);
    let err = model
        .compile_expression_program_with_parser_vm_opt_in_for_assembler(
            "m6502",
            None,
            tokens,
            end_span,
            None,
            Some(EXVM_OPCODE_VERSION.saturating_add(1)),
        )
        .expect_err("unknown EXVM opcode version should fail");
    assert!(err
        .message
        .to_ascii_lowercase()
        .contains("unsupported exvm opcode version"));
}

#[test]
fn execution_model_motorola68000_authoritative_parser_uses_vm_expr_parser_by_default() {
    struct FailpointReset;

    impl Drop for FailpointReset {
        fn drop(&mut self) {
            CORE_EXPR_PARSER_FAILPOINT.with(|flag| flag.set(false));
        }
    }

    let _reset = FailpointReset;
    CORE_EXPR_PARSER_FAILPOINT.with(|flag| flag.set(true));

    let registry = mos6502_and_motorola68000_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let opt_in = vec!["motorola68000".to_string()];
    let (default_tokens, default_end_span) = tokenize_core_expr_tokens("1+2", 1);
    let default_program = model
        .compile_expression_program_for_assembler(
            "m68000",
            None,
            default_tokens,
            default_end_span,
            None,
        )
        .expect("authoritative motorola68000 parser should use EXVM by default");
    let (opt_in_tokens, opt_in_end_span) = tokenize_core_expr_tokens("1+2", 1);
    let opt_in_program = model
        .compile_expression_program_with_parser_vm_rollout_overrides_for_assembler(
            "m68000",
            None,
            &opt_in,
            &[],
            opt_in_tokens,
            opt_in_end_span,
            None,
            None,
        )
        .expect("explicit motorola68000 parser opt-in should still route through EXVM");
    assert!(
        !default_program.code.is_empty(),
        "authoritative motorola68000 parser path should emit a portable expr program"
    );
    assert_eq!(default_program, opt_in_program);
}

#[test]
fn execution_model_motorola68000_parser_force_host_overrides_authoritative_default() {
    struct FailpointReset;

    impl Drop for FailpointReset {
        fn drop(&mut self) {
            CORE_EXPR_PARSER_FAILPOINT.with(|flag| flag.set(false));
        }
    }

    let _reset = FailpointReset;
    CORE_EXPR_PARSER_FAILPOINT.with(|flag| flag.set(true));

    let registry = mos6502_and_motorola68000_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let force_host = vec!["motorola68000".to_string()];
    let (tokens, end_span) = tokenize_core_expr_tokens("1+2", 1);
    let err = model
        .compile_expression_program_with_parser_vm_rollout_overrides_for_assembler(
            "m68000",
            None,
            &[],
            &force_host,
            tokens,
            end_span,
            None,
            None,
        )
        .expect_err("force-host override should beat authoritative motorola68000 parser default");
    assert!(
        err.message.contains("core expression parser failpoint"),
        "unexpected force-host parser diagnostic: {}",
        err.message
    );
}

#[test]
fn execution_model_motorola68000_authoritative_parser_matches_host_for_audited_fragments() {
    let cases = motorola68000_expression_parser_parity_cases();
    let registry = mos6502_and_motorola68000_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let force_host = vec!["motorola68000".to_string()];

    let mut ctx = TestAssemblerContext::new();
    ctx.addr = 0x1000;
    ctx.values.insert("branchExtLoop".to_string(), 0x10b0);

    for (relative_path, cpu_id, line_num, expr_source) in cases {
        let (host_tokens, host_end_span) = tokenize_core_expr_tokens(expr_source, line_num);
        let (opt_in_tokens, opt_in_end_span) = tokenize_core_expr_tokens(expr_source, line_num);

        let host_program = model
            .compile_expression_program_with_parser_vm_rollout_overrides_for_assembler(
                cpu_id,
                None,
                &[],
                &force_host,
                host_tokens,
                host_end_span,
                None,
                None,
            )
            .unwrap_or_else(|err| {
                panic!(
                    "host parser compile failed for {}:{} on {} expr {:?}: {}",
                    relative_path, line_num, cpu_id, expr_source, err.message
                )
            });
        let opt_in_program = model
            .compile_expression_program_for_assembler(
                cpu_id,
                None,
                opt_in_tokens,
                opt_in_end_span,
                None,
            )
            .unwrap_or_else(|err| {
                panic!(
                    "vm parser compile failed for {}:{} on {} expr {:?}: {}",
                    relative_path, line_num, cpu_id, expr_source, err.message
                )
            });

        assert_eq!(
            opt_in_program, host_program,
            "motorola68000 expr parser parity mismatch for {}:{} on {} expr {:?}",
            relative_path, line_num, cpu_id, expr_source
        );

        let host_eval = model
            .evaluate_portable_expression_program_with_contract_for_assembler(
                cpu_id,
                None,
                &host_program,
                &ctx,
            )
            .unwrap_or_else(|err| {
                panic!(
                    "host eval failed for {}:{} on {} expr {:?}: {}",
                    relative_path, line_num, cpu_id, expr_source, err
                )
            });
        let opt_in_eval = model
            .evaluate_portable_expression_program_with_contract_for_assembler(
                cpu_id,
                None,
                &opt_in_program,
                &ctx,
            )
            .unwrap_or_else(|err| {
                panic!(
                    "vm eval failed for {}:{} on {} expr {:?}: {}",
                    relative_path, line_num, cpu_id, expr_source, err
                )
            });

        assert_eq!(
            opt_in_eval, host_eval,
            "motorola68000 expr eval parity mismatch for {}:{} on {} expr {:?}",
            relative_path, line_num, cpu_id, expr_source
        );
    }
}

#[test]
fn execution_model_motorola68000_authoritative_parser_reports_deterministic_non_goals() {
    let registry = mos6502_and_motorola68000_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let cases = [
        (
            "m68000",
            "?",
            DIAG_EXPR_UNSUPPORTED_FEATURE,
            "Placeholder cannot be evaluated as scalar expression",
        ),
        (
            "m68000",
            ".pick({1,2},?)",
            DIAG_EXPR_EVAL_FAILURE,
            "Unknown compile-time function call",
        ),
        (
            "m68080",
            "?",
            DIAG_EXPR_UNSUPPORTED_FEATURE,
            "Placeholder cannot be evaluated as scalar expression",
        ),
        (
            "m68080",
            ".pick({1,2},?)",
            DIAG_EXPR_EVAL_FAILURE,
            "Unknown compile-time function call",
        ),
    ];

    for (cpu_id, expr_source, expected_code, expected_message) in cases {
        let (tokens, end_span) = tokenize_core_expr_tokens(expr_source, 1);
        let err = model
            .compile_expression_program_for_assembler(cpu_id, None, tokens, end_span, None)
            .expect_err("authoritative motorola68000 parser should keep non-goals explicit");

        assert_eq!(
            err.message,
            format!("{expected_code}: {expected_message}"),
            "motorola68000 non-goal diagnostic changed for {} expr {:?}: {}",
            cpu_id,
            expr_source,
            err.message
        );
    }
}

#[test]
fn execution_model_motorola68000_eval_direct_stage_respects_budgets_and_symbol_stability() {
    let registry = mos6502_and_motorola68000_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    let mut m68000_contract = expr_contract_for_test(ScopedOwner::Cpu("m68000".to_string()));
    m68000_contract.max_eval_steps = 0;
    chunks.expr_contracts.push(m68000_contract);
    let mut m68080_contract = expr_contract_for_test(ScopedOwner::Cpu("m68080".to_string()));
    m68080_contract.max_eval_steps = 0;
    chunks.expr_contracts.push(m68080_contract);
    let budget_model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let expr = Expr::Binary {
        op: BinaryOp::Add,
        left: Box::new(Expr::Number("1".to_string(), Span::default())),
        right: Box::new(Expr::Number("2".to_string(), Span::default())),
        span: Span::default(),
    };
    let ctx = TestAssemblerContext::new();

    for cpu_id in ["m68000", "m68080"] {
        let err = evaluate_expression_for_assembler(&budget_model, cpu_id, None, &expr, &ctx)
            .expect_err("motorola68000 direct eval stage should enforce expr budgets");
        assert!(
            err.to_ascii_lowercase().contains("ope007"),
            "expected expr budget diagnostic for {cpu_id}, got: {err}"
        );
    }

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let ident = Expr::Identifier("target".to_string(), Span::default());
    let mut ctx = TestAssemblerContext::new();
    ctx.values.insert("target".to_string(), 0x2a);
    ctx.finalized.insert("target".to_string(), false);

    assert!(
        expression_has_unstable_symbols_for_assembler(&model, "m68080", None, &ident, &ctx)
            .expect("motorola68000 unstable-symbol scan should succeed"),
        "expected unfinalized motorola68000 family symbol to remain unstable"
    );

    ctx.finalized.insert("target".to_string(), true);
    assert!(
        !expression_has_unstable_symbols_for_assembler(&model, "m68080", None, &ident, &ctx)
            .expect("motorola68000 finalized-symbol scan should succeed"),
        "expected finalized motorola68000 family symbol to stop reporting unstable"
    );
}

#[test]
fn exvm_scalar_leaf_current_runtime_parses_leaf_and_grouping_contract_corpus() {
    let cases = [
        ("1", "Number"),
        ("value", "Identifier"),
        ("$", "Dollar"),
        ("(1)", "Number"),
        ("((value))", "Identifier"),
    ];

    for (source, expected_shape) in cases {
        let expr = parse_exvm_current(source)
            .unwrap_or_else(|err| panic!("EXVM current leaf parse {source}: {}", err.message));
        assert_eq!(
            expression_contract_shape(&expr),
            expected_shape,
            "EXVM current leaf/grouping shape changed for {source}"
        );
    }
}

#[test]
fn exvm_scalar_current_runtime_parses_unary_and_arithmetic_contract_corpus() {
    let cases = [
        ("+value", "Unary(Plus,Identifier)"),
        ("-value", "Unary(Minus,Identifier)"),
        ("<addr", "Unary(Low,Identifier)"),
        (">addr", "Unary(High,Identifier)"),
        ("~mask", "Unary(BitNot,Identifier)"),
        ("!flag", "Unary(LogicNot,Identifier)"),
        (
            "1 + 2 * 3 ** 4",
            "Binary(Add,Number,Binary(Multiply,Number,Binary(Power,Number,Number)))",
        ),
        (
            "2 ** 3 ** 2",
            "Binary(Power,Number,Binary(Power,Number,Number))",
        ),
        (
            "9 / 3 + 7 % 4",
            "Binary(Add,Binary(Divide,Number,Number),Binary(Mod,Number,Number))",
        ),
    ];

    for (source, expected_shape) in cases {
        let expr = parse_exvm_current(source).unwrap_or_else(|err| {
            panic!("EXVM current arithmetic parse {source}: {}", err.message)
        });
        assert_eq!(
            expression_contract_shape(&expr),
            expected_shape,
            "EXVM current unary/arithmetic shape changed for {source}"
        );
    }
}

#[test]
fn exvm_operator_current_runtime_parses_scalar_operator_contract_corpus() {
    for (source, expected_shape) in EXVM_OPERATOR_CONTRACT_CORPUS {
        let expr = parse_exvm_current(source)
            .unwrap_or_else(|err| panic!("EXVM current operator parse {source}: {}", err.message));
        assert_eq!(
            expression_contract_shape(&expr),
            *expected_shape,
            "EXVM current operator shape changed for {source}"
        );
    }
}

#[test]
fn exvm_ternary_current_runtime_parses_contract_corpus() {
    for (source, expected_shape) in EXVM_TERNARY_CONTRACT_CORPUS {
        let expr = parse_exvm_current(source)
            .unwrap_or_else(|err| panic!("EXVM current ternary parse {source}: {}", err.message));
        assert_eq!(
            expression_contract_shape(&expr),
            *expected_shape,
            "EXVM current ternary shape changed for {source}"
        );
    }
}

#[test]
fn exvm_range_list_current_runtime_parses_contract_corpus() {
    for (source, expected_shape) in EXVM_RANGE_LIST_CONTRACT_CORPUS {
        let expr = parse_exvm_current(source).unwrap_or_else(|err| {
            panic!("EXVM current range/list parse {source}: {}", err.message)
        });
        assert_eq!(
            expression_contract_shape(&expr),
            *expected_shape,
            "EXVM current range/list shape changed for {source}"
        );
    }
}

#[test]
fn exvm_struct_access_current_runtime_parses_contract_corpus() {
    for (source, expected_shape) in EXVM_STRUCT_ACCESS_CONTRACT_CORPUS {
        let expr = parse_exvm_current(source).unwrap_or_else(|err| {
            panic!("EXVM current struct/access parse {source}: {}", err.message)
        });
        assert_eq!(
            expression_contract_shape(&expr),
            *expected_shape,
            "EXVM current struct/access shape changed for {source}"
        );
    }
}

#[test]
fn runtime_expression_eval_scalar_current_contract_compiles_and_evaluates_arithmetic_end_to_end() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_parser_contracts.clear();
    chunks.expr_contracts.clear();
    let mut contract = expr_parser_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    contract.opcode_version = EXVM_OPCODE_VERSION;
    chunks.expr_parser_contracts.push(contract);
    let mut expr_contract = expr_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    expr_contract.opcode_version = EXPR_VM_OPCODE_VERSION_V1;
    chunks.expr_contracts.push(expr_contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let mut ctx = TestAssemblerContext::new();
    ctx.values.insert("value".to_string(), 99);
    ctx.addr = 0x2345;

    let cases = [
        ("1 + 2 * 3 ** 2", 19),
        ("-value + 5", -94),
        ("$ + 1", 0x2346),
    ];

    for (source, expected_value) in cases {
        let (tokens, end_span) = tokenize_core_expr_tokens(source, 1);
        let program = model
            .parse_expression_program_for_assembler("m6502", None, tokens, end_span, None)
            .unwrap_or_else(|err| panic!("EXVM current compile {source}: {}", err.message));
        assert_eq!(
            program.opcode_version, EXPR_VM_OPCODE_VERSION_V1,
            "EXPR v1 program version changed for {source}"
        );
        let evaluation = model
            .evaluate_portable_expression_program_with_contract_for_assembler(
                "m6502", None, &program, &ctx,
            )
            .unwrap_or_else(|err| panic!("EXVM current eval {source}: {err}"));
        assert_eq!(
            evaluation.value, expected_value,
            "EXVM current evaluation changed for {source}"
        );
    }
}

#[test]
fn runtime_expression_eval_full_scalar_current_contract_compiles_and_evaluates_operator_and_ternary_forms(
) {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_parser_contracts.clear();
    chunks.expr_contracts.clear();
    let mut parser_contract =
        expr_parser_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    parser_contract.opcode_version = EXVM_OPCODE_VERSION;
    chunks.expr_parser_contracts.push(parser_contract);
    let mut expr_contract = expr_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    expr_contract.opcode_version = EXPR_VM_OPCODE_VERSION_V1;
    chunks.expr_contracts.push(expr_contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let cases = [
        ("1 << 2 == 4 || 0", HashMap::new(), 1),
        (
            "mask & flag | extra ^ invert",
            HashMap::from([
                ("mask".to_string(), 6),
                ("flag".to_string(), 3),
                ("extra".to_string(), 1),
                ("invert".to_string(), 2),
            ]),
            3,
        ),
        (
            "flag ? zero ? 8 : 9 : 10",
            HashMap::from([("flag".to_string(), 1), ("zero".to_string(), 0)]),
            9,
        ),
    ];

    for (source, values, expected_value) in cases {
        let (tokens, end_span) = tokenize_core_expr_tokens(source, 1);
        let program = model
            .parse_expression_program_for_assembler("m6502", None, tokens, end_span, None)
            .unwrap_or_else(|err| panic!("EXPR v1 full-scalar compile {source}: {}", err.message));
        assert_eq!(
            program.opcode_version, EXPR_VM_OPCODE_VERSION_V1,
            "EXPR v1 program version changed for {source}"
        );

        let mut ctx = TestAssemblerContext::new();
        ctx.values = values;
        let evaluation = model
            .evaluate_portable_expression_program_with_contract_for_assembler(
                "m6502", None, &program, &ctx,
            )
            .unwrap_or_else(|err| panic!("EXPR v1 full-scalar eval {source}: {err}"));
        assert_eq!(evaluation.value, expected_value);
    }
}

#[test]
fn runtime_expression_eval_direct_stage_preserves_current_address_and_unstable_symbol_behavior_under_expr_current_contract(
) {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_contracts.clear();
    let mut expr_contract = expr_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    expr_contract.opcode_version = EXPR_VM_OPCODE_VERSION_V1;
    chunks.expr_contracts.push(expr_contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let expr = Expr::Binary {
        op: BinaryOp::Add,
        left: Box::new(Expr::Dollar(Span::default())),
        right: Box::new(Expr::Number("1".to_string(), Span::default())),
        span: Span::default(),
    };
    let mut ctx = TestAssemblerContext::new();
    ctx.addr = 0x2000;
    let value = evaluate_expression_for_assembler(&model, "m6502", None, &expr, &ctx)
        .expect("direct eval stage should honor EXPR v1 scalar contract");
    assert_eq!(value, 0x2001);

    let unstable = expression_has_unstable_symbols_for_assembler(
        &model,
        "m6502",
        None,
        &Expr::Identifier("forward_label".to_string(), Span::default()),
        &ctx,
    )
    .expect("direct unstable-symbol stage should honor EXPR v1 scalar contract");
    assert!(unstable);
}

#[test]
fn runtime_expression_eval_direct_stage_supports_full_scalar_grammar_under_expr_current_contract() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_contracts.clear();
    let mut expr_contract = expr_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    expr_contract.opcode_version = EXPR_VM_OPCODE_VERSION_V1;
    chunks.expr_contracts.push(expr_contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let cases = [
        (
            Expr::Binary {
                op: BinaryOp::LogicOr,
                left: Box::new(Expr::Binary {
                    op: BinaryOp::Eq,
                    left: Box::new(Expr::Binary {
                        op: BinaryOp::Shl,
                        left: Box::new(Expr::Number("1".to_string(), Span::default())),
                        right: Box::new(Expr::Number("2".to_string(), Span::default())),
                        span: Span::default(),
                    }),
                    right: Box::new(Expr::Number("4".to_string(), Span::default())),
                    span: Span::default(),
                }),
                right: Box::new(Expr::Number("0".to_string(), Span::default())),
                span: Span::default(),
            },
            HashMap::new(),
            1,
        ),
        (
            Expr::Ternary {
                cond: Box::new(Expr::Identifier("flag".to_string(), Span::default())),
                then_expr: Box::new(Expr::Number("1".to_string(), Span::default())),
                else_expr: Box::new(Expr::Number("0".to_string(), Span::default())),
                span: Span::default(),
            },
            HashMap::from([("flag".to_string(), 1)]),
            1,
        ),
    ];

    for (expr, values, expected_value) in cases {
        let mut ctx = TestAssemblerContext::new();
        ctx.values = values;
        let value = evaluate_expression_for_assembler(&model, "m6502", None, &expr, &ctx)
            .expect("direct eval stage should use EXPR v1 for the full scalar grammar");
        assert_eq!(value, expected_value);
    }
}

#[test]
fn runtime_expression_eval_direct_stage_supports_structural_reductions_and_boundaries_under_expr_current_contract(
) {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_contracts.clear();
    let mut expr_contract = expr_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    expr_contract.opcode_version = EXPR_VM_OPCODE_VERSION_V1;
    chunks.expr_contracts.push(expr_contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let mut ctx = TestAssemblerContext::new();
    ctx.value_symbols
        .insert("arr".to_string(), AsmValue::List(vec![10, 20, 30]));
    ctx.value_symbols
        .insert("Point".to_string(), point_struct_value());

    let reduction_cases = [
        (
            Expr::Index {
                base: Box::new(Expr::Identifier("arr".to_string(), Span::default())),
                index: Box::new(Expr::Number("1".to_string(), Span::default())),
                span: Span::default(),
            },
            20,
        ),
        (
            Expr::Member {
                base: Box::new(Expr::Identifier("Point".to_string(), Span::default())),
                field: "y".to_string(),
                span: Span::default(),
            },
            1,
        ),
        (
            Expr::Member {
                base: Box::new(Expr::StructLiteral {
                    type_name: "Point".to_string(),
                    fields: vec![
                        (
                            "x".to_string(),
                            Expr::Number("4".to_string(), Span::default()),
                        ),
                        (
                            "y".to_string(),
                            Expr::Number("7".to_string(), Span::default()),
                        ),
                    ],
                    span: Span::default(),
                }),
                field: "x".to_string(),
                span: Span::default(),
            },
            4,
        ),
    ];

    for (expr, expected_value) in reduction_cases {
        let value = evaluate_expression_for_assembler(&model, "m6502", None, &expr, &ctx)
            .expect("structural direct-stage reduction should succeed under EXPR v1");
        assert_eq!(value, expected_value);
    }

    let boundary_cases = [
        (
            Expr::Identifier("arr".to_string(), Span::default()),
            "List cannot be evaluated as scalar expression",
        ),
        (
            Expr::Range {
                start: Box::new(Expr::Number("1".to_string(), Span::default())),
                end: Box::new(Expr::Number("4".to_string(), Span::default())),
                step: None,
                inclusive: false,
                span: Span::default(),
            },
            "Range cannot be evaluated as scalar expression",
        ),
        (
            Expr::StructLiteral {
                type_name: "Point".to_string(),
                fields: vec![
                    (
                        "x".to_string(),
                        Expr::Number("1".to_string(), Span::default()),
                    ),
                    (
                        "y".to_string(),
                        Expr::Number("2".to_string(), Span::default()),
                    ),
                ],
                span: Span::default(),
            },
            "Struct instance cannot be evaluated as scalar expression",
        ),
    ];

    for (expr, expected_message) in boundary_cases {
        let err = evaluate_expression_for_assembler(&model, "m6502", None, &expr, &ctx)
            .expect_err("irreducible structural value should fail at the scalar boundary");
        assert!(
            err.contains(expected_message),
            "unexpected structural boundary diagnostic: {err}"
        );
    }
}

#[test]
fn runtime_expression_direct_stage_v2_bypasses_legacy_expr_compiler_failpoint_for_covered_shapes() {
    struct FailpointReset;

    impl Drop for FailpointReset {
        fn drop(&mut self) {
            set_legacy_expr_compiler_failpoint_for_tests(false);
        }
    }

    let _reset = FailpointReset;
    set_legacy_expr_compiler_failpoint_for_tests(true);

    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_contracts.clear();
    let mut expr_contract = expr_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    expr_contract.opcode_version = EXPR_VM_OPCODE_VERSION_V1;
    chunks.expr_contracts.push(expr_contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let span = Span::default();
    let mut ctx = TestAssemblerContext::new();
    ctx.addr = 0x2000;
    ctx.value_symbols
        .insert("arr".to_string(), AsmValue::List(vec![10, 20, 30]));

    let scalar_expr = Expr::Binary {
        op: BinaryOp::Add,
        left: Box::new(Expr::Dollar(span)),
        right: Box::new(Expr::Number("1".to_string(), span)),
        span,
    };
    let scalar_value = evaluate_expression_for_assembler(&model, "m6502", None, &scalar_expr, &ctx)
        .expect("covered scalar direct-stage eval should bypass legacy compiler failpoint");
    assert_eq!(scalar_value, 0x2001);

    let index_expr = Expr::Index {
        base: Box::new(Expr::Identifier("arr".to_string(), span)),
        index: Box::new(Expr::Number("1".to_string(), span)),
        span,
    };
    let index_value = evaluate_expression_for_assembler(&model, "m6502", None, &index_expr, &ctx)
        .expect("covered member/index direct-stage eval should bypass legacy compiler failpoint");
    assert_eq!(index_value, 20);

    let range_expr = Expr::Range {
        start: Box::new(Expr::Number("1".to_string(), span)),
        end: Box::new(Expr::Number("4".to_string(), span)),
        step: None,
        inclusive: false,
        span,
    };
    let range_err = evaluate_expression_for_assembler(&model, "m6502", None, &range_expr, &ctx)
        .expect_err(
            "covered structural direct-stage boundary should bypass legacy compiler failpoint",
        );
    assert!(
        range_err.contains("Range cannot be evaluated as scalar expression"),
        "unexpected structural boundary diagnostic: {range_err}"
    );

    let unstable_expr = Expr::Binary {
        op: BinaryOp::Add,
        left: Box::new(Expr::Identifier("forward_label".to_string(), span)),
        right: Box::new(Expr::Number("1".to_string(), span)),
        span,
    };
    let unstable =
        expression_has_unstable_symbols_for_assembler(&model, "m6502", None, &unstable_expr, &ctx)
            .expect("direct unstable-symbol scan should bypass legacy compiler failpoint");
    assert!(unstable);
}

#[test]
fn exvm_operator_current_contract_compiles_and_evaluates_end_to_end() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_parser_contracts.clear();
    chunks.expr_contracts.clear();
    let mut contract = expr_parser_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    contract.opcode_version = EXVM_OPCODE_VERSION;
    chunks.expr_parser_contracts.push(contract);
    let mut expr_contract = expr_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    expr_contract.opcode_version = EXPR_VM_OPCODE_VERSION_V1;
    chunks.expr_contracts.push(expr_contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let mut ctx = TestAssemblerContext::new();
    ctx.values.insert("mask".to_string(), 6);
    ctx.values.insert("flag".to_string(), 3);
    ctx.values.insert("extra".to_string(), 1);
    ctx.values.insert("invert".to_string(), 2);

    let cases = [
        ("1 << 2 == 4 || 0", 1),
        ("8 >> 1 != 3", 1),
        ("mask & flag | extra ^ invert", 3),
    ];

    for (source, expected_value) in cases {
        let (tokens, end_span) = tokenize_core_expr_tokens(source, 1);
        let program = model
            .parse_expression_program_for_assembler("m6502", None, tokens, end_span, None)
            .unwrap_or_else(|err| {
                panic!("EXVM current operator compile {source}: {}", err.message)
            });
        assert_eq!(program.opcode_version, EXPR_VM_OPCODE_VERSION_V1);
        let evaluation = model
            .evaluate_portable_expression_program_with_contract_for_assembler(
                "m6502", None, &program, &ctx,
            )
            .unwrap_or_else(|err| panic!("EXVM current operator eval {source}: {err}"));
        assert_eq!(
            evaluation.value, expected_value,
            "EXVM current operator evaluation changed for {source}"
        );
    }
}

#[test]
fn exvm_ternary_current_contract_compiles_and_evaluates_end_to_end() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_parser_contracts.clear();
    chunks.expr_contracts.clear();
    let mut contract = expr_parser_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    contract.opcode_version = EXVM_OPCODE_VERSION;
    chunks.expr_parser_contracts.push(contract);
    let mut expr_contract = expr_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    expr_contract.opcode_version = EXPR_VM_OPCODE_VERSION_V1;
    chunks.expr_contracts.push(expr_contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let mut ctx = TestAssemblerContext::new();
    ctx.values.insert("flag".to_string(), 1);
    ctx.values.insert("zero".to_string(), 0);

    let cases = [
        ("flag ? 1 + 2 : 3 * 4", 3),
        ("zero ? 1 + 2 : 3 * 4", 12),
        ("flag ? zero ? 8 : 9 : 10", 9),
    ];

    for (source, expected_value) in cases {
        let (tokens, end_span) = tokenize_core_expr_tokens(source, 1);
        let program = model
            .parse_expression_program_for_assembler("m6502", None, tokens, end_span, None)
            .unwrap_or_else(|err| panic!("EXVM current ternary compile {source}: {}", err.message));
        assert_eq!(program.opcode_version, EXPR_VM_OPCODE_VERSION_V1);
        let evaluation = model
            .evaluate_portable_expression_program_with_contract_for_assembler(
                "m6502", None, &program, &ctx,
            )
            .unwrap_or_else(|err| panic!("EXVM current ternary eval {source}: {err}"));
        assert_eq!(
            evaluation.value, expected_value,
            "EXVM current ternary evaluation changed for {source}"
        );
    }
}

#[test]
fn exvm_ternary_current_contract_preserves_missing_colon_diagnostic() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_parser_contracts.clear();
    let mut contract = expr_parser_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    contract.opcode_version = EXVM_OPCODE_VERSION;
    chunks.expr_parser_contracts.push(contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let (tokens, end_span) = tokenize_core_expr_tokens("1 ? 2", 1);
    let err = model
        .parse_expression_program_for_assembler("m6502", None, tokens, end_span, None)
        .expect_err("EXVM current ternary parser should reject missing colon");
    assert_eq!(err.message, "Missing ':' in conditional expression");
}

#[test]
fn exvm_ternary_current_contract_keeps_calls_and_placeholders_current_grammar() {
    assert_eq!(
        expression_contract_shape(&parse_exvm_current("flag ? ? : value").unwrap()),
        "Ternary(Identifier,Placeholder,Identifier)"
    );
    assert_eq!(
        expression_contract_shape(&parse_exvm_current("flag ? .pick(1,2) : value").unwrap()),
        "Ternary(Identifier,Call(.pick,Number,Number),Identifier)"
    );
}

#[test]
fn exvm_range_list_current_contract_parses_for_assembler() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_parser_contracts.clear();
    let mut contract = expr_parser_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    contract.opcode_version = EXVM_OPCODE_VERSION;
    chunks.expr_parser_contracts.push(contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    for (source, expected_shape) in EXVM_RANGE_LIST_CONTRACT_CORPUS {
        let (tokens, end_span) = tokenize_core_expr_tokens(source, 1);
        let expr = model
            .parse_expression_for_assembler("m6502", None, tokens, end_span, None)
            .unwrap_or_else(|err| {
                panic!(
                    "EXVM current range/list assembler parse {source}: {}",
                    err.message
                )
            });
        assert_eq!(
            expression_contract_shape(&expr),
            *expected_shape,
            "EXVM current range/list assembler shape changed for {source}"
        );
    }
}

#[test]
fn exvm_range_list_current_contract_preserves_malformed_diagnostics() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_parser_contracts.clear();
    let mut contract = expr_parser_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    contract.opcode_version = EXVM_OPCODE_VERSION;
    chunks.expr_parser_contracts.push(contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let (list_tokens, list_end_span) = tokenize_core_expr_tokens("{1,2", 1);
    let list_err = model
        .parse_expression_for_assembler("m6502", None, list_tokens, list_end_span, None)
        .expect_err("EXVM current list parser should reject missing close brace");
    assert_eq!(list_err.message, "Missing '}' in list literal");

    let (range_tokens, range_end_span) = tokenize_core_expr_tokens("1..", 1);
    let range_err = model
        .parse_expression_for_assembler("m6502", None, range_tokens, range_end_span, None)
        .expect_err("EXVM current range parser should reject missing range end");
    assert_eq!(range_err.message, "Unexpected end of expression");
}

#[test]
fn exvm_range_list_current_contract_compiles_and_enforces_scalar_boundary() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_parser_contracts.clear();
    chunks.expr_contracts.clear();
    let mut contract = expr_parser_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    contract.opcode_version = EXVM_OPCODE_VERSION;
    chunks.expr_parser_contracts.push(contract);
    let mut expr_contract = expr_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    expr_contract.opcode_version = EXPR_VM_OPCODE_VERSION_V1;
    chunks.expr_contracts.push(expr_contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let boundary_cases = [
        ("{1,2}", "List cannot be evaluated as scalar expression"),
        ("1..4:2", "Range cannot be evaluated as scalar expression"),
    ];

    for (source, expected_message) in boundary_cases {
        let (tokens, end_span) = tokenize_core_expr_tokens(source, 1);
        let program = model
            .parse_expression_program_for_assembler("m6502", None, tokens, end_span, None)
            .unwrap_or_else(|err| {
                panic!("EXVM current range/list compile {source}: {}", err.message)
            });
        let err = model
            .evaluate_portable_expression_program_with_contract_for_assembler(
                "m6502",
                None,
                &program,
                &TestAssemblerContext::new(),
            )
            .expect_err(
                "EXVM current range/list irreducible values should fail at scalar boundary",
            );
        assert!(
            err.to_string().contains(expected_message),
            "EXVM current range/list scalar compile rejection changed for {source}: {}",
            err
        );
    }

    let reduction_cases = [("{10,20,30}[1]", 20), ("(0..=6:3)[2]", 6)];

    for (source, expected_value) in reduction_cases {
        let (tokens, end_span) = tokenize_core_expr_tokens(source, 1);
        let program = model
            .parse_expression_program_for_assembler("m6502", None, tokens, end_span, None)
            .unwrap_or_else(|err| {
                panic!("EXVM current range/list compile {source}: {}", err.message)
            });
        let evaluation = model
            .evaluate_portable_expression_program_with_contract_for_assembler(
                "m6502",
                None,
                &program,
                &TestAssemblerContext::new(),
            )
            .unwrap_or_else(|err| panic!("EXVM current range/list eval {source}: {err}"));
        assert_eq!(evaluation.value, expected_value);
    }
}

#[test]
fn exvm_struct_access_current_contract_parses_for_assembler() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_parser_contracts.clear();
    let mut contract = expr_parser_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    contract.opcode_version = EXVM_OPCODE_VERSION;
    chunks.expr_parser_contracts.push(contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    for (source, expected_shape) in EXVM_STRUCT_ACCESS_CONTRACT_CORPUS {
        let (tokens, end_span) = tokenize_core_expr_tokens(source, 1);
        let expr = model
            .parse_expression_for_assembler("m6502", None, tokens, end_span, None)
            .unwrap_or_else(|err| {
                panic!(
                    "EXVM current struct/access assembler parse {source}: {}",
                    err.message
                )
            });
        assert_eq!(
            expression_contract_shape(&expr),
            *expected_shape,
            "EXVM current struct/access assembler shape changed for {source}"
        );
    }
}

#[test]
fn exvm_struct_access_current_contract_preserves_malformed_diagnostics() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_parser_contracts.clear();
    let mut contract = expr_parser_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    contract.opcode_version = EXVM_OPCODE_VERSION;
    chunks.expr_parser_contracts.push(contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let cases = [
        (
            "Point{x 1}",
            "Expected ':' after field name in struct literal",
        ),
        ("Point{x:1", "Missing '}' in struct literal"),
        ("arr[2", "Missing ']' in index expression"),
        ("arr[2].", "Expected member name after '.'"),
    ];

    for (source, expected_message) in cases {
        let (tokens, end_span) = tokenize_core_expr_tokens(source, 1);
        let err = model
            .parse_expression_for_assembler("m6502", None, tokens, end_span, None)
            .expect_err("EXVM current struct/access parser should preserve malformed diagnostics");
        assert_eq!(
            err.message, expected_message,
            "EXVM current struct/access diagnostic changed for {source}"
        );
    }
}

#[test]
fn exvm_struct_access_current_contract_compiles_and_enforces_scalar_boundary() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.expr_parser_contracts.clear();
    chunks.expr_contracts.clear();
    let mut contract = expr_parser_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    contract.opcode_version = EXVM_OPCODE_VERSION;
    chunks.expr_parser_contracts.push(contract);
    let mut expr_contract = expr_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    expr_contract.opcode_version = EXPR_VM_OPCODE_VERSION_V1;
    chunks.expr_contracts.push(expr_contract);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let mut ctx = TestAssemblerContext::new();
    ctx.value_symbols
        .insert("Point".to_string(), point_struct_value());

    let boundary_cases = [
        (
            "Point{x:1,y:2}",
            "Struct instance cannot be evaluated as scalar expression",
        ),
        ("Point", "Struct cannot be evaluated as scalar expression"),
    ];

    for (source, expected_message) in boundary_cases {
        let (tokens, end_span) = tokenize_core_expr_tokens(source, 1);
        let program = model
            .parse_expression_program_for_assembler("m6502", None, tokens, end_span, None)
            .unwrap_or_else(|err| {
                panic!(
                    "EXVM current struct/access compile {source}: {}",
                    err.message
                )
            });
        let err = model
            .evaluate_portable_expression_program_with_contract_for_assembler(
                "m6502", None, &program, &ctx,
            )
            .expect_err(
                "EXVM current struct/access irreducible value should fail at scalar boundary",
            );
        assert!(
            err.to_string().contains(expected_message),
            "EXVM current struct/access scalar compile rejection changed for {source}: {}",
            err
        );
    }

    let reduction_cases = [("Point{x:1,y:2}.x", 1), ("Point{x:1,y:2}.y", 2)];

    for (source, expected_value) in reduction_cases {
        let (tokens, end_span) = tokenize_core_expr_tokens(source, 1);
        let program = model
            .parse_expression_program_for_assembler("m6502", None, tokens, end_span, None)
            .unwrap_or_else(|err| {
                panic!(
                    "EXVM current struct/access compile {source}: {}",
                    err.message
                )
            });
        let evaluation = model
            .evaluate_portable_expression_program_with_contract_for_assembler(
                "m6502", None, &program, &ctx,
            )
            .unwrap_or_else(|err| panic!("EXVM current struct/access eval {source}: {err}"));
        assert_eq!(evaluation.value, expected_value);
    }
}

#[test]
fn exvm_struct_access_current_contract_keeps_calls_and_placeholders_current_grammar() {
    assert_eq!(
        expression_contract_shape(&parse_exvm_current("items[?]").unwrap()),
        "Index(Identifier,Placeholder)"
    );
    assert_eq!(
        expression_contract_shape(&parse_exvm_current("item[0].value + .pick(1,2)").unwrap()),
        "Binary(Add,Member(Index(Identifier,Number),value),Call(.pick,Number,Number))"
    );
}

#[test]
fn execution_model_tokenizer_vm_parity_checklist_resolves_for_certified_families() {
    let registry = parity_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let mos = model
        .resolve_tokenizer_vm_parity_checklist("m6502", None)
        .expect("mos6502 checklist resolution");
    let intel = model
        .resolve_tokenizer_vm_parity_checklist("z80", None)
        .expect("intel8080 checklist resolution");
    let motorola = model
        .resolve_tokenizer_vm_parity_checklist("m6809", None)
        .expect("motorola6800 checklist resolution");
    assert!(mos.is_some_and(|value| value.to_ascii_lowercase().contains("parity")));
    assert!(intel.is_some_and(|value| value.to_ascii_lowercase().contains("parity")));
    assert!(motorola.is_some_and(|value| value.to_ascii_lowercase().contains("parity")));
}

#[test]
fn tokenizer_vm_certification_entries_require_parity_checklist_text() {
    assert!(
        TOKENIZER_VM_CERTIFICATIONS.iter().next().is_some(),
        "certified family list must be explicit"
    );
    for certification in TOKENIZER_VM_CERTIFICATIONS {
        assert!(
            !certification.parity_checklist.trim().is_empty(),
            "certified family {} must declare parity checklist text",
            certification.family_id
        );
        assert!(
            certification
                .parity_checklist
                .to_ascii_lowercase()
                .contains("parity"),
            "certified family {} checklist should reference parity gates",
            certification.family_id
        );
        assert_eq!(
            tokenizer_vm_parity_checklist_for_family(certification.family_id),
            Some(certification.parity_checklist)
        );
    }
    assert!(tokenizer_vm_parity_checklist_for_family("nonexistent").is_none());
}

#[test]
fn execution_model_expr_parser_vm_parity_checklist_resolves_for_certified_families() {
    let registry = parity_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let mos = model
        .resolve_expr_parser_vm_parity_checklist("m6502", None)
        .expect("mos6502 checklist resolution");
    let intel = model
        .resolve_expr_parser_vm_parity_checklist("z80", None)
        .expect("intel8080 checklist resolution");
    let motorola = model
        .resolve_expr_parser_vm_parity_checklist("m6809", None)
        .expect("motorola6800 checklist resolution");
    assert!(mos.is_some_and(|value| value.to_ascii_lowercase().contains("parity")));
    assert!(intel.is_some_and(|value| value.to_ascii_lowercase().contains("parity")));
    assert!(motorola.is_some_and(|value| value.to_ascii_lowercase().contains("parity")));
}

#[test]
fn expr_parser_vm_certification_entries_require_parity_checklist_text() {
    assert!(
        EXPR_PARSER_VM_CERTIFICATIONS.iter().next().is_some(),
        "certified family list must be explicit"
    );
    for certification in EXPR_PARSER_VM_CERTIFICATIONS {
        assert!(
            !certification.parity_checklist.trim().is_empty(),
            "certified family {} must declare parity checklist text",
            certification.family_id
        );
        assert!(
            certification
                .parity_checklist
                .to_ascii_lowercase()
                .contains("parity"),
            "certified family {} checklist should reference parity gates",
            certification.family_id
        );
        assert_eq!(
            expr_parser_vm_parity_checklist_for_family(certification.family_id),
            Some(certification.parity_checklist)
        );
    }
    assert!(expr_parser_vm_parity_checklist_for_family("nonexistent").is_none());
}

#[test]
fn execution_model_parser_certification_checklists_return_expr_and_instruction_tracks() {
    let mut registry = ModuleRegistry::new();
    register_mos6502_family_stack(&mut registry);
    register_motorola6800_family_stack(&mut registry);
    register_motorola68000_family_stack(&mut registry);
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let checklists = model
        .resolve_parser_certification_checklists("m6502", None)
        .expect("checklist resolution");
    assert_eq!(
        checklists.expression_parser_checklist,
        Some("phase8-mos6502-expr-parser-vm-authoritative")
    );
    assert_eq!(
        checklists.instruction_parse_encode_checklist,
        Some("phase6-mos6502-rollout-criteria")
    );

    let motorola = model
        .resolve_parser_certification_checklists("m6809", None)
        .expect("motorola checklist resolution");
    assert_eq!(
        motorola.expression_parser_checklist,
        Some("phase8-motorola6800-expr-parser-vm-authoritative")
    );
    assert_eq!(
        motorola.instruction_parse_encode_checklist,
        Some("phase6-motorola6800-rollout-criteria")
    );

    let motorola68000 = model
        .resolve_parser_certification_checklists("m68020", None)
        .expect("motorola68000 checklist resolution");
    assert_eq!(
        motorola68000.expression_parser_checklist,
        Some("phase8-motorola68000-expr-parser-vm-authoritative")
    );
    assert_eq!(
        motorola68000.instruction_parse_encode_checklist,
        Some("item13-motorola68000-package-runtime-completion")
    );
}

#[test]
fn execution_model_tokenizer_auto_mode_uses_vm_for_mos6502_family() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    let mut program = tokenizer_vm_program_for_test(ScopedOwner::Cpu("m6502".to_string()));
    program.program = vec![
        TokenizerVmOpcode::ReadChar as u8,
        TokenizerVmOpcode::StartLexeme as u8,
        TokenizerVmOpcode::PushChar as u8,
        TokenizerVmOpcode::EmitToken as u8,
        VM_TOKEN_KIND_IDENTIFIER,
        TokenizerVmOpcode::End as u8,
    ];
    chunks.tokenizer_vm_programs.push(program);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let tokens = model
        .tokenize_portable_statement("m6502", None, "A,B", 1)
        .expect("auto mode should route MOS6502 family to VM tokenizer");
    assert_eq!(tokens.len(), 1);
    assert!(matches!(
        &tokens[0].kind,
        PortableTokenKind::Identifier(name) if name == "a"
    ));
}

#[test]
fn execution_model_tokenizer_auto_mode_uses_vm_for_intel8080_family() {
    let registry = parity_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let tokens = model
        .tokenize_portable_statement("z80", None, "LD A,B", 1)
        .expect("intel8080 family should route through VM tokenizer authority");
    assert!(matches!(
        &tokens[0].kind,
        PortableTokenKind::Identifier(name) if name == "ld"
    ));
}

#[test]
fn execution_model_tokenizer_vm_covers_all_supported_cpu_ids() {
    let registry = parity_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");

    let cpu_cases = [
        ("m6502", "LDA #$42", "lda"),
        ("65c02", "LDA #$42", "lda"),
        ("65816", "LDA #$42", "lda"),
        ("8085", "MVI A,1", "mvi"),
        ("z80", "LD A,B", "ld"),
    ];

    for (cpu_id, source_line, mnemonic) in cpu_cases {
        let program = model
            .resolve_tokenizer_vm_program(cpu_id, None)
            .expect("tokenizer vm program resolution should succeed");
        let program = program.expect("supported cpu should resolve a tokenizer vm program");
        assert!(
            !program
                .program
                .contains(&(TokenizerVmOpcode::ScanCoreToken as u8)),
            "{cpu_id} should resolve a tokenizer VM program without ScanCoreToken"
        );
        assert!(
            !program
                .program
                .contains(&(TokenizerVmOpcode::DelegateCore as u8)),
            "{cpu_id} should resolve a tokenizer VM program without DelegateCore"
        );

        let tokens = model
            .tokenize_portable_statement_for_assembler(cpu_id, None, source_line, 1)
            .expect("assembler tokenization should remain strict VM for supported cpu");
        assert!(matches!(
            &tokens[0].kind,
            PortableTokenKind::Identifier(name) if name == mnemonic
        ));
    }
}

#[test]
fn execution_model_tokenizer_mode_auto_matches_vm_mode() {
    let registry = mos6502_family_registry();
    let mut model =
        HierarchyExecutionModel::from_registry(&registry).expect("execution model build");

    model.set_tokenizer_mode(RuntimeTokenizerMode::Auto);
    let auto_tokens = model
        .tokenize_portable_statement("m6502", None, "LDA #$42", 1)
        .expect("auto tokenizer mode should execute VM path");
    model.set_tokenizer_mode(RuntimeTokenizerMode::Vm);
    let vm_tokens = model
        .tokenize_portable_statement("m6502", None, "LDA #$42", 1)
        .expect("vm tokenizer mode should execute VM path");
    assert_eq!(auto_tokens, vm_tokens);
}

#[test]
fn execution_model_tokenizer_mode_vm_is_strict_for_empty_non_comment_output() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    let mut program = tokenizer_vm_program_for_test(ScopedOwner::Cpu("m6502".to_string()));
    program.program = vec![TokenizerVmOpcode::End as u8];
    chunks.tokenizer_vm_programs.push(program);
    let mut model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    model.set_tokenizer_mode(RuntimeTokenizerMode::Vm);
    let err = model
        .tokenize_portable_statement("m6502", None, "LDA #$42", 1)
        .expect_err("vm mode should stay strict and reject empty token output");
    assert!(err
        .to_string()
        .to_ascii_lowercase()
        .contains("produced no tokens"));
}

#[test]
fn execution_model_tokenizer_vm_authoritative_mode_requires_program() {
    let registry = mos6502_family_registry();
    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.tokenizer_vm_programs.clear();
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let err = model
        .tokenize_portable_statement_vm_authoritative("m6502", None, "LDA #$42", 1)
        .expect_err("authoritative vm tokenization should require a vm program");
    assert!(err
        .to_string()
        .to_ascii_lowercase()
        .contains("missing tokenizer vm program"));
}

#[test]
fn execution_model_tokenizer_vm_authoritative_mode_rejects_incompatible_opcode_version() {
    let registry = mos6502_family_registry();
    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    let mut program = tokenizer_vm_program_for_test(ScopedOwner::Cpu("m6502".to_string()));
    program.opcode_version = TOKENIZER_VM_OPCODE_VERSION_V1.saturating_add(1);
    chunks.tokenizer_vm_programs.push(program);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let err = model
        .tokenize_portable_statement_vm_authoritative("m6502", None, "LDA #$42", 1)
        .expect_err("authoritative vm tokenization should reject incompatible opcode version");
    assert!(
        err.to_string()
            .to_ascii_lowercase()
            .contains("unsupported tokenizer vm opcode version"),
        "expected tokenizer opcode version error, got: {err}"
    );
}

#[test]
fn execution_model_tokenizer_vm_authoritative_mode_rejects_missing_diag_mapping() {
    let registry = mos6502_family_registry();
    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    let mut program = tokenizer_vm_program_for_test(ScopedOwner::Cpu("m6502".to_string()));
    program.diagnostics.lexeme_limit_exceeded.clear();
    chunks.tokenizer_vm_programs.push(program);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let err = model
        .tokenize_portable_statement_vm_authoritative("m6502", None, "LDA #$42", 1)
        .expect_err("authoritative vm tokenization should reject missing diag mapping");
    assert!(err
        .to_string()
        .contains("missing tokenizer VM diagnostic mapping for 'lexeme_limit_exceeded'"));
}

#[test]
fn execution_model_tokenizer_vm_authoritative_mode_rejects_unknown_diag_code() {
    let registry = mos6502_family_registry();
    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    let mut program = tokenizer_vm_program_for_test(ScopedOwner::Cpu("m6502".to_string()));
    program.diagnostics.token_limit_exceeded = "ott999".to_string();
    chunks.tokenizer_vm_programs.push(program);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let err = model
        .tokenize_portable_statement_vm_authoritative("m6502", None, "LDA #$42", 1)
        .expect_err("authoritative vm tokenization should reject unknown diag mapping");
    assert!(err
        .to_string()
        .contains("tokenizer VM diagnostic code 'ott999' is not declared in package DIAG catalog"));
}

#[test]
fn execution_model_tokenizer_vm_authoritative_mode_rejects_empty_tokens() {
    let registry = mos6502_family_registry();
    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    let mut program = tokenizer_vm_program_for_test(ScopedOwner::Cpu("m6502".to_string()));
    program.program = vec![TokenizerVmOpcode::End as u8];
    chunks.tokenizer_vm_programs.push(program);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let err = model
        .tokenize_portable_statement_vm_authoritative("m6502", None, "LDA #$42", 1)
        .expect_err("authoritative vm tokenization should reject empty non-comment output");
    assert!(err
        .to_string()
        .to_ascii_lowercase()
        .contains("produced no tokens"));
}

#[test]
fn execution_model_tokenizer_vm_authoritative_mode_rejects_delegate_opcode() {
    let registry = mos6502_family_registry();
    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    let mut program = tokenizer_vm_program_for_test(ScopedOwner::Cpu("m6502".to_string()));
    program.program = vec![
        TokenizerVmOpcode::DelegateCore as u8,
        TokenizerVmOpcode::End as u8,
    ];
    chunks.tokenizer_vm_programs.push(program);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let err = model
        .tokenize_portable_statement_vm_authoritative("m6502", None, "LDA #$42", 1)
        .expect_err("authoritative vm tokenization should reject DelegateCore");
    assert!(err
        .to_string()
        .to_ascii_lowercase()
        .contains("delegatecore opcode is forbidden"));
}

#[test]
fn execution_model_tokenizer_mode_vm_executes_program_from_package() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    let mut program = tokenizer_vm_program_for_test(ScopedOwner::Cpu("m6502".to_string()));
    program.program = vec![
        TokenizerVmOpcode::ReadChar as u8,
        TokenizerVmOpcode::StartLexeme as u8,
        TokenizerVmOpcode::PushChar as u8,
        TokenizerVmOpcode::EmitToken as u8,
        VM_TOKEN_KIND_IDENTIFIER,
        TokenizerVmOpcode::End as u8,
    ];
    chunks.tokenizer_vm_programs.push(program);
    let mut model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    model.set_tokenizer_mode(RuntimeTokenizerMode::Vm);

    let tokens = model
        .tokenize_portable_statement("m6502", None, "A,B", 1)
        .expect("vm mode should execute tokenizer VM program");
    assert_eq!(tokens.len(), 1);
    assert!(matches!(
        &tokens[0].kind,
        PortableTokenKind::Identifier(name) if name == "a"
    ));
}

#[test]
fn execution_model_assembler_tokenization_path_is_strict_for_authoritative_family() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    let mut program = tokenizer_vm_program_for_test(ScopedOwner::Cpu("m6502".to_string()));
    program.program = vec![TokenizerVmOpcode::End as u8];
    chunks.tokenizer_vm_programs.push(program);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");

    let err = model
        .tokenize_portable_statement_for_assembler("m6502", None, "LDA #$42", 1)
        .expect_err("authoritative assembler path should not fall back");
    assert!(err
        .to_string()
        .to_ascii_lowercase()
        .contains("produced no tokens"));
}

#[test]
fn execution_model_assembler_tokenization_path_uses_vm_for_intel8080_family() {
    let registry = parity_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");

    let tokens = model
        .tokenize_portable_statement_for_assembler("z80", None, "LD A,B", 1)
        .expect("intel8080 family assembler tokenization should route through VM");
    assert!(matches!(
        &tokens[0].kind,
        PortableTokenKind::Identifier(name) if name == "ld"
    ));
}

#[test]
fn execution_model_tokenizer_vm_rejects_truncated_jump_operand() {
    let registry = mos6502_family_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");

    let vm_program = runtime_vm_program_for_test(
        vec![TokenizerVmOpcode::Jump as u8, 0, 0, 0],
        TokenizerVmLimits {
            max_steps_per_line: 4096,
            max_tokens_per_line: 1024,
            max_lexeme_bytes: 512,
            max_errors_per_line: 16,
        },
    );
    let err = tokenize_with_vm_program(&model, "m6502", "LDA #$42", 1, &vm_program)
        .expect_err("truncated jump operand should fail deterministically");
    assert!(err.to_string().contains("ott001"));
    assert!(err
        .to_string()
        .contains("tokenizer VM truncated while reading jump target"));
}

#[test]
fn execution_model_tokenizer_vm_rejects_out_of_bounds_jump_target() {
    let registry = mos6502_family_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");

    let vm_program = runtime_vm_program_for_test(
        vec![TokenizerVmOpcode::Jump as u8, 42, 0, 0, 0],
        TokenizerVmLimits {
            max_steps_per_line: 4096,
            max_tokens_per_line: 1024,
            max_lexeme_bytes: 512,
            max_errors_per_line: 16,
        },
    );
    let err = tokenize_with_vm_program(&model, "m6502", "LDA #$42", 1, &vm_program)
        .expect_err("out-of-bounds jump target should fail deterministically");
    assert!(err.to_string().contains("ott001"));
    assert!(err
        .to_string()
        .contains("tokenizer VM jump target 42 exceeds program length 5"));
}

#[test]
fn execution_model_tokenizer_vm_retro_profile_enforces_step_budget() {
    let registry = mos6502_family_registry();
    let mut model =
        HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    model.set_runtime_budget_profile(RuntimeBudgetProfile::RetroConstrained);

    let vm_program = runtime_vm_program_for_test(
        vec![TokenizerVmOpcode::Jump as u8, 0, 0, 0, 0],
        TokenizerVmLimits {
            max_steps_per_line: 4096,
            max_tokens_per_line: 1024,
            max_lexeme_bytes: 512,
            max_errors_per_line: 16,
        },
    );
    let err = tokenize_with_vm_program(&model, "m6502", "LDA #$42", 1, &vm_program)
        .expect_err("retro step budget should cap VM execution");
    assert!(err.to_string().contains("step budget exceeded"));
    assert!(err.to_string().contains("/512)"));
}

#[test]
fn execution_model_tokenizer_vm_retro_profile_enforces_lexeme_budget() {
    let registry = mos6502_family_registry();
    let mut model =
        HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    model.set_runtime_budget_profile(RuntimeBudgetProfile::RetroConstrained);

    let vm_program = runtime_vm_program_for_test(
        vec![
            TokenizerVmOpcode::StartLexeme as u8,
            TokenizerVmOpcode::ReadChar as u8,
            TokenizerVmOpcode::JumpIfEol as u8,
            14,
            0,
            0,
            0,
            TokenizerVmOpcode::PushChar as u8,
            TokenizerVmOpcode::Advance as u8,
            TokenizerVmOpcode::Jump as u8,
            1,
            0,
            0,
            0,
            TokenizerVmOpcode::EmitToken as u8,
            VM_TOKEN_KIND_IDENTIFIER,
            TokenizerVmOpcode::End as u8,
        ],
        TokenizerVmLimits {
            max_steps_per_line: 4096,
            max_tokens_per_line: 1024,
            max_lexeme_bytes: 512,
            max_errors_per_line: 16,
        },
    );
    let long_identifier = "ABCDEFGHIJKLMNOPQRSTUVWXYZ1234567890ABCD";
    let err = tokenize_with_vm_program(&model, "m6502", long_identifier, 1, &vm_program)
        .expect_err("retro lexeme budget should cap VM lexeme growth");
    assert!(err.to_string().contains("lexeme budget exceeded"));
    assert!(err.to_string().contains("/32)"));
}

#[test]
fn execution_model_tokenizer_vm_retro_profile_enforces_token_budget() {
    let registry = mos6502_family_registry();
    let mut model =
        HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    model.set_runtime_budget_profile(RuntimeBudgetProfile::RetroConstrained);

    let vm_program = runtime_vm_program_for_test(
        vec![
            TokenizerVmOpcode::ReadChar as u8,
            TokenizerVmOpcode::JumpIfEol as u8,
            16,
            0,
            0,
            0,
            TokenizerVmOpcode::StartLexeme as u8,
            TokenizerVmOpcode::PushChar as u8,
            TokenizerVmOpcode::EmitToken as u8,
            VM_TOKEN_KIND_IDENTIFIER,
            TokenizerVmOpcode::Advance as u8,
            TokenizerVmOpcode::Jump as u8,
            0,
            0,
            0,
            0,
            TokenizerVmOpcode::End as u8,
        ],
        TokenizerVmLimits {
            max_steps_per_line: 4096,
            max_tokens_per_line: 1024,
            max_lexeme_bytes: 512,
            max_errors_per_line: 16,
        },
    );
    let dense = "A".repeat(70);
    let err = tokenize_with_vm_program(&model, "m6502", dense.as_str(), 1, &vm_program)
        .expect_err("retro token budget should cap token emission");
    assert!(err.to_string().contains("token budget exceeded"));
    assert!(err.to_string().contains("/64)"));
}

#[test]
fn execution_model_tokenizer_parity_corpus_examples_and_edge_cases_core_vs_vm() {
    let mut corpus = tokenizer_example_lines();
    corpus.extend(tokenizer_edge_case_lines());
    assert!(
        !corpus.is_empty(),
        "tokenizer parity corpus should not be empty"
    );

    let registry = parity_registry();
    let mut model =
        HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    for cpu_id in ["m6502", "z80"] {
        for (index, line) in corpus.iter().enumerate() {
            let line_num = (index + 1) as u32;
            let host = tokenize_host_line_with_policy(&model, cpu_id, None, line, line_num);
            let vm =
                tokenize_with_mode(&mut model, RuntimeTokenizerMode::Vm, cpu_id, line, line_num);
            assert_eq!(
                lexical_token_result_projection(vm),
                lexical_token_result_projection(host),
                "tokenizer parity mismatch for cpu {} at corpus index {} line {:?}",
                cpu_id,
                index,
                line
            );
        }
    }
}

#[test]
fn execution_model_tokenizer_parity_deterministic_fuzz_core_vs_vm() {
    let corpus = deterministic_fuzz_lines(0x50_45_45_44, 512, 48);
    let registry = parity_registry();
    let mut model =
        HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    for (index, line) in corpus.iter().enumerate() {
        let line_num = (index + 1) as u32;
        let host = tokenize_host_line_with_policy(&model, "m6502", None, line, line_num);
        let vm = tokenize_with_mode(
            &mut model,
            RuntimeTokenizerMode::Vm,
            "m6502",
            line,
            line_num,
        );
        assert_eq!(
            lexical_token_result_projection(vm),
            lexical_token_result_projection(host),
            "deterministic fuzz parity mismatch at index {} line {:?}",
            index,
            line
        );
    }
}

#[test]
fn motorola68000_tokenizer_vm_staged_baseline_matches_host_for_smoke_line() {
    let mut registry = ModuleRegistry::new();
    register_motorola68000_family_stack(&mut registry);
    let mut model =
        HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let line = "move.b d0,d1";
    let line_num = 42;

    assert_eq!(
        family_runtime_mode("motorola68000"),
        FamilyRuntimeMode::Authoritative
    );

    let host =
        tokenize_host_line_with_policy(&model, "m68020", Some("motorola68k"), line, line_num)
            .expect("host tokenizer result");
    let vm = tokenize_with_mode(
        &mut model,
        RuntimeTokenizerMode::Vm,
        "m68020",
        line,
        line_num,
    )
    .expect("vm tokenizer result");

    assert_eq!(
        vm, host,
        "motorola68000 authoritative baseline should match host"
    );
}

#[test]
fn motorola68000_tokenizer_vm_staged_corpus_matches_host_for_example_lines() {
    let corpus = motorola68000_example_tokenizer_cases();
    assert!(
        !corpus.is_empty(),
        "motorola68000 tokenizer parity corpus should not be empty"
    );

    let mut registry = ModuleRegistry::new();
    register_motorola68000_family_stack(&mut registry);
    let mut model =
        HierarchyExecutionModel::from_registry(&registry).expect("execution model build");

    assert_eq!(
        family_runtime_mode("motorola68000"),
        FamilyRuntimeMode::Authoritative
    );

    for (path, cpu_id, line_num, line) in corpus {
        let host = tokenize_host_line_with_policy(
            &model,
            cpu_id.as_str(),
            Some("motorola68k"),
            line.as_str(),
            line_num,
        )
        .unwrap_or_else(|err| {
            panic!(
                "host tokenizer result for {}:{} on {} failed: {}\nline: {:?}",
                path, line_num, cpu_id, err, line
            )
        });
        let vm = tokenize_with_mode(
            &mut model,
            RuntimeTokenizerMode::Vm,
            cpu_id.as_str(),
            line.as_str(),
            line_num,
        )
        .unwrap_or_else(|err| {
            panic!(
                "vm tokenizer result for {}:{} on {} failed: {}\nline: {:?}",
                path, line_num, cpu_id, err, line
            )
        });

        assert_eq!(
            lexical_token_projection(&vm),
            lexical_token_projection(&host),
            "motorola68000 tokenizer parity mismatch for {}:{} on {} line {:?}",
            path,
            line_num,
            cpu_id,
            line
        );
    }
}

#[test]
fn execution_model_tokenizer_vm_explicit_dispatch_matches_host_for_core_shapes() {
    let registry = parity_registry();
    let mut model =
        HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let cases = [
        "   ; comment only",
        "label:",
        "LDA #$42",
        "%1010 + 3",
        "value = 10H",
        r#".byte \"A\\x42\""#,
        "A && B || C",
        ".. ..= < <= <> << > >= >>",
        "[value], {other}",
    ];

    for (index, line) in cases.iter().enumerate() {
        let line_num = (index + 1) as u32;
        let host = tokenize_host_line_with_policy(&model, "m6502", None, line, line_num);
        let vm = tokenize_with_mode(
            &mut model,
            RuntimeTokenizerMode::Vm,
            "m6502",
            line,
            line_num,
        );
        assert_eq!(
            lexical_token_result_projection(vm),
            lexical_token_result_projection(host),
            "explicit VM mismatch for line {:?}",
            line
        );
    }
}

#[test]
fn execution_model_tokenizer_vm_invalid_input_fails_without_host_escape_hatch() {
    let registry = parity_registry();
    let mut model =
        HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let program = model
        .resolve_tokenizer_vm_program("m6502", None)
        .expect("resolve tokenizer vm program")
        .expect("tokenizer vm program");

    assert!(!program
        .program
        .contains(&(TokenizerVmOpcode::ScanCoreToken as u8)));
    assert!(!program
        .program
        .contains(&(TokenizerVmOpcode::DelegateCore as u8)));

    let err = tokenize_with_mode(&mut model, RuntimeTokenizerMode::Vm, "m6502", "`", 1)
        .expect_err("illegal characters should fail deterministically");
    assert_eq!(err, "Illegal character");
}

#[test]
fn execution_model_tokenizer_vm_mode_is_deterministic_for_same_input() {
    let corpus = deterministic_fuzz_lines(0x44_45_54, 256, 40);
    let registry = parity_registry();
    let mut model =
        HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    for (index, line) in corpus.iter().enumerate() {
        let line_num = (index + 1) as u32;
        let first = tokenize_with_mode(
            &mut model,
            RuntimeTokenizerMode::Vm,
            "m6502",
            line,
            line_num,
        );
        let second = tokenize_with_mode(
            &mut model,
            RuntimeTokenizerMode::Vm,
            "m6502",
            line,
            line_num,
        );
        assert_eq!(
            second, first,
            "vm tokenizer determinism mismatch at index {} line {:?}",
            index, line
        );
    }
}

#[test]
fn execution_model_tokenizer_vm_program_exposes_explicit_line_byte_stream_contract() {
    let registry = parity_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");

    let vm_program = model
        .resolve_tokenizer_vm_program("m6502", None)
        .expect("resolve tokenizer vm program")
        .expect("tokenizer vm program");

    assert_eq!(vm_program.stream, TokenizerVmStreamDescriptor::default());
}

#[test]
fn execution_model_tokenizer_vm_rejects_mismatched_request_stream_contract() {
    let registry = parity_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let resolved = model
        .resolve_pipeline("m6502", None)
        .expect("resolve pipeline");
    let mut stream = PortableTokenizerByteStream::from_source_line("lda #1");
    stream.contract.version = 99;
    let request = PortableTokenizeRequest {
        family_id: resolved.family_id.as_str(),
        cpu_id: resolved.cpu_id.as_str(),
        dialect_id: resolved.dialect_id.as_str(),
        source_line: "lda #1",
        source_stream: stream,
        line_num: 1,
        token_policy: model.token_policy_for_resolved(&resolved),
    };
    let vm_program = model
        .resolve_tokenizer_vm_program("m6502", None)
        .expect("resolve tokenizer vm program")
        .expect("tokenizer vm program");

    let err = model
        .tokenize_with_vm_core(&request, &vm_program)
        .expect_err("mismatched contract should fail");
    assert!(err.to_string().contains("request stream contract"));
}

#[test]
fn execution_model_vm_encode_supports_m65c02_cpu_tables() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let operands = MOS6502Operands(vec![Operand::Relative(2, Span::default())]);
    let bytes = model
        .encode_instruction("65c02", None, "BRA", &operands)
        .expect("vm encode should resolve");
    assert_eq!(bytes, Some(vec![0x80, 0x02]));
}

#[test]
fn execution_model_encodes_m6502_instruction_from_expr_operands() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let span = Span::default();
    let operands = vec![Expr::Immediate(
        Box::new(Expr::Number("66".to_string(), span)),
        span,
    )];
    let ctx = TestAssemblerContext::new();
    let bytes = model
        .encode_instruction_from_exprs("m6502", None, "LDA", &operands, &ctx)
        .expect("vm expr encode should succeed");
    assert_eq!(bytes, Some(vec![0xA9, 0x42]));
}

#[test]
fn mos6502_vm_expr_selector_is_package_backed_for_source_operand_shapes() {
    let registry = mos6502_family_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let span = Span::default();
    let n = |text: &str| Expr::Number(text.to_string(), span);
    let r = |name: &str| Expr::Register(name.to_string(), span);
    let indirect = |expr: Expr| Expr::Indirect(Box::new(expr), span);
    let tuple = |items: Vec<Expr>| Expr::Tuple(items, span);
    let immediate = |expr: Expr| Expr::Immediate(Box::new(expr), span);
    let ctx = TestAssemblerContext::new();

    for (cpu, mnemonic, operands, expected) in [
        ("m6502", "NOP", vec![], vec![0xEA]),
        ("m6502", "ASL", vec![r("A")], vec![0x0A]),
        ("m6502", "LDA", vec![immediate(n("66"))], vec![0xA9, 0x42]),
        ("m6502", "LDA", vec![n("32")], vec![0xA5, 0x20]),
        ("m6502", "LDA", vec![n("8192")], vec![0xAD, 0x00, 0x20]),
        ("m6502", "LDA", vec![n("32"), r("X")], vec![0xB5, 0x20]),
        (
            "m6502",
            "LDA",
            vec![indirect(tuple(vec![n("32"), r("X")]))],
            vec![0xA1, 0x20],
        ),
        (
            "m6502",
            "LDA",
            vec![indirect(n("32")), r("Y")],
            vec![0xB1, 0x20],
        ),
        (
            "m6502",
            "JMP",
            vec![indirect(n("4660"))],
            vec![0x6C, 0x34, 0x12],
        ),
        ("65816", "MVN", vec![n("1"), n("2")], vec![0x54, 0x01, 0x02]),
    ] {
        let bytes = model
            .encode_instruction_from_exprs(cpu, None, mnemonic, operands.as_slice(), &ctx)
            .expect("VM expr selector should resolve source operand shape");
        assert_eq!(bytes, Some(expected), "{cpu} {mnemonic}");
    }
}

#[test]
fn generic_selector_runtime_files_do_not_contain_mos_selector_vocabulary() {
    let banned_terms = [
        "BBR",
        "BBS",
        "MVN",
        "MVP",
        "M65C02",
        "MOS6502",
        "accumulator",
        "direct_x",
        "direct_y",
        "indexed_indirect_x",
        "indirect_indexed_y",
        "AddressMode::ZeroPage",
        "Register(\"A\")",
        "Register(\"X\")",
        "Register(\"Y\")",
    ];

    for (path, source) in [(
        "execution_model/selector_bridge.rs",
        include_str!("execution_model/selector_bridge.rs"),
    )] {
        for term in banned_terms {
            assert!(
                !source.contains(term),
                "generic selector runtime file {path} contains banned MOS selector term {term}"
            );
        }
    }
}

#[test]
fn generic_selector_runtime_files_do_not_contain_intel_selector_vocabulary() {
    let banned_terms = [
        "\"8085\"",
        "\"z80\"",
        "lookup_i8085_extension",
        "lookup_z80_extension",
        "IntelInstructionEntry",
        "IntelArgType",
        "IXH",
        "IYH",
        "cbidx=",
        "cbreg=",
        "halfidx=",
        "idxmem=",
        "ldind=",
        "mode_key_for_z80_",
    ];

    for (path, source) in [(
        "execution_model/selector_bridge.rs",
        include_str!("execution_model/selector_bridge.rs"),
    )] {
        for term in banned_terms {
            assert!(
                !source.contains(term),
                "generic selector runtime file {path} contains banned Intel selector term {term}"
            );
        }
    }
}

#[test]
fn generic_selector_encoding_files_do_not_access_m65816_state_directly() {
    let banned_terms = [
        "families::m65816::state",
        "state::accumulator_is_8bit",
        "state::index_is_8bit",
        "state::data_bank(",
        "state::data_bank_known(",
        "state::program_bank(",
        "state::program_bank_known(",
        "state::direct_page(",
        "state::direct_page_known(",
    ];

    for (path, source) in [
        (
            "execution_model/selector_encoding.rs",
            include_str!("execution_model/selector_encoding.rs"),
        ),
        (
            "selector_encoding_utils.rs",
            include_str!("selector_encoding_utils.rs"),
        ),
    ] {
        for term in banned_terms {
            assert!(
                !source.contains(term),
                "generic selector encoding file {path} contains banned M65816 state term {term}"
            );
        }
    }
}

#[test]
fn generic_selector_runtime_files_do_not_contain_m65816_selector_vocabulary() {
    let banned_terms = [
        "m65816_long_pref_u24",
        "m65816_abs16_bank_fold_dbr",
        "force_l_u24",
        "force_b_abs16_dbr",
        "force_k_abs16_pbr",
        "imm_mx",
        "force_d_u8",
        "input_shape_requires_m65816",
        "\"stack_relative\"",
        "\"stack_relative_indirect_y\"",
        "\"indirect_long\"",
        "\"indirect_long_y\"",
    ];

    for (path, source) in [
        (
            "execution_model/selector_bridge.rs",
            include_str!("execution_model/selector_bridge.rs"),
        ),
        (
            "execution_model/selector_encoding.rs",
            include_str!("execution_model/selector_encoding.rs"),
        ),
        (
            "selector_encoding_utils.rs",
            include_str!("selector_encoding_utils.rs"),
        ),
    ] {
        for term in banned_terms {
            assert!(
                !source.contains(term),
                "generic selector runtime file {path} contains banned M65816 selector term {term}"
            );
        }
    }
}

#[test]
fn generic_selector_runtime_guardrails_allow_family_owned_adapters_only() {
    let generic_selector_bridge = include_str!("execution_model/selector_bridge.rs");
    let generic_vm_opasm = include_str!("vm_opasm.rs");
    let generic_execution_model = include_str!("execution_model.rs");
    let intel_selector = include_str!("../../opforge-families/src/intel8080/selector.rs");
    let m68k_operand_surface = include_str!("../../opforge-families/src/m68k/operand_surface.rs");

    for term in [
        "lookup_i8085_extension",
        "lookup_z80_extension",
        "mode_key_for_z80_",
    ] {
        assert!(
            intel_selector.contains(term),
            "family-owned Intel selector adapter should retain term {term}"
        );
        assert!(
            !generic_selector_bridge.contains(term),
            "generic selector bridge should not regain family-owned Intel term {term}"
        );
    }

    for term in [
        "parse_postincrement_operand",
        "parse_predecrement_operand",
        "is_m68k_tex_mnemonic",
    ] {
        assert!(
            m68k_operand_surface.contains(term),
            "family-owned M68K operand adapter should retain term {term}"
        );
        assert!(
            !generic_vm_opasm.contains(term),
            "generic vm_opasm runtime should not regain family-owned M68K term {term}"
        );
    }

    for migrated in [
        "parse_register_pair_operand",
        "is_m68k_cas2_mnemonic",
        "is_m68k_long_divide_pair_mnemonic",
    ] {
        assert!(
            !m68k_operand_surface.contains(migrated),
            "retired pair callback remains: {migrated}"
        );
        assert!(
            !generic_vm_opasm.contains(migrated),
            "pair callback moved into generic parsing: {migrated}"
        );
    }
    assert!(generic_execution_model.contains("package::lower_operand_source_forms"));
    assert!(generic_vm_opasm.contains("crate::operand_surface_vm::execute"));

    assert!(
        generic_execution_model.contains("parse_runtime_operand_surface_expr"),
        "execution model should keep the family-owned operand-surface hook registration"
    );
    assert!(
        !generic_execution_model.contains("parse_postincrement_operand"),
        "execution model registration should not inline family-owned M68K operand parsing"
    );
}

#[test]
fn generic_selector_runtime_documentation_records_current_motorola68000_boundary_classification() {
    let doc = include_str!("../../../documentation/architecture/cpu-specific-arch-boundary.md");

    for required in [
        "no current Motorola 68000 selector-bridge resolver leak",
        "family-owned parser-boundary adapter",
        "native transitional selector seam",
    ] {
        assert!(
            doc.contains(required),
            "architecture boundary doc should record current Motorola 68000 classification phrase `{required}`"
        );
    }
}

#[test]
fn generic_vm_opasm_runtime_file_does_not_contain_m68k_operand_shape_vocabulary() {
    let banned_terms = [
        "family_allows_m68k_operand_shapes",
        "parse_m68k_",
        "is_m68k_",
        "\"TEX8\"",
        "\"CAS2\"",
        "\"DIVSL\"",
        "\"BFINS\"",
    ];

    let source = include_str!("vm_opasm.rs");
    for term in banned_terms {
        assert!(
            !source.contains(term),
            "generic vm_opasm runtime file contains banned M68K operand-shape term {term}"
        );
    }
}

#[test]
fn execution_model_encodes_m65c02_instruction_from_expr_operands() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let span = Span::default();
    let operands = vec![Expr::Number("4".to_string(), span)];
    let mut ctx = TestAssemblerContext::new();
    ctx.addr = 0;
    let bytes = model
        .encode_instruction_from_exprs("65c02", None, "BRA", &operands, &ctx)
        .expect("vm expr encode should succeed");
    assert_eq!(bytes, Some(vec![0x80, 0x02]));
}

#[test]
fn m65816_package_width_guards_select_scalar_width_and_diagnostic() {
    let registry = mos6502_family_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).unwrap();
    let span = Span::default();
    let operand = |value: &str| {
        [Expr::Immediate(
            Box::new(Expr::Number(value.into(), span)),
            span,
        )]
    };
    let mut ctx = TestAssemblerContext::new();
    let encode = |mnemonic, value, ctx: &TestAssemblerContext| {
        model.encode_instruction_from_exprs("65816", None, mnemonic, &operand(value), ctx)
    };
    assert_eq!(encode("BIT", "18", &ctx).unwrap(), Some(vec![0x89, 18]));
    assert!(encode("LDA", "4660", &ctx)
        .unwrap_err()
        .to_string()
        .contains("Accumulator immediate value 4660 out of range (0-255) in 8-bit mode"));

    use families::m65816::state::{ACCUMULATOR_8BIT_KEY, EMULATION_MODE_KEY, INDEX_8BIT_KEY};
    ctx.cpu_flags.insert(ACCUMULATOR_8BIT_KEY.into(), 0);
    assert_eq!(
        encode("LDA", "4660", &ctx).unwrap(),
        Some(vec![0xa9, 0x34, 0x12])
    );
    assert_eq!(encode("LDX", "18", &ctx).unwrap(), Some(vec![0xa2, 18]));
    ctx.cpu_flags.insert(INDEX_8BIT_KEY.into(), 0);
    assert_eq!(
        encode("LDX", "4660", &ctx).unwrap(),
        Some(vec![0xa2, 0x34, 0x12])
    );
    ctx.cpu_flags.insert(EMULATION_MODE_KEY.into(), 1);
    assert_eq!(encode("LDA", "18", &ctx).unwrap(), Some(vec![0xa9, 18]));
}

#[test]
fn execution_model_encodes_m65816_block_move_from_expr_operands() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let span = Span::default();
    let operands = vec![
        Expr::Number("1".to_string(), span),
        Expr::Number("2".to_string(), span),
    ];
    let ctx = TestAssemblerContext::new();
    let bytes = model
        .encode_instruction_from_exprs("65816", None, "MVN", &operands, &ctx)
        .expect("vm expr encode should succeed");
    assert_eq!(bytes, Some(vec![0x54, 0x01, 0x02]));
}

#[test]
fn execution_model_encodes_45gs02_plain_table_form_from_expr_operands() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let ctx = TestAssemblerContext::new();
    let bytes = model
        .encode_instruction_from_exprs("45gs02", None, "MAP", &[], &ctx)
        .expect("vm expr encode should succeed");
    assert_eq!(bytes, Some(vec![0x5C]));
}

#[test]
fn execution_model_encodes_45gs02_q_prefix_from_expr_operands() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let span = Span::default();
    let operands = vec![Expr::Immediate(
        Box::new(Expr::Number("1".to_string(), span)),
        span,
    )];
    let ctx = TestAssemblerContext::new();
    let bytes = model
        .encode_instruction_from_exprs("45gs02", None, "ADCQ", &operands, &ctx)
        .expect("vm expr encode should succeed");
    assert_eq!(bytes, Some(vec![0x42, 0x42, 0x69, 0x01]));
}

#[test]
fn execution_model_encodes_45gs02_flat_memory_form_from_expr_operands() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let span = Span::default();
    let operands = vec![
        Expr::Indirect(Box::new(Expr::Number("32".to_string(), span)), span),
        Expr::Register("Z".to_string(), span),
    ];
    let ctx = TestAssemblerContext::new();
    let bytes = model
        .encode_instruction_from_exprs("45gs02", None, "LDA", &operands, &ctx)
        .expect("vm expr encode should succeed");
    assert_eq!(bytes, Some(vec![0xEA, 0xB1, 0x20]));
}

#[test]
fn execution_model_encodes_45gs02_bsr_pass1_placeholder_and_pass2_error() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let span = Span::default();
    let operands = vec![Expr::Number("50000".to_string(), span)];

    let mut pass1_ctx = TestAssemblerContext::new();
    pass1_ctx.pass = 1;
    pass1_ctx.addr = 0;
    let pass1 = model
        .encode_instruction_from_exprs("45gs02", None, "BSR", &operands, &pass1_ctx)
        .expect("pass1 vm expr encode should succeed");
    assert_eq!(pass1, Some(vec![0x63, 0x00, 0x00]));

    let mut pass2_ctx = TestAssemblerContext::new();
    pass2_ctx.pass = 2;
    pass2_ctx.addr = 0;
    let err = model
        .encode_instruction_from_exprs("45gs02", None, "BSR", &operands, &pass2_ctx)
        .expect_err("pass2 vm expr encode should reject out-of-range relfar");
    assert!(err.to_string().contains("Long branch target out of range"));
}

#[test]
fn execution_model_reports_expr_resolver_support_by_family() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    assert!(model.supports_expr_resolution_for_family("mos6502"));
    assert!(model.supports_expr_resolution_for_family("MOS6502"));
    assert!(model.supports_expr_resolution_for_family("intel8080"));
    assert!(model.supports_expr_resolution_for_family("motorola6800"));
}

#[test]
fn execution_model_expr_encode_returns_none_for_unsupported_intel_shape() {
    let model =
        HierarchyExecutionModel::from_chunks(intel_only_chunks()).expect("execution model build");
    let span = Span::default();
    let operands = vec![Expr::Number("66".to_string(), span)];
    let ctx = TestAssemblerContext::new();

    let bytes = model
        .encode_instruction_from_exprs("8085", None, "MVI", &operands, &ctx)
        .expect("unsupported shape should continue to resolve as None");
    assert!(bytes.is_none());
    assert!(model.expr_resolution_is_strict_for_family("intel8080"));
}

#[test]
fn execution_model_intel_expr_resolver_encodes_matching_mvi_program() {
    let mut chunks = intel_only_chunks();
    let mvi_a = families::intel8080::table::lookup_instruction("MVI", Some("A"), None)
        .expect("MVI A should exist");
    chunks.tables[0].mode_key = mode_key_for_instruction_entry(mvi_a);
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let span = Span::default();
    let operands = vec![
        Expr::Identifier("A".to_string(), span),
        Expr::Number("66".to_string(), span),
    ];
    let ctx = TestAssemblerContext::new();
    let bytes = model
        .encode_instruction_from_exprs("8085", None, "MVI", &operands, &ctx)
        .expect("intel expr resolver should encode MVI");
    assert_eq!(bytes, Some(vec![0x3E, 0x42]));
}

#[test]
fn serialized_zilog_byte_load_matrix_matches_canonical_tables() {
    use crate::binary_source_package::{BinarySourcePackage, CandidateRecipe, Projection};
    use crate::runtime_model_core::RuntimeModelCore;
    use families::intel8080::FAMILY_INSTRUCTION_TABLE;

    let bytes = build_hierarchy_package_from_registry(&parity_registry()).unwrap();
    let model = RuntimeModelCore::from_package_bytes(&bytes).unwrap();
    let resolved = model.resolve_pipeline("z80", Some("zilog")).unwrap();
    let package = BinarySourcePackage::prepare(&model, &resolved).unwrap();
    let names = &package.names;
    let inputs_for = |program_name| {
        package
            .candidates
            .iter()
            .filter_map(move |candidate| match &candidate.recipe {
                CandidateRecipe::SemanticInputs { program, inputs }
                    if names[usize::from(*program)] == program_name =>
                {
                    Some(inputs.as_slice())
                }
                _ => None,
            })
    };
    let byte_moves = inputs_for("enc.intel8080.byte-move").collect::<Vec<_>>();
    let byte_loads = inputs_for("enc.intel8080.byte-load").collect::<Vec<_>>();
    assert_eq!(byte_moves.len(), 3);
    assert_eq!(byte_loads.len(), 2);

    let register = |name| {
        model
            .register_encoding_for_resolved(&resolved, name)
            .unwrap()
    };
    for row in FAMILY_INSTRUCTION_TABLE {
        match row.mnemonic {
            "MOV" => {
                let dest = register(row.reg1);
                let source = register(row.reg2);
                assert!(byte_moves.contains(
                    &[
                        Projection::Register {
                            operand: 0,
                            class: dest.class
                        },
                        Projection::Register {
                            operand: 1,
                            class: source.class
                        },
                    ]
                    .as_slice()
                ));
                assert_eq!(
                    model
                        .execute_encoding_program(
                            &resolved,
                            "enc.intel8080.byte-move",
                            &[i64::from(dest.index), i64::from(source.index)]
                        )
                        .unwrap(),
                    [row.opcode],
                );
            }
            "MVI" => {
                let dest = register(row.reg1);
                assert!(byte_loads.contains(
                    &[
                        Projection::Register {
                            operand: 0,
                            class: dest.class
                        },
                        Projection::ScalarExpression(1),
                    ]
                    .as_slice()
                ));
                for (value, expected) in [(0, 0), (0x123, 0x23), (-1, 0xff)] {
                    assert_eq!(
                        model
                            .execute_encoding_program(
                                &resolved,
                                "enc.intel8080.byte-load",
                                &[i64::from(dest.index), value]
                            )
                            .unwrap(),
                        [row.opcode, expected],
                    );
                }
            }
            _ => {}
        }
    }
    let memory = register("M");
    assert!(!byte_moves.contains(
        &[
            Projection::Register {
                operand: 0,
                class: memory.class
            },
            Projection::Register {
                operand: 1,
                class: memory.class
            },
        ]
        .as_slice()
    ));
    let intel = model.resolve_pipeline("z80", Some("intel8080")).unwrap();
    let package = BinarySourcePackage::prepare(&model, &intel).unwrap();
    assert!(package.candidates.iter().all(|candidate| {
        match &candidate.recipe {
            CandidateRecipe::SemanticInputs { program, .. } => !matches!(
                package.names[usize::from(*program)].as_str(),
                "enc.intel8080.byte-move" | "enc.intel8080.byte-load"
            ),
            _ => true,
        }
    }));
}

#[test]
fn execution_model_intel_expr_encode_supports_z80_jp_ix_iy() {
    let registry = parity_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model");
    let span = Span::default();
    let ix_operands = vec![Expr::Indirect(
        Box::new(Expr::Identifier("IX".to_string(), span)),
        span,
    )];
    let iy_operands = vec![Expr::Indirect(
        Box::new(Expr::Identifier("IY".to_string(), span)),
        span,
    )];
    let ctx = TestAssemblerContext::new();

    let ix_bytes = model
        .encode_instruction_from_exprs("z80", None, "JP", &ix_operands, &ctx)
        .expect("JP (IX) should resolve via intel expr resolver");
    let iy_bytes = model
        .encode_instruction_from_exprs("z80", None, "JP", &iy_operands, &ctx)
        .expect("JP (IY) should resolve via intel expr resolver");

    assert_eq!(ix_bytes, Some(vec![0xDD, 0xE9]));
    assert_eq!(iy_bytes, Some(vec![0xFD, 0xE9]));
}

#[test]
fn execution_model_intel_expr_encode_supports_z80_im_modes() {
    let registry = parity_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model");
    let span = Span::default();
    let ctx = TestAssemblerContext::new();

    let im0 = model
        .encode_instruction_from_exprs("z80", None, "IM", &[Expr::Number("0".into(), span)], &ctx)
        .expect("IM 0 should resolve");
    let im1 = model
        .encode_instruction_from_exprs("z80", None, "IM", &[Expr::Number("1".into(), span)], &ctx)
        .expect("IM 1 should resolve");
    let im2 = model
        .encode_instruction_from_exprs("z80", None, "IM", &[Expr::Number("2".into(), span)], &ctx)
        .expect("IM 2 should resolve");

    assert_eq!(im0, Some(vec![0xED, 0x46]));
    assert_eq!(im1, Some(vec![0xED, 0x56]));
    assert_eq!(im2, Some(vec![0xED, 0x5E]));
}

#[test]
fn execution_model_intel_expr_encode_supports_z80_half_index_forms() {
    let registry = parity_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model");
    let span = Span::default();
    let ctx = TestAssemblerContext::new();

    let ld_rr = model
        .encode_instruction_from_exprs(
            "z80",
            None,
            "LD",
            &[
                Expr::Register("IXH".to_string(), span),
                Expr::Register("B".to_string(), span),
            ],
            &ctx,
        )
        .expect("LD IXH,B should resolve");
    let ld_imm = model
        .encode_instruction_from_exprs(
            "z80",
            None,
            "LD",
            &[
                Expr::Register("IYL".to_string(), span),
                Expr::Number("18".to_string(), span),
            ],
            &ctx,
        )
        .expect("LD IYL,18 should resolve");
    let inc = model
        .encode_instruction_from_exprs(
            "z80",
            None,
            "INC",
            &[Expr::Register("IYH".to_string(), span)],
            &ctx,
        )
        .expect("INC IYH should resolve");
    let sub = model
        .encode_instruction_from_exprs(
            "z80",
            None,
            "SUB",
            &[Expr::Register("IXL".to_string(), span)],
            &ctx,
        )
        .expect("SUB IXL should resolve");
    let xor = model
        .encode_instruction_from_exprs(
            "z80",
            None,
            "XOR",
            &[
                Expr::Register("A".to_string(), span),
                Expr::Register("IYH".to_string(), span),
            ],
            &ctx,
        )
        .expect("XOR A,IYH should resolve");

    assert_eq!(ld_rr, Some(vec![0xDD, 0x60]));
    assert_eq!(ld_imm, Some(vec![0xFD, 0x2E, 0x12]));
    assert_eq!(inc, Some(vec![0xFD, 0x24]));
    assert_eq!(sub, Some(vec![0xDD, 0x95]));
    assert_eq!(xor, Some(vec![0xFD, 0xAC]));
}

#[test]
fn execution_model_intel_expr_encode_supports_z80_indexed_cb_rotate() {
    let registry = parity_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model");
    let span = Span::default();
    let ctx = TestAssemblerContext::new();
    let operands = [Expr::Indirect(
        Box::new(Expr::Identifier("IX".to_string(), span)),
        span,
    )];

    let bytes = model
        .encode_instruction_from_exprs("z80", None, "RLC", &operands, &ctx)
        .expect("RLC (IX) should resolve");

    assert_eq!(bytes, Some(vec![0xDD, 0xCB, 0x00, 0x06]));
}

#[test]
fn execution_model_intel_expr_encode_supports_z80_indexed_cb_bit() {
    let registry = parity_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model");
    let span = Span::default();
    let ctx = TestAssemblerContext::new();
    let operands = [
        Expr::Number("2".to_string(), span),
        Expr::Indirect(Box::new(Expr::Identifier("IY".to_string(), span)), span),
    ];

    let bytes = model
        .encode_instruction_from_exprs("z80", None, "BIT", &operands, &ctx)
        .expect("BIT 2,(IY) should resolve");

    assert_eq!(bytes, Some(vec![0xFD, 0xCB, 0x00, 0x56]));
}

#[test]
fn execution_model_intel_expr_encode_supports_z80_nonindexed_cb_bit_forms() {
    let registry = parity_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model");
    let span = Span::default();
    let ctx = TestAssemblerContext::new();

    let bit = model
        .encode_instruction_from_exprs(
            "z80",
            None,
            "BIT",
            &[
                Expr::Number("2".to_string(), span),
                Expr::Register("A".to_string(), span),
            ],
            &ctx,
        )
        .expect("BIT 2,A should resolve");
    let res = model
        .encode_instruction_from_exprs(
            "z80",
            None,
            "RES",
            &[
                Expr::Number("6".to_string(), span),
                Expr::Indirect(Box::new(Expr::Identifier("HL".to_string(), span)), span),
            ],
            &ctx,
        )
        .expect("RES 6,(HL) should resolve");
    let set = model
        .encode_instruction_from_exprs(
            "z80",
            None,
            "SET",
            &[
                Expr::Number("4".to_string(), span),
                Expr::Register("E".to_string(), span),
            ],
            &ctx,
        )
        .expect("SET 4,E should resolve");

    assert_eq!(bit, Some(vec![0xCB, 0x57]));
    assert_eq!(res, Some(vec![0xCB, 0xB6]));
    assert_eq!(set, Some(vec![0xCB, 0xE3]));
}

#[test]
fn execution_model_intel_expr_encode_supports_z80_indexed_memory_ld_forms() {
    let registry = parity_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model");
    let span = Span::default();
    let ctx = TestAssemblerContext::new();
    let load_from_idx = [
        Expr::Identifier("A".to_string(), span),
        Expr::Indirect(Box::new(Expr::Identifier("IX".to_string(), span)), span),
    ];
    let store_imm_idx = [
        Expr::Indirect(Box::new(Expr::Identifier("IY".to_string(), span)), span),
        Expr::Number("66".to_string(), span),
    ];

    let load_bytes = model
        .encode_instruction_from_exprs("z80", None, "LD", &load_from_idx, &ctx)
        .expect("LD A,(IX) should resolve");
    let store_bytes = model
        .encode_instruction_from_exprs("z80", None, "LD", &store_imm_idx, &ctx)
        .expect("LD (IY),n should resolve");

    assert_eq!(load_bytes, Some(vec![0xDD, 0x7E, 0x00]));
    assert_eq!(store_bytes, Some(vec![0xFD, 0x36, 0x00, 0x42]));
}

#[test]
fn execution_model_intel_expr_candidate_supports_z80_ld_indirect_forms() {
    let span = Span::default();
    let load_candidate = intel8080_ld_indirect_candidate(
        "LD",
        "z80",
        &[
            IntelOperand::Register("BC".to_string(), span),
            IntelOperand::IndirectAddress16(0x4000, span),
        ],
    )
    .expect("LD BC,(nn) should yield a VM candidate");
    let store_candidate = intel8080_ld_indirect_candidate(
        "LD",
        "z80",
        &[
            IntelOperand::IndirectAddress16(0x5000, span),
            IntelOperand::Register("IY".to_string(), span),
        ],
    )
    .expect("LD (nn),IY should yield a VM candidate");

    assert_eq!(
        load_candidate.mode_key,
        mode_key_for_z80_ld_indirect("BC", false).expect("valid mode key")
    );
    assert_eq!(load_candidate.operand_bytes, vec![vec![0x00, 0x40]]);
    assert_eq!(
        store_candidate.mode_key,
        mode_key_for_z80_ld_indirect("IY", true).expect("valid mode key")
    );
    assert_eq!(store_candidate.operand_bytes, vec![vec![0x00, 0x50]]);
}

#[test]
fn execution_model_intel_expr_candidate_supports_rst_vector_forms() {
    let span = Span::default();
    let candidate = intel8080_candidate_from_resolved(
        "RST",
        "8085",
        &[IntelOperand::RstVector(3, span)],
        &TestAssemblerContext::new(),
    )
    .expect("RST 3 should yield a VM candidate");
    let entry = families::intel8080::table::lookup_instruction("RST", Some("3"), None)
        .expect("RST 3 table entry should exist");
    assert_eq!(candidate.mode_key, mode_key_for_instruction_entry(entry));
    assert!(candidate.operand_bytes.is_empty());
}

#[test]
fn execution_model_intel_expr_encode_supports_z80_indexed_memory_alu_forms() {
    let registry = parity_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model");
    let span = Span::default();
    let ctx = TestAssemblerContext::new();
    let and_idx = [Expr::Indirect(
        Box::new(Expr::Identifier("IX".to_string(), span)),
        span,
    )];
    let sub_a_idx = [
        Expr::Identifier("A".to_string(), span),
        Expr::Indirect(Box::new(Expr::Identifier("IY".to_string(), span)), span),
    ];

    let and_bytes = model
        .encode_instruction_from_exprs("z80", None, "AND", &and_idx, &ctx)
        .expect("AND (IX) should resolve");
    let sub_bytes = model
        .encode_instruction_from_exprs("z80", None, "SUB", &sub_a_idx, &ctx)
        .expect("SUB A,(IY) should resolve");

    assert_eq!(and_bytes, Some(vec![0xDD, 0xA6, 0x00]));
    assert_eq!(sub_bytes, Some(vec![0xFD, 0x96, 0x00]));
}

#[test]
fn execution_model_allows_registering_fn_family_expr_resolver() {
    let mut model =
        HierarchyExecutionModel::from_chunks(intel_only_chunks()).expect("execution model build");
    let replaced = model.register_expr_resolver_for_family("intel8080", intel_test_expr_resolver);
    assert!(replaced.is_some());
    assert!(model.supports_expr_resolution_for_family("intel8080"));
    assert!(model.expr_resolution_is_strict_for_family("intel8080"));

    let span = Span::default();
    let operands = vec![Expr::Number("66".to_string(), span)];
    let ctx = TestAssemblerContext::new();
    let bytes = model
        .encode_instruction_from_exprs("8085", None, "MVI", &operands, &ctx)
        .expect("expr encode should succeed through registered resolver");
    assert_eq!(bytes, Some(vec![0x3E, 0x42]));
}

#[test]
fn execution_model_allows_registering_trait_family_expr_resolver() {
    let mut model =
        HierarchyExecutionModel::from_chunks(intel_only_chunks()).expect("execution model build");
    let replaced = model.register_family_expr_resolver(Box::new(IntelDynResolver));
    assert!(replaced.is_some());
    assert!(model.supports_expr_resolution_for_family("intel8080"));
    assert!(model.expr_resolution_is_strict_for_family("intel8080"));

    let span = Span::default();
    let operands = vec![Expr::Number("66".to_string(), span)];
    let ctx = TestAssemblerContext::new();
    let bytes = model
        .encode_instruction_from_exprs("8085", None, "MVI", &operands, &ctx)
        .expect("expr encode should succeed through trait resolver");
    assert_eq!(bytes, Some(vec![0x3E, 0x42]));
}

#[test]
fn execution_model_intel_expr_resolver_is_strict() {
    let model =
        HierarchyExecutionModel::from_chunks(intel_only_chunks()).expect("execution model build");
    assert!(model.supports_expr_resolution_for_family("intel8080"));
    assert!(model.expr_resolution_is_strict_for_family("intel8080"));
}

#[test]
fn execution_model_defer_native_diagnostics_uses_resolver_capability() {
    let registry = parity_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");

    assert!(model.defer_native_diagnostics_on_expr_none("intel8080"));
    assert!(!model.defer_native_diagnostics_on_expr_none("mos6502"));
    assert!(!model.defer_native_diagnostics_on_expr_none("motorola6800"));
    assert!(!model.defer_native_diagnostics_on_expr_none("unknown"));
}

#[test]
fn execution_model_m6800_expr_resolver_is_strict() {
    let registry = parity_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    assert!(model.supports_expr_resolution_for_family("motorola6800"));
    assert!(model.expr_resolution_is_strict_for_family("motorola6800"));
}

#[test]
fn execution_model_m6800_expr_encode_supports_m6809_and_hd6309_paths() {
    let registry = parity_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let span = Span::default();
    let ctx = TestAssemblerContext::new();

    let m6809_immediate = [Expr::Immediate(
        Box::new(Expr::Number("66".to_string(), span)),
        span,
    )];
    let m6809_indexed = [
        Expr::Number("0".to_string(), span),
        Expr::Identifier("X".to_string(), span),
    ];

    let lda_imm = model
        .encode_instruction_from_exprs("m6809", None, "LDA", &m6809_immediate, &ctx)
        .expect("m6809 immediate should resolve");
    let ldy_imm = model
        .encode_instruction_from_exprs("m6809", None, "LDY", &m6809_immediate, &ctx)
        .expect("m6809 prefixed immediate should resolve");
    let lda_indexed = model
        .encode_instruction_from_exprs("m6809", None, "LDA", &m6809_indexed, &ctx)
        .expect("m6809 indexed should resolve");
    let sty_indexed = model
        .encode_instruction_from_exprs("m6809", None, "STY", &m6809_indexed, &ctx)
        .expect("m6809 prefixed indexed should resolve");
    let sexw = model
        .encode_instruction_from_exprs("hd6309", None, "SEXW", &[], &ctx)
        .expect("hd6309 extension should resolve");
    let h6309_ldy = model
        .encode_instruction_from_exprs("hd6309", None, "LDY", &m6809_immediate, &ctx)
        .expect("hd6309 baseline prefixed immediate should resolve");

    assert_eq!(lda_imm, Some(vec![0x86, 0x42]));
    assert_eq!(ldy_imm, Some(vec![0x10, 0x8E, 0x00, 0x42]));
    assert_eq!(lda_indexed, Some(vec![0xA6, 0x00]));
    assert_eq!(sty_indexed, Some(vec![0x10, 0xAF, 0x00]));
    assert_eq!(sexw, Some(vec![0x14]));
    assert_eq!(h6309_ldy, Some(vec![0x10, 0x8E, 0x00, 0x42]));
}

#[test]
fn execution_model_selector_gate_only_uses_cpu_capability() {
    let registry = parity_registry();
    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");

    assert!(crate::vm_opasm::selector_gate_only_expr_runtime_for_cpu(
        &model, "65816"
    ));
    assert!(!crate::vm_opasm::selector_gate_only_expr_runtime_for_cpu(
        &model, "6502"
    ));
}

#[test]
fn execution_model_encodes_m65816_forced_long_from_expr_operands() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let span = Span::default();
    let operands = vec![
        Expr::Number("1193046".to_string(), span),
        Expr::Register("l".to_string(), span),
    ];
    let ctx = TestAssemblerContext::new();
    let bytes = model
        .encode_instruction_from_exprs("65816", None, "LDA", &operands, &ctx)
        .expect("vm expr encode should succeed");
    assert_eq!(bytes, Some(vec![0xAF, 0x56, 0x34, 0x12]));
}

#[test]
fn execution_model_encodes_m65816_forced_data_bank_from_expr_operands() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let span = Span::default();
    let operands = vec![
        Expr::Number("4660".to_string(), span),
        Expr::Register("b".to_string(), span),
    ];
    let ctx = TestAssemblerContext::new();
    let bytes = model
        .encode_instruction_from_exprs("65816", None, "LDA", &operands, &ctx)
        .expect("vm expr encode should succeed");
    assert_eq!(bytes, Some(vec![0xAD, 0x34, 0x12]));
}

#[test]
fn execution_model_encodes_m65816_forced_program_bank_from_expr_operands() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let span = Span::default();
    let operands = vec![
        Expr::Number("4660".to_string(), span),
        Expr::Register("k".to_string(), span),
    ];
    let ctx = TestAssemblerContext::new();
    let bytes = model
        .encode_instruction_from_exprs("65816", None, "JMP", &operands, &ctx)
        .expect("vm expr encode should succeed");
    assert_eq!(bytes, Some(vec![0x4C, 0x34, 0x12]));
}

#[test]
fn execution_model_encodes_m65816_forced_direct_page_from_expr_operands() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let span = Span::default();
    let operands = vec![
        Expr::Identifier("target".to_string(), span),
        Expr::Register("d".to_string(), span),
    ];
    let mut ctx = TestAssemblerContext::new();
    ctx.values.insert("target".to_string(), 0x20F0);
    ctx.cpu_flags
        .insert(state::DIRECT_PAGE_KEY.to_string(), 0x2000);
    ctx.cpu_flags
        .insert(state::DIRECT_PAGE_KNOWN_KEY.to_string(), 1);
    let bytes = model
        .encode_instruction_from_exprs("65816", None, "LDA", &operands, &ctx)
        .expect("vm expr encode should succeed");
    assert_eq!(bytes, Some(vec![0xA5, 0xF0]));
}

#[test]
fn execution_model_encodes_m65816_forced_long_unresolved_symbol_on_pass1() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let span = Span::default();
    let operands = vec![
        Expr::Identifier("target".to_string(), span),
        Expr::Register("l".to_string(), span),
    ];
    let mut ctx = TestAssemblerContext::new();
    ctx.pass = 1;
    let bytes = model
        .encode_instruction_from_exprs("65816", None, "LDA", &operands, &ctx)
        .expect("vm expr encode should succeed");
    assert_eq!(bytes, Some(vec![0xAF, 0x00, 0x00, 0x00]));
}

#[test]
fn execution_model_encodes_m65816_unresolved_symbol_as_absolute_when_bank_is_stable() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let span = Span::default();
    let operands = vec![Expr::Identifier("target".to_string(), span)];
    let mut ctx = TestAssemblerContext::new();
    ctx.pass = 1;
    let bytes = model
        .encode_instruction_from_exprs("65816", None, "LDA", &operands, &ctx)
        .expect("vm expr encode should succeed");
    assert_eq!(bytes, Some(vec![0xAD, 0x00, 0x00]));
}

#[test]
fn execution_model_encodes_m65816_unresolved_symbol_as_long_when_bank_unknown() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let span = Span::default();
    let operands = vec![Expr::Identifier("target".to_string(), span)];
    let mut ctx = TestAssemblerContext::new();
    ctx.pass = 1;
    ctx.cpu_flags
        .insert(state::DATA_BANK_KNOWN_KEY.to_string(), 0);
    let bytes = model
        .encode_instruction_from_exprs("65816", None, "LDA", &operands, &ctx)
        .expect("vm expr encode should succeed");
    assert_eq!(bytes, Some(vec![0xAF, 0x00, 0x00, 0x00]));
}

#[test]
fn execution_model_folds_m65816_high_bank_literal_to_absolute_when_bank_matches() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let span = Span::default();
    let operands = vec![Expr::Number("1193046".to_string(), span)];
    let mut ctx = TestAssemblerContext::new();
    ctx.cpu_flags.insert(state::DATA_BANK_KEY.to_string(), 0x12);
    ctx.cpu_flags
        .insert(state::DATA_BANK_EXPLICIT_KEY.to_string(), 1);
    ctx.cpu_flags
        .insert(state::DATA_BANK_KNOWN_KEY.to_string(), 1);
    let bytes = model
        .encode_instruction_from_exprs("65816", None, "LDA", &operands, &ctx)
        .expect("vm expr encode should succeed");
    assert_eq!(bytes, Some(vec![0xAD, 0x56, 0x34]));
}

#[test]
fn execution_model_keeps_m65816_high_bank_literal_long_when_bank_mismatches() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let span = Span::default();
    let operands = vec![Expr::Number("1193046".to_string(), span)];
    let ctx = TestAssemblerContext::new();
    let bytes = model
        .encode_instruction_from_exprs("65816", None, "LDA", &operands, &ctx)
        .expect("vm expr encode should succeed");
    assert_eq!(bytes, Some(vec![0xAF, 0x56, 0x34, 0x12]));
}

#[test]
fn execution_model_reports_m65816_invalid_force_override_without_fallback() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let span = Span::default();
    let operands = vec![
        Expr::Number("1193046".to_string(), span),
        Expr::Register("k".to_string(), span),
    ];
    let ctx = TestAssemblerContext::new();
    let err = model
        .encode_instruction_from_exprs("65816", None, "LDA", &operands, &ctx)
        .expect_err("vm runtime should reject invalid force override");
    assert_eq!(
        err.to_string(),
        "Explicit addressing override ',k' is not valid for LDA"
    );
}

#[test]
fn execution_model_reports_m65816_force_data_bank_unknown() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let span = Span::default();
    let operands = vec![
        Expr::Number("1193046".to_string(), span),
        Expr::Register("b".to_string(), span),
    ];
    let mut ctx = TestAssemblerContext::new();
    ctx.cpu_flags
        .insert(state::DATA_BANK_KNOWN_KEY.to_string(), 0);
    let err = model
        .encode_instruction_from_exprs("65816", None, "LDA", &operands, &ctx)
        .expect_err("vm runtime should require known data bank");
    assert!(err.to_string().contains(".assume dbr"));
    assert!(err.to_string().contains("forced with ',l'"));
}

#[test]
fn m6502_expr_candidates_prefer_absolute_for_unstable_symbols() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let resolved = model
        .resolve_pipeline("m6502", None)
        .expect("resolve m6502 pipeline");

    let span = Span::default();
    let expr = Expr::Identifier("target".to_string(), span);
    let mut ctx = TestAssemblerContext::new();
    ctx.values.insert("target".to_string(), 0x10);
    ctx.finalized.insert("target".to_string(), false);
    let candidates = model
        .select_candidates_from_exprs_mos6502(&resolved, "LDA", &[expr], &ctx)
        .expect("m6502 selector candidates")
        .expect("m6502 candidates should exist");
    assert_eq!(candidates[0].mode_key, "absolute");
    assert!(candidates
        .iter()
        .all(|candidate| candidate.mode_key != "zeropage"));
}

#[test]
fn m6502_expr_candidates_use_portable_eval_under_rollout_gate() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let resolved = model
        .resolve_pipeline("m6502", None)
        .expect("resolve m6502 pipeline");

    let span = Span::default();
    let expr = Expr::Number("66".to_string(), span);
    let mut ctx = TestAssemblerContext::new();
    ctx.fail_eval_expr = true;

    let candidates = model
        .select_candidates_from_exprs_mos6502(&resolved, "LDA", &[expr], &ctx)
        .expect("m6502 selector candidates")
        .expect("m6502 candidates should exist");

    assert_eq!(candidates[0].operand_bytes, vec![vec![66]]);
}

#[test]
fn execution_model_vm_encode_supports_m65c02_bit_branch_tables() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let operands = MOS6502Operands(vec![
        Operand::ZeroPage(0x12, Span::default()),
        Operand::Relative(0x05, Span::default()),
    ]);
    let bytes = model
        .encode_instruction("65c02", None, "BBR0", &operands)
        .expect("vm encode should resolve");
    assert_eq!(bytes, Some(vec![0x0F, 0x12, 0x05]));
}

#[test]
fn execution_model_uses_package_tabl_programs_for_vm_encode() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    let mut patched = false;
    for program in &mut chunks.tables {
        // CPU-owned tables override family rows. Mutate the row this resolved
        // pipeline actually selects, so the assertion proves package authority.
        let is_m6502_cpu_owner = matches!(&program.owner, ScopedOwner::Cpu(owner) if owner.eq_ignore_ascii_case("m6502"));
        if is_m6502_cpu_owner
            && program.mnemonic.eq_ignore_ascii_case("lda")
            && program.mode_key.eq_ignore_ascii_case("immediate")
        {
            program.program = vec![OP_EMIT_U8, 0xEA, OP_EMIT_OPERAND, 0x00, OP_END];
            patched = true;
            break;
        }
    }
    assert!(
        patched,
        "expected to patch LDA immediate VM program in TABL"
    );

    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let operands = MOS6502Operands(vec![Operand::Immediate(0x42, Span::default())]);
    let bytes = model
        .encode_instruction("m6502", None, "LDA", &operands)
        .expect("vm encode should succeed")
        .expect("m6502 vm program should be available");
    assert_eq!(bytes, vec![0xEA, 0x42]);
}

#[test]
fn execution_model_loads_from_encoded_package_bytes() {
    let registry = mos6502_family_registry();

    let package_bytes =
        build_hierarchy_package_from_registry(&registry).expect("package bytes build");
    let model = HierarchyExecutionModel::from_package_bytes(package_bytes.as_slice())
        .expect("execution model build from package bytes");
    let operands = MOS6502Operands(vec![Operand::Immediate(0x42, Span::default())]);
    let bytes = model
        .encode_instruction("m6502", None, "LDA", &operands)
        .expect("vm encode should succeed")
        .expect("m6502 vm program should be available");
    assert_eq!(bytes, vec![0xA9, 0x42]);
}

#[test]
fn execution_model_resolves_registry_cpu_aliases_from_package_bytes() {
    let registry = mos6502_family_registry();

    let package_bytes =
        build_hierarchy_package_from_registry(&registry).expect("package bytes build");
    let model = HierarchyExecutionModel::from_package_bytes(package_bytes.as_slice())
        .expect("execution model build from package bytes");

    assert_eq!(
        model.canonical_cpu_id_for_input("6502"),
        Some("m6502".to_string())
    );
    assert_eq!(
        model.canonical_cpu_id_for_input("65c816"),
        Some("65816".to_string())
    );

    let m6502 = model
        .resolve_pipeline("6502", None)
        .expect("6502 alias pipeline should resolve");
    assert_eq!(m6502.cpu_id, "m6502");

    let m65816 = model
        .resolve_pipeline("65c816", None)
        .expect("65c816 alias pipeline should resolve");
    assert_eq!(m65816.cpu_id, "65816");
}

#[test]
fn ultimate64_abi_runtime_model_owns_package_bytes_after_load() {
    let registry = mos6502_family_registry();

    let mut package_bytes =
        build_hierarchy_package_from_registry(&registry).expect("package bytes build");
    let model = HierarchyExecutionModel::from_package_bytes(package_bytes.as_slice())
        .expect("execution model build from package bytes");
    package_bytes.fill(0);

    let tokens = model
        .tokenize_portable_statement_vm_authoritative("m6502", None, "LDA #$42", 1)
        .expect("runtime model should not borrow package buffer after load");
    assert!(
        !tokens.is_empty(),
        "expected tokens after package buffer reuse"
    );
}

#[test]
fn native6502_abi_control_block_v1_layout_is_stable() {
    assert_eq!(NATIVE_6502_ABI_MAGIC_V1, *b"OT65");
    assert_eq!(NATIVE_6502_ABI_VERSION_V1, 0x0001);
    assert_eq!(NATIVE_6502_CONTROL_BLOCK_SIZE_V1, 32);

    assert_eq!(NATIVE_6502_CB_MAGIC_OFFSET, 0);
    assert_eq!(NATIVE_6502_CB_ABI_VERSION_OFFSET, 4);
    assert_eq!(NATIVE_6502_CB_STRUCT_SIZE_OFFSET, 6);
    assert_eq!(NATIVE_6502_CB_CAPABILITY_FLAGS_OFFSET, 8);
    assert_eq!(NATIVE_6502_CB_STATUS_CODE_OFFSET, 10);
    assert_eq!(NATIVE_6502_CB_REQUEST_ID_OFFSET, 12);
    assert_eq!(NATIVE_6502_CB_RESERVED0_OFFSET, 14);
    assert_eq!(NATIVE_6502_CB_INPUT_PTR_OFFSET, 16);
    assert_eq!(NATIVE_6502_CB_INPUT_LEN_OFFSET, 18);
    assert_eq!(NATIVE_6502_CB_OUTPUT_PTR_OFFSET, 20);
    assert_eq!(NATIVE_6502_CB_OUTPUT_LEN_OFFSET, 22);
    assert_eq!(NATIVE_6502_CB_EXTENSION_PTR_OFFSET, 24);
    assert_eq!(NATIVE_6502_CB_EXTENSION_LEN_OFFSET, 26);
    assert_eq!(NATIVE_6502_CB_LAST_ERROR_PTR_OFFSET, 28);
    assert_eq!(NATIVE_6502_CB_LAST_ERROR_LEN_OFFSET, 30);
    assert_eq!(
        NATIVE_6502_CB_LAST_ERROR_LEN_OFFSET + std::mem::size_of::<u16>(),
        NATIVE_6502_CONTROL_BLOCK_SIZE_V1 as usize
    );

    assert_eq!(NATIVE_6502_CAPABILITY_EXT_TLV_V1, 1 << 0);
    assert_eq!(NATIVE_6502_CAPABILITY_STRUCT_LAYOUTS_V1, 1 << 1);
    assert_eq!(NATIVE_6502_CAPABILITY_ENUM_TABLES_V1, 1 << 2);

    let mut control_block = [0u8; NATIVE_6502_CONTROL_BLOCK_SIZE_V1 as usize];
    control_block[NATIVE_6502_CB_MAGIC_OFFSET..NATIVE_6502_CB_MAGIC_OFFSET + 4]
        .copy_from_slice(&NATIVE_6502_ABI_MAGIC_V1);
    control_block[NATIVE_6502_CB_ABI_VERSION_OFFSET..NATIVE_6502_CB_ABI_VERSION_OFFSET + 2]
        .copy_from_slice(&NATIVE_6502_ABI_VERSION_V1.to_le_bytes());
    control_block[NATIVE_6502_CB_STRUCT_SIZE_OFFSET..NATIVE_6502_CB_STRUCT_SIZE_OFFSET + 2]
        .copy_from_slice(&NATIVE_6502_CONTROL_BLOCK_SIZE_V1.to_le_bytes());
    control_block
        [NATIVE_6502_CB_CAPABILITY_FLAGS_OFFSET..NATIVE_6502_CB_CAPABILITY_FLAGS_OFFSET + 2]
        .copy_from_slice(
            &(NATIVE_6502_CAPABILITY_EXT_TLV_V1
                | NATIVE_6502_CAPABILITY_STRUCT_LAYOUTS_V1
                | NATIVE_6502_CAPABILITY_ENUM_TABLES_V1)
                .to_le_bytes(),
        );

    assert_eq!(
        &control_block[NATIVE_6502_CB_MAGIC_OFFSET..NATIVE_6502_CB_MAGIC_OFFSET + 4],
        b"OT65"
    );
    assert_eq!(
        u16::from_le_bytes([
            control_block[NATIVE_6502_CB_ABI_VERSION_OFFSET],
            control_block[NATIVE_6502_CB_ABI_VERSION_OFFSET + 1],
        ]),
        NATIVE_6502_ABI_VERSION_V1
    );
    assert_eq!(
        u16::from_le_bytes([
            control_block[NATIVE_6502_CB_STRUCT_SIZE_OFFSET],
            control_block[NATIVE_6502_CB_STRUCT_SIZE_OFFSET + 1],
        ]),
        NATIVE_6502_CONTROL_BLOCK_SIZE_V1
    );
    assert_eq!(
        u16::from_le_bytes([
            control_block[NATIVE_6502_CB_CAPABILITY_FLAGS_OFFSET],
            control_block[NATIVE_6502_CB_CAPABILITY_FLAGS_OFFSET + 1],
        ]),
        NATIVE_6502_CAPABILITY_EXT_TLV_V1
            | NATIVE_6502_CAPABILITY_STRUCT_LAYOUTS_V1
            | NATIVE_6502_CAPABILITY_ENUM_TABLES_V1
    );
}

#[test]
fn native6502_abi_entrypoint_ordinals_are_stable() {
    assert_eq!(NATIVE_6502_ENTRYPOINT_INIT_V1, 0);
    assert_eq!(NATIVE_6502_ENTRYPOINT_LOAD_PACKAGE_V1, 1);
    assert_eq!(NATIVE_6502_ENTRYPOINT_SET_PIPELINE_V1, 2);
    assert_eq!(NATIVE_6502_ENTRYPOINT_TOKENIZE_LINE_V1, 3);
    assert_eq!(NATIVE_6502_ENTRYPOINT_PARSE_LINE_V1, 4);
    assert_eq!(NATIVE_6502_ENTRYPOINT_ENCODE_INSTRUCTION_V1, 5);
    assert_eq!(NATIVE_6502_ENTRYPOINT_LAST_ERROR_V1, 6);
    assert_eq!(NATIVE_6502_ENTRYPOINT_EVALUATE_EXPRESSION_V1, 7);
    assert_eq!(NATIVE_6502_ENTRYPOINT_SELECT_INSTRUCTION_V1, 8);
    assert_eq!(NATIVE_6502_ENTRYPOINT_ENCODE_SELECTED_INSTRUCTION_V1, 9);
    assert_eq!(NATIVE_6502_ENTRYPOINT_COUNT_V1, 10);

    let ordinals = [
        NATIVE_6502_ENTRYPOINT_INIT_V1,
        NATIVE_6502_ENTRYPOINT_LOAD_PACKAGE_V1,
        NATIVE_6502_ENTRYPOINT_SET_PIPELINE_V1,
        NATIVE_6502_ENTRYPOINT_TOKENIZE_LINE_V1,
        NATIVE_6502_ENTRYPOINT_PARSE_LINE_V1,
        NATIVE_6502_ENTRYPOINT_ENCODE_INSTRUCTION_V1,
        NATIVE_6502_ENTRYPOINT_LAST_ERROR_V1,
        NATIVE_6502_ENTRYPOINT_EVALUATE_EXPRESSION_V1,
        NATIVE_6502_ENTRYPOINT_SELECT_INSTRUCTION_V1,
        NATIVE_6502_ENTRYPOINT_ENCODE_SELECTED_INSTRUCTION_V1,
    ];
    for (expected, ordinal) in ordinals.into_iter().enumerate() {
        assert_eq!(ordinal as usize, expected);
    }
}

#[test]
fn vm_runtime_mos6502_native6502_harness_evaluates_expression_via_active_abi() {
    let registry = native6502_m6502_registry();
    let package_bytes =
        build_hierarchy_package_from_registry(&registry).expect("package bytes build");
    let mut harness = Native6502Harness::new();
    let mut control_block = Native6502ControlBlockV1::new_v1();

    let init = harness.invoke_v1(
        &mut control_block,
        NATIVE_6502_ENTRYPOINT_INIT_V1,
        Native6502HarnessRequest::Init,
    );
    assert_eq!(init.status_code, NATIVE_6502_STATUS_OK_V1);

    let load = harness.invoke_v1(
        &mut control_block,
        NATIVE_6502_ENTRYPOINT_LOAD_PACKAGE_V1,
        Native6502HarnessRequest::LoadPackage {
            package_bytes: package_bytes.as_slice(),
        },
    );
    assert_eq!(
        load.status_code, NATIVE_6502_STATUS_OK_V1,
        "{:?}",
        load.output
    );

    let set_pipeline = harness.invoke_v1(
        &mut control_block,
        NATIVE_6502_ENTRYPOINT_SET_PIPELINE_V1,
        Native6502HarnessRequest::SetPipeline {
            cpu_id: "m6502",
            dialect_override: None,
        },
    );
    assert_eq!(set_pipeline.status_code, NATIVE_6502_STATUS_OK_V1);

    let source_line = "    lda #$42";
    let operand_text = "#$42";
    let operand_start_col = source_line.find(operand_text).expect("operand text") as u16 + 1;
    let operand_end_col = operand_start_col + operand_text.len() as u16;
    let assembler_ctx = TestAssemblerContext::new();
    let eval = harness.invoke_v1(
        &mut control_block,
        NATIVE_6502_ENTRYPOINT_EVALUATE_EXPRESSION_V1,
        Native6502HarnessRequest::EvaluateExpression {
            source_line,
            line_num: 1,
            operand_start_col,
            operand_end_col,
            mnemonic: Some("lda"),
            assembler_ctx: &assembler_ctx,
        },
    );

    assert_eq!(
        eval.status_code, NATIVE_6502_STATUS_OK_V1,
        "{:?}",
        eval.output
    );
    assert_eq!(control_block.output_len(), "VALUE 66".len() as u16);
    match eval.output {
        Native6502HarnessOutput::ExpressionEvaluation(
            NativePrvmHostExpressionEvaluation::Concrete { value },
        ) => assert_eq!(value, 0x42),
        other => panic!("unexpected expression evaluation output: {other:?}"),
    }
}

#[test]
fn vm_runtime_mos6502_native6502_harness_evaluates_branch_offset_expression_via_active_abi() {
    let registry = native6502_m6502_registry();
    let package_bytes =
        build_hierarchy_package_from_registry(&registry).expect("package bytes build");
    let mut harness = Native6502Harness::new();
    let mut control_block = Native6502ControlBlockV1::new_v1();

    let init = harness.invoke_v1(
        &mut control_block,
        NATIVE_6502_ENTRYPOINT_INIT_V1,
        Native6502HarnessRequest::Init,
    );
    assert_eq!(init.status_code, NATIVE_6502_STATUS_OK_V1);

    let load = harness.invoke_v1(
        &mut control_block,
        NATIVE_6502_ENTRYPOINT_LOAD_PACKAGE_V1,
        Native6502HarnessRequest::LoadPackage {
            package_bytes: package_bytes.as_slice(),
        },
    );
    assert_eq!(
        load.status_code, NATIVE_6502_STATUS_OK_V1,
        "{:?}",
        load.output
    );

    let set_pipeline = harness.invoke_v1(
        &mut control_block,
        NATIVE_6502_ENTRYPOINT_SET_PIPELINE_V1,
        Native6502HarnessRequest::SetPipeline {
            cpu_id: "m6502",
            dialect_override: None,
        },
    );
    assert_eq!(set_pipeline.status_code, NATIVE_6502_STATUS_OK_V1);

    let source_line = "    beq done - $ - 2";
    let operand_text = "done - $ - 2";
    let operand_start_col = source_line.find(operand_text).expect("operand text") as u16 + 1;
    let operand_end_col = operand_start_col + operand_text.len() as u16;
    let mut assembler_ctx = TestAssemblerContext::new();
    assembler_ctx.addr = 0x0800;
    assembler_ctx.values.insert("done".to_string(), 0x0805);
    assembler_ctx.finalized.insert("done".to_string(), true);
    let eval = harness.invoke_v1(
        &mut control_block,
        NATIVE_6502_ENTRYPOINT_EVALUATE_EXPRESSION_V1,
        Native6502HarnessRequest::EvaluateExpression {
            source_line,
            line_num: 1,
            operand_start_col,
            operand_end_col,
            mnemonic: Some("beq"),
            assembler_ctx: &assembler_ctx,
        },
    );

    assert_eq!(
        eval.status_code, NATIVE_6502_STATUS_OK_V1,
        "{:?}",
        eval.output
    );
    match eval.output {
        Native6502HarnessOutput::ExpressionEvaluation(
            NativePrvmHostExpressionEvaluation::Concrete { value },
        ) => assert_eq!(value, 3),
        other => panic!("unexpected branch-offset expression evaluation output: {other:?}"),
    }
}

#[test]
fn vm_runtime_mos6502_native6502_harness_reports_expression_parse_failures_via_active_abi() {
    let registry = native6502_m6502_registry();
    let package_bytes =
        build_hierarchy_package_from_registry(&registry).expect("package bytes build");
    let mut harness = Native6502Harness::new();
    let mut control_block = Native6502ControlBlockV1::new_v1();

    let init = harness.invoke_v1(
        &mut control_block,
        NATIVE_6502_ENTRYPOINT_INIT_V1,
        Native6502HarnessRequest::Init,
    );
    assert_eq!(init.status_code, NATIVE_6502_STATUS_OK_V1);

    let load = harness.invoke_v1(
        &mut control_block,
        NATIVE_6502_ENTRYPOINT_LOAD_PACKAGE_V1,
        Native6502HarnessRequest::LoadPackage {
            package_bytes: package_bytes.as_slice(),
        },
    );
    assert_eq!(
        load.status_code, NATIVE_6502_STATUS_OK_V1,
        "{:?}",
        load.output
    );

    let set_pipeline = harness.invoke_v1(
        &mut control_block,
        NATIVE_6502_ENTRYPOINT_SET_PIPELINE_V1,
        Native6502HarnessRequest::SetPipeline {
            cpu_id: "m6502",
            dialect_override: None,
        },
    );
    assert_eq!(set_pipeline.status_code, NATIVE_6502_STATUS_OK_V1);

    let assembler_ctx = TestAssemblerContext::new();
    for (source_line, operand_text, mnemonic) in [
        ("    lda [$20,X]", "[$20,X]", Some("lda")),
        ("    lda (A0,D0)", "(A0,D0)", Some("lda")),
    ] {
        let operand_start_col = source_line.find(operand_text).expect("operand text") as u16 + 1;
        let operand_end_col = operand_start_col + operand_text.len() as u16;
        let eval = harness.invoke_v1(
            &mut control_block,
            NATIVE_6502_ENTRYPOINT_EVALUATE_EXPRESSION_V1,
            Native6502HarnessRequest::EvaluateExpression {
                source_line,
                line_num: 1,
                operand_start_col,
                operand_end_col,
                mnemonic,
                assembler_ctx: &assembler_ctx,
            },
        );

        assert_eq!(
            eval.status_code, NATIVE_6502_STATUS_RUNTIME_ERROR_V1,
            "unexpected status for {source_line}: {:?}",
            eval.output
        );
        match eval.output {
            Native6502HarnessOutput::ErrorMessage(message) => {
                assert!(
                    message.contains("Unexpected token in expression")
                        || message.contains(
                            "tuple expression is not supported by portable expression VM"
                        ),
                    "unexpected parse failure for {source_line}: {message}"
                );
            }
            other => panic!("unexpected parse-failure output for {source_line}: {other:?}"),
        }
    }
}

#[test]
fn vm_runtime_mos6502_selector_native6502_harness_selects_candidates_via_active_abi() {
    let registry = native6502_m6502_registry();
    let package_bytes =
        build_hierarchy_package_from_registry(&registry).expect("package bytes build");
    let mut harness = Native6502Harness::new();
    let mut control_block = Native6502ControlBlockV1::new_v1();

    let init = harness.invoke_v1(
        &mut control_block,
        NATIVE_6502_ENTRYPOINT_INIT_V1,
        Native6502HarnessRequest::Init,
    );
    assert_eq!(init.status_code, NATIVE_6502_STATUS_OK_V1);
    let load = harness.invoke_v1(
        &mut control_block,
        NATIVE_6502_ENTRYPOINT_LOAD_PACKAGE_V1,
        Native6502HarnessRequest::LoadPackage {
            package_bytes: package_bytes.as_slice(),
        },
    );
    assert_eq!(
        load.status_code, NATIVE_6502_STATUS_OK_V1,
        "{:?}",
        load.output
    );
    let set_pipeline = harness.invoke_v1(
        &mut control_block,
        NATIVE_6502_ENTRYPOINT_SET_PIPELINE_V1,
        Native6502HarnessRequest::SetPipeline {
            cpu_id: "m6502",
            dialect_override: None,
        },
    );
    assert_eq!(set_pipeline.status_code, NATIVE_6502_STATUS_OK_V1);

    let assembler_ctx = TestAssemblerContext::new();
    for (source_line, mnemonic, operand_text, expected_mode, expected_bytes) in [
        ("    nop", "nop", "", "implied", vec![0xEA]),
        ("    lda #$42", "lda", "#$42", "immediate", vec![0xA9, 0x42]),
        ("    sta $20", "sta", "$20", "zeropage", vec![0x85, 0x20]),
        (
            "    lda $20,x",
            "lda",
            "$20,x",
            "zeropagex",
            vec![0xB5, 0x20],
        ),
        (
            "    sta $0200",
            "sta",
            "$0200",
            "absolute",
            vec![0x8D, 0x00, 0x02],
        ),
        (
            "    lda $0200,x",
            "lda",
            "$0200,x",
            "absolutex",
            vec![0xBD, 0x00, 0x02],
        ),
        (
            "    lda $0200,y",
            "lda",
            "$0200,y",
            "absolutey",
            vec![0xB9, 0x00, 0x02],
        ),
        (
            "    jmp $0200",
            "jmp",
            "$0200",
            "absolute",
            vec![0x4C, 0x00, 0x02],
        ),
    ] {
        let operand_span = if operand_text.is_empty() {
            None
        } else {
            let start = source_line.find(operand_text).expect("operand text") as u16 + 1;
            Some((start, start + operand_text.len() as u16))
        };
        let select = harness.invoke_v1(
            &mut control_block,
            NATIVE_6502_ENTRYPOINT_SELECT_INSTRUCTION_V1,
            Native6502HarnessRequest::SelectInstruction {
                mnemonic,
                source_line,
                line_num: 1,
                operand_span,
                assembler_ctx: &assembler_ctx,
            },
        );
        assert_eq!(
            select.status_code, NATIVE_6502_STATUS_OK_V1,
            "selector output for {source_line}: {:?}",
            select.output
        );
        let candidates = match select.output {
            Native6502HarnessOutput::InstructionCandidates(candidates) => candidates,
            other => panic!("unexpected selector output: {other:?}"),
        };
        assert_eq!(control_block.output_len(), candidates.len() as u16);
        assert_eq!(
            candidates
                .first()
                .map(|candidate| candidate.mode_key.as_str()),
            Some(expected_mode)
        );

        let encode = harness.invoke_v1(
            &mut control_block,
            NATIVE_6502_ENTRYPOINT_ENCODE_INSTRUCTION_V1,
            Native6502HarnessRequest::EncodeInstruction {
                mnemonic,
                candidates: candidates.as_slice(),
            },
        );
        assert_eq!(
            encode.status_code, NATIVE_6502_STATUS_OK_V1,
            "{:?}",
            encode.output
        );
        match encode.output {
            Native6502HarnessOutput::EncodedBytes(Some(bytes)) => assert_eq!(bytes, expected_bytes),
            other => panic!("unexpected encode output for {source_line}: {other:?}"),
        }
    }
}

#[test]
fn vm_runtime_mos6502_native6502_harness_encodes_selected_instructions_into_session_image() {
    let registry = native6502_m6502_registry();
    let package_bytes =
        build_hierarchy_package_from_registry(&registry).expect("package bytes build");
    let mut harness = Native6502Harness::new();
    let mut control_block = Native6502ControlBlockV1::new_v1();

    let init = harness.invoke_v1(
        &mut control_block,
        NATIVE_6502_ENTRYPOINT_INIT_V1,
        Native6502HarnessRequest::Init,
    );
    assert_eq!(init.status_code, NATIVE_6502_STATUS_OK_V1);
    let load = harness.invoke_v1(
        &mut control_block,
        NATIVE_6502_ENTRYPOINT_LOAD_PACKAGE_V1,
        Native6502HarnessRequest::LoadPackage {
            package_bytes: package_bytes.as_slice(),
        },
    );
    assert_eq!(
        load.status_code, NATIVE_6502_STATUS_OK_V1,
        "{:?}",
        load.output
    );
    let set_pipeline = harness.invoke_v1(
        &mut control_block,
        NATIVE_6502_ENTRYPOINT_SET_PIPELINE_V1,
        Native6502HarnessRequest::SetPipeline {
            cpu_id: "m6502",
            dialect_override: None,
        },
    );
    assert_eq!(set_pipeline.status_code, NATIVE_6502_STATUS_OK_V1);

    let mut assembler_ctx = TestAssemblerContext::new();
    assembler_ctx.values.insert("done".to_string(), 0x080F);
    assembler_ctx.finalized.insert("done".to_string(), true);

    for (source_line, mnemonic, operand_text, address, expected_bytes) in [
        ("start:  lda #$42", "lda", "#$42", 0x0800, vec![0xA9, 0x42]),
        ("        sta $20", "sta", "$20", 0x0802, vec![0x85, 0x20]),
        (
            "        lda $20,x",
            "lda",
            "$20,x",
            0x0804,
            vec![0xB5, 0x20],
        ),
        (
            "        sta $0200",
            "sta",
            "$0200",
            0x0806,
            vec![0x8D, 0x00, 0x02],
        ),
        (
            "        lda $0200,x",
            "lda",
            "$0200,x",
            0x0809,
            vec![0xBD, 0x00, 0x02],
        ),
        (
            "        lda $0200,y",
            "lda",
            "$0200,y",
            0x080C,
            vec![0xB9, 0x00, 0x02],
        ),
        (
            "done:   jmp done",
            "jmp",
            "done",
            0x080F,
            vec![0x4C, 0x0F, 0x08],
        ),
    ] {
        let start = source_line.find(operand_text).expect("operand text") as u16 + 1;
        let encode = harness.invoke_v1(
            &mut control_block,
            NATIVE_6502_ENTRYPOINT_ENCODE_SELECTED_INSTRUCTION_V1,
            Native6502HarnessRequest::EncodeSelectedInstruction {
                mnemonic,
                source_line,
                line_num: 1,
                address,
                operand_span: Some((start, start + operand_text.len() as u16)),
                assembler_ctx: &assembler_ctx,
            },
        );
        assert_eq!(
            encode.status_code, NATIVE_6502_STATUS_OK_V1,
            "encode output for {source_line}: {:?}",
            encode.output
        );
        assert_eq!(control_block.output_len(), expected_bytes.len() as u16);
        match encode.output {
            Native6502HarnessOutput::EncodedBytes(Some(bytes)) => assert_eq!(bytes, expected_bytes),
            other => panic!("unexpected selected encode output for {source_line}: {other:?}"),
        }
    }

    assert_eq!(harness.session_image_origin(), Some(0x0800));
    assert_eq!(
        harness.session_image_bytes(),
        &[
            0xA9, 0x42, 0x85, 0x20, 0xB5, 0x20, 0x8D, 0x00, 0x02, 0xBD, 0x00, 0x02, 0xB9, 0x00,
            0x02, 0x4C, 0x0F, 0x08,
        ]
    );
}

#[test]
fn execution_model_rejects_invalid_package_bytes() {
    let err = HierarchyExecutionModel::from_package_bytes(b"not-an-opasm")
        .expect_err("invalid package bytes should be rejected");
    assert!(matches!(err, RuntimeBridgeError::Package(_)));
}

#[test]
fn selector_index_preserves_alternatives_duplicates_and_stable_order() {
    use crate::runtime_model_core::RuntimeModelCore;
    let mut chunks = build_hierarchy_chunks_from_registry(&mos6502_family_registry()).unwrap();
    let owner = ScopedOwner::Cpu("M6502".into());
    let row = |shape: &str, priority, width_rank, mode: &str, plan: &str| {
        package::ModeSelectorDescriptor {
            owner: owner.clone(),
            mnemonic: "Probe".into(),
            shape_key: shape.into(),
            mode_key: mode.into(),
            operand_plan: plan.into(),
            priority,
            width_rank,
            unstable_widen: false,
        }
    };
    chunks.selectors = vec![
        row(" a || B | A ", 1, 1, "z", "first"),
        row("b", 1, 1, "z", "tie"),
        row("a|b", 1, 1, "Z", "case"),
        row("b", 1, 0, "z", "narrow"),
        row("a | b |", 0, 2, "z", "priority"),
        row(" | ", 0, 0, "z", "empty"),
    ];
    let model = RuntimeModelCore::from_chunks(chunks).unwrap();
    let id = |name: &str| model.interned_ids[name];
    let plans = |shape: &str| {
        let key = (owner.owner_tag(), id("m6502"), id("probe"), id(shape));
        model.mode_selectors[&key]
            .iter()
            .map(|row| row.operand_plan.as_str())
            .collect::<Vec<_>>()
    };
    assert_eq!(model.mode_selectors.len(), 2);
    assert_eq!(plans("a"), ["priority", "case", "first", "first"]);
    assert_eq!(plans("b"), ["priority", "narrow", "case", "first", "tie"]);
}

#[test]
fn scoped_program_lookup_preserves_owner_precedence_and_errors() {
    let registry = mos6502_family_registry();
    let mut chunks = build_hierarchy_chunks_from_registry(&registry).unwrap();
    for (owner, byte) in [
        (ScopedOwner::Family("mos6502".into()), 1),
        (ScopedOwner::Cpu("m6502".into()), 2),
        (ScopedOwner::Dialect("transparent".into()), 3),
    ] {
        chunks.semantic_programs.push(SemanticProgramDescriptor {
            owner,
            id: "Pick.One".into(),
            kind: SemanticProgramKind::Fixed,
            program: compile_fixed_semantic_program(&[byte]),
        });
    }
    let model = HierarchyExecutionModel::from_chunks(chunks).unwrap();
    let mut resolved = ResolvedHierarchy {
        family_id: "MOS6502".into(),
        cpu_id: "M6502".into(),
        dialect_id: "TRANSPARENT".into(),
    };
    let pick = |owner: &ResolvedHierarchy| model.execute_semantic_program(owner, "PICK.one", &[]);
    assert_eq!(pick(&resolved).unwrap(), [3]);
    assert!(
        matches!(model.execute_encoding_program(&resolved, "PICK.ONE", &[]),
        Err(RuntimeBridgeError::Resolve(message)) if message == "semantic program 'pick.one' is not an encoding VM program")
    );
    resolved.dialect_id.clear();
    assert_eq!(pick(&resolved).unwrap(), [2]);
    resolved.cpu_id.clear();
    assert_eq!(pick(&resolved).unwrap(), [1]);
    resolved.family_id.clear();
    assert!(
        matches!(pick(&resolved), Err(RuntimeBridgeError::Resolve(message))
        if message == "semantic program 'pick.one' is not defined for the resolved hierarchy")
    );
    assert!(
        matches!(model.execute_semantic_program(&resolved, "Missing.É", &[]),
        Err(RuntimeBridgeError::Resolve(message)) if message == "unknown semantic program 'missing.É'")
    );
}

#[test]
fn execution_model_runs_fixed_semantics_from_serialized_package_across_families() {
    let mut registry = ModuleRegistry::new();
    register_mos6502_family_stack(&mut registry);
    register_motorola68000_family_stack(&mut registry);
    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.semantic_programs = vec![
        SemanticProgramDescriptor {
            owner: ScopedOwner::Family("motorola68000".to_string()),
            id: "fixed.nop".to_string(),
            kind: SemanticProgramKind::Fixed,
            program: compile_fixed_semantic_program(&[0x4e, 0x71]),
        },
        SemanticProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "fixed.nop".to_string(),
            kind: SemanticProgramKind::Fixed,
            program: compile_fixed_semantic_program(&[0xea]),
        },
    ];
    let package_bytes =
        encode_hierarchy_chunks_from_chunks(&chunks).expect("semantic package serialization");

    // Only serialized bytes cross this boundary. No family callback or registry is
    // available to the reloaded runtime when the semantic programs execute.
    let model = HierarchyExecutionModel::from_package_bytes(&package_bytes)
        .expect("runtime should load serialized semantic package");
    let m68k = model
        .resolve_pipeline("m68020", None)
        .expect("resolve m68020 package hierarchy");
    let mos = model
        .resolve_pipeline("m6502", None)
        .expect("resolve m6502 package hierarchy");

    assert_eq!(
        model
            .execute_semantic_program(&m68k, "fixed.nop", &[])
            .expect("execute package-owned big-endian fixed opcode"),
        vec![0x4e, 0x71]
    );
    assert_eq!(
        model
            .execute_semantic_program(&mos, "fixed.nop", &[])
            .expect("execute the same neutral semantic primitive for mos6502"),
        vec![0xea]
    );
}

#[test]
fn serialized_encoding_programs_own_fields_endian_displacements_and_overflow() {
    let span = Span {
        line: 1,
        col_start: 1,
        col_end: 2,
    };
    let oracle = match M68KFamilyHandler::new().encode_instruction(
        "TRAP",
        &[M68KOperand::Immediate {
            expr: Expr::Number("7".to_string(), span),
            span,
        }],
        &TestAssemblerContext::new(),
    ) {
        EncodeResult::Ok(bytes) => bytes,
        other => panic!("Rust m68k oracle rejected TRAP #7: {other:?}"),
    };
    let mut registry = ModuleRegistry::new();
    register_mos6502_family_stack(&mut registry);
    register_motorola68000_family_stack(&mut registry);
    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    assert!(chunks.semantic_programs.iter().any(|program| {
        program.id == m68k_value_programs::ENCODING_TRAP_VECTOR
            && program.kind == SemanticProgramKind::Encoding
    }));
    chunks.semantic_programs.extend([
        SemanticProgramDescriptor {
            owner: ScopedOwner::Family("motorola68000".to_string()),
            id: "encoding.parameterized-register".to_string(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[EncodingStep::InputFields {
                base_input: 0,
                width: 2,
                endian: EncodingEndian::Big,
                fields: vec![EncodingFieldSpec {
                    input: 1,
                    shift: 9,
                    bits: 3,
                    min: 0,
                    max: 7,
                }],
            }])
            .expect("compile parameterized register encoding"),
        },
        SemanticProgramDescriptor {
            owner: ScopedOwner::Family("motorola68000".to_string()),
            id: "encoding.displacement-word".to_string(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[EncodingStep::Scalar {
                input: 0,
                width: 2,
                endian: EncodingEndian::Big,
                min: -32_768,
                max: 32_767,
            }])
            .expect("compile signed displacement"),
        },
        SemanticProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "encoding.immediate-word".to_string(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[
                EncodingStep::Literal {
                    value: 0xea,
                    width: 1,
                    endian: EncodingEndian::Little,
                },
                EncodingStep::Scalar {
                    input: 0,
                    width: 2,
                    endian: EncodingEndian::Little,
                    min: 0,
                    max: 65_535,
                },
            ])
            .expect("compile little-endian immediate"),
        },
        SemanticProgramDescriptor {
            owner: ScopedOwner::Family("motorola68000".to_string()),
            id: "encoding.integer-ieee754".to_string(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[
                EncodingStep::IntegerToIeee754 {
                    input: 0,
                    width: 4,
                    endian: EncodingEndian::Big,
                },
                EncodingStep::IntegerToIeee754 {
                    input: 1,
                    width: 8,
                    endian: EncodingEndian::Big,
                },
            ])
            .expect("compile neutral integer-to-IEEE-754 conversion"),
        },
    ]);
    let bytes = encode_hierarchy_chunks_from_chunks(&chunks).expect("serialize encoding programs");
    drop(chunks);
    drop(registry);

    // Only package bytes reach this runtime: neither registry nor family encoder
    // callbacks are available after this point.
    let model = HierarchyExecutionModel::from_package_bytes(&bytes)
        .expect("reload serialized encoding programs");
    let m68k = model
        .resolve_pipeline("m68020", None)
        .expect("resolve m68020");
    let mos = model
        .resolve_pipeline("m6502", None)
        .expect("resolve m6502");
    assert_eq!(
        model
            .execute_encoding_program(&m68k, "encoding.parameterized-register", &[0xd040, 3],)
            .expect("overlay register field on package-provided base"),
        [0xd6, 0x40]
    );
    let base_overflow = model
        .execute_encoding_program(&m68k, "encoding.parameterized-register", &[0x1_0000, 0])
        .expect_err("parameterized base overflow must fail closed");
    assert!(matches!(
        base_overflow,
        RuntimeBridgeError::EncodingVm(crate::encoding_vm::EncodingVmError::ValueOutOfRange {
            index: 0,
            value: 65_536,
            min: 0,
            max: 65_535,
        })
    ));
    assert_eq!(
        model
            .execute_encoding_program(&m68k, m68k_value_programs::ENCODING_TRAP_VECTOR, &[7])
            .expect("insert trap vector field"),
        oracle
    );
    assert_eq!(
        model
            .execute_encoding_program(&m68k, "encoding.displacement-word", &[-2])
            .expect("emit signed big-endian displacement"),
        [0xff, 0xfe]
    );
    assert_eq!(
        model
            .execute_encoding_program(&mos, "encoding.immediate-word", &[0x1234])
            .expect("emit little-endian cross-family immediate"),
        [0xea, 0x34, 0x12]
    );
    assert_eq!(
        model
            .execute_encoding_program(&m68k, "encoding.integer-ieee754", &[1, -2])
            .expect("convert serialized integer inputs to IEEE-754 bytes"),
        [0x3f, 0x80, 0x00, 0x00, 0xc0, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,]
    );
    let missing_float = model
        .execute_encoding_program(&m68k, "encoding.integer-ieee754", &[1])
        .expect_err("missing binary64 input must fail closed");
    assert!(matches!(
        missing_float,
        RuntimeBridgeError::EncodingVm(crate::encoding_vm::EncodingVmError::MissingInput {
            index: 1,
            len: 1,
        })
    ));
    let missing = model
        .execute_encoding_program(&mos, "encoding.immediate-word", &[])
        .expect_err("missing scalar input must fail closed");
    assert!(matches!(
        missing,
        RuntimeBridgeError::EncodingVm(crate::encoding_vm::EncodingVmError::MissingInput {
            index: 0,
            len: 0,
        })
    ));
    let error = model
        .execute_encoding_program(&m68k, m68k_value_programs::ENCODING_TRAP_VECTOR, &[16])
        .expect_err("field overflow must fail closed");
    assert!(matches!(
        error,
        RuntimeBridgeError::EncodingVm(crate::encoding_vm::EncodingVmError::ValueOutOfRange {
            index: 0,
            value: 16,
            min: 0,
            max: 15,
        })
    ));
}

#[test]
fn serialized_structured_encoding_programs_match_family_oracles_without_callbacks() {
    let span = Span {
        line: 1,
        col_start: 1,
        col_end: 2,
    };
    let (movem_oracle, bitfield_oracle) = {
        let handler = M68KFamilyHandler::new();
        let later_handler = M68020CpuHandler::new();
        let movem_operands = [
            M68KOperand::RegisterList {
                registers: vec![
                    RegisterListRegister::Data(0),
                    RegisterListRegister::Data(2),
                    RegisterListRegister::Address(1),
                ],
                span,
            },
            M68KOperand::AddressIndirect {
                register: "A0".to_string(),
                span,
            },
        ];
        let movem_oracle = match handler.encode_instruction(
            "MOVEM.L",
            &movem_operands,
            &TestAssemblerContext::new(),
        ) {
            EncodeResult::Ok(bytes) => bytes,
            other => panic!("Rust m68k oracle rejected MOVEM.L: {other:?}"),
        };
        let bit_field = M68KOperand::BitField {
            base: Box::new(M68KOperand::DataRegister {
                register: "D0".to_string(),
                span,
            }),
            offset: BitFieldSelector::DataRegister {
                register: "D1".to_string(),
                span,
            },
            width: BitFieldSelector::Immediate {
                expr: Expr::Number("32".to_string(), span),
                span,
            },
            span,
        };
        let bitfield_oracle = match later_handler.encode_instruction(
            "BFTST",
            &[bit_field],
            &TestAssemblerContext::new(),
        ) {
            EncodeResult::Ok(bytes) => bytes,
            other => panic!("Rust m68k oracle rejected BFTST: {other:?}"),
        };
        (movem_oracle, bitfield_oracle)
    };

    let mut registry = ModuleRegistry::new();
    register_mos6502_family_stack(&mut registry);
    register_motorola68000_family_stack(&mut registry);
    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("structured hierarchy chunks");
    assert!(chunks.semantic_programs.iter().any(|program| {
        program.id == m68k_value_programs::ENCODING_BIT_FIELD
            && program.kind == SemanticProgramKind::StructuredEncoding
    }));
    assert!(chunks.semantic_programs.iter().any(|program| {
        program.id == m68080_record_programs::ENCODING_AMMX_GROUP
            && program.owner == ScopedOwner::Cpu("m68080".to_string())
    }));
    chunks.semantic_programs.push(SemanticProgramDescriptor {
        owner: ScopedOwner::Family("mos6502".to_string()),
        id: "enc.mask-le".to_string(),
        kind: SemanticProgramKind::StructuredEncoding,
        program: compile_structured_encoding_program(&[StructuredEncodingStep::RegisterMask {
            record: 0,
            width: 2,
            endian: EncodingEndian::Little,
            reverse_bits: false,
            classes: vec![RegisterClassProjection {
                class: 9,
                offset: 0,
            }],
        }])
        .expect("compile cross-family structured mask"),
    });
    let bytes =
        encode_hierarchy_chunks_from_chunks(&chunks).expect("serialize structured programs");
    drop(chunks);
    drop(registry);

    // All compiler descriptors, registries, and family handlers are gone. The
    // following results are projections of records plus serialized bytes only.
    let model = HierarchyExecutionModel::from_package_bytes(&bytes)
        .expect("reload serialized structured programs");
    let m68k = model
        .resolve_pipeline("m68020", None)
        .expect("resolve m68020");
    let m68080 = model
        .resolve_pipeline("m68080", None)
        .expect("resolve m68080");
    let mos = model
        .resolve_pipeline("m6502", None)
        .expect("resolve m6502");
    let integer_list = PortableOperandRecord::RegisterList(vec![
        PortableRegisterRef { class: 0, index: 0 },
        PortableRegisterRef { class: 0, index: 2 },
        PortableRegisterRef { class: 1, index: 1 },
    ]);
    assert_eq!(
        model
            .execute_structured_encoding_program(
                &m68k,
                m68k_value_programs::ENCODING_REGISTER_MASK,
                std::slice::from_ref(&integer_list),
            )
            .expect("emit MOVEM register mask"),
        movem_oracle[2..4]
    );
    assert_eq!(
        model
            .execute_structured_encoding_program(
                &m68k,
                m68k_value_programs::ENCODING_REGISTER_MASK,
                &[PortableOperandRecord::RegisterRange {
                    start: PortableRegisterRef { class: 0, index: 0 },
                    end: PortableRegisterRef { class: 0, index: 2 },
                }],
            )
            .expect("emit inclusive register range"),
        [0x00, 0x07]
    );
    assert_eq!(
        model
            .execute_structured_encoding_program(
                &m68k,
                m68k_value_programs::ENCODING_REVERSED_REGISTER_MASK,
                std::slice::from_ref(&integer_list),
            )
            .expect("emit reversed predecrement mask"),
        [0xa0, 0x40]
    );
    assert_eq!(
        model
            .execute_structured_encoding_program(
                &m68k,
                m68k_value_programs::ENCODING_FPU_REGISTER_MASK,
                &[PortableOperandRecord::RegisterList(vec![
                    PortableRegisterRef { class: 2, index: 0 },
                    PortableRegisterRef { class: 2, index: 2 },
                ])],
            )
            .expect("emit FPU register mask"),
        [0xa0]
    );
    assert_eq!(
        model
            .execute_structured_encoding_program(
                &m68k,
                m68k_value_programs::ENCODING_REGISTER_PAIR,
                &[PortableOperandRecord::RegisterPair {
                    left: PortableRegisterRef { class: 2, index: 1 },
                    right: PortableRegisterRef { class: 2, index: 2 },
                    indirect: false,
                }],
            )
            .expect("emit FPU/AMMX pair fields"),
        [0x00, 0x42]
    );
    let field_record = PortableOperandRecord::Field {
        base: Box::new(PortableOperandRecord::Register(PortableRegisterRef {
            class: 0,
            index: 0,
        })),
        offset: PortableFieldSelector::Register(PortableRegisterRef { class: 0, index: 1 }),
        width: PortableFieldSelector::Value(32),
    };
    assert_eq!(
        model
            .execute_structured_encoding_program(
                &m68k,
                m68k_value_programs::ENCODING_BIT_FIELD,
                std::slice::from_ref(&field_record),
            )
            .expect("emit bit-field selector extension"),
        bitfield_oracle[2..4]
    );
    assert_eq!(
        model
            .execute_structured_encoding_program(
                &m68080,
                m68080_record_programs::ENCODING_AMMX_GROUP,
                &[PortableOperandRecord::Composite {
                    format: m68080_record_programs::FORMAT_AMMX_GROUP,
                    records: vec![PortableOperandRecord::RegisterRange {
                        start: PortableRegisterRef { class: 4, index: 0 },
                        end: PortableRegisterRef { class: 4, index: 3 },
                    }],
                }],
            )
            .expect("emit nested AMMX group"),
        [0x01, 0x23]
    );
    assert_eq!(
        model
            .execute_structured_encoding_program(
                &mos,
                "enc.mask-le",
                &[PortableOperandRecord::RegisterList(vec![
                    PortableRegisterRef { class: 9, index: 1 },
                    PortableRegisterRef { class: 9, index: 3 },
                ])],
            )
            .expect("reuse mask projection across families"),
        [0x0a, 0x00]
    );

    assert!(matches!(
        model
            .execute_structured_encoding_program(
                &m68k,
                m68k_value_programs::ENCODING_REGISTER_MASK,
                &[],
            )
            .expect_err("missing record must fail closed"),
        RuntimeBridgeError::StructuredEncodingVm(StructuredEncodingVmError::MissingRecord {
            index: 0,
            len: 0,
        })
    ));
    assert!(matches!(
        model
            .execute_structured_encoding_program(
                &m68k,
                m68k_value_programs::ENCODING_REGISTER_MASK,
                &[PortableOperandRecord::RegisterList(vec![
                    PortableRegisterRef { class: 7, index: 0 }
                ])],
            )
            .expect_err("unknown register class must fail closed"),
        RuntimeBridgeError::StructuredEncodingVm(StructuredEncodingVmError::UnknownRegisterClass {
            class: 7
        })
    ));
    assert!(matches!(
        model
            .execute_structured_encoding_program(
                &m68k,
                m68k_value_programs::ENCODING_REGISTER_PAIR,
                &[PortableOperandRecord::RegisterPair {
                    left: PortableRegisterRef { class: 2, index: 8 },
                    right: PortableRegisterRef { class: 2, index: 0 },
                    indirect: false,
                }],
            )
            .expect_err("pair field overflow must fail closed"),
        RuntimeBridgeError::StructuredEncodingVm(StructuredEncodingVmError::RegisterOutOfRange {
            index: 8,
            bits: 3
        })
    ));
    assert!(matches!(
        model
            .execute_structured_encoding_program(
                &m68080,
                m68080_record_programs::ENCODING_AMMX_GROUP,
                &[PortableOperandRecord::Composite {
                    format: m68080_record_programs::FORMAT_AMMX_PAIR,
                    records: vec![],
                }],
            )
            .expect_err("wrong composite format must fail closed"),
        RuntimeBridgeError::StructuredEncodingVm(
            StructuredEncodingVmError::CompositeFormatMismatch { .. }
        )
    ));
    assert!(matches!(
        model
            .execute_structured_encoding_program(
                &m68080,
                m68080_record_programs::ENCODING_AMMX_GROUP,
                &[PortableOperandRecord::Composite {
                    format: m68080_record_programs::FORMAT_AMMX_GROUP,
                    records: vec![
                        PortableOperandRecord::Immediate { value: 1 },
                        PortableOperandRecord::Immediate { value: 2 },
                        PortableOperandRecord::Immediate { value: 3 },
                        PortableOperandRecord::Immediate { value: 4 },
                        PortableOperandRecord::Immediate { value: 5 },
                    ],
                }],
            )
            .expect_err("oversized composite must fail closed"),
        RuntimeBridgeError::StructuredEncodingVm(StructuredEncodingVmError::CompositeTooLong {
            len: 5,
            max: 4
        })
    ));
    let mut overflow_field = field_record;
    if let PortableOperandRecord::Field { width, .. } = &mut overflow_field {
        *width = PortableFieldSelector::Value(33);
    }
    assert!(matches!(
        model
            .execute_structured_encoding_program(
                &m68k,
                m68k_value_programs::ENCODING_BIT_FIELD,
                &[overflow_field],
            )
            .expect_err("selector overflow must fail closed"),
        RuntimeBridgeError::StructuredEncodingVm(StructuredEncodingVmError::ValueOutOfRange {
            value: 33,
            bits: 5
        })
    ));
}

#[test]
fn serialized_fixup_programs_match_pc_relative_deferred_relocation_and_cross_family_oracles() {
    let span = Span {
        line: 1,
        col_start: 1,
        col_end: 2,
    };
    let pc_oracle = |target: u32| {
        let mut ctx = TestAssemblerContext::new();
        ctx.addr = 0x1000;
        assert_eq!(
            ctx.symbols
                .add("target", target, false, SymbolVisibility::Private, None),
            types::symbol::SymbolTableResult::Ok
        );
        ctx.finalized.insert("target".to_string(), true);
        match M68KFamilyHandler::new().encode_instruction(
            "MOVE.W",
            &[
                M68KOperand::PcDisplacement {
                    displacement: Expr::Identifier("target".to_string(), span),
                    span,
                },
                M68KOperand::DataRegister {
                    register: "D0".to_string(),
                    span,
                },
            ],
            &ctx,
        ) {
            EncodeResult::Ok(bytes) => bytes[2..4].to_vec(),
            other => panic!("Rust m68k PC-relative oracle rejected target {target:#x}: {other:?}"),
        }
    };
    let forward_oracle = pc_oracle(0x1008);
    let backward_oracle = pc_oracle(0x0ffc);

    let mut unresolved_ctx = TestAssemblerContext::new();
    unresolved_ctx.addr = 0x1000;
    unresolved_ctx.pass = 1;
    let unresolved_oracle = match M68KFamilyHandler::new().encode_instruction(
        "MOVE.W",
        &[
            M68KOperand::PcDisplacement {
                displacement: Expr::Identifier("target".to_string(), span),
                span,
            },
            M68KOperand::DataRegister {
                register: "D0".to_string(),
                span,
            },
        ],
        &unresolved_ctx,
    ) {
        EncodeResult::Ok(bytes) => bytes[2..4].to_vec(),
        other => panic!("Rust m68k unresolved PC-relative oracle failed: {other:?}"),
    };

    let absolute_oracle = match M68KFamilyHandler::new().encode_instruction(
        "MOVE.L",
        &[
            M68KOperand::Absolute {
                expr: Expr::Number("4".to_string(), span),
                size: AbsoluteSize::Long,
                span,
            },
            M68KOperand::DataRegister {
                register: "D0".to_string(),
                span,
            },
        ],
        &TestAssemblerContext::new(),
    ) {
        EncodeResult::Ok(bytes) => bytes[bytes.len() - 4..].to_vec(),
        other => panic!("Rust m68k absolute-long oracle failed: {other:?}"),
    };
    let mos_oracle = match MOS6502FamilyHandler::new().encode_instruction(
        "BNE",
        &[Operand::Absolute(0x1008, span)],
        &{
            let mut ctx = TestAssemblerContext::new();
            ctx.addr = 0x1000;
            ctx
        },
    ) {
        EncodeResult::Ok(bytes) => bytes,
        other => panic!("Rust MOS relative oracle failed: {other:?}"),
    };

    let mut registry = ModuleRegistry::new();
    register_mos6502_family_stack(&mut registry);
    register_motorola68000_family_stack(&mut registry);
    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("fixup hierarchy chunks");
    assert!(chunks.semantic_programs.iter().any(|program| {
        program.id == m68k_value_programs::FIXUP_PC_WORD
            && program.kind == SemanticProgramKind::Fixup
    }));
    assert!(chunks.semantic_programs.iter().any(|program| {
        program.id == mos6502_value_programs::FIXUP_RELATIVE_BYTE
            && program.kind == SemanticProgramKind::Fixup
    }));
    chunks.semantic_programs.push(SemanticProgramDescriptor {
        owner: ScopedOwner::Family("mos6502".to_string()),
        id: "fix.reject".to_string(),
        kind: SemanticProgramKind::Fixup,
        program: compile_fixup_program(&[FixupEncodingStep {
            input: 0,
            width: 1,
            endian: EncodingEndian::Little,
            base: FixupBase::Value,
            range: FixupRange::Unsigned,
            unresolved: UnresolvedValuePolicy::Reject,
            relocation: PortableRelocationKind::None,
            transform: None,
        }])
        .expect("compile reject fixup"),
    });
    let bytes = encode_hierarchy_chunks_from_chunks(&chunks).expect("serialize fixup programs");
    drop(chunks);
    drop(registry);
    drop(unresolved_ctx);

    // Family handlers, package builders, and registry state are unavailable from
    // here onward. Only serialized bytes, neutral values, and position remain.
    let model = HierarchyExecutionModel::from_package_bytes(&bytes)
        .expect("reload serialized fixup programs");
    let m68k = model
        .resolve_pipeline("m68020", None)
        .expect("resolve m68020");
    let mos = model
        .resolve_pipeline("m6502", None)
        .expect("resolve m6502");
    let context = PortableFixupContext { position: 0x1000 };
    let target = |value| PortableFixupInput {
        value: PortableDeferredValue::Resolved(value),
        target_reference: true,
        relocation_target: None,
        relocation_addend: None,
    };

    assert_eq!(
        model
            .execute_fixup_program(
                &m68k,
                m68k_value_programs::FIXUP_PC_WORD,
                &[target(0x1008)],
                context,
            )
            .expect("project forward PC-relative value")
            .bytes,
        forward_oracle
    );
    assert_eq!(
        model
            .execute_fixup_program(
                &m68k,
                m68k_value_programs::FIXUP_PC_WORD,
                &[target(0x0ffc)],
                context,
            )
            .expect("project backward PC-relative value")
            .bytes,
        backward_oracle
    );
    let literal = model
        .execute_fixup_program(
            &m68k,
            m68k_value_programs::FIXUP_PC_WORD,
            &[PortableFixupInput {
                value: PortableDeferredValue::Resolved(4),
                target_reference: false,
                relocation_target: None,
                relocation_addend: None,
            }],
            context,
        )
        .expect("scalar displacement remains literal");
    assert_eq!(literal.bytes, [0, 4]);
    assert!(literal.deferred_inputs.is_empty());

    let deferred = model
        .execute_fixup_program(
            &m68k,
            m68k_value_programs::FIXUP_PC_WORD,
            &[PortableFixupInput {
                value: PortableDeferredValue::Unresolved,
                target_reference: true,
                relocation_target: None,
                relocation_addend: None,
            }],
            context,
        )
        .expect("use package-owned unresolved placeholder");
    assert_eq!(deferred.bytes, unresolved_oracle);
    assert_eq!(deferred.deferred_inputs, [0]);
    assert!(deferred.fixups.is_empty());

    assert_eq!(
        model
            .execute_fixup_program(
                &m68k,
                m68k_value_programs::FIXUP_PC_BYTE,
                &[target(0x1008)],
                context,
            )
            .expect("project indexed PC-relative byte")
            .bytes,
        [6]
    );
    assert_eq!(
        model
            .execute_fixup_program(
                &mos,
                mos6502_value_programs::FIXUP_RELATIVE_BYTE,
                &[target(0x1008)],
                context,
            )
            .expect("reuse relative projection for MOS")
            .bytes,
        mos_oracle[1..]
    );

    let relocated = model
        .execute_fixup_program(
            &m68k,
            m68k_value_programs::FIXUP_ABSOLUTE_LONG,
            &[PortableFixupInput {
                value: PortableDeferredValue::Resolved(4),
                target_reference: true,
                relocation_target: Some("data".to_string()),
                relocation_addend: None,
            }],
            context,
        )
        .expect("emit absolute long and portable relocation");
    assert_eq!(relocated.bytes, absolute_oracle);
    assert_eq!(relocated.fixups.len(), 1);
    assert_eq!(relocated.fixups[0].offset, 0);
    assert_eq!(relocated.fixups[0].width, 4);
    assert_eq!(relocated.fixups[0].kind, PortableOutputFixupKind::Absolute);
    assert_eq!(relocated.fixups[0].target, "data");
    assert_eq!(relocated.fixups[0].encoded_addend, 4);

    assert!(matches!(
        model
            .execute_fixup_program(&m68k, m68k_value_programs::FIXUP_PC_WORD, &[], context,)
            .expect_err("missing input must fail closed"),
        RuntimeBridgeError::FixupVm(FixupVmError::MissingInput { index: 0, len: 0 })
    ));
    assert!(matches!(
        model
            .execute_fixup_program(
                &mos,
                "fix.reject",
                &[PortableFixupInput {
                    value: PortableDeferredValue::Unresolved,
                    target_reference: false,
                    relocation_target: None,
                    relocation_addend: None,
                }],
                context
            )
            .expect_err("rejected unresolved input must fail closed"),
        RuntimeBridgeError::FixupVm(FixupVmError::UnresolvedInput { index: 0 })
    ));
    assert!(matches!(
        model
            .execute_fixup_program(
                &m68k,
                m68k_value_programs::FIXUP_PC_BYTE,
                &[target(0x2000)],
                context,
            )
            .expect_err("relative overflow must fail closed"),
        RuntimeBridgeError::FixupVm(FixupVmError::ValueOutOfRange { .. })
    ));
    assert!(matches!(
        model
            .execute_fixup_program(
                &m68k,
                m68k_value_programs::FIXUP_PC_WORD,
                &[target(0)],
                PortableFixupContext { position: i64::MAX },
            )
            .expect_err("position overflow must fail closed"),
        RuntimeBridgeError::FixupVm(FixupVmError::PositionOverflow { .. })
    ));
}

#[test]
fn serialized_fixup_v7_executes_neutral_aligned_and_range_map_projections() {
    let mut registry = ModuleRegistry::new();
    register_motorola68000_family_stack(&mut registry);
    let chunks = build_hierarchy_chunks_from_registry(&registry).expect("680x0 package chunks");
    assert!(chunks.semantic_programs.iter().any(|program| {
        program.id == "fix.m68080.long-counter" && program.kind == SemanticProgramKind::Fixup
    }));
    assert!(chunks.semantic_programs.iter().any(|program| {
        program.id == "fix.m68080.extended-short" && program.kind == SemanticProgramKind::Fixup
    }));
    let bytes = encode_hierarchy_chunks_from_chunks(&chunks).expect("serialize 680x0 package");
    drop(chunks);
    drop(registry);

    let model = HierarchyExecutionModel::from_package_bytes(&bytes)
        .expect("reload serialized 680x0 package");
    let resolved = model
        .resolve_pipeline("m68080", None)
        .expect("resolve m68080");
    let context = PortableFixupContext { position: 0x1000 };
    let target = |value| PortableFixupInput {
        value: PortableDeferredValue::Resolved(value),
        target_reference: true,
        relocation_target: None,
        relocation_addend: None,
    };
    let execute =
        |program, value| model.execute_fixup_program(&resolved, program, &[target(value)], context);

    for (program, expected) in [
        ("fix.m68080.word-counter", 6),
        ("fix.m68080.word-counter-at-4", 4),
        ("fix.m68080.long-counter", 7),
        ("fix.m68080.long-counter-at-4", 5),
    ] {
        assert_eq!(
            execute(program, 0x1008)
                .expect("aligned counter target")
                .bytes,
            [0, expected],
            "{program}"
        );
        assert!(matches!(
            execute(program, 0x1009).expect_err("odd counter target must fail"),
            RuntimeBridgeError::FixupVm(FixupVmError::AlignmentViolation { .. })
        ));
    }
    let deferred = model
        .execute_fixup_program(
            &resolved,
            "fix.m68080.long-counter",
            &[PortableFixupInput {
                value: PortableDeferredValue::Unresolved,
                target_reference: true,
                relocation_target: None,
                relocation_addend: None,
            }],
            context,
        )
        .expect("long-counter placeholder");
    assert_eq!(deferred.bytes, [0, 1]);
    assert_eq!(deferred.deferred_inputs, [0]);

    for (target_value, expected) in [
        (0x0f02, 0x81_u8),
        (0x0f7e, 0xfd),
        (0x1082, 0x01),
        (0x1100, 0x7f),
    ] {
        assert_eq!(
            execute("fix.m68080.extended-short", target_value)
                .expect("mapped extended-short")
                .bytes,
            [expected]
        );
    }
    assert!(matches!(
        execute("fix.m68080.extended-short", 0x1083).expect_err("odd extended-short must fail"),
        RuntimeBridgeError::FixupVm(FixupVmError::AlignmentViolation { .. })
    ));
    assert!(matches!(
        execute("fix.m68080.extended-short", 0x1080)
            .expect_err("unmapped extended-short must fail"),
        RuntimeBridgeError::FixupVm(FixupVmError::NoRangeMapping { .. })
    ));
}

#[test]
fn serialized_branch_checks_run_before_candidate_selection() {
    let mut registry = ModuleRegistry::new();
    register_motorola68000_family_stack(&mut registry);
    let bytes = build_hierarchy_package_from_registry(&registry).unwrap();
    let model = HierarchyExecutionModel::from_package_bytes(&bytes).unwrap();
    let mut ctx = TestAssemblerContext::new();
    ctx.addr = 0x1000;
    let encode = |name, displacement: i32| {
        let target = Expr::Number((0x1002 + displacement).to_string(), Span::default());
        model.encode_instruction_from_exprs("m68080", None, name, &[target], &ctx)
    };
    for (displacement, expected) in [
        (-256, &[0x67, 0x81][..]),
        (-132, &[0x67, 0xfd][..]),
        (-130, &[0x67, 0, 0xff, 0x7e][..]),
        (-128, &[0x67, 0x80][..]),
        (0, &[0x67, 0, 0, 0][..]),
        (126, &[0x67, 0x7e][..]),
        (128, &[0x67, 1][..]),
        (254, &[0x67, 0x7f][..]),
        (256, &[0x67, 0, 1, 0][..]),
        (32768, &[0x67, 0xff, 0, 0, 0x80, 0][..]),
    ] {
        assert_eq!(encode("BEQ.MOTA", displacement).unwrap().unwrap(), expected);
        if expected.len() == 2 {
            assert_eq!(encode("BEQ.MOTS", displacement).unwrap().unwrap(), expected);
        } else {
            assert!(encode("BEQ.MOTS", displacement).is_err());
        }
    }
    for odd in [-255, -1, 1, 127, 255, 257] {
        assert!(encode("BEQ.MOTA", odd).is_err());
        assert!(encode("BEQ.MOTS", odd).is_err());
    }
    assert_eq!(encode("BEQ", 126).unwrap().unwrap(), [0x67, 0, 0, 126]);
    ctx.values.insert("flat".into(), 0x1004);
    ctx.finalized.insert("flat".into(), true);
    for (name, opcode) in [("JSR.MOTJ", 0xb9), ("JMP.MOTJ", 0xf9)] {
        let target = Expr::Identifier("flat".into(), Span::default());
        let encoded = model
            .encode_instruction_from_exprs("m68080", None, name, &[target], &ctx)
            .unwrap()
            .unwrap();
        assert_eq!(encoded, [0x4e, opcode, 0, 0, 0x10, 4]);
    }
}

#[test]
fn serialized_branch_programs_match_width_convergence_and_cross_family_oracles() {
    let span = Span {
        line: 1,
        col_start: 1,
        col_end: 2,
    };
    let (
        unresolved_oracle,
        forward_oracle,
        backward_oracle,
        byte_oracle,
        word_oracle,
        long_oracle,
        converged_oracle,
        mos_oracle,
    ) = {
        let m68k_oracle = |mnemonic: &str, position: u32, target: Option<u32>| {
            let mut ctx = TestAssemblerContext::new();
            ctx.addr = position;
            if let Some(target) = target {
                assert_eq!(
                    ctx.symbols
                        .add("target", target, false, SymbolVisibility::Private, None),
                    types::symbol::SymbolTableResult::Ok
                );
                ctx.finalized.insert("target".to_string(), true);
            } else {
                ctx.pass = 1;
            }
            match M68020CpuHandler::new().encode_instruction(
                mnemonic,
                &[M68KOperand::BranchTarget {
                    expr: Expr::Identifier("target".to_string(), span),
                    span,
                }],
                &ctx,
            ) {
                EncodeResult::Ok(bytes) => bytes,
                other => panic!("Rust m68k branch oracle rejected {mnemonic}: {other:?}"),
            }
        };
        let mos_oracle = match MOS6502FamilyHandler::new().encode_instruction(
            "BNE",
            &[Operand::Absolute(0x1008, span)],
            &{
                let mut ctx = TestAssemblerContext::new();
                ctx.addr = 0x1000;
                ctx
            },
        ) {
            EncodeResult::Ok(bytes) => bytes,
            other => panic!("Rust MOS branch oracle failed: {other:?}"),
        };
        (
            m68k_oracle("BRA", 0x1000, None),
            m68k_oracle("BNE", 0x1000, Some(0x1008)),
            m68k_oracle("BRA", 0x1000, Some(0x0ffc)),
            m68k_oracle("BRA.B", 0x1000, Some(0x1008)),
            m68k_oracle("BRA.W", 0x1000, Some(0x1008)),
            m68k_oracle("BNE.L", 0, Some(0x8006)),
            m68k_oracle("BRA", 0, Some(0x8006)),
            mos_oracle,
        )
    };

    let mut registry = ModuleRegistry::new();
    register_mos6502_family_stack(&mut registry);
    register_motorola68000_family_stack(&mut registry);
    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("branch hierarchy chunks");
    assert!(chunks.semantic_programs.iter().any(|program| {
        program.id == m68k_value_programs::BRANCH_SIZED
            && program.kind == SemanticProgramKind::Branch
    }));
    chunks.semantic_programs.push(SemanticProgramDescriptor {
        owner: ScopedOwner::Family("mos6502".to_string()),
        id: "branch.single".to_string(),
        kind: SemanticProgramKind::Branch,
        program: compile_branch_program(&BranchProgramSpec {
            opcode_input: 0,
            target_input: 0,
            unresolved_candidate: 7,
            project_provisional_target: false,
            candidates: vec![BranchCandidateSpec {
                id: 7,
                automatic_classes: 1,
                opcode_override: Some(0xd3),
                suffix: vec![],
                displacement_width: 1,
                endian: EncodingEndian::Little,
                position_adjustment: 2,
                unresolved_placeholder: 0,
                reserved_values: vec![],
            }],
        })
        .expect("compile cross-family branch program"),
    });
    let bytes = encode_hierarchy_chunks_from_chunks(&chunks).expect("serialize branch programs");
    drop(chunks);
    drop(registry);

    // Compiler adapters, live family handlers, and registry state are unavailable
    // from here onward. Only serialized bytes and neutral layout inputs remain.
    let model = HierarchyExecutionModel::from_package_bytes(&bytes)
        .expect("reload serialized branch programs");
    let m68k = model
        .resolve_pipeline("m68020", None)
        .expect("resolve m68020");
    let mos = model
        .resolve_pipeline("m6502", None)
        .expect("resolve m6502");
    let context = PortableBranchContext { position: 0x1000 };
    let baseline_auto = PortableBranchRequest::default();
    let extended_auto = PortableBranchRequest {
        automatic_class: 1,
        ..PortableBranchRequest::default()
    };

    let mut selector_ctx = TestAssemblerContext::new();
    selector_ctx.addr = 0x1000;
    selector_ctx.values.insert("target".to_string(), 0x1008);
    selector_ctx.finalized.insert("target".to_string(), true);
    let (selected_bytes, selected_effects) = model
        .encode_instruction_from_exprs_with_effects(
            "m68020",
            None,
            "BNE",
            &[Expr::Identifier("target".to_string(), span)],
            &selector_ctx,
        )
        .expect("select serialized branch through the package runtime")
        .expect("serialized branch selector candidate");
    assert_eq!(selected_bytes, forward_oracle);
    assert!(selected_effects.relocation_free);
    assert!(selected_effects.output_fixups.is_empty());

    let unresolved = model
        .execute_branch_program(
            &m68k,
            m68k_value_programs::BRANCH_SIZED,
            &[0x60],
            &[PortableDeferredValue::Unresolved],
            extended_auto,
            context,
        )
        .expect("select unresolved word placeholder");
    assert_eq!(unresolved.bytes, unresolved_oracle);
    assert_eq!(
        unresolved.candidate_id,
        m68k_value_programs::BRANCH_CANDIDATE_WORD
    );
    assert_eq!(unresolved.output_size, 4);
    assert!(unresolved.deferred);
    assert!(!unresolved.layout_changed);

    for (opcode, target, oracle) in [
        (0x66, 0x1008, forward_oracle.as_slice()),
        (0x60, 0x0ffc, backward_oracle.as_slice()),
    ] {
        let result = model
            .execute_branch_program(
                &m68k,
                m68k_value_programs::BRANCH_SIZED,
                &[opcode],
                &[PortableDeferredValue::Resolved(target)],
                extended_auto,
                context,
            )
            .expect("select automatic word candidate");
        assert_eq!(result.bytes, oracle);
        assert_eq!(
            result.candidate_id,
            m68k_value_programs::BRANCH_CANDIDATE_WORD
        );
        assert!(!result.deferred);
    }

    for (candidate, opcode, oracle) in [
        (
            m68k_value_programs::BRANCH_CANDIDATE_BYTE,
            0x60,
            byte_oracle.as_slice(),
        ),
        (
            m68k_value_programs::BRANCH_CANDIDATE_WORD,
            0x60,
            word_oracle.as_slice(),
        ),
        (
            m68k_value_programs::BRANCH_CANDIDATE_LONG,
            0x66,
            long_oracle.as_slice(),
        ),
    ] {
        let (position, target) = if candidate == m68k_value_programs::BRANCH_CANDIDATE_LONG {
            (0, 0x8006)
        } else {
            (0x1000, 0x1008)
        };
        let result = model
            .execute_branch_program(
                &m68k,
                m68k_value_programs::BRANCH_SIZED,
                &[opcode],
                &[PortableDeferredValue::Resolved(target)],
                PortableBranchRequest {
                    requested_candidate: Some(candidate),
                    previous_output_size: None,
                    automatic_class: 1,
                },
                PortableBranchContext { position },
            )
            .expect("select explicit branch candidate");
        assert_eq!(result.bytes, oracle);
        assert_eq!(result.candidate_id, candidate);
    }

    let explicit_ignores_automatic_class = model
        .execute_branch_program(
            &m68k,
            m68k_value_programs::BRANCH_SIZED,
            &[0x60],
            &[PortableDeferredValue::Resolved(0x1008)],
            PortableBranchRequest {
                requested_candidate: Some(m68k_value_programs::BRANCH_CANDIDATE_WORD),
                previous_output_size: None,
                automatic_class: 8,
            },
            PortableBranchContext { position: 0x1000 },
        )
        .expect("explicit candidate must be independent of automatic class");
    assert_eq!(explicit_ignores_automatic_class.bytes, word_oracle);
    assert_eq!(
        explicit_ignores_automatic_class.candidate_id,
        m68k_value_programs::BRANCH_CANDIDATE_WORD
    );

    let pass1 = unresolved;
    let widened = model
        .execute_branch_program(
            &m68k,
            m68k_value_programs::BRANCH_SIZED,
            &[0x60],
            &[PortableDeferredValue::Resolved(0x8004)],
            PortableBranchRequest {
                requested_candidate: None,
                previous_output_size: Some(pass1.output_size),
                automatic_class: 1,
            },
            PortableBranchContext { position: 0 },
        )
        .expect("widen after first resolved layout");
    assert_eq!(widened.output_size, 6);
    assert!(widened.layout_changed);
    let converged = model
        .execute_branch_program(
            &m68k,
            m68k_value_programs::BRANCH_SIZED,
            &[0x60],
            &[PortableDeferredValue::Resolved(0x8006)],
            PortableBranchRequest {
                requested_candidate: None,
                previous_output_size: Some(widened.output_size),
                automatic_class: 1,
            },
            PortableBranchContext { position: 0 },
        )
        .expect("converge at long width");
    assert_eq!(converged.bytes, converged_oracle);
    assert_eq!(converged.output_size, 6);
    assert!(!converged.layout_changed);

    let baseline = model
        .execute_branch_program(
            &m68k,
            m68k_value_programs::BRANCH_SIZED,
            &[0x60],
            &[PortableDeferredValue::Resolved(0x1008)],
            baseline_auto,
            context,
        )
        .expect("baseline package keeps the word candidate");
    assert_eq!(baseline.bytes, word_oracle);
    assert!(matches!(
        model
            .execute_branch_program(
                &m68k,
                m68k_value_programs::BRANCH_SIZED,
                &[0x60],
                &[PortableDeferredValue::Resolved(0x8006)],
                baseline_auto,
                PortableBranchContext { position: 0 },
            )
            .expect_err("baseline automatic class must not select long width"),
        RuntimeBridgeError::BranchVm(BranchVmError::NoAutomaticCandidate { .. })
    ));

    assert_eq!(
        model
            .execute_branch_program(
                &mos,
                "branch.single",
                &[0xd0],
                &[PortableDeferredValue::Resolved(0x1008)],
                baseline_auto,
                context,
            )
            .expect("reuse candidate-width VM for MOS with an opcode override")
            .bytes,
        [0xd3, mos_oracle[1]]
    );

    assert!(matches!(
        model
            .execute_branch_program(
                &m68k,
                m68k_value_programs::BRANCH_SIZED,
                &[],
                &[PortableDeferredValue::Resolved(0)],
                extended_auto,
                context,
            )
            .expect_err("missing scalar must fail closed"),
        RuntimeBridgeError::BranchVm(BranchVmError::MissingScalarInput { index: 0, len: 0 })
    ));
    assert!(matches!(
        model
            .execute_branch_program(
                &m68k,
                m68k_value_programs::BRANCH_SIZED,
                &[0x60],
                &[],
                extended_auto,
                context,
            )
            .expect_err("missing target must fail closed"),
        RuntimeBridgeError::BranchVm(BranchVmError::MissingTargetInput { index: 0, len: 0 })
    ));
    assert!(matches!(
        model
            .execute_branch_program(
                &m68k,
                m68k_value_programs::BRANCH_SIZED,
                &[256],
                &[PortableDeferredValue::Resolved(0x1008)],
                extended_auto,
                context,
            )
            .expect_err("invalid opcode input must fail closed"),
        RuntimeBridgeError::BranchVm(BranchVmError::OpcodeOutOfRange { .. })
    ));
    assert!(matches!(
        model
            .execute_branch_program(
                &m68k,
                m68k_value_programs::BRANCH_SIZED,
                &[0x60],
                &[PortableDeferredValue::Resolved(0x1008)],
                PortableBranchRequest {
                    requested_candidate: Some(9),
                    previous_output_size: None,
                    automatic_class: 1,
                },
                context,
            )
            .expect_err("unknown explicit width must fail closed"),
        RuntimeBridgeError::BranchVm(BranchVmError::UnknownExplicitCandidate { id: 9 })
    ));
    assert!(matches!(
        model
            .execute_branch_program(
                &m68k,
                m68k_value_programs::BRANCH_SIZED,
                &[0x60],
                &[PortableDeferredValue::Resolved(0x1002)],
                PortableBranchRequest {
                    requested_candidate: Some(m68k_value_programs::BRANCH_CANDIDATE_BYTE),
                    previous_output_size: None,
                    automatic_class: 1,
                },
                context,
            )
            .expect_err("reserved byte displacement must fail closed"),
        RuntimeBridgeError::BranchVm(BranchVmError::ReservedValue { value: 0, .. })
    ));
    assert!(matches!(
        model
            .execute_branch_program(
                &m68k,
                m68k_value_programs::BRANCH_SIZED,
                &[0x60],
                &[PortableDeferredValue::Resolved(0x1100)],
                PortableBranchRequest {
                    requested_candidate: Some(m68k_value_programs::BRANCH_CANDIDATE_BYTE),
                    previous_output_size: None,
                    automatic_class: 1,
                },
                context,
            )
            .expect_err("explicit byte overflow must fail closed"),
        RuntimeBridgeError::BranchVm(BranchVmError::ValueOutOfRange { .. })
    ));
    assert!(matches!(
        model
            .execute_branch_program(
                &m68k,
                m68k_value_programs::BRANCH_SIZED,
                &[0x60],
                &[PortableDeferredValue::Resolved(i64::MAX)],
                extended_auto,
                PortableBranchContext { position: 0 },
            )
            .expect_err("unencodable automatic target must fail closed"),
        RuntimeBridgeError::BranchVm(BranchVmError::NoAutomaticCandidate { .. })
    ));
    assert!(matches!(
        model
            .execute_branch_program(
                &m68k,
                m68k_value_programs::BRANCH_SIZED,
                &[0x60],
                &[PortableDeferredValue::Resolved(0)],
                extended_auto,
                PortableBranchContext { position: i64::MAX },
            )
            .expect_err("position overflow must fail closed"),
        RuntimeBridgeError::BranchVm(BranchVmError::PositionOverflow { .. })
    ));
    assert!(matches!(
        model
            .execute_branch_program(
                &m68k,
                m68k_value_programs::BRANCH_SIZED,
                &[0x60],
                &[PortableDeferredValue::Resolved(i64::MIN)],
                extended_auto,
                PortableBranchContext { position: 0 },
            )
            .expect_err("projection overflow must fail closed"),
        RuntimeBridgeError::BranchVm(BranchVmError::ProjectionOverflow { .. })
    ));
    assert!(matches!(
        model
            .execute_branch_program(
                &m68k,
                m68k_value_programs::BRANCH_SIZED,
                &[0x60],
                &[PortableDeferredValue::Resolved(0x1008)],
                PortableBranchRequest {
                    automatic_class: 8,
                    ..PortableBranchRequest::default()
                },
                context,
            )
            .expect_err("automatic class overflow must fail closed"),
        RuntimeBridgeError::BranchVm(BranchVmError::InvalidAutomaticClass { class: 8 })
    ));
}

#[test]
fn serialized_all_family_adoptions_match_existing_scalar_record_and_encoding_oracles() {
    let span = Span::default();
    let intel_restart_oracle = families::intel8080::lookup_instruction("RST", Some("3"), None)
        .expect("live Intel table contains RST 3")
        .opcode;
    let m6800_pair_oracle = match M6800FamilyHandler::new().encode_instruction(
        "TFR",
        &[
            M6800Operand::Register("D".to_string(), span),
            M6800Operand::Register("X".to_string(), span),
        ],
        &TestAssemblerContext::new(),
    ) {
        EncodeResult::Ok(bytes) => bytes,
        other => panic!("live Motorola 6800-family oracle rejected TFR D,X: {other:?}"),
    };
    let m6800_rel8_oracle = match M6800FamilyHandler::new().encode_instruction(
        "BNE",
        &[M6800Operand::Relative8(3, span)],
        &TestAssemblerContext::new(),
    ) {
        EncodeResult::Ok(bytes) => bytes,
        other => panic!("live Motorola 6800-family oracle rejected BNE: {other:?}"),
    };
    let m6800_rel16_oracle = match M6800FamilyHandler::new().encode_instruction(
        "LBRA",
        &[M6800Operand::Relative16(4, span)],
        &TestAssemblerContext::new(),
    ) {
        EncodeResult::Ok(bytes) => bytes,
        other => panic!("live Motorola 6800-family oracle rejected LBRA: {other:?}"),
    };
    let (d_class, d_index) =
        m6800_package_programs::compile_register_input("D").expect("compile D register");
    let (x_class, x_index) =
        m6800_package_programs::compile_register_input("X").expect("compile X register");
    let d = PortableRegisterRef {
        class: d_class,
        index: d_index,
    };
    let x = PortableRegisterRef {
        class: x_class,
        index: x_index,
    };
    let intel_register = PortableRegisterRef { class: 0, index: 0 };
    let mut registry = ModuleRegistry::new();
    register_intel8080_family_stack(&mut registry);
    register_motorola6800_family_stack(&mut registry);
    register_motorola68000_family_stack(&mut registry);
    register_mos6502_family_stack(&mut registry);
    let chunks = build_hierarchy_chunks_from_registry(&registry)
        .expect("build all-family package adoption chunks");
    for family in ["intel8080", "motorola6800", "motorola68000", "mos6502"] {
        assert!(
            chunks.families.iter().any(|entry| entry.id == family),
            "registered family {family} must remain in the all-family package"
        );
    }
    assert!(chunks.semantic_programs.iter().any(|program| {
        program.owner == ScopedOwner::Family("intel8080".to_string())
            && program.id == intel8080_package_programs::ENCODING_RESTART_VECTOR
            && program.kind == SemanticProgramKind::Encoding
    }));
    assert!(chunks.semantic_programs.iter().any(|program| {
        program.owner == ScopedOwner::Cpu("z80".to_string())
            && program.id == intel8080_package_programs::FIXUP_Z80_RELATIVE_BYTE
            && program.kind == SemanticProgramKind::Fixup
    }));
    assert!(chunks.semantic_programs.iter().any(|program| {
        program.owner == ScopedOwner::Family("motorola6800".to_string())
            && program.id == m6800_package_programs::ENCODING_REGISTER_PAIR
            && program.kind == SemanticProgramKind::StructuredEncoding
    }));
    assert!(chunks.semantic_programs.iter().any(|program| {
        program.owner == ScopedOwner::Family("mos6502".to_string())
            && program.id == mos6502_value_programs::ENCODING_UNSIGNED_WORD
            && program.kind == SemanticProgramKind::Encoding
    }));
    let bytes = encode_hierarchy_chunks_from_chunks(&chunks)
        .expect("serialize all-family package adoptions");
    drop(chunks);
    drop(registry);

    // Only the canonical package bytes survive this boundary. No family
    // parser, selector, handler, or compiler adapter participates below.
    let model = HierarchyExecutionModel::from_package_bytes(&bytes)
        .expect("reload all-family adoption package");
    let intel = model.resolve_pipeline("8085", None).expect("resolve 8085");
    let z80 = model.resolve_pipeline("z80", None).expect("resolve z80");
    let m6800 = model.resolve_pipeline("6809", None).expect("resolve 6809");
    let mos = model.resolve_pipeline("6502", None).expect("resolve 6502");

    for (input, expected) in [
        ("RLCA", "RLC"),
        ("RRCA", "RRC"),
        ("RLA", "RAL"),
        ("RRA", "RAR"),
        ("CPL", "CMA"),
        ("SCF", "STC"),
        ("CCF", "CMC"),
        ("HALT", "HLT"),
    ] {
        assert_eq!(
            model
                .resolve_selector_choice(&z80, input)
                .expect("resolve serialized Zilog exact alias"),
            Some(PortableSelectorOutcome::Target(expected.to_string()))
        );
    }
    assert_eq!(
        model
            .resolve_selector_choice(&intel, "RLCA")
            .expect("Zilog alias must not leak to canonical Intel dialect"),
        None
    );
    assert_eq!(
        model
            .resolve_selector_choice(&m6800, "RLCA")
            .expect("Zilog alias must not leak across families"),
        None
    );

    assert_eq!(
        model
            .execute_value_program(
                &intel,
                intel8080_package_programs::VALUE_UNSIGNED_BYTE,
                &[255],
            )
            .expect("Intel unsigned-byte boundary"),
        255
    );
    assert!(model
        .execute_value_program(
            &intel,
            intel8080_package_programs::VALUE_UNSIGNED_BYTE,
            &[256],
        )
        .is_err());
    assert_eq!(
        model
            .execute_value_program(
                &intel,
                intel8080_package_programs::VALUE_UNSIGNED_WORD,
                &[65_535],
            )
            .expect("Intel unsigned-word boundary"),
        65_535
    );
    assert!(model
        .execute_value_program(&intel, intel8080_package_programs::VALUE_UNSIGNED_WORD, &[])
        .is_err());
    for (program, accepted, rejected) in [
        (m6800_package_programs::VALUE_UNSIGNED_BYTE, 255, 256),
        (m6800_package_programs::VALUE_UNSIGNED_WORD, 65_535, 65_536),
        (m6800_package_programs::VALUE_SIGNED_BYTE, -128, -129),
        (m6800_package_programs::VALUE_SIGNED_WORD, -32_768, -32_769),
    ] {
        assert_eq!(
            model
                .execute_value_program(&m6800, program, &[accepted])
                .expect("Motorola 6800 scalar boundary"),
            accepted
        );
        assert!(model
            .execute_value_program(&m6800, program, &[rejected])
            .is_err());
    }
    assert_eq!(
        model
            .execute_value_program(&m6800, m6800_package_programs::VALUE_SIGNED_WORD, &[-1])
            .expect("Motorola 6800 signed-word boundary"),
        -1
    );
    assert_eq!(
        model
            .execute_encoding_program(
                &intel,
                intel8080_package_programs::ENCODING_RESTART_VECTOR,
                &[3],
            )
            .expect("emit Intel restart vector"),
        vec![intel_restart_oracle]
    );
    assert!(model
        .execute_encoding_program(
            &intel,
            intel8080_package_programs::ENCODING_RESTART_VECTOR,
            &[8],
        )
        .is_err());
    assert_eq!(
        model
            .execute_encoding_program(
                &m6800,
                m6800_package_programs::ENCODING_UNSIGNED_BYTE,
                &[0xab],
            )
            .expect("emit Motorola 6800 byte"),
        vec![0xab]
    );
    assert_eq!(
        model
            .execute_encoding_program(
                &m6800,
                m6800_package_programs::ENCODING_UNSIGNED_WORD,
                &[0x1234],
            )
            .expect("emit Motorola 6800 big-endian word"),
        vec![0x12, 0x34]
    );
    assert_eq!(
        model
            .execute_encoding_program(
                &mos,
                mos6502_value_programs::ENCODING_UNSIGNED_BYTE,
                &[0xab],
            )
            .expect("emit MOS byte"),
        vec![0xab]
    );
    assert_eq!(
        model
            .execute_encoding_program(
                &mos,
                mos6502_value_programs::ENCODING_UNSIGNED_WORD,
                &[0x1234],
            )
            .expect("emit MOS little-endian word"),
        vec![0x34, 0x12]
    );
    for (pipeline, program, rejected) in [
        (
            &m6800,
            m6800_package_programs::ENCODING_UNSIGNED_BYTE,
            0x100,
        ),
        (
            &m6800,
            m6800_package_programs::ENCODING_UNSIGNED_WORD,
            0x1_0000,
        ),
        (&mos, mos6502_value_programs::ENCODING_UNSIGNED_BYTE, 0x100),
        (
            &mos,
            mos6502_value_programs::ENCODING_UNSIGNED_WORD,
            0x1_0000,
        ),
    ] {
        assert!(model
            .execute_encoding_program(pipeline, program, &[rejected])
            .is_err());
    }

    assert_eq!(
        model
            .execute_operand_record_program(
                &intel,
                intel8080_package_programs::RECORD_REGISTER,
                &[intel_register],
                &[],
            )
            .expect("reconstruct Intel register"),
        PortableOperandRecord::Register(intel_register)
    );
    assert_eq!(
        model
            .execute_operand_record_program(
                &intel,
                intel8080_package_programs::RECORD_INDIRECT,
                &[intel_register],
                &[],
            )
            .expect("reconstruct Intel indirect register"),
        PortableOperandRecord::Indirect {
            base: intel_register,
            update: PortableAddressUpdate::None,
        }
    );
    for (pipeline, absolute, immediate) in [
        (
            &intel,
            intel8080_package_programs::RECORD_ABSOLUTE_WORD,
            intel8080_package_programs::RECORD_IMMEDIATE,
        ),
        (
            &m6800,
            m6800_package_programs::RECORD_ABSOLUTE_WORD,
            m6800_package_programs::RECORD_IMMEDIATE,
        ),
    ] {
        assert_eq!(
            model
                .execute_operand_record_program(pipeline, absolute, &[], &[0x1234])
                .expect("reconstruct absolute word"),
            PortableOperandRecord::Absolute {
                value: 0x1234,
                width_bits: 16,
            }
        );
        assert_eq!(
            model
                .execute_operand_record_program(pipeline, immediate, &[], &[42])
                .expect("reconstruct immediate"),
            PortableOperandRecord::Immediate { value: 42 }
        );
    }
    assert_eq!(
        model
            .execute_operand_record_program(
                &m6800,
                m6800_package_programs::RECORD_REGISTER,
                &[d],
                &[],
            )
            .expect("reconstruct Motorola 6800 register"),
        PortableOperandRecord::Register(d)
    );
    assert!(model
        .execute_operand_record_program(&m6800, m6800_package_programs::RECORD_PAIR, &[d], &[],)
        .is_err());
    for (pipeline, program) in [
        (&intel, intel8080_package_programs::RECORD_REGISTER),
        (&intel, intel8080_package_programs::RECORD_INDIRECT),
        (&intel, intel8080_package_programs::RECORD_ABSOLUTE_WORD),
        (&intel, intel8080_package_programs::RECORD_IMMEDIATE),
        (&m6800, m6800_package_programs::RECORD_REGISTER),
        (&m6800, m6800_package_programs::RECORD_PAIR),
        (&m6800, m6800_package_programs::RECORD_ABSOLUTE_WORD),
        (&m6800, m6800_package_programs::RECORD_IMMEDIATE),
    ] {
        assert!(model
            .execute_operand_record_program(pipeline, program, &[], &[])
            .is_err());
    }
    let pair = model
        .execute_operand_record_program(&m6800, m6800_package_programs::RECORD_PAIR, &[d, x], &[])
        .expect("reconstruct Motorola 6800 register pair");
    assert_eq!(
        pair,
        PortableOperandRecord::RegisterPair {
            left: d,
            right: x,
            indirect: false,
        }
    );
    assert_eq!(
        model
            .execute_structured_encoding_program(
                &m6800,
                m6800_package_programs::ENCODING_REGISTER_PAIR,
                &[pair],
            )
            .expect("emit Motorola 6800 register-pair postbyte"),
        m6800_pair_oracle[1..]
    );
    assert!(model
        .execute_structured_encoding_program(
            &m6800,
            m6800_package_programs::ENCODING_REGISTER_PAIR,
            &[PortableOperandRecord::Immediate { value: 0 }],
        )
        .is_err());

    let target = |value| PortableFixupInput {
        value: PortableDeferredValue::Resolved(value),
        target_reference: true,
        relocation_target: None,
        relocation_addend: None,
    };
    assert_eq!(
        model
            .execute_fixup_program(
                &z80,
                intel8080_package_programs::FIXUP_Z80_RELATIVE_BYTE,
                &[target(0x1005)],
                PortableFixupContext { position: 0x1000 },
            )
            .expect("project Z80 relative byte")
            .bytes,
        vec![3]
    );
    assert_eq!(
        model
            .execute_fixup_program(
                &m6800,
                m6800_package_programs::FIXUP_RELATIVE_BYTE,
                &[target(0x1005)],
                PortableFixupContext { position: 0x1000 },
            )
            .expect("project Motorola 6800 relative byte")
            .bytes,
        m6800_rel8_oracle[1..]
    );
    assert_eq!(
        model
            .execute_fixup_program(
                &m6800,
                m6800_package_programs::FIXUP_RELATIVE_WORD,
                &[target(0x1007)],
                PortableFixupContext { position: 0x1000 },
            )
            .expect("project Motorola 6800 relative word")
            .bytes,
        m6800_rel16_oracle[1..]
    );
    let unresolved = PortableFixupInput {
        value: PortableDeferredValue::Unresolved,
        target_reference: true,
        relocation_target: None,
        relocation_addend: None,
    };
    for (pipeline, program, width) in [
        (&z80, intel8080_package_programs::FIXUP_Z80_RELATIVE_BYTE, 1),
        (&m6800, m6800_package_programs::FIXUP_RELATIVE_BYTE, 1),
        (&m6800, m6800_package_programs::FIXUP_RELATIVE_WORD, 2),
    ] {
        let deferred = model
            .execute_fixup_program(
                pipeline,
                program,
                std::slice::from_ref(&unresolved),
                PortableFixupContext { position: 0x1000 },
            )
            .expect("serialized unresolved fixup placeholder");
        assert_eq!(deferred.bytes, vec![0; width]);
        assert_eq!(deferred.deferred_inputs, [0]);
    }
    assert!(model
        .execute_fixup_program(
            &intel,
            intel8080_package_programs::FIXUP_Z80_RELATIVE_BYTE,
            &[target(0x1005)],
            PortableFixupContext { position: 0x1000 },
        )
        .is_err());
    for (pipeline, program) in [
        (&z80, intel8080_package_programs::FIXUP_Z80_RELATIVE_BYTE),
        (&m6800, m6800_package_programs::FIXUP_RELATIVE_BYTE),
        (&m6800, m6800_package_programs::FIXUP_RELATIVE_WORD),
    ] {
        assert!(model
            .execute_fixup_program(
                pipeline,
                program,
                &[target(i64::MAX)],
                PortableFixupContext { position: 0x1000 },
            )
            .is_err());
    }
}

#[test]
fn execution_model_materializes_family_scalar_values_from_serialized_programs() {
    let mut registry = ModuleRegistry::new();
    register_mos6502_family_stack(&mut registry);
    register_motorola68000_family_stack(&mut registry);
    let chunks = build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    // MOVE3Q owns one 68080 value program. The two obsolete MOV3Q
    // constraints must stay absent from the serialized package.
    assert_eq!(chunks.value_programs.len(), 42);
    assert!(chunks.value_programs.iter().any(|program| {
        program.owner == ScopedOwner::Cpu("m68080".to_string())
            && program.id == "value.m68080.move3q"
    }));
    assert!(!chunks
        .value_programs
        .iter()
        .any(|program| program.id.starts_with("scalar.mov3q-")));
    assert!(chunks
        .value_programs
        .iter()
        .all(|program| program.opcode_version == package::VALUE_VM_OPCODE_VERSION_V1));
    assert!(chunks.value_programs.iter().any(|program| {
        program.owner == ScopedOwner::Family("motorola68000".to_string())
            && program.id == m68k_value_programs::VALUE_PACKED_THREE_BIT_COUNT
    }));
    assert_eq!(
        chunks
            .value_programs
            .iter()
            .filter(|program| matches!(program.owner, ScopedOwner::Cpu(_)))
            .count(),
        25,
        "CPU packages own the 68020+ widths, 68080 branch alignment, MOVE3Q, repeat/byte/MAC/address-bank projections, and the 65816 contextual address projections"
    );
    let package_bytes =
        encode_hierarchy_chunks_from_chunks(&chunks).expect("value package serialization");

    // Only bytes survive this boundary. The family registry and compiler-side
    // descriptors cannot participate in runtime value materialization.
    drop(chunks);
    drop(registry);
    let model = HierarchyExecutionModel::from_package_bytes(&package_bytes)
        .expect("runtime should load serialized value package");
    let m68k = model
        .resolve_pipeline("m68020", None)
        .expect("resolve m68020 package hierarchy");
    let apollo = model.resolve_pipeline("m68080", None).unwrap();
    for (field, input) in [-1, 1, 2, 3, 4, 5, 6, 7].into_iter().enumerate() {
        assert_eq!(
            model
                .execute_value_program(&apollo, "value.m68080.move3q", &[input])
                .unwrap(),
            field as i64
        );
    }
    for input in [-2, 0, 8, 0xffff_fffe] {
        assert!(matches!(
            model.execute_value_program(&apollo, "value.m68080.move3q", &[input]),
            Err(RuntimeBridgeError::ValueVm(
                crate::value_vm::ValueVmError::ConstraintViolation { .. }
            ))
        ));
    }
    for (program, input, expected) in [
        ("value.m68080.move3q", 0xffff_ffff, 0),
        ("value.m68080.address-index-low", 0, 0),
        ("value.m68080.address-index-low", 7, 7),
        ("value.m68080.address-index-low", 8, 0),
        ("value.m68080.address-index-low", 15, 7),
        ("value.m68080.address-index-bank", 0, 0),
        ("value.m68080.address-index-bank", 7, 0),
        ("value.m68080.address-index-bank", 8, 1),
        ("value.m68080.address-index-bank", 15, 1),
        ("value.m68080.repeat-high", 31, 1),
        ("value.m68080.repeat-low", 31, 15),
        ("value.m68080.splat-byte", -1, 255),
        ("value.m68080.current-mac-distinct", 1, 1),
        ("value.m68080.current-mac-direction", 0, 0),
        ("value.m68080.current-mac-direction", 1, 1),
        ("value.m68080.current-mac-direction", 4294967295, 3),
    ] {
        assert_eq!(
            model
                .execute_value_program(&apollo, program, &[input])
                .unwrap(),
            expected
        );
    }

    assert!(matches!(
        model.execute_value_program(&apollo, "value.m68080.current-mac-distinct", &[0]),
        Err(RuntimeBridgeError::ValueVm(
            crate::value_vm::ValueVmError::ConstraintViolation { .. }
        ))
    ));

    assert_eq!(
        model
            .execute_value_program(&apollo, "scalar.branch-aligned", &[42])
            .unwrap(),
        42
    );
    assert!(matches!(
        model.execute_value_program(&apollo, "scalar.branch-aligned", &[43]),
        Err(RuntimeBridgeError::ValueVm(
            crate::value_vm::ValueVmError::ConstraintViolation { .. }
        ))
    ));
    let mos = model
        .resolve_pipeline("m6502", None)
        .expect("resolve m6502 package hierarchy");
    let banked_mos = model
        .resolve_pipeline("65816", None)
        .expect("resolve 65816 package hierarchy");
    for (program, inputs, expected) in [
        ("scalar.fold-state-bank", [0x123456, 0x12], Some(0x3456)),
        ("scalar.fold-state-bank", [0x133456, 0x12], None),
        ("scalar.fold-state-bank", [0x1000000, 0], None),
        (
            "scalar.fold-position-bank",
            [0x123456, 0x12ffff],
            Some(0x3456),
        ),
        ("scalar.fold-position-bank", [0x130000, 0x12ffff], None),
        ("scalar.offset-direct-page", [0x20ff, 0x2000], Some(0xff)),
        ("scalar.offset-direct-page", [0x2100, 0x2000], None),
        ("scalar.offset-direct-page", [0x00ff, 0xff80], None),
        ("scalar.literal-address", [0x20ff, 0], Some(0)),
        ("scalar.provisional-address", [0x20ff, 1], Some(1)),
        ("scalar.provisional-address", [0x20ff, 2], None),
    ] {
        let actual = model
            .execute_value_program(&banked_mos, program, &inputs)
            .ok();
        assert_eq!(actual, expected, "{program} for inputs {inputs:x?}");
    }

    for value in [i64::MIN, -1, 0, i32::MAX as i64, u32::MAX as i64, i64::MAX] {
        assert_eq!(
            model
                .execute_value_program(&m68k, m68k_value_programs::VALUE_NORMALIZED_INPUT, &[value])
                .expect("materialize normalized m68k scalar"),
            m68k_value_programs::oracle_normalize_wrapped_i32(value)
        );
    }

    for (program_id, accepted, rejected) in [
        (m68k_value_programs::VALUE_SIGNED_BYTE, -128, -129),
        (m68k_value_programs::VALUE_UNSIGNED_BYTE, 255, 256),
        (m68k_value_programs::VALUE_SIGNED_WORD, 32_767, 32_768),
        (m68k_value_programs::VALUE_IMMEDIATE_BYTE, 255, 256),
        (m68k_value_programs::VALUE_IMMEDIATE_WORD, 65_535, 65_536),
        (
            m68k_value_programs::VALUE_IMMEDIATE_LONG,
            u32::MAX as i64,
            u32::MAX as i64 + 1,
        ),
    ] {
        assert_eq!(
            model
                .execute_value_program(&m68k, program_id, &[accepted])
                .expect("accepted m68k scalar boundary"),
            m68k_value_programs::oracle_normalize_wrapped_i32(accepted)
        );
        assert!(matches!(
            model.execute_value_program(&m68k, program_id, &[rejected]),
            Err(RuntimeBridgeError::ValueVm(
                crate::value_vm::ValueVmError::ConstraintViolation { .. }
            ))
        ));
    }

    assert_eq!(
        model
            .execute_value_program(&m68k, m68k_value_programs::VALUE_LITERAL_ZERO, &[])
            .expect("m68k package literal"),
        0
    );
    assert_eq!(
        model
            .execute_value_program(&mos, mos6502_value_programs::VALUE_LITERAL_ZERO, &[])
            .expect("mos6502 package literal"),
        0
    );
    assert_eq!(
        model
            .execute_value_program(&mos, mos6502_value_programs::VALUE_UNSIGNED_BYTE, &[255])
            .expect("cross-family unsigned byte operation"),
        255
    );
    assert!(model
        .execute_value_program(&mos, mos6502_value_programs::VALUE_UNSIGNED_BYTE, &[-1])
        .is_err());
    assert!(matches!(
        model.execute_value_program(&mos, mos6502_value_programs::VALUE_UNSIGNED_BYTE, &[]),
        Err(RuntimeBridgeError::ValueVm(
            crate::value_vm::ValueVmError::MissingInput { index: 0 }
        ))
    ));

    let mut ctx = TestAssemblerContext::new();
    ctx.values.insert("value".to_string(), 40);
    let (tokens, end_span) = tokenize_core_expr_tokens("value + 2", 1);
    let expr_program = model
        .parse_expression_program_for_assembler("m68020", None, tokens, end_span, None)
        .expect("compile package expression program");
    let evaluated = model
        .evaluate_portable_expression_program_with_contract_for_assembler(
            "m68020",
            None,
            &expr_program,
            &ctx,
        )
        .expect("evaluate package expression program");
    assert_eq!(
        model
            .execute_value_program(
                &m68k,
                m68k_value_programs::VALUE_IMMEDIATE_BYTE,
                &[evaluated.value],
            )
            .expect("materialize evaluated expression value"),
        42
    );
}

#[test]
fn execution_model_reconstructs_base_operand_records_from_serialized_programs() {
    let mut registry = ModuleRegistry::new();
    register_mos6502_family_stack(&mut registry);
    register_motorola68000_family_stack(&mut registry);
    let chunks = build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    assert_eq!(chunks.operand_record_programs.len(), 46);
    let package_bytes =
        encode_hierarchy_chunks_from_chunks(&chunks).expect("operand package serialization");
    drop(chunks);
    drop(registry);

    let model = HierarchyExecutionModel::from_package_bytes(&package_bytes)
        .expect("serialized operand package load");
    let m68k = model
        .resolve_pipeline("m68020", None)
        .expect("m68k pipeline");
    let mos = model.resolve_pipeline("m6502", None).expect("mos pipeline");
    let (data_class, data_index) =
        m68k_value_programs::compile_register_input("D3").expect("family register adapter");
    let (address_class, address_index) =
        m68k_value_programs::compile_register_input("A2").expect("family register adapter");
    let data = PortableRegisterRef {
        class: data_class,
        index: data_index,
    };
    let address = PortableRegisterRef {
        class: address_class,
        index: address_index,
    };
    let registers = [address, data];

    assert_eq!(
        model
            .execute_operand_record_program(
                &m68k,
                m68k_value_programs::RECORD_DATA_REGISTER,
                &[data],
                &[],
            )
            .expect("data register record"),
        PortableOperandRecord::Register(data)
    );
    assert_eq!(
        model
            .execute_operand_record_program(
                &m68k,
                m68k_value_programs::RECORD_ADDRESS_REGISTER,
                &[address],
                &[],
            )
            .expect("address register record"),
        PortableOperandRecord::Register(address)
    );
    for (id, update) in [
        (
            m68k_value_programs::RECORD_ADDRESS_INDIRECT,
            PortableAddressUpdate::None,
        ),
        (
            m68k_value_programs::RECORD_ADDRESS_POSTINCREMENT,
            PortableAddressUpdate::Postincrement,
        ),
        (
            m68k_value_programs::RECORD_ADDRESS_PREDECREMENT,
            PortableAddressUpdate::Predecrement,
        ),
    ] {
        assert_eq!(
            model
                .execute_operand_record_program(&m68k, id, &[address], &[])
                .expect("indirect record"),
            PortableOperandRecord::Indirect {
                base: address,
                update
            }
        );
    }
    assert_eq!(
        model
            .execute_operand_record_program(
                &m68k,
                m68k_value_programs::RECORD_ADDRESS_DISPLACEMENT,
                &[address],
                &[-4],
            )
            .expect("address displacement"),
        PortableOperandRecord::Displacement {
            base: PortableAddressBase::Register(address),
            displacement: -4,
        }
    );
    for (id, base, width) in [
        (
            m68k_value_programs::RECORD_ADDRESS_INDEXED_WORD,
            PortableAddressBase::Register(address),
            16,
        ),
        (
            m68k_value_programs::RECORD_ADDRESS_INDEXED_LONG,
            PortableAddressBase::Register(address),
            32,
        ),
        (
            m68k_value_programs::RECORD_PC_INDEXED_WORD,
            PortableAddressBase::ProgramCounter,
            16,
        ),
        (
            m68k_value_programs::RECORD_PC_INDEXED_LONG,
            PortableAddressBase::ProgramCounter,
            32,
        ),
    ] {
        assert_eq!(
            model
                .execute_operand_record_program(&m68k, id, &registers, &[12])
                .expect("indexed record"),
            PortableOperandRecord::Indexed {
                base,
                index: data,
                index_width_bits: width,
                scale: 1,
                displacement: 12,
            }
        );
    }
    assert_eq!(
        model
            .execute_operand_record_program(
                &m68k,
                m68k_value_programs::RECORD_PC_DISPLACEMENT,
                &[],
                &[6],
            )
            .expect("pc displacement"),
        PortableOperandRecord::Displacement {
            base: PortableAddressBase::ProgramCounter,
            displacement: 6,
        }
    );
    for (id, width) in [
        (m68k_value_programs::RECORD_ABSOLUTE_WORD, 16),
        (m68k_value_programs::RECORD_ABSOLUTE_LONG, 32),
    ] {
        assert_eq!(
            model
                .execute_operand_record_program(&m68k, id, &[], &[0x1234])
                .expect("absolute record"),
            PortableOperandRecord::Absolute {
                value: 0x1234,
                width_bits: width
            }
        );
    }
    assert_eq!(
        model
            .execute_operand_record_program(
                &m68k,
                m68k_value_programs::RECORD_IMMEDIATE,
                &[],
                &[42],
            )
            .expect("m68k immediate"),
        PortableOperandRecord::Immediate { value: 42 }
    );
    assert_eq!(
        model
            .execute_operand_record_program(
                &mos,
                mos6502_value_programs::RECORD_ABSOLUTE_WORD,
                &[],
                &[0x1234],
            )
            .expect("cross-family absolute record"),
        PortableOperandRecord::Absolute {
            value: 0x1234,
            width_bits: 16
        }
    );
    assert_eq!(
        model
            .execute_operand_record_program(
                &mos,
                mos6502_value_programs::RECORD_IMMEDIATE,
                &[],
                &[0x42],
            )
            .expect("cross-family immediate record"),
        PortableOperandRecord::Immediate { value: 0x42 }
    );
    assert!(matches!(
        model.execute_operand_record_program(
            &m68k,
            m68k_value_programs::RECORD_ADDRESS_INDIRECT,
            &[],
            &[],
        ),
        Err(RuntimeBridgeError::OperandRecordVm(
            OperandRecordVmError::MissingRegisterInput { index: 0 }
        ))
    ));
    assert!(matches!(
        model.execute_operand_record_program(
            &m68k,
            m68k_value_programs::RECORD_IMMEDIATE,
            &[],
            &[],
        ),
        Err(RuntimeBridgeError::OperandRecordVm(
            OperandRecordVmError::MissingValueInput { index: 0 }
        ))
    ));
}

#[test]
fn execution_model_reconstructs_structured_integer_records_from_serialized_programs() {
    let mut registry = ModuleRegistry::new();
    register_motorola68000_family_stack(&mut registry);
    let package_bytes = encode_hierarchy_chunks_from_chunks(
        &build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build"),
    )
    .expect("structured operand package serialization");
    drop(registry);

    let model = HierarchyExecutionModel::from_package_bytes(&package_bytes)
        .expect("serialized structured operand package load");
    let m68k = model
        .resolve_pipeline("m68020", None)
        .expect("m68k pipeline");
    let register = |name| {
        let (class, index) =
            m68k_value_programs::compile_register_input(name).expect("family register adapter");
        PortableRegisterRef { class, index }
    };
    let data = register("D3");
    let address = register("A2");
    let other_address = register("A5");
    let base = PortableOperandRecord::Absolute {
        value: 0x1234,
        width_bits: 32,
    };

    for (program_id, accepted, rejected_low, rejected_high) in [
        (m68k_value_programs::VALUE_BIT_FIELD_OFFSET, 31, -1, 32),
        (m68k_value_programs::VALUE_BIT_FIELD_WIDTH, 32, 0, 33),
    ] {
        assert_eq!(
            model
                .execute_value_program(&m68k, program_id, &[accepted])
                .expect("structured field bound accepts edge"),
            accepted
        );
        for rejected in [rejected_low, rejected_high] {
            assert!(matches!(
                model.execute_value_program(&m68k, program_id, &[rejected]),
                Err(RuntimeBridgeError::ValueVm(
                    crate::value_vm::ValueVmError::ConstraintViolation { .. }
                ))
            ));
        }
    }

    assert_eq!(
        model
            .execute_operand_record_program(
                &m68k,
                m68k_value_programs::RECORD_FULL_ADDRESS_PREINDEXED,
                &[address, data],
                &[-4, 12],
            )
            .expect("full address record"),
        PortableOperandRecord::NestedAddress {
            base: PortableAddressBase::Register(address),
            base_displacement: Some(PortableSizedValue {
                value: -4,
                width_bits: 16,
            }),
            index: Some(PortableAddressIndex {
                register: data,
                width_bits: 32,
                scale: 4,
            }),
            indirection: PortableMemoryIndirection::Preindexed,
            outer_displacement: Some(PortableSizedValue {
                value: 12,
                width_bits: 32,
            }),
        }
    );
    assert_eq!(
        model
            .execute_operand_record_program(
                &m68k,
                m68k_value_programs::RECORD_FULL_ADDRESS_BASE_ONLY,
                &[address],
                &[-8],
            )
            .expect("index-suppressed full address record"),
        PortableOperandRecord::NestedAddress {
            base: PortableAddressBase::Register(address),
            base_displacement: Some(PortableSizedValue {
                value: -8,
                width_bits: 32,
            }),
            index: None,
            indirection: PortableMemoryIndirection::None,
            outer_displacement: None,
        }
    );
    assert_eq!(
        model
            .execute_operand_record_program(
                &m68k,
                m68k_value_programs::RECORD_FULL_PC_POSTINDEXED,
                &[data],
                &[6],
            )
            .expect("full pc record"),
        PortableOperandRecord::NestedAddress {
            base: PortableAddressBase::ProgramCounter,
            base_displacement: None,
            index: Some(PortableAddressIndex {
                register: data,
                width_bits: 16,
                scale: 2,
            }),
            indirection: PortableMemoryIndirection::Postindexed,
            outer_displacement: Some(PortableSizedValue {
                value: 6,
                width_bits: 16,
            }),
        }
    );
    assert!(matches!(
        model.execute_operand_record_program(
            &m68k,
            m68k_value_programs::RECORD_REGISTER_LIST,
            &[],
            &[],
        ),
        Err(RuntimeBridgeError::OperandRecordVm(
            OperandRecordVmError::MissingRegisterInput { index: 0 }
        ))
    ));
    assert_eq!(
        model
            .execute_operand_record_program(
                &m68k,
                m68k_value_programs::RECORD_FULL_SUPPRESSED_INDEX,
                &[data],
                &[],
            )
            .expect("suppressed base record"),
        PortableOperandRecord::NestedAddress {
            base: PortableAddressBase::Suppressed,
            base_displacement: None,
            index: Some(PortableAddressIndex {
                register: data,
                width_bits: 32,
                scale: 8,
            }),
            indirection: PortableMemoryIndirection::None,
            outer_displacement: None,
        }
    );
    assert_eq!(
        model
            .execute_operand_record_program_with_records(
                &m68k,
                m68k_value_programs::RECORD_BIT_FIELD_VALUE_REGISTER,
                &[data],
                &[3],
                std::slice::from_ref(&base),
            )
            .expect("value-register field"),
        PortableOperandRecord::Field {
            base: Box::new(base.clone()),
            offset: PortableFieldSelector::Value(3),
            width: PortableFieldSelector::Register(data),
        }
    );
    assert_eq!(
        model
            .execute_operand_record_program_with_records(
                &m68k,
                m68k_value_programs::RECORD_BIT_FIELD_REGISTERS,
                &[data, address],
                &[],
                std::slice::from_ref(&base),
            )
            .expect("register-register field"),
        PortableOperandRecord::Field {
            base: Box::new(base.clone()),
            offset: PortableFieldSelector::Register(data),
            width: PortableFieldSelector::Register(address),
        }
    );

    for (id, indirect) in [
        (m68k_value_programs::RECORD_REGISTER_PAIR, false),
        (m68k_value_programs::RECORD_INDIRECT_REGISTER_PAIR, true),
    ] {
        assert_eq!(
            model
                .execute_operand_record_program(&m68k, id, &[data, address], &[])
                .expect("register pair"),
            PortableOperandRecord::RegisterPair {
                left: data,
                right: address,
                indirect,
            }
        );
    }
    assert_eq!(
        model
            .execute_operand_record_program(
                &m68k,
                m68k_value_programs::RECORD_REGISTER_GROUP,
                &[address, other_address],
                &[],
            )
            .expect("register group"),
        PortableOperandRecord::RegisterRange {
            start: address,
            end: other_address,
        }
    );
    assert_eq!(
        model
            .execute_operand_record_program(
                &m68k,
                m68k_value_programs::RECORD_REGISTER_LIST,
                &[data, address, other_address],
                &[],
            )
            .expect("register list"),
        PortableOperandRecord::RegisterList(vec![data, address, other_address])
    );

    assert_eq!(
        model
            .execute_operand_record_program_with_records(
                &m68k,
                m68k_value_programs::RECORD_BIT_FIELD_REGISTER_OFFSET,
                &[data],
                &[5],
                std::slice::from_ref(&base),
            )
            .expect("register-offset field"),
        PortableOperandRecord::Field {
            base: Box::new(base.clone()),
            offset: PortableFieldSelector::Register(data),
            width: PortableFieldSelector::Value(5),
        }
    );
    assert_eq!(
        model
            .execute_operand_record_program_with_records(
                &m68k,
                m68k_value_programs::RECORD_BIT_FIELD_IMMEDIATE,
                &[],
                &[3, 7],
                std::slice::from_ref(&base),
            )
            .expect("immediate field"),
        PortableOperandRecord::Field {
            base: Box::new(base),
            offset: PortableFieldSelector::Value(3),
            width: PortableFieldSelector::Value(7),
        }
    );
    assert!(matches!(
        model.execute_operand_record_program_with_records(
            &m68k,
            m68k_value_programs::RECORD_BIT_FIELD_IMMEDIATE,
            &[],
            &[3, 7],
            &[],
        ),
        Err(RuntimeBridgeError::OperandRecordVm(
            OperandRecordVmError::MissingRecordInput { index: 0 }
        ))
    ));
}

#[test]
fn execution_model_reconstructs_fpu_and_ammx_records_from_serialized_programs() {
    let mut registry = ModuleRegistry::new();
    register_motorola68000_family_stack(&mut registry);
    let package_bytes = encode_hierarchy_chunks_from_chunks(
        &build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build"),
    )
    .expect("coprocessor/vector package serialization");
    drop(registry);

    let model = HierarchyExecutionModel::from_package_bytes(&package_bytes)
        .expect("serialized coprocessor/vector package load");
    let m68020 = model
        .resolve_pipeline("m68020", None)
        .expect("m68020 pipeline");
    let m68080 = model
        .resolve_pipeline("m68080", None)
        .expect("m68080 pipeline");
    let family_register = |name| {
        let (class, index) =
            m68k_value_programs::compile_register_input(name).expect("family register adapter");
        PortableRegisterRef { class, index }
    };
    let cpu_register = |name| {
        let (class, index) =
            m68080_record_programs::compile_register_input(name).expect("CPU register adapter");
        PortableRegisterRef { class, index }
    };

    let fp2 = family_register("FP2");
    let fp3 = family_register("FP3");
    let fpcr = family_register("FPCR");
    let fpsr = family_register("FPSR");
    assert_eq!(
        model
            .execute_operand_record_program(
                &m68020,
                m68k_value_programs::RECORD_FPU_DATA_REGISTER,
                &[fp2],
                &[],
            )
            .expect("FPU data register"),
        PortableOperandRecord::Register(fp2)
    );
    assert_eq!(
        model
            .execute_operand_record_program(
                &m68020,
                m68k_value_programs::RECORD_FPU_CONTROL_REGISTER,
                &[fpcr],
                &[],
            )
            .expect("FPU control register"),
        PortableOperandRecord::Register(fpcr)
    );
    assert_eq!(
        model
            .execute_operand_record_program(
                &m68020,
                m68k_value_programs::RECORD_FPU_REGISTER_LIST,
                &[fp2, fp3, fpcr, fpsr],
                &[],
            )
            .expect("mixed FPU register list"),
        PortableOperandRecord::RegisterList(vec![fp2, fp3, fpcr, fpsr])
    );
    let fpu_pair = model
        .execute_operand_record_program(
            &m68020,
            m68k_value_programs::RECORD_REGISTER_PAIR,
            &[fp2, fp3],
            &[],
        )
        .expect("FPU register pair");
    assert_eq!(
        fpu_pair,
        PortableOperandRecord::RegisterPair {
            left: fp2,
            right: fp3,
            indirect: false,
        }
    );
    for (id, format) in [
        (
            m68k_value_programs::RECORD_FPU_FORMAT_BYTE,
            m68k_value_programs::FPU_FORMAT_BYTE,
        ),
        (
            m68k_value_programs::RECORD_FPU_FORMAT_WORD,
            m68k_value_programs::FPU_FORMAT_WORD,
        ),
        (
            m68k_value_programs::RECORD_FPU_FORMAT_LONG,
            m68k_value_programs::FPU_FORMAT_LONG,
        ),
        (
            m68k_value_programs::RECORD_FPU_FORMAT_SINGLE,
            m68k_value_programs::FPU_FORMAT_SINGLE,
        ),
        (
            m68k_value_programs::RECORD_FPU_FORMAT_DOUBLE,
            m68k_value_programs::FPU_FORMAT_DOUBLE,
        ),
        (
            m68k_value_programs::RECORD_FPU_FORMAT_EXTENDED,
            m68k_value_programs::FPU_FORMAT_EXTENDED,
        ),
        (
            m68k_value_programs::RECORD_FPU_FORMAT_PACKED,
            m68k_value_programs::FPU_FORMAT_PACKED,
        ),
    ] {
        assert_eq!(
            model
                .execute_operand_record_program_with_records(
                    &m68020,
                    id,
                    &[],
                    &[],
                    std::slice::from_ref(&fpu_pair),
                )
                .expect("FPU format wrapper"),
            PortableOperandRecord::Composite {
                format,
                records: vec![fpu_pair.clone()],
            }
        );
    }

    let e7 = cpu_register("E7");
    let e8 = cpu_register("E8");
    let b2 = cpu_register("B2");
    let a0 = cpu_register("A0");
    let a1 = cpu_register("A1");
    let a2 = cpu_register("A2");
    let d0 = cpu_register("D0");
    assert!(m68080_record_programs::compile_register_input("E24").is_none());
    assert!(m68080_record_programs::compile_register_input("B8").is_none());
    assert_eq!(
        model
            .execute_operand_record_program(
                &m68080,
                m68080_record_programs::RECORD_AMMX_DATA_REGISTER,
                &[e7],
                &[],
            )
            .expect("AMMX register"),
        PortableOperandRecord::Register(e7)
    );

    let vea_records = vec![
        PortableOperandRecord::Register(e7),
        PortableOperandRecord::Indirect {
            base: b2,
            update: PortableAddressUpdate::None,
        },
        PortableOperandRecord::Indirect {
            base: b2,
            update: PortableAddressUpdate::Postincrement,
        },
        PortableOperandRecord::Indirect {
            base: b2,
            update: PortableAddressUpdate::Predecrement,
        },
        PortableOperandRecord::Displacement {
            base: PortableAddressBase::Register(b2),
            displacement: -4,
        },
        PortableOperandRecord::Indexed {
            base: PortableAddressBase::Register(b2),
            index: d0,
            index_width_bits: 32,
            scale: 1,
            displacement: 8,
        },
        PortableOperandRecord::Displacement {
            base: PortableAddressBase::ProgramCounter,
            displacement: 6,
        },
        PortableOperandRecord::Indexed {
            base: PortableAddressBase::ProgramCounter,
            index: d0,
            index_width_bits: 16,
            scale: 1,
            displacement: 10,
        },
        PortableOperandRecord::Absolute {
            value: 0x1234,
            width_bits: 16,
        },
        PortableOperandRecord::Absolute {
            value: 0x1234_5678,
            width_bits: 32,
        },
    ];
    for vea in vea_records {
        assert_eq!(
            model
                .execute_operand_record_program_with_records(
                    &m68080,
                    m68080_record_programs::RECORD_AMMX_VEA,
                    &[],
                    &[],
                    std::slice::from_ref(&vea),
                )
                .expect("AMMX vector effective address"),
            PortableOperandRecord::Composite {
                format: m68080_record_programs::FORMAT_AMMX_VEA,
                records: vec![vea],
            }
        );
    }
    let pair = PortableOperandRecord::RegisterPair {
        left: e7,
        right: e8,
        indirect: false,
    };
    let group = PortableOperandRecord::RegisterRange {
        start: cpu_register("E0"),
        end: cpu_register("E3"),
    };
    for (id, format, nested) in [
        (
            m68080_record_programs::RECORD_AMMX_PAIR,
            m68080_record_programs::FORMAT_AMMX_PAIR,
            pair,
        ),
        (
            m68080_record_programs::RECORD_AMMX_GROUP,
            m68080_record_programs::FORMAT_AMMX_GROUP,
            group,
        ),
    ] {
        assert_eq!(
            model
                .execute_operand_record_program_with_records(
                    &m68080,
                    id,
                    &[],
                    &[],
                    std::slice::from_ref(&nested),
                )
                .expect("AMMX composite"),
            PortableOperandRecord::Composite {
                format,
                records: vec![nested],
            }
        );
    }

    // AMMX 69/70. The serialized encoder receives Y first, then X.
    // Neither high bit is a fixed address-register selector.
    let coordinates =
        |y, x| model.execute_encoding_program(&m68080, "enc.m68080.texture-coordinates", &[y, x]);
    for y in 0..=15 {
        for x in 0..=15 {
            assert_eq!(coordinates(y, x).unwrap(), [y as u8 * 16, x as u8]);
        }
    }
    for (y, x) in [(0, 16), (16, 0), (0, -1), (-1, 0)] {
        assert!(coordinates(y, x).is_err());
    }

    let texture_coordinates = vec![
        PortableOperandRecord::Register(a0),
        PortableOperandRecord::Register(a1),
        PortableOperandRecord::Register(a2),
    ];
    let mut texture_scaled = texture_coordinates.clone();
    texture_scaled.push(PortableOperandRecord::Register(d0));
    for (id, format, records) in [
        (
            m68080_record_programs::RECORD_TEXTURE_NESTED,
            m68080_record_programs::FORMAT_TEXTURE_NESTED,
            texture_coordinates.clone(),
        ),
        (
            m68080_record_programs::RECORD_TEXTURE_EXTERNAL_SCALE,
            m68080_record_programs::FORMAT_TEXTURE_EXTERNAL_SCALE,
            texture_scaled.clone(),
        ),
        (
            m68080_record_programs::RECORD_TEXTURE_SCALED_INSIDE,
            m68080_record_programs::FORMAT_TEXTURE_SCALED_INSIDE,
            texture_scaled,
        ),
        (
            m68080_record_programs::RECORD_TEXTURE_FLAT,
            m68080_record_programs::FORMAT_TEXTURE_FLAT,
            texture_coordinates,
        ),
    ] {
        assert_eq!(
            model
                .execute_operand_record_program_with_records(&m68080, id, &[], &[], &records)
                .expect("texture composite"),
            PortableOperandRecord::Composite { format, records }
        );
    }
    assert!(matches!(
        model.execute_operand_record_program_with_records(
            &m68080,
            m68080_record_programs::RECORD_AMMX_VEA,
            &[],
            &[],
            &[],
        ),
        Err(RuntimeBridgeError::OperandRecordVm(
            OperandRecordVmError::MissingRecordInput { index: 0 }
        ))
    ));
    assert!(matches!(
        model.execute_operand_record_program_with_records(
            &m68020,
            m68080_record_programs::RECORD_AMMX_VEA,
            &[],
            &[],
            std::slice::from_ref(&PortableOperandRecord::Register(fp2)),
        ),
        Err(RuntimeBridgeError::Resolve(_))
    ));
}

#[test]
fn execution_model_resolves_package_owned_selector_aliases_order_and_diagnostics() {
    let mut registry = ModuleRegistry::new();
    register_motorola68000_family_stack(&mut registry);
    register_mos6502_family_stack(&mut registry);
    let package_bytes = encode_hierarchy_chunks_from_chunks(
        &build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build"),
    )
    .expect("selector package serialization");
    drop(registry);

    let model = HierarchyExecutionModel::from_package_bytes(&package_bytes)
        .expect("serialized selector package load");
    let m68000 = model
        .resolve_pipeline("m68000", None)
        .expect("m68000 pipeline");
    let m68020 = model
        .resolve_pipeline("m68020", None)
        .expect("m68020 pipeline");
    let m6502 = model
        .resolve_pipeline("m6502", None)
        .expect("m6502 pipeline");
    let m65c02 = model
        .resolve_pipeline("65c02", None)
        .expect("65c02 pipeline");

    for (input, expected) in [
        ("BHS", "BCC"),
        ("blo", "BCS"),
        ("DBRA", "DBF"),
        ("DBHS", "DBCC"),
        ("DBLO", "DBCS"),
        ("SHS", "SCC"),
        ("SLO", "SCS"),
        ("PACKUSBW", "PACKUSWB"),
        ("BRA.S", "BRA.B"),
        ("BSR.S", "BSR.B"),
        ("BHI.S", "BHI.B"),
        ("BLS.S", "BLS.B"),
        ("BCC.S", "BCC.B"),
        ("BHS.S", "BCC.B"),
        ("BCS.S", "BCS.B"),
        ("BLO.S", "BCS.B"),
        ("BNE.S", "BNE.B"),
        ("BEQ.S", "BEQ.B"),
        ("BVC.S", "BVC.B"),
        ("BVS.S", "BVS.B"),
        ("BPL.S", "BPL.B"),
        ("BMI.S", "BMI.B"),
        ("BGE.S", "BGE.B"),
        ("BLT.S", "BLT.B"),
        ("BGT.S", "BGT.B"),
        ("BLE.S", "BLE.B"),
    ] {
        assert_eq!(
            model
                .resolve_selector_choice(&m68000, input)
                .expect("family selector choice"),
            Some(PortableSelectorOutcome::Target(expected.to_string())),
            "selector mismatch for {input}"
        );
    }
    assert_eq!(
        model
            .resolve_selector_choice(&m68020, "TRAPHS")
            .expect("CPU selector choice"),
        Some(PortableSelectorOutcome::Target("TRAPCC".to_string()))
    );
    for cpu in ["m68020", "m68030", "m68040", "m68080"] {
        let pipeline = model
            .resolve_pipeline(cpu, None)
            .expect("later CPU pipeline");
        assert_eq!(
            model
                .resolve_selector_choice(&pipeline, "TRAPLO")
                .expect("inherited CPU alias"),
            Some(PortableSelectorOutcome::Target("TRAPCS".to_string())),
            "selector mismatch for {cpu}"
        );
    }
    assert_eq!(
        model
            .resolve_selector_choice(&m68000, "TRAPHS")
            .expect("older CPU scope must not see later alias"),
        None
    );
    assert_eq!(
        model
            .resolve_selector_choice(&m68000, "BHS.Q")
            .expect("selected diagnostic"),
        Some(PortableSelectorOutcome::Diagnostic(
            m68k_value_programs::DIAG_SELECTOR_UNSUPPORTED_QUALIFIER.to_string()
        ))
    );
    assert_eq!(
        model
            .resolve_selector_choice(&m6502, "BHS")
            .expect("cross-family lookup"),
        None
    );
    assert_eq!(
        model
            .resolve_selector_choice(&m65c02, "DEA")
            .expect("cross-family reusable selector program"),
        Some(PortableSelectorOutcome::Target("DEC".to_string()))
    );
    assert_eq!(
        model
            .resolve_selector_choice(&m6502, "DEA")
            .expect("CPU-scoped alias must not leak to base CPU"),
        None
    );
    assert_eq!(
        model
            .resolve_selector_choice(&m68000, "NOT-A-MNEMONIC")
            .expect("missing selector"),
        None
    );

    let descriptor = |id: &str, target: &str| SelectorProgramDescriptor {
        owner: ScopedOwner::Cpu("m68020".to_string()),
        id: id.to_string(),
        opcode_version: package::SELECTOR_VM_OPCODE_VERSION_V1,
        priority: 0,
        cpu_allow_list: None,
        program: compile_selector_program(
            SelectorProgramMatcher::Exact(vec!["COLLIDE".to_string()]),
            SelectorProgramOutcome::Target(target.to_string()),
        )
        .expect("compile collision selector"),
    };

    let mut duplicate_chunks = build_hierarchy_chunks_from_registry(&{
        let mut registry = ModuleRegistry::new();
        register_motorola68000_family_stack(&mut registry);
        registry
    })
    .expect("duplicate chunks build");
    duplicate_chunks.selector_programs.extend([
        descriptor("collision.one", "same"),
        descriptor("collision.two", "same"),
    ]);
    let duplicate_model =
        HierarchyExecutionModel::from_chunks(duplicate_chunks).expect("duplicate model load");
    let duplicate_pipeline = duplicate_model
        .resolve_pipeline("m68020", None)
        .expect("duplicate pipeline");
    assert!(duplicate_model
        .resolve_selector_choice(&duplicate_pipeline, "COLLIDE")
        .expect_err("duplicate target must fail")
        .to_string()
        .contains("duplicate target"));

    let mut ambiguous_chunks = build_hierarchy_chunks_from_registry(&{
        let mut registry = ModuleRegistry::new();
        register_motorola68000_family_stack(&mut registry);
        registry
    })
    .expect("ambiguous chunks build");
    ambiguous_chunks.selector_programs.extend([
        descriptor("collision.one", "left"),
        descriptor("collision.two", "right"),
    ]);
    let ambiguous_model =
        HierarchyExecutionModel::from_chunks(ambiguous_chunks).expect("ambiguous model load");
    let ambiguous_pipeline = ambiguous_model
        .resolve_pipeline("m68020", None)
        .expect("ambiguous pipeline");
    assert!(ambiguous_model
        .resolve_selector_choice(&ambiguous_pipeline, "COLLIDE")
        .expect_err("ambiguous target must fail")
        .to_string()
        .contains("ambiguous"));
}

#[test]
fn execution_model_returns_none_when_target_has_no_tabl_programs() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.tables.clear();

    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let operands = MOS6502Operands(vec![Operand::Immediate(0x42, Span::default())]);
    let bytes = model
        .encode_instruction("m6502", None, "LDA", &operands)
        .expect("vm encode should resolve");
    assert!(bytes.is_none());
}

#[test]
fn execution_model_uses_package_diag_template_for_missing_vm_program() {
    let registry = mos6502_family_registry();

    let mut chunks =
        build_hierarchy_chunks_from_registry(&registry).expect("hierarchy chunks build");
    chunks.tables.clear();
    chunks.diagnostics = vec![DiagnosticDescriptor {
        code: DIAG_OPTHREAD_MISSING_VM_PROGRAM.to_string(),
        message_template: "no vm program for {mnemonic}".to_string(),
    }];
    let model = HierarchyExecutionModel::from_chunks(chunks).expect("execution model build");
    let span = Span::default();
    let operands = vec![Expr::Immediate(
        Box::new(Expr::Number("66".to_string(), span)),
        span,
    )];
    let ctx = TestAssemblerContext::new();
    let err = model
        .encode_instruction_from_exprs("m6502", None, "LDA", &operands, &ctx)
        .expect_err("missing VM program should produce a resolve error");
    assert_eq!(err.to_string(), "no vm program for LDA");
}

#[test]
fn execution_model_vm_encode_supports_m65816_cpu_tables() {
    let registry = mos6502_family_registry();

    let model = HierarchyExecutionModel::from_registry(&registry).expect("execution model build");
    let operands = MOS6502Operands(vec![Operand::AbsoluteLong(0x001234, Span::default())]);
    let bytes = model
        .encode_instruction("65816", None, "JSL", &operands)
        .expect("vm encode should resolve");
    assert_eq!(bytes, Some(vec![0x22, 0x34, 0x12, 0x00]));
}

#[test]
fn serialized_m68k_scalar_register_programs_execute_for_all_six_profiles() {
    let mut registry = ModuleRegistry::new();
    register_motorola68000_family_stack(&mut registry);
    let chunks = build_hierarchy_chunks_from_registry(&registry).expect("m68k chunks");
    let package_bytes =
        encode_hierarchy_chunks_from_chunks(&chunks).expect("m68k package serialization");
    drop(chunks);
    drop(registry);

    let model = HierarchyExecutionModel::from_package_bytes(&package_bytes)
        .expect("serialized m68k package load");
    let ctx = TestAssemblerContext::new();
    let span = Span::default();
    for cpu in ["m68000", "m68010", "m68020", "m68030", "m68040", "m68080"] {
        for (mnemonic, expected) in [
            ("ILLEGAL", vec![0x4A, 0xFC]),
            ("NOP", vec![0x4E, 0x71]),
            ("RESET", vec![0x4E, 0x70]),
            ("RTE", vec![0x4E, 0x73]),
            ("RTR", vec![0x4E, 0x77]),
            ("RTS", vec![0x4E, 0x75]),
            ("TRAPV", vec![0x4E, 0x76]),
        ] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(cpu, None, mnemonic, &[], &ctx)
                    .expect("serialized fixed instruction execution"),
                Some(expected),
                "{cpu} {mnemonic}"
            );
        }
        let trap_operand = Expr::Immediate(Box::new(Expr::Number("7".to_string(), span)), span);
        assert_eq!(
            model
                .encode_instruction_from_exprs(cpu, None, "TRAP", &[trap_operand], &ctx)
                .expect("serialized TRAP semantic program"),
            Some(vec![0x4E, 0x47]),
            "{cpu} TRAP #7"
        );
        let moveq_operands = [
            Expr::Immediate(Box::new(Expr::Number("-1".to_string(), span)), span),
            Expr::Register("D7".to_string(), span),
        ];
        assert_eq!(
            model
                .encode_instruction_from_exprs(cpu, None, "MOVEQ", &moveq_operands, &ctx)
                .expect("serialized MOVEQ semantic program"),
            Some(vec![0x7E, 0xFF]),
            "{cpu} MOVEQ #-1,D7"
        );
        for (mnemonic, register, expected) in [
            ("SWAP", "D7", vec![0x48, 0x47]),
            ("EXT.W", "D7", vec![0x48, 0x87]),
            ("EXT.L", "D7", vec![0x48, 0xC7]),
            ("UNLK", "A7", vec![0x4E, 0x5F]),
        ] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(
                        cpu,
                        None,
                        mnemonic,
                        &[Expr::Register(register.to_string(), span)],
                        &ctx,
                    )
                    .expect("serialized single-register semantic program"),
                Some(expected),
                "{cpu} {mnemonic} {register}"
            );
        }
        for (left, right, expected) in [
            ("D1", "D2", vec![0xC3, 0x42]),
            ("A1", "A2", vec![0xC3, 0x4A]),
            ("D1", "A2", vec![0xC3, 0x8A]),
            ("A2", "D1", vec![0xC3, 0x8A]),
        ] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(
                        cpu,
                        None,
                        "EXG",
                        &[
                            Expr::Register(left.to_string(), span),
                            Expr::Register(right.to_string(), span),
                        ],
                        &ctx,
                    )
                    .expect("serialized EXG semantic program"),
                Some(expected),
                "{cpu} EXG {left},{right}"
            );
        }
        let stop_operand = Expr::Immediate(Box::new(Expr::Number("9984".to_string(), span)), span);
        assert_eq!(
            model
                .encode_instruction_from_exprs(cpu, None, "STOP", &[stop_operand], &ctx)
                .expect("serialized STOP semantic program"),
            Some(vec![0x4E, 0x72, 0x27, 0x00]),
            "{cpu} STOP #$2700"
        );
        for mnemonic in ["LINK", "LINK.W"] {
            let link_operands = [
                Expr::Register("A6".to_string(), span),
                Expr::Immediate(Box::new(Expr::Number("-8".to_string(), span)), span),
            ];
            assert_eq!(
                model
                    .encode_instruction_from_exprs(cpu, None, mnemonic, &link_operands, &ctx)
                    .expect("serialized LINK semantic program"),
                Some(vec![0x4E, 0x56, 0xFF, 0xF8]),
                "{cpu} {mnemonic} A6,#-8"
            );
        }
        if cpu != "m68000" {
            let bkpt_operand = Expr::Immediate(Box::new(Expr::Number("3".to_string(), span)), span);
            assert_eq!(
                model
                    .encode_instruction_from_exprs(cpu, None, "BKPT", &[bkpt_operand], &ctx)
                    .expect("serialized BKPT semantic program"),
                Some(vec![0x48, 0x4B]),
                "{cpu} BKPT #3"
            );
            let rtd_operand = Expr::Immediate(Box::new(Expr::Number("-8".to_string(), span)), span);
            assert_eq!(
                model
                    .encode_instruction_from_exprs(cpu, None, "RTD", &[rtd_operand], &ctx)
                    .expect("serialized RTD semantic program"),
                Some(vec![0x4E, 0x74, 0xFF, 0xF8]),
                "{cpu} RTD #-8"
            );
        }
        if matches!(cpu, "m68020" | "m68030" | "m68040" | "m68080") {
            let link_long_operands = [
                Expr::Register("A6".to_string(), span),
                Expr::Immediate(Box::new(Expr::Number("-8".to_string(), span)), span),
            ];
            assert_eq!(
                model
                    .encode_instruction_from_exprs(cpu, None, "LINK.L", &link_long_operands, &ctx,)
                    .expect("serialized LINK.L semantic program"),
                Some(vec![0x48, 0x0E, 0xFF, 0xFF, 0xFF, 0xF8]),
                "{cpu} LINK.L A6,#-8"
            );
            assert_eq!(
                model
                    .encode_instruction_from_exprs(
                        cpu,
                        None,
                        "EXTB.L",
                        &[Expr::Register("D2".to_string(), span)],
                        &ctx,
                    )
                    .expect("serialized EXTB.L semantic program"),
                Some(vec![0x49, 0xC2]),
                "{cpu} EXTB.L D2"
            );
        }
        if cpu == "m68020" {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(
                        cpu,
                        None,
                        "RTM",
                        &[Expr::Register("A3".to_string(), span)],
                        &ctx,
                    )
                    .expect("serialized RTM semantic program"),
                Some(vec![0x06, 0xCB]),
                "{cpu} RTM A3"
            );
        }
        for (mnemonic, operands, expected) in [
            (
                "MOVE",
                vec![
                    Expr::Register("USP".to_string(), span),
                    Expr::Register("A1".to_string(), span),
                ],
                vec![0x4E, 0x69],
            ),
            (
                "MOVE",
                vec![
                    Expr::Register("A2".to_string(), span),
                    Expr::Register("USP".to_string(), span),
                ],
                vec![0x4E, 0x62],
            ),
            (
                "MOVE",
                vec![
                    Expr::Register("SR".to_string(), span),
                    Expr::Register("D0".to_string(), span),
                ],
                vec![0x40, 0xC0],
            ),
            (
                "MOVE",
                vec![
                    Expr::Register("D0".to_string(), span),
                    Expr::Register("CCR".to_string(), span),
                ],
                vec![0x44, 0xC0],
            ),
            (
                "MOVE",
                vec![
                    Expr::Register("D0".to_string(), span),
                    Expr::Register("SR".to_string(), span),
                ],
                vec![0x46, 0xC0],
            ),
            (
                "MOVE",
                vec![
                    Expr::Immediate(Box::new(Expr::Number("15".to_string(), span)), span),
                    Expr::Register("CCR".to_string(), span),
                ],
                vec![0x44, 0xFC, 0x00, 0x0F],
            ),
            (
                "MOVE",
                vec![
                    Expr::Immediate(Box::new(Expr::Number("9984".to_string(), span)), span),
                    Expr::Register("SR".to_string(), span),
                ],
                vec![0x46, 0xFC, 0x27, 0x00],
            ),
            (
                "MOVE",
                vec![
                    Expr::Member {
                        base: Box::new(Expr::Number("4660".to_string(), span)),
                        field: "W".to_string(),
                        span,
                    },
                    Expr::Register("CCR".to_string(), span),
                ],
                vec![0x44, 0xF8, 0x12, 0x34],
            ),
            (
                "ANDI",
                vec![
                    Expr::Immediate(Box::new(Expr::Number("31".to_string(), span)), span),
                    Expr::Register("CCR".to_string(), span),
                ],
                vec![0x02, 0x3C, 0x00, 0x1F],
            ),
            (
                "ORI",
                vec![
                    Expr::Immediate(Box::new(Expr::Number("9984".to_string(), span)), span),
                    Expr::Register("SR".to_string(), span),
                ],
                vec![0x00, 0x7C, 0x27, 0x00],
            ),
            (
                "EORI",
                vec![
                    Expr::Immediate(Box::new(Expr::Number("15".to_string(), span)), span),
                    Expr::Register("CCR".to_string(), span),
                ],
                vec![0x0A, 0x3C, 0x00, 0x0F],
            ),
        ] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(cpu, None, mnemonic, operands.as_slice(), &ctx,)
                    .expect("serialized status-register semantic program"),
                Some(expected),
                "{cpu} {mnemonic} status-register form"
            );
        }
        for (mnemonic, operands, expected) in [
            (
                "MOVE.B",
                vec![
                    Expr::Indirect(Box::new(Expr::Register("A0".to_string(), span)), span),
                    Expr::Register("D1".to_string(), span),
                ],
                vec![0x12, 0x10],
            ),
            (
                "MOVE.W",
                vec![
                    Expr::Indirect(Box::new(Expr::Register("A0".to_string(), span)), span),
                    Expr::Register("D1".to_string(), span),
                ],
                vec![0x32, 0x10],
            ),
            (
                "MOVE.L",
                vec![
                    Expr::Indirect(Box::new(Expr::Register("A0".to_string(), span)), span),
                    Expr::Register("D1".to_string(), span),
                ],
                vec![0x22, 0x10],
            ),
            (
                "MOVE.B",
                vec![
                    Expr::Register("D1".to_string(), span),
                    Expr::Indirect(Box::new(Expr::Register("A0".to_string(), span)), span),
                ],
                vec![0x10, 0x81],
            ),
            (
                "MOVE.W",
                vec![
                    Expr::Register("D1".to_string(), span),
                    Expr::Indirect(Box::new(Expr::Register("A0".to_string(), span)), span),
                ],
                vec![0x30, 0x81],
            ),
            (
                "MOVE.L",
                vec![
                    Expr::Register("D1".to_string(), span),
                    Expr::Indirect(Box::new(Expr::Register("A0".to_string(), span)), span),
                ],
                vec![0x20, 0x81],
            ),
            (
                "MOVEA.W",
                vec![
                    Expr::Indirect(Box::new(Expr::Register("A0".to_string(), span)), span),
                    Expr::Register("A1".to_string(), span),
                ],
                vec![0x32, 0x50],
            ),
            (
                "MOVEA.L",
                vec![
                    Expr::Indirect(Box::new(Expr::Register("A0".to_string(), span)), span),
                    Expr::Register("A1".to_string(), span),
                ],
                vec![0x22, 0x50],
            ),
            (
                "LEA",
                vec![
                    Expr::Indirect(Box::new(Expr::Register("A0".to_string(), span)), span),
                    Expr::Register("A1".to_string(), span),
                ],
                vec![0x43, 0xd0],
            ),
        ] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(cpu, None, mnemonic, operands.as_slice(), &ctx)
                    .expect("serialized base-indirect movement program"),
                Some(expected),
                "{cpu} {mnemonic} base-indirect form"
            );
        }
        for (mnemonic, expected) in [
            ("PEA", vec![0x48, 0x50]),
            ("JMP", vec![0x4e, 0xd0]),
            ("JSR", vec![0x4e, 0x90]),
        ] {
            let operand = Expr::Indirect(Box::new(Expr::Register("A0".to_string(), span)), span);
            assert_eq!(
                model
                    .encode_instruction_from_exprs(cpu, None, mnemonic, &[operand], &ctx)
                    .expect("serialized base-indirect control program"),
                Some(expected),
                "{cpu} {mnemonic} (A0)"
            );
        }
        for (op, source_bases, destination_bases) in [
            (
                UnaryOp::Plus,
                [0x1218_u16, 0x3218, 0x2218],
                [0x10c1_u16, 0x30c1, 0x20c1],
            ),
            (
                UnaryOp::Minus,
                [0x1220_u16, 0x3220, 0x2220],
                [0x1101_u16, 0x3101, 0x2101],
            ),
        ] {
            for ((mnemonic, source_expected), destination_expected) in
                ["MOVE.B", "MOVE.W", "MOVE.L"]
                    .into_iter()
                    .zip(source_bases)
                    .zip(destination_bases)
            {
                let updated_indirect = || Expr::Unary {
                    op,
                    expr: Box::new(Expr::Indirect(
                        Box::new(Expr::Register("A0".to_string(), span)),
                        span,
                    )),
                    span,
                };
                assert_eq!(
                    model
                        .encode_instruction_from_exprs(
                            cpu,
                            None,
                            mnemonic,
                            &[updated_indirect(), Expr::Register("D1".to_string(), span),],
                            &ctx,
                        )
                        .expect("serialized update-mode source program"),
                    Some(source_expected.to_be_bytes().to_vec()),
                    "{cpu} {mnemonic} update-mode source"
                );
                assert_eq!(
                    model
                        .encode_instruction_from_exprs(
                            cpu,
                            None,
                            mnemonic,
                            &[Expr::Register("D1".to_string(), span), updated_indirect(),],
                            &ctx,
                        )
                        .expect("serialized update-mode destination program"),
                    Some(destination_expected.to_be_bytes().to_vec()),
                    "{cpu} {mnemonic} update-mode destination"
                );
            }
        }
        let displacement = |value: &str| {
            Expr::Indirect(
                Box::new(Expr::Tuple(
                    vec![
                        Expr::Number(value.to_string(), span),
                        Expr::Register("A0".to_string(), span),
                    ],
                    span,
                )),
                span,
            )
        };
        for ((mnemonic, source_expected), destination_expected) in ["MOVE.B", "MOVE.W", "MOVE.L"]
            .into_iter()
            .zip([0x1228_u16, 0x3228, 0x2228])
            .zip([0x1141_u16, 0x3141, 0x2141])
        {
            for (operands, opcode, label) in [
                (
                    vec![displacement("4"), Expr::Register("D1".to_string(), span)],
                    source_expected,
                    "source",
                ),
                (
                    vec![Expr::Register("D1".to_string(), span), displacement("4")],
                    destination_expected,
                    "destination",
                ),
            ] {
                assert_eq!(
                    model
                        .encode_instruction_from_exprs(
                            cpu,
                            None,
                            mnemonic,
                            operands.as_slice(),
                            &ctx,
                        )
                        .expect("serialized displacement movement program"),
                    Some(opcode.to_be_bytes().into_iter().chain([0, 4]).collect()),
                    "{cpu} {mnemonic} displacement {label}"
                );
            }
        }
        for (mnemonic, expected) in [
            ("MOVEA.W", 0x3268_u16),
            ("MOVEA.L", 0x2268),
            ("LEA", 0x43e8),
        ] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(
                        cpu,
                        None,
                        mnemonic,
                        &[displacement("4"), Expr::Register("A1".to_string(), span),],
                        &ctx,
                    )
                    .expect("serialized displacement address-register program"),
                Some(expected.to_be_bytes().into_iter().chain([0, 4]).collect()),
                "{cpu} {mnemonic} displacement form"
            );
        }
        for (mnemonic, expected) in [("PEA", 0x4868_u16), ("JMP", 0x4ee8), ("JSR", 0x4ea8)] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(cpu, None, mnemonic, &[displacement("4")], &ctx,)
                    .expect("serialized displacement control program"),
                Some(expected.to_be_bytes().into_iter().chain([0, 4]).collect()),
                "{cpu} {mnemonic} displacement form"
            );
        }
        let pc_displacement = |value: &str| {
            Expr::Indirect(
                Box::new(Expr::Tuple(
                    vec![
                        Expr::Number(value.to_string(), span),
                        Expr::Register("PC".to_string(), span),
                    ],
                    span,
                )),
                span,
            )
        };
        for (mnemonic, expected) in [("MOVE.W", 0x343a_u16), ("MOVEA.L", 0x247a), ("LEA", 0x45fa)] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(
                        cpu,
                        None,
                        mnemonic,
                        &[
                            pc_displacement("4"),
                            Expr::Register(
                                if mnemonic == "MOVE.W" { "D2" } else { "A2" }.to_string(),
                                span,
                            ),
                        ],
                        &ctx,
                    )
                    .expect("serialized PC-displacement register program"),
                Some(expected.to_be_bytes().into_iter().chain([0, 4]).collect()),
                "{cpu} {mnemonic} PC displacement"
            );
        }
        for (mnemonic, expected) in [("PEA", 0x487a_u16), ("JMP", 0x4efa), ("JSR", 0x4eba)] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(
                        cpu,
                        None,
                        mnemonic,
                        &[pc_displacement("4")],
                        &ctx,
                    )
                    .expect("serialized PC-displacement control program"),
                Some(expected.to_be_bytes().into_iter().chain([0, 4]).collect()),
                "{cpu} {mnemonic} PC displacement"
            );
        }
        let pc_indexed = |value: &str| {
            Expr::Indirect(
                Box::new(Expr::Tuple(
                    vec![
                        Expr::Number(value.to_string(), span),
                        Expr::Register("PC".to_string(), span),
                        Expr::Member {
                            base: Box::new(Expr::Register("D1".to_string(), span)),
                            field: "W".to_string(),
                            span,
                        },
                    ],
                    span,
                )),
                span,
            )
        };
        for (mnemonic, expected) in [("MOVE.W", 0x343b_u16), ("MOVEA.L", 0x247b), ("LEA", 0x45fb)] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(
                        cpu,
                        None,
                        mnemonic,
                        &[
                            pc_indexed("4"),
                            Expr::Register(
                                if mnemonic == "MOVE.W" { "D2" } else { "A2" }.to_string(),
                                span,
                            ),
                        ],
                        &ctx,
                    )
                    .expect("serialized PC-indexed register program"),
                Some(
                    expected
                        .to_be_bytes()
                        .into_iter()
                        .chain([0x10, 0x04])
                        .collect()
                ),
                "{cpu} {mnemonic} PC indexed"
            );
        }
        for (mnemonic, expected) in [("PEA", 0x487b_u16), ("JMP", 0x4efb), ("JSR", 0x4ebb)] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(cpu, None, mnemonic, &[pc_indexed("4")], &ctx,)
                    .expect("serialized PC-indexed control program"),
                Some(
                    expected
                        .to_be_bytes()
                        .into_iter()
                        .chain([0x10, 0x04])
                        .collect()
                ),
                "{cpu} {mnemonic} PC indexed"
            );
        }
        let err = model
            .encode_instruction_from_exprs(cpu, None, "PEA", &[displacement("32768")], &ctx)
            .expect_err("serialized displacement must enforce signed-word bounds");
        assert!(err.to_string().contains("outside -32768..=32767"), "{err}");
        let indexed = |value: &str, field: &str| {
            Expr::Indirect(
                Box::new(Expr::Tuple(
                    vec![
                        Expr::Number(value.to_string(), span),
                        Expr::Register("A0".to_string(), span),
                        Expr::Member {
                            base: Box::new(Expr::Register("D1".to_string(), span)),
                            field: field.to_string(),
                            span,
                        },
                    ],
                    span,
                )),
                span,
            )
        };
        for ((mnemonic, source_expected), destination_expected) in ["MOVE.B", "MOVE.W", "MOVE.L"]
            .into_iter()
            .zip([0x1430_u16, 0x3430, 0x2430])
            .zip([0x1182_u16, 0x3182, 0x2182])
        {
            for (operands, opcode, label) in [
                (
                    vec![indexed("4", "W"), Expr::Register("D2".to_string(), span)],
                    source_expected,
                    "source",
                ),
                (
                    vec![Expr::Register("D2".to_string(), span), indexed("4", "W")],
                    destination_expected,
                    "destination",
                ),
            ] {
                assert_eq!(
                    model
                        .encode_instruction_from_exprs(
                            cpu,
                            None,
                            mnemonic,
                            operands.as_slice(),
                            &ctx,
                        )
                        .expect("serialized indexed movement program"),
                    Some(
                        opcode
                            .to_be_bytes()
                            .into_iter()
                            .chain([0x10, 0x04])
                            .collect()
                    ),
                    "{cpu} {mnemonic} indexed {label}"
                );
            }
        }
        for (mnemonic, expected) in [
            ("MOVEA.W", 0x3470_u16),
            ("MOVEA.L", 0x2470),
            ("LEA", 0x45f0),
        ] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(
                        cpu,
                        None,
                        mnemonic,
                        &[indexed("4", "W"), Expr::Register("A2".to_string(), span),],
                        &ctx,
                    )
                    .expect("serialized indexed address-register program"),
                Some(
                    expected
                        .to_be_bytes()
                        .into_iter()
                        .chain([0x10, 0x04])
                        .collect()
                ),
                "{cpu} {mnemonic} indexed form"
            );
        }
        for (mnemonic, expected) in [("PEA", 0x4870_u16), ("JMP", 0x4ef0), ("JSR", 0x4eb0)] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(cpu, None, mnemonic, &[indexed("4", "W")], &ctx,)
                    .expect("serialized indexed control program"),
                Some(
                    expected
                        .to_be_bytes()
                        .into_iter()
                        .chain([0x10, 0x04])
                        .collect()
                ),
                "{cpu} {mnemonic} indexed form"
            );
        }
        assert_eq!(
            model
                .encode_instruction_from_exprs(cpu, None, "PEA", &[indexed("4", "L")], &ctx,)
                .expect("nonmatching package-owned member field remains unselected"),
            None
        );
        let err = model
            .encode_instruction_from_exprs(cpu, None, "PEA", &[indexed("128", "W")], &ctx)
            .expect_err("serialized brief index displacement must enforce byte bounds");
        assert!(err.to_string().contains("outside -128..=127"), "{err}");
        let absolute = |value: &str, field: &str| Expr::Member {
            base: Box::new(Expr::Number(value.to_string(), span)),
            field: field.to_string(),
            span,
        };
        for (mnemonic, operands, expected) in [
            (
                "MOVE.W",
                vec![
                    absolute("4660", "W"),
                    Expr::Register("D2".to_string(), span),
                ],
                vec![0x34, 0x38, 0x12, 0x34],
            ),
            (
                "MOVE.W",
                vec![
                    Expr::Register("D2".to_string(), span),
                    absolute("4660", "W"),
                ],
                vec![0x31, 0xc2, 0x12, 0x34],
            ),
            (
                "MOVE.L",
                vec![
                    absolute("305419896", "L"),
                    Expr::Register("D2".to_string(), span),
                ],
                vec![0x24, 0x39, 0x12, 0x34, 0x56, 0x78],
            ),
            (
                "MOVE.L",
                vec![
                    Expr::Register("D2".to_string(), span),
                    absolute("305419896", "L"),
                ],
                vec![0x23, 0xc2, 0x12, 0x34, 0x56, 0x78],
            ),
            (
                "MOVEA.W",
                vec![
                    absolute("4660", "W"),
                    Expr::Register("A2".to_string(), span),
                ],
                vec![0x34, 0x78, 0x12, 0x34],
            ),
            (
                "LEA",
                vec![
                    absolute("305419896", "L"),
                    Expr::Register("A2".to_string(), span),
                ],
                vec![0x45, 0xf9, 0x12, 0x34, 0x56, 0x78],
            ),
            (
                "PEA",
                vec![absolute("4660", "W")],
                vec![0x48, 0x78, 0x12, 0x34],
            ),
            (
                "JSR",
                vec![absolute("305419896", "L")],
                vec![0x4e, 0xb9, 0x12, 0x34, 0x56, 0x78],
            ),
        ] {
            let result =
                model.encode_instruction_from_exprs(cpu, None, mnemonic, operands.as_slice(), &ctx);
            assert_eq!(
                result.expect("serialized absolute EA program"),
                Some(expected),
                "{cpu} {mnemonic} absolute form"
            );
        }
        let sign_extended_word = if matches!(cpu, "m68000" | "m68010") {
            "16744448"
        } else {
            "4294934528"
        };
        assert_eq!(
            model
                .encode_instruction_from_exprs(
                    cpu,
                    None,
                    "MOVE.W",
                    &[
                        absolute(sign_extended_word, "W"),
                        Expr::Register("D0".to_string(), span),
                    ],
                    &ctx,
                )
                .expect("profile-specific sign-extended absolute word"),
            Some(vec![0x30, 0x38, 0x80, 0x00]),
            "{cpu} sign-extended absolute word"
        );
        for (mnemonic, value, expected) in [
            ("MOVE.B", "128", vec![0x14, 0x3c, 0x00, 0x80]),
            ("MOVE.W", "4660", vec![0x34, 0x3c, 0x12, 0x34]),
            (
                "MOVE.L",
                "305419896",
                vec![0x24, 0x3c, 0x12, 0x34, 0x56, 0x78],
            ),
        ] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(
                        cpu,
                        None,
                        mnemonic,
                        &[
                            Expr::Immediate(Box::new(Expr::Number(value.to_string(), span)), span,),
                            Expr::Register("D2".to_string(), span),
                        ],
                        &ctx,
                    )
                    .expect("serialized immediate movement program"),
                Some(expected),
                "{cpu} {mnemonic} immediate form"
            );
        }
        for (mnemonic, source, destination, expected) in [
            ("MOVE.B", "D1", "D2", vec![0x14, 0x01]),
            ("MOVE.W", "A1", "D2", vec![0x34, 0x09]),
            ("MOVE.L", "A1", "D2", vec![0x24, 0x09]),
            ("MOVEA.W", "D1", "A2", vec![0x34, 0x41]),
            ("MOVEA.L", "A1", "A2", vec![0x24, 0x49]),
        ] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(
                        cpu,
                        None,
                        mnemonic,
                        &[
                            Expr::Register(source.to_string(), span),
                            Expr::Register(destination.to_string(), span),
                        ],
                        &ctx,
                    )
                    .expect("serialized register movement program"),
                Some(expected),
                "{cpu} {mnemonic} {source},{destination}"
            );
        }
        for (mnemonic, source, destination, expected) in [
            ("ADD.W", "D1", "D0", vec![0xd0, 0x41]),
            ("SUB.L", "D1", "D0", vec![0x90, 0x81]),
            ("AND.B", "D1", "D2", vec![0xc4, 0x01]),
            ("OR.L", "D1", "D2", vec![0x84, 0x81]),
            ("CMP.W", "D1", "D2", vec![0xb4, 0x41]),
            ("EOR.W", "D1", "D2", vec![0xb3, 0x42]),
        ] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(
                        cpu,
                        None,
                        mnemonic,
                        &[
                            Expr::Register(source.to_string(), span),
                            Expr::Register(destination.to_string(), span),
                        ],
                        &ctx,
                    )
                    .expect("serialized binary register ALU program"),
                Some(expected),
                "{cpu} {mnemonic} {source},{destination}"
            );
        }
        for (mnemonic, value, register, expected) in [
            ("ADD.W", "1", "D0", vec![0xd0, 0x7c, 0x00, 0x01]),
            (
                "OR.L",
                "305419896",
                "D2",
                vec![0x84, 0xbc, 0x12, 0x34, 0x56, 0x78],
            ),
            ("ANDI.B", "18", "D1", vec![0x02, 0x01, 0x00, 0x12]),
            ("SUBI.W", "1", "D3", vec![0x04, 0x43, 0x00, 0x01]),
            (
                "EORI.L",
                "305419896",
                "D1",
                vec![0x0a, 0x81, 0x12, 0x34, 0x56, 0x78],
            ),
            ("CMPI.W", "4660", "D2", vec![0x0c, 0x42, 0x12, 0x34]),
        ] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(
                        cpu,
                        None,
                        mnemonic,
                        &[
                            Expr::Immediate(Box::new(Expr::Number(value.to_string(), span)), span,),
                            Expr::Register(register.to_string(), span),
                        ],
                        &ctx,
                    )
                    .expect("serialized immediate ALU program"),
                Some(expected),
                "{cpu} {mnemonic} #{value},{register}"
            );
        }
        for (mnemonic, register, expected) in [
            ("CLR.W", "D2", vec![0x42, 0x42]),
            ("NEG.B", "D0", vec![0x44, 0x00]),
            ("NOT.L", "D3", vec![0x46, 0x83]),
            ("TST.W", "D4", vec![0x4a, 0x44]),
            ("NEGX.B", "D0", vec![0x40, 0x00]),
            ("NBCD", "D1", vec![0x48, 0x01]),
            ("TAS", "D2", vec![0x4a, 0xc2]),
        ] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(
                        cpu,
                        None,
                        mnemonic,
                        &[Expr::Register(register.to_string(), span)],
                        &ctx,
                    )
                    .expect("serialized unary register program"),
                Some(expected),
                "{cpu} {mnemonic} {register}"
            );
        }
        let updated_indirect = |op: UnaryOp| Expr::Unary {
            op,
            expr: Box::new(Expr::Indirect(
                Box::new(Expr::Register("A0".to_string(), span)),
                span,
            )),
            span,
        };
        for (mnemonic, operands, expected) in [
            (
                "ADD.W",
                vec![
                    Expr::Indirect(Box::new(Expr::Register("A0".to_string(), span)), span),
                    Expr::Register("D1".to_string(), span),
                ],
                vec![0xd2, 0x50],
            ),
            (
                "SUB.L",
                vec![
                    updated_indirect(UnaryOp::Plus),
                    Expr::Register("D1".to_string(), span),
                ],
                vec![0x92, 0x98],
            ),
            (
                "AND.B",
                vec![
                    updated_indirect(UnaryOp::Minus),
                    Expr::Register("D1".to_string(), span),
                ],
                vec![0xc2, 0x20],
            ),
            (
                "OR.W",
                vec![displacement("4"), Expr::Register("D1".to_string(), span)],
                vec![0x82, 0x68, 0x00, 0x04],
            ),
            (
                "CMP.L",
                vec![indexed("4", "W"), Expr::Register("D2".to_string(), span)],
                vec![0xb4, 0xb0, 0x10, 0x04],
            ),
            (
                "ADD.W",
                vec![
                    absolute("4660", "W"),
                    Expr::Register("D1".to_string(), span),
                ],
                vec![0xd2, 0x78, 0x12, 0x34],
            ),
            (
                "SUB.W",
                vec![
                    absolute("1193046", "L"),
                    Expr::Register("D1".to_string(), span),
                ],
                vec![0x92, 0x79, 0x00, 0x12, 0x34, 0x56],
            ),
            (
                "AND.L",
                vec![pc_displacement("4"), Expr::Register("D1".to_string(), span)],
                vec![0xc2, 0xba, 0x00, 0x04],
            ),
            (
                "OR.B",
                vec![pc_indexed("4"), Expr::Register("D2".to_string(), span)],
                vec![0x84, 0x3b, 0x10, 0x04],
            ),
        ] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(cpu, None, mnemonic, &operands, &ctx)
                    .expect("serialized effective-address ALU program"),
                Some(expected),
                "{cpu} {mnemonic} effective-address form"
            );
        }
        for (mnemonic, operands, expected) in [
            (
                "ADD.W",
                vec![
                    Expr::Register("D1".to_string(), span),
                    Expr::Indirect(Box::new(Expr::Register("A0".to_string(), span)), span),
                ],
                vec![0xd3, 0x50],
            ),
            (
                "SUB.L",
                vec![
                    Expr::Register("D1".to_string(), span),
                    updated_indirect(UnaryOp::Plus),
                ],
                vec![0x93, 0x98],
            ),
            (
                "AND.B",
                vec![
                    Expr::Register("D1".to_string(), span),
                    updated_indirect(UnaryOp::Minus),
                ],
                vec![0xc3, 0x20],
            ),
            (
                "OR.W",
                vec![Expr::Register("D1".to_string(), span), displacement("4")],
                vec![0x83, 0x68, 0x00, 0x04],
            ),
            (
                "EOR.L",
                vec![Expr::Register("D2".to_string(), span), indexed("4", "W")],
                vec![0xb5, 0xb0, 0x10, 0x04],
            ),
            (
                "ADD.W",
                vec![
                    Expr::Register("D1".to_string(), span),
                    absolute("4660", "W"),
                ],
                vec![0xd3, 0x78, 0x12, 0x34],
            ),
            (
                "SUB.W",
                vec![
                    Expr::Register("D1".to_string(), span),
                    absolute("1193046", "L"),
                ],
                vec![0x93, 0x79, 0x00, 0x12, 0x34, 0x56],
            ),
        ] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(cpu, None, mnemonic, &operands, &ctx)
                    .expect("serialized data-register-to-effective-address ALU program"),
                Some(expected),
                "{cpu} {mnemonic} data-register-to-effective-address form"
            );
        }
        for (mnemonic, operand, expected) in [
            (
                "NEGX.B",
                Expr::Indirect(Box::new(Expr::Register("A0".to_string(), span)), span),
                vec![0x40, 0x10],
            ),
            ("CLR.W", updated_indirect(UnaryOp::Plus), vec![0x42, 0x58]),
            ("NEG.L", updated_indirect(UnaryOp::Minus), vec![0x44, 0xa0]),
            ("NOT.B", displacement("4"), vec![0x46, 0x28, 0x00, 0x04]),
            (
                "CLR.B",
                Expr::Indirect(
                    Box::new(Expr::Tuple(
                        vec![
                            Expr::Number("31".to_string(), span),
                            Expr::Identifier("a0".to_string(), span),
                        ],
                        span,
                    )),
                    span,
                ),
                vec![0x42, 0x28, 0x00, 0x1f],
            ),
            ("TST.W", indexed("4", "W"), vec![0x4a, 0x70, 0x10, 0x04]),
            ("NBCD", absolute("4660", "W"), vec![0x48, 0x38, 0x12, 0x34]),
            (
                "TAS",
                absolute("1193046", "L"),
                vec![0x4a, 0xf9, 0x00, 0x12, 0x34, 0x56],
            ),
        ] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(cpu, None, mnemonic, &[operand], &ctx)
                    .expect("serialized unary effective-address program"),
                Some(expected),
                "{cpu} {mnemonic} unary effective-address form"
            );
        }
        for (mnemonic, expected) in [
            ("ASR.W", vec![0xe2, 0x62]),
            ("ASL.B", vec![0xe3, 0x22]),
            ("LSR.B", vec![0xe2, 0x2a]),
            ("LSL.L", vec![0xe3, 0xaa]),
            ("ROXR.L", vec![0xe2, 0xb2]),
            ("ROXL.W", vec![0xe3, 0x72]),
            ("ROR.W", vec![0xe2, 0x7a]),
            ("ROL.B", vec![0xe3, 0x3a]),
        ] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(
                        cpu,
                        None,
                        mnemonic,
                        &[
                            Expr::Register("D1".to_string(), span),
                            Expr::Register("D2".to_string(), span),
                        ],
                        &ctx,
                    )
                    .expect("serialized register-count shift program"),
                Some(expected),
                "{cpu} {mnemonic} D1,D2"
            );
        }
        for (mnemonic, count, expected) in [
            ("ASR.W", "8", vec![0xe0, 0x42]),
            ("ASL.B", "3", vec![0xe7, 0x02]),
            ("LSR.B", "8", vec![0xe0, 0x0a]),
            ("LSL.L", "3", vec![0xe7, 0x8a]),
            ("ROXR.L", "8", vec![0xe0, 0x92]),
            ("ROXL.W", "3", vec![0xe7, 0x52]),
            ("ROR.W", "8", vec![0xe0, 0x5a]),
            ("ROL.B", "3", vec![0xe7, 0x1a]),
        ] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(
                        cpu,
                        None,
                        mnemonic,
                        &[
                            Expr::Immediate(Box::new(Expr::Number(count.to_string(), span)), span,),
                            Expr::Register("D2".to_string(), span),
                        ],
                        &ctx,
                    )
                    .expect("serialized immediate-count shift program"),
                Some(expected),
                "{cpu} {mnemonic} #{count},D2"
            );
        }
        for (mnemonic, count, destination, expected) in [
            (
                "ADDQ.B",
                "8",
                Expr::Register("D2".to_string(), span),
                vec![0x50, 0x02],
            ),
            (
                "SUBQ.W",
                "3",
                Expr::Register("A1".to_string(), span),
                vec![0x57, 0x49],
            ),
            (
                "ADDQ.L",
                "3",
                Expr::Indirect(Box::new(Expr::Register("A0".to_string(), span)), span),
                vec![0x56, 0x90],
            ),
            (
                "SUBQ.B",
                "8",
                updated_indirect(UnaryOp::Plus),
                vec![0x51, 0x18],
            ),
            (
                "ADDQ.W",
                "1",
                updated_indirect(UnaryOp::Minus),
                vec![0x52, 0x60],
            ),
            (
                "SUBQ.L",
                "2",
                displacement("4"),
                vec![0x55, 0xa8, 0x00, 0x04],
            ),
            (
                "ADDQ.B",
                "3",
                indexed("4", "W"),
                vec![0x56, 0x30, 0x10, 0x04],
            ),
            (
                "SUBQ.W",
                "8",
                absolute("4660", "W"),
                vec![0x51, 0x78, 0x12, 0x34],
            ),
            (
                "ADDQ.L",
                "1",
                absolute("1193046", "L"),
                vec![0x52, 0xb9, 0x00, 0x12, 0x34, 0x56],
            ),
        ] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(
                        cpu,
                        None,
                        mnemonic,
                        &[
                            Expr::Immediate(Box::new(Expr::Number(count.to_string(), span)), span,),
                            destination,
                        ],
                        &ctx,
                    )
                    .expect("serialized quick arithmetic program"),
                Some(expected),
                "{cpu} {mnemonic} #{count},<ea>"
            );
        }
        for (mnemonic, operand, expected) in [
            (
                "ASR",
                Expr::Indirect(Box::new(Expr::Register("A0".to_string(), span)), span),
                vec![0xe0, 0xd0],
            ),
            ("ASL.W", updated_indirect(UnaryOp::Plus), vec![0xe1, 0xd8]),
            ("LSR", updated_indirect(UnaryOp::Minus), vec![0xe2, 0xe0]),
            ("LSL.W", displacement("4"), vec![0xe3, 0xe8, 0x00, 0x04]),
            ("ROXR", indexed("4", "W"), vec![0xe4, 0xf0, 0x10, 0x04]),
            (
                "ROXL.W",
                absolute("4660", "W"),
                vec![0xe5, 0xf8, 0x12, 0x34],
            ),
            (
                "ROR",
                absolute("1193046", "L"),
                vec![0xe6, 0xf9, 0x00, 0x12, 0x34, 0x56],
            ),
            (
                "ROL.W",
                Expr::Indirect(Box::new(Expr::Register("A1".to_string(), span)), span),
                vec![0xe7, 0xd1],
            ),
        ] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(cpu, None, mnemonic, &[operand], &ctx)
                    .expect("serialized memory shift program"),
                Some(expected),
                "{cpu} {mnemonic} memory form"
            );
        }
        for (mnemonic, operands, expected) in [
            (
                "BTST",
                vec![
                    Expr::Register("D1".to_string(), span),
                    Expr::Register("D2".to_string(), span),
                ],
                vec![0x03, 0x02],
            ),
            (
                "BCHG",
                vec![
                    Expr::Register("D1".to_string(), span),
                    Expr::Indirect(Box::new(Expr::Register("A0".to_string(), span)), span),
                ],
                vec![0x03, 0x50],
            ),
            (
                "BCLR",
                vec![
                    Expr::Register("D1".to_string(), span),
                    updated_indirect(UnaryOp::Plus),
                ],
                vec![0x03, 0x98],
            ),
            (
                "BSET",
                vec![
                    Expr::Register("D1".to_string(), span),
                    updated_indirect(UnaryOp::Minus),
                ],
                vec![0x03, 0xe0],
            ),
            (
                "BTST",
                vec![Expr::Register("D1".to_string(), span), displacement("4")],
                vec![0x03, 0x28, 0x00, 0x04],
            ),
            (
                "BCHG",
                vec![Expr::Register("D2".to_string(), span), indexed("4", "W")],
                vec![0x05, 0x70, 0x10, 0x04],
            ),
            (
                "BCLR",
                vec![
                    Expr::Register("D1".to_string(), span),
                    absolute("4660", "W"),
                ],
                vec![0x03, 0xb8, 0x12, 0x34],
            ),
            (
                "BSET",
                vec![
                    Expr::Register("D1".to_string(), span),
                    absolute("1193046", "L"),
                ],
                vec![0x03, 0xf9, 0x00, 0x12, 0x34, 0x56],
            ),
            (
                "BTST",
                vec![Expr::Register("D1".to_string(), span), pc_displacement("4")],
                vec![0x03, 0x3a, 0x00, 0x04],
            ),
            (
                "BTST",
                vec![Expr::Register("D2".to_string(), span), pc_indexed("4")],
                vec![0x05, 0x3b, 0x10, 0x04],
            ),
        ] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(cpu, None, mnemonic, &operands, &ctx)
                    .expect("serialized dynamic bit program"),
                Some(expected),
                "{cpu} {mnemonic} dynamic-bit form"
            );
        }
        let immediate =
            |value: &str| Expr::Immediate(Box::new(Expr::Number(value.to_string(), span)), span);
        for (mnemonic, operands, expected) in [
            (
                "BTST",
                vec![immediate("3"), Expr::Register("D2".to_string(), span)],
                vec![0x08, 0x02, 0x00, 0x03],
            ),
            (
                "BCHG",
                vec![
                    immediate("4"),
                    Expr::Indirect(Box::new(Expr::Register("A0".to_string(), span)), span),
                ],
                vec![0x08, 0x50, 0x00, 0x04],
            ),
            (
                "BCLR",
                vec![immediate("5"), updated_indirect(UnaryOp::Plus)],
                vec![0x08, 0x98, 0x00, 0x05],
            ),
            (
                "BSET",
                vec![immediate("6"), updated_indirect(UnaryOp::Minus)],
                vec![0x08, 0xe0, 0x00, 0x06],
            ),
            (
                "BTST",
                vec![immediate("7"), displacement("4")],
                vec![0x08, 0x28, 0x00, 0x07, 0x00, 0x04],
            ),
            (
                "BCHG",
                vec![immediate("8"), indexed("4", "W")],
                vec![0x08, 0x70, 0x00, 0x08, 0x10, 0x04],
            ),
            (
                "BCLR",
                vec![immediate("9"), absolute("4660", "W")],
                vec![0x08, 0xb8, 0x00, 0x09, 0x12, 0x34],
            ),
            (
                "BSET",
                vec![immediate("10"), absolute("1193046", "L")],
                vec![0x08, 0xf9, 0x00, 0x0a, 0x00, 0x12, 0x34, 0x56],
            ),
            (
                "BTST",
                vec![immediate("11"), pc_displacement("4")],
                vec![0x08, 0x3a, 0x00, 0x0b, 0x00, 0x04],
            ),
            (
                "BTST",
                vec![immediate("12"), pc_indexed("4")],
                vec![0x08, 0x3b, 0x00, 0x0c, 0x10, 0x04],
            ),
        ] {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(cpu, None, mnemonic, &operands, &ctx)
                    .expect("serialized static bit program"),
                Some(expected),
                "{cpu} {mnemonic} static-bit form"
            );
        }
        assert_eq!(
            model
                .encode_instruction_from_exprs(
                    cpu,
                    None,
                    "PEA",
                    &[Expr::Indirect(
                        Box::new(Expr::Register("D0".to_string(), span)),
                        span,
                    )],
                    &ctx,
                )
                .expect("wrong register class remains unselected"),
            None,
            "{cpu} PEA must reject an indirect non-address register"
        );
        if cpu != "m68000" {
            assert_eq!(
                model
                    .encode_instruction_from_exprs(
                        cpu,
                        None,
                        "MOVE",
                        &[
                            Expr::Register("CCR".to_string(), span),
                            Expr::Register("D0".to_string(), span),
                        ],
                        &ctx,
                    )
                    .expect("serialized MOVE CCR,D0 semantic program"),
                Some(vec![0x42, 0xC0]),
                "{cpu} MOVE CCR,D0"
            );
            for (operands, expected) in [
                (
                    vec![
                        Expr::Register("SFC".to_string(), span),
                        Expr::Register("D0".to_string(), span),
                    ],
                    vec![0x4E, 0x7A, 0x00, 0x00],
                ),
                (
                    vec![
                        Expr::Register("D1".to_string(), span),
                        Expr::Register("DFC".to_string(), span),
                    ],
                    vec![0x4E, 0x7B, 0x10, 0x01],
                ),
                (
                    vec![
                        Expr::Register("VBR".to_string(), span),
                        Expr::Register("A2".to_string(), span),
                    ],
                    vec![0x4E, 0x7A, 0xA8, 0x01],
                ),
            ] {
                assert_eq!(
                    model
                        .encode_instruction_from_exprs(
                            cpu,
                            None,
                            "MOVEC",
                            operands.as_slice(),
                            &ctx,
                        )
                        .expect("serialized MOVEC semantic program"),
                    Some(expected),
                    "{cpu} MOVEC"
                );
            }
            for (mnemonic, operands, expected) in [
                (
                    "MOVE",
                    vec![
                        Expr::Register("CCR".to_string(), span),
                        Expr::Member {
                            base: Box::new(Expr::Number("4660".to_string(), span)),
                            field: "W".to_string(),
                            span,
                        },
                    ],
                    vec![0x42, 0xF8, 0x12, 0x34],
                ),
                (
                    "MOVES.W",
                    vec![
                        Expr::Register("D0".to_string(), span),
                        Expr::Indirect(Box::new(Expr::Register("A0".to_string(), span)), span),
                    ],
                    vec![0x0E, 0x50, 0x08, 0x00],
                ),
                (
                    "MOVES.L",
                    vec![
                        Expr::Indirect(Box::new(Expr::Register("A1".to_string(), span)), span),
                        Expr::Register("A2".to_string(), span),
                    ],
                    vec![0x0E, 0x91, 0xA0, 0x00],
                ),
            ] {
                assert_eq!(
                    model
                        .encode_instruction_from_exprs(
                            cpu,
                            None,
                            mnemonic,
                            operands.as_slice(),
                            &ctx,
                        )
                        .expect("serialized 68010 structural semantic program"),
                    Some(expected),
                    "{cpu} {mnemonic}"
                );
            }
        }
        assert_eq!(
            model
                .encode_instruction_from_exprs(
                    cpu,
                    None,
                    "MOVE",
                    &[
                        Expr::Member {
                            base: Box::new(Expr::Number("4660".to_string(), span)),
                            field: "L".to_string(),
                            span,
                        },
                        Expr::Register("CCR".to_string(), span),
                    ],
                    &ctx,
                )
                .expect("nonmatching structural member source must remain unselected"),
            None,
            "{cpu} package selector must not reinterpret a long member as word"
        );
    }

    assert_eq!(
        model
            .encode_instruction_from_exprs(
                "m68020",
                None,
                "NOP",
                &[Expr::Number("1".to_string(), Span::default())],
                &ctx,
            )
            .expect("unsupported operand shape should not invoke a family fallback"),
        None
    );
    for (cpu, mnemonic, operands) in [
        (
            "m68000",
            "BKPT",
            vec![Expr::Immediate(
                Box::new(Expr::Number("3".to_string(), span)),
                span,
            )],
        ),
        (
            "m68000",
            "MOVEC",
            vec![
                Expr::Register("SFC".to_string(), span),
                Expr::Register("D0".to_string(), span),
            ],
        ),
        (
            "m68000",
            "MOVES.W",
            vec![
                Expr::Register("D0".to_string(), span),
                Expr::Indirect(Box::new(Expr::Register("A0".to_string(), span)), span),
            ],
        ),
    ] {
        assert_eq!(
            model
                .encode_instruction_from_exprs(cpu, None, mnemonic, operands.as_slice(), &ctx)
                .expect("CPU-scoped package form must remain absent"),
            None,
            "{cpu} must not inherit {mnemonic} outside its package scope"
        );
    }

    let rtm_err = model
        .encode_instruction_from_exprs(
            "m68030",
            None,
            "RTM",
            &[Expr::Register("A3".to_string(), span)],
            &ctx,
        )
        .expect_err("m68030 RTM must preserve the live family legality diagnostic");
    assert_eq!(rtm_err.to_string(), "RTM is only supported on m68020");

    let baseline_link_long = model
        .encode_instruction_from_exprs(
            "m68010",
            None,
            "LINK.L",
            &[
                Expr::Register("A6".to_string(), span),
                Expr::Immediate(Box::new(Expr::Number("-8".to_string(), span)), span),
            ],
            &ctx,
        )
        .expect_err("baseline LINK.L must fail closed through its package diagnostic");
    assert!(
        baseline_link_long
            .to_string()
            .contains("LINK does not support .L size"),
        "unexpected baseline LINK.L diagnostic: {baseline_link_long}"
    );

    for cpu in ["m68000", "m68010", "m68020", "m68030", "m68040", "m68080"] {
        let trap_out_of_range =
            Expr::Immediate(Box::new(Expr::Number("16".to_string(), span)), span);
        let err = model
            .encode_instruction_from_exprs(cpu, None, "TRAP", &[trap_out_of_range], &ctx)
            .expect_err("serialized TRAP range must fail closed");
        assert!(
            err.to_string()
                .contains("TRAP vector 16 out of range (0-15)"),
            "{cpu}: {err}"
        );

        let moveq_out_of_range = [
            Expr::Immediate(Box::new(Expr::Number("128".to_string(), span)), span),
            Expr::Register("D0".to_string(), span),
        ];
        let err = model
            .encode_instruction_from_exprs(cpu, None, "MOVEQ", &moveq_out_of_range, &ctx)
            .expect_err("serialized MOVEQ range must fail closed");
        assert!(
            err.to_string()
                .contains("MOVEQ immediate value 128 out of signed 8-bit range"),
            "{cpu}: {err}"
        );

        let stop_out_of_range =
            Expr::Immediate(Box::new(Expr::Number("65536".to_string(), span)), span);
        let err = model
            .encode_instruction_from_exprs(cpu, None, "STOP", &[stop_out_of_range], &ctx)
            .expect_err("serialized STOP range must fail closed");
        assert!(
            err.to_string()
                .contains("STOP immediate value 65536 out of 16-bit range"),
            "{cpu}: {err}"
        );

        let link_out_of_range = [
            Expr::Register("A6".to_string(), span),
            Expr::Immediate(Box::new(Expr::Number("32768".to_string(), span)), span),
        ];
        let err = model
            .encode_instruction_from_exprs(cpu, None, "LINK", &link_out_of_range, &ctx)
            .expect_err("serialized LINK range must fail closed");
        assert!(
            err.to_string()
                .contains("LINK displacement 32768 out of 16-bit signed range"),
            "{cpu}: {err}"
        );
        if cpu != "m68000" {
            let bkpt_out_of_range =
                Expr::Immediate(Box::new(Expr::Number("8".to_string(), span)), span);
            let err = model
                .encode_instruction_from_exprs(cpu, None, "BKPT", &[bkpt_out_of_range], &ctx)
                .expect_err("serialized BKPT range must fail closed");
            assert!(err.to_string().contains("BKPT vector out of range (0-7)"));

            let rtd_out_of_range =
                Expr::Immediate(Box::new(Expr::Number("32768".to_string(), span)), span);
            let err = model
                .encode_instruction_from_exprs(cpu, None, "RTD", &[rtd_out_of_range], &ctx)
                .expect_err("serialized RTD range must fail closed");
            assert!(err
                .to_string()
                .contains("RTD displacement out of 16-bit signed range"));
        }
        if matches!(cpu, "m68020" | "m68030" | "m68040" | "m68080") {
            let link_long_out_of_range = [
                Expr::Register("A6".to_string(), span),
                Expr::Immediate(Box::new(Expr::Number("4294967296".to_string(), span)), span),
            ];
            let err = model
                .encode_instruction_from_exprs(cpu, None, "LINK.L", &link_long_out_of_range, &ctx)
                .expect_err("serialized LINK.L range must fail closed");
            assert!(err
                .to_string()
                .contains("LINK.L displacement 4294967296 out of 32-bit range"));
        }
    }
}

#[test]
fn serialized_m68k_only_mos65x02_only_and_combined_packages_are_order_independent() {
    let mut family_models = HashMap::new();
    for (family, register_stack) in BUILTIN_FAMILY_STACKS {
        let mut registry = ModuleRegistry::new();
        register_stack(&mut registry);
        let bytes = build_hierarchy_package_from_registry(&registry).expect("build family package");
        assert!(
            bytes.len() <= FAMILY_RUNTIME_PACKAGE_MAX_BYTES,
            "{} package is {} bytes and exceeds the family budget of {FAMILY_RUNTIME_PACKAGE_MAX_BYTES}",
            family.as_str(),
            bytes.len()
        );
        let chunks = package::decode_hierarchy_chunks(&bytes).expect("decode family package");
        assert_eq!(chunks.families.len(), 1);
        assert_eq!(chunks.families[0].id, family.as_str());
        let model = HierarchyExecutionModel::from_chunks(chunks).expect("load family package");
        for cpu in registry.cpu_ids() {
            assert!(model.resolve_pipeline(cpu.as_str(), None).is_ok());
        }
        eprintln!(
            "PACKAGE_SIZE_REPORT family={} bytes={}",
            family.as_str(),
            bytes.len()
        );
        family_models.insert(family.as_str(), model);
    }

    let mut combined_mos_first = ModuleRegistry::new();
    register_mos6502_family_stack(&mut combined_mos_first);
    register_motorola68000_family_stack(&mut combined_mos_first);
    let combined_mos_first_bytes = build_hierarchy_package_from_registry(&combined_mos_first)
        .expect("build MOS-first combined package");
    drop(combined_mos_first);

    let mut combined_m68k_first = ModuleRegistry::new();
    register_motorola68000_family_stack(&mut combined_m68k_first);
    register_mos6502_family_stack(&mut combined_m68k_first);
    let combined_m68k_first_bytes = build_hierarchy_package_from_registry(&combined_m68k_first)
        .expect("build m68k-first combined package");
    drop(combined_m68k_first);

    let mut all_family_registry = ModuleRegistry::new();
    for (_, register_stack) in BUILTIN_FAMILY_STACKS {
        register_stack(&mut all_family_registry);
    }
    let all_family_bytes = build_hierarchy_package_from_registry(&all_family_registry)
        .expect("build unmodified all-family package");

    assert_eq!(
        combined_mos_first_bytes, combined_m68k_first_bytes,
        "combined package bytes must not depend on registry insertion order"
    );
    eprintln!(
        "PACKAGE_SIZE_REPORT combined={} all_family={}",
        combined_mos_first_bytes.len(),
        all_family_bytes.len()
    );
    let all_family_model = HierarchyExecutionModel::from_package_bytes(&all_family_bytes)
        .expect("load combined artifact for all families");
    for cpu in all_family_registry.cpu_ids() {
        assert!(all_family_model
            .resolve_pipeline(cpu.as_str(), None)
            .is_ok());
    }

    let m68k_model = &family_models[families::m68k::module::FAMILY_ID.as_str()];
    let mos_model = &family_models[families::mos6502::module::FAMILY_ID.as_str()];
    let combined_model = HierarchyExecutionModel::from_package_bytes(&combined_mos_first_bytes)
        .expect("load combined package after registry destruction");
    let ctx = TestAssemblerContext::new();
    let span = Span::default();
    let immediate = Expr::Immediate(Box::new(Expr::Number("66".to_string(), span)), span);

    assert_eq!(
        m68k_model
            .encode_instruction_from_exprs("m68000", None, "NOP", &[], &ctx)
            .expect("m68k-only package NOP"),
        Some(vec![0x4E, 0x71])
    );
    assert!(m68k_model.resolve_pipeline("m6502", None).is_err());
    assert_eq!(
        mos_model
            .encode_instruction_from_exprs(
                "m6502",
                None,
                "LDA",
                std::slice::from_ref(&immediate),
                &ctx,
            )
            .expect("MOS-only package LDA"),
        Some(vec![0xA9, 0x42])
    );
    assert!(mos_model.resolve_pipeline("m68000", None).is_err());
    assert_eq!(
        combined_model
            .encode_instruction_from_exprs("m68020", None, "NOP", &[], &ctx)
            .expect("combined package m68k NOP"),
        Some(vec![0x4E, 0x71])
    );
    assert_eq!(
        combined_model
            .encode_instruction_from_exprs("65c02", None, "LDA", &[immediate], &ctx)
            .expect("combined package 65C02 LDA"),
        Some(vec![0xA9, 0x42])
    );
}

#[test]
fn serialized_m68k_package_selects_bare_symbol_absolute_long_lea() {
    let mut registry = ModuleRegistry::new();
    register_motorola68000_family_stack(&mut registry);
    let package_bytes =
        build_hierarchy_package_from_registry(&registry).expect("build unmodified m68k package");
    drop(registry);

    let model = HierarchyExecutionModel::from_package_bytes(&package_bytes)
        .expect("load serialized m68k package");
    let mut ctx = TestAssemblerContext::new();
    ctx.values.insert("dos_name".to_string(), 0x1234);
    let span = Span::default();
    let operands = [
        Expr::Identifier("dos_name".to_string(), span),
        Expr::Register("A1".to_string(), span),
    ];

    for cpu in ["m68000", "68000"] {
        let encoded = model
            .encode_instruction_from_exprs(cpu, None, "LEA", &operands, &ctx)
            .expect("select bare-symbol LEA from serialized package")
            .expect("serialized package must contain a bare-symbol LEA candidate");
        assert_eq!(encoded, [0x43, 0xF9, 0x00, 0x00, 0x12, 0x34]);
    }

    let mut forward_ctx = TestAssemblerContext::new();
    forward_ctx.pass = 1;
    let deferred = model
        .encode_instruction_from_exprs("m68000", None, "LEA", &operands, &forward_ctx)
        .expect("defer forward bare-symbol LEA from serialized package")
        .expect("serialized package must retain the forward-symbol LEA candidate");
    assert_eq!(deferred, [0x43, 0xF9, 0x00, 0x00, 0x00, 0x00]);
}

#[test]
fn serialized_m68k_state_program_matches_all_six_cpu_profiles() {
    let mut registry = ModuleRegistry::new();
    register_motorola68000_family_stack(&mut registry);
    let chunks = build_hierarchy_chunks_from_registry(&registry).expect("m68k chunks");
    assert_eq!(chunks.state_programs.len(), 1);
    let package_bytes =
        encode_hierarchy_chunks_from_chunks(&chunks).expect("m68k package serialization");
    drop(chunks);
    drop(registry);

    let model = HierarchyExecutionModel::from_package_bytes(&package_bytes)
        .expect("serialized m68k package load");
    for (cpu, expected_fpu, expected_apollo) in [
        ("m68000", 0, 0),
        ("m68010", 0, 0),
        ("m68020", 0, 0),
        ("m68030", 0, 0),
        ("m68040", 0, 0),
        ("m68080", 4, 1),
    ] {
        let resolved = model.resolve_pipeline(cpu, None).expect("m68k pipeline");
        let state = model
            .initial_package_state(&resolved, m68k_value_programs::STATE_RUNTIME, cpu)
            .expect("serialized initial state");
        assert_eq!(state.get(m68k_state::FPU_TARGET_KEY), Some(&expected_fpu));
        assert_eq!(state.get(m68k_state::APOLLO_MODE_KEY), Some(&0));
        assert_eq!(
            state.get(m68k_state::CPU_IS_68080_KEY),
            Some(&expected_apollo)
        );
    }
}

#[test]
fn serialized_m68k_state_program_owns_transitions_legality_and_reset() {
    let mut registry = ModuleRegistry::new();
    register_motorola68000_family_stack(&mut registry);
    let package_bytes = build_hierarchy_package_from_registry(&registry).expect("m68k package");
    drop(registry);
    let model = HierarchyExecutionModel::from_package_bytes(&package_bytes)
        .expect("serialized m68k package load");

    for (cpu, target, value) in [
        ("m68020", "68881", 1),
        ("m68020", "68882", 2),
        ("m68030", "68881", 1),
        ("m68030", "68882", 2),
        ("m68040", "68040", 3),
        ("m68080", "68080", 4),
    ] {
        let resolved = model.resolve_pipeline(cpu, None).expect("m68k pipeline");
        let mut state = model
            .initial_package_state(&resolved, m68k_value_programs::STATE_RUNTIME, cpu)
            .expect("initial state");
        assert_eq!(
            model
                .apply_package_state_directive(
                    &resolved,
                    m68k_value_programs::STATE_RUNTIME,
                    cpu,
                    "FPU",
                    &[target.to_string()],
                    &mut state,
                )
                .expect("legal FPU transition"),
            PortableStateDirectiveOutcome::Applied
        );
        assert_eq!(state.get(m68k_state::FPU_TARGET_KEY), Some(&value));
        assert_eq!(
            model
                .package_capability_allowed(
                    &resolved,
                    m68k_value_programs::STATE_RUNTIME,
                    cpu,
                    "fpu",
                    &state,
                )
                .expect("FPU capability"),
            Some(true)
        );
        let reset = model
            .initial_package_state(&resolved, m68k_value_programs::STATE_RUNTIME, cpu)
            .expect("reset state");
        assert_eq!(
            reset.get(m68k_state::FPU_TARGET_KEY),
            Some(&if cpu == "m68080" { 4 } else { 0 })
        );
    }

    for (cpu, target) in [
        ("m68000", "68881"),
        ("m68010", "68882"),
        ("m68020", "68040"),
        ("m68030", "68080"),
        ("m68040", "68881"),
        ("m68080", "68040"),
    ] {
        let resolved = model.resolve_pipeline(cpu, None).expect("m68k pipeline");
        let mut state = model
            .initial_package_state(&resolved, m68k_value_programs::STATE_RUNTIME, cpu)
            .expect("initial state");
        let before = state.clone();
        assert!(matches!(
            model.apply_package_state_directive(
                &resolved,
                m68k_value_programs::STATE_RUNTIME,
                cpu,
                "fpu",
                &[target.to_string()],
                &mut state,
            ),
            Err(StateVmError::IllegalCombination { .. })
        ));
        assert_eq!(state, before, "failed transition must be transactional");
    }

    for cpu in ["m68000", "m68010", "m68020", "m68030", "m68040", "m68080"] {
        let resolved = model.resolve_pipeline(cpu, None).expect("m68k pipeline");
        for (target, value) in [
            ("none", 0),
            ("68881", 1),
            ("68882", 2),
            ("68040", 3),
            ("68080", 4),
        ] {
            let legal = target == "none"
                || matches!(
                    (cpu, target),
                    ("m68020" | "m68030", "68881" | "68882")
                        | ("m68040", "68040")
                        | ("m68080", "68080")
                );
            let mut state = model
                .initial_package_state(&resolved, m68k_value_programs::STATE_RUNTIME, cpu)
                .expect("initial state");
            let before = state.clone();
            let result = model.apply_package_state_directive(
                &resolved,
                m68k_value_programs::STATE_RUNTIME,
                cpu,
                "fpu",
                &[target.to_string()],
                &mut state,
            );
            if legal {
                assert_eq!(result, Ok(PortableStateDirectiveOutcome::Applied));
                assert_eq!(state.get(m68k_state::FPU_TARGET_KEY), Some(&value));
            } else {
                assert!(matches!(
                    result,
                    Err(StateVmError::IllegalCombination { .. })
                ));
                assert_eq!(state, before, "failed transition must be transactional");
            }
        }
    }

    for cpu in ["m68000", "m68010", "m68020", "m68030", "m68040"] {
        let resolved = model.resolve_pipeline(cpu, None).expect("m68k pipeline");
        let mut state = model
            .initial_package_state(&resolved, m68k_value_programs::STATE_RUNTIME, cpu)
            .expect("initial state");
        let before = state.clone();
        for argument in ["on", "1", "off", "0"] {
            assert!(matches!(
                model.apply_package_state_directive(
                    &resolved,
                    m68k_value_programs::STATE_RUNTIME,
                    cpu,
                    "apollo",
                    &[argument.to_string()],
                    &mut state,
                ),
                Err(StateVmError::IllegalCombination { .. })
            ));
            assert_eq!(
                state, before,
                "illegal Apollo transition must be transactional"
            );
        }
        assert_eq!(
            model
                .package_capability_allowed(
                    &resolved,
                    m68k_value_programs::STATE_RUNTIME,
                    cpu,
                    "apollo",
                    &state,
                )
                .expect("Apollo capability"),
            Some(false)
        );
    }

    let resolved = model
        .resolve_pipeline("m68080", None)
        .expect("m68080 pipeline");
    let mut state = model
        .initial_package_state(&resolved, m68k_value_programs::STATE_RUNTIME, "m68080")
        .expect("m68080 initial state");
    for argument in ["on", "1", "off", "0"] {
        model
            .apply_package_state_directive(
                &resolved,
                m68k_value_programs::STATE_RUNTIME,
                "m68080",
                "apollo",
                &[argument.to_string()],
                &mut state,
            )
            .expect("legal Apollo transition");
    }
    assert_eq!(
        model
            .apply_package_state_directive(
                &resolved,
                m68k_value_programs::STATE_RUNTIME,
                "m68080",
                "unknown",
                &["on".to_string()],
                &mut state,
            )
            .expect("unknown directive"),
        PortableStateDirectiveOutcome::NotHandled
    );
    assert!(matches!(
        model.apply_package_state_directive(
            &resolved,
            m68k_value_programs::STATE_RUNTIME,
            "m68080",
            "fpu",
            &[],
            &mut state,
        ),
        Err(StateVmError::InvalidOperandCount { .. })
    ));
    assert!(matches!(
        model.apply_package_state_directive(
            &resolved,
            m68k_value_programs::STATE_RUNTIME,
            "m68080",
            "fpu",
            &["bad".to_string()],
            &mut state,
        ),
        Err(StateVmError::InvalidArgument { .. })
    ));
}

#[test]
fn serialized_current_fp_register_fields_and_retired_banked_forms() {
    let mut registry = ModuleRegistry::new();
    register_motorola68000_family_stack(&mut registry);
    let bytes = build_hierarchy_package_from_registry(&registry).expect("m68k hierarchy package");
    let chunks = package::decode_hierarchy_chunks(&bytes).expect("decode m68k hierarchy package");
    let banked_rejections = chunks
        .selectors
        .iter()
        .filter(|selector| {
            (matches!(&selector.owner, ScopedOwner::Cpu(cpu) if cpu == "m68020")
                || selector.owner == ScopedOwner::Family("motorola68000".to_string()))
                && selector.mnemonic.eq_ignore_ascii_case("FMUL.W")
        })
        .collect::<Vec<_>>();
    assert!(
        banked_rejections
            .iter()
            .any(|selector| selector.shape_key.contains("direct_register_direct")),
        "serialized m68020 FMUL.W selectors: {banked_rejections:?}"
    );
    drop(chunks);
    drop(registry);

    let model = HierarchyExecutionModel::from_package_bytes(&bytes)
        .expect("reload serialized m68k hierarchy package");
    let mut ctx = TestAssemblerContext::new();
    ctx.cpu_flags.insert("m68k.fpu_target".to_string(), 4);
    let operands = [
        Expr::Identifier("E4".to_string(), Span::default()),
        Expr::Identifier("FP3".to_string(), Span::default()),
        Expr::Identifier("E5".to_string(), Span::default()),
    ];
    let current =
        ["FP8", "FP16", "FP24"].map(|name| Expr::Register(name.to_string(), Span::default()));
    assert_eq!(
        model
            .encode_instruction_from_exprs("m68080", None, "FMUL", &current, &ctx)
            .expect("execute serialized current bank fields"),
        Some(vec![0xfc, 0xc8, 0x08, 0xeb])
    );
    assert!(model
        .encode_instruction_from_exprs("m68080", None, "FMUL.W", &operands, &ctx)
        .is_err());
    ctx.cpu_flags.insert("m68k.fpu_target".to_string(), 1);
    let error = model
        .encode_instruction_from_exprs("m68020", None, "FMUL.W", &operands, &ctx)
        .expect_err("older profile must reject serialized banked-register form");
    assert!(error.to_string().contains("m68080"), "{error}");
}

#[test]
fn serialized_state_program_primitive_is_cross_family() {
    let registry = mos6502_family_registry();
    let mut chunks = build_hierarchy_chunks_from_registry(&registry).expect("6502 chunks");
    chunks.state_programs.push(package::StateProgramDescriptor {
        owner: ScopedOwner::Family("mos6502".to_string()),
        id: "portable-test".to_string(),
        opcode_version: package::STATE_VM_OPCODE_VERSION_V1,
        program: package::compile_state_program(&package::StateProgramSpec {
            profiles: vec!["m6502".to_string(), "m65c02".to_string()],
            keys: vec![package::StateKeySpec {
                id: "portable.mode".to_string(),
                default: 0,
                overrides: vec![],
            }],
            directives: vec![package::StateDirectiveSpec {
                id: "portable".to_string(),
                shape: package::StateDirectiveShape::Named,
                options: vec![package::StateOptionSpec {
                    names: vec![],
                    scalar_atoms: false,
                    rules: vec![package::StateDirectiveRuleSpec {
                        names: vec!["on".to_string()],
                        scalar: None,
                        allowed_profiles: vec!["m6502".to_string(), "m65c02".to_string()],
                        require: None,
                        writes: vec![(
                            "portable.mode".to_string(),
                            package::StateWriteValue::Constant(1),
                        )],
                    }],
                }],
            }],
            actions: vec![],
            capabilities: vec![package::StateCapabilitySpec {
                id: "portable".to_string(),
                key: "portable.mode".to_string(),
                rules: vec![package::StateCapabilityRuleSpec {
                    allowed_profiles: vec!["m6502".to_string(), "m65c02".to_string()],
                    allowed_values: vec![1],
                }],
            }],
        })
        .expect("compile cross-family state program"),
    });
    let bytes = encode_hierarchy_chunks_from_chunks(&chunks).expect("serialize 6502 state package");
    drop(chunks);
    drop(registry);
    let model = HierarchyExecutionModel::from_package_bytes(&bytes).expect("load state package");

    for (cpu, profile) in [("m6502", "m6502"), ("65c02", "m65c02")] {
        let resolved = model.resolve_pipeline(cpu, None).expect("6502 pipeline");
        let mut state = model
            .initial_package_state(&resolved, "portable-test", profile)
            .expect("portable initial state");
        model
            .apply_package_state_directive(
                &resolved,
                "portable-test",
                profile,
                "portable",
                &["on".to_string()],
                &mut state,
            )
            .expect("portable state transition");
        assert_eq!(
            model
                .package_capability_allowed(
                    &resolved,
                    "portable-test",
                    profile,
                    "portable",
                    &state,
                )
                .expect("portable capability"),
            Some(true)
        );
    }
}

#[test]
fn absolute_fixup_provenance_preserves_missing_targets_in_mixed_steps() {
    use package::{
        compile_fixup_program, EncodingEndian, FixupBase, FixupEncodingStep, FixupRange,
        PortableRelocationKind, UnresolvedValuePolicy,
    };
    let step = |input, relocation| FixupEncodingStep {
        input,
        width: 4,
        endian: EncodingEndian::Big,
        base: FixupBase::Value,
        range: FixupRange::Unsigned,
        unresolved: UnresolvedValuePolicy::Reject,
        relocation,
        transform: None,
    };
    let program = compile_fixup_program(&[
        step(0, PortableRelocationKind::Absolute),
        step(1, PortableRelocationKind::Absolute),
        step(2, PortableRelocationKind::None),
    ])
    .unwrap();
    let input = |target| PortableFixupInput {
        value: PortableDeferredValue::Resolved(12),
        target_reference: true,
        relocation_target: target,
        relocation_addend: None,
    };
    let result = crate::fixup_vm::execute_fixup_program(
        &program,
        &[input(Some("target".to_string())), input(None), input(None)],
        PortableFixupContext { position: 0 },
    )
    .unwrap();
    assert_eq!(result.fixups.len(), 1);
    assert_eq!(result.unrepresented_absolute_inputs, [1, 2]);
    assert_eq!(result.bytes.len(), 12);
}

#[test]
fn exvm_current_byte_extraction_covers_complete_expression() {
    for source in [
        ">$1200 + $34",
        "<$1200 + $34",
        "1 ? >$1200 + $34 : <$1234",
        "<1 | 2",
        "< <$1234",
    ] {
        let (tokens, end_span) = tokenize_core_expr_tokens(source, 1);
        let expected =
            opcore::parser::Parser::parse_expr_from_tokens(tokens, end_span, None).unwrap();
        let actual = parse_exvm_current(source).unwrap();
        assert_eq!(format!("{actual:?}"), format!("{expected:?}"), "{source}");
    }
}

#[test]
fn serialized_semantic_dispatch_rejects_wrong_program_kinds_before_execution() {
    let mut registry = ModuleRegistry::new();
    register_motorola68000_family_stack(&mut registry);
    let mut chunks = build_hierarchy_chunks_from_registry(&registry).unwrap();
    chunks.semantic_programs = vec![
        SemanticProgramDescriptor {
            owner: ScopedOwner::Family("motorola68000".to_string()),
            id: "empty.fixed".to_string(),
            kind: SemanticProgramKind::Fixed,
            program: compile_fixed_semantic_program(&[]),
        },
        SemanticProgramDescriptor {
            owner: ScopedOwner::Family("motorola68000".to_string()),
            id: "empty.encoding".to_string(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[]).unwrap(),
        },
    ];
    let bytes = encode_hierarchy_chunks_from_chunks(&chunks).unwrap();
    let model = HierarchyExecutionModel::from_package_bytes(&bytes).unwrap();
    let hierarchy = model.resolve_pipeline("m68020", None).unwrap();
    assert_eq!(
        model
            .execute_semantic_program(&hierarchy, "empty.fixed", &[])
            .unwrap(),
        Vec::<u8>::new()
    );
    assert_eq!(
        model
            .execute_encoding_program(&hierarchy, "empty.encoding", &[])
            .unwrap(),
        Vec::<u8>::new()
    );
    for error in [
        model
            .execute_encoding_program(&hierarchy, "empty.fixed", &[])
            .unwrap_err(),
        model
            .execute_semantic_program(&hierarchy, "empty.encoding", &[])
            .unwrap_err(),
        model
            .execute_structured_encoding_program(&hierarchy, "empty.fixed", &[])
            .unwrap_err(),
        model
            .execute_fixup_program(
                &hierarchy,
                "empty.fixed",
                &[],
                PortableFixupContext { position: 0 },
            )
            .unwrap_err(),
        model
            .execute_branch_program(
                &hierarchy,
                "empty.fixed",
                &[],
                &[],
                PortableBranchRequest::default(),
                PortableBranchContext { position: 0 },
            )
            .unwrap_err(),
    ] {
        assert!(matches!(error, RuntimeBridgeError::Resolve(_)), "{error}");
    }
}

#[test]
fn execution_model_scalar_projection_defers_unavailable_arithmetic_but_keeps_strict_errors() {
    let model = HierarchyExecutionModel::from_registry(&mos6502_and_motorola68000_registry())
        .expect("execution model build");
    let span = Span::default();
    let division = Expr::Binary {
        op: BinaryOp::Divide,
        left: Box::new(Expr::Number("1048576".into(), span)),
        right: Box::new(Expr::Identifier("divisor".into(), span)),
        span,
    };
    let operands = [
        Expr::Immediate(Box::new(division), span),
        Expr::Indirect(
            Box::new(Expr::Tuple(
                vec![
                    Expr::Number("0".into(), span),
                    Expr::Register("a0".into(), span),
                ],
                span,
            )),
            span,
        ),
    ];
    let encode = |ctx: &TestAssemblerContext| {
        model.encode_instruction_from_exprs("m68020", None, "CMPI.L", &operands, ctx)
    };
    let mut ctx = TestAssemblerContext::new();
    ctx.pass = 1;
    assert_eq!(
        encode(&ctx).unwrap(),
        Some(vec![0x0c, 0xa8, 0, 0, 0, 0, 0, 0])
    );
    ctx.pass = 2;
    assert!(encode(&ctx).is_err(), "strict missing divisor must fail");
    ctx.values.insert("divisor".into(), 256);
    assert_eq!(
        encode(&ctx).unwrap(),
        Some(vec![0x0c, 0xa8, 0, 0, 0x10, 0, 0, 0])
    );
    ctx.values.insert("divisor".into(), 0);
    assert!(encode(&ctx).is_err(), "strict zero divisor must fail");
    ctx.pass = 1;
    ctx.finalized.insert("divisor".into(), true);
    assert!(
        encode(&ctx).is_err(),
        "available zero divisor must fail during sizing"
    );
}
