use super::codec::{decode_cpex_chunk, encode_cpex_chunk};
use super::*;
use proptest::prelude::*;

fn sample_cpex() -> Vec<CpuExecutionProperties> {
    sample_cpus()
        .into_iter()
        .map(|cpu| CpuExecutionProperties {
            cpu_id: cpu.id,
            word_size_bytes: if cpu.family_id == "intel8080" { 3 } else { 2 },
            max_program_address: if cpu.family_id == "intel8080" {
                0x01ff_ffff
            } else {
                0xffff
            },
            data_little_endian: cpu.family_id == "mos6502",
        })
        .collect()
}

fn legacy_sample_chunks() -> HierarchyChunks {
    decode_hierarchy_chunks(
        &encode_hierarchy_chunks(
            &sample_families(),
            &sample_cpus(),
            &sample_dialects(),
            &sample_registers(),
            &sample_forms(),
            &sample_tables(),
        )
        .expect("encode legacy sample package"),
    )
    .expect("decode legacy sample package")
}

#[test]
fn cpex_v2_round_trips_and_legacy_absence_remains_distinct() {
    let mut chunks = legacy_sample_chunks();
    assert_eq!(chunks.cpu_execution_properties, None);
    let mut properties = sample_cpex();
    properties[0].cpu_id.make_ascii_uppercase();
    properties[1].max_program_address = 0;
    chunks.cpu_execution_properties = Some(properties);

    let encoded = encode_hierarchy_chunks_from_chunks(&chunks).expect("encode CPEX package");
    let decoded = decode_hierarchy_chunks(&encoded).expect("decode CPEX package");
    let properties = decoded.cpu_execution_properties.expect("CPEX present");
    assert_eq!(properties.len(), 3);
    assert!(properties.iter().any(|property| {
        property.cpu_id == "z80"
            && property.word_size_bytes == 3
            && property.max_program_address == 0x01ff_ffff
            && !property.data_little_endian
    }));
    assert!(properties
        .iter()
        .any(|property| property.cpu_id == "8085" && property.max_program_address == 0));
}

#[test]
fn cpex_rejects_missing_alias_duplicate_and_zero_word_properties() {
    let mut chunks = legacy_sample_chunks();
    chunks.cpu_execution_properties = Some(sample_cpex()[..2].to_vec());
    assert!(encode_hierarchy_chunks_from_chunks(&chunks).is_err());

    let mut properties = sample_cpex();
    properties[1].cpu_id = properties[0].cpu_id.to_ascii_uppercase();
    chunks.cpu_execution_properties = Some(properties);
    assert!(encode_hierarchy_chunks_from_chunks(&chunks).is_err());

    let mut properties = sample_cpex();
    properties[0].cpu_id = "6502-alias".to_string();
    chunks.cpu_execution_properties = Some(properties);
    assert!(encode_hierarchy_chunks_from_chunks(&chunks).is_err());

    let mut properties = sample_cpex();
    properties[0].word_size_bytes = 0;
    chunks.cpu_execution_properties = Some(properties);
    assert!(encode_hierarchy_chunks_from_chunks(&chunks).is_err());
}

#[test]
fn cpex_accepts_direct_alias_and_rejects_alias_chains() {
    let mut direct = legacy_sample_chunks();
    direct.cpus.push(CpuDescriptor {
        id: "z80-alias".to_string(),
        family_id: "intel8080".to_string(),
        default_dialect: None,
        canonical_cpu_id: Some("Z80".to_string()),
    });
    direct.cpu_execution_properties = Some(sample_cpex());
    assert!(encode_hierarchy_chunks_from_chunks(&direct).is_ok());

    direct.cpus.push(CpuDescriptor {
        id: "z80-chain".to_string(),
        family_id: "intel8080".to_string(),
        default_dialect: None,
        canonical_cpu_id: Some("z80-alias".to_string()),
    });
    assert!(encode_hierarchy_chunks_from_chunks(&direct).is_err());
}

#[test]
fn cpex_decoder_rejects_v1_reserved_absurd_count_invalid_order_and_trailing_bytes() {
    let payload = encode_cpex_chunk(&sample_cpex()).expect("encode CPEX payload");
    let mut malformed = payload.clone();
    malformed[0..2].copy_from_slice(&1u16.to_le_bytes());
    assert!(decode_cpex_chunk(&malformed).is_err());
    malformed = payload.clone();
    malformed[2..4].copy_from_slice(&1u16.to_le_bytes());
    assert!(decode_cpex_chunk(&malformed).is_err());
    malformed = payload.clone();
    malformed[4..8].copy_from_slice(&u32::MAX.to_le_bytes());
    assert!(decode_cpex_chunk(&malformed).is_err());
    malformed = payload.clone();
    let first_cpu_id_len = u32::from_le_bytes(malformed[8..12].try_into().unwrap()) as usize;
    let first_order_offset = 12 + first_cpu_id_len + 8;
    malformed[first_order_offset..first_order_offset + 4].copy_from_slice(&2u32.to_le_bytes());
    assert!(decode_cpex_chunk(&malformed).is_err());
    malformed = payload;
    malformed.push(0);
    assert!(decode_cpex_chunk(&malformed).is_err());
}

fn sample_families() -> Vec<FamilyDescriptor> {
    vec![
        FamilyDescriptor {
            id: "mos6502".to_string(),
            canonical_dialect: "mos".to_string(),
        },
        FamilyDescriptor {
            id: "intel8080".to_string(),
            canonical_dialect: "intel".to_string(),
        },
    ]
}

fn sample_cpus() -> Vec<CpuDescriptor> {
    vec![
        CpuDescriptor {
            id: "z80".to_string(),
            family_id: "intel8080".to_string(),
            default_dialect: Some("zilog".to_string()),
            canonical_cpu_id: None,
        },
        CpuDescriptor {
            id: "8085".to_string(),
            family_id: "intel8080".to_string(),
            default_dialect: Some("intel".to_string()),
            canonical_cpu_id: None,
        },
        CpuDescriptor {
            id: "6502".to_string(),
            family_id: "mos6502".to_string(),
            default_dialect: Some("mos".to_string()),
            canonical_cpu_id: None,
        },
    ]
}

fn sample_dialects() -> Vec<DialectDescriptor> {
    vec![
        DialectDescriptor {
            id: "mos".to_string(),
            family_id: "mos6502".to_string(),
            cpu_allow_list: None,
        },
        DialectDescriptor {
            id: "intel".to_string(),
            family_id: "intel8080".to_string(),
            cpu_allow_list: None,
        },
        DialectDescriptor {
            id: "zilog".to_string(),
            family_id: "intel8080".to_string(),
            cpu_allow_list: Some(vec!["z80".to_string(), "Z80".to_string()]),
        },
    ]
}

fn sample_registers() -> Vec<ScopedRegisterDescriptor> {
    vec![
        ScopedRegisterDescriptor {
            owner: ScopedOwner::Family("intel8080".to_string()),
            id: "A".to_string(),
        },
        ScopedRegisterDescriptor {
            owner: ScopedOwner::Family("intel8080".to_string()),
            id: "HL".to_string(),
        },
        ScopedRegisterDescriptor {
            owner: ScopedOwner::Cpu("z80".to_string()),
            id: "IX".to_string(),
        },
        ScopedRegisterDescriptor {
            owner: ScopedOwner::Cpu("z80".to_string()),
            id: "ix".to_string(),
        },
    ]
}

fn sample_forms() -> Vec<ScopedFormDescriptor> {
    vec![
        ScopedFormDescriptor {
            owner: ScopedOwner::Family("intel8080".to_string()),
            mnemonic: "mov".to_string(),
        },
        ScopedFormDescriptor {
            owner: ScopedOwner::Family("intel8080".to_string()),
            mnemonic: "MOV".to_string(),
        },
        ScopedFormDescriptor {
            owner: ScopedOwner::Cpu("z80".to_string()),
            mnemonic: "djnz".to_string(),
        },
        ScopedFormDescriptor {
            owner: ScopedOwner::Dialect("zilog".to_string()),
            mnemonic: "ld".to_string(),
        },
    ]
}

fn sample_tables() -> Vec<VmProgramDescriptor> {
    vec![
        VmProgramDescriptor {
            owner: ScopedOwner::Cpu("m6502".to_string()),
            mnemonic: "lda".to_string(),
            mode_key: "immediate".to_string(),
            program: vec![0x01, 0xA9, 0x02, 0x00, 0xFF],
        },
        VmProgramDescriptor {
            owner: ScopedOwner::Cpu("m6502".to_string()),
            mnemonic: "LDA".to_string(),
            mode_key: "Immediate".to_string(),
            program: vec![0x01, 0xA9, 0x02, 0x00, 0xFF],
        },
    ]
}

fn sample_selectors() -> Vec<ModeSelectorDescriptor> {
    vec![
        ModeSelectorDescriptor {
            owner: ScopedOwner::Cpu("m6502".to_string()),
            mnemonic: "lda".to_string(),
            shape_key: "imm".to_string(),
            mode_key: "immediate".to_string(),
            operand_plan: "expr".to_string(),
            priority: 1,
            unstable_widen: false,
            width_rank: 0,
        },
        ModeSelectorDescriptor {
            owner: ScopedOwner::Dialect("w65c02".to_string()),
            mnemonic: "lda".to_string(),
            shape_key: "zp_indexed".to_string(),
            mode_key: "zero_page_x".to_string(),
            operand_plan: "expr,indexed_x".to_string(),
            priority: 7,
            unstable_widen: true,
            width_rank: 2,
        },
    ]
}

fn assert_scoped_schema_round_trip<T>(
    entries: &[T],
    encode: impl Fn(&[T]) -> Result<Vec<u8>, OpcpuCodecError>,
    decode: impl Fn(&[u8]) -> Result<Vec<T>, OpcpuCodecError>,
) where
    T: Clone + std::fmt::Debug + PartialEq + Eq,
{
    let bytes = encode(entries).expect("encode should succeed");
    let decoded = decode(&bytes).expect("decode should succeed");
    assert_eq!(decoded, entries);
    let reencoded = encode(&decoded).expect("re-encode should succeed");
    assert_eq!(reencoded, bytes);
}

fn sample_metadata() -> PackageMetaDescriptor {
    PackageMetaDescriptor {
        package_id: "opforge.test".to_string(),
        package_version: "9.9.9".to_string(),
        capability_flags: 0xA5A5_5A5A,
    }
}

fn sample_strings() -> Vec<String> {
    vec![
        "mos6502".to_string(),
        "".to_string(),
        "intel8080".to_string(),
    ]
}

fn sample_diagnostics() -> Vec<DiagnosticDescriptor> {
    vec![
        DiagnosticDescriptor {
            code: "pkg001".to_string(),
            message_template: "first diagnostic".to_string(),
        },
        DiagnosticDescriptor {
            code: "pkg002".to_string(),
            message_template: "second diagnostic with {placeholder}".to_string(),
        },
    ]
}

fn sample_cpus_with_optional_default() -> Vec<CpuDescriptor> {
    let mut cpus = sample_cpus();
    cpus.push(CpuDescriptor {
        id: "6510".to_string(),
        family_id: "mos6502".to_string(),
        default_dialect: None,
        canonical_cpu_id: None,
    });
    cpus
}

#[test]
fn simple_chunk_schema_round_trip_fams() {
    assert_scoped_schema_round_trip(&sample_families(), encode_fams_chunk, decode_fams_chunk);
}

#[test]
fn simple_chunk_schema_round_trip_meta() {
    let metadata = sample_metadata();
    let bytes = encode_meta_chunk(&metadata).expect("encode should succeed");
    let decoded = decode_meta_chunk(&bytes).expect("decode should succeed");
    assert_eq!(decoded, metadata);
    let reencoded = encode_meta_chunk(&decoded).expect("re-encode should succeed");
    assert_eq!(reencoded, bytes);
}

#[test]
fn simple_chunk_schema_round_trip_strs() {
    assert_scoped_schema_round_trip(&sample_strings(), encode_strs_chunk, decode_strs_chunk);
}

#[test]
fn simple_chunk_schema_round_trip_diag() {
    assert_scoped_schema_round_trip(&sample_diagnostics(), encode_diag_chunk, decode_diag_chunk);
}

#[test]
fn simple_chunk_schema_round_trip_cpus() {
    assert_scoped_schema_round_trip(
        &sample_cpus_with_optional_default(),
        encode_cpus_chunk,
        decode_cpus_chunk,
    );
}

#[test]
fn simple_chunk_schema_round_trip_cpu_canonical_alias() {
    let entries = vec![CpuDescriptor {
        id: "6502".to_string(),
        family_id: "mos6502".to_string(),
        default_dialect: Some("mos".to_string()),
        canonical_cpu_id: Some("m6502".to_string()),
    }];
    assert_scoped_schema_round_trip(&entries, encode_cpus_chunk, decode_cpus_chunk);
}

#[test]
fn simple_chunk_schema_round_trip_dial() {
    assert_scoped_schema_round_trip(&sample_dialects(), encode_dial_chunk, decode_dial_chunk);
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

fn sample_token_policies() -> Vec<TokenPolicyDescriptor> {
    vec![
        token_policy_for_test(
            ScopedOwner::Family("MOS6502".to_string()),
            TokenCaseRule::AsciiLower,
            token_identifier_class::ASCII_ALPHA | token_identifier_class::UNDERSCORE,
            token_identifier_class::ASCII_ALPHA
                | token_identifier_class::ASCII_DIGIT
                | token_identifier_class::UNDERSCORE,
            ")(,+-",
        ),
        token_policy_for_test(
            ScopedOwner::Family("mos6502".to_string()),
            TokenCaseRule::AsciiLower,
            token_identifier_class::ASCII_ALPHA | token_identifier_class::UNDERSCORE,
            token_identifier_class::ASCII_ALPHA
                | token_identifier_class::ASCII_DIGIT
                | token_identifier_class::UNDERSCORE,
            "-+(),",
        ),
        token_policy_for_test(
            ScopedOwner::Cpu("z80".to_string()),
            TokenCaseRule::Preserve,
            token_identifier_class::ASCII_ALPHA,
            token_identifier_class::ASCII_ALPHA | token_identifier_class::ASCII_DIGIT,
            "[]()",
        ),
    ]
}

fn tokenizer_vm_program_for_test(owner: ScopedOwner) -> TokenizerVmProgramDescriptor {
    TokenizerVmProgramDescriptor {
        owner,
        opcode_version: TOKENIZER_VM_OPCODE_VERSION_V1,
        start_state: 0,
        state_entry_offsets: vec![0],
        stream: TokenizerVmStreamDescriptor::default(),
        limits: TokenizerVmLimits {
            max_steps_per_line: 2048,
            max_tokens_per_line: 256,
            max_lexeme_bytes: 256,
            max_errors_per_line: 16,
        },
        diagnostics: TokenizerVmDiagnosticMap {
            invalid_char: DIAG_TOKENIZER_INVALID_CHAR.to_string(),
            unterminated_string: DIAG_TOKENIZER_UNTERMINATED_STRING.to_string(),
            step_limit_exceeded: DIAG_TOKENIZER_STEP_LIMIT_EXCEEDED.to_string(),
            token_limit_exceeded: DIAG_TOKENIZER_TOKEN_LIMIT_EXCEEDED.to_string(),
            lexeme_limit_exceeded: DIAG_TOKENIZER_LEXEME_LIMIT_EXCEEDED.to_string(),
            error_limit_exceeded: DIAG_TOKENIZER_ERROR_LIMIT_EXCEEDED.to_string(),
        },
        program: vec![TokenizerVmOpcode::End as u8],
    }
}

fn sample_tokenizer_vm_programs() -> Vec<TokenizerVmProgramDescriptor> {
    vec![
        tokenizer_vm_program_for_test(ScopedOwner::Family("MOS6502".to_string())),
        tokenizer_vm_program_for_test(ScopedOwner::Family("mos6502".to_string())),
        tokenizer_vm_program_for_test(ScopedOwner::Cpu("z80".to_string())),
    ]
}

fn parser_contract_for_test(owner: ScopedOwner) -> ParserContractDescriptor {
    ParserContractDescriptor {
        owner,
        grammar_id: PARSER_GRAMMAR_ID_LINE_V1.to_string(),
        ast_schema_id: PARSER_AST_SCHEMA_ID_LINE_V1.to_string(),
        opcode_version: PARSER_VM_OPCODE_VERSION_V1,
        max_ast_nodes_per_line: 256,
        diagnostics: ParserDiagnosticMap {
            unexpected_token: DIAG_PARSER_UNEXPECTED_TOKEN.to_string(),
            expected_expression: DIAG_PARSER_EXPECTED_EXPRESSION.to_string(),
            expected_operand: DIAG_PARSER_EXPECTED_OPERAND.to_string(),
            invalid_statement: DIAG_PARSER_INVALID_STATEMENT.to_string(),
        },
    }
}

fn sample_parser_contracts() -> Vec<ParserContractDescriptor> {
    vec![
        parser_contract_for_test(ScopedOwner::Family("MOS6502".to_string())),
        parser_contract_for_test(ScopedOwner::Family("mos6502".to_string())),
        parser_contract_for_test(ScopedOwner::Cpu("z80".to_string())),
    ]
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

fn sample_parser_vm_programs() -> Vec<ParserVmProgramDescriptor> {
    vec![
        parser_vm_program_for_test(ScopedOwner::Family("MOS6502".to_string())),
        parser_vm_program_for_test(ScopedOwner::Family("mos6502".to_string())),
        parser_vm_program_for_test(ScopedOwner::Cpu("z80".to_string())),
    ]
}

#[test]
fn parser_vm_opcode_byte_round_trip_is_stable() {
    let opcodes = [
        (0x00, ParserVmOpcode::End),
        (0x01, ParserVmOpcode::Jump),
        (0x02, ParserVmOpcode::JumpIfTrue),
        (0x03, ParserVmOpcode::JumpIfFalse),
        (0x04, ParserVmOpcode::Checkpoint),
        (0x05, ParserVmOpcode::Rollback),
        (0x06, ParserVmOpcode::Commit),
        (0x10, ParserVmOpcode::PeekKind),
        (0x11, ParserVmOpcode::PeekIdentifier),
        (0x12, ParserVmOpcode::PeekOperator),
        (0x13, ParserVmOpcode::IsEol),
        (0x14, ParserVmOpcode::PeekAssignmentOperator),
        (0x15, ParserVmOpcode::PeekStarOrg),
        (0x20, ParserVmOpcode::Advance),
        (0x21, ParserVmOpcode::ConsumeKind),
        (0x22, ParserVmOpcode::ConsumeOperator),
        (0x30, ParserVmOpcode::LoadIdentifier),
        (0x31, ParserVmOpcode::LoadSpan),
        (0x32, ParserVmOpcode::LoadTokenText),
        (0x33, ParserVmOpcode::LoadInlineText),
        (0x40, ParserVmOpcode::ParseOptionalLeadingLabel),
        (0x41, ParserVmOpcode::ScanTopLevelCommaBoundaries),
        (0x42, ParserVmOpcode::RequireNoTrailingTokens),
        (0x50, ParserVmOpcode::ParseOperandExprRange),
        (0x60, ParserVmOpcode::BeginStatement),
        (0x61, ParserVmOpcode::SetLabel),
        (0x62, ParserVmOpcode::SetMnemonic),
        (0x63, ParserVmOpcode::PushOperand),
        (0x64, ParserVmOpcode::FinishLine),
        (0x65, ParserVmOpcode::SetDotMnemonic),
        (0x66, ParserVmOpcode::FinishAssignment),
        (0x70, ParserVmOpcode::EmitDiag),
        (0x71, ParserVmOpcode::EmitDiagIfNoResult),
        (0x72, ParserVmOpcode::Fail),
    ];

    for (byte, opcode) in opcodes {
        assert_eq!(ParserVmOpcode::from_u8(byte), Some(opcode));
        assert_eq!(opcode as u8, byte);
    }
    assert_eq!(ParserVmOpcode::from_u8(0x07), None);
    assert_eq!(ParserVmOpcode::from_u8(0x43), None);
    assert_eq!(ParserVmOpcode::from_u8(0x80), None);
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

fn sample_expr_contracts() -> Vec<ExprContractDescriptor> {
    vec![
        expr_contract_for_test(ScopedOwner::Family("MOS6502".to_string())),
        expr_contract_for_test(ScopedOwner::Family("mos6502".to_string())),
        expr_contract_for_test(ScopedOwner::Cpu("z80".to_string())),
    ]
}

fn expr_parser_contract_for_test(owner: ScopedOwner) -> ExprParserContractDescriptor {
    ExprParserContractDescriptor {
        owner,
        opcode_version: EXVM_OPCODE_VERSION,
        diagnostics: ExprParserDiagnosticMap {
            invalid_expression_program: DIAG_PARSER_INVALID_STATEMENT.to_string(),
        },
    }
}

fn sample_expr_parser_contracts() -> Vec<ExprParserContractDescriptor> {
    vec![
        expr_parser_contract_for_test(ScopedOwner::Family("MOS6502".to_string())),
        expr_parser_contract_for_test(ScopedOwner::Family("mos6502".to_string())),
        expr_parser_contract_for_test(ScopedOwner::Cpu("z80".to_string())),
    ]
}

#[test]
fn encode_decode_round_trip_is_deterministic() {
    let bytes = encode_hierarchy_chunks(
        &sample_families(),
        &sample_cpus(),
        &sample_dialects(),
        &sample_registers(),
        &sample_forms(),
        &sample_tables(),
    )
    .expect("encode should succeed");
    let decoded = decode_hierarchy_chunks(&bytes).expect("decode should succeed");
    let reencoded = encode_hierarchy_chunks(
        &decoded.families,
        &decoded.cpus,
        &decoded.dialects,
        &decoded.registers,
        &decoded.forms,
        &decoded.tables,
    )
    .expect("re-encode should succeed");
    assert_eq!(bytes, reencoded);
}

#[test]
fn load_hierarchy_package_validates_and_resolves() {
    let bytes = encode_hierarchy_chunks(
        &sample_families(),
        &sample_cpus(),
        &sample_dialects(),
        &sample_registers(),
        &sample_forms(),
        &sample_tables(),
    )
    .expect("encode should succeed");
    let package = load_hierarchy_package(&bytes).expect("load should succeed");

    let resolved_8085 = package
        .resolve_pipeline("8085", None)
        .expect("8085 should resolve");
    assert_eq!(resolved_8085.dialect_id, "intel");

    let resolved_z80 = package
        .resolve_pipeline("z80", None)
        .expect("z80 should resolve");
    assert_eq!(resolved_z80.dialect_id, "zilog");
}

#[test]
fn encoding_is_stable_across_input_order() {
    let mut families = sample_families();
    families.reverse();
    let mut cpus = sample_cpus();
    cpus.reverse();
    let mut dialects = sample_dialects();
    dialects.reverse();
    let mut registers = sample_registers();
    registers.reverse();
    let mut forms = sample_forms();
    forms.reverse();
    let mut tables = sample_tables();
    tables.reverse();

    let a = encode_hierarchy_chunks(
        &sample_families(),
        &sample_cpus(),
        &sample_dialects(),
        &sample_registers(),
        &sample_forms(),
        &sample_tables(),
    )
    .expect("ordered encode should succeed");
    let b = encode_hierarchy_chunks(&families, &cpus, &dialects, &registers, &forms, &tables)
        .expect("shuffled encode should succeed");
    assert_eq!(a, b);
}

#[test]
fn metadata_snapshot_is_stable() {
    let bytes = encode_hierarchy_chunks(
        &sample_families(),
        &sample_cpus(),
        &sample_dialects(),
        &sample_registers(),
        &sample_forms(),
        &sample_tables(),
    )
    .expect("encode should succeed");
    let decoded = decode_hierarchy_chunks(&bytes).expect("decode should succeed");
    assert_eq!(decoded.metadata.package_id, "opforge.generated");
    assert_eq!(decoded.metadata.package_version, "0.1.0");
    assert_eq!(decoded.metadata.capability_flags, 0);
    assert!(decoded.strings.is_empty());
    assert!(decoded.diagnostics.is_empty());
    assert!(decoded.token_policies.is_empty());
    assert!(decoded.parser_contracts.is_empty());
    assert!(decoded.parser_vm_programs.is_empty());
    assert!(decoded.expr_contracts.is_empty());

    let family_snapshot: Vec<String> = decoded
        .families
        .iter()
        .map(|entry| format!("{}->{}", entry.id, entry.canonical_dialect))
        .collect();
    assert_eq!(family_snapshot, vec!["intel8080->intel", "mos6502->mos"]);

    let cpu_snapshot: Vec<String> = decoded
        .cpus
        .iter()
        .map(|entry| {
            format!(
                "{}:{}:{}",
                entry.id,
                entry.family_id,
                entry.default_dialect.as_deref().unwrap_or("-")
            )
        })
        .collect();
    assert_eq!(
        cpu_snapshot,
        vec![
            "6502:mos6502:mos",
            "8085:intel8080:intel",
            "z80:intel8080:zilog"
        ]
    );

    let dialect_snapshot: Vec<String> = decoded
        .dialects
        .iter()
        .map(|entry| format!("{}:{}", entry.family_id, entry.id))
        .collect();
    assert_eq!(
        dialect_snapshot,
        vec!["intel8080:intel", "intel8080:zilog", "mos6502:mos"]
    );
}

#[test]
fn encode_decode_round_trip_scoped_schema_registers() {
    let entries = sample_registers();
    assert_scoped_schema_round_trip(&entries, encode_regs_chunk, decode_regs_chunk);
}

#[test]
fn semantic_operand_plan_v1_is_explicit_and_unsupported_versions_fail_closed() {
    let selector = |operand_plan: &str| ModeSelectorDescriptor {
        owner: ScopedOwner::Family("family".to_string()),
        mnemonic: "OP".to_string(),
        shape_key: "shape".to_string(),
        mode_key: "semantic".to_string(),
        operand_plan: operand_plan.to_string(),
        priority: 0,
        unstable_widen: false,
        width_rank: 0,
    };
    for valid in [
        "semv.inputs.v1:program@expr0",
        "semv.branch.v1:branch.sized@96,expr0,auto,1",
        "semv.branch.v1:branch.sized@96,expr0,2,1",
        "semv.branch.v1:branch.sized@96,required_value_program:aligned:expr0,auto,1",
        "semv.sequence.v1:encode:fields@lit:20680,reg0.class0;fixup:pc16@expr1",
        "semv.scalar.v1:program",
        "semv.scalar.v1:program|diagnostic",
        "legacy-plan",
    ] {
        validate_mode_selector_set(&[selector(valid)]).expect("supported operand plan");
    }
    for invalid in [
        "semv.inputs.v2:program@expr0",
        "semv.branch.v2:branch.sized@96,expr0,auto,1",
        "semv.branch.v1:branch.sized@96,expr0,auto",
        "semv.branch.v1:branch.sized@opcode,expr0,auto,1",
        "semv.branch.v1:branch.sized@96,expr0,candidate,1",
        "semv.branch.v1:branch.sized@96,value_program:aligned:expr0,auto,1",
        "semv.branch.v1:branch.sized@96,required_value_program::expr0,auto,1",
        "semv.branch.v1:branch.sized@96,required_value_program:aligned:expr1,auto,1",
        "semv.branch.v1:branch.sized@96,required_value_program:aligned:expr0~pc,auto,1",
        "semv.sequence.v2:encode:fields@lit:20680,reg0.class0;fixup:pc16@expr1",
        "semv.sequence.v1:encode:fields@lit:20680,reg0.class0",
        "semv.sequence.v1:program@expr0;fixup:pc16@expr1",
        "semv.sequence.v1:encode:fields@;fixup:pc16@expr1",
        "semv.scalar.v2:program",
        "semv.inputs.v1:program",
        "semv.inputs.v1:@expr0",
        "semv.inputs.v1:program@",
        "semv.scalar.v1:",
    ] {
        let err = validate_mode_selector_set(&[selector(invalid)])
            .expect_err("malformed or unsupported semantic plan must fail closed");
        assert!(
            matches!(err, OpcpuCodecError::InvalidChunkFormat { ref chunk, .. } if chunk == "MSEL"),
            "{invalid}: {err}"
        );
    }

    let unsupported = encode_msel_chunk(&[selector("semv.inputs.v2:program@expr0")])
        .expect("encode raw unsupported MSEL");
    let err = decode_msel_chunk(&unsupported).expect_err("decode must reject unsupported version");
    assert!(
        matches!(err, OpcpuCodecError::InvalidChunkFormat { ref chunk, .. } if chunk == "MSEL")
    );

    let unsupported_branch =
        encode_msel_chunk(&[selector("semv.branch.v2:branch.sized@96,expr0,auto,1")])
            .expect("encode raw unsupported branch MSEL");
    let err = decode_msel_chunk(&unsupported_branch)
        .expect_err("decode must reject unsupported branch operand-plan version");
    assert!(
        matches!(err, OpcpuCodecError::InvalidChunkFormat { ref chunk, .. } if chunk == "MSEL")
    );
}

#[test]
fn register_encoding_chunk_v1_round_trips_and_rejects_unknown_versions() {
    let entries = vec![
        RegisterEncodingDescriptor {
            owner: ScopedOwner::Family("family".to_string()),
            id: "R0".to_string(),
            class: 3,
            index: 7,
        },
        RegisterEncodingDescriptor {
            owner: ScopedOwner::Cpu("cpu".to_string()),
            id: "alias".to_string(),
            class: 3,
            index: 7,
        },
    ];
    let encoded = encode_renc_chunk(&entries).expect("encode RENC v1");
    assert_eq!(
        decode_renc_chunk(&encoded).expect("decode RENC v1"),
        entries
    );

    let mut unsupported = encoded;
    unsupported[..2].copy_from_slice(&2_u16.to_le_bytes());
    let err = decode_renc_chunk(&unsupported).expect_err("unknown RENC version must fail closed");
    assert!(
        err.to_string()
            .contains("unsupported register encoding chunk version 2"),
        "{err}"
    );
}

#[test]
fn package_scope_comparison_preserves_kind_and_folds_only_ascii() {
    let mut chunks = legacy_sample_chunks();
    let cpu = ScopedOwner::Cpu("Mód".into());
    let dialect = ScopedOwner::Dialect("mód".into());
    for owner in [cpu.clone(), dialect] {
        chunks.registers.push(ScopedRegisterDescriptor {
            owner: owner.clone(),
            id: "Key".into(),
        });
        chunks.register_encodings.push(RegisterEncodingDescriptor {
            owner,
            id: "KEY".into(),
            class: 1,
            index: 0,
        });
    }
    chunks.register_encodings[0].owner = ScopedOwner::Cpu("móD".into());
    let encoded = encode_hierarchy_chunks_from_chunks(&chunks).unwrap();
    let decoded = decode_hierarchy_chunks(&encoded).unwrap();
    assert_eq!(decoded.register_encodings.len(), 2);

    let invalid = |chunks: &HierarchyChunks| match encode_hierarchy_chunks_from_chunks(chunks)
        .and_then(|bytes| decode_hierarchy_chunks(&bytes))
    {
        Err(OpcpuCodecError::InvalidChunkFormat { chunk, detail }) if chunk == "RENC" => detail,
        _ => panic!("expected RENC validation error"),
    };
    chunks.register_encodings[1].owner = cpu;
    chunks.register_encodings[1].index = 1;
    assert!(invalid(&chunks).starts_with("duplicate register encoding"));
    chunks.register_encodings[1].owner = ScopedOwner::Dialect("MÓd".into());
    assert!(invalid(&chunks).contains("no matching REGS descriptor"));
}

#[test]
fn register_encoding_container_is_optional_and_rejects_broken_register_references() {
    let registers = sample_registers();
    let valid = vec![RegisterEncodingDescriptor {
        owner: ScopedOwner::Cpu("z80".to_string()),
        id: "ix".to_string(),
        class: 4,
        index: 0,
    }];
    let chunks = HierarchyChunks {
        metadata: PackageMetaDescriptor::default(),
        strings: Vec::new(),
        diagnostics: Vec::new(),
        token_policies: Vec::new(),
        tokenizer_vm_programs: Vec::new(),
        parser_contracts: Vec::new(),
        parser_vm_programs: Vec::new(),
        expr_contracts: Vec::new(),
        expr_parser_contracts: Vec::new(),
        families: sample_families(),
        cpus: sample_cpus(),
        cpu_execution_properties: None,
        dialects: sample_dialects(),
        registers: registers.clone(),
        register_encodings: valid.clone(),
        forms: sample_forms(),
        tables: sample_tables(),
        semantic_programs: Vec::new(),
        value_programs: Vec::new(),
        operand_record_programs: Vec::new(),
        operand_source_forms: Vec::new(),
        selector_programs: Vec::new(),
        state_programs: Vec::new(),
        selectors: Vec::new(),
    };
    let encoded = encode_hierarchy_chunks_from_chunks(&chunks).expect("encode RENC container");
    assert_eq!(
        decode_hierarchy_chunks(&encoded)
            .expect("decode RENC container")
            .register_encodings,
        valid
    );

    let mut legacy = chunks.clone();
    legacy.register_encodings.clear();
    let encoded = encode_hierarchy_chunks_from_chunks(&legacy).expect("encode legacy container");
    assert!(!encoded.windows(4).any(|window| window == CHUNK_RENC));
    assert!(decode_hierarchy_chunks(&encoded)
        .expect("legacy container must remain loadable")
        .register_encodings
        .is_empty());

    for (entries, expected) in [
        (
            vec![RegisterEncodingDescriptor {
                owner: ScopedOwner::Cpu("z80".to_string()),
                id: "MISSING".to_string(),
                class: 4,
                index: 0,
            }],
            "has no matching REGS descriptor",
        ),
        (
            vec![
                RegisterEncodingDescriptor {
                    owner: ScopedOwner::Cpu("z80".to_string()),
                    id: "IX".to_string(),
                    class: 4,
                    index: 0,
                },
                RegisterEncodingDescriptor {
                    owner: ScopedOwner::Cpu("z80".to_string()),
                    id: "ix".to_string(),
                    class: 5,
                    index: 1,
                },
            ],
            "duplicate register encoding",
        ),
    ] {
        let raw = encode_container(&[
            (
                CHUNK_FAMS,
                encode_fams_chunk(&sample_families()).expect("FAMS"),
            ),
            (CHUNK_CPUS, encode_cpus_chunk(&sample_cpus()).expect("CPUS")),
            (
                CHUNK_DIAL,
                encode_dial_chunk(&sample_dialects()).expect("DIAL"),
            ),
            (CHUNK_REGS, encode_regs_chunk(&registers).expect("REGS")),
            (CHUNK_RENC, encode_renc_chunk(&entries).expect("RENC")),
            (CHUNK_FORM, encode_form_chunk(&[]).expect("FORM")),
            (CHUNK_TABL, encode_tabl_chunk(&[]).expect("TABL")),
        ])
        .expect("raw malformed container");
        let err = decode_hierarchy_chunks(&raw).expect_err("malformed RENC must fail closed");
        assert!(err.to_string().contains(expected), "{err}");
    }
}

#[test]
fn encode_decode_round_trip_scoped_schema_forms() {
    let entries = sample_forms();
    assert_scoped_schema_round_trip(&entries, encode_form_chunk, decode_form_chunk);
}

#[test]
fn encode_decode_round_trip_scoped_schema_tables() {
    let entries = sample_tables();
    assert_scoped_schema_round_trip(&entries, encode_tabl_chunk, decode_tabl_chunk);
}

#[test]
fn encode_decode_round_trip_scoped_schema_selectors() {
    let entries = sample_selectors();
    assert_scoped_schema_round_trip(&entries, encode_msel_chunk, decode_msel_chunk);
}

#[test]
fn encode_decode_round_trip_contract_schema_tokenizer_vm_programs() {
    let entries = sample_tokenizer_vm_programs();
    assert_scoped_schema_round_trip(&entries, encode_tkvm_chunk, decode_tkvm_chunk);
}

#[test]
fn encode_decode_round_trip_contract_schema_parser_contracts() {
    let entries = sample_parser_contracts();
    assert_scoped_schema_round_trip(&entries, encode_pars_chunk, decode_pars_chunk);
}

#[test]
fn encode_decode_round_trip_contract_schema_parser_vm_programs() {
    let entries = sample_parser_vm_programs();
    assert_scoped_schema_round_trip(&entries, encode_prvm_chunk, decode_prvm_chunk);
}

#[test]
fn encode_decode_round_trip_contract_schema_expr_contracts() {
    let entries = sample_expr_contracts();
    assert_scoped_schema_round_trip(&entries, encode_expr_chunk, decode_expr_chunk);
}

#[test]
fn encode_decode_round_trip_contract_schema_expr_parser_contracts() {
    let entries = sample_expr_parser_contracts();
    assert_scoped_schema_round_trip(&entries, encode_exvm_chunk, decode_exvm_chunk);
}

#[test]
fn toc_snapshot_is_stable() {
    let bytes = encode_hierarchy_chunks(
        &sample_families(),
        &sample_cpus(),
        &sample_dialects(),
        &sample_registers(),
        &sample_forms(),
        &sample_tables(),
    )
    .expect("encode should succeed");

    let toc_count = u16::from_le_bytes([bytes[8], bytes[9]]) as usize;
    let mut toc_entries = Vec::new();
    for idx in 0..toc_count {
        let base = HEADER_SIZE + idx * TOC_ENTRY_SIZE;
        let chunk_id = String::from_utf8_lossy(&bytes[base..base + 4]).to_string();
        let offset = u32::from_le_bytes([
            bytes[base + 4],
            bytes[base + 5],
            bytes[base + 6],
            bytes[base + 7],
        ]);
        let length = u32::from_le_bytes([
            bytes[base + 8],
            bytes[base + 9],
            bytes[base + 10],
            bytes[base + 11],
        ]);
        toc_entries.push(format!("{}@{}+{}", chunk_id, offset, length));
    }

    assert_eq!(
        toc_entries,
        vec![
            "META@132+34",
            "STRS@166+4",
            "DIAG@170+4",
            "FAMS@174+44",
            "CPUS@218+95",
            "DIAL@313+80",
            "REGS@393+57",
            "FORM@450+57",
            "TABL@507+43",
            "MSEL@550+4"
        ]
    );
}

#[test]
fn ultimate64_abi_header_is_little_endian_current_version() {
    let chunks = HierarchyChunks {
        metadata: PackageMetaDescriptor::default(),
        strings: Vec::new(),
        diagnostics: default_runtime_diagnostic_catalog(),
        token_policies: sample_token_policies(),
        tokenizer_vm_programs: sample_tokenizer_vm_programs(),
        parser_contracts: sample_parser_contracts(),
        parser_vm_programs: sample_parser_vm_programs(),
        expr_contracts: sample_expr_contracts(),
        expr_parser_contracts: sample_expr_parser_contracts(),
        families: sample_families(),
        cpus: sample_cpus(),
        cpu_execution_properties: None,
        dialects: sample_dialects(),
        registers: sample_registers(),
        register_encodings: Vec::new(),
        forms: sample_forms(),
        tables: sample_tables(),
        semantic_programs: Vec::new(),
        value_programs: Vec::new(),
        operand_record_programs: Vec::new(),
        operand_source_forms: Vec::new(),
        selector_programs: Vec::new(),
        state_programs: Vec::new(),
        selectors: Vec::new(),
    };
    let bytes = encode_hierarchy_chunks_from_chunks(&chunks).expect("encode should succeed");

    assert_eq!(&bytes[0..4], OPASM_MAGIC.as_slice());
    assert_eq!(&bytes[4..6], OPASM_VERSION.to_le_bytes().as_slice());
    assert_eq!(&bytes[6..8], OPASM_ENDIAN_MARKER.to_le_bytes().as_slice());
    assert_eq!(u16::from_le_bytes([bytes[4], bytes[5]]), OPASM_VERSION);
    assert_eq!(
        u16::from_le_bytes([bytes[6], bytes[7]]),
        OPASM_ENDIAN_MARKER
    );
}

#[test]
fn ultimate64_abi_toc_payload_layout_is_contiguous() {
    let chunks = HierarchyChunks {
        metadata: PackageMetaDescriptor::default(),
        strings: Vec::new(),
        diagnostics: default_runtime_diagnostic_catalog(),
        token_policies: sample_token_policies(),
        tokenizer_vm_programs: sample_tokenizer_vm_programs(),
        parser_contracts: sample_parser_contracts(),
        parser_vm_programs: sample_parser_vm_programs(),
        expr_contracts: sample_expr_contracts(),
        expr_parser_contracts: sample_expr_parser_contracts(),
        families: sample_families(),
        cpus: sample_cpus(),
        cpu_execution_properties: None,
        dialects: sample_dialects(),
        registers: sample_registers(),
        register_encodings: Vec::new(),
        forms: sample_forms(),
        tables: sample_tables(),
        semantic_programs: Vec::new(),
        value_programs: Vec::new(),
        operand_record_programs: Vec::new(),
        operand_source_forms: Vec::new(),
        selector_programs: Vec::new(),
        state_programs: Vec::new(),
        selectors: Vec::new(),
    };
    let bytes = encode_hierarchy_chunks_from_chunks(&chunks).expect("encode should succeed");
    let toc = parse_toc(&bytes).expect("TOC parse should succeed");
    let mut entries: Vec<TocEntry> = toc.values().copied().collect();
    entries.sort_by_key(|entry| entry.offset);
    assert!(!entries.is_empty(), "expected non-empty TOC entries");
    for idx in 1..entries.len() {
        let prev = entries[idx - 1];
        let current = entries[idx];
        assert_eq!(
            prev.offset.saturating_add(prev.length),
            current.offset,
            "expected contiguous payload layout for TOC entries"
        );
    }
    let last = entries.last().expect("entries not empty");
    let end = usize::try_from(last.offset.saturating_add(last.length))
        .expect("payload end must fit usize");
    assert_eq!(end, bytes.len());
}

#[test]
fn ultimate64_abi_default_diag_catalog_covers_parser_and_tokenizer_codes() {
    let diagnostics = default_runtime_diagnostic_catalog();
    let mut codes: Vec<String> = diagnostics.iter().map(|entry| entry.code.clone()).collect();
    codes.sort();
    assert!(codes.iter().any(|code| code == DIAG_TOKENIZER_INVALID_CHAR));
    assert!(codes
        .iter()
        .any(|code| code == DIAG_TOKENIZER_UNTERMINATED_STRING));
    assert!(codes
        .iter()
        .any(|code| code == DIAG_TOKENIZER_STEP_LIMIT_EXCEEDED));
    assert!(codes
        .iter()
        .any(|code| code == DIAG_TOKENIZER_TOKEN_LIMIT_EXCEEDED));
    assert!(codes
        .iter()
        .any(|code| code == DIAG_TOKENIZER_LEXEME_LIMIT_EXCEEDED));
    assert!(codes
        .iter()
        .any(|code| code == DIAG_TOKENIZER_ERROR_LIMIT_EXCEEDED));
    assert!(codes
        .iter()
        .any(|code| code == DIAG_PARSER_UNEXPECTED_TOKEN));
    assert!(codes
        .iter()
        .any(|code| code == DIAG_PARSER_EXPECTED_EXPRESSION));
    assert!(codes
        .iter()
        .any(|code| code == DIAG_PARSER_EXPECTED_OPERAND));
    assert!(codes
        .iter()
        .any(|code| code == DIAG_PARSER_INVALID_STATEMENT));
    assert!(codes
        .iter()
        .any(|code| code == DIAG_ASM_GENERIC_ERRORS_DETECTED));
    assert!(codes.iter().any(|code| code == DIAG_ASM_CLI_ERROR));
    assert!(codes.iter().any(|code| code == DIAG_ASM_PREPROCESS_ERROR));
    assert!(codes
        .iter()
        .any(|code| code == DIAG_ASM_CONDITIONAL_STRUCTURE));
    assert!(codes
        .iter()
        .any(|code| code == DIAG_ASM_DIRECTIVE_STRUCTURE));
    assert!(codes.iter().any(|code| code == DIAG_ASM_SYMBOL_ERROR));
    assert!(codes.iter().any(|code| code == DIAG_ASM_EXPRESSION_ERROR));
    assert!(codes.iter().any(|code| code == DIAG_ASM_INSTRUCTION_ERROR));
    assert!(codes.iter().any(|code| code == DIAG_ASM_IO_ERROR));
    assert!(codes.iter().any(|code| code == DIAG_EXPR_INVALID_OPCODE));
    assert!(codes.iter().any(|code| code == DIAG_EXPR_STACK_UNDERFLOW));
    assert!(codes
        .iter()
        .any(|code| code == DIAG_EXPR_STACK_DEPTH_EXCEEDED));
    assert!(codes.iter().any(|code| code == DIAG_EXPR_UNKNOWN_SYMBOL));
    assert!(codes.iter().any(|code| code == DIAG_EXPR_EVAL_FAILURE));
    assert!(codes
        .iter()
        .any(|code| code == DIAG_EXPR_UNSUPPORTED_FEATURE));
    assert!(codes.iter().any(|code| code == DIAG_EXPR_BUDGET_EXCEEDED));
    assert!(codes.iter().any(|code| code == DIAG_EXPR_INVALID_PROGRAM));
}

#[test]
fn decode_rejects_missing_required_chunk() {
    let bytes = encode_container(&[]).expect("container encode should succeed");
    let err = decode_hierarchy_chunks(&bytes).expect_err("missing FAMS should fail");
    assert!(matches!(err, OpcpuCodecError::MissingRequiredChunk { .. }));
    assert_eq!(err.code(), "OPC006");
}

#[test]
fn decode_rejects_truncated_payload() {
    let mut bytes = encode_hierarchy_chunks(
        &sample_families(),
        &sample_cpus(),
        &sample_dialects(),
        &sample_registers(),
        &sample_forms(),
        &sample_tables(),
    )
    .expect("encode should succeed");
    bytes.pop();
    let err = decode_hierarchy_chunks(&bytes).expect_err("truncated payload should fail");
    assert!(matches!(
        err,
        OpcpuCodecError::ChunkOutOfBounds { .. } | OpcpuCodecError::UnexpectedEof { .. }
    ));
}

#[test]
fn decode_rejects_invalid_endian_marker() {
    let mut bytes = encode_hierarchy_chunks(
        &sample_families(),
        &sample_cpus(),
        &sample_dialects(),
        &sample_registers(),
        &sample_forms(),
        &sample_tables(),
    )
    .expect("encode should succeed");
    bytes[6] = 0x78;
    bytes[7] = 0x56;
    let err = decode_hierarchy_chunks(&bytes).expect_err("invalid marker should fail");
    assert!(matches!(
        err,
        OpcpuCodecError::InvalidEndiannessMarker { .. }
    ));
    assert_eq!(err.code(), "OPC003");
}

#[test]
fn load_rejects_cross_reference_errors() {
    let families = vec![FamilyDescriptor {
        id: "intel8080".to_string(),
        canonical_dialect: "intel".to_string(),
    }];
    let cpus = vec![CpuDescriptor {
        id: "8085".to_string(),
        family_id: "missing".to_string(),
        default_dialect: Some("intel".to_string()),
        canonical_cpu_id: None,
    }];
    let dials = vec![DialectDescriptor {
        id: "intel".to_string(),
        family_id: "intel8080".to_string(),
        cpu_allow_list: None,
    }];
    let chunks = vec![
        (CHUNK_FAMS, encode_fams_chunk(&families).expect("fams")),
        (CHUNK_CPUS, encode_cpus_chunk(&cpus).expect("cpus")),
        (CHUNK_DIAL, encode_dial_chunk(&dials).expect("dial")),
        (CHUNK_REGS, encode_regs_chunk(&[]).expect("regs")),
        (CHUNK_FORM, encode_form_chunk(&[]).expect("form")),
        (CHUNK_TABL, encode_tabl_chunk(&[]).expect("tabl")),
    ];
    let bytes = encode_container(&chunks).expect("container");

    let err = load_hierarchy_package(&bytes).expect_err("cross-reference should fail");
    assert!(matches!(err, OpcpuCodecError::Hierarchy(_)));
    assert_eq!(err.code(), "OPC011");
}

#[test]
fn decode_legacy_container_defaults_meta_strs_diag() {
    let families = sample_families();
    let cpus = sample_cpus();
    let dials = sample_dialects();
    let chunks = vec![
        (CHUNK_FAMS, encode_fams_chunk(&families).expect("fams")),
        (CHUNK_CPUS, encode_cpus_chunk(&cpus).expect("cpus")),
        (CHUNK_DIAL, encode_dial_chunk(&dials).expect("dial")),
        (CHUNK_REGS, encode_regs_chunk(&[]).expect("regs")),
        (CHUNK_FORM, encode_form_chunk(&[]).expect("form")),
        (CHUNK_TABL, encode_tabl_chunk(&[]).expect("tabl")),
    ];
    let bytes = encode_container(&chunks).expect("container");
    let decoded = decode_hierarchy_chunks(&bytes).expect("decode");
    assert_eq!(decoded.metadata, PackageMetaDescriptor::default());
    assert!(decoded.strings.is_empty());
    assert!(decoded.diagnostics.is_empty());
    assert!(decoded.token_policies.is_empty());
    assert!(decoded.parser_contracts.is_empty());
    assert!(decoded.parser_vm_programs.is_empty());
    assert!(decoded.expr_contracts.is_empty());
    assert!(decoded.expr_parser_contracts.is_empty());
}

#[test]
fn encode_decode_round_trip_preserves_toks_policy() {
    let chunks = HierarchyChunks {
        metadata: PackageMetaDescriptor::default(),
        strings: Vec::new(),
        diagnostics: Vec::new(),
        token_policies: sample_token_policies(),
        tokenizer_vm_programs: Vec::new(),
        parser_contracts: Vec::new(),
        parser_vm_programs: Vec::new(),
        expr_contracts: Vec::new(),
        expr_parser_contracts: Vec::new(),
        families: sample_families(),
        cpus: sample_cpus(),
        cpu_execution_properties: None,
        dialects: sample_dialects(),
        registers: sample_registers(),
        register_encodings: Vec::new(),
        forms: sample_forms(),
        tables: sample_tables(),
        semantic_programs: Vec::new(),
        value_programs: Vec::new(),
        operand_record_programs: Vec::new(),
        operand_source_forms: Vec::new(),
        selector_programs: Vec::new(),
        state_programs: Vec::new(),
        selectors: Vec::new(),
    };
    let bytes = encode_hierarchy_chunks_from_chunks(&chunks).expect("encode should succeed");
    let decoded = decode_hierarchy_chunks(&bytes).expect("decode should succeed");

    assert_eq!(decoded.token_policies.len(), 2);
    assert!(matches!(
        &decoded.token_policies[0].owner,
        ScopedOwner::Family(owner) if owner == "mos6502"
    ));
    assert_eq!(
        decoded.token_policies[0].case_rule,
        TokenCaseRule::AsciiLower
    );
    assert_eq!(decoded.token_policies[0].punctuation_chars, "()+,-");
    assert_eq!(decoded.token_policies[0].comment_prefix, ";");
    assert_eq!(decoded.token_policies[0].quote_chars, "\"'");
    assert_eq!(decoded.token_policies[0].escape_char, Some('\\'));
    assert_eq!(decoded.token_policies[0].number_prefix_chars, "$%@");
    assert_eq!(
        decoded.token_policies[0].multi_char_operators,
        vec!["!=", "&&", "**", "<<", "<=", "<>", "==", ">=", ">>", "^^", "||"]
    );

    assert!(matches!(
        &decoded.token_policies[1].owner,
        ScopedOwner::Cpu(owner) if owner == "z80"
    ));
    assert_eq!(decoded.token_policies[1].case_rule, TokenCaseRule::Preserve);
    assert_eq!(decoded.token_policies[1].punctuation_chars, "()[]");
}

#[test]
fn encode_decode_round_trip_preserves_toks_policy_chunk_schema() {
    assert_scoped_schema_round_trip(
        &sample_token_policies(),
        encode_toks_chunk,
        decode_toks_chunk,
    );
}

#[test]
fn encode_decode_round_trip_preserves_parser_contracts() {
    let chunks = HierarchyChunks {
        metadata: PackageMetaDescriptor::default(),
        strings: Vec::new(),
        diagnostics: Vec::new(),
        token_policies: Vec::new(),
        tokenizer_vm_programs: Vec::new(),
        parser_contracts: sample_parser_contracts(),
        parser_vm_programs: Vec::new(),
        expr_contracts: Vec::new(),
        expr_parser_contracts: Vec::new(),
        families: sample_families(),
        cpus: sample_cpus(),
        cpu_execution_properties: None,
        dialects: sample_dialects(),
        registers: sample_registers(),
        register_encodings: Vec::new(),
        forms: sample_forms(),
        tables: sample_tables(),
        semantic_programs: Vec::new(),
        value_programs: Vec::new(),
        operand_record_programs: Vec::new(),
        operand_source_forms: Vec::new(),
        selector_programs: Vec::new(),
        state_programs: Vec::new(),
        selectors: Vec::new(),
    };
    let bytes = encode_hierarchy_chunks_from_chunks(&chunks).expect("encode should succeed");
    let decoded = decode_hierarchy_chunks(&bytes).expect("decode should succeed");

    assert_eq!(decoded.parser_contracts.len(), 2);
    assert!(matches!(
        &decoded.parser_contracts[0].owner,
        ScopedOwner::Family(owner) if owner == "mos6502"
    ));
    assert_eq!(
        decoded.parser_contracts[0].grammar_id,
        PARSER_GRAMMAR_ID_LINE_V1
    );
    assert_eq!(
        decoded.parser_contracts[0].ast_schema_id,
        PARSER_AST_SCHEMA_ID_LINE_V1
    );
    assert_eq!(
        decoded.parser_contracts[0].opcode_version,
        PARSER_VM_OPCODE_VERSION_V1
    );
    assert_eq!(decoded.parser_contracts[0].max_ast_nodes_per_line, 256);
    assert_eq!(
        decoded.parser_contracts[0].diagnostics.unexpected_token,
        "otp001"
    );

    assert!(matches!(
        &decoded.parser_contracts[1].owner,
        ScopedOwner::Cpu(owner) if owner == "z80"
    ));
}

#[test]
fn encode_decode_round_trip_preserves_parser_vm_programs() {
    let chunks = HierarchyChunks {
        metadata: PackageMetaDescriptor::default(),
        strings: Vec::new(),
        diagnostics: Vec::new(),
        token_policies: Vec::new(),
        tokenizer_vm_programs: Vec::new(),
        parser_contracts: Vec::new(),
        parser_vm_programs: sample_parser_vm_programs(),
        expr_contracts: Vec::new(),
        expr_parser_contracts: Vec::new(),
        families: sample_families(),
        cpus: sample_cpus(),
        cpu_execution_properties: None,
        dialects: sample_dialects(),
        registers: sample_registers(),
        register_encodings: Vec::new(),
        forms: sample_forms(),
        tables: sample_tables(),
        semantic_programs: Vec::new(),
        value_programs: Vec::new(),
        operand_record_programs: Vec::new(),
        operand_source_forms: Vec::new(),
        selector_programs: Vec::new(),
        state_programs: Vec::new(),
        selectors: Vec::new(),
    };
    let bytes = encode_hierarchy_chunks_from_chunks(&chunks).expect("encode should succeed");
    let decoded = decode_hierarchy_chunks(&bytes).expect("decode should succeed");

    assert_eq!(decoded.parser_vm_programs.len(), 2);
    assert!(matches!(
        &decoded.parser_vm_programs[0].owner,
        ScopedOwner::Family(owner) if owner == "mos6502"
    ));
    assert_eq!(
        decoded.parser_vm_programs[0].opcode_version,
        PARSER_VM_OPCODE_VERSION_V1
    );
    assert_eq!(
        decoded.parser_vm_programs[0].program,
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
    assert!(matches!(
        &decoded.parser_vm_programs[1].owner,
        ScopedOwner::Cpu(owner) if owner == "z80"
    ));
}

#[test]
fn encode_decode_round_trip_preserves_expr_contracts() {
    let chunks = HierarchyChunks {
        metadata: PackageMetaDescriptor::default(),
        strings: Vec::new(),
        diagnostics: Vec::new(),
        token_policies: Vec::new(),
        tokenizer_vm_programs: Vec::new(),
        parser_contracts: Vec::new(),
        parser_vm_programs: Vec::new(),
        expr_contracts: sample_expr_contracts(),
        expr_parser_contracts: Vec::new(),
        families: sample_families(),
        cpus: sample_cpus(),
        cpu_execution_properties: None,
        dialects: sample_dialects(),
        registers: sample_registers(),
        register_encodings: Vec::new(),
        forms: sample_forms(),
        tables: sample_tables(),
        semantic_programs: Vec::new(),
        value_programs: Vec::new(),
        operand_record_programs: Vec::new(),
        operand_source_forms: Vec::new(),
        selector_programs: Vec::new(),
        state_programs: Vec::new(),
        selectors: Vec::new(),
    };
    let bytes = encode_hierarchy_chunks_from_chunks(&chunks).expect("encode should succeed");
    let decoded = decode_hierarchy_chunks(&bytes).expect("decode should succeed");

    assert_eq!(decoded.expr_contracts.len(), 2);
    assert!(matches!(
        &decoded.expr_contracts[0].owner,
        ScopedOwner::Family(owner) if owner == "mos6502"
    ));
    assert_eq!(
        decoded.expr_contracts[0].opcode_version,
        EXPR_VM_OPCODE_VERSION_V1
    );
    assert_eq!(decoded.expr_contracts[0].max_program_bytes, 2048);
    assert_eq!(
        decoded.expr_contracts[0].diagnostics.invalid_opcode,
        "ope001"
    );
    assert!(matches!(
        &decoded.expr_contracts[1].owner,
        ScopedOwner::Cpu(owner) if owner == "z80"
    ));
}

#[test]
fn encode_decode_round_trip_preserves_expr_parser_contracts() {
    let chunks = HierarchyChunks {
        metadata: PackageMetaDescriptor::default(),
        strings: Vec::new(),
        diagnostics: Vec::new(),
        token_policies: Vec::new(),
        tokenizer_vm_programs: Vec::new(),
        parser_contracts: Vec::new(),
        parser_vm_programs: Vec::new(),
        expr_contracts: Vec::new(),
        expr_parser_contracts: sample_expr_parser_contracts(),
        families: sample_families(),
        cpus: sample_cpus(),
        cpu_execution_properties: None,
        dialects: sample_dialects(),
        registers: sample_registers(),
        register_encodings: Vec::new(),
        forms: sample_forms(),
        tables: sample_tables(),
        semantic_programs: Vec::new(),
        value_programs: Vec::new(),
        operand_record_programs: Vec::new(),
        operand_source_forms: Vec::new(),
        selector_programs: Vec::new(),
        state_programs: Vec::new(),
        selectors: Vec::new(),
    };
    let bytes = encode_hierarchy_chunks_from_chunks(&chunks).expect("encode should succeed");
    let decoded = decode_hierarchy_chunks(&bytes).expect("decode should succeed");

    assert_eq!(decoded.expr_parser_contracts.len(), 2);
    assert!(matches!(
        &decoded.expr_parser_contracts[0].owner,
        ScopedOwner::Family(owner) if owner == "mos6502"
    ));
    assert_eq!(
        decoded.expr_parser_contracts[0].opcode_version,
        EXVM_OPCODE_VERSION
    );
    assert_eq!(
        decoded.expr_parser_contracts[0]
            .diagnostics
            .invalid_expression_program,
        "otp004"
    );
    assert!(matches!(
        &decoded.expr_parser_contracts[1].owner,
        ScopedOwner::Cpu(owner) if owner == "z80"
    ));
}

#[test]
fn decode_rejects_invalid_toks_case_rule() {
    let families = sample_families();
    let cpus = sample_cpus();
    let dials = sample_dialects();
    let mut toks = Vec::new();
    write_u32(&mut toks, 1);
    toks.push(0);
    write_string(&mut toks, "TOKS", "mos6502").expect("owner");
    toks.push(9);
    write_u32(
        &mut toks,
        token_identifier_class::ASCII_ALPHA | token_identifier_class::UNDERSCORE,
    );
    write_u32(
        &mut toks,
        token_identifier_class::ASCII_ALPHA
            | token_identifier_class::ASCII_DIGIT
            | token_identifier_class::UNDERSCORE,
    );
    write_string(&mut toks, "TOKS", ",").expect("punctuation");
    let chunks = vec![
        (CHUNK_TOKS, toks),
        (CHUNK_FAMS, encode_fams_chunk(&families).expect("fams")),
        (CHUNK_CPUS, encode_cpus_chunk(&cpus).expect("cpus")),
        (CHUNK_DIAL, encode_dial_chunk(&dials).expect("dial")),
        (CHUNK_REGS, encode_regs_chunk(&[]).expect("regs")),
        (CHUNK_FORM, encode_form_chunk(&[]).expect("form")),
        (CHUNK_TABL, encode_tabl_chunk(&[]).expect("tabl")),
    ];
    let bytes = encode_container(&chunks).expect("container");
    let err = decode_hierarchy_chunks(&bytes).expect_err("invalid case rule should fail");
    assert!(matches!(err, OpcpuCodecError::InvalidChunkFormat { .. }));
    assert_eq!(err.code(), "OPC009");
}

#[test]
fn decode_rejects_bounded_count_overflow_before_allocation() {
    let mut fams = Vec::new();
    write_u32(&mut fams, u32::MAX);

    let err = decode_fams_chunk(&fams).expect_err("oversized count should be rejected");
    assert!(matches!(err, OpcpuCodecError::InvalidChunkFormat { .. }));
    assert!(
        err.to_string().contains("family entry count") || err.to_string().contains("family entry")
    );
}

#[test]
fn decode_rejects_hard_limited_count_before_allocation() {
    let count = MAX_DECODE_ENTRY_COUNT + 1;
    let mut fams = Vec::new();
    write_u32(&mut fams, count as u32);
    fams.resize(4 + (count * 8), 0);

    let err = decode_fams_chunk(&fams).expect_err("hard-limited count should be rejected");
    assert!(matches!(err, OpcpuCodecError::InvalidChunkFormat { .. }));
    assert!(err.to_string().contains("hard limit"));
}

#[test]
fn decode_rejects_invalid_msel_unstable_widen_flag() {
    let mut msel = Vec::new();
    write_u32(&mut msel, 1);
    msel.push(0);
    write_string(&mut msel, "MSEL", "mos6502").expect("owner");
    write_string(&mut msel, "MSEL", "lda").expect("mnemonic");
    write_string(&mut msel, "MSEL", "shape").expect("shape");
    write_string(&mut msel, "MSEL", "mode").expect("mode");
    write_string(&mut msel, "MSEL", "plan").expect("plan");
    msel.extend_from_slice(&0u16.to_le_bytes());
    msel.push(2);
    msel.push(0);

    let chunks = vec![
        (CHUNK_MSEL, msel),
        (
            CHUNK_FAMS,
            encode_fams_chunk(&sample_families()).expect("fams"),
        ),
        (CHUNK_CPUS, encode_cpus_chunk(&sample_cpus()).expect("cpus")),
        (
            CHUNK_DIAL,
            encode_dial_chunk(&sample_dialects()).expect("dial"),
        ),
        (CHUNK_REGS, encode_regs_chunk(&[]).expect("regs")),
        (CHUNK_FORM, encode_form_chunk(&[]).expect("form")),
        (CHUNK_TABL, encode_tabl_chunk(&[]).expect("tabl")),
    ];
    let bytes = encode_container(&chunks).expect("container");

    let err = decode_hierarchy_chunks(&bytes).expect_err("invalid unstable_widen should fail");
    assert!(matches!(err, OpcpuCodecError::InvalidChunkFormat { .. }));
    assert!(err.to_string().contains("unstable_widen"));
}

#[test]
fn decode_rejects_truncated_msel_payload() {
    let mut msel = Vec::new();
    write_u32(&mut msel, 1);
    msel.push(0);
    write_string(&mut msel, "MSEL", "mos6502").expect("owner");

    let chunks = vec![
        (CHUNK_MSEL, msel),
        (
            CHUNK_FAMS,
            encode_fams_chunk(&sample_families()).expect("fams"),
        ),
        (CHUNK_CPUS, encode_cpus_chunk(&sample_cpus()).expect("cpus")),
        (
            CHUNK_DIAL,
            encode_dial_chunk(&sample_dialects()).expect("dial"),
        ),
        (CHUNK_REGS, encode_regs_chunk(&[]).expect("regs")),
        (CHUNK_FORM, encode_form_chunk(&[]).expect("form")),
        (CHUNK_TABL, encode_tabl_chunk(&[]).expect("tabl")),
    ];
    let bytes = encode_container(&chunks).expect("container");

    let err = decode_hierarchy_chunks(&bytes).expect_err("truncated MSEL should fail");
    assert!(matches!(
        err,
        OpcpuCodecError::InvalidChunkFormat { .. } | OpcpuCodecError::UnexpectedEof { .. }
    ));
    assert!(err.to_string().contains("MSEL"));
}

#[test]
fn decode_rejects_invalid_msel_owner_tag() {
    let mut msel = Vec::new();
    write_u32(&mut msel, 1);
    msel.push(9);
    write_string(&mut msel, "MSEL", "mos6502").expect("owner");
    write_string(&mut msel, "MSEL", "lda").expect("mnemonic");
    write_string(&mut msel, "MSEL", "shape").expect("shape");
    write_string(&mut msel, "MSEL", "mode").expect("mode");
    write_string(&mut msel, "MSEL", "plan").expect("plan");
    msel.extend_from_slice(&0u16.to_le_bytes());
    msel.push(0);
    msel.push(0);

    let chunks = vec![
        (CHUNK_MSEL, msel),
        (
            CHUNK_FAMS,
            encode_fams_chunk(&sample_families()).expect("fams"),
        ),
        (CHUNK_CPUS, encode_cpus_chunk(&sample_cpus()).expect("cpus")),
        (
            CHUNK_DIAL,
            encode_dial_chunk(&sample_dialects()).expect("dial"),
        ),
        (CHUNK_REGS, encode_regs_chunk(&[]).expect("regs")),
        (CHUNK_FORM, encode_form_chunk(&[]).expect("form")),
        (CHUNK_TABL, encode_tabl_chunk(&[]).expect("tabl")),
    ];
    let bytes = encode_container(&chunks).expect("container");

    let err = decode_hierarchy_chunks(&bytes).expect_err("invalid MSEL owner tag should fail");
    assert!(matches!(err, OpcpuCodecError::InvalidChunkFormat { .. }));
    assert!(err.to_string().contains("owner tag"));
}

#[test]
fn decode_legacy_toks_entries_default_extended_fields() {
    let families = sample_families();
    let cpus = sample_cpus();
    let dials = sample_dialects();
    let mut toks = Vec::new();
    write_u32(&mut toks, 1);
    toks.push(0);
    write_string(&mut toks, "TOKS", "mos6502").expect("owner");
    toks.push(TokenCaseRule::AsciiLower as u8);
    write_u32(
        &mut toks,
        token_identifier_class::ASCII_ALPHA | token_identifier_class::UNDERSCORE,
    );
    write_u32(
        &mut toks,
        token_identifier_class::ASCII_ALPHA
            | token_identifier_class::ASCII_DIGIT
            | token_identifier_class::UNDERSCORE,
    );
    write_string(&mut toks, "TOKS", ",()").expect("punctuation");
    let chunks = vec![
        (CHUNK_TOKS, toks),
        (CHUNK_FAMS, encode_fams_chunk(&families).expect("fams")),
        (CHUNK_CPUS, encode_cpus_chunk(&cpus).expect("cpus")),
        (CHUNK_DIAL, encode_dial_chunk(&dials).expect("dial")),
        (CHUNK_REGS, encode_regs_chunk(&[]).expect("regs")),
        (CHUNK_FORM, encode_form_chunk(&[]).expect("form")),
        (CHUNK_TABL, encode_tabl_chunk(&[]).expect("tabl")),
    ];
    let bytes = encode_container(&chunks).expect("container");
    let decoded = decode_hierarchy_chunks(&bytes).expect("legacy TOKS decode should succeed");
    assert_eq!(decoded.token_policies.len(), 1);
    let policy = &decoded.token_policies[0];
    assert_eq!(policy.comment_prefix, ";");
    assert_eq!(policy.quote_chars, "\"'");
    assert_eq!(policy.escape_char, Some('\\'));
    assert_eq!(policy.number_prefix_chars, "$%@");
    assert_eq!(
        policy.multi_char_operators,
        vec!["**", "==", "!=", "&&", "||", "^^", "<<", ">>", "<=", ">=", "<>"]
    );
}

fn expr_chunk_with_single_contract(contract: &ExprContractDescriptor) -> Vec<u8> {
    encode_expr_chunk(std::slice::from_ref(contract)).expect("EXPR chunk encode")
}

fn base_required_chunks_with_expr(expr_chunk: Vec<u8>) -> Vec<([u8; 4], Vec<u8>)> {
    vec![
        (CHUNK_EXPR, expr_chunk),
        (
            CHUNK_FAMS,
            encode_fams_chunk(&sample_families()).expect("fams"),
        ),
        (CHUNK_CPUS, encode_cpus_chunk(&sample_cpus()).expect("cpus")),
        (
            CHUNK_DIAL,
            encode_dial_chunk(&sample_dialects()).expect("dial"),
        ),
        (CHUNK_REGS, encode_regs_chunk(&[]).expect("regs")),
        (CHUNK_FORM, encode_form_chunk(&[]).expect("form")),
        (CHUNK_TABL, encode_tabl_chunk(&[]).expect("tabl")),
    ]
}

#[test]
fn decode_rejects_expr_contract_with_unsupported_opcode_version() {
    let mut contract = expr_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    contract.opcode_version = EXPR_VM_OPCODE_VERSION_V1 + 1;

    let bytes = encode_container(&base_required_chunks_with_expr(
        expr_chunk_with_single_contract(&contract),
    ))
    .expect("container");

    let err = decode_hierarchy_chunks(&bytes)
        .expect_err("unsupported EXPR opcode version should fail decode");
    assert!(matches!(err, OpcpuCodecError::InvalidChunkFormat { .. }));
    assert_eq!(err.code(), "OPC009");
    assert!(err.to_string().contains("unsupported opcode_version"));
}

#[test]
fn decode_accepts_expr_contract_with_v1_opcode_version() {
    let mut contract = expr_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    contract.opcode_version = EXPR_VM_OPCODE_VERSION_V1;

    let bytes = encode_container(&base_required_chunks_with_expr(
        expr_chunk_with_single_contract(&contract),
    ))
    .expect("container");

    let decoded = decode_hierarchy_chunks(&bytes).expect("v1 EXPR contract should decode");
    assert_eq!(decoded.expr_contracts.len(), 1);
    assert_eq!(
        decoded.expr_contracts[0].opcode_version,
        EXPR_VM_OPCODE_VERSION_V1
    );
}

#[test]
fn decode_rejects_noncurrent_expr_parser_contract_version() {
    let mut contract = expr_parser_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    contract.opcode_version = 2;

    let bytes = encode_container(&[
        (
            CHUNK_EXVM,
            encode_exvm_chunk(std::slice::from_ref(&contract)).expect("EXVM chunk encode"),
        ),
        (
            CHUNK_FAMS,
            encode_fams_chunk(&sample_families()).expect("fams"),
        ),
        (CHUNK_CPUS, encode_cpus_chunk(&sample_cpus()).expect("cpus")),
        (
            CHUNK_DIAL,
            encode_dial_chunk(&sample_dialects()).expect("dial"),
        ),
        (CHUNK_REGS, encode_regs_chunk(&[]).expect("regs")),
        (CHUNK_FORM, encode_form_chunk(&[]).expect("form")),
        (CHUNK_TABL, encode_tabl_chunk(&[]).expect("tabl")),
    ])
    .expect("container");

    let error = decode_hierarchy_chunks(&bytes).expect_err("retired version2 must be rejected");
    assert!(
        error.to_string().contains("unsupported opcode_version: 2"),
        "{error}"
    );
}

#[test]
fn decode_rejects_expr_contract_with_zero_budget() {
    let mut contract = expr_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    contract.max_eval_steps = 0;

    let bytes = encode_container(&base_required_chunks_with_expr(
        expr_chunk_with_single_contract(&contract),
    ))
    .expect("container");

    let err = decode_hierarchy_chunks(&bytes).expect_err("zero EXPR budget should fail decode");
    assert!(matches!(err, OpcpuCodecError::InvalidChunkFormat { .. }));
    assert_eq!(err.code(), "OPC009");
    assert!(err.to_string().contains("max_eval_steps must be > 0"));
}

#[test]
fn decode_rejects_expr_contract_with_missing_diag_mapping() {
    let mut contract = expr_contract_for_test(ScopedOwner::Family("mos6502".to_string()));
    contract.diagnostics.invalid_program.clear();

    let bytes = encode_container(&base_required_chunks_with_expr(
        expr_chunk_with_single_contract(&contract),
    ))
    .expect("container");

    let err = decode_hierarchy_chunks(&bytes)
        .expect_err("missing EXPR diagnostic mapping should fail decode");
    assert!(matches!(err, OpcpuCodecError::InvalidChunkFormat { .. }));
    assert_eq!(err.code(), "OPC009");
    assert!(err
        .to_string()
        .contains("missing diagnostics.invalid_program code"));
}

#[test]
fn expr_parser_vm_current_opcode_from_u8_round_trip_and_unknown_rejection() {
    let opcodes = [
        (0x00, ExvmOpcode::End),
        (0x01, ExvmOpcode::Jump),
        (0x02, ExvmOpcode::JumpIfTrue),
        (0x03, ExvmOpcode::Call),
        (0x04, ExvmOpcode::Return),
        (0x10, ExvmOpcode::PeekKind),
        (0x11, ExvmOpcode::PeekOperator),
        (0x20, ExvmOpcode::Advance),
        (0x21, ExvmOpcode::ConsumeOperator),
        (0x22, ExvmOpcode::ConsumeKind),
        (0x32, ExvmOpcode::LoadTokenText),
        (0x40, ExvmOpcode::BuildUnary),
        (0x41, ExvmOpcode::BuildBinary),
        (0x42, ExvmOpcode::BuildTernary),
        (0x43, ExvmOpcode::BuildRange),
        (0x60, ExvmOpcode::BuildIdentifier),
        (0x61, ExvmOpcode::BuildNumber),
        (0x62, ExvmOpcode::BuildCurrentAddress),
        (0x63, ExvmOpcode::ParseGrouping),
        (0x64, ExvmOpcode::ParseList),
        (0x65, ExvmOpcode::ParseStructLiteralIfPresent),
        (0x66, ExvmOpcode::ParsePostfixChain),
        (0x67, ExvmOpcode::BuildString),
        (0x68, ExvmOpcode::BuildPlaceholder),
        (0x69, ExvmOpcode::BuildRegister),
        (0x6A, ExvmOpcode::ParseCall),
        (0x70, ExvmOpcode::EmitDiag),
        (0x72, ExvmOpcode::Fail),
    ];

    for (byte, opcode) in opcodes {
        assert_eq!(ExvmOpcode::from_u8(byte), Some(opcode));
        assert_eq!(opcode as u8, byte);
    }
    assert_eq!(ExvmOpcode::from_u8(0xFF), None);
}

#[test]
fn expr_parser_vm_current_operator_kind_from_u8_round_trip_and_unknown_rejection() {
    let kinds = [
        (0x01, ExvmOperatorKind::Plus),
        (0x02, ExvmOperatorKind::Minus),
        (0x03, ExvmOperatorKind::Multiply),
        (0x04, ExvmOperatorKind::Divide),
        (0x05, ExvmOperatorKind::Mod),
        (0x06, ExvmOperatorKind::Power),
        (0x07, ExvmOperatorKind::BitNot),
        (0x08, ExvmOperatorKind::LogicNot),
        (0x09, ExvmOperatorKind::Lt),
        (0x0A, ExvmOperatorKind::Gt),
        (0x0B, ExvmOperatorKind::Shl),
        (0x0C, ExvmOperatorKind::Shr),
        (0x0D, ExvmOperatorKind::Eq),
        (0x0E, ExvmOperatorKind::Ne),
        (0x0F, ExvmOperatorKind::Ge),
        (0x10, ExvmOperatorKind::Le),
        (0x11, ExvmOperatorKind::BitAnd),
        (0x12, ExvmOperatorKind::BitOr),
        (0x13, ExvmOperatorKind::BitXor),
        (0x14, ExvmOperatorKind::LogicAnd),
        (0x15, ExvmOperatorKind::LogicOr),
        (0x16, ExvmOperatorKind::LogicXor),
        (0x17, ExvmOperatorKind::Range),
        (0x18, ExvmOperatorKind::RangeInclusive),
    ];

    for (byte, kind) in kinds {
        assert_eq!(ExvmOperatorKind::from_u8(byte), Some(kind));
        assert_eq!(kind as u8, byte);
    }
    assert_eq!(ExvmOperatorKind::from_u8(0x00), None);
    assert_eq!(ExvmOperatorKind::from_u8(0xFF), None);
}

#[test]
fn expr_parser_vm_current_token_kind_from_u8_round_trip_and_unknown_rejection() {
    let kinds = [
        (0x01, ExvmTokenKind::Number),
        (0x02, ExvmTokenKind::Identifier),
        (0x03, ExvmTokenKind::Dollar),
        (0x04, ExvmTokenKind::OpenParen),
        (0x05, ExvmTokenKind::CloseParen),
        (0x06, ExvmTokenKind::Question),
        (0x07, ExvmTokenKind::Colon),
        (0x08, ExvmTokenKind::OpenBrace),
        (0x09, ExvmTokenKind::String),
        (0x0A, ExvmTokenKind::Register),
        (0x0B, ExvmTokenKind::Dot),
    ];

    for (byte, kind) in kinds {
        assert_eq!(ExvmTokenKind::from_u8(byte), Some(kind));
        assert_eq!(kind as u8, byte);
    }
    assert_eq!(ExvmTokenKind::from_u8(0x00), None);
    assert_eq!(ExvmTokenKind::from_u8(0xFF), None);
}

#[test]
fn decode_malformed_count_stress_never_panics_and_returns_errors() {
    let cpus = encode_cpus_chunk(&sample_cpus()).expect("cpus");
    let dials = encode_dial_chunk(&sample_dialects()).expect("dial");
    let regs = encode_regs_chunk(&[]).expect("regs");
    let forms = encode_form_chunk(&[]).expect("form");
    let tabl = encode_tabl_chunk(&[]).expect("tabl");

    let mut seed = 0xC0FF_EE01u32;
    for _ in 0..128 {
        seed = seed.wrapping_mul(1664525).wrapping_add(1013904223);
        let mut fams = Vec::new();
        write_u32(&mut fams, seed);

        let chunks = vec![
            (CHUNK_FAMS, fams),
            (CHUNK_CPUS, cpus.clone()),
            (CHUNK_DIAL, dials.clone()),
            (CHUNK_REGS, regs.clone()),
            (CHUNK_FORM, forms.clone()),
            (CHUNK_TABL, tabl.clone()),
        ];
        let bytes = encode_container(&chunks).expect("container");

        let result = decode_hierarchy_chunks(&bytes);
        assert!(result.is_err(), "seeded malformed count should fail decode");
        if let Err(error) = result {
            assert!(
                matches!(
                    error,
                    OpcpuCodecError::InvalidChunkFormat { .. }
                        | OpcpuCodecError::UnexpectedEof { .. }
                        | OpcpuCodecError::CountOutOfRange { .. }
                ),
                "unexpected decoder error variant: {error:?}"
            );
        }
    }
}

#[test]
fn decode_mutated_container_deterministic_fuzz_never_panics() {
    let baseline = encode_hierarchy_chunks(
        &sample_families(),
        &sample_cpus(),
        &sample_dialects(),
        &sample_registers(),
        &sample_forms(),
        &sample_tables(),
    )
    .expect("baseline encode should succeed");

    let mut seed = 0xD1CE_BA11u32;
    for _ in 0..256 {
        seed = seed.wrapping_mul(1664525).wrapping_add(1013904223);
        let mut mutated = baseline.clone();
        let index = (seed as usize) % mutated.len();

        seed = seed.wrapping_mul(1664525).wrapping_add(1013904223);
        let mask = ((seed as u8) | 1).wrapping_add(0x3d);
        mutated[index] ^= mask;

        if mutated.len() > 12 && (seed & 1) == 0 {
            let trim = (seed as usize % 8) + 1;
            mutated.truncate(mutated.len().saturating_sub(trim));
        }

        let first = decode_hierarchy_chunks(&mutated);
        let second = decode_hierarchy_chunks(&mutated);

        match (first, second) {
            (Ok(left), Ok(right)) => {
                assert_eq!(left.families.len(), right.families.len());
                assert_eq!(left.cpus.len(), right.cpus.len());
                assert_eq!(left.dialects.len(), right.dialects.len());
                assert_eq!(left.forms.len(), right.forms.len());
                assert_eq!(left.tables.len(), right.tables.len());
            }
            (Err(left), Err(right)) => {
                assert_eq!(left.code(), right.code());
            }
            (left, right) => {
                panic!("decode outcome changed for same bytes: first={left:?}, second={right:?}")
            }
        }
    }
}

proptest! {
    #![proptest_config(ProptestConfig {
        cases: 96,
        .. ProptestConfig::default()
    })]

    #[test]
    fn decode_property_harness_is_deterministic_for_arbitrary_bytes(
        bytes in proptest::collection::vec(any::<u8>(), 0..4096)
    ) {
        let first = decode_hierarchy_chunks(&bytes);
        let second = decode_hierarchy_chunks(&bytes);

        match (first, second) {
            (Ok(left), Ok(right)) => {
                prop_assert_eq!(left.families.len(), right.families.len());
                prop_assert_eq!(left.cpus.len(), right.cpus.len());
                prop_assert_eq!(left.dialects.len(), right.dialects.len());
                prop_assert_eq!(left.forms.len(), right.forms.len());
                prop_assert_eq!(left.tables.len(), right.tables.len());
                prop_assert_eq!(left.selectors.len(), right.selectors.len());
                prop_assert_eq!(left.value_programs.len(), right.value_programs.len());
                prop_assert_eq!(left.operand_record_programs.len(), right.operand_record_programs.len());
                prop_assert_eq!(left.selector_programs.len(), right.selector_programs.len());
                prop_assert_eq!(left.state_programs.len(), right.state_programs.len());
            }
            (Err(left), Err(right)) => {
                prop_assert_eq!(left.code(), right.code());
            }
            (left, right) => {
                prop_assert!(
                    false,
                    "decode outcome changed for same bytes: first={left:?}, second={right:?}"
                );
            }
        }
    }

    #[test]
    fn value_program_validator_is_deterministic_for_arbitrary_bytes(
        bytes in proptest::collection::vec(any::<u8>(), 0..512)
    ) {
        let first = validate_value_program(VALUE_VM_OPCODE_VERSION_V1, &bytes);
        let second = validate_value_program(VALUE_VM_OPCODE_VERSION_V1, &bytes);
        prop_assert_eq!(first, second);
    }

    #[test]
    fn operand_record_validator_is_deterministic_for_arbitrary_bytes(
        bytes in proptest::collection::vec(any::<u8>(), 0..512)
    ) {
        let first = validate_operand_record_program(OPERAND_RECORD_VM_VERSION_V1, &bytes);
        let second = validate_operand_record_program(OPERAND_RECORD_VM_VERSION_V1, &bytes);
        prop_assert_eq!(first, second);
    }

    #[test]
    fn selector_program_validator_is_deterministic_for_arbitrary_bytes(
        bytes in proptest::collection::vec(any::<u8>(), 0..512)
    ) {
        let first = validate_selector_program(SELECTOR_VM_OPCODE_VERSION_V1, &bytes);
        let second = validate_selector_program(SELECTOR_VM_OPCODE_VERSION_V1, &bytes);
        prop_assert_eq!(first, second);
    }

    #[test]
    fn state_program_validator_is_deterministic_for_arbitrary_bytes(
        bytes in proptest::collection::vec(any::<u8>(), 0..512)
    ) {
        let first = validate_state_program(STATE_VM_OPCODE_VERSION_V1, &bytes);
        let second = validate_state_program(STATE_VM_OPCODE_VERSION_V1, &bytes);
        prop_assert_eq!(first, second);
    }

    #[test]
    fn encoding_program_validator_is_deterministic_for_arbitrary_bytes(
        bytes in proptest::collection::vec(any::<u8>(), 0..512)
    ) {
        let first = validate_semantic_program(SemanticProgramKind::Encoding, &bytes);
        let second = validate_semantic_program(SemanticProgramKind::Encoding, &bytes);
        prop_assert_eq!(first, second);
    }
}

fn sample_state_program() -> StateProgramDescriptor {
    StateProgramDescriptor {
        owner: ScopedOwner::Family("mos6502".to_string()),
        id: "runtime".to_string(),
        opcode_version: STATE_VM_OPCODE_VERSION_V1,
        program: compile_state_program(&StateProgramSpec {
            profiles: vec!["base".to_string(), "extended".to_string()],
            keys: vec![StateKeySpec {
                id: "mode".to_string(),
                default: 0,
                overrides: vec![("extended".to_string(), 1)],
            }],
            directives: vec![StateDirectiveSpec {
                id: "mode".to_string(),
                shape: StateDirectiveShape::Named,
                options: vec![StateOptionSpec {
                    names: vec![],
                    scalar_atoms: false,
                    rules: vec![StateDirectiveRuleSpec {
                        names: vec!["on".to_string()],
                        scalar: None,
                        allowed_profiles: vec!["extended".to_string()],
                        require: None,
                        writes: vec![("mode".to_string(), StateWriteValue::Constant(1))],
                    }],
                }],
            }],
            actions: vec![StateActionSpec {
                head: "select".to_string(),
                opcode: 0x42,
                length: 2,
                offset: 1,
                mask: 1,
                key: "mode".to_string(),
                value: 2,
                require: Some(("mode".to_string(), 1)),
            }],
            capabilities: vec![StateCapabilitySpec {
                id: "extended-mode".to_string(),
                key: "mode".to_string(),
                rules: vec![StateCapabilityRuleSpec {
                    allowed_profiles: vec!["extended".to_string()],
                    allowed_values: vec![1],
                }],
            }],
        })
        .expect("compile sample state program"),
    }
}

#[test]
fn state_program_round_trip_is_canonical_and_compacts_cpu_aliases() {
    let legacy = encode_hierarchy_chunks(
        &sample_families(),
        &sample_cpus(),
        &sample_dialects(),
        &sample_registers(),
        &sample_forms(),
        &sample_tables(),
    )
    .expect("legacy package encode");
    let mut chunks = decode_hierarchy_chunks(&legacy).expect("legacy package decode");
    assert!(chunks.state_programs.is_empty());
    assert_eq!(
        encode_hierarchy_chunks_from_chunks(&chunks).expect("legacy package re-encode"),
        legacy,
        "packages without state programs must retain their canonical bytes"
    );

    chunks.cpus.push(CpuDescriptor {
        id: "m6502".to_string(),
        family_id: "mos6502".to_string(),
        default_dialect: None,
        canonical_cpu_id: Some("6502".to_string()),
    });
    let rich_alias = CpuDescriptor {
        id: "6502-mos".to_string(),
        family_id: "mos6502".to_string(),
        default_dialect: Some("mos".to_string()),
        canonical_cpu_id: Some("6502".to_string()),
    };
    chunks.cpus.push(rich_alias.clone());
    chunks.state_programs = vec![sample_state_program()];
    let encoded = encode_hierarchy_chunks_from_chunks(&chunks).expect("state package encode");
    let toc = parse_toc(&encoded).expect("state package TOC");
    assert!(toc.contains_key(&CHUNK_STVM));
    assert!(toc.contains_key(&CHUNK_CALS));
    let cpus = toc.get(&CHUNK_CPUS).expect("CPUS entry");
    let start = cpus.offset as usize;
    let end = start + cpus.length as usize;
    assert_eq!(
        decode_cpus_chunk(&encoded[start..end])
            .expect("compact canonical CPUS")
            .len(),
        sample_cpus().len() + 1,
        "only aliases exactly representable by CALS may move out of CPUS"
    );

    let decoded = decode_hierarchy_chunks(&encoded).expect("state package decode");
    assert_eq!(decoded.state_programs, vec![sample_state_program()]);
    assert!(decoded
        .cpus
        .iter()
        .any(|cpu| { cpu.id == "m6502" && cpu.canonical_cpu_id.as_deref() == Some("6502") }));
    assert!(
        decoded.cpus.contains(&rich_alias),
        "aliases carrying fields CALS cannot represent must round-trip unchanged"
    );
    assert_eq!(
        encode_hierarchy_chunks_from_chunks(&decoded).expect("canonical state re-encode"),
        encoded
    );
}

#[test]
fn state_program_codec_rejects_unknown_versions_and_malformed_programs() {
    let valid = sample_state_program().program;
    assert!(validate_state_program(STATE_VM_OPCODE_VERSION_V1 + 1, &valid).is_err());
    let action = valid
        .windows(b"select".len())
        .position(|bytes| bytes == b"select")
        .unwrap()
        + b"select".len();
    let argument = valid
        .windows(b"\x02on".len())
        .position(|bytes| bytes == b"\x02on")
        .unwrap()
        + b"\x02on".len();

    for malformed in [
        Vec::new(),
        valid[..valid.len() - 1].to_vec(),
        {
            let mut bytes = valid.clone();
            bytes[action + 2] = 2; // action offset must be inside the instruction
            bytes
        },
        {
            let mut bytes = valid.clone();
            bytes[action + 3] = 0; // action mask must have a set bit
            bytes
        },
        {
            let mut bytes = valid.clone();
            bytes.push(0);
            bytes
        },
        vec![1, 1, b'p', 1, 1, b'k', 0x80, 0, 0, 0, 0xff],
        {
            let mut bytes = valid.clone();
            bytes[argument + 2] = 4; // the profile mask cannot name a third profile
            bytes
        },
        {
            let mut bytes = valid.clone();
            bytes[action + 7] = 1; // action requirement cannot name a second key
            bytes
        },
    ] {
        assert!(
            validate_state_program(STATE_VM_OPCODE_VERSION_V1, &malformed).is_err(),
            "malformed state program must fail closed: {malformed:?}"
        );
    }
}

#[test]
fn semantic_program_round_trip_is_canonical_and_optional() {
    let legacy = encode_hierarchy_chunks(
        &sample_families(),
        &sample_cpus(),
        &sample_dialects(),
        &sample_registers(),
        &sample_forms(),
        &sample_tables(),
    )
    .expect("legacy package encode");
    let mut chunks = decode_hierarchy_chunks(&legacy).expect("legacy package decode");
    assert!(chunks.semantic_programs.is_empty());
    assert_eq!(
        encode_hierarchy_chunks_from_chunks(&chunks).expect("legacy package re-encode"),
        legacy,
        "omitting SEMV must preserve the existing package encoding"
    );

    let program = compile_fixed_semantic_program(&[0x4e, 0x71]);
    chunks.semantic_programs = vec![
        SemanticProgramDescriptor {
            owner: ScopedOwner::Family("MOS6502".to_string()),
            id: "FIXED.NOP".to_string(),
            kind: SemanticProgramKind::Fixed,
            program: compile_fixed_semantic_program(&[0xea]),
        },
        SemanticProgramDescriptor {
            owner: ScopedOwner::Family("motorola68000".to_string()),
            id: "fixed.nop".to_string(),
            kind: SemanticProgramKind::Fixed,
            program: program.clone(),
        },
        SemanticProgramDescriptor {
            owner: ScopedOwner::Family("MOTOROLA68000".to_string()),
            id: "FIXED.NOP".to_string(),
            kind: SemanticProgramKind::Fixed,
            program,
        },
    ];

    let encoded = encode_hierarchy_chunks_from_chunks(&chunks).expect("SEMV package encode");
    let decoded = decode_hierarchy_chunks(&encoded).expect("SEMV package decode");
    assert_eq!(decoded.semantic_programs.len(), 2);
    assert_eq!(decoded.semantic_programs[0].id, "fixed.nop");
    assert_eq!(
        decoded.semantic_programs[0].owner,
        ScopedOwner::Family("mos6502".to_string())
    );
    assert_eq!(
        decoded.semantic_programs[1].program,
        compile_fixed_semantic_program(&[0x4e, 0x71])
    );
    assert_eq!(
        encode_hierarchy_chunks_from_chunks(&decoded).expect("canonical SEMV re-encode"),
        encoded
    );
}

#[test]
fn validate_programs_in_input_order_before_reporting_a_duplicate() {
    fn check(
        rows: &[SemanticProgramDescriptor],
    ) -> Result<Vec<SemanticProgramDescriptor>, OpcpuCodecError> {
        let compact = super::codec::encode_compact_semv_chunk(rows).unwrap();
        super::codec::decode_compact_semv_chunk(&compact)
    }
    let entry = |owner, id: &str| SemanticProgramDescriptor {
        owner,
        id: id.into(),
        kind: SemanticProgramKind::Fixed,
        program: compile_fixed_semantic_program(&[0x01]),
    };
    let mut rows = vec![
        entry(ScopedOwner::Family("Alias".into()), "MÓDE"),
        entry(ScopedOwner::Cpu("Alias".into()), "MÓDE"),
        entry(ScopedOwner::Family("alias".into()), "móde"),
    ];
    assert_eq!(check(&rows).unwrap(), rows);

    rows.push(entry(ScopedOwner::Family("ALIAS".into()), "mÓde"));
    assert!(
        matches!(check(&rows), Err(OpcpuCodecError::InvalidChunkFormat {
        chunk, detail
    }) if chunk == "SEMV" && detail == "duplicate semantic VM program id 'mÓde' in one owner scope")
    );
    rows[3].program = vec![0x7e, SEMANTIC_VM_OP_END];
    assert_eq!(
        check(&rows).unwrap_err().to_string(),
        check(&rows[3..]).unwrap_err().to_string()
    );
    // The full schema validates each record while reading. The compact
    // schema reads the table before validating in ID and program order.
    let mut bad = rows.clone();
    bad[0].id.clear();
    let raw = encode_semv_chunk(&bad).unwrap();
    let malformed = encode_semv_chunk(&bad[3..]).unwrap();
    assert_eq!(
        decode_semv_chunk(&raw).unwrap_err().to_string(),
        decode_semv_chunk(&malformed).unwrap_err().to_string()
    );
    assert!(
        matches!(check(&bad), Err(OpcpuCodecError::InvalidChunkFormat {
        chunk, detail
    }) if chunk == "SEMV" && detail == "semantic VM program id must not be empty")
    );
    rows[3].id.clear();
    assert!(
        matches!(check(&rows), Err(OpcpuCodecError::InvalidChunkFormat {
        chunk, detail
    }) if chunk == "SEMV" && detail == "semantic VM program id must not be empty")
    );
}

#[test]
fn compact_operands_check_semantic_programs_before_required_chunks() {
    fn error(rows: &[([u8; 4], Vec<u8>)]) -> OpcpuCodecError {
        let bytes = super::codec::encode_container(rows).unwrap();
        decode_hierarchy_chunks(&bytes).unwrap_err()
    }
    let missing = error(&[(CHUNK_CPRD, vec![])]);
    assert!(
        matches!(missing, OpcpuCodecError::InvalidChunkFormat { chunk, detail }
        if chunk == "CPRD" && detail == "compact operand records require structured semantic programs")
    );

    for (tag, data) in [
        (CHUNK_CSEM, encode_compact_semv_chunk(&[]).unwrap()),
        (CHUNK_SEMV, encode_semv_chunk(&[]).unwrap()),
    ] {
        assert!(matches!(
            error(&[(CHUNK_CPRD, vec![]), (tag, data)]),
            OpcpuCodecError::InvalidChunkFormat {chunk, detail}
                if chunk == "CPRD" && detail == "compact operand records require a structured encoding program"
        ));
        assert!(matches!(
            error(&[(tag, vec![])]),
            OpcpuCodecError::MissingRequiredChunk {chunk} if chunk == "FAMS"
        ));
        assert!(matches!(
            error(&[(tag, vec![]), (CHUNK_CPRD, vec![])]),
            OpcpuCodecError::UnexpectedEof { .. }
        ));
    }
    assert!(matches!(
        error(&[(CHUNK_CPRD, vec![]),(CHUNK_SEMV, vec![]),(CHUNK_CSEM, vec![])]),
        OpcpuCodecError::InvalidChunkFormat {chunk, detail} if chunk == "CSEM" && detail == "package contains both SEMV and CSEM"
    ));
}

#[test]
fn semantic_program_codec_rejects_malformed_opcodes() {
    for entry in [
        SemanticProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "empty-structured".to_string(),
            kind: SemanticProgramKind::StructuredEncoding,
            program: vec![SEMANTIC_VM_OP_END],
        },
        SemanticProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "invalid-opcode".to_string(),
            kind: SemanticProgramKind::Fixed,
            program: vec![0x7e, SEMANTIC_VM_OP_END],
        },
        SemanticProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "trailing-byte".to_string(),
            kind: SemanticProgramKind::Fixed,
            program: vec![SEMANTIC_VM_OP_END, 0x00],
        },
    ] {
        let payload = encode_semv_chunk(&[entry]).expect("raw SEMV schema encode");
        let error = decode_semv_chunk(&payload).expect_err("invalid SEMV must fail closed");
        assert!(matches!(
            error,
            OpcpuCodecError::InvalidChunkFormat { ref chunk, .. } if chunk == "SEMV"
        ));
    }

    let duplicate_payload = encode_semv_chunk(&[
        SemanticProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "fixed.nop".to_string(),
            kind: SemanticProgramKind::Fixed,
            program: vec![SEMANTIC_VM_OP_END],
        },
        SemanticProgramDescriptor {
            owner: ScopedOwner::Family("MOS6502".to_string()),
            id: "FIXED.NOP".to_string(),
            kind: SemanticProgramKind::Fixed,
            program: compile_fixed_semantic_program(&[0xea]),
        },
    ])
    .expect("raw duplicate SEMV schema encode");
    let duplicate_error =
        decode_semv_chunk(&duplicate_payload).expect_err("duplicate scoped id must fail closed");
    assert!(matches!(
        duplicate_error,
        OpcpuCodecError::InvalidChunkFormat { ref chunk, .. } if chunk == "SEMV"
    ));
}

#[test]
fn encoding_program_v2_round_trips_fields_endian_and_value_constraints() {
    let steps = vec![
        EncodingStep::Literal {
            value: 0x4e71,
            width: 2,
            endian: EncodingEndian::Big,
        },
        EncodingStep::Fields {
            base: 0x4e40,
            width: 2,
            endian: EncodingEndian::Big,
            fields: vec![EncodingFieldSpec {
                input: 0,
                shift: 0,
                bits: 4,
                min: 0,
                max: 15,
            }],
        },
        EncodingStep::Scalar {
            input: 1,
            width: 2,
            endian: EncodingEndian::Little,
            min: -32_768,
            max: 65_535,
        },
    ];
    let program = compile_encoding_program(&steps).expect("compile neutral encoding program");
    assert_eq!(
        decode_encoding_program(ENCODING_VM_OPCODE_VERSION_V1, &program)
            .expect("decode neutral encoding program"),
        steps
    );
    validate_semantic_program(SemanticProgramKind::Encoding, &program)
        .expect("encoding VM v1 accepts canonical encoding program");
}

#[test]
fn encoding_program_v2_rejects_malformed_and_unencodable_fields() {
    let overlapping = compile_encoding_program(&[EncodingStep::Fields {
        base: 0,
        width: 2,
        endian: EncodingEndian::Big,
        fields: vec![
            EncodingFieldSpec {
                input: 0,
                shift: 0,
                bits: 4,
                min: 0,
                max: 15,
            },
            EncodingFieldSpec {
                input: 1,
                shift: 2,
                bits: 4,
                min: 0,
                max: 15,
            },
        ],
    }]);
    assert!(overlapping.is_err());

    let mut malformed = compile_encoding_program(&[EncodingStep::Literal {
        value: 0x1234,
        width: 2,
        endian: EncodingEndian::Big,
    }])
    .expect("compile canonical literal");
    malformed[2] = 7;
    assert!(validate_semantic_program(SemanticProgramKind::Encoding, &malformed).is_err());
    malformed.pop();
    assert!(validate_semantic_program(SemanticProgramKind::Encoding, &malformed).is_err());
}

#[test]
fn encoding_program_v1_round_trips_parameterized_base_and_rejects_unknown_revision() {
    let steps = vec![EncodingStep::InputFields {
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
    }];
    let program = compile_encoding_program(&steps).expect("compile parameterized encoding");
    assert_eq!(
        decode_encoding_program(ENCODING_VM_OPCODE_VERSION_V1, &program)
            .expect("decode parameterized encoding"),
        steps
    );
    validate_semantic_program(SemanticProgramKind::Encoding, &program)
        .expect("encoding VM v1 accepts parameterized encoding program");
    assert!(decode_encoding_program(ENCODING_VM_OPCODE_VERSION_V1 + 1, &program).is_err());

    let mut unsupported = program.clone();
    unsupported[0] = 0x7e;
    assert!(validate_semantic_program(SemanticProgramKind::Encoding, &unsupported).is_err());
}

#[test]
fn encoding_program_v1_round_trips_cpu_neutral_ieee754_integer_conversion() {
    let steps = vec![
        EncodingStep::IntegerToIeee754 {
            input: 0,
            width: 4,
            endian: EncodingEndian::Big,
        },
        EncodingStep::IntegerToIeee754 {
            input: 1,
            width: 8,
            endian: EncodingEndian::Little,
        },
    ];
    let program = compile_encoding_program(&steps).expect("compile encoding VM v1 numeric program");
    assert_eq!(
        decode_encoding_program(ENCODING_VM_OPCODE_VERSION_V1, &program)
            .expect("decode encoding VM v1 numeric program"),
        steps
    );
    validate_semantic_program(SemanticProgramKind::Encoding, &program)
        .expect("encoding VM v1 accepts canonical numeric conversion");
    assert!(decode_encoding_program(ENCODING_VM_OPCODE_VERSION_V1 + 1, &program).is_err());
    assert!(compile_encoding_program(&[EncodingStep::IntegerToIeee754 {
        input: 0,
        width: 2,
        endian: EncodingEndian::Big,
    }])
    .is_err());
}

#[test]
fn structured_encoding_program_v1_round_trips_every_neutral_projection() {
    let steps = vec![
        StructuredEncodingStep::RegisterMask {
            record: 0,
            width: 2,
            endian: EncodingEndian::Big,
            reverse_bits: true,
            classes: vec![RegisterClassProjection {
                class: 2,
                offset: 0,
            }],
        },
        StructuredEncodingStep::RegisterPair {
            record: 1,
            base: 0xa000,
            width: 2,
            endian: EncodingEndian::Big,
            left_shift: 6,
            right_shift: 0,
            bits: 3,
            indirect: Some(false),
        },
        StructuredEncodingStep::FieldSelectors {
            record: 2,
            base: 0x0800,
            width: 2,
            endian: EncodingEndian::Big,
            offset_shift: 6,
            width_shift: 0,
            bits: 5,
            offset_full_width_zero: false,
            width_full_width_zero: true,
        },
        StructuredEncodingStep::CompositeValues {
            record: 3,
            format: 7,
            width: 2,
            endian: EncodingEndian::Little,
            item_bits: 4,
            max_items: 4,
        },
    ];
    let program =
        compile_structured_encoding_program(&steps).expect("compile structured encoding VM v1");
    assert_eq!(
        decode_structured_encoding_program(STRUCTURED_ENCODING_VM_OPCODE_VERSION_V1, &program)
            .expect("decode structured encoding VM v1"),
        steps
    );
    validate_semantic_program(SemanticProgramKind::StructuredEncoding, &program)
        .expect("structured encoding VM v1 validates through the common semantic-program boundary");
}

#[test]
fn structured_encoding_program_v3_rejects_malformed_or_ambiguous_programs() {
    for invalid in [
        vec![],
        vec![1, 0, 3, 0, 0, 0xff],
        vec![1, 0, 2, 9, 0, 0xff],
        vec![1, 0, 2, 0, 2, 0xff],
        vec![2, 0, 2, 0, 0, 0, 0, 0, 0, 0, 3, 3, 0, 0xff],
        vec![4, 0, 1, 0, 1, 0, 5, 2, 0xff],
        vec![1, 0, 2, 0, 0],
        vec![1, 0, 2, 0, 0, 0xff, 0],
    ] {
        assert!(
            validate_structured_encoding_program(
                STRUCTURED_ENCODING_VM_OPCODE_VERSION_V1,
                &invalid
            )
            .is_err(),
            "invalid program unexpectedly accepted: {invalid:?}"
        );
    }

    assert!(
        compile_structured_encoding_program(&[StructuredEncodingStep::FieldSelectors {
            record: 0,
            base: 0,
            width: 2,
            endian: EncodingEndian::Big,
            offset_shift: 0,
            width_shift: 3,
            bits: 5,
            offset_full_width_zero: false,
            width_full_width_zero: false,
        }])
        .is_err()
    );
}

#[test]
fn structured_encoding_program_v3_validation_is_deterministic_for_mutated_bytes() {
    let seed = compile_structured_encoding_program(&[StructuredEncodingStep::RegisterMask {
        record: 0,
        width: 2,
        endian: EncodingEndian::Big,
        reverse_bits: false,
        classes: vec![RegisterClassProjection {
            class: 0,
            offset: 0,
        }],
    }])
    .expect("compile mutation seed");
    for byte in 0_u8..=u8::MAX {
        let mut candidate = seed.clone();
        let index = usize::from(byte) % candidate.len();
        candidate[index] ^= byte;
        let first = validate_structured_encoding_program(
            STRUCTURED_ENCODING_VM_OPCODE_VERSION_V1,
            &candidate,
        );
        let second = validate_structured_encoding_program(
            STRUCTURED_ENCODING_VM_OPCODE_VERSION_V1,
            &candidate,
        );
        assert_eq!(first, second);
    }
}

#[test]
fn fixup_program_v1_round_trips_runtime_bases_placeholders_ranges_and_relocations() {
    let steps = vec![
        FixupEncodingStep {
            input: 0,
            width: 2,
            endian: EncodingEndian::Big,
            base: FixupBase::Position {
                adjustment: 2,
                target_references_only: true,
            },
            range: FixupRange::Signed,
            unresolved: UnresolvedValuePolicy::Placeholder(0),
            relocation: PortableRelocationKind::None,
            transform: None,
        },
        FixupEncodingStep {
            input: 1,
            width: 4,
            endian: EncodingEndian::Little,
            base: FixupBase::Value,
            range: FixupRange::BitPattern,
            unresolved: UnresolvedValuePolicy::Reject,
            relocation: PortableRelocationKind::Absolute,
            transform: None,
        },
    ];
    let program = compile_fixup_program(&steps).expect("compile fixup VM v1");
    assert_eq!(
        decode_fixup_program(FIXUP_VM_OPCODE_VERSION_V1, &program).expect("decode fixup VM v1"),
        steps
    );
    validate_semantic_program(SemanticProgramKind::Fixup, &program)
        .expect("fixup VM v1 validates through the common semantic-program boundary");

    let mut chunks = decode_hierarchy_chunks(
        &encode_hierarchy_chunks(
            &sample_families(),
            &sample_cpus(),
            &sample_dialects(),
            &sample_registers(),
            &sample_forms(),
            &sample_tables(),
        )
        .expect("encode legacy package"),
    )
    .expect("decode legacy package");
    chunks.semantic_programs.push(SemanticProgramDescriptor {
        owner: ScopedOwner::Family("motorola68000".to_string()),
        id: "fix.pc-and-absolute".to_string(),
        kind: SemanticProgramKind::Fixup,
        program,
    });
    let encoded = encode_hierarchy_chunks_from_chunks(&chunks).expect("encode fixup VM v1 package");
    let decoded = decode_hierarchy_chunks(&encoded).expect("decode fixup VM v1 package");
    assert_eq!(decoded.semantic_programs, chunks.semantic_programs);
    assert_eq!(
        encode_hierarchy_chunks_from_chunks(&decoded).expect("canonical fixup VM v1 re-encode"),
        encoded
    );
}

#[test]
fn fixup_program_v1_transformed_round_trips_neutral_post_projection_transforms_and_fails_closed() {
    let steps = vec![
        FixupEncodingStep {
            input: 0,
            width: 2,
            endian: EncodingEndian::Big,
            base: FixupBase::Position {
                adjustment: 0,
                target_references_only: true,
            },
            range: FixupRange::Signed,
            unresolved: UnresolvedValuePolicy::Placeholder(1),
            relocation: PortableRelocationKind::None,
            transform: Some(FixupTransform::AlignedBitOr {
                alignment: 2,
                mask: 1,
            }),
        },
        FixupEncodingStep {
            input: 1,
            width: 1,
            endian: EncodingEndian::Big,
            base: FixupBase::Position {
                adjustment: 2,
                target_references_only: true,
            },
            range: FixupRange::Signed,
            unresolved: UnresolvedValuePolicy::Placeholder(1),
            relocation: PortableRelocationKind::None,
            transform: Some(FixupTransform::RangeMap {
                alignment: 2,
                mappings: vec![
                    FixupRangeMapping {
                        min: -256,
                        max: -132,
                        adjustment: 129,
                    },
                    FixupRangeMapping {
                        min: 128,
                        max: 254,
                        adjustment: -127,
                    },
                ],
            }),
        },
    ];
    let program = compile_fixup_program(&steps).expect("compile fixup VM v1");
    assert_eq!(
        decode_fixup_program(FIXUP_VM_OPCODE_VERSION_V1, &program).expect("decode fixup VM v1"),
        steps
    );
    validate_semantic_program(SemanticProgramKind::Fixup, &program)
        .expect("fixup VM v1 validates through common boundary");
    assert!(decode_fixup_program(FIXUP_VM_OPCODE_VERSION_V1 + 1, &program).is_err());

    let mut chunks = decode_hierarchy_chunks(
        &encode_hierarchy_chunks(
            &sample_families(),
            &sample_cpus(),
            &sample_dialects(),
            &sample_registers(),
            &sample_forms(),
            &sample_tables(),
        )
        .expect("encode legacy package"),
    )
    .expect("decode legacy package");
    chunks.semantic_programs.push(SemanticProgramDescriptor {
        owner: ScopedOwner::Family("motorola68000".to_string()),
        id: "fix.projected".to_string(),
        kind: SemanticProgramKind::Fixup,
        program: program.clone(),
    });
    let encoded = encode_hierarchy_chunks_from_chunks(&chunks).expect("encode fixup VM v1 package");
    let decoded = decode_hierarchy_chunks(&encoded).expect("decode fixup VM v1 package");
    assert_eq!(decoded.semantic_programs, chunks.semantic_programs);
    assert_eq!(
        encode_hierarchy_chunks_from_chunks(&decoded).expect("canonical fixup VM v1 re-encode"),
        encoded
    );

    assert!(validate_fixup_program(FIXUP_VM_OPCODE_VERSION_V1 + 1, &program).is_err());
    for end in 0..program.len() {
        assert!(
            validate_fixup_program(FIXUP_VM_OPCODE_VERSION_V1, &program[..end]).is_err(),
            "truncated fixup program at {end} bytes was accepted"
        );
    }
    let mut invalid_tag = program.clone();
    invalid_tag[16] = 0x7f;
    assert!(validate_fixup_program(FIXUP_VM_OPCODE_VERSION_V1, &invalid_tag).is_err());
    let mut invalid_mask = program;
    invalid_mask[21..25].copy_from_slice(&0x1_0000_u32.to_le_bytes());
    assert!(validate_fixup_program(FIXUP_VM_OPCODE_VERSION_V1, &invalid_mask).is_err());
}

#[test]
fn fixup_program_v1_rejects_malformed_or_unrepresentable_programs() {
    assert!(compile_fixup_program(&[]).is_err());
    assert!(compile_fixup_program(&[FixupEncodingStep {
        input: 0,
        width: 1,
        endian: EncodingEndian::Big,
        base: FixupBase::Value,
        range: FixupRange::Signed,
        unresolved: UnresolvedValuePolicy::Placeholder(128),
        relocation: PortableRelocationKind::None,
        transform: None,
    }])
    .is_err());

    let seed = compile_fixup_program(&[FixupEncodingStep {
        input: 0,
        width: 2,
        endian: EncodingEndian::Big,
        base: FixupBase::Position {
            adjustment: 2,
            target_references_only: true,
        },
        range: FixupRange::Signed,
        unresolved: UnresolvedValuePolicy::Placeholder(0),
        relocation: PortableRelocationKind::None,
        transform: None,
    }])
    .expect("compile malformed seed");
    for index in [2, 3, 4, 9, 14, 15] {
        let mut malformed = seed.clone();
        malformed[index] = 0x7f;
        assert!(
            validate_fixup_program(FIXUP_VM_OPCODE_VERSION_V1, &malformed).is_err(),
            "invalid field at {index} was accepted"
        );
    }
    assert!(validate_fixup_program(FIXUP_VM_OPCODE_VERSION_V1, &seed[..seed.len() - 1]).is_err());
    let mut trailing = seed.clone();
    trailing.push(0);
    assert!(validate_fixup_program(FIXUP_VM_OPCODE_VERSION_V1, &trailing).is_err());
    assert!(validate_fixup_program(FIXUP_VM_OPCODE_VERSION_V1 + 1, &seed).is_err());
}

#[test]
fn fixup_program_v1_validation_is_deterministic_for_mutated_bytes() {
    let seed = compile_fixup_program(&[FixupEncodingStep {
        input: 0,
        width: 4,
        endian: EncodingEndian::Little,
        base: FixupBase::Value,
        range: FixupRange::BitPattern,
        unresolved: UnresolvedValuePolicy::Reject,
        relocation: PortableRelocationKind::Absolute,
        transform: None,
    }])
    .expect("compile fixup mutation seed");
    for byte in 0_u8..=u8::MAX {
        let mut candidate = seed.clone();
        let index = usize::from(byte) % candidate.len();
        candidate[index] ^= byte;
        let first = validate_fixup_program(FIXUP_VM_OPCODE_VERSION_V1, &candidate);
        let second = validate_fixup_program(FIXUP_VM_OPCODE_VERSION_V1, &candidate);
        assert_eq!(first, second);
    }
}

fn branch_program_v5_test_spec() -> BranchProgramSpec {
    BranchProgramSpec {
        opcode_input: 0,
        target_input: 0,
        unresolved_candidate: 1,
        project_provisional_target: false,
        candidates: vec![
            BranchCandidateSpec {
                id: 0,
                automatic_classes: 0,
                opcode_override: None,
                suffix: vec![],
                displacement_width: 1,
                endian: EncodingEndian::Big,
                position_adjustment: 2,
                unresolved_placeholder: 1,
                reserved_values: vec![0],
            },
            BranchCandidateSpec {
                id: 1,
                automatic_classes: 0b11,
                opcode_override: Some(0),
                suffix: vec![0],
                displacement_width: 2,
                endian: EncodingEndian::Big,
                position_adjustment: 2,
                unresolved_placeholder: 0,
                reserved_values: vec![],
            },
            BranchCandidateSpec {
                id: 2,
                automatic_classes: 0b10,
                opcode_override: None,
                suffix: vec![0xff],
                displacement_width: 4,
                endian: EncodingEndian::Big,
                position_adjustment: 2,
                unresolved_placeholder: 0,
                reserved_values: vec![],
            },
        ],
    }
}

#[test]
fn branch_program_v5_round_trips_candidates_and_package_bytes_canonically() {
    let spec = branch_program_v5_test_spec();
    let program = compile_branch_program(&spec).expect("compile branch VM v1");
    assert_eq!(
        decode_branch_program(BRANCH_VM_OPCODE_VERSION_V1, &program).expect("decode branch VM v1"),
        spec
    );
    validate_semantic_program(SemanticProgramKind::Branch, &program)
        .expect("branch VM v1 validates through common boundary");

    let mut chunks = decode_hierarchy_chunks(
        &encode_hierarchy_chunks(
            &sample_families(),
            &sample_cpus(),
            &sample_dialects(),
            &sample_registers(),
            &sample_forms(),
            &sample_tables(),
        )
        .expect("encode legacy package"),
    )
    .expect("decode legacy package");
    chunks.semantic_programs.push(SemanticProgramDescriptor {
        owner: ScopedOwner::Family("motorola68000".to_string()),
        id: "branch.extended".to_string(),
        kind: SemanticProgramKind::Branch,
        program,
    });
    let encoded =
        encode_hierarchy_chunks_from_chunks(&chunks).expect("encode branch VM v1 package");
    let decoded = decode_hierarchy_chunks(&encoded).expect("decode branch VM v1 package");
    assert_eq!(decoded.semantic_programs, chunks.semantic_programs);
    assert_eq!(
        encode_hierarchy_chunks_from_chunks(&decoded).expect("canonical branch VM v1 re-encode"),
        encoded
    );
}

#[test]
fn branch_program_v5_rejects_malformed_or_unrepresentable_programs() {
    let mut duplicate = branch_program_v5_test_spec();
    duplicate.candidates[1].id = duplicate.candidates[0].id;
    assert!(compile_branch_program(&duplicate).is_err());

    let mut no_automatic = branch_program_v5_test_spec();
    for candidate in &mut no_automatic.candidates {
        candidate.automatic_classes = 0;
    }
    assert!(compile_branch_program(&no_automatic).is_err());

    let mut reserved_placeholder = branch_program_v5_test_spec();
    reserved_placeholder.candidates[0].unresolved_placeholder = 0;
    assert!(compile_branch_program(&reserved_placeholder).is_err());

    let seed = compile_branch_program(&branch_program_v5_test_spec()).expect("compile seed");
    for (index, value) in [(0, 0), (3, 9), (4, 0), (7, 9), (7, 0x89), (8, 3), (9, 2)] {
        let mut malformed = seed.clone();
        malformed[index] = value;
        assert!(
            validate_branch_program(BRANCH_VM_OPCODE_VERSION_V1, &malformed).is_err(),
            "invalid field at {index} was accepted"
        );
    }
    assert!(validate_branch_program(BRANCH_VM_OPCODE_VERSION_V1, &seed[..seed.len() - 1]).is_err());
    let mut trailing = seed.clone();
    trailing.push(0);
    assert!(validate_branch_program(BRANCH_VM_OPCODE_VERSION_V1, &trailing).is_err());
    assert!(validate_branch_program(BRANCH_VM_OPCODE_VERSION_V1 + 1, &seed).is_err());
}

#[test]
fn branch_program_v5_validation_is_deterministic_for_mutated_bytes() {
    let seed = compile_branch_program(&branch_program_v5_test_spec()).expect("compile seed");
    for byte in 0_u8..=u8::MAX {
        let mut candidate = seed.clone();
        let index = usize::from(byte) % candidate.len();
        candidate[index] ^= byte;
        let first = validate_branch_program(BRANCH_VM_OPCODE_VERSION_V1, &candidate);
        let second = validate_branch_program(BRANCH_VM_OPCODE_VERSION_V1, &candidate);
        assert_eq!(first, second);
    }
}

#[test]
fn value_program_round_trip_is_canonical_and_optional_for_legacy_packages() {
    let legacy = encode_hierarchy_chunks(
        &sample_families(),
        &sample_cpus(),
        &sample_dialects(),
        &sample_registers(),
        &sample_forms(),
        &sample_tables(),
    )
    .expect("legacy package encode");
    let mut chunks = decode_hierarchy_chunks(&legacy).expect("legacy package decode");
    assert!(chunks.value_programs.is_empty());
    assert_eq!(
        encode_hierarchy_chunks_from_chunks(&chunks).expect("legacy package re-encode"),
        legacy,
        "omitting VALP must preserve the existing package encoding"
    );

    let unsigned = compile_value_program(
        ValueProgramSource::Input(0),
        &[ValueConstraint::UnsignedBits(8)],
    )
    .expect("compile unsigned scalar program");
    chunks.value_programs = vec![
        ValueProgramDescriptor {
            owner: ScopedOwner::Family("MOS6502".to_string()),
            id: "SCALAR.UNSIGNED-BYTE".to_string(),
            opcode_version: VALUE_VM_OPCODE_VERSION_V1,
            program: unsigned.clone(),
        },
        ValueProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "scalar.unsigned-byte".to_string(),
            opcode_version: VALUE_VM_OPCODE_VERSION_V1,
            program: unsigned,
        },
        ValueProgramDescriptor {
            owner: ScopedOwner::Family("intel8080".to_string()),
            id: "scalar.literal-zero".to_string(),
            opcode_version: VALUE_VM_OPCODE_VERSION_V1,
            program: compile_value_program(ValueProgramSource::Literal(0), &[])
                .expect("compile literal scalar program"),
        },
    ];

    let encoded = encode_hierarchy_chunks_from_chunks(&chunks).expect("VALP package encode");
    let decoded = decode_hierarchy_chunks(&encoded).expect("VALP package decode");
    assert_eq!(decoded.value_programs.len(), 2);
    assert_eq!(decoded.value_programs[0].id, "scalar.literal-zero");
    assert_eq!(decoded.value_programs[1].id, "scalar.unsigned-byte");
    assert_eq!(
        encode_hierarchy_chunks_from_chunks(&decoded).expect("canonical VALP re-encode"),
        encoded
    );
}

#[test]
fn value_program_codec_rejects_unknown_versions_and_malformed_values() {
    let invalid_programs = [
        ValueProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "unknown-version".to_string(),
            opcode_version: 2,
            program: vec![VALUE_VM_OP_PUSH_INPUT, 0, VALUE_VM_OP_END],
        },
        ValueProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "missing-source".to_string(),
            opcode_version: VALUE_VM_OPCODE_VERSION_V1,
            program: vec![VALUE_VM_OP_END],
        },
        ValueProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "invalid-width".to_string(),
            opcode_version: VALUE_VM_OPCODE_VERSION_V1,
            program: vec![
                VALUE_VM_OP_PUSH_INPUT,
                0,
                VALUE_VM_OP_REQUIRE_UNSIGNED_BITS,
                0,
                VALUE_VM_OP_END,
            ],
        },
        ValueProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "invalid-range".to_string(),
            opcode_version: VALUE_VM_OPCODE_VERSION_V1,
            program: {
                let mut program = vec![VALUE_VM_OP_PUSH_INPUT, 0, VALUE_VM_OP_REQUIRE_RANGE_I64];
                program.extend_from_slice(&2_i64.to_le_bytes());
                program.extend_from_slice(&1_i64.to_le_bytes());
                program.push(VALUE_VM_OP_END);
                program
            },
        },
        ValueProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "trailing-byte".to_string(),
            opcode_version: VALUE_VM_OPCODE_VERSION_V1,
            program: vec![VALUE_VM_OP_PUSH_INPUT, 0, VALUE_VM_OP_END, 0],
        },
    ];
    for entry in invalid_programs {
        let payload = encode_valp_chunk(&[entry]).expect("raw VALP schema encode");
        let error = decode_valp_chunk(&payload).expect_err("invalid VALP must fail closed");
        assert!(matches!(
            error,
            OpcpuCodecError::InvalidChunkFormat { ref chunk, .. } if chunk == "VALP"
        ));
    }

    let valid = compile_value_program(ValueProgramSource::Input(0), &[])
        .expect("compile duplicate test program");
    let duplicate_payload = encode_valp_chunk(&[
        ValueProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "scalar.value".to_string(),
            opcode_version: VALUE_VM_OPCODE_VERSION_V1,
            program: valid.clone(),
        },
        ValueProgramDescriptor {
            owner: ScopedOwner::Family("MOS6502".to_string()),
            id: "SCALAR.VALUE".to_string(),
            opcode_version: VALUE_VM_OPCODE_VERSION_V1,
            program: valid,
        },
    ])
    .expect("raw duplicate VALP schema encode");
    assert!(decode_valp_chunk(&duplicate_payload).is_err());
}

#[test]
fn value_program_v1_supports_packed_projection_and_rejects_invalid_widths() {
    let program = compile_value_program(
        ValueProgramSource::Input(0),
        &[ValueConstraint::EncodeUpperBoundAsZero(3)],
    )
    .expect("compile packed-field projection");
    assert!(validate_value_program(VALUE_VM_OPCODE_VERSION_V1, &program).is_ok());
    for bits in [0, 63, 64] {
        assert!(compile_value_program(
            ValueProgramSource::Input(0),
            &[ValueConstraint::EncodeUpperBoundAsZero(bits)],
        )
        .is_err());
    }
}

#[test]
fn value_program_v1_round_trips_low_bit_truncation() {
    let mut entry = ValueProgramDescriptor {
        owner: ScopedOwner::Family("example".to_string()),
        id: "scalar.low-bits".to_string(),
        opcode_version: VALUE_VM_OPCODE_VERSION_V1,
        program: vec![0x02, 0, 0x09, 8, 0xff],
    };
    let payload = encode_valp_chunk(std::slice::from_ref(&entry)).unwrap();
    assert_eq!(decode_valp_chunk(&payload).unwrap(), vec![entry.clone()]);

    for program in [
        &[0x02, 0, 0x09][..],
        &[0x02, 0, 0x09, 0, 0xff],
        &[0x02, 0, 0x09, 32, 0xff],
        &[0x09, 8, 0x02, 0, 0xff],
    ] {
        entry.program = program.to_vec();
        let payload = encode_valp_chunk(std::slice::from_ref(&entry)).unwrap();
        assert!(decode_valp_chunk(&payload).is_err(), "{program:?}");
    }
}

#[test]
fn value_program_v1_round_trips_input_field_subtraction() {
    let field = ValueInputField {
        input: 1,
        source_lsb: 16,
        field_width: 8,
        destination_lsb: 16,
        wrap_width: 24,
    };
    let program = compile_value_program(
        ValueProgramSource::Input(0),
        &[ValueConstraint::SubtractInputField(field)],
    )
    .unwrap();
    assert_eq!(program, [0x02, 0, 0x08, 1, 16, 8, 16, 24, 0xff]);
    assert_eq!(ValueInputField::decode(&program[3..8]), Ok(field));

    let mut entry = ValueProgramDescriptor {
        owner: ScopedOwner::Family("example".to_string()),
        id: "scalar.relative-field".to_string(),
        opcode_version: VALUE_VM_OPCODE_VERSION_V1,
        program,
    };
    let payload = encode_valp_chunk(std::slice::from_ref(&entry)).unwrap();
    assert_eq!(decode_valp_chunk(&payload).unwrap(), vec![entry.clone()]);

    for malformed_operands in [
        &[1, 16, 8, 16][..],
        &[1, 16, 0, 16, 24],
        &[1, 25, 8, 16, 24],
        &[1, 16, 8, 17, 24],
        &[1, 16, 8, 16, 0],
        &[1, 16, 8, 16, 32],
    ] {
        entry.program = vec![VALUE_VM_OP_PUSH_INPUT, 0, VALUE_VM_OP_SUBTRACT_INPUT_FIELD];
        entry.program.extend_from_slice(malformed_operands);
        entry.program.push(VALUE_VM_OP_END);
        let payload = encode_valp_chunk(std::slice::from_ref(&entry)).unwrap();
        assert!(
            decode_valp_chunk(&payload).is_err(),
            "{malformed_operands:?}"
        );
    }

    assert!(validate_value_program(
        VALUE_VM_OPCODE_VERSION_V1,
        &[0x08, 1, 16, 8, 16, 24, 0x02, 0, 0xff],
    )
    .is_err());
}

#[test]
fn operand_record_v1_supports_all_current_constructors_and_rejects_other_revisions() {
    let programs: &[&[u8]] = &[
        &[OPERAND_RECORD_OP_REGISTER, 0, OPERAND_RECORD_OP_END],
        &[OPERAND_RECORD_OP_INDIRECT, 0, 2, OPERAND_RECORD_OP_END],
        &[
            OPERAND_RECORD_OP_DISPLACEMENT,
            1,
            0,
            0,
            OPERAND_RECORD_OP_END,
        ],
        &[
            OPERAND_RECORD_OP_INDEXED,
            0,
            0,
            1,
            32,
            8,
            0,
            OPERAND_RECORD_OP_END,
        ],
        &[OPERAND_RECORD_OP_ABSOLUTE, 0, 32, OPERAND_RECORD_OP_END],
        &[OPERAND_RECORD_OP_IMMEDIATE, 0, OPERAND_RECORD_OP_END],
        &[
            OPERAND_RECORD_OP_NESTED_ADDRESS,
            2,
            0,
            u8::MAX,
            0,
            u8::MAX,
            0,
            0,
            0,
            u8::MAX,
            0,
            OPERAND_RECORD_OP_END,
        ],
        &[
            OPERAND_RECORD_OP_REGISTER_PAIR,
            0,
            1,
            1,
            OPERAND_RECORD_OP_END,
        ],
        &[
            OPERAND_RECORD_OP_REGISTER_RANGE,
            0,
            1,
            OPERAND_RECORD_OP_END,
        ],
        &[OPERAND_RECORD_OP_REGISTER_LIST, 0, OPERAND_RECORD_OP_END],
        &[
            OPERAND_RECORD_OP_FIELD,
            0,
            0,
            0,
            1,
            0,
            OPERAND_RECORD_OP_END,
        ],
        &[
            OPERAND_RECORD_OP_COMPOSITE,
            0x34,
            0x12,
            0,
            OPERAND_RECORD_OP_END,
        ],
    ];
    for program in programs {
        validate_operand_record_program(OPERAND_RECORD_VM_VERSION_V1, program)
            .expect("current constructor belongs to the v1 contract");
        for unsupported_revision in [0, 2, 3, u16::MAX] {
            assert!(validate_operand_record_program(unsupported_revision, program).is_err());
        }
    }
    assert!(validate_operand_record_program(
        OPERAND_RECORD_VM_VERSION_V1,
        &[0xFE, OPERAND_RECORD_OP_END],
    )
    .is_err());
}

#[test]
fn operand_record_program_round_trip_is_canonical_and_optional_for_legacy_packages() {
    let legacy = encode_hierarchy_chunks(
        &sample_families(),
        &sample_cpus(),
        &sample_dialects(),
        &sample_registers(),
        &sample_forms(),
        &sample_tables(),
    )
    .expect("legacy package encode");
    let mut chunks = decode_hierarchy_chunks(&legacy).expect("legacy package decode");
    assert!(chunks.operand_record_programs.is_empty());
    assert_eq!(
        encode_hierarchy_chunks_from_chunks(&chunks).expect("legacy package re-encode"),
        legacy
    );

    let program = compile_operand_record_program(OperandRecordProgram::Indirect {
        register_input: 0,
        update: OperandRecordUpdate::Postincrement,
    })
    .expect("compile operand record");
    chunks.operand_record_programs = vec![
        OperandRecordProgramDescriptor {
            owner: ScopedOwner::Family("MOS6502".to_string()),
            id: "OPERAND.INDIRECT".to_string(),
            schema_version: OPERAND_RECORD_VM_VERSION_V1,
            program: program.clone(),
        },
        OperandRecordProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "operand.indirect".to_string(),
            schema_version: OPERAND_RECORD_VM_VERSION_V1,
            program,
        },
        OperandRecordProgramDescriptor {
            owner: ScopedOwner::Cpu("m68080".to_string()),
            id: "operand.composite".to_string(),
            schema_version: OPERAND_RECORD_VM_VERSION_V1,
            program: compile_operand_record_program(OperandRecordProgram::Composite {
                format: 0x1234,
                first_record_input: Some(0),
            })
            .expect("compile composite record"),
        },
    ];
    let encoded = encode_hierarchy_chunks_from_chunks(&chunks).expect("OPRD package encode");
    let decoded = decode_hierarchy_chunks(&encoded).expect("OPRD package decode");
    assert_eq!(decoded.operand_record_programs.len(), 2);
    assert!(decoded
        .operand_record_programs
        .iter()
        .any(|program| program.id == "operand.indirect"));
    assert!(decoded
        .operand_record_programs
        .iter()
        .any(|program| program.id == "operand.composite"));
    assert_eq!(
        encode_hierarchy_chunks_from_chunks(&decoded).expect("canonical OPRD re-encode"),
        encoded
    );
}

#[test]
fn compact_operand_record_chunk_is_lossless_bounded_and_legacy_oprd_stays_available() {
    let make = |id: &str, input| OperandRecordProgramDescriptor {
        owner: ScopedOwner::Family("motorola68000".to_string()),
        id: id.to_string(),
        schema_version: OPERAND_RECORD_VM_VERSION_V1,
        program: compile_operand_record_program(OperandRecordProgram::Register {
            register_input: input,
        })
        .expect("compile compact record"),
    };
    let programs = vec![make("operand.first", 0), make("operand.second", 1)];
    let legacy = encode_oprd_chunk(&programs).expect("encode legacy OPRD");
    assert_eq!(
        decode_oprd_chunk(&legacy).expect("decode legacy OPRD"),
        programs,
        "the existing OPRD representation remains lossless"
    );

    let compact = encode_compact_oprd_chunk(&programs).expect("encode compact OPRD");
    assert!(compact.len() < legacy.len());
    assert_eq!(
        decode_compact_oprd_chunk(&compact).expect("decode compact OPRD"),
        programs
    );

    let mut unsupported = compact.clone();
    unsupported[..2].copy_from_slice(&(COMPACT_OPERAND_RECORD_CHUNK_VERSION_V1 + 1).to_le_bytes());
    assert!(matches!(
        decode_compact_oprd_chunk(&unsupported),
        Err(OpcpuCodecError::InvalidChunkFormat { ref chunk, .. }) if chunk == "CPRD"
    ));

    let mut bad_owner = compact.clone();
    let first_owner_index = 2 + 2 + 1 + 4 + "motorola68000".len() + 4;
    bad_owner[first_owner_index..first_owner_index + 2].copy_from_slice(&u16::MAX.to_le_bytes());
    assert!(decode_compact_oprd_chunk(&bad_owner).is_err());
    assert!(decode_compact_oprd_chunk(&compact[..compact.len() - 1]).is_err());
    let mut trailing = compact.clone();
    trailing.push(0);
    assert!(decode_compact_oprd_chunk(&trailing).is_err());

    let mut chunks = decode_hierarchy_chunks(
        &encode_hierarchy_chunks(
            &sample_families(),
            &sample_cpus(),
            &sample_dialects(),
            &sample_registers(),
            &sample_forms(),
            &sample_tables(),
        )
        .expect("encode package base"),
    )
    .expect("decode package base");
    chunks.operand_record_programs = programs;
    chunks.semantic_programs = vec![SemanticProgramDescriptor {
        owner: ScopedOwner::Family("motorola68000".to_string()),
        id: "enc.mask".to_string(),
        kind: SemanticProgramKind::StructuredEncoding,
        program: compile_structured_encoding_program(&[StructuredEncodingStep::RegisterMask {
            record: 0,
            width: 2,
            endian: EncodingEndian::Big,
            reverse_bits: false,
            classes: vec![RegisterClassProjection {
                class: 0,
                offset: 0,
            }],
        }])
        .expect("compile structured program for compact package"),
    }];
    let encoded = encode_hierarchy_chunks_from_chunks(&chunks).expect("encode compact package");
    let decoded = decode_hierarchy_chunks(&encoded).expect("decode compact package");
    assert_eq!(
        decoded.operand_record_programs,
        chunks.operand_record_programs
    );
    assert_eq!(
        encode_hierarchy_chunks_from_chunks(&decoded).expect("canonical compact re-encode"),
        encoded
    );
}

#[test]
fn compact_mode_selector_chunk_is_versioned_lossless_and_size_triggered() {
    let mut selectors = (0..2_500)
        .map(|index| ModeSelectorDescriptor {
            owner: ScopedOwner::Family("large-family".to_string()),
            mnemonic: format!("OP{index:04}"),
            shape_key: "direct_register".to_string(),
            mode_key: "semantic".to_string(),
            operand_plan:
                "semv.inputs.v1:encoding.shared@indirect_tuple_reg0.item1.class1,reg1.class0,indirect_tuple_value0.item0,indirect_tuple_arity0.value2"
                    .to_string(),
            priority: 1,
            unstable_widen: false,
            width_rank: 0,
        })
        .collect::<Vec<_>>();
    selectors.extend([
        ModeSelectorDescriptor {
            owner: ScopedOwner::Family("large-family".to_string()),
            mnemonic: "BRANCH".to_string(),
            shape_key: "direct".to_string(),
            mode_key: "semantic".to_string(),
            operand_plan: "semv.branch.v1:branch.sized@96,expr0,auto,1".to_string(),
            priority: 0,
            unstable_widen: true,
            width_rank: 0,
        },
        ModeSelectorDescriptor {
            owner: ScopedOwner::Family("large-family".to_string()),
            mnemonic: "SEQUENCE".to_string(),
            shape_key: "register_direct".to_string(),
            mode_key: "semantic".to_string(),
            operand_plan: "semv.sequence.v1:match:_@reg0.class0;encode:fields@lit:20680,reg0.class0;fixup:pc16@target:expr1".to_string(),
            priority: 0,
            unstable_widen: false,
            width_rank: 1,
        },
        ModeSelectorDescriptor {
            owner: ScopedOwner::Cpu("large-cpu".to_string()),
            mnemonic: "STATEFUL".to_string(),
            shape_key: "register".to_string(),
            mode_key: "semantic".to_string(),
            operand_plan: "state.require.v1:feature=1+2?feature.disabled;semv.inputs.v1:encoding.shared@reg0.class0".to_string(),
            priority: 1000,
            unstable_widen: false,
            width_rank: 0,
        },
        ModeSelectorDescriptor {
            owner: ScopedOwner::Cpu("large-cpu".to_string()),
            mnemonic: "REJECTED".to_string(),
            shape_key: "immediate_register".to_string(),
            mode_key: "semantic".to_string(),
            operand_plan:
                "semv.reject.v1:encoding.range@out_of_range0.min-32768.max65535,reg1.class0"
                    .to_string(),
            priority: 0,
            unstable_widen: false,
            width_rank: u8::MAX,
        },
    ]);
    let legacy = encode_msel_chunk(&selectors).expect("encode legacy selector chunk");
    assert!(legacy.len() >= COMPACT_MODE_SELECTOR_THRESHOLD_BYTES);
    let compact = encode_compact_msel_chunk(&selectors).expect("encode compact selector chunk");
    assert!(compact.len() < legacy.len());
    assert_eq!(
        u16::from_le_bytes(compact[..2].try_into().expect("CMSE version")),
        COMPACT_MODE_SELECTOR_CHUNK_VERSION_V7
    );
    assert_eq!(
        decode_compact_msel_chunk(&compact).expect("decode compact selector chunk"),
        selectors
    );

    let mut unsupported = compact.clone();
    unsupported[..2].copy_from_slice(&(COMPACT_MODE_SELECTOR_CHUNK_VERSION_V7 + 1).to_le_bytes());
    assert!(matches!(
        decode_compact_msel_chunk(&unsupported),
        Err(OpcpuCodecError::InvalidChunkFormat { ref chunk, .. }) if chunk == "CMSE"
    ));
    assert!(decode_compact_msel_chunk(&compact[..compact.len() - 1]).is_err());

    let small = encode_hierarchy_chunks_full(
        &sample_families(),
        &sample_cpus(),
        &sample_dialects(),
        &sample_registers(),
        &sample_forms(),
        &sample_tables(),
        &sample_selectors(),
    )
    .expect("encode small legacy-selector package");
    let small_toc = parse_toc(&small).expect("small package TOC");
    assert!(small_toc.contains_key(&CHUNK_MSEL));
    assert!(!small_toc.contains_key(&CHUNK_CMSE));

    let large = encode_hierarchy_chunks_full(
        &sample_families(),
        &sample_cpus(),
        &sample_dialects(),
        &sample_registers(),
        &sample_forms(),
        &sample_tables(),
        &selectors,
    )
    .expect("encode large compact-selector package");
    let large_toc = parse_toc(&large).expect("large package TOC");
    assert!(!large_toc.contains_key(&CHUNK_MSEL));
    assert!(large_toc.contains_key(&CHUNK_CMSE));
    let decoded = decode_hierarchy_chunks(&large).expect("decode large compact-selector package");
    assert_eq!(decoded.selectors.len(), selectors.len());
    assert_eq!(
        encode_hierarchy_chunks_from_chunks(&decoded)
            .expect("canonical compact-selector package re-encode"),
        large
    );
}

#[test]
fn compact_form_chunk_is_versioned_lossless_size_triggered_and_fail_closed() {
    let forms = (0..2_500)
        .map(|index| ScopedFormDescriptor {
            owner: ScopedOwner::Cpu(format!("cpu{}", index % 5)),
            mnemonic: format!("FORM{index:04}"),
        })
        .collect::<Vec<_>>();
    let legacy = encode_form_chunk(&forms).expect("encode legacy form chunk");
    assert!(legacy.len() >= COMPACT_FORM_THRESHOLD_BYTES);
    let compact = encode_compact_form_chunk(&forms).expect("encode compact form chunk");
    assert!(compact.len() < legacy.len());
    assert_eq!(
        decode_compact_form_chunk(&compact).expect("decode compact form chunk"),
        forms
    );

    let mut unsupported = compact.clone();
    unsupported[..2].copy_from_slice(&(COMPACT_FORM_CHUNK_VERSION_V1 + 1).to_le_bytes());
    assert!(matches!(
        decode_compact_form_chunk(&unsupported),
        Err(OpcpuCodecError::InvalidChunkFormat { ref chunk, .. }) if chunk == "CFOR"
    ));
    assert!(decode_compact_form_chunk(&compact[..compact.len() - 1]).is_err());

    let base = encode_hierarchy_chunks(
        &sample_families(),
        &sample_cpus(),
        &sample_dialects(),
        &sample_registers(),
        &sample_forms(),
        &sample_tables(),
    )
    .expect("encode base package");
    let mut chunks = decode_hierarchy_chunks(&base).expect("decode base package");
    chunks.forms = forms;
    let package =
        encode_hierarchy_chunks_from_chunks(&chunks).expect("encode compact-form package");
    let toc = parse_toc(&package).expect("compact-form package TOC");
    assert!(!toc.contains_key(&CHUNK_FORM));
    assert!(toc.contains_key(&CHUNK_CFOR));
    let decoded = decode_hierarchy_chunks(&package).expect("decode compact-form package");
    assert_eq!(decoded.forms.len(), chunks.forms.len());
    assert_eq!(
        encode_hierarchy_chunks_from_chunks(&decoded)
            .expect("canonical compact-form package re-encode"),
        package
    );
}

#[test]
fn compact_table_indices_preserve_wire_order_and_utf8_boundaries() {
    let tables =
        [("aê", "A", 9), ("aé", "a", 3), ("aê", "aé", 9)].map(|(mnemonic, mode_key, byte)| {
            VmProgramDescriptor {
                owner: ScopedOwner::Cpu("c".into()),
                mnemonic: mnemonic.into(),
                mode_key: mode_key.into(),
                program: vec![byte],
            }
        });

    // Strings are sorted by exact spelling. Only the leading ASCII 'a'
    // is a complete shared prefix of the two multibyte names.
    let mut expected = Vec::new();
    write_u16(&mut expected, COMPACT_TABLE_CHUNK_VERSION_V1);
    write_u16(&mut expected, 1);
    encode_scoped_owner(&mut expected, "CTBL", &tables[0].owner).unwrap();
    write_u16(&mut expected, 4);
    for (prefix, suffix) in [(0, "A"), (0, "a"), (1, "é"), (1, "ê")] {
        write_u16(&mut expected, prefix);
        write_string(&mut expected, "CTBL", suffix).unwrap();
    }
    // Programs keep first-use order, including a non-adjacent repeat.
    write_u16(&mut expected, 2);
    for byte in [9, 3] {
        write_u32(&mut expected, 1);
        expected.push(byte);
    }
    write_u32(&mut expected, 3);
    for field in [0, 3, 0, 0, 0, 2, 1, 1, 0, 3, 2, 0] {
        write_u16(&mut expected, field);
    }
    assert_eq!(encode_compact_tabl_chunk(&tables).unwrap(), expected);
}

#[test]
fn compact_table_chunk_is_versioned_lossless_size_triggered_and_fail_closed() {
    let tables = (0..2_500)
        .map(|index| VmProgramDescriptor {
            owner: ScopedOwner::Cpu(format!("cpu{}", index % 5)),
            mnemonic: format!("FORM{index:04}"),
            mode_key: "semantic".to_string(),
            program: if index % 2 == 0 {
                vec![0x01, 0x00, 0xff]
            } else {
                vec![0x01, 0x01, 0xff]
            },
        })
        .collect::<Vec<_>>();
    let legacy = encode_tabl_chunk(&tables).expect("encode legacy table chunk");
    assert!(legacy.len() >= COMPACT_TABLE_THRESHOLD_BYTES);
    let compact = encode_compact_tabl_chunk(&tables).expect("encode compact table chunk");
    assert!(compact.len() < legacy.len());
    assert_eq!(
        decode_compact_tabl_chunk(&compact).expect("decode compact table chunk"),
        tables
    );

    let mut unsupported = compact.clone();
    unsupported[..2].copy_from_slice(&(COMPACT_TABLE_CHUNK_VERSION_V1 + 1).to_le_bytes());
    assert!(matches!(
        decode_compact_tabl_chunk(&unsupported),
        Err(OpcpuCodecError::InvalidChunkFormat { ref chunk, .. }) if chunk == "CTBL"
    ));
    assert!(decode_compact_tabl_chunk(&compact[..compact.len() - 1]).is_err());

    let conflict = encode_container(&[
        (
            CHUNK_FAMS,
            encode_fams_chunk(&sample_families()).expect("FAMS"),
        ),
        (CHUNK_CPUS, encode_cpus_chunk(&sample_cpus()).expect("CPUS")),
        (
            CHUNK_DIAL,
            encode_dial_chunk(&sample_dialects()).expect("DIAL"),
        ),
        (
            CHUNK_REGS,
            encode_regs_chunk(&sample_registers()).expect("REGS"),
        ),
        (CHUNK_FORM, encode_form_chunk(&[]).expect("FORM")),
        (CHUNK_TABL, legacy.clone()),
        (CHUNK_CTBL, compact.clone()),
    ])
    .expect("encode conflicting table package");
    assert!(matches!(
        decode_hierarchy_chunks(&conflict),
        Err(OpcpuCodecError::InvalidChunkFormat { ref chunk, .. }) if chunk == "CTBL"
    ));

    let base = encode_hierarchy_chunks(
        &sample_families(),
        &sample_cpus(),
        &sample_dialects(),
        &sample_registers(),
        &sample_forms(),
        &sample_tables(),
    )
    .expect("encode base package");
    let mut chunks = decode_hierarchy_chunks(&base).expect("decode base package");
    chunks.tables = tables;
    let package =
        encode_hierarchy_chunks_from_chunks(&chunks).expect("encode compact-table package");
    let toc = parse_toc(&package).expect("compact-table package TOC");
    assert!(!toc.contains_key(&CHUNK_TABL));
    assert!(toc.contains_key(&CHUNK_CTBL));
    let decoded = decode_hierarchy_chunks(&package).expect("decode compact-table package");
    assert_eq!(decoded.tables.len(), chunks.tables.len());
    assert_eq!(
        encode_hierarchy_chunks_from_chunks(&decoded)
            .expect("canonical compact-table package re-encode"),
        package
    );
}

#[test]
fn compact_semantic_program_chunk_is_versioned_lossless_and_size_triggered() {
    let body = compile_encoding_program(&[EncodingStep::Literal {
        value: 0x4e71,
        width: 2,
        endian: EncodingEndian::Big,
    }])
    .expect("compile shared semantic body");
    let programs = (0..1_500)
        .map(|index| SemanticProgramDescriptor {
            owner: ScopedOwner::Family("large-family".to_string()),
            id: format!("encoding.program.{index:04}"),
            kind: SemanticProgramKind::Encoding,
            program: body.clone(),
        })
        .collect::<Vec<_>>();
    let legacy = encode_semv_chunk(&programs).expect("encode legacy semantic programs");
    assert!(legacy.len() >= COMPACT_SEMANTIC_PROGRAM_THRESHOLD_BYTES);
    let compact = encode_compact_semv_chunk(&programs).expect("encode compact semantic programs");
    assert!(compact.len() < legacy.len());
    assert_eq!(
        decode_compact_semv_chunk(&compact).expect("decode compact semantic programs"),
        programs
    );

    let mut unsupported = compact.clone();
    unsupported[..2]
        .copy_from_slice(&(COMPACT_SEMANTIC_PROGRAM_CHUNK_VERSION_V1 + 1).to_le_bytes());
    assert!(matches!(
        decode_compact_semv_chunk(&unsupported),
        Err(OpcpuCodecError::InvalidChunkFormat { ref chunk, .. }) if chunk == "CSEM"
    ));
    assert!(decode_compact_semv_chunk(&compact[..compact.len() - 1]).is_err());

    let base = encode_hierarchy_chunks(
        &sample_families(),
        &sample_cpus(),
        &sample_dialects(),
        &sample_registers(),
        &sample_forms(),
        &sample_tables(),
    )
    .expect("encode base package");
    let mut small_chunks = decode_hierarchy_chunks(&base).expect("decode base package");
    small_chunks.semantic_programs = vec![SemanticProgramDescriptor {
        owner: ScopedOwner::Family("mos6502".to_string()),
        id: "encoding.small".to_string(),
        kind: SemanticProgramKind::Encoding,
        program: body.clone(),
    }];
    let small = encode_hierarchy_chunks_from_chunks(&small_chunks)
        .expect("encode small legacy-semantic package");
    let small_toc = parse_toc(&small).expect("small semantic package TOC");
    assert!(small_toc.contains_key(&CHUNK_SEMV));
    assert!(!small_toc.contains_key(&CHUNK_CSEM));

    let mut chunks = decode_hierarchy_chunks(&base).expect("decode base package");
    chunks.semantic_programs = programs;
    let large = encode_hierarchy_chunks_from_chunks(&chunks)
        .expect("encode large compact-semantic package");
    let toc = parse_toc(&large).expect("compact-semantic package TOC");
    assert!(!toc.contains_key(&CHUNK_SEMV));
    assert!(toc.contains_key(&CHUNK_CSEM));
    let decoded = decode_hierarchy_chunks(&large).expect("decode compact-semantic package");
    assert_eq!(decoded.semantic_programs.len(), 1_500);
    assert_eq!(
        encode_hierarchy_chunks_from_chunks(&decoded)
            .expect("canonical compact-semantic package re-encode"),
        large
    );
}

#[test]
fn selector_program_round_trip_is_canonical_and_optional_for_legacy_packages() {
    let legacy = encode_hierarchy_chunks(
        &sample_families(),
        &sample_cpus(),
        &sample_dialects(),
        &sample_registers(),
        &sample_forms(),
        &sample_tables(),
    )
    .expect("legacy package encode");
    let mut chunks = decode_hierarchy_chunks(&legacy).expect("legacy package decode");
    assert!(chunks.selector_programs.is_empty());
    assert_eq!(
        encode_hierarchy_chunks_from_chunks(&chunks).expect("legacy package re-encode"),
        legacy
    );

    let program = compile_selector_program(
        SelectorProgramMatcher::Exact(vec!["ALIAS".to_string()]),
        SelectorProgramOutcome::Target("canonical".to_string()),
    )
    .expect("compile selector program");
    let map_program = compile_selector_map_program(&[
        ("FIRST".to_string(), "one".to_string()),
        ("SECOND".to_string(), "two".to_string()),
    ])
    .expect("compile selector map program");
    chunks.selector_programs = vec![
        SelectorProgramDescriptor {
            owner: ScopedOwner::Family("MOS6502".to_string()),
            id: "ALIAS.SELECT".to_string(),
            opcode_version: SELECTOR_VM_OPCODE_VERSION_V1,
            priority: 10,
            cpu_allow_list: None,
            program: program.clone(),
        },
        SelectorProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "alias.select".to_string(),
            opcode_version: SELECTOR_VM_OPCODE_VERSION_V1,
            priority: 10,
            cpu_allow_list: None,
            program,
        },
        SelectorProgramDescriptor {
            owner: ScopedOwner::Cpu("m65c02".to_string()),
            id: "alias.map".to_string(),
            opcode_version: SELECTOR_VM_OPCODE_VERSION_V1,
            priority: 0,
            cpu_allow_list: Some(vec!["M65C02".to_string(), "m65c02".to_string()]),
            program: map_program,
        },
    ];
    let encoded = encode_hierarchy_chunks_from_chunks(&chunks).expect("SLCT package encode");
    let decoded = decode_hierarchy_chunks(&encoded).expect("SLCT package decode");
    assert_eq!(decoded.selector_programs.len(), 2);
    assert!(decoded
        .selector_programs
        .iter()
        .any(|program| program.id == "alias.select"));
    assert!(decoded
        .selector_programs
        .iter()
        .any(|program| program.id == "alias.map"));
    assert_eq!(
        decoded
            .selector_programs
            .iter()
            .find(|program| program.id == "alias.map")
            .and_then(|program| program.cpu_allow_list.as_ref()),
        Some(&vec!["m65c02".to_string()])
    );
    assert_eq!(
        encode_hierarchy_chunks_from_chunks(&decoded).expect("canonical SLCT re-encode"),
        encoded
    );
}

#[test]
fn selector_program_codec_rejects_unknown_versions_and_malformed_programs() {
    let valid = compile_selector_program(
        SelectorProgramMatcher::Exact(vec!["alias".to_string()]),
        SelectorProgramOutcome::Target("target".to_string()),
    )
    .expect("compile selector program");
    for entry in [
        SelectorProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "unknown-version".to_string(),
            opcode_version: SELECTOR_VM_OPCODE_VERSION_V1 + 1,
            priority: 0,
            cpu_allow_list: None,
            program: valid.clone(),
        },
        SelectorProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "missing-target".to_string(),
            opcode_version: SELECTOR_VM_OPCODE_VERSION_V1,
            priority: 0,
            cpu_allow_list: None,
            program: vec![SELECTOR_VM_OP_MATCH_EXACT, 1, 1, b'a', SELECTOR_VM_OP_END],
        },
        SelectorProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "trailing".to_string(),
            opcode_version: SELECTOR_VM_OPCODE_VERSION_V1,
            priority: 0,
            cpu_allow_list: None,
            program: {
                let mut bytes = valid.clone();
                bytes.push(0);
                bytes
            },
        },
        SelectorProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "duplicate-map-input".to_string(),
            opcode_version: SELECTOR_VM_OPCODE_VERSION_V1,
            priority: 0,
            cpu_allow_list: None,
            program: vec![
                SELECTOR_VM_OP_MAP_EXACT,
                2,
                1,
                b'a',
                1,
                b'x',
                1,
                b'A',
                1,
                b'y',
                SELECTOR_VM_OP_END,
            ],
        },
        SelectorProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "duplicate-suffix-input".to_string(),
            opcode_version: SELECTOR_VM_OPCODE_VERSION_V1,
            priority: 0,
            cpu_allow_list: None,
            program: vec![
                SELECTOR_VM_OP_REWRITE_SUFFIX,
                2,
                1,
                b'a',
                1,
                b'x',
                1,
                b'A',
                1,
                b'y',
                1,
                b'.',
                2,
                b'.',
                b's',
                2,
                b'.',
                b'b',
                1,
                b'd',
                SELECTOR_VM_OP_END,
            ],
        },
    ] {
        let payload = encode_slct_chunk(&[entry]).expect("raw SLCT schema encode");
        let error = decode_slct_chunk(&payload).expect_err("invalid SLCT must fail closed");
        assert!(matches!(
            error,
            OpcpuCodecError::InvalidChunkFormat { ref chunk, .. } if chunk == "SLCT"
        ));
    }
}

#[test]
fn operand_record_codec_rejects_unknown_versions_and_malformed_records() {
    for entry in [
        OperandRecordProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "unknown-version".to_string(),
            schema_version: OPERAND_RECORD_VM_VERSION_V1 + 1,
            program: vec![OPERAND_RECORD_OP_REGISTER, 0, OPERAND_RECORD_OP_END],
        },
        OperandRecordProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "bad-update".to_string(),
            schema_version: OPERAND_RECORD_VM_VERSION_V1,
            program: vec![OPERAND_RECORD_OP_INDIRECT, 0, 3, OPERAND_RECORD_OP_END],
        },
        OperandRecordProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "bad-width".to_string(),
            schema_version: OPERAND_RECORD_VM_VERSION_V1,
            program: vec![OPERAND_RECORD_OP_ABSOLUTE, 0, 7, OPERAND_RECORD_OP_END],
        },
        OperandRecordProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "bad-base".to_string(),
            schema_version: OPERAND_RECORD_VM_VERSION_V1,
            program: vec![
                OPERAND_RECORD_OP_DISPLACEMENT,
                2,
                0,
                0,
                OPERAND_RECORD_OP_END,
            ],
        },
        OperandRecordProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "bad-scale".to_string(),
            schema_version: OPERAND_RECORD_VM_VERSION_V1,
            program: vec![
                OPERAND_RECORD_OP_INDEXED,
                1,
                0,
                0,
                16,
                0,
                0,
                OPERAND_RECORD_OP_END,
            ],
        },
        OperandRecordProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "truncated".to_string(),
            schema_version: OPERAND_RECORD_VM_VERSION_V1,
            program: vec![OPERAND_RECORD_OP_REGISTER, OPERAND_RECORD_OP_END],
        },
        OperandRecordProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "trailing".to_string(),
            schema_version: OPERAND_RECORD_VM_VERSION_V1,
            program: vec![OPERAND_RECORD_OP_IMMEDIATE, 0, OPERAND_RECORD_OP_END, 0],
        },
        OperandRecordProgramDescriptor {
            owner: ScopedOwner::Cpu("m68080".to_string()),
            id: "truncated-composite".to_string(),
            schema_version: OPERAND_RECORD_VM_VERSION_V1,
            program: vec![OPERAND_RECORD_OP_COMPOSITE, 0, OPERAND_RECORD_OP_END],
        },
        OperandRecordProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "bad-nested-index".to_string(),
            schema_version: OPERAND_RECORD_VM_VERSION_V1,
            program: vec![
                OPERAND_RECORD_OP_NESTED_ADDRESS,
                2,
                0,
                u8::MAX,
                0,
                0,
                0,
                0,
                0,
                u8::MAX,
                0,
                OPERAND_RECORD_OP_END,
            ],
        },
    ] {
        let payload = encode_oprd_chunk(&[entry]).expect("raw OPRD schema encode");
        let error = decode_oprd_chunk(&payload).expect_err("invalid OPRD must fail closed");
        assert!(matches!(
            error,
            OpcpuCodecError::InvalidChunkFormat { ref chunk, .. } if chunk == "OPRD"
        ));
    }

    let valid = compile_operand_record_program(OperandRecordProgram::Immediate { value_input: 0 })
        .expect("compile duplicate record program");
    let duplicate_payload = encode_oprd_chunk(&[
        OperandRecordProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: "operand.immediate".to_string(),
            schema_version: OPERAND_RECORD_VM_VERSION_V1,
            program: valid.clone(),
        },
        OperandRecordProgramDescriptor {
            owner: ScopedOwner::Family("MOS6502".to_string()),
            id: "OPERAND.IMMEDIATE".to_string(),
            schema_version: OPERAND_RECORD_VM_VERSION_V1,
            program: valid,
        },
    ])
    .expect("raw duplicate OPRD schema encode");
    assert!(decode_oprd_chunk(&duplicate_payload).is_err());
}

#[test]
fn parser_chunks_reject_superseded_opcode_version() {
    let mut contract = parser_contract_for_test(ScopedOwner::Cpu("m6502".to_string()));
    let mut encoded = encode_pars_chunk(&[contract.clone()]).unwrap();
    let version_offset =
        4 + 1 + 4 + 5 + 4 + contract.grammar_id.len() + 4 + contract.ast_schema_id.len();
    encoded[version_offset..version_offset + 2].copy_from_slice(&2u16.to_le_bytes());
    assert!(decode_pars_chunk(&encoded)
        .unwrap_err()
        .to_string()
        .contains("unsupported parser opcode version 2"));
    contract.opcode_version = 2;
    assert!(encode_pars_chunk(&[contract]).is_err());
    let mut program = parser_vm_program_for_test(ScopedOwner::Cpu("m6502".to_string()));
    let mut encoded = encode_prvm_chunk(&[program.clone()]).unwrap();
    encoded[14..16].copy_from_slice(&2u16.to_le_bytes());
    assert!(decode_prvm_chunk(&encoded)
        .unwrap_err()
        .to_string()
        .contains("unsupported parser opcode version 2"));
    program.opcode_version = 2;
    assert!(encode_prvm_chunk(&[program]).is_err());
}

#[test]
fn semantic_program_wire_rejects_unknown_kind_and_revision() {
    let descriptor = SemanticProgramDescriptor {
        owner: ScopedOwner::Family("test".to_string()),
        id: "test.fixed".to_string(),
        kind: SemanticProgramKind::Fixed,
        program: compile_fixed_semantic_program(&[0xea]),
    };
    for compact in [false, true] {
        let payload = if compact {
            encode_compact_semv_chunk(std::slice::from_ref(&descriptor)).unwrap()
        } else {
            encode_semv_chunk(std::slice::from_ref(&descriptor)).unwrap()
        };
        // Both wire formats place kind/revision immediately before the length and bytes.
        let kind_offset = payload.len() - descriptor.program.len() - 8;
        for (offset, value) in [(kind_offset, 0xffff_u16), (kind_offset + 2, 2)] {
            let mut invalid = payload.clone();
            invalid[offset..offset + 2].copy_from_slice(&value.to_le_bytes());
            let error = if compact {
                decode_compact_semv_chunk(&invalid)
            } else {
                decode_semv_chunk(&invalid)
            }
            .unwrap_err();
            assert!(error.to_string().contains("unsupported"), "{error}");
        }
    }
}

#[test]
fn fixup_v1_keeps_plain_and_transformed_identity_distinct() {
    let mut step = FixupEncodingStep {
        input: 0,
        width: 2,
        endian: EncodingEndian::Big,
        base: FixupBase::Value,
        range: FixupRange::Signed,
        unresolved: UnresolvedValuePolicy::Reject,
        relocation: PortableRelocationKind::None,
        transform: None,
    };
    let plain = compile_fixup_program(std::slice::from_ref(&step)).unwrap();
    step.transform = Some(FixupTransform::Identity);
    let transformed = compile_fixup_program(std::slice::from_ref(&step)).unwrap();
    assert_eq!(plain[0], 0x01);
    assert_eq!(transformed[0], 0x02);
    assert_eq!(transformed.len(), plain.len() + 1);
    assert_eq!(
        decode_fixup_program(FIXUP_VM_OPCODE_VERSION_V1, &plain).unwrap()[0].transform,
        None
    );
    assert_eq!(
        decode_fixup_program(FIXUP_VM_OPCODE_VERSION_V1, &transformed).unwrap()[0],
        step
    );
}

#[test]
fn container_rejects_superseded_revision_one() {
    let mut bytes = encode_hierarchy_chunks(
        &sample_families(),
        &sample_cpus(),
        &sample_dialects(),
        &sample_registers(),
        &sample_forms(),
        &sample_tables(),
    )
    .unwrap();
    assert_eq!(u16::from_le_bytes(bytes[4..6].try_into().unwrap()), 2);
    bytes[4..6].copy_from_slice(&1_u16.to_le_bytes());
    assert!(matches!(
        decode_hierarchy_chunks(&bytes),
        Err(OpcpuCodecError::UnsupportedVersion { found: 1 })
    ));
}

#[test]
fn encoding_v1_truncated_scalar_headers_are_bounded() {
    for width in [1, 2, 3, 4] {
        for endian in [EncodingEndian::Big, EncodingEndian::Little] {
            let steps = [EncodingStep::TruncatedScalar {
                input: 255,
                width,
                endian,
            }];
            let program = compile_encoding_program(&steps).unwrap();
            assert_eq!(program.len(), 5);
            assert_eq!(
                decode_encoding_program(ENCODING_VM_OPCODE_VERSION_V1, &program).unwrap(),
                steps
            );
            for end in 0..program.len() {
                assert!(
                    validate_encoding_program(ENCODING_VM_OPCODE_VERSION_V1, &program[..end])
                        .is_err()
                );
            }
        }
    }
    for width in [0, 5, 8, 255] {
        assert!(compile_encoding_program(&[EncodingStep::TruncatedScalar {
            input: 0,
            width,
            endian: EncodingEndian::Little,
        }])
        .is_err());
    }
    for malformed in [
        vec![ENCODING_VM_OP_TRUNCATED_SCALAR, 0, 2, 2, ENCODING_VM_OP_END],
        vec![ENCODING_VM_OP_TRUNCATED_SCALAR, 0, 5, 1, ENCODING_VM_OP_END],
        vec![
            ENCODING_VM_OP_TRUNCATED_SCALAR,
            0,
            2,
            1,
            ENCODING_VM_OP_END,
            0,
        ],
    ] {
        assert!(validate_encoding_program(ENCODING_VM_OPCODE_VERSION_V1, &malformed).is_err());
    }
}
