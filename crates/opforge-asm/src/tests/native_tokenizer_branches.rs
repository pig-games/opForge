//! Native branch and rule checks against Rust, plus scratch-capacity contracts.
use super::*;
use vm::portable_contract::{PortableOperatorKind, PortableTokenKind};
use vm::runtime_portable_types::{PortableTokenizeRequest, PortableTokenizerByteStream};

struct Case {
    name: String,
    source: &'static str,
    program: Vec<u8>,
    budget: u32,
    expected: u32,
}

fn cases() -> Vec<Case> {
    let mut cases = Vec::new();
    // READ_CHAR; conditional branch; ADVANCE; END. Successful nonempty
    // cases consume their byte; empty cases exercise the EOF sentinel.
    for (opcode, operand, source, taken) in [
        (8, None, "", true),
        (8, None, "x", false),
        (9, Some(b'x'), "x", true),
        (9, Some(b'y'), "x", false),
        (9, Some(255), "", false),
        (10, Some(2), "x", true),
        (10, Some(4), "x", false),
        (10, Some(255), "x", false),
        (10, Some(2), "", false),
    ] {
        let prefix: Vec<u8> = [Some(1), Some(opcode), operand]
            .into_iter()
            .flatten()
            .collect();
        let mut program = prefix.clone();
        program.extend(u32::MAX.to_le_bytes());
        program.extend([2, 0]);
        cases.push(Case {
            name: format!("invalid-target-{opcode}-{operand:?}-{source:?}"),
            source,
            program,
            budget: 16,
            expected: if taken { 6 } else { 0 },
        });
        for bytes in 0..4 {
            let mut program = prefix.clone();
            program.extend(std::iter::repeat_n(0, bytes));
            cases.push(Case {
                name: format!("truncated-{opcode}-{operand:?}-{source:?}-{bytes}"),
                source,
                program,
                budget: 16,
                expected: 6,
            });
        }
    }
    for budget in [2, 3] {
        // READ_CHAR; JUMP_IF_EOL to END; END. Exactly three logical steps.
        cases.push(Case {
            name: format!("step-boundary-{budget}"),
            source: "",
            program: vec![1, 8, 6, 0, 0, 0, 0],
            budget,
            expected: if budget == 2 { 7 } else { 0 },
        });
    }
    // A bad target distinguishes a taken class branch from a fall-through.
    // Probe the shared single-line classes and unknown IDs without conflating
    // the VM's class IDs with the scanner's permissive number body.
    for (class, source, taken) in [
        (0, "x", false),
        (1, "\t", true),
        (1, " ", true),
        (2, ".", true),
        (2, "_", true),
        (2, "$", false),
        (2, "@", false),
        (3, "$", true),
        (3, "@", true),
        (3, "9", true),
        (3, "'", false),
        (4, "0", true),
        (4, "9", true),
        (4, ":", false),
        (5, "\"", true),
        (5, "'", true),
        (10, "x", false),
    ] {
        cases.push(Case {
            name: format!("class-{class}-{source:?}"),
            source,
            program: vec![1, 10, class, 255, 255, 255, 255, 2, 0],
            budget: 16,
            expected: if taken { 6 } else { 0 },
        });
    }
    cases
}

fn batch() -> (Vec<u8>, Vec<u8>) {
    encode(cases())
}

fn boundary_batch() -> (Vec<u8>, Vec<u8>) {
    // Program and source are adjacent in the guest. The missing numeric flag
    // and missing name suffix would both be valid if taken from the source.
    // With one step, a mistaken read gives budget exhaustion at the next PC.
    let mut cases = Vec::new();
    for (name, source, program, budget, expected) in [
        ("missing-flag", "", vec![19, 0, 1, 0, 0, 10], 1, 6),
        ("missing-suffix", "a", vec![20, b'@', 1, 9, 1], 1, 6),
        ("numeric", "", vec![19, 0, 1, 0, 0, 10, 0, 0], 2, 0),
        ("composed", "", vec![20, b'@', 1, 9, 1, b'a', 0], 2, 0),
        ("end-budget", "", vec![7, 5, 0, 0, 0], 1, 7),
        ("end-fetch", "", vec![7, 5, 0, 0, 0], 2, 6),
        ("truncated-loop", "", vec![7, 0, 0, 0], 1, 6),
        ("back-edge", "", vec![7, 0, 0, 0, 0], 257, 7),
    ] {
        cases.push(Case {
            name: name.into(),
            source,
            program,
            budget,
            expected,
        });
    }
    encode(cases)
}

// The capacity mode gives the VM 14 scratch bytes, independent of the
// portable interpreter's storage. Capture the cursor, committed extent,
// token count and kinds even on failure. No normalization opcodes run.
fn word_scan_batch() -> (Vec<u8>, Vec<u8>) {
    const SCAN_IDENTIFIER: u8 = 15;
    const SCAN_NUMBER: u8 = 16;
    const ADVANCE: u8 = 2;
    const END: u8 = 0;
    const OVERFLOW: u32 = 3;
    const NEWLINE: u32 = 1;
    const ID: u32 = 0;
    const NUMBER: u32 = 2;
    const CAPACITY_AND_KINDS: u16 = 0x5000;

    let id_number = [SCAN_IDENTIFIER, ADVANCE, SCAN_NUMBER, END];
    let number_id = [SCAN_NUMBER, ADVANCE, SCAN_IDENTIFIER, END];
    let cases: [(_, _, _, _, _, &[u32]); 8] = [
        (id_number, "Ab' $123456789A", 0, 15, 14, &[ID, NUMBER]),
        (id_number, "Ab' $123456789AB", OVERFLOW, 4, 3, &[ID]),
        (number_id, "0123456789 AaB'", 0, 15, 14, &[NUMBER, ID]),
        (number_id, "0123456789 AaBC'", OVERFLOW, 11, 10, &[NUMBER]),
        (id_number, "ABCDEF01234567' 1", OVERFLOW, 0, 0, &[]),
        (number_id, "123456789012345 A", OVERFLOW, 0, 0, &[]),
        (number_id, "12 A\r", NEWLINE, 4, 0, &[]),
        (id_number, "\n 1", NEWLINE, 0, 0, &[]),
    ];
    let mut input = (cases.len() as u32).to_be_bytes().to_vec();
    let mut oracle = Vec::new();
    for (program, source, status, cursor, used, kinds) in cases {
        input.extend(4u32.to_be_bytes());
        input.extend((program.len() as u16).to_be_bytes());
        input.extend((CAPACITY_AND_KINDS | source.len() as u16).to_be_bytes());
        input.extend(program);
        input.extend(source.as_bytes());
        if source.len() % 2 == 1 {
            input.push(0);
        }
        let mut record = [u32::MAX; 16];
        record[..8].copy_from_slice(&[status, cursor, used, 0, 0, 0, 0, kinds.len() as u32]);
        record[8..8 + kinds.len()].copy_from_slice(kinds);
        oracle.extend(record.into_iter().flat_map(u32::to_be_bytes));
    }
    (input, oracle)
}

fn encode(cases: Vec<Case>) -> (Vec<u8>, Vec<u8>) {
    let model = load_opasm_model_from_package_bytes(&tkpkg_smoke_package_bytes());
    let template = model
        .resolve_tokenizer_vm_program("m68020", None)
        .unwrap()
        .unwrap();
    let policy = model.resolve_token_policy("m68020", None).unwrap();
    let mut input = (cases.len() as u32).to_be_bytes().to_vec();
    let mut oracle = Vec::new();
    for case in cases {
        let mut program = template.clone();
        program.program = case.program.clone();
        program.limits.max_steps_per_line = case.budget;
        let request = PortableTokenizeRequest {
            family_id: "motorola68000",
            cpu_id: "m68020",
            dialect_id: "motorola68k",
            source_line: case.source,
            source_stream: PortableTokenizerByteStream::from_source_line(case.source),
            line_num: 1,
            token_policy: policy.clone(),
        };
        // Direct generic execution intentionally bypasses automatic dispatch selection.
        let status: u32 = match model.tokenize_with_vm_core(&request, &program) {
            Ok(tokens) => {
                assert!(tokens.is_empty(), "{}", case.name);
                0
            }
            Err(error) => {
                let message = error.to_string();
                if message.contains("step budget exceeded") {
                    7
                } else if message.contains("invalid tokenizer VM composed-name policy") {
                    assert_eq!(case.program.first(), Some(&20), "{}", case.name);
                    6
                } else {
                    assert!(
                        message.contains("truncated") || message.contains("exceeds program length"),
                        "{}: unexpected Rust failure: {message}",
                        case.name
                    );
                    6
                }
            }
        };
        assert_eq!(status, case.expected, "{}", case.name);
        input.extend(case.budget.to_be_bytes());
        input.extend((case.program.len() as u16).to_be_bytes());
        input.extend((case.source.len() as u16).to_be_bytes());
        input.extend(case.program);
        input.extend([case.source.as_bytes().first().copied().unwrap_or(0), 0]);
        oracle.extend(status.to_be_bytes());
    }
    (input, oracle)
}

#[test]
fn tokenizer_branch_live_oracle_covers_boundaries() {
    let (input, oracle) = batch();
    assert!(input.len() < 8192);
    assert_eq!(oracle.len(), 64 * 4);
    let (input, oracle) = boundary_batch();
    assert!(input.len() < 8192);
    assert_eq!(oracle.len(), 8 * 4);
    let (input, oracle) = word_scan_batch();
    assert!(input.len() < 8192);
    assert_eq!(oracle.len(), 8 * 64);
}

#[test]
#[ignore = "requires configured FS-UAE; one bounded fresh native batch"]
fn tokenizer_branch_fs_uae() {
    verify_batch(batch());
}

#[test]
#[ignore = "requires configured FS-UAE; bounded tokenizer operand and step checks"]
fn tokenizer_boundaries_fs_uae() {
    verify_batch(boundary_batch());
}

#[test]
#[ignore = "requires configured FS-UAE; exact-fit and partial scanner records"]
fn tokenizer_word_scan_fs_uae() {
    verify_batch(word_scan_batch());
}

fn verify_batch((input, oracle): (Vec<u8>, Vec<u8>)) {
    let count = u32::from_be_bytes(input[..4].try_into().unwrap());
    match crate::fs_uae_smoke::run_tkvm_branch_harness_from_env(&workspace_root(), &input, &oracle)
        .expect("native tokenizer branch proof")
    {
        crate::fs_uae_smoke::FsUaeSmokeOutcome::Skipped(reason) => {
            panic!("native proof required: {reason}")
        }
        crate::fs_uae_smoke::FsUaeSmokeOutcome::Completed { runs } => {
            assert_eq!(runs.len(), 1);
            assert!(
                runs[0].success && runs[0].protocol_completed && runs[0].exit_code == Some(0),
                "{}\n{}",
                runs[0].stdout,
                runs[0].stderr
            );
            println!("{count} tokenizer cases matched their expected status and records");
        }
    }
}

fn fragment_kind_code(kind: &PortableTokenKind) -> u16 {
    match kind {
        PortableTokenKind::Identifier(_) => 0,
        PortableTokenKind::Register(_) => 1,
        PortableTokenKind::Number { .. } => 2,
        PortableTokenKind::String { .. } => 3,
        PortableTokenKind::Comma => 4,
        PortableTokenKind::Colon => 5,
        PortableTokenKind::Dollar => 6,
        PortableTokenKind::Dot => 7,
        PortableTokenKind::Hash => 8,
        PortableTokenKind::Question => 9,
        PortableTokenKind::OpenBracket => 10,
        PortableTokenKind::CloseBracket => 11,
        PortableTokenKind::OpenBrace => 12,
        PortableTokenKind::CloseBrace => 13,
        PortableTokenKind::OpenParen => 14,
        PortableTokenKind::CloseParen => 15,
        PortableTokenKind::At => 40,
        PortableTokenKind::Operator(op) => {
            let ordered = [
                PortableOperatorKind::Range,
                PortableOperatorKind::RangeInclusive,
                PortableOperatorKind::Plus,
                PortableOperatorKind::Minus,
                PortableOperatorKind::Multiply,
                PortableOperatorKind::Power,
                PortableOperatorKind::Divide,
                PortableOperatorKind::Mod,
                PortableOperatorKind::Shl,
                PortableOperatorKind::Shr,
                PortableOperatorKind::BitNot,
                PortableOperatorKind::LogicNot,
                PortableOperatorKind::BitAnd,
                PortableOperatorKind::BitOr,
                PortableOperatorKind::BitXor,
                PortableOperatorKind::LogicAnd,
                PortableOperatorKind::LogicOr,
                PortableOperatorKind::LogicXor,
                PortableOperatorKind::Eq,
                PortableOperatorKind::Ne,
                PortableOperatorKind::Ge,
                PortableOperatorKind::Gt,
                PortableOperatorKind::Le,
                PortableOperatorKind::Lt,
            ];
            16 + ordered.iter().position(|value| value == op).unwrap() as u16
        }
    }
}

fn fragment_batch() -> (Vec<u8>, Vec<u8>, usize) {
    let model = load_opasm_model_from_package_bytes(&tkpkg_smoke_package_bytes());
    let program = model
        .resolve_tokenizer_vm_program("m68020", None)
        .unwrap()
        .unwrap();
    let policy = model.resolve_token_policy("m68020", None).unwrap();
    // Midpoint boundaries land inside identifiers, escape pairs and punctuation.
    let sources = [
        "",
        "joinedname",
        "a<<b",
        "a**b",
        "a!=b",
        "a..=b",
        "[a,b]",
        "{a,b}",
        "(a,b)",
        "a:b",
        "#42",
        "1_234",
        "$ff",
        "0b1010",
        "\"a;\\\"b\"",
        "'x,y'",
        "a ; ignored, tail",
        "; comment",
    ];
    assert!(program.program.len() <= 256);
    let mut input = ((sources.len() + 1) as u32).to_be_bytes().to_vec();
    let mut oracle = Vec::new();
    for (source, invalid) in sources
        .into_iter()
        .map(|source| (source, false))
        .chain([("untouched", true)])
    {
        let request = PortableTokenizeRequest {
            family_id: "motorola68000",
            cpu_id: "m68020",
            dialect_id: "motorola68k",
            source_line: source,
            source_stream: PortableTokenizerByteStream::from_source_line(source),
            line_num: 1,
            token_policy: policy.clone(),
        };
        let mut tokens = model
            .tokenize_with_vm_core(&request, &program)
            .unwrap_or_else(|error| panic!("fragment oracle {source:?}: {error}"));
        assert!(tokens.len() <= 8, "{source:?}");
        if invalid {
            tokens.clear();
        }
        input.extend(program.limits.max_steps_per_line.to_be_bytes());
        input.extend((program.program.len() as u16).to_be_bytes());
        input.extend(
            ((source.len() as u16) | 0x1800 | if invalid { 0x0400 } else { 0 }).to_be_bytes(),
        );
        input.extend(&program.program);
        input.extend(source.as_bytes());
        input.resize(
            input.len() + (source.len().max(1).next_multiple_of(2) - source.len()),
            0,
        );
        oracle.extend((if invalid { 5u32 } else { 0 }).to_be_bytes());
        oracle.extend((tokens.len() as u32).to_be_bytes());
        for index in 0..8 {
            let kind = tokens
                .get(index)
                .map(|token| u32::from(fragment_kind_code(&token.kind)))
                .unwrap_or(u32::MAX);
            oracle.extend(kind.to_be_bytes());
        }
    }
    (input, oracle, sources.len() + 1)
}

#[test]
fn tokenizer_fragments_live_oracle_covers_joins() {
    let (input, oracle, count) = fragment_batch();
    assert!(input.len() < 8192);
    assert_eq!(oracle.len(), count * 40);
}

#[test]
#[ignore = "requires configured FS-UAE; one bounded fresh native batch"]
fn tokenizer_fragments_fs_uae() {
    let (input, oracle, count) = fragment_batch();
    match crate::fs_uae_smoke::run_tkvm_branch_harness_from_env(&workspace_root(), &input, &oracle)
        .expect("native tokenizer fragment proof")
    {
        crate::fs_uae_smoke::FsUaeSmokeOutcome::Skipped(reason) => {
            panic!("native proof required: {reason}")
        }
        crate::fs_uae_smoke::FsUaeSmokeOutcome::Completed { runs } => {
            assert_eq!(runs.len(), 1);
            assert!(runs[0].success, "{}\n{}", runs[0].stdout, runs[0].stderr);
            println!("{count} tokenizer fragment cases matched the live generic Rust interpreter");
        }
    }
}

#[test]
fn tokenizer_case_policy_live_oracle_preserves_prime_and_source_spans() {
    let model = load_opasm_model_from_package_bytes(&tkpkg_smoke_package_bytes());
    let program = model
        .resolve_tokenizer_vm_program("m68020", None)
        .unwrap()
        .unwrap();
    let default_policy = model.resolve_token_policy("m68020", None).unwrap();
    assert_eq!(default_policy.case_rule, package::TokenCaseRule::AsciiLower);
    let source = "MiXeD AF'";
    for (case_rule, expected) in [
        (package::TokenCaseRule::Preserve, ["MiXeD", "AF'"]),
        (package::TokenCaseRule::AsciiLower, ["mixed", "af'"]),
        (package::TokenCaseRule::AsciiUpper, ["MIXED", "AF'"]),
    ] {
        let mut chunks = package::decode_hierarchy_chunks(&tkpkg_smoke_package_bytes()).unwrap();
        for policy in &mut chunks.token_policies {
            policy.case_rule = case_rule;
        }
        let model = load_opasm_model_from_chunks(chunks);
        let policy = model.resolve_token_policy("m68020", None).unwrap();
        assert_eq!(policy.case_rule, case_rule);
        let request = PortableTokenizeRequest {
            family_id: "motorola68000",
            cpu_id: "m68020",
            dialect_id: "motorola68k",
            source_line: source,
            source_stream: PortableTokenizerByteStream::from_source_line(source),
            line_num: 7,
            token_policy: policy.clone(),
        };
        let generic = model.tokenize_with_vm_core(&request, &program).unwrap();
        let automatic = model
            .tokenize_portable_statement("m68020", None, source, 7)
            .unwrap();
        assert_eq!(generic, automatic, "{case_rule:?}");
        assert_eq!(generic.len(), 2, "{case_rule:?}");
        for ((token, text), (start, end)) in generic.iter().zip(expected).zip([(1, 6), (7, 10)]) {
            assert!(
                matches!(&token.kind, PortableTokenKind::Identifier(value) if value == text),
                "{case_rule:?}: {token:?}"
            );
            assert_eq!(
                (token.span.line, token.span.col_start, token.span.col_end),
                (7, start, end)
            );
        }
    }
}

fn case_policy_batch() -> (Vec<u8>, Vec<u8>) {
    let model = load_opasm_model_from_package_bytes(&tkpkg_smoke_package_bytes());
    let template = model
        .resolve_tokenizer_vm_program("m68020", None)
        .unwrap()
        .unwrap();
    let default_policy = model.resolve_token_policy("m68020", None).unwrap();
    let source = "MiXeD AF'";
    let mut emit_program = vec![3]; // StartLexeme, then explicit Identifier/Register emits.
    for _ in 0..5 {
        emit_program.extend([1, 4, 2]);
    }
    emit_program.extend([5, 0, 2, 3]);
    for _ in 0..3 {
        emit_program.extend([1, 4, 2]);
    }
    emit_program.extend([5, 1, 0]);
    let mut input = 7u32.to_be_bytes().to_vec();
    let mut oracle = Vec::new();
    for (mode, case_rule) in [
        (0u16, package::TokenCaseRule::AsciiLower),
        (1, package::TokenCaseRule::Preserve),
        (2, package::TokenCaseRule::AsciiUpper),
        (3, package::TokenCaseRule::AsciiLower),
    ] {
        for generic_emit in [false, true] {
            if mode == 3 && generic_emit {
                continue;
            }
            let mut program = template.clone();
            if generic_emit {
                program.program = emit_program.clone();
            }
            let mut policy = default_policy.clone();
            policy.case_rule = case_rule;
            let request = PortableTokenizeRequest {
                family_id: "motorola68000",
                cpu_id: "m68020",
                dialect_id: "motorola68k",
                source_line: source,
                source_stream: PortableTokenizerByteStream::from_source_line(source),
                line_num: 1,
                token_policy: policy,
            };
            let tokens = if mode == 3 {
                Vec::new()
            } else {
                model.tokenize_with_vm_core(&request, &program).unwrap()
            };
            input.extend(program.limits.max_steps_per_line.to_be_bytes());
            input.extend((program.program.len() as u16).to_be_bytes());
            input.extend(((source.len() as u16) | 0x0200).to_be_bytes());
            input.extend(mode.to_be_bytes());
            input.extend(&program.program);
            input.extend(source.as_bytes());
            input.push(0); // Even source storage, as required by the native transport.
            oracle.extend((if mode == 3 { 6u32 } else { 0 }).to_be_bytes());
            oracle.extend((tokens.len() as u32).to_be_bytes());
            for index in 0..2 {
                let mut capture = Vec::new();
                if let Some(token) = tokens.get(index) {
                    let text = match &token.kind {
                        PortableTokenKind::Identifier(text) | PortableTokenKind::Register(text) => {
                            text
                        }
                        other => panic!("unexpected policy token: {other:?}"),
                    };
                    capture.extend(u32::from(fragment_kind_code(&token.kind)).to_be_bytes());
                    capture.extend((token.span.col_start as u32).to_be_bytes());
                    capture.extend((token.span.col_end as u32).to_be_bytes());
                    capture.extend((text.len() as u32).to_be_bytes());
                    capture.extend(text.as_bytes());
                }
                capture.resize(32, 0);
                oracle.extend(capture);
            }
        }
    }
    (input, oracle)
}

#[test]
fn tokenizer_case_policy_batch_live_oracle() {
    let (input, oracle) = case_policy_batch();
    assert!(input.len() < 8192);
    assert_eq!(oracle.len(), 7 * 72);
}

#[test]
#[ignore = "requires configured FS-UAE; one bounded fresh native batch"]
fn tokenizer_case_policy_fs_uae() {
    let (input, oracle) = case_policy_batch();
    match crate::fs_uae_smoke::run_tkvm_branch_harness_from_env(&workspace_root(), &input, &oracle)
        .expect("native tokenizer case-policy proof")
    {
        crate::fs_uae_smoke::FsUaeSmokeOutcome::Skipped(reason) => {
            panic!("native proof required: {reason}")
        }
        crate::fs_uae_smoke::FsUaeSmokeOutcome::Completed { runs } => {
            assert_eq!(runs.len(), 1);
            assert!(runs[0].success, "{}\n{}", runs[0].stdout, runs[0].stderr);
            println!("7 tokenizer policy cases matched live Rust spelling, kind and spans");
        }
    }
}

#[test]
fn tokenizer_capsule_carries_resolved_package_case_policy() {
    use vm::runtime_model_core::RuntimeModelCore;
    for (case_rule, wire) in [
        (package::TokenCaseRule::AsciiLower, 0u16),
        (package::TokenCaseRule::Preserve, 1),
        (package::TokenCaseRule::AsciiUpper, 2),
    ] {
        let mut chunks = build_hierarchy_chunks_from_registry(&default_registry()).unwrap();
        for policy in &mut chunks.token_policies {
            policy.case_rule = case_rule;
        }
        let core = RuntimeModelCore::from_chunks(chunks).unwrap();
        let resolved = core.resolve_pipeline("m68020", None).unwrap();
        let capsule = crate::native_runtime_package::prepare_package(&core, &resolved).unwrap();
        let tokenizer = u32::from_be_bytes(capsule[40..44].try_into().unwrap()) as usize;
        let case_rule = tokenizer + crate::native_runtime_package::TOKENIZER_CASE_RULE;
        assert_eq!(
            u16::from_be_bytes(capsule[case_rule..case_rule + 2].try_into().unwrap()),
            wire
        );
    }
}
