//! Exact token-native descriptor proof from live generic TKVM rows and Rust PRVM.
use super::*;
use crate::fs_uae_smoke::hunk;
use opcore::macro_lexical::{SelectedRole, SpellingExtent};
use package::package::{
    macro_descriptor_program, PARSER_VM_MACRO_ENTRY, PARSER_VM_OPCODE_VERSION_V1,
};
use vm::macro_descriptor_vm::{execute_tokens, TokenDescriptorInput};
use vm::portable_contract::{PortableOperatorKind, PortableTokenKind};
use vm::runtime_portable_types::{PortableTokenizeRequest, PortableTokenizerByteStream};

const RESULT_BYTES: usize = 64 * 32;

pub(crate) fn kind_code(kind: &PortableTokenKind) -> u16 {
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

#[derive(Clone)]
struct Case {
    source: String,
    role: SelectedRole,
    capacity: usize,
    budget: usize,
    variation: u8,
    spelling_start: u32,
    call_mode: u16,
    cpu: &'static str,
}

fn case(source: &str, role: SelectedRole) -> Case {
    Case {
        source: source.into(),
        role,
        capacity: 64,
        budget: 4096,
        variation: 0,
        spelling_start: 0,
        call_mode: 0,
        cpu: "m68020",
    }
}

fn batch() -> (Vec<u8>, Vec<u8>, usize) {
    use families::{register_intel8080_family_stack, register_motorola68000_family_stack};
    use registry::registry::ModuleRegistry;
    use vm::runtime_model_core::RuntimeModelCore;

    let mut registry = ModuleRegistry::new();
    register_motorola68000_family_stack(&mut registry);
    register_intel8080_family_stack(&mut registry);
    let model = RuntimeModelCore::from_registry(&registry).unwrap();
    let mut cases = [
        ".emit",
        ".emit  a , [1, 2], {3,4}  ",
        ".emit(a, \"x,y\")",
        "  entry: .emit , #0, Frame.Value(a4)",
        "inside .emit [1,(2,3)],4",
        ".emit ), 7",
        ".emit \"a;\\\"b\", 'x,y' ; ignored, tail",
        ".emit( a, (b,c) )  ; comment",
        ".emit a,,b",
        ".emit,",
        ".emit(a) extra",
        ".emit(a",
        ".EmIt RawName, Standalone=Value",
    ]
    .into_iter()
    .map(|source| case(source, SelectedRole::Call))
    .collect::<Vec<_>>();
    for (source, role) in [
        ("emit .macro first, second=7", SelectedRole::Macro),
        (
            ".macro emit(byte first=[1,2], second=\"x,y\")",
            SelectedRole::Macro,
        ),
        ("  emit: .segment first=1, second= ", SelectedRole::Segment),
        (".macro emit", SelectedRole::Macro),
        ("emit .macro(first)", SelectedRole::Macro),
        (".segment emit(first=1) extra", SelectedRole::Segment),
        (
            ".macro emit(first=\"a=b\", second={2,3}) ; comment",
            SelectedRole::Macro,
        ),
    ] {
        cases.push(case(source, role));
    }
    let mut suffix = case("owned prefix .EmIt RawName ; tail", SelectedRole::Call);
    suffix.spelling_start = "owned prefix ".len() as u32;
    suffix.variation = 17; // select only the suffix's live lexical rows
    cases.push(suffix);
    let mut primed = case(".emit af', bc' ; comment", SelectedRole::Call);
    primed.cpu = "z80";
    cases.push(primed);
    cases.push(case(
        "emit .macro List<Instruction> body",
        SelectedRole::Macro,
    ));
    cases.push(case(
        ".segment emit(x,List<byte> bytes)",
        SelectedRole::Segment,
    ));
    cases.push(case(
        "emit .macro List<Instruction > body",
        SelectedRole::Macro,
    ));
    cases.push(case(
        "emit .macro List<Instruction>body",
        SelectedRole::Macro,
    ));
    let mut limited = case(".emit a,b", SelectedRole::Call);
    limited.capacity = 2;
    cases.push(limited);
    let mut budget = case(".emit a,b", SelectedRole::Call);
    budget.budget = 1;
    cases.push(budget);
    for variation in 1..=16 {
        let mut invalid = case(".emit a,b", SelectedRole::Call);
        invalid.variation = variation;
        if variation == 16 {
            invalid.call_mode = 1;
        }
        cases.push(invalid);
    }
    for n in [63, 64] {
        cases.push(case(
            &format!(".emit {}", vec!["a"; n].join(",")),
            SelectedRole::Call,
        ));
    }
    let count = cases.len();
    let mut input = (count as u32).to_be_bytes().to_vec();
    let mut oracle = Vec::new();
    for case in cases {
        let source = &case.source;
        let pipeline = model.resolve_pipeline(case.cpu, None).unwrap();
        let tokenizer = model
            .resolve_tokenizer_vm_program(case.cpu, None)
            .unwrap()
            .unwrap();
        let request = PortableTokenizeRequest {
            family_id: &pipeline.family_id,
            cpu_id: &pipeline.cpu_id,
            dialect_id: &pipeline.dialect_id,
            source_line: source,
            source_stream: PortableTokenizerByteStream::from_source_line(source),
            line_num: 1,
            token_policy: model.resolve_token_policy(case.cpu, None).unwrap(),
        };
        let acquired = model
            .tokenize_with_vm_core_output(&request, &tokenizer)
            .expect(source);
        let mut tokens = acquired.tokens;
        if case.variation == 17 {
            tokens.retain(|token| token.span.col_start > case.spelling_start as usize);
        }
        match case.variation {
            4 => tokens[0].span.col_end = source.len() + 2,
            5 => {
                tokens[0].span.col_start = 2;
                tokens[0].span.col_end = 2;
            }
            6 => {
                tokens.pop();
            }
            _ => (),
        }
        let mut program = macro_descriptor_program(case.role != SelectedRole::Call);
        match case.variation {
            1 => program[2] = 0x80,
            2 => {
                program.pop();
            }
            3 => program[4] = 0,
            7 => program[0] = 0xf0,
            8 => program.push(0),
            9 => program = vec![0x80, 1],
            10 => program.splice(3..3, [0x80, 1, 15]).for_each(drop),
            11 => program.splice(6..6, [0x81, 1, b',']).for_each(drop),
            12 => program = vec![0x83, 0],
            13 => program.insert(program.len() - 1, 0xf0),
            14 => program.insert(program.len() - 1, 0x83),
            15 => {
                program.remove(program.len() - 2);
            }
            _ => (),
        }
        // Real normalized lexical payload, independent of original spelling bytes.
        let mut lexemes = Vec::new();
        let mut rows = Vec::new();
        for token in &tokens {
            let payload: &[u8] = match &token.kind {
                PortableTokenKind::Identifier(name) | PortableTokenKind::Register(name) => {
                    name.as_bytes()
                }
                PortableTokenKind::Number { text, .. } => text.as_bytes(),
                PortableTokenKind::String { bytes, .. } => bytes,
                _ => &[],
            };
            rows.extend(kind_code(&token.kind).to_be_bytes());
            rows.extend(0u16.to_be_bytes());
            rows.extend((token.span.col_start as u32).to_be_bytes());
            rows.extend((token.span.col_end as u32).to_be_bytes());
            rows.extend((lexemes.len() as u32).to_be_bytes());
            rows.extend((payload.len() as u32).to_be_bytes());
            lexemes.extend(payload);
        }
        input.extend((case.budget as u32).to_be_bytes());
        input.extend((case.capacity as u32 * 32).to_be_bytes());
        input.extend((source.len() as u16).to_be_bytes());
        input.extend((program.len() as u16).to_be_bytes());
        input.extend((tokens.len() as u16).to_be_bytes());
        input.extend(PARSER_VM_MACRO_ENTRY.to_be_bytes());
        input.extend(case.call_mode.to_be_bytes());
        let selected_role: u16 = match case.role {
            SelectedRole::Call => 1,
            SelectedRole::Macro => 2,
            SelectedRole::Segment => 3,
        };
        // Entry-2 extension: role, original suffix origin, TKVM-observed end, lexical bytes.
        input.extend(selected_role.to_be_bytes());
        input.extend(case.spelling_start.to_be_bytes());
        input.extend((acquired.code_end as u32).to_be_bytes());
        input.extend((lexemes.len() as u16).to_be_bytes());
        input.extend(&program);
        if !program.len().is_multiple_of(2) {
            input.push(0);
        }
        input.extend(source.as_bytes());
        if !source.len().is_multiple_of(2) {
            input.push(0);
        }
        input.extend(rows);
        input.extend(&lexemes);
        if !lexemes.len().is_multiple_of(2) {
            input.push(0);
        }
        let core_tokens = tokens
            .iter()
            .map(|token| token.to_core_token())
            .collect::<Vec<_>>();
        let mut output = vec![0xa5; RESULT_BYTES];
        let result = execute_tokens(
            PARSER_VM_MACRO_ENTRY,
            PARSER_VM_OPCODE_VERSION_V1,
            &program,
            TokenDescriptorInput {
                tokens: &core_tokens,
                spelling: SpellingExtent {
                    start: case.spelling_start,
                    len: acquired.code_end as u32 - case.spelling_start,
                },
                selected_role: case.role,
            },
            case.capacity,
            case.budget,
        );
        let (status, offset, count) = if case.call_mode != 0 {
            (4, 0, 0) // PRVM boundary rejects non-START mode before grammar entry.
        } else {
            match result {
                Ok(records) => {
                    for (index, record) in records.iter().enumerate() {
                        output[index * 32..(index + 1) * 32].copy_from_slice(&record.encode());
                    }
                    (0, 0, records.len() as u32)
                }
                Err(error) => (error.status, error.offset, 0),
            }
        };
        for value in [status, offset, count, count * 32] {
            oracle.extend(value.to_be_bytes());
        }
        oracle.extend(output);
    }
    (input, oracle, count)
}

#[test]
fn macro_descriptor_live_token_oracle() {
    let (_, oracle, count) = batch();
    assert_eq!(oracle.len(), count * (16 + RESULT_BYTES));
    let mut success_count = 0;
    for (index, record) in oracle
        .as_chunks::<{ 16 + RESULT_BYTES }>()
        .0
        .iter()
        .enumerate()
    {
        let status = u32::from_be_bytes(record[..4].try_into().unwrap());
        if status == 0 {
            success_count += 1;
        } else {
            assert!(
                record[16..].iter().all(|byte| *byte == 0xa5),
                "case {index}"
            );
        }
    }
    // Mixed-case raw spelling, owned suffix extent, and Z80 primed registers.
    for index in [12, 20, 21, 22, 23] {
        let record = &oracle[index * (16 + RESULT_BYTES)..];
        assert_eq!(
            u32::from_be_bytes(record[..4].try_into().unwrap()),
            0,
            "case {index}"
        );
    }
    for index in [24, 25] {
        let record = &oracle[index * (16 + RESULT_BYTES)..];
        assert_ne!(u32::from_be_bytes(record[..4].try_into().unwrap()), 0);
    }
    assert!(
        success_count >= 12,
        "expected substantive valid descriptor coverage"
    );
}

#[test]
#[ignore = "requires configured FS-UAE; exact macro descriptors and failed publication"]
fn macro_descriptor_native_fs_uae() {
    native(false);
}

#[test]
#[ignore = "requires configured FS-UAE; macro descriptor telemetry preservation"]
fn macro_descriptor_profiled_fs_uae() {
    native(true);
}

fn native(profiled: bool) {
    let (input, oracle, count) = batch();
    let result = crate::fs_uae_smoke::run_prvm_macro_harness_from_env(
        &workspace_root(),
        &input,
        &oracle,
        profiled,
    )
    .expect("fresh macro descriptor comparison");
    let crate::fs_uae_smoke::FsUaeSmokeOutcome::Completed { runs } = result else {
        panic!("real native descriptor proof required");
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].success && runs[0].protocol_completed);
    assert_eq!(runs[0].exit_code, Some(0));
    let image = &runs[0].captured_artifacts[&PathBuf::from("Work/build/prvm_macro_harness")];
    eprintln!(
        "MACRO_DESCRIPTORS cases={count} profiled={profiled} seconds={:?} image_bytes={} linked_reserved_bytes={}",
        runs[0].start_to_done_host_seconds,
        image.len(),
        hunk::allocation(image).unwrap().total()
    );
}
