// SPDX-License-Identifier: GPL-3.0-or-later
//! Experimental service proof. Production macro routing remains unchanged.
use crate::macro_descriptor_vm::{self, Descriptor, DescriptorError, TokenSpan};
use crate::portable_contract::PortableToken;
use crate::runtime_model_core::RuntimeModelCore;
use crate::runtime_portable_types::{PortableTokenizeRequest, PortableTokenizerByteStream};
use families::{
    register_intel8080_family_stack, register_mos6502_family_stack,
    register_motorola68000_family_stack,
};
use opcore::macro_lexical::{SelectedRole, SpellingExtent};
use opcore::tokenizer::{Token, TokenKind};
use package::package::{
    directive_operand_descriptor_program, macro_descriptor_program, PARSER_VM_MACRO_ENTRY,
    PARSER_VM_OPCODE_VERSION_V1,
};
use registry::registry::ModuleRegistry;

fn model() -> RuntimeModelCore {
    let mut registry = ModuleRegistry::new();
    register_mos6502_family_stack(&mut registry);
    register_motorola68000_family_stack(&mut registry);
    register_intel8080_family_stack(&mut registry);
    RuntimeModelCore::from_registry(&registry).unwrap()
}
fn acquire(
    model: &RuntimeModelCore,
    cpu: &str,
    source: &str,
) -> Result<(Vec<Token>, usize), String> {
    let pipeline = model
        .resolve_pipeline(cpu, None)
        .map_err(|e| e.to_string())?;
    let program = model
        .resolve_tokenizer_vm_program(cpu, None)
        .map_err(|e| e.to_string())?
        .unwrap();
    let request = PortableTokenizeRequest {
        family_id: &pipeline.family_id,
        cpu_id: &pipeline.cpu_id,
        dialect_id: &pipeline.dialect_id,
        source_line: source,
        source_stream: PortableTokenizerByteStream::from_source_line(source),
        line_num: 1,
        token_policy: model
            .resolve_token_policy(cpu, None)
            .map_err(|e| e.to_string())?,
    };
    let output = model
        .tokenize_with_vm_core_output(&request, &program)
        .map_err(|e| e.to_string())?;
    assert!(model.is_default_dispatch_tokenizer_vm_program(&program));
    assert_eq!(
        output,
        model
            .tokenize_with_default_dispatch_core_output(source, 1, &request.token_policy, &program)
            .unwrap(),
        "generic/fast TKVM result, including comment boundary: {cpu}: {source}"
    );
    Ok((
        output
            .tokens
            .iter()
            .map(PortableToken::to_core_token)
            .collect(),
        output.code_end,
    ))
}
// A deliberately narrow test namespace; roles are selected from lexical identity,
// never from an expected result, fixture path, or production dispatch override.
fn select(tokens: &[Token]) -> SelectedRole {
    for pair in tokens.windows(2) {
        if matches!(pair[0].kind, TokenKind::Dot) {
            if let TokenKind::Identifier(name) | TokenKind::Register(name) = &pair[1].kind {
                return match name.to_ascii_lowercase().as_str() {
                    "m" => SelectedRole::Call,
                    "macro" => SelectedRole::Macro,
                    "segment" => SelectedRole::Segment,
                    _ => panic!("outside test namespace"),
                };
            }
        }
    }
    panic!("missing test statement")
}
fn run(
    tokens: &[Token],
    end: usize,
    role: SelectedRole,
    cap: usize,
    steps: usize,
) -> Result<Vec<Descriptor>, DescriptorError> {
    macro_descriptor_vm::execute_tokens(
        PARSER_VM_MACRO_ENTRY,
        PARSER_VM_OPCODE_VERSION_V1,
        &macro_descriptor_program(role != SelectedRole::Call),
        macro_descriptor_vm::TokenDescriptorInput {
            tokens,
            spelling: SpellingExtent {
                start: 0,
                len: end as u32,
            },
            selected_role: role,
        },
        cap,
        steps,
    )
}
fn copies(rows: &[Descriptor], owned: &[u8], kind: u16) -> Vec<String> {
    rows.iter()
        .filter(|r| r.kind == kind)
        .map(|r| {
            String::from_utf8(owned[r.source_start as usize..r.source_end as usize].to_vec())
                .unwrap()
        })
        .collect()
}
fn reference(
    source: &str,
    tokens: &[Token],
    header: bool,
) -> Result<Vec<Descriptor>, DescriptorError> {
    let spans = tokens
        .iter()
        .filter(|t| !matches!(t.kind, TokenKind::End))
        .map(|t| TokenSpan {
            start: (t.span.col_start - 1) as u32,
            end: (t.span.col_end - 1) as u32,
        })
        .collect::<Vec<_>>();
    macro_descriptor_vm::execute(
        PARSER_VM_MACRO_ENTRY,
        PARSER_VM_OPCODE_VERSION_V1,
        &macro_descriptor_program(header),
        source,
        &spans,
        64,
        10000,
    )
}

#[test]
fn directive_operand_descriptors_preserve_expression_groups_and_literal_spelling() {
    let model = model();
    let cases: &[(&str, &[&str])] = &[
        (
            ".output (\"a,b.bin\"), (format=bin), (fill)=1+2",
            &["(\"a,b.bin\")", "(format=bin)", "(fill)=1+2"],
        ),
        (
            ".output \"x\", sections=code, data, contiguous=$1",
            &["\"x\"", "sections=code", "data", "contiguous=$1"],
        ),
        (
            ".output \"x\", fill=(5-2), loadaddr=f(1,2) ; ignored",
            &["\"x\"", "fill=(5-2)", "loadaddr=f(1,2)"],
        ),
        (
            "label: .output \"x\", image=\"0..3\", fill=01",
            &["\"x\"", "image=\"0..3\"", "fill=01"],
        ),
    ];
    for cpu in ["m6502", "m68000", "z80"] {
        for (source, expected) in cases {
            let (tokens, end) = acquire(&model, cpu, source).unwrap();
            let rows = macro_descriptor_vm::execute_tokens(
                PARSER_VM_MACRO_ENTRY,
                PARSER_VM_OPCODE_VERSION_V1,
                &directive_operand_descriptor_program(),
                macro_descriptor_vm::TokenDescriptorInput {
                    tokens: &tokens,
                    spelling: SpellingExtent {
                        start: 0,
                        len: end as u32,
                    },
                    selected_role: SelectedRole::Call,
                },
                64,
                10000,
            )
            .unwrap_or_else(|error| panic!("{cpu}: {source}: {error:?}"));
            assert_eq!(
                copies(&rows, source.as_bytes(), 9),
                *expected,
                "{cpu}: {source}"
            );
        }
        let source = ".output , \"x\"";
        let (tokens, end) = acquire(&model, cpu, source).unwrap();
        assert!(
            macro_descriptor_vm::execute_tokens(
                PARSER_VM_MACRO_ENTRY,
                PARSER_VM_OPCODE_VERSION_V1,
                &directive_operand_descriptor_program(),
                macro_descriptor_vm::TokenDescriptorInput {
                    tokens: &tokens,
                    spelling: SpellingExtent {
                        start: 0,
                        len: end as u32
                    },
                    selected_role: SelectedRole::Call,
                },
                64,
                10000,
            )
            .is_err(),
            "leading comma is not a directive operand: {cpu}"
        );
    }
}

#[test]
fn token_descriptors_match_real_tkvm_span_reference_and_core_expansion() {
    let model = model();
    let cases = [
        ".m  AbC , [1,2]  ",
        ".m( a , \"x,y\" )",
        "  lab: .m , a, {b,c}",
        ".m ), b",
        ".m ",
        ".m a, b  ; comment",
    ];
    for cpu in ["m6502", "m68000", "z80"] {
        for source in cases {
            let (tokens, end) = acquire(&model, cpu, source).unwrap();
            let role = select(&tokens);
            let old = reference(source, &tokens, false).unwrap();
            let rows = run(&tokens, end, role, 64, 10000).unwrap();
            assert_eq!(
                rows.iter().map(Descriptor::encode).collect::<Vec<_>>(),
                old.iter().map(Descriptor::encode).collect::<Vec<_>>(),
                "{cpu}: {source}"
            );
            let args = copies(&rows, source.as_bytes(), 9);
            let full = copies(&rows, source.as_bytes(), 8);
            let lines = ["m .macro p,q", "RESULT @1|@2|.@", ".endmacro", source].map(str::to_owned);
            let expanded = opcore::macro_processor::MacroProcessor::new()
                .expand(&lines)
                .unwrap();
            let expected = format!(
                "RESULT {}|{}|{}",
                args.first().map_or("", String::as_str),
                args.get(1).map_or("", String::as_str),
                full[0]
            );
            assert!(
                expanded.iter().any(|line| line.trim() == expected.trim()),
                "{cpu}: {source}: {expanded:?}"
            );
        }
    }
}
#[test]
fn descriptor_service_uses_owned_tokens_after_source_is_destroyed() {
    let model = model();
    for (text, kind, expected) in [
        (
            ".m AbC, \"x\\\"y,z\"  ; discarded",
            9,
            vec!["AbC", "\"x\\\"y,z\""],
        ),
        (".macro m(byte p = [1, 2], q= )", 11, vec!["[1, 2]", ""]),
        (".segment m p=MiXeD", 11, vec!["MiXeD"]),
        (".m , ([{a,b}]), c", 9, vec!["([{a,b}])", "c"]),
        (".m ]), b", 9, vec!["])", "b"]),
    ] {
        let mut original = text.to_owned();
        let (tokens, end) = acquire(&model, "m6502", &original).unwrap();
        let owned = original.as_bytes()[..end].to_vec();
        let role = select(&tokens);
        original.clear();
        original.push_str("poisoned original source");
        drop(original);
        let rows = run(&tokens, end, role, 64, 10000).unwrap();
        assert_eq!(copies(&rows, &owned, kind), expected, "{text}");
    }
}
#[test]
fn authoritative_tkvm_prime_and_equality_boundaries() {
    let model = model();
    for (source, expected) in [
        (".m AF', b", vec!["AF'", "b"]),
        (".m AF' ;x', b", vec!["AF'"]),
    ] {
        let (tokens, end) = acquire(&model, "z80", source).unwrap();
        let rows = run(&tokens, end, select(&tokens), 64, 10000).unwrap();
        assert_eq!(copies(&rows, source.as_bytes(), 9), expected, "{source}");
        let old = reference(source, &tokens, false);
        if source == ".m AF', b" {
            assert_eq!(copies(&old.unwrap(), source.as_bytes(), 9), ["AF', b"]);
        } else {
            assert_eq!(old.unwrap_err().status(), 5);
        }
    }
    let (tokens, end) = acquire(&model, "m6502", ".macro m p==1").unwrap();
    assert_eq!(
        run(&tokens, end, select(&tokens), 64, 10000)
            .unwrap_err()
            .status(),
        4
    );
    let (tokens, end) = acquire(&model, "m6502", ".macro m p= =1").unwrap();
    let rows = run(&tokens, end, select(&tokens), 64, 10000).unwrap();
    assert_eq!(copies(&rows, b".macro m p= =1", 11), ["=1"]);
}
#[test]
fn descriptor_failures_do_not_publish_partial_records() {
    let model = model();
    for source in [
        ".m a,,b",
        ".m(a) tail",
        ".m ([{a,b}]), c",
        ".macro m byte p q",
        "m .macro(p)",
    ] {
        let (tokens, end) = acquire(&model, "m6502", source).unwrap();
        assert!(
            run(&tokens, end, select(&tokens), 64, 10000).is_err(),
            "{source}"
        );
        assert!(reference(source, &tokens, select(&tokens) != SelectedRole::Call).is_err());
    }
    let (mut tokens, end) = acquire(&model, "m6502", ".m a,b").unwrap();
    assert_eq!(
        run(&tokens, end, SelectedRole::Call, 1, 10000)
            .unwrap_err()
            .status(),
        7
    );
    assert_eq!(
        run(&tokens, end, SelectedRole::Call, 64, 0)
            .unwrap_err()
            .status(),
        12
    );
    assert!(run(&tokens, end, SelectedRole::Macro, 64, 10000).is_err());
    tokens[0].span.col_start = 0;
    assert_eq!(
        run(&tokens, end, SelectedRole::Call, 64, 10000)
            .unwrap_err()
            .status(),
        5
    );
    assert!(acquire(&model, "m6502", ".m \"unterminated").is_err());
}

#[test]
fn suffix_only_spelling_keeps_original_offsets_and_exact_bytes() {
    let model = model();
    for (source, suffix) in [
        (".m AbC, \"a\\\"b\"  ; ignored", "AbC"),
        ("entry: .m( a , \"x,y\" ) ; ignored", "("),
        (".macro m(p=[1, 2], q=)", "("),
        ("m .macro byte p=MiXeD  ", "byte"),
        (".m( )", "("),
        (".m   ", ""),
    ] {
        let (tokens, end) = acquire(&model, "m68000", source).unwrap();
        let start = if suffix.is_empty() {
            end
        } else {
            source.find(suffix).unwrap()
        };
        let owned = source.as_bytes()[start..end].to_vec();
        let role = select(&tokens);
        let input = macro_descriptor_vm::TokenDescriptorInput {
            tokens: &tokens,
            spelling: SpellingExtent {
                start: start as u32,
                len: (end - start) as u32,
            },
            selected_role: role,
        };
        let rows = macro_descriptor_vm::execute_tokens(
            PARSER_VM_MACRO_ENTRY,
            PARSER_VM_OPCODE_VERSION_V1,
            &macro_descriptor_program(role != SelectedRole::Call),
            input,
            64,
            10000,
        )
        .unwrap();
        assert_eq!(
            rows,
            reference(source, &tokens, role != SelectedRole::Call).unwrap()
        );
        for row in rows {
            let a = row.source_start as usize;
            let z = row.source_end as usize;
            assert_eq!(&owned[a - start..z - start], &source.as_bytes()[a..z]);
        }
        let invalid = macro_descriptor_vm::TokenDescriptorInput {
            spelling: SpellingExtent {
                start: end as u32,
                len: 0,
            },
            ..input
        };
        if !owned.is_empty() {
            assert_eq!(
                macro_descriptor_vm::execute_tokens(
                    PARSER_VM_MACRO_ENTRY,
                    PARSER_VM_OPCODE_VERSION_V1,
                    &macro_descriptor_program(role != SelectedRole::Call),
                    invalid,
                    64,
                    10000,
                )
                .unwrap_err()
                .status(),
                5
            );
        }
    }
}

#[test]
fn physical_placeholder_rows_and_lexical_comment_ends_are_preserved() {
    let model = model();
    for cpu in ["m6502", "m68000", "z80"] {
        for (source, end) in [
            ("", 0),
            ("  ", 2),
            (" ; discarded", 1),
            (".m \";\"  ;tail", 8),
        ] {
            assert_eq!(acquire(&model, cpu, source).unwrap().1, end);
        }
        let source = ".m label@1, \"x@2\", #$10";
        let (tokens, end) = acquire(&model, cpu, source).unwrap();
        let rows = run(&tokens, end, select(&tokens), 64, 10000).unwrap();
        assert_eq!(rows, reference(source, &tokens, false).unwrap());
        assert_eq!(
            copies(&rows, source.as_bytes(), 9),
            ["label@1", "\"x@2\"", "#$10"]
        );
    }
}

#[test]
fn candidate_validates_program_before_parsing_preclassified_input() {
    use package::package::MacroDescriptorOpcode as Op;
    let model = model();
    let source = ".m a,b";
    let (tokens, end) = acquire(&model, "m6502", source).unwrap();
    let input = macro_descriptor_vm::TokenDescriptorInput {
        tokens: &tokens,
        spelling: SpellingExtent {
            start: 0,
            len: end as u32,
        },
        selected_role: SelectedRole::Call,
    };
    let valid = macro_descriptor_program(false);
    let execute = |entry, version, program: &[u8]| {
        macro_descriptor_vm::execute_tokens(entry, version, program, input, 64, 10000)
    };
    for cut in 0..valid.len() {
        assert_eq!(
            execute(
                PARSER_VM_MACRO_ENTRY,
                PARSER_VM_OPCODE_VERSION_V1,
                &valid[..cut]
            )
            .unwrap_err()
            .status(),
            6
        );
    }
    for (index, replacement) in [
        (0, Op::Publish as u8),
        (1, 0),
        (2, 0x80),
        (3, Op::Envelope as u8),
        (4, 0),
        (5, b';'),
        (6, Op::End as u8),
        (7, Op::Publish as u8),
    ] {
        let mut bad = valid.clone();
        bad[index] = replacement;
        assert_eq!(
            execute(PARSER_VM_MACRO_ENTRY, PARSER_VM_OPCODE_VERSION_V1, &bad)
                .unwrap_err()
                .status(),
            6
        );
    }
    let mut trailing = valid.clone();
    trailing.push(Op::End as u8);
    assert_eq!(
        execute(
            PARSER_VM_MACRO_ENTRY,
            PARSER_VM_OPCODE_VERSION_V1,
            &trailing
        )
        .unwrap_err()
        .status(),
        6
    );
    assert_eq!(
        execute(0, PARSER_VM_OPCODE_VERSION_V1, &valid)
            .unwrap_err()
            .status(),
        4
    );
    assert_eq!(
        execute(PARSER_VM_MACRO_ENTRY, 2, &valid)
            .unwrap_err()
            .status(),
        4
    );

    // Role provenance is a caller precondition. The service checks mode, not
    // whether a trusted classifier really selected MACRO rather than SEGMENT.
    let (tokens, end) = acquire(&model, "m6502", ".segment m p=7").unwrap();
    let rows = run(&tokens, end, SelectedRole::Macro, 64, 10000).unwrap();
    assert_eq!(rows[0].flags, 2);
}

#[test]
fn tkvm_comment_boundary_follows_selected_lexical_policy() {
    let model = model();
    let pipeline = model.resolve_pipeline("m6502", None).unwrap();
    let program = model
        .resolve_tokenizer_vm_program("m6502", None)
        .unwrap()
        .unwrap();
    let mut policy = model.resolve_token_policy("m6502", None).unwrap();
    policy.comment_prefix = "//".into();
    for (source, expected_end, arg) in [
        (".m a // ignored;", 5, "a"),
        (".m \"//\" // tail", 8, "\"//\""),
    ] {
        let request = PortableTokenizeRequest {
            family_id: &pipeline.family_id,
            cpu_id: &pipeline.cpu_id,
            dialect_id: &pipeline.dialect_id,
            source_line: source,
            source_stream: PortableTokenizerByteStream::from_source_line(source),
            line_num: 1,
            token_policy: policy.clone(),
        };
        let output = model
            .tokenize_with_vm_core_output(&request, &program)
            .unwrap();
        assert_eq!(output.code_end, expected_end);
        assert_eq!(
            output,
            model
                .tokenize_with_default_dispatch_core_output(source, 1, &policy, &program)
                .unwrap()
        );
        let tokens = output
            .tokens
            .iter()
            .map(PortableToken::to_core_token)
            .collect::<Vec<_>>();
        let rows = run(&tokens, output.code_end, SelectedRole::Call, 64, 10000).unwrap();
        assert_eq!(copies(&rows, source.as_bytes(), 9), [arg]);
    }
}

#[test]
fn generated_call_substitution_is_tokenized_once_with_exact_spelling() {
    use opcore::macro_processor::substitute_macro_line_with_named_args;
    let model = model();
    for (body, value, expected) in [
        (".m @1", "( AbC , \"x,y\" )", vec!["AbC", "\"x,y\""]),
        ("entry .m @1", "a, [1, 2]  ", vec!["a", "[1, 2]"]),
        (".m @1", "", vec![]),
    ] {
        let source = substitute_macro_line_with_named_args(
            body,
            &[value.into()],
            &Default::default(),
            value,
        );
        let (tokens, end) = acquire(&model, "m68000", &source).unwrap();
        let rows = run(&tokens, end, select(&tokens), 64, 10000).unwrap();
        assert_eq!(rows, reference(&source, &tokens, false).unwrap());
        assert_eq!(copies(&rows, source.as_bytes(), 9), expected);
    }
}

#[test]
fn production_keeps_dormant_body_diagnostic_timing() {
    // This proof must not install its eager test acquisition into production.
    // A never-expanded body remains opaque there, even if it is not TKVM input.
    let lines = ["unused .macro", ".m \"unterminated", ".endmacro"].map(str::to_owned);
    assert!(opcore::macro_processor::MacroProcessor::new()
        .expand(&lines)
        .is_ok());
    assert!(acquire(&model(), "m6502", &lines[1]).is_err());
}

#[test]
fn full_list_spelling_and_name_first_headers_keep_original_bytes() {
    let model = model();
    for (source, expected) in [
        (".m MiXeD, \"a\\;b\"  ;comment", "MiXeD, \"a\\;b\"  "),
        (".m( MiXeD , \"x,y\" )", " MiXeD , \"x,y\" "),
        (".m\tAbC  ", "AbC  "),
    ] {
        let (tokens, end) = acquire(&model, "m6502", source).unwrap();
        let owned = source.as_bytes()[..end].to_vec();
        let rows = run(&tokens, end, select(&tokens), 64, 10000).unwrap();
        assert_eq!(copies(&rows, &owned, 8), [expected]);
    }
    let source = "m .macro byte p = [1, 2], q=";
    let (tokens, end) = acquire(&model, "m6502", source).unwrap();
    let rows = run(&tokens, end, select(&tokens), 64, 10000).unwrap();
    assert_ne!(rows[0].aux[2], u32::MAX);
    assert_eq!(copies(&rows, source.as_bytes(), 10), ["p", "q"]);
    assert_eq!(copies(&rows, source.as_bytes(), 11), ["[1, 2]", ""]);
}
