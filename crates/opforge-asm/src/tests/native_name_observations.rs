use super::native_expression_compiler::{assemble_harness, numeric, run_native_harness, tokenize};
use super::*;
use opcore::parser::{BinaryOp, Expr};
use opcore::tokenizer::{Span, Token, TokenKind};

const HARNESS: &str = "native/motorola68000/amigaos/tests/assembler/name_observations_harness.asm";
const SCRATCH_BYTES: u16 = 1300;
type Spelling = (u16, u16, Vec<u8>);
fn syntax(source: &str) -> (Vec<u8>, Vec<Token>, Vec<Spelling>, usize) {
    let (packed, mut core) = numeric(source);
    let mut names = Vec::new();
    for (token, original) in core.iter_mut().zip(tokenize(source)) {
        token.kind = original.to_core_token().kind;
        if let TokenKind::Identifier(name) | TokenKind::Register(name) = &token.kind {
            names.push((
                token.span.col_start.try_into().unwrap(),
                token.span.col_end.try_into().unwrap(),
                name.as_bytes().to_vec(),
            ));
        }
    }
    let tape =
        vm::vm_opcore::parse_expression_syntax_tokens(core.clone(), Span::default(), 2048).unwrap();
    (tape, core, names, packed.len())
}
fn retained_names(expr: &Expr, names: &mut Vec<String>) {
    match expr {
        Expr::Identifier(name, _) | Expr::Register(name, _) => {
            names.push(name.to_ascii_uppercase())
        }
        Expr::List(items, _) | Expr::Tuple(items, _) | Expr::Call { args: items, .. } => {
            for item in items {
                retained_names(item, names);
            }
        }
        Expr::Binary {
            op: BinaryOp::Divide,
            left,
            right,
            ..
        } => {
            retained_names(left, names);
            retained_names(right, names);
        }
        _ => {}
    }
}
fn lookup(names: &[Spelling], start: u16, end: u16) -> Option<&[u8]> {
    names
        .iter()
        .find(|row| row.0 == start && row.1 == end)
        .map(|row| row.2.as_slice())
}
struct Case {
    tape: Vec<u8>,
    names: Vec<Spelling>,
    source_bytes: usize,
    scratch_bytes: u16,
    expected: Result<bool, vm::name_observation::Error>,
}
fn cases() -> Vec<Case> {
    let mut cases = Vec::new();
    for source in [
        "d0/d1",
        "D0/d0",
        "sp/a7",
        "sp/SP",
        ".pair(d0,d0)",
        ".d0(d1,d2)",
        "{D0,(d0)}",
        "-(D0/D0)",
        "1+(.pair(d0,d0))",
        "Point{x:d0,y:d0}",
        "a[0]/a",
        "a.member/a",
        "(d0+d0)/d0",
        "d0/(d0+d0)",
        ".pair(d0,d0+d0)",
        ".pair(d0,.f(d0))",
        "D0/(D1/D0)",
        "{d0,{d1,d0}}",
        "?",
        "$",
        "\"d0\"",
        "1..3",
        "a?d0:d0",
    ] {
        let (tape, core, mut names, source_bytes) = syntax(source);
        let ast = vm::vm_opcore::parse_expression_tokens(core, Span::default(), None).unwrap();
        let mut retained = Vec::new();
        retained_names(&ast, &mut retained);
        let expected = retained
            .iter()
            .enumerate()
            .any(|(i, name)| retained[..i].contains(name));
        if retained.is_empty() {
            names.clear();
        }
        let observed = vm::name_observation::duplicate(&tape, source_bytes, |start, end| {
            lookup(&names, start, end)
        });
        assert_eq!(observed, Ok(expected), "{source}");
        cases.push(Case {
            tape,
            names,
            source_bytes,
            scratch_bytes: SCRATCH_BYTES,
            expected: observed,
        });
    }
    let (tape, _, names, source_bytes) = syntax("d0/d0");
    for offset in [0, 2, 8] {
        let mut changed = tape.clone();
        changed[offset] = 255;
        let expected = vm::name_observation::duplicate(&changed, source_bytes, |start, end| {
            lookup(&names, start, end)
        });
        assert!(expected.is_err());
        cases.push(Case {
            tape: changed,
            names: names.clone(),
            source_bytes,
            scratch_bytes: SCRATCH_BYTES,
            expected,
        });
    }
    cases.push(Case {
        tape: tape.clone(),
        names: names.clone(),
        source_bytes,
        scratch_bytes: SCRATCH_BYTES - 1,
        expected: Err(vm::name_observation::Error::Capacity),
    });
    cases.push(Case {
        tape: Vec::new(),
        names: Vec::new(),
        source_bytes: 0,
        scratch_bytes: SCRATCH_BYTES,
        expected: Err(vm::name_observation::Error::Framing),
    });
    cases
}
fn batch() -> (Vec<u8>, Vec<u8>) {
    let cases = cases();
    let collectors = collector_cases();
    let mut input = Vec::new();
    let mut expected = Vec::new();
    input.extend(((cases.len() + collectors.len()) as u32).to_be_bytes());
    let program = vm::vm_opcore::expression_parser_program();
    input.extend((program.len() as u32).to_be_bytes());
    input.extend(program);
    if input.len() % 2 != 0 {
        input.push(0);
    }
    input.extend((cases.len() as u32).to_be_bytes());
    for case in cases {
        let mut names = Vec::new();
        for (start, end, text) in case.names {
            for word in [start, end, text.len().try_into().unwrap()] {
                names.extend(word.to_be_bytes());
            }
            names.extend(text);
            if names.len() % 2 != 0 {
                names.push(0);
            }
        }
        for word in [
            case.tape.len() as u16,
            case.source_bytes as u16,
            names.len() as u16,
            case.scratch_bytes,
        ] {
            input.extend(word.to_be_bytes());
        }
        input.extend(case.tape);
        input.extend(names);
        if input.len() % 2 != 0 {
            input.push(0);
        }
        let (status, payload) = match case.expected {
            Ok(duplicate) => (0, vec![u8::from(duplicate), 0]),
            Err(_) => (1, Vec::new()),
        };
        for word in [status, case.source_bytes as u32, payload.len() as u32, 0] {
            expected.extend(word.to_be_bytes());
        }
        expected.extend(payload);
    }
    input.extend((collectors.len() as u32).to_be_bytes());
    let constants = super::native_expression_compiler::tk_constants();
    for (text, separator, facts) in collectors {
        let portable = tokenize(text);
        let mut lexemes: Vec<u8> = Vec::new();
        let mut rows = Vec::new();
        for token in &portable {
            let kind = super::native_expression_compiler::packed_kind(&token.kind, &constants);
            let bytes: &[u8] = match &token.kind {
                vm::portable_contract::PortableTokenKind::Identifier(name)
                | vm::portable_contract::PortableTokenKind::Register(name) => name.as_bytes(),
                vm::portable_contract::PortableTokenKind::Number { text, .. } => text.as_bytes(),
                vm::portable_contract::PortableTokenKind::String { bytes, .. } => bytes,
                _ => &[],
            };
            rows.extend(u16::from(kind).to_be_bytes());
            rows.extend(0u16.to_be_bytes());
            rows.extend(0u32.to_be_bytes());
            rows.extend(1u32.to_be_bytes());
            rows.extend((lexemes.len() as u32).to_be_bytes());
            rows.extend((bytes.len() as u32).to_be_bytes());
            lexemes.extend_from_slice(bytes);
        }
        let separator = if separator {
            portable
                .iter()
                .position(|token| {
                    matches!(token.kind, vm::portable_contract::PortableTokenKind::Colon)
                })
                .unwrap() as u16
        } else {
            u16::MAX
        };
        for word in [portable.len() as u16, lexemes.len() as u16, separator, 0] {
            input.extend(word.to_be_bytes());
        }
        input.extend(rows);
        input.extend(lexemes);
        if input.len() % 2 != 0 {
            input.push(0);
        }
        for word in [0u32, portable.len() as u32, 2, 0] {
            expected.extend(word.to_be_bytes());
        }
        expected.extend(facts);
    }
    (input, expected)
}
#[test]
fn name_observation_matches_live_ast_and_ignores_metadata() {
    assert!(cases().len() > 24);
}
#[test]
fn native_name_observations_host_assembles() {
    let (input, _) = batch();
    assert!(!assemble_harness(&workspace_root(), &input, HARNESS)
        .1
        .is_empty());
}
#[test]
#[ignore = "requires configured FS-UAE; fresh name-observation constructor batch"]
fn native_name_observations_fs_uae() {
    run_native_harness(batch(), "name-uniqueness-observation", HARNESS);
}

#[test]
fn indexed_width_metadata_retains_supported_wider_peer() {
    let core = vm::runtime_model_core::RuntimeModelCore::from_registry(
        &engine::build_default_asm_registry(),
    )
    .unwrap();
    let resolved = core.resolve_pipeline("6502", None).unwrap();
    let package =
        vm::binary_source_package::BinarySourcePackage::prepare(&core, &resolved).unwrap();
    assert!(package
        .candidates
        .iter()
        .any(
            |row| package.names[usize::from(row.mnemonic)].eq_ignore_ascii_case("lda")
                && row.unstable_widen
                && matches!(
                    row.recipe,
                    vm::binary_source_package::CandidateRecipe::SemanticSequence { .. }
                )
        ));
    for row in package
        .candidates
        .iter()
        .filter(|row| package.names[usize::from(row.mnemonic)].eq_ignore_ascii_case("lda"))
    {
        if row.unstable_widen {
            assert!(
                package
                    .candidates
                    .iter()
                    .any(|peer| peer.mnemonic == row.mnemonic
                        && peer.qualifier == row.qualifier
                        && peer.shape == row.shape
                        && peer.owner_rank == row.owner_rank
                        && peer.width_rank > row.width_rank
                        && !matches!(
                            peer.recipe,
                            vm::binary_source_package::CandidateRecipe::Unsupported { .. }
                        )),
                "{row:?}"
            );
        }
    }
}

#[test]
fn name_observation_composes_children_and_rolls_back_failures() {
    let (tape, _, _, _) = syntax("d0");
    let names = vec![
        (0, 4, b"D0".to_vec()),
        (4, 8, b"d0".to_vec()),
        (8, 12, b"D1".to_vec()),
    ];
    let mut observation = vm::name_observation::Accumulator::default();
    observation.add(&tape, 12, 0, true).unwrap();
    observation.add(&tape, 12, 4, true).unwrap();
    assert_eq!(
        observation.finish(|start, end| lookup(&names, start, end)),
        Ok(true)
    );
    observation.begin();
    observation.add(&tape, 12, 0, true).unwrap();
    observation.add(&tape, 12, 4, false).unwrap();
    observation.add(&tape, 12, 8, true).unwrap();
    assert_eq!(
        observation.finish(|start, end| lookup(&names, start, end)),
        Ok(false)
    );
    observation.begin();
    observation.add(&tape, 12, 0, true).unwrap();
    let mut malformed = tape.clone();
    let mut bad = tape.clone();
    bad[0] = 255;
    malformed.extend(bad);
    assert!(observation.add(&malformed, 12, 4, true).is_err());
    observation.add(&tape, 12, 8, true).unwrap();
    assert_eq!(
        observation.finish(|start, end| lookup(&names, start, end)),
        Ok(false)
    );
    assert!(observation.add(&tape, 12, 65535, true).is_err());
    assert_eq!(
        observation.finish(|start, end| lookup(&names, start, end)),
        Ok(false)
    );
}

#[test]
fn duplicate_rejection_precedes_supported_distinct_acceptance() {
    use vm::binary_source_package::{BinarySourcePackage, CandidateRecipe, Projection};
    let core = vm::runtime_model_core::RuntimeModelCore::from_registry(
        &engine::build_default_asm_registry(),
    )
    .unwrap();
    let resolved = core.resolve_pipeline("68020", None).unwrap();
    let package = BinarySourcePackage::prepare(&core, &resolved).unwrap();
    for mnemonic in ["divs", "divu", "divsl", "divul"] {
        let mut proven = 0;
        for (index, rejection) in package.candidates.iter().enumerate().filter(|(_, row)| {
            package.names[usize::from(row.mnemonic)].eq_ignore_ascii_case(mnemonic)
                && row.roles.contains(&Projection::NameUniqueness {
                    operand: 1,
                    expected_unique: false,
                })
        }) {
            assert!(matches!(
                rejection.recipe,
                CandidateRecipe::Unsupported { .. }
            ));
            for (peer_index, peer) in package.candidates.iter().enumerate().filter(|(_, row)| {
                row.mnemonic == rejection.mnemonic
                    && row.qualifier == rejection.qualifier
                    && row.shape == rejection.shape
                    && row.owner_rank == rejection.owner_rank
                    && !matches!(row.recipe, CandidateRecipe::Unsupported { .. })
                    && row.roles.contains(&Projection::NameUniqueness {
                        operand: 1,
                        expected_unique: true,
                    })
            }) {
                assert!(index < peer_index, "rejection={rejection:?} peer={peer:?}");
                proven += 1;
            }
        }
        assert!(
            proven > 0,
            "{mnemonic} lost rejection/acceptance precedence"
        );
    }
}

fn contains_error(expr: &Expr) -> bool {
    match expr {
        Expr::Error(..) => true,
        Expr::List(items, _) | Expr::Tuple(items, _) | Expr::Call { args: items, .. } => {
            items.iter().any(contains_error)
        }
        Expr::Indirect(expr, _)
        | Expr::IndirectLong(expr, _)
        | Expr::Immediate(expr, _)
        | Expr::Unary { expr, .. }
        | Expr::Member { base: expr, .. } => contains_error(expr),
        Expr::Binary { left, right, .. }
        | Expr::Index {
            base: left,
            index: right,
            ..
        } => contains_error(left) || contains_error(right),
        Expr::Ternary {
            cond,
            then_expr,
            else_expr,
            ..
        } => contains_error(cond) || contains_error(then_expr) || contains_error(else_expr),
        Expr::Range {
            start, end, step, ..
        } => {
            contains_error(start)
                || contains_error(end)
                || step.as_deref().is_some_and(contains_error)
        }
        Expr::StructLiteral { fields, .. } => fields.iter().any(|(_, value)| contains_error(value)),
        _ => false,
    }
}
fn collector_cases() -> Vec<(&'static str, bool, [u8; 2])> {
    let model = load_opasm_model_from_package_bytes(&tkpkg_smoke_package_bytes());
    [
        (".pair(d0,d0)", false),
        ("d0:d0", true),
        ("(d0):(d0)", true),
        (".pair((d0),(d0))", false),
        // Explicit call arguments use the shared expression parser. Bare
        // suffix-parenthesis operands take the m68k postfix-tuple frontier;
        // those original sources remain instruction rejection controls.
        (".pair(d0/(d1/d0),d2)", false),
        ("{d0,d0}", false),
        ("sp/a7", false),
        ("sp/SP", false),
        (".pair(d0,(d1+d0))", false),
        (".pair(d0,.nested(d0))", false),
        ("-(d0/d0)", false),
        ("(d0/d0)", false),
        ("(d0,d0)", false),
        ("[d0,d0]", false),
        ("#d0", false),
        (".pair(d0+(d0/d0),d2)", false),
        ("d0.member/d0", false),
        (".call(d0,d0)", false),
        ("d0/(d0", false),
        ("d0:", true),
        ("((d0,d0))", false),
        ("(d0,(d0,d0))", false),
    ]
    .into_iter()
    .map(|(text, separator)| {
        let parsed = vm::vm_opasm::parse_portable_line_for_assembler(
            &model,
            "m68020",
            None,
            &format!(" DIVS.L (A0),{text}"),
            1,
        );
        let facts = match parsed.map(|line| line.to_core_line_ast()) {
            Ok(opcore::parser::LineAst::Statement(line)) => match line.operands.get(1) {
                Some(expr) if !contains_error(expr) => {
                    let mut names = Vec::new();
                    retained_names(expr, &mut names);
                    let duplicate = names
                        .iter()
                        .enumerate()
                        .any(|(index, name)| names[..index].contains(name));
                    [1, u8::from(duplicate)]
                }
                _ => [0, 0],
            },
            _ => [0, 0],
        };
        (text, separator, facts)
    })
    .collect()
}
#[test]
fn lexical_name_collector_facts_use_live_operand_ast() {
    let cases = collector_cases();
    assert_eq!(
        cases.iter().find(|case| case.0 == "(d0):(d0)").unwrap().2,
        [1, 0]
    );
    for (source, facts) in [
        (".pair(d0/(d1/d0),d2)", [1, 1]),
        (".pair(d0+(d0/d0),d2)", [1, 0]),
    ] {
        assert_eq!(cases.iter().find(|case| case.0 == source).unwrap().2, facts);
    }
    assert_eq!(
        cases
            .iter()
            .find(|case| case.0 == ".pair((d0),(d0))")
            .unwrap()
            .2,
        [1, 1]
    );
    assert_eq!(
        cases.iter().find(|case| case.0 == "((d0,d0))").unwrap().2,
        [0, 0]
    );
    assert_eq!(
        cases
            .iter()
            .find(|case| case.0 == "(d0,(d0,d0))")
            .unwrap()
            .2,
        [1, 0]
    );
}
