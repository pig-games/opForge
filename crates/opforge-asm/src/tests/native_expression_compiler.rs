//! Package-controlled native EXVM postfix bytes and accepted field events.
use super::*;
use crate::fs_uae_smoke::FsUaeSmokeOutcome;
use opcore::parser::{BinaryOp, Expr, UnaryOp};
use opcore::tokenizer::{Span, TokenKind};
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use vm::portable_contract::{PortableOperatorKind, PortableToken, PortableTokenKind};
use vm::runtime_portable_types::{PortableTokenizeRequest, PortableTokenizerByteStream};

#[path = "native_exvm_calls.rs"]
mod calls;
#[path = "native_exvm_predicates.rs"]
mod predicates;

const TYPED_MODE: u16 = 9;
const FIELDS_MODE: u16 = 14;
const SYNTAX_MODE: u16 = 15;
struct Case {
    tokens: Vec<u8>,
    program: Vec<u8>,
    capacity: u16,
    steps: u32,
    mode: u16,
    expected: Vec<u8>,
}

pub(crate) fn tk_constants() -> BTreeMap<String, u8> {
    let source = include_str!("../../../../native/motorola68000/amigaos/vm/tkvm/abi.asm");
    source
        .lines()
        .filter_map(|line| {
            let (name, value) = line.split_once('=')?;
            let name = name.trim();
            name.starts_with("KIND_").then(|| {
                (
                    name.to_owned(),
                    value.split(';').next().unwrap().trim().parse().unwrap(),
                )
            })
        })
        .collect()
}

pub(crate) fn packed_kind(kind: &PortableTokenKind, constants: &BTreeMap<String, u8>) -> u8 {
    use PortableTokenKind::*;
    let name = match kind {
        Identifier(_) | Register(_) => "IDENTIFIER",
        Number { .. } => "NUMBER",
        String { .. } => "STRING",
        Comma => "COMMA",
        Colon => "COLON",
        Dollar => "DOLLAR",
        Dot => "DOT",
        Hash => "HASH",
        Question => "QUESTION",
        At => "AT",
        OpenBracket => "OPEN_BRACKET",
        CloseBracket => "CLOSE_BRACKET",
        OpenBrace => "OPEN_BRACE",
        CloseBrace => "CLOSE_BRACE",
        OpenParen => "OPEN_PAREN",
        CloseParen => "CLOSE_PAREN",
        Operator(op) => match op {
            PortableOperatorKind::Range => "OP_RANGE",
            PortableOperatorKind::RangeInclusive => "OP_RANGE_INCLUSIVE",
            PortableOperatorKind::Plus => "OP_PLUS",
            PortableOperatorKind::Minus => "OP_MINUS",
            PortableOperatorKind::Multiply => "OP_MULTIPLY",
            PortableOperatorKind::Power => "OP_POWER",
            PortableOperatorKind::Divide => "OP_DIVIDE",
            PortableOperatorKind::Mod => "OP_MOD",
            PortableOperatorKind::Shl => "OP_SHL",
            PortableOperatorKind::Shr => "OP_SHR",
            PortableOperatorKind::BitNot => "OP_BIT_NOT",
            PortableOperatorKind::LogicNot => "OP_LOGIC_NOT",
            PortableOperatorKind::BitAnd => "OP_BIT_AND",
            PortableOperatorKind::BitOr => "OP_BIT_OR",
            PortableOperatorKind::BitXor => "OP_BIT_XOR",
            PortableOperatorKind::LogicAnd => "OP_LOGIC_AND",
            PortableOperatorKind::LogicOr => "OP_LOGIC_OR",
            PortableOperatorKind::LogicXor => "OP_LOGIC_XOR",
            PortableOperatorKind::Eq => "OP_EQ",
            PortableOperatorKind::Ne => "OP_NE",
            PortableOperatorKind::Ge => "OP_GE",
            PortableOperatorKind::Gt => "OP_GT",
            PortableOperatorKind::Le => "OP_LE",
            PortableOperatorKind::Lt => "OP_LT",
        },
    };
    constants[&format!("KIND_{name}")]
}

pub(crate) fn tokenize(source: &str) -> Vec<PortableToken> {
    let model = load_opasm_model_from_package_bytes(&tkpkg_smoke_package_bytes());
    let program = model
        .resolve_tokenizer_vm_program("m68020", None)
        .unwrap()
        .unwrap();
    let policy = model.resolve_token_policy("m68020", None).unwrap();
    model
        .tokenize_with_vm_core(
            &PortableTokenizeRequest {
                family_id: "motorola68000",
                cpu_id: "m68020",
                dialect_id: "motorola68k",
                source_line: source,
                source_stream: PortableTokenizerByteStream::from_source_line(source),
                line_num: 1,
                token_policy: policy,
            },
            &program,
        )
        .unwrap()
}

// Names bind to ID7, except the package-selected builtin .len (ID8).
// Spans remain numeric-token byte offsets for field-classification comparison.
pub(crate) fn numeric(source: &str) -> (Vec<u8>, Vec<opcore::tokenizer::Token>) {
    let constants = tk_constants();
    let mut packed = Vec::new();
    let mut core = Vec::new();
    for portable in tokenize(source) {
        let mut token = portable.to_core_token();
        let start = packed.len();
        packed.push(packed_kind(&portable.kind, &constants));
        match &portable.kind {
            PortableTokenKind::Identifier(_) | PortableTokenKind::Register(_) => {
                let builtin = matches!(&portable.kind, PortableTokenKind::Identifier(name) if name.eq_ignore_ascii_case("len"));
                packed.extend([0, if builtin { 8 } else { 7 }, 0]);
                token.kind =
                    TokenKind::Identifier(if builtin { "len" } else { "bound" }.to_owned());
            }
            PortableTokenKind::Number { text, .. } => {
                let value = opcore::expr::parse_number(text).unwrap() as u64;
                if let Ok(small) = u32::try_from(value) {
                    packed.extend(small.to_be_bytes());
                } else {
                    // Raw transport tag, independent of the canonical grammar category.
                    *packed.last_mut().unwrap() = 64;
                    packed.extend(value.to_be_bytes());
                }
            }
            PortableTokenKind::String { bytes, .. } => {
                packed.push(u8::try_from(bytes.len()).unwrap());
                packed.extend(bytes);
            }
            _ => {}
        }
        token.span = Span {
            line: 1,
            col_start: start,
            col_end: packed.len(),
        };
        core.push(token);
    }
    (packed, core)
}

fn scalar_tree(expr: &Expr) -> bool {
    match expr {
        Expr::Number(..) | Expr::Identifier(..) | Expr::Dollar(..) => true,
        Expr::String(..) => false,
        Expr::Unary { expr, .. } => scalar_tree(expr),
        Expr::Binary { left, right, .. } => scalar_tree(left) && scalar_tree(right),
        _ => false,
    }
}
// Opcode/unary values are shared. Native binary IDs retain the existing evaluator
// representation and are read from its named constants, rather than Rust IDs.
fn native_constant(name: &str) -> u8 {
    include_str!("../../../../native/motorola68000/amigaos/vm/exprvm/runtime.asm")
        .lines()
        .find_map(|line| {
            let (key, value) = line.split_once('=')?;
            (key.trim() == name).then(|| value.trim().parse().unwrap())
        })
        .unwrap()
}
fn postfix(expr: &Expr, bytes: &mut Vec<u8>) {
    use opcore::expr_vm::{ExprVmOpcode as O, ExprVmUnary as U};
    match expr {
        Expr::Number(text, _) => {
            bytes.push(O::PushLiteral as u8);
            bytes.extend(opcore::expr::parse_number(text).unwrap().to_le_bytes());
        }
        Expr::Identifier(_, _) => {
            bytes.push(O::PushSymbol as u8);
            bytes.extend(7u16.to_le_bytes());
        }
        Expr::Dollar(_) => bytes.push(O::PushCurrentAddress as u8),
        Expr::Unary { op, expr, .. } => {
            postfix(expr, bytes);
            bytes.push(O::ApplyUnary as u8);
            bytes.push(match op {
                UnaryOp::Plus => U::Plus,
                UnaryOp::Minus => U::Minus,
                UnaryOp::BitNot => U::BitNot,
                UnaryOp::LogicNot => U::LogicNot,
                UnaryOp::Low => U::Low,
                UnaryOp::High => U::High,
            } as u8);
        }
        Expr::Binary {
            op, left, right, ..
        } => {
            postfix(left, bytes);
            postfix(right, bytes);
            bytes.push(O::ApplyBinary as u8);
            let suffix = match op {
                BinaryOp::Add => "ADD",
                BinaryOp::Subtract => "SUBTRACT",
                BinaryOp::Multiply => "MULTIPLY",
                BinaryOp::Divide => "DIVIDE",
                BinaryOp::Mod => "MOD",
                BinaryOp::Power => "POWER",
                BinaryOp::Shl => "SHIFT_LEFT",
                BinaryOp::Shr => "SHIFT_RIGHT",
                BinaryOp::Eq => "EQ",
                BinaryOp::Ne => "NE",
                BinaryOp::Ge => "GE",
                BinaryOp::Gt => "GT",
                BinaryOp::Le => "LE",
                BinaryOp::Lt => "LT",
                BinaryOp::BitAnd => "BIT_AND",
                BinaryOp::BitOr => "BIT_OR",
                BinaryOp::BitXor => "BIT_XOR",
                BinaryOp::LogicAnd => "LOGIC_AND",
                BinaryOp::LogicOr => "LOGIC_OR",
                BinaryOp::LogicXor => "LOGIC_XOR",
            };
            bytes.push(native_constant(&format!("EXPRVM_BINARY_{suffix}")));
        }
        _ => panic!("unsupported postfix oracle {expr:?}"),
    }
}
// Typed bytes come from the unchanged Rust shape-preserving compiler. Only
// lexical-to-numeric identities are adapted to this component's bound namespace.
fn typed_postfix(ast: &Expr) -> Vec<u8> {
    let program =
        opcore::expr_vm::compile_core_expr_to_portable_program_shape_preserving(ast).unwrap();
    // Every lexical name is bound to numeric ID7 by this representation adapter.
    let code = &program.code;
    use opcore::expr_vm::ExprVmOpcode as O;
    let mut payload = Vec::new();
    let mut ip = 0;
    while ip < code.len() {
        let op = code[ip];
        payload.push(op);
        ip += 1;
        let opcode = O::from_u8(op).unwrap();
        let width = match opcode {
            O::PushLiteral => 8,
            O::PushStringLiteral => {
                2 + usize::from(u16::from_le_bytes(code[ip..ip + 2].try_into().unwrap()))
            }
            O::PushSymbol | O::BuildList | O::GetMember => 2,
            O::BuildStructLiteral => {
                let count = u16::from_le_bytes(code[ip + 2..ip + 4].try_into().unwrap());
                4 + usize::from(count) * 2
            }
            O::ApplyUnary | O::ApplyBinary | O::BuildRange => 1,
            O::CallBuiltin => 3,
            O::End
            | O::PushCurrentAddress
            | O::SelectTernary
            | O::IndexValue
            | O::RequireScalar => 0,
            _ => panic!("unsupported typed oracle opcode {opcode:?}"),
        };
        if matches!(opcode, O::PushSymbol | O::GetMember) {
            payload.extend(7u16.to_le_bytes());
        } else if opcode == O::BuildStructLiteral {
            payload.extend(7u16.to_le_bytes());
            payload.extend(&code[ip + 2..ip + 4]);
            for _ in 0..(width - 4) / 2 {
                payload.extend(7u16.to_le_bytes());
            }
        } else {
            payload.extend(&code[ip..ip + width]);
        }
        ip += width;
    }
    payload
}

// Rust AST owns classification. The value subtree's earliest span locates its
// preceding bare key (group delimiters carry no AST node). Events follow value children,
// matching accepted grammar actions, and owner is the struct opening token.
fn first_span(expr: &Expr) -> usize {
    match expr {
        Expr::Unary { expr, span, .. } => span.col_start.min(first_span(expr)),
        Expr::Binary {
            left, right, span, ..
        } => span.col_start.min(first_span(left)).min(first_span(right)),
        Expr::Ternary {
            cond,
            then_expr,
            else_expr,
            span,
        } => span
            .col_start
            .min(first_span(cond))
            .min(first_span(then_expr))
            .min(first_span(else_expr)),
        Expr::Range {
            start,
            end,
            step,
            span,
            ..
        } => span
            .col_start
            .min(first_span(start))
            .min(first_span(end))
            .min(step.as_ref().map_or(usize::MAX, |step| first_span(step))),
        Expr::Index { base, index, span } => {
            span.col_start.min(first_span(base)).min(first_span(index))
        }
        Expr::Member { base, span, .. } => span.col_start.min(first_span(base)),
        Expr::Number(_, span)
        | Expr::String(_, span)
        | Expr::Identifier(_, span)
        | Expr::Dollar(span)
        | Expr::List(_, span)
        | Expr::Call { span, .. }
        | Expr::StructLiteral { span, .. } => span.col_start,
        _ => panic!("unsupported span oracle {expr:?}"),
    }
}
fn field_events(expr: &Expr, core: &[opcore::tokenizer::Token], events: &mut Vec<u8>) {
    match expr {
        Expr::StructLiteral { fields, span, .. } => {
            let owner = core
                .iter()
                .find(|token| {
                    token.span.col_start >= span.col_start
                        && matches!(token.kind, TokenKind::OpenBrace)
                })
                .unwrap()
                .span
                .col_start as u16;
            for (_, value) in fields {
                let colon = core
                    .iter()
                    .rposition(|token| {
                        token.span.col_start < first_span(value)
                            && matches!(token.kind, TokenKind::Colon)
                    })
                    .unwrap();
                field_events(value, core, events);
                events.extend((core[colon - 1].span.col_start as u16).to_be_bytes());
                events.extend(7u16.to_be_bytes());
                events.extend(owner.to_be_bytes());
            }
        }
        Expr::Unary { expr, .. } | Expr::Member { base: expr, .. } => {
            field_events(expr, core, events)
        }
        Expr::Binary { left, right, .. }
        | Expr::Index {
            base: left,
            index: right,
            ..
        } => {
            field_events(left, core, events);
            field_events(right, core, events);
        }
        Expr::Ternary {
            cond,
            then_expr,
            else_expr,
            ..
        } => {
            field_events(cond, core, events);
            field_events(then_expr, core, events);
            field_events(else_expr, core, events);
        }
        Expr::Range {
            start, end, step, ..
        } => {
            field_events(start, core, events);
            field_events(end, core, events);
            if let Some(step) = step {
                field_events(step, core, events);
            }
        }
        Expr::List(items, _) | Expr::Call { args: items, .. } => {
            for item in items {
                field_events(item, core, events);
            }
        }
        _ => {}
    }
}
fn result(status: u32, consumed: u32, payload: &[u8], fields: &[u8]) -> Vec<u8> {
    let mut expected = Vec::new();
    for word in [
        status,
        consumed,
        payload.len() as u32,
        (fields.len() / 6) as u32,
    ] {
        expected.extend(word.to_be_bytes());
    }
    expected.extend(payload);
    expected.extend(fields);
    if !expected.len().is_multiple_of(2) {
        expected.push(0);
    }
    expected
}
fn success_mode(source: &str, mode: u16) -> Case {
    let (tokens, core) = numeric(source);
    let ast = vm::vm_opcore::parse_expression_tokens(core.clone(), Span::default(), None).unwrap();
    let mut payload = Vec::new();
    if mode == TYPED_MODE {
        payload = typed_postfix(&ast);
    } else if mode != FIELDS_MODE {
        postfix(&ast, &mut payload);
        payload.push(opcore::expr_vm::ExprVmOpcode::End as u8);
    }
    let mut fields = Vec::new();
    field_events(&ast, &core, &mut fields);
    let expected = result(0, tokens.len() as u32, &payload, &fields);
    Case {
        tokens,
        program: vm::vm_opcore::expression_parser_program().to_vec(),
        capacity: 2048,
        steps: 65536,
        mode,
        expected,
    }
}
fn success(source: &str) -> Case {
    let (_, core) = numeric(source);
    let ast = vm::vm_opcore::parse_expression_tokens(core, Span::default(), None).unwrap();
    success_mode(source, if scalar_tree(&ast) { 0 } else { TYPED_MODE })
}
fn typed_success(source: &str) -> Case {
    success_mode(source, TYPED_MODE)
}
fn classified(source: &str) -> Case {
    success_mode(source, FIELDS_MODE)
}
fn failure(
    tokens: Vec<u8>,
    program: Vec<u8>,
    capacity: u16,
    steps: u32,
    status: u32,
    consumed: u32,
) -> Case {
    Case {
        tokens,
        program,
        capacity,
        steps,
        mode: TYPED_MODE,
        expected: result(status, consumed, &[], &[]),
    }
}
fn rejected(source: &str, status: u32, cursor: u32) -> Case {
    failure(
        numeric(source).0,
        vm::vm_opcore::expression_parser_program().to_vec(),
        2048,
        65536,
        status,
        cursor,
    )
}
fn batch() -> (Vec<u8>, Vec<u8>) {
    let mut cases: Vec<_> = [
        "1+2*3",
        "2**3**2",
        "(1+2)*3",
        "value+(3*2)",
        "(3*2)+value",
        "($-$)+(3*2)",
        "value-value+(3*2)",
        "value+$",
        "-~+1",
        "<value",
        ">value",
        "<value+1",
        ">value+256",
        "!0",
        "1<2",
        "1>=2",
        "1==2",
        "1!=2",
        "1&&2||3",
        "1^^2",
        "1<<2|3&4^5",
        "4294967295",
        "4294967296",
        "$123456789abcdef",
        "9223372036854775807-4294967296",
        "-9223372036854775807-1",
    ]
    .into_iter()
    .map(success)
    .collect();
    let mut alternate = success("value+1");
    alternate.tokens[0] = 1;
    cases.push(alternate);
    cases.push(success(&["1"; 20].join("+")));
    cases.push(success(&["value"; 8].join("**")));
    let deep = ["value"; 10].join("**");
    let mut case = rejected(&deep, 4, 49);
    case.mode = 0;
    cases.push(case);
    cases.push(success(&format!("{}1{}", "(".repeat(16), ")".repeat(16))));
    let canonical = vm::vm_opcore::expression_parser_program().to_vec();
    let wide = numeric("4294967296").0;
    for length in 1..wide.len() {
        cases.push(failure(
            wide[..length].to_vec(),
            canonical.clone(),
            2048,
            8192,
            1,
            0,
        ));
    }
    let mut overflowing = vec![64];
    overflowing.extend((i64::MAX as u64 + 1).to_be_bytes());
    cases.push(failure(overflowing, canonical.clone(), 2048, 8192, 1, 0));
    for mode in 1..=8 {
        let mut case = rejected("1", if mode >= 5 { 3 } else { 2 }, 0);
        case.mode = mode;
        cases.push(case);
    }
    for (source, cursor) in [
        ("1+", 6),
        ("(1", 6),
        ("{1", 6),
        ("{1,}", 7),
        ("{1 2}", 6),
        ("1[", 6),
        ("1[0", 11),
        ("1[0,1]", 11),
        (".bound", 5),
        (".bound(1", 11),
        (".bound(1,)", 12),
        (".bound(1 2)", 11),
    ] {
        cases.push(rejected(source, 1, cursor));
    }
    for source in [
        "{}",
        "{1}",
        "{1,2,3}",
        "{-1,(2+3),+4}",
        "{{1},{2,3}}",
        "1..2",
        "1..=3",
        "4..0:-2",
        "0..=6:2",
        "(0..=6:2)[1]",
        "value[0]",
        "{1,2}[1]",
        "{{1,2}}[0][1]",
        ".len({1,2})",
        "1?2:3",
        "0?1:0?2:3",
        "1?0?4:5:6",
        "1||0?2+3:4*5",
        "value?{1,2}:{3}",
        "(value?{1}:{2})[0]",
        "value?(1..=3):(9..3:-2)",
    ] {
        cases.push(typed_success(source));
    }
    for source in [".bound()", ".bound(1,2,3)", ".bound(.bound({}),(-1))"] {
        cases.push(classified(source));
    }
    cases.push(rejected(".bound()", 1, 7));
    cases.push(rejected(".len()", 1, 7));
    cases.push(rejected("len", 1, 4));
    cases.push(success(&format!("{}1{}", "{".repeat(16), "}".repeat(16))));
    let wide = vec!["1"; 65].join(",");
    cases.push(typed_success(&format!("{{{wide}}}")));
    cases.push(classified(&format!(".bound({wide})")));
    cases.push(rejected(
        &format!("{}1{}", "{".repeat(17), "}".repeat(17)),
        4,
        17,
    ));
    cases.push(rejected(
        &format!("{}1{}", "(".repeat(17), ")".repeat(17)),
        4,
        16,
    ));
    let mut prefix = success("1");
    prefix.tokens = numeric("1,2").0;
    cases.push(prefix);
    // A branch target and a return address can both exceed i16::MAX.
    // The literal still has the same Rust postfix and consumed token bytes.
    use package::ExvmOpcode as Op;
    let mut high = success("1");
    high.program = vec![0xff; 0x8004];
    high.program[..6].copy_from_slice(&[
        Op::Jump as u8,
        0,
        0x80,
        Op::BuildNumber as u8,
        Op::Advance as u8,
        Op::Return as u8,
    ]);
    high.program[0x8000..].copy_from_slice(&[Op::Call as u8, 3, 0, Op::End as u8]);
    high.steps = 6;
    cases.push(high);

    // Re-enter at PC zero for the inner expression. Its five steps count
    // against the same budget as the four steps in the outer expression.
    let mut group = typed_success("(1)");
    group.program = vec![
        Op::PeekKind as u8,
        package::ExvmTokenKind::OpenParen as u8,
        Op::JumpIfTrue as u8,
        8,
        0,
        Op::BuildNumber as u8,
        Op::Advance as u8,
        Op::End as u8,
        Op::ParseGrouping as u8,
        Op::End as u8,
    ];
    group.steps = 9;
    cases.push(failure(
        group.tokens.clone(),
        group.program.clone(),
        group.capacity,
        group.steps - 1,
        5,
        group.tokens.len() as u32,
    ));
    cases.push(group);

    let literal = numeric("1").0;
    // Missing operands must fail within the first step, before reading
    // tokens, including the shared unary/binary argument reader.
    for program in [
        vec![Op::PeekOperator as u8],
        vec![Op::ConsumeKind as u8],
        vec![Op::ConsumeOperator as u8],
        vec![Op::BuildUnary as u8],
        vec![Op::BuildRange as u8],
        vec![Op::Jump as u8, 0],
        vec![Op::Call as u8],
    ] {
        cases.push(failure(literal.clone(), program, 2048, 1, 2, 0));
    }
    for program in [
        vec![Op::PeekKind as u8],
        vec![Op::Jump as u8],
        vec![Op::JumpIfTrue as u8, 0],
        // Validate the target even when the predicate is false.
        vec![Op::JumpIfTrue as u8, 3, 0],
        vec![4],
        vec![0x43, 4],
        vec![1, 3, 0],
        vec![],
        vec![3, 0xff, 0xff],
        vec![3, 0],
        vec![0x05],
        vec![0x44],
        vec![0x71],
        vec![0x73],
        vec![0xff],
    ] {
        cases.push(failure(literal.clone(), program, 2048, 8192, 2, 0));
    }
    cases.push(failure(literal.clone(), vec![0x61, 0x20], 2048, 8192, 2, 5));
    cases.push(failure(literal.clone(), vec![1, 0, 0], 2048, 3, 5, 0));
    cases.push(failure(literal.clone(), canonical.clone(), 2048, 0, 5, 0));
    for (source, capacity, cursor) in [
        ("1", 0, 5),
        ("1", 8, 5),
        ("1", 9, 5),
        ("1+2", 18, 11),
        ("1+2", 19, 11),
    ] {
        cases.push(failure(
            numeric(source).0,
            canonical.clone(),
            capacity,
            8192,
            7,
            cursor,
        ));
    }
    cases.push(failure(
        vec![tk_constants()["KIND_NUMBER"], 0],
        canonical.clone(),
        2048,
        8192,
        1,
        0,
    ));
    cases.push(failure(
        vec![tk_constants()["KIND_IDENTIFIER"], 0, 7, 1],
        canonical,
        2048,
        8192,
        1,
        0,
    ));
    pack_batch(cases)
}
fn pack_batch(cases: Vec<Case>) -> (Vec<u8>, Vec<u8>) {
    assert!(cases.len() <= 128, "cases={}", cases.len());
    let mut input = (cases.len() as u32).to_be_bytes().to_vec();
    let mut expected = Vec::new();
    for case in cases {
        input.extend((case.tokens.len() as u16).to_be_bytes());
        input.extend((case.program.len() as u16).to_be_bytes());
        input.extend(case.capacity.to_be_bytes());
        input.extend(case.mode.to_be_bytes());
        input.extend(case.steps.to_be_bytes());
        input.extend(case.tokens);
        input.extend(case.program);
        if !input.len().is_multiple_of(2) {
            input.push(0);
        }
        expected.extend(case.expected);
    }
    assert!(input.len() <= 98304, "compiler input bytes={}", input.len());
    assert!(
        expected.len() <= 32768,
        "compiler output bytes={}",
        expected.len()
    );
    (input, expected)
}
fn string_batch() -> (Vec<u8>, Vec<u8>) {
    let mut cases: Vec<_> = [
        "'A'",
        "'AB'",
        "''",
        "'ABC'",
        "'\\n'",
        "'A'+1",
        "{1,'AB'}[1]",
    ]
    .into_iter()
    .map(typed_success)
    .collect();
    let canonical = vm::vm_opcore::expression_parser_program().to_vec();
    let string = numeric("'AB'").0;
    for length in 1..string.len() {
        cases.push(failure(
            string[..length].to_vec(),
            canonical.clone(),
            2048,
            8192,
            1,
            0,
        ));
    }
    for capacity in 0..5 {
        cases.push(failure(
            string.clone(),
            canonical.clone(),
            capacity,
            8192,
            7,
            4,
        ));
    }
    cases.push(failure(string.clone(), canonical.clone(), 5, 8192, 7, 4));
    let mut exact = typed_success("'AB'");
    exact.capacity = 6;
    cases.push(exact);
    let mut invalid_length = string;
    invalid_length[1] = 255;
    cases.push(failure(invalid_length, canonical, 2048, 8192, 1, 0));
    let mut scalar = rejected("'AB'", 6, 4);
    scalar.mode = 0;
    cases.push(scalar);
    pack_batch(cases)
}
fn struct_batch() -> (Vec<u8>, Vec<u8>) {
    let mut cases: Vec<_> = [
        "Point{}",
        "Point{x:1}",
        "Point{x:1,y:2}",
        "Point{Y:2,X:1}",
        "Point{x:(1+2)*3}",
        "Point{x:1?2:3,y:4..=8:2}",
        "Point{x:{1,2},y:Point{x:3}}.y.x",
        "Point{x:{Point{x:4}}}.x[0].x",
        "{Point{x:1},Point{x:2}}[1].x",
        "value?Point{x:1}:Point{x:2}",
        "Point{x:Point{y:5}.y}",
        "Point{x:1,x:2}",
        "Point{x:Point{a:1},y:Point{b:2}}",
    ]
    .into_iter()
    .map(typed_success)
    .collect();
    for source in [
        "Point{x:Point{a:1},y:Point{b:2}}",
        "Point{x:.bound(1)}",
        "Point{x:.len()}",
        "Point{x:{1,2}}",
    ] {
        cases.push(classified(source));
    }
    let mut numeric_prefix = success("1");
    numeric_prefix.tokens = numeric("1{x:2}").0;
    cases.push(numeric_prefix);
    let mut alternate = typed_success("Point{x:1}");
    alternate.tokens[0] = 1;
    alternate.tokens[5] = 1;
    cases.push(alternate);
    let mut qualified = typed_success("Point{x:1}");
    qualified.tokens[8] = 0xfe;
    cases.push(qualified);
    // Distinct opaque nominal/member IDs survive payloads and classification.
    let mut opaque = typed_success("Point{x:1,y:2}");
    for (start, id) in [(1, 123u16), (6, 11), (17, 12)] {
        opaque.tokens[start..start + 2].copy_from_slice(&id.to_be_bytes());
    }
    let used = u32::from_be_bytes(opaque.expected[8..12].try_into().unwrap()) as usize;
    for (start, id) in [(19, 123u16), (23, 11), (25, 12)] {
        opaque.expected[16 + start..16 + start + 2].copy_from_slice(&id.to_le_bytes());
    }
    for (event, id) in [(0, 11u16), (1, 12)] {
        let start = 16 + used + event * 6 + 2;
        opaque.expected[start..start + 2].copy_from_slice(&id.to_be_bytes());
    }
    cases.push(opaque);
    for (source, cursor) in [
        ("Point{", 5),
        ("Point{x}", 9),
        ("Point{x:}", 10),
        ("Point{x:1", 15),
        ("Point{x:1,}", 16),
        ("Point{x:1 y:2}", 15),
        ("Point{1:2}", 5),
        ("Point{x:1,,y:2}", 16),
    ] {
        cases.push(rejected(source, 1, cursor));
    }
    let canonical = vm::vm_opcore::expression_parser_program().to_vec();
    let mut dotted = numeric("Point{x:1}").0;
    dotted.splice(9..9, [tk_constants()["KIND_DOT"], 0, 0, 7, 0]);
    cases.push(failure(dotted, canonical.clone(), 2048, 8192, 1, 9));
    let tokens = numeric("Point{x:1}").0;
    for length in 1..4 {
        cases.push(failure(
            tokens[..length].to_vec(),
            canonical.clone(),
            2048,
            8192,
            1,
            0,
        ));
        cases.push(failure(
            tokens[..5 + length].to_vec(),
            canonical.clone(),
            2048,
            8192,
            1,
            5,
        ));
    }
    let mut qualified = tokens;
    qualified[8] = 1;
    cases.push(failure(qualified, canonical.clone(), 2048, 8192, 1, 5));
    let nested = (0..16).fold("1".to_owned(), |value, _| format!("Point{{x:{value}}}"));
    cases.push(typed_success(&nested));
    cases.push(rejected(&format!("Point{{x:{nested}}}"), 4, 164));
    cases.push(failure(
        numeric("{x:1}").0,
        vec![package::ExvmOpcode::ParseStructLiteralIfPresent as u8],
        2048,
        8192,
        1,
        0,
    ));
    // A failed parse publishes no earlier field events; a tiny recipe region
    // similarly rejects atomically after parsing nested accepted fields.
    cases.push(rejected("Point{x:1,y:Point{z:}}", 1, 31));
    let mut tiny = typed_success("Point{x:1}");
    tiny.capacity = 10;
    tiny.expected = result(7, 16, &[], &[]);
    cases.push(tiny);
    let mut fields = classified(&format!("Point{{x:{{{}}}}}", vec!["1"; 65].join(",")));
    fields.capacity = 0;
    cases.push(fields);
    let mixed = |depth| {
        (0..depth).fold("value[0]".to_owned(), |source, level| match level % 3 {
            0 => format!("{{{source}}}"),
            1 => format!(".bound({source})"),
            _ => format!("({source})"),
        })
    };
    cases.push(classified(&mixed(15)));
    let (tokens, core) = numeric(&mixed(16));
    let cursor = core
        .iter()
        .find(|token| matches!(token.kind, TokenKind::OpenBracket))
        .unwrap()
        .span
        .col_start as u32;
    let mut too_deep = failure(tokens, canonical.clone(), 2048, 65536, 4, cursor);
    too_deep.mode = FIELDS_MODE;
    cases.push(too_deep);
    let mut exact = typed_success("Point{x:1}");
    exact.capacity = u32::from_be_bytes(exact.expected[8..12].try_into().unwrap()) as u16;
    cases.push(exact);
    let mut syntax_priority = rejected("Point{x:1,y:}", 1, 21);
    syntax_priority.capacity = 0;
    cases.push(syntax_priority);
    // The former 128-node workspace bound now counts grammar constructions,
    // independently of output bytes. A failed final construction exposes no
    // earlier bytes or field events and retains the exact bounded cursor.
    cases.push(typed_success(&vec!["1"; 64].join("+")));
    cases.push(rejected(&vec!["1"; 65].join("+"), 3, 389));
    let with_fields = format!("Point{{a:1,x:{}}}", vec!["1"; 63].join("+"));
    cases.push(rejected(&with_fields, 3, 398));
    let mut fields_overflow = rejected(&with_fields, 3, 398);
    fields_overflow.mode = FIELDS_MODE;
    fields_overflow.capacity = 0;
    cases.push(fields_overflow);
    // Semantic recipe errors are deferred until the complete grammar prefix
    // is accepted. Nested calls and fields retain parse-before-emission cursor
    // and syntax precedence even after a rejected builtin/arity was seen.
    for source in [".len(len)", ".len(1,2)", ".bound(1)+2"] {
        let consumed = numeric(source).0.len() as u32;
        cases.push(rejected(source, 1, consumed));
    }
    cases.push(rejected("Point{x:len,y:}", 1, 20));
    cases.push(rejected("Point{x:.len(1,2),y:}", 1, 34));
    cases.push(rejected(".bound(1)+", 1, 13));
    pack_batch(cases)
}

fn syntax_text_ast(expr: &Expr) -> bool {
    match expr {
        Expr::Identifier(..) | Expr::Register(..) | Expr::Number(..) | Expr::String(..) => true,
        Expr::Binary {
            op: BinaryOp::Subtract,
            left,
            right,
            ..
        } => syntax_text_ast(left) && syntax_text_ast(right),
        _ => false,
    }
}
fn syntax_text_tape(bytes: &[u8]) -> bool {
    let mut stack = Vec::new();
    for event in bytes.as_chunks::<12>().0 {
        let arity = u16::from_be_bytes([event[2], event[3]]) as usize;
        assert!(stack.len() >= arity);
        let children = stack.split_off(stack.len() - arity);
        let text = matches!(event[0], 1..=4)
            || (event[0] == 8
                && event[1] == package::ExvmOperatorKind::Minus as u8
                && children.iter().all(|text| *text));
        stack.push(text);
    }
    assert_eq!(stack.len(), 1);
    stack[0]
}
#[test]
fn expression_syntax_observation_matches_live_ast() {
    for source in [
        "key=(a-b)",
        "(key)=value",
        "a-b-c",
        "-(a)",
        ".unknown(a)",
        "{a,b}",
        "Point{x:a}",
        "a[1]",
        "a.member",
        "?",
        "$",
        "\"a\"",
        "a?b:c",
        "1..=3",
        "(a)",
        "a+b",
        "a/b",
    ] {
        let (_, core) = numeric(source);
        let ast =
            vm::vm_opcore::parse_expression_tokens(core.clone(), Span::default(), None).unwrap();
        let tape =
            vm::vm_opcore::parse_expression_syntax_tokens(core.clone(), Span::default(), 2048)
                .unwrap();
        assert_eq!(syntax_text_tape(&tape), syntax_text_ast(&ast), "{source}");
        assert!(vm::vm_opcore::parse_expression_syntax_tokens(
            core.clone(),
            Span::default(),
            tape.len() - 1
        )
        .is_err());
        assert_eq!(
            format!(
                "{:?}",
                vm::vm_opcore::parse_expression_tokens(core, Span::default(), None).unwrap()
            ),
            format!("{ast:?}")
        );
        if source.starts_with("key=") {
            let root = &tape[tape.len() - 12..];
            assert_eq!(&root[..2], &[8, package::ExvmOperatorKind::Eq as u8]);
            let right = &tape[tape.len() - 24..tape.len() - 12];
            let start = u16::from_be_bytes([right[4], right[5]]) as usize;
            let end = u16::from_be_bytes([right[6], right[7]]) as usize;
            let (_, core) = numeric(source);
            let right_tokens = core
                .into_iter()
                .filter(|t| t.span.col_start >= start && t.span.col_end <= end)
                .collect();
            let isolated =
                vm::vm_opcore::parse_expression_syntax_tokens(right_tokens, Span::default(), 2048)
                    .unwrap();
            assert_eq!(&tape[12..tape.len() - 12], isolated);
        }
    }
    let (_, mut core) = numeric("a");
    core[0].span.col_end = 65536;
    assert!(vm::vm_opcore::parse_expression_syntax_tokens(core, Span::default(), 2048).is_err());
}

fn syntax_batch() -> (Vec<u8>, Vec<u8>) {
    let mut cases = Vec::new();
    for source in [
        "key=value",
        "(key)=(value)",
        "a-b-c",
        "-(name)",
        "a/b",
        "a+b",
        ".unknown(a,{b,c})",
        "{a,b}",
        "Point{x:a,y:{b,c}}",
        "a[1]",
        "a.member",
        "?",
        "$",
        "\"name\"",
        "a?b:c",
        "1..=3",
        "(a)",
        "{}",
        ".unknown()",
        "a=(b-c)",
        "Point{x:(a+b),y:Other{z:c}}",
    ] {
        let (tokens, core) = numeric(source);
        let payload =
            vm::vm_opcore::parse_expression_syntax_tokens(core.clone(), Span::default(), 2048)
                .unwrap();
        let ast =
            vm::vm_opcore::parse_expression_tokens(core.clone(), Span::default(), None).unwrap();
        let mut fields = Vec::new();
        field_events(&ast, &core, &mut fields);
        cases.push(Case {
            expected: result(0, tokens.len() as u32, &payload, &fields),
            tokens,
            program: vm::vm_opcore::expression_parser_program().to_vec(),
            capacity: 2048,
            steps: 65536,
            mode: SYNTAX_MODE,
        });
    }
    // A raw Register survives syntax observation; ordinary bound compilation
    // deliberately treats both packed name kinds as source bindings.
    let (mut tokens, mut core) = numeric("a");
    tokens[0] = tk_constants()["KIND_REGISTER"];
    core[0].kind = TokenKind::Register("bound".to_owned());
    let payload =
        vm::vm_opcore::parse_expression_syntax_tokens(core, Span::default(), 2048).unwrap();
    assert_eq!(payload[0], 2);
    cases.push(Case {
        expected: result(0, tokens.len() as u32, &payload, &[]),
        tokens,
        program: vm::vm_opcore::expression_parser_program().to_vec(),
        capacity: 2048,
        steps: 65536,
        mode: SYNTAX_MODE,
    });
    let mut capacity = success_mode("a-b", FIELDS_MODE);
    capacity.mode = SYNTAX_MODE;
    capacity.capacity = 35;
    capacity.expected = result(7, capacity.tokens.len() as u32, &[], &[]);
    cases.push(capacity);
    for source in ["a+", ".unknown(a,)", "Point{x:}", "(a,b)"] {
        let mut case = rejected(source, 1, 0);
        case.mode = SYNTAX_MODE;
        // Syntax rejection shares the ordinary parser and exact packed cursor.
        let (_, core) = numeric(source);
        assert!(
            vm::vm_opcore::parse_expression_syntax_tokens(core, Span::default(), 2048).is_err()
        );
        // Delimiter failures leave the offending close/comma untouched.
        let consumed = match source {
            "(a,b)" => 5,
            ".unknown(a,)" | "Point{x:}" => case.tokens.len() - 1,
            _ => case.tokens.len(),
        };
        case.expected = result(1, consumed as u32, &[], &[]);
        cases.push(case);
    }
    pack_batch(cases)
}

#[test]
fn native_expression_syntax_observation_host_assembles() {
    let (input, _) = syntax_batch();
    assert!(!assemble(&workspace_root(), &input).1.is_empty());
}
#[test]
#[ignore = "requires configured FS-UAE; fresh canonical syntax constructor batch"]
fn native_expression_syntax_observation_fs_uae() {
    run_native_batch(syntax_batch(), "canonical-exvm-syntax-observation");
}

pub(crate) struct Scratch(PathBuf);
impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}
fn assemble(root: &Path, input: &[u8]) -> (Scratch, Vec<u8>, String) {
    assemble_harness(
        root,
        input,
        "native/motorola68000/amigaos/tests/assembler/exvm_harness.asm",
    )
}
pub(crate) fn assemble_harness(
    root: &Path,
    input: &[u8],
    harness: &str,
) -> (Scratch, Vec<u8>, String) {
    use clap::Parser;
    use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};
    let path = std::env::temp_dir().join(format!(
        "opforge-exvm-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    std::fs::create_dir(&path).unwrap();
    let scratch = Scratch(path);
    std::fs::write(scratch.0.join("binary-exvm-cases.bin"), input).unwrap();
    let source = std::fs::read_to_string(root.join(harness)).unwrap();
    let entry = scratch.0.join("entry.asm");
    std::fs::write(&entry, &source).unwrap();
    let cli = Cli::parse_from([
        "opForge".to_owned(),
        entry.to_string_lossy().into_owned(),
        "--cpu".into(),
        "68020".into(),
        "-M".into(),
        root.join("native/motorola68000")
            .to_string_lossy()
            .into_owned(),
        "-I".into(),
        root.join("native/motorola68000/amigaos")
            .to_string_lossy()
            .into_owned(),
        "-I".into(),
        root.join("native/motorola68000/amigaos/debug")
            .to_string_lossy()
            .into_owned(),
    ]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(scratch.0.clone());
    run_with_validated_cli_with_context(&cli, &config).unwrap_or_else(|error| match error {
        cli_core::CliRunError::Assembler { error, .. } => {
            panic!(
                "native EXVM component: {error}; diagnostics: {:?}",
                error.diagnostics()
            )
        }
        cli_core::CliRunError::Workflow { error, .. } => panic!("native EXVM component: {error}"),
        _ => panic!("native EXVM component warnings"),
    });
    let image = std::fs::read(scratch.0.join("binary-exvm.hunk")).unwrap();
    (scratch, image, source)
}

#[test]
fn native_expression_compiler_live_postfix_oracle() {
    let (input, expected) = batch();
    assert!(input.len() > 1024 && expected.len() > 1024);
    let core: Vec<_> = tokenize("'AB'")
        .iter()
        .map(PortableToken::to_core_token)
        .collect();
    assert!(
        matches!(vm::vm_opcore::parse_expression_tokens(core, Span::default(), None).unwrap(), Expr::String(bytes, _) if bytes == b"AB")
    );
}
#[test]
fn native_expression_compiler_string_boundaries_host_assembles() {
    let (input, expected) = string_batch();
    assert!(!expected.is_empty());
    assert!(!assemble(&workspace_root(), &input).1.is_empty());
}
#[test]
#[ignore = "requires configured FS-UAE; fresh string offset/bounds compiler batch"]
fn native_expression_compiler_string_boundaries_fs_uae() {
    run_native_batch(string_batch(), "canonical-exvm-string-boundaries");
}
#[test]
fn native_expression_compiler_host_assembles() {
    let (input, _) = batch();
    assert!(!assemble(&workspace_root(), &input).1.is_empty());
}
#[test]
#[ignore = "requires configured FS-UAE; one fresh canonical postfix compiler batch"]
fn native_expression_compiler_fs_uae() {
    run_native_batch(batch(), "canonical-exvm-numeric-compiler");
}

// Keep the full byte domain under the harness's 128-case limit per run.
// The Rust contract, not the native dispatch table, owns opcode membership.
fn dispatch_cases() -> [(&'static str, Vec<Case>); 3] {
    use package::ExvmOpcode as Op;
    let tokens = numeric("1").0;
    let invalid = |range: std::ops::RangeInclusive<u8>| {
        range
            .filter(|&byte| Op::from_u8(byte).is_none())
            .map(|byte| failure(tokens.clone(), vec![byte], 2048, 1, 2, 0))
            .collect()
    };
    let mut targets = Vec::new();
    for op in [Op::Jump, Op::JumpIfTrue, Op::Call] {
        let op = op as u8;
        // Even a false conditional reads and verifies the entire target.
        // Check no operand, one byte, exactly the end, and bad high bytes.
        for steps in [0, 1, 2, 3, 7] {
            for operand in [&[][..], &[0], &[3, 0], &[0xff, 0xff], &[2, 1]] {
                let mut program = vec![op];
                program.extend_from_slice(operand);
                let status = if steps == 0 { 5 } else { 2 };
                targets.push(failure(tokens.clone(), program, 2048, steps, status, 0));
            }
        }
        // A valid zero offset consumes the one allowed step. Only the next
        // dispatch may report exhaustion, even at the end of the program.
        targets.push(failure(tokens.clone(), vec![op, 0, 0], 2048, 1, 5, 0));
    }
    [
        ("exvm-unknown-low", invalid(0..=127)),
        ("exvm-unknown-high", invalid(128..=255)),
        ("exvm-target-bounds", targets),
    ]
}

#[test]
fn native_expression_compiler_dispatch_host_assembles() {
    for (_, cases) in dispatch_cases() {
        let count = cases.len();
        let (input, expected) = pack_batch(cases);
        assert_eq!(expected.len(), count * 16);
        assert!(!assemble(&workspace_root(), &input).1.is_empty());
    }
}

#[test]
#[ignore = "requires configured FS-UAE and fresh EXVM rejection batches"]
fn native_expression_compiler_dispatch_fs_uae() {
    for (name, cases) in dispatch_cases() {
        run_native_batch(pack_batch(cases), name);
    }
}

fn run_native_batch(batch: (Vec<u8>, Vec<u8>), name: &'static str) {
    run_native_harness(
        batch,
        name,
        "native/motorola68000/amigaos/tests/assembler/exvm_harness.asm",
    )
}
pub(crate) fn run_native_harness(
    (input, expected): (Vec<u8>, Vec<u8>),
    name: &'static str,
    harness: &str,
) {
    use crate::fs_uae_smoke::{
        run_prebuilt_compact_cli_case_from_env, OpforgeNativeCliPackageMode,
        OpforgeNativeCliParityCase, OpforgeNativeCliProof,
    };
    let root = workspace_root();
    let diagnostic = std::env::var_os("OPFORGE_NATIVE_MISMATCH_DIR").map(|directory| {
        PathBuf::from(directory)
            .join(name)
            .join("Work/binary-exvm-nodes.native")
    });
    if let Some(path) = &diagnostic {
        // Never confuse a previous diagnostic with this fresh invocation.
        match std::fs::remove_file(path) {
            Ok(()) => {}
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
            Err(error) => panic!("clear previous compiler diagnostic: {error}"),
        }
    }
    let (_scratch, image, source) = assemble_harness(&root, &input, harness);
    let case = OpforgeNativeCliParityCase {
        name,
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(source.as_bytes()),
        command_template: Some(""),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &[],
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/binary-exvm-nodes.bin",
            rust_oracle: &expected,
        },
    };
    let result =
        run_prebuilt_compact_cli_case_from_env(&root, &case, &image).unwrap_or_else(|error| {
            if let Some(path) = &diagnostic {
                if let Ok(actual) = std::fs::read(path) {
                    let count = u32::from_be_bytes(input[..4].try_into().unwrap()) as usize;
                    eprintln!("{}", batch_differences(&actual, &expected, count));
                }
            }
            panic!("fresh compiler batch completion: {error}")
        });
    let FsUaeSmokeOutcome::Completed { runs } = result else {
        panic!("native execution required")
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].success && runs[0].protocol_completed && runs[0].exit_code == Some(0));
    eprintln!(
        "EXVM_POSTFIX cases={} oracle_bytes={} image_bytes={} seconds={:?} exact=true",
        u32::from_be_bytes(input[..4].try_into().unwrap()),
        expected.len(),
        image.len(),
        runs[0].start_to_done_host_seconds
    );
}

// Decode each bounded result independently: one changed event or payload length
// must not shift the comparison for every following case.
fn batch_differences(actual: &[u8], expected: &[u8], count: usize) -> String {
    fn record(bytes: &[u8], start: usize) -> Option<(&[u8], [u32; 4])> {
        let mut words = [0; 4];
        let header = bytes.get(start..start.checked_add(16)?)?;
        for (word, value) in words.iter_mut().zip(be_u32s(header)) {
            *word = value;
        }
        let end = start
            .checked_add(16)?
            .checked_add(words[2] as usize)?
            .checked_add((words[3] as usize).checked_mul(6)?)?;
        let end = end.checked_add(end % 2)?;
        Some((bytes.get(start..end)?, words))
    }
    let mut native_start = 0;
    let mut rust_start = 0;
    let mut details = Vec::new();
    for index in 0..count {
        let (Some((native, native_words)), Some((rust, rust_words))) =
            (record(actual, native_start), record(expected, rust_start))
        else {
            details.push(format!(
                "case {index}: invalid result bounds native@{native_start} rust@{rust_start}"
            ));
            break;
        };
        if native != rust {
            let first = native.iter().zip(rust).position(|(a, b)| a != b);
            details.push(format!(
                "case {index}: native@{native_start} bytes={} header={native_words:?}; rust@{rust_start} bytes={} header={rust_words:?}; first relative mismatch={first:?}",
                native.len(), rust.len()
            ));
        }
        native_start += native.len();
        rust_start += rust.len();
    }
    details.push(format!(
        "decoded native={native_start}/{} rust={rust_start}/{}",
        actual.len(),
        expected.len()
    ));
    details.join("\n")
}

#[test]
fn native_expression_compiler_struct_live_postfix_oracle() {
    let (input, expected) = struct_batch();
    assert!(input.len() > 1024 && expected.len() > 1024);
}
#[test]
#[ignore = "requires configured FS-UAE; one fresh canonical struct postfix batch"]
fn native_expression_compiler_struct_fs_uae() {
    run_native_batch(struct_batch(), "canonical-exvm-struct-compiler");
}
