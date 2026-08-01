// SPDX-License-Identifier: GPL-3.0-or-later

use opcore::parser::Expr;
use opcore::tokenizer::Span;
use registry::family::{AssemblerContext, FamilyEncodeResult};
use types::symbol::SymbolTable;

use super::operand::{parse_operands, FamilyOperand};

fn span() -> Span {
    Span {
        line: 1,
        col_start: 1,
        col_end: 1,
    }
}

fn register(name: &str) -> Expr {
    Expr::Register(name.to_string(), span())
}

fn immediate(value: i64) -> Expr {
    Expr::Number(value.to_string(), span())
}

struct TestContext {
    symbols: SymbolTable,
}

impl TestContext {
    fn new() -> Self {
        Self {
            symbols: SymbolTable::new(),
        }
    }
}

impl AssemblerContext for TestContext {
    fn eval_expr(&self, expr: &Expr) -> Result<i64, String> {
        match expr {
            Expr::Number(value, _) => value
                .parse()
                .map_err(|_| format!("expected integer literal, got {value}")),
            _ => Err("expected integer literal".to_string()),
        }
    }

    fn symbols(&self) -> &SymbolTable {
        &self.symbols
    }

    fn has_symbol(&self, _name: &str) -> bool {
        false
    }

    fn symbol_is_finalized(&self, _name: &str) -> Option<bool> {
        None
    }

    fn current_address(&self) -> u32 {
        0
    }

    fn pass(&self) -> u8 {
        2
    }
}

fn encode(mnemonic: &str, operands: Vec<Expr>) -> FamilyEncodeResult<Vec<u8>> {
    let operands = parse_operands(mnemonic, &operands).expect("valid RV32I operand grammar");
    super::handler::encode_instruction(mnemonic, &operands, &TestContext::new())
}

fn assert_encoded(mnemonic: &str, operands: Vec<Expr>, expected: [u8; 4]) {
    match encode(mnemonic, operands) {
        FamilyEncodeResult::Ok(bytes) => assert_eq!(bytes, expected),
        result => panic!("expected {mnemonic} to encode, got {result:?}"),
    }
}

#[test]
fn load_and_jalr_parsers_accept_offset_base_memory_syntax() {
    let operands = parse_operands(
        "lw",
        &[
            register("a0"),
            Expr::Indirect(
                Box::new(Expr::Tuple(
                    vec![Expr::Number("16".to_string(), span()), register("sp")],
                    span(),
                )),
                span(),
            ),
        ],
    )
    .expect("valid RV32I load operands");

    assert!(matches!(
        operands[0],
        FamilyOperand::Register { number: 10, .. }
    ));
    assert!(matches!(operands[1], FamilyOperand::Memory { base: 2, .. }));

    assert!(parse_operands(
        "jalr",
        &[
            register("ra"),
            Expr::Indirect(Box::new(register("sp")), span()),
        ],
    )
    .is_ok());
}

#[test]
fn parser_rejects_unknown_register_spellings() {
    let error = parse_operands("add", &[register("x1"), register("x2"), register("x32")])
        .expect_err("x32 is outside the RV32I register file");

    assert!(error.message.contains("invalid RV32I register x32"));
}

#[test]
fn parser_rejects_malformed_operand_shapes() {
    let load_error = parse_operands("lw", &[register("x1"), register("x2")])
        .expect_err("loads require offset(base-register) syntax");
    let system_error = parse_operands("ecall", &[Expr::Number("1".to_string(), span())])
        .expect_err("ecall has no operands");

    assert!(load_error.message.contains("offset(base-register)"));
    assert!(system_error.message.contains("does not accept operands"));
}

#[test]
fn encoder_emits_little_endian_u_type_words() {
    assert_encoded(
        "lui",
        vec![register("x1"), immediate(74_565)],
        [0xb7, 0x50, 0x34, 0x12],
    );
    assert_encoded(
        "auipc",
        vec![register("x2"), immediate(-1)],
        [0x17, 0xf1, 0xff, 0xff],
    );
}

#[test]
fn encoder_emits_byte_exact_register_immediate_words() {
    let cases = [
        ("addi", "x1", "x2", -1, [0x93, 0x00, 0xf1, 0xff]),
        ("slti", "x3", "x4", 7, [0x93, 0x21, 0x72, 0x00]),
        ("sltiu", "x5", "x6", -8, [0x93, 0x32, 0x83, 0xff]),
        ("xori", "x7", "x8", 85, [0x93, 0x43, 0x54, 0x05]),
        ("ori", "x9", "x10", 1, [0x93, 0x64, 0x15, 0x00]),
        ("andi", "x11", "x12", -2048, [0x93, 0x75, 0x06, 0x80]),
    ];

    for (mnemonic, rd, rs1, value, expected) in cases {
        assert_encoded(
            mnemonic,
            vec![register(rd), register(rs1), immediate(value)],
            expected,
        );
    }
}

#[test]
fn encoder_emits_byte_exact_shift_immediates_at_rv32_boundaries() {
    let cases = [
        ("slli", "x13", "x14", 0, [0x93, 0x16, 0x07, 0x00]),
        ("slli", "x13", "x14", 31, [0x93, 0x16, 0xf7, 0x01]),
        ("srli", "x15", "x16", 0, [0x93, 0x57, 0x08, 0x00]),
        ("srli", "x15", "x16", 31, [0x93, 0x57, 0xf8, 0x01]),
        ("srai", "x17", "x18", 0, [0x93, 0x58, 0x09, 0x40]),
        ("srai", "x17", "x18", 31, [0x93, 0x58, 0xf9, 0x41]),
    ];

    for (mnemonic, rd, rs1, value, expected) in cases {
        assert_encoded(
            mnemonic,
            vec![register(rd), register(rs1), immediate(value)],
            expected,
        );
    }
}

#[test]
fn encoder_emits_byte_exact_register_register_words() {
    let cases = [
        ("add", "x1", "x2", "x3", [0xb3, 0x00, 0x31, 0x00]),
        ("sub", "x4", "x5", "x6", [0x33, 0x82, 0x62, 0x40]),
        ("sll", "x7", "x8", "x9", [0xb3, 0x13, 0x94, 0x00]),
        ("slt", "x10", "x11", "x12", [0x33, 0xa5, 0xc5, 0x00]),
        ("sltu", "x13", "x14", "x15", [0xb3, 0x36, 0xf7, 0x00]),
        ("xor", "x16", "x17", "x18", [0x33, 0xc8, 0x28, 0x01]),
        ("srl", "x19", "x20", "x21", [0xb3, 0x59, 0x5a, 0x01]),
        ("sra", "x22", "x23", "x24", [0x33, 0xdb, 0x8b, 0x41]),
        ("or", "x25", "x26", "x27", [0xb3, 0x6c, 0xbd, 0x01]),
        ("and", "x28", "x29", "x30", [0x33, 0xfe, 0xee, 0x01]),
    ];

    for (mnemonic, rd, rs1, rs2, expected) in cases {
        assert_encoded(
            mnemonic,
            vec![register(rd), register(rs1), register(rs2)],
            expected,
        );
    }
}

#[test]
fn encoder_rejects_out_of_range_immediates() {
    let cases = [
        (
            "addi",
            vec![register("x1"), register("x2"), immediate(2048)],
        ),
        (
            "addi",
            vec![register("x1"), register("x2"), immediate(-2049)],
        ),
        ("lui", vec![register("x1"), immediate(1_048_576)]),
        ("lui", vec![register("x1"), immediate(-524_289)]),
        ("slli", vec![register("x1"), register("x2"), immediate(-1)]),
        ("srai", vec![register("x1"), register("x2"), immediate(32)]),
    ];

    for (mnemonic, operands) in cases {
        match encode(mnemonic, operands) {
            FamilyEncodeResult::Error { message, .. } => {
                assert!(message.contains("out of range"), "{message}");
            }
            result => panic!("expected {mnemonic} range error, got {result:?}"),
        }
    }
}
