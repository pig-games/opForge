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

fn memory(offset: i64, base: &str) -> Expr {
    Expr::Indirect(
        Box::new(Expr::Tuple(vec![immediate(offset), register(base)], span())),
        span(),
    )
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
    let multiply_error = parse_operands("mul", &[register("a0"), register("a1")])
        .expect_err("RV32M register-register instructions require three operands");

    assert!(load_error.message.contains("offset(base-register)"));
    assert!(system_error.message.contains("does not accept operands"));
    assert!(multiply_error.message.contains("mul requires 3 operands"));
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
fn encoder_emits_byte_exact_rv32m_register_register_words() {
    let cases = [
        ("mul", [0xb3, 0x00, 0x31, 0x02]),
        ("mulh", [0xb3, 0x10, 0x31, 0x02]),
        ("mulhsu", [0xb3, 0x20, 0x31, 0x02]),
        ("mulhu", [0xb3, 0x30, 0x31, 0x02]),
        ("div", [0xb3, 0x40, 0x31, 0x02]),
        ("divu", [0xb3, 0x50, 0x31, 0x02]),
        ("rem", [0xb3, 0x60, 0x31, 0x02]),
        ("remu", [0xb3, 0x70, 0x31, 0x02]),
    ];

    for (mnemonic, expected) in cases {
        assert_encoded(
            mnemonic,
            vec![register("ra"), register("sp"), register("gp")],
            expected,
        );
    }
}

#[test]
fn encoder_emits_byte_exact_load_and_store_words() {
    let load_cases = [
        ("lb", "x1", -2048, "x2", [0x83, 0x00, 0x01, 0x80]),
        ("lh", "x3", 16, "x4", [0x83, 0x11, 0x02, 0x01]),
        ("lw", "x5", -1, "x6", [0x83, 0x22, 0xf3, 0xff]),
        ("lbu", "x7", 0, "x8", [0x83, 0x43, 0x04, 0x00]),
        ("lhu", "x9", 2047, "x10", [0x83, 0x54, 0xf5, 0x7f]),
    ];
    for (mnemonic, rd, offset, base, expected) in load_cases {
        assert_encoded(mnemonic, vec![register(rd), memory(offset, base)], expected);
    }

    let store_cases = [
        ("sb", "x1", -2048, "x2", [0x23, 0x00, 0x11, 0x80]),
        ("sh", "x3", 16, "x4", [0x23, 0x18, 0x32, 0x00]),
        ("sw", "x5", -1, "x6", [0xa3, 0x2f, 0x53, 0xfe]),
    ];
    for (mnemonic, rs2, offset, base, expected) in store_cases {
        assert_encoded(
            mnemonic,
            vec![register(rs2), memory(offset, base)],
            expected,
        );
    }
}

#[test]
fn encoder_emits_byte_exact_control_transfer_words() {
    let branch_cases = [
        ("beq", "x1", "x2", -4096, [0x63, 0x80, 0x20, 0x80]),
        ("bne", "x3", "x4", 2, [0x63, 0x91, 0x41, 0x00]),
        ("blt", "x5", "x6", 4094, [0xe3, 0xcf, 0x62, 0x7e]),
        ("bge", "x7", "x8", -2, [0xe3, 0xdf, 0x83, 0xfe]),
        ("bltu", "x9", "x10", 4, [0x63, 0xe2, 0xa4, 0x00]),
        ("bgeu", "x11", "x12", -4, [0xe3, 0xfe, 0xc5, 0xfe]),
    ];
    for (mnemonic, rs1, rs2, target, expected) in branch_cases {
        assert_encoded(
            mnemonic,
            vec![register(rs1), register(rs2), immediate(target)],
            expected,
        );
    }

    assert_encoded(
        "jal",
        vec![register("x1"), immediate(-1_048_576)],
        [0xef, 0x00, 0x00, 0x80],
    );
    assert_encoded(
        "jal",
        vec![register("x2"), immediate(1_048_574)],
        [0x6f, 0xf1, 0xff, 0x7f],
    );
    assert_encoded(
        "jalr",
        vec![register("x3"), memory(-2048, "x4")],
        [0xe7, 0x01, 0x02, 0x80],
    );
}

#[test]
fn encoder_emits_byte_exact_fence_and_system_words() {
    assert_encoded(
        "fence",
        vec![immediate(10), immediate(5)],
        [0x0f, 0x00, 0x50, 0x0a],
    );
    assert_encoded("ecall", vec![], [0x73, 0x00, 0x00, 0x00]);
    assert_encoded("ebreak", vec![], [0x73, 0x00, 0x10, 0x00]);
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

#[test]
fn encoder_rejects_invalid_memory_and_control_transfer_immediates() {
    let cases = [
        (
            "lb",
            vec![register("x1"), memory(2048, "x2")],
            "out of range",
        ),
        (
            "sw",
            vec![register("x1"), memory(-2049, "x2")],
            "out of range",
        ),
        (
            "jalr",
            vec![register("x1"), memory(2048, "x2")],
            "out of range",
        ),
        (
            "beq",
            vec![register("x1"), register("x2"), immediate(4096)],
            "out of range",
        ),
        (
            "bne",
            vec![register("x1"), register("x2"), immediate(-4097)],
            "out of range",
        ),
        (
            "blt",
            vec![register("x1"), register("x2"), immediate(1)],
            "aligned",
        ),
        (
            "jal",
            vec![register("x1"), immediate(1_048_576)],
            "out of range",
        ),
        (
            "jal",
            vec![register("x1"), immediate(-1_048_577)],
            "out of range",
        ),
        ("jal", vec![register("x1"), immediate(-3)], "aligned"),
        ("fence", vec![immediate(16), immediate(0)], "out of range"),
    ];

    for (mnemonic, operands, expected_message) in cases {
        match encode(mnemonic, operands) {
            FamilyEncodeResult::Error { message, .. } => {
                assert!(message.contains(expected_message), "{message}");
            }
            result => panic!("expected {mnemonic} error, got {result:?}"),
        }
    }
}

#[test]
fn parser_rejects_excluded_extension_mnemonics() {
    for mnemonic in ["fence.i", "csrrw", "lr.w", "c.nop"] {
        let error = parse_operands(mnemonic, &[])
            .expect_err("excluded extensions must not be accepted as RV32I instructions");
        assert!(error.message.contains("unsupported RV32I mnemonic"));
    }
}
