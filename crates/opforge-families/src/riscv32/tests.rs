// SPDX-License-Identifier: GPL-3.0-or-later

use opcore::parser::Expr;
use opcore::tokenizer::Span;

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
