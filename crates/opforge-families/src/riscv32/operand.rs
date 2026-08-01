// SPDX-License-Identifier: GPL-3.0-or-later

//! RV32I family-level operand grammar.

use opcore::expression::expr_span;
use opcore::parser::Expr;
use opcore::tokenizer::Span;
use registry::family::FamilyParseError;

use super::table::{self, OperandShape};

#[derive(Clone, Debug)]
pub enum FamilyOperand {
    Register { number: u8, span: Span },
    Expression(Expr),
    Memory { offset: Expr, base: u8, span: Span },
}

impl FamilyOperand {
    pub fn span(&self) -> Span {
        match self {
            Self::Register { span, .. } | Self::Memory { span, .. } => *span,
            Self::Expression(expr) => expr_span(expr),
        }
    }
}

pub(crate) fn parse_operands(
    mnemonic: &str,
    exprs: &[Expr],
) -> Result<Vec<FamilyOperand>, FamilyParseError> {
    let descriptor = table::instruction_descriptor(mnemonic).ok_or_else(|| {
        FamilyParseError::new(
            format!("unsupported RV32I mnemonic {mnemonic}"),
            span_for_exprs(exprs),
        )
    })?;

    match descriptor.operands {
        OperandShape::None => expect_no_operands(mnemonic, exprs),
        OperandShape::RdImmediate | OperandShape::RdTarget => {
            expect_operand_count(mnemonic, exprs, 2)?;
            Ok(vec![
                parse_register(mnemonic, &exprs[0])?,
                expression(&exprs[1])?,
            ])
        }
        OperandShape::RdRs1Immediate => {
            expect_operand_count(mnemonic, exprs, 3)?;
            Ok(vec![
                parse_register(mnemonic, &exprs[0])?,
                parse_register(mnemonic, &exprs[1])?,
                expression(&exprs[2])?,
            ])
        }
        OperandShape::RdRs1Rs2 => {
            expect_operand_count(mnemonic, exprs, 3)?;
            Ok(vec![
                parse_register(mnemonic, &exprs[0])?,
                parse_register(mnemonic, &exprs[1])?,
                parse_register(mnemonic, &exprs[2])?,
            ])
        }
        OperandShape::Rs1Rs2Target => {
            expect_operand_count(mnemonic, exprs, 3)?;
            Ok(vec![
                parse_register(mnemonic, &exprs[0])?,
                parse_register(mnemonic, &exprs[1])?,
                expression(&exprs[2])?,
            ])
        }
        OperandShape::RdMemory => {
            expect_operand_count(mnemonic, exprs, 2)?;
            Ok(vec![
                parse_register(mnemonic, &exprs[0])?,
                parse_memory(mnemonic, &exprs[1])?,
            ])
        }
        OperandShape::Rs2Memory => {
            expect_operand_count(mnemonic, exprs, 2)?;
            Ok(vec![
                parse_register(mnemonic, &exprs[0])?,
                parse_memory(mnemonic, &exprs[1])?,
            ])
        }
        OperandShape::Fence => {
            expect_operand_count(mnemonic, exprs, 2)?;
            Ok(vec![expression(&exprs[0])?, expression(&exprs[1])?])
        }
    }
}

fn expect_no_operands(
    mnemonic: &str,
    exprs: &[Expr],
) -> Result<Vec<FamilyOperand>, FamilyParseError> {
    if exprs.is_empty() {
        Ok(Vec::new())
    } else {
        Err(FamilyParseError::new(
            format!("{mnemonic} does not accept operands"),
            span_for_exprs(exprs),
        ))
    }
}

fn expect_operand_count(
    mnemonic: &str,
    exprs: &[Expr],
    expected: usize,
) -> Result<(), FamilyParseError> {
    if exprs.len() == expected {
        Ok(())
    } else {
        Err(FamilyParseError::new(
            format!("{mnemonic} requires {expected} operands"),
            span_for_exprs(exprs),
        ))
    }
}

fn parse_register(mnemonic: &str, expr: &Expr) -> Result<FamilyOperand, FamilyParseError> {
    let span = expr_span(expr);
    match expr {
        Expr::Identifier(name, _) | Expr::Register(name, _) => {
            let Some(number) = table::register_number(name) else {
                return Err(FamilyParseError::new(
                    format!("invalid RV32I register {name} for {mnemonic}"),
                    span,
                ));
            };
            Ok(FamilyOperand::Register { number, span })
        }
        _ => Err(FamilyParseError::new(
            format!("expected RV32I register for {mnemonic}"),
            span,
        )),
    }
}

fn parse_memory(mnemonic: &str, expr: &Expr) -> Result<FamilyOperand, FamilyParseError> {
    let span = expr_span(expr);
    let Expr::Indirect(inner, _) = expr else {
        return Err(FamilyParseError::new(
            format!("expected offset(base-register) memory operand for {mnemonic}"),
            span,
        ));
    };

    match inner.as_ref() {
        Expr::Identifier(name, _) | Expr::Register(name, _) => {
            let base = table::register_number(name).ok_or_else(|| {
                FamilyParseError::new(
                    format!("invalid RV32I base register {name} for {mnemonic}"),
                    span,
                )
            })?;
            Ok(FamilyOperand::Memory {
                offset: Expr::Number("0".to_string(), span),
                base,
                span,
            })
        }
        Expr::Tuple(parts, _) if parts.len() == 2 => {
            let base = parse_register(mnemonic, &parts[1])?;
            let FamilyOperand::Register { number, .. } = base else {
                unreachable!("parse_register always returns a register")
            };
            Ok(FamilyOperand::Memory {
                offset: parts[0].clone(),
                base: number,
                span,
            })
        }
        _ => Err(FamilyParseError::new(
            format!("expected offset(base-register) memory operand for {mnemonic}"),
            span,
        )),
    }
}

fn expression(expr: &Expr) -> Result<FamilyOperand, FamilyParseError> {
    reject_unknown_register_spelling(expr)?;
    Ok(FamilyOperand::Expression(expr.clone()))
}

fn reject_unknown_register_spelling(expr: &Expr) -> Result<(), FamilyParseError> {
    let (Expr::Identifier(name, span) | Expr::Register(name, span)) = expr else {
        return Ok(());
    };
    let lower = name.to_ascii_lowercase();
    if lower.strip_prefix('x').is_some_and(|suffix| {
        !suffix.is_empty() && suffix.chars().all(|character| character.is_ascii_digit())
    }) && !table::is_register(name)
    {
        return Err(FamilyParseError::new(
            format!("invalid RV32I register {name}"),
            *span,
        ));
    }
    Ok(())
}

fn span_for_exprs(exprs: &[Expr]) -> Span {
    exprs.first().map(expr_span).unwrap_or(Span {
        line: 1,
        col_start: 1,
        col_end: 1,
    })
}
