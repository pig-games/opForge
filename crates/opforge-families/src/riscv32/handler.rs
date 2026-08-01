// SPDX-License-Identifier: GPL-3.0-or-later

//! Hardcoded RV32I instruction encoding for the initial family implementation.

use opcore::parser::Expr;
use registry::family::{AssemblerContext, FamilyEncodeResult};

use super::operand::FamilyOperand;
use super::table::{self, InstructionClass};

pub(crate) fn encode_instruction(
    mnemonic: &str,
    operands: &[FamilyOperand],
    ctx: &dyn AssemblerContext,
) -> FamilyEncodeResult<Vec<u8>> {
    let Some(descriptor) = table::instruction_descriptor(mnemonic) else {
        return FamilyEncodeResult::not_found();
    };

    let word = match descriptor.class {
        InstructionClass::UpperImmediate => encode_upper_immediate(mnemonic, operands, ctx),
        InstructionClass::OpImmediate => encode_op_immediate(mnemonic, operands, ctx),
        InstructionClass::Op => encode_op(mnemonic, operands),
        _ => return FamilyEncodeResult::not_found(),
    };

    match word {
        Ok(word) => FamilyEncodeResult::ok(word.to_le_bytes().to_vec()),
        Err((message, span)) => FamilyEncodeResult::error(Vec::new(), message, span, None),
    }
}

fn encode_upper_immediate(
    mnemonic: &str,
    operands: &[FamilyOperand],
    ctx: &dyn AssemblerContext,
) -> Result<u32, (String, Option<opcore::tokenizer::Span>)> {
    let rd = register_operand(operands, 0, mnemonic)?;
    let (immediate, span) = expression_operand(operands, 1, mnemonic, ctx)?;
    if !(-524_288..=1_048_575).contains(&immediate) {
        return Err((
            format!("{mnemonic} immediate {immediate} out of range (-524288..1048575)"),
            Some(span),
        ));
    }

    let opcode = match mnemonic.to_ascii_lowercase().as_str() {
        "lui" => 0b0110111,
        "auipc" => 0b0010111,
        _ => return Err((format!("unsupported RV32I mnemonic {mnemonic}"), None)),
    };
    Ok(((immediate as u32 & 0x000f_ffff) << 12) | ((rd as u32) << 7) | opcode)
}

fn encode_op_immediate(
    mnemonic: &str,
    operands: &[FamilyOperand],
    ctx: &dyn AssemblerContext,
) -> Result<u32, (String, Option<opcore::tokenizer::Span>)> {
    let rd = register_operand(operands, 0, mnemonic)?;
    let rs1 = register_operand(operands, 1, mnemonic)?;
    let (immediate, span) = expression_operand(operands, 2, mnemonic, ctx)?;
    let lower = mnemonic.to_ascii_lowercase();

    let (funct3, immediate_bits) = match lower.as_str() {
        "addi" => (0b000, signed_immediate_bits(mnemonic, immediate, span)?),
        "slti" => (0b010, signed_immediate_bits(mnemonic, immediate, span)?),
        "sltiu" => (0b011, signed_immediate_bits(mnemonic, immediate, span)?),
        "xori" => (0b100, signed_immediate_bits(mnemonic, immediate, span)?),
        "ori" => (0b110, signed_immediate_bits(mnemonic, immediate, span)?),
        "andi" => (0b111, signed_immediate_bits(mnemonic, immediate, span)?),
        "slli" => (
            0b001,
            shift_immediate_bits(mnemonic, immediate, span, 0b0000000)?,
        ),
        "srli" => (
            0b101,
            shift_immediate_bits(mnemonic, immediate, span, 0b0000000)?,
        ),
        "srai" => (
            0b101,
            shift_immediate_bits(mnemonic, immediate, span, 0b0100000)?,
        ),
        _ => return Err((format!("unsupported RV32I mnemonic {mnemonic}"), None)),
    };

    Ok((immediate_bits << 20)
        | ((rs1 as u32) << 15)
        | (funct3 << 12)
        | ((rd as u32) << 7)
        | 0b0010011)
}

fn encode_op(
    mnemonic: &str,
    operands: &[FamilyOperand],
) -> Result<u32, (String, Option<opcore::tokenizer::Span>)> {
    let rd = register_operand(operands, 0, mnemonic)?;
    let rs1 = register_operand(operands, 1, mnemonic)?;
    let rs2 = register_operand(operands, 2, mnemonic)?;
    let (funct3, funct7) = match mnemonic.to_ascii_lowercase().as_str() {
        "add" => (0b000, 0b0000000),
        "sub" => (0b000, 0b0100000),
        "sll" => (0b001, 0b0000000),
        "slt" => (0b010, 0b0000000),
        "sltu" => (0b011, 0b0000000),
        "xor" => (0b100, 0b0000000),
        "srl" => (0b101, 0b0000000),
        "sra" => (0b101, 0b0100000),
        "or" => (0b110, 0b0000000),
        "and" => (0b111, 0b0000000),
        _ => return Err((format!("unsupported RV32I mnemonic {mnemonic}"), None)),
    };

    Ok((funct7 << 25)
        | ((rs2 as u32) << 20)
        | ((rs1 as u32) << 15)
        | (funct3 << 12)
        | ((rd as u32) << 7)
        | 0b0110011)
}

fn register_operand(
    operands: &[FamilyOperand],
    index: usize,
    mnemonic: &str,
) -> Result<u8, (String, Option<opcore::tokenizer::Span>)> {
    match operands.get(index) {
        Some(FamilyOperand::Register { number, .. }) => Ok(*number),
        Some(operand) => Err((
            format!("expected RV32I register operand for {mnemonic}"),
            Some(operand.span()),
        )),
        None => Err((format!("missing RV32I operand for {mnemonic}"), None)),
    }
}

fn expression_operand(
    operands: &[FamilyOperand],
    index: usize,
    mnemonic: &str,
    ctx: &dyn AssemblerContext,
) -> Result<(i64, opcore::tokenizer::Span), (String, Option<opcore::tokenizer::Span>)> {
    match operands.get(index) {
        Some(FamilyOperand::Expression(expr)) => evaluate_expression(expr, ctx),
        Some(operand) => Err((
            format!("expected RV32I immediate operand for {mnemonic}"),
            Some(operand.span()),
        )),
        None => Err((format!("missing RV32I operand for {mnemonic}"), None)),
    }
}

fn evaluate_expression(
    expr: &Expr,
    ctx: &dyn AssemblerContext,
) -> Result<(i64, opcore::tokenizer::Span), (String, Option<opcore::tokenizer::Span>)> {
    let span = opcore::expression::expr_span(expr);
    ctx.eval_expr(expr)
        .map(|value| (value, span))
        .map_err(|error| {
            (
                format!("failed to evaluate RV32I immediate: {error}"),
                Some(span),
            )
        })
}

fn signed_immediate_bits(
    mnemonic: &str,
    immediate: i64,
    span: opcore::tokenizer::Span,
) -> Result<u32, (String, Option<opcore::tokenizer::Span>)> {
    if !(-2048..=2047).contains(&immediate) {
        return Err((
            format!("{mnemonic} immediate {immediate} out of range (-2048..2047)"),
            Some(span),
        ));
    }
    Ok(immediate as u32 & 0x0fff)
}

fn shift_immediate_bits(
    mnemonic: &str,
    immediate: i64,
    span: opcore::tokenizer::Span,
    funct7: u32,
) -> Result<u32, (String, Option<opcore::tokenizer::Span>)> {
    if !(0..=31).contains(&immediate) {
        return Err((
            format!("{mnemonic} shift amount {immediate} out of range (0..31)"),
            Some(span),
        ));
    }
    Ok((funct7 << 5) | immediate as u32)
}
