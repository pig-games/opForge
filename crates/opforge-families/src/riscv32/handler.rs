// SPDX-License-Identifier: GPL-3.0-or-later

//! Hardcoded RV32IM instruction encoding for the initial family implementation.

use opcore::parser::Expr;
use registry::family::{AssemblerContext, FamilyEncodeResult};

use super::operand::FamilyOperand;
use super::package_programs::{
    NumericDiagnostic, ALIGNMENT_DIAGNOSTIC, BRANCH_DIAGNOSTIC, FENCE_DIAGNOSTIC,
    IMMEDIATE_DIAGNOSTIC, JUMP_DIAGNOSTIC, SHIFT_DIAGNOSTIC, UPPER_DIAGNOSTIC,
};
use super::table::{self, InstructionClass, OperandShape};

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
        InstructionClass::Jump if descriptor.operands == OperandShape::RdTarget => {
            encode_jump(mnemonic, operands, ctx)
        }
        InstructionClass::Jump | InstructionClass::Load => encode_load(mnemonic, operands, ctx),
        InstructionClass::Branch => encode_branch(mnemonic, operands, ctx),
        InstructionClass::Store => encode_store(mnemonic, operands, ctx),
        InstructionClass::OpImmediate => {
            encode_op_immediate(mnemonic, operands, ctx, descriptor.uses_shift_amount())
        }
        InstructionClass::Op => encode_op(mnemonic, operands),
        InstructionClass::Fence => encode_fence(mnemonic, operands, ctx),
        InstructionClass::System => encode_system(mnemonic, operands),
    };

    match word {
        Ok(word) => FamilyEncodeResult::ok((word | descriptor.base).to_le_bytes().to_vec()),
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
        return Err((UPPER_DIAGNOSTIC.render(mnemonic, immediate), Some(span)));
    }
    Ok(((immediate as u32 & 0x000f_ffff) << 12) | (u32::from(rd) << 7))
}

fn encode_op_immediate(
    mnemonic: &str,
    operands: &[FamilyOperand],
    ctx: &dyn AssemblerContext,
    shift: bool,
) -> Result<u32, (String, Option<opcore::tokenizer::Span>)> {
    let rd = register_operand(operands, 0, mnemonic)?;
    let rs1 = register_operand(operands, 1, mnemonic)?;
    let (immediate, span) = expression_operand(operands, 2, mnemonic, ctx)?;
    let immediate = if shift {
        shift_immediate_bits(mnemonic, immediate, span)?
    } else {
        signed_immediate_bits(mnemonic, immediate, span)?
    };
    Ok((immediate << 20) | (u32::from(rs1) << 15) | (u32::from(rd) << 7))
}

fn encode_op(
    mnemonic: &str,
    operands: &[FamilyOperand],
) -> Result<u32, (String, Option<opcore::tokenizer::Span>)> {
    let rd = register_operand(operands, 0, mnemonic)?;
    let rs1 = register_operand(operands, 1, mnemonic)?;
    let rs2 = register_operand(operands, 2, mnemonic)?;
    Ok((u32::from(rs2) << 20) | (u32::from(rs1) << 15) | (u32::from(rd) << 7))
}

fn encode_jump(
    mnemonic: &str,
    operands: &[FamilyOperand],
    ctx: &dyn AssemblerContext,
) -> Result<u32, (String, Option<opcore::tokenizer::Span>)> {
    let rd = register_operand(operands, 0, mnemonic)?;
    let (immediate, span) = expression_operand(operands, 1, mnemonic, ctx)?;
    let immediate = aligned_immediate_bits(
        mnemonic,
        immediate,
        span,
        -1_048_576..=1_048_574,
        21,
        JUMP_DIAGNOSTIC,
    )?;
    Ok((((immediate >> 20) & 1) << 31)
        | (((immediate >> 1) & 0x03ff) << 21)
        | (((immediate >> 11) & 1) << 20)
        | (((immediate >> 12) & 0x00ff) << 12)
        | (u32::from(rd) << 7))
}

fn encode_branch(
    mnemonic: &str,
    operands: &[FamilyOperand],
    ctx: &dyn AssemblerContext,
) -> Result<u32, (String, Option<opcore::tokenizer::Span>)> {
    let rs1 = register_operand(operands, 0, mnemonic)?;
    let rs2 = register_operand(operands, 1, mnemonic)?;
    let (immediate, span) = expression_operand(operands, 2, mnemonic, ctx)?;
    let immediate = aligned_immediate_bits(
        mnemonic,
        immediate,
        span,
        -4096..=4094,
        13,
        BRANCH_DIAGNOSTIC,
    )?;

    Ok((((immediate >> 12) & 1) << 31)
        | (((immediate >> 5) & 0x3f) << 25)
        | (u32::from(rs2) << 20)
        | (u32::from(rs1) << 15)
        | (((immediate >> 1) & 0x0f) << 8)
        | (((immediate >> 11) & 1) << 7))
}

fn encode_load(
    mnemonic: &str,
    operands: &[FamilyOperand],
    ctx: &dyn AssemblerContext,
) -> Result<u32, (String, Option<opcore::tokenizer::Span>)> {
    let rd = register_operand(operands, 0, mnemonic)?;
    let (immediate, rs1, span) = memory_operand(operands, 1, mnemonic, ctx)?;
    let immediate = signed_immediate_bits(mnemonic, immediate, span)?;
    Ok((immediate << 20) | (u32::from(rs1) << 15) | (u32::from(rd) << 7))
}

fn encode_store(
    mnemonic: &str,
    operands: &[FamilyOperand],
    ctx: &dyn AssemblerContext,
) -> Result<u32, (String, Option<opcore::tokenizer::Span>)> {
    let rs2 = register_operand(operands, 0, mnemonic)?;
    let (immediate, rs1, span) = memory_operand(operands, 1, mnemonic, ctx)?;
    let immediate = signed_immediate_bits(mnemonic, immediate, span)?;

    Ok((((immediate >> 5) & 0x7f) << 25)
        | (u32::from(rs2) << 20)
        | (u32::from(rs1) << 15)
        | ((immediate & 0x1f) << 7))
}

fn encode_fence(
    mnemonic: &str,
    operands: &[FamilyOperand],
    ctx: &dyn AssemblerContext,
) -> Result<u32, (String, Option<opcore::tokenizer::Span>)> {
    let (predecessor, predecessor_span) = expression_operand(operands, 0, mnemonic, ctx)?;
    let (successor, successor_span) = expression_operand(operands, 1, mnemonic, ctx)?;
    let predecessor = fence_set_bits(mnemonic, predecessor, predecessor_span)?;
    let successor = fence_set_bits(mnemonic, successor, successor_span)?;

    Ok((predecessor << 24) | (successor << 20))
}

fn encode_system(
    mnemonic: &str,
    operands: &[FamilyOperand],
) -> Result<u32, (String, Option<opcore::tokenizer::Span>)> {
    if !operands.is_empty() {
        return Err((format!("{mnemonic} does not accept operands"), None));
    }
    Ok(0)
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

fn memory_operand(
    operands: &[FamilyOperand],
    index: usize,
    mnemonic: &str,
    ctx: &dyn AssemblerContext,
) -> Result<(i64, u8, opcore::tokenizer::Span), (String, Option<opcore::tokenizer::Span>)> {
    match operands.get(index) {
        Some(FamilyOperand::Memory { offset, base, .. }) => {
            let (immediate, span) = evaluate_expression(offset, ctx)?;
            Ok((immediate, *base, span))
        }
        Some(operand) => Err((
            format!("expected RV32I memory operand for {mnemonic}"),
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
        return Err((IMMEDIATE_DIAGNOSTIC.render(mnemonic, immediate), Some(span)));
    }
    Ok(immediate as u32 & 0x0fff)
}

fn aligned_immediate_bits(
    mnemonic: &str,
    immediate: i64,
    span: opcore::tokenizer::Span,
    range: std::ops::RangeInclusive<i64>,
    width: u32,
    range_diagnostic: NumericDiagnostic,
) -> Result<u32, (String, Option<opcore::tokenizer::Span>)> {
    if !range.contains(&immediate) {
        return Err((range_diagnostic.render(mnemonic, immediate), Some(span)));
    }
    if immediate % 2 != 0 {
        return Err((ALIGNMENT_DIAGNOSTIC.render(mnemonic, immediate), Some(span)));
    }
    Ok(immediate as u32 & ((1 << width) - 1))
}

fn fence_set_bits(
    mnemonic: &str,
    value: i64,
    span: opcore::tokenizer::Span,
) -> Result<u32, (String, Option<opcore::tokenizer::Span>)> {
    if !(0..=15).contains(&value) {
        return Err((FENCE_DIAGNOSTIC.render(mnemonic, value), Some(span)));
    }
    Ok(value as u32)
}

fn shift_immediate_bits(
    mnemonic: &str,
    immediate: i64,
    span: opcore::tokenizer::Span,
) -> Result<u32, (String, Option<opcore::tokenizer::Span>)> {
    if !(0..=31).contains(&immediate) {
        return Err((SHIFT_DIAGNOSTIC.render(mnemonic, immediate), Some(span)));
    }
    Ok(immediate as u32)
}
