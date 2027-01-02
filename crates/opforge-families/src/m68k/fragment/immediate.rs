// SPDX-License-Identifier: GPL-3.0-or-later
//! Apollo spelling and fixed-width choices for scalar literal sources.
//! The package and family encoders still validate and emit the instruction.

use super::{register, signed_literal, Expr, Kind, Plan};
use crate::m68k::{table::ParsedMnemonic, OperationSize};

/// Keep source columns identical while adapting one complete C-style literal
/// to the parser's Motorola spelling. Never rewrite a host symbol or addend.
pub(super) fn normalize_hex(line: &mut String) {
    let Some((_, rest)) = line.split_once('#') else {
        return;
    };
    let rest = rest.trim_start();
    let rest = rest.strip_prefix(['+', '-']).unwrap_or(rest).trim_start();
    let value = rest.split(',').next().unwrap_or_default().trim_end();
    let Some(digits) = value
        .strip_prefix("0x")
        .or_else(|| value.strip_prefix("0X"))
    else {
        return;
    };
    if !digits.is_empty() && digits.bytes().all(|b| b.is_ascii_hexdigit()) {
        let start = line.len() - rest.len();
        line.replace_range(start..start + 2, "$0");
    }
}

/// Only a literal can determine a shorter opcode before GAS binds symbols.
/// Explicit immediate and address mnemonics retain their requested width.
pub(super) fn select(op: ParsedMnemonic, plan: &mut Plan<'_>) -> bool {
    use OperationSize::{Byte, Long, Word};
    let [Expr::Immediate(expr, _), dst] = plan.operands.as_ref() else {
        return false;
    };
    let Some(value) = signed_literal(expr) else {
        return false;
    };
    if op.has_unknown_size_suffix {
        return false;
    }
    let size = op.size.unwrap_or(Word);
    let address = register(dst, b'A');
    let quick = (1..=8).contains(&value);
    // GCC can print a negative long as its unsigned 32-bit bit pattern.
    let signed = u32::try_from(value).map_or(value, |n| i64::from(n as i32));
    let base = match op.kind {
        Kind::Moveq if op.size.is_none() || op.size == Some(Long) => "MOVEQ",
        Kind::Move if size == Long && register(dst, b'D') && i8::try_from(signed).is_ok() => {
            "MOVEQ"
        }
        Kind::Move if address => "MOVEA",
        Kind::Add if quick => "ADDQ",
        Kind::Sub if quick => "SUBQ",
        Kind::Add if address => "ADDA",
        Kind::Sub if address => "SUBA",
        Kind::Cmp if address => "CMPA",
        Kind::Add => "ADDI",
        Kind::Sub => "SUBI",
        Kind::Cmp => "CMPI",
        Kind::And => "ANDI",
        Kind::Or => "ORI",
        Kind::Eor => "EORI",
        Kind::Bit(bit) if op.size != Some(Word) => {
            plan.mnemonic = bit.as_str().into();
            return true;
        }
        Kind::Move
        | Kind::MoveA
        | Kind::Addq
        | Kind::Subq
        | Kind::AddA
        | Kind::SubA
        | Kind::CmpA
        | Kind::Addi
        | Kind::Subi
        | Kind::Cmpi
        | Kind::Andi
        | Kind::Ori
        | Kind::Eori
        | Kind::Shift(_)
        | Kind::Muls
        | Kind::Mulu => &op.display_name,
        Kind::Divs | Kind::Divu | Kind::Chk if size == Word => &op.display_name,
        _ => return false,
    };
    plan.mnemonic = if base == "MOVEQ" {
        "MOVEQ".into()
    } else {
        format!("{base}{}", size.suffix()).into()
    };
    // GAS zero-fills the unused high byte of a byte immediate extension.
    // Keep out-of-range values intact for the encoder's range checks.
    if size == Byte && (-128..0).contains(&signed) {
        if let Expr::Immediate(value, _) = &mut plan.operands.to_mut()[0] {
            **value = Expr::Number((signed as u8).to_string(), super::expr_span(value));
        }
    }
    true
}
