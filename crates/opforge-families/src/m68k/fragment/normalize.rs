// SPDX-License-Identifier: GPL-3.0-or-later
//! Apollo spelling and width selection shared by every fragment route.
//! The package and family encoders still validate and emit the instruction.

use super::{signed_literal, Expr, Instruction, Kind};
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

/// Long symbolic immediates use the same operation as literal sources
/// without selecting value-dependent quick encodings.
pub(super) fn immediate_binary(kind: Kind) -> Option<&'static str> {
    Some(match kind {
        Kind::Move => "MOVE",
        Kind::Add | Kind::Addi => "ADDI",
        Kind::Sub | Kind::Subi => "SUBI",
        Kind::Cmp | Kind::Cmpi => "CMPI",
        Kind::And | Kind::Andi => "ANDI",
        Kind::Or | Kind::Ori => "ORI",
        Kind::Eor | Kind::Eori => "EORI",
        _ => return None,
    })
}

/// Normalize by destination class before choosing an encoding route.
/// Only a literal source can determine a shorter opcode. Return whether
/// operand zero is a validated literal rather than a potential host symbol.
pub(super) fn select(parsed: Option<&ParsedMnemonic>, plan: &mut Instruction<'_>) -> bool {
    use OperationSize::{Byte, Long, Word};
    let operands = plan.operands.as_ref();
    let value = match operands.first() {
        Some(Expr::Immediate(expr, _)) => signed_literal(expr),
        _ => None,
    };
    let [_, dst] = operands else {
        // Multi-register operations retain their original mnemonic.
        return value.is_some()
            && operands.len() >= 3
            && operands[1..].iter().all(super::fixed_register);
    };
    let Some(op) = parsed else {
        // CPU-specific long arithmetic also accepts a literal and a pair.
        return value.is_some() && super::register_pair(dst);
    };
    if op.has_unknown_size_suffix {
        return false;
    }
    let size = op.size.unwrap_or(Word);
    let address = super::address_register(dst);
    let quick = matches!(value, Some(1..=8));
    // GCC can print a negative long as its unsigned 32-bit bit pattern.
    let signed = value.map(|n| u32::try_from(n).map_or(n, |n| i64::from(n as i32)));
    let base = match op.kind {
        Kind::Lea if address && op.size == Some(Long) => {
            plan.mnemonic = "LEA".into();
            return false;
        }
        Kind::Add if quick => "ADDQ",
        Kind::Sub if quick => "SUBQ",
        Kind::Move if address => "MOVEA",
        Kind::Add if address => "ADDA",
        Kind::Sub if address => "SUBA",
        Kind::Cmp if address => "CMPA",
        Kind::Movem | Kind::MoveA | Kind::AddA | Kind::SubA | Kind::CmpA if op.size.is_none() => {
            &op.display_name
        }
        _ if value.is_none() => return false,
        Kind::Moveq if op.size.is_none() || op.size == Some(Long) => "MOVEQ",
        Kind::Move
            if size == Long && super::data_register(dst) && matches!(signed, Some(-128..=127)) =>
        {
            "MOVEQ"
        }
        Kind::Bit(bit) if op.size != Some(Word) => {
            plan.mnemonic = bit.as_str().into();
            return true;
        }
        Kind::MoveA
        | Kind::Addq
        | Kind::Subq
        | Kind::AddA
        | Kind::SubA
        | Kind::CmpA
        | Kind::Shift(_)
        | Kind::Muls
        | Kind::Mulu
        | Kind::Divs
        | Kind::Divu => &op.display_name,
        Kind::Chk if size == Word => &op.display_name,
        other => match immediate_binary(other) {
            Some(base) => base,
            None => return false,
        },
    };
    plan.mnemonic = if base == "MOVEQ" {
        "MOVEQ".into()
    } else {
        format!("{base}{}", size.suffix()).into()
    };
    // GAS zero-fills the unused high byte of a byte immediate extension.
    // Keep out-of-range values intact for the encoder's range checks.
    if let (Byte, Some(signed @ -128..=-1)) = (size, signed) {
        if let Expr::Immediate(value, _) = &mut plan.operands.to_mut()[0] {
            **value = Expr::Number((signed as u8).to_string(), super::expr_span(value));
        }
    }
    value.is_some()
}

/// Keep the spelling of a complete GCC local or private-static symbol
/// while the package resolves an equal-length identifier. Never adapt
/// register decorations, operand sizes, subexpressions or dotted mnemonics.
pub(super) fn gcc_symbol(line: &mut String) -> Option<String> {
    let (mnemonic, args) = line.trim_start().split_once(char::is_whitespace)?;
    if super::Branch::classify(mnemonic, super::parse_mnemonic(mnemonic).as_ref()).is_some() {
        return None;
    }
    let mut found = None;
    let mut offset = line.len() - args.len();
    for arg in args.split(',') {
        let start = offset;
        offset += arg.len() + 1;
        let term = arg
            .trim_start()
            .strip_prefix('#')
            .unwrap_or(arg)
            .trim_start();
        let expr = term.split_once('(').map_or(term, |(value, suffix)| {
            if suffix.eq_ignore_ascii_case("pc)") {
                value
            } else {
                term
            }
        });
        // GCC may emit the constant first. The expression parser still
        // checks the complete operand and the range of the addend.
        let name = match expr.split_once('+') {
            Some((literal, rest)) if !literal.contains('.') => rest.trim(),
            _ => expr.split(['+', '-']).next()?.trim(),
        };
        let local = name.strip_prefix(".L").is_some_and(|tail| {
            !tail.is_empty() && tail.bytes().all(|c| c.is_ascii_alphanumeric() || c == b'_')
        });
        let private = name.split_once('.').is_some_and(|(base, digits)| {
            base.starts_with('_')
                && super::super::mot_structure::ident(base)
                && !digits.is_empty()
                && digits.bytes().all(|c| c.is_ascii_digit())
        });
        if local || private {
            if found.is_some() {
                return None;
            }
            found = Some((start + arg.find(name)?, name.to_owned()));
        }
    }
    let (start, name) = found?;
    let dot = start + name.find('.')?;
    // The dot is ASCII and the replacement has the same length.
    line.replace_range(dot..dot + 1, "_");
    Some(name)
}
