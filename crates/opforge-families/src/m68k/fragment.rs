// SPDX-License-Identifier: GPL-3.0-or-later
//! Closed, fixed-size subset for single-instruction embedding.
//! The package still decides operand legality, sizes and encoding.

use super::{parse_mnemonic, MnemonicKind as Kind};
use opcore::expression::{expr_span, expression_contains, parse_number_text};
use opcore::parser::{BinaryOp, Expr, UnaryOp};
use opcore::tokenizer::Span;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Rejection {
    Unsupported,
    Symbol,
    Layout,
}

fn register(expr: &Expr, prefix: u8) -> bool {
    let (Expr::Register(name, _) | Expr::Identifier(name, _)) = expr else {
        return false;
    };
    matches!(name.as_bytes(), [letter, b'0'..=b'7'] if letter.to_ascii_uppercase() == prefix)
        || (prefix == b'A' && name.eq_ignore_ascii_case("sp"))
}

fn fixed_operand(expr: &Expr) -> bool {
    match expr {
        Expr::Indirect(inner, _) => register(inner, b'A'),
        _ => register(expr, b'D') || register(expr, b'A'),
    }
}

fn immediate(expr: &Expr) -> bool {
    let Expr::Immediate(value, _) = expr else {
        return false;
    };
    match value.as_ref() {
        Expr::Number(..) => true,
        Expr::Unary {
            op: UnaryOp::Plus | UnaryOp::Minus,
            expr,
            ..
        } => matches!(**expr, Expr::Number(..)),
        _ => false,
    }
}

/// A symbolic long immediate has a fixed extension field. Accept one literal
/// addend, including GCC's constant-first spelling, but never a second symbol.
pub fn external_immediate<'a>(
    mnemonic: &str,
    operands: &'a [Expr],
) -> Result<Option<(&'a str, Span, i32)>, Span> {
    let [Expr::Immediate(value, _), dst] = operands else {
        return Ok(None);
    };
    if !mnemonic.eq_ignore_ascii_case("move.l") || !register(dst, b'D') {
        return Ok(None);
    }
    let (symbol, offset) = if let Expr::Binary {
        op, left, right, ..
    } = value.as_ref()
    {
        match (op, left.as_ref(), right.as_ref()) {
            (BinaryOp::Add, name, n @ Expr::Number(..))
            | (BinaryOp::Add, n @ Expr::Number(..), name) => (name, Some((n, 1))),
            (BinaryOp::Subtract, name, n @ Expr::Number(..)) => (name, Some((n, -1))),
            (
                BinaryOp::Add,
                Expr::Unary {
                    op: UnaryOp::Minus,
                    expr,
                    ..
                },
                name,
            ) => (name, Some((expr.as_ref(), -1))),
            _ => return Ok(None),
        }
    } else {
        (value.as_ref(), None)
    };
    let Expr::Identifier(name, span) = symbol else {
        return Ok(None);
    };
    if super::is_register(name)
        || !matches!(
            name.as_bytes().first(),
            Some(b'a'..=b'z' | b'A'..=b'Z' | b'_')
        )
        || !name.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_')
    {
        return Ok(None);
    }
    let addend = match offset {
        None => 0,
        Some((Expr::Number(text, at), sign)) => {
            let magnitude = parse_number_text(text, *at).map_err(|_| *at)?;
            i32::try_from(sign * i64::from(magnitude)).map_err(|_| *at)?
        }
        _ => return Ok(None),
    };
    Ok(Some((name, *span, addend)))
}

pub fn validate(mnemonic: &str, operands: &[Expr]) -> Result<(), (Rejection, Option<Span>)> {
    let parsed = parse_mnemonic(mnemonic)
        .filter(|m| !m.has_unknown_size_suffix)
        .ok_or((Rejection::Unsupported, None))?;
    for expr in operands {
        if expression_contains(expr, |e| {
            matches!(e, Expr::Dollar(_))
                || matches!(e, Expr::Register(n, _) | Expr::Identifier(n, _) if n.eq_ignore_ascii_case("pc"))
        }) {
            return Err((Rejection::Layout, Some(expr_span(expr))));
        }
        if expression_contains(
            expr,
            |e| matches!(e, Expr::Identifier(n, _) if !super::is_register(n)),
        ) {
            return Err((Rejection::Symbol, Some(expr_span(expr))));
        }
    }
    match (parsed.kind, operands) {
        (Kind::Bra | Kind::Bsr | Kind::Bcc(_) | Kind::Dbcc(_), _) => Err((Rejection::Layout, None)),
        (Kind::Nop, []) => Ok(()),
        (Kind::Padd, [_, _, _]) if operands.iter().all(|e| register(e, b'D')) => Ok(()),
        // Only explicit quick forms accept immediates. Other immediate forms
        // admit shortening and produce different lengths in different hosts.
        (Kind::Moveq | Kind::Addq | Kind::Subq, [src, dst])
            if immediate(src) && fixed_operand(dst) =>
        {
            Ok(())
        }
        (Kind::Move | Kind::Add | Kind::Sub, [src, dst])
            if fixed_operand(src) && fixed_operand(dst) =>
        {
            Ok(())
        }
        _ => Err((Rejection::Unsupported, None)),
    }
}
