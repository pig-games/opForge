// SPDX-License-Identifier: GPL-3.0-or-later
//! Closed, position-independent subset for single-instruction embedding.
//! The package still decides operand legality, sizes and encoding.

use super::{parse_mnemonic, MnemonicKind as Kind};
use opcore::expression::{expr_span, expression_contains};
use opcore::parser::{Expr, UnaryOp};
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
