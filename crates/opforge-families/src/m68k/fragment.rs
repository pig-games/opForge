// SPDX-License-Identifier: GPL-3.0-or-later
//! Closed subset for single-instruction embedding.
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

#[derive(Clone, Copy)]
pub struct ExternalOperand<'a> {
    pub mnemonic: &'static str,
    pub name: &'a str,
    pub span: Span,
    pub addend: i32,
}

pub struct PcReference {
    pub operands: [Expr; 2],
    pub mnemonic: &'static str,
    pub symbol: String,
    pub addend: i32,
}

/// Separate a symbolic target from a d16(PC) source. A literal displacement
/// is already relative, so encoding zero needs neither a symbol nor an origin.
pub fn pc_reference(mnemonic: &str, operands: &[Expr]) -> Result<Option<PcReference>, Span> {
    let [Expr::Indirect(inner, span), dst] = operands else {
        return Ok(None);
    };
    let Expr::Tuple(items, tuple_span) = inner.as_ref() else {
        return Ok(None);
    };
    let [target, Expr::Register(base, _) | Expr::Identifier(base, _)] = items.as_slice() else {
        return Ok(None);
    };
    if !base.eq_ignore_ascii_case("pc") {
        return Ok(None);
    }
    let mnemonic = match mnemonic.to_ascii_uppercase().as_str() {
        "MOVE.L" if register(dst, b'D') => "MOVE.L",
        "MOVE.L" | "MOVEA.L" if register(dst, b'A') => "MOVEA.L",
        "LEA" | "LEA.L" if register(dst, b'A') => "LEA",
        _ => return Ok(None),
    };
    let Some(operand) = external_expression(mnemonic, target)? else {
        return Ok(None);
    };
    let tuple = Expr::Tuple(
        vec![Expr::Number("0".into(), operand.span), items[1].clone()],
        *tuple_span,
    );
    Ok(Some(PcReference {
        operands: [Expr::Indirect(Box::new(tuple), *span), dst.clone()],
        mnemonic,
        symbol: operand.name.to_owned(),
        addend: operand.addend,
    }))
}

/// These forms have one opcode word with mode 7.2 and one displacement word.
pub fn is_pc_word_template(bytes: &[u8]) -> bool {
    matches!(bytes, [_, mode, 0, 0] if mode & 0x3f == 0x3a)
}

/// Select only forms with one absolute long extension. Resolve the MOVE
/// and LEA spelling aliases here, before asking the package to encode them.
pub fn external_operand<'a>(
    mnemonic: &str,
    operands: &'a [Expr],
) -> Result<Option<ExternalOperand<'a>>, Span> {
    let [src, dst] = operands else {
        return Ok(None);
    };
    let (mnemonic, value) = match mnemonic.to_ascii_uppercase().as_str() {
        "MOVE.L" if register(dst, b'D') => ("MOVE.L", source_value(src)),
        "MOVE.L" if register(src, b'D') => ("MOVE.L", dst),
        "MOVEA.L" | "MOVE.L" if register(dst, b'A') => ("MOVEA.L", source_value(src)),
        "LEA" | "LEA.L" if register(dst, b'A') => ("LEA", src),
        _ => return Ok(None),
    };
    external_expression(mnemonic, value)
}

fn source_value(src: &Expr) -> &Expr {
    match src {
        Expr::Immediate(value, _) => value,
        _ => src,
    }
}

/// Accept one literal addend, including GCC's constant-first spelling.
fn external_expression<'a>(
    mnemonic: &'static str,
    value: &'a Expr,
) -> Result<Option<ExternalOperand<'a>>, Span> {
    let (symbol, offset) = if let Expr::Binary {
        op, left, right, ..
    } = value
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
        (value, None)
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
    Ok(Some(ExternalOperand {
        mnemonic,
        name,
        span: *span,
        addend,
    }))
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
