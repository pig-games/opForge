// SPDX-License-Identifier: GPL-3.0-or-later
//! Lower memory operands to the existing 68k types. A single absolute
//! companion uses an explicit long placeholder, independent of layout.

use super::{
    fixed_operand, register, register_name, requires_layout, signed_literal, Input, Rejection,
};
use crate::m68k::operand::{
    AbsoluteSize, FullExtensionBase, FullExtensionIndex, MemoryIndirectionKind, Operand,
};
use crate::m68k::M68KFamilyHandler;
use opcore::expression::{expr_span, expression_contains};
use opcore::macro_processor::macro_arguments;
use opcore::parser::{BinaryOp, Expr};
use opcore::tokenizer::Span;
use registry::family::{AssemblerContext, EncodeOutcome, FamilyHandler};

/// The generic wrapper parser treats a lone parenthesized item as an
/// expression. Expose the bracket wrapper only for a complete ([..])
/// operand, preserving all columns. Never remove nested parentheses or
/// accept a bare [..] as a pointer dereference.
pub(super) fn normalize(line: &mut String) -> [bool; 2] {
    if !line.contains('[') {
        return [false; 2];
    }
    let Some((_, args)) = line.trim_start().split_once(char::is_whitespace) else {
        return [false; 2];
    };
    let mut offset = line.len() - args.len();
    let mut wrapped = [None; 2];
    for (slot, arg) in wrapped.iter_mut().zip(macro_arguments(args)) {
        let start = offset + arg.len() - arg.trim_start().len();
        offset += arg.len() + 1;
        let arg = arg.trim();
        let Some(body) = arg.strip_prefix('(').and_then(|s| s.strip_suffix(')')) else {
            continue;
        };
        let Some(inner) = body
            .trim()
            .strip_prefix('[')
            .and_then(|s| s.strip_suffix(']'))
        else {
            continue;
        };
        if !inner.contains(['[', ']', '(', ')']) {
            *slot = Some((start, start + arg.len() - 1));
        }
    }
    wrapped.map(|positions| {
        let Some((left, right)) = positions else {
            return false;
        };
        line.replace_range(left..left + 1, " ");
        line.replace_range(right..right + 1, " ");
        true
    })
}

pub(super) struct Operands(Vec<Operand>);

impl Operands {
    /// The source extension comes immediately after the opcode. The
    /// destination follows the entire source EA, including both displacements.
    /// Use the selected operand roles, never search the byte stream for zeros.
    pub(super) fn absolute_offset(&self, bytes: &[u8]) -> Option<u32> {
        use crate::m68k::operand::FamilyOperand::{
            Absolute, AddressIndexed, FullExtension, Immediate,
        };
        let at = match self.0.as_slice() {
            [Absolute { .. } | Immediate { .. }, AddressIndexed { .. } | FullExtension { .. }] => 2,
            [AddressIndexed { .. } | FullExtension { .. }, Absolute { .. }] => {
                bytes.len().checked_sub(4)?
            }
            _ => return None,
        };
        // One opcode, one long and at least one index extension word.
        (bytes.len() >= 8 && bytes.get(at..at + 4)? == [0; 4]).then_some(at as u32)
    }

    pub(super) fn encode(
        &self,
        mnemonic: &str,
        ctx: &dyn AssemblerContext,
    ) -> EncodeOutcome<Vec<u8>> {
        // CPU-specific forms (including long arithmetic pairs) take
        // precedence. Only an unclaimed instruction goes to the family.
        if let Some(bytes) = crate::m68080::M68080CpuHandler::new()
            .encode_m68k_instruction(mnemonic, &self.0, ctx)
            .into_outcome()?
        {
            return Ok(Some(bytes));
        }
        M68KFamilyHandler::new()
            .encode_instruction(mnemonic, &self.0, ctx)
            .into_outcome()
    }
}

type Failure = (Rejection, Option<Span>);

fn invalid(expr: &Expr) -> Failure {
    let reason = if expression_contains(
        expr,
        |e| matches!(e, Expr::Identifier(name, _) if !crate::m68k::is_register(name) && index_register(e).is_none()),
    ) {
        Rejection::Symbol
    } else {
        Rejection::Unsupported
    };
    (reason, Some(expr_span(expr)))
}

fn literal(expr: &Expr) -> Result<i32, Failure> {
    signed_literal(expr)
        .and_then(|n| i32::try_from(n).ok())
        .ok_or_else(|| invalid(expr))
}

fn displacement_size(n: i32) -> AbsoluteSize {
    if i16::try_from(n).is_ok() {
        AbsoluteSize::Word
    } else {
        AbsoluteSize::Long
    }
}

/// Zero is the null displacement in a full extension.
fn displacement(expr: &Expr) -> Result<Option<(Expr, AbsoluteSize)>, Failure> {
    let n = literal(expr)?;
    Ok((n != 0).then(|| (expr.clone(), displacement_size(n))))
}

fn index_register(expr: &Expr) -> Option<FullExtensionIndex> {
    // GCC supplies an explicit width. GAS and the family have different
    // defaults for a bare index. Admit one scale only.
    let reg = match expr {
        Expr::Binary {
            op: BinaryOp::Multiply,
            left,
            ..
        } => left.as_ref(),
        _ => expr,
    };
    let (Expr::Register(name, _) | Expr::Identifier(name, _)) = reg else {
        return None;
    };
    let (base, _) = name.split_once('.')?;
    if !register_name(base, b'D') && !register_name(base, b'A') {
        return None;
    }
    M68KFamilyHandler::parse_full_extension_index(expr).ok()?
}

fn ordinary(expr: &Expr) -> Option<(Option<&Expr>, &Expr, &Expr)> {
    let Expr::Indirect(inner, _) = expr else {
        return None;
    };
    let Expr::Tuple(fields, _) = inner.as_ref() else {
        return None;
    };
    match fields.as_slice() {
        [base, index] if register(base, b'A') => Some((None, base, index)),
        [bd, base, index] if register(base, b'A') => Some((Some(bd), base, index)),
        _ => None,
    }
}

pub(super) fn is_ordinary(expr: &Expr) -> bool {
    ordinary(expr).is_some()
}

/// GAS uses a brief extension for a signed byte, including an omitted
/// displacement. Larger values need a full extension without indirection.
fn address_indexed(
    bd: Option<&Expr>,
    base: &Expr,
    index: &Expr,
    span: Span,
) -> Result<Operand, Failure> {
    // Both (An,Xn) and the malformed An(Xn) parse as a two-item tuple.
    // Only a displacement may precede the opening parenthesis.
    if bd.is_none() && expr_span(base).col_start == span.col_start {
        return Err(invalid(base));
    }
    let (base, _) = M68KFamilyHandler::parse_address_register(base).ok_or_else(|| invalid(base))?;
    let index = index_register(index).ok_or_else(|| invalid(index))?;
    let displacement = bd
        .cloned()
        .unwrap_or_else(|| Expr::Number("0".into(), span));
    let value = literal(&displacement)?;
    if i8::try_from(value).is_err() {
        return Ok(Operand::FullExtension {
            base_displacement: Some((displacement, displacement_size(value))),
            base: FullExtensionBase::Address(base),
            index: Some(index),
            memory_indirection: None,
            outer_displacement: None,
            span,
        });
    }
    Ok(Operand::AddressIndexed {
        displacement,
        base,
        index: index.register,
        index_size: index.size,
        scale: index.scale,
        span,
    })
}

fn memory_indirect(inner: &Expr, rest: &[Expr], span: Span) -> Result<Operand, Failure> {
    let (base_displacement, base, preindex) = match inner {
        Expr::Tuple(fields, _) => match fields.as_slice() {
            [base, index] if register(base, b'A') => (None, base, Some(index)),
            [bd, base] => (displacement(bd)?, base, None),
            [bd, base, index] => (displacement(bd)?, base, Some(index)),
            _ => return Err(invalid(inner)),
        },
        base => (None, base, None),
    };
    if !register(base, b'A') {
        return Err(invalid(base));
    }
    let (name, _) = M68KFamilyHandler::parse_address_register(base).ok_or_else(|| invalid(base))?;
    // Inside the brackets the index selects the pointer. Outside, it
    // selects an element relative to the pointer just loaded. With no
    // index, the architecture uses the preindexed form with index suppressed.
    let (kind, index, outer) = if let Some(expr) = preindex {
        let index = index_register(expr).ok_or_else(|| invalid(expr))?;
        (MemoryIndirectionKind::Preindexed, Some(index), rest)
    } else if let Some(index) = rest.first().and_then(index_register) {
        (MemoryIndirectionKind::Postindexed, Some(index), &rest[1..])
    } else {
        (MemoryIndirectionKind::Preindexed, None, rest)
    };
    let outer_displacement = match outer {
        [] => None,
        [od] => displacement(od)?,
        _ => return Err(invalid(&outer[0])),
    };
    Ok(Operand::FullExtension {
        base_displacement,
        base: FullExtensionBase::Address(name),
        index,
        memory_indirection: Some(kind),
        outer_displacement,
        span,
    })
}

fn parts(expr: &Expr, wrapped: bool) -> Option<(&Expr, &[Expr])> {
    match expr {
        Expr::IndirectLong(inner, _) if wrapped => Some((inner, &[])),
        Expr::Indirect(tuple, _) => {
            let Expr::Tuple(items, _) = tuple.as_ref() else {
                return None;
            };
            let [Expr::IndirectLong(inner, _), rest @ ..] = items.as_slice() else {
                return None;
            };
            Some((inner, rest))
        }
        _ => None,
    }
}

pub(super) fn analyze(
    input: &Input,
    operands: &[Expr],
    literal: bool,
    mut mask: Option<(usize, Operand)>,
    symbolic_index: Option<usize>,
) -> Result<Operands, Failure> {
    let family = M68KFamilyHandler::new();
    let mut parsed = Vec::with_capacity(operands.len());
    for (index, expr) in operands.iter().enumerate() {
        if requires_layout(expr) {
            return Err((Rejection::Layout, Some(expr_span(expr))));
        }
        let operand = if symbolic_index == Some(index) {
            let span = expr_span(expr);
            let zero = Expr::Number("0".into(), span);
            if matches!(expr, Expr::Immediate(..)) {
                Operand::Immediate { expr: zero, span }
            } else {
                Operand::Absolute {
                    expr: zero,
                    size: AbsoluteSize::Long,
                    span,
                }
            }
        } else if let Some((_, list)) = mask.take_if(|(i, _)| *i == index) {
            list
        } else if let Some((inner, rest)) = parts(expr, input.wrapped_brackets[index]) {
            memory_indirect(inner, rest, expr_span(expr))?
        } else if let Some((bd, base, index)) = ordinary(expr) {
            address_indexed(bd, base, index, expr_span(expr))?
        } else {
            fixed_operand(expr, literal && index == 0, true).ok_or_else(|| invalid(expr))?;
            family
                .parse_single_operand(expr)
                .map_err(|_| invalid(expr))?
        };
        parsed.push(operand);
    }
    if !parsed.iter().any(|op| {
        matches!(
            op,
            Operand::FullExtension { .. }
                | Operand::AddressIndexed { .. }
                | Operand::RegisterList { .. }
                | Operand::AddressPostincrement { .. }
                | Operand::AddressPredecrement { .. }
        )
    }) {
        return Err((Rejection::Unsupported, None));
    }
    Ok(Operands(parsed))
}
