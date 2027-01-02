// SPDX-License-Identifier: GPL-3.0-or-later
//! Classify 68k operand dependencies for single-instruction embedding.
//! The package and the existing typed family encoder own instruction legality
//! and encoding. Fragment analysis never assembles opcodes or patches bytes.

use super::{parse_fpu_mnemonic, parse_mnemonic, FpuMnemonicKind, MnemonicKind as Kind};
use opcore::expression::{expr_span, expression_contains, parse_number_text};
use opcore::parser::{BinaryOp, Expr, UnaryOp};
use opcore::tokenizer::Span;
use std::borrow::Cow;

mod memory;
mod normalize;
pub use memory::FixedMemory;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Rejection {
    Unsupported,
    Symbol,
    Layout,
    Addend,
}

fn register(expr: &Expr, prefix: u8) -> bool {
    let (Expr::Register(name, _) | Expr::Identifier(name, _)) = expr else {
        return false;
    };
    register_name(name, prefix)
}

fn register_name(name: &str, prefix: u8) -> bool {
    matches!(name.as_bytes(), [letter, b'0'..=b'7'] if letter.to_ascii_uppercase() == prefix)
        || (prefix == b'A' && name.eq_ignore_ascii_case("sp"))
}

// A banked name must be a register token from the selected package.
// Never reinterpret an identifier, index, mask bit or relocation as a bank.
fn bank(expr: &Expr) -> Option<u16> {
    let Expr::Register(name, _) = expr else {
        return None;
    };
    crate::m68080::package_programs::compile_register_input(name).map(|(class, _)| class)
}

fn data_register(expr: &Expr) -> bool {
    register(expr, b'D') || bank(expr) == Some(crate::m68080::CURRENT_DATA_BANK_CLASS)
}

fn address_register(expr: &Expr) -> bool {
    register(expr, b'A') || bank(expr) == Some(crate::m68080::CURRENT_ADDRESS_BANK_CLASS)
}

// Keep register decorations structural. The package checks the role,
// width and legal combinations of classes for the selected instruction.
fn fixed_register(expr: &Expr) -> bool {
    match expr {
        Expr::Call { name, args, .. } if name == ".direction" => {
            matches!(args.as_slice(), [reg, Expr::Number(..)] if data_register(reg))
        }
        Expr::Register(..) => {
            data_register(expr)
                || address_register(expr)
                || matches!(
                    super::M68KFamilyHandler::new().parse_single_operand(expr),
                    Ok(super::Operand::ControlRegister { .. }
                        | super::Operand::SpecialRegister { .. })
                )
        }
        _ => false,
    }
}

// The CPU's operand parser lowers colon syntax to .pair. Only register
// leaves may reach the encoder, even inside a parenthesized CAS2 pair.
fn register_pair(expr: &Expr) -> bool {
    let Expr::Call { name, args, .. } = expr else {
        return false;
    };
    let general = |e: &Expr| register(e, b'D') || register(e, b'A');
    name == ".pair"
        && args.len() == 2
        && args.iter().all(|e| match e {
            Expr::Indirect(inner, _) => general(inner),
            _ => data_register(e) || address_register(e),
        })
}

fn signed_literal(expr: &Expr) -> Option<i64> {
    let (sign, value) = match expr {
        Expr::Unary {
            op: UnaryOp::Minus,
            expr,
            ..
        } => (-1, expr.as_ref()),
        Expr::Unary {
            op: UnaryOp::Plus,
            expr,
            ..
        } => (1, expr.as_ref()),
        _ => (1, expr),
    };
    let Expr::Number(text, span) = value else {
        return None;
    };
    Some(sign * i64::from(parse_number_text(text, *span).ok()?))
}

/// The kinds of work a fragment consumer can complete.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Mode {
    Fixed,
    Absolute,
    Relaxable,
}

/// The typed memory route is fixed-only. It cannot consume a
/// package fixup, defer a target, or retry a rejected package instruction.
pub enum Instruction<'a> {
    Package(Plan<'a>),
    Family(FixedMemory<'a>),
}

/// Package inputs and the single obligation to return to the host.
pub struct Plan<'a> {
    pub mnemonic: Cow<'a, str>,
    pub operands: Cow<'a, [Expr]>,
    pub reference: Reference<'a>,
}

pub enum Reference<'a> {
    Fixed,
    Absolute(ExternalOperand<'a>),
    PcRelative(ExternalOperand<'a>, Extension),
    Branch(ExternalOperand<'a>),
}

fn integer_branch(kind: Option<Kind>) -> bool {
    matches!(kind, Some(Kind::Bra | Kind::Bsr | Kind::Bcc(_)))
}

/// Keep any spelling adapted for the parser paired with its host name.
pub struct Input {
    pub line: String,
    mode: Mode,
    local_label: Option<String>,
    wrapped_brackets: [bool; 2],
}

pub fn prepare(mut line: String, mode: Mode) -> Input {
    normalize::normalize_hex(&mut line);
    let local_label = normalize_branch_label(&mut line, mode);
    let wrapped_brackets = memory::normalize(&mut line);
    Input {
        line,
        mode,
        local_label,
        wrapped_brackets,
    }
}

/// A leading dot normally starts a function call in an expression. Give
/// one host-local branch label an equal-length identifier for parsing.
/// Keep its exact spelling for the host and all diagnostic columns intact.
fn normalize_branch_label(line: &mut String, mode: Mode) -> Option<String> {
    if mode != Mode::Relaxable {
        return None;
    }
    let (head, suffix) = line.split_once(".L")?;
    let (op, prefix) = head.trim_start().split_once(char::is_whitespace)?;
    if op.contains('.')
        || !integer_branch(parse_mnemonic(op).map(|m| m.kind))
        || !(prefix.trim().is_empty() || prefix.trim_end().ends_with('+'))
    {
        return None;
    }
    let len = suffix
        .bytes()
        .take_while(|b| b.is_ascii_alphanumeric() || *b == b'_')
        .count();
    if len == 0 {
        return None;
    }
    let dot = head.len();
    let name = line[dot..dot + 2 + len].to_owned();
    line.replace_range(dot..dot + 1, "_");
    Some(name)
}

/// The package's unresolved branch candidate is a word displacement.
/// Its zero marker and displacement are provisional, including the width.
pub fn branch_word_offset(bytes: &[u8]) -> Option<u32> {
    matches!(bytes, [0x60..=0x6f, 0, 0, 0]).then_some(2)
}

/// The other operand may contribute a word on either side of the PC field.
#[derive(Clone, Copy)]
pub enum Extension {
    None,
    RegisterMask,
    Displacement(i16),
}

impl Extension {
    /// Mode 7.2 uses the address of the displacement word as its PC base.
    /// Prove its position from the operand layout, never by scanning for zero.
    pub fn pc_word_offset(self, bytes: &[u8]) -> Option<u32> {
        let [_, mode, words @ ..] = bytes else {
            return None;
        };
        if mode & 0x3f != 0x3a {
            return None;
        }
        match (self, words) {
            (Self::None, [0, 0]) => Some(2),
            (Self::RegisterMask, [hi, lo, 0, 0]) if hi | lo != 0 => Some(4),
            (Self::Displacement(n), [0, 0, hi, lo]) if [*hi, *lo] == n.to_be_bytes() => Some(2),
            _ => None,
        }
    }
}

/// Only accept effective addresses whose encoding is independent of the
/// instruction's address. A missing output fixup alone cannot prove this.
fn fixed_operand(expr: &Expr, literal_source: bool, self_contained: bool) -> Option<Extension> {
    if literal_source {
        return matches!(expr, Expr::Immediate(value, _) if signed_literal(value).is_some())
            .then_some(Extension::None);
    }
    if self_contained && (fixed_register(expr) || register_pair(expr)) {
        return Some(Extension::None);
    }
    let base_register = |base: &Expr| {
        if self_contained {
            address_register(base)
        } else {
            register(base, b'A')
        }
    };
    let inline = match expr {
        Expr::Indirect(inner, _) => match inner.as_ref() {
            Expr::Tuple(items, _) => {
                let [displacement, base] = items.as_slice() else {
                    return None;
                };
                let n = i16::try_from(signed_literal(displacement)?).ok()?;
                return base_register(base).then_some(Extension::Displacement(n));
            }
            base => base_register(base),
        },
        Expr::Unary {
            op: UnaryOp::Plus | UnaryOp::Minus,
            expr,
            ..
        } => matches!(expr.as_ref(), Expr::Indirect(base, _) if base_register(base)),
        _ => register(expr, b'D') || register(expr, b'A'),
    };
    inline.then_some(Extension::None)
}

#[derive(Clone, Copy)]
pub struct ExternalOperand<'a> {
    pub name: &'a str,
    pub span: Span,
    pub addend: i32,
}

/// A literal displacement is already relative. Ask for the zero form
/// without binding a symbol or assuming an origin.
fn pc_source(expr: &Expr) -> Option<(&Expr, Expr)> {
    let Expr::Indirect(inner, span) = expr else {
        return None;
    };
    let Expr::Tuple(items, tuple_span) = inner.as_ref() else {
        return None;
    };
    let [target, pc @ (Expr::Register(base, _) | Expr::Identifier(base, _))] = items.as_slice()
    else {
        return None;
    };
    if !base.eq_ignore_ascii_case("pc") {
        return None;
    }
    let zero = Expr::Number("0".into(), expr_span(target));
    let tuple = Expr::Tuple(vec![zero, pc.clone()], *tuple_span);
    Some((target, Expr::Indirect(Box::new(tuple), *span)))
}

/// Absolute long extensions follow the opcode and occupy whole words.
pub fn is_extension_aligned(offset: u32, length: usize) -> bool {
    offset >= 2 && offset.is_multiple_of(2) && length.is_multiple_of(2)
}

/// Accept one literal addend, including GCC's constant-first spelling.
fn external_expression(value: &Expr) -> Result<Option<ExternalOperand<'_>>, Span> {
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
    if super::is_register(name) || !super::mot_structure::ident(name) {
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
        name,
        span: *span,
        addend,
    }))
}

// Reuse the family list parser for ordering, range classes and duplicates.
// Retain the original expression for the package's relocation projections.
fn register_mask(operands: &[Expr]) -> Option<(usize, super::Operand)> {
    let family = super::M68KFamilyHandler::new();
    let mut masks = operands.iter().enumerate().filter_map(|(i, e)| {
        // The general family parser also accepts numeric suffixes such
        // as D00. Keep the same register spelling as standalone operands.
        if expression_contains(e, |item| {
            matches!(item, Expr::Identifier(..) | Expr::Register(..))
                && !register(item, b'D')
                && !register(item, b'A')
        }) {
            return None;
        }
        family
            .parse_integer_register_list(e)
            .ok()
            .map(|mask| (i, mask))
    });
    let mask = masks.next()?;
    (operands.len() == 2 && masks.next().is_none()).then_some(mask)
}

fn relative_target(expr: &Expr) -> Result<ExternalOperand<'_>, (Rejection, Option<Span>)> {
    external_expression(expr)
        .map_err(|at| (Rejection::Addend, Some(at)))?
        .ok_or((Rejection::Layout, Some(expr_span(expr))))
}

fn requires_layout(expr: &Expr) -> bool {
    expression_contains(expr, |e| {
        matches!(e, Expr::Dollar(_))
            || matches!(e, Expr::Register(n, _) | Expr::Identifier(n, _) if n.eq_ignore_ascii_case("pc"))
    })
}

/// Admit at most one symbolic address, immediate or branch target.
/// All other operands must be independent of layout, even if the package
/// emits no fixup for them.
/// The encoder must still prove the symbolic field and its exact location.
pub fn analyze<'a>(
    input: &'a Input,
    mnemonic: &'a str,
    operands: &'a [Expr],
) -> Result<Instruction<'a>, (Rejection, Option<Span>)> {
    let mode = input.mode;
    let parsed = parse_mnemonic(mnemonic);
    let kind = parsed.as_ref().map(|m| m.kind);
    let quick = matches!(kind, Some(Kind::Moveq | Kind::Addq | Kind::Subq));
    let mut plan = Plan {
        mnemonic: Cow::Borrowed(mnemonic),
        operands: Cow::Borrowed(operands),
        reference: Reference::Fixed,
    };
    let literal = normalize::select(parsed.as_ref(), &mut plan);
    let mask = if kind == Some(Kind::Movem) {
        Some(register_mask(operands).ok_or((Rejection::Unsupported, None))?)
    } else {
        None
    };
    let needs_literal = quick || literal;
    if input.line.contains(['[', ']']) || operands.iter().any(memory::is_ordinary) {
        if integer_branch(kind) || matches!(kind, Some(Kind::Dbcc(_))) {
            return Err((Rejection::Layout, None));
        }
        if (kind.is_none() && !operands.iter().any(register_pair))
            || operands.len() > input.wrapped_brackets.len()
        {
            return Err((Rejection::Unsupported, None));
        }
        return memory::analyze(input, plan.mnemonic, &plan.operands, needs_literal, mask)
            .map(Instruction::Family);
    }
    let mut symbolic_index = None;
    if mode == Mode::Relaxable && integer_branch(kind) && !mnemonic.contains('.') {
        let [expr] = operands else {
            return Err((Rejection::Layout, None));
        };
        let mut target = relative_target(expr)?;
        if let Some(local) = input.local_label.as_deref() {
            if target.name.strip_prefix('_') != local.strip_prefix('.') {
                return Err((Rejection::Layout, Some(target.span)));
            }
            target.name = local;
        }
        plan.reference = Reference::Branch(target);
        return Ok(Instruction::Package(plan));
    }
    for (index, expr) in operands.iter().enumerate() {
        if mode == Mode::Relaxable && index == 0 && operands.len() <= 2 {
            if let Some((target, source)) = pc_source(expr) {
                let operand = relative_target(target)?;
                symbolic_index = Some(index);
                let mut normalized = Vec::with_capacity(operands.len());
                normalized.push(source);
                normalized.extend_from_slice(&operands[1..]);
                plan.operands = Cow::Owned(normalized);
                plan.reference = Reference::PcRelative(operand, Extension::None);
                continue;
            }
        }
        if requires_layout(expr) {
            return Err((Rejection::Layout, Some(expr_span(expr))));
        }
        if expression_contains(
            expr,
            |e| matches!(e, Expr::Identifier(n, _) if !super::is_register(n)),
        ) {
            let unresolved = (Rejection::Symbol, Some(expr_span(expr)));
            if mode == Mode::Fixed || symbolic_index.is_some() || (quick && index == 0) {
                return Err(unresolved);
            }
            // Some direct-address selectors project just the expression.
            // Never let an immediate destination become a memory write.
            let value = match expr {
                Expr::Immediate(value, _) if index == 0 && operands.len() == 2 => value.as_ref(),
                Expr::Immediate(..) => return Err(unresolved),
                _ => expr,
            };
            let operand = external_expression(value)
                .map_err(|at| (Rejection::Addend, Some(at)))?
                .ok_or(unresolved)?;
            symbolic_index = Some(index);
            plan.reference = Reference::Absolute(operand);
        }
    }
    // Branches implicitly use the PC even without a PC operand or a symbol.
    // Consult family metadata only for policy. The package can also declare
    // instructions outside the baseline mnemonic table.
    if integer_branch(kind)
        || matches!(kind, Some(Kind::Dbcc(_)))
        || matches!(
            parse_fpu_mnemonic(mnemonic).map(|m| m.kind),
            Some(FpuMnemonicKind::Fbranch | FpuMnemonicKind::Fdbcc)
        )
    {
        return Err((Rejection::Layout, None));
    }
    // Auto-update sources feeding an address register and fixed masks
    // need the typed memory encoder. Keep every host binding in the VM.
    let updates_base = matches!(operands, [Expr::Unary { expr, .. }, dst]
        if matches!(expr.as_ref(), Expr::Indirect(..)) && register(dst, b'A'));
    if symbolic_index.is_none() && (mask.is_some() || updates_base) {
        return memory::analyze(input, plan.mnemonic, &plan.operands, false, mask)
            .map(Instruction::Family);
    }
    for (index, operand) in operands.iter().enumerate() {
        if symbolic_index == Some(index) {
            continue;
        }
        let extension = if mask.as_ref().is_some_and(|(i, _)| *i == index) {
            Some(Extension::RegisterMask)
        } else if symbolic_index.is_none()
            && !needs_literal
            && bank(operand) == Some(crate::m68080::CURRENT_VECTOR_CLASS)
        {
            Some(Extension::None)
        } else {
            fixed_operand(
                operand,
                needs_literal && index == 0,
                symbolic_index.is_none(),
            )
        }
        .ok_or((Rejection::Unsupported, Some(expr_span(operand))))?;
        // A PC-relative EA has at most one companion operand.
        if let Reference::PcRelative(_, other) = &mut plan.reference {
            *other = extension;
        }
    }
    Ok(Instruction::Package(plan))
}

#[cfg(test)]
mod tests {
    use super::Extension::{Displacement, None as Plain, RegisterMask};

    #[test]
    fn branch_template_requires_a_complete_deferred_word() {
        for bytes in [
            &[][..],
            &[0x66, 0],
            &[0x66, 0, 0, 0, 0, 0],
            &[0x56, 0, 0, 0],
            &[0x66, 0xff, 0, 0],
            &[0x66, 0, 0xff, 0],
            &[0x66, 0, 0, 1],
        ] {
            assert_eq!(super::branch_word_offset(bytes), None, "{bytes:02x?}");
        }
    }

    #[test]
    fn pc_word_requires_the_expected_mode_field_and_extension_layout() {
        for (layout, bytes) in [
            (Plain, &[][..]),
            (Plain, &[0x20, 0x3b, 0, 0]),
            (Plain, &[0x20, 0x3a, 0]),
            (Plain, &[0x20, 0x3a, 0, 1]),
            (Plain, &[0x20, 0x3a, 0, 0, 0, 0]),
            (RegisterMask, &[0x4c, 0xfa, 0, 0, 0, 0]),
            (RegisterMask, &[0x4c, 0xfa, 0, 3, 0, 1]),
            (Displacement(4), &[0x21, 0x7a, 0, 0]),
            (Displacement(4), &[0x21, 0x7a, 0, 0, 4, 0]),
            (Displacement(4), &[0x21, 0x7a, 0, 4, 0, 0]),
        ] {
            assert_eq!(layout.pc_word_offset(bytes), None, "{bytes:02x?}");
        }
    }
}
