// SPDX-License-Identifier: GPL-3.0-or-later
//! Classify 68k operand dependencies for single-instruction embedding.
//! The package and the existing typed family encoder own instruction legality
//! and encoding. Fragment analysis validates templates and leaves layout to the host.

use super::{parse_mnemonic, MnemonicKind as Kind};
use crate::fragment::FragmentFixup;
use opcore::expression::{expr_span, expression_contains, parse_number_text};
use opcore::parser::{BinaryOp, Expr, UnaryOp};
use opcore::tokenizer::Span;
use registry::family::{AssemblerContext, EncodeOutcome};
use std::borrow::Cow;

mod branch;
mod memory;
mod normalize;
pub use branch::{Branch, BranchField};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Rejection {
    Fixup,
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

/// One validated instruction and at most one obligation to the host.
/// Select the encoding route before emission. A rejected package instruction
/// is never retried with the typed encoder.
pub struct Instruction<'a> {
    memory: Option<memory::Operands>,
    pub mnemonic: Cow<'a, str>,
    pub operands: Cow<'a, [Expr]>,
    reference: Reference<'a>,
    relax_absolute: bool,
    host_symbol: Option<&'a str>,
}

impl<'a> Instruction<'a> {
    pub fn host_symbol(&self) -> Option<&'a str> {
        self.host_symbol
    }

    pub fn defers_target(&self) -> bool {
        matches!(self.reference, Reference::Branch(..))
    }

    pub fn uses_typed_memory(&self) -> bool {
        self.memory.is_some()
    }

    /// Only package operands need an external binding for the VM.
    pub fn external(&self) -> Option<&ExternalOperand<'a>> {
        match &self.reference {
            Reference::Absolute(operand) if self.memory.is_none() => Some(operand),
            _ => None,
        }
    }

    pub fn typed_template(&self, ctx: &dyn AssemblerContext) -> Option<EncodeOutcome<Vec<u8>>> {
        if let Some(memory) = &self.memory {
            return Some(memory.encode(&self.mnemonic, ctx));
        }
        match self.reference {
            Reference::Branch(_, branch) => {
                branch.typed_template(&self.mnemonic, &self.operands, ctx)
            }
            _ => None,
        }
    }

    /// Validate the family word layout before advertising host choices.
    pub fn widths(&self, bytes: &[u8], field: Option<&FragmentFixup>) -> Option<u32> {
        if bytes.len() < 2 || !bytes.len().is_multiple_of(2) {
            return None;
        }
        Some(match field {
            Some(FragmentFixup::Absolute32Be { offset, .. })
                if *offset < 2 || !offset.is_multiple_of(2) =>
            {
                return None
            }
            None => 0,
            Some(FragmentFixup::Absolute32Be { .. })
                if self.relax_absolute && bytes[1] & 0x3f == 0x39 =>
            {
                2 | 4
            }
            Some(FragmentFixup::Absolute32Be { .. }) => 4,
            Some(FragmentFixup::BranchBe { .. }) => 1 | 2 | 4,
            Some(FragmentFixup::FixedBranchBe { offset, .. }) => bytes.len() as u32 - offset,
            Some(FragmentFixup::FixedCounterBe { .. }) => 2,
            Some(
                FragmentFixup::CounterBranchBe { .. }
                | FragmentFixup::WordLongBranchBe { .. }
                | FragmentFixup::PcRelative16Be { .. },
            ) => 2 | 4,
        })
    }

    /// The outer option rejects an inconsistent encoder template. The inner
    /// option is empty only when no host action is necessary.
    pub fn template_fixup(&self, bytes: &mut [u8]) -> Option<Option<FragmentFixup>> {
        Some(match self.reference {
            Reference::Fixed => None,
            Reference::Absolute(target) => Some(FragmentFixup::Absolute32Be {
                offset: self.memory.as_ref()?.absolute_offset(bytes)?,
                symbol: target.name.to_owned(),
                addend: target.addend as u32,
            }),
            Reference::Branch(target, branch) => {
                let (field, offset) = branch.field(bytes)?;
                let symbol = target.name.to_owned();
                let addend = target.addend;
                Some(match field {
                    BranchField::ByteWordLong => FragmentFixup::BranchBe {
                        offset,
                        symbol,
                        addend,
                    },
                    BranchField::WordLong => FragmentFixup::WordLongBranchBe {
                        offset,
                        symbol,
                        addend,
                    },
                    BranchField::Fixed => FragmentFixup::FixedBranchBe {
                        offset,
                        symbol,
                        addend,
                    },
                    BranchField::RelaxableCounter => FragmentFixup::CounterBranchBe {
                        offset,
                        symbol,
                        addend,
                    },
                    BranchField::FixedCounter => FragmentFixup::FixedCounterBe {
                        offset,
                        symbol,
                        addend,
                    },
                })
            }
            Reference::PcRelative(target, layout) => Some(FragmentFixup::PcRelative16Be {
                offset: layout.pc_word_offset(bytes)?,
                symbol: target.name.to_owned(),
                addend: target.addend,
            }),
        })
    }
}

enum Reference<'a> {
    Fixed,
    Absolute(ExternalOperand<'a>),
    PcRelative(ExternalOperand<'a>, Extension),
    Branch(ExternalOperand<'a>, Branch),
}

/// Keep any spelling adapted for the parser paired with its host name.
pub struct Input {
    pub line: String,
    mode: Mode,
    local_label: Result<Option<String>, Rejection>,
    wrapped_brackets: [bool; 2],
    host_symbol: Option<String>,
}

impl Input {
    fn original_symbol(
        &self,
        operand: ExternalOperand<'_>,
    ) -> Result<Option<&str>, (Rejection, Option<Span>)> {
        match self.host_symbol.as_deref() {
            Some(name) if name.replace('.', "_") != operand.name => {
                Err((Rejection::Symbol, Some(operand.span)))
            }
            name => Ok(name),
        }
    }
}

pub fn prepare(mut line: String, mode: Mode) -> Input {
    normalize::normalize_hex(&mut line);
    let local_label = branch::normalize_label(&mut line, mode);
    let host_symbol =
        if mode != Mode::Fixed && matches!(local_label, Ok(None)) && line.contains('.') {
            normalize::gcc_symbol(&mut line)
        } else {
            None
        };
    let wrapped_brackets = memory::normalize(&mut line);
    Input {
        line,
        mode,
        local_label,
        wrapped_brackets,
        host_symbol,
    }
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

/// Only a read-only EA can be shortened. Most take a source in slot
/// zero. A bit test reads its second operand. A register mask, a writable
/// destination and an immediate must always retain their own addressing.
fn pc_read_slot(mnemonic: &str, kind: Option<Kind>, index: usize) -> bool {
    use super::table::{parse_m68020_mnemonic, BitMnemonic, M68020MnemonicKind};
    use Kind::*;
    match kind {
        Some(Bit(BitMnemonic::Btst)) => index == 1,
        Some(
            Move | MoveA | Movem | Lea | Pea | Jmp | Jsr | Add | AddA | Sub | SubA | Cmp | CmpA
            | And | Or | Muls | Mulu | Divs | Divu | Tst | Chk,
        ) => index == 0,
        None => {
            index == 0
                && parse_m68020_mnemonic(mnemonic).is_some_and(|op| {
                    matches!(op.kind, M68020MnemonicKind::Cmp2 | M68020MnemonicKind::Chk2)
                })
        }
        _ => false,
    }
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
    let mnemonic = if mnemonic.eq_ignore_ascii_case("movel") {
        "MOVE.L"
    } else {
        mnemonic
    };
    let parsed = parse_mnemonic(mnemonic);
    let kind = parsed.as_ref().map(|m| m.kind);
    let quick = matches!(kind, Some(Kind::Moveq | Kind::Addq | Kind::Subq));
    let mut plan = Instruction {
        memory: None,
        mnemonic: Cow::Borrowed(mnemonic),
        operands: Cow::Borrowed(operands),
        reference: Reference::Fixed,
        relax_absolute: false,
        host_symbol: None,
    };
    let branch = Branch::classify(mnemonic, parsed.as_ref());
    if let (Mode::Relaxable, Some(branch)) = (mode, branch) {
        let target = branch.target(input, mnemonic, operands)?;
        plan.reference = Reference::Branch(target, branch);
        return Ok(plan);
    }
    // Scalar quick and shift counts share the packed three-bit range.
    // Diagnose bad literals here, before the selector loses the distinction
    // between an invalid operand and a failed runtime program.
    if matches!(kind, Some(Kind::Addq | Kind::Subq | Kind::Shift(_))) {
        if let Some(Expr::Immediate(value, span)) = operands.first() {
            if signed_literal(value).is_some_and(|count| !(1..=8).contains(&count)) {
                return Err((Rejection::Unsupported, Some(*span)));
            }
        }
    }
    let literal = normalize::select(parsed.as_ref(), &mut plan);
    let mask = if kind == Some(Kind::Movem) {
        Some(register_mask(operands).ok_or((Rejection::Unsupported, None))?)
    } else {
        None
    };
    let needs_literal = quick || literal;
    let extended = input.line.contains(['[', ']']) || operands.iter().any(memory::is_ordinary);
    if extended {
        if branch.is_some() {
            return Err((Rejection::Layout, None));
        }
        if (kind.is_none() && !operands.iter().any(register_pair))
            || operands.len() > input.wrapped_brackets.len()
        {
            return Err((Rejection::Unsupported, None));
        }
    }
    let mut symbolic_index = None;
    for (index, expr) in operands.iter().enumerate() {
        // The memory adapter checks every component of an indexed or
        // bracketed EA, including identifiers such as d0.l. Only a separate
        // operand may introduce a symbol.
        if extended && matches!(expr, Expr::Indirect(..) | Expr::IndirectLong(..)) {
            continue;
        }
        if mode == Mode::Relaxable && index == 0 && operands.len() <= 2 {
            if let Some((target, source)) = pc_source(expr) {
                let mut operand = relative_target(target)?;
                if let Some(name) = input.original_symbol(operand)? {
                    operand.name = name;
                }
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
            // The host contract has no byte or word absolute immediate
            // field. Decline it before an encoder can discard its symbol.
            if matches!(expr, Expr::Immediate(..))
                && parsed
                    .as_ref()
                    .is_some_and(|op| op.size != Some(super::OperationSize::Long))
            {
                return Err((Rejection::Fixup, Some(operand.span)));
            }
            symbolic_index = Some(index);
            plan.host_symbol = input.original_symbol(operand)?;
            plan.relax_absolute = mode == Mode::Relaxable
                && !matches!(expr, Expr::Immediate(..))
                && pc_read_slot(mnemonic, kind, index);
            plan.reference = Reference::Absolute(operand);
        }
    }
    // The fixed and absolute APIs never accept a branch, even for a literal.
    if branch.is_some() {
        return Err((Rejection::Layout, None));
    }
    // Auto-update sources feeding an address register and fixed masks
    // also need the typed memory encoder.
    let updates_base = matches!(operands, [Expr::Unary { expr, .. }, dst]
        if matches!(expr.as_ref(), Expr::Indirect(..)) && register(dst, b'A'));
    if extended || (symbolic_index.is_none() && (mask.is_some() || updates_base)) {
        if let Some(index) = symbolic_index {
            // MOVE has two EAs. A long immediate can also precede a
            // memory destination in an immediate binary operation.
            if matches!(operands[index], Expr::Immediate(..)) {
                let base = kind
                    .and_then(normalize::immediate_binary)
                    .ok_or((Rejection::Unsupported, Some(expr_span(&operands[index]))))?;
                plan.mnemonic = format!("{base}.L").into();
            } else if kind != Some(Kind::Move) {
                return Err((Rejection::Unsupported, Some(expr_span(&operands[index]))));
            }
        }
        plan.memory = Some(memory::analyze(
            input,
            &plan.operands,
            needs_literal,
            mask,
            symbolic_index,
        )?);
        return Ok(plan);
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
    Ok(plan)
}

#[cfg(test)]
mod tests {
    use super::Extension::{Displacement, None as Plain, RegisterMask};

    #[test]
    fn branch_template_requires_a_complete_deferred_word() {
        let branch = super::Branch::classify("bne", super::parse_mnemonic("bne").as_ref()).unwrap();
        for bytes in [
            &[][..],
            &[0x66, 0],
            &[0x66, 0, 0, 0, 0, 0],
            &[0x56, 0, 0, 0],
            &[0x66, 0xff, 0, 0],
            &[0x66, 0, 0xff, 0],
            &[0x66, 0, 0, 1],
        ] {
            assert!(branch.field(&mut bytes.to_vec()).is_none(), "{bytes:02x?}");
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
