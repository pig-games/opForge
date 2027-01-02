// SPDX-License-Identifier: GPL-3.0-or-later
//! One direct, unresolved target. The host owns label identity, final PC and reach.
use super::{data_register, relative_target, ExternalOperand, Input, Mode, Rejection};
use crate::m68k::{
    operand::Operand, parse_fpu_mnemonic, parse_mnemonic, table::ParsedMnemonic, FpuMnemonicKind,
    MnemonicKind, OperationSize,
};
use opcore::expression::expr_span;
use opcore::parser::Expr;
use opcore::tokenizer::Span;
use registry::family::{AssemblerContext, EncodeOutcome};

#[derive(Clone, Copy, PartialEq, Eq)]
enum Class {
    Integer,
    Float,
    Counter,
    FloatCounter,
}

#[derive(Clone, Copy)]
pub struct Branch {
    class: Class,
    size: Option<OperationSize>,
}

/// Distinguish the host's relaxation choices from the field's current size.
pub enum BranchField {
    ByteWordLong,
    WordLong,
    Fixed,
    RelaxableCounter,
    FixedCounter,
}

impl Branch {
    pub(super) fn classify(mnemonic: &str, parsed: Option<&ParsedMnemonic>) -> Option<Self> {
        if let Some(op) = parsed {
            let class = match op.kind {
                MnemonicKind::Bra | MnemonicKind::Bsr | MnemonicKind::Bcc(_) => Class::Integer,
                MnemonicKind::Dbcc(_) => Class::Counter,
                _ => return None,
            };
            return Some(Self {
                class,
                size: op.size,
            });
        }
        let op = parse_fpu_mnemonic(mnemonic)?;
        let class = match op.kind {
            FpuMnemonicKind::Fbranch => Class::Float,
            FpuMnemonicKind::Fdbcc => Class::FloatCounter,
            _ => return None,
        };
        Some(Self {
            class,
            size: op.size,
        })
    }

    pub(super) fn target<'a>(
        self,
        input: &'a Input,
        mnemonic: &str,
        operands: &'a [Expr],
    ) -> Result<ExternalOperand<'a>, (Rejection, Option<Span>)> {
        if (mnemonic.contains('.') && self.size.is_none())
            || (self.size == Some(OperationSize::Byte) && self.class != Class::Integer)
        {
            return Err((Rejection::Unsupported, None));
        }
        let expr = match (self.class, operands) {
            (Class::Integer | Class::Float, [expr]) => expr,
            (Class::Counter | Class::FloatCounter, [reg, expr]) if data_register(reg) => expr,
            _ => return Err((Rejection::Layout, None)),
        };
        let mut target = relative_target(expr)?;
        if let Some(local) = input
            .local_label
            .as_ref()
            .map_err(|r| (*r, None))?
            .as_deref()
        {
            if target.name.strip_prefix('_') != Some(&local[1..]) {
                return Err((Rejection::Layout, Some(target.span)));
            }
            target.name = local;
        }
        Ok(target)
    }

    /// The typed CPU encoder owns the full FBcc predicate set. Use its
    /// unresolved first pass directly, without retrying a package failure.
    pub fn typed_template(
        self,
        mnemonic: &str,
        operands: &[Expr],
        ctx: &dyn AssemblerContext,
    ) -> Option<EncodeOutcome<Vec<u8>>> {
        if self.class != Class::Float {
            return None;
        }
        let [expr] = operands else {
            return Some(Ok(None));
        };
        let target = Operand::BranchTarget {
            expr: expr.clone(),
            span: expr_span(expr),
        };
        Some(
            crate::m68080::M68080CpuHandler::new()
                .encode_m68k_instruction(mnemonic, &[target], ctx)
                .into_outcome(),
        )
    }

    /// Validate the complete unresolved instruction, including the 68080
    /// counter width bit. Only a short branch needs its temporary +2 cleared.
    pub fn field(self, bytes: &mut [u8]) -> Option<(BranchField, u32)> {
        use BranchField::*;
        use OperationSize::{Byte, Long, Word};
        let (kind, offset) = match (self.class, self.size, bytes) {
            (Class::Integer, None, [0x60..=0x6f, 0, 0, 0]) => (ByteWordLong, 2),
            (Class::Integer, Some(Byte), [0x60..=0x6f, value @ 2]) => {
                *value = 0;
                (Fixed, 1)
            }
            (Class::Integer, Some(Word), [0x60..=0x6f, 0, 0, 0])
            | (Class::Integer, Some(Long), [0x60..=0x6f, 0xff, 0, 0, 0, 0])
            | (Class::Float, Some(Word), [0xf2, 0x80..=0x9f, 0, 0])
            | (Class::Float, Some(Long), [0xf2, 0xc0..=0xdf, 0, 0, 0, 0]) => (Fixed, 2),
            (Class::Float, None, [0xf2, 0x80..=0x9f, 0, 0]) => (WordLong, 2),
            (Class::Counter | Class::FloatCounter, size, bytes) => {
                let marker = u8::from(size == Some(Long));
                let offset = match (self.class, bytes) {
                    (Class::Counter, [0x50..=0x5f, 0xc8..=0xcf, 0, m]) if *m == marker => 2,
                    (Class::Counter, [0x71, 5 | 10 | 15, 0x50..=0x5f, 0xc8..=0xcf, 0, m])
                    | (Class::FloatCounter, [0xf2, 0x48..=0x4f, 0, 0..=31, 0, m])
                        if *m == marker =>
                    {
                        4
                    }
                    _ => return None,
                };
                let kind = if self.class == Class::Counter && size.is_none() {
                    RelaxableCounter
                } else {
                    FixedCounter
                };
                (kind, offset)
            }
            _ => return None,
        };
        Some((kind, offset))
    }
}

/// Give a single .L name or GAS directional label an equal-length identifier.
/// Restore its original spelling only after validating the whole target AST.
/// Never rewrite a counter register, an immediate or part of another name.
pub(super) fn normalize_label(line: &mut String, mode: Mode) -> Result<Option<String>, Rejection> {
    if mode != Mode::Relaxable || !(line.contains(".L") || line.contains(['f', 'b'])) {
        return Ok(None);
    }
    let Some((mnemonic, args)) = line.trim_start().split_once(char::is_whitespace) else {
        return Ok(None);
    };
    if Branch::classify(mnemonic, parse_mnemonic(mnemonic).as_ref()).is_none() {
        return Ok(None);
    }
    let target = args.rsplit_once(',').map_or(args, |(_, target)| target);
    let mut start = line.len() - target.len();
    let mut local = None;
    for token in target.split(['+', '-', ' ', '\t']) {
        let directional = token
            .strip_suffix(['f', 'b'])
            .is_some_and(|n| !n.is_empty() && n.bytes().all(|b| b.is_ascii_digit()));
        if directional
            || token.starts_with(".L")
                && token.len() > 2
                && token[2..]
                    .bytes()
                    .all(|b| b.is_ascii_alphanumeric() || b == b'_')
        {
            // A second name or a noncanonical direction must not become
            // an integer addend (e.g. the Motorola binary spelling 1b).
            if local.is_some()
                || directional
                    && ((token.len() > 2 && token.starts_with('0'))
                        || token[..token.len() - 1].parse::<i32>().is_err())
            {
                return Err(Rejection::Layout);
            }
            local = Some((start, token.to_owned()));
        }
        start += token.len() + 1;
    }
    let Some((start, name)) = local else {
        return Ok(None);
    };
    line.replace_range(start..start + 1, "_");
    Ok(Some(name))
}
