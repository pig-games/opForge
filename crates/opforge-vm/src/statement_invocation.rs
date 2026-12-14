// SPDX-License-Identifier: GPL-3.0-or-later
//! Streaming PRVM invocation head, prefix and overload operations.
//! A9 follows A7's type rows before publication/end; no additional VM or BSP slot.
//! IDs resolve immutable owner storage; this service never owns source acquisition.
use crate::packed_statement_vm::{execute_match, Plan};
use opcore::parser::ParseError;
use opcore::tokenizer::Span;
use types::packed_statement::{TokenView, NONE};

pub const POLICY_BYTES: usize = 8;
const OP_INVOCATION: u8 = 0xa9;
const FOLD_ASCII: u8 = 1;
const COLUMN_ONE_LABEL: u8 = 2;
const DECIMAL_FALLBACK: u8 = 4;

pub use types::statement_invocation::{Route, Selection};
#[derive(Debug, Clone, Copy)]
pub struct Policy {
    flags: u8,
    upper: (u8, u8),
    lower: (u8, u8),
    digits: (u8, u8),
}
fn error(message: &'static str, span: Span) -> ParseError {
    ParseError {
        message: message.into(),
        span,
    }
}
impl Policy {
    /// Receives only the A9 slice extracted by the current A7 program decoder.
    pub fn decode(bytes: &[u8], span: Span) -> Result<Self, ParseError> {
        if bytes.len() != POLICY_BYTES
            || bytes[0] != OP_INVOCATION
            || bytes[1] & !7 != 0
            || bytes[2] > bytes[3]
            || bytes[4] > bytes[5]
            || bytes[6] > bytes[7]
        {
            return Err(error("Invalid statement invocation policy", span));
        }
        Ok(Self {
            flags: bytes[1],
            upper: (bytes[2], bytes[3]),
            lower: (bytes[4], bytes[5]),
            digits: (bytes[6], bytes[7]),
        })
    }
    fn equal(&self, left: &[u8], right: &[u8]) -> bool {
        if self.flags & FOLD_ASCII != 0 {
            left.eq_ignore_ascii_case(right)
        } else {
            left == right
        }
    }
    fn letter(&self, byte: u8) -> bool {
        (self.upper.0..=self.upper.1).contains(&byte)
            || (self.lower.0..=self.lower.1).contains(&byte)
    }
}
pub(crate) fn text(arena: &[u8], offset: u32, bytes: u32, span: Span) -> Result<&[u8], ParseError> {
    let end = (offset as usize)
        .checked_add(bytes as usize)
        .ok_or_else(|| error("Invalid statement invocation extent", span))?;
    arena
        .get(offset as usize..end)
        .ok_or_else(|| error("Invalid statement invocation extent", span))
}

pub fn extract_head(
    policy: &Policy,
    views: &[TokenView],
    arena: &[u8],
    span: Span,
) -> Result<Option<Route>, ParseError> {
    for view in views {
        crate::packed_statement_vm::validate_view(view, arena, span)?;
    }
    let Some(first) = views.first() else {
        return Ok(None);
    };
    if first.kind > 1 {
        return Ok(None);
    }
    let mut head = 0;
    let mut label = NONE;
    let explicit = views
        .get(1)
        .is_some_and(|v| v.kind == 5 && v.col_start == first.col_end);
    if policy.flags & COLUMN_ONE_LABEL != 0 && (first.col_start == 1 || explicit) {
        label = 0;
        head = 1;
        if explicit {
            head += 1;
        }
    }
    let Some(_) = views.get(head).filter(|v| v.kind <= 1) else {
        return Ok(None);
    };
    Ok(Some(Route {
        label_token: label,
        head_token: head as u32,
        prefix_bytes: 0,
    }))
}

/// Compare one caller-owned key against the owned head spelling.
pub fn prefix_match(
    policy: &Policy,
    head: &[u8],
    key: &[u8],
    span: Span,
) -> Result<bool, ParseError> {
    if key.is_empty() || std::str::from_utf8(key).is_err() {
        return Err(error("Invalid statement scope keyword", span));
    }
    Ok(head
        .get(..key.len())
        .is_some_and(|prefix| policy.equal(prefix, key)))
}

/// Derived views borrow the same normalized arena. Decimal values are prepared
/// once here; a numeric overflow produces status zero, preserving lexical text.
pub fn fallback_views(
    policy: &Policy,
    views: &[TokenView],
    arena: &[u8],
    span: Span,
) -> Result<Vec<TokenView>, ParseError> {
    let mut output = Vec::with_capacity(views.len());
    for view in views {
        crate::packed_statement_vm::validate_view(view, arena, span)?;
    }
    for view in views {
        let bytes = text(arena, view.literal_offset, view.literal_bytes, span)?;
        if policy.flags & DECIMAL_FALLBACK == 0
            || view.kind > 1
            || bytes.len() < 2
            || !policy.letter(bytes[0])
            || !bytes[1..]
                .iter()
                .all(|b| (policy.digits.0..=policy.digits.1).contains(b))
        {
            output.push(*view);
            continue;
        }
        let letter_end = view
            .col_start
            .checked_add(1)
            .ok_or_else(|| error("Invalid statement invocation columns", span))?;
        let numeric_offset = view
            .literal_offset
            .checked_add(1)
            .ok_or_else(|| error("Invalid statement invocation extent", span))?;
        let radix = i64::from(policy.digits.1) - i64::from(policy.digits.0) + 1;
        let number = bytes[1..].iter().try_fold(0i64, |value, byte| {
            value
                .checked_mul(radix)?
                .checked_add(i64::from(*byte - policy.digits.0))
        });
        output.push(TokenView {
            literal_bytes: 1,
            col_end: letter_end,
            numeric_status: 0,
            numeric_value: 0,
            decoded_bytes: 0,
            ..*view
        });
        output.push(TokenView {
            kind: 2,
            literal_offset: numeric_offset,
            literal_bytes: view.literal_bytes - 1,
            col_start: letter_end,
            numeric_status: u8::from(number.is_some()),
            numeric_value: number.unwrap_or(0),
            decoded_bytes: 0,
            ..*view
        });
    }
    Ok(output)
}

/// One matching pass over caller-owned plans. Finish before deriving fallback
/// views: a successful or ambiguous normal pass is terminal.
pub struct Accumulator<'a> {
    program: &'a [u8],
    views: &'a [TokenView],
    arena: &'a [u8],
    span: Span,
    best: Option<Selection>,
    score: (u32, u32),
    tied: bool,
}
impl<'a> Accumulator<'a> {
    pub fn new(
        program: &'a [u8],
        views: &'a [TokenView],
        arena: &'a [u8],
        span: Span,
    ) -> Result<Self, ParseError> {
        crate::packed_statement_vm::validate_match_program(program, span)?;
        for view in views {
            crate::packed_statement_vm::validate_view(view, arena, span)?;
        }
        Ok(Self {
            program,
            views,
            arena,
            span,
            best: None,
            score: (0, 0),
            tied: false,
        })
    }
    pub fn offer(&mut self, plan: &Plan, plan_id: u32, template_id: u32) -> Result<(), ParseError> {
        let Some(captures) = execute_match(self.program, plan, self.views, self.arena, self.span)?
        else {
            return Ok(());
        };
        use types::packed_statement::{ATOM_SCORE, LITERAL_SCORE};
        let candidate = (
            u32::from_be_bytes(plan.0[LITERAL_SCORE..LITERAL_SCORE + 4].try_into().unwrap()),
            u32::from_be_bytes(plan.0[ATOM_SCORE..ATOM_SCORE + 4].try_into().unwrap()),
        );
        if self.best.is_none() || candidate > self.score {
            self.best = Some(Selection {
                plan_id,
                template_id,
                captures,
                used_fallback: false,
            });
            self.score = candidate;
            self.tied = false;
        } else if candidate == self.score {
            self.tied = true;
        }
        Ok(())
    }
    pub fn finish(self) -> Result<Option<Selection>, ParseError> {
        if self.tied {
            return Err(error("Ambiguous statement signature", self.span));
        }
        Ok(self.best)
    }
}
pub fn decode_program(program: &[u8], span: Span) -> Result<Policy, ParseError> {
    crate::packed_statement_vm::validate_match_program(program, span)?;
    let offset =
        3 + package::statement_program::TYPE_COUNT * package::statement_program::TYPE_ROW_BYTES;
    Policy::decode(&program[offset..offset + POLICY_BYTES], span)
}

#[cfg(test)]
#[path = "statement_invocation/tests.rs"]
mod tests;
