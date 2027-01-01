// SPDX-License-Identifier: GPL-3.0-or-later
//! PRVM v1 operand-source service over borrowed lexical TokenRecord facets.
use opcore::macro_lexical::{Descriptor, DescriptorError};
use types::operand_surface as wire;

const TOKEN_BYTES: usize = 20;
const RESULT_BYTES: usize = 32;

fn error(status: u32, offset: u32, message: &'static str) -> DescriptorError {
    DescriptorError {
        status,
        offset,
        message,
    }
}
fn word(bytes: &[u8], offset: usize) -> u16 {
    u16::from_be_bytes(bytes[offset..offset + 2].try_into().unwrap())
}
fn long(bytes: &[u8], offset: usize) -> u32 {
    u32::from_be_bytes(bytes[offset..offset + 4].try_into().unwrap())
}
fn tick(remaining: &mut usize, count: usize) -> Result<(), DescriptorError> {
    *remaining = remaining
        .checked_sub(count)
        .ok_or_else(|| error(12, 0, "Operand source step budget exceeded"))?;
    Ok(())
}

/// Capacity is bytes. Results use the existing 32-byte PRVM descriptor contract;
/// all errors return no descriptors. Native request/pointer validation belongs
/// to its ordinary PRVM request adapter; Rust borrows already bounded slices.
#[allow(clippy::too_many_arguments)]
pub fn execute(
    entry: u16,
    program: &[u8],
    source_len: u32,
    tokens: &[[u8; TOKEN_BYTES]],
    mnemonic: u16,
    qualifier: u8,
    operand: u8,
    capacity: usize,
    mut steps: usize,
) -> Result<Vec<Descriptor>, DescriptorError> {
    if entry != wire::ENTRY || operand > 2 || tokens.len() > wire::MAX_TOKENS {
        return Err(error(4, 0, "Invalid operand source request"));
    }
    tick(&mut steps, 1)?;
    let rows = wire::validate_plan(program, 65536, 255)
        .map_err(|failure| error(6, failure.offset as u32, "Invalid operand source program"))?;
    tick(&mut steps, rows.len())?;
    let mut previous = 0;
    for token in tokens {
        let start = long(token, 4);
        let end = long(token, 8);
        if word(token, 0) > 40
            || word(token, 2) != 0
            || token[12..].iter().any(|byte| *byte != 0)
            || start < previous
            || start >= end
            || end > source_len
        {
            return Err(error(5, start, "Invalid operand source token facet"));
        }
        tick(&mut steps, 1)?;
        previous = end;
    }
    let Some(row) = rows.iter().find(|row| {
        row.mnemonic == mnemonic
            && row.operand == operand
            && (row.flags & wire::ANY_QUALIFIER != 0 || row.qualifier == qualifier)
    }) else {
        return Ok(Vec::new());
    };
    let mut groups = Vec::new();
    let mut separator = None;
    let postfix = row.separator == wire::POSTFIX_DIRECTION;
    let mut direction = 0u32;
    for (index, token) in tokens.iter().enumerate() {
        tick(&mut steps, 1)?;
        let kind = word(token, 0);
        let invalid = || error(5, long(token, 4), "Invalid outer-separated operand");
        match kind {
            10 | 12 | 14 => groups.push(kind + 1),
            11 | 13 | 15 if groups.pop() != Some(kind) => return Err(invalid()),
            4 if groups.is_empty() => return Err(invalid()),
            kind if postfix
                && groups.is_empty()
                && (kind == u16::from(wire::POSTFIX_DIRECTION)
                    || kind == u16::from(wire::SHIFT_RIGHT)) =>
            {
                if index == 0 || index + 1 != tokens.len() || separator.replace(index).is_some() {
                    return Err(invalid());
                }
                direction = if kind == u16::from(wire::POSTFIX_DIRECTION) {
                    1
                } else {
                    u32::MAX
                };
            }
            kind if !postfix
                && kind == u16::from(row.separator)
                && groups.is_empty()
                && (index == 0
                    || index + 1 == tokens.len()
                    || separator.replace(index).is_some()) =>
            {
                return Err(invalid());
            }
            _ => {}
        }
    }
    if !groups.is_empty() {
        return Err(error(
            5,
            tokens.last().map_or(0, |token| long(token, 8)),
            "Unclosed operand group",
        ));
    }
    let separator = if postfix {
        if tokens.is_empty() {
            return Ok(Vec::new());
        }
        separator.unwrap_or(tokens.len())
    } else {
        let Some(separator) = separator else {
            return Ok(Vec::new());
        };
        separator
    };
    if capacity < RESULT_BYTES {
        return Err(error(7, 0, "Operand source result capacity exceeded"));
    }
    tick(&mut steps, 1)?;
    Ok(vec![Descriptor {
        kind: wire::RESULT_KIND,
        flags: u16::from(row.flags & wire::DOTTED_CALLEE)
            | if postfix { wire::DIRECTION_RESULT } else { 0 },
        token_start: 0,
        token_end: tokens.len() as u32,
        source_start: long(&tokens[0], 4),
        source_end: long(tokens.last().unwrap(), 8),
        aux: [u32::from(row.callee), separator as u32, direction],
    }])
}

#[cfg(test)]
mod tests;
