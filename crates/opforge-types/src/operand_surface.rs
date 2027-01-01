// SPDX-License-Identifier: GPL-3.0-or-later
//! PRVM v1 operand-call surface plan. Multibyte fields are big endian.
pub const ENTRY: u16 = 13;
pub const OPCODE: u8 = 0xaa;
pub const RESULT_KIND: u16 = 23;
pub const REQUEST_BYTES: usize = 114;
pub const REQUEST_MNEMONIC: usize = 106;
pub const REQUEST_QUALIFIER: usize = 108;
pub const REQUEST_OPERAND: usize = 109;
pub const REQUEST_RESERVED: usize = 110;
pub const ROW_BYTES: usize = 8;
pub const PLAN_BASE_BYTES: usize = 6;
pub const MAX_ROWS: usize = 256;
pub const MAX_TOKENS: usize = 256;
pub const COLON: u8 = 5;
// A directional postfix form maps optional << or >> to a signed direction.
// The row uses the first operator's token kind as its form discriminator.
pub const POSTFIX_DIRECTION: u8 = 24;
pub const SHIFT_RIGHT: u8 = 25;
pub const DIRECTION_RESULT: u16 = 4;
pub const ANY_QUALIFIER: u8 = 1;
pub const DOTTED_CALLEE: u8 = 2;

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct NumericOperandSourceForm {
    pub mnemonic: u16,
    pub qualifier: u8,
    pub operand: u8,
    pub callee: u16,
    pub separator: u8,
    pub flags: u8,
}
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct PlanError {
    pub offset: usize,
}
impl std::fmt::Display for PlanError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "invalid operand source plan at byte {}", self.offset)
    }
}
impl std::error::Error for PlanError {}

/// Validate the complete plan, including identity bounds and overlapping selectors.
/// Executors without dictionary access use 65536 names and 255 qualifiers.
pub fn validate_plan(
    bytes: &[u8],
    name_count: usize,
    qualifier_count: usize,
) -> Result<Vec<NumericOperandSourceForm>, PlanError> {
    let fail = |offset| Err(PlanError { offset });
    if bytes.len() < PLAN_BASE_BYTES || bytes[0] != OPCODE {
        return fail(0);
    }
    if bytes[1] != 0 {
        return fail(1);
    }
    let count = u16::from_be_bytes([bytes[2], bytes[3]]) as usize;
    if count > MAX_ROWS || bytes.len() != PLAN_BASE_BYTES + ROW_BYTES * count {
        return fail(2);
    }
    let end = 4 + count * ROW_BYTES;
    if bytes[end..] != [0x83, 0] {
        return fail(end);
    }
    let mut rows: Vec<NumericOperandSourceForm> = Vec::with_capacity(count);
    for (i, b) in bytes[4..end].as_chunks::<ROW_BYTES>().0.iter().enumerate() {
        let offset = 4 + i * ROW_BYTES;
        let row = NumericOperandSourceForm {
            mnemonic: u16::from_be_bytes([b[0], b[1]]),
            qualifier: b[2],
            operand: b[3],
            callee: u16::from_be_bytes([b[4], b[5]]),
            separator: b[6],
            flags: b[7],
        };
        if usize::from(row.mnemonic) >= name_count {
            return fail(offset);
        }
        if usize::from(row.callee) >= name_count {
            return fail(offset + 4);
        }
        if usize::from(row.qualifier) > qualifier_count {
            return fail(offset + 2);
        }
        if row.operand > 2 {
            return fail(offset + 3);
        }
        if !matches!(row.separator, COLON | POSTFIX_DIRECTION) {
            return fail(offset + 6);
        }
        if row.flags & !3 != 0 || row.flags & ANY_QUALIFIER != 0 && row.qualifier != 0 {
            return fail(offset + 7);
        }
        if rows.iter().any(|prior| {
            prior.mnemonic == row.mnemonic
                && prior.operand == row.operand
                && (prior.qualifier == row.qualifier
                    || (prior.flags | row.flags) & ANY_QUALIFIER != 0)
        }) {
            return fail(offset);
        }
        rows.push(row);
    }
    Ok(rows)
}
/// Canonical lowering shared by host execution and native serialization.
pub fn encode_plan(rows: &[NumericOperandSourceForm]) -> Result<Vec<u8>, PlanError> {
    if rows.len() > MAX_ROWS {
        return Err(PlanError { offset: 2 });
    }
    let mut rows = rows.to_vec();
    rows.sort();
    let mut bytes = vec![OPCODE, 0];
    bytes.extend_from_slice(&(rows.len() as u16).to_be_bytes());
    for row in rows {
        bytes.extend_from_slice(&row.mnemonic.to_be_bytes());
        bytes.extend_from_slice(&[row.qualifier, row.operand]);
        bytes.extend_from_slice(&row.callee.to_be_bytes());
        bytes.extend_from_slice(&[row.separator, row.flags]);
    }
    bytes.extend_from_slice(&[0x83, 0]);
    validate_plan(&bytes, 65536, 255)?;
    Ok(bytes)
}
#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn surface_plan_zero_ids_and_overlap() {
        let row = NumericOperandSourceForm {
            mnemonic: 0,
            qualifier: 0,
            operand: 0,
            callee: 0,
            separator: COLON,
            flags: ANY_QUALIFIER | DOTTED_CALLEE,
        };
        let bytes = encode_plan(&[row]).unwrap();
        assert_eq!(bytes.len(), 14);
        assert_eq!(validate_plan(&bytes, 1, 0).unwrap(), [row]);
        assert!(validate_plan(&bytes, 0, 0).is_err());
        assert!(encode_plan(&[
            row,
            NumericOperandSourceForm {
                qualifier: 1,
                flags: 0,
                ..row
            }
        ])
        .is_err());
        assert_eq!(encode_plan(&[]).unwrap(), [OPCODE, 0, 0, 0, 0x83, 0]);
    }
}

#[cfg(test)]
mod conformance {
    use super::*;
    #[test]
    fn operand_surface_rejects_malformed_plans() {
        let row = NumericOperandSourceForm {
            mnemonic: 0,
            qualifier: 1,
            operand: 2,
            callee: 1,
            separator: COLON,
            flags: DOTTED_CALLEE,
        };
        let good = encode_plan(&[row]).unwrap();
        for (offset, value) in [
            (0, 0),
            (1, 1),
            (2, 1),
            (3, 2),
            (6, 2),
            (7, 3),
            (10, 6),
            (11, 4),
            (12, 0),
            (13, 1),
        ] {
            let mut bad = good.clone();
            bad[offset] = value;
            assert!(validate_plan(&bad, 2, 1).is_err(), "offset {offset}");
        }
        assert!(validate_plan(&good[..good.len() - 1], 2, 1).is_err());
        let mut extra = good.clone();
        extra.push(0);
        assert!(validate_plan(&extra, 2, 1).is_err());
    }
}
