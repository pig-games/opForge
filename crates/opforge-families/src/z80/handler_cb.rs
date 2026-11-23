// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

use crate::families::intel8080::Operand;
use registry::family::EncodeResult;

use super::super::extensions::{cb_form, CB_MEMORY_LANE, CB_PREFIX};
use super::Z80CpuHandler;

impl Z80CpuHandler {
    /// Encode CB-prefixed bit/shift/rotate instructions.
    pub(super) fn encode_cb_instruction(
        &self,
        mnemonic: &str,
        operands: &[Operand],
    ) -> Option<EncodeResult<Vec<u8>>> {
        let (name, base, has_bit) = cb_form(mnemonic)?;
        let (bit, target) = match (has_bit, operands) {
            (true, [bit, target]) => {
                let bit = match Self::cb_bit_value(bit) {
                    Ok(bit) => bit,
                    Err(err) => return Some(EncodeResult::error(err)),
                };
                (bit, target)
            }
            (false, [target]) => (0, target),
            (true, _) => {
                return Some(EncodeResult::error(format!(
                    "{name} requires exactly two operands"
                )));
            }
            (false, _) => {
                return Some(EncodeResult::error(format!(
                    "{name} requires exactly one operand"
                )));
            }
        };
        let (prefix, displacement, reg_code) = match Self::cb_target(target) {
            Ok(target) => target,
            Err(err) => return Some(EncodeResult::error(err)),
        };

        let opcode = base | (bit << 3) | reg_code;
        Some(EncodeResult::Ok(Self::emit_cb_bytes(
            prefix,
            displacement,
            opcode,
        )))
    }

    fn cb_bit_value(operand: &Operand) -> Result<u8, String> {
        let value = match operand {
            Operand::BitNumber(bit, _) | Operand::Immediate8(bit, _) => *bit as i32,
            Operand::Immediate16(bit, _) => *bit as i32,
            _ => {
                return Err(format!("expected bit number (0-7), got {:?}", operand));
            }
        };

        if !(0..=7).contains(&value) {
            return Err(format!("bit number {} out of range (0-7)", value));
        }

        Ok(value as u8)
    }

    fn cb_target(operand: &Operand) -> Result<(Option<u8>, i8, u8), String> {
        match operand {
            Operand::Register(name, _) => {
                let reg = Self::cb_register_code(name)
                    .ok_or_else(|| format!("invalid CB target register '{name}'"))?;
                Ok((None, 0, reg))
            }
            Operand::Indirect(name, _) => {
                if name.eq_ignore_ascii_case("HL") {
                    Ok((None, 0, CB_MEMORY_LANE))
                } else {
                    Err(format!("invalid CB indirect target '({name})'"))
                }
            }
            Operand::Indexed { base, offset, .. } => {
                let prefix = if base.eq_ignore_ascii_case("IX") {
                    0xDD
                } else if base.eq_ignore_ascii_case("IY") {
                    0xFD
                } else {
                    return Err(format!("invalid indexed base '{base}' for CB instruction"));
                };
                Ok((Some(prefix), *offset, CB_MEMORY_LANE))
            }
            _ => Err(format!("invalid CB target operand {:?}", operand)),
        }
    }

    fn cb_register_code(name: &str) -> Option<u8> {
        match name.to_ascii_uppercase().as_str() {
            "B" => Some(0),
            "C" => Some(1),
            "D" => Some(2),
            "E" => Some(3),
            "H" => Some(4),
            "L" => Some(5),
            "M" => Some(CB_MEMORY_LANE),
            "A" => Some(7),
            _ => None,
        }
    }

    fn emit_cb_bytes(prefix: Option<u8>, displacement: i8, opcode: u8) -> Vec<u8> {
        match prefix {
            Some(prefix) => vec![prefix, CB_PREFIX, displacement as u8, opcode],
            None => vec![CB_PREFIX, opcode],
        }
    }
}
