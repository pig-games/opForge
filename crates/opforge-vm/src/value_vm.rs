// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! CPU-neutral scalar-value program interpreter.

use package::{
    ValueInputField, VALUE_VM_MAX_TRUNCATION_BITS, VALUE_VM_OPCODE_VERSION_V1,
    VALUE_VM_OP_ENCODE_UPPER_BOUND_AS_ZERO, VALUE_VM_OP_END, VALUE_VM_OP_EXTRACT_BITS,
    VALUE_VM_OP_NORMALIZE_TWOS_COMPLEMENT, VALUE_VM_OP_PUSH_INPUT, VALUE_VM_OP_PUSH_LITERAL_I64,
    VALUE_VM_OP_REQUIRE_ALIGNMENT, VALUE_VM_OP_REQUIRE_RANGE_I64, VALUE_VM_OP_REQUIRE_SIGNED_BITS,
    VALUE_VM_OP_REQUIRE_UNSIGNED_BITS, VALUE_VM_OP_SUBTRACT_INPUT_FIELD,
    VALUE_VM_OP_TRUNCATE_LOW_BITS,
};

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ValueVmError {
    InvalidProgram(String),
    MissingInput {
        index: u8,
    },
    ConstraintViolation {
        value: i64,
        constraint: String,
        kind: ValueConstraintKind,
    },
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ValueConstraintKind {
    Range,
    Alignment,
}

impl std::fmt::Display for ValueVmError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::InvalidProgram(detail) => write!(f, "invalid value VM program: {detail}"),
            Self::MissingInput { index } => write!(f, "value VM input {index} is missing"),
            Self::ConstraintViolation {
                value, constraint, ..
            } => {
                write!(f, "value {value} violates {constraint}")
            }
        }
    }
}

impl std::error::Error for ValueVmError {}

fn read_i64(program: &[u8], pc: &mut usize, context: &str) -> Result<i64, ValueVmError> {
    let end = pc
        .checked_add(8)
        .filter(|end| *end <= program.len())
        .ok_or_else(|| ValueVmError::InvalidProgram(format!("{context} is truncated")))?;
    let value = i64::from_le_bytes(
        program[*pc..end]
            .try_into()
            .expect("checked scalar byte width"),
    );
    *pc = end;
    Ok(value)
}

fn read_bits(program: &[u8], pc: &mut usize) -> Result<u8, ValueVmError> {
    let bits = *program
        .get(*pc)
        .ok_or_else(|| ValueVmError::InvalidProgram("bit width is truncated".to_string()))?;
    *pc += 1;
    if !(1..=64).contains(&bits) {
        return Err(ValueVmError::InvalidProgram(format!(
            "bit width {bits} is outside 1..=64"
        )));
    }
    Ok(bits)
}

fn low_bits(value: i64, bits: u8) -> i64 {
    value & ((1_i64 << bits) - 1)
}

fn require_value(value: Option<i64>) -> Result<i64, ValueVmError> {
    value.ok_or_else(|| ValueVmError::InvalidProgram("constraint precedes its source".to_string()))
}

/// Execute one validated scalar program using already-evaluated scalar inputs.
pub fn execute_value_program(
    opcode_version: u16,
    program: &[u8],
    inputs: &[i64],
) -> Result<i64, ValueVmError> {
    let run = types::vm_work::ProgramRun::new("value", opcode_version, program);
    if opcode_version != VALUE_VM_OPCODE_VERSION_V1 {
        return Err(ValueVmError::InvalidProgram(format!(
            "unsupported opcode version {opcode_version}"
        )));
    }

    let mut pc = 0usize;
    let mut value = None;
    loop {
        let opcode = *program
            .get(pc)
            .ok_or_else(|| ValueVmError::InvalidProgram("truncated before END".to_string()))?;
        run.step(pc, opcode);
        pc += 1;
        match opcode {
            VALUE_VM_OP_PUSH_LITERAL_I64 => {
                if value.is_some() {
                    return Err(ValueVmError::InvalidProgram(
                        "program defines more than one source".to_string(),
                    ));
                }
                value = Some(read_i64(program, &mut pc, "literal")?);
            }
            VALUE_VM_OP_PUSH_INPUT => {
                if value.is_some() {
                    return Err(ValueVmError::InvalidProgram(
                        "program defines more than one source".to_string(),
                    ));
                }
                let index = *program.get(pc).ok_or_else(|| {
                    ValueVmError::InvalidProgram("input index is truncated".to_string())
                })?;
                pc += 1;
                value = Some(
                    *inputs
                        .get(index as usize)
                        .ok_or(ValueVmError::MissingInput { index })?,
                );
            }
            VALUE_VM_OP_NORMALIZE_TWOS_COMPLEMENT => {
                let bits = read_bits(program, &mut pc)?;
                let current = require_value(value)?;
                if bits < 64 {
                    let modulus = 1_i128 << bits;
                    let signed_max = (1_i128 << (bits - 1)) - 1;
                    let current_wide = i128::from(current);
                    if current_wide > signed_max && current_wide < modulus {
                        value = Some((current_wide - modulus) as i64);
                    }
                }
            }
            VALUE_VM_OP_REQUIRE_SIGNED_BITS => {
                let bits = read_bits(program, &mut pc)?;
                let current = require_value(value)?;
                let (min, max) = if bits == 64 {
                    (i128::from(i64::MIN), i128::from(i64::MAX))
                } else {
                    let magnitude = 1_i128 << (bits - 1);
                    (-magnitude, magnitude - 1)
                };
                if !(min..=max).contains(&i128::from(current)) {
                    return Err(ValueVmError::ConstraintViolation {
                        value: current,
                        kind: ValueConstraintKind::Range,
                        constraint: format!("signed {bits}-bit range"),
                    });
                }
            }
            VALUE_VM_OP_REQUIRE_UNSIGNED_BITS => {
                let bits = read_bits(program, &mut pc)?;
                let current = require_value(value)?;
                let max = if bits == 64 {
                    i128::from(i64::MAX)
                } else {
                    (1_i128 << bits) - 1
                };
                if !(0..=max).contains(&i128::from(current)) {
                    return Err(ValueVmError::ConstraintViolation {
                        value: current,
                        kind: ValueConstraintKind::Range,
                        constraint: format!("unsigned {bits}-bit range"),
                    });
                }
            }
            VALUE_VM_OP_REQUIRE_RANGE_I64 => {
                let current = require_value(value)?;
                let min = read_i64(program, &mut pc, "inclusive range minimum")?;
                let max = read_i64(program, &mut pc, "inclusive range maximum")?;
                if min > max {
                    return Err(ValueVmError::InvalidProgram(format!(
                        "inclusive range minimum {min} exceeds maximum {max}"
                    )));
                }
                if !(min..=max).contains(&current) {
                    return Err(ValueVmError::ConstraintViolation {
                        value: current,
                        kind: ValueConstraintKind::Range,
                        constraint: format!("inclusive range {min}..={max}"),
                    });
                }
            }
            VALUE_VM_OP_ENCODE_UPPER_BOUND_AS_ZERO => {
                let bits = read_bits(program, &mut pc)?;
                if bits > 62 {
                    return Err(ValueVmError::InvalidProgram(format!(
                        "packed-field width {bits} is outside 1..=62"
                    )));
                }
                let current = require_value(value)?;
                let upper = 1_i64 << bits;
                if !(1..=upper).contains(&current) {
                    return Err(ValueVmError::ConstraintViolation {
                        value: current,
                        kind: ValueConstraintKind::Range,
                        constraint: format!("packed {bits}-bit source range 1..={upper}"),
                    });
                }
                if current == upper {
                    value = Some(0);
                }
            }
            VALUE_VM_OP_TRUNCATE_LOW_BITS => {
                let current = require_value(value)?;
                let bits = read_bits(program, &mut pc)?;
                if bits > VALUE_VM_MAX_TRUNCATION_BITS {
                    return Err(ValueVmError::InvalidProgram(format!(
                        "truncation width {bits} is outside 1..={VALUE_VM_MAX_TRUNCATION_BITS}"
                    )));
                }
                value = Some(low_bits(current, bits));
            }
            VALUE_VM_OP_EXTRACT_BITS => {
                let current = require_value(value)?;
                let Some(&[lsb, bits]) = program.get(pc..pc + 2) else {
                    return Err(ValueVmError::InvalidProgram(
                        "bit extraction is truncated".to_string(),
                    ));
                };
                pc += 2;
                if bits == 0 || u16::from(lsb) + u16::from(bits) > 32 {
                    return Err(ValueVmError::InvalidProgram(
                        "bit extraction is outside the 32-bit scalar".to_string(),
                    ));
                }
                let field = ((current as u32) >> lsb) & (u32::MAX >> (32 - bits));
                value = Some(i64::from(field as i32));
            }
            VALUE_VM_OP_REQUIRE_ALIGNMENT => {
                let current = require_value(value)?;
                let exponent = *program.get(pc).ok_or_else(|| {
                    ValueVmError::InvalidProgram("alignment exponent is truncated".to_string())
                })?;
                pc += 1;
                if exponent > 31 {
                    return Err(ValueVmError::InvalidProgram(
                        "alignment exponent is outside 0..=31".to_string(),
                    ));
                }
                let alignment = 1_i64 << exponent;
                if current & (alignment - 1) != 0 {
                    return Err(ValueVmError::ConstraintViolation {
                        value: current,
                        kind: ValueConstraintKind::Alignment,
                        constraint: format!("{alignment}-byte alignment"),
                    });
                }
            }
            VALUE_VM_OP_SUBTRACT_INPUT_FIELD => {
                let current = require_value(value)?;
                let end = pc + ValueInputField::OPERAND_BYTES;
                let operands = program.get(pc..end).ok_or_else(|| {
                    ValueVmError::InvalidProgram(
                        "value VM input-field subtraction is truncated".to_string(),
                    )
                })?;
                let field = ValueInputField::decode(operands)
                    .map_err(|message| ValueVmError::InvalidProgram(message.to_string()))?;
                pc = end;
                let input = *inputs
                    .get(usize::from(field.input))
                    .ok_or(ValueVmError::MissingInput { index: field.input })?;
                let field_mask = (1_u32 << field.field_width) - 1;
                let offset =
                    (((input as u32) >> field.source_lsb) & field_mask) << field.destination_lsb;
                value = Some(low_bits(
                    current.wrapping_sub(i64::from(offset)),
                    field.wrap_width,
                ));
            }
            VALUE_VM_OP_END if value.is_none() => {
                return Err(ValueVmError::InvalidProgram(
                    "program ends without a source".to_string(),
                ));
            }
            VALUE_VM_OP_END if pc == program.len() => {
                return Ok(value.expect("checked value"));
            }
            VALUE_VM_OP_END => {
                return Err(ValueVmError::InvalidProgram(
                    "trailing bytes after END".to_string(),
                ));
            }
            _ => {
                return Err(ValueVmError::InvalidProgram(format!(
                    "unknown opcode 0x{opcode:02X} at pc={}",
                    pc - 1
                )));
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use package::{compile_value_program, ValueConstraint, ValueProgramSource};

    #[test]
    fn scalar_program_enforces_bounds_and_normalizes_twos_complement() {
        let unsigned = compile_value_program(
            ValueProgramSource::Input(0),
            &[ValueConstraint::UnsignedBits(8)],
        )
        .expect("compile unsigned program");
        assert_eq!(
            execute_value_program(VALUE_VM_OPCODE_VERSION_V1, &unsigned, &[255]),
            Ok(255)
        );
        assert!(matches!(
            execute_value_program(VALUE_VM_OPCODE_VERSION_V1, &unsigned, &[256]),
            Err(ValueVmError::ConstraintViolation { .. })
        ));

        let normalized = compile_value_program(
            ValueProgramSource::Input(0),
            &[
                ValueConstraint::NormalizeTwosComplement(32),
                ValueConstraint::SignedBits(32),
            ],
        )
        .expect("compile normalized program");
        assert_eq!(
            execute_value_program(VALUE_VM_OPCODE_VERSION_V1, &normalized, &[0xffff_ffff]),
            Ok(-1)
        );
    }

    #[test]
    fn low_bit_truncation_precedes_range_checks() {
        // The low byte must fit a three-bit unsigned field.
        let program = [0x02, 0, 0x09, 8, 0x05, 3, 0xff];
        for (input, expected) in [(0x100, 0), (0x107, 7), (-256, 0), (-249, 7)] {
            assert_eq!(
                execute_value_program(VALUE_VM_OPCODE_VERSION_V1, &program, &[input]),
                Ok(expected)
            );
        }
        for input in [8, 0x108, -248, -1] {
            assert!(matches!(
                execute_value_program(VALUE_VM_OPCODE_VERSION_V1, &program, &[input]),
                Err(ValueVmError::ConstraintViolation { .. })
            ));
        }
        for malformed in [
            &[0x02, 0, 0x09][..],
            &[0x02, 0, 0x09, 0, 0xff],
            &[0x02, 0, 0x09, 32, 0xff],
            &[0x09, 8, 0x02, 0, 0xff],
        ] {
            assert!(matches!(
                execute_value_program(VALUE_VM_OPCODE_VERSION_V1, malformed, &[0]),
                Err(ValueVmError::InvalidProgram(_))
            ));
        }
    }

    #[test]
    fn extraction_projects_bits_from_the_signed_scalar_pattern() {
        for (lsb, bits, input, expected) in [
            (5, 6, 0x6e0, 55),
            (31, 1, i64::from(i32::MIN), 1),
            (12, 8, -4096, 255),
            (0, 32, -1, -1),
        ] {
            let program = compile_value_program(
                ValueProgramSource::Input(0),
                &[ValueConstraint::ExtractBits { lsb, bits }],
            )
            .expect("compile bit extraction");
            assert_eq!(
                execute_value_program(VALUE_VM_OPCODE_VERSION_V1, &program, &[input]),
                Ok(expected)
            );
        }
        for (lsb, bits) in [(0, 0), (31, 2), (32, 1)] {
            let program = [
                VALUE_VM_OP_PUSH_INPUT,
                0,
                VALUE_VM_OP_EXTRACT_BITS,
                lsb,
                bits,
                VALUE_VM_OP_END,
            ];
            assert!(package::validate_value_program(VALUE_VM_OPCODE_VERSION_V1, &program).is_err());
            assert!(matches!(
                execute_value_program(VALUE_VM_OPCODE_VERSION_V1, &program, &[0]),
                Err(ValueVmError::InvalidProgram(_))
            ));
        }
    }

    #[test]
    fn alignment_checks_the_value_without_changing_it() {
        let program =
            compile_value_program(ValueProgramSource::Input(0), &[ValueConstraint::Aligned(4)])
                .expect("compile alignment constraint");
        for input in [-8, 0, 12] {
            assert_eq!(
                execute_value_program(VALUE_VM_OPCODE_VERSION_V1, &program, &[input]),
                Ok(input)
            );
        }
        for input in [-7, 3] {
            assert!(matches!(
                execute_value_program(VALUE_VM_OPCODE_VERSION_V1, &program, &[input]),
                Err(ValueVmError::ConstraintViolation { value, .. }) if value == input
            ));
        }
        for alignment in [0, 3] {
            assert!(compile_value_program(
                ValueProgramSource::Input(0),
                &[ValueConstraint::Aligned(alignment)],
            )
            .is_err());
        }
        let invalid = [
            VALUE_VM_OP_PUSH_INPUT,
            0,
            VALUE_VM_OP_REQUIRE_ALIGNMENT,
            32,
            VALUE_VM_OP_END,
        ];
        assert!(matches!(
            execute_value_program(VALUE_VM_OPCODE_VERSION_V1, &invalid, &[0]),
            Err(ValueVmError::InvalidProgram(_))
        ));
    }

    #[test]
    fn subtract_input_field_materializes_only_in_range_wrapped_offsets() {
        for (source_lsb, context) in [(0, 0x12), (16, 0x12_ff00)] {
            let program = compile_value_program(
                ValueProgramSource::Input(0),
                &[
                    ValueConstraint::UnsignedBits(24),
                    ValueConstraint::SubtractInputField(ValueInputField {
                        input: 1,
                        source_lsb,
                        field_width: 8,
                        destination_lsb: 16,
                        wrap_width: 24,
                    }),
                    ValueConstraint::UnsignedBits(16),
                ],
            )
            .unwrap();

            let execute = |input| {
                execute_value_program(VALUE_VM_OPCODE_VERSION_V1, &program, &[input, context])
            };
            assert_eq!(execute(0x12_0000), Ok(0));
            assert_eq!(execute(0x12_ffff), Ok(0xffff));
            for outside in [0x11_ffff, 0x13_0000, 0x112_0000] {
                assert!(matches!(
                    execute(outside),
                    Err(ValueVmError::ConstraintViolation { .. })
                ));
            }
            assert_eq!(
                execute_value_program(VALUE_VM_OPCODE_VERSION_V1, &program, &[0x12_3456]),
                Err(ValueVmError::MissingInput { index: 1 })
            );
        }

        let program = compile_value_program(
            ValueProgramSource::Input(0),
            &[
                ValueConstraint::UnsignedBits(16),
                ValueConstraint::SubtractInputField(ValueInputField {
                    input: 1,
                    source_lsb: 0,
                    field_width: 16,
                    destination_lsb: 0,
                    wrap_width: 16,
                }),
                ValueConstraint::UnsignedBits(8),
            ],
        )
        .unwrap();
        let execute =
            |input| execute_value_program(VALUE_VM_OPCODE_VERSION_V1, &program, &[input, 0xff80]);
        assert_eq!(execute(0x007f), Ok(0xff));
        assert!(matches!(
            execute(0x0080),
            Err(ValueVmError::ConstraintViolation { .. })
        ));
    }

    #[test]
    fn subtract_input_field_rejects_malformed_unvalidated_programs() {
        for program in [
            &[0x02, 0, 0x08, 1, 16, 8, 16][..],
            &[0x02, 0, 0x08, 1, 25, 8, 16, 24, 0xff],
            &[0x08, 1, 16, 8, 16, 24, 0x02, 0, 0xff],
        ] {
            assert!(matches!(
                execute_value_program(VALUE_VM_OPCODE_VERSION_V1, program, &[0, 0]),
                Err(ValueVmError::InvalidProgram(_))
            ));
        }
    }

    #[test]
    fn v1_packed_field_projection_maps_only_the_inclusive_upper_bound_to_zero() {
        let program = compile_value_program(
            ValueProgramSource::Input(0),
            &[ValueConstraint::EncodeUpperBoundAsZero(3)],
        )
        .expect("compile packed-field projection");
        for (input, expected) in [(1, 1), (7, 7), (8, 0)] {
            assert_eq!(
                execute_value_program(VALUE_VM_OPCODE_VERSION_V1, &program, &[input]),
                Ok(expected)
            );
        }
        for rejected in [0, 9] {
            assert!(matches!(
                execute_value_program(VALUE_VM_OPCODE_VERSION_V1, &program, &[rejected]),
                Err(ValueVmError::ConstraintViolation { .. })
            ));
        }
        assert!(matches!(
            execute_value_program(2, &program, &[8]),
            Err(ValueVmError::InvalidProgram(_))
        ));
    }
}
