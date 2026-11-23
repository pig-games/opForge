// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! CPU-neutral execution of fixed-field and scalar encoding VM v1 programs.

use package::{
    decode_encoding_program, EncodingEndian, EncodingStep, OpcpuCodecError, ENCODING_VM_OP_FIELDS,
    ENCODING_VM_OP_INPUT_FIELDS, ENCODING_VM_OP_INTEGER_TO_IEEE754, ENCODING_VM_OP_LITERAL,
    ENCODING_VM_OP_SCALAR, ENCODING_VM_OP_TRUNCATED_SCALAR,
};

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum EncodingVmError {
    Program(OpcpuCodecError),
    MissingInput {
        index: usize,
        len: usize,
    },
    ValueOutOfRange {
        index: usize,
        value: i64,
        min: i64,
        max: i64,
    },
}

impl std::fmt::Display for EncodingVmError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Program(err) => write!(f, "{err}"),
            Self::MissingInput { index, len } => write!(
                f,
                "encoding input index {index} is out of range for {len} input(s)"
            ),
            Self::ValueOutOfRange {
                index,
                value,
                min,
                max,
            } => {
                if *min >= 0 {
                    write!(
                        f,
                        "encoding input {index} value {value} is out of range ({min}-{max})"
                    )
                } else {
                    write!(
                        f,
                        "encoding input {index} value {value} is outside {min}..={max}"
                    )
                }
            }
        }
    }
}

impl std::error::Error for EncodingVmError {}

fn input(inputs: &[i64], index: u8, min: i64, max: i64) -> Result<i64, EncodingVmError> {
    let value = *inputs
        .get(index as usize)
        .ok_or(EncodingVmError::MissingInput {
            index: index as usize,
            len: inputs.len(),
        })?;
    if value < min || value > max {
        return Err(EncodingVmError::ValueOutOfRange {
            index: index as usize,
            value,
            min,
            max,
        });
    }
    Ok(value)
}

fn emit(out: &mut Vec<u8>, value: u32, width: u8, endian: EncodingEndian) {
    let bytes = match endian {
        EncodingEndian::Big => value.to_be_bytes(),
        EncodingEndian::Little => value.to_le_bytes(),
    };
    match endian {
        EncodingEndian::Big => out.extend_from_slice(&bytes[4 - width as usize..]),
        EncodingEndian::Little => out.extend_from_slice(&bytes[..width as usize]),
    }
}

fn emit_ieee754(out: &mut Vec<u8>, value: u64, width: u8, endian: EncodingEndian) {
    let bytes = match endian {
        EncodingEndian::Big => value.to_be_bytes(),
        EncodingEndian::Little => value.to_le_bytes(),
    };
    match endian {
        EncodingEndian::Big => out.extend_from_slice(&bytes[8 - width as usize..]),
        EncodingEndian::Little => out.extend_from_slice(&bytes[..width as usize]),
    }
}

pub fn execute_encoding_program(
    opcode_version: u16,
    program: &[u8],
    inputs: &[i64],
) -> Result<Vec<u8>, EncodingVmError> {
    let run = types::vm_work::ProgramRun::new("encoding.steps", opcode_version, program);
    let steps =
        decode_encoding_program(opcode_version, program).map_err(EncodingVmError::Program)?;
    let mut out = Vec::new();
    for (ordinal, step) in steps.into_iter().enumerate() {
        // Decoded-step positions are ordinals; opcodes retain the encoding bytecode mapping.
        let opcode = match &step {
            EncodingStep::Literal { .. } => ENCODING_VM_OP_LITERAL,
            EncodingStep::Scalar { .. } => ENCODING_VM_OP_SCALAR,
            EncodingStep::TruncatedScalar { .. } => ENCODING_VM_OP_TRUNCATED_SCALAR,
            EncodingStep::Fields { .. } => ENCODING_VM_OP_FIELDS,
            EncodingStep::InputFields { .. } => ENCODING_VM_OP_INPUT_FIELDS,
            EncodingStep::IntegerToIeee754 { .. } => ENCODING_VM_OP_INTEGER_TO_IEEE754,
        };
        run.step(ordinal, opcode);
        match step {
            EncodingStep::Literal {
                value,
                width,
                endian,
            } => emit(&mut out, value, width, endian),
            EncodingStep::Scalar {
                input: index,
                width,
                endian,
                min,
                max,
            } => emit(
                &mut out,
                input(inputs, index, min, max)? as u32,
                width,
                endian,
            ),
            EncodingStep::TruncatedScalar {
                input: index,
                width,
                endian,
            } => emit(
                &mut out,
                input(inputs, index, i64::MIN, i64::MAX)? as u32,
                width,
                endian,
            ),
            EncodingStep::Fields {
                base,
                width,
                endian,
                fields,
            } => {
                let mut value = base;
                for field in fields {
                    let mask = ((1_u64 << field.bits) - 1) as u32;
                    let shifted_mask = mask << field.shift;
                    value = (value & !shifted_mask)
                        | (((input(inputs, field.input, field.min, field.max)? as u32) & mask)
                            << field.shift);
                }
                emit(&mut out, value, width, endian);
            }
            EncodingStep::InputFields {
                base_input,
                width,
                endian,
                fields,
            } => {
                let max = match width {
                    1 => 0xff,
                    2 => 0xffff,
                    3 => 0xff_ffff,
                    4 => u32::MAX as i64,
                    _ => unreachable!("validated encoding width"),
                };
                let mut value = input(inputs, base_input, 0, max)? as u32;
                for field in fields {
                    let mask = ((1_u64 << field.bits) - 1) as u32;
                    let shifted_mask = mask << field.shift;
                    value = (value & !shifted_mask)
                        | (((input(inputs, field.input, field.min, field.max)? as u32) & mask)
                            << field.shift);
                }
                emit(&mut out, value, width, endian);
            }
            EncodingStep::IntegerToIeee754 {
                input: index,
                width,
                endian,
            } => {
                let value = input(inputs, index, i64::MIN, i64::MAX)?;
                let bits = match width {
                    4 => u64::from((value as f32).to_bits()),
                    8 => (value as f64).to_bits(),
                    _ => unreachable!("validated IEEE-754 width"),
                };
                emit_ieee754(&mut out, bits, width, endian);
            }
        }
    }
    Ok(out)
}

#[cfg(test)]
mod zero_output_tests {
    use super::*;
    #[test]
    fn explicit_zero_output_does_not_require_or_consume_scalar_inputs() {
        let program = package::compile_encoding_program(&[]).unwrap();
        for inputs in [&[][..], &[123, -1][..]] {
            assert_eq!(
                execute_encoding_program(package::ENCODING_VM_OPCODE_VERSION_V1, &program, inputs)
                    .unwrap(),
                Vec::<u8>::new()
            );
        }
        assert!(
            execute_encoding_program(package::ENCODING_VM_OPCODE_VERSION_V1, &[], &[]).is_err()
        );
    }
}

#[cfg(test)]
mod truncated_scalar_tests {
    use super::*;
    use package::{compile_encoding_program, ENCODING_VM_OPCODE_VERSION_V1};

    #[test]
    fn low_bits_preserve_negative_wide_and_i64_inputs_in_both_byte_orders() {
        for width in [1, 2, 3, 4] {
            for endian in [EncodingEndian::Big, EncodingEndian::Little] {
                let program = compile_encoding_program(&[EncodingStep::TruncatedScalar {
                    input: 0,
                    width,
                    endian,
                }])
                .unwrap();
                for value in [
                    i64::MIN,
                    -65537,
                    -1,
                    0,
                    255,
                    256,
                    65535,
                    65536,
                    0x123456789,
                    i64::MAX,
                ] {
                    let full = match endian {
                        EncodingEndian::Big => value.to_be_bytes(),
                        EncodingEndian::Little => value.to_le_bytes(),
                    };
                    let expected = match endian {
                        EncodingEndian::Big => &full[8 - width as usize..],
                        EncodingEndian::Little => &full[..width as usize],
                    };
                    assert_eq!(
                        execute_encoding_program(ENCODING_VM_OPCODE_VERSION_V1, &program, &[value])
                            .unwrap(),
                        expected
                    );
                }
            }
        }
    }

    #[test]
    fn truncation_keeps_input_bounds_and_checked_scalar_ranges() {
        let program = compile_encoding_program(&[EncodingStep::TruncatedScalar {
            input: 1,
            width: 2,
            endian: EncodingEndian::Little,
        }])
        .unwrap();
        assert!(matches!(
            execute_encoding_program(ENCODING_VM_OPCODE_VERSION_V1, &program, &[1]),
            Err(EncodingVmError::MissingInput { index: 1, len: 1 })
        ));
        let checked = compile_encoding_program(&[EncodingStep::Scalar {
            input: 0,
            width: 2,
            endian: EncodingEndian::Little,
            min: 0,
            max: 65535,
        }])
        .unwrap();
        for value in [-1, 65536] {
            assert!(matches!(
                execute_encoding_program(ENCODING_VM_OPCODE_VERSION_V1, &checked, &[value]),
                Err(EncodingVmError::ValueOutOfRange { .. })
            ));
        }
    }
}
