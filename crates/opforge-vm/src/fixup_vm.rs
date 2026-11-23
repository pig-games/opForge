// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! CPU-neutral execution of runtime-position and deferred-value fixup VM v1 programs.

use package::{
    decode_fixup_program, EncodingEndian, FixupBase, FixupRange, FixupTransform, OpcpuCodecError,
    PortableRelocationKind, UnresolvedValuePolicy, FIXUP_VM_OPCODE_VERSION_V1,
};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PortableDeferredValue {
    Resolved(i64),
    Unresolved,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PortableFixupInput {
    pub value: PortableDeferredValue,
    pub target_reference: bool,
    pub relocation_target: Option<String>,
    /// Section-relative value for an absolute relocation field. Position-based
    /// projections always use the full numeric `value` instead.
    pub relocation_addend: Option<i64>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct PortableFixupContext {
    pub position: i64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PortableOutputFixupKind {
    Absolute,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PortableOutputFixup {
    pub offset: u32,
    pub width: u8,
    pub kind: PortableOutputFixupKind,
    pub endian: EncodingEndian,
    pub target: String,
    pub encoded_addend: u32,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PortableFixupResult {
    pub bytes: Vec<u8>,
    pub fixups: Vec<PortableOutputFixup>,
    pub deferred_inputs: Vec<u8>,
    /// Inputs consumed by decoded position projections, including deferred ones.
    pub position_inputs: Vec<u8>,
    /// Value fields emitted without a relocation or position projection.
    /// Callers distinguish absolute constants from symbolic addresses.
    pub unrepresented_absolute_inputs: Vec<u8>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum FixupVmError {
    Program(OpcpuCodecError),
    MissingInput {
        index: usize,
        len: usize,
    },
    UnresolvedInput {
        index: usize,
    },
    PositionOverflow {
        position: i64,
        adjustment: i32,
    },
    ProjectionOverflow {
        value: i64,
        base: i64,
    },
    AlignmentViolation {
        index: usize,
        value: i64,
        alignment: u32,
    },
    NoRangeMapping {
        index: usize,
        value: i64,
    },
    TransformOverflow {
        index: usize,
        value: i64,
        adjustment: i64,
    },
    ValueOutOfRange {
        index: usize,
        value: i64,
        min: i64,
        max: i64,
    },
    OutputOffsetOverflow,
}

impl std::fmt::Display for FixupVmError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Program(err) => write!(f, "{err}"),
            Self::MissingInput { index, len } => write!(
                f,
                "fixup input index {index} is out of range for {len} input(s)"
            ),
            Self::UnresolvedInput { index } => {
                write!(f, "fixup input {index} is unresolved")
            }
            Self::PositionOverflow {
                position,
                adjustment,
            } => write!(
                f,
                "fixup position {position} plus adjustment {adjustment} overflows"
            ),
            Self::ProjectionOverflow { value, base } => {
                write!(f, "fixup value {value} minus base {base} overflows")
            }
            Self::AlignmentViolation {
                index,
                value,
                alignment,
            } => write!(
                f,
                "fixup input {index} projected value {value} is not aligned to {alignment}"
            ),
            Self::NoRangeMapping { index, value } => write!(
                f,
                "fixup input {index} projected value {value} has no declared range mapping"
            ),
            Self::TransformOverflow {
                index,
                value,
                adjustment,
            } => write!(
                f,
                "fixup input {index} value {value} plus adjustment {adjustment} overflows"
            ),
            Self::ValueOutOfRange {
                index,
                value,
                min,
                max,
            } => write!(
                f,
                "fixup input {index} value {value} is outside {min}..={max}"
            ),
            Self::OutputOffsetOverflow => write!(f, "fixup output offset exceeds u32"),
        }
    }
}

impl std::error::Error for FixupVmError {}

fn range_bounds(width: u8, range: FixupRange) -> (i64, i64) {
    let bits = u32::from(width) * 8;
    match range {
        FixupRange::Signed => (-(1_i64 << (bits - 1)), (1_i64 << (bits - 1)) - 1),
        FixupRange::Unsigned => (0, ((1_u64 << bits) - 1) as i64),
        FixupRange::BitPattern => (-(1_i64 << (bits - 1)), ((1_u64 << bits) - 1) as i64),
    }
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

pub fn execute_fixup_program(
    program: &[u8],
    inputs: &[PortableFixupInput],
    context: PortableFixupContext,
) -> Result<PortableFixupResult, FixupVmError> {
    let run = types::vm_work::ProgramRun::new("fixup.steps", FIXUP_VM_OPCODE_VERSION_V1, program);
    let steps =
        decode_fixup_program(FIXUP_VM_OPCODE_VERSION_V1, program).map_err(FixupVmError::Program)?;
    let mut bytes = Vec::new();
    let mut fixups = Vec::new();
    let mut deferred_inputs = Vec::new();
    let mut position_inputs = Vec::new();
    let mut unrepresented_absolute_inputs = Vec::new();

    for (ordinal, step) in steps.into_iter().enumerate() {
        // Decoded-step positions are ordinals; each fixup encoding step is PROJECT (0x01).
        run.step(ordinal, if step.transform.is_some() { 0x02 } else { 0x01 });
        let input = inputs
            .get(step.input as usize)
            .ok_or(FixupVmError::MissingInput {
                index: step.input as usize,
                len: inputs.len(),
            })?;
        let unresolved = matches!(input.value, PortableDeferredValue::Unresolved);
        let mut value = match input.value {
            PortableDeferredValue::Resolved(value) => value,
            PortableDeferredValue::Unresolved => match step.unresolved {
                UnresolvedValuePolicy::Reject => {
                    return Err(FixupVmError::UnresolvedInput {
                        index: step.input as usize,
                    })
                }
                UnresolvedValuePolicy::Placeholder(value) => {
                    if !deferred_inputs.contains(&step.input) {
                        deferred_inputs.push(step.input);
                    }
                    i64::from(value)
                }
            },
        };
        if !unresolved
            && step.base == FixupBase::Value
            && step.relocation == PortableRelocationKind::Absolute
        {
            if let Some(addend) = input.relocation_addend {
                value = addend;
            }
        }
        let should_project = match step.base {
            FixupBase::Value => false,
            FixupBase::Position {
                target_references_only,
                ..
            } => !target_references_only || input.target_reference,
        };
        if should_project && !position_inputs.contains(&step.input) {
            position_inputs.push(step.input);
        }
        if should_project && !matches!(input.value, PortableDeferredValue::Unresolved) {
            let FixupBase::Position { adjustment, .. } = step.base else {
                unreachable!("projection requires a position base")
            };
            let base = context.position.checked_add(i64::from(adjustment)).ok_or(
                FixupVmError::PositionOverflow {
                    position: context.position,
                    adjustment,
                },
            )?;
            value = value
                .checked_sub(base)
                .ok_or(FixupVmError::ProjectionOverflow { value, base })?;
        }
        if !unresolved {
            if let Some(transform) = &step.transform {
                value = apply_transform(step.input as usize, value, transform)?;
            }
        }
        let (min, max) = range_bounds(step.width, step.range);
        if value < min || value > max {
            return Err(FixupVmError::ValueOutOfRange {
                index: step.input as usize,
                value,
                min,
                max,
            });
        }
        let offset = u32::try_from(bytes.len()).map_err(|_| FixupVmError::OutputOffsetOverflow)?;
        emit(&mut bytes, value as u32, step.width, step.endian);
        if step.relocation == PortableRelocationKind::Absolute {
            if let Some(target) = input.relocation_target.as_ref() {
                fixups.push(PortableOutputFixup {
                    offset,
                    width: step.width,
                    kind: PortableOutputFixupKind::Absolute,
                    endian: step.endian,
                    target: target.clone(),
                    encoded_addend: value as u32,
                });
            }
        }
        if !should_project
            && (step.relocation == PortableRelocationKind::None
                || input.relocation_target.is_none())
            && !unrepresented_absolute_inputs.contains(&step.input)
        {
            unrepresented_absolute_inputs.push(step.input);
        }
    }

    Ok(PortableFixupResult {
        bytes,
        fixups,
        deferred_inputs,
        position_inputs,
        unrepresented_absolute_inputs,
    })
}

fn apply_transform(
    index: usize,
    value: i64,
    transform: &FixupTransform,
) -> Result<i64, FixupVmError> {
    let alignment = match transform {
        FixupTransform::Identity => return Ok(value),
        FixupTransform::AlignedBitOr { alignment, .. }
        | FixupTransform::RangeMap { alignment, .. } => *alignment,
    };
    if value.rem_euclid(i64::from(alignment)) != 0 {
        return Err(FixupVmError::AlignmentViolation {
            index,
            value,
            alignment,
        });
    }
    match transform {
        FixupTransform::Identity => Ok(value),
        FixupTransform::AlignedBitOr { mask, .. } => Ok(value | i64::from(*mask)),
        FixupTransform::RangeMap { mappings, .. } => {
            let mapping = mappings
                .iter()
                .find(|mapping| (mapping.min..=mapping.max).contains(&value))
                .ok_or(FixupVmError::NoRangeMapping { index, value })?;
            value
                .checked_add(mapping.adjustment)
                .ok_or(FixupVmError::TransformOverflow {
                    index,
                    value,
                    adjustment: mapping.adjustment,
                })
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use package::{compile_fixup_program, FixupEncodingStep};

    #[test]
    fn position_inputs_follow_decoded_projection_and_include_deferred_targets() {
        let step = FixupEncodingStep {
            input: 0,
            width: 2,
            endian: EncodingEndian::Big,
            base: FixupBase::Position {
                adjustment: 2,
                target_references_only: true,
            },
            range: FixupRange::Signed,
            unresolved: UnresolvedValuePolicy::Placeholder(0),
            relocation: PortableRelocationKind::None,
            transform: None,
        };
        let program = compile_fixup_program(&[step.clone(), step]).unwrap();
        for (target_reference, value, expected) in [
            (false, PortableDeferredValue::Resolved(4), vec![]),
            (true, PortableDeferredValue::Resolved(4), vec![0]),
            (true, PortableDeferredValue::Unresolved, vec![0]),
        ] {
            let result = execute_fixup_program(
                &program,
                &[PortableFixupInput {
                    value,
                    target_reference,
                    relocation_target: None,
                    relocation_addend: None,
                }],
                PortableFixupContext { position: 0 },
            )
            .unwrap();
            assert_eq!(result.position_inputs, expected);
        }
    }

    #[test]
    fn full_target_and_section_addend_are_distinct_for_the_same_input() {
        let absolute = FixupEncodingStep {
            input: 0,
            width: 4,
            endian: EncodingEndian::Big,
            base: FixupBase::Value,
            range: FixupRange::Unsigned,
            unresolved: UnresolvedValuePolicy::Reject,
            relocation: PortableRelocationKind::Absolute,
            transform: None,
        };
        let relative = FixupEncodingStep {
            width: 2,
            base: FixupBase::Position {
                adjustment: 2,
                target_references_only: true,
            },
            range: FixupRange::Signed,
            relocation: PortableRelocationKind::None,
            ..absolute.clone()
        };
        let program = compile_fixup_program(&[absolute, relative]).unwrap();
        let input = PortableFixupInput {
            value: PortableDeferredValue::Resolved(0x200a),
            target_reference: true,
            relocation_target: Some("data".into()),
            relocation_addend: Some(10),
        };
        let result = execute_fixup_program(
            &program,
            &[input],
            PortableFixupContext { position: 0x2000 },
        )
        .unwrap();
        assert_eq!(result.bytes, [0, 0, 0, 10, 0, 8]);
        assert_eq!(result.position_inputs, [0]);
        assert_eq!(
            result.fixups,
            [PortableOutputFixup {
                offset: 0,
                width: 4,
                kind: PortableOutputFixupKind::Absolute,
                endian: EncodingEndian::Big,
                target: "data".into(),
                encoded_addend: 10,
            }]
        );
    }
}

#[cfg(test)]
mod mixed_projection_tests {
    use super::*;
    use package::{compile_fixup_program, FixupEncodingStep, FIXUP_VM_OPCODE_VERSION_V1};

    #[test]
    fn mixed_fixup_v1_steps_preserve_cursor_output_and_field_provenance_in_both_orders() {
        let relative = FixupEncodingStep {
            input: 0,
            width: 2,
            endian: EncodingEndian::Big,
            base: FixupBase::Position {
                adjustment: 2,
                target_references_only: true,
            },
            range: FixupRange::Signed,
            unresolved: UnresolvedValuePolicy::Reject,
            relocation: PortableRelocationKind::None,
            transform: None,
        };
        let absolute = FixupEncodingStep {
            base: FixupBase::Value,
            transform: Some(FixupTransform::Identity),
            ..relative.clone()
        };
        for (steps, expected) in [
            ([relative.clone(), absolute.clone()], [0, 6, 0x10, 8]),
            ([absolute, relative], [0x10, 8, 0, 6]),
        ] {
            let bytes = compile_fixup_program(&steps).unwrap();
            assert_eq!(
                decode_fixup_program(FIXUP_VM_OPCODE_VERSION_V1, &bytes).unwrap(),
                steps
            );
            for target in [None, Some("code".to_string())] {
                let result = execute_fixup_program(
                    &bytes,
                    &[PortableFixupInput {
                        value: PortableDeferredValue::Resolved(0x1008),
                        target_reference: true,
                        relocation_target: target,
                        relocation_addend: None,
                    }],
                    PortableFixupContext { position: 0x1000 },
                )
                .unwrap();
                assert_eq!(result.bytes, expected);
                assert_eq!(result.position_inputs, [0]);
                assert_eq!(result.unrepresented_absolute_inputs, [0]);
                assert!(result.fixups.is_empty());
            }
        }
    }
}
