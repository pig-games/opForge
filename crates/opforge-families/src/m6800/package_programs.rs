// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Package compilation adapter for Motorola 6800-family scalar, structured
//! register-pair, and deferred relative-value semantics.

use crate::m6809::M6809CpuHandler;
use package::SemanticProgramKind;
use package::{
    compile_encoding_program, compile_fixup_program, compile_operand_record_program,
    compile_structured_encoding_program, compile_value_program, EncodingEndian, EncodingFieldSpec,
    EncodingStep, FixupBase, FixupEncodingStep, FixupRange, OpcpuCodecError, OperandRecordProgram,
    OperandRecordProgramDescriptor, PortableRelocationKind, SemanticProgramDescriptor,
    StructuredEncodingStep, UnresolvedValuePolicy, ValueConstraint, ValueProgramDescriptor,
    ValueProgramSource, OPERAND_RECORD_VM_VERSION_V1, VALUE_VM_OPCODE_VERSION_V1,
};
use package::{
    compile_fixed_semantic_program, ModeSelectorDescriptor, VmProgramDescriptor,
    MODE_SELECTOR_PLAN_DEFAULT_SCALAR_EXPR0, MODE_SELECTOR_PLAN_IMMEDIATE_PREFIX,
    MODE_SELECTOR_PLAN_INDIRECT_VALUE_PREFIX, MODE_SELECTOR_PLAN_INPUT_SEPARATOR,
    MODE_SELECTOR_PLAN_SCALAR_EXPR_PREFIX, MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX,
    MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX, MODE_SELECTOR_PLAN_SIGNED_SCALAR_PREFIX,
    SEMANTIC_VM_OP_EMIT_OPERAND, SEMANTIC_VM_OP_END,
};
use types::hierarchy::ScopedOwner;

use super::{AddressMode, FAMILY_INSTRUCTION_TABLE, PREFIXED_FAMILY_INSTRUCTION_TABLE};

pub(crate) fn family_table_rows() -> impl Iterator<Item = (&'static str, AddressMode, &'static [u8])>
{
    FAMILY_INSTRUCTION_TABLE
        .iter()
        .map(|entry| {
            (
                entry.mnemonic,
                entry.mode,
                std::slice::from_ref(&entry.opcode),
            )
        })
        .chain(
            PREFIXED_FAMILY_INSTRUCTION_TABLE
                .iter()
                .map(|entry| (entry.mnemonic, entry.mode, entry.opcode_bytes)),
        )
}

pub(crate) fn instruction_programs<'a>(
    owner: ScopedOwner,
    entries: impl Iterator<Item = (&'a str, AddressMode, &'a [u8])>,
) -> Vec<VmProgramDescriptor> {
    entries
        .map(|(mnemonic, mode, opcode)| {
            let mut program = compile_fixed_semantic_program(opcode);
            if mode != AddressMode::Inherent {
                program.pop();
                program.extend([SEMANTIC_VM_OP_EMIT_OPERAND, 0, SEMANTIC_VM_OP_END]);
            }
            VmProgramDescriptor {
                owner: owner.clone(),
                mnemonic: mnemonic.into(),
                mode_key: format!("{mode:?}"),
                program,
            }
        })
        .collect()
}

pub(crate) fn mode_selectors<'a>(
    owner: ScopedOwner,
    entries: impl Iterator<Item = (&'a str, AddressMode, &'a [u8])>,
) -> Vec<ModeSelectorDescriptor> {
    let mut selectors = Vec::new();
    for (mnemonic, mode, _) in entries {
        let selector = |shape_key: &str, operand_plan, width_rank| ModeSelectorDescriptor {
            owner: owner.clone(),
            mnemonic: mnemonic.into(),
            mode_key: format!("{mode:?}"),
            shape_key: shape_key.into(),
            operand_plan,
            priority: 0,
            unstable_widen: false,
            width_rank,
        };
        let (shape_key, operand_plan) = match mode {
            AddressMode::Inherent => ("implied", "none".into()),
            AddressMode::Immediate8 | AddressMode::Immediate16 => {
                let encoding = if mode == AddressMode::Immediate8 {
                    ENCODING_UNSIGNED_BYTE
                } else {
                    ENCODING_UNSIGNED_WORD
                };
                ("immediate", format!("{MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX}{encoding}{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}{MODE_SELECTOR_PLAN_IMMEDIATE_PREFIX}0"))
            }
            AddressMode::Relative8 | AddressMode::Relative16 => {
                let fixup = if mode == AddressMode::Relative8 {
                    FIXUP_RELATIVE_BYTE
                } else {
                    FIXUP_RELATIVE_WORD
                };
                ("direct", format!("{MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX}match:_@{MODE_SELECTOR_PLAN_SCALAR_EXPR_PREFIX}0;encode:{ENCODING_NONE}@literal:0;fixup:{fixup}@expr0"))
            }
            AddressMode::Indexed => {
                let grouped = format!("{MODE_SELECTOR_PLAN_INDIRECT_VALUE_PREFIX}0");
                for name in super::module::INDEX_REGISTERS {
                    for offset in ["A", "B", "D"] {
                        let postbyte = M6809CpuHandler::indexed_register_postbyte(offset, name)
                            .expect("accumulator indexed postbyte");
                        selectors.push(selector(
                            "register_register",
                            format!("{MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX}{ENCODING_UNSIGNED_BYTE}@literal:{postbyte},named_register0={offset},named_register1={name}"),
                            0,
                        ));
                    }
                    let index = super::module::index_register_code(name).expect("indexed base");
                    for mode in super::IndexedAutoMode::ALL {
                        let update = mode.update_code();
                        let postbyte = mode.postbyte(index);
                        selectors.push(selector(
                            "direct_direct",
                            format!("{MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX}{ENCODING_UNSIGNED_BYTE}{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}literal:{postbyte},bare_register_update1={name}.{update},{MODE_SELECTOR_PLAN_DEFAULT_SCALAR_EXPR0}"),
                            0,
                        ));
                    }
                    for (rank, encoding) in INDEX_ENCODINGS.into_iter().enumerate() {
                        for displacement in
                            [MODE_SELECTOR_PLAN_DEFAULT_SCALAR_EXPR0, grouped.as_str()]
                        {
                            selectors.push(selector(
                                "direct_register",
                                format!("{MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX}{encoding}{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}named_register1={name},literal:{index},{MODE_SELECTOR_PLAN_SIGNED_SCALAR_PREFIX}{displacement}"),
                                rank as u8,
                            ));
                        }
                    }
                }
                for (rank, encoding) in PC_INDEX_ENCODINGS.into_iter().enumerate() {
                    for displacement in [MODE_SELECTOR_PLAN_DEFAULT_SCALAR_EXPR0, grouped.as_str()]
                    {
                        selectors.push(selector(
                            "direct_register",
                            format!("{MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX}{encoding}@named_register1=PC,literal:0,{MODE_SELECTOR_PLAN_SIGNED_SCALAR_PREFIX}{displacement}"),
                            rank as u8,
                        ));
                    }
                }
                selectors.extend(indirect_index_selectors(&selector));
                continue;
            }
            AddressMode::RegisterList => {
                let mappings = super::module::FAMILY_REGISTER_IDS
                    .iter()
                    .filter_map(|name| {
                        super::module::register_list_bit(mnemonic, name)
                            .map(|mask| format!("{name}={mask}"))
                    })
                    .collect::<Vec<_>>()
                    .join("+");
                ("direct", format!(
                    "{MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX}{ENCODING_UNSIGNED_BYTE}{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}register_list_mask.{mappings}"
                ))
            }
            AddressMode::RegisterPair => {
                for class in [8, 16] {
                    selectors.push(selector("register_register", format!(
                        "{MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX}{ENCODING_TRANSFER_PAIR}{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}reg0.class{class},reg1.class{class}"
                    ), 0));
                }
                continue;
            }
            _ => continue,
        };
        selectors.push(selector(shape_key, operand_plan, 0));
    }
    selectors
}

fn indirect_index_selectors(
    selector: &impl Fn(&str, String, u8) -> ModeSelectorDescriptor,
) -> Vec<ModeSelectorDescriptor> {
    const ARITY: &str = "xp1:0/b/a2";
    const OFFSET: &str = "xp1:0/b/t0";
    let mut rows = vec![selector(
        "direct",
        format!("semv.inputs.v1:{ENCODING_INDEXED_INDIRECT_ABSOLUTE}@bracket_value0"),
        0,
    )];

    for name in super::module::INDEX_REGISTERS {
        let base = format!("xp1:0/b/t1/n{name}");
        let index = super::module::index_register_code(name).expect("indexed base");
        for offset in ["A", "B", "D"] {
            let postbyte = M6809CpuHandler::indexed_register_postbyte_indirect(offset, name)
                .expect("indirect accumulator indexed postbyte");
            rows.push(selector(
                "direct",
                format!("semv.inputs.v1:{ENCODING_UNSIGNED_BYTE}@literal:{postbyte},{ARITY},{base},{OFFSET}/n{offset}"),
                0,
            ));
        }
        let zero = M6809CpuHandler::INDIRECT_BASE_POSTBYTES[0] | (index << 5);
        rows.push(selector(
            "direct",
            format!("semv.inputs.v1:{ENCODING_UNSIGNED_BYTE}@literal:{zero},{ARITY},{base},{MODE_SELECTOR_PLAN_SIGNED_SCALAR_PREFIX}value_program:{VALUE_ZERO}:{OFFSET}/w16"),
            0,
        ));
        for (rank, encoding) in INDIRECT_INDEX_ENCODINGS.into_iter().enumerate() {
            let bits = (rank + 1) * 8;
            rows.push(selector(
                "direct",
                format!("semv.inputs.v1:{encoding}@{ARITY},{base},literal:{index},{MODE_SELECTOR_PLAN_SIGNED_SCALAR_PREFIX}{OFFSET}/w{bits}"),
                (rank + 1) as u8,
            ));
        }
    }

    for (rank, encoding) in INDIRECT_PC_ENCODINGS.into_iter().enumerate() {
        let bits = (rank + 1) * 8;
        rows.push(selector(
            "direct",
            format!("semv.inputs.v1:{encoding}@{ARITY},xp1:0/b/t1/nPC,literal:0,{MODE_SELECTOR_PLAN_SIGNED_SCALAR_PREFIX}{OFFSET}/w{bits}"),
            rank as u8,
        ));
    }
    rows
}

pub const VALUE_UNSIGNED_BYTE: &str = "scalar.u8";
pub const VALUE_UNSIGNED_WORD: &str = "scalar.u16";
pub const VALUE_SIGNED_BYTE: &str = "scalar.i8";
pub const VALUE_SIGNED_WORD: &str = "scalar.i16";
const VALUE_ZERO: &str = "scalar.zero";
pub const RECORD_REGISTER: &str = "operand.register";
pub const RECORD_PAIR: &str = "operand.register-pair";
pub const RECORD_ABSOLUTE_WORD: &str = "operand.absolute-word";
pub const RECORD_IMMEDIATE: &str = "operand.immediate";
const ENCODING_NONE: &str = "enc.none";
pub const ENCODING_UNSIGNED_BYTE: &str = "enc.u8";
pub const ENCODING_UNSIGNED_WORD: &str = "enc.u16be";
const ENCODING_INDEXED_FIVE: &str = "enc.indexed-five";
const ENCODING_INDEXED_BYTE: &str = "enc.indexed-byte";
const ENCODING_INDEXED_WORD: &str = "enc.indexed-word";
const INDEX_ENCODINGS: [&str; 3] = [
    ENCODING_INDEXED_FIVE,
    ENCODING_INDEXED_BYTE,
    ENCODING_INDEXED_WORD,
];
const PC_INDEX_ENCODINGS: [&str; 2] = ["enc.indexed-pc-byte", "enc.indexed-pc-word"];
const INDIRECT_INDEX_ENCODINGS: [&str; 2] =
    ["enc.indexed-indirect-byte", "enc.indexed-indirect-word"];
const INDIRECT_PC_ENCODINGS: [&str; 2] = [
    "enc.indexed-indirect-pc-byte",
    "enc.indexed-indirect-pc-word",
];
const ENCODING_INDEXED_INDIRECT_ABSOLUTE: &str = "enc.indexed-indirect-absolute";
const ENCODING_TRANSFER_PAIR: &str = "enc.transfer-pair";
pub const ENCODING_REGISTER_PAIR: &str = "enc.register-pair";
pub const FIXUP_RELATIVE_BYTE: &str = "fix.rel8";
pub const FIXUP_RELATIVE_WORD: &str = "fix.rel16";

/// Compile a family register spelling to the opaque class/index used by the
/// portable record and structured-pair programs.
pub fn compile_register_input(register: &str) -> Option<(u16, u16)> {
    super::module::register_code(register).map(|index| (0, u16::from(index)))
}

fn value(id: &str, constraint: ValueConstraint) -> Result<ValueProgramDescriptor, OpcpuCodecError> {
    Ok(ValueProgramDescriptor {
        owner: ScopedOwner::Family("motorola6800".to_string()),
        id: id.to_string(),
        opcode_version: VALUE_VM_OPCODE_VERSION_V1,
        program: compile_value_program(ValueProgramSource::Input(0), &[constraint])?,
    })
}

pub fn value_programs() -> Result<Vec<ValueProgramDescriptor>, OpcpuCodecError> {
    Ok(vec![
        value(VALUE_UNSIGNED_BYTE, ValueConstraint::UnsignedBits(8))?,
        value(VALUE_UNSIGNED_WORD, ValueConstraint::UnsignedBits(16))?,
        value(VALUE_SIGNED_BYTE, ValueConstraint::SignedBits(8))?,
        value(VALUE_SIGNED_WORD, ValueConstraint::SignedBits(16))?,
        value(
            VALUE_ZERO,
            ValueConstraint::InclusiveRange { min: 0, max: 0 },
        )?,
    ])
}

fn record(
    id: &str,
    program: OperandRecordProgram,
) -> Result<OperandRecordProgramDescriptor, OpcpuCodecError> {
    Ok(OperandRecordProgramDescriptor {
        owner: ScopedOwner::Family("motorola6800".to_string()),
        id: id.to_string(),
        schema_version: OPERAND_RECORD_VM_VERSION_V1,
        program: compile_operand_record_program(program)?,
    })
}

pub fn operand_record_programs() -> Result<Vec<OperandRecordProgramDescriptor>, OpcpuCodecError> {
    Ok(vec![
        record(
            RECORD_REGISTER,
            OperandRecordProgram::Register { register_input: 0 },
        )?,
        record(
            RECORD_PAIR,
            OperandRecordProgram::RegisterPair {
                left_register_input: 0,
                right_register_input: 1,
                indirect: false,
            },
        )?,
        record(
            RECORD_ABSOLUTE_WORD,
            OperandRecordProgram::Absolute {
                value_input: 0,
                width_bits: 16,
            },
        )?,
        record(
            RECORD_IMMEDIATE,
            OperandRecordProgram::Immediate { value_input: 0 },
        )?,
    ])
}

pub fn semantic_programs() -> Result<Vec<SemanticProgramDescriptor>, OpcpuCodecError> {
    let owner = ScopedOwner::Family("motorola6800".to_string());
    let scalar = |id: &str, width: u8, max: i64| -> Result<_, OpcpuCodecError> {
        Ok(SemanticProgramDescriptor {
            owner: owner.clone(),
            id: id.to_string(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[EncodingStep::Scalar {
                input: 0,
                width,
                endian: EncodingEndian::Big,
                min: 0,
                max,
            }])?,
        })
    };
    let indexed_fields = |id: &str,
                          postbyte: u8,
                          width,
                          index_input,
                          displacement_input|
     -> Result<_, OpcpuCodecError> {
        let bound = 1_i64 << (width * 8 - 1);
        Ok(SemanticProgramDescriptor {
            owner: owner.clone(),
            id: id.to_string(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[
                EncodingStep::Fields {
                    base: u32::from(postbyte),
                    width: 1,
                    endian: EncodingEndian::Big,
                    fields: vec![EncodingFieldSpec {
                        input: index_input,
                        shift: 5,
                        bits: 2,
                        min: 0,
                        max: 3,
                    }],
                },
                EncodingStep::Scalar {
                    input: displacement_input,
                    width,
                    endian: EncodingEndian::Big,
                    min: -bound,
                    max: bound - 1,
                },
            ])?,
        })
    };
    let indexed = |id, postbyte, width| indexed_fields(id, postbyte, width, 1, 2);
    let indexed_indirect = |id, postbyte, width| indexed_fields(id, postbyte, width, 2, 3);
    let fixup = |id: &str, width: u8, adjustment: i32| -> Result<_, OpcpuCodecError> {
        Ok(SemanticProgramDescriptor {
            owner: owner.clone(),
            id: id.to_string(),
            kind: SemanticProgramKind::Fixup,
            program: compile_fixup_program(&[FixupEncodingStep {
                input: 0,
                width,
                endian: EncodingEndian::Big,
                base: FixupBase::Position {
                    adjustment,
                    target_references_only: false,
                },
                range: FixupRange::Signed,
                unresolved: UnresolvedValuePolicy::Placeholder(0),
                relocation: PortableRelocationKind::None,
                transform: None,
            }])?,
        })
    };
    Ok(vec![
        SemanticProgramDescriptor {
            owner: owner.clone(),
            id: ENCODING_NONE.to_string(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[])?,
        },
        scalar(ENCODING_UNSIGNED_BYTE, 1, 0xff)?,
        scalar(ENCODING_UNSIGNED_WORD, 2, 0xffff)?,
        SemanticProgramDescriptor {
            owner: owner.clone(),
            id: ENCODING_INDEXED_FIVE.to_string(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[EncodingStep::Fields {
                base: 0,
                width: 1,
                endian: EncodingEndian::Big,
                fields: vec![
                    EncodingFieldSpec {
                        input: 1,
                        shift: 5,
                        bits: 2,
                        min: 0,
                        max: 3,
                    },
                    EncodingFieldSpec {
                        input: 2,
                        shift: 0,
                        bits: 5,
                        min: -16,
                        max: 15,
                    },
                ],
            }])?,
        },
        indexed(ENCODING_INDEXED_BYTE, 0x88, 1)?,
        indexed(ENCODING_INDEXED_WORD, 0x89, 2)?,
        indexed_indirect(
            INDIRECT_INDEX_ENCODINGS[0],
            M6809CpuHandler::INDIRECT_BASE_POSTBYTES[1],
            1,
        )?,
        indexed_indirect(
            INDIRECT_INDEX_ENCODINGS[1],
            M6809CpuHandler::INDIRECT_BASE_POSTBYTES[2],
            2,
        )?,
        indexed_indirect(
            INDIRECT_PC_ENCODINGS[0],
            M6809CpuHandler::INDIRECT_PC_POSTBYTES[0],
            1,
        )?,
        indexed_indirect(
            INDIRECT_PC_ENCODINGS[1],
            M6809CpuHandler::INDIRECT_PC_POSTBYTES[1],
            2,
        )?,
        SemanticProgramDescriptor {
            owner: owner.clone(),
            id: ENCODING_INDEXED_INDIRECT_ABSOLUTE.into(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[
                EncodingStep::Literal {
                    value: u32::from(M6809CpuHandler::INDIRECT_EXTENDED_POSTBYTE),
                    width: 1,
                    endian: EncodingEndian::Big,
                },
                EncodingStep::Scalar {
                    input: 0,
                    width: 2,
                    endian: EncodingEndian::Big,
                    min: 0,
                    max: 0xffff,
                },
            ])?,
        },
        indexed(
            PC_INDEX_ENCODINGS[0],
            M6809CpuHandler::PC_INDEXED_POSTBYTES[0],
            1,
        )?,
        indexed(
            PC_INDEX_ENCODINGS[1],
            M6809CpuHandler::PC_INDEXED_POSTBYTES[1],
            2,
        )?,
        SemanticProgramDescriptor {
            owner: owner.clone(),
            id: ENCODING_TRANSFER_PAIR.to_string(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[EncodingStep::Fields {
                base: 0,
                width: 1,
                endian: EncodingEndian::Big,
                fields: [(0, 4), (1, 0)]
                    .into_iter()
                    .map(|(input, shift)| EncodingFieldSpec {
                        input,
                        shift,
                        bits: 4,
                        min: 0,
                        max: 15,
                    })
                    .collect(),
            }])?,
        },
        SemanticProgramDescriptor {
            owner: owner.clone(),
            id: ENCODING_REGISTER_PAIR.to_string(),
            kind: SemanticProgramKind::StructuredEncoding,
            program: compile_structured_encoding_program(&[
                StructuredEncodingStep::RegisterPair {
                    record: 0,
                    base: 0,
                    width: 1,
                    endian: EncodingEndian::Big,
                    left_shift: 4,
                    right_shift: 0,
                    bits: 4,
                    indirect: Some(false),
                },
            ])?,
        },
        fixup(FIXUP_RELATIVE_BYTE, 1, 2)?,
        fixup(FIXUP_RELATIVE_WORD, 2, 3)?,
    ])
}
