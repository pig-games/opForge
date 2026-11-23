// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Package compilation adapter for Intel 8080-family scalar, operand, and
//! deferred relative-value semantics.

use std::collections::{BTreeMap, BTreeSet};
use std::sync::LazyLock;

use package::SemanticProgramKind;
use package::{
    compile_encoding_program, compile_fixup_program, compile_operand_record_program,
    compile_selector_map_program, compile_value_program, EncodingEndian, EncodingFieldSpec,
    EncodingStep, FixupBase, FixupEncodingStep, FixupRange, OpcpuCodecError, OperandRecordProgram,
    OperandRecordProgramDescriptor, PortableRelocationKind, RegisterEncodingDescriptor,
    SelectorProgramDescriptor, SemanticProgramDescriptor, UnresolvedValuePolicy, ValueConstraint,
    ValueProgramDescriptor, ValueProgramSource, MODE_SELECTOR_PLAN_INPUT_SEPARATOR,
    MODE_SELECTOR_PLAN_SCALAR_EXPR_PREFIX, MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX,
    OPERAND_RECORD_VM_VERSION_V1, SELECTOR_VM_OPCODE_VERSION_V1, VALUE_VM_OPCODE_VERSION_V1,
};
use types::hierarchy::ScopedOwner;

pub const VALUE_UNSIGNED_BYTE: &str = "scalar.u8";
pub const VALUE_UNSIGNED_WORD: &str = "scalar.u16";
pub const RECORD_REGISTER: &str = "operand.register";
pub const RECORD_INDIRECT: &str = "operand.indirect";
pub const RECORD_ABSOLUTE_WORD: &str = "operand.absolute-word";
pub const RECORD_IMMEDIATE: &str = "operand.immediate";
pub const ENCODING_TRUNCATED_WORD: &str = "enc.word.low16le";
pub const ENCODING_RESTART_VECTOR: &str = "enc.restart-vector";
pub const FIXUP_Z80_RELATIVE_BYTE: &str = "fix.rel8";
pub const SELECTOR_ZILOG_EXACT_ALIASES: &str = "aliases.exact";

pub(crate) const ENCODING_BYTE_MOVE: &str = "enc.intel8080.byte-move";
pub(crate) const ENCODING_BYTE_LOAD: &str = "enc.intel8080.byte-load";
pub(crate) const ENCODING_BYTE_ALU_REGISTER: &str = "enc.intel8080.byte-alu-register";
const ENCODING_BYTE_IMMEDIATE: &str = "enc.intel8080.byte-immediate";
pub(crate) const BYTE_REGISTER_CLASS: u16 = 0;
pub(crate) const MEMORY_PSEUDO_CLASS: u16 = 1;

pub(crate) fn byte_register_encodings() -> Vec<RegisterEncodingDescriptor> {
    BYTE_LOADS
        .registers
        .iter()
        .map(|(&id, &index)| RegisterEncodingDescriptor {
            owner: ScopedOwner::Family(super::module::FAMILY_ID.as_str().into()),
            id: id.into(),
            class: if id == "M" {
                MEMORY_PSEUDO_CLASS
            } else {
                BYTE_REGISTER_CLASS
            },
            index: u16::from(index),
        })
        .collect()
}

pub(crate) fn byte_alu_register_base(mnemonic: &str) -> u8 {
    use super::table::{ArgType, Prefix, FAMILY_INSTRUCTION_TABLE};
    let mut entries = FAMILY_INSTRUCTION_TABLE
        .iter()
        .filter(|entry| entry.mnemonic == mnemonic);
    let first = entries.next().expect("canonical byte ALU register matrix");
    let base = first.opcode & !REGISTER_MASK;
    let mut registers = BTreeSet::new();
    for entry in std::iter::once(first).chain(entries) {
        assert_eq!(
            (entry.num_regs, entry.reg2, entry.prefix, entry.arg_type),
            (1, "", Prefix::None, ArgType::None)
        );
        assert_eq!(entry.opcode, base | BYTE_LOADS.registers[entry.reg1]);
        assert!(registers.insert(entry.reg1));
    }
    assert_eq!(registers.len(), BYTE_LOADS.registers.len());
    base
}

pub(crate) fn encoding_selector(
    owner: &ScopedOwner,
    mnemonic: &str,
    shape: &str,
    identity: &str,
    predicates: Option<&str>,
    program: &str,
    source: &str,
) -> package::ModeSelectorDescriptor {
    let operand_plan = match predicates {
        Some(predicates) => {
            format!("semv.inputs.v1:{program}@{source},{predicates}")
        }
        None => format!("semv.inputs.v1:{program}@{source}"),
    };
    package::ModeSelectorDescriptor {
        owner: owner.clone(),
        mnemonic: mnemonic.into(),
        shape_key: shape.into(),
        mode_key: identity.into(),
        operand_plan,
        priority: 0,
        unstable_widen: false,
        width_rank: 0,
    }
}

pub(crate) fn byte_immediate_selector(
    owner: &ScopedOwner,
    mnemonic: &str,
    shape: &str,
    identity: &str,
    predicates: Option<&str>,
    canonical: &str,
    source: &str,
) -> package::ModeSelectorDescriptor {
    let entry = super::lookup_instruction(canonical, None, None).expect("canonical byte immediate");
    assert_eq!(
        (entry.num_regs, entry.arg_type),
        (0, super::table::ArgType::Byte)
    );
    assert!(entry.prefix.bytes().is_empty());
    encoding_selector(
        owner,
        mnemonic,
        shape,
        identity,
        predicates,
        ENCODING_BYTE_IMMEDIATE,
        &format!("literal:{},{source}", entry.opcode),
    )
}

pub(crate) fn immediate_port_selectors() -> impl Iterator<Item = package::ModeSelectorDescriptor> {
    let owner = ScopedOwner::Family(super::module::FAMILY_ID.as_str().into());
    let wrapped = wrapped_immediate_output_selectors(&owner, byte_register_encodings());
    ["IN", "OUT"]
        .into_iter()
        .map(move |mnemonic| {
            byte_immediate_selector(
                &owner,
                mnemonic,
                "direct",
                "port.immediate",
                None,
                mnemonic,
                "scalar_expr0",
            )
        })
        .chain(wrapped)
}

pub(crate) fn wrapped_immediate_output_selectors(
    owner: &ScopedOwner,
    registers: Vec<RegisterEncodingDescriptor>,
) -> impl Iterator<Item = package::ModeSelectorDescriptor> {
    let owner = owner.clone();
    let classes: BTreeSet<_> = registers.into_iter().map(|row| row.class).collect();
    classes.into_iter().map(move |class| {
        byte_immediate_selector(
            &owner,
            "OUT",
            "direct_register",
            &format!("port.wrapped-immediate.{class}"),
            Some(&format!("reg1.class{class}")),
            "OUT",
            "indirect_value0",
        )
    })
}

pub(crate) fn byte_alu_mode_selectors() -> impl Iterator<Item = package::ModeSelectorDescriptor> {
    let owner = ScopedOwner::Family(super::module::FAMILY_ID.as_str().into());
    let register_owner = owner.clone();
    let registers = ["ADD", "ADC", "SUB", "SBB", "ANA", "XRA", "ORA", "CMP"]
        .into_iter()
        .flat_map(move |mnemonic| {
            let base = byte_alu_register_base(mnemonic);
            let form = mnemonic.to_ascii_lowercase();
            [
                (BYTE_REGISTER_CLASS, "byte-register"),
                (MEMORY_PSEUDO_CLASS, "memory"),
            ]
            .map(|(class, operand)| {
                encoding_selector(
                    &register_owner,
                    mnemonic,
                    "register",
                    &format!("{form}.{operand}"),
                    None,
                    ENCODING_BYTE_ALU_REGISTER,
                    &format!("literal:{base},reg0.class{class}"),
                )
            })
        });
    registers.chain(
        [
            ("ADI", "add.byte-immediate"),
            ("ACI", "adc.byte-immediate"),
            ("SUI", "sub.byte-immediate"),
            ("SBI", "sbc.byte-immediate"),
            ("ANI", "and.byte-immediate"),
            ("ORI", "or.byte-immediate"),
            ("XRI", "xor.byte-immediate"),
            ("CPI", "compare.byte-immediate"),
        ]
        .map(|(mnemonic, mode)| {
            byte_immediate_selector(
                &owner,
                mnemonic,
                "direct",
                mode,
                None,
                mnemonic,
                "scalar_expr0",
            )
        }),
    )
}

struct ByteLoadMatrix {
    registers: BTreeMap<&'static str, u8>,
    move_base: u8,
    load_base: u8,
}

const REGISTER_BITS: u8 = 3;
const REGISTER_MASK: u8 = (1 << REGISTER_BITS) - 1;

static BYTE_LOADS: LazyLock<ByteLoadMatrix> = LazyLock::new(|| {
    use super::table::{ArgType, Prefix, FAMILY_INSTRUCTION_TABLE};

    let mut loads = FAMILY_INSTRUCTION_TABLE
        .iter()
        .filter(|entry| entry.mnemonic == "MVI")
        .peekable();
    let load_base =
        loads.peek().expect("MVI must exist").opcode & !(REGISTER_MASK << REGISTER_BITS);
    let mut registers = BTreeMap::new();
    let mut codes = BTreeSet::new();
    for entry in loads {
        let code = (entry.opcode >> REGISTER_BITS) & REGISTER_MASK;
        assert_eq!(
            (entry.num_regs, entry.reg2, entry.prefix, entry.arg_type),
            (1, "", Prefix::None, ArgType::Byte),
            "unexpected MVI table form"
        );
        assert_eq!(entry.opcode, load_base | (code << REGISTER_BITS));
        assert!(registers.insert(entry.reg1, code).is_none() && codes.insert(code));
    }
    assert_eq!(codes.len(), usize::from(REGISTER_MASK) + 1);

    let mut moves = FAMILY_INSTRUCTION_TABLE
        .iter()
        .filter(|entry| entry.mnemonic == "MOV")
        .peekable();
    let move_base = moves.peek().expect("MOV must exist").opcode
        & !(REGISTER_MASK | REGISTER_MASK << REGISTER_BITS);
    let mut pairs = BTreeSet::new();
    for entry in moves {
        assert_eq!(
            (entry.num_regs, entry.prefix, entry.arg_type),
            (2, Prefix::None, ArgType::None),
            "unexpected MOV table form"
        );
        assert_eq!(
            entry.opcode,
            move_base | (registers[entry.reg1] << REGISTER_BITS) | registers[entry.reg2]
        );
        assert!(pairs.insert((entry.reg1, entry.reg2)));
    }
    assert_eq!(pairs.len(), registers.len() * registers.len() - 1);
    assert!(registers.contains_key("M") && !pairs.contains(&("M", "M")));
    ByteLoadMatrix {
        registers,
        move_base,
        load_base,
    }
});

pub(crate) fn byte_load_register_code(name: &str) -> Option<u16> {
    BYTE_LOADS.registers.get(name).copied().map(u16::from)
}

fn byte_load_programs() -> Result<Vec<SemanticProgramDescriptor>, OpcpuCodecError> {
    let field = |input, shift| EncodingFieldSpec {
        input,
        shift,
        bits: REGISTER_BITS,
        min: 0,
        max: i64::from(REGISTER_MASK),
    };
    let opcode = |base, fields| EncodingStep::Fields {
        base: u32::from(base),
        width: 1,
        endian: EncodingEndian::Little,
        fields,
    };
    let encoding = |id: &str, steps: &[EncodingStep]| -> Result<_, OpcpuCodecError> {
        Ok(SemanticProgramDescriptor {
            owner: ScopedOwner::Family(super::module::FAMILY_ID.as_str().into()),
            id: id.into(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(steps)?,
        })
    };
    let destination = || field(0, REGISTER_BITS);
    Ok(vec![
        encoding(
            ENCODING_BYTE_MOVE,
            &[opcode(
                BYTE_LOADS.move_base,
                vec![destination(), field(1, 0)],
            )],
        )?,
        encoding(
            ENCODING_BYTE_LOAD,
            &[
                opcode(BYTE_LOADS.load_base, vec![destination()]),
                EncodingStep::TruncatedScalar {
                    input: 1,
                    width: 1,
                    endian: EncodingEndian::Little,
                },
            ],
        )?,
    ])
}

/// Empty source operands select genuine table modes, retaining each table's
/// family or CPU ownership so extensions cannot leak into sibling CPUs.
pub(crate) fn no_operand_mode_selectors(
    owner: ScopedOwner,
    entries: &[super::table::InstructionEntry],
) -> Vec<package::ModeSelectorDescriptor> {
    entries
        .iter()
        .filter(|entry| entry.num_regs == 0 && entry.arg_type == super::table::ArgType::None)
        .map(|entry| package::ModeSelectorDescriptor {
            owner: owner.clone(),
            mnemonic: entry.mnemonic.to_owned(),
            shape_key: "implied".to_owned(),
            mode_key: super::selector::mode_key_for_instruction_entry(entry),
            operand_plan: "none".to_owned(),
            priority: 0,
            unstable_widen: false,
            width_rank: 0,
        })
        .collect()
}

/// Zero-register word forms share the table opcode program and cast the scalar
/// operand to its low 16 bits, matching the family's established byte emission.
pub(crate) fn word_mode_selectors(
    entries: &[super::table::InstructionEntry],
) -> Vec<package::ModeSelectorDescriptor> {
    let operand_plan = format!("{MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX}{ENCODING_TRUNCATED_WORD}{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}{MODE_SELECTOR_PLAN_SCALAR_EXPR_PREFIX}0");
    entries
        .iter()
        .filter(|entry| entry.num_regs == 0 && entry.arg_type == super::table::ArgType::Word)
        .map(|entry| package::ModeSelectorDescriptor {
            owner: ScopedOwner::Family("intel8080".into()),
            mnemonic: entry.mnemonic.into(),
            shape_key: "direct".into(),
            mode_key: super::selector::mode_key_for_instruction_entry(entry),
            operand_plan: operand_plan.clone(),
            priority: 0,
            unstable_widen: false,
            width_rank: 0,
        })
        .collect()
}

fn value(id: &str, bits: u8) -> Result<ValueProgramDescriptor, OpcpuCodecError> {
    Ok(ValueProgramDescriptor {
        owner: ScopedOwner::Family("intel8080".to_string()),
        id: id.to_string(),
        opcode_version: VALUE_VM_OPCODE_VERSION_V1,
        program: compile_value_program(
            ValueProgramSource::Input(0),
            &[ValueConstraint::UnsignedBits(bits)],
        )?,
    })
}

pub fn value_programs() -> Result<Vec<ValueProgramDescriptor>, OpcpuCodecError> {
    Ok(vec![
        value(VALUE_UNSIGNED_BYTE, 8)?,
        value(VALUE_UNSIGNED_WORD, 16)?,
    ])
}

fn record(
    id: &str,
    program: OperandRecordProgram,
) -> Result<OperandRecordProgramDescriptor, OpcpuCodecError> {
    Ok(OperandRecordProgramDescriptor {
        owner: ScopedOwner::Family("intel8080".to_string()),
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
            RECORD_INDIRECT,
            OperandRecordProgram::Indirect {
                register_input: 0,
                update: package::OperandRecordUpdate::None,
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

/// Compile the operand-independent part of the authoritative Zilog dialect
/// table. Operand-transforming entries remain family-owned compiler behavior.
pub fn selector_programs() -> Result<Vec<SelectorProgramDescriptor>, OpcpuCodecError> {
    let aliases = super::dialect::ZILOG_DIALECT_MAP
        .iter()
        .filter(|entry| {
            entry.from_regs == 0
                && !entry.from_has_imm
                && entry.canonical_regs == 0
                && !entry.canonical_has_imm
                && entry.transform == super::dialect::OperandTransform::Identity
                && entry.from != entry.canonical
        })
        .map(|entry| (entry.from.to_string(), entry.canonical.to_string()))
        .collect::<Vec<_>>();
    Ok(vec![SelectorProgramDescriptor {
        owner: ScopedOwner::Dialect("zilog".to_string()),
        id: SELECTOR_ZILOG_EXACT_ALIASES.to_string(),
        opcode_version: SELECTOR_VM_OPCODE_VERSION_V1,
        priority: 0,
        cpu_allow_list: None,
        program: compile_selector_map_program(&aliases)?,
    }])
}

pub fn semantic_programs() -> Result<Vec<SemanticProgramDescriptor>, OpcpuCodecError> {
    let mut programs = byte_load_programs()?;
    let encoding = |id: &str, steps: &[EncodingStep]| -> Result<_, OpcpuCodecError> {
        Ok(SemanticProgramDescriptor {
            owner: ScopedOwner::Family(super::module::FAMILY_ID.as_str().into()),
            id: id.into(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(steps)?,
        })
    };
    programs.push(encoding(
        ENCODING_BYTE_ALU_REGISTER,
        &[EncodingStep::InputFields {
            base_input: 0,
            width: 1,
            endian: EncodingEndian::Little,
            fields: vec![EncodingFieldSpec {
                input: 1,
                shift: 0,
                bits: REGISTER_BITS,
                min: 0,
                max: i64::from(REGISTER_MASK),
            }],
        }],
    )?);
    programs.push(encoding(
        ENCODING_BYTE_IMMEDIATE,
        &[
            EncodingStep::Fields {
                base: 0,
                width: 1,
                endian: EncodingEndian::Little,
                fields: vec![EncodingFieldSpec {
                    input: 0,
                    shift: 0,
                    bits: 8,
                    min: 0,
                    max: i64::from(u8::MAX),
                }],
            },
            EncodingStep::TruncatedScalar {
                input: 1,
                width: 1,
                endian: EncodingEndian::Little,
            },
        ],
    )?);

    programs.extend([
        SemanticProgramDescriptor {
            owner: ScopedOwner::Family("intel8080".into()),
            id: ENCODING_TRUNCATED_WORD.into(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[EncodingStep::TruncatedScalar {
                input: 0,
                width: 2,
                endian: EncodingEndian::Little,
            }])?,
        },
        SemanticProgramDescriptor {
            owner: ScopedOwner::Family("intel8080".to_string()),
            id: ENCODING_RESTART_VECTOR.to_string(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[EncodingStep::Fields {
                base: 0xc7,
                width: 1,
                endian: EncodingEndian::Little,
                fields: vec![EncodingFieldSpec {
                    input: 0,
                    shift: 3,
                    bits: 3,
                    min: 0,
                    max: 7,
                }],
            }])?,
        },
        SemanticProgramDescriptor {
            owner: ScopedOwner::Cpu("z80".to_string()),
            id: FIXUP_Z80_RELATIVE_BYTE.to_string(),
            kind: SemanticProgramKind::Fixup,
            program: compile_fixup_program(&[FixupEncodingStep {
                input: 0,
                width: 1,
                endian: EncodingEndian::Little,
                base: FixupBase::Position {
                    adjustment: 2,
                    target_references_only: false,
                },
                range: FixupRange::Signed,
                unresolved: UnresolvedValuePolicy::Placeholder(0),
                relocation: PortableRelocationKind::None,
                transform: None,
            }])?,
        },
    ]);
    Ok(programs)
}

#[cfg(test)]
mod tests {
    #[test]
    fn no_operand_table_forms_have_owned_package_selectors() {
        use registry::registry::{CpuModule, FamilyModule};
        let family = super::super::module::Intel8080FamilyModule
            .mode_selectors()
            .unwrap();
        let cpu = crate::i8085::module::I8085CpuModule
            .mode_selectors()
            .unwrap();
        for (entries, selectors, owner) in [
            (
                super::super::FAMILY_INSTRUCTION_TABLE,
                family,
                types::hierarchy::ScopedOwner::Family("intel8080".into()),
            ),
            (
                crate::i8085::I8085_EXTENSION_TABLE,
                cpu,
                types::hierarchy::ScopedOwner::Cpu("8085".into()),
            ),
        ] {
            let entries = entries
                .iter()
                .filter(|entry| {
                    entry.num_regs == 0 && entry.arg_type == super::super::ArgType::None
                })
                .collect::<Vec<_>>();
            assert_eq!(
                selectors
                    .iter()
                    .filter(|row| row.shape_key == "implied")
                    .count(),
                entries.len()
            );
            for entry in entries {
                let selector = selectors
                    .iter()
                    .find(|selector| selector.mnemonic == entry.mnemonic)
                    .unwrap();
                assert_eq!(selector.owner, owner);
                assert_eq!(selector.shape_key, "implied");
                assert_eq!(selector.mode_key, "p=none;n=0;r1=_;r2=_;a=none");
                assert_eq!(selector.operand_plan, "none");
            }
        }
    }

    #[test]
    fn all_zero_register_word_forms_reuse_owned_table_modes_and_truncating_operand_program() {
        let rows = super::word_mode_selectors(super::super::FAMILY_INSTRUCTION_TABLE);
        assert_eq!(rows.len(), 22);
        for entry in super::super::FAMILY_INSTRUCTION_TABLE
            .iter()
            .filter(|entry| entry.num_regs == 0 && entry.arg_type == super::super::ArgType::Word)
        {
            let row = rows
                .iter()
                .find(|row| row.mnemonic == entry.mnemonic)
                .unwrap();
            assert_eq!(
                row.owner,
                types::hierarchy::ScopedOwner::Family("intel8080".into())
            );
            assert_eq!(
                row.mode_key,
                super::super::selector::mode_key_for_instruction_entry(entry)
            );
            assert_eq!(row.shape_key, "direct");
        }
        let programs = super::semantic_programs().unwrap();
        let program = programs
            .iter()
            .find(|program| program.id == super::ENCODING_TRUNCATED_WORD)
            .unwrap();
        assert_eq!(
            package::decode_encoding_program(
                package::ENCODING_VM_OPCODE_VERSION_V1,
                &program.program
            )
            .unwrap(),
            [package::EncodingStep::TruncatedScalar {
                input: 0,
                width: 2,
                endian: package::EncodingEndian::Little
            }]
        );
    }

    #[test]
    fn exact_no_operand_aliases_are_package_selector_candidates() {
        let programs = super::selector_programs().expect("compile exact Zilog aliases");
        assert_eq!(programs.len(), 1);
        for mnemonic in ["RLCA", "RRCA", "RLA", "RRA", "CPL", "SCF", "CCF", "HALT"] {
            assert!(
                super::super::dialect::find_mapping(mnemonic, 0, false).is_some(),
                "{mnemonic} must remain sourced from the authoritative dialect table"
            );
        }
    }
}
