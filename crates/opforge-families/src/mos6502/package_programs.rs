// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Package compilation adapter for MOS 65x02 scalar semantics.

use package::SemanticProgramKind;
use package::{
    compile_encoding_program, compile_fixup_program, compile_operand_record_program,
    compile_value_program, EncodingEndian, EncodingStep, FixupBase, FixupEncodingStep, FixupRange,
    OpcpuCodecError, OperandRecordProgram, OperandRecordProgramDescriptor, PortableRelocationKind,
    SemanticProgramDescriptor, UnresolvedValuePolicy, ValueConstraint, ValueProgramDescriptor,
    ValueProgramSource, OPERAND_RECORD_VM_VERSION_V1, VALUE_VM_OPCODE_VERSION_V1,
};
use types::hierarchy::ScopedOwner;

pub const VALUE_UNSIGNED_BYTE: &str = "scalar.unsigned-byte";
pub const VALUE_UNSIGNED_WORD: &str = "scalar.unsigned-word";
const VALUE_UNSIGNED_24BIT: &str = "scalar.unsigned-24bit";
pub const VALUE_LITERAL_ZERO: &str = "scalar.literal-zero";
pub const RECORD_ABSOLUTE_WORD: &str = "operand.absolute-word";
pub const RECORD_IMMEDIATE: &str = "operand.immediate";
pub const FIXUP_RELATIVE_BYTE: &str = "fix.rel8";
const FIXUP_RELATIVE_WORD: &str = "fix.rel16";
const FIXUP_BIT_BRANCH_RELATIVE_BYTE: &str = "fix.rel8.bit-branch";
pub const FIXUP_ABSOLUTE_LONG: &str = "fix.abs32";
pub const ENCODING_NONE: &str = "enc.none";
pub const ENCODING_UNSIGNED_BYTE: &str = "enc.u8";
pub const ENCODING_UNSIGNED_WORD: &str = "enc.u16le";
pub(crate) const ENCODING_UNSIGNED_24BIT: &str = "enc.u24le";

fn base_rejection_modes(
) -> std::collections::BTreeMap<&'static str, &'static super::table::FamilyInstructionEntry> {
    let mut entries = std::collections::BTreeMap::new();
    for entry in super::table::FAMILY_INSTRUCTION_TABLE {
        entries.entry(entry.mnemonic).or_insert(entry);
    }
    entries
}

/// Rejection selectors need an owned mode in the package lookup table. Reuse a
/// genuine base instruction mode and its exact encoding, never an operand-only
/// placeholder or a new fallback mode. CPU lookup cannot broaden this table.
pub fn force_rejection_instruction_programs() -> Vec<package::VmProgramDescriptor> {
    base_rejection_modes()
        .into_iter()
        .map(|(mnemonic, entry)| {
            let mut program = vec![package::SEMANTIC_VM_OP_EMIT_U8, entry.opcode];
            if entry.mode.operand_size() > 0 {
                program.extend([package::SEMANTIC_VM_OP_EMIT_OPERAND, 0]);
            }
            program.push(package::SEMANTIC_VM_OP_END);
            package::VmProgramDescriptor {
                owner: ScopedOwner::Cpu(super::module::CPU_ID.as_str().to_owned()),
                mnemonic: mnemonic.to_owned(),
                mode_key: format!("{:?}", entry.mode),
                program,
            }
        })
        .collect()
}

/// Base-CPU raw source projection retains suffix identifiers. Package-owned
/// predicates preserve the canonical 65816-only diagnostic without stripping
/// operands or teaching the shared selector about MOS addressing syntax.
pub fn force_rejection_mode_selectors() -> Vec<package::ModeSelectorDescriptor> {
    base_rejection_modes()
        .into_iter()
        .flat_map(|(mnemonic, entry)| {
            ["D", "B", "K", "L"].map(|suffix| package::ModeSelectorDescriptor {
                owner: ScopedOwner::Cpu(super::module::CPU_ID.as_str().to_owned()),
                mnemonic: mnemonic.to_owned(),
                shape_key: "direct_direct".to_owned(),
                mode_key: format!("{:?}", entry.mode),
                operand_plan: format!(
                    "semv.reject.v1:{}@named_register1={suffix}",
                    package::DIAG_OPTHREAD_FORCE_UNSUPPORTED_6502
                ),
                priority: 0,
                unstable_widen: false,
                width_rank: 0,
            })
        })
        .collect()
}

fn input_program(id: &str, bits: u8) -> Result<ValueProgramDescriptor, OpcpuCodecError> {
    Ok(ValueProgramDescriptor {
        owner: ScopedOwner::Family("mos6502".to_string()),
        id: id.to_string(),
        opcode_version: VALUE_VM_OPCODE_VERSION_V1,
        program: compile_value_program(
            ValueProgramSource::Input(0),
            &[ValueConstraint::UnsignedBits(bits)],
        )?,
    })
}

/// Compile the reusable scalar ranges owned by the MOS family.
pub fn value_programs() -> Result<Vec<ValueProgramDescriptor>, OpcpuCodecError> {
    Ok(vec![
        input_program(VALUE_UNSIGNED_BYTE, 8)?,
        input_program(VALUE_UNSIGNED_WORD, 16)?,
        input_program(VALUE_UNSIGNED_24BIT, 24)?,
        ValueProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: VALUE_LITERAL_ZERO.to_string(),
            opcode_version: VALUE_VM_OPCODE_VERSION_V1,
            program: compile_value_program(ValueProgramSource::Literal(0), &[])?,
        },
    ])
}

/// Compile MOS scalar encodings and relocations with the neutral semantic VM.
pub fn semantic_programs() -> Result<Vec<SemanticProgramDescriptor>, OpcpuCodecError> {
    let owner = ScopedOwner::Family("mos6502".to_string());
    let scalar = |id: &str, width: u8, max: i64| -> Result<_, OpcpuCodecError> {
        Ok(SemanticProgramDescriptor {
            owner: owner.clone(),
            id: id.to_string(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[EncodingStep::Scalar {
                input: 0,
                width,
                endian: EncodingEndian::Little,
                min: 0,
                max,
            }])?,
        })
    };
    let relative = |id: &str, width, adjustment| -> Result<_, OpcpuCodecError> {
        Ok(SemanticProgramDescriptor {
            owner: owner.clone(),
            id: id.to_string(),
            kind: SemanticProgramKind::Fixup,
            program: compile_fixup_program(&[FixupEncodingStep {
                input: 0,
                width,
                endian: EncodingEndian::Little,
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
        scalar(ENCODING_UNSIGNED_24BIT, 3, 0xff_ffff)?,
        SemanticProgramDescriptor {
            owner: owner.clone(),
            id: FIXUP_ABSOLUTE_LONG.to_string(),
            kind: SemanticProgramKind::Fixup,
            program: compile_fixup_program(&[FixupEncodingStep {
                input: 0,
                width: 4,
                endian: EncodingEndian::Little,
                base: FixupBase::Value,
                range: FixupRange::BitPattern,
                unresolved: UnresolvedValuePolicy::Placeholder(0),
                relocation: PortableRelocationKind::Absolute,
                transform: None,
            }])?,
        },
        relative(FIXUP_RELATIVE_BYTE, 1, 2)?,
        relative(FIXUP_BIT_BRANCH_RELATIVE_BYTE, 1, 3)?,
        relative(FIXUP_RELATIVE_WORD, 2, 3)?,
    ])
}

pub fn absolute_long_plan() -> String {
    format!("semv.inputs.v1:{ENCODING_UNSIGNED_24BIT}@required_value_program:{VALUE_UNSIGNED_24BIT}:scalar_expr0")
}

/// Compile the reusable MOS scalar-address and immediate record shapes.
pub fn operand_record_programs() -> Result<Vec<OperandRecordProgramDescriptor>, OpcpuCodecError> {
    let record = |id: &str, program| -> Result<_, OpcpuCodecError> {
        Ok(OperandRecordProgramDescriptor {
            owner: ScopedOwner::Family("mos6502".to_string()),
            id: id.to_string(),
            schema_version: OPERAND_RECORD_VM_VERSION_V1,
            program: compile_operand_record_program(program)?,
        })
    };
    Ok(vec![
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

/// Source projection for the paired zero-page byte and PC-relative target.
pub fn bit_branch_plan() -> String {
    format!(
        "semv.sequence.v1:match:_@scalar_expr0,scalar_expr1;encode:{ENCODING_UNSIGNED_BYTE}@required_value_program:{VALUE_UNSIGNED_BYTE}:scalar_expr0;fixup:{FIXUP_BIT_BRANCH_RELATIVE_BYTE}@expr1"
    )
}

/// A bounded scalar address projection shared by the base and extended packages.
#[derive(Clone, Copy)]
pub(crate) struct AddressProjection {
    pub shape: &'static str,
    pub source: &'static str,
    pub predicates: &'static str,
    pub encoding: &'static str,
    pub value: &'static str,
}

impl AddressProjection {
    pub fn plan(self, value_program: &str, context: &str) -> String {
        format!(
            "semv.inputs.v1:{}@{}:{}{}{}",
            self.encoding, value_program, self.source, context, self.predicates,
        )
    }

    pub(crate) fn plain_plan(self) -> String {
        self.plan(&format!("required_value_program:{}", self.value), "")
    }
}

pub(crate) fn address_projection(mode: super::AddressMode) -> Option<AddressProjection> {
    use super::AddressMode::*;
    let (shape, source, predicates, byte) = match mode {
        ZeroPage | Absolute => ("direct", "scalar_expr0", "", mode == ZeroPage),
        ZeroPageX | AbsoluteX => (
            "direct_register",
            "scalar_expr0",
            ",named_register1=X",
            mode == ZeroPageX,
        ),
        ZeroPageY | AbsoluteY => (
            "direct_register",
            "scalar_expr0",
            ",named_register1=Y",
            mode == ZeroPageY,
        ),
        Indirect | ZeroPageIndirect => ("direct", "indirect_value0", "", mode == ZeroPageIndirect),
        IndexedIndirectX | AbsoluteIndexedIndirect => (
            "direct",
            "indirect_tuple_value0.item0",
            ",indirect_tuple_named_register0.item1=X,indirect_tuple_arity0.value2",
            mode == IndexedIndirectX,
        ),
        IndirectIndexedY => (
            "direct_register",
            "indirect_value0",
            ",named_register1=Y",
            true,
        ),
        IndirectIndexedZ => (
            "direct_register",
            "indirect_value0",
            ",named_register1=Z",
            true,
        ),
        IndirectLong | DirectPageIndirectLong => (
            "direct",
            "bracket_value0",
            "",
            mode == DirectPageIndirectLong,
        ),
        DirectPageIndirectLongY => (
            "direct_register",
            "bracket_value0",
            ",named_register1=Y",
            true,
        ),
        DirectPageIndirectLongZ => (
            "direct_register",
            "bracket_value0",
            ",named_register1=Z",
            true,
        ),
        _ => return None,
    };
    let (encoding, value) = if byte {
        (ENCODING_UNSIGNED_BYTE, VALUE_UNSIGNED_BYTE)
    } else {
        (ENCODING_UNSIGNED_WORD, VALUE_UNSIGNED_WORD)
    };
    Some(AddressProjection {
        shape,
        source,
        predicates,
        encoding,
        value,
    })
}

/// Describe raw base-family source structures with CPU-neutral projection plans.
/// Retain the descriptor's existing precedence, width and widening policy.
/// Legacy semantic shapes remain available to specialized CPU parsers.
pub fn structural_selector(
    mut selector: package::ModeSelectorDescriptor,
    mode: super::AddressMode,
) -> Option<package::ModeSelectorDescriptor> {
    use super::AddressMode;
    if let Some(projection) = address_projection(mode) {
        selector.shape_key = projection.shape.to_owned();
        selector.operand_plan = projection.plain_plan();
        return Some(selector);
    }
    let (shape, plan) = match mode {
        AddressMode::Immediate if selector.mnemonic.eq_ignore_ascii_case("PHW") => {
            // The immediate shape owns the wrapper; expr0 supplies its scalar payload.
            (
                "immediate",
                format!("semv.inputs.v1:{ENCODING_UNSIGNED_WORD}@required_value_program:{VALUE_UNSIGNED_WORD}:expr0"),
            )
        }
        AddressMode::Relative => ("direct", format!("semv.sequence.v1:match:_@scalar_expr0;encode:{ENCODING_NONE}@literal:0;fixup:{FIXUP_RELATIVE_BYTE}@expr0")),
        AddressMode::RelativeLong
            if ["BRL", "PER", "BSR"].iter().any(|name| selector.mnemonic.eq_ignore_ascii_case(name)) =>
        {
            ("direct", format!("{}{FIXUP_RELATIVE_WORD}", package::MODE_SELECTOR_PLAN_RELATIVE_WORD_FIXUP_PREFIX))
        }
        AddressMode::Accumulator => ("register", format!("semv.inputs.v1:{ENCODING_NONE}@named_register0=A")),
        AddressMode::BlockMove => (
            "direct_direct",
            format!("semv.sequence.v1:match:_@scalar_expr0,scalar_expr1;encode:{ENCODING_UNSIGNED_BYTE}@required_value_program:{VALUE_UNSIGNED_BYTE}:scalar_expr0;encode:{ENCODING_UNSIGNED_BYTE}@required_value_program:{VALUE_UNSIGNED_BYTE}:scalar_expr1"),
        ),
        AddressMode::StackRelative => ("direct_direct", format!("semv.inputs.v1:{ENCODING_UNSIGNED_BYTE}@required_value_program:{VALUE_UNSIGNED_BYTE}:scalar_expr0,named_register1=S")),
        AddressMode::StackRelativeIndirectIndexedY => ("direct_register", format!("semv.inputs.v1:{ENCODING_UNSIGNED_BYTE}@required_value_program:{VALUE_UNSIGNED_BYTE}:indirect_tuple_value0.item0,indirect_tuple_named_register0.item1=S,indirect_tuple_arity0.value2,named_register1=Y")),
        _ => return None,
    };
    selector.shape_key = shape.to_string();
    selector.operand_plan = plan;
    Some(selector)
}
