// SPDX-License-Identifier: GPL-3.0-or-later

//! Package selectors and little-endian field layouts for RV32IM.

use package::{
    compile_encoding_program, compile_value_program, DiagnosticDescriptor, EncodingEndian,
    EncodingFieldSpec, EncodingStep, ModeSelectorDescriptor, OpcpuCodecError,
    RegisterEncodingDescriptor, SemanticProgramDescriptor, SemanticProgramKind, ValueConstraint,
    ValueProgramDescriptor, ValueProgramSource, VmProgramDescriptor,
    MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX, SEMANTIC_VM_OP_EMIT_OPERAND, SEMANTIC_VM_OP_END,
    VALUE_VM_OPCODE_VERSION_V1,
};
use types::hierarchy::ScopedOwner;

use super::module::FAMILY_ID;
use super::table::{
    InstructionClass, InstructionDescriptor, OperandShape, ABI_REGISTER_ALIASES, REGISTER_IDS,
    RV32IM_INSTRUCTION_TABLE,
};

const SEMANTIC_MODE: &str = "semantic";

#[derive(Clone, Copy)]
pub(super) struct NumericDiagnostic {
    code: &'static str,
    template: &'static str,
}

impl NumericDiagnostic {
    pub(super) fn render(self, mnemonic: &str, value: i64) -> String {
        self.template
            .replace("{mnemonic}", mnemonic)
            .replace("{value}", &value.to_string())
    }
}

pub(super) const UPPER_DIAGNOSTIC: NumericDiagnostic = NumericDiagnostic {
    code: "rv32.upper.range",
    template: "{mnemonic} immediate {value} out of range (-524288..1048575)",
};
pub(super) const IMMEDIATE_DIAGNOSTIC: NumericDiagnostic = NumericDiagnostic {
    code: "rv32.immediate.range",
    template: "{mnemonic} immediate {value} out of range (-2048..2047)",
};
pub(super) const BRANCH_DIAGNOSTIC: NumericDiagnostic = NumericDiagnostic {
    code: "rv32.branch.range",
    template: "{mnemonic} displacement {value} out of range (-4096..4094)",
};
pub(super) const JUMP_DIAGNOSTIC: NumericDiagnostic = NumericDiagnostic {
    code: "rv32.jump.range",
    template: "{mnemonic} displacement {value} out of range (-1048576..1048574)",
};
pub(super) const ALIGNMENT_DIAGNOSTIC: NumericDiagnostic = NumericDiagnostic {
    code: "rv32.displacement.alignment",
    template: "{mnemonic} displacement {value} must be 2-byte aligned",
};
pub(super) const SHIFT_DIAGNOSTIC: NumericDiagnostic = NumericDiagnostic {
    code: "rv32.shift.range",
    template: "{mnemonic} shift amount {value} out of range (0..31)",
};
pub(super) const FENCE_DIAGNOSTIC: NumericDiagnostic = NumericDiagnostic {
    code: "rv32.fence.range",
    template: "{mnemonic} fence set {value} out of range (0..15)",
};

const REGISTER_DIAGNOSTIC: &str = "rv32.invalid_register";
const BASE_REGISTER_DIAGNOSTIC: &str = "rv32.invalid_base_register";
const EXPECTED_REGISTER_DIAGNOSTIC: &str = "rv32.expected_register";
const MEMORY_DIAGNOSTIC: &str = "rv32.expected_memory";
const NO_OPERANDS_DIAGNOSTIC: &str = "rv32.no_operands";
const TWO_OPERANDS_DIAGNOSTIC: &str = "rv32.requires_two_operands";
const THREE_OPERANDS_DIAGNOSTIC: &str = "rv32.requires_three_operands";

pub(super) fn diagnostics() -> Vec<DiagnosticDescriptor> {
    let numeric = [
        UPPER_DIAGNOSTIC,
        IMMEDIATE_DIAGNOSTIC,
        BRANCH_DIAGNOSTIC,
        JUMP_DIAGNOSTIC,
        ALIGNMENT_DIAGNOSTIC,
        SHIFT_DIAGNOSTIC,
        FENCE_DIAGNOSTIC,
    ]
    .into_iter()
    .map(|diagnostic| DiagnosticDescriptor {
        code: diagnostic.code.into(),
        message_template: diagnostic.template.into(),
    });
    let unsupported = DiagnosticDescriptor {
        code: format!(
            "{}{}",
            package::UNKNOWN_MNEMONIC_DIAGNOSTIC_PREFIX,
            FAMILY_ID.as_str()
        ),
        message_template: "unsupported RV32I mnemonic {source_mnemonic}".into(),
    };
    let structural = [
        (
            REGISTER_DIAGNOSTIC,
            "invalid RV32I register {register} for {source_mnemonic}",
        ),
        (
            BASE_REGISTER_DIAGNOSTIC,
            "invalid RV32I base register {register} for {source_mnemonic}",
        ),
        (
            EXPECTED_REGISTER_DIAGNOSTIC,
            "expected RV32I register for {source_mnemonic}",
        ),
        (
            MEMORY_DIAGNOSTIC,
            "expected offset(base-register) memory operand for {source_mnemonic}",
        ),
        (
            NO_OPERANDS_DIAGNOSTIC,
            "{source_mnemonic} does not accept operands",
        ),
        (
            TWO_OPERANDS_DIAGNOSTIC,
            "{source_mnemonic} requires 2 operands",
        ),
        (
            THREE_OPERANDS_DIAGNOSTIC,
            "{source_mnemonic} requires 3 operands",
        ),
    ]
    .into_iter()
    .map(|(code, message_template)| DiagnosticDescriptor {
        code: code.into(),
        message_template: message_template.into(),
    });
    numeric.chain(structural).chain([unsupported]).collect()
}

fn owner() -> ScopedOwner {
    ScopedOwner::Family(FAMILY_ID.as_str().into())
}

pub(super) fn register_encodings() -> Vec<RegisterEncodingDescriptor> {
    REGISTER_IDS
        .iter()
        .enumerate()
        .map(|(index, &name)| (name, index as u8))
        .chain(ABI_REGISTER_ALIASES.iter().copied())
        .map(|(name, index)| RegisterEncodingDescriptor {
            owner: owner(),
            id: name.into(),
            class: 0,
            index: u16::from(index),
        })
        .collect()
}

struct Layout {
    id: &'static str,
    fields: &'static [(u8, u8)],
}

impl Layout {
    fn program(&self) -> Result<SemanticProgramDescriptor, OpcpuCodecError> {
        let fields = self
            .fields
            .iter()
            .enumerate()
            .map(|(index, &(shift, bits))| EncodingFieldSpec {
                input: index as u8 + 1,
                shift,
                bits,
                min: 0,
                max: (1_i64 << bits) - 1,
            })
            .collect();
        Ok(SemanticProgramDescriptor {
            owner: owner(),
            id: self.id.into(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[EncodingStep::InputFields {
                base_input: 0,
                width: 4,
                endian: EncodingEndian::Little,
                fields,
            }])?,
        })
    }
}

const U: Layout = Layout {
    id: "enc.rv32.u",
    fields: &[(7, 5), (12, 20)],
};
const I: Layout = Layout {
    id: "enc.rv32.i",
    fields: &[(7, 5), (15, 5), (20, 12)],
};
const R: Layout = Layout {
    id: "enc.rv32.r",
    fields: &[(7, 5), (15, 5), (20, 5)],
};
const S: Layout = Layout {
    id: "enc.rv32.s",
    fields: &[(20, 5), (15, 5), (7, 5), (25, 7)],
};
const B: Layout = Layout {
    id: "enc.rv32.b",
    fields: &[(15, 5), (20, 5), (31, 1), (25, 6), (8, 4), (7, 1)],
};
const J: Layout = Layout {
    id: "enc.rv32.j",
    fields: &[(7, 5), (31, 1), (21, 10), (20, 1), (12, 8)],
};
const FENCE: Layout = Layout {
    id: "enc.rv32.fence",
    fields: &[(24, 4), (20, 4)],
};
fn system_program_id(instruction: &InstructionDescriptor) -> String {
    format!("enc.rv32.{}", instruction.mnemonic)
}

pub(super) fn semantic_programs() -> Result<Vec<SemanticProgramDescriptor>, OpcpuCodecError> {
    let mut programs = [&U, &I, &R, &S, &B, &J, &FENCE]
        .into_iter()
        .map(Layout::program)
        .collect::<Result<Vec<_>, _>>()?;
    for instruction in RV32IM_INSTRUCTION_TABLE
        .iter()
        .filter(|instruction| instruction.class == InstructionClass::System)
    {
        programs.push(SemanticProgramDescriptor {
            owner: owner(),
            id: system_program_id(instruction),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[EncodingStep::Literal {
                value: instruction.base,
                width: 4,
                endian: EncodingEndian::Little,
            }])?,
        });
    }
    Ok(programs)
}

const UPPER_RANGE: ValueConstraint = ValueConstraint::InclusiveRange {
    min: -524_288,
    max: 1_048_575,
};
const SIGNED_12: ValueConstraint = ValueConstraint::SignedBits(12);
const BRANCH_RANGE: ValueConstraint = ValueConstraint::InclusiveRange {
    min: -4096,
    max: 4094,
};
const JUMP_RANGE: ValueConstraint = ValueConstraint::InclusiveRange {
    min: -1_048_576,
    max: 1_048_574,
};
const HALFWORD_ALIGNED: ValueConstraint = ValueConstraint::Aligned(2);

fn extract(lsb: u8, bits: u8) -> ValueConstraint {
    ValueConstraint::ExtractBits { lsb, bits }
}

pub(super) fn value_programs() -> Result<Vec<ValueProgramDescriptor>, OpcpuCodecError> {
    let specs: &[(&str, &[ValueConstraint])] = &[
        ("rv32.upper", &[UPPER_RANGE, extract(0, 20)]),
        ("rv32.signed12", &[SIGNED_12, extract(0, 12)]),
        ("rv32.shift", &[ValueConstraint::UnsignedBits(5)]),
        ("rv32.fence", &[ValueConstraint::UnsignedBits(4)]),
        ("rv32.store.lo", &[SIGNED_12, extract(0, 5)]),
        ("rv32.store.hi", &[SIGNED_12, extract(5, 7)]),
        (
            "rv32.branch.sign",
            &[BRANCH_RANGE, HALFWORD_ALIGNED, extract(12, 1)],
        ),
        (
            "rv32.branch.hi",
            &[BRANCH_RANGE, HALFWORD_ALIGNED, extract(5, 6)],
        ),
        (
            "rv32.branch.lo",
            &[BRANCH_RANGE, HALFWORD_ALIGNED, extract(1, 4)],
        ),
        (
            "rv32.branch.bit11",
            &[BRANCH_RANGE, HALFWORD_ALIGNED, extract(11, 1)],
        ),
        (
            "rv32.jump.sign",
            &[JUMP_RANGE, HALFWORD_ALIGNED, extract(20, 1)],
        ),
        (
            "rv32.jump.lo",
            &[JUMP_RANGE, HALFWORD_ALIGNED, extract(1, 10)],
        ),
        (
            "rv32.jump.bit11",
            &[JUMP_RANGE, HALFWORD_ALIGNED, extract(11, 1)],
        ),
        (
            "rv32.jump.hi",
            &[JUMP_RANGE, HALFWORD_ALIGNED, extract(12, 8)],
        ),
    ];
    specs
        .iter()
        .map(|&(id, constraints)| {
            Ok(ValueProgramDescriptor {
                owner: owner(),
                id: id.into(),
                opcode_version: VALUE_VM_OPCODE_VERSION_V1,
                program: compile_value_program(ValueProgramSource::Input(0), constraints)?,
            })
        })
        .collect()
}

pub(super) fn instruction_programs() -> Vec<VmProgramDescriptor> {
    RV32IM_INSTRUCTION_TABLE
        .iter()
        .map(|instruction| VmProgramDescriptor {
            owner: owner(),
            mnemonic: instruction.mnemonic.into(),
            mode_key: SEMANTIC_MODE.into(),
            program: vec![SEMANTIC_VM_OP_EMIT_OPERAND, 0, SEMANTIC_VM_OP_END],
        })
        .collect()
}

fn selector(
    instruction: &InstructionDescriptor,
    shape: &str,
    operand_plan: String,
) -> ModeSelectorDescriptor {
    ModeSelectorDescriptor {
        owner: owner(),
        mnemonic: instruction.mnemonic.into(),
        shape_key: shape.into(),
        mode_key: SEMANTIC_MODE.into(),
        operand_plan,
        priority: 0,
        unstable_widen: false,
        width_rank: 0,
    }
}

fn append_rejections(
    instruction: &InstructionDescriptor,
    selectors: &mut Vec<ModeSelectorDescriptor>,
) {
    let (registers, arity, count_diagnostic) = match instruction.operands {
        OperandShape::None => (0, 0, NO_OPERANDS_DIAGNOSTIC),
        OperandShape::Fence => (0, 2, TWO_OPERANDS_DIAGNOSTIC),
        OperandShape::RdImmediate
        | OperandShape::RdTarget
        | OperandShape::RdMemory
        | OperandShape::Rs2Memory => (1, 2, TWO_OPERANDS_DIAGNOSTIC),
        OperandShape::RdRs1Immediate | OperandShape::Rs1Rs2Target => {
            (2, 3, THREE_OPERANDS_DIAGNOSTIC)
        }
        OperandShape::RdRs1Rs2 => (3, 3, THREE_OPERANDS_DIAGNOSTIC),
    };
    let mut reject = |priority, code, sources: String| {
        let plan = format!(
            "{}{code}@{sources}",
            package::MODE_SELECTOR_PLAN_SEMANTIC_REJECT_PREFIX
        );
        let mut row = selector(instruction, package::MODE_SELECTOR_DIAGNOSTIC_SHAPE, plan);
        row.priority = priority;
        selectors.push(row);
    };
    reject(0, count_diagnostic, format!("operands_not{arity}"));
    for index in 0..registers {
        let priority = 10 + index;
        reject(
            priority,
            REGISTER_DIAGNOSTIC,
            format!("operands{arity},invalid_register{index}"),
        );
        reject(
            priority,
            EXPECTED_REGISTER_DIAGNOSTIC,
            format!("operands{arity},non_identifier{index}"),
        );
    }
    if matches!(
        instruction.operands,
        OperandShape::RdMemory | OperandShape::Rs2Memory
    ) {
        reject(
            20,
            REGISTER_DIAGNOSTIC,
            "operands2,reg0.class0,invalid_register1.item1".into(),
        );
        reject(
            20,
            EXPECTED_REGISTER_DIAGNOSTIC,
            "operands2,reg0.class0,non_identifier1.item1".into(),
        );
        reject(
            20,
            BASE_REGISTER_DIAGNOSTIC,
            "operands2,reg0.class0,invalid_register1.indirect".into(),
        );
        reject(30, MEMORY_DIAGNOSTIC, "operands2,reg0.class0,span1".into());
    }
}

pub(super) fn mode_selectors() -> Vec<ModeSelectorDescriptor> {
    use InstructionClass::*;
    let mut selectors = Vec::new();
    for instruction in RV32IM_INSTRUCTION_TABLE {
        append_rejections(instruction, &mut selectors);
        if instruction.class == System {
            selectors.push(selector(
                instruction,
                "implied",
                format!(
                    "{MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX}{}@literal:0",
                    system_program_id(instruction),
                ),
            ));
            continue;
        }
        let (shape, layout, sources, diagnostic) = match instruction.class {
            UpperImmediate => (
                "register_direct",
                &U,
                "reg0.class0,signed_i32:required_value_program:rv32.upper:xp1:1/w32",
                Some((UPPER_DIAGNOSTIC, None)),
            ),
            Jump if instruction.operands == OperandShape::RdTarget => (
                "register_direct",
                &J,
                concat!(
                    "reg0.class0,signed_i32:required_value_program:rv32.jump.sign:xp1:1/w32,",
                    "signed_i32:required_value_program:rv32.jump.lo:xp1:1/w32,",
                    "signed_i32:required_value_program:rv32.jump.bit11:xp1:1/w32,",
                    "signed_i32:required_value_program:rv32.jump.hi:xp1:1/w32",
                ),
                Some((JUMP_DIAGNOSTIC, Some(ALIGNMENT_DIAGNOSTIC))),
            ),
            Branch => (
                "register_register_direct",
                &B,
                concat!(
                    "reg0.class0,reg1.class0,",
                    "signed_i32:required_value_program:rv32.branch.sign:xp1:2/w32,",
                    "signed_i32:required_value_program:rv32.branch.hi:xp1:2/w32,",
                    "signed_i32:required_value_program:rv32.branch.lo:xp1:2/w32,",
                    "signed_i32:required_value_program:rv32.branch.bit11:xp1:2/w32",
                ),
                Some((BRANCH_DIAGNOSTIC, Some(ALIGNMENT_DIAGNOSTIC))),
            ),
            Load | Jump => (
                "register_direct",
                &I,
                concat!(
                    "reg0.class0,xp1:1/i/t1/r0,",
                    "signed_i32:required_value_program:rv32.signed12:xp1:1/i/t0/w32,",
                    "xp1:1/i/a2",
                ),
                Some((IMMEDIATE_DIAGNOSTIC, None)),
            ),
            Store => (
                "register_direct",
                &S,
                concat!(
                    "reg0.class0,xp1:1/i/t1/r0,",
                    "signed_i32:required_value_program:rv32.store.lo:xp1:1/i/t0/w32,",
                    "signed_i32:required_value_program:rv32.store.hi:xp1:1/i/t0/w32,",
                    "xp1:1/i/a2",
                ),
                Some((IMMEDIATE_DIAGNOSTIC, None)),
            ),
            OpImmediate if instruction.uses_shift_amount() => (
                "register_register_direct",
                &R,
                "reg0.class0,reg1.class0,signed_i32:required_value_program:rv32.shift:xp1:2/w32",
                Some((SHIFT_DIAGNOSTIC, None)),
            ),
            OpImmediate => (
                "register_register_direct",
                &I,
                "reg0.class0,reg1.class0,signed_i32:required_value_program:rv32.signed12:xp1:2/w32",
                Some((IMMEDIATE_DIAGNOSTIC, None)),
            ),
            Op => (
                "register_register_register",
                &R,
                "reg0.class0,reg1.class0,reg2.class0",
                None,
            ),
            Fence => (
                "direct_direct",
                &FENCE,
                concat!(
                    "signed_i32:required_value_program:rv32.fence:xp1:0/w32,",
                    "signed_i32:required_value_program:rv32.fence:xp1:1/w32",
                ),
                Some((FENCE_DIAGNOSTIC, None)),
            ),
            System => unreachable!(),
        };
        let prefix = format!(
            "{MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX}{}@literal:{}",
            layout.id, instruction.base,
        );
        let mut plan = format!("{prefix},{sources}");
        if let Some((range, alignment)) = diagnostic {
            plan.push_str("|value:");
            plan.push_str(range.code);
            if let Some(alignment) = alignment {
                plan.push(':');
                plan.push_str(alignment.code);
            }
        }
        selectors.push(selector(instruction, shape, plan));

        // A bare parenthesized base has an implicit zero displacement.
        let zero_offset = match instruction.operands {
            OperandShape::RdMemory => Some("reg0.class0,indirect_reg1.class0,literal:0"),
            OperandShape::Rs2Memory => Some("reg0.class0,indirect_reg1.class0,literal:0,literal:0"),
            _ => None,
        };
        if let Some(sources) = zero_offset {
            selectors.push(selector(instruction, shape, format!("{prefix},{sources}")));
        }
    }
    selectors
}
