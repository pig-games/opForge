// SPDX-License-Identifier: GPL-3.0-or-later
//! Current long multiply/accumulate encodings. Word mode is not defined here.
use super::*;

pub(super) const ACC_CLASS: u16 = 10;
const MAC: &str = "enc.m68080.current-mac-long";
const DISTINCT: &str = "value.m68080.current-mac-distinct";
const DIRECTION: &str = "value.m68080.current-mac-direction";

pub(super) fn direction_value(
    owner: &ScopedOwner,
) -> Result<ValueProgramDescriptor, OpcpuCodecError> {
    Ok(ValueProgramDescriptor {
        owner: owner.clone(),
        id: DIRECTION.into(),
        opcode_version: VALUE_VM_OPCODE_VERSION_V1,
        program: compile_value_program(
            ValueProgramSource::Input(0),
            &[
                ValueConstraint::NormalizeTwosComplement(32),
                ValueConstraint::InclusiveRange { min: -1, max: 1 },
                ValueConstraint::TruncateLowBits(2),
            ],
        )?,
    })
}

pub(super) fn distinct_value(
    owner: &ScopedOwner,
) -> Result<ValueProgramDescriptor, OpcpuCodecError> {
    Ok(ValueProgramDescriptor {
        owner: owner.clone(),
        id: DISTINCT.into(),
        opcode_version: VALUE_VM_OPCODE_VERSION_V1,
        program: compile_value_program(
            ValueProgramSource::Input(0),
            &[ValueConstraint::InclusiveRange { min: 1, max: 1 }],
        )?,
    })
}

pub(super) fn program(owner: &ScopedOwner) -> Result<SemanticProgramDescriptor, OpcpuCodecError> {
    let field = |input, shift, bits| EncodingFieldSpec {
        input,
        shift,
        bits,
        min: 0,
        max: (1 << bits) - 1,
    };
    Ok(SemanticProgramDescriptor {
        owner: owner.clone(),
        id: MAC.into(),
        kind: SemanticProgramKind::Encoding,
        program: compile_encoding_program(&[
            EncodingStep::InputFields {
                base_input: 0,
                width: 2,
                endian: EncodingEndian::Big,
                fields: vec![field(1, 0, 3)],
            },
            EncodingStep::InputFields {
                base_input: 2,
                width: 2,
                endian: EncodingEndian::Big,
                fields: vec![
                    field(3, 12, 3),
                    field(4, 6, 2),
                    field(5, 8, 2),
                    field(6, 0, 1),
                    field(7, 4, 1),
                    field(8, 2, 2),
                ],
            },
        ])?,
    })
}

pub(super) fn selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let literal = MODE_SELECTOR_PLAN_LITERAL_PREFIX;
    let sep = MODE_SELECTOR_PLAN_INPUT_SEPARATOR;
    let seq = MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX;
    let shift = MODE_SELECTOR_PLAN_REGISTER_INDEX_SHIFT_SUFFIX;
    let mask = MODE_SELECTOR_PLAN_REGISTER_INDEX_MASK_SUFFIX;
    let mut selectors = Vec::new();
    for (name, op, dual) in [
        ("MAAC", 0, false),
        ("MSAC", 3, false),
        ("MAAAC", 0, true),
        ("MASAC", 1, true),
        ("MSSAC", 3, true),
    ] {
        let multiplier = "call_arg_register1.arg0.classes0+12";
        let multiplier_low = format!("{multiplier}{mask}7");
        let multiplier_bank = format!("{multiplier}{shift}3");
        let direction = format!(
            "{MODE_SELECTOR_PLAN_REQUIRED_VALUE_PROGRAM_PREFIX}{DIRECTION}:call_arg_value1.arg1"
        );
        let acc_a = format!("reg2.class{ACC_CLASS}");
        let acc_b = if dual {
            format!("reg3.class{ACC_CLASS}")
        } else {
            acc_a.clone()
        };
        let acc_low_a = format!("{acc_a}{mask}1");
        let acc_low_b = format!("{acc_b}{mask}1");
        let acc_matches = if dual {
            format!("{acc_a},{acc_b}")
        } else {
            acc_a.clone()
        };
        {
            let mnemonic = name.to_string();
            let mut add = |ea_shape: &str,
                           ea_match: &str,
                           mode: u16,
                           ea_low: &str,
                           ea_bank: &str,
                           extension: &str| {
                let shape = format!(
                    "{ea_shape}_direct_register{}",
                    if dual { "_register" } else { "" }
                );
                // Distinct-target validation is a package-owned constraint on
                // the XOR of the accumulator identity bits, never a CPU-specific VM branch.
                let target_guard = if name == "MASAC" {
                    format!(",{MODE_SELECTOR_PLAN_VALUE_PROGRAM_PREFIX}{DISTINCT}:{}2.class{ACC_CLASS}.with3.class{ACC_CLASS}.and1", package::MODE_SELECTOR_PLAN_REGISTER_INDEX_XOR_PREFIX)
                } else {
                    String::new()
                };
                selectors.push(ModeSelectorDescriptor {
                    owner: owner.clone(), mnemonic: mnemonic.clone(), shape_key: shape, mode_key: "semantic".into(),
                    operand_plan: format!("{seq}match:_{sep}{ea_match},{multiplier},{acc_matches}{target_guard};encode:{MAC}{sep}{literal}{},{ea_low},{literal}{},{multiplier_low},{multiplier_bank},{ea_bank},{acc_low_a},{acc_low_b},{direction}{extension}", 0x4c00|mode,0x20|(op<<10)),
                    priority: 0, unstable_widen: false, width_rank: 0,
                });
            };
            let ea = "reg0.classes0+12";
            add(
                "register",
                ea,
                0,
                &format!("{ea}{mask}7"),
                &format!("{ea}{shift}3"),
                "",
            );
            add(
                "register",
                "reg0.class1",
                8,
                "reg0.class1",
                &format!("{literal}0"),
                "",
            );
            add(
                "register",
                "reg0.class11",
                8,
                &format!("reg0.class11{mask}7"),
                &format!("{literal}1"),
                "",
            );
            add(
                "immediate",
                "immediate0",
                0x38,
                &format!("{literal}4"),
                &format!("{literal}0"),
                &format!(";encode:{PARAM_SCALAR_LONG}{sep}expr0"),
            );
            for ea in current_vector::vector_memory_forms(0, false) {
                add(
                    "direct",
                    &ea.matches,
                    ea.mode,
                    &ea.low,
                    &format!("{literal}{}", u16::from(ea.banked)),
                    &ea.extension,
                );
            }
        }
    }
    // Accumulators have their own class so that a general MOVEC control
    // register cannot be mistaken for a MAC destination. Their full indices
    // nevertheless use the standard MOVEC control-register encoders.
    for (program, inputs) in [
        (
            "enc.movec.control-to-data",
            format!("reg0.class{ACC_CLASS},reg1.class0"),
        ),
        (
            "enc.movec.control-to-address",
            format!("reg0.class{ACC_CLASS},reg1.class1"),
        ),
        (
            "enc.movec.data-to-control",
            format!("reg1.class{ACC_CLASS},reg0.class0"),
        ),
        (
            "enc.movec.address-to-control",
            format!("reg1.class{ACC_CLASS},reg0.class1"),
        ),
    ] {
        selectors.push(ModeSelectorDescriptor {
            owner: owner.clone(),
            mnemonic: "MOVEC".into(),
            shape_key: "register_register".into(),
            mode_key: "semantic".into(),
            operand_plan: format!(
                "{MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX}{program}{sep}{inputs}"
            ),
            priority: 0,
            unstable_widen: false,
            width_rank: 0,
        });
    }
    selectors
}
