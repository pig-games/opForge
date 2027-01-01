// SPDX-License-Identifier: GPL-3.0-or-later
//! 68080 brief indexed effective addresses, including scaled indexes.
use super::*;

pub(super) const EXTENSION: &str = "enc.m68080.brief-index";

pub(super) fn program(
    owner: &ScopedOwner,
    bits: u32,
) -> Result<SemanticProgramDescriptor, OpcpuCodecError> {
    Ok(SemanticProgramDescriptor {
        owner: owner.clone(),
        id: format!("{EXTENSION}.{bits}"),
        kind: SemanticProgramKind::Encoding,
        program: compile_encoding_program(&[EncodingStep::Fields {
            base: bits,
            width: 2,
            endian: EncodingEndian::Big,
            fields: vec![
                EncodingFieldSpec {
                    input: 0,
                    shift: 12,
                    bits: 3,
                    min: 0,
                    max: 7,
                },
                EncodingFieldSpec {
                    input: 1,
                    shift: 9,
                    bits: 2,
                    min: 0,
                    max: 3,
                },
                EncodingFieldSpec {
                    input: 2,
                    shift: 0,
                    bits: 8,
                    min: -128,
                    max: 127,
                },
            ],
        }])?,
    })
}

pub(super) fn selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let mut result = Vec::new();
    for (mnemonic, opcode, address_destination) in [
        ("MOVE.B", 0x1030, false),
        ("MOVE.W", 0x3030, false),
        ("MOVE.L", 0x2030, false),
        ("MOVEA.W", 0x3070, true),
        ("MOVEA.L", 0x2070, true),
        ("LEA", 0x41f0, true),
        ("ADDA.W", 0xd0f0, true),
        ("ADDA.L", 0xd1f0, true),
        ("SUBA.W", 0x90f0, true),
        ("SUBA.L", 0x91f0, true),
        ("CMPA.W", 0xb0f0, true),
        ("CMPA.L", 0xb1f0, true),
    ] {
        for (qualifier, long_bits) in [("W", 0), ("L", 0x800)] {
            for index_class in [0, 1] {
                let base = format!("{MODE_SELECTOR_PLAN_EXPR_PATH_PREFIX}0/i/t1/r1");
                let index = format!(
                    "{MODE_SELECTOR_PLAN_EXPR_PATH_PREFIX}0/i/t2/q{qualifier}.c{index_class}"
                );
                let scale = format!("{MODE_SELECTOR_PLAN_EXPR_PATH_PREFIX}0/i/t2/s");
                let disp = format!("{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_VALUE_PREFIX}0{MODE_SELECTOR_PLAN_TUPLE_ITEM_SEPARATOR}0");
                let extension = format!(
                    "encode:{EXTENSION}.{}@{index},{scale},{disp}",
                    long_bits + index_class * 0x8000
                );
                let mut destinations = vec![(
                    opcode,
                    format!("reg1.class{}", if address_destination { 1 } else { 0 }),
                )];
                if mnemonic == "LEA" {
                    // The current B-bank LEA uses mode 101 in the opcode;
                    // the brief index extension retains its ordinary layout.
                    destinations.push((
                        0x4170,
                        format!("reg1.class11{MODE_SELECTOR_PLAN_REGISTER_INDEX_MASK_SUFFIX}7"),
                    ));
                }
                if mnemonic.starts_with("MOVE.") {
                    for (bits, plan) in [
                        (0x80, "indirect_reg1.class1"),
                        (0xc0, "unary_plus_indirect_reg1.class1"),
                        (0x100, "unary_minus_indirect_reg1.class1"),
                    ] {
                        destinations.push((opcode + bits, plan.into()));
                    }
                }
                for (opcode, destination) in destinations {
                    result.push(ModeSelectorDescriptor {
                        owner: owner.clone(), mnemonic: mnemonic.into(), shape_key: "direct_register".into(), mode_key: "semantic".into(),
                        operand_plan: format!("{MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX}match:_@indirect_tuple_arity0.value3,{base},{index},{scale},{disp},{destination};encode:{PARAM_FIELDS_0_9}@literal:{opcode},{base},{destination};{extension}"),
                        priority: 8, unstable_widen: false, width_rank: 0,
                    });
                    if !destination.starts_with("reg") {
                        result.last_mut().unwrap().shape_key = "direct_direct".into();
                    }
                }
            }
        }
    }
    result
}
