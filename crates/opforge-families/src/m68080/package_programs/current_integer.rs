// SPDX-License-Identifier: GPL-3.0-or-later
//! Current nEA/Reg-B two-word scalar transfers.
use super::*;

const TRANSFER: &str = "enc.m68080.current-scalar-transfer";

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
        id: TRANSFER.into(),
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
                fields: vec![field(3, 12, 3), field(4, 6, 2), field(5, 8, 2)],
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
    for (mnemonic, width, opcode, store_supported, memory_only) in [
        ("MOVEX.W", 1, 0x10, true, false),
        ("MOVEX.L", 2, 0x10, true, false),
        ("MOVEH", 1, 0x13, true, true),
        ("MOVEH.W", 1, 0x13, true, true),
        ("MOVS.B", 0, 0x14, false, false),
        ("MOVS.W", 1, 0x14, false, false),
        ("MOVZ.B", 0, 0x16, false, false),
        ("MOVZ.W", 1, 0x16, false, false),
    ] {
        for store in [false, true] {
            if store && !store_supported {
                continue;
            }
            let (ea_slot, reg_slot, direct_shape) = if store {
                (1, 0, "register_direct")
            } else {
                (0, 1, "direct_register")
            };
            let second = opcode | (u16::from(store) << 11);
            let first = 0x0e00 | (width << 6);
            let reg = format!("reg{reg_slot}.classes0+4");
            let reg_low = format!("{reg}{mask}7");
            let reg_bank = format!("{reg}{shift}3");
            let mut add = |shape: &str,
                           ea_match: &str,
                           mode: u16,
                           ea_low: &str,
                           ea_bank: &str,
                           extension: &str| {
                selectors.push(ModeSelectorDescriptor {
                        owner: owner.clone(), mnemonic: mnemonic.into(),
                        shape_key: shape.into(), mode_key: "semantic".into(),
                        operand_plan: format!("{seq}match:_{sep}{ea_match},{reg};encode:{TRANSFER}{sep}{literal}{},{ea_low},{literal}{second},{reg_low},{reg_bank},{ea_bank}{extension}", first | mode),
                        priority: 0, unstable_widen: false, width_rank: 0,
                    });
            };
            for ea in current_vector::memory_forms(ea_slot, store) {
                add(
                    direct_shape,
                    &ea.matches,
                    ea.mode,
                    &ea.low,
                    &format!("{literal}0"),
                    &ea.extension,
                );
            }
            if !memory_only && !store {
                {
                    let ea = format!("reg{ea_slot}.classes0+4");
                    add(
                        "register_register",
                        &ea,
                        0,
                        &format!("{ea}{mask}7"),
                        &format!("{ea}{shift}3"),
                        "",
                    );
                }
                if width != 0 {
                    let ea = format!("reg{ea_slot}.class1");
                    add("register_register", &ea, 8, &ea, &format!("{literal}0"), "");
                }
                let (program, payload) = match width {
                    0 => (
                        PARAM_SCALAR_WORD,
                        format!(
                            "{MODE_SELECTOR_PLAN_REQUIRED_VALUE_PROGRAM_PREFIX}{}:expr{ea_slot}",
                            current_vector::SPLAT_BYTE_VALUE
                        ),
                    ),
                    1 => (
                        PARAM_SCALAR_WORD,
                        format!(
                            "{MODE_SELECTOR_PLAN_REQUIRED_VALUE_PROGRAM_PREFIX}{VALUE_IMMEDIATE_WORD}:expr{ea_slot}"
                        ),
                    ),
                    _ => (PARAM_SCALAR_LONG, format!("expr{ea_slot}")),
                };
                add(
                    "immediate_register",
                    &format!("expr{ea_slot}"),
                    0x38,
                    &format!("{literal}4"),
                    &format!("{literal}0"),
                    &format!(";encode:{program}{sep}{payload}"),
                );
            }
        }
    }
    for (mnemonic, first) in [("CLR8", 0x0e00), ("CLR16", 0x0e40)] {
        for ea in current_vector::memory_forms(0, true) {
            selectors.push(ModeSelectorDescriptor {
                owner: owner.clone(), mnemonic: mnemonic.into(), shape_key: "direct".into(), mode_key: "semantic".into(),
                operand_plan: format!("{seq}match:_{sep}{};encode:{TRANSFER}{sep}{literal}{},{},{literal}2078,{literal}0,{literal}0,{literal}0{}", ea.matches, first | ea.mode, ea.low, ea.extension),
                priority: 0, unstable_widen: false, width_rank: 0,
            });
        }
    }
    selectors
}
