// SPDX-License-Identifier: GPL-3.0-or-later
//! Current nEA/Reg-B two-word scalar transfers.
use super::*;

const TRANSFER: &str = "enc.m68080.current-scalar-transfer";

const LONG_PAIR: &str = "enc.m68080.current-long-pair";
const MOVEC_BANKED: &str = "enc.m68080.movec-banked";

pub(super) fn programs(
    owner: &ScopedOwner,
) -> Result<Vec<SemanticProgramDescriptor>, OpcpuCodecError> {
    let field = |input, shift, bits| EncodingFieldSpec {
        input,
        shift,
        bits,
        min: 0,
        max: (1 << bits) - 1,
    };
    let mut programs = [(TRANSFER, false), (LONG_PAIR, true)]
        .into_iter()
        .map(|(id, pair)| {
            let mut fields = vec![field(3, 12, 3), field(4, 6, 2), field(5, 8, 2)];
            if pair {
                fields.push(field(6, 0, 5));
            }
            Ok(SemanticProgramDescriptor {
                owner: owner.clone(),
                id: id.into(),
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
                        fields,
                    },
                ])?,
            })
        })
        .collect::<Result<Vec<_>, OpcpuCodecError>>()?;
    programs.push(SemanticProgramDescriptor {
        owner: owner.clone(),
        id: MOVEC_BANKED.into(),
        kind: SemanticProgramKind::Encoding,
        program: compile_encoding_program(&[
            EncodingStep::Scalar {
                input: 0,
                width: 2,
                endian: EncodingEndian::Big,
                min: 0x4e7a,
                max: 0x4e7b,
            },
            EncodingStep::InputFields {
                base_input: 1,
                width: 2,
                endian: EncodingEndian::Big,
                fields: vec![field(2, 15, 1), field(3, 12, 3), field(4, 8, 2)],
            },
        ])?,
    });
    Ok(programs)
}

pub(super) fn selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let literal = MODE_SELECTOR_PLAN_LITERAL_PREFIX;
    let sep = MODE_SELECTOR_PLAN_INPUT_SEPARATOR;
    let named = package::MODE_SELECTOR_PLAN_NAMED_REGISTER_PREFIX;
    let seq = MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX;
    let shift = MODE_SELECTOR_PLAN_REGISTER_INDEX_SHIFT_SUFFIX;
    let mask = MODE_SELECTOR_PLAN_REGISTER_INDEX_MASK_SUFFIX;
    let mut selectors = Vec::new();
    // Current MOVEC: LL extends the three-bit general register number;
    // all permitted CR identifiers use zero in bits 10:8.
    for (control_slot, general_slot, opcode) in [(0, 1, 0x4e7a), (1, 0, 0x4e7b)] {
        for (general_class, address) in [(11, 1), (12, 0)] {
            let general = format!("reg{general_slot}.class{general_class}");
            selectors.push(ModeSelectorDescriptor {
                owner: owner.clone(), mnemonic: "MOVEC".into(), shape_key: "register_register".into(), mode_key: "semantic".into(),
                operand_plan: format!("{MODE_SELECTOR_PLAN_SEMANTIC_REJECT_PREFIX}{}{sep}{named}{control_slot}=CAAR,{general}", crate::families::m68k::package_programs::DIAG_MOVEC_CAAR_M68040),
                priority: 1400, unstable_widen: false, width_rank: 0,
            });
            for control_class in [7, super::current_mac::ACC_CLASS] {
                let control = format!("reg{control_slot}.class{control_class}");
                selectors.push(ModeSelectorDescriptor {
                    owner: owner.clone(), mnemonic: "MOVEC".into(), shape_key: "register_register".into(), mode_key: "semantic".into(),
                    operand_plan: format!("{MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX}{MOVEC_BANKED}{sep}{literal}{opcode},{control},{literal}{address},{general}{mask}7,{general}{shift}3"),
                    priority: 0, unstable_widen: false, width_rank: 0,
                });
            }
        }
    }
    for (mnemonic, width, opcode, store_supported, memory_only) in [
        ("MOVEX.W", 1, 0x10, true, false),
        ("MOVEX.L", 2, 0x10, true, false),
        ("MOVEH", 1, 0x13, true, true),
        ("MOVEH.W", 1, 0x13, true, true),
        ("MOVS.B", 0, 0x14, true, false),
        ("MOVS.W", 1, 0x14, true, false),
        ("MOVZ.B", 0, 0x16, true, false),
        ("MOVZ.W", 1, 0x16, true, false),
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
            let reg = format!("reg{reg_slot}.classes0+12");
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
            for ea in current_vector::vector_memory_forms(ea_slot, store) {
                add(
                    direct_shape,
                    &ea.matches,
                    ea.mode,
                    &ea.low,
                    &format!("{literal}{}", u16::from(ea.banked)),
                    &ea.extension,
                );
            }
            if !memory_only && !store {
                {
                    let ea = format!("reg{ea_slot}.classes0+12");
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
                    let high = format!("reg{ea_slot}.class11");
                    add(
                        "register_register",
                        &high,
                        8,
                        &format!("{high}{mask}7"),
                        &format!("{literal}1"),
                        "",
                    );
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
    // Current long arithmetic uses the same AA/LL banking as scalar
    // transfers, with the low six bits reserved for single-result forms.
    for (mnemonic, first, second) in [
        ("MULU.L", 0x4c00, 0),
        ("MULS.L", 0x4c00, 0x0800),
        ("DIVU.L", 0x4c40, 0),
        ("DIVS.L", 0x4c40, 0x0800),
    ] {
        let reg = "reg1.classes0+12";
        let reg_low = format!("{reg}{mask}7");
        let reg_bank = format!("{reg}{shift}3");
        let mut add = |shape: &str,
                       ea_match: &str,
                       mode: u16,
                       ea_low: &str,
                       ea_bank: &str,
                       extension: &str| {
            let prefix = if extension.is_empty() {
                MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX.to_string()
            } else {
                format!("{seq}match:_{sep}{ea_match};encode:")
            };
            selectors.push(ModeSelectorDescriptor {
                owner: owner.clone(), mnemonic: mnemonic.into(), shape_key: shape.into(), mode_key: "semantic".into(),
                operand_plan: format!("{prefix}{TRANSFER}{sep}{literal}{},{ea_low},{literal}{second},{reg_low},{reg_bank},{ea_bank}{extension}", first|mode),
                priority: 0, unstable_widen: false, width_rank: 0,
            });
        };
        let ea = "reg0.classes0+12";
        add(
            "register_register",
            ea,
            0,
            &format!("{ea}{mask}7"),
            &format!("{ea}{shift}3"),
            "",
        );
        add("immediate_register", "immediate0", 0x38, &format!("{literal}4"), &format!("{literal}0"), &format!(";encode:{PARAM_SCALAR_LONG}{sep}{MODE_SELECTOR_PLAN_REQUIRED_VALUE_PROGRAM_PREFIX}{}:expr0", crate::families::m68k::package_programs::VALUE_IMMEDIATE_LONG));
        for ea in current_vector::vector_memory_forms(0, false) {
            add(
                "direct_register",
                &ea.matches,
                ea.mode,
                &ea.low,
                &format!("{literal}{}", u16::from(ea.banked)),
                &ea.extension,
            );
        }
    }
    // Current signed 64-bit multiplication and 64/32 division. The decoder's
    // unsigned multiply high field and 32/32 remainder form are unresolved.
    for (mnemonic, first, second) in [
        ("MULS.L", 0x4c00, 0x0c00),
        ("DIVU.L", 0x4c40, 0x0400),
        ("DIVS.L", 0x4c40, 0x0c00),
    ] {
        for high_class in [0, 12] {
            for low_class in [0, 12] {
                let high = format!("call_arg_register1.arg0.class{high_class}");
                let low = format!("call_arg_register1.arg1.class{low_class}");
                let guard = if high_class == low_class {
                    format!("call_arg_register_sequence1.arg0.arg1.class{high_class}.distinct.callee=pair")
                } else {
                    format!("{high},{low}")
                };
                let mut add = |shape: &str,
                               ea_match: &str,
                               mode: u16,
                               ea_low: &str,
                               ea_bank: &str,
                               extension: &str| {
                    selectors.push(ModeSelectorDescriptor {
                        owner: owner.clone(), mnemonic: mnemonic.into(), shape_key: shape.into(), mode_key: "semantic".into(),
                        operand_plan: format!("{seq}match:_{sep}{ea_match},{guard};encode:{LONG_PAIR}{sep}{literal}{},{ea_low},{literal}{second},{low}{mask}7,{low}{shift}3,{ea_bank},{high}{extension}", first|mode),
                        priority: 0, unstable_widen: false, width_rank: 0,
                    });
                };
                let ea = "reg0.classes0+12";
                add(
                    "register_direct",
                    ea,
                    0,
                    &format!("{ea}{mask}7"),
                    &format!("{ea}{shift}3"),
                    "",
                );
                add("immediate_direct", "immediate0", 0x38, &format!("{literal}4"), &format!("{literal}0"), &format!(";encode:{PARAM_SCALAR_LONG}{sep}{MODE_SELECTOR_PLAN_REQUIRED_VALUE_PROGRAM_PREFIX}{}:expr0", crate::families::m68k::package_programs::VALUE_IMMEDIATE_LONG));
                for ea in current_vector::vector_memory_forms(0, false) {
                    add(
                        "direct_direct",
                        &ea.matches,
                        ea.mode,
                        &ea.low,
                        &format!("{literal}{}", u16::from(ea.banked)),
                        &ea.extension,
                    );
                }
            }
        }
    }
    for mnemonic in ["MULS.L", "DIVU.L", "DIVS.L", "MULU.L", "DIVUL.L", "DIVSL.L"] {
        let unconfirmed = matches!(mnemonic, "MULU.L" | "DIVUL.L" | "DIVSL.L");
        let diagnostic = if unconfirmed {
            DIAG_UNCONFIRMED_LONG_PAIR
        } else {
            DIAG_CURRENT_LONG_PAIR
        };
        selectors.push(ModeSelectorDescriptor {
            owner: owner.clone(),
            mnemonic: mnemonic.into(),
            shape_key: "register_direct|direct_direct|immediate_direct".into(),
            mode_key: "semantic".into(),
            operand_plan: format!("{MODE_SELECTOR_PLAN_SEMANTIC_REJECT_PREFIX}{diagnostic}{sep}call_arg_register1.arg0.classes0+12,call_arg_register1.arg1.classes0+12"),
            priority: 100,
            unstable_widen: false,
            width_rank: 0,
        });
        if matches!(mnemonic, "DIVUL.L" | "DIVSL.L") {
            selectors.push(ModeSelectorDescriptor {
                owner: owner.clone(),
                mnemonic: mnemonic.into(),
                shape_key: "register_register|direct_register|immediate_register".into(),
                mode_key: "semantic".into(),
                operand_plan: format!(
                    "{MODE_SELECTOR_PLAN_SEMANTIC_REJECT_PREFIX}{diagnostic}{sep}{literal}0"
                ),
                priority: 100,
                unstable_widen: false,
                width_rank: 0,
            });
        }
    }
    for (mnemonic, first) in [("CLR8", 0x0e00), ("CLR16", 0x0e40)] {
        for ea in current_vector::vector_memory_forms(0, true) {
            selectors.push(ModeSelectorDescriptor {
                owner: owner.clone(), mnemonic: mnemonic.into(), shape_key: "direct".into(), mode_key: "semantic".into(),
                operand_plan: format!("{seq}match:_{sep}{};encode:{TRANSFER}{sep}{literal}{},{},{literal}2078,{literal}0,{literal}0,{literal}{}{}", ea.matches, first | ea.mode, ea.low, u16::from(ea.banked), ea.extension),
                priority: 0, unstable_widen: false, width_rank: 0,
            });
        }
    }
    selectors
}
