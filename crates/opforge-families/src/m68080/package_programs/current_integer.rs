// SPDX-License-Identifier: GPL-3.0-or-later
//! Current integer instructions, including nEA/Reg-B scalar transfers.
use super::*;
use crate::families::m68k::package_programs::{
    FIXUP_ABSOLUTE_LONG, VALUE_ABSOLUTE_LONG, VALUE_ABSOLUTE_WORD,
};

const TRANSFER: &str = "enc.m68080.current-scalar-transfer";

const LONG_PAIR: &str = "enc.m68080.current-long-pair";
const MOVEC_BANKED: &str = "enc.m68080.movec-banked";
const MOVE3Q: &str = "value.m68080.move3q";
pub(super) const MOVE3Q_RANGE: &str = "encoding.move3q.range";

pub(super) fn move3q_value(owner: &ScopedOwner) -> Result<ValueProgramDescriptor, OpcpuCodecError> {
    // INT 101 encodes -1 as field zero. For -1 the next three bits are
    // all set, so subtracting them maps -1 to 8 modulo 16. Inputs 0..7
    // stay unchanged. The packed-count operation rejects 0 and packs 8.
    Ok(ValueProgramDescriptor {
        owner: owner.clone(),
        id: MOVE3Q.into(),
        opcode_version: VALUE_VM_OPCODE_VERSION_V1,
        program: compile_value_program(
            ValueProgramSource::Input(0),
            &[
                ValueConstraint::NormalizeTwosComplement(32),
                ValueConstraint::InclusiveRange { min: -1, max: 7 },
                ValueConstraint::SubtractInputField(package::ValueInputField {
                    input: 0,
                    source_lsb: 3,
                    field_width: 3,
                    destination_lsb: 0,
                    wrap_width: 4,
                }),
                ValueConstraint::EncodeUpperBoundAsZero(3),
            ],
        )?,
    })
}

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

fn move3q_selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let literal = MODE_SELECTOR_PLAN_LITERAL_PREFIX;
    let sep = MODE_SELECTOR_PLAN_INPUT_SEPARATOR;
    let seq = MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX;
    let value = MODE_SELECTOR_PLAN_REQUIRED_VALUE_PROGRAM_PREFIX;
    let diag = MODE_SELECTOR_PLAN_DIAGNOSTIC_SEPARATOR;
    let mut selectors = Vec::new();
    let mut add = |prefix: String, mode: u16, low: &str, extension: &str, priority| {
        let first = 0x1040 | mode;
        selectors.push(ModeSelectorDescriptor {
            owner: owner.clone(),
            mnemonic: "MOVE3Q".into(),
            shape_key: "immediate_direct".into(),
            mode_key: "semantic".into(),
            operand_plan: format!(
                "{prefix}{PARAM_FIELDS_9_0}{sep}{literal}{first},{value}{MOVE3Q}:expr0,{low}{extension}{diag}{MOVE3Q_RANGE}"
            ),
            priority,
            unstable_widen: false,
            width_rank: 0,
        });
    };
    // INT 101 has the ordinary low six EA bits, without a bank bit.
    for ea in current_vector::memory_forms(1, true) {
        add(ea.prefix(), ea.mode, &ea.low, &ea.extension, 0);
    }
    // Bare symbols require a relocatable long. Only absolute constants
    // may use a shorter sign-extended word. scalar_expr1 excludes a
    // second immediate even though it has shape immediate_direct.
    add(
        format!("{seq}match:_{sep}scalar_expr1,target:expr1;encode:"),
        0x38,
        "literal:1",
        &format!(";fixup:{FIXUP_ABSOLUTE_LONG}{sep}target:expr1"),
        1,
    );
    for (low, range, scalar, priority) in [
        ("literal:0", VALUE_ABSOLUTE_WORD, PARAM_SCALAR_WORD, 2),
        ("literal:1", VALUE_ABSOLUTE_LONG, PARAM_SCALAR_LONG, 3),
    ] {
        let address = format!("{MODE_SELECTOR_PLAN_VALUE_PROGRAM_PREFIX}{range}:scalar_expr1");
        add(
            format!("{seq}match:_{sep}{address};encode:"),
            0x38,
            low,
            &format!(";encode:{scalar}{sep}{address}"),
            priority,
        );
    }
    selectors
}

pub(super) fn selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let literal = MODE_SELECTOR_PLAN_LITERAL_PREFIX;
    let sep = MODE_SELECTOR_PLAN_INPUT_SEPARATOR;
    let named = package::MODE_SELECTOR_PLAN_NAMED_REGISTER_PREFIX;
    let seq = MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX;
    let shift = MODE_SELECTOR_PLAN_REGISTER_INDEX_SHIFT_SUFFIX;
    let mask = MODE_SELECTOR_PLAN_REGISTER_INDEX_MASK_SUFFIX;
    let mut selectors = move3q_selectors(owner);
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
                let prefix = current_vector::encoding_prefix(ea_match, extension);
                selectors.push(ModeSelectorDescriptor {
                        owner: owner.clone(), mnemonic: mnemonic.into(),
                        shape_key: shape.into(), mode_key: "semantic".into(),
                        operand_plan: format!("{prefix}{TRANSFER}{sep}{literal}{},{ea_low},{literal}{second},{reg_low},{reg_bank},{ea_bank}{extension}", first | mode),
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
    // A single-result divide must select the quotient register as the
    // remainder destination too. Zero selects D0. Multiply has no such field.
    for (mnemonic, first, second) in [
        ("MULU.L", 0x4c00, 0),
        ("MULS.L", 0x4c00, 0x0800),
        ("DIVU.L", 0x4c40, 0),
        ("DIVS.L", 0x4c40, 0x0800),
    ] {
        let reg = "reg1.classes0+12";
        let (program, remainder) = if mnemonic.starts_with("DIV") {
            (LONG_PAIR, format!(",{reg}"))
        } else {
            (TRANSFER, String::new())
        };
        let reg_low = format!("{reg}{mask}7");
        let reg_bank = format!("{reg}{shift}3");
        let mut add = |shape: &str,
                       ea_match: &str,
                       mode: u16,
                       ea_low: &str,
                       ea_bank: &str,
                       extension: &str| {
            let prefix = current_vector::encoding_prefix(ea_match, extension);
            selectors.push(ModeSelectorDescriptor {
                owner: owner.clone(), mnemonic: mnemonic.into(), shape_key: shape.into(), mode_key: "semantic".into(),
                operand_plan: format!("{prefix}{program}{sep}{literal}{},{ea_low},{literal}{second},{reg_low},{reg_bank},{ea_bank}{remainder}{extension}", first|mode),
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
    // Core 13020 selects Dh with all five low bits for both multiplies.
    // The same field selects the independent remainder for division.
    for (mnemonic, first, second) in [
        ("MULU.L", 0x4c00, 0x0400),
        ("MULS.L", 0x4c00, 0x0c00),
        ("DIVU.L", 0x4c40, 0x0400),
        ("DIVS.L", 0x4c40, 0x0c00),
        ("DIVUL.L", 0x4c40, 0x0000),
        ("DIVSL.L", 0x4c40, 0x0800),
    ] {
        let high = "call_arg_register1.arg0.classes0+12";
        let low = "call_arg_register1.arg1.classes0+12";
        let guard = "call_arg_register_sequence1.arg0.arg1.classes0+12.distinct.callee=pair";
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
    for mnemonic in ["MULS.L", "DIVU.L", "DIVS.L", "MULU.L", "DIVUL.L", "DIVSL.L"] {
        selectors.push(ModeSelectorDescriptor {
            owner: owner.clone(),
            mnemonic: mnemonic.into(),
            shape_key: "register_direct|direct_direct|immediate_direct".into(),
            mode_key: "semantic".into(),
            operand_plan: format!("{MODE_SELECTOR_PLAN_SEMANTIC_REJECT_PREFIX}{DIAG_CURRENT_LONG_PAIR}{sep}call_arg_register1.arg0.classes0+12,call_arg_register1.arg1.classes0+12"),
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
                    "{MODE_SELECTOR_PLAN_SEMANTIC_REJECT_PREFIX}{DIAG_CURRENT_LONG_PAIR}{sep}{literal}0"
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
