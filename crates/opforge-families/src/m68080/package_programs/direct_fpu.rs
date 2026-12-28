// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Portable encoders for the Apollo coprocessor-ID-6 FPU forms.

use package::{
    compile_encoding_program, compile_fixup_program, compile_value_program, EncodingEndian,
    EncodingFieldSpec, EncodingStep, FixupBase, FixupEncodingStep, FixupRange,
    ModeSelectorDescriptor, OpcpuCodecError, PortableRelocationKind, SemanticProgramDescriptor,
    SemanticProgramKind, UnresolvedValuePolicy, ValueConstraint, ValueProgramDescriptor,
    ValueProgramSource, MODE_SELECTOR_PLAN_INDIRECT_REGISTER_PREFIX,
    MODE_SELECTOR_PLAN_INDIRECT_TUPLE_ARITY_PREFIX,
    MODE_SELECTOR_PLAN_INDIRECT_TUPLE_REGISTER_PREFIX,
    MODE_SELECTOR_PLAN_INDIRECT_TUPLE_VALUE_PREFIX, MODE_SELECTOR_PLAN_INPUT_SEPARATOR,
    MODE_SELECTOR_PLAN_LITERAL_PREFIX, MODE_SELECTOR_PLAN_MEMBER_FIELD_SEPARATOR,
    MODE_SELECTOR_PLAN_MEMBER_PREFIX, MODE_SELECTOR_PLAN_MEMBER_SHAPE_PREFIX,
    MODE_SELECTOR_PLAN_REGISTER_INDEX_MASK_SUFFIX, MODE_SELECTOR_PLAN_REGISTER_INDEX_SHIFT_SUFFIX,
    MODE_SELECTOR_PLAN_REQUIRED_VALUE_PROGRAM_PREFIX, MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX,
    MODE_SELECTOR_PLAN_STATE_REQUIRE_PREFIX, MODE_SELECTOR_PLAN_TUPLE_ITEM_SEPARATOR,
    MODE_SELECTOR_PLAN_UNARY_MINUS_INDIRECT_REGISTER_PREFIX,
    MODE_SELECTOR_PLAN_UNARY_PLUS_INDIRECT_REGISTER_PREFIX, VALUE_VM_OPCODE_VERSION_V1,
};
use types::hierarchy::ScopedOwner;

use super::super::{
    DIRECT_FPU_FIRST_WORD, DIRECT_FPU_OPCODES, DIRECT_FPU_REGISTER_FORMAT, DIRECT_FPU_SIZES,
};
use super::{
    PARAM_INTEGER_IEEE_DOUBLE, PARAM_INTEGER_IEEE_SINGLE, PARAM_SCALAR_LONG, PARAM_SCALAR_WORD,
};
use crate::families::m68k::package_programs::FIXUP_PC_WORD;

const PARAM_DIRECT_FPU_REGISTER_FIRST: &str = "enc.m68080.direct-fpu-register-words";
const PARAM_DIRECT_FPU_FIRST: &str = "enc.m68080.direct-fpu-memory-words";
pub(super) const PARAM_DIRECT_FPU_PC_INDEX: &str = "enc.m68080.direct-fpu-pc-index";
pub(super) const FIXUP_DIRECT_FPU_DISPLACEMENT: &str = "fix.m68080.direct-fpu-displacement";

pub(super) fn semantic_programs(
    owner: &ScopedOwner,
) -> Result<Vec<SemanticProgramDescriptor>, OpcpuCodecError> {
    let field = |input, shift, bits| EncodingFieldSpec {
        input,
        shift,
        bits,
        min: 0,
        max: (1 << bits) - 1,
    };
    let direct_fpu_words = |id: &str, fields, second_input| -> Result<_, OpcpuCodecError> {
        Ok(SemanticProgramDescriptor {
            owner: owner.clone(),
            id: id.to_string(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[
                EncodingStep::InputFields {
                    base_input: 0,
                    width: 2,
                    endian: EncodingEndian::Big,
                    fields,
                },
                EncodingStep::InputFields {
                    base_input: second_input,
                    width: 2,
                    endian: EncodingEndian::Big,
                    fields: vec![
                        field(second_input + 1, 12, 4),
                        field(second_input + 2, 8, 4),
                    ],
                },
            ])?,
        })
    };
    Ok(vec![
        direct_fpu_words(
            PARAM_DIRECT_FPU_REGISTER_FIRST,
            vec![
                field(1, 7, 1),
                field(2, 6, 1),
                field(3, 0, 5),
                field(4, 8, 1),
            ],
            5,
        )?,
        direct_fpu_words(
            PARAM_DIRECT_FPU_FIRST,
            vec![field(1, 7, 1), field(2, 6, 1), field(3, 0, 3)],
            4,
        )?,
        SemanticProgramDescriptor {
            owner: owner.clone(),
            id: PARAM_DIRECT_FPU_PC_INDEX.to_string(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[EncodingStep::Fields {
                base: 0,
                width: 1,
                endian: EncodingEndian::Big,
                fields: vec![
                    field(0, 4, 3),
                    field(1, 7, 1),
                    field(2, 3, 1),
                    field(3, 1, 2),
                ],
            }])?,
        },
        SemanticProgramDescriptor {
            owner: owner.clone(),
            id: FIXUP_DIRECT_FPU_DISPLACEMENT.to_string(),
            kind: SemanticProgramKind::Fixup,
            program: compile_fixup_program(&[FixupEncodingStep {
                input: 0,
                width: 2,
                endian: EncodingEndian::Big,
                base: FixupBase::Value,
                range: FixupRange::Signed,
                unresolved: UnresolvedValuePolicy::Placeholder(0),
                relocation: PortableRelocationKind::None,
                transform: None,
            }])?,
        },
    ])
}

// Compose the PRM opcode words with the same EA extension programs used by AMMX.
pub(super) fn mode_selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let literal = MODE_SELECTOR_PLAN_LITERAL_PREFIX;
    let sep = MODE_SELECTOR_PLAN_INPUT_SEPARATOR;
    let tuple_item = MODE_SELECTOR_PLAN_TUPLE_ITEM_SEPARATOR;
    let register_form = "register_register_register";
    let displacement = format!("{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_VALUE_PREFIX}0{tuple_item}0");
    let mut selectors = Vec::new();

    for &(base, opcode) in DIRECT_FPU_OPCODES {
        let middle = "reg1.class2";
        let dest = "reg2.class2";
        let high = |reg: &str| format!("{reg}{MODE_SELECTOR_PLAN_REGISTER_INDEX_SHIFT_SUFFIX}4");
        let low = |reg: &str| format!("{reg}{MODE_SELECTOR_PLAN_REGISTER_INDEX_MASK_SUFFIX}15");
        let middle_high = high(middle);
        let middle_low = low(middle);
        let dest_high = high(dest);
        let dest_low = low(dest);
        let mut add_form = |mnemonic: &str,
                            form: &str,
                            matches: &str,
                            first,
                            source: &str,
                            second,
                            extension: &str| {
            let first_program = if form == register_form {
                PARAM_DIRECT_FPU_REGISTER_FIRST
            } else {
                PARAM_DIRECT_FPU_FIRST
            };
            selectors.push(ModeSelectorDescriptor {
                owner:owner.clone(), mnemonic: mnemonic.to_string(), shape_key:form.to_string(),mode_key:"semantic".to_string(),
                operand_plan:format!("{MODE_SELECTOR_PLAN_STATE_REQUIRE_PREFIX}m68k.fpu_target=4?encoding.fpu-disabled.m68080;{MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX}match:_{sep}{matches},{middle},{dest};encode:{first_program}{sep}{literal}{first},{middle_high},{dest_high},{source},{literal}{second},{middle_low},{dest_low}{extension}"),
                priority:100,unstable_widen:false,width_rank:0,
            });
        };
        let source = "reg0.class2";
        add_form(
            base,
            register_form,
            source,
            DIRECT_FPU_FIRST_WORD,
            &format!("{},{}", low(source), high(source)),
            DIRECT_FPU_REGISTER_FORMAT | opcode,
            "",
        );
        for &(suffix, size) in DIRECT_FPU_SIZES {
            let mnemonic = format!("{base}.{suffix}");
            let second = (size << 5) | opcode;
            let first = DIRECT_FPU_FIRST_WORD;
            let direct = "direct_register_register";
            if suffix != "D" {
                add_form(
                    &mnemonic,
                    register_form,
                    "reg0.class0",
                    first,
                    &format!("reg0.class0,{literal}0"),
                    second,
                    "",
                );
            }
            let immediate_program = match suffix {
                "L" => PARAM_SCALAR_LONG,
                "S" => PARAM_INTEGER_IEEE_SINGLE,
                "D" => PARAM_INTEGER_IEEE_DOUBLE,
                _ => unreachable!(),
            };
            add_form(
                &mnemonic,
                "immediate_register_register",
                "expr0",
                first | 0x3c,
                &format!("{literal}4"),
                second,
                &format!(";encode:{immediate_program}{sep}expr0"),
            );
            for (width, mode, scalar) in [
                ("W", 0x38, PARAM_SCALAR_WORD),
                ("L", 0x39, PARAM_SCALAR_LONG),
            ] {
                let binding=format!("{MODE_SELECTOR_PLAN_MEMBER_SHAPE_PREFIX}0{MODE_SELECTOR_PLAN_MEMBER_FIELD_SEPARATOR}{width}");
                let value=format!("{MODE_SELECTOR_PLAN_MEMBER_PREFIX}0{MODE_SELECTOR_PLAN_MEMBER_FIELD_SEPARATOR}{width}");
                add_form(
                    &mnemonic,
                    direct,
                    &binding,
                    first | mode,
                    &format!("{literal}{}", mode & 7),
                    second,
                    &format!(";encode:{scalar}{sep}{value}"),
                );
            }
            for (prefix, mode) in [
                (MODE_SELECTOR_PLAN_INDIRECT_REGISTER_PREFIX, 0x10),
                (MODE_SELECTOR_PLAN_UNARY_PLUS_INDIRECT_REGISTER_PREFIX, 0x18),
                (
                    MODE_SELECTOR_PLAN_UNARY_MINUS_INDIRECT_REGISTER_PREFIX,
                    0x20,
                ),
            ] {
                let register = format!("{prefix}0.class1");
                add_form(
                    &mnemonic,
                    direct,
                    &register,
                    first | mode,
                    &register,
                    second,
                    "",
                );
            }
            for address_class in [1, 8] {
                let pc = address_class == 8;
                let base_reg=format!("{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_REGISTER_PREFIX}0{tuple_item}1.class{address_class}");
                let (mode, fixup, source) = if pc {
                    (0x3a, FIXUP_PC_WORD, format!("{literal}2"))
                } else {
                    (0x28, FIXUP_DIRECT_FPU_DISPLACEMENT, base_reg.clone())
                };
                let matches=format!("{base_reg},{displacement},{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_ARITY_PREFIX}0.value2");
                add_form(
                    &mnemonic,
                    direct,
                    &matches,
                    first | mode,
                    &source,
                    second,
                    &format!(";fixup:{fixup}{sep}{displacement}"),
                );
                for (index_class, index_long, qualifier) in
                    [(0, 0, "W"), (0, 1, "L"), (1, 0, "W"), (1, 1, "L")]
                {
                    for ea in super::current_vector::brief_index_forms(
                        0,
                        address_class,
                        index_class,
                        index_long,
                        qualifier,
                    ) {
                        add_form(
                            &mnemonic,
                            direct,
                            &ea.matches,
                            first | ea.mode,
                            &ea.low,
                            second,
                            &ea.extension,
                        );
                    }
                }
            }
            for ea in super::current_vector::banked_memory_forms(0) {
                add_form(
                    &mnemonic,
                    direct,
                    &ea.matches,
                    first | 0x100 | ea.mode,
                    &ea.low,
                    second,
                    &ea.extension,
                );
            }
            for ea in super::current_vector::full_memory_forms(0, false) {
                add_form(
                    &mnemonic,
                    direct,
                    &ea.matches,
                    first | ea.mode,
                    &ea.low,
                    second,
                    &ea.extension,
                );
            }
        }
    }
    selectors.extend(transfer_selectors(owner));
    selectors.extend(multiple_selectors(owner));
    selectors
}

fn transfer_selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let literal = MODE_SELECTOR_PLAN_LITERAL_PREFIX;
    let sep = MODE_SELECTOR_PLAN_INPUT_SEPARATOR;
    let item = MODE_SELECTOR_PLAN_TUPLE_ITEM_SEPARATOR;
    let mut selectors = Vec::new();
    let specs = [
        ("FLOAD", 1, None),
        ("FSTORE", 2, None),
        ("FSTORERZ", 2, None),
        ("FSTOREURZ", 2, None),
    ]
    .into_iter()
    .chain(
        crate::m68080::CURRENT_FPU_UNARY_SUBOPS
            .iter()
            .map(|&(name, subop)| (name, 0x0d, Some(subop))),
    );
    for (base, opcode, subop) in specs {
        let unary = subop.is_some();
        let store = matches!(base, "FSTORE" | "FSTORERZ" | "FSTOREURZ");
        let rounded = matches!(base, "FSTORERZ" | "FSTOREURZ");
        let test = base == "FTST";
        let (ea, fp, direct) = if store {
            (1, 0, "register_direct")
        } else if test {
            (0, 0, "direct")
        } else {
            (0, 1, "direct_register")
        };
        let classes: &[u16] = if test {
            &[0]
        } else {
            &[crate::m68080::CURRENT_FP_CLASS]
        };
        for &class in classes {
            let register = format!("reg{fp}.class{class}");
            let high = if test {
                format!("{literal}0")
            } else {
                format!("{register}{MODE_SELECTOR_PLAN_REGISTER_INDEX_SHIFT_SUFFIX}4")
            };
            let low = if test {
                format!("{literal}0")
            } else {
                format!("{register}{MODE_SELECTOR_PLAN_REGISTER_INDEX_MASK_SUFFIX}15")
            };
            let (field_b_high, field_b_low, field_d_high, field_d_low) = if let Some(subop) = subop
            {
                (
                    format!("{literal}0"),
                    format!("{literal}{subop}"),
                    high.clone(),
                    low.clone(),
                )
            } else {
                (
                    high.clone(),
                    low.clone(),
                    format!("{literal}0"),
                    format!("{literal}0"),
                )
            };
            let register_match = if test {
                String::new()
            } else {
                format!(",{register}")
            };
            if unary || base == "FLOAD" {
                {
                    let source_class = crate::m68080::CURRENT_FP_CLASS;
                    let source = format!("reg0.class{source_class}");
                    let source_low =
                        format!("{source}{MODE_SELECTOR_PLAN_REGISTER_INDEX_MASK_SUFFIX}15");
                    let source_high =
                        format!("{source}{MODE_SELECTOR_PLAN_REGISTER_INDEX_SHIFT_SUFFIX}4");
                    let mnemonics = if base == "FLOAD" {
                        &["FLOAD", "FLOAD.D"][..]
                    } else {
                        &[base][..]
                    };
                    for &mnemonic in mnemonics {
                        selectors.push(ModeSelectorDescriptor {
                            owner:owner.clone(), mnemonic:mnemonic.to_string(),
                            shape_key:if test { "register" } else { "register_register" }.to_string(),
                            mode_key:"semantic".to_string(),
                            operand_plan:format!("{MODE_SELECTOR_PLAN_STATE_REQUIRE_PREFIX}m68k.fpu_target=4?encoding.fpu-disabled.m68080;{MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX}match:_{sep}{source}{register_match};encode:{PARAM_DIRECT_FPU_REGISTER_FIRST}{sep}{literal}{},{field_b_high},{field_d_high},{source_low},{source_high},{literal}{},{field_b_low},{field_d_low}",DIRECT_FPU_FIRST_WORD,0xe0|opcode),
                            priority:300+class,unstable_widen:false,width_rank:0,
                        });
                    }
                }
            }
            for &(suffix, size) in DIRECT_FPU_SIZES {
                if rounded && suffix != "L" {
                    continue;
                }
                let mnemonic = format!("{base}.{suffix}");
                let second = match base {
                    "FSTORERZ" => 0x80 | opcode,
                    "FSTOREURZ" => 0xe0 | opcode,
                    _ => (size << 5) | opcode,
                };
                let mut add = |shape: &str,
                               matches: &str,
                               mode: u16,
                               input: &str,
                               extension: &str| {
                    let (program, inputs) = if matches!(shape, "register_register" | "register") {
                        (
                            PARAM_DIRECT_FPU_REGISTER_FIRST,
                            format!("{input},{literal}0"),
                        )
                    } else {
                        (PARAM_DIRECT_FPU_FIRST, input.to_string())
                    };
                    selectors.push(ModeSelectorDescriptor {
                        owner: owner.clone(),
                        mnemonic: mnemonic.clone(),
                        shape_key: shape.to_string(),
                        mode_key: "semantic".to_string(),
                        operand_plan: format!(
                            "{MODE_SELECTOR_PLAN_STATE_REQUIRE_PREFIX}m68k.fpu_target=4?encoding.fpu-disabled.m68080;{MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX}match:_{sep}{matches}{register_match};encode:{program}{sep}{literal}{},{field_b_high},{field_d_high},{inputs},{literal}{second},{field_b_low},{field_d_low}{extension}",
                            DIRECT_FPU_FIRST_WORD | mode
                        ),
                        priority: 300 + class,
                        unstable_widen: false,
                        width_rank: 0,
                    });
                };
                if suffix != "D" {
                    let data = format!("reg{ea}.class0");
                    add(
                        if test {
                            "register"
                        } else {
                            "register_register"
                        },
                        &data,
                        0,
                        &data,
                        "",
                    );
                }
                if !store {
                    let expr = format!("expr{ea}");
                    let scalar = match suffix {
                        "L" => PARAM_SCALAR_LONG,
                        "S" => PARAM_INTEGER_IEEE_SINGLE,
                        "D" => PARAM_INTEGER_IEEE_DOUBLE,
                        _ => unreachable!(),
                    };
                    add(
                        if test {
                            "immediate"
                        } else {
                            "immediate_register"
                        },
                        &expr,
                        0x3c,
                        &format!("{literal}4"),
                        &format!(";encode:{scalar}{sep}{expr}"),
                    );
                }
                for (prefix, mode) in [
                    (MODE_SELECTOR_PLAN_INDIRECT_REGISTER_PREFIX, 0x10),
                    (MODE_SELECTOR_PLAN_UNARY_PLUS_INDIRECT_REGISTER_PREFIX, 0x18),
                    (
                        MODE_SELECTOR_PLAN_UNARY_MINUS_INDIRECT_REGISTER_PREFIX,
                        0x20,
                    ),
                ] {
                    let register = format!("{prefix}{ea}.class1");
                    add(direct, &register, mode, &register, "");
                }
                for (width, mode, scalar) in [
                    ("W", 0x38, PARAM_SCALAR_WORD),
                    ("L", 0x39, PARAM_SCALAR_LONG),
                ] {
                    let binding = format!("{MODE_SELECTOR_PLAN_MEMBER_SHAPE_PREFIX}{ea}{MODE_SELECTOR_PLAN_MEMBER_FIELD_SEPARATOR}{width}");
                    let value = format!("{MODE_SELECTOR_PLAN_MEMBER_PREFIX}{ea}{MODE_SELECTOR_PLAN_MEMBER_FIELD_SEPARATOR}{width}");
                    add(
                        direct,
                        &binding,
                        mode,
                        &format!("{literal}{}", mode & 7),
                        &format!(";encode:{scalar}{sep}{value}"),
                    );
                }
                let displacement =
                    format!("{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_VALUE_PREFIX}{ea}{item}0");
                for address_class in [1, 8] {
                    let pc = address_class == 8;
                    if store && pc {
                        continue;
                    }
                    let reg = format!("{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_REGISTER_PREFIX}{ea}{item}1.class{address_class}");
                    let matches = format!("{reg},{displacement},{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_ARITY_PREFIX}{ea}.value2");
                    let (mode, input, fixup) = if pc {
                        (0x3a, format!("{literal}2"), FIXUP_PC_WORD)
                    } else {
                        (0x28, reg.clone(), FIXUP_DIRECT_FPU_DISPLACEMENT)
                    };
                    add(
                        direct,
                        &matches,
                        mode,
                        &input,
                        &format!(";fixup:{fixup}{sep}{displacement}"),
                    );
                    for (index_class, index_long, qualifier) in
                        [(0, 0, "W"), (0, 1, "L"), (1, 0, "W"), (1, 1, "L")]
                    {
                        for form in super::current_vector::brief_index_forms(
                            ea,
                            address_class,
                            index_class,
                            index_long,
                            qualifier,
                        ) {
                            add(direct, &form.matches, form.mode, &form.low, &form.extension);
                        }
                    }
                }
                for form in super::current_vector::banked_memory_forms(ea) {
                    add(
                        direct,
                        &form.matches,
                        0x100 | form.mode,
                        &form.low,
                        &form.extension,
                    );
                }
                for form in super::current_vector::full_memory_forms(ea, store) {
                    add(direct, &form.matches, form.mode, &form.low, &form.extension);
                }
            }
        }
    }
    selectors
}

pub(super) const REPEAT_HIGH: &str = "value.m68080.repeat-high";
pub(super) const REPEAT_LOW: &str = "value.m68080.repeat-low";

pub(super) fn repeat_value_programs(
    owner: &ScopedOwner,
) -> Result<Vec<ValueProgramDescriptor>, OpcpuCodecError> {
    [(REPEAT_HIGH, 4, 1), (REPEAT_LOW, 0, 4)]
        .into_iter()
        .map(|(id, lsb, bits)| {
            Ok(ValueProgramDescriptor {
                owner: owner.clone(),
                id: id.to_string(),
                opcode_version: VALUE_VM_OPCODE_VERSION_V1,
                program: compile_value_program(
                    ValueProgramSource::Input(0),
                    &[
                        ValueConstraint::InclusiveRange { min: 0, max: 31 },
                        ValueConstraint::ExtractBits { lsb, bits },
                    ],
                )?,
            })
        })
        .collect()
}

fn multiple_selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let literal = MODE_SELECTOR_PLAN_LITERAL_PREFIX;
    let sep = MODE_SELECTOR_PLAN_INPUT_SEPARATOR;
    let value = MODE_SELECTOR_PLAN_REQUIRED_VALUE_PROGRAM_PREFIX;
    let mut selectors = Vec::new();
    for (mnemonic, opcode, shape, ea, fp, repeat) in [
        ("FLOADM.D", 0x45, "direct_register_immediate", 0, 1, 2),
        ("FSTOREM.D", 0x46, "register_immediate_direct", 2, 0, 1),
    ] {
        {
            let class = crate::m68080::CURRENT_FP_CLASS;
            let register = format!("reg{fp}.class{class}");
            let high = format!("{register}{MODE_SELECTOR_PLAN_REGISTER_INDEX_SHIFT_SUFFIX}4");
            let low = format!("{register}{MODE_SELECTOR_PLAN_REGISTER_INDEX_MASK_SUFFIX}15");
            let count_high = format!("{value}{REPEAT_HIGH}:expr{repeat}");
            let count_low = format!("{value}{REPEAT_LOW}:expr{repeat}");
            for form in super::current_vector::vector_memory_forms(ea, opcode == 0x46)
                .filter(|form| matches!(form.mode, 0x10 | 0x18 | 0x20))
            {
                let address = &form.matches;
                let address_low = &form.low;
                let mode = form.mode | if form.banked { 0x100 } else { 0 };
                selectors.push(ModeSelectorDescriptor {
                    owner:owner.clone(), mnemonic: mnemonic.to_string(),shape_key:shape.to_string(),mode_key:"semantic".to_string(),
                    operand_plan:format!("{MODE_SELECTOR_PLAN_STATE_REQUIRE_PREFIX}m68k.fpu_target=4?encoding.fpu-disabled.m68080;{MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX}match:_{sep}{address},{register},{count_high};encode:{PARAM_DIRECT_FPU_FIRST}{sep}{literal}{},{high},{count_high},{address_low},{literal}{opcode},{low},{count_low}",DIRECT_FPU_FIRST_WORD|mode),
                    priority:100+class,unstable_widen:false,width_rank:0,
                });
            }
        }
    }
    selectors
}
