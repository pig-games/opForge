// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! AMMX two-word encodings with an indirect or postincrement vector EA.

use super::*;
use package::{
    MODE_SELECTOR_PLAN_INPUT_SEPARATOR as SEP, MODE_SELECTOR_PLAN_LITERAL_PREFIX as LIT,
    MODE_SELECTOR_PLAN_REGISTER_INDEX_MASK_SUFFIX as MASK,
    MODE_SELECTOR_PLAN_REGISTER_INDEX_SHIFT_SUFFIX as SHIFT,
    MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX as SEQ,
};

fn register_fields(register: &str) -> (String, String) {
    (format!("{register}{SHIFT}4"), format!("{register}{MASK}15"))
}

pub(super) fn selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let mut result = Vec::new();
    let zero = format!("{LIT}0");
    let unused = (zero.clone(), zero.clone());
    for address_class in [1, 5] {
        let a = u16::from(address_class == 5);
        for (mode, prefix) in [
            (2, MODE_SELECTOR_PLAN_INDIRECT_REGISTER_PREFIX),
            (3, MODE_SELECTOR_PLAN_UNARY_PLUS_INDIRECT_REGISTER_PREFIX),
        ] {
            let src = format!("{prefix}0.class{address_class}");
            let dst = format!("{prefix}2.class{address_class}");
            // The EA occupies the low six bits of word one, even for stores.
            // B and D each split across the two words.
            let mut add = |mnemonic: &str,
                           opcode: u16,
                           shape: &str,
                           inputs: String,
                           ea: &str,
                           (bh, bl): &(String, String),
                           (dh, dl): &(String, String)| {
                result.push(ModeSelectorDescriptor {
                    owner: owner.clone(),
                    mnemonic: mnemonic.into(),
                    shape_key: shape.into(),
                    mode_key: "semantic".into(),
                    operand_plan: format!(
                        "{SEQ}match:_{SEP}{inputs};encode:{PARAM_AMMX_VEA_BASE_FIRST}{SEP}{LIT}{a},{bh},{dh},{LIT}{mode},{ea};encode:{PARAM_AMMX_THREE_REGISTER_SECOND}{SEP}{LIT}{opcode},{bl},{dl}"
                    ),
                    priority: result.len() as u16,
                    unstable_widen: false,
                    width_rank: 0,
                });
            };
            for class in [0, 4] {
                let r0 = format!("reg0.class{class}");
                let r1 = format!("reg1.class{class}");
                let pair = format!("{MODE_SELECTOR_PLAN_CALL_ARG_REGISTER_SEQUENCE_PREFIX}1.arg0.arg1.class{class}.align2.callee=pair");
                let first =
                    format!("{MODE_SELECTOR_PLAN_CALL_ARG_REGISTER_PREFIX}1.arg0.class{class}");
                add(
                    "UNPACK1632",
                    0x1e,
                    "direct_direct",
                    format!("{src},{pair}"),
                    &src,
                    &unused,
                    &register_fields(&first),
                );
                if mode == 3 {
                    add(
                        "LOAD",
                        1,
                        "direct_register",
                        format!("{src},{r1}"),
                        &src,
                        &unused,
                        &register_fields(&r1),
                    );
                }
                for other in [0, 4] {
                    let r2 = format!("reg2.class{other}");
                    add(
                        "PMULA",
                        0x19,
                        "direct_register_register",
                        format!("{src},{r1},{r2}"),
                        &src,
                        &register_fields(&r1),
                        &register_fields(&r2),
                    );
                    let second = format!("reg1.class{other}");
                    add(
                        "PACK3216",
                        7,
                        "register_register_direct",
                        format!("{r0},{second},{dst}"),
                        &dst,
                        &register_fields(&r0),
                        &register_fields(&second),
                    );
                }
                // Raw register spelling preserves bit 10, ignored by the mask
                // selector. Ordinary register and immediate modes stay bounded.
                add(
                    "STOREM3.RAW",
                    AMMX_STOREM3_OPCODE,
                    "register_register_direct",
                    format!("{r0},reg1.class0,{dst}"),
                    &dst,
                    &register_fields(&r0),
                    &(zero.clone(), "reg1.class0".into()),
                );
                for (shape, mask, diagnostic) in [
                    ("register_immediate_direct",
                     format!("{MODE_SELECTOR_PLAN_REQUIRED_VALUE_PROGRAM_PREFIX}{VALUE_STOREM3_MODE}:expr1"),
                     format!("{MODE_SELECTOR_PLAN_DIAGNOSTIC_SEPARATOR}{DIAG_STOREM3_MODE}")),
                    ("register_register_direct",
                     format!("{MODE_SELECTOR_PLAN_BOUNDED_REGISTER_PREFIX}1.class0.min0.max3"), String::new()),
                ] {
                    add("STOREM3", AMMX_STOREM3_OPCODE, shape, format!("{r0},{mask},{dst}"), &dst,
                        &register_fields(&r0), &(zero.clone(), format!("{mask}{diagnostic}")));
                }
            }
        }
    }
    result
}
