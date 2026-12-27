// SPDX-License-Identifier: GPL-3.0-or-later
//! Portable encoders for current 128-bit vector operations.
use super::*;
use crate::m68080::{CURRENT_VECTOR_CLASS, CURRENT_VECTOR_THREE_OPCODES};

pub(super) fn selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let literal = MODE_SELECTOR_PLAN_LITERAL_PREFIX;
    let sep = MODE_SELECTOR_PLAN_INPUT_SEPARATOR;
    let seq = MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX;
    let shift = MODE_SELECTOR_PLAN_REGISTER_INDEX_SHIFT_SUFFIX;
    let mask = MODE_SELECTOR_PLAN_REGISTER_INDEX_MASK_SUFFIX;
    let a = format!("reg0.class{CURRENT_VECTOR_CLASS}");
    let b = format!("reg1.class{CURRENT_VECTOR_CLASS}");
    let d = format!("reg2.class{CURRENT_VECTOR_CLASS}");
    let b_high = format!("{b}{shift}4");
    let d_high = format!("{d}{shift}4");
    let b_low = format!("{b}{mask}15");
    let d_low = format!("{d}{mask}15");
    let mut selectors = Vec::new();
    for &(mnemonic, opcode) in CURRENT_VECTOR_THREE_OPCODES {
        let second = format!(
            ";encode:{PARAM_AMMX_THREE_REGISTER_SECOND}{sep}{literal}{opcode},{b_low},{d_low}"
        );
        selectors.push(ModeSelectorDescriptor {
            owner: owner.clone(), mnemonic: mnemonic.into(), shape_key: "register_register_register".into(), mode_key: "semantic".into(),
            operand_plan: format!("{seq}match:_{sep}{a},{b},{d};encode:{PARAM_AMMX_THREE_REGISTER_FIRST}{sep}{a}{shift}4,{b_high},{d_high},{a}{mask}15{second}"),
            priority: 0, unstable_widen: false, width_rank: 0,
        });
        for (mode, prefix) in [
            (2, MODE_SELECTOR_PLAN_INDIRECT_REGISTER_PREFIX),
            (3, MODE_SELECTOR_PLAN_UNARY_PLUS_INDIRECT_REGISTER_PREFIX),
            (4, MODE_SELECTOR_PLAN_UNARY_MINUS_INDIRECT_REGISTER_PREFIX),
        ] {
            let ea = format!("{prefix}0.class1");
            selectors.push(ModeSelectorDescriptor {
                owner: owner.clone(), mnemonic: mnemonic.into(), shape_key: "direct_register_register".into(), mode_key: "semantic".into(),
                operand_plan: format!("{seq}match:_{sep}{ea},{b},{d};encode:{PARAM_AMMX_VEA_BASE_FIRST}{sep}{literal}0,{b_high},{d_high},{literal}{mode},{ea}{second}"),
                priority:0, unstable_widen:false, width_rank:0,
            });
        }
    }
    selectors
}
