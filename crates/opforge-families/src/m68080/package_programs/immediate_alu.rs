// SPDX-License-Identifier: GPL-3.0-or-later
//! Native ALU immediate-source encodings remain distinct from ADDI/CMPI/etc.
use super::*;

pub(super) fn selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let mut selectors = Vec::new();
    for (name, base) in [
        ("ADD", 0xd000),
        ("SUB", 0x9000),
        ("CMP", 0xb000),
        ("AND", 0xc000),
        ("OR", 0x8000),
    ] {
        for (size, size_bits, program) in [
            ("B", 0, "enc.template.immediate-byte-field-9"),
            ("W", 0x40, "enc.template.immediate-word-field-9"),
            ("L", 0x80, "enc.template.immediate-long-field-9"),
        ] {
            selectors.push(ModeSelectorDescriptor {
                owner: owner.clone(), mnemonic: format!("{name}.{size}"), shape_key: "immediate_register".into(), mode_key: "semantic".into(),
                operand_plan: format!("{MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX}{program}{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}{MODE_SELECTOR_PLAN_LITERAL_PREFIX}{},expr0,reg1.class0", base+size_bits+0x3c),
                priority: 8, unstable_widen: false, width_rank: 0,
            });
        }
    }
    selectors
}
