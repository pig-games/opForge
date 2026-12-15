// SPDX-License-Identifier: GPL-3.0-or-later
//! 68080 d16(PC) data sources and PC-relative modifying unary operations.
use super::*;
use crate::m68k::package_programs::FIXUP_ABSOLUTE_LONG;

const FIELD_9: &str = "enc.template.field-9";

fn selector(mnemonic: &str, shape: &str, plan: String) -> ModeSelectorDescriptor {
    ModeSelectorDescriptor {
        owner: ScopedOwner::Cpu("m68080".into()),
        mnemonic: mnemonic.into(),
        shape_key: shape.into(),
        mode_key: "semantic".into(),
        operand_plan: plan,
        priority: 8,
        unstable_widen: false,
        width_rank: 0,
    }
}

fn source() -> String {
    format!("{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_REGISTER_PREFIX}0{MODE_SELECTOR_PLAN_TUPLE_ITEM_SEPARATOR}1.class8,{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_ARITY_PREFIX}0.value2")
}

fn displacement() -> String {
    format!("{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_VALUE_PREFIX}0{MODE_SELECTOR_PLAN_TUPLE_ITEM_SEPARATOR}0")
}

fn source_fixup() -> String {
    format!(
        "fixup:{FIXUP_PC_WORD}{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}{}",
        displacement()
    )
}

pub(super) fn selectors() -> Vec<ModeSelectorDescriptor> {
    let mut result = Vec::new();
    let pc = source();
    let fixup = source_fixup();
    for (name, base, class) in [
        ("MOVE.B", 0x103a, 0),
        ("MOVE.W", 0x303a, 0),
        ("MOVE.L", 0x203a, 0),
        ("MOVEA.W", 0x307a, 1),
        ("MOVEA.L", 0x207a, 1),
        ("ADDA.W", 0xd0fa, 1),
        ("ADDA.L", 0xd1fa, 1),
        ("SUBA.W", 0x90fa, 1),
        ("SUBA.L", 0x91fa, 1),
        ("CMPA.W", 0xb0fa, 1),
        ("CMPA.L", 0xb1fa, 1),
        ("MULS.W", 0xc1fa, 0),
        ("MULU.W", 0xc0fa, 0),
        ("DIVS.W", 0x81fa, 0),
        ("DIVU.W", 0x80fa, 0),
    ] {
        result.push(selector(name, "direct_register", format!("{MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX}match:_{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}{pc},reg1.class{class};encode:{FIELD_9}{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}{MODE_SELECTOR_PLAN_LITERAL_PREFIX}{base},reg1.class{class};{fixup}")));
    }
    for (name, base) in [
        ("ADD", 0xd000),
        ("SUB", 0x9000),
        ("CMP", 0xb000),
        ("AND", 0xc000),
        ("OR", 0x8000),
    ] {
        for (size, bits) in [("B", 0), ("W", 0x40), ("L", 0x80)] {
            result.push(selector(&format!("{name}.{size}"), "direct_register", format!("{MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX}match:_{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}{pc},reg1.class0;encode:{FIELD_9}{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}{MODE_SELECTOR_PLAN_LITERAL_PREFIX}{},reg1.class0;{fixup}", base+bits+0x3a)));
        }
    }
    for (name, base) in [("CLR", 0x4200), ("TST", 0x4a00), ("NOT", 0x4600)] {
        for (size, bits) in [("B", 0), ("W", 0x40), ("L", 0x80)] {
            result.push(selector(&format!("{name}.{size}"), "direct", format!("{MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX}match:_{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}{pc};encode:{PARAM_SCALAR_WORD}{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}{MODE_SELECTOR_PLAN_LITERAL_PREFIX}{};{fixup}",base+bits+0x3a)));
        }
    }
    for (name, base) in [("MOVE.B", 0x1000), ("MOVE.W", 0x3000), ("MOVE.L", 0x2000)] {
        for (bits, destination) in [
            (
                0x80,
                format!("{MODE_SELECTOR_PLAN_INDIRECT_REGISTER_PREFIX}1.class1"),
            ),
            (
                0xc0,
                format!("{MODE_SELECTOR_PLAN_UNARY_PLUS_INDIRECT_REGISTER_PREFIX}1.class1"),
            ),
            (
                0x100,
                format!("{MODE_SELECTOR_PLAN_UNARY_MINUS_INDIRECT_REGISTER_PREFIX}1.class1"),
            ),
        ] {
            result.push(selector(name, "direct_direct", format!("{MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX}match:_{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}{pc},{destination};encode:{FIELD_9}{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}{MODE_SELECTOR_PLAN_LITERAL_PREFIX}{},{destination};{fixup}",base+bits+0x3a)));
        }
        let destination_register = format!("{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_REGISTER_PREFIX}1{MODE_SELECTOR_PLAN_TUPLE_ITEM_SEPARATOR}1.class1");
        let destination_value = format!("{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_VALUE_PREFIX}1{MODE_SELECTOR_PLAN_TUPLE_ITEM_SEPARATOR}0");
        result.push(selector(name, "direct_direct", format!("{MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX}match:_{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}{pc},{destination_register},{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_ARITY_PREFIX}1.value2;encode:{FIELD_9}{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}{MODE_SELECTOR_PLAN_LITERAL_PREFIX}{},{destination_register};{fixup};encode:{PARAM_SCALAR_WORD}{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}{destination_value}",base+0x17a)));
        for (destination_match, destination_value) in [
            ("target:expr1".into(), "target:expr1".into()),
            (format!("{MODE_SELECTOR_PLAN_MEMBER_SHAPE_PREFIX}1{MODE_SELECTOR_PLAN_MEMBER_FIELD_SEPARATOR}L"),format!("{MODE_SELECTOR_PLAN_MEMBER_PREFIX}1{MODE_SELECTOR_PLAN_MEMBER_FIELD_SEPARATOR}L")),
        ] {
            result.push(selector(name, "direct_direct", format!("{MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX}match:_{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}{pc},{destination_match};encode:{PARAM_SCALAR_WORD}{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}{MODE_SELECTOR_PLAN_LITERAL_PREFIX}{};{fixup};fixup:{FIXUP_ABSOLUTE_LONG}{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}{destination_value}",base+0x3fa)));
        }
    }
    result
}
