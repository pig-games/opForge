// SPDX-License-Identifier: GPL-3.0-or-later
//! BANK is an integer prefix. The current decoder fixes bits 7:6 to zero.
//! Keep the scalar register-bank projections in the CPU package, not the VM.
use super::*;
use crate::families::m68k::package_programs::{ENCODING_MOVEQ, VALUE_NORMALIZED_INPUT};

const THREE_BANK: &str = "enc.m68080.bank-three";
const IMM_LONG_0: &str = "enc.template.immediate-long-field-0";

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
        id: THREE_BANK.into(),
        kind: SemanticProgramKind::Encoding,
        program: compile_encoding_program(&[EncodingStep::Fields {
            base: 0x7100,
            width: 2,
            endian: EncodingEndian::Big,
            fields: vec![
                field(0, 2, 2),
                field(1, 0, 2),
                field(2, 4, 2),
                field(3, 9, 3),
            ],
        }])?,
    })
}

fn reg(slot: usize, class: u16) -> String {
    format!("reg{slot}.class{class}")
}
fn low(slot: usize, class: u16) -> String {
    format!(
        "{}{MODE_SELECTOR_PLAN_REGISTER_INDEX_MASK_SUFFIX}7",
        reg(slot, class)
    )
}
fn bank(slot: usize, class: u16) -> String {
    format!(
        "{}{MODE_SELECTOR_PLAN_REGISTER_INDEX_SHIFT_SUFFIX}3",
        reg(slot, class)
    )
}
fn xor(left: usize, lc: u16, right: usize, rc: u16, shift: u8, mask: u8) -> String {
    format!(
        "{}{left}.class{lc}.with{right}.class{rc}.shr{shift}.and{mask}",
        package::MODE_SELECTOR_PLAN_REGISTER_INDEX_XOR_PREFIX
    )
}

pub(super) fn selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let mut result = Vec::new();
    let sep = MODE_SELECTOR_PLAN_INPUT_SEPARATOR;
    let lit = MODE_SELECTOR_PLAN_LITERAL_PREFIX;
    let seq = MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX;
    let mut add = |name: &str, shape: &str, guard: &str, plan: &str| {
        result.push(ModeSelectorDescriptor {
            owner: owner.clone(),
            mnemonic: name.into(),
            shape_key: shape.into(),
            mode_key: "semantic".into(),
            operand_plan: format!("{seq}match:_{sep}{guard};{plan}"),
            priority: 0,
            unstable_widen: false,
            width_rank: 0,
        })
    };
    let prefix = |a: &str, b: &str| format!("encode:{PARAM_BANK_PREFIX}{sep}{lit}28928,{a},{b};");
    let z = format!("{lit}0");
    let unary_prefix = prefix(&bank(0, 12), &bank(0, 12));
    for (name, base) in [
        ("CLR.B", 0x4200),
        ("CLR.W", 0x4240),
        ("CLR.L", 0x4280),
        ("NEG.B", 0x4400),
        ("NEG.W", 0x4440),
        ("NEG.L", 0x4480),
        ("NOT.B", 0x4600),
        ("NOT.W", 0x4640),
        ("NOT.L", 0x4680),
        ("TST.B", 0x4a00),
        ("TST.W", 0x4a40),
        ("TST.L", 0x4a80),
        ("SWAP", 0x4840),
        ("EXT.W", 0x4880),
        ("EXT.L", 0x48c0),
        ("EXTB.L", 0x49c0),
    ] {
        add(
            name,
            "register",
            &reg(0, 12),
            &format!(
                "{unary_prefix}encode:{PARAM_FIELD_0}{sep}{lit}{base},{}",
                low(0, 12)
            ),
        );
    }
    // DBcc reads and writes the same counter. Mirror its bank in AA and BB.
    for (name, base, width) in counters::integer() {
        add(
            &name,
            "register_direct",
            &reg(0, 12),
            &format!(
                "{unary_prefix}encode:{PARAM_FIELD_0}{sep}{lit}{base},{};{}",
                low(0, 12),
                width.fixup(true)
            ),
        );
    }
    let dest_prefix = prefix(&bank(1, 12), &bank(1, 12));
    // CMP.L Bn,Dn has only one banked data-register field: BANK mirrors
    // that destination into AA/BB, while the opcode selects the B source.
    add(
        "CMP.L",
        "register_register",
        &format!("{},{}", reg(0, 11), reg(1, 12)),
        &format!(
            "{dest_prefix}encode:{PARAM_FIELDS_0_9}{sep}{lit}{},{},{}",
            0xc180,
            low(0, 11),
            low(1, 12)
        ),
    );
    add("MOVEQ","immediate_register",&format!("expr0,{}",reg(1,12)),&format!("{dest_prefix}encode:{ENCODING_MOVEQ}{sep}{MODE_SELECTOR_PLAN_REQUIRED_VALUE_PROGRAM_PREFIX}{VALUE_NORMALIZED_INPUT}:expr0,{}",low(1,12)));
    for (name, base, field) in [
        ("ADDIW.L", 0x06c0, 0),
        ("CMPIW.L", 0x4e00, 0),
        ("MOVIW.L", 0x303d, 9),
    ] {
        let program = if field == 0 {
            PARAM_IMMEDIATE_WORD_FIELD_0
        } else {
            PARAM_IMMEDIATE_WORD_FIELD_9
        };
        add(
            name,
            "immediate_register",
            &format!("expr0,{}", reg(1, 12)),
            &format!(
                "{dest_prefix}encode:{program}{sep}{lit}{base},expr0,{}",
                low(1, 12)
            ),
        );
    }
    for (name, move_base, alu_size) in [("B", 0x1000, 0), ("W", 0x3000, 0x40), ("L", 0x2000, 0x80)]
    {
        for (src, dst) in [(0, 12), (12, 0), (12, 12)] {
            let guard = format!("{},{}", reg(0, src), reg(1, dst));
            let p = prefix(&bank(0, src), &bank(1, dst));
            // INT 285/287/289 put the EOR source in REG and its target
            // in EA. BANK still extends source with AA and target with BB.
            add(
                &format!("EOR.{name}"),
                "register_register",
                &guard,
                &format!(
                    "{p}encode:{PARAM_FIELDS_0_9}{sep}{lit}{},{},{}",
                    0xb100 + alu_size,
                    low(1, dst),
                    low(0, src)
                ),
            );
            add(
                &format!("MOVE.{name}"),
                "register_register",
                &guard,
                &format!(
                    "{p}encode:{PARAM_FIELDS_0_9}{sep}{lit}{move_base},{},{}",
                    low(0, src),
                    low(1, dst)
                ),
            );
            for (op, base) in [
                ("ADD", 0xd000),
                ("SUB", 0x9000),
                ("CMP", 0xb000),
                ("AND", 0xc000),
                ("OR", 0x8000),
            ] {
                add(
                    &format!("{op}.{name}"),
                    "register_register",
                    &guard,
                    &format!(
                        "{p}encode:{PARAM_FIELDS_0_9}{sep}{lit}{},{},{}",
                        base + alu_size,
                        low(0, src),
                        low(1, dst)
                    ),
                );
            }
        }
        for (mode, projection) in [
            (0x10, MODE_SELECTOR_PLAN_INDIRECT_REGISTER_PREFIX),
            (0x18, MODE_SELECTOR_PLAN_UNARY_PLUS_INDIRECT_REGISTER_PREFIX),
            (
                0x20,
                MODE_SELECTOR_PLAN_UNARY_MINUS_INDIRECT_REGISTER_PREFIX,
            ),
        ] {
            let from_memory = format!("{projection}0.class1");
            let to_memory = format!("{projection}1.class1");
            // INT 250. A memory source leaves AA clear. REG selects
            // the data destination through BB, including CMP.
            let read_prefix = prefix(&z, &bank(1, 12));
            let read_guard = format!("{from_memory},{}", reg(1, 12));
            for (op, base) in [
                ("MOVE", move_base),
                ("ADD", 0xd000 | alu_size),
                ("SUB", 0x9000 | alu_size),
                ("CMP", 0xb000 | alu_size),
                ("AND", 0xc000 | alu_size),
                ("OR", 0x8000 | alu_size),
            ] {
                add(
                    &format!("{op}.{name}"),
                    "direct_register",
                    &read_guard,
                    &format!(
                        "{read_prefix}encode:{PARAM_FIELDS_0_9}{sep}{lit}{},{from_memory},{}",
                        base | mode,
                        low(1, 12)
                    ),
                );
            }
            // Integer operations to memory keep Dn in bits 11–9.
            // MOVE swaps the fields. All use AA for the data source.
            let write_prefix = prefix(&bank(0, 12), &z);
            let write_guard = format!("{to_memory},{}", reg(0, 12));
            let source = low(0, 12);
            for (op, base, lo, hi) in [
                ("MOVE", move_base | (mode << 3), &source, &to_memory),
                ("ADD", 0xd100 | alu_size | mode, &to_memory, &source),
                ("SUB", 0x9100 | alu_size | mode, &to_memory, &source),
                ("AND", 0xc100 | alu_size | mode, &to_memory, &source),
                ("OR", 0x8100 | alu_size | mode, &to_memory, &source),
                ("EOR", 0xb100 | alu_size | mode, &to_memory, &source),
            ] {
                add(
                    &format!("{op}.{name}"),
                    "register_direct",
                    &write_guard,
                    &format!("{write_prefix}encode:{PARAM_FIELDS_0_9}{sep}{lit}{base},{lo},{hi}"),
                );
            }
        }
        // BANK's third register is the XOR of the two destination identities.
        for src in [0, 12] {
            for dst in [0, 12] {
                for third in [0, 12] {
                    let p = format!(
                        "encode:{THREE_BANK}{sep}{},{},{},{};",
                        bank(0, src),
                        bank(1, dst),
                        xor(1, dst, 2, third, 3, 3),
                        xor(1, dst, 2, third, 0, 7)
                    );
                    let guard = format!("{},{},{}", reg(0, src), reg(1, dst), reg(2, third));
                    for (op, base) in [
                        ("ADD", 0xd000),
                        ("SUB", 0x9000),
                        ("AND", 0xc000),
                        ("OR", 0x8000),
                    ] {
                        add(
                            &format!("{op}.{name}"),
                            "register_register_register",
                            &guard,
                            &format!(
                                "{p}encode:{PARAM_FIELDS_0_9}{sep}{lit}{},{},{}",
                                base + alu_size,
                                low(0, src),
                                low(1, dst)
                            ),
                        );
                    }
                }
            }
        }
    }
    for dst in [0, 12] {
        for third in [0, 12] {
            let guard = format!("expr0,{},{}", reg(1, dst), reg(2, third));
            let p = format!(
                "encode:{THREE_BANK}{sep}{z},{},{},{};",
                bank(1, dst),
                xor(1, dst, 2, third, 3, 3),
                xor(1, dst, 2, third, 0, 7)
            );
            for (op, base) in [
                ("ADD.L", 0x0680),
                ("SUB.L", 0x0480),
                ("AND.L", 0x0280),
                ("OR.L", 0x0080),
            ] {
                add(
                    op,
                    "immediate_register_register",
                    &guard,
                    &format!(
                        "{p}encode:{IMM_LONG_0}{sep}{lit}{base},expr0,{}",
                        low(1, dst)
                    ),
                );
            }
            // An immediate shift has one encoded register, mirrored into AA/BB.
            let p = format!(
                "encode:{THREE_BANK}{sep}{},{},{},{};",
                bank(1, dst),
                bank(1, dst),
                xor(1, dst, 2, third, 3, 3),
                xor(1, dst, 2, third, 0, 7)
            );
            for (op, base) in [
                ("LSL.L", 0xe188),
                ("LSR.L", 0xe088),
                ("ASL.L", 0xe180),
                ("ASR.L", 0xe080),
            ] {
                add(op,"immediate_register_register",&guard,&format!("{p}encode:{PARAM_FIELDS_9_0}{sep}{lit}{base},{MODE_SELECTOR_PLAN_REQUIRED_VALUE_PROGRAM_PREFIX}{VALUE_PACKED_THREE_BIT_COUNT}:expr0,{}",low(1,dst)));
            }
        }
    }
    result
}
