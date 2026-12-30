// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! The AmigaOS assembler emits these programs. Only the hardware runs the probes.
use super::native_cpu_selection::run_motorola_catalog_cases;
use super::native_iterable_loops::{artifact_oracle, scratch};
use super::native_source_cases::{guest_image_for, run_declared, Case};

#[path = "native_68080_probes.rs"]
mod probes;
use probes::{arithmetic_probe_cases, bank_probe_cases, repeat_probe_cases, texture_probe_cases};

const SEED_LOADS: &[u8] = &[
    0xfe, 0x18, 0x70, 0x02, 0xfe, 0x18, 0xf0, 0x02, 0xfe, 0x98, 0x70, 0x02, 0xfe, 0x98, 0xf0, 0x02,
];

#[test]
fn m68080_native_triple_shapes_follow_the_immediate_position() {
    use crate::native_runtime_package::{prepare_package_with_names, ROW};
    let core = vm::runtime_model_core::RuntimeModelCore::from_registry(
        &engine::build_default_asm_registry(),
    )
    .unwrap();
    let resolved = core.resolve_pipeline("m68080", None).unwrap();
    let package = prepare_package_with_names(&core, &resolved).unwrap();
    let bytes = &package.bytes;
    let start = u32::from_be_bytes(bytes[16..20].try_into().unwrap()) as usize;
    let count = u32::from_be_bytes(bytes[20..24].try_into().unwrap()) as usize;
    let rows = bytes[start..start + count * ROW].as_chunks::<ROW>().0;
    // Both native classifiers split off a trailing # before checking
    // operand roles. A leading or middle # stays in the value triple.
    for (mnemonic, shape) in [
        ("dataldm", 13),
        ("addrldm", 13),
        ("vloadm", 13),
        ("floadm", 13),
        ("datastm", 11),
        ("addrstm", 11),
        ("vstorem", 11),
        ("fstorem", 11),
        ("perm", 11),
    ] {
        let mut found = false;
        for row in rows {
            let name = u16::from_be_bytes([row[0], row[1]]) as usize;
            if row[5] == 9 && package.names[name] == mnemonic {
                assert_eq!(row[3], shape, "{mnemonic}");
                found = true;
            }
        }
        assert!(found, "missing executable sequence for {mnemonic}");
    }
    // Arithmetic has other register and memory triples too. Only the
    // immediate form needs an explicit proof of all three slots.
    for mnemonic in ["fadd", "fsub", "fmul", "fdiv"] {
        let mut qualifiers = std::collections::BTreeSet::new();
        for row in rows {
            let name = u16::from_be_bytes([row[0], row[1]]) as usize;
            if package.names[name] != mnemonic || row[5] != 9 || row[3] != 11 {
                continue;
            }
            let stage = u32::from_be_bytes(row[12..16].try_into().unwrap()) as usize;
            let inputs =
                u32::from_be_bytes(bytes[stage + 8..stage + 12].try_into().unwrap()) as usize;
            let count = u16::from_be_bytes(bytes[stage + 4..stage + 6].try_into().unwrap());
            // The match must check the leading hash on operand 0.
            if bytes[stage] == 0
                && bytes[inputs..inputs + usize::from(count) * 12]
                    .as_chunks::<12>()
                    .0
                    .iter()
                    .any(|projection| projection[..2] == [25, 0])
            {
                qualifiers.insert(row[2]);
            }
        }
        assert_eq!(qualifiers.len(), 3, "{mnemonic} .L/.S/.D");
    }
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh multiple transfer proof"]
fn native_m68080_multiple_loads_fs_uae() {
    let cases: &[(&str, &str, Option<&[u8]>)] = &[
        (
            "load-bank-seeds",
            "DATALDM (A0)+,D7,#0\n DATALDM (A0)+,D15,#0\n DATALDM (A0)+,D23,#0\n DATALDM (A0)+,D31,#0",
            Some(SEED_LOADS),
        ),
        (
            "load-address-displaced",
            "ADDRLDM 4(A3),A0,#31",
            Some(&[0xfe, 0x6b, 0x0f, 0x82, 0, 4]),
        ),
        (
            "load-vector-indexed",
            "VLOADM 4.W(A2,D1.W*2),V16,#31",
            Some(&[0xfe, 0xf2, 0x0f, 0x03, 0x13, 0x20, 0, 4]),
        ),
        (
            "load-fp-banked",
            "FLOADM.D (A8)+,FP16,#7",
            Some(&[0xfd, 0x98, 0x07, 0x45]),
        ),
        (
            "store-middle-repeat",
            "DATASTM D31,#31,(A1)+",
            Some(&[0xfe, 0xd9, 0xff, 0x00]),
        ),
        ("reject-load-no-hash", "DATALDM (A0)+,D7,0", None),
        ("reject-load-negative", "VLOADM (A0),V0,#-1", None),
        ("reject-load-overflow", "ADDRLDM (A1),A4,#32", None),
        ("reject-load-file", "FLOADM.D (A0),V1,#1", None),
        ("reject-load-ea", "DATALDM D0,D7,#0", None),
        ("reject-store-no-hash", "DATASTM D7,0,(A0)+", None),
    ];
    run_motorola_catalog_cases("68080", ".fpu 68080\n", cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh indexed transfer proof"]
fn native_m68080_tuple_displacements_fs_uae() {
    // At instruction start + 4, a following label is +4 for .W and +6
    // for .L. An inline label on the same instruction is -4.
    let cases: &[(&str, &str, Option<&[u8]>)] = &[
        (
            "joined-target",
            "VLOADM after.W(PC,D1.W*4),V2,#0\nafter: NOP",
            Some(&[0xfe, 0x3b, 0x20, 3, 0x15, 0x20, 0, 4, 0x4e, 0x71]),
        ),
        (
            "tuple-target",
            "VLOADM (after.W,PC,D1.W*4),V2,#0\nafter: NOP",
            Some(&[0xfe, 0x3b, 0x20, 3, 0x15, 0x20, 0, 4, 0x4e, 0x71]),
        ),
        (
            "backward-target",
            "here: FLOAD.L here.W(PC,D1.W*4),FP20",
            Some(&[0xfc, 0xbb, 0x40, 1, 0x15, 0x20, 0xff, 0xfc]),
        ),
        (
            "long-target",
            "VAND after.L(PC,D1.L*4),V1,V2\nafter: NOP",
            Some(&[0xfe, 0x3b, 0x12, 8, 0x1d, 0x30, 0, 0, 0, 6, 0x4e, 0x71]),
        ),
        (
            "brief-tuple-target",
            "DATALDM (after,PC,D1.W*2),D2,#1\nafter: NOP",
            Some(&[0xfe, 0x3b, 0x21, 2, 0x12, 2, 0x4e, 0x71]),
        ),
        (
            "grouped-displacement-and-scale",
            "DATALDM (1+(2+0),A2,D1.W*(1+1)),D2,#1",
            Some(&[0xfe, 0x32, 0x21, 2, 0x12, 3]),
        ),
        (
            "grouped-scale-after-prefix",
            "DATALDM 2.W(A2,D1.W*(2+0)),D2,#1",
            Some(&[0xfe, 0x32, 0x21, 2, 0x13, 0x20, 0, 2]),
        ),
        (
            "declared-field",
            "\nFrame .struct\nx .word ?\nw .long ?\n.endstruct\n .word Frame.w\n DATALDM Frame.w(A2,D1.W*2),D2,#1\n DATALDM (Frame.w,A2,D1.W*2),D2,#1",
            Some(&[0, 2, 0xfe, 0x32, 0x21, 2, 0x12, 2, 0xfe, 0x32, 0x21, 2, 0x12, 2]),
        ),
        (
            "forward-field-first",
            "VAND Frame.w(A2,D1.W*2),V1,V2\nFrame .struct\nx .word ?\nw .long ?\n.endstruct",
            Some(&[0xfe, 0x32, 0x12, 8, 0x12, 2]),
        ),
        (
            "forward-field-last",
            "DATASTM D2,#1,(Frame.l,A2,D1.W*2)\nFrame .struct\nx .word ?\nw .long ?\nl .byte ?\n.endstruct",
            Some(&[0xfe, 0x32, 0x21, 0, 0x12, 6]),
        ),
        (
            "forward-width-constant",
            "DATALDM (amount.L,PC,D1.W*2),D2,#1\namount .const 7",
            Some(&[0xfe, 0x3b, 0x21, 2, 0x13, 0x30, 0, 0, 0, 7]),
        ),
        (
            "reject-suppressed-field",
            "DATALDM Frame.W(A2,),D2,#1\nFrame .struct\nx .word ?\nw .long ?\n.endstruct",
            None,
        ),
        ("reject-unknown-base", "VLOADM missing.W(PC,D1.W*4),V2,#0", None),
        (
            "suppressed-index",
            "DATALDM 4.W(A2,),D31,#2",
            Some(&[0xfe, 0xb2, 0xf2, 2, 1, 0x60, 0, 4]),
        ),
        (
            "suppressed-base",
            "DATALDM 4.W(,D1.W*2),D31,#2",
            Some(&[0xfe, 0xb0, 0xf2, 2, 0x13, 0xa0, 0, 4]),
        ),
        (
            "suppressed-displacement",
            "DATALDM (,A2,D1.W*2),D31,#2",
            Some(&[0xfe, 0xb2, 0xf2, 2, 0x13, 0x10]),
        ),
        ("reject-suppressed-both", "DATALDM (4.W,,),D31,#2", None),
        ("reject-extra-slot", "DATALDM (4.W,A2,D1.W,D0),D31,#2", None),
        ("reject-field", "DATALDM 4.B(A2,D1.W*2),D31,#2", None),
        ("reject-scale", "DATALDM 4.W(A2,D1.W*3),D31,#2", None),
        ("reject-grouped-scale", "DATALDM (A2,D1.W*(1+2)),D2,#1", None),
    ];
    run_motorola_catalog_cases("68080", ".fpu 68080\n", cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh indexed address proof"]
fn native_m68080_tuple_addends_fs_uae() {
    // At $1000, the FPU and AMMX PC base is $1004. The following NOP
    // starts at $1006, $1008 or $100a according to extension size.
    // A numeric sum is already a displacement. A plain An base uses the
    // address itself. Only a symbolic PC target subtracts the PC base.
    let cases: &[(&str, &str, Option<&[u8]>)] = &[
        (
            "fpu-pc-addend",
            "FLOAD.L after+2(PC),FP20\nafter: NOP",
            Some(&[0xfc, 0xba, 0x40, 1, 0, 4, 0x4e, 0x71]),
        ),
        (
            "fpu-pc-constant",
            "FLOAD.L (amount+2,PC),FP20",
            Some(&[0xfc, 0xba, 0x40, 1, 0, 6]),
        ),
        (
            "fpu-base-addend",
            "FLOAD.L (after+2,A2),FP20\nafter: NOP",
            Some(&[0xfc, 0xaa, 0x40, 1, 0x10, 8, 0x4e, 0x71]),
        ),
        (
            "fpu-pc-brief-addend",
            "FLOAD.L (after+2,PC,D1.W*4),FP20\nafter: NOP",
            Some(&[0xfc, 0xbb, 0x40, 1, 0x14, 4, 0x4e, 0x71]),
        ),
        (
            "vector-pc-word-addend",
            "VLOADM (after+2).W(PC,D1.W*4),V2,#0\nafter: NOP",
            Some(&[0xfe, 0x3b, 0x20, 3, 0x15, 0x20, 0, 6, 0x4e, 0x71]),
        ),
        (
            "vector-pc-long-addend",
            "VLOADM (after+2).L(PC,D1.W*4),V2,#0\nafter: NOP",
            Some(&[0xfe, 0x3b, 0x20, 3, 0x15, 0x30, 0, 0, 0, 8, 0x4e, 0x71]),
        ),
        (
            "vector-base-long-addend",
            "VLOADM (after+2).L(A2,D1.W*4),V2,#0\nafter: NOP",
            Some(&[
                0xfe, 0x32, 0x20, 3, 0x15, 0x30, 0, 0, 0x10, 0x0c, 0x4e, 0x71,
            ]),
        ),
        (
            "pc-byte-high",
            "DATALDM (after+125,PC,D1.W*2),D2,#1\nafter: NOP",
            Some(&[0xfe, 0x3b, 0x21, 2, 0x12, 0x7f, 0x4e, 0x71]),
        ),
        (
            "pc-byte-low",
            "DATALDM (after-130,PC,D1.W*2),D2,#1\nafter: NOP",
            Some(&[0xfe, 0x3b, 0x21, 2, 0x12, 0x80, 0x4e, 0x71]),
        ),
        (
            "pc-byte-over",
            "DATALDM (after+126,PC,D1.W*2),D2,#1\nafter: NOP",
            None,
        ),
        (
            "pc-byte-under",
            "DATALDM (after-131,PC,D1.W*2),D2,#1\nafter: NOP",
            None,
        ),
    ];
    run_motorola_catalog_cases("68080", ".fpu 68080\namount = 4\n", cases);
}

#[test]
fn m68080_bank_probes_reseed_every_observation() {
    bank_probe_cases();
}

#[test]
fn m68080_remaining_hardware_probes_assemble_as_complete_hunks() {
    assert!(!probes::remaining_probe_cases().is_empty());
}

#[test]
#[ignore = "requires FS-UAE and fresh Hunk output for the remaining hardware programs"]
fn native_m68080_remaining_probe_hunks_fs_uae() {
    let (root, image) = guest_image_for(&["68080"]);
    run_declared(&root, &image, &probes::remaining_probe_cases());
}

#[test]
fn m68080_texture_probes_keep_all_three_selectors_independent() {
    texture_probe_cases();
}

#[test]
#[ignore = "requires FS-UAE and fresh full Hunk output for the texture controls"]
fn native_m68080_texture_probes_fs_uae() {
    let (root, image) = guest_image_for(&["68080"]);
    run_declared(&root, &image, &texture_probe_cases());
}

#[test]
fn m68080_repeat_probes_cover_the_high_count_bit_and_wrap() {
    repeat_probe_cases();
}

#[test]
#[ignore = "requires FS-UAE and fresh full Hunk output for register lists"]
fn native_m68080_repeat_probes_fs_uae() {
    let (root, image) = guest_image_for(&["68080"]);
    run_declared(&root, &image, &repeat_probe_cases());
}

#[test]
fn m68080_vmove_counts_preserve_register_and_address_fields() {
    probes::vmove_count_probe_cases();
}

#[test]
#[ignore = "requires FS-UAE and fresh full Hunk output for VMOVE16C counts"]
fn native_m68080_vmove_count_probes_fs_uae() {
    let (root, image) = guest_image_for(&["68080"]);
    run_declared(&root, &image, &probes::vmove_count_probe_cases());
}

#[test]
fn m68080_move3q_matches_the_guarded_raw_hunk() {
    probes::move3q_probe_cases();
}

#[test]
#[ignore = "requires FS-UAE and fresh full Hunk output for MOVE3Q"]
fn native_m68080_move3q_memory_fs_uae() {
    let (root, image) = guest_image_for(&["68080"]);
    let mut cases = probes::move3q_probe_cases();
    for (name, instruction) in [
        ("zero", "MOVE3Q #0,(A0)"),
        ("low", "MOVE3Q #-2,(A0)"),
        ("high", "MOVE3Q #8,(A0)"),
        ("data", "MOVE3Q #1,D0"),
        ("address", "MOVE3Q #1,A0"),
        ("immediate", "MOVE3Q #1,#2"),
        ("pc", "MOVE3Q #1,4(PC)"),
        ("bank", "MOVE3Q #1,(A8)"),
        ("word", "MOVE3Q #1,($8000).W"),
        ("symbol-word", "MOVE3Q #1,Cell.W\nCell: .long 0"),
        ("line-a", "MOV3Q #-1,(A0)"),
    ] {
        cases.push(Case {
            name: format!("move3q-reject-{name}"),
            cpu: "68080".into(),
            files: vec![("entry.asm", format!(".module main\n.cpu 68080\n.section code, kind=code\n {instruction}\n.endsection\n.output \"out.bin\",format=hunk,sections=code\n.endmodule\n"))],
            expected: None,
        });
    }
    run_declared(&root, &image, &cases);
}

#[test]
fn m68080_arithmetic_probes_preserve_the_tested_instruction_words() {
    arithmetic_probe_cases();
}

#[test]
#[ignore = "requires FS-UAE and fresh full Hunk output for arithmetic controls"]
fn native_m68080_arithmetic_probes_fs_uae() {
    let (root, image) = guest_image_for(&["68080"]);
    run_declared(&root, &image, &arithmetic_probe_cases());
}

// A field from an enclosing scope is a scalar. A potential whole-operand
// suffix doesn't authorize a split in a tuple with no matching projection.
fn scoped_displacements(indexed_forward: bool) -> Case {
    let tail = if indexed_forward {
        " DATALDM Ahead.w(A2,D1.W*2),D2,#1\n DATALDM (Ahead.l,A2,D1.W*2),D2,#1"
    } else {
        " DATALDM Ahead.w(A2),D2,#1\n DATALDM (Ahead.l,A2),D2,#1"
    };
    let source = format!(
        r#".module main
.cpu 68080
.section code, kind=code
Frame .struct
x .word ?
w .long ?
l .byte ?
.endstruct
entry:
inner .block
 DATALDM Frame.w(A2,D1.W*2),D2,#1
 DATALDM (Frame.l,A2,D1.W*2),D2,#1
 .bend
next:
 .long next-entry
 MOVE.W Ahead.w(A2,D1.W*2),D2
 MOVE.W (Ahead.l,A2,D1.W*2),D2
{tail}
Ahead .struct
x .word ?
w .long ?
l .byte ?
.endstruct
.endsection
.output "out.bin", format=hunk, sections=code
.endmodule
"#
    );
    let dir = scratch();
    let hunk = artifact_oracle(&dir.0, &source, &[], &[], None).unwrap();
    // Both allocation and emitted payload are nine longs. Check the
    // address immediately after the indexed pair as well as its bytes.
    let mut expected = vec![
        0x0000_03f3_u32,
        0,
        1,
        0,
        0,
        9,
        0x0000_03e9,
        9,
        0xfe32_2102,
        0x1202_fe32,
        0x2102_1206,
        12,
        0x3432_1202,
        0x3432_1206,
    ];
    expected.extend(if indexed_forward {
        [0xfe32_2102, 0x1202_fe32, 0x2102_1206]
    } else {
        [0xfe2a_2102, 0x0002_fe2a, 0x2102_0006]
    });
    expected.push(0x0000_03f2);
    assert_eq!(
        hunk,
        expected
            .into_iter()
            .flat_map(u32::to_be_bytes)
            .collect::<Vec<_>>()
    );
    Case {
        name: if indexed_forward {
            "scoped-forward-field"
        } else {
            "scoped-displacement"
        }
        .into(),
        cpu: "68080".into(),
        files: vec![("entry.asm", source)],
        expected: Some(hunk),
    }
}

#[test]
fn m68080_scoped_displacement_hunk_sizes() {
    scoped_displacements(false);
}

// Sizing must stabilize if a later definition supplies the full dotted name.
#[test]
fn m68080_forward_field_precedes_an_indexed_width_suffix() {
    scoped_displacements(true);
}

#[test]
#[ignore = "requires FS-UAE and fresh full Hunk output for BANK diagnostics and field selection"]
fn native_m68080_bank_probe_hunks_fs_uae() {
    let (root, image) = guest_image_for(&["68080"]);
    let mut cases = bank_probe_cases();
    cases.push(scoped_displacements(false));
    cases.push(scoped_displacements(true));
    run_declared(&root, &image, &cases);
}

#[test]
#[ignore = "requires FS-UAE and fresh short branch streams"]
fn native_m68080_short_displacements_fs_uae() {
    use super::native_source_cases::run_source_language_batch;
    use std::fmt::Write as _;

    let (root, image) = guest_image_for(&["68080"]);
    let mut cases = Vec::new();
    let conditions = [
        "BRA", "BSR", "BHI", "BLS", "BCC", "BCS", "BNE", "BEQ", "BVC", "BVS", "BPL", "BMI", "BGE",
        "BLT", "BGT", "BLE",
    ];
    for (name, opcode) in conditions
        .into_iter()
        .zip(0x60..=0x6f)
        .chain([("BHS", 0x64), ("BLO", 0x65)])
    {
        for suffix in ["B", "S"] {
            let mut source = String::from(".module main\n.cpu 68080\n.org $1000\n");
            let mut expected = Vec::new();
            // Decode all 254 short opcodes independently. The top bit of
            // a tagged byte selects the negative or positive outer range.
            for byte in 1_u8..=254 {
                let (tag, displacement) = match byte {
                    b if b & 1 == 0 => ("", i16::from(b as i8)),
                    b => ("+", i16::from(b & 0x7e) + if b < 128 { 128 } else { -256 }),
                };
                let pc = 0x1000 + i16::from(byte) * 2;
                let target = pc + displacement;
                writeln!(source, " {name}.{suffix}{tag} ${target:04x}").unwrap();
                expected.extend([opcode, byte]);
            }
            source.push_str(".endmodule\n");
            cases.push(Case {
                name: format!("short-{name}-{suffix}"),
                cpu: "68080".into(),
                files: vec![("entry.asm", source)],
                expected: Some(expected),
            });
        }
    }
    assert_eq!(cases.len(), 36);
    for (name, body) in [
        ("odd-positive", "BRA.B $+3"),
        ("long-marker", "BRA.S $+1"),
        ("positive-limit", "BNE.B $+129"),
        ("negative-limit", "BHS.S $-125"),
        ("word-marker", "BLO.B $+2"),
        ("extended-hole", "BSR.S+ $-128"),
        ("extended-far", "BCC.B+ $+258"),
        ("odd-label", "BRA.B odd\n .byte 0\nodd: nop"),
        ("odd-origin", ".org $1001\n BRA.B $1004"),
    ] {
        cases.push(Case {
            name: format!("short-reject-{name}"),
            cpu: "68080".into(),
            files: vec![(
                "entry.asm",
                format!(".module main\n.cpu 68080\n.org $1000\n {body}\n.endmodule\n"),
            )],
            expected: None,
        });
    }
    run_source_language_batch(&root, &image, &cases, 9);
}

#[test]
#[ignore = "requires FS-UAE and fresh full BANK instruction streams"]
fn native_m68080_banked_memory_sweep_fs_uae() {
    use super::native_source_cases::run_source_language_batch;
    use std::fmt::Write as _;

    let (root, image) = guest_image_for(&["68080"]);
    let mut cases = Vec::new();
    let mut count = 0;
    // Independent INT bases, in decoder order. Bit 8 selects a memory
    // destination. CMP and EOR occupy opposite directions of line B.
    for (mnemonic, base) in [
        ("OR", 0x8000_u16),
        ("OR", 0x8100),
        ("SUB", 0x9000),
        ("SUB", 0x9100),
        ("CMP", 0xb000),
        ("EOR", 0xb100),
        ("AND", 0xc000),
        ("AND", 0xc100),
        ("ADD", 0xd000),
        ("ADD", 0xd100),
    ] {
        let store = base & 0x100 != 0;
        let direction = if store { "write" } else { "read" };
        for (size, width) in [(0, "B"), (1, "W"), (2, "L")] {
            for mode in [2, 3, 4] {
                for (file, first) in [("D", 0_u16), ("E", 8)] {
                    let mut source = String::from(".module main\n.cpu 68080\n.org $1000\n");
                    let mut expected = Vec::new();
                    for d in first..32 {
                        let reg = format!("{file}{}", d - first);
                        for a in 0..8 {
                            let mem = match mode {
                                2 => format!("(A{a})"),
                                3 => format!("(A{a})+"),
                                4 => format!("-(A{a})"),
                                _ => unreachable!(),
                            };
                            let (src, dst) = if store { (&reg, &mem) } else { (&mem, &reg) };
                            writeln!(source, " {mnemonic}.{width} {src},{dst}").unwrap();
                            if d >= 8 {
                                let bank = (d / 8) << if store { 2 } else { 0 };
                                expected.extend_from_slice(&(0x7100 | bank).to_be_bytes());
                            }
                            let word = base | ((d % 8) << 9) | (size << 6) | (mode << 3) | a;
                            expected.extend_from_slice(&word.to_be_bytes());
                            count += 1;
                        }
                    }
                    source.push_str(".endmodule\n");
                    cases.push(Case {
                        name: format!("bank-{mnemonic}-{direction}-{width}-{mode}-{file}"),
                        cpu: "68080".into(),
                        files: vec![("entry.asm", source)],
                        expected: Some(expected),
                    });
                }
            }
        }
    }
    assert_eq!((cases.len(), count), (180, 40320));
    for (name, body) in [
        ("reverse-eor", "EOR.L (A0),D15"),
        ("reverse-eor-alias", "EOR.B (A3)+,E15"),
        ("upper-sub", "SUB.L D15,(A8)"),
        ("upper-and", "AND.B -(A9),D16"),
        ("range-or", "OR.W (A0),D32"),
        ("range-eor", "EOR.L E24,(A1)"),
        ("three-sub", "SUB.L D31,(A0),D8"),
    ] {
        cases.push(Case {
            name: format!("bank-reject-{name}"),
            cpu: "68080".into(),
            files: vec![(
                "entry.asm",
                format!(".module main\n.cpu 68080\n.org $1000\n {body}\n.endmodule\n"),
            )],
            expected: None,
        });
    }
    run_source_language_batch(&root, &image, &cases, 9);
}
