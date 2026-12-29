// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! The AmigaOS assembler emits these programs. Only the hardware runs the probes.
use super::native_cpu_selection::run_motorola_catalog_cases;
use super::native_iterable_loops::{artifact_oracle, scratch};
use super::native_source_cases::{guest_image_for, run_declared, Case};
use std::fs;
use std::path::Path;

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

fn diagnostic_hunk(name: &str, includes: &[&'static str], size: usize) -> Case {
    let source =
        Path::new(env!("CARGO_MANIFEST_DIR")).join("../../scripts/hardware/68080/diagnostics");
    let dir = scratch();
    let entry = fs::read_to_string(source.join(format!("{name}.asm"))).unwrap();
    let output = format!("\"build/{name}.hunk\"");
    assert_eq!(entry.matches(&output).count(), 1);
    let mut files = vec![("entry.asm", entry.replace(&output, "\"out.bin\""))];
    for include in includes.iter().copied().chain(["capture.i"]) {
        let contents = fs::read_to_string(source.join(include)).unwrap();
        fs::write(dir.0.join(include), &contents).unwrap();
        files.push((include, contents));
    }
    let hunk = artifact_oracle(&dir.0, &files[0].1, &[], &[], None).unwrap();
    assert!(hunk.starts_with(&[0, 0, 3, 0xf3]));
    assert_eq!(hunk.len(), size, "{name}");
    Case {
        name: name.into(),
        cpu: "68080".into(),
        files,
        expected: Some(hunk),
    }
}

fn bank_probe_cases() -> Vec<Case> {
    [
        ("raw_bank_read", 144, 21904),
        ("raw_bank_write", 72, 11140),
        ("raw_alu_read", 216, 32668),
        ("raw_alu_write", 288, 43432),
    ]
    .into_iter()
    .map(|(name, rows, size)| {
        let case = diagnostic_hunk(name, &["bank_alu.i"], size);
        let hunk = case.expected.as_ref().unwrap();
        assert_eq!(
            hunk.windows(SEED_LOADS.len())
                .filter(|w| *w == SEED_LOADS)
                .count(),
            rows,
            "{name}"
        );
        case
    })
    .collect()
}

#[test]
fn m68080_bank_probes_reseed_every_observation() {
    bank_probe_cases();
}

fn texture_probe_cases() -> Vec<Case> {
    use std::fmt::Write as _;

    let axes = ["texture_fields.i", "texture_axes.i"];
    let fields = diagnostic_hunk("raw_tex_fields", &["texture_fields.i"], 12156);
    let reads = diagnostic_hunk("raw_tex_axes", &axes, 19288);
    let writes = diagnostic_hunk("raw_rex_axes", &axes, 19288);
    let mut source = String::from(".module main\n.cpu 68080\n.section code, kind=code\n");
    let mut expected = Vec::new();
    // The first 32 rows cross all three banks. The remaining rows vary
    // one input, swap coordinates or move the data operand to D3's group.
    let mut operands = Vec::new();
    for base in [2_u16, 10] {
        for stride in [5, 13, 21, 29] {
            for data in [1, 9, 17, 25] {
                operands.push((base, 3, 4, stride, data));
            }
        }
    }
    operands.extend([(10, 3, 4, 5, 1); 6]);
    operands.extend([(2, 3, 4, 5, 1); 2]);
    operands.extend([(10, 4, 3, 5, 1), (2, 4, 3, 5, 1)]);
    operands.extend([(2, 3, 4, 21, 1); 2]);
    for (stride, data) in [(5, 27), (13, 19), (21, 11), (29, 3)] {
        operands.push((10, 3, 4, stride, data));
    }

    // AMMX 69/70 with confirmed mode 110 and address selectors. Each
    // six-byte instruction is bracketed by two four-byte BSRs. The field
    // probe also records the initial state before each group of 32.
    for (row, (base, x, y, stride, data)) in operands.into_iter().enumerate() {
        let ea = format!("(A{base},A{x},A{y}*D{stride})");
        writeln!(source, " TEX {ea},D{data}\n REX D{data},{ea}").unwrap();
        let first =
            0xfe30 | ((base & 8) << 5) | (base & 7) | ((stride & 16) << 3) | ((data & 16) << 2);
        let second = ((stride & 15) << 12) | ((data & 15) << 8);
        let third = 0x8008 | (y << 12) | x;
        for (case, opcode) in [(&reads, 0x3e), (&writes, 0x3f)] {
            let words = [first, second | opcode, third]
                .map(u16::to_be_bytes)
                .concat();
            let at = 116 + 14 * row;
            assert_eq!(
                &case.expected.as_ref().unwrap()[at..at + 6],
                words,
                "{ea} row {row}"
            );
            if row < 32 && opcode == 0x3e {
                for seed in 0..3 {
                    let at = 140 + (8 + 32 * 14) * seed + 14 * row;
                    assert_eq!(
                        &fields.expected.as_ref().unwrap()[at..at + 6],
                        words,
                        "seed {seed} row {row}"
                    );
                }
            }
            expected.extend(words);
        }
    }
    source.push_str(".endsection\n.output \"out.bin\", format=hunk, sections=code\n.endmodule\n");
    let dir = scratch();
    let hunk = artifact_oracle(&dir.0, &source, &[], &[], None).unwrap();
    assert_eq!(expected.len(), 96 * 6);
    assert_eq!(&hunk[32..hunk.len() - 4], expected);
    let mnemonics = Case {
        name: "texture-bank-words".into(),
        cpu: "68080".into(),
        files: vec![("entry.asm", source)],
        expected: Some(hunk),
    };
    vec![fields, reads, writes, mnemonics]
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
