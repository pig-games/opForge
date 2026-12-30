// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Rebuild complete hardware diagnostics and compare their literal control
//! sites with independent decoder fields and mnemonic-only programs.
use super::{artifact_oracle, scratch, Case, SEED_LOADS};
use std::collections::BTreeSet;
use std::fmt::Write as _;
use std::fs;
use std::path::{Path, PathBuf};

fn probe_dir(folder: &str) -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../../scripts/hardware/68080")
        .join(folder)
}

fn probe_hunk(source: &Path, name: &str, includes: &[&'static str]) -> Case {
    let dir = scratch();
    let entry = fs::read_to_string(source.join(format!("{name}.asm"))).unwrap();
    let output = format!("\"build/{name}.hunk\"");
    assert_eq!(entry.matches(&output).count(), 1, "{name}");
    let mut files = vec![("entry.asm", entry.replace(&output, "\"out.bin\""))];
    // Some programs include capture.i through a shared setup file.
    for include in includes.iter().copied().chain(["capture.i"]) {
        let quoted = format!("\"{include}\"");
        if !files.iter().any(|(_, text)| text.contains(&quoted)) {
            continue;
        }
        let contents = fs::read_to_string(source.join(include)).unwrap();
        fs::write(dir.0.join(include), &contents).unwrap();
        files.push((include, contents));
    }
    let hunk = artifact_oracle(&dir.0, &files[0].1, &[], &[], None)
        .unwrap_or_else(|err| panic!("{name}: {err}"));
    assert!(hunk.starts_with(&[0, 0, 3, 0xf3]), "{name}");
    assert!(hunk.ends_with(&[0, 0, 3, 0xf2]), "{name}");
    Case {
        name: name.into(),
        cpu: "68080".into(),
        files,
        expected: Some(hunk),
    }
}

fn diagnostic_hunk(name: &str, includes: &[&'static str], size: usize) -> Case {
    let case = probe_hunk(&probe_dir("diagnostics"), name, includes);
    assert_eq!(case.expected.as_ref().unwrap().len(), size, "{name}");
    case
}

// Keep the focused tests' word and size checks. Derive their names from the
// cases themselves so a new standalone program always gets a guest run.
pub(super) fn remaining_probe_cases() -> Vec<Case> {
    let focused = bank_probe_cases()
        .into_iter()
        .chain(texture_probe_cases())
        .chain(repeat_probe_cases())
        .chain(vmove_count_probe_cases())
        .chain(move3q_probe_cases())
        .chain(arithmetic_probe_cases())
        .map(|case| case.name)
        .collect::<BTreeSet<_>>();
    let mut cases = Vec::new();
    let mut names = BTreeSet::new();
    for (folder, minimum) in [("fixtures", 18), ("diagnostics", 75)] {
        let dir = probe_dir(folder);
        let mut paths = fs::read_dir(&dir)
            .unwrap()
            .map(|entry| entry.unwrap().path())
            .filter(|path| path.extension().is_some_and(|ext| ext == "asm"))
            .collect::<Vec<_>>();
        paths.sort();
        assert!(paths.len() >= minimum, "missing 68080 {folder}");
        for path in paths {
            let name = path.file_stem().unwrap().to_str().unwrap();
            assert!(names.insert(name.to_owned()), "duplicate probe {name}");
            if !focused.contains(name) {
                cases.push(probe_hunk(
                    &dir,
                    name,
                    &["bank_pairs.i", "vector_sources.i", "texture_limits.i"],
                ));
            }
        }
    }
    cases
}

fn code_words(case: &Case) -> Vec<u16> {
    let hunk = case.expected.as_ref().unwrap();
    let code_longs = u32::from_be_bytes(hunk[28..32].try_into().unwrap()) as usize;
    hunk[32..32 + 4 * code_longs]
        .as_chunks::<2>()
        .0
        .iter()
        .copied()
        .map(u16::from_be_bytes)
        .collect()
}

#[test]
fn m68080_scaled_copy_probes_use_lea_then_indirect_vmove16() {
    for (folder, name, indices) in [
        ("fixtures", "vmove_masks", &[0x3400_u16][..]),
        ("diagnostics", "vmove_diagnostic", &[0x3400][..]),
        ("diagnostics", "bank_controls", &[0x3400, 0x3c00][..]),
    ] {
        let case = probe_hunk(&probe_dir(folder), name, &[]);
        let words = code_words(&case);
        for &index in indices {
            let sequence = [0x45f0, index, 0x0ed2, 0x5411];
            assert_eq!(
                words.windows(4).filter(|w| *w == sequence).count(),
                1,
                "{name}"
            );
            assert!(
                !words.windows(3).any(|w| w == [0x0ef0, 0x5411, index]),
                "{name}"
            );
        }
    }
}

#[test]
fn m68080_texture_probes_bound_and_restore_upper_coordinates() {
    // Save A11/A12 via A0/A1. The decoys are 2.5 and 1.25 in 16.16 format.
    let setup = [
        0x41cb, 0x43cc, 0x48e7, 0x00c0, 0x207c, 2, 0x8000, 0x4768, 0, 0x207c, 1, 0x4000, 0x4968, 0,
    ];
    let restore = [0x4cdf, 0x0300, 0x4768, 0, 0x4969, 0];
    for (folder, name, counts) in [
        ("fixtures", "texture_banked", [2, 2]),
        ("diagnostics", "texture_diagnostic", [10, 0]),
        ("diagnostics", "stride_controls", [12, 0]),
        ("diagnostics", "rex_controls", [0, 4]),
        ("diagnostics", "raw_tex", [7, 0]),
        ("diagnostics", "raw_rex", [0, 4]),
    ] {
        let case = probe_hunk(&probe_dir(folder), name, &["texture_limits.i"]);
        let words = code_words(&case);
        let start = words.windows(setup.len()).position(|w| w == setup).unwrap();
        let end = words
            .windows(restore.len())
            .position(|w| w == restore)
            .unwrap();
        let mut trials = start + setup.len()..end;
        if matches!(name, "texture_diagnostic" | "stride_controls") {
            // These TEX operations can source the high bytes of D1
            // from any of D9, D17 or D25. Seed and restore all three.
            let save = [0xfe18, 0x9000, 0xfe98, 0x1000, 0xfe98, 0x9000];
            let load = [0xfe19, 0x9002, 0xfe99, 0x1002, 0xfe99, 0x9002];
            let reset = [0xfe18, 0x9002, 0xfe98, 0x1002, 0xfe98, 0x9002];
            let seeds = [0x192a, 0x3b4c, 0x4051, 0x6273, 0x7485, 0x96a7];
            let at = trials.start;
            assert_eq!(words[at..at + 2], [0x41f9, 0]);
            assert_eq!(words[at + 3..at + 9], save);
            assert_eq!(words[at + 9..at + 11], [0x43f9, 0]);
            assert_eq!(words[at + 12..at + 18], load);
            let data = usize::from(words[at + 11]) / 2;
            assert_eq!(words[data..data + 6], seeds);
            assert_eq!(usize::from(words[at + 2]), 2 * data + 12);
            let reset_at = words.windows(reset.len()).position(|w| w == reset).unwrap();
            assert_eq!(words[reset_at - 3..reset_at], words[at..at + 3]);
            trials = at + 18..end.min(reset_at - 3);
        }
        let mut observed = [0, 0];
        for (i, w) in words.windows(3).enumerate() {
            // A2 or A10, any stride/data bank, A3/A4 coordinates.
            if w[0] & 0xfe3f == 0xfe32 && w[1] & 0xfe == 0x3e {
                assert_eq!(w[2], 0x4003, "{name} A3/A4 at word {i}");
                if name == "texture_banked" {
                    assert_eq!(w[0] & 0xfeff, 0xfe72);
                    assert_eq!(w[1] & !1, 0x233e, "D2 width and D19 pixel");
                }
                assert!(trials.contains(&i) && i + 3 <= trials.end, "{name}");
                observed[usize::from(w[1] & 1)] += 1;
            }
        }
        assert_eq!(observed, counts, "{name}");
    }
}

#[test]
fn m68080_accumulator_probes_keep_movec_writes_confined_to_trials() {
    // Both reads clear the source. Save the visible values in D5 and D6.
    let save = [0x4e7a_u16, 0x581c, 0x4e7a, 0x681d];
    let restore = [0x223c, 0x8000, 0, 0x4c05, 0x1c24, 0x4c06, 0x1c35];
    for (folder, name, writes) in [
        ("fixtures", "mac_accumulators", 0),
        ("diagnostics", "bank_controls", 0),
        ("diagnostics", "mac_diagnostic", 1),
        ("diagnostics", "raw_acc", 8),
    ] {
        let case = probe_hunk(&probe_dir(folder), name, &[]);
        let words = code_words(&case);
        let saved = words.windows(save.len()).position(|w| w == save).unwrap();
        let finish: &[u16] = if name == "raw_acc" {
            // The raw probe copies D5 and D6 to D0 and D2 before MSAC.
            &[
                0x2005, 0x223c, 0x8000, 0, 0x2406, 0x4c00, 0x1c24, 0x4c02, 0x1c35,
            ]
        } else {
            &restore
        };
        let restored = words
            .windows(finish.len())
            .position(|w| w == finish)
            .unwrap();
        assert!(saved < restored, "{name}");
        let mut count = 0;
        for (i, pair) in words.windows(2).enumerate() {
            if pair[0] == 0x4e7b {
                assert!(saved < i && i < restored, "{name}");
                assert!(matches!(pair[1], 0x081c | 0x281d), "{name}");
                count += 1;
            }
        }
        assert_eq!(count, writes, "{name}");
    }
}

pub(super) fn bank_probe_cases() -> Vec<Case> {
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

fn mnemonic_hunk(name: &str, body: &str, expected: &[u8]) -> Case {
    let source = format!(
        ".module main\n.cpu 68080\n.section code, kind=code\n{body}\n\
         .endsection\n.output \"out.bin\", format=hunk, sections=code\n.endmodule\n"
    );
    let dir = scratch();
    let hunk = artifact_oracle(&dir.0, &source, &[], &[], None).unwrap();
    assert!(hunk.starts_with(&[0, 0, 3, 0xf3]));
    assert_eq!(&hunk[32..hunk.len() - 4], expected);
    Case {
        name: name.into(),
        cpu: "68080".into(),
        files: vec![("entry.asm", source)],
        expected: Some(hunk),
    }
}

pub(super) fn texture_probe_cases() -> Vec<Case> {
    let axes = ["texture_fields.i", "texture_axes.i"];
    let fields = diagnostic_hunk("raw_tex_fields", &["texture_fields.i"], 12156);
    let reads = diagnostic_hunk("raw_tex_axes", &axes, 19288);
    let writes = diagnostic_hunk("raw_rex_axes", &axes, 19288);
    let check_reads = diagnostic_hunk("raw_tex_check", &["texture_check.i"], 49812);
    let check_writes = diagnostic_hunk("raw_rex_check", &["texture_check.i"], 49812);
    let mut source = String::new();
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
    let check_start = operands.len();
    // Test the same hypotheses using different registers and fresh inputs.
    for base in [6, 14] {
        for stride in [4, 12, 20, 28] {
            for data in [6, 14, 22, 30] {
                operands.push((base, 5, 3, stride, data));
            }
        }
    }
    for base in [6, 14] {
        for (stride, data) in [(4, 26), (12, 18), (20, 10), (28, 2)] {
            operands.push((base, 5, 3, stride, data));
        }
    }

    // Check every raw site, including the historic tests of reserved
    // WIDTH bits. Each instruction is bracketed by two BSRs. The field
    // probe also records the initial state before each group of 32.
    for (row, (base, x, y, stride, data)) in operands.into_iter().enumerate() {
        let ea = format!("(A{base},A{x},A{y}*D{stride})");
        if stride < 8 {
            writeln!(source, " TEX {ea},D{data}\n REX D{data},{ea}").unwrap();
        }
        let first =
            0xfe30 | ((base & 8) << 5) | (base & 7) | ((stride & 16) << 3) | ((data & 16) << 2);
        let second = ((stride & 15) << 12) | ((data & 15) << 8);
        let third = (y << 12) | x;
        let pair = if row < check_start {
            [&reads, &writes]
        } else {
            [&check_reads, &check_writes]
        };
        for (case, opcode) in pair.into_iter().zip([0x3e, 0x3f]) {
            let words = [first, second | opcode, third]
                .map(u16::to_be_bytes)
                .concat();
            let hunk = case.expected.as_ref().unwrap();
            if row < check_start {
                let at = 116 + 14 * row;
                assert_eq!(&hunk[at..at + 6], words, "{ea} row {row}");
            } else {
                // Each new group starts with a snapshot. Later groups
                // first advance the seed pointer with a four-byte LEA.
                for seed in 0..3 {
                    let at = 94 + (4 + 8 + 40 * 14) * seed + 14 * (row - check_start);
                    assert_eq!(&hunk[at..at + 6], words, "{ea} seed {seed} row {row}");
                }
            }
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
            if stride < 8 {
                expected.extend(words);
            }
        }
    }
    assert_eq!(expected.len(), 58 * 6);
    // Cross both base banks and all four X/Y combinations with every data
    // bank. Use the supported WIDTH limits and the two control registers.
    for (base, first) in [(0, 0xfe30_u16), (8, 0xff30)] {
        for (x, y, xy) in [
            (1, 3, 0x3001_u16),
            (9, 3, 0x3009),
            (1, 11, 0xb001),
            (9, 11, 0xb009),
        ] {
            for width in [0, 4, 5, 7] {
                let ea = format!("(A{base},A{x},A{y}*D{width})");
                for data in [5, 9, 17, 31] {
                    writeln!(source, " TEX {ea},D{data}\n REX D{data},{ea}").unwrap();
                    for opcode in [0x3e, 0x3f] {
                        let head = first | ((data / 16) << 6);
                        let op = width << 12 | (data % 16) << 8 | opcode;
                        expected.extend([head, op, xy].map(u16::to_be_bytes).concat());
                    }
                }
            }
        }
    }
    assert_eq!(expected.len(), (58 + 256) * 6);
    let mnemonics = mnemonic_hunk("texture-bank-words", &source, &expected);
    let [xy_reads, xy_writes] = texture_coordinate_probe_cases();
    vec![
        fields,
        reads,
        writes,
        check_reads,
        check_writes,
        mnemonics,
        xy_reads,
        xy_writes,
    ]
}

fn texture_coordinate_probe_cases() -> [Case; 2] {
    let probes =
        ["raw_tex_xy", "raw_rex_xy"].map(|name| diagnostic_hunk(name, &["texture_xy.i"], 18720));
    for (probe, op) in probes.iter().zip([0x3e, 0x3f]) {
        // Cross A1/A9 and A3/A11 with D4 and A0 fixed, then isolate
        // the D1 versus D17 pixel selector on A1/A3.
        let group = [
            [0xfe30, 0x4500 | op, 0x3001],
            [0xfe30, 0x4500 | op, 0x3009],
            [0xfe30, 0x4500 | op, 0xb001],
            [0xfe30, 0x4500 | op, 0xb009],
            [0xfe30, 0x4100 | op, 0x3001],
            [0xfe70, 0x4100 | op, 0x3001],
        ];
        let code = code_words(probe);
        for point in 0..4 {
            for (index, expected) in group.iter().enumerate() {
                let at = (0x36 + 96 * point + 14 * index) / 2;
                assert_eq!(&code[at..at + 3], expected, "{}", probe.name);
            }
        }
    }
    probes
}

// AMMX 8, 9, 18 and 21. Word 1 B and D extend the four-bit starting
// register and repeat respectively. The raw controls have a four-byte BSR
// before and after each four-byte transfer.
pub(super) fn repeat_probe_cases() -> Vec<Case> {
    let mut cases = Vec::new();
    let mut source = String::new();
    let mut expected = Vec::new();
    for (name, mnemonic, reg, ea, mode, op, size) in [
        ("raw_data_load", "DATALDM", 'D', "(A0)+", 0x18, 2, 2916),
        ("raw_vector_load", "VLOADM", 'V', "(A0)+", 0x18, 3, 9476),
        ("raw_data_store", "DATASTM", 'D', "(A1)+", 0x19, 0, 2916),
        ("raw_vector_store", "VSTOREM", 'V', "(A1)+", 0x19, 5, 9480),
        ("raw_data_pre", "DATASTM", 'D', "-(A1)", 0x21, 0, 2916),
        ("raw_vector_pre", "VSTOREM", 'V', "-(A1)", 0x21, 5, 9476),
    ] {
        let regs = if reg == 'D' {
            "repeat_data.i"
        } else {
            "repeat_vector.i"
        };
        let case = diagnostic_hunk(name, &["repeat_start.i", regs, "repeat_rows.i"], size);
        let hunk = case.expected.as_ref().unwrap();
        for (i, (start, repeat)) in [(30u16, 0u16), (31, 1), (30, 3), (30, 16), (30, 31)]
            .into_iter()
            .enumerate()
        {
            if mode == 0x18 {
                writeln!(source, " {mnemonic} {ea},{reg}{start},#{repeat}").unwrap();
            } else {
                writeln!(source, " {mnemonic} {reg}{start},#{repeat},{ea}").unwrap();
            }
            let first = 0xfe00 | mode | ((start >> 4) << 7) | ((repeat >> 4) << 6);
            let second = ((start & 15) << 12) | ((repeat & 15) << 8) | op;
            let words = [first, second].map(u16::to_be_bytes).concat();
            let at = 56 + 12 * i;
            assert_eq!(&hunk[at..at + 4], words, "{name} row {i}");
            expected.extend(words);
        }
        cases.push(case);
    }
    assert_eq!(expected.len(), 30 * 4);
    cases.push(mnemonic_hunk("repeat-words", &source, &expected));
    cases
}

// INT 31, 50 and 58. Both modes use identical inputs. Distinguish D20
// from D4 by setting W2 bit 11 independently of the high nibble.
pub(super) fn vmove_count_probe_cases() -> Vec<Case> {
    let mut cases = Vec::new();
    let mut source = String::new();
    let mut expected = Vec::new();
    for (name, ea, mode) in [
        ("raw_vstat", "(A0),(A1)", 0x10),
        ("raw_vsign", "(A0)+,(A1)+", 0x18),
    ] {
        let case = diagnostic_hunk(name, &["vmove_sign.i"], 45_016);
        let hunk = case.expected.as_ref().unwrap();
        let mut row = 0;
        for (suffix, op, pairs) in [
            ("", 0x04c0_u16, 107),
            (".BM", 0x0ac0, 48),
            (".WM", 0x0cc0, 48),
        ] {
            for i in 0..pairs {
                for d in [3_u16, 20] {
                    let ext = ((d & 15) << 12) | ((d >> 4) << 11) | 0x0400 | mode | 1;
                    let words = [op | mode, ext].map(u16::to_be_bytes).concat();
                    // The Hunk header is 32 bytes. Each trial spans 54 code bytes.
                    let at = 32 + 52 + 54 * row;
                    assert_eq!(&hunk[at..at + 4], words, "{name} row {row}");
                    row += 1;
                    if i == 0 {
                        writeln!(source, " VMOVE16C{suffix} {ea},D{d}").unwrap();
                        expected.extend(words);
                    }
                }
            }
        }
        assert_eq!(row, 406);
        cases.push(case);
    }
    cases.push(mnemonic_hunk("vmove-count-words", &source, &expected));
    cases
}

pub(super) fn move3q_probe_cases() -> Vec<Case> {
    // INT 101. Compare whole executables so an omitted HUNK_RELOC32
    // cannot hide behind otherwise identical absolute-long code bytes.
    let raw = diagnostic_hunk("raw_m3mem", &[], 17_096);
    let hunk = raw.expected.as_ref().unwrap();
    let mut files = raw.files.clone();
    let (head, rest) = files[0].1.split_once("Simple .macro").unwrap();
    let (_, tail) = rest
        .split_once("        .endfor\n        LEA saved,A1")
        .unwrap();
    let mut source = head.to_string();
    let mut offset = 32 + 48 + 22;
    for (name, bits, extra) in [
        ("(A0)", 0x10, 0),
        ("(A0)+", 0x18, 0),
        ("-(A0)", 0x20, 0),
        ("(A4)+", 0x1c, 0),
        ("12(A0)", 0x28, 2),
        ("-12(A0)", 0x28, 2),
        ("8(A0,D2.W)", 0x30, 2),
        ("4(A0,D2.L*2)", 0x30, 2),
        ("-4(A0,D2.L*4)", 0x30, 2),
        ("-20(A0,D2.L*8)", 0x30, 2),
        ("8(A0,A2.L*2)", 0x30, 2),
        ("absolute", 0x39, 4),
    ] {
        for field in 0..8 {
            let imm = if field == 0 { -1 } else { field };
            let destination = if bits == 0x39 {
                format!("(observed+{}).L", (88 + field) * 120 + 64)
            } else {
                name.to_string()
            };
            writeln!(source, " .Prime\n MOVE3Q #{imm},{destination}\n .Record").unwrap();
            let word = 0x1040_u16 | (field as u16) << 9 | bits;
            assert_eq!(&hunk[offset..offset + 2], word.to_be_bytes());
            offset += 52 + extra;
        }
    }
    write!(source, "        LEA saved,A1{tail}").unwrap();
    let dir = scratch();
    fs::write(dir.0.join("capture.i"), &files[1].1).unwrap();
    let assembled = artifact_oracle(&dir.0, &source, &[], &[], None).unwrap();
    assert_eq!(&assembled, hunk);
    files[0].1 = source;
    let named = Case {
        name: "move3q-memory".into(),
        cpu: "68080".into(),
        files,
        expected: Some(assembled),
    };
    // These absolute addresses and full extensions are assembly checks
    // only. Never run this program on a machine.
    let absolute = mnemonic_hunk(
        "move3q-widths",
        " MOVE3Q #$ffffffff,($FFFF8000).W
 MOVE3Q #1,$7fff
 MOVE3Q #2,$8000
 MOVE3Q #3,$12345678.L
 MOVE3Q #4,(16.W,A4,D2.L*4)
 MOVE3Q #5,8.L(A0,D3.L*8)
 RTS",
        &[
            0x1078_u16, 0x8000, 0x1278, 0x7fff, 0x1479, 0, 0x8000, 0x1679, 0x1234, 0x5678, 0x1874,
            0x2d20, 0x10, 0x1a70, 0x3f30, 0, 8, 0x4e75,
        ]
        .map(u16::to_be_bytes)
        .concat(),
    );
    vec![raw, named, absolute]
}

fn moviw_branch_words() -> Case {
    // INT 104 has one sign-extended word. The branch base is the
    // address after the opcode, including when a displacement word follows.
    let body = " CMP.L #4660,D0
 BGE.S next1
 MOVIW.L #4660,D0
next1:
 CMP.L #-4660,D0
 BLT.S next2
 MOVIW.L #-4660,D0
next2:
 CMPI.L #4660,D0
 BLE.S next3
 MOVIW.L #4660,D0
next3:
 BGE.W next4
 MOVIW.L #4660,D0
next4:
 BGE.S next5
 MOVIW.L #4660,D0
 NOP
next5:
 BGE.S next6
 MOVIW.L #4660,(A0)
next6:
 NOP";
    let words: &[u16] = &[
        0xb0bc, 0, 0x1234, 0x6c04, 0x303d, 0x1234, 0xb0bc, 0xffff, 0xedcc, 0x6d04, 0x303d, 0xedcc,
        0x0c80, 0, 0x1234, 0x6f04, 0x303d, 0x1234, 0x6c00, 6, 0x303d, 0x1234, 0x6c06, 0x303d,
        0x1234, 0x4e71, 0x6c04, 0x30bd, 0x1234, 0x4e71,
    ];
    let bytes = words
        .iter()
        .flat_map(|w| w.to_be_bytes())
        .collect::<Vec<_>>();
    mnemonic_hunk("moviw-branches", body, &bytes)
}

pub(super) fn arithmetic_probe_cases() -> Vec<Case> {
    let vector = diagnostic_hunk("vector_math", &["vector_sources.i"], 1504);
    let hunk = vector.expected.as_ref().unwrap();
    // AMMX 34–41, 62. The same nine operations use two register
    // combinations and one memory source, all with W2 bit 6 clear.
    for (base, first) in [(122, 0xff80u16), (256, 0xfe40), (386, 0xfed0)] {
        for (i, op) in (0x10..=0x17).chain([0x28]).enumerate() {
            let at = base + 8 * i;
            let words = [first, 0xf800 | op].map(u16::to_be_bytes).concat();
            assert_eq!(&hunk[at..at + 4], words);
        }
    }

    let mut cases = vec![vector];
    let mut source = String::from(".fpu 68080\n");
    let mut expected = Vec::new();
    for (name, size, ops) in [
        (
            "raw_product",
            5112,
            &[("MULS", 0x4c013e9au32, 15), ("MULU", 0x4c01369a, 15)][..],
        ),
        (
            "raw_divide",
            8760,
            &[
                ("DIVS", 0x4c413e9a, 22),
                ("DIVSL", 0x4c413a9a, 14),
                ("DIVU", 0x4c41369a, 12),
                ("DIVUL", 0x4c41329a, 6),
            ][..],
        ),
    ] {
        let case = diagnostic_hunk(name, &["pair_ccr.i"], size);
        let hunk = case.expected.as_ref().unwrap();
        let mut at = 98;
        for &(op, encoding, count) in ops {
            writeln!(source, " {op}.L D17,D26:D19").unwrap();
            let words = encoding.to_be_bytes();
            expected.extend(words);
            for _ in 0..count {
                for pos in [at, at + 20] {
                    assert_eq!(&hunk[pos..pos + 4], words, "{op} at {pos}");
                }
                at += 36;
            }
        }
        cases.push(case);
    }

    let predicates = diagnostic_hunk("raw_predicate", &[], 6792);
    let hunk = predicates.expected.as_ref().unwrap();
    for (i, (op, encoding)) in [
        ("FCMP FP1,FP18", 0xfc4132edu32),
        ("FCMP FP18,FP1", 0xfd0231ed),
        ("FCMP.D (A2),FP18", 0xfc52324d),
        ("FTST FP1", 0xfc0140ed),
        ("FTST FP18", 0xfd0240ed),
        ("FTST.D (A2)", 0xfc12404d),
    ]
    .into_iter()
    .enumerate()
    {
        writeln!(source, " {op}").unwrap();
        let words = encoding.to_be_bytes();
        expected.extend(words);
        for group in 0..12 {
            let at = 110 + group * 386 + i * 60;
            for pos in [at, at + 30] {
                assert_eq!(&hunk[pos..pos + 4], words, "{op} at {pos}");
            }
            assert_eq!(
                &hunk[at + 4..at + 14],
                &[0xf2, 0x41, 0, 14, 0xf2, 0x81, 0, 4, 0x74, 15]
            );
            assert_eq!(
                &hunk[at + 34..at + 44],
                &[0xf2, 0x81, 0, 4, 0x74, 15, 0xf2, 0x41, 0, 14]
            );
        }
    }
    cases.push(predicates);
    source.push_str(" FSNE D1\n FBEQ after\n MOVEQ #15,D2\nafter:\n NOP\n");
    expected.extend([0xf2, 0x41, 0, 14, 0xf2, 0x81, 0, 4, 0x74, 15, 0x4e, 0x71]);
    cases.push(mnemonic_hunk("arithmetic-words", &source, &expected));
    cases.push(moviw_branch_words());
    cases
}
