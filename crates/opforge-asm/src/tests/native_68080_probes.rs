// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Rebuild complete hardware diagnostics and compare their literal control
//! sites with independent decoder fields and mnemonic-only programs.
use super::{artifact_oracle, scratch, Case, SEED_LOADS};
use std::fmt::Write as _;
use std::fs;
use std::path::Path;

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
        ".module main\n.cpu 68080\n.section code, kind=code\n{body}\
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
    assert_eq!(expected.len(), 96 * 6);
    let mnemonics = mnemonic_hunk("texture-bank-words", &source, &expected);
    vec![fields, reads, writes, mnemonics]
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
