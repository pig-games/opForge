// SPDX-License-Identifier: GPL-3.0-or-later
use std::{fs, process::Command};

fn assemble(source: &str, cpu: &str, hunk: bool) -> Result<Vec<u8>, String> {
    let dir = tempfile::tempdir().unwrap();
    fs::write(dir.path().join("main.s"), source).unwrap();
    let filename = if hunk { "out.hunk" } else { "out.bin" };
    let result = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(dir.path())
        .env("NO_COLOR", "1")
        .args([
            "--no-env",
            "--cpu",
            cpu,
            "--syntax",
            "mot",
            if hunk { "--hunk" } else { "-b" },
            filename,
            "main.s",
        ])
        .output()
        .unwrap();
    if !result.status.success() {
        return Err(String::from_utf8_lossy(&result.stderr).into_owned());
    }
    Ok(fs::read(dir.path().join(filename)).unwrap())
}

// Apollo vasm 2.0g: -Fbin -m68080 -m68881 -opt-speed -wfail.
#[test]
fn pc_relative_sources_and_68080_modifying_forms() {
    let source = " move.w sample(pc),(a0)\n move.w sample(pc),-2(a0)\n move.l sample(pc),$123456.l\n clr.b sample(pc)\n clr.w sample(pc)\n clr.l sample(pc)\n not.b sample(pc)\n not.w sample(pc)\n not.l sample(pc)\n tst.b sample(pc)\n tst.w sample(pc)\n tst.l sample(pc)\n and.w sample(pc),d0\n add.w sample(pc),d1\n sub.l sample(pc),d2\n cmp.w sample(pc),d3\n muls.w sample(pc),d4\nsample: dc.l $11223344\n";
    assert_eq!(
        assemble(source, "68080", false).unwrap(),
        [
            0x30, 0xba, 0, 0x48, 0x31, 0x7a, 0, 0x44, 0xff, 0xfe, 0x23, 0xfa, 0, 0x3e, 0, 0x12,
            0x34, 0x56, 0x42, 0x3a, 0, 0x36, 0x42, 0x7a, 0, 0x32, 0x42, 0xba, 0, 0x2e, 0x46, 0x3a,
            0, 0x2a, 0x46, 0x7a, 0, 0x26, 0x46, 0xba, 0, 0x22, 0x4a, 0x3a, 0, 0x1e, 0x4a, 0x7a, 0,
            0x1a, 0x4a, 0xba, 0, 0x16, 0xc0, 0x7a, 0, 0x12, 0xd2, 0x7a, 0, 0x0e, 0x94, 0xba, 0,
            0x0a, 0xb6, 0x7a, 0, 6, 0xc9, 0xfa, 0, 2, 0x11, 0x22, 0x33, 0x44,
        ]
    );
    assert!(assemble(" clr.w sample(pc)\nsample: dc.w 0\n", "68000", false).is_err());
    assert!(assemble(" not.w sample(pc)\nsample: dc.w 0\n", "68000", false).is_err());
}

#[test]
fn pc_source_keeps_only_the_absolute_destination_relocation() {
    let source = " move.l sample(pc),saved\n move.w sample(pc),-2(a0)\n clr.w sample(pc)\n tst.w sample(pc)\n not.w sample(pc)\n rts\nsaved: dc.l 0\nsample: dc.l $11223344\n";
    let output = assemble(source, "68080", true).unwrap();
    let (records, tail) = output.as_chunks::<4>();
    assert!(tail.is_empty(), "partial Hunk word: {tail:02x?}");
    let words: Vec<_> = records.iter().copied().map(u32::from_be_bytes).collect();
    assert_eq!(&words[6..8], [1001, 9]);
    assert_eq!(
        &output[32..68],
        [
            0x23, 0xfa, 0, 0x1e, 0, 0, 0, 0x1c, 0x31, 0x7a, 0, 0x16, 0xff, 0xfe, 0x42, 0x7a, 0,
            0x10, 0x4a, 0x7a, 0, 0x0c, 0x46, 0x7a, 0, 8, 0x4e, 0x75, 0, 0, 0, 0, 0x11, 0x22, 0x33,
            0x44,
        ]
    );
    // Same CODE/addends and relocation offset as vasm's RELOC32SHORT record.
    assert_eq!(&words[17..], [1004, 1, 0, 4, 0, 1010]);
}

#[test]
fn numeric_pc_tuple_values_remain_raw_displacements() {
    assert_eq!(
        assemble(" move.w (4,pc),(a0)\n add.w (4,pc),d1\n move.w (-32768,pc),d0\n move.w (32767,pc),d1\n", "68080", false).unwrap(),
        [0x30, 0xba, 0, 4, 0xd2, 0x7a, 0, 4, 0x30, 0x3a, 0x80, 0, 0x32, 0x3a, 0x7f, 0xff]
    );
    assert!(assemble(" clr.w (32768,pc)\n", "68080", false).is_err());
}
