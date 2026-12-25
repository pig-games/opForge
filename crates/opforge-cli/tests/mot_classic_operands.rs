// SPDX-License-Identifier: GPL-3.0-or-later
use std::{fs, process::Command};

fn assemble(source: &str, cpu: &str, speed: bool) -> Result<Vec<u8>, String> {
    let dir = tempfile::tempdir().unwrap();
    fs::write(dir.path().join("main.s"), source).unwrap();
    let mut command = Command::new(env!("CARGO_BIN_EXE_opforge"));
    command.current_dir(dir.path()).env("NO_COLOR", "1").args([
        "--no-env", "--cpu", cpu, "--syntax", "mot", "-b", "out.bin", "main.s",
    ]);
    if speed {
        command.args(["--syntax-optimizations", "vasm-speed"]);
    }
    let result = command.output().unwrap();
    if !result.status.success() {
        return Err(String::from_utf8_lossy(&result.stderr).into_owned());
    }
    Ok(fs::read(dir.path().join("out.bin")).unwrap())
}

// Pinned Apollo vasm 2.0g, -Fbin -m68080 -m68881 -opt-speed -wfail.
#[test]
fn classic_motorola_operand_spellings() {
    let source = " move.w $dff01c,$10\n cmp.w #400,6.w\n cmp d4,d0\n cmp.l #'FORM',(a0)\n add.l #320400,a1\n add.w #12,6.w\n move.w (a0,d0*2),d1\n lea (a1,d0),a2\n move.l (a0,d2*4),-(a7)\n";
    assert_eq!(
        assemble(source, "68080", false).unwrap(),
        [
            0x31, 0xf9, 0x00, 0xdf, 0xf0, 0x1c, 0x00, 0x10, 0x0c, 0x78, 0x01, 0x90, 0x00, 0x06,
            0xb0, 0x44, 0x0c, 0x90, 0x46, 0x4f, 0x52, 0x4d, 0xd3, 0xfc, 0x00, 0x04, 0xe3, 0x90,
            0x06, 0x78, 0x00, 0x0c, 0x00, 0x06, 0x32, 0x30, 0x02, 0x00, 0x45, 0xf1, 0x00, 0x00,
            0x2f, 0x30, 0x24, 0x00,
        ]
    );
}

#[test]
fn scaled_index_requires_supporting_cpu_and_checks_displacement() {
    assert!(assemble(" move.w (a0,d0*2),d1\n", "68000", false).is_err());
    assert!(assemble(" move.w $100000000(a0,d0*2),d1\n", "68080", false).is_err());
    assert!(assemble(" move.w (a0,d0*3),d1\n", "68080", false).is_err());
}

#[test]
fn speed_choices_cover_arithmetic_literals_and_memory() {
    let source = " move.l #72,d3\n move.l #(6-1),d4\n move.l #-128,d5\n move.l #-129,d6\n add.w #3,(a0)\n sub.l #1,-(a1)\n add.b #7,2(a2)\n add.w #2,d0\n sub #3,d1\n moveq.l #1,d0\n";
    assert_eq!(
        assemble(source, "68080", true).unwrap(),
        [
            0x76, 0x48, 0x78, 0x05, 0x7a, 0x80, 0x2c, 0x3c, 0xff, 0xff, 0xff, 0x7f, 0x56, 0x50,
            0x53, 0xa1, 0x5e, 0x2a, 0, 2, 0x54, 0x40, 0x57, 0x41, 0x70, 1,
        ]
    );
    assert_eq!(assemble(source, "68080", false).unwrap().len(), 50);
}

#[test]
fn native_alu_immediate_forms_remain_distinct_from_explicit_immediate_forms() {
    let source = " and.l #$7bef7bef,d2\n andi.l #$7bef7bef,d2\n or.l #$12345678,d2\n eor.l #$12345678,d2\n add.w #12,d0\n sub.w #12,d0\n cmp.w #12,d0\n";
    assert_eq!(
        assemble(source, "68080", true).unwrap(),
        [
            0xc4, 0xbc, 0x7b, 0xef, 0x7b, 0xef, 0x02, 0x82, 0x7b, 0xef, 0x7b, 0xef, 0x84, 0xbc,
            0x12, 0x34, 0x56, 0x78, 0x0a, 0x82, 0x12, 0x34, 0x56, 0x78, 0xd0, 0x7c, 0, 12, 0x90,
            0x7c, 0, 12, 0xb0, 0x7c, 0, 12,
        ]
    );
}

#[test]
fn binary_immediates_numeric_ea_arithmetic_and_scaled_address_alu() {
    let source = " cmp.l #\"FORM\",(a0)\n and.l #%01111011111011110111101111101111,d2\n btst d0,$dff202+1\n add.l (a5,a6.w*8),a0\n";
    assert_eq!(
        assemble(source, "68080", true).unwrap(),
        [
            0x0c, 0x90, 0x46, 0x4f, 0x52, 0x4d, 0xc4, 0xbc, 0x7b, 0xef, 0x7b, 0xef, 0x01, 0x39,
            0x00, 0xdf, 0xf2, 0x03, 0xd1, 0xf5, 0xe6, 0x00,
        ]
    );
}

#[test]
fn pointer_immediate_and_memory_move_keep_independent_hunk_fixups() {
    let source = " move.w $dff01c,saved\n move.l #snd_e+64,$dff400\n move.l #(snd_e-snd-64)/8,$dff404\n rts\nsaved: dc.w 0\nsnd: ds.b 64\nsnd_e: rts\n";
    let dir = tempfile::tempdir().unwrap();
    fs::write(dir.path().join("main.s"), source).unwrap();
    let result = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(dir.path())
        .env("NO_COLOR", "1")
        .args([
            "--no-env", "--cpu", "68080", "--syntax", "mot", "--hunk", "out.hunk", "main.s",
        ])
        .output()
        .unwrap();
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    let output = fs::read(dir.path().join("out.hunk")).unwrap();
    let (records, tail) = output.as_chunks::<4>();
    assert!(tail.is_empty(), "partial Hunk word: {tail:02x?}");
    let words: Vec<_> = records.iter().copied().map(u32::from_be_bytes).collect();
    // Pinned vasm: one 100-byte CODE hunk; address fields contain section
    // offsets 32 and 98+64. The scalar difference has no relocation.
    assert_eq!(&words[6..8], [1001, 25]);
    assert_eq!(
        &output[32..64],
        [
            0x33, 0xf9, 0x00, 0xdf, 0xf0, 0x1c, 0, 0, 0, 32, 0x23, 0xfc, 0, 0, 0, 162, 0x00, 0xdf,
            0xf4, 0x00, 0x23, 0xfc, 0, 0, 0, 0, 0x00, 0xdf, 0xf4, 0x04, 0x4e, 0x75,
        ]
    );
    // opForge emits HUNK_RELOC32; vasm uses the equivalent short record.
    assert_eq!(&words[33..], [1004, 2, 0, 6, 12, 0, 1010]);
}
