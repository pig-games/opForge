// SPDX-License-Identifier: GPL-3.0-or-later
use std::{fs, process::Command};

fn build(source: &str, speed: bool, hunk: bool) -> Result<Vec<u8>, String> {
    let dir = tempfile::tempdir().unwrap();
    fs::write(dir.path().join("main.s"), source).unwrap();
    let mut command = Command::new(env!("CARGO_BIN_EXE_opforge"));
    command
        .current_dir(dir.path())
        .args(["--no-env", "--cpu", "68080", "--syntax", "mot"]);
    if speed {
        command.args(["--syntax-optimizations", "vasm-speed"]);
    }
    let output = command
        .args(if hunk {
            ["--hunk", "out.bin"]
        } else {
            ["-b", "out.bin"]
        })
        .arg("main.s")
        .output()
        .unwrap();
    if !output.status.success() {
        return Err(String::from_utf8_lossy(&output.stderr).into_owned());
    }
    let bytes = fs::read(dir.path().join("out.bin")).unwrap();
    if !hunk {
        return Ok(bytes);
    }
    let at = bytes.windows(4).position(|w| w == [0, 0, 3, 0xe9]).unwrap();
    let words = u32::from_be_bytes(bytes[at + 4..at + 8].try_into().unwrap()) as usize;
    Ok(bytes[at + 8..at + 8 + words * 4].to_vec())
}

#[test]
fn resolved_same_section_difference_selects_moveq() {
    let source=" SECTION text,CODE\n move.l #(last-first)/4,d0\n rts\n SECTION values,DATA\nfirst:\n ds.b 256\nlast:\n";
    assert_eq!(build(source, true, true).unwrap(), [0x70, 0x40, 0x4e, 0x75]);
    assert_eq!(
        build(source, false, true).unwrap(),
        [0x20, 0x3c, 0, 0, 0, 0x40, 0x4e, 0x75]
    );
    assert_eq!(
        build(" move.l #$ffffffff,d0\n", true, false).unwrap(),
        [0x70, 0xff]
    );
    assert!(build(" move.l #(missing-first)/4,d0\nfirst:\n", true, false).is_err());
}

#[test]
fn address_arithmetic_uses_quick_or_signed_lea_without_truncating() {
    for (instruction, expected) in [
        ("add.l #9,a0", vec![0x41, 0xe8, 0, 9]),
        ("sub.l #9,a0", vec![0x41, 0xe8, 0xff, 0xf7]),
        ("add.l #-1,a0", vec![0x53, 0x88]),
        ("sub.l #-8,a0", vec![0x41, 0xe8, 0, 8]),
        ("add.l #32767,a0", vec![0x41, 0xe8, 0x7f, 0xff]),
        ("sub.l #32768,a0", vec![0x41, 0xe8, 0x80, 0]),
        ("add.l #32768,a0", vec![0xd1, 0xfc, 0, 0, 0x80, 0]),
        ("sub.l #-32768,a0", vec![0x91, 0xfc, 0xff, 0xff, 0x80, 0]),
    ] {
        assert_eq!(
            build(&format!(" {instruction}\n"), true, false).unwrap(),
            expected,
            "{instruction}"
        );
    }
    let source = " add.l #9,a0\n";
    assert_eq!(
        build(source, false, false).unwrap(),
        [0xd1, 0xfc, 0, 0, 0, 9]
    );
    assert_eq!(
        build(" add.l #9,d0\n", true, false).unwrap(),
        // Apollo vasm selects ADDIW.L for this data-register immediate.
        [0x06, 0xc0, 0, 9]
    );
}

#[test]
fn same_section_jumps_select_existing_short_or_word_branches() {
    for (op, opcode) in [("jsr", 0x61), ("jmp", 0x60)] {
        for (gap, expected) in [
            (16, vec![opcode, 16]),
            (124, vec![opcode, 124]),
            (126, vec![opcode, 0, 0, 128]),
            (200, vec![opcode, 0, 0, 202]),
        ] {
            let source = format!(" SECTION text,CODE\n {op} target\n ds.b {gap}\ntarget:\n rts\n");
            let code = build(&source, true, true).unwrap();
            assert_eq!(&code[..expected.len()], expected, "{op} gap {gap}");
        }
    }
    let source = " SECTION text,CODE\n jsr target\n rts\n SECTION other,CODE\ntarget:\n rts\n";
    assert_eq!(
        &build(source, true, true).unwrap()[..6],
        [0x4e, 0xb9, 0, 0, 0, 0]
    );
}

#[test]
fn relocation_and_cpu_checks_survive_value_selection() {
    let source = " SECTION text,CODE\n move.l #target,d0\n nop\ntarget:\n rts\n";
    assert_eq!(
        &build(source, true, true).unwrap()[..6],
        [0x20, 0x3c, 0, 0, 0, 8]
    );
    assert!(build(" .cpu 68000\n move.motspeed #1,d0\n", true, false).is_err());
    assert!(build(" adda.motspeed #9,d0\n", true, false).is_err());
    // Zero retains a valid instruction; this slice does not remove statements.
    assert_eq!(
        build(" add.l #0,a0\n", true, false).unwrap(),
        [0xd1, 0xfc, 0, 0, 0, 0]
    );
}

#[test]
fn word_address_arithmetic_preserves_sign_extension() {
    for (instruction, expected) in [
        ("adda.w #64,a0", vec![0x41, 0xe8, 0, 0x40]),
        ("add.w #-1,a0", vec![0x53, 0x48]),
        ("suba.w #-1,a0", vec![0x41, 0xe8, 0, 1]),
        ("adda.w #$ffff,a0", vec![0xd0, 0xfc, 0xff, 0xff]),
        ("adda.w #$8000,a0", vec![0xd0, 0xfc, 0x80, 0]),
        ("suba.w #$8000,a0", vec![0x90, 0xfc, 0x80, 0]),
        ("suba.w #-32768,a0", vec![0x90, 0xfc, 0x80, 0]),
    ] {
        assert_eq!(
            build(&format!(" {instruction}\n"), true, false).unwrap(),
            expected,
            "{instruction}"
        );
    }
    assert!(build(" adda.w #65536,a0\n", true, false).is_err());
}

#[test]
fn jump_to_immediately_following_label_converges_without_removal() {
    for (jump, opcode) in [("jsr", 0x61), ("jmp", 0x60)] {
        let source = format!(" SECTION text,CODE\n {jump} target\ntarget:\n rts\n");
        let bytes = build(&source, true, true).unwrap();
        assert_eq!(&bytes[..6], [opcode, 0, 0, 2, 0x4e, 0x75]);
    }
}

#[test]
fn backward_cross_section_jump_keeps_absolute_form() {
    let source=" SECTION text,CODE\n nop\n SECTION other,CODE\ntarget:\n rts\n SECTION text,CODE\n jsr target\n";
    let code = build(source, true, true).unwrap();
    assert_eq!(&code[..8], [0x4e, 0x71, 0x4e, 0xb9, 0, 0, 0, 0]);
}
