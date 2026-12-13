// SPDX-License-Identifier: GPL-3.0-or-later
use std::{fs, process::Command};

fn build(syntax: &str, body: &str) -> Result<Vec<u8>, String> {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path();
    fs::write(path.join("main.s"), body).unwrap();
    let result = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(path)
        .env("NO_COLOR", "1")
        .args([
            "--no-env", "--cpu", "68080", "--syntax", syntax, "-b", "out.bin", "main.s",
        ])
        .output()
        .unwrap();
    if !result.status.success() {
        assert!(!path.join("out.bin").exists());
        return Err(String::from_utf8_lossy(&result.stderr).into_owned());
    }
    Ok(fs::read(path.join("out.bin")).unwrap())
}

// Apollo vasm 2.0g -Fbin -m68080 -m68881 -opt-speed.
#[test]
fn literal_addresses_and_octal_permutation() {
    let source = "entry: btst #5,$dff01f\n    move.w #$20,$dff09c\n    PERM #@0032,D1,D1\n    perm #@7777,d1,d1\n";
    assert_eq!(
        build("mot", source).unwrap(),
        [
            0x08, 0x39, 0, 5, 0, 0xdf, 0xf0, 0x1f, 0x33, 0xfc, 0, 0x20, 0, 0xdf, 0xf0, 0x9c, 0x4c,
            0xc1, 0x10, 0x1a, 0x4c, 0xc1, 0x1f, 0xff,
        ]
    );
    for call in [" btst #5,$dff01f\n", " perm #@0032,d1,d1\n"] {
        assert!(build("opforge", call).is_err());
    }
    assert!(build("mot", ".cpu 68000\n perm #@0032,d1,d1\n").is_err());
}

#[test]
fn sign_extension_limits_and_explicit_width() {
    let source = " btst #5,$7fff\n btst #5,$8000\n btst #5,$ffff7fff\n btst #5,$ffff8000\n btst #5,$7fff.l\n";
    assert_eq!(
        build("mot", source).unwrap(),
        [
            0x08, 0x38, 0, 5, 0x7f, 0xff, 0x08, 0x39, 0, 5, 0, 0, 0x80, 0, 0x08, 0x39, 0, 5, 0xff,
            0xff, 0x7f, 0xff, 0x08, 0x38, 0, 5, 0x80, 0, 0x08, 0x39, 0, 5, 0, 0, 0x7f, 0xff,
        ]
    );
    let moves = " move.b #$20,$dff09c\n move.l #$20,$dff09c\n move.w #32,$7ffe\n";
    assert_eq!(
        build("mot", moves).unwrap(),
        [
            0x13, 0xfc, 0, 0x20, 0, 0xdf, 0xf0, 0x9c, 0x23, 0xfc, 0, 0, 0, 0x20, 0, 0xdf, 0xf0,
            0x9c, 0x31, 0xfc, 0, 0x20, 0x7f, 0xfe,
        ]
    );
}

#[test]
fn reject_invalid_operands_without_truncating() {
    for octal in ["0082", "", "1+2", "10000"] {
        let err = build("mot", &format!(" perm #@{octal},d1,d1\n")).unwrap_err();
        assert!(err.contains("octal constant"), "{err}");
    }
    assert!(build("mot", " perm #@0032, d1,d1\n")
        .unwrap_err()
        .contains("compact operands"));
    assert!(build("mot", " btst #5, $dff01f\n").is_err());
    assert!(build("mot", " btst #5,$100000000\n")
        .unwrap_err()
        .contains("exceeds 32 bits"));
}
