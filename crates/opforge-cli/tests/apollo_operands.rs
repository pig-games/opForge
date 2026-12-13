// SPDX-License-Identifier: GPL-3.0-or-later
use std::{fs, process::Command};

fn assemble(cpu: &str, syntax: &str, source: &str) -> Result<Vec<u8>, String> {
    let dir = tempfile::tempdir().unwrap();
    let base = dir.path();
    fs::write(base.join("main.s"), source).unwrap();
    let result = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(base)
        .args([
            "--no-env", "--cpu", cpu, "--syntax", syntax, "-b", "out.bin", "main.s",
        ])
        .output()
        .unwrap();
    if !result.status.success() {
        assert!(!base.join("out.bin").exists());
        return Err(String::from_utf8_lossy(&result.stderr).into_owned());
    }
    Ok(fs::read(base.join("out.bin")).unwrap())
}

#[test]
fn apollo_postincrement_store_and_address_clear() {
    // ApolloCrossDev 96bd2d8, patched vasm 2.0g -Fbin -m68080 -m68881 -opt-speed.
    let source = " store d1,(a0)+\n store d7,(sp)+\n store e1,(a0)+\n store e8,(a1)+\n store d1,(b0)+\n store e23,(b7)+\n clr.l a1\n clr.l sp\n";
    for syntax in ["mot", "opforge"] {
        assert_eq!(
            assemble("68080", syntax, source).unwrap(),
            [
                0xfe, 0x18, 0x10, 0x04, 0xfe, 0x1f, 0x70, 0x04, 0xfe, 0x18, 0x90, 0x04, 0xfe, 0x99,
                0x00, 0x04, 0xff, 0x18, 0x10, 0x04, 0xff, 0x9f, 0xf0, 0x04, 0x42, 0x89, 0x42, 0x8f,
            ]
        );
    }
}

#[test]
fn apollo_forms_are_cpu_and_operand_specific() {
    for source in [" clr.l a1\n", " store d1,(a0)+\n"] {
        assert!(assemble("68040", "mot", source).is_err(), "{source}");
    }
    for source in [" clr.l b1\n", " store a1,(a0)+\n", " store d1,(d0)+\n"] {
        assert!(assemble("68080", "opforge", source).is_err(), "{source}");
    }
}
