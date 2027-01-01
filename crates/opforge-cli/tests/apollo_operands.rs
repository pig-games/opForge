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
    // Current 128-bit VMOVE forms, independently derived from the current
    // field layout, including both halves of the vector register bank.
    let source = " vmove16 v1,(a0)+\n vmove16 v7,(sp)+\n vmove16 v9,(a0)+\n vmove16 v16,(a1)+\n vmove16 v8,(a2)+\n vmove16 v31,(a7)+\n clr.l a1\n clr.l sp\n";
    for syntax in ["mot", "opforge"] {
        assert_eq!(
            assemble("68080", syntax, source).unwrap(),
            [
                0x0e, 0xc1, 0x54, 0x18, 0x0e, 0xc7, 0x54, 0x1f, 0x0e, 0xc1, 0x55, 0x18, 0x0e, 0xc0,
                0x56, 0x19, 0x0e, 0xc0, 0x55, 0x1a, 0x0e, 0xc7, 0x57, 0x1f, 0x42, 0x89, 0x42, 0x8f,
            ]
        );
    }
}

#[test]
fn apollo_forms_are_cpu_and_operand_specific() {
    for source in [" clr.l a1\n", " vmove16 v1,(a0)+\n"] {
        assert!(assemble("68040", "mot", source).is_err(), "{source}");
    }
    for source in [
        " clr.l b1\n",
        " vmove16 a1,(a0)+\n",
        " vmove16 v1,(d0)+\n",
        " store d1,(a0)+\n",
        " store e23,(b7)+\n",
    ] {
        assert!(assemble("68080", "opforge", source).is_err(), "{source}");
    }
}
