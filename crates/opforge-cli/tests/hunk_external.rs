// SPDX-License-Identifier: GPL-3.0-or-later
use std::{fs, path::Path, process::Command};

fn build(source: &str, syntax: &str, flags: &[&str]) -> Result<Vec<u8>, String> {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    fs::write(root.join("unit.s"), source).unwrap();
    let result = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(root)
        .args(["--no-env", "--cpu", "68080", "--syntax", syntax, "-M"])
        .arg(Path::new(env!("CARGO_MANIFEST_DIR")).join("../../support/compat"))
        .args(flags)
        .arg("unit.s")
        .output()
        .unwrap();
    if !result.status.success() {
        for name in ["unit.o", "unit.hunk", "unit.bin"] {
            assert!(!root.join(name).exists(), "unexpected {name} for {source}");
        }
        return Err(String::from_utf8_lossy(&result.stderr).into_owned());
    }
    Ok(fs::read(root.join("unit.o")).unwrap())
}

const OBJECT: &[&str] = &["--hunk-object", "unit.o"];

#[test]
fn absolute_32_bit_references_preserve_exact_names_addends_and_offsets() {
    let src = ".extern _External\n move.l #_External+4,d0\n .long _External-4\n rts\n";
    let unit = build(src, "opforge", OBJECT).unwrap();
    let records = [
        1001u32,
        3,
        0x203c_0000,
        0x0004_ffff,
        0xfffc_4e75,
        1007,
        0x8100_0003,
        0x5f45_7874,
        0x6572_6e61,
        0x6c00_0000,
        2,
        2,
        6,
        0,
        1010,
    ];
    assert!(unit.ends_with(
        &records
            .into_iter()
            .flat_map(u32::to_be_bytes)
            .collect::<Vec<_>>()
    ));
    let mot = src.replace(".extern", " XREF");
    assert_eq!(build(&mot, "mot", OBJECT).unwrap(), unit);
    // Checked data lists need a scalar for the range guard. An unresolved
    // external must never get through the guard with a placeholder value.
    assert!(build(&mot.replace(".long", "DC.L"), "mot", OBJECT).is_err());
    let output = format!("{src}.output \"unit.o\",format=hunk-object\n");
    assert_eq!(build(&output, "opforge", &[]).unwrap(), unit);
}

#[test]
fn verified_vector_calls_use_displacement_fields_and_allow_one_absolute_definition() {
    // Apollo vasm 2.0g, -Fhunk -m68080 -m68881 -opt-speed -kick1hunks.
    let src = " XREF _Vector\n XREF _Local\n_Local EQU -78\n jsr _Local(a6)\n jsr _Vector(a6)\n jsr _Vector+4(a6)\n rts\n";
    let unit = build(src, "mot", OBJECT).unwrap();
    let records = [
        1001u32,
        4,
        0x4eae_ffb2,
        0x4eae_0000,
        0x4eae_0004,
        0x4e75_4e71,
        1007,
        0x8300_0002,
        0x5f56_6563,
        0x746f_7200,
        2,
        6,
        10,
        0x0200_0002,
        0x5f4c_6f63,
        0x616c_0000,
        0xffff_ffb2,
        0,
        1010,
    ];
    assert!(unit.ends_with(
        &records
            .into_iter()
            .flat_map(u32::to_be_bytes)
            .collect::<Vec<_>>()
    ));
    let alias = format!(
        ".use compat.mot (XREF as Ref)\n{}",
        src.replace(" XREF ", " Ref ")
    );
    assert_eq!(build(&alias, "mot", OBJECT).unwrap(), unit);
    let native = src
        .replace(" XREF _Local", " .extern _Local, allow_absolute")
        .replace(" XREF", " .extern")
        .replace(" EQU ", " = ");
    assert_eq!(build(&native, "opforge", OBJECT).unwrap(), unit);
}

#[test]
fn imports_never_escape_into_final_artifacts_or_scalar_uses() {
    let src = ".extern _Ext\n .long _Ext\n";
    for args in [
        &["--hunk", "unit.hunk"][..],
        &["-b", "unit.bin"],
        &["--hunk-object", "unit.o", "-b", "unit.bin"],
    ] {
        assert!(build(src, "opforge", args)
            .unwrap_err()
            .contains(".extern requires"));
    }
    assert!(build(
        &format!("{src}.output \"unit.hunk\",format=hunk\n"),
        "opforge",
        OBJECT
    )
    .is_err());
    for statement in [
        " .word _Ext",
        " .byte _Ext",
        " .if _Ext\n nop\n .endif",
        " .long _Ext*3",
        " bne _Ext",
        " moveq #_Ext,d0",
        " jsr _Ext(pc)",
        " jsr _Ext(a5)",
        " jsr _Ext+32768(a6)",
        " jsr _Ext-32769(a6)",
        " .long _Typo",
        " .extern _Ext",
        "_Ext = 1",
        "_Ext: nop",
    ] {
        let src = format!(".extern _Ext\n{statement}\n rts\n");
        assert!(build(&src, "opforge", OBJECT).is_err(), "{statement}");
    }
}

#[test]
fn xref_and_alias_require_valid_names_and_bindings() {
    for statement in [
        " XREF 1",
        " XREF _A,_B",
        " XREF _A+1",
        "here: XREF _A",
        "_A EQU 1\n XREF _A",
        " XREF _A\n_A SET 2",
        " XREF _A\n_A EQU 1\n_A EQU 2",
        " XREF _A\n_A EQU other\nother: nop",
        " XREF _A\n_A: nop",
        ".use compat.mot (XREF as Ref)\n Ref _A+1",
        ".use compat.mot (XREF as Ref)\n .cpu 6502\n Ref _A",
        ".syntax opforge\n.use compat.mot (XREF as Ref)\n Ref _A",
    ] {
        assert!(
            build(&format!("{statement}\n .byte 0\n"), "mot", OBJECT).is_err(),
            "{statement}"
        );
    }
}
