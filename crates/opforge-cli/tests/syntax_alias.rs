// SPDX-License-Identifier: GPL-3.0-or-later
use std::{fs, process::Command};

fn build(root: &str, child: &str, options: &[&str]) -> Result<Vec<u8>, String> {
    let dir = tempfile::tempdir().unwrap();
    fs::write(dir.path().join("main.s"), root).unwrap();
    fs::write(dir.path().join("child.i"), child).unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(dir.path())
        .env("NO_COLOR", "1")
        .args([
            "--no-env", "--cpu", "68080", "-i", "main.s", "-b", "out.bin",
        ])
        .args(options)
        .output()
        .unwrap();
    assert_eq!(fs::read_to_string(dir.path().join("main.s")).unwrap(), root);
    if !output.status.success() {
        return Err(String::from_utf8_lossy(&output.stderr).into_owned());
    }
    Ok(fs::read(dir.path().join("out.bin")).unwrap())
}

const SPEED: &[&str] = &[
    "--syntax",
    "mot",
    "--syntax-alias",
    "SHORT_BEQ=BEQ",
    "--syntax-alias",
    "short_bcs=bcs",
    "--syntax-alias",
    "RESTORE_A=MOVEM.L",
    "--syntax-alias",
    "WORD_FMUL=FMUL.S",
];

const PRESET: &[&str] = &["--syntax", "mot", "--syntax-optimizations", "vasm-speed"];

#[test]
fn syntax_optimizations_preserve_current_fpu_and_classic_alias_behavior() {
    let source = "start:\n fload.l #2,fp1\n movem.l (sp)+,a6\n beq start\n bcs start\n";
    let bytes = build(source, "", PRESET).unwrap();
    assert_eq!(bytes, build(source, "", SPEED).unwrap());
    assert_eq!(
        bytes,
        [0xfc, 0x3c, 0x10, 0x01, 0, 0, 0, 2, 0x2c, 0x5f, 0x67, 0xf4, 0x65, 0xf2]
    );
    let opforge = build(source, "", &[]).unwrap();
    assert_eq!(opforge.len(), 20);
    assert_eq!(build(source, "", &PRESET[2..]).unwrap(), opforge);
    assert_eq!(build(source, "", &["--syntax", "mot"]).unwrap(), opforge);
    let retired = " fmul.s #2,fp1\n";
    for options in [PRESET, SPEED] {
        assert!(build(retired, "", options).is_err());
    }
    assert_eq!(
        build(" .cpu 68020\n .fpu 68881\n fmul.s #2,fp1\n", "", SPEED).unwrap(),
        [0xf2, 0x3c, 0x50, 0xa3, 0, 2]
    );
}

#[test]
fn syntax_optimizations_reject_unknown_duplicate_or_combined_selections() {
    let preset = &PRESET[2..];
    let alias = &["--syntax-alias", "SHORT_BEQ=BEQ"][..];
    for options in [
        vec!["--syntax-optimizations", "other"],
        vec!["--syntax-optimizations", "SHORT_BEQ=BEQ"],
        vec!["--syntax-optimizations"],
        [preset, preset].concat(),
        [preset, alias].concat(),
        [alias, preset].concat(),
    ] {
        let errors = build(" nop\n", "", &options).unwrap_err();
        assert!(
            errors.contains("--syntax-optimizations"),
            "{options:?}: {errors}"
        );
    }
}

#[test]
fn syntax_alias_selects_bundled_helpers_without_wrappers() {
    // Patched Apollo vasm 2.0g -m68080 -m68881 -opt-speed.
    let body = "global:\n.loop:\n movem.l a6,-(sp) * Save on stack\n movem.l (sp)+,a6 * Restore from stack\n beq global\n bcs .loop * repeat this loop\n";
    assert_eq!(
        build(body, "", SPEED).unwrap(),
        [0x48, 0xe7, 0, 2, 0x2c, 0x5f, 0x67, 0xf8, 0x65, 0xf6]
    );
    let branch = "start:\n beq start\n";
    assert_eq!(
        build(branch, "", &["--syntax", "mot"]).unwrap(),
        [0x67, 0, 0xff, 0xfe]
    );
    assert_eq!(build(branch, "", SPEED).unwrap(), [0x67, 0xfe]);
    assert_eq!(
        build("start:\n beq.w start\n", "", SPEED).unwrap(),
        [0x67, 0, 0xff, 0xfe]
    );
}

#[test]
fn syntax_alias_respects_physical_files_and_cpu_transitions() {
    let body = "first:\n beq first\n.include \"child.i\"\n.cpu 6502\nsecond:\n beq second\n.cpu 68080\nlast:\n beq last\n";
    let child = ".syntax opforge\nnative:\n beq native\n";
    for options in [SPEED, PRESET] {
        assert_eq!(
            build(body, child, options).unwrap(),
            [0x67, 0xfe, 0x67, 0, 0xff, 0xfe, 0xf0, 0xfe, 0x67, 0xfe]
        );
    }
    let root = ".include \"child.i\"\nroot:\n beq root\n";
    let child = ".syntax mot\nlegacy:\n beq legacy\n";
    for options in [&["--syntax-alias", "SHORT_BEQ=BEQ"][..], &PRESET[2..]] {
        assert_eq!(
            build(root, child, options).unwrap(),
            [0x67, 0xfe, 0x67, 0, 0xff, 0xfe]
        );
    }
}

#[test]
fn syntax_alias_rejects_unreviewed_mappings_and_visible_conflicts() {
    for choice in [
        "SHORT_BEQ",
        "SHORT_BEQ=BCS",
        "EVEN=BEQ",
        "other=BEQ",
        "SHORT_BEQ=BEQ=BCS",
    ] {
        let errors =
            build(" nop\n", "", &["--syntax", "mot", "--syntax-alias", choice]).unwrap_err();
        assert!(errors.contains("--syntax-alias"), "{errors}");
    }
    let errors = build(
        " nop\n",
        "",
        &[
            "--syntax-alias",
            "SHORT_BEQ=BEQ",
            "--syntax-alias",
            "short_beq=beq",
        ],
    )
    .unwrap_err();
    assert!(errors.contains("Duplicate --syntax-alias"), "{errors}");
    let body = ".statement BEQ ident:target\n nop\n.endstatement\nstart:\n beq start\n";
    let errors = build(body, "", SPEED).unwrap_err();
    assert!(
        errors.contains("main.s:5") && errors.contains("--syntax-alias conflicts"),
        "{errors}"
    );
}

#[test]
fn syntax_alias_keeps_the_call_site_and_operand_checks() {
    for child in [
        "; child\n movem.l (sp)+,a7\n",
        "; child\n beq next\nnext:\n nop\n",
        "; child\n beq far\n .fill byte, 130, 0\nfar:\n nop\n",
    ] {
        let errors = build(" INCLUDE \"child.i\"\n", child, SPEED).unwrap_err();
        assert!(errors.contains("child.i:2"), "{errors}");
    }
}

#[test]
fn syntax_alias_matches_exact_heads_without_taking_dot_prefixed_macros() {
    let source = "BEQ .macro\n nop\n.endmacro\n .BEQ\nfirst: BEQ first\nsecond beq second\n";
    assert_eq!(
        build(source, "", SPEED).unwrap(),
        [0x4e, 0x71, 0x67, 0xfe, 0x67, 0xfe]
    );
}

#[test]
fn syntax_alias_diagnoses_a_conflicting_import() {
    let modules = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../support/compat");
    let mut options = SPEED.to_vec();
    options.extend(["-M", modules.to_str().unwrap()]);
    let source = ".use compat.mot (SHORT_BCS as BEQ)\nstart:\n beq start\n";
    let errors = build(source, "", &options).unwrap_err();
    assert!(
        errors.contains("main.s:3") && errors.contains("--syntax-alias conflicts"),
        "{errors}"
    );
}

#[test]
fn preset_and_four_aliases_are_distinct_on_the_same_source() {
    // All four fixed aliases leave an ordinary numeric MOVE.L untouched.
    // The preset additionally enables checked, CPU-specific speed choices.
    let source = " move.l #72,d3\n";
    assert_eq!(build(source, "", SPEED).unwrap(), [0x26, 0x3c, 0, 0, 0, 72]);
    assert_eq!(build(source, "", PRESET).unwrap(), [0x76, 72]);
    assert_eq!(
        build(".syntax opforge\n move.l #72,d3\n", "", PRESET).unwrap(),
        [0x26, 0x3c, 0, 0, 0, 72]
    );
    assert!(build(
        source,
        "",
        &["--syntax", "mot", "--syntax-alias", "@vasm-speed"]
    )
    .is_err());
}
