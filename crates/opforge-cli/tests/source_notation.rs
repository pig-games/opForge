// SPDX-License-Identifier: GPL-3.0-or-later
use std::{fs, process::Command};

fn build(root: &str, child: &str, options: &[&str]) -> Result<Vec<u8>, String> {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path();
    fs::write(path.join("main.asm"), root).unwrap();
    fs::write(path.join("child.i"), child).unwrap();
    fs::write(path.join("leaf.i"), "    .byte $23\n").unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(path)
        .env("NO_COLOR", "1")
        .args(["--no-env", "--cpu", "68000", "-i", "main.asm"])
        .args(options)
        .output()
        .unwrap();
    if !output.status.success() {
        return Err(String::from_utf8_lossy(&output.stderr).into_owned());
    }
    Ok(fs::read(path.join("out.bin")).unwrap())
}

const MOT: &[&str] = &["--syntax", "mot", "-b", "out.bin"];
const DEFAULT: &[&str] = &["-b", "out.bin"];
const BARE: &str = "    INCLUDE \"leaf.i\"\n";

#[test]
fn first_layout_discovers_imports_only_in_active_includes() {
    let source = ".module main\n.if 1\n.include \"child.i\"\n.endif\n    .byte value\n.endmodule\n.module dep\n.pub\nvalue = 42\n.endmodule\n";
    assert_eq!(build(source, ".use dep (value)\n", DEFAULT).unwrap(), [42]);
    let inactive = source
        .replace(".if 1", ".if 0")
        .replace(".byte value", ".byte 7");
    assert_eq!(
        build(&inactive, ".use missing (value)\n", DEFAULT).unwrap(),
        [7]
    );
}

#[test]
fn build_default_is_reapplied_to_unmarked_includes_and_callers_resume() {
    // The unmarked child must not inherit its explicitly converted caller.
    let converted = "; header\n\n.syntax opforge ; local\n.include \"child.i\"\n.byte 7\n";
    assert_eq!(build(converted, BARE, MOT).unwrap(), [0x23, 7]);
    let legacy = ".syntax mot\n    INCLUDE \"child.i\"\n    INCLUDE \"leaf.i\"\n";
    assert_eq!(
        build(legacy, ".syntax opforge\n.byte 4\n", DEFAULT).unwrap(),
        [4, 0x23]
    );
    assert!(build(legacy, BARE, DEFAULT)
        .unwrap_err()
        .contains("child.i:1"));
    assert!(build(&format!("{converted}{BARE}"), BARE, MOT)
        .unwrap_err()
        .contains("main.asm:6"));
}

#[test]
fn macro_body_keeps_definition_profile_in_both_directions() {
    let caller = ".include \"child.i\"\n    .EMIT\n";
    let definition = format!("EMIT .macro\n{BARE}.endmacro\n");
    assert_eq!(
        build(caller, &format!(".syntax mot\n{definition}"), DEFAULT).unwrap(),
        [0x23]
    );
    assert!(build(caller, &format!(".syntax opforge\n{definition}"), MOT).is_err());
}

#[test]
fn invalid_headers_have_physical_locations_even_in_acquired_files() {
    for (header, expected) in [
        ("; comment\n.syntax other", "invalid"),
        (".syntax mot\n.syntax mot", "duplicate"),
        (" .byte 1\n.syntax opforge", "late"),
    ] {
        let errors = build("    INCLUDE \"child.i\"\n", header, MOT).unwrap_err();
        assert!(
            errors.contains("child.i:2") && errors.contains(&format!("{expected} .syntax")),
            "{errors}"
        );
    }
}

#[test]
fn grammar_requires_active_family_and_opt_in() {
    assert_eq!(
        build(
            "    DC.B 1\n    DC.W $1234\n    DC.L $56789abc\n",
            "",
            DEFAULT
        )
        .unwrap(),
        [1, 0x12, 0x34, 0x56, 0x78, 0x9a, 0xbc]
    );
    assert!(build(BARE, "", DEFAULT).is_err());
    let switch = format!(".cpu 6502\n{BARE}");
    assert!(build(&switch, "", MOT).is_err());
    assert_eq!(
        build(&format!(".cpu 6502\n.byte 7\n.cpu 68000\n{BARE}"), "", MOT).unwrap(),
        [7, 0x23]
    );
}

#[test]
fn shared_language_and_declared_output_survive_opt_in() {
    let root = ".module main\n.region ram, $1000, $10ff\n.statement LOAD byte:val\n .byte .val\n.endstatement\n.section code\n LOAD 7\n INCLUDE \"leaf.i\"\n.endsection\n.place code in ram\n.output \"out.bin\", format=bin, sections=code\n.endmodule\n";
    assert_eq!(build(root, "", &["--syntax", "mot"]).unwrap(), [7, 0x23]);
}

#[test]
fn strings_and_explicit_even_padding_match_the_binary_reference() {
    let source = include_str!("mot_strings/main.asm");
    let options = ["--syntax", "mot", "--fill", "ab", "-b", "out.bin"];
    assert_eq!(
        build(source, "", &options).unwrap(),
        b"A,B;C * D\x00x;*,\xff\x00\x01\x02Z\x00"
    );
    assert!(build(source, "", DEFAULT).unwrap_err().contains("EVEN"));
    let errors = build(" DC.B 1\nmark: EVEN\n DC.B \"a\\nb\"\n", "", MOT).unwrap_err();
    assert!(
        errors.contains("label") && errors.contains("escapes"),
        "{errors}"
    );
}

#[test]
fn star_comments_require_both_an_opted_in_profile_and_the_active_family() {
    let source = "* DC.B 9\n***\n    .byte 1\n";
    assert_eq!(
        build(&format!(".syntax mot\n{source}"), "", DEFAULT).unwrap(),
        [1]
    );
    assert!(build(&format!(".cpu 6502\n{source}"), "", MOT).is_err());
    assert!(build("    DC.B 1 * 2\n", "", MOT)
        .unwrap_err()
        .contains("ambiguous"));
}

#[test]
fn valid_user_statement_keeps_its_own_expansion() {
    let source = ".module main\n.region ram, $1000, $10ff\n.statement EVEN\n .byte $23\n.endstatement\n.section code\n .byte 1\n EVEN\n .byte 2\n.endsection\n.place code in ram\n.output \"out.bin\", format=bin, sections=code\n.endmodule\n";
    assert_eq!(build(source, "", &[]).unwrap(), [1, 0x23, 2]);
    // The adapter checks the call but leaves its matched body in charge.
    assert_eq!(
        build(source, "", &["--syntax", "mot"]).unwrap(),
        [1, 0x23, 2]
    );
}

#[test]
fn unsupported_mot_forms_fail_before_instruction_dispatch() {
    let source = "INCLUDE \"leaf.i\"\n DC.B *\n DC.W $10000\n INCLUDE \"SYS:leaf.i\"\n";
    let errors = build(source, "", MOT).unwrap_err();
    for reason in ["ambiguous", "-devpac", "Amiga assigns"] {
        assert!(errors.contains(reason), "{errors}");
    }
}

#[test]
fn implicit_library_works_without_module_or_search_path_and_stays_scoped() {
    let source = " CNOP 0,4\n DC.W $1234\n INCLUDE \"child.i\"\n DS.B 1\n EVEN\n DC.L 3\n";
    assert_eq!(
        build(source, ".syntax opforge\n.byte 5\n", MOT).unwrap(),
        [0x12, 0x34, 5, 0, 0, 0, 0, 3]
    );
    let call = " DCB.B 2,7\n";
    assert!(build(call, "", DEFAULT).is_err());
    assert!(build(source, &format!(".syntax opforge\n{call}"), MOT).is_err());
    assert!(build(&format!(".cpu 6502\n{call}"), "", MOT).is_err());
    assert_eq!(
        build(&format!(".cpu 6502\n.byte 1\n.cpu 68000\n{call}"), "", MOT).unwrap(),
        [1, 7, 7]
    );
    // Both size-changing translations require an explicit alias.
    assert_eq!(
        build(" movem.l (sp)+,a6\n", "", MOT).unwrap(),
        [0x4c, 0xdf, 0x40, 0]
    );
    assert!(build(" RESTORE_A (sp)+,a6\n", "", MOT).is_err());
    assert!(build(" SHORT_BEQ there\n nop\nthere:\n nop\n", "", MOT).is_err());
}

#[test]
fn original_sdk_macro_and_explicit_statement_win_over_field_defaults() {
    let default = " STRUCTURE T,5\n APTR Field\n LABEL Size\n .byte Field,Size\n";
    assert_eq!(build(default, "", MOT).unwrap(), [5, 9]);
    let custom = "APTR MACRO\n DC.B \\1\n ENDM\n APTR 42\n";
    assert_eq!(build(custom, "", MOT).unwrap(), [42]);
    let custom = ".statement APTR byte:x\n .byte .x\n.endstatement\n APTR 23\n";
    assert_eq!(build(custom, "", MOT).unwrap(), [23]);
}

#[test]
fn implicit_guarded_forms_keep_alignment_and_label_checks() {
    for (source, reason) in [
        (" .byte 1\n DC.W 2\n", "even address"),
        (" .byte 1\n CNOP 0,4\n", "-devpac"),
        ("label: CNOP 0,4\n", "CNOP requires"),
        (" .byte 1\n DS.L 3\n", "even address"),
        (" DCB.B 1,256\n", "DCB.B requires"),
        (" XDEF 42\n", "XDEF requires"),
        (" XDEF X,,Y\n", "XDEF requires"),
        ("label: XDEF Test\n", "XDEF requires"),
    ] {
        let message = build(source, "", MOT).unwrap_err();
        let row = source.lines().count();
        assert!(
            message.contains(reason) && message.contains(&format!("main.asm:{row}:")),
            "{source}: {message}"
        );
    }
}

#[test]
fn embedded_private_helper_reports_the_invocation_inside_an_include() {
    let source = " INCLUDE \"child.i\"\n";
    let child = " DC.W 1\n DC.B 2\n; unaligned here\n DC.W 3\n";
    let error = build(source, child, MOT).unwrap_err();
    assert!(error.contains("DC.W requires an even address"), "{error}");
    assert!(error.contains("child.i:4:"), "{error}");
}

#[test]
fn private_legacy_macros_do_not_shadow_another_modules_defaults() {
    let source = ".module main\n.use helpers (*)\n STRUCTURE T,5\n APTR Field\n LABEL Size\n .byte Field,Size\n.endmodule\n.module helpers\nAPTR MACRO\n\\1 EQU 42\n ENDM\n.endmodule\n";
    assert_eq!(build(source, "", MOT).unwrap(), [5, 9]);
}
