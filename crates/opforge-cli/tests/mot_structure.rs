// SPDX-License-Identifier: GPL-3.0-or-later
use std::{fs, process::Command};

fn assemble(body: &str, profile: &str, cpu: &str, child: &str) -> Result<Vec<u8>, String> {
    let dir = tempfile::tempdir().unwrap();
    fs::write(
        dir.path().join("main.s"),
        format!(".module main\n{body}\n.endmodule\n"),
    )
    .unwrap();
    fs::write(dir.path().join("child.i"), child).unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(dir.path())
        .env("NO_COLOR", "1")
        .args([
            "--no-env", "--syntax", profile, "--cpu", cpu, "main.s", "-b", "out.bin",
        ])
        .output()
        .unwrap();
    if output.status.success() {
        Ok(fs::read(dir.path().join("out.bin")).unwrap())
    } else {
        assert!(!dir.path().join("out.bin").exists());
        Err(String::from_utf8_lossy(&output.stderr).into_owned())
    }
}

#[test]
fn conditionals_and_nested_repetition_match_vasm_1_8g() {
    // Verified with installed vasmm68k_mot -Fbin -m68000.
    let source = " if 1\n dc.b 1\n else\n dc.b 99\n endc\n ifeq 3-3\n dc.b 2\n endc\n ifne -1\n rept 2\n rept 2\n dc.b 3\n endr\n endr\n endc\n rept 0\n dc.b 99\n endr\n dc.b 4";
    assert_eq!(
        assemble(source, "mot", "68000", "").unwrap(),
        [1, 2, 3, 3, 3, 3, 4]
    );
}

#[test]
fn simple_positional_macros_match_vasm_and_preserve_global_labels() {
    let source = "emit macro\n dc.b \\1,\\2\n endm\n emit 7,8\n macro once\nmark:\n dc.b 9\n endm\n once\n .byte mark";
    assert_eq!(assemble(source, "mot", "68000", "").unwrap(), [7, 8, 9, 2]);
    let duplicate = "emit macro\nmark:\n dc.b 1\n endm\n emit\n emit";
    assert!(assemble(duplicate, "mot", "68000", "").is_err());
}

#[test]
fn included_macro_does_not_claim_a_column_one_data_label() {
    for label in ["INTName", "INTNAME"] {
        let src = format!(" INCLUDE \"child.i\"\n{label} dc.b 7\n INTNAME");
        assert_eq!(
            assemble(&src, "mot", "68000", "INTNAME MACRO\n dc.b 99\n ENDM\n").unwrap(),
            [7, 99]
        );
    }
}

#[test]
fn repeated_positional_macro_and_include_body() {
    let source = "emit macro\n rept \\1\n dc.b \\2\n endr\n endm\n emit 3,42\n INCLUDE \"child.i\"";
    assert_eq!(
        assemble(
            source,
            "mot",
            "68000",
            " ifeq 1\n dc.b 99\n else\n dc.b 5\n endc\n"
        )
        .unwrap(),
        [42, 42, 42, 5]
    );
}

#[test]
fn rejects_unverified_conditionals_and_macro_features() {
    for (body, reason) in [
        (" ifd flag+1\n endc", "IFD/IFND"),
        (" ifnd 1\n endc", "IFD/IFND"),
        (" ifeq *\n endc", "scalar expression"),
        ("emit macro named\n endm", "MACRO requires"),
        ("emit macro\n dc.b \\@\n endm", "positional"),
        (" rept 2\n .cpu 6502\n .byte 1\n endr", "CPU changes"),
        ("emit macro\n dc.b \".1\"\n endm", "positional sigils"),
        ("emit macro\n dc.b \"@1\"\n endm", "positional sigils"),
        ("emit macro\n dc.b \".@\"\n endm", "positional sigils"),
        (" endr", "matching"),
        (" endm", "matching"),
    ] {
        let error = assemble(body, "mot", "68000", "").unwrap_err();
        assert!(
            error.contains(reason) && error.contains("main.s:"),
            "{body}: {error}"
        );
    }
}

#[test]
fn structural_notation_stays_opt_in_and_cpu_bound() {
    for (profile, cpu) in [("opforge", "68000"), ("mot", "6502")] {
        assert!(assemble(" rept 2\n .byte 1\n endr", profile, cpu, "").is_err());
    }
}

#[test]
fn legacy_macro_names_keep_vasm_case_sensitivity() {
    assert!(assemble("emit macro\n dc.b 1\n endm\n EMIT", "mot", "68000", "").is_err());
}

#[test]
fn declaration_tests_observe_execution_order_across_passes_and_includes() {
    // Verified against patched Apollo vasm 2.0g, including EQU zero,
    // a forward reference, a label, and the same guarded file twice.
    let source = " ifd later\n dc.b 99\n endc\n ifnd later\n dc.b 1\n endc\nlater EQU 0\n ifd later\n dc.b 2\n endc\nhere:\n ifd here\n dc.b 3\n endc\n include \"child.i\"\n include \"child.i\"\n ifd MARK_I\n dc.b 5\n endc\n";
    let header = " ifnd MARK_I\nMARK_I SET 1\n dc.b 4\n endc\n";
    assert_eq!(
        assemble(source, "mot", "68000", header).unwrap(),
        [1, 2, 3, 4, 5]
    );
    let mixed = " include \"child.i\"\n ifd FromChild\n dc.b 6\n endc\n";
    assert_eq!(
        assemble(mixed, "mot", "68000", ".syntax opforge\nFromChild = 0\n").unwrap(),
        [6]
    );
    let macro_name = "emit MACRO\n DC.B 1\n ENDM\n IFD emit\n DC.B 2\n ELSE\n DC.B 3\n ENDC";
    assert_eq!(assemble(macro_name, "mot", "68000", "").unwrap(), [3]);
    let inactive = " if 0\nignored EQU 1\n endc\n ifnd ignored\n dc.b 7\n endc\n";
    assert_eq!(assemble(inactive, "mot", "68000", "").unwrap(), [7]);
    assert!(assemble(
        "Flag EQU 1\n ifd FLAG\n dc.b 1\n endc\n",
        "mot",
        "68000",
        ""
    )
    .is_err());
}

#[test]
fn guarded_header_macros_override_implicit_statements_across_files() {
    // vasm 1.8g -Fbin -m68000 emits 2a05. The APTR fallback would emit 0509.
    let header = " IFND MACROS_I\nMACROS_I SET 1\nAPTR MACRO\n\\1 EQU 42\n ENDM\n ENDC\n";
    let source = " INCLUDE \"child.i\"\n INCLUDE \"child.i\"\nSOFFSET SET 5\n APTR Field\n DC.B Field,SOFFSET";
    assert_eq!(assemble(source, "mot", "68000", header).unwrap(), [42, 5]);
    assert!(
        assemble(&source.replace("APTR", "aptr"), "mot", "68000", header)
            .unwrap_err()
            .contains("differs in case")
    );
    let skipped =
        " IF 0\n INCLUDE \"child.i\"\n ENDC\nSOFFSET SET 5\n APTR Field\n DC.B Field,SOFFSET";
    assert_eq!(assemble(skipped, "mot", "68000", header).unwrap(), [5, 9]);
}

#[test]
fn caller_macros_work_inside_includes_and_dot_labels_remain_file_local() {
    let source = "emit MACRO\n DC.B \\1\n ENDM\nOuter:\n.loop:\n INCLUDE \"child.i\"\n bra.s .loop";
    let header = "Inner:\n.loop:\n emit 42\n emit 7\n bra.s .loop\n";
    assert_eq!(
        assemble(source, "mot", "68000", header).unwrap(),
        [42, 7, 0x60, 0xfc, 0x60, 0xfa]
    );
}

#[test]
fn nested_sdk_macros_and_default_arguments_match_patched_vasm() {
    // vasm 2.0g -Fbin -m68080 -devpac. The nested helper is defined
    // after its caller. The user macro BYTE must not shadow .byte.
    let header = r#"*------ Counter and masks
* The \1 placeholder is an argument only in a live macro
UMASK MACRO
    PIECE \1,\2,B_,\3
\@Temp SET 1<<\3
    PIECE \1,\2,F_,\@Temp
    ENDM
PIECE MACRO
\1\3\2 EQU \4
    ENDM
StartAt MACRO
    IFC '\1',''
COUNT SET 10
    ENDC
    IFNC '\1',''
COUNT SET \1
    ENDC
    ENDM
BYTE MACRO
\1 EQU COUNT
COUNT SET COUNT+1
    ENDM
    UMASK X,FLAG,3
    UMASK Y,EVENT,5
    StartAt
    BYTE First,
    StartAt 17
    BYTE Second * active declaration
    DC.B XB_FLAG,XF_FLAG,YB_EVENT,YF_EVENT,First,Second
    DC.B 'OK'
"#;
    let source = " INCLUDE \"child.i\"\n .byte 9";
    assert_eq!(
        assemble(source, "mot", "68080", header).unwrap(),
        [3, 8, 5, 32, 10, 17, b'O', b'K', 9]
    );
}

#[test]
fn exact_equates_and_compact_constants_match_patched_vasm() {
    let source = r#"Level EQU 2
level EQU 0
    IFND LEVEL
LEVEL EQU Level
    ENDC
    DC.B Level,level,LEVEL
    DC.B 'level'  ; LEVEL
A EQU 2*3
B EQU ('D'<<24)!('O'<<16)!('S'<<8)!(3)
C EQU ~0
D EQU 1<<15
E EQU (3+1)&$fffffffe
    DC.L A,B,C,D,E
"#;
    assert_eq!(
        assemble(source, "mot", "68080", "").unwrap(),
        [
            2, 0, 2, b'l', b'e', b'v', b'e', b'l', 0, 0, 0, 6, 0x44, 0x4f, 0x53, 3, 255, 255, 255,
            255, 0, 0, 0x80, 0, 0, 0, 0, 4
        ]
    );
}

#[test]
fn distinct_equates_are_local_and_never_implicitly_exported() {
    let first = "Limit EQU 15\n";
    let header = "limit EQU 3\n";
    let source = format!("{first} INCLUDE \"child.i\"\n DC.B Limit,limit\n");
    assert_eq!(assemble(&source, "mot", "68000", header).unwrap(), [15, 3]);
    for bad in [
        " DC.B LIMIT",
        " XDEF limit",
        " .export limit",
        " DC.B limIT+1",
        " ifne LIMIT\n endc",
    ] {
        let copy = format!("{source}{bad}");
        assert!(assemble(&copy, "mot", "68000", header).is_err(), "{bad}");
    }
    let prior = format!("{first} DC.B limit\n{header}");
    assert!(assemble(&prior, "mot", "68000", "").is_err());
}

#[test]
fn macro_unique_identifiers_are_fresh_across_include_boundaries() {
    let definition = "Emit MACRO\n\\@Here EQU \\1\n DC.B \\@Here\n ENDM";
    let source = format!("{definition}\n Emit 2\n INCLUDE \"child.i\"\n Emit 4\n");
    assert_eq!(
        assemble(&source, "mot", "68000", " Emit 3\n").unwrap(),
        [2, 3, 4]
    );
    let scoped = format!("{definition}\n .bfor 2\n Emit 5\n .endfor");
    assert_eq!(assemble(&scoped, "mot", "68000", "").unwrap(), [5, 5]);
    let unscoped = format!("{definition}\n REPT 2\n Emit 1\n ENDR");
    assert!(assemble(&unscoped, "mot", "68000", "")
        .unwrap_err()
        .contains("not allowed inside .for"));
    for bad in [
        "ifc 'a','b'\n endc",
        " IFC 'a',b\n endc",
        " IFNC 'a','b','c'\n endc",
        "emit macro\n DC.B '\\@Here'\n endm",
        "emit macro\n DC.B \\0\n endm",
        "BEQ MACRO\n DC.B 1\n ENDM\n BEQ",
    ] {
        assert!(assemble(bad, "mot", "68000", "").is_err(), "{bad}");
    }
}

#[test]
fn invocation_symbols_do_not_consume_a_positional_slot() {
    let source = r#"Last MACRO
Temp\@ EQU \9
 DC.B \1,Temp\@
 ENDM
 Last 1,2,3,4,5,6,7,8,9
 Last 2,3,4,5,6,7,8,9,10"#;
    assert_eq!(assemble(source, "mot", "68000", "").unwrap(), [1, 9, 2, 10]);
}
