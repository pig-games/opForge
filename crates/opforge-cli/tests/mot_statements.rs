// SPDX-License-Identifier: GPL-3.0-or-later

use std::{fs, path::Path, process::Command};

fn build(
    syntax: &str,
    imports: &str,
    body: &str,
    child: &str,
) -> Result<(Vec<u8>, String), String> {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path();
    let modules = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../support/compat");
    fs::write(
        path.join("main.s"),
        format!(".module main\n{imports}\n .byte 1\n{body}\nafter: .byte 2\n.endmodule\n"),
    )
    .unwrap();
    fs::write(path.join("child.i"), child).unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(path)
        .env("NO_COLOR", "1")
        .args(["--no-env", "--cpu", "68000", "--syntax", syntax, "-M"])
        .arg(modules)
        .args([
            "main.s", "--fill", "ab", "-b", "out.bin", "--labels", "out.lbl",
        ])
        .output()
        .unwrap();
    if !output.status.success() {
        assert!(!path.join("out.bin").exists());
        return Err(String::from_utf8_lossy(&output.stderr).into_owned());
    }
    Ok((
        fs::read(path.join("out.bin")).unwrap(),
        fs::read_to_string(path.join("out.lbl")).unwrap(),
    ))
}

const BOTH: &str = ".use compat.mot (EVEN, DCB.B)";

#[test]
fn explicit_imports_match_padding_and_repetition_oracle() {
    // vasm 1.8g -Fbin -m68000, with and without -devpac.
    let (bytes, labels) = build("mot", BOTH, " EVEN\n even\n DCB.B 3,$7f ; repeat", "").unwrap();
    assert_eq!(bytes, [1, 0, 0x7f, 0x7f, 0x7f, 2]);
    assert!(labels.contains("main.after = $0005"), "{labels}");
    let imports = ".use compat.mot (EVEN as PAD, DCB.B as COPIES)";
    let (bytes, _) = build(
        "mot",
        imports,
        " INCLUDE \"child.i\"",
        " PAD\n COPIES $03,255\n",
    )
    .unwrap();
    assert_eq!(bytes, [1, 0, 255, 255, 255, 2]);
}

#[test]
fn imported_calls_keep_the_physical_label_check() {
    for (imports, call) in [
        (BOTH, "mark: EVEN"),
        (".use compat.mot (*)", "mark: EVEN"),
        (".use compat.mot as m", "mark: m.EVEN"),
        (".use compat.mot (EVEN as PAD)", "mark: PAD"),
    ] {
        let err = build("mot", imports, call, "").unwrap_err();
        assert!(
            err.contains("main.s:4") && err.contains("EVEN requires"),
            "{err}"
        );
    }
    let err = build("mot", BOTH, "mark EVEN", "").unwrap_err();
    assert!(
        err.contains("main.s:4") && err.contains("ambiguous"),
        "{err}"
    );
    let err = build(
        "mot",
        BOTH,
        " INCLUDE \"child.i\"",
        "; preserved\nmark: EVEN\n",
    )
    .unwrap_err();
    assert!(
        err.contains("child.i:2") && err.contains("EVEN requires"),
        "{err}"
    );
}

#[test]
fn repetitions_require_an_import_and_verified_literals() {
    for (imports, call) in [
        ("", " DCB.B 3,7"),
        (BOTH, " DCB.B 0,1"),
        (BOTH, " DCB.B 2,256"),
        (BOTH, " DCB.B 2, 1"),
        (BOTH, " DCB.B3,1"),
        (".use compat.mot (DCB.B as REP)", " REP 1,'x'"),
        (".use compat.mot as m", " m.DCB.B 0,1"),
    ] {
        let err = build("mot", imports, call, "").unwrap_err();
        assert!(
            err.contains("main.s:4") && err.contains("DCB.B"),
            "{call}: {err}"
        );
    }
}

#[test]
fn another_library_cannot_override_blocked_forms() {
    let extra = ".module other\n.pub\n.statement DCB.B word:n \",\" byte:v\n .byte 9\n.endstatement\n.endmodule";
    let err = build("mot", ".use other (DCB.B)", " DCB.B 3,1", extra).unwrap_err();
    assert!(
        err.contains("main.s:4") && err.contains("DCB.B requires"),
        "{err}"
    );
}

#[test]
fn imported_statements_require_the_current_cpu_and_file_profile() {
    for (profile, body, child) in [
        ("mot", " EVEN\n.cpu 6502\n DCB.B 2,1", ""),
        ("mot", " INCLUDE \"child.i\"", ".syntax opforge\n EVEN\n"),
        ("opforge", " EVEN", ""),
    ] {
        let err = build(profile, BOTH, body, child).unwrap_err();
        assert!(err.contains("compatible active CPU"), "{err}");
    }
    let (bytes, _) = build(
        "mot",
        BOTH,
        ".if 0\nmark: EVEN\n.endif\n.cpu 6502\n .byte 7\n.cpu 68000\n DCB.B 2,1",
        "",
    )
    .unwrap();
    assert_eq!(bytes, [1, 7, 1, 1, 2]);
}

#[test]
fn guarded_statements_match_the_even_address_oracle_in_an_include() {
    let (bytes, labels) = build("mot", ".use compat.mot (*)", " INCLUDE \"child.i\"",
        " CNOP 0,2\n .byte 3\n CNOP 0,4\n CNOP 0,4\n DC.W $1234\n DC.L $89abcdef\n DCB.W 2,$abcd\n DCB.L 2,$fedcba98\n").unwrap();
    assert_eq!(
        bytes,
        [
            1, 0, 3, 0, 0x12, 0x34, 0x89, 0xab, 0xcd, 0xef, 0xab, 0xcd, 0xab, 0xcd, 0xfe, 0xdc,
            0xba, 0x98, 0xfe, 0xdc, 0xba, 0x98, 2,
        ]
    );
    assert!(labels.contains("main.after = $0016"), "{labels}");

    let (bytes, _) = build(
        "mot",
        ".use compat.mot (DC.W as ITEM, DCB.L as RUN)",
        " EVEN\n ITEM 65535\n RUN $02,4294967295",
        "",
    )
    .unwrap();
    assert_eq!(
        bytes,
        [1, 0, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 2]
    );
}

#[test]
fn layout_and_operand_checks_survive_aliases_and_qualification() {
    for (imports, body, reason) in [
        (".use compat.mot (*)", " DC.W 1", "even address"),
        (".use compat.mot as m", " m.DC.L $23456789", "even address"),
        (".use compat.mot (DCB.W as RUN)", " RUN 1,5", "even address"),
        (".use compat.mot (*)", " DCB.L 1,5", "even address"),
        (".use compat.mot (CNOP as PAD)", " PAD 0,4", "-devpac"),
        (".use compat.mot (*)", " EVEN\n CNOP 0,4", "-devpac"),
        (".use compat.mot as m", " m.CNOP 2,4", "CNOP requires"),
        (
            ".use compat.mot (*)",
            " EVEN\n DCB.W 2, 1",
            "DCB.W requires",
        ),
        (
            ".use compat.mot (*)",
            " EVEN\n DC.W $10000",
            "DC.W requires",
        ),
        (
            ".use compat.mot (*)",
            " EVEN\n DC.L $100000000",
            "DC.L requires",
        ),
        ("", " EVEN\n DC.L 1", "DC.L requires"),
    ] {
        let err = build("mot", imports, body, "").unwrap_err();
        let location = if reason == "even address" || reason == "-devpac" {
            "mot.i:"
        } else {
            "main.s:"
        };
        assert!(
            err.contains(reason) && err.contains(location),
            "{body}: {err}"
        );
    }
}

#[test]
fn same_name_module_cannot_remove_an_alignment_guard() {
    let other = ".module compat.mot\n.pub\n.statement DC.W word:value\n .word .value\n.endstatement\n.endmodule";
    let dir = tempfile::tempdir().unwrap();
    fs::write(dir.path().join("mock.i"), other).unwrap();
    fs::write(
        dir.path().join("main.s"),
        ".module main\n.use compat.mot (DC.W as ITEM)\n .byte 1\n ITEM 7\n.endmodule\n",
    )
    .unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(dir.path())
        .args([
            "--no-env", "--cpu", "68000", "--syntax", "mot", "main.s", "-b", "out.bin",
        ])
        .output()
        .unwrap();
    let err = String::from_utf8_lossy(&output.stderr);
    assert!(!output.status.success() && !dir.path().join("out.bin").exists());
    assert!(
        err.contains("main.s:4") && err.contains("supplied compat.mot definition"),
        "{err}"
    );
}

#[test]
fn mixed_and_variable_length_data_lists() {
    let literal = " DC.B \"text\", $a0, 0";
    for imports in ["", ".use compat.mot (*)"] {
        let (bytes, _) = build("mot", imports, literal, "").unwrap();
        assert_eq!(bytes, b"\x01text\xa0\0\x02");
    }
    let body = "INTName dc.b 'intuition.library',0\n EVEN\n DC.W 1, 2,3,4,5,6,7,8,9,10,11\n DC.L 1,2,$ffffffff";
    let (bytes, labels) = build("mot", ".use compat.mot (*)", body, "").unwrap();
    let mut expected = b"\x01intuition.library\0\0".to_vec();
    expected.extend((1_u16..=11).flat_map(u16::to_be_bytes));
    expected.extend([1, 2, u32::MAX].into_iter().flat_map(u32::to_be_bytes));
    expected.push(2);
    assert_eq!(bytes, expected);
    assert!(labels.contains("main.INTName = $0001"), "{labels}");
    assert!(labels.contains("main.after = $0036"), "{labels}");
}

#[test]
fn list_imports_do_not_widen_the_profile() {
    for (imports, call) in [
        ("", "INTName dc.b 'intuition.library',0"),
        (".use compat.mot (*)", " DC.B \"text\", 0,256"),
        (".use compat.mot (*)", " DC.B 1 ,2"),
        (".use compat.mot (*)", " EVEN\n DC.W 1,2,"),
        (".use compat.mot (DC.W as WORDS)", " EVEN\n WORDS 1,2,0xF"),
        (".use compat.mot as m", " m.DC.B \"a\\nb\",0"),
        (".use compat.mot (*)", " EVEN\n DC.L 1,2,$100000000"),
    ] {
        let err = build("mot", imports, call, "").unwrap_err();
        assert!(err.contains("main.s:"), "{call}: {err}");
    }
}

#[test]
fn include_uses_checked_statement_for_direct_renamed_and_qualified_calls() {
    for (imports, name) in [
        ("", "include"),
        (".use compat.mot (INCLUDE)", "INCLUDE"),
        (".use compat.mot (INCLUDE as LOAD)", "LOAD"),
        (".use compat.mot as m", "m.INCLUDE"),
        (".use compat.mot (*)", "Include"),
    ] {
        let call = format!(" {name} \"child.i\" ; from caller");
        let (bytes, _) = build("mot", imports, &call, ".syntax opforge\n.byte 42\n").unwrap();
        assert_eq!(bytes, [1, 42, 2]);
    }
    for (imports, call) in [
        (".use compat.mot (INCLUDE as LOAD)", " LOAD \"SYS:child.i\""),
        (".use compat.mot as m", " m.INCLUDE \"./child.i\""),
        (".use compat.mot (INCLUDE as LOAD)", "tag: LOAD \"child.i\""),
        (".use compat.mot (INCLUDE as LOAD)", " LOAD 'child.i'"),
        (".use compat.mot (EVEN as INCLUDE)", " INCLUDE \"child.i\""),
        (
            ".use compat.mot (INCLUDE as LOAD)",
            " .cpu 6502\n LOAD \"child.i\"",
        ),
        (
            ".statement INCLUDE str:file\n .byte 9\n.endstatement",
            " INCLUDE \"child.i\"",
        ),
    ] {
        assert!(
            build("mot", imports, call, ".byte 42\n").is_err(),
            "{imports} {call}"
        );
    }
}

#[test]
fn signed_and_forward_data_expressions_match_vasm_binary() {
    // Installed vasm 1.8g -Fbin -m68000, identical with -devpac.
    let body = "first DC.B -128,-1,+1,last-first\n EVEN\nwords: DC.W -32768,-1,last-first\n DC.L -2147483648,-1,last+2\nlast DC.B 3";
    let (bytes, labels) = build("mot", ".use compat.mot (*)", body, "").unwrap();
    assert_eq!(
        bytes,
        [
            1, 128, 255, 1, 23, 0, 128, 0, 255, 255, 0, 23, 128, 0, 0, 0, 255, 255, 255, 255, 0, 0,
            0, 26, 3, 2
        ]
    );
    assert!(labels.contains("main.first = $0001"), "{labels}");
    assert!(labels.contains("main.words = $0006"), "{labels}");
    assert!(labels.contains("main.last = $0018"), "{labels}");
}

#[test]
fn labelled_data_and_binary_zero_storage_match_vasm() {
    // DCB omitted values and DS emit zeroes, including trailing DS storage.
    for body in [
        "bytes: DCB.B 3\n EVEN\nwords DS.W 2\nlongs: DS.L 2",
        "bytes DS.B 3\n EVEN\nwords: DCB.W 2\nlongs DCB.L 2",
    ] {
        let (bytes, labels) = build("mot", ".use compat.mot (*)", body, "").unwrap();
        let mut expected = vec![1];
        expected.extend([0; 15]);
        expected.push(2);
        assert_eq!(bytes, expected);
        assert!(labels.contains("main.bytes = $0001"), "{labels}");
        assert!(labels.contains("main.words = $0004"), "{labels}");
        assert!(labels.contains("main.longs = $0008"), "{labels}");
    }
    let (bytes, labels) = build(
        "mot",
        ".use compat.mot (*)",
        "named DC.B 1\n EVEN\nmark: DC.L 1\nhere: DCB.B 1,2",
        "",
    )
    .unwrap();
    assert_eq!(bytes, [1, 1, 0, 0, 0, 1, 2, 2]);
    assert!(labels.contains("main.named = $0001"), "{labels}");
    assert!(labels.contains("main.mark = $0002"), "{labels}");
}

#[test]
fn storage_alignment_and_expression_ranges_are_checked() {
    for body in [
        " DS.W 1",
        " DS.L 1",
        " DS.B 0",
        " DS.B count",
        " DC.B -129",
        " DC.B 255+1",
        " DC.B -+255",
        " DC.B target\n DS.B 300\ntarget: DC.B 0",
        " EVEN\n DC.W 65535+1",
        " EVEN\n DC.L 4294967295+1",
    ] {
        assert!(
            build("mot", ".use compat.mot (*)", body, "").is_err(),
            "{body}"
        );
    }
}

#[test]
fn data_aliases_keep_strings_guards_and_forward_references() {
    let (bytes, _) = build(
        "mot",
        ".use compat.mot (DC.B as BYTES, DC.W as WORDS, DC.L as LONGS)",
        "tag: BYTES \"A,B\",next-tag\n EVEN\n WORDS next-tag\n LONGS next+2\nnext: BYTES 0",
        "",
    )
    .unwrap();
    assert_eq!(bytes, [1, 65, 44, 66, 11, 0, 0, 11, 0, 0, 0, 14, 0, 2]);
    assert!(build("mot", ".use compat.mot (DC.B as BYTES)", " BYTES 255+1", "").is_err());
}
