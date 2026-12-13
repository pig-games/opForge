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
        (BOTH, "here: DCB.B 1,2"),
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
