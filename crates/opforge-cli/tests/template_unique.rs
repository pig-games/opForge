// SPDX-License-Identifier: GPL-3.0-or-later
use std::{fs, process::Command};

fn build(source: &str, included: &str) -> (Vec<u8>, String) {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path();
    fs::write(path.join("main.s"), source).unwrap();
    fs::write(path.join("child.i"), included).unwrap();
    let result = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(path)
        .env("NO_COLOR", "1")
        .args([
            "--no-env",
            "--cpu",
            "6502",
            "main.s",
            "-b",
            "out.bin",
            "--labels",
            "out.labels",
        ])
        .output()
        .unwrap();
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    (
        fs::read(path.join("out.bin")).unwrap(),
        fs::read_to_string(path.join("out.labels")).unwrap(),
    )
}

#[test]
fn nested_calls_and_acquired_bodies_share_one_deterministic_sequence() {
    // All four templates use exactly the same private name stem.
    let source = r#"
.statement PUT byte:value
.unique()key = .value
 .byte .UNIQUE()key
.endstatement
.statement OTHER byte:value
.unique()key = .value+1
 .byte .unique()key
.endstatement
SEND .segment n
.unique()key = .n
 PUT .n
 OTHER .n
 .byte .unique()key
.endsegment
TEST .macro n
.unique()key = .n
 .SEND .n
 .byte .unique()key
.endmacro
 .TEST 10
 .TEST 20
 .SEND 30
 .include "child.i"
 PUT 50
"#;
    let child = " .SEND 40\n";
    let (bytes, labels) = build(source, child);
    assert_eq!(
        bytes,
        [10, 11, 10, 10, 20, 21, 20, 20, 30, 31, 30, 40, 41, 40, 50]
    );
    let names = labels
        .lines()
        .filter_map(|line| line.split(" = ").next()?.rsplit('.').next())
        .filter(|name| name.ends_with("_key"))
        .collect::<std::collections::HashSet<_>>();
    assert_eq!(names.len(), 15, "{labels}");
    assert_eq!((bytes, labels), build(source, child));
}

#[test]
fn whole_names_suffixes_and_scoped_repetition_preserve_literals() {
    let source = r#"
Emit .segment n
.unique() = .n
Tail.unique() = .unique()+1
 .byte .unique(),Tail.unique()
 .byte ".unique()",'.UNIQUE()' ; .unique()
.endsegment
 .bfor 2
 .Emit 3
 .endfor
"#;
    assert_eq!(build(source, "").0, b"\x03\x04.unique().UNIQUE()".repeat(2));
}
