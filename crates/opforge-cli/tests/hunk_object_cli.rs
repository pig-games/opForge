// SPDX-License-Identifier: GPL-3.0-or-later

use std::{
    fs,
    path::Path,
    process::{Command, Output},
};

fn run(root: &Path, args: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(root)
        .args(["--no-env", "-i", "main.s"])
        .args(args)
        .output()
        .unwrap()
}

const ROUTINE: &str = ".cpu 68020\n.export _Answer\n_Answer:\n moveq #42,d0\n rts\n";

#[test]
fn explicit_hunk_object_is_linkable_and_uses_the_exact_filename() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    fs::write(root.join("main.s"), ROUTINE).unwrap();
    let output = run(root, &["-o", "build/main", "--hunk-object", "answer"]);
    assert!(output.status.success(), "{output:?}");
    let object = fs::read(root.join("build/answer")).unwrap();
    assert!(object.starts_with(&999u32.to_be_bytes())); // HUNK_UNIT
    assert!(object.windows(7).any(|s| s == b"_Answer"));
    assert!(object.windows(4).any(|s| s == [0x70, 42, 0x4e, 0x75]));

    fs::write(root.join("main.s"), ".cpu 68020\n rts\n").unwrap();
    let output = run(root, &["--hunk", "answer.o"]);
    assert!(output.status.success(), "{output:?}");
    assert!(fs::read(root.join("answer.o"))
        .unwrap()
        .starts_with(&1011u32.to_be_bytes())); // HUNK_HEADER
}

#[test]
fn cli_object_and_source_executable_can_coexist_as_dependency_targets() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    fs::write(
        root.join("main.s"),
        format!("{ROUTINE}.output \"app.hunk\",format=hunk\n"),
    )
    .unwrap();
    let output = run(
        root,
        &["--hunk-object", "out.o", "--dependencies", "main.d"],
    );
    assert!(output.status.success(), "{output:?}");
    assert!(root.join("app.hunk").is_file());
    assert!(root.join("out.o").is_file());
    let deps = fs::read_to_string(root.join("main.d")).unwrap();
    assert!(
        deps.contains("out.o") && deps.contains("app.hunk"),
        "{deps}"
    );
}

#[test]
fn object_requires_an_explicit_unambiguous_destination() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    fs::write(root.join("main.s"), ROUTINE).unwrap();
    fs::write(root.join("other.s"), ROUTINE).unwrap();
    for args in [
        &["--hunk-object"][..],
        &["--hunk-object", ""],
        &["--hunk-object", "out.o", "--hunk"],
        &["--hunk-object", "out.o", "-i", "other.s"],
    ] {
        let output = run(root, args);
        assert!(!output.status.success(), "{args:?} {output:?}");
        assert!(
            String::from_utf8_lossy(&output.stderr).contains("--hunk-object"),
            "{output:?}"
        );
    }
    assert!(!root.join("out.o").exists());
}

#[test]
fn object_conflicts_are_rejected_before_writing() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    let source = format!("{ROUTINE}.output \"other.o\",format=hunk-object\n");
    fs::write(root.join("main.s"), &source).unwrap();
    fs::write(root.join("existing.o"), b"keep").unwrap();
    for args in [
        &["--hunk-object", "main.s"][..],
        &["--hunk-object", "./other.o"],
        &["--hunk-object", "existing.o", "-l", "existing.o"],
        &["--hunk-object", "existing.o", "-b", "existing.o"],
        &[
            "--hunk-object",
            "existing.o",
            "--dependencies",
            "existing.o",
        ],
    ] {
        let output = run(root, args);
        assert!(!output.status.success(), "{args:?} {output:?}");
        assert!(
            String::from_utf8_lossy(&output.stderr).contains("destination conflicts"),
            "{output:?}"
        );
        assert_eq!(fs::read_to_string(root.join("main.s")).unwrap(), source);
        assert_eq!(fs::read(root.join("existing.o")).unwrap(), b"keep");
        assert!(!root.join("other.o").exists());
    }
}

#[test]
fn executable_alone_cannot_drop_exports() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    fs::write(root.join("main.s"), ROUTINE).unwrap();
    let output = run(root, &["--hunk", "main.hunk"]);
    assert!(!output.status.success());
    assert!(
        String::from_utf8_lossy(&output.stderr).contains(".export requires Hunk object output"),
        "{output:?}"
    );
    assert!(!root.join("main.hunk").exists());
}

#[test]
fn cli_object_cannot_link_static_libraries() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    fs::write(
        root.join("main.s"),
        concat!(
            ".module main\n.cpu 68020\n.section code,kind=code\n.pub\n",
            "one: moveq #1,d0\n rts\n.endsection\n",
            ".output \"other.lib\", format=hunklib, sections=code\n.endmodule\n"
        ),
    )
    .unwrap();
    let output = run(root, &[]);
    assert!(output.status.success(), "{output:?}");
    fs::write(
        root.join("main.s"),
        format!(".linklib \"other.lib\" as other\n{ROUTINE}"),
    )
    .unwrap();
    let output = run(root, &["--hunk-object", "out.o"]);
    assert!(!output.status.success());
    assert!(
        String::from_utf8_lossy(&output.stderr)
            .contains(".linklib requires Hunk executable output"),
        "{output:?}"
    );
    assert!(!root.join("out.o").exists());
}

#[test]
fn explicit_exports_are_section_relative_and_independent_of_pub() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    let body = concat!(
        ".module main\n.cpu 68000\n.region ram, $1000, $10ff\n",
        ".section code,kind=code\n.pub\nother: nop\n_Exact: rts\n.endsection\n",
        ".place code in ram\n.export _Exact\n",
        ".output \"unit.o\",format=\"hunk-object\",sections=code\n.endmodule\n"
    );
    fs::write(root.join("main.s"), body).unwrap();
    let output = run(root, &[]);
    assert!(output.status.success(), "{output:?}");
    let unit = fs::read(root.join("unit.o")).unwrap();
    assert!(unit.ends_with(b"\0\0\x03\xef\x01\0\0\x02_Exact\0\0\0\0\0\x02\0\0\0\0\0\0\x03\xf2"));
    assert!(!unit.windows(5).any(|s| s == b"other"));
    let omitted = body
        .replace(
            ".place code",
            ".section data,kind=data\n.byte 0\n.endsection\n.place code",
        )
        .replace("sections=code", "sections=data")
        .replace("unit.o", "omit.o");
    fs::write(root.join("main.s"), omitted).unwrap();
    let output = run(root, &[]);
    assert!(
        !output.status.success()
            && String::from_utf8_lossy(&output.stderr).contains("outside the sections"),
        "{output:?}"
    );
    assert!(!root.join("omit.o").exists());
}

#[test]
fn invalid_or_unbound_export_names_never_generate_units() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    for declaration in [
        ".export Missing",
        ".export _answer",
        ".export _Answer\n.export _Answer",
        "Constant = 1\n.export Constant",
        ".export _Answer+1",
        ".export a.b",
        ".export _Answer,other",
        ".export \"_Answer\"",
    ] {
        fs::write(
            root.join("main.s"),
            format!(".cpu 68000\n{declaration}\n_Answer: rts\n"),
        )
        .unwrap();
        let output = run(root, &["--hunk-object", "bad.o"]);
        assert!(!output.status.success(), "{declaration} {output:?}");
        assert!(!root.join("bad.o").exists());
    }
}

#[test]
fn local_address_in_instruction_keeps_the_addend_and_section_relocation() {
    // Compared with Apollo vasm 2.0g -Fhunk -m68080 -m68881 -opt-speed -kick1hunks.
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    fs::write(
        root.join("main.s"),
        concat!(
            "    XDEF _Fetch\n_Fetch:\n    move.l #bytes_here+2,d0\n    rts\n",
            "bytes_here:\n    dc.b 1,2,3,4\n"
        ),
    )
    .unwrap();
    let output = run(
        root,
        &[
            "--cpu",
            "68080",
            "--syntax",
            "mot",
            "--hunk-object",
            "relocate.o",
        ],
    );
    assert!(output.status.success(), "{output:?}");
    let unit = fs::read(root.join("relocate.o")).unwrap();
    // HUNK_CODE, HUNK_RELOC32 at offset 2 targeting CODE, EXT_DEF and END.
    let records = [
        1001u32,
        3,
        0x203c_0000,
        0x000a_4e75,
        0x0102_0304,
        1004,
        1,
        0,
        2,
        0,
        1007,
        0x0100_0002,
        0x5f46_6574,
        0x6368_0000,
        0,
        0,
        1010,
    ];
    assert!(unit.ends_with(
        &records
            .into_iter()
            .flat_map(u32::to_be_bytes)
            .collect::<Vec<_>>()
    ));
}
