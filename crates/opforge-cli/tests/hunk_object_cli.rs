// SPDX-License-Identifier: GPL-3.0-or-later

use std::{
    fs,
    path::Path,
    process::{Command, Output},
};

fn run(root: &Path, args: &[&str]) -> Output {
    let mut inputs = vec!["-i", "main.s"];
    inputs.extend_from_slice(args);
    invoke(root, &inputs)
}

fn invoke(root: &Path, args: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(root)
        .arg("--no-env")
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
fn source_objects_stay_under_the_selected_multi_input_directory() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    let sentinel = root.join("sentinel.o");
    fs::write(&sentinel, b"keep").unwrap();
    fs::write(root.join("other.s"), ".cpu 68020\n rts\n").unwrap();
    let rooted = sentinel.to_str().unwrap().replace('\\', "/");
    // Exercise a path rooted on the current drive, distinct from C:/file.o.
    #[cfg(windows)]
    let rooted = rooted.split_once(':').expect("local test drive").1;
    let args = ["-i", "main.s", "-i", "other.s", "-o", "build"];
    let source = format!("{ROUTINE}.output \"{rooted}\",format=hunk-object\n");
    fs::write(root.join("main.s"), &source).unwrap();
    let output = invoke(root, &args);
    assert!(!output.status.success(), "{output:?}");
    assert!(String::from_utf8_lossy(&output.stderr).contains("escapes resolved output root"));
    assert_eq!(fs::read_to_string(root.join("main.s")).unwrap(), source);
    assert_eq!(fs::read(&sentinel).unwrap(), b"keep");

    fs::write(
        root.join("main.s"),
        format!("{ROUTINE}.output \"nested/answer.o\",format=hunk-object\n"),
    )
    .unwrap();
    let output = invoke(root, &args);
    assert!(output.status.success(), "{output:?}");
    let object = fs::read(root.join("build/nested/answer.o")).unwrap();
    assert!(object.starts_with(&999u32.to_be_bytes()));
    assert!(object.windows(4).any(|s| s == [0x70, 42, 0x4e, 0x75]));
    assert!(!root.join("nested").exists());
    assert_eq!(fs::read(sentinel).unwrap(), b"keep");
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
    for (args, name) in [
        (
            &["--hunk-object", "out.o", "--dependencies", "main.d"][..],
            "out.o",
        ),
        (&["--dependencies", "main.d", "--hunk-object"][..], "main.o"),
    ] {
        let output = run(root, args);
        assert!(output.status.success(), "{output:?}");
        assert!(fs::read(root.join("app.hunk"))
            .unwrap()
            .starts_with(&1011u32.to_be_bytes()));
        assert!(fs::read(root.join(name))
            .unwrap()
            .starts_with(&999u32.to_be_bytes()));
        let deps = fs::read_to_string(root.join("main.d")).unwrap();
        assert!(deps.contains(name) && deps.contains("app.hunk"), "{deps}");
        for generated in [name, "app.hunk", "main.d"] {
            fs::remove_file(root.join(generated)).unwrap();
        }
    }
}

#[test]
fn object_rejects_empty_conflicting_and_multiple_input_requests() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    fs::write(root.join("main.s"), ROUTINE).unwrap();
    fs::write(root.join("other.s"), ROUTINE).unwrap();
    for args in [
        &["--hunk-object", ""][..],
        &["--hunk-object="],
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
fn omitted_object_name_matches_explicit_bytes_and_respects_output_base() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    fs::write(root.join("main.s"), ROUTINE).unwrap();
    let output = run(root, &["--hunk-object", "main.o"]);
    assert!(output.status.success(), "{output:?}");
    let expected = fs::read(root.join("main.o")).unwrap();
    for args in [
        &["main.s", "--hunk-object"][..],
        &["-i", "main.s", "--hunk-object"],
        &["-i", "main.s", "-o", "build/main", "--hunk-object"],
    ] {
        fs::remove_file(root.join("main.o")).unwrap();
        let output = invoke(root, args);
        assert!(output.status.success(), "{args:?} {output:?}");
        let path = if args.contains(&"build/main") {
            "build/main.o"
        } else {
            "main.o"
        };
        assert_eq!(fs::read(root.join(path)).unwrap(), expected);
    }
    assert_eq!(fs::read_to_string(root.join("main.s")).unwrap(), ROUTINE);
}

#[test]
fn current_folder_default_remains_available_but_source_value_is_ambiguous() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    fs::write(root.join("main.s"), ROUTINE).unwrap();
    for args in [
        &["--hunk-object", "main.s"][..],
        &["--hunk-object=main.s"],
        &["--hunk-object", "."],
    ] {
        let output = invoke(root, args);
        assert!(!output.status.success(), "{args:?} {output:?}");
        assert!(String::from_utf8_lossy(&output.stderr).contains("Ambiguous --hunk-object"));
        assert_eq!(fs::read_to_string(root.join("main.s")).unwrap(), ROUTINE);
    }
    for args in [
        &["--hunk-object", "legacy.obj"][..],
        &["--hunk-object", "legacy"],
        &["--hunk-object"],
    ] {
        let output = invoke(root, args);
        assert!(output.status.success(), "{args:?} {output:?}");
        let derived = format!("{}.o", root.file_name().unwrap().to_str().unwrap());
        let name = args.get(1).copied().unwrap_or(&derived);
        let unit = fs::read(root.join(name)).unwrap();
        assert!(unit.starts_with(&999u32.to_be_bytes()));
        assert!(unit.windows(4).any(|s| s == [0x70, 42, 0x4e, 0x75]));
    }
}

#[test]
fn omitted_destination_conflict_preserves_all_existing_bytes() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    let source = format!("{ROUTINE}.output \"main.o\",format=hunk-object\n");
    fs::write(root.join("main.s"), &source).unwrap();
    fs::write(root.join("main.o"), b"object sentinel").unwrap();
    let output = run(root, &["--hunk-object"]);
    assert!(!output.status.success(), "{output:?}");
    assert!(String::from_utf8_lossy(&output.stderr).contains("destination conflicts"));
    assert_eq!(fs::read_to_string(root.join("main.s")).unwrap(), source);
    assert_eq!(fs::read(root.join("main.o")).unwrap(), b"object sentinel");
}

#[test]
fn cli_reports_cannot_truncate_dependencies_or_share_object_destinations() {
    let source = ".cpu 68020\n.include \"value.i\"\n rts\n";
    for (report, target) in [
        ("-E", "value.i"),
        ("--fixits-output", "value.i"),
        ("-E", "main.o"),
        ("--fixits-output", "main.o"),
        ("-E", "out.lst"),
        ("--fixits-output", "out.lst"),
    ] {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path();
        let files = [
            ("main.s", source),
            ("value.i", " .byte 42,0\n"),
            ("out.lst", "listing sentinel"),
            ("main.o", "object sentinel"),
        ];
        for (name, bytes) in files {
            fs::write(root.join(name), bytes).unwrap();
        }
        let output = run(root, &[report, target, "-l", "out.lst", "--hunk-object"]);
        assert!(!output.status.success(), "{report} {target}: {output:?}");
        assert!(String::from_utf8_lossy(&output.stderr).contains("destination conflicts"));
        for (name, bytes) in files {
            assert_eq!(
                fs::read_to_string(root.join(name)).unwrap(),
                bytes,
                "{name}"
            );
        }
    }
}

#[test]
fn failed_preprocessing_cannot_redirect_diagnostics_into_the_bad_include() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    let included = ".include \"does-not-exist.i\"\n";
    fs::write(
        root.join("main.s"),
        ".cpu 68020\n.include \"value.i\"\n rts\n",
    )
    .unwrap();
    fs::write(root.join("value.i"), included).unwrap();
    let output = run(root, &["-E", "value.i", "--hunk-object"]);
    assert!(!output.status.success(), "{output:?}");
    assert_eq!(fs::read_to_string(root.join("value.i")).unwrap(), included);
    assert!(!root.join("main.o").exists());
}

#[test]
fn rejected_or_unavailable_report_paths_leave_the_object_alone() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    for (source, args) in [
        (ROUTINE, &["-E", "missing/log.txt", "--hunk-object"][..]),
        (
            ROUTINE,
            &["-E", "main.o", "--fixits-output", "main.o", "--hunk-object"],
        ),
        (
            ".include \"missing.i\"\n",
            &["-E", "main.o", "--hunk-object"],
        ),
        (
            ".include \"missing.i\"\n",
            &["--fixits-output", "main.o", "--hunk-object", "main.o"],
        ),
        (
            ".include \"missing.i\"\n",
            &["-E", "main.o", "-o", "main", "--hunk-object"],
        ),
    ] {
        fs::write(root.join("main.s"), source).unwrap();
        fs::write(root.join("main.o"), b"keep").unwrap();
        let output = run(root, args);
        assert!(!output.status.success(), "{args:?} {output:?}");
        assert_eq!(fs::read(root.join("main.o")).unwrap(), b"keep", "{args:?}");
        assert_eq!(fs::read_to_string(root.join("main.s")).unwrap(), source);
    }
}

#[test]
fn case_aliases_of_new_output_paths_follow_the_destination_filesystem() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    fs::write(root.join("main.s"), ROUTINE).unwrap();
    let aliases = root.join("MAIN.S").exists();
    let output = run(root, &["-l", "OUT.O", "--hunk-object", "out.o"]);
    if aliases {
        assert!(!output.status.success(), "{output:?}");
        assert!(!root.join("out.o").exists());
        assert!(String::from_utf8_lossy(&output.stderr).contains("destination conflicts"));
    } else {
        assert!(output.status.success(), "{output:?}");
        assert!(fs::read(root.join("out.o"))
            .unwrap()
            .starts_with(&999u32.to_be_bytes()));
        assert_ne!(
            fs::read(root.join("OUT.O")).unwrap(),
            fs::read(root.join("out.o")).unwrap()
        );
    }
}

#[test]
fn distinct_reports_and_object_keep_their_own_contents() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    fs::write(root.join("main.s"), ROUTINE).unwrap();
    fs::write(root.join("errors.txt"), b"replace me").unwrap();
    let output = run(
        root,
        &[
            "-E",
            "errors.txt",
            "--fixits-output",
            "fix.json",
            "--hunk-object",
        ],
    );
    assert!(output.status.success(), "{output:?}");
    assert_eq!(fs::read(root.join("errors.txt")).unwrap(), b"");
    serde_json::from_slice::<serde_json::Value>(&fs::read(root.join("fix.json")).unwrap()).unwrap();
    assert!(fs::read(root.join("main.o"))
        .unwrap()
        .starts_with(&999u32.to_be_bytes()));
}

#[test]
fn explicit_sections_require_source_selection_before_any_output_is_opened() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    let source = concat!(
        ".cpu 68020\n.section text,kind=code\n rts\n.endsection\n",
        ".section gfx,kind=data\n.long $12345678\n.endsection\n",
        ".section work,kind=bss\n.res byte,8\n.endsection\n",
        ".output \"selected.o\",format=hunk-object,sections=text,gfx,work\n"
    );
    fs::write(root.join("main.s"), source).unwrap();
    for path in ["selected.o", "main.o", "main.lst"] {
        fs::write(root.join(path), b"keep").unwrap();
    }
    let output = run(root, &["-l", "--hunk-object"]);
    assert!(!output.status.success(), "{output:?}");
    assert!(
        String::from_utf8_lossy(&output.stderr).contains("use .output"),
        "{output:?}"
    );
    for path in ["selected.o", "main.o", "main.lst"] {
        assert_eq!(fs::read(root.join(path)).unwrap(), b"keep");
    }
    let output = run(root, &[]);
    assert!(output.status.success(), "{output:?}");
    let unit = fs::read(root.join("selected.o")).unwrap();
    for records in [
        &[1001u32, 1, 0x4e75_4e71, 1010][..],
        &[1002, 1, 0x1234_5678, 1010],
        &[1003, 2, 1010],
    ] {
        let bytes: Vec<_> = records.iter().flat_map(|word| word.to_be_bytes()).collect();
        assert!(
            unit.windows(bytes.len()).any(|part| part == bytes),
            "{unit:02x?}"
        );
    }
}

#[test]
fn motorola_section_switches_keep_code_data_bss_exports_and_relocations() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    fs::write(
        root.join("main.s"),
        concat!(
            ".cpu 68020\n SECTION text,CODE\n XDEF _Fetch\n_Fetch:\n",
            " move.l #bytes_here,d0\n rts\n SECTION gfx,DATA\n",
            "bytes_here:\n dc.l $12345678\n SECTION work,BSS\n ds.b 8\n"
        ),
    )
    .unwrap();
    let output = run(root, &["--syntax", "mot", "--hunk-object", "main.o"]);
    assert!(output.status.success(), "{output:?}");
    let expected = fs::read(root.join("main.o")).unwrap();
    for records in [
        // The implicit empty CODE hunk precedes text; gfx is hunk 2.
        &[1001u32, 2, 0x203c_0000, 0x0000_4e75, 1004, 1, 2, 2, 0][..],
        &[1002, 1, 0x1234_5678, 1010],
        &[1003, 2, 1010],
    ] {
        let bytes: Vec<_> = records.iter().flat_map(|word| word.to_be_bytes()).collect();
        assert!(
            expected.windows(bytes.len()).any(|part| part == bytes),
            "{expected:02x?}"
        );
    }
    assert!(expected.windows(6).any(|part| part == b"_Fetch"));
    fs::remove_file(root.join("main.o")).unwrap();
    let output = run(root, &["--syntax", "mot", "--hunk-object"]);
    assert!(output.status.success(), "{output:?}");
    assert_eq!(fs::read(root.join("main.o")).unwrap(), expected);
}

#[cfg(any(unix, windows))]
#[test]
fn source_alias_destinations_are_rejected_without_changing_source_bytes() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    fs::write(root.join("main.s"), ROUTINE).unwrap();
    #[cfg(unix)]
    std::os::unix::fs::symlink("main.s", root.join("symbolic.o")).unwrap();
    fs::hard_link(root.join("main.s"), root.join("hard.o")).unwrap();
    for name in [
        #[cfg(unix)]
        "symbolic.o",
        "hard.o",
        "./main.s",
    ] {
        for args in [&["--hunk-object", name][..], &["--hunk-object", "-E", name]] {
            let output = run(root, args);
            assert!(!output.status.success(), "{name} {output:?}");
            assert!(String::from_utf8_lossy(&output.stderr).contains("destination conflicts"));
            assert_eq!(fs::read_to_string(root.join("main.s")).unwrap(), ROUTINE);
            assert_eq!(fs::read_to_string(root.join(name)).unwrap(), ROUTINE);
        }
    }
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
        &["--hunk-object", "existing.o", "-l", "main.s"],
        &["--hunk-object", "existing.o", "--dependencies", "main.s"],
        &["--hunk-object", "existing.o", "-E", "main.s"],
        &["--hunk-object", "existing.o", "--fixits-output", "main.s"],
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
