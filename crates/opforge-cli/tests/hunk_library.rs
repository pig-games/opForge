// SPDX-License-Identifier: GPL-3.0-or-later

use std::{fs, process::Command};

#[test]
fn assembly_builds_a_missing_archive_and_reuses_it_without_its_source() {
    let temp = tempfile::tempdir().unwrap();
    let root = temp.path();
    fs::create_dir(root.join("src")).unwrap();
    fs::write(
        root.join("src/main.asm"),
        concat!(
            ".module main\n.cpu 68020\n",
            ".linklib \"arith.lib\" from \"arith.asm\" as math\n",
            ".section entry,kind=code\n jsr math.answer\n rts\n.endsection\n",
            ".output \"app.hunk\", format=hunk, sections=entry\n.endmodule\n",
        ),
    )
    .unwrap();
    let producer = root.join("src/arith.asm");
    let producer_text = include_str!("../../opforge-asm/tests/fixtures/hunk_split_library.asm")
        .replace("\"arith.lib\"", "\"build/arith.lib\"");
    fs::write(&producer, &producer_text).unwrap();
    let run = |source: &str| {
        Command::new(env!("CARGO_BIN_EXE_opforge"))
            .current_dir(root)
            .args(["-I", "build", source])
            .output()
            .unwrap()
    };
    let archive = root.join("build/arith.lib");
    let executable = root.join("app.hunk");
    let result = run("src/main.asm");
    assert!(result.status.success(), "{result:?}");
    let generated = fs::read(&archive).unwrap();
    let linked = fs::read(&executable).unwrap();
    assert!(linked.len() > 32);
    assert!(!linked.windows(2).any(|bytes| bytes == [0x70, 99]));

    fs::remove_file(&producer).unwrap();
    let result = run("src/main.asm");
    assert!(result.status.success(), "{result:?}");
    assert_eq!(fs::read(&archive).unwrap(), generated);
    assert_eq!(fs::read(&executable).unwrap(), linked);

    fs::write(&producer, &producer_text).unwrap();
    let result = run("src/arith.asm");
    assert!(result.status.success(), "{result:?}");
    assert_eq!(fs::read(&archive).unwrap(), generated);

    fs::write(&archive, b"broken archive").unwrap();
    let result = run("src/main.asm");
    assert!(!result.status.success(), "{result:?}");
    assert_eq!(fs::read(&archive).unwrap(), b"broken archive");
    assert_eq!(fs::read(&executable).unwrap(), linked);
}

#[test]
fn a_missing_archive_requires_a_matching_producer_output() {
    let temp = tempfile::tempdir().unwrap();
    let root = temp.path();
    fs::write(
        root.join("main.asm"),
        concat!(
            ".module main\n.cpu 68020\n",
            ".linklib \"arith.lib\" from \"arith.asm\", answer=arith.answer\n",
            ".section code,kind=code\n jsr answer\n rts\n.endsection\n",
            ".output \"app.hunk\", format=hunk, sections=code\n.endmodule\n",
        ),
    )
    .unwrap();
    fs::write(
        root.join("arith.asm"),
        include_str!("../../opforge-asm/tests/fixtures/hunk_split_library.asm")
            .replace("\"arith.lib\"", "\"wrong.lib\""),
    )
    .unwrap();
    let run = || {
        Command::new(env!("CARGO_BIN_EXE_opforge"))
            .current_dir(root)
            .arg("main.asm")
            .output()
            .unwrap()
    };
    let result = run();
    assert!(!result.status.success(), "{result:?}");
    assert!(String::from_utf8_lossy(&result.stderr).contains("matching hunklib output"));
    for path in ["app.hunk", "arith.lib", "wrong.lib"] {
        assert!(!root.join(path).exists(), "{path}");
    }

    fs::rename(root.join("arith.asm"), root.join("unused.asm")).unwrap();
    fs::write(
        root.join("arith.asm"),
        ".module arith\n.cpu 68020\n.linklib \"main.lib\" from \"main.asm\"\n.endmodule\n",
    )
    .unwrap();
    let result = run();
    assert!(!result.status.success(), "{result:?}");
    assert!(String::from_utf8_lossy(&result.stderr).contains("Circular static archive dependency"));
}

#[test]
fn library_metadata_follows_the_selected_build_roots() {
    let temp = tempfile::tempdir().unwrap();
    let root = temp.path().canonicalize().unwrap();
    fs::write(
        root.join("main.asm"),
        concat!(
            ".module main\n.cpu 68020\n.use arith\n.section entry,kind=code\n",
            " jsr arith.answer\n rts\n.endsection\n",
            ".output \"app.hunk\", format=hunk, sections=entry,code,data\n.endmodule\n"
        ),
    )
    .unwrap();
    fs::write(
        root.join("arith.asm"),
        concat!(
            ".module arith\n.cpu 68020\n.section code,kind=code\n.pub\nanswer .block\n",
            " lea table,a0\n move.l (a0),d0\n rts\n.bend\n.endsection\n.priv\n",
            ".section data,kind=data\ntable .long 42\n.endsection\n",
            ".output \"arith.lib\", format=hunklib, sections=code,data\n.endmodule\n"
        ),
    )
    .unwrap();
    fs::write(
        root.join("other.asm"),
        concat!(
            ".module other\n.cpu 68020\n.section code,kind=code\n.pub\n",
            "one: moveq #1,d0\n rts\n.endsection\n",
            ".output \"other.lib\", format=hunklib, sections=code\n.endmodule\n"
        ),
    )
    .unwrap();
    let build = |inputs: &[&str]| {
        let mut command = Command::new(env!("CARGO_BIN_EXE_opforge"));
        command.current_dir(&root).arg("-M").arg(&root);
        for name in inputs {
            command.arg("-i").arg(root.join(name));
        }
        let output = command.output().unwrap();
        assert!(output.status.success(), "{output:?}");
    };
    build(&["main.asm"]);
    assert!(root.join("app.hunk").is_file());
    assert!(!root.join("arith.lib").exists());
    let executable = fs::read(root.join("app.hunk")).unwrap();

    build(&["main.asm", "arith.asm", "other.asm"]);
    assert_eq!(fs::read(root.join("app.hunk")).unwrap(), executable);
    let arith = fs::read(root.join("arith.lib")).unwrap();
    let other = fs::read(root.join("other.lib")).unwrap();
    for (archive, export) in [(&arith, b"arith.answer".as_slice()), (&other, b"other.one")] {
        assert_eq!(&archive[..4], &0x3fa_u32.to_be_bytes());
        assert!(archive.windows(export.len()).any(|name| name == export));
    }
    assert!(!arith
        .windows(b"arith.table".len())
        .any(|name| name == b"arith.table"));
    assert!(!other
        .windows(b"arith.answer".len())
        .any(|name| name == b"arith.answer"));

    let caller = arith_caller();
    fs::write(root.join("caller.o"), &caller).unwrap();
    let link = |args: &[&str]| {
        Command::new(env!("CARGO_BIN_EXE_opforge"))
            .current_dir(&root)
            .arg("link")
            .arg("caller.o")
            .args(args)
            .output()
            .unwrap()
    };
    let output = link(&[
        "--library",
        "other.lib",
        "--library",
        "arith.lib",
        "-o",
        "linked.hunk",
    ]);
    assert!(output.status.success(), "{output:?}");
    let linked = fs::read(root.join("linked.hunk")).unwrap();
    assert_eq!(&linked[..4], &0x3f3_u32.to_be_bytes());
    // Caller, arith's code, and arith's data. The unrelated member is unused.
    assert_eq!(&linked[8..12], &3u32.to_be_bytes());
    assert!(linked
        .windows(16)
        .any(|record| record == [0, 0, 3, 0xec, 0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 2]));
    let output = link(&["--library", "other.lib", "-o", "linked.hunk"]);
    assert!(!output.status.success(), "{output:?}");
    assert!(
        String::from_utf8_lossy(&output.stderr).contains("Unresolved Hunk symbol: arith.answer")
    );
    assert_eq!(fs::read(root.join("linked.hunk")).unwrap(), linked);
    let output = link(&["--library", "arith.lib", "-o", "caller.o"]);
    assert!(!output.status.success(), "{output:?}");
    assert_eq!(fs::read(root.join("caller.o")).unwrap(), caller);
}

fn arith_caller() -> Vec<u8> {
    // HUNK_UNIT caller has one code section and a REF32 to arith.answer.
    [
        0x3e7u32, 0, 0x3e9, 2, 0x4eb90000, 0x00004e75, 0x3ef, 0x81000003, 0x61726974, 0x682e616e,
        0x73776572, 1, 2, 0, 0x3f2,
    ]
    .into_iter()
    .flat_map(u32::to_be_bytes)
    .collect()
}

#[test]
fn split_library_includes_only_members_reachable_from_the_caller() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    fs::write(
        root.join("arith.asm"),
        include_bytes!("../../opforge-asm/tests/fixtures/hunk_split_library.asm"),
    )
    .unwrap();
    fs::write(root.join("caller.o"), arith_caller()).unwrap();
    let run = |args: &[&str]| {
        let output = Command::new(env!("CARGO_BIN_EXE_opforge"))
            .current_dir(root)
            .args(args)
            .output()
            .unwrap();
        assert!(output.status.success(), "{output:?}");
    };
    run(&["arith.asm"]);
    run(&[
        "link",
        "caller.o",
        "--library",
        "arith.lib",
        "-o",
        "app.hunk",
    ]);
    let archive = fs::read(root.join("arith.lib")).unwrap();
    let app = fs::read(root.join("app.hunk")).unwrap();
    let contains =
        |bytes: &[u8], marker: &[u8]| bytes.windows(marker.len()).any(|window| window == marker);
    assert!(contains(&archive, b"arith.unused"));
    assert!(!contains(&app, b"arith.unused"));
    assert!(!contains(&app, &[0x70, 99])); // unused member's MOVEQ
    assert_eq!(&app[8..12], &5u32.to_be_bytes()); // caller plus entry, helper, data and BSS
    assert!(contains(&app, &[0, 0, 0, 17, 0, 0, 0, 42]));
}

#[test]
fn assembly_links_source_declared_libraries() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    let dependency = root.join("modules");
    fs::create_dir(&dependency).unwrap();
    fs::write(
        dependency.join("arith.asm"),
        include_bytes!("../../opforge-asm/tests/fixtures/hunk_split_library.asm"),
    )
    .unwrap();
    let run = |cwd: &std::path::Path, args: &[&str]| {
        Command::new(env!("CARGO_BIN_EXE_opforge"))
            .current_dir(cwd)
            .args(args)
            .output()
            .unwrap()
    };
    let built = run(&dependency, &["arith.asm"]);
    assert!(built.status.success(), "{built:?}");
    fs::rename(dependency.join("arith.asm"), root.join("unused-source.txt")).unwrap();

    const DECLARATION: &str =
        ".linklib \"modules/arith.lib\", answer=arith.answer, unused=arith.unused";
    const MAIN: &str = ".module main\n.cpu 68020\n        {library}\n.section entry,kind=code\n jsr answer\n rts\n .byte 0\nlocalPointer .long localPointer\n.endsection\n        .output \"main.hunk\", format=hunk, sections=entry, debug=full\n.endmodule\n";
    let write_main = |declaration: &str| {
        fs::write(
            root.join("main.asm"),
            MAIN.replace("{library}", declaration),
        )
        .unwrap();
    };
    write_main(DECLARATION);
    let output = run(root, &["main.asm", "--dependencies", "deps.mk"]);
    assert!(output.status.success(), "{output:?}");
    let app = fs::read(root.join("main.hunk")).unwrap();
    assert_eq!(&app[8..12], &5u32.to_be_bytes());
    assert!(app.windows(4).any(|bytes| bytes == b"LINE"));
    assert!(!app
        .windows(b"arith.unused".len())
        .any(|bytes| bytes == b"arith.unused"));
    assert!(fs::read_to_string(root.join("deps.mk"))
        .unwrap()
        .contains("modules/arith.lib"));

    for (declaration, call) in [
        (r#".linklib "modules/arith.lib" as arith"#, "arith.answer"),
        (r#".linklib "modules/arith.lib""#, "arith.answer"),
        (r#".linklib "modules/arith.lib" as math"#, "math.answer"),
    ] {
        fs::write(
            root.join("main.asm"),
            MAIN.replace("{library}", declaration)
                .replace("jsr answer", &format!("jsr {call}")),
        )
        .unwrap();
        let linked = run(root, &["main.asm"]);
        assert!(linked.status.success(), "{declaration}: {linked:?}");
        assert_eq!(fs::read(root.join("main.hunk")).unwrap(), app);
    }

    // Internal odd-offset fixups pass through. The linker still must reject
    // an odd-offset external addend it would have to patch.
    fs::write(
        root.join("main.asm"),
        MAIN.replace("{library}", DECLARATION)
            .replace("localPointer .long localPointer", ".long answer"),
    )
    .unwrap();
    let unaligned_external = run(root, &["main.asm"]);
    assert!(
        !unaligned_external.status.success(),
        "{unaligned_external:?}"
    );
    assert!(String::from_utf8_lossy(&unaligned_external.stderr)
        .contains("Invalid Hunk link relocation"));
    assert_eq!(fs::read(root.join("main.hunk")).unwrap(), app);

    write_main(&DECLARATION.replace("arith.answer", "arith.missing"));
    let missing = run(root, &["main.asm"]);
    assert!(!missing.status.success(), "{missing:?}");
    assert!(String::from_utf8_lossy(&missing.stderr).contains("Unresolved Hunk symbol"));
    assert_eq!(fs::read(root.join("main.hunk")).unwrap(), app);

    write_main(&format!("{DECLARATION}\n.if answer\n.endif"));
    let condition = run(root, &["main.asm"]);
    assert!(!condition.status.success(), "{condition:?}");
    assert!(String::from_utf8_lossy(&condition.stderr).contains("External Hunk symbols require"));

    fs::write(dependency.join("bridge.asm"), concat!(
        ".module bridge\n.cpu 68020\n.linklib \"arith.lib\", answer=arith.answer\n",
        ".section bridge_code,kind=code\n.pub\ncall .block\n jsr answer\n rts\n.bend\n.endsection\n.endmodule\n",
    )).unwrap();
    fs::write(
        root.join("nested.asm"),
        concat!(
            ".module nested\n.cpu 68020\n.use bridge\n.section entry,kind=code\n",
            " jsr bridge.call\n rts\n.endsection\n",
            ".output \"nested.hunk\", format=hunk, sections=entry,bridge_code\n.endmodule\n",
        ),
    )
    .unwrap();
    let linked = run(root, &["nested.asm"]);
    assert!(linked.status.success(), "{linked:?}");
    let nested = fs::read(root.join("nested.hunk")).unwrap();
    assert_eq!(&nested[8..12], &6u32.to_be_bytes());
}
