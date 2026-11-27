// SPDX-License-Identifier: GPL-3.0-or-later

use std::{fs, process::Command};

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

    // HUNK_UNIT caller has one code section and a REF32 to arith.answer.
    let caller = [
        0x3e7u32, 0, 0x3e9, 2, 0x4eb90000, 0x00004e75, 0x3ef, 0x81000003, 0x61726974, 0x682e616e,
        0x73776572, 1, 2, 0, 0x3f2,
    ]
    .into_iter()
    .flat_map(u32::to_be_bytes)
    .collect::<Vec<_>>();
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
