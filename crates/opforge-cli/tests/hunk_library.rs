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
}
