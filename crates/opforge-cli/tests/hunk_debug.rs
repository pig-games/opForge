// SPDX-License-Identifier: GPL-3.0-or-later

use std::{fs, process::Command};

fn word(input: &mut &[u8]) -> u32 {
    let (word, rest) = input.split_at(4);
    *input = rest;
    u32::from_be_bytes(word.try_into().unwrap())
}

fn name(input: &mut &[u8]) -> String {
    let bytes = word(input) as usize * 4;
    let (name, rest) = input.split_at(bytes);
    *input = rest;
    String::from_utf8(name.to_vec())
        .unwrap()
        .trim_end_matches('\0')
        .to_string()
}

#[test]
fn hunk_debug_keeps_per_section_symbols_and_physical_source_lines() {
    let directory = tempfile::tempdir().unwrap();
    let directory = directory.path().canonicalize().unwrap();
    let root = directory.join("main.asm");
    let worker = directory.join("worker.inc");
    fs::write(
        &root,
        concat!(
            ".module main\n.cpu 68020\n.section entry,kind=code\nentry .block\n",
            " jsr worker\n rts\n.bend\n.endsection\n.include \"worker.inc\"\n",
            ".output \"full.hunk\", format=hunk, sections=entry,body, debug=full\n",
            ".output \"line.hunk\", format=hunk, sections=entry,body, debug=line\n",
            ".output \"plain.hunk\", format=hunk, sections=entry,body\n.endmodule\n",
        ),
    )
    .unwrap();
    fs::write(
        &worker,
        ".section body,kind=code\nworker .block\n moveq #5,d0\n addq.l #1,d0\n rts\n.bend\n.endsection\n",
    )
    .unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(&directory)
        .arg(&root)
        .arg("-I")
        .arg(&directory)
        .output()
        .unwrap();
    assert!(output.status.success(), "{:?}", output);

    let full = fs::read(directory.join("full.hunk")).unwrap();
    let line = fs::read(directory.join("line.hunk")).unwrap();
    let plain = fs::read(directory.join("plain.hunk")).unwrap();
    for (bytes, has_symbols) in [(&full, true), (&line, false)] {
        let (header, mut rest) = bytes.split_at(7 * 4);
        let mut stripped = header.to_vec();
        for (file, symbol, expected_lines) in [
            (&root, "main.entry", &[(5, 0), (6, 6)][..]),
            (&worker, "main.worker", &[(3, 0), (4, 2), (5, 4)][..]),
        ] {
            let segment_start = bytes.len() - rest.len();
            assert_eq!(word(&mut rest), 0x3e9);
            let code_bytes = word(&mut rest) as usize * 4;
            rest = &rest[code_bytes..];
            if file == &root {
                assert_eq!(word(&mut rest), 0x3ec);
                assert_eq!(word(&mut rest), 1);
                assert_eq!(word(&mut rest), 1);
                assert_eq!(word(&mut rest), 2);
                assert_eq!(word(&mut rest), 0);
            }
            stripped.extend_from_slice(&bytes[segment_start..bytes.len() - rest.len()]);
            if has_symbols {
                assert_eq!(word(&mut rest), 0x3f0);
                assert_eq!(name(&mut rest), symbol);
                assert_eq!(word(&mut rest), 0);
                assert_eq!(word(&mut rest), 0);
            }
            assert_eq!(word(&mut rest), 0x3f1);
            let size = word(&mut rest) as usize * 4;
            let (mut debug, after) = rest.split_at(size);
            rest = after;
            assert_eq!(word(&mut debug), 0);
            assert_eq!(word(&mut debug), u32::from_be_bytes(*b"LINE"));
            assert_eq!(name(&mut debug), file.to_string_lossy());
            for &(line, offset) in expected_lines {
                assert_eq!((word(&mut debug), word(&mut debug)), (line, offset));
            }
            assert!(debug.is_empty());
            assert_eq!(word(&mut rest), 0x3f2);
            stripped.extend_from_slice(&0x3f2_u32.to_be_bytes());
        }
        assert!(rest.is_empty());
        assert_eq!(stripped, plain);
    }
}
