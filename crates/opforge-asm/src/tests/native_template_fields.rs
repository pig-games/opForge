// SPDX-License-Identifier: GPL-3.0-or-later
//! Live Desktop oracles and exact native artifacts for reusable template primitives.
use super::native_active_includes::oracle_result;
use super::native_iterable_loops::{build_image, scratch};
use super::native_source_cases::{self, Case};
use super::native_while_layouts::{hunk_oracle, native_case};
use super::*;

const MOT: &str = include_str!("../../../../support/compat/mot.i");

fn cases() -> Vec<Case> {
    let mut cases = Vec::new();
    let mut add = |name: &str, body: &str, expected: Option<&[u8]>| {
        cases.push(Case {
            name: name.into(),
            cpu: "68020".into(),
            files: vec![("entry.asm", format!(".cpu 68020\n.org 0\n{body}\n.end\n"))],
            expected: expected.map(<[u8]>::to_vec),
        });
    };
    add(
        "unique-statement",
        r#".statement Pair byte:value
.unique()key = .value
 .byte .UNIQUE()key
.endstatement
 Pair 11
 Pair 22"#,
        Some(&[11, 22]),
    );
    add(
        "unique-segment",
        "Emit .segment n\nkey.unique() = .n\n .byte key.unique()\n.ends\n .Emit 13\n .Emit 17",
        Some(&[13, 17]),
    );
    add(
        "unique-macro",
        "Emit .macro n\n.unique() = .n\n .byte .unique()\n.endmacro\n .Emit 19\n .Emit 23",
        Some(&[19, 23]),
    );
    add(
        "unique-nested",
        r#".statement Inner byte:value
.unique()key = .value+1
 .byte .unique()key
.endstatement
Outer .segment n
.unique()key = .n
 Inner .n
 .byte .unique()key
.ends
 .Outer 6
 .Outer 8"#,
        Some(&[7, 6, 9, 8]),
    );
    add(
        "unique-string",
        "Emit .segment\n .byte \".unique()\" ; .unique()\n.ends\n .Emit",
        Some(b".unique()"),
    );
    add(
        "unique-label",
        "Row .segment\n.unique()here:\n .word .unique()here\n.ends\n .Row\n .Row",
        Some(&[0, 0, 0, 2]),
    );
    add(
        "unique-scoped",
        "Emit .segment n\n.unique()k = .n\n .byte .unique()k\n.ends\n .bfor 2\n .Emit 42\n .endfor",
        Some(&[42, 42]),
    );
    add(
        "unique-twice",
        r#"Row .segment n
.unique()a = .n
.unique()b = .n+1
 .byte .unique()a,.unique()b
.ends
 .Row 3
 .Row 6"#,
        Some(&[3, 4, 6, 7]),
    );
    add(
        "unique-mixed",
        r#"Row .segment unique
.unique() = .unique
Tail.unique() = .unique()+1
 .byte .unique(),Tail.unique(),".unique()"
.ends
 .Row 3"#,
        Some(b"\x03\x04.unique()"),
    );
    let mut many =
        String::from("Row .segment a,b,c,d,e,f,g,h,i\n.unique() = .9\n .byte .unique()\n.ends\n");
    for i in 1..=10 {
        many.push_str(&format!(" .Row 1,2,3,4,5,6,7,8,{i}\n"));
    }
    many.push_str(" .byte __opforge_unique_10_");
    add(
        "unique-positional",
        &many,
        Some(&[1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 10]),
    );
    add(
        "ident-twice",
        r#"Emit .segment List<ident> names
 .for item in .names ; preserve spelling
 .byte ".item"
 .endfor
 .for other in .names
 .byte .other
 .endfor
.ends
Aaa .const 1
Bbb .const 2
 .Emit Aaa, Bbb"#,
        Some(b"AaaBbb\x01\x02"),
    );
    for (name, body) in [
        ("ident-shadow", " .for names in .names\n .byte 1\n .endfor"),
        (
            "ident-close",
            " .for id in .names\n .byte 1\n .endfor extra",
        ),
        ("ident-open", " .for id in .names\n .byte 1"),
        (
            "ident-nested",
            " .for id in .names\n .for child in .names\n .byte 1\n .endfor\n .endfor",
        ),
    ] {
        add(
            name,
            &format!("Send .macro List<ident> names\n{body}\n.endmacro\n .Send One,Two"),
            None,
        );
    }
    add(
        "ident-segment-label",
        r#"Table .segment List<ident> names
 .for item in .names
 .byte .item
 .endfor
.ends
One .const 1
Two .const 2
 .byte 0
here: .Table One,Two
 .byte here"#,
        Some(&[0, 1, 2, 1]),
    );
    add(
        "ident-statement",
        r#".statement Pack byte:tag "," List<ident>:names
 .for item in .names
 .byte .item,.tag
 .endfor
.endstatement
 Pack 9,First,Middle,Last
First .const 1
Middle .const 3
Last .const 7"#,
        Some(&[1, 9, 3, 9, 7, 9]),
    );
    add(
        "ident-macro",
        r#"Print .macro List<ident> names
 .for name in .names
 .byte ".name",0
 .endfor
.endmacro
 .Print One,MixedCase"#,
        Some(b"One\0MixedCase\0"),
    );
    add(
        "ident-segment",
        r#"Table .segment List<ident> names
 .for field in .names
 .byte .field
 .endfor
.ends
Foo .const 23
Bar .const 6
 .Table names=Foo,Bar,Foo"#,
        Some(&[23, 6, 23]),
    );
    add(
        "ident-forward",
        r#".statement Put List<ident>:names
 .for item in .names
 .byte .item
 .endfor
.endstatement
Send .macro List<ident> fields
 Put .fields
.endmacro
 .Send One,Two
One .const 1
Two .const 2"#,
        Some(&[1, 2]),
    );
    add(
        "ident-numeric",
        r#".statement Run List<ident>:names
 .for item in .names
 .for 2
 .byte .item
 .endfor
 .endfor
.endstatement
One .const 1
Two .const 2
 Run One,Two"#,
        Some(&[1, 1, 2, 2]),
    );
    for (name, args) in [
        ("ident-number", "7"),
        ("ident-quoted", "\"Hi\""),
        ("ident-empty", ""),
        ("ident-hole", "Foo,,Bar"),
        ("ident-expr", "Foo,Bar+1"),
    ] {
        add(
            name,
            &format!("Emit .macro List<ident> names\n .byte 1\n.endmacro\n .Emit {args}"),
            None,
        );
    }
    add(
        "checked-encoding",
        " .encoding petscii\n .byte .checked(\"Az\")",
        Some(b"Az"),
    );
    add(
        "checked-bytes",
        " .byte .checked(\"Hi\",-128,-1,255)",
        Some(b"Hi\x80\xff\xff"),
    );
    add(
        "checked-words",
        " .word .checked(-32768,65535,1+2)",
        Some(&[128, 0, 255, 255, 0, 3]),
    );
    add(
        "checked-longs",
        " .long .checked(-2147483648,4294967295,1+2)",
        Some(&[128, 0, 0, 0, 255, 255, 255, 255, 0, 0, 0, 3]),
    );
    add(
        "checked-forward",
        "start: .byte .checked(last-start,1)\nlast: .word .checked(start+2)",
        Some(&[2, 1, 0, 2]),
    );
    for (name, expr) in [
        ("byte-low", ".byte .checked(-129)"),
        ("byte-high", ".byte .checked(42,255+1)"),
        ("word-low", ".word .checked(-32769)"),
        ("word-high", ".word .checked(65536)"),
        ("long-low", ".long .checked(-2147483648-1)"),
        ("long-high", ".long .checked(4294967295+1)"),
        ("checked-extra", ".byte .checked(1),(2)"),
        ("checked-string-empty", ".byte .checked(\"\")"),
        ("checked-empty", ".byte .checked()"),
        ("checked-nested", ".byte .checked(1),2"),
        ("checked-not-scalar", ".if .checked(1)\n .byte 1\n .endif"),
        ("checked-word-string", ".word .checked(\"a\")"),
        ("checked-late", ".byte .checked(v)\nv .const 300"),
    ] {
        add(name, &format!(" {expr}"), None);
    }
    add(
        "combined",
        &format!("{ROW}Alpha .const 9\nBeta .const 10\n Row Alpha,Beta\n Row Beta"),
        Some(&[9, 10, 2, 10, 1]),
    );
    cases.push(Case {
        name: "other-cpu".into(),
        cpu: "6502".into(),
        files: vec![(
            "entry.asm",
            r#".cpu 6502
.statement Put List<ident>:names
 .for item in .names
 .word .checked(.item)
 .endfor
.endstatement
One .const $1234
Two .const 1
 Put One,Two
"#
            .into(),
        )],
        expected: Some(vec![0x34, 0x12, 1, 0]),
    });
    cases.push(Case {
        name: "imported-row".into(),
        cpu: "68020".into(),
        files: vec![
            ("entry.asm", ".module app\n.cpu 68020\n.use rows as r\nAlpha .const 9\nBeta .const 10\n r.Row Alpha,Beta\n r.Row Beta\n.endmodule\n".into()),
            ("rows.i", format!(".module rows\n.cpu 68020\n.pub\n{ROW}.endmodule\n")),
        ],
        expected: Some(vec![9,10,2,10,1]),
    });
    cases
}

const ROW: &str = r#".statement Row List<ident>:names
.unique()start:
    .for item in .names
        .byte .checked(.item)
    .endfor
    .byte .checked($-.unique()start)
.endstatement
"#;

// The profile enables the Desktop adapter. Native executes the identical
// module and calls through its ordinary qualified statement machinery.
fn shared_mot_module(root: &Path, image: &[u8]) {
    let inputs = [
        (
            "mot-data",
            " m.DC.B \"text\", $a0, 0\n m.DC.W -1,2\n m.DC.L $89abcdef",
            Some(b"text\xa0\0\xff\xff\0\x02\x89\xab\xcd\xef".as_slice()),
        ),
        ("mot-odd", " m.DC.B 1\n m.DC.W 2", None),
    ];
    for (name, body, expected) in inputs {
        let entry = format!(".module app\n.cpu 68020\n.use compat.mot as m\n{body}\n.endmodule\n");
        let desktop = oracle_result(
            &scratch().0,
            &[
                ("entry.asm", format!(".syntax mot\n{entry}")),
                ("mot.i", MOT.into()),
            ],
        );
        assert_eq!(desktop.as_deref().ok(), expected, "{name}: {desktop:?}");
        let files = [
            OpforgeNativeCliGuestFile {
                relative_path: "entry.asm",
                bytes: entry.as_bytes(),
            },
            OpforgeNativeCliGuestFile {
                relative_path: "mot.i",
                bytes: MOT.as_bytes(),
            },
        ];
        let case = OpforgeNativeCliParityCase {
            name,
            cpu_override: "68020",
            extra_assembly_defines: &[],
            source_override: Some(entry.as_bytes()),
            command_template: Some("Work:entry.asm --bin Work:out.bin"),
            package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
            extra_guest_files: &files,
            proof: match &desktop {
                Ok(bytes) => OpforgeNativeCliProof::ExactArtifact {
                    relative_path: "Work/out.bin",
                    rust_oracle: bytes,
                },
                Err(_) => OpforgeNativeCliProof::ExpectedFailureWithDiagnostic,
            },
        };
        let FsUaeSmokeOutcome::Completed { runs } =
            run_prebuilt_compact_cli_case_from_env(root, &case, image).unwrap()
        else {
            panic!("fresh guest completion required");
        };
        assert_eq!(runs.len(), 1);
        let run = &runs[0];
        assert!(run.protocol_completed);
        assert_eq!(run.success, desktop.is_ok());
        assert_eq!(run.exit_code, Some(if desktop.is_ok() { 0 } else { 20 }));
        if desktop.is_err() {
            assert!(
                run.stdout
                    .lines()
                    .any(|line| line == "DC.W requires an even address"),
                "{}",
                run.stdout
            );
        }
        eprintln!(
            "shared mot.i case={name} exit={:?} bytes={:?}",
            run.exit_code,
            expected.map(<[u8]>::len)
        );
    }
}

fn pointer_table() -> &'static str {
    ".module entry\n.cpu 68020\n.section code,kind=code\n.long .checked(table,table+4,$12345678)\n.endsection\n.section data,kind=data\ntable: .long 1,2\n.endsection\n.output \"out.hunk\",format=hunk,sections=code,data\n.endmodule\n"
}

fn expected_hunk(dir: &Path) -> Vec<u8> {
    let bytes = hunk_oracle(dir, pointer_table());
    let sections = hunk::segments(&bytes).unwrap();
    assert_eq!(
        sections[0].payload,
        [0, 0, 0, 0, 0, 0, 0, 4, 0x12, 0x34, 0x56, 0x78]
    );
    assert_eq!(sections[0].relocations, [(0, 1), (4, 1)]);
    bytes
}

#[test]
fn native_template_fields_rust_oracles() {
    for case in cases() {
        let dir = scratch();
        let actual = oracle_result(&dir.0, &case.files);
        match case.expected {
            Some(bytes) => assert_eq!(actual, Ok(bytes), "{}", case.name),
            None => assert!(actual.is_err(), "{}", case.name),
        }
    }
    expected_hunk(&scratch().0);
}

#[test]
#[ignore = "requires FS-UAE and fresh live template comparisons"]
fn native_template_fields_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_MACRO_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    native_source_cases::run_source_language_batch(&root, &image, &cases(), 48);
    native_case(
        &root,
        &image,
        "checked-pointer-table",
        pointer_table(),
        "Work:entry.asm --hunk Work:out.hunk",
        &expected_hunk(&dir.0),
        false,
    );
    shared_mot_module(&root, &image);
}
