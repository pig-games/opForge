//! Same-name files distinguish the invocation site from the template definition.
use super::native_iterable_loops::{build_image, scratch};
use super::native_source_cases::{self, Case};
use super::*;

fn cases() -> Vec<Case> {
    let compat = include_str!("../../../../support/compat/mot.i");
    let start = compat.find("    .statement INCLUDE ").unwrap();
    let end = start + compat[start..].find(".endstatement").unwrap() + ".endstatement".len();
    let include = &compat[start..end];
    let mut cases = Vec::new();
    for cpu in ["68020", "6502"] {
        for (kind, definition, call) in [
            ("macro", "LOAD .macro file\n .include \"parts/payload.i\"\n .include .callerpath(.file)\n.endmacro", ".FETCH \"parts/payload.i\""),
            ("segment", "LOAD .segment file\n .include \"parts/payload.i\"\n .include .CALLERPATH(.file)\n.endsegment", ".FETCH \"parts/payload.i\""),
            ("statement", ".statement LOAD str:path\n .include \"parts/payload.i\"\n .include .callerpath(\".path\")\n.endstatement", " FETCH \"parts/payload.i\""),
            ("literal", "LOAD .macro\n .include \"parts/payload.i\"\n .include .callerpath(\"parts/payload.i\")\n.endmacro", ".FETCH"),
            ("compat", include, " FETCH \"parts/payload.i\""),
        ] {
            let name = if kind == "compat" { "INCLUDE" } else { "LOAD" };
            let mut expected = Vec::new();
            for byte in [3,5] {
                if kind != "compat" { expected.push(7); }
                expected.extend([byte, byte+1]);
            }
            cases.push(Case {
                name: format!("caller-{kind}-{cpu}"), cpu: cpu.into(),
                files: vec![
                    ("entry.asm",format!(".module app\n.cpu {cpu}\n.use provider ({name} as FETCH)\n.include \"a/call.i\"\n.include \"b/call.i\"\n.endmodule\n")),
                    ("provider.asm",format!(".module provider\n.cpu {cpu}\n.pub\n.include \"defs/lib.i\"\n.endmodule\n")),
                    ("defs/lib.i",format!("{definition}\n")),
                    ("defs/parts/payload.i",".byte 7\n".into()),
                    ("parts/payload.i",".byte 99\n".into()),
                    ("a/call.i",format!("{call} ; first\n")),
                    ("b/call.i",format!("{call}\n")),
                    ("a/parts/payload.i",".byte 3\n.include \"child.i\"\n".into()),
                    ("b/parts/payload.i",".byte 5\n.include \"child.i\"\n".into()),
                    ("a/parts/child.i",".byte 4\n".into()),
                    ("b/parts/child.i",".byte 6\n".into()),
                ],
                expected: Some(expected),
            });
        }
    }
    // The ordinary binary path stays beside the definition. Only the wrapped
    // path uses the callsite, even when both targets have the same name.
    cases.push(Case {
        name: "caller-binary".into(),
        cpu: "68020".into(),
        files: vec![
            ("entry.asm", ".cpu 68020\n.include \"lib/defs.i\"\n.LOAD\n".into()),
            ("lib/defs.i", "LOAD .macro\n .incbin \"data.bin\"\n .incbin .callerpath(\"data.bin\")\n.endmacro\n".into()),
            ("lib/data.bin", "a".into()),
            ("data.bin", "b".into()),
        ],
        expected: Some(b"ab".to_vec()),
    });
    cases.push(Case {
        name: "caller-no-root-fallback".into(), cpu: "68020".into(),
        files: vec![
            ("entry.asm",".cpu 68020\nLOAD .macro\n .include .callerpath(\"target.i\")\n.endmacro\n.include \"nested/call.i\"\n".into()),
            ("nested/call.i", ".LOAD\n".into()), ("target.i", ".byte 99\n".into()),
        ], expected: None,
    });
    cases.push(Case {
        name: "caller-nested-macro".into(), cpu: "68020".into(),
        files: vec![
            ("entry.asm",".cpu 68020\n.include \"lib/defs.i\"\n.OUTER\n".into()),
            ("lib/defs.i","INNER .macro\n .include .callerpath(\"target.i\")\n.endmacro\nOUTER .macro\n .INNER\n.endmacro\n".into()),
            ("lib/target.i", ".byte 73\n".into()), ("target.i", ".byte 99\n".into()),
        ], expected: Some(vec![73]),
    });
    for (name, body, expected) in [
        ("ordinary", "LOAD .macro\n .include \"target.i\"\n.endmacro\n.LOAD\n", Some(vec![42])),
        ("direct", "LOAD .macro\n .include .callerpath(\"target.i\")\n.endmacro\n.LOAD\n", Some(vec![42])),
        ("macro-arg", "LOAD .macro file\n .include .callerpath(.file)\n.endmacro\n.LOAD \"target.i\"\n", Some(vec![42])),
        ("statement-arg", ".statement GETFILE str:path\n .include .callerpath(\".path\")\n.endstatement\n GETFILE \"target.i\"\n", Some(vec![42])),
        ("segment-arg", "LOAD .segment file\n .include .callerpath(.file)\n.endsegment\n.LOAD \"target.i\"\n", Some(vec![42])),
        ("outside", ".include .callerpath(\"target.i\")\n", None),
        ("empty", "LOAD .macro\n .include .callerpath(\"\")\n.endmacro\n.LOAD\n", None),
        ("two", "LOAD .macro\n .include .callerpath(\"target.i\",\"target.i\")\n.endmacro\n.LOAD\n", None),
        ("assign", "LOAD .macro\n .include .callerpath(\"SYS:target.i\")\n.endmacro\n.LOAD\n", None),
        ("absolute", "LOAD .macro\n .include .callerpath(\"/target.i\")\n.endmacro\n.LOAD\n", None),
        ("cycle", "LOAD .macro\n .include .callerpath(\"entry.asm\")\n.endmacro\n.LOAD\n", None),
        ("skipped", "LOAD .macro\n .if 0\n .include .callerpath(\"absent.i\")\n .endif\n.endmacro\n.LOAD\n.byte 8\n", Some(vec![8])),
    ] {
        cases.push(Case {
            name: format!("caller-{name}"), cpu: "68020".into(),
            files: vec![("entry.asm", format!(".cpu 68020\n{body}")), ("target.i",".byte 42\n".into())],
            expected,
        });
    }
    cases
}

#[test]
fn caller_path_pc_oracles() {
    for case in cases() {
        let dir = scratch();
        let actual = super::native_active_includes::oracle_result(&dir.0, &case.files);
        assert_eq!(
            actual.as_ref().ok(),
            case.expected.as_ref(),
            "{}: {actual:?}",
            case.name
        );
    }
}

#[test]
#[ignore = "requires fresh FS-UAE template path comparison"]
fn caller_path_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_TEMPLATE_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let packages = crate::native_package_build::test_family_packages(&["mos6502", "motorola68000"]);
    let files = packages
        .iter()
        .map(|(name, bytes)| OpforgeNativeCliGuestFile {
            relative_path: name,
            bytes,
        })
        .collect::<Vec<_>>();
    native_source_cases::run_source_language_batch_with_packages(
        &root,
        &image,
        &cases(),
        32,
        &files,
    );
}
