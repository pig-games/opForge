//! Explicit source errors execute only after shared branch/repetition selection.
use super::native_iterable_loops::{build_image, oracle, scratch};
use super::native_source_cases::{self, Case};
use super::*;

fn cases(cpu: &str) -> Vec<Case> {
    [
        ("error-active", ".error \"native custom message\"\n", None),
        ("error-escaped", ".error \"quoted \\\"message\\\"\"\n", None),
        ("error-inactive", ".if 0\n.error \"must stay inactive\"\n.endif\n.byte 7\n", Some(vec![7])),
        ("error-loop-inactive", ".for i in {0,1}\n.if i == 9\n.error \"must stay inactive\"\n.endif\n.byte i\n.endfor\n", Some(vec![0,1])),
        ("error-loop-active", ".for i in {0,1}\n.if i == 1\n.error \"selected loop error\"\n.endif\n.endfor\n", None),
        ("error-unused-macro", "FAIL .macro\n.error \"unused macro error\"\n.endmacro\n.byte 9\n", Some(vec![9])),
        ("error-called-macro", "FAIL .macro\n.error \"called macro error\"\n.endmacro\n.FAIL\n", None),
        ("error-requires-string", ".error 7\n", None),
        ("error-rejects-trailing", ".error \"message\", 1\n", None),
        ("guard-false-and-true", ".guard 0\n.byte 5\n.endguard\n.guard 1\n.error \"true guard ran its body\"\n.endguard\n", Some(vec![5])),
        ("guard-full-width-truth", ".guard ((1<<16)<<16)\n.error \"high word was ignored\"\n.endguard\n.byte 6\n", Some(vec![6])),
        ("guard-inactive-parent", ".if 0\n.guard missing\n.error \"inactive guard ran\"\n.endguard\n.endif\n.byte 7\n", Some(vec![7])),
        ("guard-forward-selector", ".guard flag == 1\n.error \"forward guard ran\"\n.endguard\nflag .const 1\n.byte 8\n", Some(vec![8])),
        ("guard-loop-selection", ".for i in {0,1,2}\n.guard i == 1\n.byte i\n.endguard\n.endfor\n", Some(vec![0, 2])),
        ("guard-explicit-error", ".guard 0\n.error \"guard rejected the source\"\n.endguard\n", None),
    ].into_iter().map(|(name, body, expected)| Case {
        name: name.into(), cpu: cpu.into(), files: vec![("entry.asm", format!(".cpu {cpu}\n{body}"))], expected,
    }).collect()
}

#[test]
fn native_error_rust_oracles() {
    let dir = scratch();
    for cpu in ["68020", "6502"] {
        for case in cases(cpu) {
            let actual = oracle(&dir.0, &case.files[0].1);
            match case.expected {
                Some(expected) => assert_eq!(actual.unwrap(), expected, "{}", case.name),
                None => assert!(actual.is_err(), "Rust accepted {}", case.name),
            }
        }
    }
}

#[test]
#[ignore = "requires configured FS-UAE; scalar guards, explicit errors and exact custom diagnostics"]
fn native_error_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_MACRO_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let packages = crate::native_package_build::test_family_packages(&["motorola68000", "mos6502"]);
    let files = packages
        .iter()
        .map(|(name, bytes)| OpforgeNativeCliGuestFile {
            relative_path: name,
            bytes,
        })
        .collect::<Vec<_>>();
    let cpus = ["68020", "6502"];
    let cases = cpus.into_iter().flat_map(cases).collect::<Vec<_>>();
    let diagnostics = [
        Some((2, "native custom message")),
        Some((2, "quoted \"message\"")),
        None,
        None,
        Some((4, "selected loop error")),
        None,
        Some((3, "called macro error")),
        None,
        None,
        None,
        None,
        None,
        None,
        None,
        Some((3, "guard rejected the source")),
    ]
    .repeat(cpus.len());
    native_source_cases::run_diagnostic_batch_with_packages(
        &root,
        &image,
        &cases,
        16,
        &files,
        &diagnostics,
    );
}
