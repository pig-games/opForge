//! Match controls use the shared packed branch policy and live Rust oracles.
use super::native_iterable_loops::{build_image, oracle, scratch};
use super::native_source_cases::{run_batch, run_with_packages, Case};
use super::*;

const POSITIVE: &[(&str, &str, &[u8])] = &[
    ("template-selected", ".match 1\n.case 1\nput .macro\n.byte 7\n.endmacro\n.endmatch\n.put\n", &[7]),
    ("template-unselected", ".match 1\n.case 2\nput .macro\n.byte 7\n.endmacro\n.endmatch\n.put\n", &[7]),
    ("template-forward-selector", ".match later\n.case 1\nput .macro\n.byte 7\n.endmacro\n.endmatch\nlater=1\n.put\n", &[7]),
    ("template-forward-prior-arm", ".match 1\n.case later\n.byte 9\n.case 1\nput .macro\n.byte 7\n.endmacro\n.endmatch\nlater=1\n.put\n", &[9, 7]),
    ("template-unselected-unused", ".match 1\n.case 2\nput .macro\n.byte 7\n.endmacro\n.endmatch\n.byte 9\n", &[9]),
    ("template-segment", ".match 1\n.case 2\nput .segment\n.byte 7\n.ends\n.endmatch\n.put\n", &[7]),
    ("template-nested-match", ".match 1\n.case 2\n.match 1\n.case 2\nput .macro\n.byte 7\n.endmacro\n.endmatch\n.endmatch\n.put\n", &[7]),
    ("discovery-constant", "value=4\n.match value\n.case 4\n.byte value\n.default\n.byte missing\n.endmatch\n.byte value+1\n", &[4,5]),
    ("discovery-constant-directive", "value .const 4\n.match value\n.case 4\n.byte value\n.endmatch\n.byte value+1\n", &[4,5]),
    ("discovery-use-parameter", "value=4\n.match value\n.case 4\n.byte 7\n.endmatch\n.use dep with (VALUE=value)\n.byte dep.result\n.endmodule\n.module dep\n.pub\nresult=VALUE+1\n", &[7,5]),
    ("discovery-ordinary-loop", "count=2\n.for count\n.match 1\n.case 1\n.byte 7\n.endmatch\n.endfor\n.match count\n.case 2\n.byte 8\n.endmatch\n", &[7,7,8]),
    ("scalar", ".match 2\n.case 1\n.byte missing\n.case 2,missing\n.byte 7\n.case missing\n.byte missing\n.default\n.byte missing\n.endmatch\n.byte 8\n", &[7, 8]),
    ("default", ".match 4\n.case 1,2,3\n.byte missing\n.default\n.byte 9\n.endmatch\n", &[9]),
    ("no-arm", ".match 4\n.case 1,2\n.byte missing\n.endmatch\n.byte 8\n", &[8]),
    ("wide", ".match ((1<<16)<<16)\n.case 0\n.byte 9\n.case ((1<<16)<<16)\n.byte missing\n.endmatch\n.match -1\n.case 4294967295\n.byte 10\n.case -1\n.byte missing\n.endmatch\n", &[9, 10]),
    ("forward-opener", "n .var 1\n.match later\n.case 1\nn .set 7\n.case 2\nn .set 9\n.default\nn .set 8\n.endmatch\nlater=2\n.byte n\n", &[9]),
    ("forward-case", ".match 2\n.case later\n.byte 7\n.default\n.byte 8\n.endmatch\nlater=2\n", &[7]),
    ("nested", ".match 2\n.case 1\n.if missing\n.byte missing\n.endif\n.case 2\n.if 1\n.match 3\n.case 3\n.byte 7\n.default\n.byte missing\n.endmatch\n.else\n.byte missing\n.endif\n.default\n.byte missing\n.endmatch\n", &[7]),
    ("inactive-parent", ".if 0\n.match missing\n.case missing\n.byte missing\n.default\n.byte missing\n.endmatch\n.else\n.byte 8\n.endif\n", &[8]),
    ("iterator", ".bfor item in {1,2,3}\n.match item\n.case 1,3\n.byte item+10\n.default\n.byte item+20\n.endmatch\n.endfor\n", &[11, 22, 13]),
    ("owned-constant", ".match later\n.case 1\nvalue=7\n.case 2\nvalue=8\n.default\nvalue=9\n.endmatch\nlater=2\n.byte value\n", &[8]),
    ("owned-count", ".match later\n.case 1\ncount=2\n.for count\n.byte 7\n.endfor\n.default\ncount=3\n.for count\n.byte 8\n.endfor\n.endmatch\nlater=1\n", &[7, 7]),
    ("forward-default-count", ".match later\n.case 1\ncount=2\n.for count\n.byte 7\n.endfor\n.default\ncount=3\n.for count\n.byte 8\n.endfor\n.endmatch\nlater=2\n", &[8, 8, 8]),
    ("forward-case-count", ".match 2\n.case later\ncount=2\n.for count\n.byte 7\n.endfor\n.default\ncount=3\n.for count\n.byte 8\n.endfor\n.endmatch\nlater=2\n", &[7, 7]),
    ("forward-case-shortcircuit-count", ".match later\n.case 1,missing\ncount=2\n.for count\n.byte 7\n.endfor\n.default\ncount=3\n.for count\n.byte 8\n.endfor\n.endmatch\nlater=1\n", &[7, 7]),
    ("labels", "opening: .match opening\narm: .case opening\n.byte arm\nending: .endmatch\n.byte ending\n", &[0, 1]),
];
const BAD: &[(&str, &str)] = &[
    ("template-competing-definitions", ".match 1\n.case 1\nput .macro\n.byte 7\n.endmacro\n.case 2\nput .macro\n.byte 9\n.endmacro\n.endmatch\n.put\n"),
    ("missing-match-selector", ".match\n.case 0\n.byte 7\n.endmatch\n"),
    ("case-without-match", ".case 1\n"),
    ("default-without-match", ".default\n"),
    ("endmatch-without-match", ".endmatch\n"),
    ("wrong-close", ".match 1\n.endif\n"),
    ("wrong-arm", ".match 1\n.else\n.endmatch\n"),
    ("match-close-in-if", ".if 1\n.endmatch\n"),
    ("case-in-if", ".if 1\n.case 1\n.endif\n"),
    (
        "duplicate-default",
        ".match 1\n.default\n.default\n.endmatch\n",
    ),
    (
        "case-after-default",
        ".match 1\n.default\n.case 1\n.endmatch\n",
    ),
    ("mutable-forward-match-layout", ".match later\n.case 1\n.for 2\n.byte 7\n.endfor\n.default\n.for 3\n.byte 8\n.endfor\n.endmatch\nlater .var 1\n"),
    ("unclosed", ".match 1\n.case 1\n.byte 7\n"),
    (
        "unresolved",
        ".match missing\n.case 1\n.byte 7\n.endmatch\n",
    ),
    (
        "reached-unresolved-case",
        ".match 2\n.case 1,missing\n.byte 7\n.endmatch\n",
    ),
    (
        "multiple-match-values",
        ".match 1,2\n.case 1\n.byte 7\n.endmatch\n",
    ),
    ("empty-case", ".match 1\n.case\n.endmatch\n"),
];
fn source(cpu: &str, body: &str) -> String {
    format!(".module main\n.cpu {cpu}\n{body}.endmodule\n")
}

fn address_selector_cases() -> Vec<Case> {
    let arms = ".match later-start\n.case 1\n.byte $11\n.default\n.byte $22\n.endmatch\n";
    let mut cases = Vec::new();
    for cpu in ["6502", "68020"] {
        for (name, body, expected) in [
            (
                "forward",
                format!("start:\n{arms}later: .byte $33\n"),
                Some(vec![0x11, 0x33]),
            ),
            (
                "early",
                format!("start: .byte $11\nlater:\n{arms}"),
                Some(vec![0x11, 0x11]),
            ),
            (
                "changes-loop",
                concat!(
                    ".byte 1\n.match later\n.case 1,3,4\n.for 2\n.byte 7\n",
                    ".endfor\n.default\n.for 3\n.byte 8\n.endfor\n.endmatch\nlater:\n",
                )
                .into(),
                None,
            ),
        ] {
            cases.push(Case {
                name: format!("match-{cpu}-address-selector-{name}"),
                cpu: cpu.into(),
                files: vec![("entry.asm", format!(".cpu {cpu}\n.org 0\n{body}"))],
                expected,
            });
        }
    }
    cases
}

#[test]
fn native_match_controls_rust_oracles() {
    let dir = scratch();
    let mut failures = Vec::new();
    for cpu in ["68020", "6502"] {
        for (name, body, expected) in POSITIVE {
            match oracle(&dir.0, &source(cpu, body)) {
                Ok(actual) if actual == *expected => {}
                actual => failures.push(format!("{cpu}/{name}: {actual:?}")),
            }
        }
        for (name, body) in BAD {
            if oracle(&dir.0, &source(cpu, body)).is_ok() {
                failures.push(format!("Rust accepted {cpu}/{name}"));
            }
        }
    }
    for case in address_selector_cases() {
        match oracle(&dir.0, &case.files[0].1) {
            Ok(actual) if Some(&actual) == case.expected.as_ref() => {}
            Err(_) if case.expected.is_none() => {}
            actual => failures.push(format!("{}: {actual:?}", case.name)),
        }
    }
    assert!(
        failures.is_empty(),
        "Rust match control gaps: {}",
        failures.join("\n")
    );
}

#[test]
#[ignore = "requires configured FS-UAE; retained match envelopes and shared runtime replay"]
fn native_match_controls_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_MATCH_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let filter = std::env::var("OPFORGE_MATCH_FILTER").unwrap_or_default();
    let cpus = std::env::var("OPFORGE_MATCH_CPUS").unwrap_or_else(|_| "68020,6502".into());
    let mut cases = Vec::new();
    for cpu in cpus.split(',').map(str::trim) {
        assert!(matches!(cpu, "68020" | "6502"));
        for (name, body, expected) in POSITIVE
            .iter()
            .map(|(name, body, bytes)| (*name, *body, Some(bytes.to_vec())))
            .chain(BAD.iter().map(|(name, body)| (*name, *body, None)))
        {
            if !filter.is_empty() && !filter.split(',').any(|item| item.trim() == name) {
                continue;
            }
            cases.push(Case {
                name: format!("match-{cpu}-{name}"),
                cpu: cpu.into(),
                files: vec![("entry.asm", source(cpu, body))],
                expected,
            });
        }
    }
    assert!(!cases.is_empty(), "no match cases selected");
    // Bounded groups share startup. The runner preserves fresh identity,
    // completion, exit and exact artifact proof for every individual source.
    run_batch(&root, &image, &cases, 64);
}

#[test]
#[ignore = "requires configured FS-UAE; flat address-derived match selectors"]
fn native_match_address_selectors_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let image = fs::read(std::env::var_os("OPFORGE_MATCH_IMAGE").unwrap()).unwrap();
    let packages = crate::native_package_build::test_family_packages(&["mos6502", "motorola68000"]);
    let files = packages
        .iter()
        .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
            relative_path,
            bytes,
        })
        .collect::<Vec<_>>();
    run_with_packages(&root, &image, &address_selector_cases(), &files);
}

#[test]
#[ignore = "requires configured FS-UAE; retained match template definition origin"]
fn native_match_templates_files_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_MATCH_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let mut cases = Vec::new();
    for cpu in ["6502", "68020"] {
        for arm in [1, 2] {
            cases.push(Case {
                name: format!("match-{cpu}-template-after-include-arm-{arm}"),
                cpu: cpu.into(),
                files: vec![
                    ("entry.asm", source(cpu, &format!(
                        ".include \"child.inc\"\n.match 1\n.case {arm}\nput .macro\n.byte 7\n.endmacro\n.endmatch\n.put\n",
                    ))),
                    ("child.inc", "; first source acquisition\n".into()),
                ],
                expected: Some(vec![7]),
            });
        }
        cases.push(Case {
            name: format!("match-{cpu}-template-definition-origin"),
            cpu: cpu.into(),
            files: vec![
                ("entry.asm", source(cpu, ".include \"sub/definitions.inc\"\n.put\n")),
                ("sub/definitions.inc",
                 ".match 1\n.case 1\nput .macro\n.include \"payload.inc\"\n.endmacro\n.endmatch\n".into()),
                ("sub/payload.inc", ".byte 7\n".into()),
                ("payload.inc", ".byte 9\n".into()),
            ],
            expected: Some(vec![7]),
        });
    }
    run_batch(&root, &image, &cases, 16);
}

#[test]
#[ignore = "requires configured FS-UAE and live Rust source oracles"]
fn native_template_conditionals_fs_uae() {
    use super::native_source_cases::run_source_language_batch;

    let definitions: &[(&str, &str, Option<&[u8]>)] = &[
        ("if-zero", ".if 0\nput .macro\n.byte 7\n.endmacro\n.endif\n.put\n", Some(&[7])),
        ("if-one", ".if 1\nput .macro\n.byte 7\n.endmacro\n.endif\n.put\n", Some(&[7])),
        ("if-forward", ".if later\nput .macro\n.byte 7\n.endmacro\n.endif\nlater=0\n.put\n", Some(&[7])),
        ("ifndef-absent", ".ifndef FLAG\nput .macro\n.byte 7\n.endmacro\n.endif\n.put\n", Some(&[7])),
        ("ifdef-absent", ".ifdef FLAG\nput .macro\n.byte 7\n.endmacro\n.endif\n.put\n", None),
        ("if-zero-ifdef-absent", ".if 0\n.ifdef FLAG\nput .macro\n.byte 7\n.endmacro\n.endif\n.endif\n.put\n", None),
        ("ifdef-absent-if-zero", ".ifdef FLAG\n.if 0\nput .macro\n.byte 7\n.endmacro\n.endif\n.endif\n.put\n", None),
        ("duplicate-if-arms", ".if 1\nput .macro\n.byte 7\n.endmacro\n.else\nput .macro\n.byte 7\n.endmacro\n.endif\n.put\n", None),
        ("if-zero-body-recipes", "inner .macro val\n.byte .val\n.endmacro\n.if 0\nput .macro val\n.inner .val\n.endmacro\n.endif\n.put 7\n", Some(&[7])),
        ("if-zero-inactive-acquisition", ".if 0\nput .macro\n.byte 7\n.endmacro\n.include \"missing.inc\"\n.endif\n.put\n", Some(&[7])),
        ("if-zero-ifdef-else", ".if 0\n.ifdef FLAG\n.byte missing\n.else\nput .macro\n.byte 7\n.endmacro\n.endif\n.endif\n.put\n", Some(&[7])),
        ("if-zero-ifndef-else", ".if 0\n.ifndef FLAG\n.byte missing\n.else\nput .macro\n.byte 7\n.endmacro\n.endif\n.endif\n.put\n", None),
    ];

    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_MATCH_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let mut cases = Vec::new();
    for cpu in ["6502", "68020"] {
        cases.extend(definitions.iter().map(|&(name, body, expected)| Case {
            name: format!("template-conditional-{cpu}-{name}"),
            cpu: cpu.into(),
            files: vec![("entry.asm", source(cpu, body))],
            expected: expected.map(<[u8]>::to_vec),
        }));
    }
    run_source_language_batch(&root, &image, &cases, 64);
}

#[test]
#[ignore = "requires configured FS-UAE and live Rust source oracles"]
fn native_inactive_namespace_ownership_fs_uae() {
    use super::native_source_cases::run_source_language_batch;
    let inputs: &[(&str, &str, Option<&[u8]>)] = &[
        ("active-macro", ".org $8000\n.if 1\n.namespace hidden\nput .macro\n.byte 7\n.endmacro\n.endnamespace\n.endif\n.namespace hidden\n.put\n.endnamespace\n", Some(&[7])),
        ("inactive-macro", ".org $8000\n.if 0\n.namespace hidden\nput .macro\n.byte 7\n.endmacro\n.endnamespace\n.endif\n.namespace hidden\n.put\n.endnamespace\n", Some(&[7])),
        ("inactive-segment", ".org $8000\n.if 0\n.namespace hidden\nput .segment\n.byte 8\n.endsegment\n.endn\n.endif\n.namespace hidden\n.put\n.endnamespace\n", Some(&[8])),
        ("preprocessor-hidden", ".org $8000\n.if 0\n.ifdef FLAG\n.namespace hidden\nput .macro\n.byte 7\n.endmacro\n.endnamespace\n.endif\n.endif\n.namespace hidden\n.put\n.endnamespace\n", None),
        ("preprocessor-else", ".org $8000\n.if 0\n.ifdef FLAG\n.byte missing\n.else\n.namespace hidden\nput .macro\n.byte 7\n.endmacro\n.endnamespace\n.endif\n.endif\n.namespace hidden\n.put\n.endnamespace\n", Some(&[7])),
        ("shadow-root-template", ".org $8000\nput .macro\n.byte 9\n.endmacro\n.if 0\n.namespace hidden\nput .macro\n.byte 7\n.endmacro\n.endnamespace\n.endif\n.namespace hidden\n.put\n.endnamespace\n.put\n", Some(&[7, 9])),
        ("unqualified-does-not-leak", ".org $8000\n.if 0\n.namespace hidden\nput .macro\n.byte 7\n.endmacro\n.endnamespace\n.endif\n.put\n", None),
        ("nested-and-reopened", ".org $8000\n.if 0\n.namespace outer\n.namespace inner\nput .macro\n.byte 7\n.endmacro\n.endnamespace\n.endnamespace\n.endif\n.namespace outer\n.namespace inner\n.put\n.endnamespace\n.endnamespace\n", Some(&[7])),
        ("duplicate-in-reopened-path", ".org $8000\n.if 0\n.namespace hidden\nput .macro\n.byte 7\n.endmacro\n.endnamespace\n.endif\n.namespace hidden\nput .macro\n.byte 9\n.endmacro\n.endnamespace\n.namespace hidden\n.put\n.endnamespace\n", None),
        ("namespace-and-value-name", ".org $8000\nhidden .const 9\n.if 0\n.namespace hidden\nput .macro\n.byte 7\n.endmacro\n.endnamespace\n.endif\n.namespace hidden\n.put\n.endnamespace\n.byte hidden\n", Some(&[7, 9])),
        ("inactive-value-stays-inactive", ".org $8000\n.if 0\n.namespace hidden\nvalue .const 9\nput .macro\n.byte 7\n.endmacro\n.endnamespace\n.endif\n.namespace hidden\n.put\n.endnamespace\n.byte hidden.value\n", None),
        ("inactive-open-active-close", ".org $8000\n.if 0\n.namespace hidden\nput .macro\n.byte 7\n.endmacro\n.else\n.endnamespace\n.endif\n.namespace hidden\n.put\n.endnamespace\n", Some(&[7])),
        ("mixed-activity-qualified-value", ".org $8000\n.if 0\n.namespace hidden\n.endif\nvalue .const 9\n.if 0\nput .macro\n.byte 7\n.endmacro\n.endnamespace\n.endif\n.namespace hidden\n.put\n.endnamespace\n.byte hidden.value\n", Some(&[7, 9])),
        ("mixed-activity-unqualified-value", ".org $8000\n.if 0\n.namespace hidden\n.endif\nvalue .const 9\n.if 0\nput .macro\n.byte 7\n.endmacro\n.endnamespace\n.endif\n.namespace hidden\n.put\n.endnamespace\n.byte value\n", None),
        ("labelled-opener", ".org $8000\nhidden .const 9\n.if 0\nhidden: .namespace\nput .macro\n.byte 7\n.endmacro\n.endnamespace\n.endif\n.hidden.put\n.byte hidden\n", Some(&[7, 9])),
        ("labelled-unpublished-address", ".org $8000\n.if 0\nabsent: .namespace\n.endnamespace\n.endif\n.word absent\n", None),
        ("labelled-with-explicit-operand", ".org $8000\nmarker .const 9\n.if 0\nmarker: .namespace hidden\n.endif\nvalue .const 4\n.endnamespace\n.byte hidden.value,marker\n", Some(&[4, 9])),
        ("deferred-if", ".org $8000\n.if later\n.namespace hidden\nput .macro\n.byte 7\n.endmacro\n.endnamespace\n.endif\nlater=0\n.hidden.put\n", Some(&[7])),
        ("deferred-mixed-false", ".org $8000\n.if later\n.namespace hidden\n.endif\nvalue .const 9\n.if later\n.endnamespace\n.endif\nlater=0\n.byte hidden.value\n", Some(&[9])),
        ("deferred-mixed-true", ".org $8000\n.if later\n.namespace hidden\n.endif\nvalue .const 9\n.if later\n.endnamespace\n.endif\nlater=1\n.byte hidden.value\n", Some(&[9])),
        ("deferred-false-value", ".org $8000\n.if later\n.namespace hidden\nvalue .const 9\n.endnamespace\n.endif\nlater=0\n.byte hidden.value\n", None),
    ];
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let image =
        fs::read(std::env::var_os("OPFORGE_MATCH_IMAGE").expect("supply the compact CLI image"))
            .unwrap();
    let selected = std::env::var("OPFORGE_NAMESPACE_FILTER").unwrap_or_default();
    let mut cases = Vec::new();
    for cpu in ["6502", "68020"] {
        cases.extend(
            inputs
                .iter()
                .filter(|(name, ..)| {
                    selected.is_empty() || selected.split(',').any(|choice| choice.trim() == *name)
                })
                .map(|&(name, body, expected)| Case {
                    name: format!("namespace-ownership-{cpu}-{name}"),
                    cpu: cpu.into(),
                    files: vec![("entry.asm", source(cpu, body))],
                    expected: expected.map(<[u8]>::to_vec),
                }),
        );
    }
    assert!(!cases.is_empty(), "no source cases selected");
    run_source_language_batch(&root, &image, &cases, 32);
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE source comparison"]
fn native_template_import_alias_declarations_fs_uae() {
    use super::native_source_cases::run_source_language_batch;
    let inputs: &[(&str, &str, &str, Option<&[u8]>)] = &[
        (
            "import-alias-unused-duplicate",
            concat!(
                ".org $8000\n",
                ".use library as hidden\n",
                ".namespace hidden\n",
                "put .macro\n",
                ".byte 7\n",
                ".endmacro\n",
                ".endnamespace\n",
                ".byte 13\n",
            ),
            concat!(
                ".module library\n",
                ".pub\n",
                "put .macro\n",
                ".byte 11\n",
                ".endmacro\n",
                ".endmodule\n",
            ),
            None,
        ),
        (
            "import-alias-distinct-local-leaf",
            concat!(
                ".org $8000\n",
                ".use library as hidden\n",
                ".namespace hidden\n",
                "other .macro\n",
                ".byte 7\n",
                ".endmacro\n",
                ".endnamespace\n",
                ".hidden.other\n",
                ".hidden.put\n",
            ),
            concat!(
                ".module library\n",
                ".pub\n",
                "put .macro\n",
                ".byte 11\n",
                ".endmacro\n",
                ".endmodule\n",
            ),
            Some(&[7, 11]),
        ),
        (
            "import-alias-private-does-not-conflict",
            concat!(
                ".org $8000\n",
                ".use library as hidden\n",
                ".namespace hidden\n",
                "put .macro\n",
                ".byte 7\n",
                ".endmacro\n",
                ".endnamespace\n",
                ".hidden.put\n",
            ),
            concat!(
                ".module library\n",
                ".priv\n",
                "put .macro\n",
                ".byte 11\n",
                ".endmacro\n",
                ".endmodule\n",
            ),
            Some(&[7]),
        ),
    ];
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let image =
        fs::read(std::env::var_os("OPFORGE_MATCH_IMAGE").expect("supply the compact CLI image"))
            .unwrap();
    let cases = ["6502", "68020"]
        .into_iter()
        .flat_map(|cpu| {
            inputs
                .iter()
                .map(move |&(name, body, provider, expected)| Case {
                    name: format!("template-declaration-{cpu}-{name}"),
                    cpu: cpu.into(),
                    files: vec![("entry.asm", format!("{}{provider}", source(cpu, body)))],
                    expected: expected.map(<[u8]>::to_vec),
                })
        })
        .collect::<Vec<_>>();
    run_source_language_batch(&root, &image, &cases, 8);
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE source comparison"]
fn native_same_module_qualified_templates_fs_uae() {
    use super::native_source_cases::run_source_language_batch;
    let inputs: &[(&str, &str, &str, Option<&[u8]>)] = &[
        (
            "relative-macro",
            concat!(
                ".org $8000\n",
                ".if 1\n",
                ".namespace hidden\n",
                "put .macro\n",
                ".byte 7\n",
                ".endmacro\n",
                ".endnamespace\n",
                ".endif\n",
                ".hidden.put\n",
            ),
            "",
            Some(&[7]),
        ),
        (
            "relative-segment",
            concat!(
                ".org $8000\n",
                ".namespace hidden\n",
                "put .segment\n",
                ".byte 8\n",
                ".endsegment\n",
                ".endnamespace\n",
                ".hidden.put\n",
            ),
            "",
            Some(&[8]),
        ),
        (
            "module-absolute",
            concat!(
                ".org $8000\n",
                ".namespace hidden\n",
                "put .macro\n",
                ".byte 7\n",
                ".endmacro\n",
                ".endnamespace\n",
                ".main.hidden.put\n",
            ),
            "",
            None,
        ),
        (
            "nested-implicit-ancestor",
            concat!(
                ".org $8000\n",
                ".namespace outer\n",
                ".namespace inner\n",
                "put .macro\n",
                ".byte 10\n",
                ".endmacro\n",
                ".endnamespace\n",
                ".namespace inner\n",
                ".namespace deep\n",
                ".put\n",
                ".endnamespace\n",
                ".endnamespace\n",
                ".endnamespace\n",
            ),
            "",
            Some(&[10]),
        ),
        (
            "nested-qualified-root-exact",
            concat!(
                ".org $8000\n",
                ".namespace outer\n",
                ".namespace inner\n",
                "put .macro\n",
                ".byte 10\n",
                ".endmacro\n",
                ".endnamespace\n",
                ".namespace sibling\n",
                ".outer.inner.put\n",
                ".endnamespace\n",
                ".endnamespace\n",
            ),
            "",
            Some(&[10]),
        ),
        (
            "nested-partial-path-rejected",
            concat!(
                ".org $8000\n",
                ".namespace outer\n",
                ".namespace inner\n",
                "put .macro\n",
                ".byte 10\n",
                ".endmacro\n",
                ".endnamespace\n",
                ".inner.put\n",
                ".endnamespace\n",
            ),
            "",
            None,
        ),
        (
            "inactive-call-does-not-acquire",
            concat!(
                ".org $8000\n",
                ".namespace hidden\n",
                "put .macro\n",
                ".byte 7\n",
                ".endmacro\n",
                ".endnamespace\n",
                ".if 0\n",
                ".hidden.put\n",
                ".endif\n",
                ".byte 13\n",
            ),
            "",
            Some(&[13]),
        ),
        (
            "inactive-namespace-boundary",
            concat!(
                ".org $8000\n",
                ".if 0\n",
                ".namespace hidden\n",
                "put .macro\n",
                ".byte 7\n",
                ".endmacro\n",
                ".endnamespace\n",
                ".endif\n",
                ".hidden.put\n",
            ),
            "",
            Some(&[7]),
        ),
        (
            "import-alias",
            concat!(".org $8000\n", ".use library as lib\n", ".lib.put\n",),
            concat!(
                ".module library\n",
                ".pub\n",
                "put .macro\n",
                ".byte 11\n",
                ".endmacro\n",
                ".endmodule\n",
            ),
            Some(&[11]),
        ),
        (
            "import-module-absolute",
            concat!(".org $8000\n", ".use library as lib\n", ".library.put\n",),
            concat!(
                ".module library\n",
                ".pub\n",
                "put .macro\n",
                ".byte 11\n",
                ".endmacro\n",
                ".endmodule\n",
            ),
            Some(&[11]),
        ),
    ];
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let image =
        fs::read(std::env::var_os("OPFORGE_MATCH_IMAGE").expect("supply the compact CLI image"))
            .unwrap();
    let mut cases = Vec::new();
    for cpu in ["6502", "68020"] {
        for &(name, body, appended_module, expected) in inputs {
            cases.push(Case {
                name: format!("template-qualification-{cpu}-{name}"),
                cpu: cpu.into(),
                files: vec![(
                    "entry.asm",
                    format!("{}{appended_module}", source(cpu, body)),
                )],
                expected: expected.map(<[u8]>::to_vec),
            });
        }
    }
    run_source_language_batch(&root, &image, &cases, 24);
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE source comparison"]
fn native_template_import_collision_routes_fs_uae() {
    use super::native_source_cases::run_source_language_batch_with_packages;

    const PROVIDER: &str = ".module library\n.pub\nput .macro\n.byte 11\n.endmacro\n.endmodule\n";
    const PUT: &str = "put .macro\n.byte 7\n.endmacro\n";
    let cases = [
        ("selected", "library (put)", PUT, None),
        (
            "selected-renamed",
            "library (put as picked)",
            "picked .macro\n.byte 7\n.endmacro\n",
            None,
        ),
        (
            "selected-under-alias",
            "library (put) as hidden",
            ".namespace hidden\nput .macro\n.byte 7\n.endmacro\n.endnamespace\n",
            None,
        ),
        ("wildcard-unqualified", "library (*)", PUT, None),
        (
            "wildcard-qualified",
            "library (*)",
            ".namespace library\nput .macro\n.byte 7\n.endmacro\n.endnamespace\n",
            Some(&[13][..]),
        ),
        (
            "selected-distinct",
            "library (put)",
            "other .macro\n.byte 7\n.endmacro\n.put\n.other\n",
            Some(&[11, 7, 13][..]),
        ),
    ];
    let cases: Vec<_> = ["6502", "68020"]
        .into_iter()
        .flat_map(|cpu| {
            cases
                .iter()
                .map(move |&(name, route, declarations, expected)| {
                    let body = format!(".org $8000\n.use {route}\n{declarations}.byte 13\n");
                    Case {
                        name: format!("template-import-route-{cpu}-{name}"),
                        cpu: cpu.into(),
                        files: vec![("entry.asm", format!("{}{PROVIDER}", source(cpu, &body)))],
                        expected: expected.map(<[u8]>::to_vec),
                    }
                })
        })
        .collect();
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let image =
        fs::read(std::env::var_os("OPFORGE_MATCH_IMAGE").expect("compact CLI image")).unwrap();
    let packages = crate::native_package_build::test_family_packages(&["mos6502", "motorola68000"]);
    let files = packages
        .iter()
        .map(|(path, bytes)| OpforgeNativeCliGuestFile {
            relative_path: path,
            bytes,
        })
        .collect::<Vec<_>>();
    run_source_language_batch_with_packages(&root, &image, &cases, 8, &files);
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE source comparison"]
fn native_deferred_labelled_namespace_controls_fs_uae() {
    use super::native_source_cases::run_source_language_batch_with_packages;

    type NamespaceCase = (
        &'static str,
        &'static str,
        Option<&'static [u8]>,
        Option<&'static [u8]>,
    );
    let rows: &[NamespaceCase] = &[
        ("true-address", ".byte 1\n.if later\nvisible: .namespace\nvalue .const 9\n.endnamespace\n.endif\nlater=1\n.word visible\n.byte visible.value\n", Some(&[1, 1, 128, 9]), Some(&[1, 128, 1, 9])),
        ("false-existing", "hidden .const 9\n.if later\nhidden: .namespace\nput .macro\n.byte 7\n.endmacro\n.endnamespace\n.endif\nlater=0\n.hidden.put\n.byte hidden\n", Some(&[7, 9]), Some(&[7, 9])),
        ("false-existing-after", ".if later\nhidden: .namespace\nput .macro\n.byte 7\n.endmacro\n.endnamespace\n.endif\nhidden .const 9\nlater=0\n.hidden.put\n.byte hidden\n", Some(&[7, 9]), Some(&[7, 9])),
        ("false-unpublished", ".if later\nabsent: .namespace\n.endnamespace\n.endif\nlater=0\n.word absent\n", None, None),
        ("explicit-true", ".byte 1\n.if later\nmarker: .namespace hidden\nvalue .const 9\n.endnamespace\n.endif\nlater=1\n.word marker\n.byte hidden.value\n", Some(&[1, 1, 128, 9]), Some(&[1, 128, 1, 9])),
        ("explicit-false-mixed", "marker .const 9\n.if later\nmarker: .namespace hidden\n.endif\nvalue .const 4\n.endnamespace\nlater=0\n.byte hidden.value,marker\n", Some(&[4, 9]), Some(&[4, 9])),
        ("true-existing", "hidden .const 9\n.if later\nhidden: .namespace\n.endnamespace\n.endif\nlater=1\n.byte hidden\n", Some(&[9]), Some(&[9])),
        ("true-existing-after", ".byte 1\n.if later\nhidden: .namespace\n.endnamespace\n.endif\nhidden .const other+5\nlater=1\nother=4\n.byte hidden\n", Some(&[1, 9]), Some(&[1, 9])),
        ("layout-alias-before", "base:\n.byte 1\nvisible .const base+3\n.byte 2\n.if later\nvisible: .namespace\n.endnamespace\n.endif\nlater=1\n.byte visible\n", Some(&[1, 2, 0x23]), Some(&[1, 2, 0x23])),
        ("layout-alias-after", "base:\n.byte 1\n.byte 2\n.if later\nvisible: .namespace\n.endnamespace\n.endif\nvisible .const base+3\nlater=1\n.byte visible\n", Some(&[1, 2, 0x23]), Some(&[1, 2, 0x23])),
    ];
    let cases: Vec<_> = [("6502", 0), ("68020", 1)]
        .into_iter()
        .flat_map(|(cpu, endian)| {
            rows.iter().map(move |&(name, body, little, big)| {
                let origin = if name.starts_with("layout-alias") {
                    "$20"
                } else {
                    "$8000"
                };
                Case {
                    name: format!("deferred-namespace-{cpu}-{name}"),
                    cpu: cpu.into(),
                    files: vec![("entry.asm", source(cpu, &format!(".org {origin}\n{body}")))],
                    expected: [little, big][endian].map(<[u8]>::to_vec),
                }
            })
        })
        .collect();
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let image =
        fs::read(std::env::var_os("OPFORGE_MATCH_IMAGE").expect("compact CLI image")).unwrap();
    let packages = crate::native_package_build::test_family_packages(&["mos6502", "motorola68000"]);
    let files = packages
        .iter()
        .map(|(path, bytes)| OpforgeNativeCliGuestFile {
            relative_path: path,
            bytes,
        })
        .collect::<Vec<_>>();
    run_source_language_batch_with_packages(&root, &image, &cases, 8, &files);
}
