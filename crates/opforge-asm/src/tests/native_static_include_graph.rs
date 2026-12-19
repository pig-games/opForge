//! Static and active source acquisition participate in module graph ordering.
use super::native_iterable_loops::{build_image, oracle_with_module_roots, scratch};
use super::native_source_cases::{
    run_discovery_batch, run_source_language_batch, run_with_packages, Case,
};
use super::*;

fn cases(cpu: &str) -> Vec<Case> {
    let module = |body: &str| format!(".module main\n.cpu {cpu}\n{body}.endmodule\n");
    let make = |name: &str, files: Vec<(&'static str, String)>, expected| Case {
        name: format!("static-include-{cpu}-{name}"),
        cpu: cpu.into(),
        files,
        expected,
    };
    vec![
        make("root-modules", vec![
            ("entry.asm", format!(".include \"lib.inc\"\n{}", module(".use lib.math as M\n.use lib.math (VALUE as V)\n.byte V,M.VALUE\n"))),
            ("lib.inc", format!(".module lib.math\n.cpu {cpu}\n.pub\nVALUE .const 5\n.endmodule\n")),
        ], Some(vec![5,5])),
        make("root-sections", vec![
            ("entry.asm", format!(".include \"lib.inc\"\n{}", module(".use lib (LIBVAL)\n.region ram,$1000,$10ff\n.section data\n.byte 1,LIBVAL\n.endsection\n.place data in ram\n"))),
            ("lib.inc", format!(".module lib\n.cpu {cpu}\n.pub\nLIBVAL .const 4\n.section data\n.byte 2,3\n.endsection\n.endmodule\n")),
        ], Some(vec![2,3,1,4])),
        make("nested-use-edge", vec![
            ("entry.asm", format!(".include \"library/chosen.asm\"\n.include \"library/helper.asm\"\n{}", module(".use chosen\n.byte 3\n"))),
            ("library/chosen.asm", format!(".module chosen\n.cpu {cpu}\n.include \"detail/outer.inc\"\n.endmodule\n")),
            ("library/detail/outer.inc", ".include \"inner.inc\"\n.byte 2\n".into()),
            ("library/detail/inner.inc", ".use helper\nmark\n.byte helper.value-$1000\n".into()),
            ("library/helper.asm", format!(".module helper\n.cpu {cpu}\n.org $1000\n.pub\nvalue\n.byte 1\n.endmodule\n")),
            ("library/unused.asm", ".module unused\n.include \"missing.inc\"\n.endmodule\n".into()),
        ], Some(vec![1,0,2,3])),
        make("definition-relative-asset", vec![
            ("entry.asm", module(".include \"defs/outer.inc\"\n.byte 7\n")),
            ("defs/outer.inc", ".include \"leaf.inc\"\n".into()),
            ("defs/leaf.inc", ".incbin \"data.bin\"\n".into()),
            ("defs/data.bin", "AB".into()),
            ("data.bin", "XX".into()),
        ], Some(vec![65,66,7])),
        make("inactive-preprocessor", vec![
            ("entry.asm", format!(".ifdef ABSENT\n.include \"missing.inc\"\n.endif\n.include \"lib.inc\"\n{}", module(".use lib (VALUE)\n.byte VALUE\n"))),
            ("lib.inc", format!(".module lib\n.cpu {cpu}\n.pub\nVALUE=7\n.endmodule\n")),
        ], Some(vec![7])),
        // A skipped definition or call must leave the next active expansion intact.
        make("capture-guard-disabled", vec![("entry.asm", module(
            "EMIT .macro value\n.byte .value\n.endmacro\n.ifdef ABSENT\nUNUSED .macro\n.include \"missing.inc\"\n.endmacro\n.EMIT 99\nUNUSED_SEG .segment\n.byte 99\n.endsegment\n.endif\n.EMIT 7\n",
        ))], Some(vec![7])),
        make("capture-guard-enabled", vec![("entry.asm", module(
            ".ifndef ABSENT\nEMIT .macro value\n.byte .value\n.endmacro\nINLINE .segment\n.byte 8\n.endsegment\n.else\n.byte 99\n.endif\n.EMIT 7\n.INLINE\n",
        ))], Some(vec![7,8])),
        make("capture-guard-nested-expression", vec![("entry.asm", module(
            ".ifndef ABSENT\n.if 1+1 == 2\nEMIT .macro\n.if 0\n.byte 99\n.else\n.byte 7\n.endif\n.endmacro\n.else\nUNUSED .macro\n.byte 99\n.endmacro\n.endif\n.endif\n.EMIT\n",
        ))], Some(vec![7])),
        make("capture-guard-malformed", vec![("entry.asm", module(
            ".ifndef ABSENT\nEMIT .macro\n.byte 7\n.endsegment\n.endif\n.EMIT\n",
        ))], None),
        make("capture-guard-dynamic-loop", vec![
            ("entry.asm", module(".if 1\n.include \"templates.inc\"\n.endif\n.for item in {0,1}\n.if item\n.EMIT 7\n.else\n.EMIT 8\n.endif\n.endfor\n")),
            ("templates.inc", "EMIT .macro value\n.byte .value\n.endmacro\n".into()),
        ], Some(vec![8,7])),
        make("runtime-data", vec![
            ("entry.asm", module(".if 1\n.include \"data.inc\"\n.endif\n.byte 8\n")),
            ("data.inc", ".byte 7\n".into()),
        ], Some(vec![7,8])),
        make("runtime-frontier-preserved", vec![
            ("entry.asm", module(".if 0\n.include \"missing.inc\"\n.endif\n.include \"change.inc\"\n.byte 8\n")),
            ("change.inc", ".module introduced\n.endmodule\n".into()),
        ], Some(vec![8])),
        make("missing-selected-sibling", vec![
            ("entry.asm", format!(".include \"mixed.inc\"\n{}", module(".use chosen\n.byte 7\n"))),
            ("mixed.inc", ".module unused\n.include \"missing.inc\"\n.endmodule\n.module chosen\n.endmodule\n".into()),
        ], None),
        make("static-cycle", vec![
            ("entry.asm", module(".include \"a.inc\"\n")),
            ("a.inc", ".include \"b.inc\"\n".into()),
            ("b.inc", ".include \"a.inc\"\n".into()),
        ], None),
        make("runtime-use-change", vec![
            ("entry.asm", module(".if 1\n.include \"change.inc\"\n.endif\n")),
            ("change.inc", ".use helper\n".into()),
        ], None),
        make("expanded-module-change", vec![
            ("entry.asm", module("LOAD .macro\n.include \"change.inc\"\n.endmacro\n.LOAD\n.byte 8\n")),
            ("change.inc", ".module introduced\n.endmodule\n".into()),
        ], Some(vec![8])),
    ]
}

fn default_cases() -> Vec<Case> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    [
        ("module_use_include", "module_use_lib.inc", vec![5, 5]),
        (
            "section_module_use_include",
            "section_module_use_lib.inc",
            vec![2, 3, 1, 4],
        ),
    ]
    .into_iter()
    .map(|(name, include, expected)| Case {
        name: format!("static-default-{name}"),
        cpu: engine::default_cpu().as_str().into(),
        files: vec![
            (
                "entry.asm",
                fs::read_to_string(root.join("examples/opcore").join(format!("{name}.asm")))
                    .unwrap(),
            ),
            (
                include,
                fs::read_to_string(root.join("examples/opcore").join(include)).unwrap(),
            ),
        ],
        expected: Some(expected),
    })
    .collect()
}

fn discovery_cases(cpu: &str) -> Vec<Case> {
    let make = |name: &str, files: Vec<(&'static str, String)>, expected| Case {
        name: format!("static-discovery-{cpu}-{name}"),
        cpu: cpu.into(),
        files,
        expected,
    };
    let entry = format!(".module main\n.cpu {cpu}\n.use chosen\n.byte 3\n.endmodule\n.end\n");
    vec![
        make("nested-use-edge", vec![
            ("entry.asm", entry.clone()),
            ("library/chosen.asm", format!(".module chosen\n.cpu {cpu}\n.include \"detail/outer.inc\"\n.endmodule\n.end\n")),
            ("library/detail/outer.inc", ".include \"inner.inc\"\n.byte 2\n".into()),
            ("library/detail/inner.inc", ".use helper\nmark\n.byte helper.value-$1000\n".into()),
            ("library/helper.asm", format!(".module helper\n.cpu {cpu}\n.org $1000\n.pub\nvalue\n.byte 1\n.endmodule\n.end\n")),
            ("library/unused.asm", ".module unused\n.include \"missing.inc\"\n.endmodule\n".into()),
        ], Some(vec![1,0,2,3])),
        make("missing-selected-sibling", vec![
            ("entry.asm", entry.clone()),
            ("library/mixed.asm", format!(".module unused\n.include \"missing.inc\"\n.endmodule\n.module chosen\n.cpu {cpu}\n.byte 1\n.endmodule\n.end\n")),
        ], None),
        make("unselected-file-unopened", vec![
            ("entry.asm", entry),
            ("library/chosen.asm", format!(".module chosen\n.cpu {cpu}\n.byte 1\n.endmodule\n.end\n")),
            ("library/unused.asm", ".module unused\n.include \"missing.inc\"\n.endmodule\n".into()),
        ], Some(vec![1,3])),
    ]
}

fn assert_oracles(cases: Vec<Case>, roots: &[&str]) {
    for case in cases {
        let dir = scratch();
        for (path, source) in &case.files {
            let path = dir.0.join(path);
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, source).unwrap();
        }
        let actual = oracle_with_module_roots(&dir.0, &case.files[0].1, roots);
        match case.expected {
            Some(expected) => assert_eq!(actual.unwrap(), expected, "{}", case.name),
            None => assert!(actual.is_err(), "{}", case.name),
        }
    }
}

#[test]
fn native_static_include_graph_rust_oracles() {
    assert_oracles(default_cases(), &[]);
    for cpu in ["68020", "6502"] {
        assert_oracles(cases(cpu), &[]);
        assert_oracles(discovery_cases(cpu), &["library"]);
    }
}

#[test]
#[ignore = "requires configured FS-UAE; static includes contribute to the numeric graph"]
fn native_static_include_graph_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_STATIC_INCLUDE_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let filter = std::env::var("OPFORGE_STATIC_INCLUDE_FILTER").unwrap_or_default();
    let cases = ["68020", "6502"]
        .into_iter()
        .flat_map(cases)
        .filter(|case| filter.is_empty() || case.name.contains(&filter))
        .collect::<Vec<_>>();
    if !cases.is_empty() {
        run_source_language_batch(&root, &image, &cases, 32);
    }
    let discovery = ["68020", "6502"]
        .into_iter()
        .flat_map(discovery_cases)
        .filter(|case| filter.is_empty() || case.name.contains(&filter))
        .collect::<Vec<_>>();
    if !discovery.is_empty() {
        run_discovery_batch(&root, &image, &discovery, 32);
    }
    let defaults = default_cases()
        .into_iter()
        .filter(|case| filter.is_empty() || case.name.contains(&filter))
        .collect::<Vec<_>>();
    if !defaults.is_empty() {
        // The engine default remains authoritative. The ordinary current
        // producer package supplies this target absent from the frozen embed set.
        let registry = engine::build_default_asm_registry();
        let family = registry.cpu_family_id(engine::default_cpu()).unwrap();
        let (path, bytes) = crate::native_package_build::test_cpu_package(
            family.as_str(),
            engine::default_cpu().as_str(),
        );
        let (common_path, common) =
            crate::native_package_build::test_common_package(family.as_str());
        run_with_packages(
            &root,
            &image,
            &defaults,
            &[
                OpforgeNativeCliGuestFile {
                    relative_path: &path,
                    bytes: &bytes,
                },
                OpforgeNativeCliGuestFile {
                    relative_path: &common_path,
                    bytes: &common,
                },
            ],
        );
    }
}

fn acquired_use_cases(cpu: &str) -> Vec<Case> {
    let provider = format!(".module helper\n.cpu {cpu}\n.pub\nVALUE .const 7\n.endmodule\n");
    let make = |name: &str, body: &str, tail: &str, expected| Case {
        name: format!("acquired-use-{cpu}-{name}"),
        cpu: cpu.into(),
        files: vec![
            (
                "entry.asm",
                format!("{provider}.module app\n.cpu {cpu}\n{body}{tail}.endmodule\n"),
            ),
            ("change.inc", ".use helper (VALUE as imported)\n".into()),
        ],
        expected,
    };
    vec![
        make(
            "conditional",
            ".if 1\n.include \"change.inc\"\n.endif\n",
            ".byte imported\n",
            Some(vec![7]),
        ),
        make(
            "runtime-loop",
            ".for 1\n.include \"change.inc\"\n.endfor\n",
            ".byte imported\n",
            Some(vec![7]),
        ),
        make(
            "macro",
            "LOAD .macro file\n.include .file\n.endmacro\n.LOAD \"change.inc\"\n",
            ".byte imported\n",
            Some(vec![7]),
        ),
        make(
            "inactive",
            ".if 0\n.include \"change.inc\"\n.endif\n",
            ".byte 9\n",
            Some(vec![9]),
        ),
        make(
            "inactive-does-not-import",
            ".if 0\n.include \"change.inc\"\n.endif\n",
            ".byte imported\n",
            None,
        ),
    ]
}

#[test]
fn native_acquired_use_rust_oracles() {
    for cpu in ["6502", "68020"] {
        assert_oracles(acquired_use_cases(cpu), &[]);
    }
}

fn acquired_replan_cases(cpu: &str) -> Vec<Case> {
    let sibling =
        format!(".module sibling\n.cpu {cpu}\n.pub\nVALUE .const 7\n.byte 4\n.endmodule\n");
    let sibling_and_import = format!("{sibling}.use sibling (VALUE as imported)\n");
    let make = |name, body, child: (&'static str, String), provider, expected| {
        let mut files = vec![
            (
                "entry.asm",
                format!(".module app\n.cpu {cpu}\n{body}.endmodule\n"),
            ),
            child,
        ];
        files.extend(provider);
        Case {
            name: format!("acquired-replan-{cpu}-{name}"),
            cpu: cpu.into(),
            files,
            expected,
        }
    };
    vec![
        make("provider-template", ".if 1\n.include \"change.inc\"\n.endif\n.imported 7\n",
            ("change.inc", ".use helper (EMIT as imported)\n".into()),
            Some(("helper.asm", format!(".module helper\n.cpu {cpu}\n.pub\nEMIT .segment value\n.byte .value\n.endsegment\n.endmodule\n"))), Some(vec![7])),
        make("while-sibling-use", "start:\n.while $-start<1\n.byte 9\n.include \"change.part\"\n.endwhile\n.byte imported\n",
            ("change.part", sibling_and_import.clone()), None, Some(vec![4, 9, 7])),
        make("for-sibling-use", ".for 1\n.include \"change.part\"\n.byte 9\n.endfor\n.byte imported\n",
            ("change.part", sibling_and_import), None, Some(vec![4, 9, 7])),
        make("macro-sibling", "LOAD .macro file\n.include .file\n.endmacro\n.LOAD \"child.part\"\n.byte 9\n",
            ("child.part", format!(".byte 6\n{sibling}.byte 7\n")), None, Some(vec![4, 6, 7, 9])),
        make("active-sibling-static-use", ".use sibling (VALUE)\n.if 1\n.include \"child.part\"\n.endif\n.byte VALUE\n",
            ("child.part", sibling.clone()), None, Some(vec![4, 7])),
        make("inactive-sibling-does-not-resolve-static-use", ".use sibling (VALUE)\n.if 0\n.include \"child.part\"\n.endif\n.byte VALUE\n",
            ("child.part", sibling), None, None),
    ]
}

fn acquired_parameter_cases(cpu: &str) -> Vec<Case> {
    let make = |name, before, inside: &str, after, emit, expected| {
        Case {
        name: format!("acquired-parameter-{cpu}-{name}"),
        cpu: cpu.into(),
        files: vec![
            (
                "entry.asm",
                format!(
                    ".module app\n.cpu {cpu}\n{before}.if 1\n.include \"change.inc\"\n.endif\n{after}.endmodule\n"
                ),
            ),
            ("change.inc", inside.into()),
            (
                "helper.asm",
                format!(".module helper\n.cpu {cpu}\n.byte {emit}\n.endmodule\n"),
            ),
        ],
        expected,
    }
    };
    let import = ".use helper with (STEP=amount)\n";
    vec![
        make("pre-include", "amount .const 7\n", import, ".byte 9\n", "STEP", Some(vec![7, 9])),
        make("in-include", "", &format!("amount .const 7\n{import}"), ".byte 9\n", "STEP", Some(vec![7, 9])),
        make("value-at-use", "amount .var 7\n", import, "amount .set 8\n.byte amount\n", "STEP", Some(vec![7, 8])),
        make("typed-parameter", "", "Info .struct\nvalue .byte ?\n.endstruct\namount .const 7\n.use helper with (STEP=Info{value:amount})\n", ".byte 9\n", "STEP.value", Some(vec![7, 9])),
        make("conflicting-values", "", "amount .var 7\n.use helper as first with (STEP=amount)\namount .set 8\n.use helper as second with (STEP=amount)\n", ".byte 9\n", "STEP", None),
    ]
}

#[test]
fn native_acquired_replan_rust_oracles() {
    for cpu in ["6502", "68020"] {
        assert_oracles(acquired_replan_cases(cpu), &[]);
        assert_oracles(acquired_parameter_cases(cpu), &[]);
    }
}

#[test]
#[ignore = "requires configured FS-UAE and the release native executable"]
fn native_acquired_use_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let image = fs::read(std::env::var_os("OPFORGE_STATIC_INCLUDE_IMAGE").unwrap()).unwrap();
    let packages = crate::native_package_build::test_family_packages(&["mos6502", "motorola68000"]);
    let files = packages
        .iter()
        .map(|(name, bytes)| OpforgeNativeCliGuestFile {
            relative_path: name,
            bytes,
        })
        .collect::<Vec<_>>();
    let cases = ["6502", "68020"]
        .into_iter()
        .flat_map(|cpu| {
            acquired_use_cases(cpu)
                .into_iter()
                .chain(acquired_replan_cases(cpu))
                .chain(acquired_parameter_cases(cpu))
        })
        .collect::<Vec<_>>();
    super::native_source_cases::run_source_language_batch_with_packages(
        &root,
        &image,
        &cases,
        cases.len(),
        &files,
    );
}
