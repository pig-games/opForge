//! Normal CLI preparation reuse keeps live configuration and authored definitions.
use super::native_iterable_loops::{build_image, oracle_with_module_roots, scratch};
use super::*;
#[path = "native_preparation_reuse_wire.rs"]
mod wire;

const ENTRY: &str = r#".module main
.cpu 68020
.use provider (EMIT,VALUE) with (STEP=3)
ACTIVE .const 0
SECRET .const 99
.section data,kind=data
.byte VALUE
.if ACTIVE
.EMIT 4+5
.else
.byte 1
.endif
.endsection
.region ram,0,$ffff
.place data in ram
.output "build/module.bin",format=bin,sections=data
.endmodule
"#;
const PROVIDER: &str = r#".module ignored
.this_must_not_be_tokenized "unterminated
.endmodule
.module provider
.cpu 68020
.include "definitions.i"
.section data,kind=data
.LOCAL
.endsection
.endmodule
.module unused
.byte 98
.endmodule
"#;
const DEFINITIONS: &str = r#"Info .struct
value .byte ?
.endstruct
saved=Info{value:STEP}
SECRET .const 17
LOCAL .macro
.byte saved.value
.endmacro
.pub
VALUE .const STEP
EMIT .macro value
.include "parts/marker.i"
.byte "v@1"
.byte .value
.endmacro
"#;
const SPANNING_ENTRY: &str = r#".module main
.cpu 68020
.include "open.i"
.byte .value
.endmacro
.section data,kind=data
.EMIT 7
.endsection
.region ram,0,$ffff
.place data in ram
.output "build/module.bin",format=bin,sections=data
.endmodule
"#;
const ORDINARY_ENTRY: &str = r#".module main
.cpu 68020
.section data,kind=data
.include "ordinary.i"
.byte 7
.endsection
.region ram,0,$ffff
.place data in ram
.output "build/module.bin",format=bin,sections=data
.endmodule
"#;
const ORDINARY_CHILD: &str = ".byte 1\n.byte 2\n.byte 3\n";
const CHANGED_ORDINARY_CHILD: &str = ".byte 4\n.byte 5\n.byte 6\n.byte 8\n";
const OPEN: &str = "EMIT .macro value\n";
const CHANGED_OPEN: &str = "EMIT .macro value\n.byte 19\n";

fn oracle(entry: &str, files: &[(&str, &str)]) -> Vec<u8> {
    let dir = scratch();
    fs::create_dir_all(dir.0.join("library")).unwrap();
    for (relative, contents) in files {
        let path = dir.0.join(relative);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, contents).unwrap();
    }
    oracle_with_module_roots(&dir.0, entry, &["library"])
        .expect("live preparation reuse source-tree oracle")
}

fn edited_entry() -> String {
    ENTRY.replace(
        "ACTIVE .const 0",
        "ACTIVE .const 1 ; activate retained branch",
    )
}

#[test]
fn preparation_reuse_configuration_live_rust_oracles() {
    let files = [
        ("library/provider.asm", PROVIDER),
        ("library/definitions.i", DEFINITIONS),
        ("library/parts/marker.i", ".byte 17\n"),
        ("parts/marker.i", ".byte 99\n"),
    ];
    let original = oracle(ENTRY, &files);
    let changed = oracle(&edited_entry(), &files);
    assert!(!original.is_empty());
    assert_ne!(original, changed);
    let parameter_entry = edited_entry().replace("STEP=3)", "STEP=5) ; changed live parameter");
    let parameter = oracle(&parameter_entry, &files);
    assert_ne!(parameter, changed);
    let definitions = DEFINITIONS.replace(".byte saved.value", ".byte saved.value,23");
    let include_files: Vec<_> = files
        .iter()
        .map(|(path, contents)| {
            (
                *path,
                if *path == "library/definitions.i" {
                    definitions.as_str()
                } else {
                    *contents
                },
            )
        })
        .collect();
    assert_ne!(oracle(&parameter_entry, &include_files), parameter);
    assert!(
        changed
            .windows(6)
            .any(|bytes| bytes == [17, b'v', b'4', b'+', b'5', 9]),
        "original={original:?} changed={changed:?}"
    );
}

#[test]
fn preparation_reuse_spanning_include_live_rust_oracles() {
    let original = oracle(SPANNING_ENTRY, &[("open.i", OPEN)]);
    let changed = oracle(SPANNING_ENTRY, &[("open.i", CHANGED_OPEN)]);
    assert_eq!(original, [7]);
    assert_eq!(changed, [19, 7]);
}

#[test]
#[ignore = "requires fresh FS-UAE normal CLI edited preparation/configuration reuse"]
fn native_preparation_reuse_configuration() {
    let changed = edited_entry();
    run(
        "preparation-reuse-configuration",
        ENTRY,
        &[
            ("library/provider.asm", PROVIDER),
            ("library/definitions.i", DEFINITIONS),
            ("library/parts/marker.i", ".byte 17\n"),
            ("parts/marker.i", ".byte 99\n"),
        ],
        "entry.asm",
        &changed,
        &changed,
        &[
            ("library/provider.asm", PROVIDER),
            ("library/definitions.i", DEFINITIONS),
            ("library/parts/marker.i", ".byte 17\n"),
            ("parts/marker.i", ".byte 99\n"),
        ],
    );
}

#[test]
fn preparation_reuse_entry_edit_live_rust_oracles() {
    let changed = ORDINARY_ENTRY.replace(".byte 7", ".byte 11");
    assert_eq!(
        oracle(ORDINARY_ENTRY, &[("ordinary.i", ORDINARY_CHILD)]),
        [1, 2, 3, 7]
    );
    assert_eq!(
        oracle(&changed, &[("ordinary.i", ORDINARY_CHILD)]),
        [1, 2, 3, 11]
    );
}

#[test]
#[ignore = "requires fresh FS-UAE root edit retaining its full static subtree"]
fn native_preparation_reuse_entry_edit_with_include() {
    let changed = ORDINARY_ENTRY.replace(".byte 7", ".byte 11");
    // Repeated root builds always reacquire its complete static subtree.
    // An entry edit cannot reuse a child-only physical projection.
    run(
        "preparation-reuse-entry-edit-include",
        ORDINARY_ENTRY,
        &[("ordinary.i", ORDINARY_CHILD)],
        "entry.asm",
        &changed,
        &changed,
        &[("ordinary.i", ORDINARY_CHILD)],
    );
}

#[test]
fn preparation_reuse_changed_child_live_rust_oracle() {
    assert_eq!(
        oracle(ORDINARY_ENTRY, &[("ordinary.i", CHANGED_ORDINARY_CHILD)]),
        [4, 5, 6, 8, 7]
    );
}

#[test]
#[ignore = "requires fresh FS-UAE changed static include acquisition"]
fn native_preparation_reuse_static_include_edit() {
    // A changed child is read with its fresh parent and changes the result.
    // Its size also changes, avoiding coarse stamp ambiguity.
    run(
        "preparation-reuse-static-include-edit",
        ORDINARY_ENTRY,
        &[("ordinary.i", ORDINARY_CHILD)],
        "ordinary.i",
        CHANGED_ORDINARY_CHILD,
        ORDINARY_ENTRY,
        &[("ordinary.i", CHANGED_ORDINARY_CHILD)],
    );
}

#[test]
#[ignore = "requires fresh FS-UAE changed include with definition spanning parent"]
fn native_preparation_reuse_spanning_include() {
    run(
        "preparation-reuse-spanning-include",
        SPANNING_ENTRY,
        &[("open.i", OPEN)],
        "open.i",
        CHANGED_OPEN,
        SPANNING_ENTRY,
        &[("open.i", CHANGED_OPEN)],
    );
}

const FALLBACK_ENTRY: &str = r#".module main
.cpu 68020
.use provider (VALUE) with (STEP=3)
.section data,kind=data
.byte VALUE
.endsection
.region ram,0,$ffff
.place data in ram
.output "build/module.bin",format=bin,sections=data
.endmodule
"#;
const FALLBACK_PROVIDER: &str =
    ".module provider\n.cpu 68020\n.include \"defaults.i\"\n.endmodule\n";
const DEFAULTS: &str = "BASE .const 7\n.pub\nVALUE .const BASE+STEP\n";
const SHADOW_DEFAULTS: &str = "BASE .const 21\n.pub\nVALUE .const BASE+STEP\n";

#[test]
fn preparation_reuse_fallback_shadow_live_rust_oracle() {
    let files = [
        ("library/provider.asm", FALLBACK_PROVIDER),
        ("defaults.i", DEFAULTS),
    ];
    let changed = FALLBACK_ENTRY.replace("STEP=3)", "STEP=5) ; force a late object miss");
    assert_eq!(oracle(FALLBACK_ENTRY, &files), [10]);
    assert_eq!(oracle(&changed, &files), [12]);
    let mut shadow = files.to_vec();
    shadow.push(("library/defaults.i", SHADOW_DEFAULTS));
    assert_eq!(oracle(&changed, &shadow), [26]);
}

#[test]
#[ignore = "requires fresh FS-UAE fallback include followed by a new directory-first shadow"]
fn native_preparation_reuse_fallback_shadow() {
    let files = [
        ("library/provider.asm", FALLBACK_PROVIDER),
        ("defaults.i", DEFAULTS),
    ];
    let changed = FALLBACK_ENTRY.replace("STEP=3)", "STEP=5) ; force a late object miss");
    run(
        "preparation-reuse-fallback-shadow",
        FALLBACK_ENTRY,
        &files,
        "entry.asm",
        &changed,
        &changed,
        &files,
    );
}

// Reuse the ordinary parity runner and its strict artifact transport. Every
// phase gets a freshly computed Rust oracle, a command status and a copied
// result. Delete the previous result before every later invocation so a stale
// successful file cannot satisfy the next phase's proof.
fn run(
    name: &'static str,
    entry: &str,
    files: &[(&str, &str)],
    changed_path: &str,
    changed_contents: &str,
    changed_entry: &str,
    changed_files: &[(&str, &str)],
) {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_INCREMENTAL_IMAGE")
        .map(|path| fs::read(path).expect("current preparation compact CLI image"))
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let (package_path, package) =
        crate::native_package_build::test_cpu_package("motorola68000", "m68020");
    let (common_path, common) = crate::native_package_build::test_common_package("motorola68000");
    let configuration_case = name == "preparation-reuse-configuration";
    let fallback_shadow = name == "preparation-reuse-fallback-shadow";
    let mut shadow_files = changed_files.to_vec();
    shadow_files.push(("library/defaults.i", SHADOW_DEFAULTS));
    let parameter_entry = changed_entry.replace("STEP=3)", "STEP=5) ; changed live parameter");
    let changed_definitions = DEFINITIONS.replace(".byte saved.value", ".byte saved.value,23");
    let include_files: Vec<_> = changed_files
        .iter()
        .map(|(path, contents)| {
            (
                *path,
                if *path == "library/definitions.i" {
                    changed_definitions.as_str()
                } else {
                    *contents
                },
            )
        })
        .collect();
    let mut phases = vec!["cold", "warm", "changed", "rewarm"];
    if configuration_case {
        phases.extend([
            "parameter",
            "parameter-warm",
            "include",
            "include-warm",
            "missing",
            "missing-warm",
            "corrupt",
            "corrupt-warm",
        ]);
    }
    let expected: Vec<_> = (0..phases.len())
        .map(|index| match index {
            0..=1 => oracle(entry, files),
            3 if fallback_shadow => oracle(changed_entry, &shadow_files),
            2..=3 => oracle(changed_entry, changed_files),
            4..=5 => oracle(&parameter_entry, changed_files),
            _ => oracle(&parameter_entry, &include_files),
        })
        .collect();
    let patcher = if configuration_case {
        wire::patcher(&root, &dir.0)
    } else {
        Vec::new()
    };
    let mut command = String::new();
    for (index, phase) in phases.iter().enumerate() {
        if index > 0 {
            command += &format!(
                "C:Delete Work:build/module.bin QUIET\nEcho $RC >Work:{phase}-delete.rc\n"
            );
        }
        if index == 2 {
            command += &format!(
                "C:Copy Work:changed-source.txt Work:{changed_path}\nEcho $RC >Work:edit.rc\n"
            );
        }
        if fallback_shadow && index == 3 {
            command += "C:Copy Work:shadow-defaults.txt Work:library/defaults.i\nEcho $RC >Work:shadow-edit.rc\n";
        }
        if configuration_case {
            command += match index {
                4 => "C:Copy Work:parameter-entry.txt Work:entry.asm\nEcho $RC >Work:parameter-edit.rc\n",
                6 => "C:Copy Work:changed-definitions.txt Work:library/definitions.i\nEcho $RC >Work:include-edit.rc\n",
                8 => "C:Delete Work:cache/provider-#?.ofi QUIET\nEcho $RC >Work:missing-metadata.rc\n",
                10 => "Work:patch-cfg.hunk\nEcho $RC >Work:corrupt-metadata.rc\nC:MakeDir Work:damaged-cache\nEcho $RC >Work:damaged-cache-mkdir.rc\nC:Copy Work:cache Work:damaged-cache ALL QUIET\nEcho $RC >Work:damaged-cache-copy.rc\n",
                _ => "",
            };
        }
        let executable = if index == 0 {
            ""
        } else {
            "Work:build/opforge "
        };
        let rebuild = if index == 0 { " --rebuild" } else { "" };
        command += &format!(
            "{executable}Work:entry.asm -M Work:library -P Work:cpu-support --incremental-dir Work:cache --capture-dir Work:scratch{rebuild} >Work:{phase}.txt *>Work:{phase}.progress\nEcho $RC >Work:{phase}.rc\nC:Copy Work:build/module.bin Work:{phase}.bin\nEcho $RC >Work:{phase}-copy.rc\n"
        );
        command += &format!(
            "C:MakeDir Work:{phase}-cache\nEcho $RC >Work:{phase}-cache-mkdir.rc\nC:Copy Work:cache Work:{phase}-cache ALL QUIET\nEcho $RC >Work:{phase}-cache-copy.rc\n"
        );
    }
    // Only the command's final line receives the runner's case redirection.
    // Collect diagnostics first so failed proofs retain every phase on unwind.
    // Status and output assertions above remain independent of these displays.
    command += "Echo \"preparation phase diagnostics\" >Work:phase-diagnostics.txt\n";
    for phase in &phases {
        command += &format!(
            "Echo \"{phase} diagnostics\" >>Work:phase-diagnostics.txt\nC:Type Work:{phase}.txt >>Work:phase-diagnostics.txt\nC:Type Work:{phase}.progress >>Work:phase-diagnostics.txt\n"
        );
    }
    command += "C:Type Work:phase-diagnostics.txt";
    let guest_files: Vec<_> = files
        .iter()
        .map(|(relative_path, contents)| OpforgeNativeCliGuestFile {
            relative_path,
            bytes: contents.as_bytes(),
        })
        .chain([
            OpforgeNativeCliGuestFile {
                relative_path: &package_path,
                bytes: &package,
            },
            OpforgeNativeCliGuestFile {
                relative_path: &common_path,
                bytes: &common,
            },
            OpforgeNativeCliGuestFile {
                relative_path: "entry.asm",
                bytes: entry.as_bytes(),
            },
            OpforgeNativeCliGuestFile {
                relative_path: "changed-source.txt",
                bytes: changed_contents.as_bytes(),
            },
            OpforgeNativeCliGuestFile {
                relative_path: "parameter-entry.txt",
                bytes: parameter_entry.as_bytes(),
            },
            OpforgeNativeCliGuestFile {
                relative_path: "changed-definitions.txt",
                bytes: changed_definitions.as_bytes(),
            },
            OpforgeNativeCliGuestFile {
                relative_path: "patch-cfg.hunk",
                bytes: &patcher,
            },
            OpforgeNativeCliGuestFile {
                relative_path: "shadow-defaults.txt",
                bytes: SHADOW_DEFAULTS.as_bytes(),
            },
            OpforgeNativeCliGuestFile {
                relative_path: "scratch/.keep",
                bytes: b"",
            },
            OpforgeNativeCliGuestFile {
                relative_path: "library/.keep",
                bytes: b"",
            },
        ])
        .collect();
    let bin_paths: Vec<_> = phases
        .iter()
        .map(|phase| format!("Work/{phase}.bin"))
        .collect();
    let mut rc_paths: Vec<_> = phases
        .iter()
        .flat_map(|phase| {
            [
                format!("Work/{phase}.rc"),
                format!("Work/{phase}-copy.rc"),
                format!("Work/{phase}-cache-mkdir.rc"),
                format!("Work/{phase}-cache-copy.rc"),
            ]
        })
        .chain(
            phases[1..]
                .iter()
                .map(|phase| format!("Work/{phase}-delete.rc")),
        )
        .chain(["Work/edit.rc".to_owned()])
        .collect();
    if configuration_case {
        rc_paths.extend(
            [
                "parameter-edit",
                "include-edit",
                "missing-metadata",
                "corrupt-metadata",
                "damaged-cache-mkdir",
                "damaged-cache-copy",
            ]
            .map(|name| format!("Work/{name}.rc")),
        );
    }
    if fallback_shadow {
        rc_paths.push("Work/shadow-edit.rc".to_owned());
    }
    let mut artifacts: Vec<_> = bin_paths
        .iter()
        .zip(&expected)
        .map(|(path, bytes)| OpforgeNativeCliExpectedArtifact {
            relative_path: path,
            rust_oracle: bytes,
        })
        .collect();
    artifacts.extend(
        rc_paths
            .iter()
            .map(|path| OpforgeNativeCliExpectedArtifact {
                relative_path: path,
                rust_oracle: b"0\n",
            }),
    );
    let case = OpforgeNativeCliParityCase {
        name,
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(entry.as_bytes()),
        command_template: Some(&command),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &guest_files,
        proof: OpforgeNativeCliProof::ExactArtifacts(&artifacts),
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh preparation reuse CLI completion");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required")
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].protocol_completed && runs[0].success);
    assert_eq!(runs[0].exit_code, Some(0));
    assert!(
        runs[0]
            .captured_artifacts
            .keys()
            .all(|path| path.extension().is_none_or(|extension| extension != "bcp")),
        "module configuration is the sole persisted preparation path"
    );
    if let Some(destination) = std::env::var_os("OPFORGE_PREPARATION_REUSE_DIAGNOSTICS") {
        let destination = PathBuf::from(destination);
        assert!(
            destination.is_absolute(),
            "diagnostics path must be absolute"
        );
        fs::create_dir_all(&destination).unwrap();
        let destination = destination.canonicalize().unwrap();
        assert!(
            !destination.starts_with(root.canonicalize().unwrap().join("target")),
            "diagnostics must survive outside target"
        );
        let destination = destination.join(name);
        for (path, bytes) in &runs[0].captured_artifacts {
            let path = destination.join(path);
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, bytes).unwrap();
        }
    }
    if fallback_shadow {
        for (phase, expected) in [("warm", (1, 0)), ("changed", (0, 1)), ("rewarm", (0, 1))] {
            let path = PathBuf::from(format!("Work/{phase}.txt"));
            let log = std::str::from_utf8(runs[0].captured_artifacts.get(&path).unwrap()).unwrap();
            assert_eq!(
                super::native_incremental::counters(log),
                expected,
                "fallback shadow phase {phase}: {log}"
            );
        }
    }
    if name == "preparation-reuse-configuration" {
        wire::verify(&runs[0].captured_artifacts);
        for (index, phase) in phases.iter().enumerate().skip(1) {
            let path = PathBuf::from(format!("Work/{phase}.txt"));
            let log = std::str::from_utf8(runs[0].captured_artifacts.get(&path).unwrap()).unwrap();
            let (reused, rebuilt) = super::native_incremental::counters(log);
            let expected = if [4, 6, 8, 10].contains(&index) {
                (0, 1)
            } else {
                (1, 0)
            };
            assert_eq!((reused, rebuilt), expected, "provider phase {phase}: {log}");
        }
    }
}
