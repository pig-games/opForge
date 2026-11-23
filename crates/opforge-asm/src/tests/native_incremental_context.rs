//! Explicit module inputs retain exact identity; per-module metadata fails closed.
use super::*;

fn mutable_configuration_root(value: u8) -> String {
    ROOT.replace(
        ".use middle\n",
        &format!(
            "Info .struct\nvalue .byte ?\n.endstruct\nbias .var 1\nbias .set {value} ; mutable configuration snapshot\n.use middle with (STEP=Info{{value:bias}})\n"
        ),
    )
}

fn mutable_configuration_oracle(value: u8) -> Vec<u8> {
    mutable_configuration_oracle_for(&mutable_configuration_root(value))
}

fn mutable_configuration_oracle_for(entry: &str) -> Vec<u8> {
    let dir = scratch();
    fs::create_dir_all(dir.0.join("library")).unwrap();
    fs::write(
        dir.0.join("library/middle.asm"),
        MIDDLE.replace("leaf.FLAG+1", "leaf.FLAG+STEP.value"),
    )
    .unwrap();
    fs::write(dir.0.join("library/leaf.asm"), LEAF).unwrap();
    fs::write(dir.0.join("library/independent.asm"), INDEPENDENT).unwrap();
    oracle_with_module_roots(&dir.0, entry, &["library"])
        .expect("live mutable typed-configuration oracle")
}

#[test]
fn explicit_inputs_mutable_configuration_live_rust_oracle() {
    let original = mutable_configuration_oracle(2);
    let changed = mutable_configuration_oracle(9);
    assert!(!original.is_empty());
    assert_ne!(original, changed);
    assert_eq!(
        mutable_configuration_oracle_for(&mutable_configuration_root(9).replace("Info", "Data")),
        changed,
        "Rust permits a nominal type named Data beside the data section"
    );
    assert_eq!(
        mutable_configuration_oracle_for(&mutable_configuration_root(9).replace("Info", "Node")),
        changed,
        "equal-length nominal rename without a section-name collision"
    );
}

#[test]
#[ignore = "requires fresh FS-UAE exact mutable typed-configuration cache identity"]
fn native_incremental_context_mutable_typed_configuration() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_INCREMENTAL_IMAGE")
        .map(|path| fs::read(path).expect("current incremental compact CLI image"))
        .unwrap_or_else(|| build_image(&root, &dir.0));
    // A supplied bootstrap may use external packages. Exercise the same input
    // contract independently of how that executable stores its default target.
    let (package_path, package) =
        crate::native_package_build::test_cpu_package("motorola68000", "m68020");
    let (common_path, common) = crate::native_package_build::test_common_package("motorola68000");
    let entry = mutable_configuration_root(2);
    let changed_entry = mutable_configuration_root(9);
    // The nominal rename also shares spelling with the concrete data section.
    // Section names must not consume or overwrite expression-symbol identity.
    let renamed_entry = changed_entry.replace("Info", "Data");
    assert_eq!(
        mutable_configuration_oracle_for(&renamed_entry),
        mutable_configuration_oracle(9)
    );
    let middle = MIDDLE.replace("leaf.FLAG+1", "leaf.FLAG+STEP.value");
    let original = mutable_configuration_oracle(2);
    let changed = mutable_configuration_oracle(9);
    let invoke = |phase: &str, rebuild: &str| {
        format!("C:Delete Work:build/module.bin Work:build/module.hunk QUIET\nWork:build/opforge Work:entry.asm -M Work:library -P Work:cpu-support --incremental-dir Work:cache --capture-dir Work:scratch {rebuild} >Work:{phase}.txt *>Work:{phase}.progress\nEcho $RC >Work:{phase}.rc\nC:Copy Work:build/module.bin Work:{phase}.bin\n")
    };
    // The first command is an argument tail for the runner's executable. Later
    // commands explicitly invoke it. Keep every compile's status and output.
    let mut command = String::from("Work:entry.asm -M Work:library -P Work:cpu-support --incremental-dir Work:cache --capture-dir Work:scratch --rebuild >Work:cold.txt *>Work:cold.progress\nEcho $RC >Work:cold.rc\nC:Copy Work:build/module.bin Work:cold.bin\n");
    command += &invoke("warm", "");
    // Guest copies can retain identical timestamps from staged input files.
    // Give equal-length edits distinct stamps so timestamp-only freshness can
    // distinguish them while the nominal-identity regression stays unchanged.
    command += "C:Copy Work:changed-entry.txt Work:entry.asm\nEcho $RC >Work:change.rc\nC:SetDate Work:entry.asm 1-Jan-2000 00:00:01\nEcho $RC >Work:change-date.rc\n";
    command += &invoke("changed", "");
    command += &invoke("changed-warm", "");
    // The same-length nominal spelling occupies the same lexical identity slots
    // and carries equal values. Exact inputs must still distinguish its meaning.
    command += "C:Copy Work:renamed-entry.txt Work:entry.asm\nEcho $RC >Work:rename.rc\nC:SetDate Work:entry.asm 1-Jan-2000 00:00:02\nEcho $RC >Work:rename-date.rc\n";
    command += &invoke("renamed", "");
    command += &invoke("renamed-warm", "");
    command += "C:Type Work:renamed-warm.txt";
    let files = [
        (package_path.as_str(), package.as_slice()),
        (common_path.as_str(), common.as_slice()),
        ("scratch/.keep", &b""[..]),
        ("entry.asm", entry.as_bytes()),
        ("changed-entry.txt", changed_entry.as_bytes()),
        ("renamed-entry.txt", renamed_entry.as_bytes()),
        ("library/middle.asm", middle.as_bytes()),
        ("library/leaf.asm", LEAF.as_bytes()),
        ("library/independent.asm", INDEPENDENT.as_bytes()),
    ]
    .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
        relative_path,
        bytes,
    });
    let phases = [
        ("cold", &original, (0, 3)),
        ("warm", &original, (3, 0)),
        ("changed", &changed, (0, 3)),
        ("changed-warm", &changed, (3, 0)),
        ("renamed", &changed, (0, 3)),
        ("renamed-warm", &changed, (3, 0)),
    ];
    let bin_paths: Vec<_> = phases
        .iter()
        .map(|(phase, _, _)| format!("Work/{phase}.bin"))
        .collect();
    let rc_paths: Vec<_> = phases
        .iter()
        .map(|(phase, _, _)| format!("Work/{phase}.rc"))
        .collect();
    let mut artifacts: Vec<_> = phases
        .iter()
        .zip(&bin_paths)
        .map(|((_, bytes, _), path)| OpforgeNativeCliExpectedArtifact {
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
    for path in [
        "Work/change.rc",
        "Work/rename.rc",
        "Work/change-date.rc",
        "Work/rename-date.rc",
    ] {
        artifacts.push(OpforgeNativeCliExpectedArtifact {
            relative_path: path,
            rust_oracle: b"0\n",
        });
    }
    let case = OpforgeNativeCliParityCase {
        name: "incremental-context-mutable-typed-configuration",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(entry.as_bytes()),
        command_template: Some(&command),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifacts(&artifacts),
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh mutable context native completion");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required")
    };
    assert_eq!(runs.len(), 1);
    let run = &runs[0];
    assert!(run.protocol_completed && run.success);
    assert_eq!(run.exit_code, Some(0));
    for (phase, _, expected) in phases {
        let path = format!("Work/{phase}.txt");
        let log =
            std::str::from_utf8(run.captured_artifacts.get(Path::new(&path)).unwrap()).unwrap();
        assert_eq!(counters(log), expected, "{phase}: {log}");
    }
}

#[test]
#[ignore = "requires fresh FS-UAE per-module metadata loss, damage and replacement recovery"]
fn native_incremental_metadata_missing_torn_old_replaced() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_INCREMENTAL_IMAGE")
        .map(|path| fs::read(path).expect("current incremental compact CLI image"))
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let expected = oracle(LEAF);
    let first_roots = "-I Work:first -I Work:second";
    let second_roots = "-I Work:second -I Work:first";
    let invoke = |phase: &str, roots: &str| {
        format!("Work:build/opforge Work:entry.asm -M Work:library {roots} --incremental-dir Work:cache --capture-dir Work:scratch >Work:{phase}.txt *>Work:{phase}.progress\nEcho $RC >Work:{phase}.rc\nC:Copy Work:build/module.bin Work:{phase}.bin\n")
    };
    let corrupt = |source: &str, phase: &str| {
        format!("C:List Work:cache/leaf-#?.ofi FILES LFORMAT \"C:Copy Work:{source} Work:cache/%N\" >Work:damage-marker\nC:Execute Work:damage-marker\nEcho $RC >Work:{phase}-metadata.rc\n")
    };
    let mut command = format!("Work:entry.asm -M Work:library {first_roots} --incremental-dir Work:cache --capture-dir Work:scratch --rebuild >Work:cold.txt *>Work:cold.progress\nEcho $RC >Work:cold.rc\nC:Copy Work:build/module.bin Work:cold.bin\nC:MakeDir Work:cold-cache\nC:Copy Work:cache/#?.ofi Work:cold-cache QUIET\nEcho $RC >Work:snapshot.rc\n");
    command += &invoke("warm", first_roots);
    command += "C:Delete Work:cache/leaf-#?.ofi QUIET\nEcho $RC >Work:missing-metadata.rc\n";
    command += &invoke("missing", first_roots);
    command += &invoke("missing-warm", first_roots);
    command += &corrupt("torn.bin", "torn");
    command += &invoke("torn", first_roots);
    command += &invoke("torn-warm", first_roots);
    command += &corrupt("old.bin", "old");
    command += &invoke("old", first_roots);
    command += &invoke("old-warm", first_roots);
    // The exact key includes ordered roots even when source bytes and output agree.
    command += &invoke("ordered", second_roots);
    command += &invoke("ordered-warm", second_roots);
    // Replacing valid metadata with an older exact key must miss per record.
    command +=
        "C:Copy Work:cold-cache/#?.ofi Work:cache QUIET\nEcho $RC >Work:replace-metadata.rc\n";
    command += &invoke("replaced", second_roots);
    command += &invoke("replaced-warm", second_roots);
    command += "C:Type Work:replaced-warm.txt";
    let mut old = [0u8; 48];
    old[..4].copy_from_slice(b"OIC1");
    let files = [
        ("scratch/.keep", &b""[..]),
        ("first/.keep", &b""[..]),
        ("second/.keep", &b""[..]),
        ("entry.asm", ROOT.as_bytes()),
        ("library/middle.asm", MIDDLE.as_bytes()),
        ("library/leaf.asm", LEAF.as_bytes()),
        ("library/independent.asm", INDEPENDENT.as_bytes()),
        ("torn.bin", &b"OIC2"[..]),
        ("old.bin", &old[..]),
    ]
    .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
        relative_path,
        bytes,
    });
    let phases = [
        ("cold", (0, 3)),
        ("warm", (3, 0)),
        ("missing", (1, 2)),
        ("missing-warm", (3, 0)),
        ("torn", (1, 2)),
        ("torn-warm", (3, 0)),
        ("old", (1, 2)),
        ("old-warm", (3, 0)),
        ("ordered", (0, 3)),
        ("ordered-warm", (3, 0)),
        ("replaced", (0, 3)),
        ("replaced-warm", (3, 0)),
    ];
    let bins: Vec<_> = phases
        .iter()
        .map(|(phase, _)| format!("Work/{phase}.bin"))
        .collect();
    let rcs: Vec<_> = phases
        .iter()
        .map(|(phase, _)| format!("Work/{phase}.rc"))
        .collect();
    let mut artifacts: Vec<_> = bins
        .iter()
        .map(|path| OpforgeNativeCliExpectedArtifact {
            relative_path: path,
            rust_oracle: &expected,
        })
        .collect();
    artifacts.extend(rcs.iter().map(|path| OpforgeNativeCliExpectedArtifact {
        relative_path: path,
        rust_oracle: b"0\n",
    }));
    for path in [
        "Work/snapshot.rc",
        "Work/missing-metadata.rc",
        "Work/torn-metadata.rc",
        "Work/old-metadata.rc",
        "Work/replace-metadata.rc",
    ] {
        artifacts.push(OpforgeNativeCliExpectedArtifact {
            relative_path: path,
            rust_oracle: b"0\n",
        });
    }
    let case = OpforgeNativeCliParityCase {
        name: "incremental-metadata-missing-torn-old-replaced",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(ROOT.as_bytes()),
        command_template: Some(&command),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifacts(&artifacts),
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh per-module metadata recovery completion");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required")
    };
    assert_eq!(runs.len(), 1);
    let run = &runs[0];
    assert!(run.protocol_completed && run.success);
    assert_eq!(run.exit_code, Some(0));
    for (phase, expected) in phases {
        let path = format!("Work/{phase}.txt");
        let log =
            std::str::from_utf8(run.captured_artifacts.get(Path::new(&path)).unwrap()).unwrap();
        assert_eq!(counters(log), expected, "{phase}: {log}");
    }
    assert!(
        run.captured_artifacts.keys().all(|path| path
            .extension()
            .is_none_or(|ext| ext != "ofx" && ext != "tmp")),
        "no shared context journal or unfinished metadata is emitted"
    );
}
