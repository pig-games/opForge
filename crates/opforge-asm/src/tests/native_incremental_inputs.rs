//! Per-module reuse preserves source freshness across includes, assets and configuration.
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};

const INPUT_LEAF: &str = ".module leaf\n.cpu 68020\n.pub\n.include \"flag.i\"\n.section data,kind=data\npayload .block\n.long $12345678\n.bend\n.endsection\n.endmodule\n";

fn input_root() -> String {
    ROOT.replace(
        ".byte middle.VALUE,independent.VALUE",
        ".byte middle.VALUE,independent.VALUE\n.incbin \"payload.bin\"",
    )
}
const FLAG: &str = "FLAG .const 6\n";
const CHANGED_FLAG: &str = "FLAG .const 9 ; changed include extent\n";
const SHADOW_FLAG: &str = "FLAG .const 12 ; newly nearer include\n";
const OTHER_FLAG: &str = "FLAG .const 17 ; alternate include root\n";
const PAYLOAD: &[u8] = &[0x12, 0x34, 0x56, 0x78];
const CHANGED_PAYLOAD: &[u8] = &[0x90, 0xab, 0xcd, 0xef, 0x42, 0x65];

fn input_oracle(flag: &str, payload: &[u8], shadow: bool) -> Vec<u8> {
    let dir = scratch();
    for directory in ["library", "includes"] {
        fs::create_dir_all(dir.0.join(directory)).unwrap();
    }
    for (path, bytes) in [
        ("library/middle.asm", MIDDLE.as_bytes()),
        ("library/independent.asm", INDEPENDENT.as_bytes()),
        ("library/leaf.asm", INPUT_LEAF.as_bytes()),
        ("payload.bin", payload),
        ("includes/flag.i", flag.as_bytes()),
    ] {
        fs::write(dir.0.join(path), bytes).unwrap();
    }
    if shadow {
        fs::write(dir.0.join("library/flag.i"), SHADOW_FLAG).unwrap();
    }
    // The source assembly oracle uses the same ordered include root, without
    // consuming any native cache or persisted preparation records.
    let output = dir.0.join("out.bin");
    fs::write(dir.0.join("entry.asm"), input_root()).unwrap();
    let cli = Cli::parse_from([
        "opForge".to_owned(),
        dir.0.join("entry.asm").to_string_lossy().into_owned(),
        "--bin".to_owned(),
        output.to_string_lossy().into_owned(),
        "-M".to_owned(),
        dir.0.join("library").to_string_lossy().into_owned(),
        "-I".to_owned(),
        dir.0.join("includes").to_string_lossy().into_owned(),
    ]);
    let mut config = validate_cli(&cli).expect("live input oracle CLI");
    config.out_dir = Some(dir.0.to_path_buf());
    run_with_validated_cli_with_context(&cli, &config).expect("live input oracle");
    fs::read(output).unwrap()
}

#[test]
fn input_oracles_change_with_includes_and_assets() {
    let original = input_oracle(FLAG, PAYLOAD, false);
    let include = input_oracle(CHANGED_FLAG, PAYLOAD, false);
    let binary = input_oracle(CHANGED_FLAG, CHANGED_PAYLOAD, false);
    let shadow = input_oracle(CHANGED_FLAG, CHANGED_PAYLOAD, true);
    assert_ne!(original, include);
    assert_ne!(include, binary);
    assert_ne!(binary, shadow);
}

#[test]
#[ignore = "requires fresh FS-UAE input/invalidation completion"]
fn native_incremental_inputs_and_interrupted_publication() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_INCREMENTAL_IMAGE")
        .map(|path| fs::read(path).expect("current incremental compact CLI image"))
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let entry = input_root();
    let original = input_oracle(FLAG, PAYLOAD, false);
    let include = input_oracle(CHANGED_FLAG, PAYLOAD, false);
    let binary = input_oracle(CHANGED_FLAG, CHANGED_PAYLOAD, false);
    let shadow = input_oracle(CHANGED_FLAG, CHANGED_PAYLOAD, true);
    let search = input_oracle(OTHER_FLAG, CHANGED_PAYLOAD, false);
    let invoke_roots = |phase: &str, roots: &str| {
        format!("Work:build/opforge Work:entry.asm -M Work:library {roots} --incremental-dir Work:cache --capture-dir Work:scratch >Work:{phase}.txt *>Work:{phase}.progress\nEcho $RC >Work:{phase}.rc\nC:Copy Work:build/module.bin Work:{phase}.bin\n")
    };
    let invoke =
        |phase: &str, _extra: &str| invoke_roots(phase, "-I Work:includes -I Work:alternate");
    let mut command = String::from("Work:entry.asm -M Work:library -I Work:includes -I Work:alternate --incremental-dir Work:cache --capture-dir Work:scratch --rebuild >Work:cold.txt *>Work:cold.progress\nEcho $RC >Work:cold.rc\nC:Copy Work:build/module.bin Work:cold.bin\n");
    command += &invoke("warm", "");
    command += "C:Copy Work:changed-flag.txt Work:includes/flag.i\n";
    command += &invoke("include", "");
    command += "C:Copy Work:changed-payload.bin Work:payload.bin\n";
    command += &invoke("binary", "");
    command += &invoke_roots("search", "-I Work:alternate -I Work:includes");
    command += &invoke("base-again", "");
    command += "C:Copy Work:shadow-flag.txt Work:library/flag.i\n";
    command += &invoke("shadow", "");
    command += "C:Delete Work:payload.bin\nWork:build/opforge Work:entry.asm -M Work:library -I Work:includes -I Work:alternate --incremental-dir Work:cache --capture-dir Work:scratch >Work:deleted.txt\nEcho $RC >Work:deleted.rc\nC:Copy Work:changed-payload.bin Work:payload.bin\n";
    command += &invoke("restored", "");
    // Missing module metadata rebuilds its dependent closure while preserving
    // the independent cached module.
    command += "C:Delete Work:cache/leaf-#?.ofi QUIET\n";
    command += &invoke("torn-module", "");
    command += "C:Copy Work:unreachable.txt Work:library/zz_unreachable.asm\n";
    command += &invoke("candidate", "");
    // The direct, definition-directory winner is now eligible for a saved plan.
    // Change only that include, leaving the candidate module set untouched.
    command += "C:Copy Work:changed-flag.txt Work:library/flag.i\n";
    command += &invoke("direct-include", "");
    command += "C:Delete Work:library/leaf.asm\nWork:build/opforge Work:entry.asm -M Work:library -I Work:includes -I Work:alternate --incremental-dir Work:cache --capture-dir Work:scratch >Work:deleted-module.txt\nEcho $RC >Work:deleted-module.rc\nC:Type Work:torn-module.txt";
    let files = [
        ("scratch/.keep", &b""[..]),
        ("entry.asm", entry.as_bytes()),
        ("library/independent.asm", INDEPENDENT.as_bytes()),
        ("library/middle.asm", MIDDLE.as_bytes()),
        ("library/leaf.asm", INPUT_LEAF.as_bytes()),
        ("payload.bin", PAYLOAD),
        ("includes/flag.i", FLAG.as_bytes()),
        ("alternate/flag.i", OTHER_FLAG.as_bytes()),
        (
            "unreachable.txt",
            &b".module unused\n.cpu 68020\n.pub\nVALUE .const 0\n.endmodule\n"[..],
        ),
        ("changed-flag.txt", CHANGED_FLAG.as_bytes()),
        ("shadow-flag.txt", SHADOW_FLAG.as_bytes()),
        ("changed-payload.bin", CHANGED_PAYLOAD),
    ]
    .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
        relative_path,
        bytes,
    });
    let outputs = [
        ("cold", &original),
        ("warm", &original),
        ("include", &include),
        ("binary", &binary),
        ("search", &search),
        ("base-again", &binary),
        ("shadow", &shadow),
        ("restored", &shadow),
        ("torn-module", &shadow),
        ("candidate", &shadow),
        ("direct-include", &binary),
    ];
    let names: Vec<_> = outputs
        .iter()
        .map(|(phase, _)| format!("Work/{phase}.bin"))
        .collect();
    let rc_names: Vec<_> = outputs
        .iter()
        .map(|(phase, _)| format!("Work/{phase}.rc"))
        .collect();
    let mut artifacts: Vec<_> = outputs
        .iter()
        .zip(&names)
        .map(|((_, bytes), name)| OpforgeNativeCliExpectedArtifact {
            relative_path: name,
            rust_oracle: bytes,
        })
        .collect();
    artifacts.extend(
        rc_names
            .iter()
            .map(|name| OpforgeNativeCliExpectedArtifact {
                relative_path: name,
                rust_oracle: b"0\n",
            }),
    );
    artifacts.extend([
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/deleted.rc",
            rust_oracle: b"20\n",
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/deleted-module.rc",
            rust_oracle: b"20\n",
        },
    ]);
    let case = OpforgeNativeCliParityCase {
        name: "incremental-inputs-and-interrupted-publication",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(entry.as_bytes()),
        command_template: Some(&command),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifacts(&artifacts),
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh incremental native completion");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required")
    };
    assert_eq!(runs.len(), 1);
    let run = &runs[0];
    assert!(run.protocol_completed && run.success);
    assert_eq!(run.exit_code, Some(0));
    let artifact = |name: &str| {
        run.captured_artifacts
            .get(Path::new(name))
            .unwrap_or_else(|| panic!("missing {name}"))
    };
    let expected_counts = [
        ("cold", (0, 3)),
        ("warm", (3, 0)),
        ("include", (1, 2)),
        ("binary", (3, 0)),
        ("search", (0, 3)),
        ("base-again", (0, 3)),
        ("shadow", (1, 2)),
        ("restored", (3, 0)),
        ("torn-module", (1, 2)),
        ("candidate", (3, 0)),
        ("direct-include", (1, 2)),
    ];
    let observed_counts: Vec<_> = expected_counts
        .iter()
        .map(|(phase, _)| {
            let text = std::str::from_utf8(artifact(&format!("Work/{phase}.txt"))).unwrap();
            (*phase, counters(text))
        })
        .collect();
    eprintln!("INCREMENTAL_INPUT_COUNTS {observed_counts:?}");
    // The include's changed resolution rebuilds its dependency closure. An
    // unrelated discovered module has no input or persisted-origin authority
    // over these cached modules, so it must not force a global rebuild.
    for ((phase, expected), (_, observed)) in expected_counts.into_iter().zip(observed_counts) {
        let text = std::str::from_utf8(artifact(&format!("Work/{phase}.txt"))).unwrap();
        assert_eq!(observed, expected, "{phase}: {text}");
    }
}

fn configuration_root(step: u8) -> String {
    ROOT.replace(
        ".use middle\n",
        &format!(".use middle with (STEP={step})\n"),
    )
}

fn configuration_oracle(step: u8) -> Vec<u8> {
    let dir = scratch();
    fs::create_dir_all(dir.0.join("library")).unwrap();
    fs::write(
        dir.0.join("library/middle.asm"),
        MIDDLE.replace("leaf.FLAG+1", "leaf.FLAG+STEP"),
    )
    .unwrap();
    fs::write(dir.0.join("library/leaf.asm"), LEAF).unwrap();
    fs::write(dir.0.join("library/independent.asm"), INDEPENDENT).unwrap();
    oracle_with_module_roots(&dir.0, &configuration_root(step), &["library"])
        .expect("live typed-configuration oracle")
}

#[test]
fn configuration_oracle_observes_incoming_values() {
    assert_ne!(configuration_oracle(1), configuration_oracle(10));
}

#[test]
#[ignore = "requires fresh FS-UAE conservative typed-configuration fallback"]
fn native_incremental_configuration_fallback() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_INCREMENTAL_IMAGE")
        .map(|path| fs::read(path).expect("current incremental compact CLI image"))
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let first = configuration_oracle(1);
    let changed = configuration_oracle(10);
    let entry = configuration_root(1);
    let changed_entry = configuration_root(10);
    let middle = MIDDLE.replace("leaf.FLAG+1", "leaf.FLAG+STEP");
    let command = "Work:entry.asm -M Work:library --incremental-dir Work:cache --capture-dir Work:scratch --rebuild >Work:cold.txt\nEcho $RC >Work:cold.rc\nC:Copy Work:build/module.bin Work:cold.bin\nWork:build/opforge Work:entry.asm -M Work:library --incremental-dir Work:cache --capture-dir Work:scratch >Work:warm.txt *>Work:warm.progress\nEcho $RC >Work:warm.rc\nC:Copy Work:build/module.bin Work:warm.bin\nC:Copy Work:changed-entry.txt Work:entry.asm\nWork:build/opforge Work:entry.asm -M Work:library --incremental-dir Work:cache --capture-dir Work:scratch >Work:changed.txt\nEcho $RC >Work:changed.rc\nC:Copy Work:build/module.bin Work:changed.bin\nC:Type Work:changed.txt";
    let files = [
        ("scratch/.keep", &b""[..]),
        ("entry.asm", entry.as_bytes()),
        ("changed-entry.txt", changed_entry.as_bytes()),
        ("library/middle.asm", middle.as_bytes()),
        ("library/leaf.asm", LEAF.as_bytes()),
        ("library/independent.asm", INDEPENDENT.as_bytes()),
    ]
    .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
        relative_path,
        bytes,
    });
    let artifacts = [
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/cold.bin",
            rust_oracle: &first,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/warm.bin",
            rust_oracle: &first,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/changed.bin",
            rust_oracle: &changed,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/cold.rc",
            rust_oracle: b"0\n",
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/warm.rc",
            rust_oracle: b"0\n",
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/changed.rc",
            rust_oracle: b"0\n",
        },
    ];
    let case = OpforgeNativeCliParityCase {
        name: "incremental-typed-configuration-fallback",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(entry.as_bytes()),
        command_template: Some(command),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifacts(&artifacts),
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh configuration fallback native completion");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required")
    };
    assert_eq!(runs.len(), 1);
    let run = &runs[0];
    assert!(run.protocol_completed && run.success);
    assert_eq!(run.exit_code, Some(0));
    let text = |path: &str| {
        std::str::from_utf8(run.captured_artifacts.get(Path::new(path)).unwrap()).unwrap()
    };
    assert_eq!(counters(text("Work/cold.txt")), (0, 3));
    assert_eq!(counters(text("Work/warm.txt")), (3, 0));
    assert_eq!(counters(text("Work/changed.txt")), (0, 3));
    let warm = text("Work/warm.progress");
    assert!(warm
        .lines()
        .any(|row| row.trim() == "Preparing Work:entry.asm"));
    assert!(!warm.lines().any(|row| row.trim() == "Processing main"));
}
