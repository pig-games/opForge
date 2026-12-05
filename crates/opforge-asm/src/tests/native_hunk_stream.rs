//! Bounded native Hunk generator: assembly and separately opt-in native proof.
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};

struct Scratch(PathBuf);
impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn scratch() -> Scratch {
    let path = std::env::temp_dir().join(format!(
        "opforge-hunk-stream-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    fs::create_dir_all(&path).unwrap();
    Scratch(path)
}

fn live_oracle(dir: &Path) -> Vec<u8> {
    let path = dir.join("oracle.asm");
    fs::write(&path, oracle_source()).unwrap();
    let cli = Cli::parse_from(["opForge".into(), path.to_string_lossy().into_owned()]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.to_owned());
    run_with_validated_cli_with_context(&cli, &config).unwrap();
    fs::read(dir.join("out.hunk")).unwrap()
}

const HUNK_SERVICES_SOURCE: &str = "native/motorola68000/libraries/hunk.asm";
const HUNK_SERVICES_DEFINE: &str = "OPFORGE_BUILD_HUNK_LIBRARY";
const HUNK_SERVICES_CALLER: &str =
    include_str!("../../tests/fixtures/native_hunk_archive_caller.asm");

fn build_hunk_services(dir: &Path) -> (Vec<u8>, Vec<u8>) {
    let workspace = workspace_root();
    let sources = workspace.join("native/motorola68000/amigaos");
    let root = workspace.join(HUNK_SERVICES_SOURCE);
    let cli = Cli::parse_from([
        "opforge",
        root.to_str().unwrap(),
        "-M",
        sources.to_str().unwrap(),
        "-I",
        sources.to_str().unwrap(),
        "-D",
        HUNK_SERVICES_DEFINE,
    ]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.to_path_buf());
    run_with_validated_cli_with_context(&cli, &config).unwrap();

    let caller = dir.join("caller.asm");
    fs::write(&caller, HUNK_SERVICES_CALLER).unwrap();
    let cli = Cli::parse_from(["opforge", caller.to_str().unwrap()]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.to_path_buf());
    run_with_validated_cli_with_context(&cli, &config).unwrap();
    (
        fs::read(dir.join("build/opforge-hunk.lib")).unwrap(),
        fs::read(dir.join("caller.hunk")).unwrap(),
    )
}

#[test]
fn native_hunk_services_archive_selects_stream_and_dependencies() {
    let dir = scratch();
    let (library, caller) = build_hunk_services(&dir.0);
    assert_eq!(&library[..4], &0x3fau32.to_be_bytes()); // HUNK_LIB
    assert_eq!(&caller[..4], &0x3f3u32.to_be_bytes()); // HUNK_HEADER
                                                       // Caller entry/data/BSS and the stream code, validator code and stream data.
                                                       // The linker, archive reader and heap code remain unselected.
    assert_eq!(&caller[8..12], &6u32.to_be_bytes());
}

#[test]
#[ignore = "requires configured FS-UAE and a current Native executable"]
fn native_hunk_services_archive_produces_rust_bytes_fs_uae() {
    use crate::fs_uae_smoke::{
        run_prebuilt_compact_cli_case_from_env, FsUaeSmokeOutcome, OpforgeNativeCliGuestFile,
        OpforgeNativeCliPackageMode, OpforgeNativeCliParityCase, OpforgeNativeCliProof,
    };
    let dir = scratch();
    let workspace = workspace_root();
    let (reference, _) = build_hunk_services(&dir.0);
    let base = workspace.join("native/motorola68000/amigaos");
    let mut sources = vec![(
        "library.asm".to_string(),
        fs::read(workspace.join(HUNK_SERVICES_SOURCE)).unwrap(),
    )];
    for name in [
        "assembler/output/hunk_archive.asm",
        "assembler/output/hunk_image.asm",
        "assembler/output/hunk_link.asm",
        "assembler/output/hunk_stream.asm",
        "assembler/output/stream_provider.asm",
        "assembler/output/hunk_debug.asm",
        "assembler/output/ordinal_sort.asm",
        "debug/capture_lifetime.i",
        "debug/capture_telemetry.i",
        "debug/capture_telemetry_noop.i",
        "debug/hotspot_telemetry.i",
        "debug/hotspot_telemetry_noop.i",
        "debug/memory_telemetry.i",
        "debug/memory_telemetry_noop.i",
        "platform/libraries/exec.asm",
        "platform/memory.asm",
    ] {
        sources.push((format!("src/{name}"), fs::read(base.join(name)).unwrap()));
    }
    sources.extend(crate::native_package_build::test_family_packages(&[
        "motorola68000",
    ]));
    let files = sources
        .iter()
        .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
            relative_path,
            bytes,
        })
        .collect::<Vec<_>>();
    let image =
        fs::read(std::env::var_os("OPFORGE_HUNK_IMAGE").expect("current Native executable"))
            .unwrap();
    for (name, mode) in [
        ("hunk-services-default", ""),
        ("hunk-services-reference", " --reference-modules"),
    ] {
        let command = format!(
            "Work:library.asm -M Work:src -I Work:src -P Work:cpu-support -D {HUNK_SERVICES_DEFINE} --quiet{mode}"
        );
        let case = OpforgeNativeCliParityCase {
            name,
            cpu_override: "68020",
            extra_assembly_defines: &[],
            source_override: Some(b""),
            command_template: Some(&command),
            package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
            extra_guest_files: &files,
            proof: OpforgeNativeCliProof::ExactArtifact {
                relative_path: "Work/build/opforge-hunk.lib",
                rust_oracle: &reference,
            },
        };
        let FsUaeSmokeOutcome::Completed { runs } =
            run_prebuilt_compact_cli_case_from_env(&workspace, &case, &image).unwrap()
        else {
            panic!("{name} must complete a fresh Native archive build");
        };
        assert_eq!(runs.len(), 1);
        assert!(runs[0].protocol_completed && runs[0].exit_code == Some(0) && runs[0].success);
    }
}

#[test]
#[ignore = "requires configured FS-UAE and a current Native executable"]
fn native_hunk_services_archive_links_and_runs_fs_uae() {
    use crate::fs_uae_smoke::{
        run_prebuilt_compact_cli_case_from_env, FsUaeSmokeOutcome,
        OpforgeNativeCliExpectedArtifact, OpforgeNativeCliGuestFile, OpforgeNativeCliPackageMode,
        OpforgeNativeCliParityCase, OpforgeNativeCliProof,
    };
    let dir = scratch();
    let workspace = workspace_root();
    let (library, caller) = build_hunk_services(&dir.0);
    let packages = crate::native_package_build::test_family_packages(&["motorola68000"]);
    let mut files = vec![
        OpforgeNativeCliGuestFile {
            relative_path: "caller.asm",
            bytes: HUNK_SERVICES_CALLER.as_bytes(),
        },
        OpforgeNativeCliGuestFile {
            relative_path: "build/opforge-hunk.lib",
            bytes: &library,
        },
    ];
    files.extend(
        packages
            .iter()
            .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
                relative_path,
                bytes,
            }),
    );
    let expected = [
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/caller.hunk",
            rust_oracle: &caller,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/caller.rc",
            rust_oracle: b"0\n",
        },
    ];
    let case = OpforgeNativeCliParityCase {
        name: "native-hunk-services-caller",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(b""),
        command_template: Some(
            "Work:caller.asm -P Work:cpu-support --quiet\n\
             Echo $RC >Work:caller.rc\n\
             Work:caller.hunk",
        ),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifacts(&expected),
    };
    let image =
        fs::read(std::env::var_os("OPFORGE_HUNK_IMAGE").expect("current Native executable"))
            .unwrap();
    let FsUaeSmokeOutcome::Completed { runs } =
        run_prebuilt_compact_cli_case_from_env(&workspace, &case, &image).unwrap()
    else {
        panic!("fresh native caller execution required");
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].protocol_completed && runs[0].exit_code == Some(0) && runs[0].success);
}

fn oracle_source() -> &'static str {
    ".module entry\n.cpu 68020\n\
     .section code,kind=code\n\
     .for index in 0..32\n.long dataEntry,bssEntry\n.endfor\n\
     .byte $a5\n.endsection\n\
     .section data,kind=data\ndataEntry .byte 7,8,9\n.endsection\n\
     .section vars,kind=bss\nbssEntry .ds 17\n.endsection\n\
     .output \"out.hunk\",format=hunk,sections=code,data,vars\n.endmodule\n"
}

fn build_harness(root: &Path, dir: &Path, oracle: &[u8]) -> Vec<u8> {
    fs::write(dir.join("hunk-stream-oracle.bin"), oracle).unwrap();
    let source = root.join("native/motorola68000/amigaos/tests/assembler/hunk_stream_harness.asm");
    let cli = Cli::parse_from([
        "opForge".into(),
        source.to_string_lossy().into_owned(),
        "-I".into(),
        dir.to_string_lossy().into_owned(),
        "-M".into(),
        root.join("native/motorola68000")
            .to_string_lossy()
            .into_owned(),
    ]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.to_owned());
    run_with_validated_cli_with_context(&cli, &config).unwrap_or_else(|error| match error {
        cli_core::CliRunError::Assembler { error, .. } => panic!(
            "assemble Hunk stream harness: {}; diagnostics: {:?}",
            error.error(),
            error.diagnostics()
        ),
        cli_core::CliRunError::Workflow { error, .. } => {
            panic!("assemble Hunk stream harness: {error}")
        }
        cli_core::CliRunError::WarningsAsErrors { .. } => {
            panic!("assemble Hunk stream harness: warnings treated as errors")
        }
    });
    fs::read(dir.join("build/hunk_stream_harness")).unwrap()
}

#[test]
fn native_hunk_stream_host_assembles_and_has_live_rust_oracle() {
    let dir = scratch();
    let oracle = live_oracle(&dir.0);
    let image = build_harness(&workspace_root(), &dir.0, &oracle);
    assert!(!image.is_empty());
    let segments = crate::fs_uae_smoke::hunk::segments(&oracle).unwrap();
    assert_eq!(oracle.len(), 612);
    let header: Vec<_> = oracle[..32]
        .chunks_exact(4)
        .map(|word| u32::from_be_bytes(word.try_into().unwrap()))
        .collect();
    assert_eq!(header, [0x3f3, 0, 3, 0, 2, 65, 1, 5]);
    assert_eq!(segments.len(), 3);
    assert_eq!(segments[0].payload.len(), 260);
    assert_eq!(&segments[0].payload[256..], &[0xa5, 0, 0, 0]);
    assert_eq!(segments[0].relocations.len(), 64);
    let expected: Vec<_> = [1, 2]
        .into_iter()
        .flat_map(|target| (0..32).map(move |i| (i * 8 + (target - 1) * 4, target)))
        .collect();
    assert_eq!(segments[0].relocations, expected);
    assert_eq!(segments[1].payload, &[7, 8, 9, 0]);
    assert_eq!(segments[2].reserved_bytes, 20);
    assert!(segments[2].payload.is_empty());
}

#[test]
#[ignore = "requires configured FS-UAE; fresh stream/live Rust comparison"]
fn native_hunk_stream_fs_uae() {
    let dir = scratch();
    let root = workspace_root();
    let oracle = live_oracle(&dir.0);
    let image = build_harness(&root, &dir.0, &oracle);
    let case = crate::fs_uae_smoke::OpforgeNativeCliParityCase {
        name: "bounded-hunk-stream",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        // The direct harness owns its fixture and ignores CLI input. Carry
        // the exact live oracle source in the fresh run's case identity too.
        source_override: Some(oracle_source().as_bytes()),
        command_template: Some(""),
        package_mode: crate::fs_uae_smoke::OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &[],
        proof: crate::fs_uae_smoke::OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/output.hunk",
            rust_oracle: &oracle,
        },
    };
    let outcome = crate::fs_uae_smoke::run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("run focused Hunk stream harness");
    match outcome {
        crate::fs_uae_smoke::FsUaeSmokeOutcome::Skipped(reason) => panic!("{reason}"),
        crate::fs_uae_smoke::FsUaeSmokeOutcome::Completed { runs } => {
            assert_eq!(runs.len(), 1);
            assert!(runs[0].success && runs[0].protocol_completed);
            assert_eq!(runs[0].exit_code, Some(0));
            assert_eq!(verified_fs_uae_output(&runs[0]), oracle);
        }
    }
}

#[test]
#[ignore = "requires FS-UAE and a current native executable"]
fn native_hunk_debug_two_hunks_fs_uae() {
    use crate::fs_uae_smoke::{
        run_prebuilt_compact_cli_case_from_env, FsUaeSmokeOutcome, OpforgeNativeCliGuestFile,
        OpforgeNativeCliPackageMode, OpforgeNativeCliParityCase, OpforgeNativeCliProof,
    };

    let image_path = std::env::var_os("OPFORGE_HUNK_IMAGE").expect("current native executable");
    let image = fs::read(image_path).unwrap();
    let capture = std::env::var_os("OPFORGE_NATIVE_HUNK_DEBUG_CAPTURE").map(PathBuf::from);
    let root = super::create_temp_dir("hunk-debug-native-oracle");
    let worker = b".section body,kind=code\nworker .block\n moveq #5,d0\n addq.l #1,d0\n rts\n.bend\n.endsection\n";
    fs::write(root.join("worker.inc"), worker).unwrap();

    for mode in ["line", "full"] {
        let source = format!(
            ".module main\n.cpu 68020\n.section entry,kind=code\nentry .block\n jsr worker\n rts\n.bend\n.endsection\n.include \"worker.inc\"\n.output \"multi.hunk\", format=hunk, sections=entry,body, debug={mode}\n.endmodule\n",
        );
        let input = root.join("multi.asm");
        fs::write(&input, &source).unwrap();
        let cli = Cli::parse_from(["opforge", input.to_str().unwrap()]);
        let mut config = validate_cli(&cli).unwrap();
        config.out_dir = Some(root.clone());
        run_with_validated_cli_with_context(&cli, &config).unwrap();
        let oracle = fs::read(root.join("multi.hunk")).unwrap();
        let oracle = guest_debug_paths(&oracle, &root);

        let packages = crate::native_package_build::test_family_packages(&["motorola68000"]);
        let files = [
            OpforgeNativeCliGuestFile {
                relative_path: "multi.asm",
                bytes: source.as_bytes(),
            },
            OpforgeNativeCliGuestFile {
                relative_path: "worker.inc",
                bytes: worker,
            },
        ]
        .into_iter()
        .chain(
            packages
                .iter()
                .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
                    relative_path,
                    bytes,
                }),
        )
        .collect::<Vec<_>>();
        let case = OpforgeNativeCliParityCase {
            name: mode,
            cpu_override: "68020",
            extra_assembly_defines: &[],
            source_override: Some(source.as_bytes()),
            command_template: Some("Work:multi.asm -P Work:cpu-support"),
            package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
            extra_guest_files: &files,
            proof: OpforgeNativeCliProof::ExactArtifact {
                relative_path: "Work/multi.hunk",
                rust_oracle: &oracle,
            },
        };
        let FsUaeSmokeOutcome::Completed { runs } =
            run_prebuilt_compact_cli_case_from_env(&workspace_root(), &case, &image).unwrap()
        else {
            panic!("fresh native execution required");
        };
        assert_eq!(runs.len(), 1);
        let run = &runs[0];
        assert!(
            run.protocol_completed && run.success,
            "{mode}: protocol={}, exit={:?}, stdout={:?}, stderr={:?}",
            run.protocol_completed,
            run.exit_code,
            run.stdout,
            run.stderr
        );
        assert_eq!(run.exit_code, Some(0));
        if let Some(path) = &capture {
            fs::write(
                path.join(format!("native-{mode}.hunk")),
                &run.captured_artifacts[&PathBuf::from("Work/multi.hunk")],
            )
            .unwrap();
        }
    }
    fs::remove_dir_all(root).unwrap();
}

// The host and guest open the same files with different pathname syntax.
// Translate the two fixture filenames, preserving all executable and line bytes.
fn guest_debug_paths(hunk: &[u8], root: &Path) -> Vec<u8> {
    let mut result = Vec::new();
    let mut at = 0;
    for filename in ["multi.asm", "worker.inc"] {
        let path = root.join(filename).canonicalize().unwrap();
        let path = path.to_str().unwrap().as_bytes();
        let name_start = at
            + hunk[at..]
                .windows(path.len())
                .position(|bytes| bytes == path)
                .unwrap();
        assert_eq!(&hunk[name_start - 12..name_start - 4], b"\0\0\0\0LINE");
        let read = |start| u32::from_be_bytes(hunk[start..start + 4].try_into().unwrap());
        let name_words = read(name_start - 4);
        let payload = read(name_start - 16);
        let guest_name = format!("Work:{filename}");
        let guest_words = (guest_name.len() as u32 + 4) / 4;
        result.extend_from_slice(&hunk[at..name_start - 16]);
        result.extend_from_slice(&(payload - name_words + guest_words).to_be_bytes());
        result.extend_from_slice(&hunk[name_start - 12..name_start - 4]);
        result.extend_from_slice(&guest_words.to_be_bytes());
        result.extend_from_slice(guest_name.as_bytes());
        result.resize(
            result.len() + guest_words as usize * 4 - guest_name.len(),
            0,
        );
        at = name_start + name_words as usize * 4;
    }
    result.extend_from_slice(&hunk[at..]);
    result
}

#[test]
#[ignore = "requires FS-UAE and a current native executable"]
fn native_hunk_library_matches_rust_fs_uae() {
    use crate::fs_uae_smoke::{
        run_prebuilt_compact_cli_case_from_env, FsUaeSmokeOutcome,
        OpforgeNativeCliExpectedArtifact, OpforgeNativeCliGuestFile, OpforgeNativeCliPackageMode,
        OpforgeNativeCliParityCase, OpforgeNativeCliProof,
    };

    const SOURCE: &str = concat!(
        ".module arith\n.cpu 68020\n.section support_code,kind=code\n.pub\n",
        "answer .block\n lea table,a0\n move.l (a0),d0\n lea scratch,a1\n",
        " move.l d0,(a1)\n rts\n.bend\n.endsection\n.priv\n",
        ".section constants,kind=data\ntable .long 42\n.endsection\n",
        ".section workspace,kind=bss\n.pub\nscratch .res byte,4\n.endsection\n",
        ".output \"arith.lib\", format=hunklib, sections=support_code,constants,workspace\n",
        ".output \"facade.lib\", format=hunklib, sections=support_code,constants,workspace, exports=first\n",
        ".endmodule\n",
    );
    let image =
        fs::read(std::env::var_os("OPFORGE_HUNK_IMAGE").expect("current native executable"))
            .unwrap();
    let root = scratch();
    let input = root.0.join("arith.asm");
    fs::write(&input, SOURCE).unwrap();
    let cli = Cli::parse_from(["opforge", input.to_str().unwrap()]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(root.0.clone());
    run_with_validated_cli_with_context(&cli, &config).unwrap();
    let oracle = fs::read(root.0.join("arith.lib")).unwrap();
    let facade = fs::read(root.0.join("facade.lib")).unwrap();
    assert!(oracle.windows(13).any(|name| name == b"arith.scratch"));
    assert!(!facade.windows(13).any(|name| name == b"arith.scratch"));
    assert!(facade.windows(12).any(|name| name == b"arith.answer"));

    let packages = crate::native_package_build::test_family_packages(&["motorola68000"]);
    let files = [OpforgeNativeCliGuestFile {
        relative_path: "arith.asm",
        bytes: SOURCE.as_bytes(),
    }]
    .into_iter()
    .chain(
        packages
            .iter()
            .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
                relative_path,
                bytes,
            }),
    )
    .collect::<Vec<_>>();
    let archives = [
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/arith.lib",
            rust_oracle: &oracle,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/facade.lib",
            rust_oracle: &facade,
        },
    ];
    let case = OpforgeNativeCliParityCase {
        name: "hunk-library",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(SOURCE.as_bytes()),
        command_template: Some("Work:arith.asm -P Work:cpu-support --quiet"),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifacts(&archives),
    };
    let FsUaeSmokeOutcome::Completed { runs } =
        run_prebuilt_compact_cli_case_from_env(&workspace_root(), &case, &image).unwrap()
    else {
        panic!("fresh native execution required");
    };
    assert_eq!(runs.len(), 1);
    let run = &runs[0];
    assert!(
        run.protocol_completed && run.success,
        "protocol={}, exit={:?}, stdout={:?}, stderr={:?}",
        run.protocol_completed,
        run.exit_code,
        run.stdout,
        run.stderr
    );
    assert_eq!(run.exit_code, Some(0));
    if let Some(path) = std::env::var_os("OPFORGE_NATIVE_HUNK_LIBRARY_CAPTURE") {
        fs::write(
            path,
            &run.captured_artifacts[&PathBuf::from("Work/arith.lib")],
        )
        .unwrap();
    }

    // Importing the same module as source leaves library production to its own
    // build root. The caller deliberately selects a different Hunk order.
    const CALLER: &str = concat!(
        ".module main\n.cpu 68020\n.use arith\n.section entry,kind=code\n",
        " jsr arith.answer\n rts\n.endsection\n",
        ".output \"app.hunk\", format=hunk, sections=entry,support_code,constants,workspace\n",
        ".endmodule\n",
    );
    let input = root.0.join("main.asm");
    fs::write(&input, CALLER).unwrap();
    let cli = Cli::parse_from([
        "opforge",
        input.to_str().unwrap(),
        "-M",
        root.0.to_str().unwrap(),
    ]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(root.0.clone());
    run_with_validated_cli_with_context(&cli, &config).unwrap();
    let app = fs::read(root.0.join("app.hunk")).unwrap();
    let guest_files = [
        OpforgeNativeCliGuestFile {
            relative_path: "main.asm",
            bytes: CALLER.as_bytes(),
        },
        OpforgeNativeCliGuestFile {
            relative_path: "modules/arith.asm",
            bytes: SOURCE.as_bytes(),
        },
    ]
    .into_iter()
    .chain(
        packages
            .iter()
            .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
                relative_path,
                bytes,
            }),
    )
    .collect::<Vec<_>>();
    let caller = OpforgeNativeCliParityCase {
        name: "hunk-library-imported-source",
        source_override: Some(CALLER.as_bytes()),
        command_template: Some("Work:main.asm -M Work:modules -P Work:cpu-support --quiet"),
        extra_guest_files: &guest_files,
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/app.hunk",
            rust_oracle: &app,
        },
        ..case
    };
    let FsUaeSmokeOutcome::Completed { runs } =
        run_prebuilt_compact_cli_case_from_env(&workspace_root(), &caller, &image).unwrap()
    else {
        panic!("fresh native execution required");
    };
    assert_eq!(runs.len(), 1);
    let run = &runs[0];
    assert!(
        run.protocol_completed && run.success,
        "protocol={}, exit={:?}, stdout={:?}, stderr={:?}",
        run.protocol_completed,
        run.exit_code,
        run.stdout,
        run.stderr
    );
    assert_eq!(run.exit_code, Some(0));

    const SPLIT: &[u8] = include_bytes!("../../tests/fixtures/hunk_split_library.asm");
    let input = root.0.join("arith.asm");
    fs::write(&input, SPLIT).unwrap();
    let cli = Cli::parse_from(["opforge", input.to_str().unwrap()]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(root.0.clone());
    run_with_validated_cli_with_context(&cli, &config).unwrap();
    let split_library = fs::read(root.0.join("arith.lib")).unwrap();
    let split_files = [OpforgeNativeCliGuestFile {
        relative_path: "arith.asm",
        bytes: SPLIT,
    }]
    .into_iter()
    .chain(files.iter().skip(1).map(|file| OpforgeNativeCliGuestFile {
        relative_path: file.relative_path,
        bytes: file.bytes,
    }))
    .collect::<Vec<_>>();
    let split_case = OpforgeNativeCliParityCase {
        name: "hunk-library-split-members",
        source_override: Some(SPLIT),
        extra_guest_files: &split_files,
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/arith.lib",
            rust_oracle: &split_library,
        },
        ..case
    };
    let FsUaeSmokeOutcome::Completed { runs } =
        run_prebuilt_compact_cli_case_from_env(&workspace_root(), &split_case, &image).unwrap()
    else {
        panic!("fresh native execution required");
    };
    assert_eq!(runs.len(), 1);
    let run = &runs[0];
    assert!(
        run.protocol_completed && run.success,
        "protocol={}, exit={:?}, stdout={:?}, stderr={:?}",
        run.protocol_completed,
        run.exit_code,
        run.stdout,
        run.stderr
    );
    assert_eq!(run.exit_code, Some(0));
    if let Some(path) = std::env::var_os("OPFORGE_NATIVE_HUNK_SPLIT_CAPTURE") {
        fs::write(
            path,
            &run.captured_artifacts[&PathBuf::from("Work/arith.lib")],
        )
        .unwrap();
    }
}

#[test]
#[ignore = "requires FS-UAE and a current native executable"]
fn native_linklib_matches_rust_fs_uae() {
    use crate::fs_uae_smoke::{
        run_prebuilt_compact_cli_case_from_env, FsUaeSmokeOutcome, OpforgeNativeCliGuestFile,
        OpforgeNativeCliPackageMode, OpforgeNativeCliParityCase, OpforgeNativeCliProof,
    };

    const PRODUCER: &[u8] = include_bytes!("../../tests/fixtures/hunk_split_library.asm");
    const DIRECT: &str = concat!(
        ".module main\n.cpu 68020\n.linklib \"lib/arith.lib\", answer=arith.answer, unused=arith.unused\n",
        ".section entry,kind=code\n jsr answer\n rts\n.endsection\n",
        // The internal data relocation at offset 5 passes through the linker.
        ".section pointers,kind=data\n .long answer\n .byte 0\nlocalPointer .long localPointer\n.endsection\n",
        ".output \"app.hunk\",format=hunk,sections=entry,pointers\n.endmodule\n",
    );
    const BRIDGE: &str = concat!(
        ".module bridge\n.cpu 68020\n.linklib \"lib/arith.lib\", answer=arith.answer\n",
        ".section bridge_code,kind=code\n.pub\nrun .block\n jsr answer\n rts\n.bend\n.endsection\n.endmodule\n",
    );
    const IMPORTED: &str = concat!(
        ".module main\n.cpu 68020\n.use bridge\n.section entry,kind=code\n",
        " jsr bridge.run\n rts\n.endsection\n",
        ".output \"app.hunk\",format=hunk,sections=entry,bridge_code\n.endmodule\n",
    );
    const CLASSIC: &str = concat!(
        ".module main\n.cpu 68020\n.linklib \"lib/arith.lib\"\n",
        ".linklib \"lib/foreign.lib\", answer=\"Get\"\n.section entry,kind=code\n",
        " jsr answer\n rts\n.endsection\n",
        ".output \"app.hunk\",format=hunk,sections=entry\n.endmodule\n",
    );

    let image =
        fs::read(std::env::var_os("OPFORGE_HUNK_IMAGE").expect("current native executable"))
            .unwrap();
    let root = scratch();
    let producer = root.0.join("arith.asm");
    fs::write(&producer, PRODUCER).unwrap();
    let assemble = |path: &Path, module_root: Option<&Path>| {
        let mut args = vec!["opforge", path.to_str().unwrap()];
        if let Some(module_root) = module_root {
            args.extend(["-M", module_root.to_str().unwrap()]);
        }
        let cli = Cli::parse_from(args);
        let mut config = validate_cli(&cli).unwrap();
        config.out_dir = Some(root.0.clone());
        run_with_validated_cli_with_context(&cli, &config).unwrap();
    };
    assemble(&producer, None);
    let archive = fs::read(root.0.join("arith.lib")).unwrap();
    fs::remove_file(producer).unwrap();
    fs::create_dir_all(root.0.join("lib")).unwrap();
    fs::write(root.0.join("lib/arith.lib"), &archive).unwrap();
    // A classic HUNK_UNIT archive, with a CHIP code part and an exact-case
    // external export. The indexed archive in this case has no references.
    let classic = [
        0x3e7u32,
        0,
        0x400003e9,
        1,
        0x702a4e75,
        0x3ef,
        0x01000001,
        u32::from_be_bytes(*b"Get\0"),
        0,
        0,
        0x3f2,
    ]
    .into_iter()
    .flat_map(u32::to_be_bytes)
    .collect::<Vec<_>>();
    fs::write(root.0.join("lib/foreign.lib"), &classic).unwrap();
    let modules = scratch();
    fs::create_dir_all(modules.0.join("lib")).unwrap();
    fs::write(modules.0.join("lib/arith.lib"), &archive).unwrap();
    let packages = crate::native_package_build::test_family_packages(&["motorola68000"]);

    let namespaced = |declaration: &str| {
        DIRECT
            .replace(", answer=arith.answer, unused=arith.unused", declaration)
            .replace("jsr answer", "jsr arith.answer")
            .replace(".long answer", ".long arith.answer")
    };
    let aliased = namespaced(" as arith");
    let shorthand = namespaced("");
    let namespaced_bridge = BRIDGE
        .replace(", answer=arith.answer", " as math")
        .replace("jsr answer", "jsr math.answer");
    let namespaced_classic = CLASSIC
        .replace(r#", answer="Get""#, "")
        .replace("jsr answer", "jsr foreign.Get");
    for (name, source, command, bridge, archive_path, count) in [
        (
            "direct",
            DIRECT,
            "Work:main.asm -P Work:cpu-support --quiet",
            None,
            "lib/arith.lib",
            6u32,
        ),
        (
            "namespace",
            &aliased,
            "Work:main.asm -P Work:cpu-support --quiet",
            None,
            "lib/arith.lib",
            6,
        ),
        (
            "filename-default",
            &shorthand,
            "Work:main.asm -P Work:cpu-support --quiet",
            None,
            "lib/arith.lib",
            6,
        ),
        (
            "module",
            IMPORTED,
            "Work:main.asm -M Work:modules -P Work:cpu-support --quiet",
            Some(BRIDGE),
            "modules/lib/arith.lib",
            6,
        ),
        (
            "module-namespace",
            IMPORTED,
            "Work:main.asm -M Work:modules -P Work:cpu-support --quiet",
            Some(namespaced_bridge.as_str()),
            "modules/lib/arith.lib",
            6,
        ),
        (
            "classic",
            CLASSIC,
            "Work:main.asm -P Work:cpu-support --quiet",
            None,
            "lib/arith.lib",
            2,
        ),
        (
            "classic-namespace",
            &namespaced_classic,
            "Work:main.asm -P Work:cpu-support --quiet",
            None,
            "lib/arith.lib",
            2,
        ),
    ] {
        if let Some(bridge) = bridge {
            fs::write(modules.0.join("bridge.asm"), bridge).unwrap();
        }
        let main = root.0.join("main.asm");
        fs::write(&main, source).unwrap();
        assemble(&main, bridge.map(|_| modules.0.as_path()));
        let oracle = fs::read(root.0.join("app.hunk")).unwrap();
        assert_eq!(&oracle[8..12], &count.to_be_bytes());
        assert!(!oracle
            .windows(b"arith.unused".len())
            .any(|bytes| bytes == b"arith.unused"));
        let mut files = vec![
            OpforgeNativeCliGuestFile {
                relative_path: "main.asm",
                bytes: source.as_bytes(),
            },
            OpforgeNativeCliGuestFile {
                relative_path: archive_path,
                bytes: &archive,
            },
        ];
        if let Some(bridge) = bridge {
            files.push(OpforgeNativeCliGuestFile {
                relative_path: "modules/bridge.asm",
                bytes: bridge.as_bytes(),
            });
        }
        if name.starts_with("classic") {
            files.push(OpforgeNativeCliGuestFile {
                relative_path: "lib/foreign.lib",
                bytes: &classic,
            });
        }
        files.extend(
            packages
                .iter()
                .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
                    relative_path,
                    bytes,
                }),
        );
        let case = OpforgeNativeCliParityCase {
            name,
            cpu_override: "68020",
            extra_assembly_defines: &[],
            source_override: Some(source.as_bytes()),
            command_template: Some(command),
            package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
            extra_guest_files: &files,
            proof: OpforgeNativeCliProof::ExactArtifact {
                relative_path: "Work/app.hunk",
                rust_oracle: &oracle,
            },
        };
        let FsUaeSmokeOutcome::Completed { runs } =
            run_prebuilt_compact_cli_case_from_env(&workspace_root(), &case, &image).unwrap()
        else {
            panic!("fresh native execution required");
        };
        assert_eq!(runs.len(), 1);
        let run = &runs[0];
        assert!(
            run.protocol_completed && run.success && run.exit_code == Some(0),
            "{name}: protocol={}, exit={:?}, stdout={:?}, stderr={:?}",
            run.protocol_completed,
            run.exit_code,
            run.stdout,
            run.stderr
        );
        println!(
            "{name}: exact Rust match, {} bytes, {count} hunks",
            oracle.len()
        );
    }
}

#[test]
#[ignore = "requires FS-UAE and a current native executable"]
fn native_linklib_builds_missing_archive_fs_uae() {
    use crate::fs_uae_smoke::{
        run_prebuilt_compact_cli_case_from_env, FsUaeSmokeOutcome,
        OpforgeNativeCliExpectedArtifact, OpforgeNativeCliGuestFile, OpforgeNativeCliPackageMode,
        OpforgeNativeCliParityCase, OpforgeNativeCliProof,
    };

    let image =
        fs::read(std::env::var_os("OPFORGE_HUNK_IMAGE").expect("current native executable"))
            .unwrap();
    let root = scratch();
    let main = root.0.join("main.asm");
    let source = concat!(
        ".module main\n.cpu 68020\n",
        ".linklib \"arith.lib\" from \"arith.asm\" as math\n",
        ".linklib \"mirror.lib\" from \"arith.asm\", spare=arith.unused\n",
        ".section entry,kind=code\n jsr math.answer\n rts\n.endsection\n",
        ".output \"app.hunk\",format=hunk,sections=entry\n.endmodule\n",
    );
    let producer = include_str!("../../tests/fixtures/hunk_split_library.asm");
    let output_line = producer
        .lines()
        .find(|line| line.trim_start().starts_with(".output"))
        .unwrap();
    let producer = producer.replace(
        output_line,
        &format!(
            "{}\n{}",
            output_line.replace("arith.lib", "build/arith.lib"),
            output_line.replace("arith.lib", "build/mirror.lib")
        ),
    );
    fs::write(&main, source).unwrap();
    fs::write(root.0.join("arith.asm"), &producer).unwrap();
    let cli = Cli::parse_from(["opforge", main.to_str().unwrap()]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(root.0.clone());
    config.include_paths.push(root.0.join("build"));
    run_with_validated_cli_with_context(&cli, &config).unwrap();
    let archive = fs::read(root.0.join("build/arith.lib")).unwrap();
    let output = fs::read(root.0.join("app.hunk")).unwrap();
    let mut files = vec![
        OpforgeNativeCliGuestFile {
            relative_path: "main.asm",
            bytes: source.as_bytes(),
        },
        OpforgeNativeCliGuestFile {
            relative_path: "arith.asm",
            bytes: producer.as_bytes(),
        },
    ];
    let packages = crate::native_package_build::test_family_packages(&["motorola68000"]);
    files.extend(
        packages
            .iter()
            .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
                relative_path,
                bytes,
            }),
    );
    let proofs = [
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/cold.rc",
            rust_oracle: b"0\n",
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/cold.hunk",
            rust_oracle: &output,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/warm.rc",
            rust_oracle: b"0\n",
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/build/arith.lib",
            rust_oracle: &archive,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/build/mirror.lib",
            rust_oracle: &archive,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/app.hunk",
            rust_oracle: &output,
        },
    ];
    let case = OpforgeNativeCliParityCase {
        name: "linklib-build-on-miss",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(source.as_bytes()),
        command_template: Some(concat!(
            "Work:main.asm -I build -P Work:cpu-support >Work:cold.log\n",
            "Echo $RC >Work:cold.rc\n",
            "Copy Work:app.hunk Work:cold.hunk\n",
            "Delete Work:app.hunk Work:arith.asm QUIET\n",
            "Work:build/opforge Work:main.asm -I build -P Work:cpu-support --quiet\n",
            "Echo $RC >Work:warm.rc\n",
            "C:Type Work:cold.log",
        )),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifacts(&proofs),
    };
    let FsUaeSmokeOutcome::Completed { runs } =
        run_prebuilt_compact_cli_case_from_env(&workspace_root(), &case, &image).unwrap()
    else {
        panic!("fresh native execution required");
    };
    let [run] = runs.as_slice() else {
        panic!("one guest run expected")
    };
    assert!(
        run.protocol_completed && run.success && run.exit_code == Some(0),
        "protocol={}, exit={:?}, stdout={:?}, stderr={:?}",
        run.protocol_completed,
        run.exit_code,
        run.stdout,
        run.stderr
    );
    assert!(!run
        .captured_artifacts
        .contains_key(Path::new("Work/arith.asm")));
}

const EXEC_LIBRARY_SOURCE: &[u8] = include_bytes!("../../tests/fixtures/hunk_exec_library.asm");
const EXEC_LIBRARY_CALLER: &[u8] =
    include_bytes!("../../tests/fixtures/hunk_exec_library_caller.asm");
const EXEC_LIBRARY_SUPPORT: &[u8] = include_bytes!("../../../../support/amigaos/exec_library.i");
const EXEC_LIBRARY_PREPARED: &[u8] =
    include_bytes!("../../tests/fixtures/hunk_exec_library_prepared.asm");
const EXEC_LIBRARY_PREPARE_MODULE: &[u8] =
    include_bytes!("../../../../support/amigaos/library_output.asm");

fn assemble_exec_library_fixture(root: &Path) -> Vec<u8> {
    assemble_exec_library_source(root, EXEC_LIBRARY_SOURCE)
}

fn assemble_exec_library_source(root: &Path, source: &[u8]) -> Vec<u8> {
    fs::write(root.join("library.asm"), source).unwrap();
    fs::write(root.join("caller.asm"), EXEC_LIBRARY_CALLER).unwrap();
    fs::write(root.join("exec_library.i"), EXEC_LIBRARY_SUPPORT).unwrap();
    fs::write(root.join("library_output.asm"), EXEC_LIBRARY_PREPARE_MODULE).unwrap();
    let library = root.join("library.asm");
    let caller = root.join("caller.asm");
    let cli = Cli::parse_from([
        "opforge",
        "-i",
        library.to_str().unwrap(),
        "-i",
        caller.to_str().unwrap(),
    ]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(root.to_path_buf());
    run_with_validated_cli_with_context(&cli, &config).unwrap();
    fs::read(root.join("arith.library")).unwrap()
}

#[test]
fn exec_library_prepare_matches_manual_resident_byte_for_byte() {
    let manual = scratch();
    let prepared = scratch();
    assert_eq!(
        assemble_exec_library_source(&prepared.0, EXEC_LIBRARY_PREPARED),
        assemble_exec_library_fixture(&manual.0),
    );
}

#[test]
fn exec_library_prepare_formats_the_full_version_and_revision() {
    let manual = scratch();
    let prepared = scratch();
    let manual_source = std::str::from_utf8(EXEC_LIBRARY_SOURCE).unwrap().replace(
        "1, 2, \"arith.library 1.2\"",
        "255, 65535, \"arith.library 255.65535\"",
    );
    let prepared_source = std::str::from_utf8(EXEC_LIBRARY_PREPARED)
        .unwrap()
        .replace("revision=2, version=1", "revision=65535, version=255");
    assert_eq!(
        assemble_exec_library_source(&prepared.0, prepared_source.as_bytes()),
        assemble_exec_library_source(&manual.0, manual_source.as_bytes()),
    );
}

#[test]
fn output_prepare_handles_active_outputs_and_default_arguments() {
    let root = scratch();
    let input = root.0.join("main.asm");
    fs::write(
        &input,
        r#".module main
.cpu 68000
prefix .segment output_section, marker=42
    .section .{output_section}, kind=code
    .byte .marker
    .endsection
.endsegment
.if 0
    .output "inactive", format=hunk, prepare=not_a_template()
.endif
.output "default.hunk", format=hunk, prepare=prefix()
.output "custom.hunk", format=hunk, prepare=prefix(marker=7)
.endmodule
"#,
    )
    .unwrap();
    let cli = Cli::parse_from(["opforge", input.to_str().unwrap()]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(root.0.clone());
    run_with_validated_cli_with_context(&cli, &config).unwrap();
    let default = fs::read(root.0.join("default.hunk")).unwrap();
    let custom = fs::read(root.0.join("custom.hunk")).unwrap();
    assert_eq!(&default[32..36], &[42, 0, 0, 0]);
    assert_eq!(&custom[32..36], &[7, 0, 0, 0]);
    assert!(!root.0.join("inactive").exists());
}

#[test]
fn exec_library_source_emits_a_two_hunk_resident() {
    let root = scratch();
    let library = assemble_exec_library_fixture(&root.0);
    assert_eq!(&library[..4], &0x3f3u32.to_be_bytes()); // HUNK_HEADER
    assert_eq!(&library[8..12], &2u32.to_be_bytes());
    assert_eq!(&library[36..42], &[0x70, 0xff, 0x4e, 0x75, 0x4a, 0xfc]);
    assert_eq!(&library[50..54], &[0x80, 1, 9, 0]); // auto-init/version/type/priority
    let caller = fs::read(root.0.join("caller.hunk")).unwrap();
    assert!(!caller
        .windows(library.len())
        .any(|window| window == library));
}

#[test]
#[ignore = "requires FS-UAE and a current native executable"]
fn exec_library_matches_rust_and_loads_from_disk_fs_uae() {
    check_exec_library_on_native(
        "exec-library",
        EXEC_LIBRARY_SOURCE,
        "Work:library.asm -P Work:cpu-support --quiet\nWork:caller.hunk",
    );
}

#[test]
#[ignore = "requires FS-UAE and a current native executable"]
fn exec_library_prepare_matches_rust_fs_uae() {
    check_exec_library_on_native(
        "exec-library-prepare",
        EXEC_LIBRARY_PREPARED,
        "Work:library.asm -P Work:cpu-support",
    );
}

fn check_exec_library_on_native(name: &str, source: &[u8], command: &str) {
    use crate::fs_uae_smoke::{
        run_prebuilt_compact_cli_case_from_env, FsUaeSmokeOutcome, OpforgeNativeCliGuestFile,
        OpforgeNativeCliPackageMode, OpforgeNativeCliParityCase, OpforgeNativeCliProof,
    };

    let root = scratch();
    let oracle = assemble_exec_library_fixture(&root.0);
    let caller = fs::read(root.0.join("caller.hunk")).unwrap();
    let image =
        fs::read(std::env::var_os("OPFORGE_HUNK_IMAGE").expect("current native executable"))
            .unwrap();
    let packages = crate::native_package_build::test_family_packages(&["motorola68000"]);
    let mut files = vec![
        OpforgeNativeCliGuestFile {
            relative_path: "exec_library.i",
            bytes: EXEC_LIBRARY_SUPPORT,
        },
        OpforgeNativeCliGuestFile {
            relative_path: "library.asm",
            bytes: source,
        },
        OpforgeNativeCliGuestFile {
            relative_path: "library_output.asm",
            bytes: EXEC_LIBRARY_PREPARE_MODULE,
        },
        OpforgeNativeCliGuestFile {
            relative_path: "caller.hunk",
            bytes: &caller,
        },
    ];
    files.extend(
        packages
            .iter()
            .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
                relative_path,
                bytes,
            }),
    );
    let case = OpforgeNativeCliParityCase {
        name,
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(source),
        command_template: Some(command),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/arith.library",
            rust_oracle: &oracle,
        },
    };
    let FsUaeSmokeOutcome::Completed { runs } =
        run_prebuilt_compact_cli_case_from_env(&workspace_root(), &case, &image).unwrap()
    else {
        panic!("fresh native execution required");
    };
    assert_eq!(runs.len(), 1);
    let run = &runs[0];
    assert!(
        run.protocol_completed && run.success && run.exit_code == Some(0),
        "protocol={}, exit={:?}, stdout={:?}, stderr={:?}",
        run.protocol_completed,
        run.exit_code,
        run.stdout,
        run.stderr
    );
    println!(
        "{name} passed with an exact {}-byte Rust match",
        oracle.len()
    );
}

const LIBRARY_CALL_SOURCE: &str = include_str!("../../tests/fixtures/amigaos_library_call.asm");
const AMIGAOS_MODULES: &str = "native/motorola68000/amigaos/platform/libraries";
const BORROWED_DOS_CALLS: &str = r#".module main
.cpu 68000
.use amigaos.dos.interface as dos
.section code, kind=code
    move.l a6, -(sp)
    movea.l a5, a6
    .dos.output
    .dos.write
    .dos.write length=d6, file=d4, buffer=a0
    .dos.read buffer=4(a3), length=#20, file=(a2)
    .dos.rename oldName=sp, newName=a4
    .dos.close file=d4
    movea.l (sp)+, a6
    rts
.endsection
.output "call.hunk", format=hunk, sections=code
.endmodule
"#;
const OPEN_LIBRARY_CALLS: &str = r#".module main
.cpu 68000
.use amigaos.exec as exec
.section code, kind=code
    .exec.openLibrary
    .exec.openLibrary "dos", 37
    .exec.openLibrary revision=2
    .exec.openLibrary base=a6
    rts
.endsection
.output "call.hunk", format=hunk, sections=code
.endmodule
"#;

fn assemble_library_call(root: &Path, source: &str) -> Vec<u8> {
    let input = root.join("main.asm");
    fs::write(&input, source).unwrap();
    let libraries = workspace_root().join(AMIGAOS_MODULES);
    let cli = Cli::parse_from([
        "opforge",
        input.to_str().unwrap(),
        "-M",
        libraries.to_str().unwrap(),
    ]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(root.to_path_buf());
    run_with_validated_cli_with_context(&cli, &config).unwrap();
    fs::read(root.join("call.hunk")).unwrap()
}

fn explicit_library_calls() -> String {
    LIBRARY_CALL_SOURCE
        .replace(
            ".call dos, OUTPUT",
            "movea.l dos.base, a6\n    jsr dos.OUTPUT(a6)",
        )
        .replace(
            ".dos.output",
            "movea.l dos.base, a6\n    jsr dos.OUTPUT(a6)",
        )
        .replace(
            ".dos.open #stamp, #dos.MODE_OLD_FILE",
            "move.l #stamp, d1\n    move.l #dos.MODE_OLD_FILE, d2\n    movea.l dos.base, a6\n    jsr dos.OPEN(a6)",
        )
        .replace(
            ".dos.write length=#20, base=a6, buffer=a0",
            "move.l a0, d2\n    move.l #20, d3\n    jsr dos.WRITE(a6)",
        )
        .replace(
            ".dos.read file=(a2), buffer=4(a3), length=#20, base=a5",
            "move.l (a2), d1\n    move.l 4(a3), d2\n    move.l #20, d3\n    movea.l a5, a6\n    jsr dos.READ(a6)",
        )
        .replace(
            ".dos.dateStamp #stamp",
            "move.l #stamp, d1\n    movea.l dos.base, a6\n    jsr dos.DATE_STAMP(a6)",
        )
        .replace(
            ".clock.readEClock base=a6, destination=a2",
            "movea.l a2, a0\n    jsr clock.READ_ECLOCK(a6)",
        )
        .replace(
            ".clock.readEClock",
            "movea.l clock.base, a6\n    jsr clock.READ_ECLOCK(a6)",
        )
        .replace(
            ".exec.allocMem flags=#exec.MEMF_CLEAR, bytes=#64",
            "move.l #64, d0\n    move.l #exec.MEMF_CLEAR, d1\n    movea.l 4.w, a6\n    jsr exec.ALLOC_MEM(a6)",
        )
        .replace(
            ".exec.freeMem address=d0, base=a6",
            "movea.l d0, a1\n    jsr exec.FREE_MEM(a6)",
        )
        .replace(
            ".exec.availMem flags=#0",
            "move.l #0, d1\n    movea.l 4.w, a6\n    jsr exec.AVAIL_MEM(a6)",
        )
        .replace(
            ".exec.openDevice flags=#0, unit=#clock.UNIT_ECLOCK, name=a2, request=a3, base=a6",
            "movea.l a2, a0\n    move.l #clock.UNIT_ECLOCK, d0\n    movea.l a3, a1\n    move.l #0, d1\n    jsr exec.OPEN_DEVICE(a6)",
        )
        .replace(
            ".exec.closeLibrary library=dos.base",
            "movea.l dos.base, a1\n    movea.l 4.w, a6\n    jsr exec.CLOSE_LIBRARY(a6)",
        )
}

fn explicit_borrowed_dos_calls() -> String {
    BORROWED_DOS_CALLS
        .replace(".dos.output", "jsr dos.OUTPUT(a6)")
        .replace(
            ".dos.write length=d6, file=d4, buffer=a0",
            "move.l d4, d1\n    move.l a0, d2\n    move.l d6, d3\n    jsr dos.WRITE(a6)",
        )
        .replace(".dos.write", "jsr dos.WRITE(a6)")
        .replace(
            ".dos.read buffer=4(a3), length=#20, file=(a2)",
            "move.l (a2), d1\n    move.l 4(a3), d2\n    move.l #20, d3\n    jsr dos.READ(a6)",
        )
        .replace(
            ".dos.rename oldName=sp, newName=a4",
            "move.l sp, d1\n    move.l a4, d2\n    jsr dos.RENAME(a6)",
        )
        .replace(".dos.close file=d4", "move.l d4, d1\n    jsr dos.CLOSE(a6)")
}

fn explicit_open_library_calls() -> String {
    OPEN_LIBRARY_CALLS
        .replace(
            ".exec.openLibrary \"dos\", 37",
            r#".block
    lea name(pc), a1
    bra.w ready
name .null "dos.library"
    .align 2
ready
    .bend
    move.l #37, d0
    movea.l 4.w, a6
    jsr -552(a6)"#,
        )
        .replace(
            ".exec.openLibrary revision=2",
            r#"move.l d0, -(sp)
    movea.l 4.w, a6
    jsr -552(a6)
    .block
    move.l (sp)+, d1
    tst.l d0
    beq.w done
    movea.l d0, a0
    cmp.w 20(a0), d1
    blo.w done
    bhi.w close
    cmpi.w #2, 22(a0)
    bhs.w done
close
    movea.l d0, a1
    jsr -414(a6)
    moveq #0, d0
done
    .bend"#,
        )
        .replace(".exec.openLibrary base=a6", "jsr -552(a6)")
        .replace(".exec.openLibrary", "movea.l 4.w, a6\n    jsr -552(a6)")
}

#[test]
fn amigaos_library_calls_match_explicit_instructions() {
    let root = scratch();
    let expected = assemble_library_call(&root.0, &explicit_library_calls());
    let assembled = assemble_library_call(&root.0, LIBRARY_CALL_SOURCE);
    assert_eq!(assembled, expected);
}

#[test]
fn amigaos_borrowed_dos_calls_match_explicit_instructions() {
    let root = scratch();
    let expected = assemble_library_call(&root.0, &explicit_borrowed_dos_calls());
    assert_eq!(assemble_library_call(&root.0, BORROWED_DOS_CALLS), expected);
}

#[test]
fn amigaos_open_library_arguments_match_explicit_instructions() {
    let root = scratch();
    let expected = assemble_library_call(&root.0, &explicit_open_library_calls());
    assert_eq!(assemble_library_call(&root.0, OPEN_LIBRARY_CALLS), expected);
    let full_name = OPEN_LIBRARY_CALLS.replace(
        ".exec.openLibrary \"dos\", 37",
        ".exec.openLibrary version=37, lib=\"dos.library\"",
    );
    assert_eq!(assemble_library_call(&root.0, &full_name), expected);
}

#[test]
#[ignore = "requires FS-UAE and a current native executable"]
fn amigaos_library_calls_match_explicit_instructions_fs_uae() {
    check_amigaos_calls_fs_uae(
        "amigaos-library-calls",
        LIBRARY_CALL_SOURCE,
        &explicit_library_calls(),
        &[
            "calls.asm",
            "dos.asm",
            "dos_calls.i",
            "dos_declarations.i",
            "exec.asm",
            "timer.asm",
        ],
    );
}

#[test]
#[ignore = "requires FS-UAE and a current native executable"]
fn amigaos_borrowed_dos_calls_match_explicit_instructions_fs_uae() {
    check_amigaos_calls_fs_uae(
        "amigaos-borrowed-dos-calls",
        BORROWED_DOS_CALLS,
        &explicit_borrowed_dos_calls(),
        &[
            "dos_interface.asm",
            "dos_declarations.i",
            "dos_borrowed_calls.i",
        ],
    );
}

#[test]
#[ignore = "requires FS-UAE and a current native executable"]
fn amigaos_open_library_arguments_match_explicit_instructions_fs_uae() {
    check_amigaos_calls_fs_uae(
        "amigaos-open-library-arguments",
        OPEN_LIBRARY_CALLS,
        &explicit_open_library_calls(),
        &["exec.asm"],
    );
}

fn check_amigaos_calls_fs_uae(name: &str, source: &str, explicit: &str, modules: &[&str]) {
    use crate::fs_uae_smoke::{
        run_prebuilt_compact_cli_case_from_env, FsUaeSmokeOutcome, OpforgeNativeCliGuestFile,
        OpforgeNativeCliPackageMode, OpforgeNativeCliParityCase, OpforgeNativeCliProof,
    };
    let root = scratch();
    let expected = assemble_library_call(&root.0, explicit);
    let workspace = workspace_root();
    let module_root = workspace.join(AMIGAOS_MODULES);
    let packages = crate::native_package_build::test_family_packages(&["motorola68000"]);
    let sources = modules
        .iter()
        .map(|name| {
            (
                format!("libraries/{name}"),
                fs::read(module_root.join(name)).unwrap(),
            )
        })
        .collect::<Vec<_>>();
    let mut files = vec![OpforgeNativeCliGuestFile {
        relative_path: "main.asm",
        bytes: source.as_bytes(),
    }];
    files.extend(
        sources
            .iter()
            .chain(&packages)
            .map(|(name, bytes)| OpforgeNativeCliGuestFile {
                relative_path: name,
                bytes,
            }),
    );
    let case = OpforgeNativeCliParityCase {
        name,
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(source.as_bytes()),
        command_template: Some("Work:main.asm -M Work:libraries -P Work:cpu-support --quiet"),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/call.hunk",
            rust_oracle: &expected,
        },
    };
    let image =
        fs::read(std::env::var_os("OPFORGE_HUNK_IMAGE").expect("current native executable"))
            .unwrap();
    let FsUaeSmokeOutcome::Completed { runs } =
        run_prebuilt_compact_cli_case_from_env(&workspace, &case, &image).unwrap()
    else {
        panic!("fresh native execution required");
    };
    assert_eq!(runs.len(), 1);
    let run = &runs[0];
    assert!(
        run.protocol_completed && run.success && run.exit_code == Some(0),
        "protocol={}, exit={:?}, stdout={:?}, stderr={:?}",
        run.protocol_completed,
        run.exit_code,
        run.stdout,
        run.stderr
    );
}
