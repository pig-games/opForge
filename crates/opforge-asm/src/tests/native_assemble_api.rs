//! Compare the static and Exec library entry points with the CLI and live Rust.
use super::native_iterable_loops::scratch;
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};

const SAMPLE: &str = r#".module sample
.cpu 68020
.section code, kind=code
    bsr.s answer
    rts
answer .block
    moveq #42,d0
    rts
.bend
.endsection
.output "build/sample.hunk", format=hunk, sections=code
.endmodule
"#;
const BINARY_SAMPLE: &str = r#".module sample_bin
.cpu 68020
.org $1000
    moveq #42,d0
    rts
.endmodule
"#;
const DYNAMIC_DEFINE: &str = "OPFORGE_USE_DYNAMIC_LIBRARY";

fn assemble(dir: &Path, input: &Path, modules: &Path, options: &[&str]) {
    let mut args = vec![
        "opforge",
        input.to_str().unwrap(),
        "-M",
        modules.to_str().unwrap(),
        "-I",
        modules.to_str().unwrap(),
        "-I",
        dir.to_str().unwrap(),
    ];
    args.extend_from_slice(options);
    let cli = Cli::parse_from(args);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.to_path_buf());
    run_with_validated_cli_with_context(&cli, &config).unwrap();
}

#[test]
#[ignore = "requires configured FS-UAE and a current Native executable"]
fn native_assemble_api_matches_cli_fs_uae() {
    let dir = scratch();
    let workspace = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let modules = workspace.join("native/motorola68000/amigaos");
    let libraries = workspace.join("native/motorola68000/libraries");
    let support = workspace.join("support/amigaos");

    let archive_path = dir.0.join("libopforge.lib");
    if let Some(path) = std::env::var_os("OPFORGE_NATIVE_ASSEMBLE_API_ARCHIVE") {
        fs::copy(path, &archive_path).expect("current static engine archive");
    } else {
        let producer = libraries.join("opforge.asm");
        assemble(
            &dir.0,
            &producer,
            &modules,
            &["-D", "OPFORGE_BUILD_LIBOPFORGE"],
        );
        fs::rename(dir.0.join("build/libopforge.lib"), &archive_path).unwrap();
    }
    let archive = fs::read(&archive_path).unwrap();
    assemble(
        &dir.0,
        &libraries.join("opforge_library.asm"),
        &modules,
        &[
            "-M",
            libraries.to_str().unwrap(),
            "-M",
            support.to_str().unwrap(),
            "-I",
            support.to_str().unwrap(),
        ],
    );
    let library = fs::read(dir.0.join("opforge.library")).unwrap();

    let caller_source =
        workspace.join("crates/opforge-asm/tests/fixtures/native_assemble_caller.asm");
    let source_bytes = fs::read(&caller_source).unwrap();
    // Both callers use the same request declarations, catalog and source input.
    fs::create_dir(dir.0.join("assembler")).unwrap();
    fs::create_dir(dir.0.join("packages")).unwrap();
    let api = fs::read(modules.join("assembler/api.asm")).unwrap();
    let catalog = fs::read(modules.join("packages/catalog.i")).unwrap();
    let exec = fs::read(modules.join("platform/libraries/exec.asm")).unwrap();
    let interface = fs::read(modules.join("assembler/library_interface.asm")).unwrap();
    fs::write(dir.0.join("assembler/api.asm"), &api).unwrap();
    fs::write(dir.0.join("packages/catalog.i"), &catalog).unwrap();
    fs::write(dir.0.join("exec.asm"), &exec).unwrap();
    fs::write(dir.0.join("opforge_interface.asm"), &interface).unwrap();
    let caller_input = dir.0.join("caller.asm");
    fs::write(&caller_input, &source_bytes).unwrap();
    assemble(&dir.0, &caller_input, &dir.0, &[]);
    let caller = fs::read(dir.0.join("caller.hunk")).unwrap();
    assemble(&dir.0, &caller_input, &dir.0, &["-D", DYNAMIC_DEFINE]);
    let dynamic_caller = fs::read(dir.0.join("dynamic-caller.hunk")).unwrap();

    let sample = dir.0.join("sample.asm");
    fs::write(&sample, SAMPLE).unwrap();
    assemble(&dir.0, &sample, &dir.0, &[]);
    let oracle = fs::read(dir.0.join("build/sample.hunk")).unwrap();
    let binary_sample = dir.0.join("sample_bin.asm");
    fs::write(&binary_sample, BINARY_SAMPLE).unwrap();
    assemble(&dir.0, &binary_sample, &dir.0, &["--bin", "sample.bin"]);
    let binary_oracle = fs::read(dir.0.join("sample.bin")).unwrap();
    assert!(!binary_oracle.is_empty());
    let packages = crate::native_package_build::test_family_packages(&["motorola68000"]);
    let guest_inputs: &[(&str, &[u8])] = &[
        ("caller.asm", &source_bytes),
        ("assembler/api.asm", &api),
        ("packages/catalog.i", &catalog),
        ("exec.asm", &exec),
        ("opforge_interface.asm", &interface),
        ("libopforge.lib", &archive),
        ("opforge.library", &library),
        ("sample.asm", SAMPLE.as_bytes()),
        ("sample_bin.asm", BINARY_SAMPLE.as_bytes()),
    ];
    let mut files: Vec<_> = guest_inputs
        .iter()
        .copied()
        .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
            relative_path,
            bytes,
        })
        .collect();
    files.extend(
        packages
            .iter()
            .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
                relative_path,
                bytes,
            }),
    );
    let mut expected = [
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/caller.hunk",
            rust_oracle: &caller,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/dynamic-caller.hunk",
            rust_oracle: &dynamic_caller,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/api.bin",
            rust_oracle: &binary_oracle,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/dynamic.bin",
            rust_oracle: &binary_oracle,
        },
    ]
    .to_vec();
    for path in [
        "Work/cli.hunk",
        "Work/api-first.hunk",
        "Work/api-second.hunk",
        "Work/dynamic-first.hunk",
        "Work/dynamic-second.hunk",
    ] {
        expected.push(OpforgeNativeCliExpectedArtifact {
            relative_path: path,
            rust_oracle: &oracle,
        });
    }
    for path in [
        "Work/cli.rc",
        "Work/static-build.rc",
        "Work/caller.rc",
        "Work/dynamic-build.rc",
        "Work/dynamic-caller.rc",
    ] {
        expected.push(OpforgeNativeCliExpectedArtifact {
            relative_path: path,
            rust_oracle: b"0\n",
        });
    }
    let command = format!(
        "Work:sample.asm --cpu 68020 --hunk cli.hunk -P Work:cpu-support --quiet\n\
         Echo $RC >Work:cli.rc\n\
         Work:build/opforge Work:caller.asm -P Work:cpu-support --quiet >Work:caller.stdout\n\
         Echo $RC >Work:static-build.rc\n\
         Work:caller.hunk\n\
         Echo $RC >Work:caller.rc\n\
         Work:build/opforge Work:caller.asm -D {DYNAMIC_DEFINE} -P Work:cpu-support --quiet >Work:dynamic-caller.stdout\n\
         Echo $RC >Work:dynamic-build.rc\n\
         Work:dynamic-caller.hunk\n\
         Echo $RC >Work:dynamic-caller.rc\n\
         C:Type Work:dynamic-caller.stdout"
    );
    let case = OpforgeNativeCliParityCase {
        name: "native-assemble-api-caller",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(b""),
        command_template: Some(&command),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifacts(&expected),
    };
    let path =
        std::env::var_os("OPFORGE_NATIVE_ASSEMBLE_API_IMAGE").expect("current Native executable");
    let image = fs::read(path).unwrap();
    let FsUaeSmokeOutcome::Completed { runs } =
        run_prebuilt_compact_cli_case_from_env(&workspace, &case, &image).unwrap()
    else {
        panic!("fresh Native caller execution required");
    };
    assert_eq!(runs.len(), 1);
    let run = &runs[0];
    assert!(
        run.protocol_completed && run.exit_code == Some(0) && run.success,
        "protocol={}, exit={:?}, stdout={:?}, stderr={:?}",
        run.protocol_completed,
        run.exit_code,
        run.stdout,
        run.stderr
    );
    if let Some(memory) = run
        .captured_artifacts
        .get(Path::new("Work/guest-memory.txt"))
    {
        eprint!("{}", String::from_utf8_lossy(memory));
    }
    eprintln!(
        "Static and dynamic callers matched the live Rust Hunk ({} bytes) and BIN ({} bytes); opforge.library is {} bytes",
        oracle.len(), binary_oracle.len(), library.len()
    );
}
