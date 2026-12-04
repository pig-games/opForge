//! Exercise the Native engine's public entry point and the CLI on the same Native input.
use super::native_iterable_loops::scratch;
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};

const SAMPLE: &str = r#".module sample
.cpu 68020
.section code, kind=code
    moveq #42,d0
    rts
.endsection
.output "build/sample.hunk", format=hunk, sections=code
.endmodule
"#;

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

    let archive_path = dir.0.join("libopforge.lib");
    if let Some(path) = std::env::var_os("OPFORGE_NATIVE_ASSEMBLE_API_ARCHIVE") {
        fs::copy(path, &archive_path).expect("current static engine archive");
    } else {
        let producer = workspace.join("native/motorola68000/libraries/opforge.asm");
        assemble(
            &dir.0,
            &producer,
            &modules,
            &["-D", "OPFORGE_BUILD_LIBOPFORGE"],
        );
        fs::rename(dir.0.join("build/libopforge.lib"), &archive_path).unwrap();
    }
    let archive = fs::read(&archive_path).unwrap();

    let caller_source =
        workspace.join("crates/opforge-asm/tests/fixtures/native_assemble_caller.asm");
    let source_bytes = fs::read(&caller_source).unwrap();
    // Only the archive, API declarations, and package catalog are needed to
    // link the caller. Build from the same directory layout used in the guest.
    fs::create_dir(dir.0.join("assembler")).unwrap();
    fs::create_dir(dir.0.join("packages")).unwrap();
    let api = fs::read(modules.join("assembler/api.asm")).unwrap();
    let catalog = fs::read(modules.join("packages/catalog.i")).unwrap();
    fs::write(dir.0.join("assembler/api.asm"), &api).unwrap();
    fs::write(dir.0.join("packages/catalog.i"), &catalog).unwrap();
    let caller_input = dir.0.join("caller.asm");
    fs::write(&caller_input, &source_bytes).unwrap();
    assemble(&dir.0, &caller_input, &dir.0, &[]);
    let caller = fs::read(dir.0.join("caller.hunk")).unwrap();

    let sample = dir.0.join("sample.asm");
    fs::write(&sample, SAMPLE).unwrap();
    assemble(&dir.0, &sample, &dir.0, &[]);
    let oracle = fs::read(dir.0.join("build/sample.hunk")).unwrap();
    let packages = crate::native_package_build::test_family_packages(&["motorola68000"]);
    let mut files = vec![
        OpforgeNativeCliGuestFile {
            relative_path: "caller.asm",
            bytes: &source_bytes,
        },
        OpforgeNativeCliGuestFile {
            relative_path: "assembler/api.asm",
            bytes: &api,
        },
        OpforgeNativeCliGuestFile {
            relative_path: "packages/catalog.i",
            bytes: &catalog,
        },
        OpforgeNativeCliGuestFile {
            relative_path: "libopforge.lib",
            bytes: &archive,
        },
        OpforgeNativeCliGuestFile {
            relative_path: "sample.asm",
            bytes: SAMPLE.as_bytes(),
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
            relative_path: "Work/caller.rc",
            rust_oracle: b"0\n",
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/caller.hunk",
            rust_oracle: &caller,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/cli.rc",
            rust_oracle: b"0\n",
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/cli.hunk",
            rust_oracle: &oracle,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/api-first.hunk",
            rust_oracle: &oracle,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/api-second.hunk",
            rust_oracle: &oracle,
        },
    ];
    let case = OpforgeNativeCliParityCase {
        name: "native-assemble-api-caller",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(b""),
        command_template: Some(
            "Work:sample.asm --cpu 68020 --hunk cli.hunk -P Work:cpu-support --quiet\n\
             Echo $RC >Work:cli.rc\n\
             Work:build/opforge Work:caller.asm -P Work:cpu-support --quiet >Work:caller.stdout\n\
             Echo $RC >Work:caller.rc\n\
             Work:caller.hunk",
        ),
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
    assert!(runs[0].protocol_completed && runs[0].exit_code == Some(0) && runs[0].success);
    eprintln!(
        "Native linked the archive caller byte-for-byte ({} bytes); CLI and both API calls matched the {}-byte live Rust Hunk",
        caller.len(), oracle.len()
    );
}
