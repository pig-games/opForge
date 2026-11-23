//! Native capture relocation, source destruction and independent replay ownership.
//! Replaces the retired OPFORGE_CAPTURE_REPLAY_TEST driver injection. Manifest
//! full-byte and complex macro-condition proofs remain in binary_source_capture.
//! This small resident-chunk proof does not cover file-backed eviction or poison
//! every complex manifest case.
use super::native_iterable_loops::scratch;
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};
use vm::runtime_model_core::RuntimeModelCore;

fn build_probe(root: &Path, dir: &Path) -> Vec<u8> {
    let core = RuntimeModelCore::from_registry(&engine::build_default_asm_registry()).unwrap();
    let pipeline = core.resolve_pipeline("m68020", None).unwrap();
    let package = crate::native_runtime_package::prepare_package(&core, &pipeline).unwrap();
    fs::write(dir.join("replay_owner_package.bin"), package).unwrap();
    let input = dir.join("replay_owner_probe.asm");
    fs::copy(
        root.join("native/motorola68000/amigaos/tests/assembler/replay_owner_probe.asm"),
        &input,
    )
    .unwrap();
    let native = root.join("native/motorola68000/amigaos");
    let cli = Cli::parse_from([
        "opforge".to_owned(),
        input.to_string_lossy().into_owned(),
        "-M".to_owned(),
        native.to_string_lossy().into_owned(),
        "-I".to_owned(),
        native.to_string_lossy().into_owned(),
        "-I".to_owned(),
        native.join("debug").to_string_lossy().into_owned(),
    ]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.to_path_buf());
    run_with_validated_cli_with_context(&cli, &config).unwrap();
    fs::read(dir.join("replay-owner-probe.hunk")).unwrap()
}

#[test]
fn native_replay_owner_host_assembles() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    assert!(!build_probe(&root, &dir.0).is_empty());
}

#[test]
#[ignore = "requires FS-UAE; capture relocation, source destruction and replay ownership"]
fn native_replay_owner_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let image = build_probe(&root, &dir.0);
    // The small fixture occupies one resident capture chunk. Native code
    // verifies a distinct live replacement, frees the old allocation, poisons
    // every physical source byte and releases capture frontend/line storage
    // before either replay begins. These witnesses require those actions to run.
    let source_lines = [
        ".module leaf",
        ".section code,kind=code",
        ".byte $2a",
        ".endsection",
        ".endmodule",
    ];
    let poisoned_bytes = source_lines
        .iter()
        .map(|line| line.len() as u32)
        .sum::<u32>();
    let mut expected = b"CRP1".to_vec();
    expected.extend_from_slice(&0u32.to_be_bytes());
    expected.extend_from_slice(&1u32.to_be_bytes());
    expected.extend_from_slice(&poisoned_bytes.to_be_bytes());
    let source =
        fs::read(root.join("native/motorola68000/amigaos/tests/assembler/replay_owner_probe.asm"))
            .unwrap();
    let case = OpforgeNativeCliParityCase {
        name: "native-replay-owner-component",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(&source),
        command_template: Some(""),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &[],
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/output.bin",
            rust_oracle: &expected,
        },
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh capture/replay owner probe");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required");
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].protocol_completed && runs[0].success);
    assert_eq!(runs[0].exit_code, Some(0));
    assert_eq!(
        runs[0].verified_output.as_deref(),
        Some(expected.as_slice())
    );
}
