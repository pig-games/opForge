//! The CLI preserves the physical token-capacity failure and its source column.
use super::native_iterable_loops::{build_image, oracle, scratch};
use super::*;

#[test]
#[ignore = "requires fresh FS-UAE; physical tokenizer capacity and retained diagnostic"]
fn native_tokenizer_capacity_diagnostic_fs_uae() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let image = build_image(&root, &dir.0);
    for count in [31, 32] {
        let operands = vec!["1"; count].join(",");
        let source = format!(".cpu 68020\n.byte {operands}\n");
        let expected = oracle(&dir.0, &source).expect("live source is valid Rust assembly");
        assert_eq!(expected, vec![1; count]);
        let proof = if count == 31 {
            OpforgeNativeCliProof::ExactArtifact {
                relative_path: "Work/out.bin",
                rust_oracle: &expected,
            }
        } else {
            // Dot + name + 31 values and their following commas fill 64 slots.
            // The 32nd value starts at zero-based byte 68, column 69 ($45).
            OpforgeNativeCliProof::ExpectedFailureContaining(
                "tokenizer: status $00000002, column $00000045",
            )
        };
        let files = [OpforgeNativeCliGuestFile {
            relative_path: "entry.asm",
            bytes: source.as_bytes(),
        }];
        let case = OpforgeNativeCliParityCase {
            name: "tokenizer-capacity",
            cpu_override: "68020",
            extra_assembly_defines: &[],
            source_override: Some(source.as_bytes()),
            command_template: Some("Work:entry.asm --bin Work:out.bin"),
            package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
            extra_guest_files: &files,
            proof,
        };
        let result =
            crate::fs_uae_smoke::run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
                .expect("fresh tokenizer capacity boundary");
        let FsUaeSmokeOutcome::Completed { runs } = result else {
            panic!("real native completion required");
        };
        assert_eq!(runs.len(), 1);
        assert!(
            runs[0].protocol_completed
                && runs[0].exit_code == Some(if count == 31 { 0 } else { 20 }),
            "{}\n{}",
            runs[0].stdout,
            runs[0].stderr
        );
    }
}
