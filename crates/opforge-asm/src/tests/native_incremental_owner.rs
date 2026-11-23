//! Native explicit incremental session and image ownership contract.
use super::native_iterable_loops::scratch;
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};

fn build_probe(root: &Path, dir: &Path, name: &str) -> Vec<u8> {
    let input = dir.join(format!("{name}.asm"));
    fs::copy(
        root.join(format!(
            "native/motorola68000/amigaos/tests/assembler/{name}.asm"
        )),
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
    fs::read(dir.join(format!("{}.hunk", name.replace('_', "-")))).unwrap()
}

#[test]
fn native_incremental_owner_host_assembles() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    assert!(!build_probe(&root, &dir.0, "incremental_probe").is_empty());
}

#[test]
#[ignore = "requires FS-UAE; cache reopen, explicit sessions and image transfer"]
fn native_incremental_owner_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let image = build_probe(&root, &dir.0, "incremental_probe");
    let expected = [b'I', b'C', b'R', b'1', 0, 0, 0, 0];
    let artifacts = [
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/output.bin",
            rust_oracle: &expected,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/incremental-owner-cache/stale.ofi",
            rust_oracle: b"unrequested stale metadata",
        },
    ];
    let case = OpforgeNativeCliParityCase {
        name: "native-incremental-owner-component",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(b""),
        command_template: Some(""),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &[
            OpforgeNativeCliGuestFile {
                relative_path: "incremental-owner-root.asm",
                bytes: b".byte 1\n",
            },
            OpforgeNativeCliGuestFile {
                relative_path: "incremental-owner-cache/stale.ofi",
                bytes: b"unrequested stale metadata",
            },
        ],
        proof: OpforgeNativeCliProof::ExactArtifacts(&artifacts),
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh incremental owner probe");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required");
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].protocol_completed && runs[0].success);
    assert_eq!(runs[0].exit_code, Some(0));
    assert_eq!(
        runs[0]
            .captured_artifacts
            .get(Path::new("Work/output.bin"))
            .map(Vec::as_slice),
        Some(expected.as_slice())
    );
}

#[test]
fn native_incremental_origin_guards_host_assembles() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    assert!(!build_probe(&root, &dir.0, "incremental_guards_probe").is_empty());
}

#[test]
#[ignore = "requires FS-UAE; direct sparse-guard completeness and corruption controls"]
fn native_incremental_origin_guards_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let image = build_probe(&root, &dir.0, "incremental_guards_probe");
    let expected = [b'O', b'G', b'R', b'1', 0, 0, 0, 0];
    let case = OpforgeNativeCliParityCase {
        name: "native-incremental-origin-guards-component",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(b""),
        command_template: Some(""),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &[],
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/output.bin",
            rust_oracle: &expected,
        },
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh direct origin-guard probe completion");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required")
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].protocol_completed && runs[0].success);
    assert_eq!(runs[0].exit_code, Some(0));
    assert_eq!(
        runs[0].verified_output.as_deref(),
        Some(expected.as_slice())
    );
}

fn report_layout_cases() -> Vec<super::native_source_cases::Case> {
    ["68020", "6502"]
        .into_iter()
        .map(|cpu| {
            let source = format!(
                r#".module main
.cpu {cpu}
PREFIX={{$63,$61,$63,$68,$65,$3a,$20}}
MIDDLE={{$20,$6f,$6b}}
DIGITS=32/4
Text .struct
Prefix .res .len(PREFIX)
Value .res DIGITS
Middle .res .len(MIDDLE)
Newline .byte ?
.endstruct
TEXT_BYTES=Text.Newline+1
State .struct
Header .long ?
Report .res (TEXT_BYTES+3)&$fffffffc
Tail .long ?
.endstruct
.org $1000
.byte Text.Value,Text.Newline,TEXT_BYTES,State.Report,State.Tail
.for reportByte in PREFIX
.byte reportByte
.endfor
.for DIGITS
.byte $30
.endfor
.for reportByte in MIDDLE
.byte reportByte
.endfor
.byte 10
.endmodule
"#
            );
            let mut expected = vec![7, 18, 19, 4, 24];
            expected.extend_from_slice(b"cache: 00000000 ok\n");
            super::native_source_cases::Case {
                name: format!("compile-time-report-layout-{cpu}"),
                cpu: cpu.into(),
                files: vec![("entry.asm", source)],
                expected: Some(expected),
            }
        })
        .collect()
}

#[test]
fn native_incremental_report_layout_rust_oracle() {
    for case in report_layout_cases() {
        let dir = scratch();
        assert_eq!(
            super::native_active_includes::live_oracle(&dir.0, &case.files),
            case.expected.unwrap(),
            "{}",
            case.name
        );
    }
}

#[test]
#[ignore = "requires FS-UAE; compile-time byte-list lengths in reusable struct extents"]
fn native_incremental_report_layout_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let image = match std::env::var_os("OPFORGE_INCREMENTAL_IMAGE") {
        Some(path) => fs::read(path).expect("frozen incremental CLI image"),
        None => super::native_iterable_loops::build_image(&root, &dir.0),
    };
    super::native_source_cases::run_source_language_batch(&root, &image, &report_layout_cases(), 2);
}
