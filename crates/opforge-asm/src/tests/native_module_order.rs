//! Native program planning, synchronous publication, failure ownership and replay.
use super::native_iterable_loops::scratch;
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};
use vm::runtime_model_core::RuntimeModelCore;

const ROOT_SOURCE: &[u8] = b".module main\n.use leaf with (PARAM=7)\n.byte 1\n.endmodule\n";
const MISSING_SOURCE: &[u8] = b".module broken\n.use absent\n.endmodule\n";
const LEAF_SOURCE: &[u8] =
    b"\n; publication provenance\n.module leaf\n.include \"order-body.i\"\n.endmodule\n";

fn build_probe(root: &Path, dir: &Path, stream: u32) -> Vec<u8> {
    fs::write(
        dir.join("module_order_fixture.i"),
        format!(
            "PROBE_STREAM = {stream}\nMISSING_EOF_LINE = {}\n",
            MISSING_SOURCE.iter().filter(|&&byte| byte == b'\n').count() + 1
        ),
    )
    .unwrap();
    let core = RuntimeModelCore::from_registry(&engine::build_default_asm_registry()).unwrap();
    let pipeline = core.resolve_pipeline("m68020", None).unwrap();
    let package = crate::native_runtime_package::prepare_package(&core, &pipeline).unwrap();
    fs::write(dir.join("module_order_package.bin"), package).unwrap();
    let input = dir.join("module_order_probe.asm");
    fs::copy(
        root.join("native/motorola68000/amigaos/tests/assembler/module_order_probe.asm"),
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
    fs::read(dir.join("module-order-probe.hunk")).unwrap()
}

#[test]
fn native_module_order_host_assembles() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    for stream in [1, 0] {
        assert!(!build_probe(&root, &dir.0, stream).is_empty());
    }
}

#[test]
#[ignore = "requires FS-UAE; real discovery/configuration/acquisition and acknowledgement"]
fn native_module_order_fs_uae() {
    run_probe(1, "native-module-order-component");
}

#[test]
#[ignore = "requires FS-UAE; sealed residual requests and configuration retirement"]
fn native_module_order_sealed_fs_uae() {
    run_probe(0, "native-module-order-sealed-component");
}

fn run_probe(stream: u32, name: &'static str) {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let image = build_probe(&root, &dir.0, stream);
    let expected = [b'M', b'O', b'R', b'1', 0, 0, 0, 0, 0, 0, 0, 2, 0, 0, 0, 2];
    let case = OpforgeNativeCliParityCase {
        name,
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(b""),
        command_template: Some(""),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &[
            OpforgeNativeCliGuestFile {
                relative_path: "order-entry.asm",
                bytes: ROOT_SOURCE,
            },
            OpforgeNativeCliGuestFile {
                relative_path: "order-leaf.asm",
                bytes: LEAF_SOURCE,
            },
            OpforgeNativeCliGuestFile {
                relative_path: "order-body.i",
                bytes: b".byte PARAM\n",
            },
            OpforgeNativeCliGuestFile {
                relative_path: "order-missing.asm",
                bytes: MISSING_SOURCE,
            },
        ],
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/output.bin",
            rust_oracle: &expected,
        },
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh module order owner probe");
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
