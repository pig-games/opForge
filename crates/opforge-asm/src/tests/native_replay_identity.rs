//! Emission ownership differs from an imported macro's definition origin.
use super::native_iterable_loops::{build_image, oracle_with_module_roots, scratch};
use super::*;

const ROOT: &str = ".module proof.main\n.cpu 68020\n.use proof.worker as worker\n.use proof.late as late\n.worker.emit\n.byte late.VALUE\n.endmodule\n";
const WORKER: &str = ".module proof.worker\n.cpu 68020\n.pub\nemit .macro\n.incbin \"payload.bin\"\n.endmacro\n.endmodule\n";
const LATE: &str = ".module proof.late\n.cpu 68020\n.pub\nVALUE .const 7\n.endmodule\n";
const ORIGINAL: &[u8] = &[0x11, 0x22, 0x33, 0x44];
const CHANGED: &[u8] = &[0x55, 0x66, 0x77, 0x88];

fn oracle(asset: &[u8]) -> Vec<u8> {
    let dir = scratch();
    fs::create_dir_all(dir.0.join("library")).unwrap();
    fs::write(dir.0.join("library/worker.asm"), WORKER).unwrap();
    fs::write(dir.0.join("library/z_late.asm"), LATE).unwrap();
    fs::write(dir.0.join("library/payload.bin"), asset).unwrap();
    // No include search path points at library: the asset is definition-relative.
    oracle_with_module_roots(&dir.0, ROOT, &["library"]).expect("live imported-macro asset oracle")
}

#[test]
fn native_replay_identity_rust_oracles() {
    assert_eq!(oracle(ORIGINAL), [0x11, 0x22, 0x33, 0x44, 7]);
    assert_eq!(oracle(CHANGED), [0x55, 0x66, 0x77, 0x88, 7]);
}

#[test]
#[ignore = "requires FS-UAE; definition-relative assets in published private templates"]
fn native_replay_identity_fs_uae() {
    run(false);
}

#[test]
#[ignore = "requires fresh FS-UAE; reference modules preserve macro definition origin"]
fn native_replay_identity_reference_fs_uae() {
    run(true);
}

fn run(reference: bool) {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_REPLAY_IDENTITY_IMAGE")
        .map(|path| fs::read(path).expect("explicit current native image"))
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let (package_path, package) =
        crate::native_package_build::test_cpu_package("motorola68000", "m68020");
    let (common_path, common) = crate::native_package_build::test_common_package("motorola68000");
    let original = oracle(ORIGINAL);
    let changed = oracle(CHANGED);
    let files = [
        ("entry.asm", ROOT.as_bytes()),
        ("library/worker.asm", WORKER.as_bytes()),
        ("library/z_late.asm", LATE.as_bytes()),
        ("library/payload.bin", ORIGINAL),
        ("changed.bin", CHANGED),
        (package_path.as_str(), package.as_slice()),
        (common_path.as_str(), common.as_slice()),
    ]
    .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
        relative_path,
        bytes,
    });
    let invoke = "Work:build/opforge Work:entry.asm -M Work:library --package-path Work:cpu-support --bin Work:out.bin --incremental-dir Work:cache --capture-dir Work:scratch";
    // End with a real command so the runner's redirects cannot create a bare
    // Shell input line. Each phase has its own status and output assertion.
    let mut command = format!(
        "Work:entry.asm -M Work:library --package-path Work:cpu-support --bin Work:out.bin --incremental-dir Work:cache --capture-dir Work:scratch --rebuild >Work:cold.stdout\nEcho $RC >Work:cold.rc\nC:Copy Work:out.bin Work:cold.bin\n{invoke} >Work:warm.stdout\nEcho $RC >Work:warm.rc\nC:Copy Work:out.bin Work:warm.bin\nC:Wait 2 SECS\nC:Copy Work:changed.bin Work:library/payload.bin\nEcho $RC >Work:asset-copy.rc\n{invoke} >Work:edited.stdout\nEcho $RC >Work:edited.rc\nC:Type Work:edited.stdout"
    );
    if reference {
        command = command.replace(
            "--capture-dir Work:scratch",
            "--capture-dir Work:scratch --reference-modules",
        );
    }
    let artifacts = [
        ("Work/cold.bin", original.as_slice()),
        ("Work/warm.bin", original.as_slice()),
        ("Work/out.bin", changed.as_slice()),
        ("Work/cold.rc", &b"0\n"[..]),
        ("Work/warm.rc", &b"0\n"[..]),
        ("Work/asset-copy.rc", &b"0\n"[..]),
        ("Work/edited.rc", &b"0\n"[..]),
    ]
    .map(
        |(relative_path, rust_oracle)| OpforgeNativeCliExpectedArtifact {
            relative_path,
            rust_oracle,
        },
    );
    let case = OpforgeNativeCliParityCase {
        name: "replay-owner-and-definition-origin",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(ROOT.as_bytes()),
        command_template: Some(&command),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifacts(&artifacts),
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh replay identity and asset edit");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required");
    };
    assert_eq!(runs.len(), 1);
    let run = &runs[0];
    assert!(run.protocol_completed && run.success && run.exit_code == Some(0));
    if reference {
        return;
    }
    let counts = |phase| {
        let path = PathBuf::from(format!("Work/{phase}.stdout"));
        let text = std::str::from_utf8(&run.captured_artifacts[&path]).unwrap();
        super::native_incremental::counters(text)
    };
    // Worker exports a template and late a constant. Root file effects use
    // shared replay. Editing the emitted asset must not rebuild either provider.
    assert_eq!(counts("cold"), (0, 2));
    assert_eq!(counts("warm"), (2, 0));
    assert_eq!(counts("edited"), (2, 0));
}
