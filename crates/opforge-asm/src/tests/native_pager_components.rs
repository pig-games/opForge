//! Shared pager ownership, transport failure and lexical lifetime controls.
use super::native_iterable_loops::scratch;
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};

fn build_probe(dir: &Path, fault: bool) -> (Vec<u8>, String) {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let mut native = root.join("native/motorola68000/amigaos");
    let name = if fault {
        "paged_store_fault_harness.asm"
    } else {
        "pager_components_harness.asm"
    };
    let source = fs::read_to_string(native.join("tests/assembler").join(name)).unwrap();
    if fault {
        let snapshot = dir.join("fault-native");
        super::native_lexical_names::copy_tree(&native, &snapshot);
        let module = snapshot.join("platform/paged_store.asm");
        let text = fs::read_to_string(&module).unwrap();
        let needle = "\tjsr memory.reserveExact\n";
        assert_eq!(
            text.matches(needle).count(),
            1,
            "one payload allocation boundary"
        );
        let text = text.replacen(needle, "\tbsr.w payloadAllocationFault\n", 1);
        let fault_code = r#"
    .priv
    .section code, kind=code
payloadAllocationFault .block
    addq.l #1, PayloadAllocationCalls
    cmpi.l #2, PayloadAllocationCalls
    bne.w retry
    moveq #1, d0
    rts
retry
    jmp memory.reserveExact
    .bend  ; payloadAllocationFault
    .endsection
    .section bss, kind=bss
    .align 4
PayloadAllocationCalls .res long, 1
    .endsection
"#;
        assert_eq!(text.matches("\t.endmodule").count(), 1);
        fs::write(
            &module,
            text.replace("\t.endmodule", &format!("{fault_code}\t.endmodule")),
        )
        .unwrap();
        native = snapshot;
    }
    let input = dir.join("entry.asm");
    fs::write(&input, &source).unwrap();
    let cli = Cli::parse_from([
        "opforge".to_owned(),
        input.to_string_lossy().into_owned(),
        "--cpu".into(),
        "68020".into(),
        "-M".into(),
        native.to_string_lossy().into_owned(),
        "-I".into(),
        native.to_string_lossy().into_owned(),
        "-I".into(),
        native.join("debug").to_string_lossy().into_owned(),
    ]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.to_path_buf());
    run_with_validated_cli_with_context(&cli, &config).unwrap();
    let output = if fault {
        "paged-store-fault.hunk"
    } else {
        "pager-components.hunk"
    };
    (fs::read(dir.join(output)).unwrap(), source)
}

#[test]
fn native_pager_components_host_assembles() {
    for fault in [false, true] {
        assert!(!build_probe(&scratch().0, fault).0.is_empty());
    }
}

#[test]
#[ignore = "requires FS-UAE; shared paging and independent lexical retirement"]
fn native_pager_components_fs_uae() {
    native_run(false);
}

#[test]
#[ignore = "requires FS-UAE; failed second payload allocation preserves prior rows"]
fn native_pager_allocation_failure_fs_uae() {
    native_run(true);
}

fn native_run(fault: bool) {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let (image, source) = build_probe(&dir.0, fault);
    let expected = if fault { vec![0x5a] } else { vec![0; 20] };
    let path = if fault {
        "Work/paged-store-fault.bin"
    } else {
        "Work/pager-components.bin"
    };
    let case = OpforgeNativeCliParityCase {
        name: if fault {
            "pager-allocation-failure"
        } else {
            "pager-and-lexical-ownership"
        },
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(source.as_bytes()),
        command_template: Some(""),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &[],
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: path,
            rust_oracle: &expected,
        },
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh native pager completion");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("native execution required")
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].success && runs[0].protocol_completed && runs[0].exit_code == Some(0));
    assert_eq!(
        runs[0].verified_output.as_deref(),
        Some(expected.as_slice())
    );
}
