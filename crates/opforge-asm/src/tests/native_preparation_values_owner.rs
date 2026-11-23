//! Focused real-native preparation value owner lifecycle and reserve failure.
use super::native_iterable_loops::scratch;
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};

fn build_probe(dir: &Path, fault: bool) -> (Vec<u8>, String) {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let mut native = root.join("native/motorola68000/amigaos");
    let mut source =
        fs::read_to_string(native.join("tests/assembler/preparation_values_owner.asm")).unwrap();
    if fault {
        // Fault only the copied owner's existing-cell growth allocation. The
        // production module and its scope caller carry no test selection flag.
        let snapshot = dir.join("fault-native");
        super::native_lexical_names::copy_tree(&native, &snapshot);
        let module = snapshot.join("assembler/symbols/preparation_values.asm");
        let text = fs::read_to_string(&module).unwrap();
        let needle = "\tlea State.Cells(a1), a0\n\tjsr memory.reserve\n";
        assert_eq!(
            text.matches(needle).count(),
            1,
            "one numeric-cell reserve boundary"
        );
        let text = text.replacen(
            needle,
            "\tlea State.Cells(a1), a0\n\tbsr.w cellAllocationFault\n",
            1,
        );
        let fault_code = r#"
    .priv
    .section code, kind=code
; One real growth failure after the first allocation, without publishing a cell.
cellAllocationFault .block
    tst.l CellAllocationFailed
    bne.w retry
    tst.l memory.Block.Capacity(a0)
    beq.w retry
    cmp.l memory.Block.Capacity(a0), d0
    bls.w retry
    move.l #1, CellAllocationFailed
    moveq #1, d0
    rts
retry
    jmp memory.reserve
    .bend ; cellAllocationFault
    .endsection
    .section bss, kind=bss
    .align 4
CellAllocationFailed .res long, 1
    .endsection
"#;
        assert_eq!(text.matches("\t.endmodule").count(), 1);
        fs::write(
            &module,
            text.replace("\t.endmodule", &format!("{fault_code}\t.endmodule")),
        )
        .unwrap();
        let declarations = source
            .lines()
            .filter(|line| {
                line.split_whitespace().collect::<Vec<_>>() == ["ExpectedFailure", ".long", "0"]
            })
            .collect::<Vec<_>>();
        assert_eq!(declarations.len(), 1, "one expected-failure declaration");
        let declaration = declarations[0];
        let value = declaration.rfind('0').unwrap();
        let mut replacement = declaration.to_owned();
        replacement.replace_range(value..value + 1, "1");
        source = source.replacen(declaration, &replacement, 1);
        native = snapshot;
    }
    let input = dir.join("entry.asm");
    fs::write(&input, &source).unwrap();
    let mut args = vec![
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
    ];
    for name in ["OPFORGE_DEBUG_CONTRACTS", "OPFORGE_MEMORY_TELEMETRY"] {
        args.extend(["--define".into(), name.into()]);
    }
    let cli = Cli::parse_from(args);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.to_path_buf());
    run_with_validated_cli_with_context(&cli, &config).unwrap();
    (
        fs::read(dir.join("preparation-values-owner.hunk")).unwrap(),
        source,
    )
}

#[test]
fn native_preparation_values_owner_host_assembles() {
    for fault in [false, true] {
        assert!(!build_probe(&scratch().0, fault).0.is_empty());
    }
}

#[test]
#[ignore = "requires FS-UAE; owner reserve rollback, durable snapshots and cleanup"]
fn native_preparation_values_owner_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let mut failures = Vec::new();
    for fault in [false, true] {
        // Keep later cases independent even if an earlier guest fails.
        if std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let dir = scratch();
            let (image, source) = build_probe(&dir.0, fault);
            let expected = [0x5a];
            let case = OpforgeNativeCliParityCase {
                name: if fault {
                    "preparation-owner-allocation-failure"
                } else {
                    "preparation-owner-lifecycle"
                },
                cpu_override: "68020",
                extra_assembly_defines: &[],
                source_override: Some(source.as_bytes()),
                command_template: Some(""),
                package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
                extra_guest_files: &[],
                proof: OpforgeNativeCliProof::ExactArtifact {
                    relative_path: "Work/preparation-values-owner.bin",
                    rust_oracle: &expected,
                },
            };
            let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
                .expect("fresh native preparation owner completion");
            let FsUaeSmokeOutcome::Completed { runs } = outcome else {
                panic!("native execution required")
            };
            assert_eq!(runs.len(), 1);
            let run = &runs[0];
            assert!(run.success && run.protocol_completed && run.exit_code == Some(0));
            assert_eq!(run.verified_output.as_deref(), Some(expected.as_slice()));
            let memory = run
                .captured_artifacts
                .get(&PathBuf::from("Work/memory.bin"))
                .expect("fresh owner allocation accounting");
            // Existing MEMD decoder enforces zero terminal/cleanup heap,
            // allocation/free balance and zero observer errors.
            super::native_package_loading_performance::memory(memory);
        }))
        .is_err()
        {
            failures.push(fault);
        }
    }
    assert!(
        failures.is_empty(),
        "preparation owner cases failed (fault): {failures:?}; both attempted"
    );
}
