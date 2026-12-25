//! Required scalar encoding constraints wait for unresolved lexical bindings.
use super::*;

fn assemble_bytes(source: &str) -> Vec<u8> {
    run_passes(&source.lines().collect::<Vec<_>>())
        .image()
        .entries()
        .unwrap()
        .into_iter()
        .map(|(_, byte)| byte)
        .collect()
}

fn program(count: &str, body: &str) -> String {
    format!(".module main\n.cpu 68020\n{count}\nrun .block\n{body}\n.bend\n.long run\n.endmodule")
}

#[test]
fn required_value_deferral_enclosing_counts_match_qualified() {
    for instruction in ["lsl.w", "addq.w"] {
        let bare = program("COUNT=2", &format!(" {instruction} #COUNT,d6\n rts"));
        let qualified = program("COUNT=2", &format!(" {instruction} #main.COUNT,d6\n rts"));
        assert_eq!(
            assemble_bytes(&bare),
            assemble_bytes(&qualified),
            "{instruction}"
        );
    }
}

#[test]
fn required_value_deferral_preserves_forward_local_shadow() {
    for instruction in ["lsl.w", "addq.w"] {
        let shadow = program(
            "COUNT=7",
            &format!(" {instruction} #COUNT,d6\nCOUNT=2\n rts"),
        );
        let literal = program("", &format!(" {instruction} #2,d6\n rts"));
        assert_eq!(
            assemble_bytes(&shadow),
            assemble_bytes(&literal),
            "{instruction}"
        );
        let forward = program("", &format!(" {instruction} #COUNT,d6\nCOUNT=2\n rts"));
        assert_eq!(
            assemble_bytes(&forward),
            assemble_bytes(&literal),
            "{instruction}"
        );
    }
}

#[test]
fn required_value_deferral_rejects_final_invalid_counts_and_missing_names() {
    for instruction in ["lsl.w", "addq.w"] {
        for (definition, count) in [
            ("", "0"),
            ("", "9"),
            ("COUNT=0", "COUNT"),
            ("COUNT=9", "COUNT"),
            ("", "missing"),
        ] {
            let source = program(definition, &format!(" {instruction} #{count},d6\n rts"));
            let lines = source.lines().map(str::to_string).collect::<Vec<_>>();
            let mut assembler = Assembler::new();
            let pass1 = assembler.pass1(&lines);
            if count == "missing" {
                assert_eq!(pass1.errors, 0, "{:?}", assembler.diagnostics);
            }
            if pass1.errors == 0 {
                let mut output = Vec::new();
                let mut listing = ListingWriter::new(&mut output, false);
                let pass2 = assembler.pass2(&lines, &mut listing).unwrap();
                assert!(pass2.errors > 0, "{source}");
            } else {
                assert_ne!(count, "missing");
            }
            assert!(
                assembler
                    .diagnostics
                    .iter()
                    .any(|diagnostic| diagnostic.severity == Severity::Error),
                "{source}"
            );
        }
    }
}

#[test]
#[ignore = "requires OPFORGE_CORPUS_IMAGE and fresh FS-UAE completion"]
fn native_value_v1_packed_count_boundaries() {
    use crate::fs_uae_smoke::{
        run_prebuilt_compact_cli_breadth_from_env, OpforgeNativeCliGuestFile,
        OpforgeNativeCliPackageMode, OpforgeNativeCliParityCase, OpforgeNativeCliProof as Proof,
    };
    let image =
        fs::read(std::env::var_os("OPFORGE_CORPUS_IMAGE").expect("frozen native CLI image"))
            .expect("read frozen native CLI image");
    let core = vm::runtime_model_core::RuntimeModelCore::from_registry(
        &engine::build_default_asm_registry(),
    )
    .unwrap();
    let resolved = core.resolve_pipeline("m68020", None).unwrap();
    let package = crate::native_runtime_package::prepare_package(&core, &resolved).unwrap();
    let instructions = ["addq.w", "subq.w", "lsl.w", "asr.w"];
    let mut sources = Vec::new();
    for count in [1, 7, 8] {
        let body = instructions
            .iter()
            .map(|instruction| format!(" {instruction} #{count},d6\n"))
            .collect::<String>();
        sources.push((format!("value-v1-count-{count}"), program("", &body), true));
    }
    for instruction in instructions {
        for count in [0, 9] {
            sources.push((
                format!("value-v1-{instruction}-reject-{count}"),
                program("", &format!(" {instruction} #{count},d6\n")),
                false,
            ));
        }
    }
    let prepared: Vec<_> = sources
        .iter()
        .map(|(_, source, accepted)| {
            let lines = source.lines().collect::<Vec<_>>();
            let (entries, diagnostics) =
                assemble_source_entries_with_runtime_mode(&lines, true).unwrap();
            assert!(diagnostics.is_empty() == *accepted, "{diagnostics:?}");
            let bytes: Vec<_> = entries.into_iter().map(|(_, byte)| byte).collect();
            (
                accepted.then_some(bytes),
                [OpforgeNativeCliGuestFile {
                    relative_path: "source.asm",
                    bytes: source.as_bytes(),
                }],
            )
        })
        .collect();
    let cases: Vec<_> = sources
        .iter()
        .zip(&prepared)
        .map(
            |((name, _, _), (oracle, files))| OpforgeNativeCliParityCase {
                name,
                cpu_override: "68020",
                extra_assembly_defines: &[],
                source_override: Some(&package),
                command_template: Some(
                    "--no-env --runtime-package Work:input.bin -i Work:source.asm --bin Work:output.bin",
                ),
                package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
                extra_guest_files: files,
                proof: oracle.as_ref().map_or(
                    Proof::ExpectedFailureWithDiagnostic,
                    |rust_oracle| Proof::ExactArtifact {
                        relative_path: "Work/output.bin",
                        rust_oracle,
                    },
                ),
            },
        )
        .collect();
    let results =
        run_prebuilt_compact_cli_breadth_from_env(&workspace_root(), &cases, &image, 8).unwrap();
    assert_eq!(results.len(), cases.len());
    for ((case, result), (oracle, _)) in cases.iter().zip(&results).zip(&prepared) {
        let name = case.name;
        let run = result
            .run
            .as_ref()
            .unwrap_or_else(|| panic!("{name}: {:?}", result.error));
        assert!(
            run.protocol_completed && result.error.is_none(),
            "{name}: {:?}",
            result.error
        );
        assert_eq!(run.exit_code == Some(0), oracle.is_some(), "{name}");
        assert!(run.exit_code.is_some(), "{name}");
        // Negative cases establish rejection with a diagnostic, not exact diagnostic parity.
        assert!(
            !run.stdout.contains("incompatible runtime package"),
            "{name}"
        );
    }
}
