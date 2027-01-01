// SPDX-License-Identifier: GPL-3.0-or-later
//! Execute every catalog entry through both distribution modes on 68020.
use super::*;
use crate::native_package_build::{
    common_package_path, cpu_archive_path, package_targets, NativePackageTarget,
};

struct Example {
    target: NativePackageTarget,
    source: &'static [u8],
    command: String,
    expected: Vec<u8>,
}

fn examples() -> Vec<Example> {
    let registry = engine::build_default_asm_registry();
    let targets = package_targets(&registry).unwrap();
    assert!(!targets.is_empty());
    targets
        .into_iter()
        .map(|target| {
            // The PC CLI uses the CPU's default dialect. RET and NOP have identical
            // spellings and encodings in both dialects of the Intel family.
            let (source, bytes): (&[u8], &[u8]) = match target.family.as_str() {
                "intel8080" => (b" nop\n ret\n", &[0, 0xc9]),
                "mos6502" if target.cpu == "45gs02" => (b" lda #$42\n", &[0x99, 0x42]),
                "mos6502" => (b" lda #$42\n", &[0xa9, 0x42]),
                "motorola6800" => (b" lda #$42\n", &[0x86, 0x42]),
                "motorola68000" => (b" move.w #$1234,d1\n", &[0x32, 0x3c, 0x12, 0x34]),
                "riscv32" => (b" addi x1,x0,42\n", &[0x93, 0, 0xa0, 2]),
                other => panic!("missing catalog fixture for {other}"),
            };
            let scratch = native_iterable_loops::scratch();
            let expected = oracle(&scratch.0, &target.cpu, source);
            assert_eq!(expected, bytes, "{}", target.filename);
            let command = format!(
                "--cpu {} -d {} -i Work:entry.asm --bin Work:output.bin -P Work:cpu-support",
                target.cpu, target.dialect
            );
            Example {
                target,
                source,
                command,
                expected,
            }
        })
        .collect()
}

#[test]
fn current_catalog_live_oracles() {
    examples();
}

#[test]
#[ignore = "requires fresh FS-UAE completion for every embedded and external CPU/dialect"]
fn native_complete_catalog_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let examples = examples();
    for selection in [EmbedSelection::ExternalOnly, EmbedSelection::All] {
        let scratch = native_iterable_loops::scratch();
        let build = build_native_packages(
            &engine::build_default_asm_registry(),
            &scratch.0.join("catalog"),
            &root.join("native/motorola68000/amigaos/main.asm"),
            &selection,
        )
        .unwrap();
        let image = assemble_cli(&root, &build);
        let packages: Vec<Vec<_>> = examples
            .iter()
            .map(|sample| {
                let t = &sample.target;
                if selection == EmbedSelection::All {
                    assert!(build.embedded_files.contains(&t.filename));
                    return Vec::new();
                }
                assert!(build.embedded_files.is_empty());
                [
                    common_package_path(&t.family),
                    cpu_archive_path(&t.family, &t.cpu),
                ]
                .map(|file| {
                    let bytes = fs::read(build.output_dir.join(&file)).unwrap();
                    (file, bytes)
                })
                .into()
            })
            .collect();
        let inputs: Vec<Vec<_>> = examples
            .iter()
            .zip(&packages)
            .map(|(example, files)| {
                std::iter::once(OpforgeNativeCliGuestFile {
                    relative_path: "entry.asm",
                    bytes: example.source,
                })
                .chain(files.iter().map(|(path, bytes)| OpforgeNativeCliGuestFile {
                    relative_path: path,
                    bytes,
                }))
                .collect()
            })
            .collect();
        let cases: Vec<_> = examples
            .iter()
            .zip(&inputs)
            .map(|(example, files)| OpforgeNativeCliParityCase {
                name: &example.target.filename,
                cpu_override: "68020",
                extra_assembly_defines: &[],
                source_override: Some(example.source),
                command_template: Some(&example.command),
                package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
                extra_guest_files: files,
                proof: OpforgeNativeCliProof::ExactArtifact {
                    relative_path: "Work/output.bin",
                    rust_oracle: &example.expected,
                },
            })
            .collect();
        let results = run_prebuilt_compact_cli_breadth_from_env(&root, &cases, &image, cases.len())
            .expect("catalog CLI batch");
        assert_eq!(results.len(), cases.len());
        let mut failures = Vec::new();
        for (case, result) in cases.iter().zip(&results) {
            if result.error.is_some()
                || !result.run.as_ref().is_some_and(|run| {
                    run.protocol_completed && run.success && run.exit_code == Some(0)
                })
            {
                failures.push(format!("{}: {:?}", case.name, result.error));
            }
        }
        assert!(failures.is_empty(), "{selection:?}: {failures:?}");
        println!("CATALOG {selection:?} {} exact artifacts", cases.len());
    }
}
