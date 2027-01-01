// SPDX-License-Identifier: GPL-3.0-or-later
//! Fresh native package selection proof; the host builds every input for this run.
use super::*;
use crate::native_package_build::checked_archive_capsule;
use crate::native_package_build::{build_native_packages, EmbedSelection, NativePackageBuild};
use clap::Parser;
use cli_core::{run_with_cli_with_context, run_with_validated_cli_with_context, validate_cli, Cli};

#[path = "native_package_loader/catalog.rs"]
mod catalog;

fn assemble_cli(root: &Path, build: &NativePackageBuild) -> Vec<u8> {
    let mut args = vec![
        "opForge".to_string(),
        build.cli_source_path.to_string_lossy().into_owned(),
    ];
    args.extend([
        "-M".into(),
        root.join("native/motorola68000/amigaos")
            .to_string_lossy()
            .into_owned(),
    ]);
    args.extend([
        "-I".into(),
        root.join("native/motorola68000/amigaos")
            .to_string_lossy()
            .into_owned(),
        "-I".into(),
        root.join("native/motorola68000/amigaos/debug")
            .to_string_lossy()
            .into_owned(),
    ]);
    let cli = Cli::parse_from(args);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(build.output_dir.clone());
    run_with_validated_cli_with_context(&cli, &config).expect("assemble configured CLI");
    fs::read(build.output_dir.join("build/opforge")).unwrap()
}
fn oracle(scratch: &Path, cpu: &str, source: &[u8]) -> Vec<u8> {
    let input = scratch.join(format!("{cpu}.asm"));
    let output = scratch.join(format!("{cpu}.bin"));
    fs::write(&input, source).unwrap();
    let cli = Cli::parse_from([
        "opForge",
        input.to_str().unwrap(),
        "--cpu",
        cpu,
        "--bin",
        output.to_str().unwrap(),
    ]);
    run_with_cli_with_context(&cli).expect("fresh Rust oracle");
    fs::read(output).unwrap()
}

type PackageLoaderCase<'a> = (
    &'a str,
    &'a [u8],
    &'a [u8],
    &'a str,
    &'a [(&'a str, &'a [u8])],
    Option<&'a [u8]>,
);

#[test]
#[ignore = "real FS-UAE proof; requires OPFORGE_FS_UAE_ARGS and configured emulator"]
fn native_package_loader_selection_and_rejections() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let scratch = std::env::temp_dir().join(format!(
        "opforge-package-loader-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    fs::create_dir(&scratch).unwrap();
    let _cleanup = EphemeralArtifactDir(scratch.clone());
    let registry = engine::build_default_asm_registry();
    let template = root.join("native/motorola68000/amigaos/main.asm");
    let external = build_native_packages(
        &registry,
        &scratch.join("external"),
        &template,
        &EmbedSelection::ExternalOnly,
    )
    .unwrap();
    let embedded = build_native_packages(
        &registry,
        &scratch.join("embedded"),
        &template,
        &EmbedSelection::Targets(vec!["m6502".into()]),
    )
    .unwrap();
    let external_cli = assemble_cli(&root, &external);
    let embedded_cli = assemble_cli(&root, &embedded);
    let source = b".org $1000\nstart\n lda #$2a\n sta $2000\n rts\n";
    let source_cpu = [
        b"; source selects a family\n.cpu 6502\n.if 0\n.cpu 68020\n.endif\n".as_slice(),
        source,
    ]
    .concat();
    let other_source = b".org $1000\nstart\n moveq #42,d0\n add.l d0,d0\n bra.w done\ndone\n rts\n";
    let mixed_source =
        b".org $1000\n lda #$2a\n.cpu 65c02\n nop\n.cpu 68020\n nop\n.cpu 6502\n rts\n";
    let expected = oracle(&scratch, "m6502", source);
    let other_expected = oracle(&scratch, "m68020", other_source);
    let mixed_expected = oracle(&scratch, "m6502", mixed_source);
    let z80_source = b".org $1000\n nop\n";
    let z80_expected = oracle(&scratch, "z80", z80_source);
    let z80_path = crate::native_package_build::cpu_archive_path("intel8080", "z80");
    let z80_archive = fs::read(external.output_dir.join(&z80_path)).unwrap();
    let target_archive =
        fs::read(external.output_dir.join("cpu-support/mos6502/m6502.opn")).unwrap();
    let cmos_archive = fs::read(external.output_dir.join("cpu-support/mos6502/65c02.opn")).unwrap();
    let other_archive = fs::read(
        external
            .output_dir
            .join("cpu-support/motorola68000/m68020.opn"),
    )
    .unwrap();
    let common_path = "build/cpu-support/mos6502/common.opn";
    let mos_common = fs::read(external.output_dir.join("cpu-support/mos6502/common.opn")).unwrap();
    let other_common = fs::read(
        external
            .output_dir
            .join("cpu-support/motorola68000/common.opn"),
    )
    .unwrap();
    let intel_common =
        fs::read(external.output_dir.join("cpu-support/intel8080/common.opn")).unwrap();
    let target = checked_archive_capsule(&mos_common, &target_archive, "m6502--transparent");
    let other = checked_archive_capsule(&other_common, &other_archive, "m68020--motorola68k");
    let same_family_source = b".org $1000\n lda #$2a\n.cpu 65c02\n stz $20\n.cpu 6502\n rts\n";
    let same_family_expected = oracle(&scratch, "m6502", same_family_source);
    let target_path = "build/cpu-support/mos6502/m6502.opn";
    let override_path = "runtime/motorola68000/m68020.opn";
    let start = crate::native_package_build::checked_archive_capsule_range(
        &target_archive,
        "m6502--transparent",
    )
    .start;
    let mut bad_common = mos_common.clone();
    *bad_common.last_mut().unwrap() ^= 1;
    let mut bad_refs = target_archive.clone();
    let descriptor = (u32::from_be_bytes(bad_refs[start + 8..start + 12].try_into().unwrap())
        & 0x7fff_ffff) as usize
        + start;
    let count = u32::from_be_bytes(bad_refs[start + 12..start + 16].try_into().unwrap()) as usize;
    let mut shared = (descriptor + 16..descriptor + 16 + count * 2)
        .step_by(2)
        .filter(|&offset| bad_refs[offset] & 0x80 != 0);
    let first = shared.next().unwrap();
    let second = shared.next().unwrap();
    for index in 0..2 {
        bad_refs.swap(first + index, second + index);
    }
    let mut bad_magic = target_archive.clone();
    bad_magic[start..start + 4].copy_from_slice(b"BS11");
    let mut malformed_offset = target_archive.clone();
    malformed_offset[start + 108..start + 112]
        .copy_from_slice(&((target.len() as u32) + 2).to_be_bytes());
    let mut malformed_index = target_archive.clone();
    malformed_index[8..12].fill(0);
    let truncated = &target_archive[..target_archive.len() - 1];
    // Corrupt only the embedded payload, then offer a valid external replacement.
    // A matching embedded package must fail closed rather than fall back.
    let mut invalid_embedded_cli = embedded_cli.clone();
    let payload = invalid_embedded_cli
        .windows(target.len())
        .position(|bytes| bytes == target.as_slice())
        .unwrap();
    invalid_embedded_cli[payload..payload + 4].copy_from_slice(b"BS11");
    let args = std::env::var(FS_UAE_ARGS_ENV).expect("OPFORGE_FS_UAE_ARGS required");
    let binary = std::env::var(FS_UAE_BIN_ENV).unwrap_or_else(|_| "fs-uae".into());
    // The runner mounts the executable in Work:build: its default PROGDIR:cpu-support
    // therefore exercises the same sibling layout as the distributed executable.
    let cases: &[PackageLoaderCase<'_>] = &[
        (
            "shared-dictionary-same-family-switch",
            &external_cli,
            same_family_source,
            "--cpu m6502 -i Work:source.asm --bin Work:output.bin",
            &[
                (target_path, &target_archive),
                ("build/cpu-support/mos6502/65c02.opn", &cmos_archive),
                (common_path, &mos_common),
            ],
            Some(&same_family_expected),
        ),
        (
            "shared-dictionary-corrupt-matched-common",
            &external_cli,
            source,
            "--cpu m6502 -i Work:source.asm --bin Work:output.bin",
            &[(target_path, &target_archive), (common_path, &bad_common)],
            None,
        ),
        (
            "shared-dictionary-out-of-order-refs",
            &external_cli,
            source,
            "--cpu m6502 -i Work:source.asm --bin Work:output.bin",
            &[(target_path, &bad_refs), (common_path, &mos_common)],
            None,
        ),
        (
            "named-alias-default",
            &external_cli,
            source,
            "--cpu 6502 -i Work:source.asm --bin Work:output.bin",
            &[(target_path, &target_archive), (common_path, &mos_common)],
            Some(&expected),
        ),
        (
            "source-cpu-default-directory",
            &external_cli,
            &source_cpu,
            "-i Work:source.asm --bin Work:output.bin",
            &[(target_path, &target_archive), (common_path, &mos_common)],
            Some(&expected),
        ),
        (
            "embedded-without-file",
            &embedded_cli,
            source,
            "--cpu m6502 -i Work:source.asm --bin Work:output.bin",
            &[],
            Some(&expected),
        ),
        (
            "embedded-external-fallback",
            &embedded_cli,
            other_source,
            "--cpu 68020 -i Work:source.asm --bin Work:output.bin -d motorola68k -P Work:runtime",
            &[
                (override_path, &other_archive),
                ("runtime/motorola68000/common.opn", &other_common),
            ],
            Some(&other_expected),
        ),
        (
            "cpu-and-source-family-selection",
            &external_cli,
            mixed_source,
            "--cpu m6502 -i Work:source.asm --bin Work:output.bin -P Work:runtime",
            &[
                ("runtime/mos6502/m6502.opn", &target_archive),
                ("runtime/mos6502/65c02.opn", &cmos_archive),
                (override_path, &other_archive),
                ("runtime/mos6502/common.opn", &mos_common),
                ("runtime/motorola68000/common.opn", &other_common),
            ],
            Some(&mixed_expected),
        ),
        (
            "cpu-archive-default-dialect",
            &external_cli,
            z80_source,
            "--cpu z80 -i Work:source.asm --bin Work:output.bin -P Work:cpu-support",
            &[
                (&z80_path, &z80_archive),
                ("cpu-support/intel8080/common.opn", &intel_common),
            ],
            Some(&z80_expected),
        ),
        (
            "cpu-archive-explicit-dialect",
            &external_cli,
            z80_source,
            "--cpu z80 -d intel8080 -i Work:source.asm --bin Work:output.bin -P Work:cpu-support",
            &[
                (&z80_path, &z80_archive),
                ("cpu-support/intel8080/common.opn", &intel_common),
            ],
            Some(&z80_expected),
        ),
        (
            "embedded-precedes-invalid-file",
            &embedded_cli,
            source,
            "--cpu m6502 -i Work:source.asm --bin Work:output.bin",
            &[(target_path, &bad_magic), (common_path, &mos_common)],
            Some(&expected),
        ),
        (
            "invalid-embedded-does-not-fall-back",
            &invalid_embedded_cli,
            source,
            "--cpu m6502 -i Work:source.asm --bin Work:output.bin",
            &[(target_path, &target_archive), (common_path, &mos_common)],
            None,
        ),
        (
            "wrong-target-payload",
            &external_cli,
            source,
            "--cpu m6502 -i Work:source.asm --bin Work:output.bin",
            &[(target_path, &other_archive), (common_path, &other_common)],
            None,
        ),
        (
            "superseded-BS11-contract",
            &external_cli,
            source,
            "--cpu m6502 -i Work:source.asm --bin Work:output.bin",
            &[(target_path, &bad_magic), (common_path, &mos_common)],
            None,
        ),
        (
            "malformed-target-offset",
            &external_cli,
            source,
            "--cpu m6502 -i Work:source.asm --bin Work:output.bin",
            &[(target_path, &malformed_offset), (common_path, &mos_common)],
            None,
        ),
        (
            "malformed-family-index",
            &external_cli,
            source,
            "--cpu m6502 -i Work:source.asm --bin Work:output.bin",
            &[(target_path, &malformed_index), (common_path, &mos_common)],
            None,
        ),
        (
            "truncated-package",
            &external_cli,
            source,
            "--cpu m6502 -i Work:source.asm --bin Work:output.bin",
            &[(target_path, truncated), (common_path, &mos_common)],
            None,
        ),
        (
            "missing-package",
            &external_cli,
            source,
            "--cpu m6502 -i Work:source.asm --bin Work:output.bin",
            &[],
            None,
        ),
    ];
    let selected = std::env::var("OPFORGE_PACKAGE_LOADER_CASE").ok();
    let mut attempted = 0;
    let mut failures = Vec::new();
    for &(name, executable, source, command, packages, expected) in cases {
        if selected.as_deref().is_some_and(|selected| selected != name) {
            continue;
        }
        attempted += 1;
        let mut files = vec![OpforgeNativeCliGuestFile {
            relative_path: "source.asm",
            bytes: source,
        }];
        files.extend(
            packages
                .iter()
                .map(|&(relative_path, bytes)| OpforgeNativeCliGuestFile {
                    relative_path,
                    bytes,
                }),
        );
        let case = OpforgeNativeCliParityCase {
            name,
            cpu_override: "68020",
            extra_assembly_defines: &[],
            source_override: Some(source),
            command_template: Some(command),
            package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
            extra_guest_files: &files,
            proof: expected.map_or(
                OpforgeNativeCliProof::ExpectedFailureContaining(
                    "package: missing, invalid or incompatible runtime package",
                ),
                |rust_oracle| OpforgeNativeCliProof::ExactArtifact {
                    relative_path: "Work/output.bin",
                    rust_oracle,
                },
            ),
        };
        match run_native_cli_parity_batch_cases(
            &root,
            &binary,
            &args,
            &[case],
            NativeCliParityExecutable::CompactCli,
            Some(executable),
        ) {
            Ok(FsUaeSmokeOutcome::Completed { runs }) => {
                assert_eq!(runs.len(), 1, "one fresh case result");
                for run in runs {
                    assert!(run.protocol_completed, "{name}: fresh completion required");
                    if expected.is_some() {
                        assert!(run.success, "{name}: positive assembly failed");
                        assert_eq!(run.exit_code, Some(0), "{name}: positive exit");
                    } else {
                        assert!(
                            run.exit_code.is_some_and(|code| code != 0),
                            "{name}: negative exit"
                        );
                    }
                    println!(
                        "PACKAGE_LOADER_METRIC {}",
                        serde_json::json!({
                            "case": name,
                            "seconds": run.start_to_done_host_seconds,
                            "image_bytes": executable.len(),
                            "hunk_allocated_bytes": hunk::allocation(executable).expect("valid configured Hunk").total(),
                            "source_bytes": source.len(),
                            "output_bytes": expected.map(|bytes| bytes.len()),
                            "external_package_bytes": packages.iter().map(|(_, bytes)| bytes.len()).sum::<usize>(),
                            "selected_package_bytes": if source == other_source {other.len()} else {target.len()},
                            "protocol_completed": run.protocol_completed,
                            "exit_code": run.exit_code,
                            "scope": "single fresh release observation; no broad performance claim",
                        })
                    );
                }
            }
            Ok(FsUaeSmokeOutcome::Skipped(reason)) => {
                failures.push(format!("{name}: skipped: {reason}"))
            }
            Err(error) => failures.push(format!("{name}: {error}")),
        }
    }
    assert!(attempted > 0, "selected package case must exist");
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}
