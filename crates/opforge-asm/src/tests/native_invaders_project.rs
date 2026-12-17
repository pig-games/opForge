// SPDX-License-Identifier: GPL-3.0-or-later
//! Opt-in field test. Neither the source nor the project assets are vendored.
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};

#[test]
#[ignore = "requires FS-UAE and OPFORGE_INVADERS_PROJECT"]
fn native_invaders_project_fs_uae() {
    assemble_release(None);
}

// Supply a private release-only translation with asset paths relative to
// the include root and an explicit .output "out.bin",format=hunk,sections=...
#[test]
#[ignore = "requires FS-UAE, OPFORGE_INVADERS_PROJECT and OPFORGE_INVADERS_CONVERTED"]
fn native_invaders_converted_fs_uae() {
    let path = PathBuf::from(std::env::var_os("OPFORGE_INVADERS_CONVERTED").unwrap());
    assemble_release(Some(path));
}

fn assemble_release(converted: Option<PathBuf>) {
    let (root, image) = native_source_cases::profile_guest_image();
    let project = PathBuf::from(std::env::var_os("OPFORGE_INVADERS_PROJECT").unwrap())
        .canonicalize()
        .unwrap();
    let source = project.join("src/ApolloInvaders.s");
    let bytes = fs::read(converted.as_ref().unwrap_or(&source)).unwrap();
    let mut assets = Vec::new();
    let mut pending = vec![project.join("assets")];
    while let Some(dir) = pending.pop() {
        for entry in fs::read_dir(dir).unwrap() {
            let path = entry.unwrap().path();
            let kind = fs::symlink_metadata(&path).unwrap().file_type();
            if kind.is_dir() {
                pending.push(path);
                continue;
            }
            assert!(kind.is_file(), "unexpected asset type: {path:?}");
            assets.push((
                path.strip_prefix(&project)
                    .unwrap()
                    .to_str()
                    .unwrap()
                    .to_owned(),
                fs::read(path).unwrap(),
            ));
        }
    }
    assets.sort_by(|a, b| a.0.cmp(&b.0));
    let mut files = vec![
        OpforgeNativeCliGuestFile {
            relative_path: "src/ApolloInvaders.s",
            bytes: &bytes,
        },
        OpforgeNativeCliGuestFile {
            relative_path: "mot.i",
            bytes: include_bytes!("../../../../support/compat/mot.i"),
        },
    ];
    files.extend(assets.iter().map(|(name, data)| OpforgeNativeCliGuestFile {
        relative_path: name,
        bytes: data,
    }));
    let dir = native_iterable_loops::scratch();
    let output = dir.0.join("out.bin");
    let cli = Cli::parse_from([
        "opforge",
        "--no-env",
        "--cpu",
        "68080",
        "--syntax",
        "mot",
        "--syntax-optimizations",
        "vasm-speed",
        "-I",
        project.join("assets").to_str().unwrap(),
        "--hunk",
        output.to_str().unwrap(),
        source.to_str().unwrap(),
    ]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.0.clone());
    run_with_validated_cli_with_context(&cli, &config).unwrap();
    let oracle = fs::read(output).unwrap();
    eprintln!(
        "Desktop Hunk bytes={} assets={}",
        oracle.len(),
        assets.len()
    );
    let (name, command) = if let Some(path) = converted {
        let scratch = native_iterable_loops::scratch();
        let cli = Cli::parse_from([
            "opforge",
            "--no-env",
            "--cpu",
            "68080",
            "--syntax",
            "opforge",
            "-I",
            project.join("assets").to_str().unwrap(),
            path.to_str().unwrap(),
        ]);
        let mut config = validate_cli(&cli).unwrap();
        config.out_dir = Some(scratch.0.clone());
        run_with_validated_cli_with_context(&cli, &config).unwrap();
        let translated = fs::read(scratch.0.join("out.bin")).unwrap();
        assert!(
            translated == oracle,
            "converted Desktop Hunk differs from original"
        );
        ("invaders-converted", "Work:src/ApolloInvaders.s --no-env --capture-dir Work:scratch --cpu 68080 --syntax opforge -I Work:assets")
    } else {
        (
            "invaders-release",
            concat!(
                "Work:src/ApolloInvaders.s --no-env --capture-dir Work:scratch ",
                "--cpu 68080 --syntax mot --syntax-optimizations vasm-speed ",
                "-M Work: -I Work:assets --hunk Work:out.bin",
            ),
        )
    };
    let case = OpforgeNativeCliParityCase {
        name,
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(&bytes),
        command_template: Some(command),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/out.bin",
            rust_oracle: &oracle,
        },
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh release artifact proof");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required");
    };
    assert_eq!(runs.len(), 1);
    let run = &runs[0];
    eprintln!("Guest assembly report\n{}", run.stderr);
    assert!(
        run.protocol_completed && run.success && run.exit_code == Some(0),
        "protocol={} exit={:?} stdout={} stderr={}",
        run.protocol_completed,
        run.exit_code,
        run.stdout,
        run.stderr
    );
    assert!(
        run.captured_artifacts.get(&PathBuf::from("Work/out.bin")) == Some(&oracle),
        "fresh release Hunk differs from Desktop"
    );
    // Terminal telemetry uses DOS Output, separate from the assembly timings.
    // Only expose observations after the fresh Hunk has matched Desktop.
    if !run.stdout.is_empty() {
        eprintln!("Guest stdout\n{}", run.stdout);
    }
    eprintln!(
        "guest START to DONE seconds={:?}",
        run.start_to_done_host_seconds
    );
}
