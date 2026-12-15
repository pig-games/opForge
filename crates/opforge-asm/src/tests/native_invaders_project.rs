// SPDX-License-Identifier: GPL-3.0-or-later
//! Opt-in field test. Neither the source nor the project assets are vendored.
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};

#[test]
#[ignore = "requires FS-UAE and OPFORGE_INVADERS_PROJECT"]
fn native_invaders_project_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    let project = PathBuf::from(std::env::var_os("OPFORGE_INVADERS_PROJECT").unwrap())
        .canonicalize()
        .unwrap();
    let source = project.join("src/ApolloInvaders.s");
    let bytes = fs::read(&source).unwrap();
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
    let case = OpforgeNativeCliParityCase {
        name: "invaders-release",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(&bytes),
        command_template: Some(concat!(
            "Work:src/ApolloInvaders.s --no-env --capture-dir Work:scratch ",
            "--cpu 68080 --syntax mot --syntax-optimizations vasm-speed ",
            "-M Work: -I Work:assets --hunk Work:out.bin",
        )),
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
    eprintln!(
        "release START to DONE seconds={:?}",
        run.start_to_done_host_seconds
    );
}
