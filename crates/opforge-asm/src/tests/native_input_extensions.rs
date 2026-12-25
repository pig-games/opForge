// SPDX-License-Identifier: GPL-3.0-or-later
//! Input filtering is independent of module discovery, with live Desktop oracles.
use super::native_iterable_loops::{build_targets, scratch};
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};

const SOURCE: &str = ".cpu 68020\n.byte 23\n";
const FILE_ERROR: &str = "Input file must use one of these source extensions";
const MISSING_MAIN: &str = "Input folder must contain exactly one main.* root module";
const AMBIGUOUS_MAIN: &str = "Input folder contains multiple main.* root modules";
const UNKNOWN_MODULE: &str = "unknown module: remote";

struct Case {
    name: &'static str,
    input: &'static str,
    args: Vec<&'static str>,
    files: Vec<(&'static str, &'static str)>,
    rejection: Option<&'static str>,
    hunk: bool,
}

impl Case {
    fn output(&self) -> &'static str {
        if self.hunk {
            "main.o"
        } else {
            "out.bin"
        }
    }

    fn native_diagnostic(&self) -> &'static str {
        match self.rejection {
            Some(UNKNOWN_MODULE) => "binary source: unsupported or invalid input",
            Some(text) if text.starts_with("--input-") => "invalid or unsupported arguments",
            _ => "opforge: invalid input",
        }
    }
}

fn cases() -> Vec<Case> {
    let mut cases = vec![];
    let mut add = |name, input, args, paths: Vec<_>, rejection| {
        cases.push(Case {
            name,
            input,
            args,
            files: paths.into_iter().map(|path| (path, SOURCE)).collect(),
            rejection,
            hunk: false,
        });
    };
    for (name, path) in [("default-asm", "src/main.asm"), ("default-s", "src/main.s")] {
        add(name, path, vec![], vec![path], None);
    }
    for (name, path) in [
        ("default-folder-i", "src/main.i"),
        ("default-folder-inc", "src/main.inc"),
    ] {
        add(name, "src", vec![], vec![path], None);
    }
    for (name, path) in [
        ("direct-i-rejected", "src/main.i"),
        ("direct-inc-rejected", "src/main.inc"),
        ("direct-custom-rejected", "src/main.custom"),
    ] {
        add(name, path, vec![], vec![path], Some(FILE_ERROR));
    }
    add(
        "default-folder-case",
        "src",
        vec![],
        vec!["src/MaIn.ASM", "src/other.s", "src/main.txt"],
        None,
    );
    add(
        "default-folder-ambiguous",
        "src",
        vec![],
        vec!["src/main.asm", "src/main.i"],
        Some(AMBIGUOUS_MAIN),
    );
    add(
        "directory-with-file-extension",
        "src.asm",
        vec![],
        vec!["src.asm/main.s"],
        Some("Input path has an accepted source extension but is a folder"),
    );
    add(
        "actual-main-only",
        "src",
        vec![],
        vec![
            "src/domain.asm",
            "src/main.extra.asm",
            "src/sub/main.asm",
            "src/main.asm/not-root.asm",
        ],
        Some(MISSING_MAIN),
    );
    add(
        "nested-main-ignored",
        "src",
        vec![],
        vec!["src/main.s", "src/sub/main.asm"],
        None,
    );

    let asm = vec!["--input-asm-ext", "custom"];
    add(
        "custom-direct",
        "src/main.CUSTOM",
        asm.clone(),
        vec!["src/main.CUSTOM"],
        None,
    );
    add(
        "asm-override-replaces-default",
        "src/main.asm",
        asm.clone(),
        vec!["src/main.asm"],
        Some(FILE_ERROR),
    );
    add(
        "asm-override-keeps-default-inc",
        "src",
        asm.clone(),
        vec!["src/main.i", "src/main.asm"],
        None,
    );
    add(
        "inc-override-keeps-default-asm",
        "src",
        vec!["--input-inc-ext", "header"],
        vec!["src/main.s", "src/main.inc"],
        None,
    );
    let disjoint = vec!["--input-asm-ext", "custom", "--input-inc-ext", "header"];
    add(
        "disjoint-direct-asm",
        "src/main.custom",
        disjoint.clone(),
        vec!["src/main.custom"],
        None,
    );
    add(
        "disjoint-folder-asm",
        "src",
        disjoint.clone(),
        vec!["src/main.custom", "src/main.asm", "src/main.inc"],
        None,
    );
    add(
        "disjoint-folder-inc",
        "src",
        disjoint.clone(),
        vec!["src/main.header", "src/main.asm", "src/main.i"],
        None,
    );
    add(
        "disjoint-direct-inc-rejected",
        "src/main.header",
        disjoint.clone(),
        vec!["src/main.header"],
        Some(FILE_ERROR),
    );
    add(
        "disjoint-defaults-rejected",
        "src",
        disjoint.clone(),
        vec!["src/main.asm", "src/main.inc"],
        Some(MISSING_MAIN),
    );
    add(
        "custom-folder-ambiguous",
        "src",
        disjoint,
        vec!["src/main.custom", "src/main.header"],
        Some(AMBIGUOUS_MAIN),
    );
    add(
        "repeat-normalize-asm",
        "src/main.SECOND",
        vec![
            "--input-asm-ext",
            " ..CuStOm ",
            "--input-asm-ext",
            ".SECOND",
            "--input-asm-ext",
            "custom",
        ],
        vec!["src/main.SECOND"],
        None,
    );
    add(
        "repeat-normalize-inc",
        "src",
        vec![
            "--input-inc-ext",
            " ..Header ",
            "--input-inc-ext",
            ".SECOND",
            "--input-inc-ext",
            "header",
        ],
        vec!["src/main.SECOND"],
        None,
    );
    add(
        "same-main-counted-once",
        "src",
        vec![
            "--input-asm-ext",
            " .CUSTOM ",
            "--input-asm-ext",
            "custom",
            "--input-inc-ext",
            "custom",
            "--input-inc-ext",
            ".CUSTOM",
        ],
        vec!["src/main.custom"],
        None,
    );
    for (name, flag, value) in [
        ("empty-asm", "--input-asm-ext", ""),
        ("dots-asm", "--input-asm-ext", " ... "),
        ("empty-inc", "--input-inc-ext", ""),
        ("dots-inc", "--input-inc-ext", " ... "),
    ] {
        add(
            name,
            "src/main.asm",
            vec![flag, value],
            vec!["src/main.asm"],
            Some(if flag == "--input-asm-ext" {
                "--input-asm-ext expects a non-empty extension"
            } else {
                "--input-inc-ext expects a non-empty extension"
            }),
        );
    }
    for (name, module, rejection) in [
        ("module-discovery-independent", "src/remote.asm", None),
        (
            "custom-suffix-not-discovered",
            "src/remote.custom",
            Some(UNKNOWN_MODULE),
        ),
    ] {
        cases.push(Case {
            name,
            input: "src/main.custom",
            args: asm.clone(),
            files: vec![
                (
                    "src/main.custom",
                    ".module main\n.cpu 68020\n.use remote\n.byte remote.VALUE\n.endmodule\n",
                ),
                (
                    module,
                    ".module remote\n.cpu 68020\n.pub\nVALUE=23\n.endmodule\n",
                ),
            ],
            rejection,
            hunk: false,
        });
    }
    cases.push(Case {
        name: "custom-default-hunk-object-name",
        input: "src/main.custom",
        args: asm,
        files: vec![("src/main.custom", ".cpu 68020\n nop\n")],
        rejection: None,
        hunk: true,
    });
    cases
}

fn oracle(case: &Case) -> Option<Vec<u8>> {
    let dir = scratch();
    for (relative, source) in &case.files {
        let path = dir.0.join(relative);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, source).unwrap();
    }
    let output = dir.0.join(case.output());
    let mut args = vec![
        "opforge".to_owned(),
        "--no-env".into(),
        dir.0.join(case.input).to_string_lossy().into_owned(),
    ];
    args.extend(case.args.iter().map(|arg| (*arg).to_owned()));
    if case.hunk {
        args.push("--hunk-object".into());
    } else {
        args.extend(["--bin".into(), output.to_string_lossy().into_owned()]);
    }
    let result = Cli::try_parse_from(args)
        .map_err(|error| error.to_string())
        .and_then(|cli| {
            let mut config = validate_cli(&cli).map_err(|error| format!("{error:?}"))?;
            config.out_dir = Some(dir.0.clone());
            run_with_validated_cli_with_context(&cli, &config).map_err(|error| format!("{error:?}"))
        });
    if let Some(diagnostic) = case.rejection {
        let error = result.expect_err(&format!("{} accepted rejected input", case.name));
        assert!(error.contains(diagnostic), "{}: {error}", case.name);
        assert!(!output.exists(), "{} emitted rejected output", case.name);
        None
    } else {
        result.unwrap_or_else(|error| panic!("{}: {error}", case.name));
        let bytes = fs::read(output).unwrap_or_else(|error| panic!("{}: {error}", case.name));
        if case.hunk {
            assert!(
                bytes.starts_with(&999u32.to_be_bytes()),
                "{} missing HUNK_UNIT",
                case.name
            );
        } else {
            assert_eq!(bytes, [23], "{} Desktop bytes", case.name);
        }
        Some(bytes)
    }
}

#[test]
fn input_extensions_desktop_oracles() {
    for case in cases() {
        oracle(&case);
    }
}

#[test]
#[ignore = "requires configured FS-UAE; fresh serialized input-extension parity"]
fn input_extensions_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let cases = cases();
    let oracles: Vec<_> = cases.iter().map(oracle).collect();
    let files: Vec<Vec<_>> = cases
        .iter()
        .map(|case| {
            case.files
                .iter()
                .map(|(relative_path, source)| OpforgeNativeCliGuestFile {
                    relative_path,
                    bytes: source.as_bytes(),
                })
                .collect()
        })
        .collect();
    let commands: Vec<_> = cases
        .iter()
        .map(|case| {
            // Quoting preserves whitespace, dots and empty values at the guest boundary.
            let mut command = format!("--no-env Work:{}", case.input);
            for arg in &case.args {
                command.push_str(&format!(" \"{arg}\""));
            }
            if case.hunk {
                command.push_str(" --hunk-object");
            } else {
                command.push_str(" --bin Work:out.bin");
            }
            command
        })
        .collect();
    let output_paths: Vec<_> = cases
        .iter()
        .map(|case| format!("Work/{}", case.output()))
        .collect();
    let native: Vec<_> = cases
        .iter()
        .enumerate()
        .map(|(index, case)| OpforgeNativeCliParityCase {
            name: case.name,
            cpu_override: "68020",
            extra_assembly_defines: &[],
            source_override: Some(SOURCE.as_bytes()),
            command_template: Some(&commands[index]),
            package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
            extra_guest_files: &files[index],
            proof: match &oracles[index] {
                Some(rust_oracle) => OpforgeNativeCliProof::ExactArtifact {
                    relative_path: &output_paths[index],
                    rust_oracle,
                },
                None => OpforgeNativeCliProof::ExpectedFailureContaining(case.native_diagnostic()),
            },
        })
        .collect();
    let dir = scratch();
    let image = build_targets(&root, &dir.0, &["68020"]);
    // The breadth runner owns the serial lock and fresh case-bound START/DONE checks.
    let results = run_prebuilt_compact_cli_breadth_from_env(&root, &native, &image, 24).unwrap();
    assert_eq!(results.len(), cases.len());
    let mut failures = vec![];
    for (index, (case, result)) in cases.iter().zip(results).enumerate() {
        if let Some(error) = result.error {
            failures.push(format!("{}: {error}", case.name));
        }
        let Some(run) = result.run else {
            failures.push(format!("{}: no fresh native completion", case.name));
            continue;
        };
        let exit = if case.rejection.is_some() { 20 } else { 0 };
        if !run.protocol_completed || run.exit_code != Some(exit) {
            failures.push(format!(
                "{}: completed={}, exit={:?}, expected {exit}",
                case.name, run.protocol_completed, run.exit_code
            ));
        }
        let output = run.captured_artifacts.get(Path::new(&output_paths[index]));
        match (&oracles[index], output) {
            (None, Some(_)) => {
                failures.push(format!("{} emitted rejected {}", case.name, case.output()))
            }
            (Some(expected), Some(actual)) if actual != expected => failures.push(format!(
                "{} artifact differs from live Desktop oracle",
                case.name
            )),
            (Some(_), None) => failures.push(format!("{} missing {}", case.name, case.output())),
            _ => {}
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}
