// SPDX-License-Identifier: GPL-3.0-or-later
//! Shell-local defaults with isolated cases and live, environment-free Rust oracles.
use super::native_iterable_loops::{build_image, oracle_with_args, scratch};
use super::*;
use clap::Parser;
use cli_core::Cli;

struct Case {
    name: &'static str,
    input: &'static str,
    source: &'static str,
    env: Vec<(&'static str, &'static str)>,
    args: Vec<&'static str>,
    explicit: Vec<&'static str>,
    files: Vec<(&'static str, &'static str)>,
    expected: Option<Vec<u8>>,
    diagnostic: Option<&'static str>,
}

fn cases() -> Vec<Case> {
    let mut cases = vec![];
    let mut add =
        |name, source, env: Vec<_>, args: Vec<_>, explicit: Vec<_>, expected, diagnostic| {
            cases.push(Case {
                name,
                input: "Work:src/entry.asm",
                source,
                env,
                args,
                explicit,
                files: vec![],
                expected,
                diagnostic,
            });
        };
    add(
        "cpu-default",
        " nop\n",
        vec![("OPFORGE_CPU", " 68020 ")],
        vec![],
        vec!["--cpu", "68020"],
        Some(vec![0x4e, 0x71]),
        None,
    );
    add(
        "explicit-cpu",
        " nop\n",
        vec![("OPFORGE_CPU", "invalid")],
        vec!["--cpu", "68020"],
        vec!["--cpu", "68020"],
        Some(vec![0x4e, 0x71]),
        None,
    );
    add(
        "source-cpu",
        ".cpu 6502\n nop\n",
        vec![("OPFORGE_CPU", "68020")],
        vec![],
        vec!["--cpu", "68020"],
        Some(vec![0xea]),
        None,
    );
    add(
        "defines-csv",
        " .byte VALUE,OTHER\n",
        vec![
            ("OPFORGE_CPU", "68020"),
            ("OPFORGE_DEFINES", " , VALUE=1, , VALUE=2, OTHER=4, "),
        ],
        vec![],
        vec![
            "--cpu", "68020", "-D", "VALUE=1", "-D", "VALUE=2", "-D", "OTHER=4",
        ],
        Some(vec![2, 4]),
        None,
    );
    add(
        "defines-explicit-case",
        " .byte VALUE,OTHER\n",
        vec![
            ("OPFORGE_CPU", "68020"),
            ("OPFORGE_DEFINES", "VALUE=1,OTHER=4"),
        ],
        vec!["-D", "value=3"],
        vec!["--cpu", "68020", "-D", "value=3", "-D", "OTHER=4"],
        Some(vec![3, 4]),
        None,
    );
    add(
        "syntax-default",
        " DCB.B 2,$42\n",
        vec![("OPFORGE_CPU", "68020"), ("OPFORGE_SYNTAX", " mot ")],
        vec![],
        vec!["--cpu", "68020", "--syntax", "mot"],
        Some(vec![66, 66]),
        None,
    );
    add(
        "syntax-explicit",
        " .byte 9\n",
        vec![("OPFORGE_CPU", "68020"), ("OPFORGE_SYNTAX", "invalid")],
        vec!["--syntax", "opforge"],
        vec!["--cpu", "68020", "--syntax", "opforge"],
        Some(vec![9]),
        None,
    );
    add(
        "invalid-syntax",
        ".cpu 68020\n .byte 1\n",
        vec![("OPFORGE_SYNTAX", "invalid")],
        vec![],
        vec!["--syntax", "invalid"],
        None,
        Some("OPFORGE_SYNTAX"),
    );
    add(
        "invalid-cpu-package",
        " nop\n",
        vec![("OPFORGE_CPU", "invalid")],
        vec![],
        vec!["--cpu", "invalid"],
        None,
        Some("package: missing, invalid or incompatible runtime package"),
    );
    add(
        "no-env-before-validation",
        ".cpu 68020\n .byte 1\n",
        vec![
            ("OPFORGE_CPU", "invalid"),
            ("OPFORGE_DEFINES", "=bad"),
            ("OPFORGE_SYNTAX", "invalid"),
            ("OPFORGE_MODULE_PATHS", "Work:missing;Work:absent"),
            ("OPFORGE_INCLUDE_PATHS", "Work:missing;Work:absent"),
        ],
        vec!["--no-env"],
        vec![],
        Some(vec![1]),
        None,
    );
    add(
        "runtime-package",
        ".module main\n.use remote\n INCLUDE \"runtime.i\"\n DCB.B 2,VALUE\n.byte remote.REMOTE_VALUE\n.endmodule\n",
        vec![
            ("OPFORGE_CPU", "invalid"),
            ("OPFORGE_DEFINES", "VALUE=7"),
            ("OPFORGE_SYNTAX", "mot"),
            ("OPFORGE_INCLUDE_PATHS", "Work:runtime-inc"),
            ("OPFORGE_MODULE_PATHS", "Work:runtime-mod"),
        ],
        vec!["--runtime-package", "Work:runtime.bin"],
        vec!["--cpu", "68020", "--syntax", "mot", "-D", "VALUE=7", "-I", "Work:runtime-inc", "-M", "Work:runtime-mod"],
        Some(vec![9, 7, 7, 23]),
        None,
    );
    cases.last_mut().unwrap().files = vec![
        ("runtime-inc/runtime.i", ".byte 9\n"),
        (
            "runtime-mod/remote.asm",
            ".module remote\n.cpu 68020\n.pub\nREMOTE_VALUE=23\n.endmodule\n",
        ),
    ];
    for (name, source, expected) in [
        (
            "include-environment-first",
            ".cpu 68020\n.include \"chosen.i\"\n",
            Some(vec![17]),
        ),
        (
            "include-local-first",
            ".cpu 68020\n.include \"local.i\"\n",
            Some(vec![33]),
        ),
    ] {
        cases.push(Case {
            name,
            input: "Work:src/entry.asm",
            source,
            env: vec![("OPFORGE_INCLUDE_PATHS", " ; Work:env-inc ; ; Work:empty ; ")],
            args: vec!["-I", "Work:cli-inc"],
            explicit: vec![
                "-I",
                "Work:env-inc",
                "-I",
                "Work:empty",
                "-I",
                "Work:cli-inc",
            ],
            files: vec![
                ("env-inc/chosen.i", ".byte 17\n"),
                ("cli-inc/chosen.i", ".byte 238\n"),
                ("src/local.i", ".byte 33\n"),
                ("env-inc/local.i", ".byte 239\n"),
                ("empty/.keep", ""),
            ],
            expected,
            diagnostic: None,
        });
    }
    for (name, env, args) in [
        (
            "bare-environment",
            vec![("OPFORGE_INCLUDE_PATHS", "inc")],
            vec!["-I", "later"],
        ),
        (
            "bare-explicit",
            vec![],
            vec!["--no-env", "-I", "inc", "-I", "later"],
        ),
    ] {
        cases.push(Case {
            name,
            input: "entry.asm",
            source: ".cpu 68020\n.include \"chosen.i\"\n.include \"local.i\"\n",
            env,
            args,
            explicit: vec!["-I", "Work:inc", "-I", "Work:later"],
            files: vec![
                ("local.i", ".byte 33\n"),
                ("inc/local.i", ".byte 99\n"),
                ("inc/chosen.i", ".byte 17\n"),
                ("later/chosen.i", ".byte 44\n"),
            ],
            expected: Some(vec![17, 33]),
            diagnostic: None,
        });
    }
    for duplicate in [false, true] {
        let mut files = vec![
            (
                "env-mod/remote.asm",
                ".module remote\n.cpu 68020\n.pub\nVALUE=23\n.endmodule\n",
            ),
            (
                "src/sibling.asm",
                ".module sibling\n.cpu 68020\n.pub\nVALUE=31\n.endmodule\n",
            ),
            ("cli-mod/.keep", ""),
            ("empty/.keep", ""),
        ];
        if duplicate {
            files.push((
                "cli-mod/duplicate.asm",
                ".module remote\n.cpu 68020\n.pub\nVALUE=99\n.endmodule\n",
            ));
        }
        cases.push(Case {
            input: "Work:src/entry.asm",
            name: if duplicate {
                "module-duplicate-ambiguous"
            } else {
                "module-environment-roots"
            },
            source: ".module main\n.cpu 68020\n.use remote\n.use sibling\n.byte remote.VALUE,sibling.VALUE\n.endmodule\n",
            env: vec![("OPFORGE_MODULE_PATHS", " ; Work:env-mod ; ; Work:empty ; ")],
            args: vec!["-M", "Work:cli-mod"],
            explicit: vec![
                "-M",
                "Work:env-mod",
                "-M",
                "Work:empty",
                "-M",
                "Work:cli-mod",
            ],
            files,
            expected: if duplicate { None } else { Some(vec![23, 31]) },
            diagnostic: if duplicate {
                Some("binary source: unsupported or invalid input")
            } else {
                None
            },
        });
    }
    for case in &mut cases {
        if case
            .explicit
            .windows(2)
            .any(|pair| pair == ["--syntax", "mot"])
        {
            case.files.push((
                "src/mot.i",
                include_str!("../../../../support/compat/mot.i"),
            ));
        }
    }
    cases
}

fn relative_input(case: &Case) -> &'static str {
    case.input.strip_prefix("Work:").unwrap_or(case.input)
}

fn oracle(case: &Case) -> Option<Vec<u8>> {
    // An invalid syntax choice is rejected before assembly. Avoid the shared
    // assembly helper's exiting clap parser for this equivalent explicit case.
    if let Err(error) = Cli::try_parse_from(
        ["opforge", "--no-env"]
            .into_iter()
            .chain(case.explicit.iter().copied()),
    ) {
        assert_eq!(case.diagnostic, Some("OPFORGE_SYNTAX"), "{}", case.name);
        assert!(error.to_string().contains("--syntax"));
        return None;
    }
    let dir = scratch();
    let source_dir = dir
        .0
        .join(relative_input(case))
        .parent()
        .unwrap()
        .to_owned();
    fs::create_dir_all(&source_dir).unwrap();
    for (relative, source) in &case.files {
        let path = dir.0.join(relative);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, source).unwrap();
    }
    let args: Vec<_> = case
        .explicit
        .iter()
        .map(|arg| {
            arg.strip_prefix("Work:").map_or_else(
                || (*arg).into(),
                |path| dir.0.join(path).to_string_lossy().into_owned(),
            )
        })
        .collect();
    let refs: Vec<_> = args.iter().map(String::as_str).collect();
    let result = oracle_with_args(&source_dir, case.source, &[], &refs);
    assert_eq!(
        result.as_ref().ok(),
        case.expected.as_ref(),
        "{}: {result:?}",
        case.name
    );
    result.ok()
}

#[test]
fn environment_cli_desktop_oracles() {
    for case in cases() {
        oracle(&case);
    }
}

#[test]
#[ignore = "requires configured FS-UAE; fresh Shell environment defaults"]
fn environment_cli_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = build_image(&root, &dir.0);
    // Exercise the same current capsule via the explicit package route.
    let package = fs::read(dir.0.join("native/embedded/m68020--motorola68k.bin")).unwrap();
    let cases = cases();
    let oracles: Vec<_> = cases.iter().map(oracle).collect();
    let files: Vec<Vec<_>> =
        cases
            .iter()
            .map(|case| {
                std::iter::once(OpforgeNativeCliGuestFile {
                    relative_path: relative_input(case),
                    bytes: case.source.as_bytes(),
                })
                .chain(
                    case.files
                        .iter()
                        .map(|(relative_path, text)| OpforgeNativeCliGuestFile {
                            relative_path,
                            bytes: text.as_bytes(),
                        }),
                )
                .chain(case.args.contains(&"--runtime-package").then_some(
                    OpforgeNativeCliGuestFile {
                        relative_path: "runtime.bin",
                        bytes: &package,
                    },
                ))
                .collect()
            })
            .collect();
    let commands: Vec<_> = cases
        .iter()
        .map(|case| {
            // Set changes only this disposable guest Shell, never the host or ENV:.
            let mut command = "--no-env --version >NIL:\n".to_string();
            for name in [
                "OPFORGE_CPU",
                "OPFORGE_DEFINES",
                "OPFORGE_INCLUDE_PATHS",
                "OPFORGE_MODULE_PATHS",
                "OPFORGE_SYNTAX",
            ] {
                command.push_str(&format!("Set {name} \" \"\n"));
            }
            for (name, value) in &case.env {
                command.push_str(&format!("Set {name} \"{value}\"\n"));
            }
            command.push_str(&format!(
                "OPForgeBatch:build/opforge {} --bin Work:out.bin {}",
                case.input,
                case.args.join(" ")
            ));
            command
        })
        .collect();
    let native: Vec<_> = cases
        .iter()
        .enumerate()
        .map(|(index, case)| OpforgeNativeCliParityCase {
            name: case.name,
            cpu_override: "68020",
            extra_assembly_defines: &[],
            source_override: Some(case.source.as_bytes()),
            command_template: Some(&commands[index]),
            package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
            extra_guest_files: &files[index],
            proof: match &oracles[index] {
                Some(rust_oracle) => OpforgeNativeCliProof::ExactArtifact {
                    relative_path: "Work/out.bin",
                    rust_oracle,
                },
                None => OpforgeNativeCliProof::ExpectedFailureContaining(case.diagnostic.unwrap()),
            },
        })
        .collect();
    let results = run_prebuilt_compact_cli_breadth_from_env(&root, &native, &image, 24).unwrap();
    assert_eq!(results.len(), cases.len());
    let mut failures = vec![];
    for (case, result) in cases.iter().zip(results) {
        if let Some(error) = result.error {
            failures.push(format!("{}: {error}", case.name));
        }
        match result.run {
            Some(run)
                if run.protocol_completed
                    && run.exit_code == Some(if case.expected.is_some() { 0 } else { 20 }) =>
            {
                if case.expected.is_none()
                    && run
                        .captured_artifacts
                        .contains_key(Path::new("Work/out.bin"))
                {
                    failures.push(format!("{} emitted a binary on rejection", case.name));
                }
            }
            run => failures.push(format!(
                "{}: missing fresh completion or wrong exit: {:?}",
                case.name,
                run.map(|run| (run.protocol_completed, run.exit_code))
            )),
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}
