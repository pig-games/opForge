// SPDX-License-Identifier: GPL-3.0-or-later
//! CLI routing cases with live Desktop oracles and fresh native artifact proofs.
use super::native_iterable_loops::{build_targets, scratch};
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};

const IMPLICIT: &str = ".cpu 68020\n.export _Table\n_Table:\n .long _Table+4\n rts\n";
const SENTINEL: &[u8] = b"destination sentinel\0\xff";
const NAMED: &str = r#".syntax mot
.cpu 68020
.export _C
.export _D
.export _B
.extern _E
 SECTION text,CODE_F
 nop
_C:
 DC.L _D+4,_E
 rts
 SECTION gfx,DATA_C
 DC.L _B
_D:
 DC.L _E-4,_C
 DC.B $23
 SECTION work,BSS
 DS.B 6
_B:
 DS.B 2
"#;

type ExpectedFile = (&'static str, Vec<u8>);

struct Case {
    name: &'static str,
    args: Vec<&'static str>,
    files: Vec<ExpectedFile>,
    outputs: Vec<ExpectedFile>,
    absent: Vec<&'static str>,
    // Desktop and the guest have distinct diagnostic renderers.
    rejection: Option<(&'static str, &'static str)>,
    replace_destination: bool,
}

impl Case {
    fn new(
        name: &'static str,
        args: &[&'static str],
        source: &str,
        outputs: Vec<ExpectedFile>,
    ) -> Self {
        Self {
            name,
            args: args.to_vec(),
            files: vec![("main.s", source.as_bytes().to_vec())],
            absent: ["main.bin", "main.hunk", "main.o", "unit.o", "unit.custom.o"]
                .into_iter()
                .filter(|path| !outputs.iter().any(|(output, _)| output == path))
                .collect(),
            outputs,
            rejection: None,
            replace_destination: false,
        }
    }
}

fn hunk_object_cases() -> Vec<Case> {
    let object = |path| (path, expected_object(path, false));
    let executable = || {
        let bytes = [
            1011u32, 0, 1, 0, 0, 2, 1001, 2, 4, 0x4e750000, 1004, 1, 0, 0, 0, 1010,
        ]
        .into_iter()
        .flat_map(u32::to_be_bytes)
        .collect();
        ("app.hunk", bytes)
    };
    let mut cases = vec![];
    for (name, args, output) in [
        (
            "omitted-positional",
            &["Work:main.s", "--hunk-object"][..],
            "main.o",
        ),
        (
            "omitted-infile",
            &["-i", "Work:main.s", "--hunk-object"],
            "main.o",
        ),
        (
            "explicit-extension",
            &["Work:main.s", "--hunk-object", "unit.custom"],
            "unit.custom",
        ),
        (
            "explicit-extensionless",
            &["Work:main.s", "--hunk-object", "unit"],
            "unit",
        ),
        (
            "explicit-option-first",
            &["--hunk-object", "unit.o", "Work:main.s"],
            "unit.o",
        ),
        (
            "explicit-work-path",
            &["Work:main.s", "--hunk-object", "Work:unit.o"],
            "unit.o",
        ),
        (
            "explicit-infile",
            &["--hunk-object", "unit.o", "-i", "Work:main.s"],
            "unit.o",
        ),
    ] {
        cases.push(Case::new(name, args, IMPLICIT, vec![object(output)]));
    }
    let mut replacement = Case::new(
        "replace-existing-destination",
        &["Work:main.s", "--hunk-object", "replacement.o"],
        IMPLICIT,
        vec![
            ("replacement.before", SENTINEL.to_vec()),
            object("replacement.o"),
        ],
    );
    replacement
        .files
        .push(("replacement.seed", SENTINEL.to_vec()));
    replacement.replace_destination = true;
    cases.push(replacement);

    let cli = &["Work:main.s", "--hunk-object"][..];
    let unit = format!("{IMPLICIT}.output \"declared.o\",format=hunk-object\n");
    cases.push(Case::new(
        "distinct-executable",
        cli,
        &format!("{IMPLICIT}.output \"app.hunk\",format=hunk\n"),
        vec![object("main.o"), executable()],
    ));
    cases.push(Case::new(
        "distinct-object",
        cli,
        &unit,
        vec![object("main.o"), object("declared.o")],
    ));
    cases.push(Case::new(
        "source-object",
        &["Work:main.s"],
        &unit,
        vec![object("declared.o")],
    ));
    cases.push(Case::new(
        "source-object-and-cli-executable",
        &["Work:main.s", "--hunk", "app.hunk"],
        &unit,
        vec![object("declared.o"), executable()],
    ));
    let mut named = Case::new(
        "named-sections",
        cli,
        NAMED,
        vec![("main.o", expected_object("main.o", true))],
    );
    named.files.push((
        "mot.i",
        include_bytes!("../../../../support/compat/mot.i").to_vec(),
    ));
    cases.push(named);

    let invalid = ("--hunk-object", "invalid or unsupported arguments");
    let ambiguous = ("Ambiguous --hunk-object filename", "invalid input");
    let conflict = ("Hunk object destination conflicts", "output failed");
    for (name, args, declaration, diagnostic) in [
        (
            "empty-filename",
            &["Work:main.s", "--hunk-object", ""][..],
            "",
            invalid,
        ),
        (
            "empty-equals",
            &["Work:main.s", "--hunk-object="],
            "",
            invalid,
        ),
        (
            "ambiguous-input",
            &["--hunk-object", "Work:main.s"],
            "",
            ambiguous,
        ),
        (
            "ambiguous-directory",
            &["--hunk-object", "Work:"],
            "",
            ambiguous,
        ),
        (
            "source-collision",
            &[
                "Work:main.s",
                "--hunk-object",
                "Work:main.s",
                "-l",
                "Work:listing.lst",
            ],
            "",
            conflict,
        ),
        (
            "listing-collision",
            &[
                "Work:main.s",
                "--hunk-object",
                "collision.o",
                "-l",
                "Work:collision.o",
            ],
            "",
            conflict,
        ),
        (
            "nonexistent-alias-collision",
            &[
                "Work:main.s",
                "--hunk-object",
                "fresh.o",
                "-l",
                "Work:fresh.o",
            ],
            "",
            conflict,
        ),
        (
            "declared-collision",
            &[
                "Work:main.s",
                "--hunk-object",
                "collision.o",
                "-l",
                "Work:listing.lst",
            ],
            ".output \"collision.o\",format=hunk\n",
            conflict,
        ),
        (
            "omitted-collision",
            cli,
            ".output \"main.o\",format=hunk-object\n",
            conflict,
        ),
    ] {
        let mut probe = Case::new(name, args, &format!("{IMPLICIT}{declaration}"), vec![]);
        probe.rejection = Some(diagnostic);
        probe.absent.extend(["unit", "fresh.o"]);
        probe.absent.retain(|path| *path != "main.o");
        probe.files.extend([
            ("main.o", SENTINEL.to_vec()),
            ("collision.o", SENTINEL.to_vec()),
            ("listing.lst", b"listing sentinel\0\xfe".to_vec()),
        ]);
        cases.push(probe);
    }
    let mut explicit = Case::new("dotted-sections-need-source-selection", &["Work:main.s", "-l", "Work:listing.lst", "--hunk-object"],
        ".cpu 68020\n.section text,kind=code\n rts\n.endsection\n.output \"selected.o\",format=hunk-object,sections=text\n", vec![]);
    explicit.files.extend([
        ("selected.o", SENTINEL.to_vec()),
        ("listing.lst", SENTINEL.to_vec()),
    ]);
    explicit.rejection = Some(("requires implicit CODE", "unsupported or invalid input"));
    cases.push(explicit);
    let mut include = Case::new(
        "included-source-collision",
        &[
            "Work:main.s",
            "--hunk-object",
            "part.i",
            "-l",
            "listing.lst",
        ],
        ".cpu 68020\n.include \"part.i\"\n",
        vec![],
    );
    include.files.extend([
        ("part.i", b" nop\n rts\n".to_vec()),
        ("listing.lst", SENTINEL.to_vec()),
    ]);
    include.rejection = Some(conflict);
    cases.push(include);
    cases.extend(binary_input_cases());
    cases
}

fn binary_input_cases() -> Vec<Case> {
    // A selected binary input does not have a source-line origin. Exercise it
    // without a listing so listing support cannot mask a destination conflict.
    let payload = b" nop\n\n";
    let input = |path| format!(".cpu 68020\n nop\n .incbin \"{path}\"\n");
    let bytes = [
        999u32, 2, 0x6d61696e, 0x2e6f0000, 1000, 1, 0x434f4445, 1001, 2, 0x4e71206e, 0x6f700a0a,
        1010,
    ]
    .into_iter()
    .flat_map(u32::to_be_bytes)
    .collect();
    let mut positive = Case::new(
        "binary-input-distinct",
        &["Work:main.s", "--hunk-object"],
        &input("piece.s"),
        vec![("main.o", bytes)],
    );
    positive.files.push(("piece.s", payload.to_vec()));
    let mut cases = vec![positive];
    for (name, args, asset, declaration) in [
        (
            "binary-input-explicit",
            &["Work:main.s", "--hunk-object", "piece.s"][..],
            "piece.s",
            "",
        ),
        (
            "binary-input-derived",
            &["Work:main.s", "--hunk-object"],
            "main.o",
            "",
        ),
        (
            "binary-input-declared",
            &["Work:main.s"],
            "piece.s",
            ".output \"piece.s\",format=hunk-object\n",
        ),
    ] {
        let mut case = Case::new(name, args, &(input(asset) + declaration), vec![]);
        case.files.push((asset, payload.to_vec()));
        case.absent.retain(|path| *path != asset);
        case.rejection = Some(("destination conflicts", "output failed"));
        cases.push(case);
    }
    cases
}

fn expected_object(name: &str, named: bool) -> Vec<u8> {
    // Match basenames: HUNK_UNIT deliberately contains the complete output name.
    let mut bytes = vec![];
    let words = name.len().div_ceil(4);
    bytes.extend(999u32.to_be_bytes());
    bytes.extend((words as u32).to_be_bytes());
    bytes.extend(name.as_bytes());
    bytes.resize(8 + words * 4, 0);
    let body: &[u32] = if named {
        // SECTION starts with the existing empty implicit CODE hunk. Its slot
        // remains part of the relocation indices for subsequent named hunks.
        &[
            1000, 1, 0x434f4445, 1001, 0, 1010, 1000, 1, 0x74657874, 0x800003e9, 3, 0x4e710000,
            0x00080000, 0x00004e75, 1004, 1, 2, 2, 0, 1007, 0x81000001, 0x5f450000, 1, 6,
            0x01000001, 0x5f430000, 2, 0, 1010, 1000, 1, 0x67667800, 0x400003ea, 4, 6, 0xfffffffc,
            2, 0x23000000, 1004, 1, 1, 8, 1, 3, 0, 0, 1007, 0x81000001, 0x5f450000, 1, 4,
            0x01000001, 0x5f440000, 4, 0, 1010, 1000, 1, 0x776f726b, 1003, 2, 1007, 0x01000001,
            0x5f420000, 6, 0, 1010,
        ]
    } else {
        &[
            1000, 1, 0x434f4445, 1001, 2, 4, 0x4e754e71, 1004, 1, 0, 0, 0, 1007, 0x01000002,
            0x5f546162, 0x6c650000, 0, 0, 1010,
        ]
    };
    bytes.extend(body.iter().flat_map(|word| word.to_be_bytes()));
    bytes
}

fn host_oracle(case: &Case) -> Vec<(String, Vec<u8>)> {
    let dir = scratch();
    for (path, bytes) in &case.files {
        fs::write(dir.0.join(path), bytes).unwrap();
    }
    if case.replace_destination {
        fs::write(dir.0.join("replacement.o"), SENTINEL).unwrap();
        fs::write(dir.0.join("replacement.before"), SENTINEL).unwrap();
    }
    let args = ["opforge", "--no-env"]
        .into_iter()
        .map(str::to_owned)
        .chain(case.args.iter().enumerate().map(|(index, arg)| {
            arg.strip_prefix("Work:").map_or_else(
                || (*arg).to_owned(),
                |path| {
                    // Output operands are anchored by config.out_dir. Inputs
                    // use absolute host paths without changing process cwd.
                    if !path.is_empty()
                        && index > 0
                        && ["--hunk-object", "--hunk", "-l", "--bin"]
                            .contains(&case.args[index - 1])
                    {
                        path.to_owned()
                    } else {
                        dir.0.join(path).to_string_lossy().into_owned()
                    }
                },
            )
        }));
    let result = Cli::try_parse_from(args)
        .map_err(|error| error.to_string())
        .and_then(|cli| {
            let mut config = validate_cli(&cli).map_err(|error| format!("{error:?}"))?;
            config.out_dir = Some(dir.0.clone());
            run_with_validated_cli_with_context(&cli, &config).map_err(|error| format!("{error:?}"))
        });
    assert_eq!(
        result.is_err(),
        case.rejection.is_some(),
        "{}: {result:?}",
        case.name
    );
    if let Some((host_message, _)) = case.rejection {
        assert!(
            result.as_ref().unwrap_err().contains(host_message),
            "{}: expected {host_message:?}: {result:?}",
            case.name
        );
    }
    for (path, bytes) in &case.files {
        assert_eq!(
            fs::read(dir.0.join(path)).unwrap(),
            *bytes,
            "{} changed {path}",
            case.name
        );
    }
    for path in &case.absent {
        assert!(
            !dir.0.join(path).exists(),
            "{} unexpectedly emitted {path}",
            case.name
        );
    }
    case.outputs
        .iter()
        .map(|(path, expected)| {
            let bytes = fs::read(dir.0.join(path))
                .unwrap_or_else(|error| panic!("{} missing {path}: {error}", case.name));
            assert_eq!(&bytes, expected, "{} {path} contents", case.name);
            (format!("Work/{path}"), bytes)
        })
        .collect()
}

#[test]
fn native_cli_parity_hunk_object_desktop_oracles() {
    for case in hunk_object_cases() {
        host_oracle(&case);
    }
}

fn current_image(root: &Path) -> Vec<u8> {
    let dir = scratch();
    // Deliberately bypass frozen-image overrides: this suite qualifies current code.
    build_targets(root, &dir.0, &["68020"])
}

#[test]
fn native_cli_parity_current_build() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    assert!(!current_image(&root).is_empty());
}

#[test]
#[ignore = "requires configured FS-UAE; fresh current-build Hunk object CLI parity"]
fn native_cli_parity_hunk_object_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let cases = hunk_object_cases();
    let oracles: Vec<_> = cases.iter().map(host_oracle).collect();
    let artifacts: Vec<Vec<_>> = oracles
        .iter()
        .map(|outputs| {
            outputs
                .iter()
                .map(
                    |(relative_path, rust_oracle)| OpforgeNativeCliExpectedArtifact {
                        relative_path,
                        rust_oracle,
                    },
                )
                .collect()
        })
        .collect();
    let files: Vec<Vec<_>> = cases
        .iter()
        .map(|case| {
            case.files
                .iter()
                .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
                    relative_path,
                    bytes,
                })
                .collect()
        })
        .collect();
    let commands: Vec<_> = cases
        .iter()
        .map(|case| {
            let args = std::iter::once("--no-env")
                .chain(case.args.iter().copied())
                .map(|arg| format!("\"{}\"", arg.replace('*', "**").replace('"', "*\"")))
                .collect::<Vec<_>>()
                .join(" ");
            if case.replace_destination {
                // Proof outputs are cleared before launch. Seed the destination
                // afterwards and prove its previous bytes in this fresh run.
                format!("--no-env --version >NIL:\nC:Copy Work:replacement.seed Work:replacement.o\nIf WARN\nQuit 20\nEndIf\nC:Copy Work:replacement.o Work:replacement.before\nIf WARN\nQuit 20\nEndIf\nOPForgeBatch:build/opforge {args}")
            } else {
                args
            }
        })
        .collect();
    let native: Vec<_> = cases
        .iter()
        .enumerate()
        .map(|(index, case)| OpforgeNativeCliParityCase {
            name: case.name,
            cpu_override: "68020",
            extra_assembly_defines: &[],
            source_override: Some(&case.files[0].1),
            command_template: Some(&commands[index]),
            package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
            extra_guest_files: &files[index],
            proof: match case.rejection {
                Some((_, message)) => OpforgeNativeCliProof::ExpectedFailureContaining(message),
                None => OpforgeNativeCliProof::ExactArtifacts(&artifacts[index]),
            },
        })
        .collect();
    let results =
        run_prebuilt_compact_cli_breadth_from_env(&root, &native, &current_image(&root), 8)
            .unwrap();
    assert_eq!(results.len(), cases.len());
    let mut failures = vec![];
    for (case, result) in cases.iter().zip(results) {
        if let Some(error) = &result.error {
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
        for (path, bytes) in &case.files {
            if run
                .captured_artifacts
                .get(&PathBuf::from(format!("Work/{path}")))
                != Some(bytes)
            {
                failures.push(format!("{} changed or removed {path}", case.name));
            }
        }
        for path in &case.absent {
            if run
                .captured_artifacts
                .contains_key(&PathBuf::from(format!("Work/{path}")))
            {
                failures.push(format!("{} unexpectedly emitted {path}", case.name));
            }
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}
