// SPDX-License-Identifier: GPL-3.0-or-later
//! CLI-input checkpoint: live Rust file trees and fresh compact Shell proofs.
//! The CPU selection suite covers the broader preamble and package matrix.
use super::*;
use crate::native_package_build::{build_native_packages, EmbedSelection, NativePackageBuild};
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli, VERSION};

type Tree = &'static [(&'static str, &'static [u8])];

const SEARCH_TREE: Tree = &[
    ("project space/main.asm", b".module main\n.cpu 68020\n.use values as v\n.org $1000\n.include \"nested/outer.inc\"\n.byte v.value\n.endmodule\n.end\n"),
    ("project space/values.asm", b".module values\n.cpu 68020\n.pub\nvalue = 7\n.endmodule\n"),
    ("project space/nested/outer.inc", b".include \"own.inc\"\n.include \"root.inc\"\n.include \"explicit.inc\"\n"),
    ("project space/nested/own.inc", b".byte $11\n"),
    ("project space/own.inc", b".byte $ee\n"),
    ("project space/root.inc", b".byte $22\n"),
    ("includes space/own.inc", b".byte $ef\n"),
    ("includes space/root.inc", b".byte $fe\n"),
    ("includes space/explicit.inc", b".byte $33\n"),
];
const SHORT_TREE: Tree = &[
    ("short/main.s", b".module main\n.cpu 68020\n.use first\n.use second\n.include \"data.i\"\n.byte first.A,second.B\n.endmodule\n"),
    ("short/first.S", b".module first\n.cpu 68020\n.pub\nA = 17\n.endmodule\n"),
    ("short/second.I", b".module second\n.cpu 68020\n.pub\nB = 34\n.endmodule\n"),
    ("short/data.i", b".byte 5\n"),
];
const MODULE_TREE: Tree = &[
    ("entry.asm", b".module main\n.cpu 68020\n.use remote as r\n.org $1000\n moveq #r.value,d0\n rts\n.endmodule\n.end\n"),
    ("modules/remote.asm", b".module remote\n.cpu 68020\n.pub\nvalue = 42\n.endmodule\n"),
];
const HUNK_TREE: Tree = &[(
    "hunk.asm",
    b".module main\n.cpu 68020\n.section code, kind=code\n moveq #42,d0\n rts\n.endsection\n.output \"source.hunk\", format=hunk, sections=code\n.endmodule\n",
)];
const CURRENT_TREE: Tree = &[(
    "main.asm",
    b".module main\n.cpu 68020\n.byte $45,$67\n.endmodule\n",
)];
const ROOT_DEFAULT_TREE: Tree = &[
    ("src/main.asm", b".module main\n.cpu 68020\n.use lib.worker as worker\n.include \"shared/root.inc\"\n.section code,kind=code\n moveq #worker.VALUE+ROOT_VALUE,d0\n rts\n.endsection\n.output \"source.hunk\",format=hunk,sections=code\n.endmodule\n"),
    ("src/lib/worker.asm", b".module lib.worker\n.cpu 68020\n.pub\n.include \"../shared/value.inc\"\n.endmodule\n"),
    ("src/shared/value.inc", b"VALUE=19\n"),
    ("src/shared/root.inc", b".include \"root_value.inc\"\n"),
    ("src/root_value.inc", b"ROOT_VALUE=5\n"),
];

struct InputCase {
    name: &'static str,
    tree: Tree,
    entry: &'static str,
    include_roots: &'static [&'static str],
    module_roots: &'static [&'static str],
    command: &'static str,
    hunk: bool,
    binary_bytes: Option<&'static [u8]>,
    expected_path: &'static str,
    omitted_filename: bool,
    output_name: Option<&'static str>,
}

const INPUT_CASES: &[InputCase] = &[
    InputCase {
        name: "short-source-file",
        tree: SHORT_TREE,
        entry: "short/main.s",
        include_roots: &[],
        module_roots: &[],
        command: "--cpu 68020 Work:short/main.s --bin",
        hunk: false,
        binary_bytes: Some(&[5, 17, 34]),
        expected_path: "Work/main.bin",
        omitted_filename: true,
        output_name: None,
    },
    InputCase {
        name: "short-source-folder",
        tree: SHORT_TREE,
        entry: "short",
        include_roots: &[],
        module_roots: &[],
        command: "--cpu 68020 Work:short --bin",
        hunk: false,
        binary_bytes: Some(&[5, 17, 34]),
        expected_path: "Work/short.bin",
        omitted_filename: true,
        output_name: None,
    },
    InputCase {
        name: "directory-default-roots-only",
        tree: ROOT_DEFAULT_TREE,
        entry: "src",
        include_roots: &[],
        module_roots: &[],
        command: "src",
        hunk: true,
        binary_bytes: None,
        expected_path: "Work/source.hunk",
        omitted_filename: false,
        output_name: None,
    },
    InputCase {
        name: "directory-default-root-with-extra-include",
        tree: ROOT_DEFAULT_TREE,
        entry: "src",
        include_roots: &[],
        module_roots: &[],
        command: "src -I src/shared",
        hunk: true,
        binary_bytes: None,
        expected_path: "Work/source.hunk",
        omitted_filename: false,
        output_name: None,
    },
    InputCase {
        name: "file-default-roots-only",
        tree: ROOT_DEFAULT_TREE,
        entry: "src/main.asm",
        include_roots: &[],
        module_roots: &[],
        command: "src/main.asm",
        hunk: true,
        binary_bytes: None,
        expected_path: "Work/source.hunk",
        omitted_filename: false,
        output_name: None,
    },
    InputCase {
        name: "dot-current-directory",
        tree: CURRENT_TREE,
        entry: ".",
        include_roots: &[],
        module_roots: &[],
        command: "--cpu 68020 . --bin Work:output.bin",
        hunk: false,
        binary_bytes: Some(&[0x45, 0x67]),
        expected_path: "Work/output.bin",
        omitted_filename: false,
        output_name: None,
    },
    InputCase {
        name: "omitted-current-directory",
        tree: CURRENT_TREE,
        entry: ".",
        include_roots: &[],
        module_roots: &[],
        command: "--cpu 68020 --bin Work:output.bin",
        hunk: false,
        binary_bytes: Some(&[0x45, 0x67]),
        expected_path: "Work/output.bin",
        omitted_filename: false,
        output_name: None,
    },
    InputCase {
        name: "omitted-input-source-target",
        tree: CURRENT_TREE,
        entry: ".",
        include_roots: &[],
        module_roots: &[],
        command: "--bin Work:output.bin",
        hunk: false,
        binary_bytes: Some(&[0x45, 0x67]),
        expected_path: "Work/output.bin",
        omitted_filename: false,
        output_name: None,
    },
    InputCase {
        name: "directory-main-and-root-defaults",
        tree: SEARCH_TREE,
        entry: "project space",
        include_roots: &["includes space"],
        module_roots: &[],
        command: "--cpu 68020 \"Work:project space\" --bin Work:output.bin -I \"Work:includes space\"",
        hunk: false,
        binary_bytes: Some(&[0x11, 0x22, 0x33, 7]),
        expected_path: "Work/output.bin",
        omitted_filename: false,
        output_name: None,
    },
    InputCase {
        name: "quoted-file-attached-input-and-long-equals",
        tree: SEARCH_TREE,
        entry: "project space/main.asm",
        include_roots: &["includes space"],
        module_roots: &[],
        command: "--cpu=68020 -i\"Work:project space/main.asm\" --include-path=\"Work:includes space\" --bin=Work:output.bin",
        hunk: false,
        binary_bytes: Some(&[0x11, 0x22, 0x33, 7]),
        expected_path: "Work/output.bin",
        omitted_filename: false,
        output_name: None,
    },
    InputCase {
        name: "separator-positional-and-attached-search-output",
        tree: MODULE_TREE,
        entry: "entry.asm",
        include_roots: &[],
        module_roots: &["modules"],
        command: "--cpu=68020 -MWork:modules -bWork:output.bin -- Work:entry.asm",
        hunk: false,
        binary_bytes: Some(&[0x70, 0x2a, 0x4e, 0x75]),
        expected_path: "Work/output.bin",
        omitted_filename: false,
        output_name: None,
    },
    InputCase {
        name: "attached-equals-and-hidden-output",
        tree: MODULE_TREE,
        entry: "entry.asm",
        include_roots: &[],
        module_roots: &["modules"],
        command: "--cpu=68020 -i=Work:entry.asm -M=Work:modules -b=Work:.image",
        hunk: false,
        binary_bytes: Some(&[0x70, 0x2a, 0x4e, 0x75]),
        expected_path: "Work/.image.bin",
        omitted_filename: false,
        output_name: Some(".image"),
    },
    InputCase {
        name: "runtime-package-source-configured-hunk",
        tree: HUNK_TREE,
        entry: "hunk.asm",
        include_roots: &[],
        module_roots: &[],
        command: "--runtime-package=Work:runtime.bin --infile=Work:hunk.asm --hunk=Work:output.hunk",
        hunk: true,
        binary_bytes: None,
        expected_path: "Work/output.hunk",
        omitted_filename: false,
        output_name: None,
    },
    InputCase {
        name: "file-binary-filename-default",
        tree: MODULE_TREE,
        entry: "entry.asm",
        include_roots: &[],
        module_roots: &["modules"],
        command: "--cpu 68020 Work:entry.asm -MWork:modules --bin",
        hunk: false,
        binary_bytes: Some(&[0x70, 0x2a, 0x4e, 0x75]),
        expected_path: "Work/entry.bin",
        omitted_filename: true,
        output_name: None,
    },
    InputCase {
        name: "directory-binary-filename-default",
        tree: SEARCH_TREE,
        entry: "project space",
        include_roots: &["includes space"],
        module_roots: &[],
        command: "--cpu 68020 \"Work:project space\" -I\"Work:includes space\" --bin",
        hunk: false,
        binary_bytes: Some(&[0x11, 0x22, 0x33, 7]),
        expected_path: "Work/project space.bin",
        omitted_filename: true,
        output_name: None,
    },
];

fn scratch() -> PathBuf {
    use std::sync::atomic::{AtomicUsize, Ordering};

    // Concurrent cases can read the same clock tick within one test process.
    static NEXT: AtomicUsize = AtomicUsize::new(0);
    let dir = std::env::temp_dir().join(format!(
        "opforge-compact-cli-input-{}-{}-{}",
        std::process::id(),
        NEXT.fetch_add(1, Ordering::Relaxed),
        SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    fs::create_dir(&dir).unwrap();
    dir
}

fn rust_oracle(base: &Path, case: &InputCase) -> Vec<u8> {
    let dir = base.join(case.name);
    for (relative_path, bytes) in case.tree {
        let path = dir.join(relative_path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, bytes).unwrap();
    }
    let output = dir.join(if case.omitted_filename || case.output_name.is_some() {
        case.expected_path.strip_prefix("Work/").unwrap()
    } else if case.hunk {
        "source.hunk"
    } else {
        "oracle.bin"
    });
    let mut argv = vec![
        "opForge".to_string(),
        "--no-env".into(),
        dir.join(case.entry).to_string_lossy().into_owned(),
        "--cpu".into(),
        "68020".into(),
    ];
    // The native --hunk selects the source-configured artifact. Rust's --hunk
    // also synthesizes a separate artifact, so use the actual source declaration
    // as this Hunk oracle, as the existing native Hunk comparisons do.
    if !case.hunk {
        argv.push("--bin".into());
        if !case.omitted_filename {
            argv.push(
                case.output_name
                    .map(|name| dir.join(name))
                    .unwrap_or_else(|| output.clone())
                    .to_string_lossy()
                    .into_owned(),
            );
        }
    }
    for (flag, roots) in [("-M", case.module_roots), ("-I", case.include_roots)] {
        for root in roots {
            argv.extend([flag.into(), dir.join(root).to_string_lossy().into_owned()]);
        }
    }
    let cli = Cli::parse_from(argv);
    let mut config = validate_cli(&cli).expect("validate fresh Rust CLI oracle");
    config.out_dir = Some(dir);
    run_with_validated_cli_with_context(&cli, &config).expect("assemble actual Rust file tree");
    let oracle = fs::read(output).expect("read fresh Rust artifact");
    assert!(!oracle.is_empty());
    if let Some(expected) = case.binary_bytes {
        assert_eq!(
            oracle, expected,
            "{}: meaningful live Rust oracle",
            case.name
        );
    } else {
        assert_eq!(hunk::allocation(&oracle).unwrap().segments, 1);
    }
    oracle
}

pub(crate) fn assemble_cli(root: &Path, build: &NativePackageBuild) -> Vec<u8> {
    assemble_cli_with_defines(root, build, &[])
}

#[test]
#[ignore = "fresh native CLI definition proof; requires configured FS-UAE"]
fn compact_cli_defines() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    let image = fs::read(
        std::env::var_os("OPFORGE_CLI_DEFINES_IMAGE").expect("set OPFORGE_CLI_DEFINES_IMAGE"),
    )
    .unwrap();
    let packages = crate::native_package_build::test_family_packages(&["mos6502", "motorola68000"]);
    let mut failures = Vec::new();
    for cpu in ["6502", "68020"] {
        let body = format!(
            ".module main\n.cpu {cpu}\n\
             .ifdef Flag\n.use dependency as dep\n.include \"chosen.inc\"\n\
             .elseif Other\n.byte Amount\n.else\n.byte $ee\n.endif\n\
             .ifdef Unavailable\n.include \"unavailable.inc\"\n.endif\n\
             .ifndef Missing\n.byte 9\n.endif\n.endmodule\n"
        );
        let dependency =
            format!(".module dependency\n.cpu {cpu}\n.pub\nvalue = Amount+3\n.endmodule\n");
        let chosen = b".byte aMoUnT*4,Default,dep.value\n.text \"Amount\" ; Amount\n\
            .macro emit(value)\nAmount = $11\n.byte Amount,.value\n.endmacro\n.emit Amount\n\
            .ifdef Sp\n.byte 31\n.endif\n.ifdef A7\n.byte $fe\n.endif\n";
        let tree = [
            ("entry.asm", body.as_bytes()),
            ("dependency.asm", dependency.as_bytes()),
            ("chosen.inc", chosen),
        ];
        for (name, defs, flags, expected) in [
            ("control", &[][..], "", &[0xee, 9][..]),
            (
                "defines",
                &["Flag=0", "Amount=8", "amount=2+3", "Default", "SP=0"][..],
                "-DFlag=0 --define Amount=8 -D amount=2+3 --define=Default -D SP=0",
                &[14, 1, 8, b'A', b'm', b'o', b'u', b'n', b't', 17, 5, 31, 9][..],
            ),
            (
                "elseif",
                &["Other=", "Amount=(2 + 3)"][..],
                "--define=Other= -D\"Amount=(2 + 3)\"",
                &[5, 9][..],
            ),
        ] {
            let compare_cache = name == "defines";
            let name = format!("cli-defines-{cpu}-{name}");
            let case_dir = dir.join(&name);
            fs::create_dir(&case_dir).unwrap();
            for (relative, bytes) in tree {
                fs::write(case_dir.join(relative), bytes).unwrap();
            }
            let input = case_dir.join("entry.asm");
            let output = case_dir.join("output.bin");
            let rust_oracle = |defines: &[&str]| {
                let mut argv = vec![
                    "opforge",
                    "--no-env",
                    input.to_str().unwrap(),
                    "--cpu",
                    cpu,
                    "--bin",
                    output.to_str().unwrap(),
                ];
                for define in defines {
                    argv.extend(["-D", define]);
                }
                let cli = Cli::parse_from(argv);
                let config = validate_cli(&cli).unwrap();
                run_with_validated_cli_with_context(&cli, &config).unwrap();
                fs::read(&output).unwrap()
            };
            let oracle = rust_oracle(defs);
            assert_eq!(oracle, expected, "{name}");
            let prefix = format!("--no-env --cpu {cpu} Work:entry.asm -P Work:cpu-support");
            let mut command = format!("{prefix} --bin Work:output.bin {flags}");
            let mut artifacts = vec![OpforgeNativeCliExpectedArtifact {
                relative_path: "Work/output.bin",
                rust_oracle: &oracle,
            }];
            let changed_oracle;
            if compare_cache {
                let mut changed_defs = defs.to_vec();
                changed_defs.push("Amount=6");
                changed_oracle = rust_oracle(&changed_defs);
                assert_ne!(changed_oracle, oracle);
                command.push_str(&format!(
                    " >Work:cold.txt\nEcho $RC >Work:cold.rc\n\
                     Work:build/opforge {prefix} --bin Work:warm.bin {flags} >Work:warm.txt\n\
                     Echo $RC >Work:warm.rc\n\
                     Work:build/opforge {prefix} --bin Work:changed.bin {flags} -DAmount=6 >Work:changed.txt *>Work:changed.progress\n\
                     Echo $RC >Work:changed.rc\nC:Type Work:changed.txt\nC:Type Work:changed.progress"
                ));
                artifacts.extend([
                    OpforgeNativeCliExpectedArtifact {
                        relative_path: "Work/cold.rc",
                        rust_oracle: b"0\n",
                    },
                    OpforgeNativeCliExpectedArtifact {
                        relative_path: "Work/warm.rc",
                        rust_oracle: b"0\n",
                    },
                    OpforgeNativeCliExpectedArtifact {
                        relative_path: "Work/changed.rc",
                        rust_oracle: b"0\n",
                    },
                    OpforgeNativeCliExpectedArtifact {
                        relative_path: "Work/warm.bin",
                        rust_oracle: &oracle,
                    },
                    OpforgeNativeCliExpectedArtifact {
                        relative_path: "Work/changed.bin",
                        rust_oracle: &changed_oracle,
                    },
                ]);
            }
            let files: Vec<_> =
                tree.into_iter()
                    .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
                        relative_path,
                        bytes,
                    })
                    .chain(packages.iter().map(|(relative_path, bytes)| {
                        OpforgeNativeCliGuestFile {
                            relative_path,
                            bytes,
                        }
                    }))
                    .collect();
            let case = OpforgeNativeCliParityCase {
                name: &name,
                cpu_override: "68020",
                extra_assembly_defines: &[],
                source_override: Some(body.as_bytes()),
                command_template: Some(&command),
                package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
                extra_guest_files: &files,
                proof: OpforgeNativeCliProof::ExactArtifacts(&artifacts),
            };
            match run_prebuilt_compact_cli_case_from_env(&root, &case, &image) {
                Ok(FsUaeSmokeOutcome::Completed { runs })
                    if runs.len() == 1
                        && runs[0].protocol_completed
                        && runs[0].exit_code == Some(0) =>
                {
                    if compare_cache {
                        let counts = |phase: &str| {
                            let path = PathBuf::from(format!("Work/{phase}.txt"));
                            let bytes = &runs[0].captured_artifacts[&path];
                            super::native_incremental::counters(std::str::from_utf8(bytes).unwrap())
                        };
                        let (cold, warm, changed) =
                            (counts("cold"), counts("warm"), counts("changed"));
                        if cold.1 == 0 || warm != (cold.1, 0) || changed != cold {
                            failures.push(format!(
                                "{name}: cache counts {cold:?}, {warm:?}, {changed:?}"
                            ));
                        }
                    }
                    eprintln!("{name}: fresh exact bytes");
                }
                Ok(FsUaeSmokeOutcome::Completed { runs }) => failures.push(format!(
                    "{name}: invalid completion or exit status ({} runs)",
                    runs.len()
                )),
                Ok(FsUaeSmokeOutcome::Skipped(reason)) => {
                    failures.push(format!("{name}: {reason}"))
                }
                Err(error) => failures.push(format!("{name}: {error}")),
            }
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}

pub(crate) fn assemble_cli_with_defines(
    root: &Path,
    build: &NativePackageBuild,
    defines: &[&str],
) -> Vec<u8> {
    let mut argv = vec![
        "opForge".to_string(),
        "--no-env".into(),
        build.cli_source_path.to_string_lossy().into_owned(),
    ];
    argv.extend([
        "-M".into(),
        root.join("native/motorola68000/amigaos")
            .to_string_lossy()
            .into_owned(),
    ]);
    // Generated overlays resolve cross-directory native includes through the
    // explicitly declared composition root.
    argv.extend([
        "-I".into(),
        root.join("native/motorola68000/amigaos")
            .to_string_lossy()
            .into_owned(),
    ]);
    for define in defines {
        argv.extend(["--define".into(), (*define).into()]);
    }
    let cli = Cli::parse_from(argv);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(build.output_dir.clone());
    run_with_validated_cli_with_context(&cli, &config).unwrap_or_else(|error| match error {
        cli_core::CliRunError::Assembler { error, .. } => {
            panic!(
                "assemble current opforge: {}; diagnostics: {:?}",
                error.error(),
                error.diagnostics()
            )
        }
        cli_core::CliRunError::Workflow { error, .. } => {
            panic!("assemble current opforge: {error}")
        }
        cli_core::CliRunError::WarningsAsErrors { .. } => {
            panic!("assemble current opforge: warnings treated as errors")
        }
    });
    fs::read(build.output_dir.join("build/opforge")).unwrap()
}

#[test]
fn compact_cli_input_live_rust_oracles() {
    let scratch = scratch();
    let _cleanup = EphemeralArtifactDir(scratch.clone());
    for case in INPUT_CASES {
        rust_oracle(&scratch, case);
    }
}

#[test]
#[ignore = "fresh real-native CLI input proof; requires configured FS-UAE"]
fn compact_cli_input_defaults_and_argument_integration() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let scratch = scratch();
    let _cleanup = EphemeralArtifactDir(scratch.clone());
    let registry = engine::build_default_asm_registry();
    let build = build_native_packages(
        &registry,
        &scratch.join("native"),
        &root.join("native/motorola68000/amigaos/main.asm"),
        &EmbedSelection::Targets(vec!["68020".into()]),
    )
    .unwrap();
    let image = assemble_cli(&root, &build);
    let archive = fs::read(
        build
            .output_dir
            .join(super::compact_self_host_export::SELF_HOST_ARCHIVE),
    )
    .unwrap();
    let common = fs::read(
        build
            .output_dir
            .join(super::compact_self_host_export::SELF_HOST_COMMON),
    )
    .unwrap();
    let package = super::compact_self_host_export::checked_self_host_capsule(&common, &archive);
    let selected = std::env::var("OPFORGE_CLI_INPUT_CASES").ok();
    let wanted = |name: &str| {
        selected
            .as_ref()
            .is_none_or(|names| names.split(',').any(|item| item == name))
    };
    let mut attempted = 0;
    let mut failures = Vec::new();
    let mut run = |name: &str,
                   source: &[u8],
                   command: &str,
                   files: &[OpforgeNativeCliGuestFile<'_>],
                   proof: OpforgeNativeCliProof<'_>,
                   exit: i32| {
        if !wanted(name) {
            return;
        }
        attempted += 1;
        let case = OpforgeNativeCliParityCase {
            name,
            cpu_override: "68020",
            extra_assembly_defines: &[],
            source_override: Some(source),
            command_template: Some(command),
            package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
            extra_guest_files: files,
            proof,
        };
        match run_prebuilt_compact_cli_case_from_env(&root, &case, &image) {
            Ok(FsUaeSmokeOutcome::Completed { runs })
                if runs.len() == 1
                    && runs[0].protocol_completed
                    && runs[0].exit_code == Some(exit) =>
            {
                eprintln!("{name}: fresh native completion, exit {exit}");
            }
            Ok(FsUaeSmokeOutcome::Completed { runs }) => failures.push(format!(
                "{name}: invalid completion/exit; {} runs",
                runs.len()
            )),
            Ok(FsUaeSmokeOutcome::Skipped(reason)) => {
                failures.push(format!("{name}: skipped: {reason}"))
            }
            Err(error) => failures.push(format!("{name}: {error}")),
        }
    };
    for case in INPUT_CASES {
        let oracle = rust_oracle(&scratch, case);
        let mut files: Vec<_> = case
            .tree
            .iter()
            .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
                relative_path,
                bytes,
            })
            .collect();
        files.push(OpforgeNativeCliGuestFile {
            relative_path: "runtime.bin",
            bytes: &package,
        });
        run(
            case.name,
            case.tree[0].1,
            &format!("--no-env {}", case.command),
            &files,
            OpforgeNativeCliProof::ExactArtifact {
                relative_path: case.expected_path,
                rust_oracle: &oracle,
            },
            0,
        );
    }
    let native_version = format!("opForge native {VERSION} | BS55");
    for (name, command, text) in [
        (
            "help-success",
            "--help",
            "Usage: opforge [OPTIONS] FILE|DIRECTORY",
        ),
        ("version-success", "-V", native_version.as_str()),
    ] {
        run(
            name,
            b"",
            command,
            &[],
            if name == "version-success" {
                OpforgeNativeCliProof::ExactStdoutLines {
                    prefix: "",
                    rust_oracle: text.as_bytes(),
                }
            } else {
                OpforgeNativeCliProof::SuccessfulExitContaining(text)
            },
            0,
        );
    }
    let files = [OpforgeNativeCliGuestFile {
        relative_path: "entry.asm",
        bytes: MODULE_TREE[0].1,
    }];
    for (name, command) in [
        (
            "missing-option-value",
            "Work:entry.asm --bin Work:output.bin --cpu",
        ),
        (
            "multiple-positional-inputs",
            "--cpu 68020 --bin Work:output.bin Work:entry.asm Work:second.asm",
        ),
        (
            "mixed-input-styles",
            "--cpu 68020 -i Work:entry.asm --bin Work:output.bin Work:second.asm",
        ),
        ("malformed-help-value", "--help=unexpected"),
        (
            "conflicting-package-selection",
            "--runtime-package Work:runtime.bin --cpu 68020 Work:entry.asm --bin Work:output.bin",
        ),
        (
            "unsupported-binary-range",
            "--cpu 68020 Work:entry.asm --bin Work:output.bin:1000:1001",
        ),
    ] {
        run(
            name,
            MODULE_TREE[0].1,
            command,
            &files,
            OpforgeNativeCliProof::ExpectedFailureContaining(
                "opforge: invalid or unsupported arguments",
            ),
            20,
        );
    }
    // With no arguments a valid root .cpu selects the target. A bare .cpu
    // must fail during preamble selection, before assembling the source.
    let malformed = [OpforgeNativeCliGuestFile {
        relative_path: "main.asm",
        bytes: b".module main\n.cpu\n.endmodule\n",
    }];
    run(
        "malformed-initial-target",
        b"",
        "",
        &malformed,
        OpforgeNativeCliProof::ExpectedFailureContaining(
            "opforge: cannot select initial target from root preamble",
        ),
        20,
    );
    let ambiguous =
        ["collision/main.asm", "collision/main.s"].map(|relative_path| OpforgeNativeCliGuestFile {
            relative_path,
            bytes: CURRENT_TREE[0].1,
        });
    run(
        "ambiguous-source-folder",
        CURRENT_TREE[0].1,
        "--cpu 68020 Work:collision --bin Work:output.bin",
        &ambiguous,
        OpforgeNativeCliProof::ExpectedFailureContaining("opforge: invalid input"),
        20,
    );
    let invalid_files = [OpforgeNativeCliGuestFile {
        relative_path: "input.txt",
        bytes: CURRENT_TREE[0].1,
    }];
    run(
        "unsupported-source-extension",
        CURRENT_TREE[0].1,
        "--cpu 68020 Work:input.txt --bin Work:output.bin",
        &invalid_files,
        OpforgeNativeCliProof::ExpectedFailureContaining("opforge: invalid input"),
        20,
    );
    assert!(attempted > 0, "CLI input selector must match a real case");
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}

include!("native_candidate_order.rs");
