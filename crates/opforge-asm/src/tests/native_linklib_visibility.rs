// SPDX-License-Identifier: GPL-3.0-or-later
//! Imported library bindings obey module visibility in instructions and data.
use super::native_iterable_loops::{build_targets, scratch};
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};

const LIBRARY: &str = ".module arith\n.cpu 68020\n.section code,kind=code\n nop\n.pub\nanswer .block\n moveq #42,d0\n rts\n.bend\n.endsection\n.output \"arith.lib\",format=hunklib,sections=code\n.endmodule\n";

struct Case {
    name: String,
    private: bool,
    source: String,
    bridge: String,
    expected: Vec<u8>,
    site: u32,
}

fn cases() -> Vec<Case> {
    let mut cases = vec![];
    for access in ["pub", "priv"] {
        for (name, statement, payload, site) in [
            ("call", "jsr bridge.answer", [0x4eb90000, 0x00024e75], 2),
            ("long", ".long bridge.answer", [0x00000002, 0x4e750000], 0),
            ("offset", "jsr bridge.answer+2", [0x4eb90000, 0x00044e75], 2),
        ] {
            let words: Vec<u32> = [0x3f3, 0, 2, 0, 1, 2, 2, 0x3e9, 2]
                .into_iter()
                .chain(payload)
                .chain([
                    0x3ec, 1, 1, site, 0, 0x3f2, 0x3e9, 2, 0x4e71702a, 0x4e750000, 0x3f0, 4,
                    0x61726974, 0x682e616e, 0x73776572, 0, 2, 0, 0x3f2,
                ])
                .collect();
            cases.push(Case {
                name: format!("linklib-{access}-{name}"),
                private: access == "priv",
                source: format!(".module main\n.cpu 68020\n.use bridge\n.section entry,kind=code\n {statement}\n rts\n.endsection\n.output \"app.hunk\",format=hunk,sections=entry\n.endmodule\n"),
                bridge: format!(".module bridge\n.cpu 68020\n.{access}\n.linklib \"arith.lib\", answer=arith.answer\n.endmodule\n"),
                expected: words.into_iter().flat_map(u32::to_be_bytes).collect(),
                site,
            });
        }
    }
    cases
}

fn assemble(dir: &Path, input: &str) -> Result<(), String> {
    let cli = Cli::parse_from([
        "opforge".to_owned(),
        "--no-env".to_owned(),
        dir.join(input).to_string_lossy().into_owned(),
    ]);
    let mut config = validate_cli(&cli).map_err(|error| format!("{error:?}"))?;
    config.out_dir = Some(dir.to_path_buf());
    run_with_validated_cli_with_context(&cli, &config)
        .map(|_| ())
        .map_err(|error| format!("{error:?}"))
}

fn library() -> Vec<u8> {
    let dir = scratch();
    fs::write(dir.0.join("arith.asm"), LIBRARY).unwrap();
    assemble(&dir.0, "arith.asm").unwrap();
    fs::read(dir.0.join("arith.lib")).unwrap()
}

fn check_hunk(case: &Case, bytes: &[u8]) {
    assert_eq!(bytes, case.expected, "{} exact Hunk bytes", case.name);
    let segments = hunk::segments(bytes).unwrap();
    assert_eq!(segments.len(), 2, "{} segment count", case.name);
    assert_eq!(segments[0].kind, 0x3e9);
    assert_eq!(segments[0].payload, &case.expected[36..44]);
    assert_eq!(segments[0].relocations, [(case.site, 1)]);
    assert_eq!(segments[1].kind, 0x3e9);
    assert_eq!(
        segments[1].payload,
        [0x4e, 0x71, 0x70, 0x2a, 0x4e, 0x75, 0, 0]
    );
    assert!(segments[1].relocations.is_empty());
}

fn oracle(case: &Case, library: &[u8]) -> Option<Vec<u8>> {
    let dir = scratch();
    fs::write(dir.0.join("main.asm"), &case.source).unwrap();
    fs::write(dir.0.join("bridge.asm"), &case.bridge).unwrap();
    fs::write(dir.0.join("arith.lib"), library).unwrap();
    let result = assemble(&dir.0, "main.asm");
    if case.private {
        let error = result.expect_err(&format!("{} accepted private binding", case.name));
        assert!(
            error.contains("Symbol is private: bridge.answer"),
            "{}: {error}",
            case.name
        );
        assert!(
            !dir.0.join("app.hunk").exists(),
            "{} emitted rejected output",
            case.name
        );
        None
    } else {
        result.unwrap_or_else(|error| panic!("{}: {error}", case.name));
        let bytes = fs::read(dir.0.join("app.hunk")).unwrap();
        check_hunk(case, &bytes);
        Some(bytes)
    }
}

#[test]
fn native_linklib_visibility_desktop_oracles() {
    let library = library();
    for case in cases() {
        oracle(&case, &library);
    }
}

#[test]
#[ignore = "requires configured FS-UAE; fresh serialized library visibility parity"]
fn native_linklib_visibility_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let library = library();
    let cases = cases();
    let oracles: Vec<_> = cases.iter().map(|case| oracle(case, &library)).collect();
    let files: Vec<_> = cases
        .iter()
        .map(|case| {
            vec![
                OpforgeNativeCliGuestFile {
                    relative_path: "main.asm",
                    bytes: case.source.as_bytes(),
                },
                OpforgeNativeCliGuestFile {
                    relative_path: "bridge.asm",
                    bytes: case.bridge.as_bytes(),
                },
                OpforgeNativeCliGuestFile {
                    relative_path: "arith.lib",
                    bytes: &library,
                },
            ]
        })
        .collect();
    let native: Vec<_> = cases
        .iter()
        .enumerate()
        .map(|(index, case)| OpforgeNativeCliParityCase {
            name: &case.name,
            cpu_override: "68020",
            extra_assembly_defines: &[],
            source_override: Some(case.source.as_bytes()),
            command_template: Some("--no-env Work:main.asm"),
            package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
            extra_guest_files: &files[index],
            proof: match &oracles[index] {
                Some(rust_oracle) => OpforgeNativeCliProof::ExactArtifact {
                    relative_path: "Work/app.hunk",
                    rust_oracle,
                },
                None => OpforgeNativeCliProof::ExpectedFailureContaining(
                    "binary source: unsupported or invalid input",
                ),
            },
        })
        .collect();
    let dir = scratch();
    let image = build_targets(&root, &dir.0, &["68020"]);
    let results = run_prebuilt_compact_cli_breadth_from_env(&root, &native, &image, 6).unwrap();
    assert_eq!(results.len(), cases.len());
    let mut failures = vec![];
    for (case, result) in cases.iter().zip(results) {
        if let Some(error) = result.error {
            failures.push(format!("{}: {error}", case.name));
        }
        let Some(run) = result.run else {
            failures.push(format!("{}: no fresh native completion", case.name));
            continue;
        };
        let exit = if case.private { 20 } else { 0 };
        if !run.protocol_completed || run.exit_code != Some(exit) {
            failures.push(format!(
                "{}: completed={}, exit={:?}, expected {exit}",
                case.name, run.protocol_completed, run.exit_code
            ));
        }
        let output = run.captured_artifacts.get(Path::new("Work/app.hunk"));
        if case.private && output.is_some() {
            failures.push(format!("{} emitted rejected app.hunk", case.name));
        } else if !case.private {
            match output {
                Some(bytes) => check_hunk(case, bytes),
                None => failures.push(format!("{} missing app.hunk", case.name)),
            }
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}
