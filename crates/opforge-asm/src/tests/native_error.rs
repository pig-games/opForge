//! Explicit source errors execute only after shared branch/repetition selection.
use super::native_iterable_loops::{build_image, oracle, scratch};
use super::native_source_cases::{self, Case};
use super::*;

fn cases(cpu: &str) -> Vec<Case> {
    [
        ("error-active", ".error \"native custom message\"\n", None),
        ("error-escaped", ".error \"quoted \\\"message\\\"\"\n", None),
        ("error-inactive", ".if 0\n.error \"must stay inactive\"\n.endif\n.byte 7\n", Some(vec![7])),
        ("error-loop-inactive", ".for i in {0,1}\n.if i == 9\n.error \"must stay inactive\"\n.endif\n.byte i\n.endfor\n", Some(vec![0,1])),
        ("error-loop-active", ".for i in {0,1}\n.if i == 1\n.error \"selected loop error\"\n.endif\n.endfor\n", None),
        ("error-unused-macro", "FAIL .macro\n.error \"unused macro error\"\n.endmacro\n.byte 9\n", Some(vec![9])),
        ("error-called-macro", "FAIL .macro\n.error \"called macro error\"\n.endmacro\n.FAIL\n", None),
        ("error-requires-string", ".error 7\n", None),
        ("error-rejects-trailing", ".error \"message\", 1\n", None),
        ("guard-false-and-true", ".guard 0\n.byte 5\n.endguard\n.guard 1\n.error \"true guard ran its body\"\n.endguard\n", Some(vec![5])),
        ("guard-full-width-truth", ".guard ((1<<16)<<16)\n.error \"high word was ignored\"\n.endguard\n.byte 6\n", Some(vec![6])),
        ("guard-inactive-parent", ".if 0\n.guard missing\n.error \"inactive guard ran\"\n.endguard\n.endif\n.byte 7\n", Some(vec![7])),
        ("guard-forward-selector", ".guard flag == 1\n.error \"forward guard ran\"\n.endguard\nflag .const 1\n.byte 8\n", Some(vec![8])),
        ("guard-loop-selection", ".for i in {0,1,2}\n.guard i == 1\n.byte i\n.endguard\n.endfor\n", Some(vec![0, 2])),
        ("warning-number", ".warning 7\n", None),
        ("warning-trailing", ".warning \"message\", 1\n", None),
        ("warning-missing", ".warning\n", None),
        ("guard-explicit-error", ".guard 0\n.error \"guard rejected the source\"\n.endguard\n", None),
    ].into_iter().map(|(name, body, expected)| Case {
        name: name.into(), cpu: cpu.into(), files: vec![("entry.asm", format!(".cpu {cpu}\n{body}"))], expected,
    }).collect()
}

#[test]
fn native_error_rust_oracles() {
    let dir = scratch();
    for cpu in ["68020", "6502"] {
        for case in cases(cpu) {
            let actual = oracle(&dir.0, &case.files[0].1);
            match case.expected {
                Some(expected) => assert_eq!(actual.unwrap(), expected, "{}", case.name),
                None => assert!(actual.is_err(), "Rust accepted {}", case.name),
            }
        }
    }
}

#[test]
#[ignore = "requires configured FS-UAE; scalar guards, explicit errors and exact custom diagnostics"]
fn native_error_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_MACRO_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let packages = crate::native_package_build::test_family_packages(&["motorola68000", "mos6502"]);
    let files = packages
        .iter()
        .map(|(name, bytes)| OpforgeNativeCliGuestFile {
            relative_path: name,
            bytes,
        })
        .collect::<Vec<_>>();
    let cpus = ["68020", "6502"];
    let cases = cpus.into_iter().flat_map(cases).collect::<Vec<_>>();
    let diagnostics = [
        Some((2, "native custom message")),
        Some((2, "quoted \"message\"")),
        None,
        None,
        Some((4, "selected loop error")),
        None,
        Some((3, "called macro error")),
        None,
        None,
        None,
        None,
        None,
        None,
        None,
        None,
        None,
        None,
        Some((3, "guard rejected the source")),
    ]
    .repeat(cpus.len());
    native_source_cases::run_diagnostic_batch_with_packages(
        &root,
        &image,
        &cases,
        16,
        &files,
        &diagnostics,
    );
}

const WARNING_BODY: &str = concat!(
    ".warning \"active source warning\"\n",
    ".warning \"quoted \\\"warning\\\"\"\n",
    ".warning \"\"\n",
    ".if 0\n.warning 7\n.endif\n",
    "UNUSED .macro\n.warning \"unused macro warning\"\n.endmacro\n",
    "WARN_MACRO .macro\n.warning \"called macro warning\"\n.byte 2\n.endmacro\n",
    "WARN_SEGMENT .segment\n.warning \"called segment warning\"\n.byte 3\n.endsegment\n",
    ".statement WARN_STATEMENT byte:value\n.warning \"called statement warning\"\n.byte .value\n.endstatement\n",
    ".byte 1\n.WARN_MACRO\n.WARN_SEGMENT\n WARN_STATEMENT 4\n",
    ".for item in {0,1}\n.if item\n.warning \"selected loop warning\"\n.endif\n.byte item+5\n.endfor\n",
    ".if flag\n.warning \"forward selected warning\"\n.else\n.warning \"must stay inactive\"\n.endif\nflag .const 1\n",
    ".if later\n.warning 7\n.endif\nlater .const 0\n",
    ".byte 7\n",
    ".statement PACK List<byte>:values\n.guard .len({.values}) <= 2\n.warning \"long row\"\n.endguard\n.byte .values\n.endstatement\n",
    " PACK \"Hi\",0\n PACK 7\n",
);

fn warning_source(cpu: &str) -> String {
    format!(".module main\n.cpu {cpu}\n{WARNING_BODY}.endmodule\n")
}

/// Carry warning text and authored lines directly from this source's PC run.
fn warning_oracle(source: &str) -> (Vec<u8>, Vec<(u32, String)>) {
    use clap::Parser;
    use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};
    let dir = scratch();
    let input = dir.0.join("entry.asm");
    let output = dir.0.join("out.bin");
    fs::write(&input, source).unwrap();
    let cli = Cli::parse_from([
        "opForge".to_owned(),
        input.to_string_lossy().into_owned(),
        "--bin".into(),
        output.to_string_lossy().into_owned(),
    ]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.0.clone());
    let reports = run_with_validated_cli_with_context(&cli, &config)
        .unwrap_or_else(|error| panic!("warning PC oracle: {error:?}"));
    let warnings = reports
        .iter()
        .flat_map(|report| report.report.diagnostics())
        .filter(|diagnostic| diagnostic.severity == crate::error::Severity::Warning)
        .map(|diagnostic| (diagnostic.line, diagnostic.message().to_owned()))
        .collect::<Vec<_>>();
    (fs::read(output).unwrap(), warnings)
}

#[test]
fn native_warning_rust_oracles() {
    for cpu in ["68020", "6502"] {
        let (bytes, warnings) = warning_oracle(&warning_source(cpu));
        assert_eq!(bytes, b"\x01\x02\x03\x04\x05\x06\x07Hi\0\x07");
        assert_eq!(warnings.len(), 9, "{cpu}: {warnings:?}");
        assert!(warnings.iter().all(|(line, _)| *line > 0));
        assert!(!warnings.iter().any(|(_, text)| text.contains("inactive")));
    }
}

#[test]
#[ignore = "requires FS-UAE; active warnings, authored provenance, listing and --Werror"]
fn native_warning_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_MACRO_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let sources = [warning_source("68020"), warning_source("6502")];
    let oracles = sources
        .iter()
        .map(|text| warning_oracle(text))
        .collect::<Vec<_>>();
    let files = sources
        .iter()
        .map(|text| {
            vec![OpforgeNativeCliGuestFile {
                relative_path: "entry.asm",
                bytes: text.as_bytes(),
            }]
        })
        .collect::<Vec<_>>();
    let cases = (0..4)
        .map(|index| {
            let cpu = index % 2;
            let werror = index >= 2;
            OpforgeNativeCliParityCase {
                name: [
                    "warning-68020",
                    "warning-6502",
                    "warning-werror-68020",
                    "warning-werror-6502",
                ][index],
                cpu_override: "68020",
                extra_assembly_defines: &[],
                source_override: Some(sources[cpu].as_bytes()),
                command_template: Some(if werror {
                    "Work:entry.asm --bin Work:out.bin --list Work:out.lst --Werror"
                } else {
                    "Work:entry.asm --bin Work:out.bin --list Work:out.lst"
                }),
                package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
                extra_guest_files: &files[cpu],
                proof: if werror {
                    OpforgeNativeCliProof::ExpectedFailureContaining(
                        "--Werror: warnings treated as errors",
                    )
                } else {
                    OpforgeNativeCliProof::ExactArtifact {
                        relative_path: "Work/out.bin",
                        rust_oracle: &oracles[cpu].0,
                    }
                },
            }
        })
        .collect::<Vec<_>>();
    let results = run_prebuilt_compact_cli_breadth_from_env(&root, &cases, &image, 4)
        .expect("fresh warning correctness batch");
    assert_eq!(results.len(), cases.len());
    let mut failures = Vec::new();
    for (index, (case, result)) in cases.iter().zip(&results).enumerate() {
        let checked = std::panic::catch_unwind(|| {
            assert!(result.error.is_none(), "{}: {:?}", case.name, result.error);
            let run = result.run.as_ref().expect("fresh warning guest run");
            assert!(run.protocol_completed);
            assert_eq!(run.exit_code, Some(if index >= 2 { 20 } else { 0 }));
            let (bytes, warnings) = &oracles[index % 2];
            assert_eq!(run.captured_artifacts[Path::new("Work/out.bin")], *bytes);
            let listing =
                String::from_utf8_lossy(&run.captured_artifacts[Path::new("Work/out.lst")]);
            let actual = run
                .stdout
                .lines()
                .filter(|line| line.starts_with("warning: "))
                .collect::<Vec<_>>();
            let expected = warnings
                .iter()
                .map(|(line, message)| {
                    format!("warning: {message} [file 00000001, line {line:08X}]")
                })
                .collect::<Vec<_>>();
            assert_eq!(actual, expected, "{}: {:?}", case.name, run.stdout);
            let actual_listing = listing
                .lines()
                .filter_map(|line| line.strip_prefix("WARNING: "))
                .collect::<Vec<_>>();
            assert_eq!(
                actual_listing,
                warnings
                    .iter()
                    .map(|(_, text)| text.as_str())
                    .collect::<Vec<_>>()
            );
            assert!(
                listing.contains(&format!("Warnings: {}", warnings.len())),
                "{listing}"
            );
            eprintln!("WARNING_CASE name={} protocol=true exit={:?} bytes=exact diagnostics=exact listing=exact", case.name, run.exit_code);
        });
        if checked.is_err() {
            failures.push(case.name);
        }
    }
    assert!(
        failures.is_empty(),
        "warning cases failed: {failures:?}; all cases attempted"
    );
}
