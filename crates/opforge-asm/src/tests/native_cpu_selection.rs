//! Source-selected initial packages and base 6502 breadth use live Rust oracles.
use super::*;
use crate::fs_uae_smoke::{
    run_prebuilt_compact_cli_case_from_env, FsUaeSmokeOutcome, OpforgeNativeCliGuestFile,
    OpforgeNativeCliPackageMode, OpforgeNativeCliParityCase, OpforgeNativeCliProof,
};
use crate::native_package_build::{build_native_packages, test_family_packages, EmbedSelection};
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};

struct Case<'a> {
    name: &'static str,
    source: &'a str,
    command: &'static str,
    rejection: Option<&'static str>,
}
const CASES: &[Case<'static>] = &[
    Case {
        name: "numeric-source-cpu",
        source: ";comment\n.cpu 6502;target\n.org $1000\n lda #$42;instruction\n sta $1234\n",
        command: "Work:main.asm --bin Work:output.bin -P Work:cpu-support",
        rejection: None,
    },
    Case {
        name: "inactive-preamble-cpu-does-not-select",
        source: ".ifdef ABSENT\n.cpu\n.endif\n.cpu 6502\n nop\n",
        command: "Work:main.asm --bin Work:output.bin -P Work:cpu-support",
        rejection: None,
    },
    Case {
        name: "nested-conditional-preamble-does-not-select",
        source: ".if 0\n.if 1\n.cpu nonexistent\n.endif\n.endif\n.cpu 6502\n nop\n",
        command: "Work:main.asm --bin Work:output.bin -P Work:cpu-support",
        rejection: None,
    },
    Case {
        name: "qualified-module-quoted-alias",
        source: ".module app.main\n.CPU \"m68020\"\n moveq #42,d0\n rts\n.endmodule\n",
        command: "Work:main.asm --bin Work:output.bin",
        rejection: None,
    },
    Case {
        name: "directory-default",
        source: ".cpu M6502\n lda #1\n",
        command: "Work: --bin Work:output.bin -P Work:cpu-support",
        rejection: None,
    },
    Case {
        name: "omitted-input",
        source: ".cpu 6502\n nop\n",
        command: "--bin Work:output.bin -P Work:cpu-support",
        rejection: None,
    },
    Case {
        name: "engine-default-without-declaration",
        source: ".byte $12,$34\n",
        command: "Work:main.asm --bin Work:output.bin -P Work:cpu-support",
        rejection: None,
    },
    Case {
        name: "explicit-cpu-bypasses-preamble",
        source: ".org $1000\n.cpu m6502\n lda #2\n",
        command: "--cpu 6502 Work:main.asm --bin Work:output.bin -P Work:cpu-support",
        rejection: None,
    },
    Case {
        name: "malformed-cpu",
        source: ".cpu\n",
        command: "Work:main.asm --bin Work:output.bin",
        rejection: Some("opforge: cannot select initial target from root preamble"),
    },
    Case {
        name: "unknown-cpu",
        source: ".cpu nonexistent\n.byte 1\n",
        command: "Work:main.asm --bin Work:output.bin",
        rejection: Some("package: missing, invalid or incompatible runtime package"),
    },
];

const ALL_MODES: &str = include_str!("../../../../examples/mos6502/6502_allmodes.asm");
const STRUCTURAL: &str = ".cpu 6502\n.org $1000\n asl A\n lsr A\n rol A\n ror A\n lda ($20,x)\n lda ($20),y\n jmp ($bcde)\n lda #(1+2)\n";
const INVALID: &[(&str, &str)] = &[
    ("scalar-as-indirect", "lda ($20)"),
    ("wrong-inner-index", "lda ($20,y)"),
    ("wrong-outer-index", "lda ($20),x"),
    ("extra-index", "lda ($20,x),y"),
    ("wrong-accumulator", "asl X"),
    ("overwide-indirect", "lda ($100,x)"),
    ("overwide-immediate", "lda #$100"),
    ("overwide-absolute", "jmp $10000"),
    ("illegal-zp-index", "stx $20,x"),
    ("overwide-relative", "bne $2000"),
];
const FORWARD_INDEXED: &str = ".cpu 6502\n.org $00fd\n lda target,x\n nop\ntarget\n rts\n";
const FORWARD_FIXED: &str = ".cpu 6502\n.org 0\n stx target,y\n nop\ntarget\n rts\n";
const FORWARD: &str = ".cpu 6502\n.org $00fd\nstart\n lda target\n nop\ntarget\n rts\n";

fn scratch() -> PathBuf {
    static NEXT: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
    let sequence = NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    let dir = std::env::temp_dir().join(format!(
        "opforge-source-cpu-{}-{}-{}",
        std::process::id(),
        sequence,
        SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    fs::create_dir(&dir).unwrap();
    dir
}

fn oracle(dir: &Path, name: &str, source: &str) -> Result<Vec<u8>, String> {
    let source_path = dir.join(format!("{}.asm", name.replace('-', "_")));
    let output = dir.join(format!("{name}.bin"));
    fs::write(&source_path, source).unwrap();
    let cli = Cli::parse_from([
        "opForge".into(),
        source_path.to_string_lossy().into_owned(),
        "--bin".into(),
        output.to_string_lossy().into_owned(),
    ]);
    let config = validate_cli(&cli).map_err(|e| e.to_string())?;
    run_with_validated_cli_with_context(&cli, &config).map_err(|e| match e {
        cli_core::CliRunError::Assembler { error, .. } => format!("{:?}", error.diagnostics()),
        cli_core::CliRunError::Workflow { error, .. } => error.to_string(),
        cli_core::CliRunError::WarningsAsErrors { .. } => "warnings as errors".into(),
    })?;
    fs::read(output).map_err(|e| e.to_string())
}

#[test]
fn initial_cpu_and_6502_live_rust_oracles() {
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    for case in CASES {
        let result = oracle(&dir, case.name, case.source);
        if case.rejection.is_some() {
            assert!(result.is_err(), "{}", case.name);
        } else {
            result.unwrap_or_else(|e| panic!("{}: {e}", case.name));
        }
    }
    assert!(!oracle(&dir, "all-modes", ALL_MODES).unwrap().is_empty());
    assert_eq!(
        oracle(&dir, "structural", STRUCTURAL).unwrap(),
        [0x0a, 0x4a, 0x2a, 0x6a, 0xa1, 0x20, 0xb1, 0x20, 0x6c, 0xde, 0xbc, 0xa9, 3]
    );
    for (name, statement) in INVALID {
        let source = format!(".cpu 6502\n.org $1000\n {statement}\n");
        assert!(oracle(&dir, name, &source).is_err(), "accepted {statement}");
    }
    assert_eq!(
        oracle(&dir, "forward", FORWARD).unwrap(),
        [0xad, 1, 1, 0xea, 0x60]
    );
}

#[test]
#[ignore = "fresh source-selected compact CLI proof with generated runtime packages"]
fn native_initial_cpu_selection_fs_uae() {
    native(false);
}

#[test]
#[ignore = "base6502 addressing matrix and forward-sizing artifact proof"]
fn native_base6502_parity_fs_uae() {
    native(true);
}

fn native(breadth: bool) {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    let build = build_native_packages(
        &engine::build_default_asm_registry(),
        &dir.join("build"),
        &root.join("native/motorola68000/amigaos/main.asm"),
        &EmbedSelection::Targets(vec!["68020".into()]),
    )
    .unwrap();
    let image = crate::fs_uae_smoke::compact_cli_input::assemble_cli(&root, &build);
    let package_path = crate::native_package_build::cpu_archive_path("mos6502", "m6502");
    let package = fs::read(build.output_dir.join(&package_path)).unwrap();
    let common_path = crate::native_package_build::common_package_path("mos6502");
    let common = fs::read(build.output_dir.join(&common_path)).unwrap();
    let registry = engine::build_default_asm_registry();
    let default_cpu = engine::default_cpu();
    let default_family = registry.cpu_family_id(default_cpu).unwrap();
    let default_path = crate::native_package_build::cpu_archive_path(
        default_family.as_str(),
        default_cpu.as_str(),
    );
    let default_common_path =
        crate::native_package_build::common_package_path(default_family.as_str());
    let default_common = (default_common_path != common_path)
        .then(|| fs::read(build.output_dir.join(&default_common_path)).unwrap());
    let default_package = (default_path != package_path)
        .then(|| fs::read(build.output_dir.join(&default_path)).unwrap());
    let invalid_sources: Vec<_> = INVALID
        .iter()
        .map(|(_, statement)| format!(".cpu 6502\n.org $1000\n {statement}\n"))
        .collect();
    let mut breadth_cases = vec![
        Case {
            name: "structural-forms",
            source: STRUCTURAL,
            command: "Work:main.asm --bin Work:output.bin -P Work:cpu-support",
            rejection: None,
        },
        Case {
            name: "all-modes",
            source: ALL_MODES,
            command: "Work:main.asm --bin Work:output.bin -P Work:cpu-support",
            rejection: None,
        },
        Case {
            name: "forward-sizing",
            source: FORWARD,
            command: "Work:main.asm --bin Work:output.bin -P Work:cpu-support",
            rejection: None,
        },
    ];
    for ((name, _), source) in INVALID.iter().zip(&invalid_sources) {
        breadth_cases.push(Case {
            name,
            source,
            command: "Work:main.asm --bin Work:output.bin -P Work:cpu-support",
            rejection: Some("binary source: unsupported or invalid input"),
        });
    }
    for (name, source) in [
        ("forward-indexed", FORWARD_INDEXED),
        ("forward-fixed", FORWARD_FIXED),
    ] {
        breadth_cases.push(Case {
            name,
            source,
            command: "Work:main.asm --bin Work:output.bin -P Work:cpu-support",
            rejection: None,
        });
    }
    let selected = std::env::var("OPFORGE_CPU_SELECTION_CASES").ok();
    let mut count = 0;
    for case in if breadth { &breadth_cases[..] } else { CASES } {
        if selected
            .as_ref()
            .is_some_and(|s| !s.split(',').any(|n| n == case.name))
        {
            continue;
        }
        count += 1;
        let expected = oracle(&dir, case.name, case.source);
        let mut files = vec![
            OpforgeNativeCliGuestFile {
                relative_path: "main.asm",
                bytes: case.source.as_bytes(),
            },
            OpforgeNativeCliGuestFile {
                relative_path: &package_path,
                bytes: &package,
            },
        ];
        files.push(OpforgeNativeCliGuestFile {
            relative_path: &common_path,
            bytes: &common,
        });
        if let Some(bytes) = &default_common {
            files.push(OpforgeNativeCliGuestFile {
                relative_path: &default_common_path,
                bytes,
            });
        }
        if let Some(bytes) = &default_package {
            files.push(OpforgeNativeCliGuestFile {
                relative_path: &default_path,
                bytes,
            });
        }
        let native_case = OpforgeNativeCliParityCase {
            name: case.name,
            cpu_override: "68020",
            extra_assembly_defines: &[],
            source_override: Some(case.source.as_bytes()),
            command_template: Some(case.command),
            package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
            extra_guest_files: &files,
            proof: match case.rejection {
                Some(message) => OpforgeNativeCliProof::ExpectedFailureContaining(message),
                None => OpforgeNativeCliProof::ExactArtifact {
                    relative_path: "Work/output.bin",
                    rust_oracle: expected.as_ref().unwrap(),
                },
            },
        };
        let result = run_prebuilt_compact_cli_case_from_env(&root, &native_case, &image)
            .unwrap_or_else(|e| panic!("{}: {e}", case.name));
        let FsUaeSmokeOutcome::Completed { runs } = result else {
            panic!("fresh native execution required")
        };
        assert_eq!(runs.len(), 1);
        assert!(runs[0].protocol_completed, "{}", case.name);
        assert_eq!(
            runs[0].exit_code,
            Some(if case.rejection.is_some() { 20 } else { 0 }),
            "{}: {}",
            case.name,
            runs[0].stdout
        );
        eprintln!(
            "SOURCE_CPU case={} exact={} seconds={:?} cli_bytes={} linked_reserved_bytes={} package_bytes={}",
            case.name,
            case.rejection.is_none(),
            runs[0].start_to_done_host_seconds,
            image.len(),
            hunk::allocation(&image).unwrap().total(),
            package.len()
        );
    }
    assert!(count > 0, "selected no CPU cases");
    if let Some(export) = std::env::var_os("OPFORGE_CPU_PARITY_EXPORT") {
        assert!(
            breadth && selected.is_none(),
            "export requires the complete breadth proof"
        );
        let export = PathBuf::from(export);
        assert!(export.is_absolute() && !export.exists());
        fs::create_dir_all(export.join(&package_path).parent().unwrap()).unwrap();
        fs::write(export.join("opforge"), &image).unwrap();
        fs::write(export.join(package_path), &package).unwrap();
        fs::write(export.join("main.asm"), ALL_MODES).unwrap();
        fs::write(
            export.join("oracle.bin"),
            oracle(&dir, "export-oracle", ALL_MODES).unwrap(),
        )
        .unwrap();
        fs::write(export.join("README.txt"),"Base m6502 parity bundle. From this directory on AmigaOS:\nopforge main.asm --bin output.bin -P cpu-support\nCompare output.bin exactly with oracle.bin. The external m6502 archive is independent of source. The CLI embeds m68020.\n").unwrap();
    }
}

// Keep source spellings intact across both oracles. In particular, CAS2 colon
// pairs must pass the source/operand boundary without test-side .pair rewriting.
fn unchanged_cpu_cases() -> Vec<super::native_source_cases::Case> {
    use super::native_source_cases::Case as SourceCase;
    let mut cases = Vec::new();
    // 8080 is the established alias for 8085, including its CPU extensions.
    for cpu in ["8085", "8080"] {
        for (instruction, opcode) in [
            ("nop", 0x00),
            ("hlt", 0x76),
            ("ret", 0xc9),
            ("rim", 0x20),
            ("sim", 0x30),
        ] {
            cases.push(SourceCase {
                name: format!("unchanged-{cpu}-{instruction}"),
                cpu: cpu.into(),
                files: vec![("entry.asm", format!(".cpu {cpu}\n {instruction}\n"))],
                expected: Some(vec![opcode]),
            });
        }
    }
    for instruction in ["rim", "sim"] {
        cases.push(SourceCase {
            name: format!("unchanged-z80-rejects-{instruction}"),
            cpu: "z80".into(),
            files: vec![("entry.asm", format!(".cpu z80\n {instruction}\n"))],
            expected: None,
        });
    }
    for (name, instruction, expected) in [
        (
            "word",
            "CAS2.W D0:D1,D2:D3,(A0):(A1)",
            Some(vec![0x0c, 0xfc, 0x80, 0x80, 0x90, 0xc1]),
        ),
        (
            "long",
            "CAS2.L D0:D1,D2:D3,(A0):(A1)",
            Some(vec![0x0e, 0xfc, 0x80, 0x80, 0x90, 0xc1]),
        ),
        ("byte-rejected", "CAS2.B D0:D1,D2:D3,(A0):(A1)", None),
        (
            "left-data-memory-rejected",
            "CAS2.W D0:D1,D2:D3,(D0):(A1)",
            None,
        ),
        (
            "right-data-memory-rejected",
            "CAS2.W D0:D1,D2:D3,(A0):(D1)",
            None,
        ),
        ("compare-control", "CMP.W D0,D1", Some(vec![0xb2, 0x40])),
    ] {
        cases.push(SourceCase {
            name: format!("unchanged-cas2-{name}"),
            cpu: "68020".into(),
            files: vec![("entry.asm", format!(".cpu 68020\n {instruction}\n"))],
            expected,
        });
    }
    cases
}

#[test]
fn unchanged_cpu_no_operand_and_colon_pair_rust_oracles() {
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    for case in unchanged_cpu_cases() {
        let actual = oracle(&dir, &case.name, &case.files[0].1);
        match case.expected {
            Some(expected) => assert_eq!(actual.unwrap(), expected, "{}", case.name),
            None => assert!(actual.is_err(), "Rust accepted {}", case.name),
        }
    }
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE; unchanged Intel no-operand and CAS2 colon source"]
fn unchanged_cpu_no_operand_and_colon_pair_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let image = fs::read(
        std::env::var_os("OPFORGE_CPU_PARITY_IMAGE")
            .expect("set OPFORGE_CPU_PARITY_IMAGE to the current frozen compact CLI"),
    )
    .expect("read frozen compact CLI");
    let registry = engine::build_default_asm_registry();
    assert_eq!(
        registry.resolve_cpu_name("8080").unwrap(),
        registry.resolve_cpu_name("8085").unwrap(),
        "CPU aliases must select the same archive member"
    );
    let packages = test_family_packages(&["intel8080", "motorola68000"]);
    let files = guest_packages(&packages);
    let cases = unchanged_cpu_cases();
    assert_eq!(cases.len(), 18);
    super::native_source_cases::run_with_packages(&root, &image, &cases, &files);
}

// Preserve the original fixture's default target and operand spellings. The
// plain controls distinguish absolute operand handling from macro expansion.
fn default_8085_operand_sources() -> [(&'static str, &'static str); 5] {
    [
        ("plain-lda", ".org 2000h\n lda $12\n.end\n"),
        ("plain-sta", ".org 2000h\n sta $34\n.end\n"),
        ("plain-copy", ".org 2000h\n lda $12\n sta $34\n.end\n"),
        ("macro-copy", ".org 2000h\nCOPY .macro src, dst\n lda .src\n sta .dst\n.endmacro\n .COPY $12, $34\n.end\n"),
        ("original-macro-syntax", include_str!("../../../../examples/opcore/macro_syntax.asm")),
    ]
}

fn default_8085_word_sources() -> Vec<(&'static str, String, bool)> {
    let mut table = String::from(".org 2000h\n");
    for entry in families::intel8080::FAMILY_INSTRUCTION_TABLE
        .iter()
        .filter(|entry| entry.num_regs == 0 && entry.arg_type == families::intel8080::ArgType::Word)
    {
        table.push_str(&format!(" {} $1234\n", entry.mnemonic));
    }
    table.push_str(".end\n");
    vec![
        ("word-table", table, false),
        ("word-casts", ".org 2000h\n lda -1\n lda $10000\n sta -65537\n lda -2147483648\n sta 2147483647\n.end\n".into(), false),
        ("forward-target", ".org 2000h\n jmp target\n nop\ntarget\n ret\n.end\n".into(), false),
        ("word-register", " lda b\n.end\n".into(), true),
        ("word-missing", " lda missing\n.end\n".into(), true),
        ("word-divide-zero", " lda 1/0\n.end\n".into(), true),
    ]
}

#[test]
fn default_8085_word_table_rust_contract() {
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    for (name, source, rejected) in default_8085_word_sources() {
        let result = oracle(&dir, name, &source);
        if rejected {
            assert!(result.is_err(), "accepted {name}");
        } else {
            let output = result.unwrap();
            if name == "word-table" {
                let expected = families::intel8080::FAMILY_INSTRUCTION_TABLE
                    .iter()
                    .filter(|entry| {
                        entry.num_regs == 0 && entry.arg_type == families::intel8080::ArgType::Word
                    })
                    .flat_map(|entry| [entry.opcode, 0x34, 0x12])
                    .collect::<Vec<_>>();
                assert_eq!(expected.len(), 22 * 3);
                assert_eq!(output, expected);
            }
        }
    }
}

#[test]
fn default_8085_absolute_operand_and_macro_rust_oracles() {
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    let expected: &[&[u8]] = &[
        &[0x3a, 0x12, 0],
        &[0x32, 0x34, 0],
        &[0x3a, 0x12, 0, 0x32, 0x34, 0],
        &[0x3a, 0x12, 0, 0x32, 0x34, 0],
        &[0x3a, 0x12, 0, 0x32, 0x34, 0, 1, 2, 3, 3, 0, 7, 9, 0],
    ];
    for ((name, source), expected) in default_8085_operand_sources().into_iter().zip(expected) {
        assert_eq!(oracle(&dir, name, source).unwrap(), *expected, "{name}");
    }
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE; default 8085 absolute operands and original macro syntax"]
fn default_8085_absolute_operand_and_macro_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let image = fs::read(
        std::env::var_os("OPFORGE_CPU_PARITY_IMAGE")
            .expect("set OPFORGE_CPU_PARITY_IMAGE to the frozen compact CLI"),
    )
    .unwrap();
    let packages = test_family_packages(&["intel8080"]);
    let files = guest_packages(&packages);
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    let mut sources = default_8085_operand_sources()
        .into_iter()
        .map(|(name, source)| (name, source.to_string(), false))
        .collect::<Vec<_>>();
    sources.extend(default_8085_word_sources());
    let names = sources.iter().map(|(name, _, _)| *name).collect::<Vec<_>>();
    let selected =
        super::native_active_includes::selected_names("OPFORGE_8085_OPERAND_CASES", &names);
    let cases = sources
        .into_iter()
        .filter(|(name, _, _)| selected.contains(name))
        .map(|(name, source, rejected)| {
            let actual = oracle(&dir, name, &source);
            let expected = if rejected {
                assert!(actual.is_err(), "Rust accepted {name}");
                None
            } else {
                Some(actual.unwrap())
            };
            super::native_source_cases::Case {
                name: format!("default-8085-{name}"),
                cpu: "8085".into(),
                files: vec![("entry.asm", source)],
                expected,
            }
        })
        .collect::<Vec<_>>();
    assert!(!cases.is_empty(), "no 8085 operand controls selected");
    super::native_source_cases::run_with_packages(&root, &image, &cases, &files);
}

#[test]
fn default_8085_scalar_cast_rust_contract() {
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    for (name, body, expected) in [
        ("word-negative", "lda -1", vec![0x3a, 0xff, 0xff]),
        ("word-wide", "lda $10000", vec![0x3a, 0, 0]),
        ("word-wide-negative", "sta -65537", vec![0x32, 0xff, 0xff]),
        ("byte-negative", "adi -1", vec![0xc6, 0xff]),
        ("byte-wide", "adi $100", vec![0xc6, 0]),
        (
            "forward-target",
            "jmp target\n nop\ntarget\n ret",
            vec![0xc3, 4, 0x20, 0, 0xc9],
        ),
    ] {
        let source = format!(".org 2000h\n {body}\n.end\n");
        assert_eq!(oracle(&dir, name, &source).unwrap(), expected, "{name}");
    }
    for (name, body) in [("word-register", "lda b"), ("word-missing", "lda missing")] {
        assert!(
            oracle(&dir, name, &format!(" {body}\n.end\n")).is_err(),
            "accepted {body}"
        );
    }
}

#[test]
fn default_8085_word_rows_admit_truncating_programs_in_native_packages() {
    let core = vm::runtime_model_core::RuntimeModelCore::from_registry(
        &engine::build_default_asm_registry(),
    )
    .unwrap();
    let resolved = core.resolve_pipeline("8085", None).unwrap();
    let numeric =
        vm::binary_source_package::BinarySourcePackage::prepare(&core, &resolved).unwrap();
    let wire = crate::native_runtime_package::prepare_package(&core, &resolved).unwrap();
    let row_start = u32::from_be_bytes(wire[16..20].try_into().unwrap()) as usize;
    let row_count = u32::from_be_bytes(wire[20..24].try_into().unwrap()) as usize;
    let mut checked = 0;
    for entry in families::intel8080::FAMILY_INSTRUCTION_TABLE
        .iter()
        .filter(|entry| entry.num_regs == 0 && entry.arg_type == families::intel8080::ArgType::Word)
    {
        let candidate = numeric.candidates.iter().find(|candidate|
            numeric.names[usize::from(candidate.mnemonic)].eq_ignore_ascii_case(entry.mnemonic)
                && matches!(&candidate.recipe, vm::binary_source_package::CandidateRecipe::SemanticInputs { program, .. }
                    if numeric.names[usize::from(*program)] == families::intel8080::package_programs::ENCODING_TRUNCATED_WORD)
        ).unwrap_or_else(|| panic!("missing numeric word candidate {}", entry.mnemonic));
        assert!(
            (0..row_count).any(|index| {
                let row = row_start + index * crate::native_runtime_package::ROW;
                u16::from_be_bytes(wire[row..row + 2].try_into().unwrap()) == candidate.mnemonic
                    && wire[row + 5] == 7
            }),
            "{} must retain its table opcode plus executable scalar program",
            entry.mnemonic
        );
        checked += 1;
    }
    assert_eq!(checked, 22);
}

fn operand_source_cases() -> Vec<super::native_source_cases::Case> {
    let word = vec![0x0c, 0xfc, 0x80, 0x80, 0x90, 0xc1];
    let long = vec![0x0e, 0xfc, 0x80, 0x80, 0x90, 0xc1];
    let mut rows = vec![
        (
            "cas2-word",
            " CAS2.W D0:D1,D2:D3,(A0):(A1)".to_string(),
            Some(word.clone()),
        ),
        (
            "cas2-long",
            " CAS2.L D0:D1,D2:D3,(A0):(A1)".into(),
            Some(long.clone()),
        ),
        // Rust's explicit calls preserve register children; its grouped-call
        // expression grammar does not create indirect memory children. Keep the
        // memory operand in its accepted colon spelling for these controls.
        (
            "explicit-word",
            " CAS2.W .pair(D0,D1),.pair(D2,D3),(A0):(A1)".into(),
            Some(word.clone()),
        ),
        (
            "explicit-long",
            " CAS2.L .pair(D0,D1),.pair(D2,D3),(A0):(A1)".into(),
            Some(long.clone()),
        ),
        (
            "bare-label",
            "entry CAS2.W D0:D1,D2:D3,(A0):(A1)".into(),
            Some(word),
        ),
        (
            "colon-label",
            "entry: CAS2.L D0:D1,D2:D3,(A0):(A1)".into(),
            Some(long),
        ),
        (
            "explicit-divide",
            " DIVS.L (A0),.pair(D2,D3)".into(),
            Some(vec![0x4c, 0x50, 0x3c, 0x02]),
        ),
    ];
    for (name, duplicate, mnemonic, extension) in [
        ("divs", "divs-duplicate", "DIVS", 0x3c),
        ("divu", "divu-duplicate", "DIVU", 0x34),
        ("divsl", "divsl-duplicate", "DIVSL", 0x38),
        ("divul", "divul-duplicate", "DIVUL", 0x30),
    ] {
        rows.push((
            name,
            format!(" {mnemonic}.L (A0),D2:D3"),
            Some(vec![0x4c, 0x50, extension, 0x02]),
        ));
        rows.push((duplicate, format!(" {mnemonic}.L (A0),D2:d2"), None));
    }
    for (name, body) in [
        (
            "identifier-pair",
            "left .const 0\nright .const 1\n CAS2.W left:right,D2:D3,(A0):(A1)",
        ),
        (
            "qualified-register-collision",
            "aliases.D0 .const 0\n CAS2.W aliases.D0:D1,D2:D3,(A0):(A1)",
        ),
        ("missing-pair", " CAS2.W D0,D2:D3,(A0):(A1)"),
        ("missing-child", " CAS2.W D0:,D2:D3,(A0):(A1)"),
        ("repeated-colon", " CAS2.W D0:D1:D2,D2:D3,(A0):(A1)"),
        ("wrong-group", " CAS2.W (D0]:D1,D2:D3,(A0):(A1)"),
        ("fsincos-colon", " FSINCOS FP0,FP6:FP7"),
        ("explicit-divide-duplicate", " DIVS.L (A0),.pair(D2,D2)"),
        ("postfix-divide-group", " DIVS.L (A0),d0/(d1/d0)"),
        ("postfix-add-group", " DIVS.L (A0),d0+(d0/d0)"),
    ] {
        rows.push((name, body.into(), None));
    }
    rows.extend([
        ("macro-fixed-head", "fixedDivide .macro\n DIVS.L (A0),D2:D3\n.endmacro\n.fixedDivide\n".into(), Some(vec![0x4c,0x50,0x3c,0x02])),
        ("macro-substituted", "doDivide .macro left,right\n DIVS.L (A0),.pair(.left,.right)\n.endmacro\n.doDivide D2,D3\n".into(), Some(vec![0x4c,0x50,0x3c,0x02])),
        ("macro-labeled-substituted", "doDivide .macro left,right\n DIVS.L (A0),.pair(.left,.right)\n.endmacro\nHere .doDivide D2,D3\n".into(), Some(vec![0x4c,0x50,0x3c,0x02])),
        ("macro-duplicate-reset", "doDivide .macro left,right\n DIVS.L (A0),.pair(.left,.right)\n.endmacro\n.doDivide D2,D3\n.doDivide D2,d2\n".into(), None),
        ("inactive-duplicate", ".if 0\n DIVS.L (A0),D2:d2\n.endif\n DIVU.L (A0),D2:D3\n".into(), Some(vec![0x4c,0x50,0x34,0x02])),
    ]);
    rows.into_iter()
        .map(|(name, body, expected)| super::native_source_cases::Case {
            name: format!("operand-source-{name}"),
            cpu: "68020".into(),
            files: vec![(
                "entry.asm",
                format!(".module surface_probe\n.cpu 68020\n{body}\n.endmodule\n"),
            )],
            expected,
        })
        .collect()
}

#[test]
fn operand_source_breadth_rust_oracles() {
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    let cases = operand_source_cases();
    assert_eq!(cases.len(), 30);
    for case in cases {
        let actual = oracle(&dir, &case.name, &case.files[0].1);
        match case.expected {
            Some(expected) => assert_eq!(
                actual.unwrap_or_else(|error| panic!("{}: {error}", case.name)),
                expected,
                "{}",
                case.name
            ),
            None => assert!(actual.is_err(), "Rust accepted {}", case.name),
        }
    }
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE; unchanged package-owned operand source forms"]
fn operand_source_breadth_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let image = fs::read(
        std::env::var_os("OPFORGE_CPU_PARITY_IMAGE")
            .expect("set OPFORGE_CPU_PARITY_IMAGE to the frozen compact CLI"),
    )
    .unwrap();
    let packages = test_family_packages(&["motorola68000"]);
    let files = guest_packages(&packages);
    let mut cases = operand_source_cases();
    if let Ok(selection) = std::env::var("OPFORGE_OPERAND_SOURCE_CASES") {
        let selected = selection.split(',').map(str::trim).collect::<Vec<_>>();
        for name in &selected {
            assert!(
                cases.iter().any(|case| case.name == *name),
                "unknown operand source control {name}"
            );
        }
        cases.retain(|case| selected.contains(&case.name.as_str()));
    }
    assert!(!cases.is_empty(), "no operand source controls selected");
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    for case in &mut cases {
        let actual = oracle(&dir, &case.name, &case.files[0].1);
        case.expected = match &case.expected {
            Some(expected) => {
                let actual = actual.unwrap_or_else(|error| panic!("{}: {error}", case.name));
                assert_eq!(&actual, expected, "{}", case.name);
                Some(actual)
            }
            None => {
                assert!(actual.is_err(), "Rust accepted {}", case.name);
                None
            }
        };
    }
    super::native_source_cases::run_with_packages(&root, &image, &cases, &files);
}

fn sequential_cpu_cases() -> Vec<super::native_source_cases::Case> {
    let mixed = ".cpu 65c02\n.org 0\nvalue .const $12\n lda #value\n bra tail\n.cpu 6502\nmiddle: lda #value\n.cpu 65c02\ntail: stz $10\n.word middle,tail\n";
    let bytes = vec![0xa9, 0x12, 0x80, 2, 0xa9, 0x12, 0x64, 0x10, 4, 0, 6, 0];
    let mut cases: Vec<_> = [
        ("sequential-cpu-round-trip", "65c02", mixed.to_string(), Some(bytes.clone())),
        ("sequential-cpu-single-target-control", "65c02", mixed.replace(".cpu 6502", ".cpu 65c02"), Some(bytes)),
        ("sequential-cpu-base-control", "6502", ".cpu 6502\n.org 0\n lda #$12\n nop\n".into(), Some(vec![0xa9, 0x12, 0xea])),
        ("sequential-cpu-base-rejects-stz", "6502", ".cpu 6502\n.org 0\n stz $10\n".into(), None),
        ("sequential-cpu-repeated-selection", "65c02", ".cpu 65c02\n.cpu 65c02\n.org 0\n stz $10\n.cpu 65c02\n stz $11\n".into(), Some(vec![0x64, 0x10, 0x64, 0x11])),
        ("sequential-cpu-cross-boundary-symbols", "65c02", ".cpu 65c02\n.org 0\nvalue .const $2a\nback: lda #value\n.cpu 6502\n.word forward,back\n.cpu 65c02\nforward: stz $10\n.word back\n".into(), Some(vec![0xa9, 0x2a, 6, 0, 0, 0, 0x64, 0x10, 0, 0])),
        ("sequential-cpu-macro-body-current", "6502", ".cpu 6502\n.org 0\nemit .macro\n nop\n.endmacro\n.cpu 68020\n.emit\n".into(), Some(vec![0x4e, 0x71])),
        ("sequential-cpu-macro-definition-rejection", "6502", ".cpu 6502\n.org 0\nemit .macro\n lda #1\n.endmacro\n.cpu 68020\n.emit\n".into(), None),
        ("sequential-cpu-macro-default-current", "6502", ".cpu 6502\n.org 0\nemit .macro value=$1234\n.word .value\n.endmacro\n.cpu 68020\n.emit\n".into(), Some(vec![0x12, 0x34])),
        ("sequential-cpu-macro-switch-persists", "6502", ".cpu 6502\n.org 0\nemit .macro\n.cpu 68020\n nop\n.endmacro\n.emit\n nop\n".into(), Some(vec![0x4e, 0x71, 0x4e, 0x71])),
        ("sequential-cpu-nested-switch-persists", "6502", ".cpu 6502\n.org 0\ninner .macro\n.cpu 68020\n nop\n.endmacro\nouter .macro\n.inner\n nop\n.endmacro\n.outer\n nop\n".into(), Some(vec![0x4e, 0x71, 0x4e, 0x71, 0x4e, 0x71])),
        ("sequential-cpu-inactive-switch", "6502", ".cpu 6502\n.org 0\n.if 0\n.cpu 68020\n.endif\n nop\n".into(), Some(vec![0xea])),
        ("sequential-cpu-composed-head-current", "6502", ".cpu 6502\n.org 0\nemit .macro suffix\n n@1\n.endmacro\n.cpu 68020\n.emit op\n".into(), Some(vec![0x4e, 0x71])),
        ("sequential-cpu-macro-register-default", "6502", ".cpu 6502\n.org 0\nemit .macro reg=d0\n moveq #1,.reg\n.endmacro\n.cpu 68020\n.emit\n".into(), Some(vec![0x70, 0x01])),
        ("sequential-cpu-contextual-register-name", "6502", ".cpu 6502\n.org 0\nd0 .const $1234\n.cpu 68020\n.word d0\n.cpu 6502\n.word d0\n".into(), Some(vec![0x12,0x34,0x34,0x12])),
        // The same spelling is a number, a CPU selector and an FPU state argument.
        (
            "sequential-cpu-state-and-package-name",
            "68020",
            ".cpu m68020\n.org 0\n.long 68080\n.cpu \"68080\"\n.fpu 68080\n fnop\n.apollo on\n moveq #1,d0\n.cpu \"68020\"\n.long 68080\n.end\n".into(),
            Some(vec![0, 1, 9, 0xf0, 0xf2, 0x80, 0, 0, 0x70, 0x01, 0, 1, 9, 0xf0]),
        ),
        ("sequential-cpu-zero-page-indirect-control", "65c02", ".cpu 65c02\n.org 0\nptr .const $20\n lda (ptr)\n sta (ptr+1)\n".into(), Some(vec![0xb2,0x20,0x92,0x21])),
        ("sequential-cpu-indexed-indirect-jump-control", "65c02", ".cpu 65c02\n.org 0\nptr .const $1234\n jmp (ptr,x)\n".into(), Some(vec![0x7c,0x34,0x12])),
        ("sequential-cpu-indirect-after-switch", "65c02", ".cpu 65c02\n.org 0\n.cpu 6502\n nop\n.cpu 65c02\n lda ($20)\n jmp ($1234,x)\n".into(), Some(vec![0xea,0xb2,0x20,0x7c,0x34,0x12])),
        ("sequential-cpu-rejects-wide-zero-page-indirect", "65c02", ".cpu 65c02\n.org 0\n lda ($1234)\n".into(), None),
    ]
    .into_iter()
    .map(|(name, cpu, source, expected)| super::native_source_cases::Case {
        name: name.into(),
        cpu: cpu.into(),
        files: vec![("entry.asm", source)],
        expected,
    })
    .collect();
    cases.push(super::native_source_cases::Case {
        name: "sequential-cpu-include-switch-persists".into(),
        cpu: "6502".into(),
        files: vec![
            (
                "entry.asm",
                ".cpu 6502\n.org 0\n.include \"switch.inc\"\n nop\n".into(),
            ),
            ("switch.inc", ".cpu 68020\n nop\n".into()),
        ],
        expected: Some(vec![0x4e, 0x71, 0x4e, 0x71]),
    });
    cases.extend(source_control_cpu_cases());
    cases.extend(forward_cpu_cases());
    cases
}

fn source_control_cpu_cases() -> Vec<super::native_source_cases::Case> {
    let mut cases = Vec::new();
    for (base, target, statement, switched, nop) in [
        ("6502", "65c02", "stz $10", &[0x64, 0x10][..], &[0xea][..]),
        (
            "68000",
            "68020",
            "extb.l d0",
            &[0x49, 0xc0][..],
            &[0x4e, 0x71][..],
        ),
    ] {
        let select = format!(".cpu {target}\n {statement}\n");
        let after = format!(" {statement}\n");
        let pc_prefix = "start: .byte 1\n";
        let with_prefix = |count| [vec![1], switched.repeat(count)].concat();
        for (name, source, expected) in [
            ("flat", format!("{select}{after}"), switched.repeat(2)),
            (
                "match",
                format!(".match 1\n.case 1\n{select}.endmatch\n{after}"),
                switched.repeat(2),
            ),
            (
                "inactive-match",
                format!(".match 1\n.case 2\n{select}.endmatch\n nop\n"),
                nop.to_vec(),
            ),
            (
                "pc-match",
                format!("{pc_prefix}.match $-start\n.case 1\n{select}.endmatch\n{after}"),
                with_prefix(2),
            ),
            (
                "pc-if",
                format!("{pc_prefix}.if $-start==1\n{select}.endif\n{after}"),
                with_prefix(2),
            ),
            (
                "inactive-pc-if",
                format!("{pc_prefix}.if $-start==2\n{select}.endif\n nop\n"),
                [vec![1], nop.to_vec()].concat(),
            ),
            (
                "for",
                format!(".for 2\n{select}.endfor\n{after}"),
                switched.repeat(3),
            ),
            (
                "inactive-for",
                format!(".for 0\n{select}.endfor\n nop\n"),
                nop.to_vec(),
            ),
            (
                "pc-while",
                format!("{pc_prefix}.while $-start<4\n{select}.endwhile\n{after}"),
                with_prefix(4),
            ),
            (
                "inactive-while",
                format!(".while 0\n{select}.endwhile\n nop\n"),
                nop.to_vec(),
            ),
            (
                "forward-match-same-target",
                format!(".match later\n.case 1\n.cpu {base}\n nop\n.endmatch\nlater .const 1\n"),
                nop.to_vec(),
            ),
        ] {
            cases.push(super::native_source_cases::Case {
                name: format!("source-control-cpu-{base}-{name}"),
                cpu: base.into(),
                files: vec![("entry.asm", format!(".cpu {base}\n.org 0\n{source}"))],
                expected: Some(expected),
            });
        }
    }
    cases
}

fn forward_cpu_cases() -> Vec<super::native_source_cases::Case> {
    let mut cases = Vec::new();
    for (base, target, switched, inactive) in [
        (
            "6502",
            "68020",
            vec![0x12, 0x34, 0x56, 0x78],
            vec![0x78, 0x56],
        ),
        (
            "68020",
            "6502",
            vec![0x34, 0x12, 0x78, 0x56],
            vec![0x56, 0x78],
        ),
    ] {
        let body =
            format!(".match later\n.case 1\n.cpu {target}\n.word $1234\n.endmatch\n.word $5678\n");
        for (name, source, bytes) in [
            ("early", format!("later .const 1\n{body}"), switched.clone()),
            (
                "forward-active",
                format!("{body}later .const 1\n"),
                switched,
            ),
            (
                "forward-inactive",
                format!("{body}later .const 2\n"),
                inactive,
            ),
        ] {
            cases.push(super::native_source_cases::Case {
                name: format!("sequential-cpu-{base}-{target}-{name}"),
                cpu: base.into(),
                files: vec![("entry.asm", format!(".cpu {base}\n.org 0\n{source}"))],
                expected: Some(bytes),
            });
        }
    }
    cases
}

fn skipped_forward_cpu_case() -> super::native_source_cases::Case {
    super::native_source_cases::Case {
        name: "sequential-cpu-forward-default-without-target-package".into(),
        cpu: "6502".into(),
        files: vec![(
            "entry.asm",
            concat!(
                ".cpu 6502\n.org 0\n.match later\n.case 1\n.byte $11\n",
                ".default\n.cpu 68020\n.byte $22\n.endmatch\n",
                "later .const 1\n.byte $33\n",
            )
            .into(),
        )],
        expected: Some(vec![0x11, 0x33]),
    }
}

fn qualify_sequential_cpu_oracles(cases: &mut [super::native_source_cases::Case]) {
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    for case in cases {
        let actual = if case.files.len() == 1 {
            oracle(&dir, &case.name, &case.files[0].1)
        } else {
            Ok(super::native_active_includes::live_oracle(
                &dir,
                &case.files,
            ))
        };
        case.expected = match &case.expected {
            Some(expected) => {
                let actual = actual.unwrap_or_else(|error| panic!("{}: {error}", case.name));
                assert_eq!(&actual, expected, "{}", case.name);
                Some(actual)
            }
            None => {
                assert!(actual.is_err(), "Rust accepted {}", case.name);
                None
            }
        };
    }
}

#[test]
fn sequential_cpu_switch_rust_oracles() {
    let mut cases = sequential_cpu_cases();
    assert_eq!(cases.len(), 49);
    qualify_sequential_cpu_oracles(&mut cases);
    qualify_sequential_cpu_oracles(&mut [skipped_forward_cpu_case()]);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE; sequential pipeline activation proof"]
fn sequential_cpu_switch_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let image = fs::read(
        std::env::var_os("OPFORGE_CPU_PARITY_IMAGE")
            .expect("set OPFORGE_CPU_PARITY_IMAGE to the frozen compact CLI"),
    )
    .unwrap();
    let mut cases = sequential_cpu_cases();
    assert_eq!(cases.len(), 49);
    qualify_sequential_cpu_oracles(&mut cases);
    let packages = test_family_packages(&["mos6502", "motorola68000"]);
    let files = guest_packages(&packages);
    super::native_source_cases::run_with_packages(&root, &image, &cases, &files);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE; an unselected forward arm needs no target package"]
fn sequential_cpu_forward_default_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let image = fs::read(
        std::env::var_os("OPFORGE_CPU_PARITY_IMAGE")
            .expect("set OPFORGE_CPU_PARITY_IMAGE to the frozen compact CLI"),
    )
    .unwrap();
    let mut cases = [skipped_forward_cpu_case()];
    qualify_sequential_cpu_oracles(&mut cases);
    let packages = test_family_packages(&["mos6502"]);
    super::native_source_cases::run_with_packages(
        &root,
        &image,
        &cases,
        &guest_packages(&packages),
    );
}

fn forward_instruction_width_cases() -> Vec<super::native_source_cases::Case> {
    let mut cases: Vec<_> = [
        (
            "lda-forward-low",
            "6502",
            ".org 0\n lda Forward\n.byte 9\nForward: .byte 3\n",
            vec![0xad, 4, 0, 9, 3],
        ),
        (
            "lda-backward-low",
            "6502",
            ".org 0\nBack: .byte 9\n lda Back\n",
            vec![9, 0xa5, 0],
        ),
        (
            "lda-forward-high",
            "6502",
            ".org $1000\n lda Forward\n.byte 9\nForward: .byte 3\n",
            vec![0xad, 4, 0x10, 9, 3],
        ),
        (
            "lda-backward-high",
            "6502",
            ".org $1000\nBack: .byte 9\n lda Back\n",
            vec![9, 0xad, 0, 0x10],
        ),
        (
            "sta-forward-low",
            "6502",
            ".org 0\n sta Forward\n.byte 9\nForward: .byte 3\n",
            vec![0x8d, 4, 0, 9, 3],
        ),
        (
            "sta-backward-low",
            "6502",
            ".org 0\nBack: .byte 9\n sta Back\n",
            vec![9, 0x85, 0],
        ),
        (
            "indexed-forward-low",
            "6502",
            ".org 0\n lda Forward,x\n.byte 9\nForward: .byte 3\n",
            vec![0xbd, 4, 0, 9, 3],
        ),
        (
            "forward-constant",
            "6502",
            ".org 0\n lda Forward\nForward .const $12\n",
            vec![0xa5, 0x12],
        ),
        (
            "backward-constant",
            "6502",
            ".org 0\nBack .const $12\n lda Back\n",
            vec![0xa5, 0x12],
        ),
        (
            "forward-alias",
            "6502",
            ".org 0\n lda Alias\nAlias .const Target\nTarget .const $12\n",
            vec![0xa5, 0x12],
        ),
        (
            "mutable-position",
            "6502",
            ".org 0\nValue .var $12\n lda Value\nValue .set $1234\n lda Value\n",
            vec![0xa5, 0x12, 0xad, 0x34, 0x12],
        ),
        (
            "scoped-repeat-forward",
            "6502",
            ".org 0\nitems .bfor 2\n lda Forward\nForward: .byte 9\n.endfor\n",
            vec![0xad, 3, 0, 9, 0xad, 7, 0, 9],
        ),
        (
            "iterator-binding",
            "6502",
            ".org 0\nitems .bfor item in {$12,$13}\n lda item\n.endfor\n",
            vec![0xad, 0x12, 0, 0xad, 0x13, 0],
        ),
        (
            "fixed-long-immediate",
            "68020",
            ".org 0\n move.l #Forward,d0\n.word $1234\nForward: rts\n",
            vec![0x20, 0x3c, 0, 0, 0, 8, 0x12, 0x34, 0x4e, 0x75],
        ),
    ]
    .into_iter()
    .map(
        |(name, cpu, body, expected)| super::native_source_cases::Case {
            name: format!("forward-instruction-width-{name}"),
            cpu: cpu.into(),
            files: vec![(
                "entry.asm",
                format!(".module main\n.cpu {cpu}\n{body}.endmodule\n"),
            )],
            expected: Some(expected),
        },
    )
    .collect();
    cases.push(super::native_source_cases::Case {
        name: "forward-instruction-width-imported-constant-alias".into(),
        cpu: "6502".into(),
        files: vec![
            ("entry.asm", ".module main\n.cpu 6502\n.use provider as alias\n.org 0\n lda alias.Exported\n.endmodule\n".into()),
            ("provider.asm", ".module provider\n.cpu 6502\n.pub\nExported .const $12\n.endmodule\n".into()),
        ],
        expected: Some(vec![0xa5, 0x12]),
    });
    cases
}

fn qualify_forward_instruction_width_oracles(cases: &mut [super::native_source_cases::Case]) {
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    for case in cases {
        let actual = super::native_active_includes::live_oracle(&dir, &case.files);
        assert_eq!(Some(&actual), case.expected.as_ref(), "{}", case.name);
        case.expected = Some(actual);
    }
}

#[test]
fn forward_instruction_width_rust_oracles() {
    let mut cases = forward_instruction_width_cases();
    assert_eq!(cases.len(), 15);
    qualify_forward_instruction_width_oracles(&mut cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE; forward/backward instruction-width baseline"]
fn forward_instruction_width_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let image =
        fs::read(std::env::var_os("OPFORGE_CPU_PARITY_IMAGE").expect("frozen native image"))
            .unwrap();
    let mut cases = forward_instruction_width_cases();
    assert_eq!(cases.len(), 15);
    qualify_forward_instruction_width_oracles(&mut cases);
    let packages = test_family_packages(&["mos6502", "motorola68000"]);
    let files = guest_packages(&packages);
    super::native_source_cases::run_with_packages(&root, &image, &cases, &files);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE; fresh 65C02 bit-branch byte and range validation"]
fn native_65c02_bit_branches_fs_uae() {
    use super::native_source_cases::{run_source_language_batch_with_packages, Case};

    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let image =
        fs::read(std::env::var_os("OPFORGE_CPU_PARITY_IMAGE").expect("frozen compact executable"))
            .unwrap();
    let packages = test_family_packages(&["mos6502"]);
    let files = guest_packages(&packages);
    let cases = [
        (
            "bit-branch-directions",
            "start: bbr0 $20,next\n nop\nnext: bbs7 $21,start\n bra start\n",
            Some(vec![0x0f, 0x20, 0x01, 0xea, 0xff, 0x21, 0xf9, 0x80, 0xf7]),
        ),
        (
            "bit-branch-bounds",
            " bbr0 $ff,$0283\n bbs7 $00,$0385\n",
            Some(vec![0x0f, 0xff, 0x80, 0xff, 0, 0x7f]),
        ),
        ("bit-branch-zero-page-overflow", " bbr0 $100,$0303\n", None),
        ("bit-branch-positive-overflow", " bbr0 $20,$0383\n", None),
        ("bit-branch-negative-overflow", " bbs7 $20,$0282\n", None),
    ]
    .map(|(name, body, expected)| Case {
        name: name.into(),
        cpu: "65c02".into(),
        files: vec![(
            "entry.asm",
            format!(".module main\n.cpu 65c02\n.org $300\n{body}.endmodule\n"),
        )],
        expected,
    });
    run_source_language_batch_with_packages(&root, &image, &cases, cases.len(), &files);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE; exact MOS bracket and prefix comparisons"]
fn native_mos_bracket_operands_fs_uae() {
    use super::native_source_cases::Case;

    let cases = [
        (
            "bracket-65816-width-and-index",
            "65816",
            " jmp [$3456]\n jml [$2345]\n jmp ($4567)\n lda [$30]\n lda [$31],y\n sta [$32]\n sta [$33],y\n",
            Some(vec![
                0xdc, 0x56, 0x34, 0xdc, 0x45, 0x23, 0x6c, 0x67, 0x45, 0xa7, 0x30, 0xb7,
                0x31, 0x87, 0x32, 0x97, 0x33,
            ]),
        ),
        (
            "bracket-45gs02-prefix-order",
            "45gs02",
            " lda [$20+1],z\n lda ($22),z\n ldq [$23],z\n stq ($24),z\n",
            Some(vec![
                0xea, 0xb1, 0x21, 0xea, 0xb1, 0x22, 0x42, 0x42, 0xea, 0xb1, 0x23, 0x42,
                0x42, 0xea, 0x91, 0x24,
            ]),
        ),
        ("bracket-z-width", "45gs02", " lda [$100],z\n", None),
        ("bracket-y-width", "65816", " lda [$100],y\n", None),
        ("bracket-baseline-cpu", "6502", " jmp [$3456]\n", None),
    ]
    .map(|(name, cpu, body, expected)| Case {
        name: name.into(),
        cpu: cpu.into(),
        files: vec![(
            "entry.asm",
            format!(".cpu {cpu}\n.org $300\n{body}"),
        )],
        expected,
    });
    run_catalog_cases(&["mos6502"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE; exact 45GS02 immediate word cases"]
fn native_m45gs02_phw_fs_uae() {
    use super::native_source_cases::Case;

    let cases = [
        (
            "phw-word-and-byte-control",
            "45gs02",
            " phw #0\n phw #$12\n phw #$ffff\n phw $2000\n adc #$ff\n",
            Some(vec![
                0xf4, 0, 0, 0xf4, 0x12, 0, 0xf4, 0xff, 0xff, 0xec, 0, 0x20, 0x59, 0xff,
            ]),
        ),
        (
            "phw-forward-immediate",
            "45gs02",
            " phw #word_value\nword_value = $5678\n",
            Some(vec![0xf4, 0x78, 0x56]),
        ),
        ("phw-immediate-overflow", "45gs02", " phw #$10000\n", None),
        ("phw-negative-immediate", "45gs02", " phw #-1\n", None),
        ("phw-baseline-cpu", "6502", " phw #$1234\n", None),
    ]
    .map(|(name, cpu, body, expected)| Case {
        name: name.into(),
        cpu: cpu.into(),
        files: vec![("entry.asm", format!(".cpu {cpu}\n.org $300\n{body}"))],
        expected,
    });
    run_catalog_cases(&["mos6502"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE; exact MOS stack-addressing cases"]
fn native_mos_stack_addressing_fs_uae() {
    use super::native_source_cases::Case;

    let cases = [
        (
            "stack-45gs02-context",
            "45gs02",
            "s = $2a\n sta ($20,s),y\n lda (s,s),y\n lda (s),y\n .byte s\n",
            Some(vec![0x82, 0x20, 0xe2, 0x2a, 0xb1, 0x2a, 0x2a]),
        ),
        (
            "stack-65816-context",
            "65816",
            "s = $2a\n ora s,s\n ora ($11,s),y\n lda (s),y\n .byte s\n",
            Some(vec![0x03, 0x2a, 0x13, 0x11, 0xb1, 0x2a, 0x2a]),
        ),
        (
            "stack-45gs02-q-prefix",
            "45gs02",
            " ldq ($21,s),y\n stq ($20,s),y\n",
            Some(vec![0x42, 0x42, 0xe2, 0x21, 0x42, 0x42, 0x82, 0x20]),
        ),
        ("stack-45gs02-range", "45gs02", " lda ($100,s),y\n", None),
        ("stack-65816-range", "65816", " ora $100,s\n", None),
        ("stack-wrong-index", "45gs02", " lda ($21,s),x\n", None),
        ("stack-baseline-cpu", "6502", " lda ($21,s),y\n", None),
    ]
    .map(|(name, cpu, body, expected)| Case {
        name: name.into(),
        cpu: cpu.into(),
        files: vec![("entry.asm", format!(".cpu {cpu}\n.org $300\n{body}"))],
        expected,
    });
    run_catalog_cases(&["mos6502"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE; fixed-width MOS relative word cases"]
fn native_mos_fixed_relative_word_fs_uae() {
    use super::native_source_cases::Case;

    let mut cases = Vec::new();
    for (cpu, mnemonic, opcode) in [
        ("65816", "brl", 0x82),
        ("65816", "per", 0x62),
        ("45gs02", "bsr", 0x63),
    ] {
        for (name, target, expected) in [
            ("minimum", "$0", Some(vec![opcode, 0, 0x80])),
            ("maximum", "$ffff", Some(vec![opcode, 0xff, 0x7f])),
            ("underflow", "-1", None),
            ("overflow", "$10000", None),
        ] {
            cases.push(Case {
                name: format!("{mnemonic}-{name}"),
                cpu: cpu.into(),
                files: vec![(
                    "entry.asm",
                    format!(".cpu {cpu}\n.org $7ffd\n {mnemonic} {target}\n"),
                )],
                expected,
            });
        }
    }
    for (name, cpu, body, expected) in [
        (
            "brl-per-forward-backward",
            "65816",
            "start: brl target\n nop\ntarget: per start\n",
            Some(vec![0x82, 1, 0, 0xea, 0x62, 0xf9, 0xff]),
        ),
        (
            "bsr-forward-backward",
            "45gs02",
            "start: bsr target\n nop\ntarget: bsr start\n",
            Some(vec![0x63, 1, 0, 0xea, 0x63, 0xf9, 0xff]),
        ),
        ("relative-word-baseline", "6502", " brl $803\n", None),
    ] {
        cases.push(Case {
            name: name.into(),
            cpu: cpu.into(),
            files: vec![("entry.asm", format!(".cpu {cpu}\n.org $800\n{body}"))],
            expected,
        });
    }
    run_catalog_cases(&["mos6502"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE; exact 65816 PEI operands"]
fn native_m65816_pei_fs_uae() {
    use super::native_source_cases::Case;

    let cases = [
        (
            "pei-width-and-lexical-control",
            "65816",
            concat!(
                " pea $1234\n pei ($0)\n pei ($ff)\n pei (ptr)\n",
                " lda ($22)\n sta ($23)\nptr = $2a\n",
            ),
            Some(vec![
                0xf4, 0x34, 0x12, 0xd4, 0, 0xd4, 0xff, 0xd4, 0x2a, 0xb2, 0x22, 0x92, 0x23,
            ]),
        ),
        ("pei-negative", "65816", " pei (-1)\n", None),
        ("pei-overflow", "65816", " pei ($100)\n", None),
        ("pei-unwrapped", "65816", " pei $12\n", None),
        ("pei-baseline-cpu", "6502", " pei ($20)\n", None),
    ]
    .map(|(name, cpu, body, expected)| Case {
        name: name.into(),
        cpu: cpu.into(),
        files: vec![("entry.asm", format!(".cpu {cpu}\n.org $300\n{body}"))],
        expected,
    });
    run_catalog_cases(&["mos6502"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE; fixed 65816 long-address controls"]
fn native_m65816_fixed_long_fs_uae() {
    use super::native_source_cases::Case;

    let cases = [
        (
            "fixed-long-limits-and-bracket-control",
            "65816",
            " jml $0\n jsl $ffffff\n jml $c0ffee\n jml [$2345]\n",
            Some(vec![
                0x5c, 0, 0, 0, 0x22, 0xff, 0xff, 0xff, 0x5c, 0xee, 0xff, 0xc0, 0xdc, 0x45, 0x23,
            ]),
        ),
        (
            "fixed-long-forward-bank",
            "65816",
            ".org $123400\n jsl target\n nop\ntarget: rtl\n",
            Some(vec![0x22, 5, 0x34, 0x12, 0xea, 0x6b]),
        ),
        ("fixed-long-negative", "65816", " jml -1\n", None),
        ("fixed-long-overflow", "65816", " jsl $1000000\n", None),
        ("fixed-long-baseline-cpu", "6502", " jml $123456\n", None),
    ]
    .map(|(name, cpu, body, expected)| Case {
        name: name.into(),
        cpu: cpu.into(),
        files: vec![("entry.asm", format!(".cpu {cpu}\n.org $300\n{body}"))],
        expected,
    });
    run_catalog_cases(&["mos6502"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE for 45GS02 automatic branch widths"]
fn native_m45gs02_adaptive_relative_fs_uae() {
    use super::native_source_cases::Case;

    let mut cases = [
        ("near-minimum", "$400", "$382", Some(vec![0xd0, 0x80])),
        ("near-maximum", "$400", "$481", Some(vec![0xd0, 0x7f])),
        (
            "far-below-near",
            "$400",
            "$381",
            Some(vec![0xd3, 0x7e, 0xff]),
        ),
        ("far-above-near", "$400", "$482", Some(vec![0xd3, 0x7f, 0])),
        ("far-minimum", "$7ffd", "$0", Some(vec![0xd3, 0, 0x80])),
        (
            "far-maximum",
            "$7ffd",
            "$ffff",
            Some(vec![0xd3, 0xff, 0x7f]),
        ),
        ("far-underflow", "$7ffd", "-1", None),
        ("far-overflow", "$7ffd", "$10000", None),
        ("parenthesized-operand", "$400", "($410)", None),
        ("bracketed-operand", "$400", "[$410]", None),
        ("immediate-operand", "$400", "#$410", None),
        ("indexed-operand", "$400", "$410,x", None),
        (
            "scalar-arithmetic",
            "$400",
            "$820/2",
            Some(vec![0xd0, 0x0e]),
        ),
    ]
    .into_iter()
    .map(|(name, origin, target, expected)| Case {
        name: name.into(),
        cpu: "45gs02".into(),
        files: vec![(
            "entry.asm",
            format!(".cpu 45gs02\n.org {origin}\n bne {target}\n"),
        )],
        expected,
    })
    .collect::<Vec<_>>();

    for (name, origin, target, padding, mut bytes) in [
        (
            "forward-short-boundary",
            "$0",
            "target",
            127,
            vec![0xd0, 0x7f],
        ),
        (
            "forward-far-boundary",
            "$1000",
            "target",
            127,
            vec![0xd3, 0x7f, 0],
        ),
        (
            "forward-expression-estimate",
            "127",
            "target+1",
            126,
            vec![0xd0, 0x7f],
        ),
    ] {
        bytes.resize(bytes.len() + padding, 0);
        bytes.push(0xea);
        let body = ".byte 0\n".repeat(padding);
        cases.push(Case {
            name: name.into(),
            cpu: "45gs02".into(),
            files: vec![(
                "entry.asm",
                format!(".cpu 45gs02\n.org {origin}\n bne {target}\n{body}target: nop\n"),
            )],
            expected: Some(bytes),
        });
    }
    cases.push(Case {
        name: "forward-shrink-allows-signed-limit".into(),
        cpu: "45gs02".into(),
        files: vec![(
            "entry.asm",
            ".cpu 45gs02\n.org $7ffb\n bne target\ntarget: bne 0\n".into(),
        )],
        expected: Some(vec![0xd0, 0, 0xd3, 0, 0x80]),
    });
    for (name, source, expected) in [
        (
            "placed-forward-branch",
            concat!(
                ".module app\n.cpu 45gs02\n.region ram,$1000,$2000\n",
                ".section code,kind=code\n bne target\n nop\ntarget: rts\n",
                ".endsection\n.place code in ram\n.endmodule\n",
            ),
            vec![0xd0, 1, 0xea, 0x60],
        ),
        (
            "scoped-forward-branch",
            ".module app\n.cpu 45gs02\n.org $400\nscope .block\n bne near\nnear: nop\n.bend\n.endmodule\n",
            vec![0xd0, 0, 0xea],
        ),
    ] {
        cases.push(Case {
            name: name.into(),
            cpu: "45gs02".into(),
            files: vec![("entry.asm", source.into())],
            expected: Some(expected),
        });
    }
    run_catalog_cases(&["mos6502"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE for MOS grouped expression operands"]
fn native_mos_grouped_scalar_branch_fs_uae() {
    use super::native_source_cases::Case;

    let mut cases = Vec::new();
    for (cpu, indexed) in [("6502", vec![0xb5, 0x21]), ("45gs02", vec![0xad, 0x21, 0])] {
        for (name, body, expected) in [
            ("grouped-scalar", " bne ($410)+0\n", Some(vec![0xd0, 0x0e])),
            (
                "nested-group-scalar",
                " bne (($400)+$10)-0\n",
                Some(vec![0xd0, 0x0e]),
            ),
            ("indexed-scalar", " lda ($20)+1,x\n", Some(indexed)),
            (
                "indirect-control",
                " jmp ($410)\n ora ($10),y\n",
                Some(vec![0x6c, 0x10, 0x04, 0x11, 0x10]),
            ),
            ("pure-wrapper-rejected", " bne ($410)\n", None),
        ] {
            cases.push(Case {
                name: format!("{cpu}-{name}"),
                cpu: cpu.into(),
                files: vec![("entry.asm", format!(".cpu {cpu}\n.org $400\n{body}"))],
                expected,
            });
        }
    }
    run_catalog_cases(&["mos6502"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE; 65816 immediate widths and state resets"]
fn native_m65816_immediate_width_fs_uae() {
    use super::native_source_cases::Case;

    let cases = [
        (
            "default-width",
            " lda #$12\n ldx #$34\n",
            Some(vec![0xa9, 0x12, 0xa2, 0x34]),
        ),
        (
            "separate-m-x",
            concat!(
                " rep #$20\n lda #$1234\n ldx #$56\n rep #$10\n ldx #$5678\n",
                " sep #$20\n lda #$9a\n ldx #$beef\n sep #$10\n ldx #$bc\n",
            ),
            Some(vec![
                0xc2, 0x20, 0xa9, 0x34, 0x12, 0xa2, 0x56, 0xc2, 0x10, 0xa2, 0x78, 0x56, 0xe2, 0x20,
                0xa9, 0x9a, 0xa2, 0xef, 0xbe, 0xe2, 0x10, 0xa2, 0xbc,
            ]),
        ),
        (
            "earlier-mask",
            "mask .const $20\n rep #mask\n lda #$1234\n",
            Some(vec![0xc2, 0x20, 0xa9, 0x34, 0x12]),
        ),
        (
            "forward-immediate",
            " rep #$20\n lda #value\nvalue = $1234\n",
            Some(vec![0xc2, 0x20, 0xa9, 0x34, 0x12]),
        ),
        (
            "forward-mask",
            " rep #mask\n lda #$12\nmask = $20\n",
            Some(vec![0xc2, 0x20, 0xa9, 0x12, 0]),
        ),
        (
            "forward-mask-wide",
            " rep #mask\n lda #$1234\nmask = $20\n",
            None,
        ),
        (
            "forward-mask-label-relayout",
            " rep #mask\n lda #$12\nreached: nop\n.word reached\nmask .const $20\n",
            Some(vec![0xc2, 0x20, 0xa9, 0x12, 0, 0xea, 0x05, 0x08]),
        ),
        (
            "forward-alias-before-mask",
            "mask .const later\n rep #mask\n lda #$1234\nlater .const $20\n",
            None,
        ),
        (
            "forward-alias-after-mask",
            "mask .const later\nlater .const $20\n rep #mask\n lda #$1234\n",
            None,
        ),
        (
            "same-cpu-reset",
            " rep #$20\n lda #$12\n.cpu 65816\n lda #$34\n",
            Some(vec![0xc2, 0x20, 0xa9, 0x12, 0, 0xa9, 0x34]),
        ),
        (
            "cross-cpu-reset",
            " rep #$20\n lda #$12\n.cpu 6502\n lda #$34\n.cpu 65816\n lda #$56\n",
            Some(vec![0xc2, 0x20, 0xa9, 0x12, 0, 0xa9, 0x34, 0xa9, 0x56]),
        ),
        (
            "empty-mask",
            " rep #$20\n rep #0\n sep #0\n lda #$12\n",
            Some(vec![0xc2, 0x20, 0xc2, 0, 0xe2, 0, 0xa9, 0x12, 0]),
        ),
    ]
    .into_iter()
    .map(|(name, body, expected)| Case {
        name: name.into(),
        cpu: "65816".into(),
        files: vec![("entry.asm", format!(".cpu 65816\n.org $800\n{body}"))],
        expected,
    })
    .chain([
        Case {
            name: "mask-before-cpu-switch".into(),
            cpu: "6502".into(),
            files: vec![(
                "entry.asm",
                ".cpu 6502\n.org $800\nmask .const $20\n.cpu 65816\n rep #mask\n lda #$1234\n"
                    .into(),
            )],
            expected: Some(vec![0xc2, 0x20, 0xa9, 0x34, 0x12]),
        },
        Case {
            name: "forward-alias-before-cpu-switch".into(),
            cpu: "6502".into(),
            files: vec![(
                "entry.asm",
                concat!(
                    ".cpu 6502\n.org $800\nmask .const later\nlater .const $20\n",
                    ".cpu 65816\n rep #mask\n lda #$1234\n",
                )
                .into(),
            )],
            expected: None,
        },
    ])
    .collect::<Vec<_>>();
    run_catalog_cases(&["mos6502"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE; 65816 block-move bank operands"]
fn native_m65816_block_move_fs_uae() {
    use super::native_source_cases::Case;

    let cases = [
        (
            "literal-and-forward-banks",
            "65816",
            " mvn $00,$ff\n mvp $ff,$00\n mvn src,dst\nsrc .const $34\ndst .const $12\n",
            Some(vec![0x54, 0, 0xff, 0x44, 0xff, 0, 0x54, 0x34, 0x12]),
        ),
        (
            "indirect-byte-control",
            "65816",
            " pei ($34)\n",
            Some(vec![0xd4, 0x34]),
        ),
        ("negative-source-bank", "65816", " mvn -1,$12\n", None),
        ("wide-destination-bank", "65816", " mvp $34,$100\n", None),
        ("one-bank", "65816", " mvn $34\n", None),
        ("other-cpu", "6502", " mvn $34,$12\n", None),
    ]
    .map(|(name, cpu, body, expected)| Case {
        name: name.into(),
        cpu: cpu.into(),
        files: vec![("entry.asm", format!(".cpu {cpu}\n.org $800\n{body}"))],
        expected,
    });
    run_catalog_cases(&["mos6502"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE; 65816 default data bank address selection"]
fn native_m65816_default_data_bank_fs_uae() {
    use super::native_source_cases::Case;

    let cases = [
        (
            "direct-bank-boundaries",
            "$800",
            " lda $ff\n lda $100\n lda $ffff\n lda $10000\n lda $ffffff\n",
            Some(vec![
                0xa5, 0xff, 0xad, 0, 1, 0xad, 0xff, 0xff, 0xaf, 0, 0, 1, 0xaf, 0xff, 0xff, 0xff,
            ]),
        ),
        (
            "indexed-bank-boundaries",
            "$800",
            " lda $ff,x\n lda $100,x\n lda $ffff,x\n lda $10000,x\n sta $ffffff,x\n",
            Some(vec![
                0xb5, 0xff, 0xbd, 0, 1, 0xbd, 0xff, 0xff, 0xbf, 0, 0, 1, 0x9f, 0xff, 0xff, 0xff,
            ]),
        ),
        (
            "data-bank-independent-of-pc",
            "$123400",
            " lda $123456\n sta $12345a,x\n lda $3456\n",
            Some(vec![
                0xaf, 0x56, 0x34, 0x12, 0x9f, 0x5a, 0x34, 0x12, 0xad, 0x56, 0x34,
            ]),
        ),
        (
            "forward-fixed-addresses",
            "$800",
            " lda near\n lda far\n lda far,x\nnear .const $0123\nfar .const $123456\n",
            Some(vec![
                0xad, 0x23, 1, 0xaf, 0x56, 0x34, 0x12, 0xbf, 0x56, 0x34, 0x12,
            ]),
        ),
        (
            "forward-boundary-label",
            "$00fd",
            " lda target\n nop\ntarget\n rts\n",
            Some(vec![0xad, 1, 1, 0xea, 0x60]),
        ),
        (
            "forward-targets-at-high-pc",
            "$123400",
            " lda near\n lda far,x\nnear .const $0123\nfar .const $123456\n",
            Some(vec![0xad, 0x23, 1, 0xbf, 0x56, 0x34, 0x12]),
        ),
        ("direct-address-overflow", "$800", " lda $1000000\n", None),
        (
            "indexed-address-overflow",
            "$800",
            " lda $1000000,x\n",
            None,
        ),
    ]
    .map(|(name, origin, body, expected)| Case {
        name: name.into(),
        cpu: "65816".into(),
        files: vec![("entry.asm", format!(".cpu 65816\n.org {origin}\n{body}"))],
        expected,
    });
    run_catalog_cases(&["mos6502"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh 65816 state-directive proof"]
fn native_m65816_assume_state_fs_uae() {
    use super::native_source_cases::Case;

    let cases = [
        ("rep-sep-control", ".cpu 65816\n.org $100\n rep #$20\n lda #$1234\n sep #$20\n lda #$56\n", Some(vec![0xc2, 0x20, 0xa9, 0x34, 0x12, 0xe2, 0x20, 0xa9, 0x56])),
        ("all-keys", ".cpu 65816\n.org $0100\n.assume M=word, X=\"WORD\", DB=auto, PB=2+3, DP=$A000, E=Native\n    lda #$1234\n    ldx #$5678\n", Some(vec![0xa9, 0x34, 0x12, 0xa2, 0x78, 0x56])),
        ("computed-reset", ".cpu 65816\n.org $0100\n.assume e=1\n.assume m=(8+8), x=+16, e=(1-1)\n    lda #$1234\n    ldx #$5678\n.assume e=emul\n    lda #$12\n    ldx #$56\n.assume e=no\n    lda #$34\n    ldx #$78\n.al\n.xl\n    lda #$1234\n    ldx #$5678\n.as\n.xs\n    lda #$12\n    ldx #$56\n", Some(vec![0xa9, 0x34, 0x12, 0xa2, 0x78, 0x56, 0xa9, 0x12, 0xa2, 0x56, 0xa9, 0x34, 0xa2, 0x78, 0xa9, 0x34, 0x12, 0xa2, 0x78, 0x56, 0xa9, 0x12, 0xa2, 0x56])),
        ("parentheses", ".cpu 65816\n.org $0100\n.assume (m)=((16)), (e=0)\n    lda #$1234\n", Some(vec![0xa9, 0x34, 0x12])),
        ("computed-hex", ".cpu 65816\n.org $0100\n.assume m=$10+0\n    lda #$1234\n", Some(vec![0xa9, 0x34, 0x12])),
        ("earlier-const", ".cpu 65816\n.org $0100\nwidth = 16\n.assume m=width+0\n    lda #$1234\n", Some(vec![0xa9, 0x34, 0x12])),
        ("source-order-same-cpu", ".cpu 65816\n.org $0100\n.assume m=16\n    lda #$1234\n.cpu 65816\n    lda #$12\n", Some(vec![0xa9, 0x34, 0x12, 0xa9, 0x12])),
        ("forward-label", ".cpu 65816\n.org $0100\n.assume dp=label\n.byte 1\nlabel: .byte 2\n", Some(vec![0x01, 0x02])),
        ("forward-width-early-narrow", ".cpu 65816\n.org $0100\n.assume m=target+8\n    lda #$12\ntarget = 8\n", Some(vec![0xa9, 0x12, 0x00])),
        ("forward-width-early-wide", ".cpu 65816\n.org $0100\n.assume m=target+16\n    lda #$12\ntarget = -8\n", Some(vec![0xa9, 0x12])),
        ("parenthesized-hex", ".cpu 65816\n.org $0100\n.assume m=($10)\n", None),
        ("bare-const", ".cpu 65816\n.org $0100\nwidth = 16\n.assume m=width\n", None),
        ("or-precedence", ".cpu 65816\n.org $0100\n.assume e=0 || 0\n    lda #$12\n", None),
        ("duplicate", ".cpu 65816\n.org $0100\n.assume DB=auto,dbr=$00\n", None),
        ("bad-bank", ".cpu 65816\n.org $0100\n.assume db=-1\n", None),
        ("wide-emul", ".cpu 65816\n.org $0100\n.assume x=16,m=16,e=1\n", None),
        ("forward-const", ".cpu 65816\n.org $0100\n.assume m=width+0\n    lda #$12\nwidth = 16\n", None),
        ("template-state", ".cpu 65816\n.org $100\nsetwidth .macro width\n.assume m=.width\n.endmacro\n.setwidth 16\n lda #$1234\n", Some(vec![0xa9, 0x34, 0x12])),
        ("positional-symbols", ".cpu 65816\n.org $100\nbank .const $12\npage .const $2200\n.databank bank\n.dpage page\n.dbank auto\n nop\n", Some(vec![0xea])),
        ("bank-too-wide", ".cpu 65816\n.org $100\n.assume dbr=$100000000\n nop\n", None),
        ("emulation-rep-order", ".cpu 65816\n.org $100\n.assume e=emulation\n rep #$20\n.assume e=native\n lda #$1234\n", None),
        ("source-order-stable-alias", ".cpu 65816\n.org $100\nwid .const 16\na .const wid\n.assume m=a+0\n lda #$1234\n", Some(vec![0xa9, 0x34, 0x12])),
        ("source-order-forward-alias", ".cpu 65816\n.org $100\na .const wid\nwid .const 16\n.assume m=a+0\n lda #$12\n", None),
        ("runtime-loop-state", ".cpu 65816\n.org $100\n.for width in {8,16}\n.assume m=width+0\n lda #$12\n.endfor\n", Some(vec![0xa9, 0x12, 0xa9, 0x12, 0x00])),
    ]
    .map(|(name, source, expected)| Case {
        name: name.into(),
        cpu: "65816".into(),
        files: vec![("entry.asm", source.into())],
        expected,
    });
    run_catalog_cases(&["mos6502"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh 65816 addressing proof"]
fn native_m65816_forced_long_fs_uae() {
    use super::native_source_cases::Case;

    let cases = [
        (
            "unforced-control",
            "65816",
            ".cpu 65816\n.org $800\n lda $33\n lda $123456\n jml $654321\n",
            Some(vec![
                0xa5, 0x33, 0xaf, 0x56, 0x34, 0x12, 0x5c, 0x21, 0x43, 0x65,
            ]),
        ),
        (
            "forced-direct",
            "65816",
            ".cpu 65816\n.org $800\n lda $33,l\n sta $123456,L\n cmp $ffffff,l\n",
            Some(vec![
                0xaf, 0x33, 0x0, 0x0, 0x8f, 0x56, 0x34, 0x12, 0xcf, 0xff, 0xff, 0xff,
            ]),
        ),
        (
            "forced-forward",
            "65816",
            ".cpu 65816\n.org $800\n lda target,l\ntarget .const $45\n",
            Some(vec![0xaf, 0x45, 0x0, 0x0]),
        ),
        (
            "forced-mnemonic",
            "65816",
            ".cpu 65816\n.org $800\n ldx $44,l\n",
            None,
        ),
        (
            "forced-indirect",
            "65816",
            ".cpu 65816\n.org $800\n lda ($44),l\n",
            None,
        ),
        (
            "forced-long-only",
            "65816",
            ".cpu 65816\n.org $800\n jml $654321,l\n",
            None,
        ),
        (
            "forced-index",
            "65816",
            ".cpu 65816\n.org $800\n lda $123456,x,l\n",
            None,
        ),
        (
            "forced-out-of-range",
            "65816",
            ".cpu 65816\n.org $800\n lda $1000000,l\n",
            None,
        ),
        (
            "forced-negative",
            "65816",
            ".cpu 65816\n.org $800\n lda -1,l\n",
            None,
        ),
        (
            "base-cpu-rejection",
            "6502",
            ".cpu 6502\n.org $800\n lda $33,l\n",
            None,
        ),
    ]
    .map(|(name, cpu, source, expected)| Case {
        name: name.into(),
        cpu: cpu.into(),
        files: vec![("entry.asm", source.into())],
        expected,
    });
    run_catalog_cases(&["mos6502"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh 65816 addressing proof"]
fn native_m65816_contextual_addresses_fs_uae() {
    use super::native_source_cases::Case;

    let cases = [
        ("auto-dbr", "65816", ".cpu 65816\n.org $123400\n.assume dbr=auto\n lda $123456\n lda $113456\n lda $3456\n", Some(vec![0xad, 0x56, 0x34, 0xaf, 0x56, 0x34, 0x11, 0xad, 0x56, 0x34])),
        ("auto-indirect-control", "65816", ".cpu 65816\n.org $123400\n.assume dp=$2000\n lda ($20af)\n lda ($20ff,x)\n jmp ($123456)\n jmp ($123456,x)\n", Some(vec![0xb2, 0xaf, 0xa1, 0xff, 0x6c, 0x56, 0x34, 0x7c, 0x56, 0x34])),
        ("auto-pbr", "65816", ".cpu 65816\n.org $123400\n jmp $123456\n jsr $123456\n jmp $3456\n", Some(vec![0x4c, 0x56, 0x34, 0x20, 0x56, 0x34, 0x4c, 0x56, 0x34])),
        ("auto-pbr-adjacent-mismatch", "65816", ".cpu 65816\n.org $12ff00\n jmp $130000\n", None),
        ("bracket-pointer-bank-independent", "65816", ".cpu 65816\n.org $123400\n.assume pbr=$56\n jmp [$3456]\n jml [$4567]\n", Some(vec![0xdc, 0x56, 0x34, 0xdc, 0x67, 0x45])),
        ("dbr-precedes-dp-for-symbols", "65816", ".cpu 65816\n.org $800\n.assume dp=$2000,dbr=$12\ndp_target .const $20fe\n lda dp_target\n lda $20fe\n", Some(vec![0xaf, 0xfe, 0x20, 0x0, 0xa5, 0xfe])),
        ("dp-window", "65816", ".cpu 65816\n.org $800\n.assume dp=$2000\n lda $20\n lda $2000\n lda $20ff\n lda $2100\n lda $20fe,x\n ldx $20fe,y\n", Some(vec![0xa5, 0x20, 0xa5, 0x0, 0xa5, 0xff, 0xad, 0x0, 0x21, 0xb5, 0xfe, 0xb6, 0xfe])),
        ("dp-wrap", "65816", ".cpu 65816\n.org $800\n.assume dp=$ff80\n lda $ff80\n lda $ffff\n lda $007f\n lda $0080\n", Some(vec![0xa5, 0x0, 0xa5, 0x7f, 0xa5, 0x7f, 0xa5, 0x80])),
        ("explicit-dbr", "65816", ".cpu 65816\n.org $800\n.assume dbr=$12\n lda $123456\n sta $12345a,x\n lda $133456\n lda $3456\n", Some(vec![0xad, 0x56, 0x34, 0x9d, 0x5a, 0x34, 0xaf, 0x56, 0x34, 0x13, 0xad, 0x56, 0x34])),
        ("explicit-pbr", "65816", ".cpu 65816\n.org $123400\n.assume pbr=$ab\n jmp $ab3456\n jsr $ab789a,k\n", Some(vec![0x4c, 0x56, 0x34, 0x20, 0x9a, 0x78])),
        ("force-bank-invalid-mode", "65816", ".cpu 65816\n.org $800\n jmp $1234,b\n", None),
        ("force-bank-mismatch", "65816", ".cpu 65816\n.org $800\n.assume dbr=$12\n lda $133456,b\n", None),
        ("force-bracket-d", "65816", ".cpu 65816\n.org $800\n.assume dp=$2000\n lda [$20ff],d\n", None),
        ("force-d-above-limit", "65816", ".cpu 65816\n.org $800\n lda $10000,d\n", None),
        ("force-d-window-mismatch", "65816", ".cpu 65816\n.org $800\n.assume dp=$2000\n lda $2100,d\n", None),
        ("force-explicit-index", "65816", ".cpu 65816\n.org $800\n lda $123456,x,l\n", None),
        ("force-indirect", "65816", ".cpu 65816\n.org $123400\n.assume dp=$2000\n lda ($20af),d\n lda ($20ff,x),d\n jmp ($123456),k\n jmp ($123456,x),k\n", Some(vec![0xb2, 0xaf, 0xa1, 0xff, 0x6c, 0x56, 0x34, 0x7c, 0x56, 0x34])),
        ("force-long-above-limit", "65816", ".cpu 65816\n.org $800\n lda $1000000,l\n", None),
        ("force-long-forward", "65816", ".cpu 65816\n.org $800\n lda target,l\ntarget .const $45\n", Some(vec![0xaf, 0x45, 0x0, 0x0])),
        ("force-long-invalid-mode", "65816", ".cpu 65816\n.org $800\n ldx $44,l\n", None),
        ("force-overrides", "65816", ".cpu 65816\n.org $123400\n.assume dbr=$12,dp=$2000\n lda $123456,b\n lda $33,b\n lda $33,l\n lda $20ff,d\n lda $80,d\n jmp $123456,k\n jmp $3456,k\n", Some(vec![0xad, 0x56, 0x34, 0xad, 0x33, 0x0, 0xaf, 0x33, 0x0, 0x0, 0xa5, 0xff, 0xa5, 0x80, 0x4c, 0x56, 0x34, 0x4c, 0x56, 0x34])),
        ("force-pbr-invalid-mode", "65816", ".cpu 65816\n.org $800\n lda $1234,k\n", None),
        ("force-pbr-mismatch", "65816", ".cpu 65816\n.org $123400\n jmp $133456,k\n", None),
        ("force-stack-d", "65816", ".cpu 65816\n.org $800\n lda $20,s,d\n", None),
        ("low-dbr-pc-expr", "65816", ".cpu 65816\n.org $800\n.assume dbr=$12\n lda $\n", Some(vec![0xad, 0x0, 0x8])),
        ("low-dbr-symbol", "65816", ".cpu 65816\n.org $800\n.assume dbr=$12\nlo_target .const $20f0\n lda lo_target\n lda $20f0\n lda lo_target,x\n", Some(vec![0xaf, 0xf0, 0x20, 0x0, 0xad, 0xf0, 0x20, 0xbf, 0xf0, 0x20, 0x0])),
        ("low-dbr-symbol-no-long", "65816", ".cpu 65816\n.org $800\n.assume dbr=$12\nlo_target .const $20f0\n ldx lo_target\n", None),
        ("pbr-mismatch", "65816", ".cpu 65816\n.org $123400\n.assume pbr=$ab\n jmp $123456\n", None),
        ("unknown-dbr", "65816", ".cpu 65816\n.org $800\n.assume dbr=$12\n plb\ndp_target .const $20fe\n lda dp_target\n lda $20fe\n lda $123456\n lda $123456,l\n", Some(vec![0xab, 0xaf, 0xfe, 0x20, 0x0, 0xad, 0xfe, 0x20, 0xaf, 0x56, 0x34, 0x12, 0xaf, 0x56, 0x34, 0x12])),
        ("unknown-dbr-forced-b", "65816", ".cpu 65816\n.org $800\n plb\n lda $123456,b\n", None),
        ("unknown-dbr-short-forced-b", "65816", ".cpu 65816\n.org $800\n plb\n lda $3456,b\n", Some(vec![0xab, 0xad, 0x56, 0x34])),
        ("unknown-dp", "65816", ".cpu 65816\n.org $800\n.assume dp=$2000\n tcd\n lda $20f0\n lda $ff\n", Some(vec![0x5b, 0xad, 0xf0, 0x20, 0xa5, 0xff])),
        ("unknown-dp-d", "65816", ".cpu 65816\n.org $800\n.assume dp=$2000\n pld\n lda $20f0,d\n", None),
    ]
    .map(|(name, cpu, source, expected)| Case {
        name: name.into(),
        cpu: cpu.into(),
        files: vec![("entry.asm", source.into())],
        expected,
    });
    run_catalog_cases(&["mos6502"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh 68000 absolute operand proof"]
fn native_m68000_absolute_operand_members_fs_uae() {
    use super::native_source_cases::Case;

    let cases: [(&str, &str, &[u8]); 7] = [
        (
            "parenthesized-long",
            "MOVE.L ($123456).L,D7",
            &[0x2e, 0x39, 0x00, 0x12, 0x34, 0x56],
        ),
        (
            "suffix-long",
            "MOVE.L $123456.L,D7",
            &[0x2e, 0x39, 0x00, 0x12, 0x34, 0x56],
        ),
        (
            "bare-long",
            "MOVE.L $123456,D7",
            &[0x2e, 0x39, 0x00, 0x12, 0x34, 0x56],
        ),
        (
            "immediate-long",
            "MOVE.L #$123456,D7",
            &[0x2e, 0x3c, 0x00, 0x12, 0x34, 0x56],
        ),
        (
            "parenthesized-word",
            "MOVE.W ($1234).W,D6",
            &[0x3c, 0x38, 0x12, 0x34],
        ),
        (
            "forward-target-long",
            "MOVE.L (target).L,D7\ntarget: NOP",
            &[0x2e, 0x39, 0x00, 0x00, 0x10, 0x06, 0x4e, 0x71],
        ),
        (
            "jump-long",
            "JMP ($123456).L",
            &[0x4e, 0xf9, 0x00, 0x12, 0x34, 0x56],
        ),
    ];
    let cases = cases.map(|(name, statement, bytes)| Case {
        name: format!("m68000-absolute-{name}"),
        cpu: "68000".into(),
        files: vec![(
            "entry.asm",
            format!(".module main\n.cpu 68000\n.org $1000\n {statement}\n.endmodule\n"),
        )],
        expected: Some(bytes.to_vec()),
    });
    run_catalog_cases(&["motorola68000"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh 68000 MOVEP proof"]
fn native_m68000_movep_displacements_fs_uae() {
    let cases: &[(&str, &str, Option<&[u8]>)] = &[
        (
            "movep-reg-memory",
            "MOVEP.W D5,4(A1)",
            Some(&[0x0b, 0x89, 0x00, 0x04]),
        ),
        (
            "movep-memory-reg",
            "MOVEP.L 6(A2),D6",
            Some(&[0x0d, 0x4a, 0x00, 0x06]),
        ),
        (
            "movep-negative",
            "MOVEP.W D5,-4(A1)",
            Some(&[0x0b, 0x89, 0xff, 0xfc]),
        ),
        (
            "movep-forward",
            "MOVEP.W D5,disp(A1)\ndisp=4",
            Some(&[0x0b, 0x89, 0x00, 0x04]),
        ),
        ("movep-no-displacement", "MOVEP.W D5,(A1)", None),
        ("movep-byte", "MOVEP.B D5,4(A1)", None),
        (
            "movep-move-control",
            "MOVE.W D5,4(A1)",
            Some(&[0x33, 0x45, 0x00, 0x04]),
        ),
    ];
    run_motorola_catalog_cases("68000", "", cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh 68000 PC-indexed operand proof"]
fn native_m68000_pc_indexed_displacements_fs_uae() {
    let cases: &[(&str, &str, Option<&[u8]>)] = &[
        (
            "pc-index-word-zero",
            "    MOVE.W 0(PC,D2.W),D3",
            Some(&[0x36, 0x3b, 0x20, 0x00]),
        ),
        (
            "pc-index-word-implicit",
            "    MOVE.W (PC,D2),D3",
            Some(&[0x36, 0x3b, 0x20, 0x00]),
        ),
        (
            "pc-index-word-identity",
            "    MOVE.W (PC,D2.W*1),D3",
            Some(&[0x36, 0x3b, 0x20, 0x00]),
        ),
        (
            "pc-index-long-numeric",
            "    MOVE.W 6(PC,D2.L),D3",
            Some(&[0x36, 0x3b, 0x28, 0x06]),
        ),
        (
            "pc-index-word-relative",
            "    MOVE.W dest(PC,D2.W),D3\ndest: NOP",
            Some(&[0x36, 0x3b, 0x20, 0x02, 0x4e, 0x71]),
        ),
        (
            "pc-index-word-other-ea",
            "    MOVE.W 6(A0,D2.W),D3",
            Some(&[0x36, 0x30, 0x20, 0x06]),
        ),
        (
            "pc-index-word-other-mnemonic",
            "    LEA 6(PC,D2.W),A3",
            Some(&[0x47, 0xfb, 0x20, 0x06]),
        ),
        (
            "pc-displacement",
            "    MOVE.W 6(PC),D3",
            Some(&[0x36, 0x3a, 0x00, 0x06]),
        ),
    ];
    run_motorola_catalog_cases("68000", "", cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh native 68080 proof"]
fn native_m68080_immediate_word_range_fs_uae() {
    let cases: &[(&str, &str, Option<&[u8]>)] = &[
        ("above-range", "ADDIW.L #65536,D2", None),
        (
            "addiw-high-bit",
            "ADDIW.L #$8001,D0",
            Some(&[0x06, 0xc0, 0x80, 0x01]),
        ),
        (
            "addiw-low",
            "ADDIW.L #$1020,D0",
            Some(&[0x06, 0xc0, 0x10, 0x20]),
        ),
        (
            "base-addi",
            "ADDI.L #$1020,D0",
            Some(&[0x06, 0x80, 0x00, 0x00, 0x10, 0x20]),
        ),
        ("below-range", "ADDIW.L #-32769,D2", None),
        (
            "cmpiw-displaced",
            "CMPIW.L #$1122,(A0)",
            Some(&[0x4e, 0x10, 0x11, 0x22]),
        ),
        (
            "maximum",
            "ADDIW.L #65535,D2",
            Some(&[0x06, 0xc2, 0xff, 0xff]),
        ),
        (
            "minimum",
            "ADDIW.L #-32768,D2",
            Some(&[0x06, 0xc2, 0x80, 0x00]),
        ),
        (
            "moviw-register",
            "MOVIW.L #$8101,D1",
            Some(&[0x32, 0x3d, 0x81, 0x01]),
        ),
    ];
    run_motorola_catalog_cases("68080", ".apollo on\n", cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh native 68080 proof"]
fn native_m68080_register_projections_fs_uae() {
    let cases: &[(&str, &str, Option<&[u8]>)] = &[
        (
            "vector-control",
            "VAND V0,V1,V2",
            Some(&[0xfe, 0x00, 0x12, 0x08]),
        ),
        (
            "high-vector",
            "VAND (A2)+,V17,V31",
            Some(&[0xfe, 0xda, 0x1f, 0x08]),
        ),
        (
            "banked-data",
            "DATASTM D8,#0,(A0)",
            Some(&[0xfe, 0x10, 0x80, 0x00]),
        ),
        (
            "fp-control",
            "FADD FP0,FP1,FP2",
            Some(&[0xfc, 0x00, 0x12, 0xe8]),
        ),
        (
            "fp-high",
            "FMUL FP8,FP16,FP24",
            Some(&[0xfc, 0xc8, 0x08, 0xeb]),
        ),
        ("retired-packed", "PADD.B D0,D1,D2", None),
        ("retired-bank-load", "LOAD (B2),E8", None),
        ("retired-bank-store", "STORE E15,(B0)", None),
        ("retired-fpu-bank", "FADD.W D0,E1,E2", None),
        ("retired-two-operand-fpu", "FMUL FP0,FP1", None),
        ("retired-mixed-fpu", "FMUL.W E4,FP3,E13", None),
    ];
    run_motorola_catalog_cases("68080", "", cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh 68080 expression path proof"]
fn native_m68080_tex_expression_paths_fs_uae() {
    let cases: &[(&str, &str, Option<&[u8]>)] = &[
        (
            "tex",
            "TEX (A0,A2,A1*D3),D4",
            Some(&[0xfe, 0x30, 0x34, 0x3e, 0x10, 0x02]),
        ),
        (
            "rex",
            "REX D4,(A0,A2,A1*D3)",
            Some(&[0xfe, 0x30, 0x34, 0x3f, 0x10, 0x02]),
        ),
        (
            "tex-rex-coordinates",
            "TEX (A0,A1,A3*D4),D5\n REX D5,(A0,A1,A3*D4)",
            Some(&[
                0xfe, 0x30, 0x45, 0x3e, 0x30, 0x01, 0xfe, 0x30, 0x45, 0x3f, 0x30, 0x01,
            ]),
        ),
        (
            "apollo-off-texture-banks",
            ".apollo off\n TEX (A2,A11,A12*D5),D1\n REX D17,(A2,A3,A4*D5)",
            Some(&[
                0xfe, 0x32, 0x51, 0x3e, 0xc0, 0x0b, 0xfe, 0x72, 0x51, 0x3f, 0x40, 0x03,
            ]),
        ),
        (
            "apollo-off-retired-tex",
            ".apollo off\n TEX8.512 (A0,(A1,A2)),D0",
            None,
        ),
        ("retired-tex8", "TEX8.512 (A0,(A1,A2)),D0", None),
        ("retired-tex16", "TEX16.256 (A0,(A1,A2)),D1", None),
        ("retired-tex24", "TEX24.64 (A0,(A1,A2))*D0,D2", None),
        ("retired-texb", "TEX.B (A0,A1*D3,A2),D4", None),
        ("retired-mov3q", "MOV3Q #7,D3", None),
        (
            "tex-field-upper-base",
            "TEX (A14,A5,A3*D4),D6",
            Some(&[0xff, 0x36, 0x46, 0x3e, 0x30, 0x05]),
        ),
        (
            "tex-field-aliases",
            "tex (b6,a5,a3*d4),d6\n rex e14,(a6,a5,a3*d4)",
            Some(&[
                0xff, 0x36, 0x46, 0x3e, 0x30, 0x05, 0xfe, 0x76, 0x46, 0x3f, 0x30, 0x05,
            ]),
        ),
        (
            "tex-field-limit",
            "REX E23,(B7,B7,B7*D7)",
            Some(&[0xff, 0x77, 0x7f, 0x3f, 0xf0, 0x0f]),
        ),
        (
            "tex-independent-coordinates",
            "TEX (A0,A9,A3*D4),D17\n REX D17,(A0,A1,A11*D4)\n TEX (A0,SP,B3*D4),D5",
            Some(&[
                0xfe, 0x70, 0x41, 0x3e, 0x30, 0x09, 0xfe, 0x70, 0x41, 0x3f, 0xb0, 0x01, 0xfe, 0x30,
                0x45, 0x3e, 0xb0, 0x07,
            ]),
        ),
        ("tex-field-base", "TEX (A16,A5,A3*D4),D6", None),
        ("tex-field-x", "TEX (A14,A16,A3*D4),D6", None),
        ("tex-field-y", "REX D22,(A6,A5,A16*D4)", None),
        ("tex-field-b-y", "REX D22,(A6,A5,B8*D4)", None),
        ("tex-width-8", "TEX (A0,A1,A3*D8),D17", None),
        ("rex-width-13", "REX D17,(A0,A1,A3*D13)", None),
        ("tex-width-21", ".apollo off\n TEX (A2,A3,A4*D21),D1", None),
        ("rex-width-29", "REX D5,(A0,A1,A3*D29)", None),
        ("rex-width-e0", "REX D5,(A0,A1,A3*E0)", None),
        ("tex-field-stride", "TEX (A14,A5,A3*D32),D6", None),
        ("tex-field-e-stride", "REX D22,(A6,A5,A3*E24)", None),
        ("tex-field-nondata", "TEX (A14,A5,A3*A4),D6", None),
    ];
    run_motorola_catalog_cases("68080", ".apollo on\n", cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh 68080 immediate triple proof"]
fn native_m68080_immediate_triples_fs_uae() {
    let cases: &[(&str, &str, Option<&[u8]>)] = &[
        ("storem3", "STOREM3 D0,#3,(A0)", None),
        ("storem3-banked", "STOREM3 E16,#0,(B7)", None),
        (
            "perm-banked-source",
            "PERM #$0abc,E0,D1",
            Some(&[0x71, 0x04, 0x4c, 0xc0, 0x1a, 0xbc]),
        ),
        (
            "perm-banked-destination",
            "PERM #$0abc,D0,E1",
            Some(&[0x71, 0x01, 0x4c, 0xc0, 0x1a, 0xbc]),
        ),
        (
            "perm-unbanked",
            "PERM #$0abc,D0,D1",
            Some(&[0x4c, 0xc0, 0x1a, 0xbc]),
        ),
        ("reject-storem3-range", "STOREM3 D0,#4,(A0)", None),
        ("reject-storem3-no-hash", "STOREM3 D0,3,(A0)", None),
        ("reject-perm-range", "PERM #$1000,D0,D1", None),
        ("reject-perm-no-hash", "PERM $abc,D0,E1", None),
    ];
    run_motorola_catalog_cases("68080", ".apollo on\n", cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and a fresh Intel-family byte-load proof"]
fn native_z80_byte_loads_and_dialect_jumps_fs_uae() {
    let cases: &[(&str, &str, Option<&[u8]>)] = &[
        ("register", "LD A,B", Some(&[0x78])),
        ("read-memory", "LD A,M", Some(&[0x7e])),
        ("write-memory", "LD M,A", Some(&[0x77])),
        ("register-truncate", "LD D,$100", Some(&[0x16, 0])),
        ("memory-truncate", "LD M,-1", Some(&[0x36, 0xff])),
        ("memory-to-memory", "LD M,M", None),
        ("zilog-jump", "JP $1000", Some(&[0xc3, 0, 0x10])),
    ];
    run_catalog_instruction_cases("z80", "intel8080", "", cases);
    run_catalog_instruction_cases(
        "8085",
        "intel8080",
        "",
        &[("intel-jump", "JP $1000", Some(&[0xf2, 0, 0x10]))],
    );
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Z80 jump and relative-branch proof"]
fn native_z80_branch_catalog_fs_uae() {
    let mut cases = catalog_instruction_cases(
        "z80",
        "",
        &[
            (
                "absolute-jp-conditions",
                "JP NZ,$1234\n JP Z,$1234\n JP NC,$1234\n JP C,$1234\n JP PO,$1234\n JP PE,$1234\n JP P,$1234\n JP M,$1234",
                Some(&[
                    0xc2, 0x34, 0x12, 0xca, 0x34, 0x12, 0xd2, 0x34, 0x12, 0xda, 0x34, 0x12,
                    0xe2, 0x34, 0x12, 0xea, 0x34, 0x12, 0xf2, 0x34, 0x12, 0xfa, 0x34, 0x12,
                ]),
            ),
            (
                "absolute-forward-label",
                "JP NZ,target\n NOP\ntarget: JP $1234",
                Some(&[0xc2, 0x04, 0x10, 0x00, 0xc3, 0x34, 0x12]),
            ),
            (
                "condition-spelling-as-value",
                "JP nz+0\n JR NZ,nz+0\nnz: NOP",
                Some(&[0xc3, 0x05, 0x10, 0x20, 0x00, 0x00]),
            ),
            (
                "relative-labels-and-pc",
                "\nstart: JR forward\n NOP\nforward: JR Z,start\n JR NZ,$\n JR C,$\n JR NC,$\n DJNZ start",
                Some(&[
                    0x18, 0x01, 0x00, 0x28, 0xfb, 0x20, 0xfe, 0x38, 0xfe, 0x30, 0xfe, 0x10,
                    0xf3,
                ]),
            ),
            (
                "djnz-forward-label",
                "DJNZ target\n NOP\ntarget: NOP",
                Some(&[0x10, 0x01, 0x00, 0x00]),
            ),
            ("relative-positive-bound", "JR $1081", Some(&[0x18, 0x7f])),
            ("relative-negative-bound", "JR NC,$0f82", Some(&[0x30, 0x80])),
            ("djnz-negative-bound", "DJNZ $0f82", Some(&[0x10, 0x80])),
            ("reject-relative-positive-overflow", "JR far\n .res 128\nfar: NOP", None),
            ("reject-relative-negative-overflow", "\nback: NOP\n .res 127\n JR Z,back", None),
            ("reject-djnz-positive-overflow", "DJNZ far\n .res 128\nfar: NOP", None),
            ("reject-relative-condition", "JR P,$1000", None),
            ("reject-absolute-condition", "JP B,$1000", None),
            ("reject-missing-target", "JR missing", None),
            (
                "indexed-jump-and-bare-aliases",
                "JP (IX)\n JP (IY)\n JP IX\n JP IY",
                Some(&[0xdd, 0xe9, 0xfd, 0xe9, 0xdd, 0xe9, 0xfd, 0xe9]),
            ),
            ("reject-index-displacement", "JP (IX+1)", None),
        ],
    );
    cases.extend(catalog_instruction_cases(
        "8085",
        "",
        &[
            (
                "existing-intel-word-jumps",
                "JP $1234\n JNZ target\n JMP $5678\ntarget: NOP",
                Some(&[0xf2, 0x34, 0x12, 0xc2, 0x09, 0x10, 0xc3, 0x78, 0x56, 0x00]),
            ),
            ("reject-zilog-absolute-condition", "JP NZ,$1234", None),
            ("reject-zilog-relative", "JR $1000", None),
            ("reject-zilog-djnz", "DJNZ $1000", None),
            ("reject-zilog-indexed-jump", "JP (IX)", None),
        ],
    ));
    run_catalog_cases(&["intel8080"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh mapped Z80 control proof"]
fn native_z80_mapped_control_catalog_fs_uae() {
    let mut cases = catalog_instruction_cases(
        "z80",
        "",
        &[
            ("hl-jump", "JP (HL)\n JP HL", Some(&[0xe9, 0xe9])),
            (
                "index-zero-displacements",
                "JP (IX+0)\n JP (IY-0)",
                Some(&[0xdd, 0xe9, 0xfd, 0xe9]),
            ),
            (
                "index-symbolic-zero",
                "JP (IY+value)\nvalue .const 0",
                Some(&[0xfd, 0xe9]),
            ),
            (
                "conditional-calls",
                "CALL NZ,$1234\n CALL C,$1234\n CALL PE,$1234\n CALL $1234",
                Some(&[
                    0xc4, 0x34, 0x12, 0xdc, 0x34, 0x12, 0xec, 0x34, 0x12, 0xcd, 0x34, 0x12,
                ]),
            ),
            (
                "conditional-returns",
                "RET Z\n RET M\n RET C",
                Some(&[0xc8, 0xf8, 0xd8]),
            ),
            (
                "mapped-exchanges",
                "EX (SP),HL\n EX HL,(SP)\n EX DE,HL\n EX HL,DE",
                Some(&[0xe3, 0xe3, 0xeb, 0xeb]),
            ),
            ("reject-nonzero-index-jump", "JP (IX+1)", None),
            ("reject-unknown-return-condition", "RET Q", None),
            ("reject-unwrapped-sp-exchange", "EX SP,HL", None),
        ],
    );
    cases.extend(catalog_instruction_cases(
        "8085",
        "",
        &[
            (
                "canonical-control",
                "PCHL\n CNZ $1234\n RZ\n XCHG\n XTHL",
                Some(&[0xe9, 0xc4, 0x34, 0x12, 0xc8, 0xeb, 0xe3]),
            ),
            ("reject-hl-jump", "JP (HL)", None),
            ("reject-index-jump", "JP (IX+0)", None),
            ("reject-zilog-call", "CALL NZ,$1234", None),
            ("reject-zilog-return", "RET Z", None),
            ("reject-zilog-exchange", "EX DE,HL", None),
        ],
    ));
    run_catalog_cases(&["intel8080"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Zilog INC/DEC proof"]
fn native_z80_inc_dec_catalog_fs_uae() {
    let mut cases = catalog_instruction_cases(
        "z80",
        "",
        &[
            ("inc-a", "INC A", Some(&[0x3c])),
            ("dec-b", "DEC B", Some(&[0x05])),
            (
                "byte-registers",
                "INC B\n INC C\n INC D\n INC E\n INC H\n INC L\n DEC A\n DEC C\n DEC D\n DEC E\n DEC H\n DEC L",
                Some(&[0x04, 0x0c, 0x14, 0x1c, 0x24, 0x2c, 0x3d, 0x0d, 0x15, 0x1d, 0x25, 0x2d]),
            ),
            (
                "hl-memory",
                "INC (HL)\n DEC (HL)\n INC M\n DEC M",
                Some(&[0x34, 0x35, 0x34, 0x35]),
            ),
            (
                "register-pairs",
                "INC BC\n INC DE\n INC HL\n INC SP\n DEC BC\n DEC DE\n DEC HL\n DEC SP",
                Some(&[0x03, 0x13, 0x23, 0x33, 0x0b, 0x1b, 0x2b, 0x3b]),
            ),
            ("reject-immediate", "INC 1", None),
            ("reject-too-many-operands", "DEC A,B", None),
            ("reject-wrong-indirect", "INC (BC)", None),
            ("reject-flags-pair", "DEC AF", None),
            ("nop-control", "NOP", Some(&[0x00])),
        ],
    );
    cases.extend(catalog_instruction_cases(
        "8085",
        "",
        &[
            ("intel-rejects-inc", "INC A", None),
            ("intel-rejects-dec", "DEC B", None),
            ("intel-nop-control", "NOP", Some(&[0x00])),
        ],
    ));
    run_catalog_cases(&["intel8080"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Z80 exact register proof"]
fn native_z80_exact_register_arithmetic_catalog_fs_uae() {
    let mut cases = catalog_instruction_cases(
        "z80",
        "",
        &[
            (
                "index-inc-dec",
                "INC IX\n DEC IX\n INC IY\n DEC IY",
                Some(&[0xdd, 0x23, 0xdd, 0x2b, 0xfd, 0x23, 0xfd, 0x2b]),
            ),
            (
                "ix-add-pairs",
                "ADD IX,BC\n ADD IX,DE\n ADD IX,IX\n ADD IX,SP",
                Some(&[0xdd, 0x09, 0xdd, 0x19, 0xdd, 0x29, 0xdd, 0x39]),
            ),
            (
                "iy-add-pairs",
                "ADD IY,BC\n ADD IY,DE\n ADD IY,IY\n ADD IY,SP",
                Some(&[0xfd, 0x09, 0xfd, 0x19, 0xfd, 0x29, 0xfd, 0x39]),
            ),
            (
                "hl-adc-pairs",
                "ADC HL,BC\n ADC HL,DE\n ADC HL,HL\n ADC HL,SP",
                Some(&[0xed, 0x4a, 0xed, 0x5a, 0xed, 0x6a, 0xed, 0x7a]),
            ),
            (
                "hl-sbc-pairs",
                "SBC HL,BC\n SBC HL,DE\n SBC HL,HL\n SBC HL,SP",
                Some(&[0xed, 0x42, 0xed, 0x52, 0xed, 0x62, 0xed, 0x72]),
            ),
            (
                "existing-eight-bit-and-stack",
                "INC B\n ADD A,B\n ADC A,5\n PUSH IX\n POP IY",
                Some(&[0x04, 0x80, 0xce, 5, 0xdd, 0xe5, 0xfd, 0xe1]),
            ),
            ("reject-mixed-index-pair", "ADD IX,IY", None),
            ("reject-wrong-index-add-pair", "ADD IY,HL", None),
            ("reject-index-inc-register-pair", "INC IX,IY", None),
            ("reject-hl-adc-index-pair", "ADC HL,IX", None),
            ("reject-hl-sbc-index-pair", "SBC HL,IY", None),
        ],
    );
    cases.extend(catalog_instruction_cases(
        "8085",
        "",
        &[
            (
                "existing-intel-add",
                "ADD B\n ACI 5",
                Some(&[0x80, 0xce, 5]),
            ),
            ("reject-index-inc", "INC IX", None),
            ("reject-index-add", "ADD IX,BC", None),
            ("reject-hl-adc", "ADC HL,BC", None),
            ("reject-hl-sbc", "SBC HL,BC", None),
        ],
    ));
    run_catalog_cases(&["intel8080"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Z80 index stack proof"]
fn native_z80_index_stack_catalog_fs_uae() {
    let mut cases = catalog_instruction_cases(
        "z80",
        "",
        &[
            ("push-ix", "PUSH IX", Some(&[0xdd, 0xe5])),
            ("push-iy", "PUSH IY", Some(&[0xfd, 0xe5])),
            ("pop-ix", "POP IX", Some(&[0xdd, 0xe1])),
            ("pop-iy", "POP IY", Some(&[0xfd, 0xe1])),
            ("push-too-many-operands", "PUSH IX,IY", None),
        ],
    );
    cases.extend(catalog_instruction_cases(
        "8085",
        "",
        &[("intel-rejects-index-push", "PUSH IX", None)],
    ));
    run_catalog_cases(&["intel8080"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Z80 word and wrapped load proof"]
fn native_z80_word_and_wrapped_loads_fs_uae() {
    let cases: &[(&str, &str, Option<&[u8]>)] = &[
        ("bc", "LD BC,$1234", Some(&[0x01, 0x34, 0x12])),
        ("de", "LD DE,$1234", Some(&[0x11, 0x34, 0x12])),
        ("hl", "LD HL,$1234", Some(&[0x21, 0x34, 0x12])),
        ("sp", "LD SP,$1234", Some(&[0x31, 0x34, 0x12])),
        ("byte-h", "LD H,$34", Some(&[0x26, 0x34])),
        ("wrapped-source", "LD A,(HL)", Some(&[0x7e])),
        ("wrapped-destination", "LD (HL),A", Some(&[0x77])),
        ("wrapped-immediate", "LD (HL),-1", Some(&[0x36, 0xff])),
        ("wrapped-memory-to-memory", "LD (HL),(HL)", None),
    ];
    run_catalog_instruction_cases("z80", "intel8080", "", cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Z80 zero-displacement proof"]
fn native_z80_zero_index_loads_fs_uae() {
    let cases: &[(&str, &str, Option<&[u8]>)] = &[
        ("ix-load", "LD A,(IX)", Some(&[0xdd, 0x7e, 0])),
        ("iy-load", "LD B,(IY)", Some(&[0xfd, 0x46, 0])),
        ("ix-store", "LD (IX),C", Some(&[0xdd, 0x71, 0])),
        ("iy-store", "LD (IY),D", Some(&[0xfd, 0x72, 0])),
        ("ix-immediate", "LD (IX),$42", Some(&[0xdd, 0x36, 0, 0x42])),
        ("iy-immediate", "LD (IY),-1", Some(&[0xfd, 0x36, 0, 0xff])),
        ("two-memory-operands", "LD (IX),M", None),
    ];
    run_catalog_instruction_cases("z80", "intel8080", "", cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Motorola 680x catalog proof"]
fn native_m680x_inherent_immediate_controls_fs_uae() {
    use super::native_source_cases::Case;

    let source_cases: &[(&str, &str, &str, Option<&[u8]>)] = &[
        ("extensions", "hd6309", ".cpu hd6309\n.org $1000\n    SEXW\n    CLRD\n    CLRW\n    CLRE\n    CLRF\n    LDA #$11\n    RTS\n", Some(&[0x14, 0x10, 0x4f, 0x10, 0x5f, 0x11, 0x4f, 0x11, 0x5f, 0x86, 0x11, 0x39])),
        ("family_implied", "m6809", ".cpu m6809\n.org $1000\n    NOP\n    ABX\n    RTS\n", Some(&[0x12, 0x3a, 0x39])),
        ("immediate_limits", "m6809", ".cpu m6809\n.org $1000\n    LDA #0\n    LDB #$ff\n    LDD #$0102\n    LDX #$ffff\n    LDU #0\n    LDY #$1234\n    RTS\n", Some(&[0x86, 0x00, 0xc6, 0xff, 0xcc, 0x01, 0x02, 0x8e, 0xff, 0xff, 0xce, 0x00, 0x00, 0x10, 0x8e, 0x12, 0x34, 0x39])),
        ("immediate_symbols", "m6809", ".cpu m6809\n.org $1000\n    LDA #byteval\n    LDD #wordval\n    RTS\nbyteval = $a5\nwordval = $a55a\n", Some(&[0x86, 0xa5, 0xcc, 0xa5, 0x5a, 0x39])),
        ("reject_byte_overflow", "m6809", ".cpu m6809\n.org $1000\n    LDA #$100\n", None),
        ("reject_cpu_extension", "m6809", ".cpu m6809\n.org $1000\n    SEXW\n", None),
        ("reject_immediate_negative", "m6809", ".cpu m6809\n.org $1000\n    LDA #-1\n", None),
        ("reject_word_overflow", "m6809", ".cpu m6809\n.org $1000\n    LDD #$10000\n", None),
    ];
    let cases: Vec<_> = source_cases
        .iter()
        .map(|&(name, cpu, source, expected)| Case {
            name: name.into(),
            cpu: cpu.into(),
            files: vec![("entry.asm", source.into())],
            expected: expected.map(<[u8]>::to_vec),
        })
        .collect();
    run_catalog_cases(&["motorola6800"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Motorola 680x catalog proof"]
fn native_m680x_branch_controls_fs_uae() {
    use super::native_source_cases::Case;

    let source_cases: &[(&str, &str, &str, Option<&[u8]>)] = &[
        ("nearby_labels", "m6809", ".cpu m6809\n.org $1000\nstart:\n    BCC near\n    BRN done\nnear:\n    BNE start\n    LBRA done\ndone:\n    LBSR near\n    RTS\n", Some(&[0x24, 0x02, 0x21, 0x05, 0x26, 0xfa, 0x16, 0x00, 0x00, 0x17, 0xff, 0xf8, 0x39])),
        ("short_bounds", "m6809", ".cpu m6809\n.org $8000\n    BRA $8081\n    BRN $7f84\n", Some(&[0x20, 0x7f, 0x21, 0x80])),
        ("long_bounds", "m6809", ".cpu m6809\n.org $7ffd\n    LBRA $ffff\n    LBSR $0003\n", Some(&[0x16, 0x7f, 0xff, 0x17, 0x80, 0x00])),
        ("numeric_expression", "m6809", ".cpu m6809\n.org $1000\n    BRA $1000+6\n    LBRA $1000+1\n", Some(&[0x20, 0x04, 0x16, 0xff, 0xfc])),
        ("hd6309_inheritance", "hd6309", ".cpu hd6309\n.org $1000\nstart:\n    SEXW\n    BHS after\n    BLO start\nafter:\n    LBRA start\n    RTS\n", Some(&[0x14, 0x24, 0x02, 0x25, 0xfb, 0x16, 0xff, 0xf8, 0x39])),
        ("reject_short_positive", "m6809", ".cpu m6809\n.org $1000\n    BRA $1082\n", None),
        ("reject_short_negative", "m6809", ".cpu m6809\n.org $1000\n    BRN $0f81\n", None),
        ("reject_long_positive", "m6809", ".cpu m6809\n.org $7ffd\n    LBRA $10000\n", None),
        ("reject_long_negative", "m6809", ".cpu m6809\n.org $7ffe\n    LBSR $0000\n", None),
    ];
    let cases: Vec<_> = source_cases
        .iter()
        .map(|&(name, cpu, source, expected)| Case {
            name: name.into(),
            cpu: cpu.into(),
            files: vec![("entry.asm", source.into())],
            expected: expected.map(<[u8]>::to_vec),
        })
        .collect();
    run_catalog_cases(&["motorola6800"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Motorola 680x catalog proof"]
fn native_m680x_register_pair_controls_fs_uae() {
    use super::native_source_cases::Case;

    let source_cases: &[(&str, &str, &str, Option<&[u8]>)] = &[
        ("base_6809", "m6809", ".cpu m6809\n.org $1000\n    TFR a,b\n    EXG X,Y\n    TFR D,PC\n    TFR CC,DP\n", Some(&[0x1f, 0x89, 0x1e, 0x12, 0x1f, 0x05, 0x1f, 0xab])),
        ("base_6309", "hd6309", ".cpu hd6309\n.org $1000\n    SEXW\n    TFR a,b\n    EXG X,Y\n    TFR D,PC\n    TFR CC,DP\n", Some(&[0x14, 0x1f, 0x89, 0x1e, 0x12, 0x1f, 0x05, 0x1f, 0xab])),
        ("extended_6309", "hd6309", ".cpu hd6309\n.org $1000\n    TFR E,F\n    EXG W,V\n    TFR MD,A\n    EXG W,D\n", Some(&[0x1f, 0x67, 0x1e, 0x67, 0x1f, 0xb8, 0x1e, 0x60])),
        ("extended_on_6809", "m6809", ".cpu m6809\n.org $1000\n    TFR E,F\n    EXG W,V\n    TFR MD,A\n    EXG W,D\n", Some(&[0x1f, 0x67, 0x1e, 0x67, 0x1f, 0xb8, 0x1e, 0x60])),
        ("mixed_6809", "m6809", ".cpu m6809\n.org $1000\n    TFR A,X\n", None),
        ("mixed_6309", "hd6309", ".cpu hd6309\n.org $1000\n    EXG Y,B\n", None),
        ("same_code_mixed_6809", "m6809", ".cpu m6809\n.org $1000\n    EXG V,F\n", None),
        ("same_code_mixed_6309", "hd6309", ".cpu hd6309\n.org $1000\n    TFR E,W\n", None),
        ("unknown_register", "hd6309", ".cpu hd6309\n.org $1000\n    TFR Q,D\n", None),
    ];
    let cases: Vec<_> = source_cases
        .iter()
        .map(|&(name, cpu, source, expected)| Case {
            name: name.into(),
            cpu: cpu.into(),
            files: vec![("entry.asm", source.into())],
            expected: expected.map(<[u8]>::to_vec),
        })
        .collect();
    run_catalog_cases(&["motorola6800"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Z80 signed displacement proof"]
fn native_z80_signed_index_displacements_fs_uae() {
    let cases: &[(&str, &str, Option<&[u8]>)] = &[
        (
            "read-positive-boundary",
            "LD A,(IX+127)",
            Some(&[0xdd, 0x7e, 0x7f]),
        ),
        (
            "write-negative-boundary",
            "LD (IY-128),A",
            Some(&[0xfd, 0x77, 0x80]),
        ),
        (
            "distinct-immediate-ordinal",
            "LD (IX+1),$42",
            Some(&[0xdd, 0x36, 1, 0x42]),
        ),
        (
            "record-local-ordinals",
            "LD A,(IX+1)\n    LD (IY-2),B\n    LD (IX+3),$42\n    LD A,7",
            Some(&[
                0xdd, 0x7e, 1, 0xfd, 0x70, 0xfe, 0xdd, 0x36, 3, 0x42, 0x3e, 7,
            ]),
        ),
        ("invalid-positive", "LD A,(IX+128)", None),
        ("invalid-negative", "LD (IY-129),A", None),
    ];
    run_catalog_instruction_cases("z80", "intel8080", "", cases);
}

#[test]
#[ignore = "requires FS-UAE and fresh 68080 register BANK assembly proof"]
fn native_m68080_banked_eor_fs_uae() {
    let cases = catalog_instruction_cases(
        "68080",
        "",
        &[
            (
                "eor-widths",
                "EOR.B D23,D24\n EOR.W D31,D0\n EOR.L D7,D8",
                Some(&[
                    0x71, 0x0b, 0xbf, 0, 0x71, 0x0c, 0xbf, 0x40, 0x71, 1, 0xbf, 0x80,
                ]),
            ),
            (
                "eor-directions",
                "EOR.L D15,D16\n EOR.L D16,D15\n EOR.L D7,D0",
                Some(&[0x71, 6, 0xbf, 0x80, 0x71, 9, 0xb1, 0x87, 0xbf, 0x80]),
            ),
            ("eor-address", "EOR.L D9,A0", None),
            ("eor-three", "EOR.L D15,D16,D17", None),
        ],
    );
    let (root, image) = super::native_source_cases::guest_image_for(&["68080"]);
    super::native_source_cases::run_source_language_batch(&root, &image, &cases, cases.len());
}

#[test]
#[ignore = "requires FS-UAE and fresh 68080 memory BANK assembly proof"]
fn native_m68080_banked_memory_add_cmp_fs_uae() {
    let cases = catalog_instruction_cases(
        "68080",
        "",
        &[
            (
                "memory-long",
                "ADD.L (A0),D15\n CMP.L (A0),D15\n ADD.L D15,(A0)",
                Some(&[
                    0x71, 1, 0xde, 0x90, 0x71, 1, 0xbe, 0x90, 0x71, 4, 0xdf, 0x90,
                ]),
            ),
            (
                "memory-byte",
                "ADD.B (A2)+,D16\n CMP.B (A2)+,D16\n ADD.B D16,(A2)+",
                Some(&[
                    0x71, 2, 0xd0, 0x1a, 0x71, 2, 0xb0, 0x1a, 0x71, 8, 0xd1, 0x1a,
                ]),
            ),
            (
                "memory-word",
                "ADD.W -(A5),D27\n CMP.W -(A5),D27\n ADD.W D27,-(A5)",
                Some(&[
                    0x71, 3, 0xd6, 0x65, 0x71, 3, 0xb6, 0x65, 0x71, 0x0c, 0xd7, 0x65,
                ]),
            ),
            (
                "memory-low",
                "ADD.L (A0),D7\n CMP.L (A0),D7\n ADD.L D7,(A0)",
                Some(&[0xde, 0x90, 0xbe, 0x90, 0xdf, 0x90]),
            ),
            ("memory-cmp-write", "CMP.L D15,(A0)", None),
            ("memory-upper-base", "ADD.L D15,(A8)", None),
            ("memory-register-range", "ADD.W (A0),D32", None),
        ],
    );
    let (root, image) = super::native_source_cases::guest_image_for(&["68080"]);
    super::native_source_cases::run_source_language_batch(&root, &image, &cases, cases.len());
}

#[test]
#[ignore = "requires FS-UAE and fresh 68080 counter assembly proof"]
fn native_m68080_counter_widths_fs_uae() {
    let cases = catalog_instruction_cases(
        "68080",
        ".fpu 68080\n",
        &[
            (
                "dbcc-width",
                "DBNE D0,next\nnext: DBNE.L D0,last\nlast: NOP",
                Some(&[0x56, 0xc8, 0, 2, 0x56, 0xc8, 0, 3, 0x4e, 0x71]),
            ),
            (
                "dbcc-bank",
                "first: DBF.W D15,next\nnext: NOP\n DBNE.L D31,first",
                Some(&[
                    0x71, 5, 0x51, 0xcf, 0, 2, 0x4e, 0x71, 0x71, 15, 0x56, 0xcf, 0xff, 0xf5,
                ]),
            ),
            (
                "fdbcc-width",
                "FDBEQ.W D0,next\nnext: FDBNE.L D7,last\nlast: NOP",
                Some(&[0xf2, 0x48, 0, 1, 0, 2, 0xf2, 0x4f, 0, 14, 0, 3, 0x4e, 0x71]),
            ),
            ("dbcc-odd", "DBRA D0,$1007", None),
            ("dbcc-bank-odd", "DBNE.L D31,$1009", None),
            ("fdbcc-odd", "FDBNE D0,$1009", None),
        ],
    );
    let (root, image) = super::native_source_cases::guest_image_for(&["68080"]);
    super::native_source_cases::run_source_language_batch(&root, &image, &cases, cases.len());
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh current MAC native assembly proof"]
fn native_m68080_current_mac_directions_fs_uae() {
    let cases: &[(&str, &str, Option<&[u8]>)] = &[
        ("acc-read", "MOVEC ACC0,D0", Some(&[0x4e, 0x7a, 8, 0x1c])),
        (
            "acc-write",
            "MOVEC D1,ACC1",
            Some(&[0x4e, 0x7b, 0x18, 0x1d]),
        ),
        ("pair", "MULS.L D17,D26:D19", Some(&[0x4c, 1, 0x3e, 0x9a])),
        ("plain", "MAAC D1,D2,ACC0", Some(&[0x4c, 1, 0x20, 0x20])),
        (
            "acc-visible-msac",
            "MSAC D0,D1<<,ACC0\n MSAC D2,D1<<,ACC1\n MSAC D5,D1<<,ACC0\n MSAC D6,D1<<,ACC1",
            Some(&[
                0x4c, 0x00, 0x1c, 0x24, 0x4c, 0x02, 0x1c, 0x35, 0x4c, 0x05, 0x1c, 0x24, 0x4c, 0x06,
                0x1c, 0x35,
            ]),
        ),
        (
            "mac-index-and-displacement",
            "MAAC.L 6(A0,D2.L*4),D17,ACC0\n MAAC.L 6(A8),D17,ACC0",
            Some(&[
                0x4c, 0x30, 0x10, 0xa0, 0x2c, 0x06, 0x4c, 0x28, 0x11, 0xa0, 0, 6,
            ]),
        ),
        (
            "immediate",
            "MAAC.L #$12345678,D2,ACC0",
            Some(&[0x4c, 0x3c, 0x20, 0x20, 0x12, 0x34, 0x56, 0x78]),
        ),
        ("left", "MAAC D1,D2<<,ACC0", Some(&[0x4c, 1, 0x20, 0x24])),
        (
            "right-banked",
            "MSAC.L D31,D16>>,ACC1",
            Some(&[0x4c, 7, 0x0f, 0xbd]),
        ),
        (
            "dual-left",
            "MAAAC D8,D9<<,ACC0,ACC1",
            Some(&[0x4c, 0, 0x11, 0x74]),
        ),
        (
            "dual-memory",
            "MASAC.L (A3)+,D17>>,ACC1,ACC0",
            Some(&[0x4c, 0x1b, 0x14, 0xad]),
        ),
        (
            "dual-plain",
            "MSSAC D3,D4,ACC1,ACC1",
            Some(&[0x4c, 3, 0x4c, 0x31]),
        ),
        ("invalid-shift", "MAAC D0,D1<<>>,ACC0", None),
        ("invalid-targets", "MASAC D0,D1>>,ACC0,ACC0", None),
        ("invalid-class", "MAAC D0,A1>>,ACC0", None),
    ];
    run_motorola_catalog_cases("68080", "", cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh scaled 68080 EA proof"]
fn native_m68080_current_scaled_eas_fs_uae() {
    let cases: &[(&str, &str, Option<&[u8]>)] = &[
        (
            "fixed-vmove-addresses",
            "VMOVE8 16(A10),V17\n VMOVE16 $1234.L,V17\n VMOVE16 16(A2),(A9)+",
            Some(&[
                0x0e, 0xea, 0x45, 0x81, 0, 16, 0x0e, 0xf9, 0x54, 0x81, 0, 0, 0x12, 0x34, 0x0e,
                0xea, 0x54, 0x59, 0, 16,
            ]),
        ),
        (
            "scaled-lea-then-vmove",
            "LEA 0(A0,D3.W*4),A2\n VMOVE16 (A2),(A1)",
            Some(&[0x45, 0xf0, 0x34, 0, 0x0e, 0xd2, 0x54, 0x11]),
        ),
        ("vmove-indexed", "VMOVE16 (A0,D3.W*4),(A1)", None),
        ("vmove-absolute-short", "VMOVE16 $1234.W,V17", None),
        ("vmove-full", "VMOVE16 6.L(A0,D1.W*4),V31", None),
        ("vmove-pc", "VMOVE16 4(PC),V1", None),
        ("vmove-pc-indexed", "VMOVE16 (PC,D1.W),V1", None),
        ("vmove8-indexed", "VMOVE8 (A0,D1.W*4),V1", None),
        ("vmove-masked-indexed", "VMOVE16.WM 4(A0,D1.W*4),V1", None),
        ("vmove-destination", "VMOVE16 V1,4(A0)", None),
        (
            "base",
            "VMOVE16C (A0),V31,D16",
            Some(&[4, 0xd0, 0x0c, 0xc7]),
        ),
        (
            "displaced",
            "VMOVE16C 6(A0),V31,D16",
            Some(&[4, 0xe8, 0x0c, 0xc7, 0, 6]),
        ),
        (
            "no-displacement",
            "VMOVE16C (A0,D1.W),V31,D16",
            Some(&[4, 0xf0, 0x0c, 0xc7, 0x10, 0]),
        ),
        (
            "tuple",
            "VMOVE16C (6,A0,D1.W*4),V31,D16",
            Some(&[4, 0xf0, 0x0c, 0xc7, 0x14, 6]),
        ),
        // Count uses W2[15:12] for bits 3..0 and W2[11] for bit 4.
        (
            "unscaled",
            "VMOVE16C 6(A0,D1.W),V31,D16",
            Some(&[0x04, 0xf0, 0x0c, 0xc7, 0x10, 6]),
        ),
        (
            "scaled",
            "VMOVE16C 6(A0,D1.W*4),V31,D16",
            Some(&[0x04, 0xf0, 0x0c, 0xc7, 0x14, 6]),
        ),
        (
            "scaled-low-count",
            "VMOVE16C 6(A0,D1.W*4),V31,D8",
            Some(&[0x04, 0xf0, 0x84, 0xc7, 0x14, 6]),
        ),
        (
            "vector-memory",
            "VAND 4(A2,D1.W*2),V1,V2",
            Some(&[0xfe, 0x32, 0x12, 8, 0x12, 4]),
        ),
        (
            "fpu-source",
            "FADD.L 6(A3,D2.L*4),FP4,FP5",
            Some(&[0xfc, 0x33, 0x45, 8, 0x2c, 6]),
        ),
        (
            "fpu-destination",
            "FSTORE.S FP15,4(A2,A1.L*8)",
            Some(&[0xfc, 0x32, 0xf0, 0x22, 0x9e, 4]),
        ),
        (
            "pc-forward",
            "FLOAD.L after(PC,D1.W*4),FP20\nafter: NOP",
            Some(&[0xfc, 0xbb, 0x40, 1, 0x14, 2, 0x4e, 0x71]),
        ),
        (
            "pc-backward",
            "NOP\nbefore: NOP\n FLOAD.L before(PC,D1.W*4),FP20",
            Some(&[0x4e, 0x71, 0x4e, 0x71, 0xfc, 0xbb, 0x40, 1, 0x14, 0xfa]),
        ),
        (
            "pc-literal",
            "FLOAD.L 14(PC,D1.W*4),FP20",
            Some(&[0xfc, 0xbb, 0x40, 1, 0x14, 14]),
        ),
        (
            "explicit-one",
            "VMOVE16C 6(A0,D1.W*1),V31,D16",
            Some(&[4, 0xf0, 0x0c, 0xc7, 0x10, 6]),
        ),
        (
            "folded",
            "VMOVE16C 6(A0,D1.W*(2+2)),V31,D16",
            Some(&[4, 0xf0, 0x0c, 0xc7, 0x14, 6]),
        ),
        (
            "scalar",
            "MOVE.L 6(A0,D1.W*4),D7",
            Some(&[0x2e, 0x30, 0x14, 6]),
        ),
        ("invalid-scale", "VMOVE16C 6(A0,D1.W*3),V31,D16", None),
        ("invalid-index", "VMOVE16C 6(A0,D1.B*4),V31,D16", None),
        ("two-factors", "VMOVE16C 6(A0,D1.W*2*4),V31,D16", None),
        (
            "unresolved-scale",
            "VMOVE16C 6(A0,D1.W*missing),V31,D16",
            None,
        ),
        ("memory-indirect", "VAND ([4,A2,D1.W],8),V1,V2", None),
    ];
    run_motorola_catalog_cases("68080", "", cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh retired VPERM rejection proof"]
fn native_m68080_retired_vperm_rejects_fs_uae() {
    let cases: &[(&str, &str, Option<&[u8]>)] = &[
        ("ordinary-registers", "VPERM #$3210AB78,D0,E1,E6", None),
        ("banked-registers", "VPERM #$76543210,E8,E9,E10", None),
        (
            "forward-pattern",
            "VPERM #pattern,D0,E1,E6\npattern = $3210AB78",
            None,
        ),
        ("missing-destination", "VPERM #$3210AB78,D0,E1", None),
        (
            "invalid-fifth-operand",
            "VPERM #$3210AB78,D0,E1,E6,E7",
            None,
        ),
        ("invalid-register-class", "VPERM #$3210AB78,D0,E1,A0", None),
    ];
    run_motorola_catalog_cases("68080", ".apollo on\n", cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Motorola stack mask proof"]
fn native_m680x_stack_register_masks_fs_uae() {
    let cases: &[(&str, &str, Option<&[u8]>)] = &[
        ("complete-masks", "PSHS CC,D,DP,X,Y,U,PC\n    PULS CC,D,DP,X,Y,U,PC\n    PSHU CC,D,DP,X,Y,S,PC\n    PULU CC,D,DP,X,Y,S,PC", Some(&[0x34, 0xff, 0x35, 0xff, 0x36, 0xff, 0x37, 0xff])),
        ("duplicate-and-alias", "PSHU D,A,B,D", Some(&[0x36, 0x06])),
        ("alternate-stack", "PULU CC,S,PC", Some(&[0x37, 0xc1])),
        ("active-stack", "PSHS A,S", None),
        ("wrong-register-class", "PSHS E", None),
        ("range-spelling", "PSHS A-B", None),
    ];
    for cpu in ["m6809", "hd6309"] {
        run_catalog_instruction_cases(cpu, "motorola6800", "", cases);
    }
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Intel-family ADD proof"]
fn native_intel_family_add_catalog_fs_uae() {
    run_catalog_instruction_cases(
        "z80",
        "intel8080",
        "",
        &[
            ("explicit-register", "ADD A,B", Some(&[0x80])),
            ("wrapped-memory", "ADD A,(HL)", Some(&[0x86])),
            ("immediate-truncation", "ADD A,$100", Some(&[0xc6, 0])),
            ("unresolved-scalar", "ADD A,missing", None),
        ],
    );
    run_catalog_instruction_cases(
        "8085",
        "intel8080",
        "",
        &[
            ("canonical-register", "ADD A", Some(&[0x87])),
            ("canonical-immediate", "ADI 5", Some(&[0xc6, 5])),
        ],
    );
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Z80 SUB immediate proof"]
fn native_z80_sub_immediate_catalog_fs_uae() {
    let mut cases = catalog_instruction_cases(
        "z80",
        "",
        &[
            ("zilog-bare-immediate", "SUB 10h", Some(&[0xd6, 0x10])),
            (
                "zilog-explicit-accumulator",
                "SUB A,10h",
                Some(&[0xd6, 0x10]),
            ),
            ("zilog-immediate-truncation", "SUB A,$100", Some(&[0xd6, 0])),
            ("zilog-unresolved-immediate", "SUB missing", None),
            ("zilog-existing-add", "ADD A,B", Some(&[0x80])),
        ],
    );
    cases.extend(catalog_instruction_cases(
        "8085",
        "",
        &[
            ("intel-canonical-immediate", "SUI 10h", Some(&[0xd6, 0x10])),
            ("intel-existing-add", "ADI 5", Some(&[0xc6, 5])),
        ],
    ));
    run_catalog_cases(&["intel8080"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Z80 AND immediate proof"]
fn native_z80_and_immediate_catalog_fs_uae() {
    let mut cases = catalog_instruction_cases(
        "z80",
        "",
        &[
            ("zilog-bare-immediate", "and 0fh", Some(&[0xe6, 0x0f])),
            (
                "zilog-forward-mask",
                "AND mask+1\nmask .const $0e",
                Some(&[0xe6, 0x0f]),
            ),
            (
                "zilog-immediate-truncation",
                "AND $100\n AND -1",
                Some(&[0xe6, 0, 0xe6, 0xff]),
            ),
            ("zilog-no-explicit-accumulator", "AND A,0fh", None),
            ("zilog-unresolved-immediate", "AND missing", None),
            ("zilog-canonical-immediate", "ANI 0fh", Some(&[0xe6, 0x0f])),
            ("zilog-existing-sub", "SUB 10h", Some(&[0xd6, 0x10])),
        ],
    );
    cases.extend(catalog_instruction_cases(
        "8085",
        "",
        &[
            ("intel-canonical-immediate", "ANI 0fh", Some(&[0xe6, 0x0f])),
            ("intel-rejects-zilog-and", "AND 0fh", None),
            ("intel-existing-add", "ADI 5", Some(&[0xc6, 5])),
        ],
    ));
    run_catalog_cases(&["intel8080"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Z80 byte-immediate ALU proof"]
fn native_z80_remaining_byte_immediate_catalog_fs_uae() {
    let mut cases = catalog_instruction_cases(
        "z80",
        "",
        &[
            ("or", "or 80h", Some(&[0xf6, 0x80])),
            ("xor", "XOR 5ah", Some(&[0xee, 0x5a])),
            ("compare", "CP 0ffh", Some(&[0xfe, 0xff])),
            ("add-carry", "ADC A,12h", Some(&[0xce, 0x12])),
            ("subtract-carry", "SBC A,34h", Some(&[0xde, 0x34])),
            (
                "forward-mask",
                "OR mask+1\nmask .const $7f",
                Some(&[0xf6, 0x80]),
            ),
            (
                "byte-truncation",
                "OR $100\n SBC A,-1",
                Some(&[0xf6, 0, 0xde, 0xff]),
            ),
            ("unresolved", "CP missing", None),
            ("or-rejects-destination", "OR A,80h", None),
            ("xor-rejects-destination", "XOR A,5ah", None),
            ("compare-rejects-destination", "CP A,0ffh", None),
            ("add-carry-requires-destination", "ADC 12h", None),
            ("subtract-carry-requires-destination", "SBC 34h", None),
            ("existing-and", "AND 0fh", Some(&[0xe6, 0x0f])),
        ],
    );
    cases.extend(catalog_instruction_cases(
        "8085",
        "",
        &[
            ("canonical-or", "ORI 80h", Some(&[0xf6, 0x80])),
            ("canonical-xor", "XRI 5ah", Some(&[0xee, 0x5a])),
            ("canonical-compare", "CPI 0ffh", Some(&[0xfe, 0xff])),
            ("canonical-add-carry", "ACI 12h", Some(&[0xce, 0x12])),
            ("canonical-subtract-carry", "SBI 34h", Some(&[0xde, 0x34])),
            ("intel-call-positive", "CP 0ffh", Some(&[0xf4, 0xff, 0])),
            ("intel-rejects-zilog-or", "OR 80h", None),
            ("intel-rejects-zilog-sbc", "SBC A,34h", None),
            ("existing-sub", "SUI 10h", Some(&[0xd6, 0x10])),
        ],
    ));
    run_catalog_cases(&["intel8080"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh accumulator register ALU proof"]
fn native_intel_family_byte_register_alu_catalog_fs_uae() {
    let mut cases = catalog_instruction_cases(
        "z80",
        "",
        &[
            ("xor-a", "XOR A", Some(&[0xaf])),
            ("and-register", "AND B", Some(&[0xa0])),
            ("or-memory", "OR M", Some(&[0xb6])),
            ("compare-register", "CP D", Some(&[0xba])),
            ("canonical-subtract", "SUB H", Some(&[0x94])),
            ("canonical-add-carry", "ADC E", Some(&[0x8b])),
            ("canonical-subtract-carry", "SBB L", Some(&[0x9d])),
            ("wrapped-hl", "XOR (HL)", Some(&[0xae])),
            ("mapped-bc", "XOR BC", Some(&[0xa8])),
            ("wrapped-bc", "OR (BC)", Some(&[0xb0])),
            ("wrapped-byte", "OR (C)", Some(&[0xb1])),
            (
                "other-mapped-registers",
                "CP DE\n AND (DE)\n AND HL",
                Some(&[0xba, 0xa2, 0xa4]),
            ),
            (
                "existing-add",
                "ADD A,B\n ADD A,(HL)\n ADD A,5",
                Some(&[0x80, 0x86, 0xc6, 5]),
            ),
            ("reject-explicit-xor-register", "XOR A,B", None),
            ("reject-stack-pointer", "XOR SP", None),
            ("reject-wrapped-stack-pointer", "CP (SP)", None),
        ],
    );
    cases.extend(catalog_instruction_cases(
        "8085",
        "",
        &[
            (
                "canonical-registers",
                "ADD M\n ADC C\n SUB D\n SBB E\n ANA H\n XRA A\n ORA M\n CMP L",
                Some(&[0x86, 0x89, 0x92, 0x9b, 0xa4, 0xaf, 0xb6, 0xbd]),
            ),
            ("reject-zilog-xor", "XOR A", None),
            ("reject-zilog-and", "AND B", None),
            ("reject-zilog-or", "OR M", None),
            ("reject-zilog-cp", "CP D", None),
            ("reject-zilog-mapped-register", "XRA BC", None),
        ],
    ));
    run_catalog_cases(&["intel8080"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Z80 indexed memory ALU proof"]
fn native_z80_indexed_memory_alu_catalog_fs_uae() {
    let mut cases = catalog_instruction_cases(
        "z80",
        "",
        &[
            (
                "simple-indexed-logic",
                "AND A,(IX+3)\n OR A,(IY+1)\n XOR A,(IX+0)\n CP A,(IY-2)",
                Some(&[
                    0xdd, 0xa6, 3, 0xfd, 0xb6, 1, 0xdd, 0xae, 0, 0xfd, 0xbe, 0xfe,
                ]),
            ),
            (
                "allmodes-indexed-inc-dec",
                "INC (IX+3)\n DEC (IX+3)\n INC (IY-1)\n DEC (IY-1)",
                Some(&[
                    0xdd, 0x34, 3, 0xdd, 0x35, 3, 0xfd, 0x34, 0xff, 0xfd, 0x35, 0xff,
                ]),
            ),
            (
                "allmodes-indexed-arithmetic",
                "ADD A,(IX+2)\n ADC A,(IX+2)\n SUB (IX+2)\n SBC A,(IX+2)\n SUB A,(IY+4)",
                Some(&[
                    0xdd, 0x86, 2, 0xdd, 0x8e, 2, 0xdd, 0x96, 2, 0xdd, 0x9e, 2, 0xfd, 0x96, 4,
                ]),
            ),
            (
                "allmodes-bare-indexed-logic",
                "AND (IX+2)\n XOR (IX+2)\n OR (IX+2)\n CP (IX+2)",
                Some(&[0xdd, 0xa6, 2, 0xdd, 0xae, 2, 0xdd, 0xb6, 2, 0xdd, 0xbe, 2]),
            ),
            (
                "bare-index-zero-and-signed-bounds",
                "INC (IX)\n DEC (IY)\n ADD A,(IX+127)\n SUB (IY-128)\n CP A,(IX+-128)",
                Some(&[
                    0xdd, 0x34, 0, 0xfd, 0x35, 0, 0xdd, 0x86, 0x7f, 0xfd, 0x96, 0x80, 0xdd, 0xbe,
                    0x80,
                ]),
            ),
            (
                "keep-unprefixed-neighbors",
                "INC (HL)\n XOR (HL)\n ADD A,(HL)\n SUB 10h",
                Some(&[0x34, 0xae, 0x86, 0xd6, 0x10]),
            ),
            ("reject-over-positive", "INC (IX+128)", None),
            ("reject-over-negative", "DEC (IY-129)", None),
            (
                "bare-indexed-arithmetic",
                "ADC (IX+1)\n SBC (IY+1)\n ADD (IX+1)",
                Some(&[0xdd, 0x8e, 1, 0xfd, 0x9e, 1, 0xdd, 0x86, 1]),
            ),
            ("reject-non-accumulator", "AND B,(IX+1)", None),
            ("reject-half-index-destination", "AND IXH,(IY+1)", None),
            ("reject-two-indexed-roots", "SUB (IX+1),(IY+1)", None),
            ("reject-inc-extra-operand", "INC A,(IX+1)", None),
            ("reject-unknown-displacement", "XOR A,(IX+missing)", None),
        ],
    );
    cases.extend(catalog_instruction_cases(
        "8085",
        "",
        &[("reject-z80-indexed-alu", "AND A,(IX+1)", None)],
    ));
    run_catalog_cases(&["intel8080"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Intel family I/O proof"]
fn native_intel_family_port_io_catalog_fs_uae() {
    let mut cases = catalog_instruction_cases(
        "z80",
        "",
        &[
            ("immediate-input", "IN A,(80h)", Some(&[0xdb, 0x80])),
            ("immediate-output", "OUT (80h),A", Some(&[0xd3, 0x80])),
            (
                "wrapped-port-expressions",
                "IN A,(port+1)\n OUT ($100),A\nport .const $7f",
                Some(&[0xdb, 0x80, 0xd3, 0x00]),
            ),
            (
                "ed-input",
                "IN B,(C)\n IN C,(C)\n IN D,(C)\n IN E,(C)\n IN H,(C)\n IN L,(C)\n IN A,(C)",
                Some(&[
                    0xed, 0x40, 0xed, 0x48, 0xed, 0x50, 0xed, 0x58, 0xed, 0x60, 0xed, 0x68, 0xed,
                    0x78,
                ]),
            ),
            (
                "ed-output",
                "OUT (C),B\n OUT (C),C\n OUT (C),D\n OUT (C),E\n OUT (C),H\n OUT (C),L\n OUT (C),A",
                Some(&[
                    0xed, 0x41, 0xed, 0x49, 0xed, 0x51, 0xed, 0x59, 0xed, 0x61, 0xed, 0x69, 0xed,
                    0x79,
                ]),
            ),
            (
                "bare-c-table-alias",
                "IN A,C\n OUT C,A",
                Some(&[0xed, 0x78, 0xed, 0x79]),
            ),
            (
                "canonical-ports",
                "IN 80h\n OUT 81h",
                Some(&[0xdb, 0x80, 0xd3, 0x81]),
            ),
            ("reject-no-input-register", "IN (C)", None),
            ("reject-output-number-with-c", "OUT (C),0", None),
            ("reject-other-wrapped-register", "IN A,(B)", None),
            ("reject-port-with-wrong-input-register", "IN B,(80h)", None),
            (
                "canonical-wrapped-out-with-b",
                "OUT (80h),B",
                Some(&[0xd3, 0x80]),
            ),
            (
                "canonical-wrapped-out-with-extra-register-classes",
                "OUT (80h),M\n OUT (81h),IX\n OUT (82h),IYL",
                Some(&[0xd3, 0x80, 0xd3, 0x81, 0xd3, 0x82]),
            ),
            ("reject-unwrapped-two-operand-port", "IN A,80h", None),
        ],
    );
    cases.extend(catalog_instruction_cases(
        "8085",
        "",
        &[
            (
                "canonical-ports",
                "IN 80h\n OUT 81h\n OUT $100",
                Some(&[0xdb, 0x80, 0xd3, 0x81, 0xd3, 0x00]),
            ),
            ("reject-zilog-immediate-in", "IN A,(80h)", None),
            (
                "canonical-wrapped-out-with-a",
                "OUT (80h),A",
                Some(&[0xd3, 0x80]),
            ),
            ("reject-ed-port-in", "IN B,(C)", None),
            ("reject-ed-port-out", "OUT (C),B", None),
        ],
    ));
    run_catalog_cases(&["intel8080"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Z80 exchange and implied proof"]
fn native_z80_exchange_and_implied_catalog_fs_uae() {
    let mut cases = catalog_instruction_cases(
        "z80",
        "",
        &[
            ("alternate-af", "EX AF,AF'", Some(&[0x08])),
            (
                "af-table-aliases",
                "EX AF,AF\n EX AF',AF\n EX AF',AF'",
                Some(&[0x08, 0x08, 0x08]),
            ),
            ("indirect-ix", "EX (SP),IX", Some(&[0xdd, 0xe3])),
            ("indirect-iy", "EX (SP),IY", Some(&[0xfd, 0xe3])),
            (
                "bare-sp-table-alias",
                "EX SP,IX\n EX SP,IY",
                Some(&[0xdd, 0xe3, 0xfd, 0xe3]),
            ),
            ("exx", "EXX", Some(&[0xd9])),
            (
                "implied-ed",
                "LDIR\n CPIR\n NEG",
                Some(&[0xed, 0xb0, 0xed, 0xb1, 0xed, 0x44]),
            ),
            (
                "existing-index-stack",
                "PUSH IX\n POP IY\n NOP",
                Some(&[0xdd, 0xe5, 0xfd, 0xe1, 0x00]),
            ),
            ("reject-other-af-operand", "EX AF,BC", None),
            ("reject-other-indirect", "EX (BC),IX", None),
            ("reject-reversed-index-exchange", "EX IX,(SP)", None),
            ("reject-exx-register", "EXX A", None),
        ],
    );
    cases.extend(catalog_instruction_cases(
        "8085",
        "",
        &[
            (
                "existing-intel-exchange",
                "XCHG\n XTHL",
                Some(&[0xeb, 0xe3]),
            ),
            ("reject-alternate-af", "EX AF,AF'", None),
            ("reject-index-exchange", "EX (SP),IX", None),
            ("reject-exx", "EXX", None),
            ("reject-ldir", "LDIR", None),
            ("reject-cpir", "CPIR", None),
            ("reject-neg", "NEG", None),
        ],
    ));
    run_catalog_cases(&["intel8080"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Z80 half-index proof"]
fn native_z80_half_index_catalog_fs_uae() {
    run_catalog_instruction_cases(
        "z80",
        "intel8080",
        "value = $42\n",
        &[
            (
                "load-half-to-byte",
                "LD A,IXH\n LD C,IYL",
                Some(&[0xdd, 0x7c, 0xfd, 0x4d]),
            ),
            (
                "load-byte-to-half",
                "LD IXH,E\n LD IYL,D",
                Some(&[0xdd, 0x63, 0xfd, 0x6a]),
            ),
            (
                "load-within-index",
                "LD IXL,IXH\n LD IYH,IYL",
                Some(&[0xdd, 0x6c, 0xfd, 0x65]),
            ),
            (
                "load-immediate",
                "LD IXH,value\n LD IXL,20h\n LD IYH,30h\n LD IYL,40h",
                Some(&[
                    0xdd, 0x26, 0x42, 0xdd, 0x2e, 0x20, 0xfd, 0x26, 0x30, 0xfd, 0x2e, 0x40,
                ]),
            ),
            (
                "inc-dec",
                "INC IXH\n DEC IXL\n INC IYL\n DEC IYH",
                Some(&[0xdd, 0x24, 0xdd, 0x2d, 0xfd, 0x2c, 0xfd, 0x25]),
            ),
            (
                "explicit-arithmetic",
                "ADD A,IXH\n ADC A,IXL\n SUB A,IYH\n SBC A,IYL",
                Some(&[0xdd, 0x84, 0xdd, 0x8d, 0xfd, 0x94, 0xfd, 0x9d]),
            ),
            (
                "bare-logic",
                "SUB IXH\n AND IXL\n XOR IYH\n OR IYL\n CP IXH",
                Some(&[0xdd, 0x94, 0xdd, 0xa5, 0xfd, 0xac, 0xfd, 0xb5, 0xdd, 0xbc]),
            ),
            (
                "explicit-logic",
                "AND A,IXH\n XOR A,IXL\n OR A,IYH\n CP A,IYL",
                Some(&[0xdd, 0xa4, 0xdd, 0xad, 0xfd, 0xb4, 0xfd, 0xbd]),
            ),
            ("reject-mixed-index", "LD IXH,IYL", None),
            ("reject-unprefixed-h", "LD H,IXL", None),
            ("reject-unprefixed-l", "LD IYH,L", None),
            (
                "truncate-immediate",
                "LD IXH,$100\n LD IYL,-1",
                Some(&[0xdd, 0x26, 0, 0xfd, 0x2e, 0xff]),
            ),
            ("reject-non-accumulator", "AND B,IXL", None),
            ("reject-bare-add", "ADD IXH", None),
        ],
    );
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Z80 plain CB proof"]
fn native_z80_plain_cb_catalog_fs_uae() {
    let mut cases = catalog_instruction_cases(
        "z80",
        "bitpos = 5\n",
        &[
            (
                "cb-register-rotate",
                "RLC B\n RRC C\n RL D\n RR E\n SLA H\n SRA L\n SLL A\n SRL M",
                Some(&[
                    0xcb, 0, 0xcb, 9, 0xcb, 0x12, 0xcb, 0x1b, 0xcb, 0x24, 0xcb, 0x2d, 0xcb, 0x37,
                    0xcb, 0x3e,
                ]),
            ),
            (
                "cb-hl",
                "RLC (HL)\n SRA (HL)\n BIT 7,(HL)\n SET bitpos,(HL)\n RES 1,(HL)",
                Some(&[0xcb, 6, 0xcb, 0x2e, 0xcb, 0x7e, 0xcb, 0xee, 0xcb, 0x8e]),
            ),
            (
                "cb-bit-low-byte",
                "BIT 3,B\n BIT $100,B\n SET -256,B\n RES 1,A",
                Some(&[0xcb, 0x58, 0xcb, 0x40, 0xcb, 0xc0, 0xcb, 0x8f]),
            ),
            ("cb-reject-bit-out-of-range", "BIT 8,B", None),
            ("cb-reject-low-byte-out-of-range", "BIT $108,B", None),
            ("cb-reject-bit-register", "BIT A,B", None),
            ("cb-reject-missing-target", "BIT 1", None),
            ("cb-reject-half-index", "RLC IXH", None),
            ("cb-reject-pair-indirect", "RLC (BC)", None),
            ("cb-reject-extra-target", "RLC A,B", None),
        ],
    );
    cases.extend(catalog_instruction_cases(
        "8085",
        "",
        &[
            (
                "cb-intel-accumulator-rotates",
                "RLC\n RRC",
                Some(&[0x07, 0x0f]),
            ),
            ("cb-intel-rejects-explicit-register", "RLC B", None),
        ],
    ));
    run_catalog_cases(&["intel8080"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Z80 indexed CB proof"]
fn native_z80_indexed_cb_catalog_fs_uae() {
    run_catalog_instruction_cases(
        "z80",
        "intel8080",
        "offset = 5\n",
        &[
            (
                "cb-indexed-shift",
                "RLC (IX+offset)\n RRC (IY-2)\n SLL (IX)\n SRL (IY+0)",
                Some(&[
                    0xdd, 0xcb, 5, 6, 0xfd, 0xcb, 0xfe, 0x0e, 0xdd, 0xcb, 0, 0x36, 0xfd, 0xcb, 0,
                    0x3e,
                ]),
            ),
            (
                "cb-indexed-bit",
                "BIT $107,(IX+5)\n SET 7,(IY-2)\n RES 0,(IX-128)\n BIT 0,(IY+127)",
                Some(&[
                    0xdd, 0xcb, 5, 0x7e, 0xfd, 0xcb, 0xfe, 0xfe, 0xdd, 0xcb, 0x80, 0x86, 0xfd,
                    0xcb, 0x7f, 0x46,
                ]),
            ),
            ("cb-indexed-reject-high-displacement", "RLC (IX+128)", None),
            ("cb-indexed-reject-low-displacement", "BIT 1,(IY-129)", None),
            (
                "cb-indexed-reject-bit-out-of-range",
                "SET $108,(IY+5)",
                None,
            ),
            ("cb-indexed-reject-base", "RLC (HL+1)", None),
            ("cb-indexed-reject-extra-operand", "BIT 1,(IX+1),A", None),
        ],
    );
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Z80 IM proof"]
fn native_z80_interrupt_mode_catalog_fs_uae() {
    run_catalog_instruction_cases(
        "z80",
        "intel8080",
        "interrupt_mode = 2\n",
        &[
            (
                "interrupt-modes",
                "IM 0\n IM 1\n IM interrupt_mode",
                Some(&[0xed, 0x46, 0xed, 0x56, 0xed, 0x5e]),
            ),
            (
                "interrupt-mode-low-byte",
                "IM $100\n IM -255\n IM $102",
                Some(&[0xed, 0x46, 0xed, 0x56, 0xed, 0x5e]),
            ),
            ("interrupt-mode-reject-high", "IM 3", None),
            ("interrupt-mode-reject-low-byte-high", "IM $103", None),
            ("interrupt-mode-reject-negative-low-byte", "IM -1", None),
            ("interrupt-mode-reject-register", "IM B", None),
            ("interrupt-mode-reject-empty", "IM", None),
        ],
    );
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh Z80 absolute word load proof"]
fn native_z80_absolute_word_constructor_fs_uae() {
    let cases: &[(&str, &str, Option<&[u8]>)] = &[
        ("load-pair", "LD BC,($4000)", Some(&[0xed, 0x4b, 0, 0x40])),
        (
            "store-index-pair",
            "LD ($5000),IY",
            Some(&[0xfd, 0x22, 0, 0x50]),
        ),
        (
            "arithmetic-name",
            "LD BC,(target+0)",
            Some(&[0xed, 0x4b, 0, 0x40]),
        ),
        (
            "lexical-index-product",
            "LD BC,(ix*1)\nix .const $4000",
            Some(&[0xed, 0x4b, 0, 0x40]),
        ),
        (
            "lexical-index-product-iy",
            "LD BC,(iy*1)\niy .const $4001",
            Some(&[0xed, 0x4b, 1, 0x40]),
        ),
        (
            "lexical-pair-sum",
            "LD BC,(hl+1)\nhl .const $4000",
            Some(&[0xed, 0x4b, 1, 0x40]),
        ),
        (
            "lexical-byte-product",
            "LD BC,(a*1)\na .const $4000",
            Some(&[0xed, 0x4b, 0, 0x40]),
        ),
        (
            "register-and-wrapped-memory",
            "ADD A,B\n    LD A,(HL)\n    LD A,(IX+5)",
            Some(&[0x80, 0x7e, 0xdd, 0x7e, 5]),
        ),
        ("bare-name", "LD BC,(target)", None),
        ("grouped-name", "LD BC,((target))", None),
        ("wrong-operand-shape", "LD BC,(IX+4)", None),
        ("lexical-index-sum", "LD BC,(ix+4)\nix .const $4000", None),
    ];
    run_catalog_instruction_cases("z80", "intel8080", "target = $4000\n", cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh 6809/6309 indexed proof"]
fn native_m680x_indexed_signed_five_bits_fs_uae() {
    let cases: &[(&str, &str, Option<&[u8]>)] = &[
        ("omitted-zero", "LDA ,X", Some(&[0xa6, 0x00])),
        ("explicit-zero", "LDA 0,X", Some(&[0xa6, 0x00])),
        ("positive-boundary", "LDA 15,Y", Some(&[0xa6, 0x2f])),
        ("negative-boundary", "LDA -16,U", Some(&[0xa6, 0x50])),
        ("unsigned-low-word-alias", "LDA $ffffffff,X", None),
    ];
    for cpu in ["m6809", "hd6309"] {
        run_catalog_instruction_cases(cpu, "motorola6800", "", cases);
    }
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh 6809/6309 structured indexed proof"]
fn native_m680x_indexed_bare_catalog_fs_uae() {
    let instructions: &[(&str, &str, Option<&[u8]>)] = &[
        (
            "accumulators",
            "LDA A,Y\n STB A,X\n LDA B,U\n LDA D,S",
            Some(&[0xa6, 0xa6, 0xe7, 0x86, 0xa6, 0xc5, 0xa6, 0xeb]),
        ),
        (
            "pc-displacements",
            "LDA 4,PC\n LDA -128,PC\n LDA 128,PC\n LDA -129,PC",
            Some(&[
                0xa6, 0x8c, 4, 0xa6, 0x8c, 0x80, 0xa6, 0x8d, 0, 0x80, 0xa6, 0x8d, 0xff, 0x7f,
            ]),
        ),
        (
            "existing-direct-offsets",
            "LDB -1,S\n LDD 16,U\n JSR $20,X",
            Some(&[0xe6, 0x7f, 0xec, 0xc8, 0x10, 0xad, 0x88, 0x20]),
        ),
        ("reject-register-offset-with-pc", "LDA A,PC", None),
        ("reject-out-of-range-pc", "LDA 32768,PC", None),
    ];
    let cases = ["m6809", "hd6309"]
        .into_iter()
        .flat_map(|cpu| catalog_instruction_cases(cpu, "", instructions))
        .collect::<Vec<_>>();
    run_catalog_cases(&["motorola6800"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh 6809/6309 structured indexed proof"]
fn native_m680x_indexed_bracket_catalog_fs_uae() {
    let instructions: &[(&str, &str, Option<&[u8]>)] = &[
        (
            "indirect-accumulators",
            "LDA [A,X]\n LDA [B,U]\n LDA [D,S]\n LDY [A,X]",
            Some(&[0xa6, 0x96, 0xa6, 0xd5, 0xa6, 0xfb, 0x10, 0xae, 0x96]),
        ),
        (
            "indirect-pc-displacements",
            "LDA [4,PC]\n LDA [0,PC]\n LDA [127,PC]\n LDA [-129,PC]",
            Some(&[
                0xa6, 0x9c, 4, 0xa6, 0x9c, 0, 0xa6, 0x9c, 0x7f, 0xa6, 0x9d, 0xff, 0x7f,
            ]),
        ),
        (
            "indirect-base-displacements",
            "LDA [$20,X]\n LDA [0,Y]\n LDA [-1,S]\n LDA [128,U]",
            Some(&[
                0xa6, 0x98, 0x20, 0xa6, 0xb4, 0xa6, 0xf8, 0xff, 0xa6, 0xd9, 0, 0x80,
            ]),
        ),
        (
            "indirect-absolute",
            "LDA [$1234]\n LDA [0]\n LDA [$ffff]",
            Some(&[
                0xa6, 0x9f, 0x12, 0x34, 0xa6, 0x9f, 0, 0, 0xa6, 0x9f, 0xff, 0xff,
            ]),
        ),
        (
            "existing-direct-offsets",
            "LDB -1,S\n LDD 16,U\n JSR $20,X",
            Some(&[0xe6, 0x7f, 0xec, 0xc8, 0x10, 0xad, 0x88, 0x20]),
        ),
        ("reject-unsigned-alias", "LDA [$ffff8000,X]", None),
        ("reject-unsigned-pc-alias", "LDA [$ffffffff,PC]", None),
        ("reject-indirect-three-items", "LDA [1,X,S]", None),
        (
            "reject-indirect-register-offset-with-pc",
            "LDA [A,PC]",
            None,
        ),
        ("reject-out-of-range-indirect-pc", "LDA [-32769,PC]", None),
        ("reject-out-of-range-indirect-base", "LDA [32768,X]", None),
        (
            "reject-out-of-range-indirect-absolute",
            "LDA [$10000]",
            None,
        ),
    ];
    let cases = ["m6809", "hd6309"]
        .into_iter()
        .flat_map(|cpu| catalog_instruction_cases(cpu, "", instructions))
        .collect::<Vec<_>>();
    run_catalog_cases(&["motorola6800"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh 6809/6309 indexed proof"]
fn native_m680x_indexed_signed_wider_offsets_fs_uae() {
    let instructions: &[(&str, &str, Option<&[u8]>)] = &[
        (
            "signed-byte-minimum",
            "LDA -128,X",
            Some(&[0xa6, 0x88, 0x80]),
        ),
        (
            "signed-byte-maximum",
            "LDA 127,Y",
            Some(&[0xa6, 0xa8, 0x7f]),
        ),
        (
            "signed-word-widening",
            "LDA 128,U",
            Some(&[0xa6, 0xc9, 0, 0x80]),
        ),
        (
            "grouped-word-minimum",
            "LDA (-32768),S",
            Some(&[0xa6, 0xe9, 0x80, 0]),
        ),
        ("positive-word-overflow", "LDA 32768,S", None),
        ("grouped-unsigned-alias", "LDA ($ffff8000),X", None),
    ];
    let cases = ["m6809", "hd6309"]
        .into_iter()
        .flat_map(|cpu| catalog_instruction_cases(cpu, "", instructions))
        .collect::<Vec<_>>();
    run_catalog_cases(&["motorola6800"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh 6809/6309 auto-index proof"]
fn native_m680x_auto_index_fs_uae() {
    let instructions: &[(&str, &str, Option<&[u8]>)] = &[
        ("corpus-postincrement", "LDA ,X+", Some(&[0xa6, 0x80])),
        (
            "omitted-zero-updates",
            "LDA ,X++\n LDA ,-X\n LDA ,--S",
            Some(&[0xa6, 0x81, 0xa6, 0x82, 0xa6, 0xe3]),
        ),
        (
            "literal-zero-updates",
            "LDA 0,Y+\n LDA $00,U++\n LDA 0,-Y\n LDA $00,--U",
            Some(&[0xa6, 0xa0, 0xa6, 0xc1, 0xa6, 0xa2, 0xa6, 0xc3]),
        ),
        (
            "plain-and-wide-indexed-neighbors",
            "LDA ,X\n LDA 0,X\n LDA 16,X\n LDA 128,U",
            Some(&[0xa6, 0, 0xa6, 0, 0xa6, 0x88, 0x10, 0xa6, 0xc9, 0, 0x80]),
        ),
        ("no-displacement-before-update", "LDA 1,X+", None),
        ("no-expression-zero-before-update", "LDA 0+0,X+", None),
        (
            "no-symbol-zero-before-update",
            "LDA zero,X+\nzero .const 0",
            None,
        ),
        (
            "spacing-around-updates",
            "LDA ,X +\n LDA ,X+ +\n LDA ,X ++\n LDA ,- X\n LDA ,-- X\n LDA ,- -S",
            Some(&[
                0xa6, 0x80, 0xa6, 0x81, 0xa6, 0x81, 0xa6, 0x82, 0xa6, 0x83, 0xa6, 0xe3,
            ]),
        ),
        (
            "literal-zero-spellings",
            "LDA 0,X+\n LDA $0,X+\n LDA 00,X+",
            Some(&[0xa6, 0x80, 0xa6, 0x80, 0xa6, 0x80]),
        ),
        (
            "macro-body-update",
            "\nstep .macro\n LDA ,X+\n.endmacro\n .step",
            Some(&[0xa6, 0x80]),
        ),
        (
            "substituted-update",
            "\nstep .macro base\n LDA ,@1 ++\n.endmacro\n .step Y",
            Some(&[0xa6, 0xa1]),
        ),
        (
            "retained-loop-update",
            " .for i in {1,2}\n LDA ,Y++\n .endfor",
            Some(&[0xa6, 0xa1, 0xa6, 0xa1]),
        ),
        (
            "inline-label-update",
            "\nentry: LDA 0,X+",
            Some(&[0xa6, 0x80]),
        ),
        ("no-unary-plus-zero-before-update", "LDA +0,X+", None),
        ("no-parenthesized-zero-before-update", "LDA (0),X+", None),
        ("no-bracketed-update", "LDA [,X++]", None),
        ("no-pc-update", "LDA ,PC+", None),
    ];
    let cases = ["m6809", "hd6309"]
        .into_iter()
        .flat_map(|cpu| catalog_instruction_cases(cpu, "", instructions))
        .collect::<Vec<_>>();
    run_catalog_cases(&["motorola6800"], &cases);
}

pub(super) fn run_motorola_catalog_cases(
    cpu: &str,
    preamble: &str,
    instructions: &[(&str, &str, Option<&[u8]>)],
) {
    run_catalog_instruction_cases(cpu, "motorola68000", preamble, instructions);
}

fn run_catalog_instruction_cases(
    cpu: &str,
    family: &str,
    preamble: &str,
    instructions: &[(&str, &str, Option<&[u8]>)],
) {
    run_catalog_cases(
        &[family],
        &catalog_instruction_cases(cpu, preamble, instructions),
    );
}

fn catalog_instruction_cases(
    cpu: &str,
    preamble: &str,
    instructions: &[(&str, &str, Option<&[u8]>)],
) -> Vec<super::native_source_cases::Case> {
    use super::native_source_cases::Case;

    instructions
        .iter()
        .map(|&(name, body, expected)| Case {
            name: format!("{cpu}-{name}"),
            cpu: cpu.into(),
            files: vec![(
                "entry.asm",
                format!(".module main\n.cpu {cpu}\n.org $1000\n{preamble} {body}\n.endmodule\n"),
            )],
            expected: expected.map(<[u8]>::to_vec),
        })
        .collect()
}

fn run_catalog_cases(families: &[&str], cases: &[super::native_source_cases::Case]) {
    use super::native_source_cases::run_source_language_batch_with_packages;

    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let image =
        fs::read(std::env::var_os("OPFORGE_CPU_PARITY_IMAGE").expect("frozen compact executable"))
            .unwrap();
    let packages = test_family_packages(families);
    let files = guest_packages(&packages);
    run_source_language_batch_with_packages(&root, &image, cases, cases.len(), &files);
}

fn guest_packages(packages: &[(String, Vec<u8>)]) -> Vec<OpforgeNativeCliGuestFile<'_>> {
    packages
        .iter()
        .map(|(path, bytes)| OpforgeNativeCliGuestFile {
            relative_path: path,
            bytes,
        })
        .collect()
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh attached branch proof"]
fn native_m68k_attached_branch_qualifier_fs_uae() {
    let mut cases = catalog_instruction_cases(
        "m68080",
        "",
        &[
            (
                "attached-bra-bsr-bcc",
                "BRA.S+ $1086\ninline: bsr.s+ $1088\n bne.s+ $108a",
                Some(&[0x60, 0x05, 0x61, 0x05, 0x66, 0x05]),
            ),
            (
                "attached-template",
                "\njump .macro target\n bra.s+ @1\n.endmacro\n.jump $1086",
                Some(&[0x60, 0x05]),
            ),
            (
                "attached-symbolic-target",
                "BRA.S+ target\ntarget .const $1086",
                Some(&[0x60, 0x05]),
            ),
            (
                "attached-current-pc-target",
                "BRA.S+ $+130",
                Some(&[0x60, 0x01]),
            ),
            ("attached-odd-target", "BRA.S+ $1087", None),
            ("attached-near-target", "BRA.S+ $1004", None),
        ],
    );
    for cpu in ["m68000", "m68010", "m68020", "m68030", "m68040", "m68080"] {
        cases.extend(catalog_instruction_cases(
            cpu,
            "",
            &[
                (
                    "spaced-short-near-target",
                    "BRA.S +target\n nop\ntarget:\n nop",
                    Some(&[0x60, 0x02, 0x4e, 0x71, 0x4e, 0x71]),
                ),
                (
                    "ordinary-odd-displacement",
                    "BRA.B $1003\n BNE.S $1005",
                    (cpu != "m68080").then_some(&[0x60, 0x01, 0x66, 0x01]),
                ),
                (
                    "attached-short-near-target",
                    "BRA.S+ target\n nop\ntarget:\n nop",
                    None,
                ),
            ],
        ));
    }
    run_catalog_cases(&["motorola68000"], &cases);
}

#[test]
#[ignore = "requires OPFORGE_CPU_PARITY_IMAGE and fresh 68080 LEA proof"]
fn native_m68080_lea_operand_arity_fs_uae() {
    run_motorola_catalog_cases(
        "m68080",
        "",
        &[
            (
                "displacement-to-base",
                "LEA 1(A0),B1",
                Some(&[0x43, 0x68, 0, 1]),
            ),
            (
                "displacement-to-address",
                "LEA 1(A0),A1",
                Some(&[0x43, 0xe8, 0, 1]),
            ),
            ("base-to-address", "LEA (B2),A3", Some(&[0x47, 0xca])),
            ("unsupported-base-to-base", "LEA (B0),B1", None),
        ],
    );
    run_motorola_catalog_cases(
        "m68040",
        "",
        &[("older-profile-rejects-base", "LEA 1(A0),B1", None)],
    );
}
