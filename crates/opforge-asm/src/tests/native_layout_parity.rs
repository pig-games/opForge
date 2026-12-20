// SPDX-License-Identifier: GPL-3.0-or-later
//! Deferred region validation and initialized-byte provenance share no CPU rules.
use super::*;
use crate::native_package_build::{build_native_packages, test_family_packages, EmbedSelection};
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli, CliRunError};

struct LayoutCase {
    name: String,
    source: String,
    outputs: &'static [&'static str],
    expected_error: Option<&'static str>,
}

impl LayoutCase {
    fn initial_cpu(&self) -> &'static str {
        if self.name.starts_with("align-mos") || self.name.starts_with("6502-region-") {
            "6502"
        } else {
            "68020"
        }
    }
}

fn cases() -> Vec<LayoutCase> {
    let mut cases = vec![LayoutCase {
        name: "unknown-region".into(),
        source: include_str!(
            "../../../../examples/opcore/linker_regions_phase6_unknown_region.asm"
        )
        .into(),
        outputs: &["image.bin"],
        expected_error: Some("Unknown region in placement directive: nowhere"),
    }];
    for (name, source, outputs) in [
        ("align-original-hex", include_str!("../../../../examples/opcore/align_simple.asm").to_string(), &["image.hex"][..]),
        ("ds-bss-records", ".module main\n.cpu 68020\n.region ram,$1000,$10ff\n.region rom,$2000,$20ff\n.section vars,kind=bss\nbegin:\n.ds 4\nfinish:\n.endsection\n.section data,kind=data\n.byte finish-begin\n.endsection\n.place vars in ram\n.place data in rom\n.endmodule\n".into(), &["image.bin", "image.hex", "image.srec"][..]),
        ("ds-flat-records", ".module main\n.cpu 68020\n.org $1000\n.ds 3\n.byte 1\n.ds 4\n.byte 2\n.ds 5\n.endmodule\n".into(), &["image.bin", "image.hex", "image.srec"][..]),
        ("align-flat-records", ".module main\n.cpu 68020\n.org $1000\n.byte 1\n.align 16\n.align 16\n.byte 2\n.endmodule\n".into(), &["image.bin", "image.hex", "image.srec"][..]),
        ("align-mos-records", ".module main\n.cpu 6502\n.org $1000\n.byte 1\n.align 4\n.byte 2\n.endmodule\n".into(), &["image.bin", "image.hex", "image.srec"][..]),
        ("forward-region-placed-records", ".module main\n.cpu 68020\n.section code,kind=code\n.byte 1\n.align 4\n.byte 2\n.endsection\n.place code in ram\n.region ram,$1000,$10ff\n.endmodule\n".into(), &["image.bin", "image.hex", "image.srec"][..]),
        ("zero-align-outside-section", ".module main\n.cpu 68020\n.region ram,$1000,$10ff\n.align 4\n.section code,kind=code\n.byte 1,2,3,4\n.endsection\n.align 4\n.place code in ram\n.endmodule\n".into(), &["image.bin"][..]),
        ("inactive-unknown-region", ".module main\n.cpu 68020\n.if 0\n.place code in nowhere\n.endif\n.byte 1\n.endmodule\n".into(), &["image.bin"][..]),
        ("align-hunk-bss", ".module main\n.cpu 68020\n.section code,kind=code\n.byte 1\n.align 4\n.byte 2\n.endsection\n.section data,kind=data\n.byte 3\n.align 8\n.byte 4\n.endsection\n.section storage,kind=bss\n.res byte,1\n.align 16\n.res byte,2\n.endsection\n.output \"image.hunk\",format=hunk,sections=code,data,storage\n.endmodule\n".into(), &["image.hunk"][..]),
    ] {
        cases.push(LayoutCase { name: name.into(), source, outputs, expected_error: None });
    }
    let region = ".region rom,$120000,$1200ff\n";
    let section = ".section code\n.byte $aa\n.endsection\n.place code in rom\n";
    for (name, preamble, expected_error) in [
        (
            "6502-region-after-switch",
            format!(".cpu 6502\n.cpu 68020\n{region}"),
            None,
        ),
        (
            "6502-region-before-switch",
            format!(".cpu 6502\n{region}.cpu 68020\n"),
            Some(".region address $120000 exceeds max $FFFF"),
        ),
        (
            "68020-region-high-control",
            format!(".cpu 68020\n{region}"),
            None,
        ),
    ] {
        cases.push(LayoutCase {
            name: name.into(),
            source: format!(".module main\n{preamble}{section}.endmodule\n"),
            outputs: &["image.hex"],
            expected_error,
        });
    }
    for (name, start, end, bytes, expected_error) in [
        (
            "68020-region-final-6502-base",
            "$120000",
            "$1200ff",
            "$aa",
            ".place/.pack address $120000 exceeds max $FFFF",
        ),
        (
            "68020-region-final-6502-span",
            "$ffff",
            "$10000",
            "$aa,$bb",
            ".place/.pack address $010000 exceeds max $FFFF",
        ),
    ] {
        cases.push(LayoutCase {
            name: name.into(),
            source: format!(
                ".module main\n.cpu 68020\n.region rom,{start},{end}\n.section code\n.byte {bytes}\n.endsection\n.place code in rom\n.cpu 6502\n.endmodule\n"
            ),
            outputs: &["image.hex"],
            expected_error: Some(expected_error),
        });
    }
    const FILL_HUNK_PROOF: Option<&str> = Some("explicit relocation-free proof");
    for (name, operands, selected, error) in [
        (
            "fill-hunk-literal",
            "word,count,($1200|$34)",
            "code,data",
            None,
        ),
        (
            "fill-hunk-omitted-address",
            "word,count,entry",
            "code",
            None,
        ),
        (
            "fill-hunk-selected-address",
            "word,count,entry",
            "code,data",
            FILL_HUNK_PROOF,
        ),
        (
            "fill-hunk-selected-constant",
            "byte,0,value",
            "code,data",
            FILL_HUNK_PROOF,
        ),
        (
            "fill-hunk-selected-unit",
            "unit,count,7",
            "code,data",
            FILL_HUNK_PROOF,
        ),
    ] {
        cases.push(LayoutCase {
            name: name.into(),
            source: format!(
                ".module main\n.cpu 68020\nunit .const 1\nvalue .const 7\n\
                 .section code,kind=code\nentry: rts\n.endsection\n\
                 .section data,kind=data\n.fill {operands}\n.endsection\n\
                 count .const 1+1\n.output \"image.hunk\",format=hunk,sections={selected}\n.endmodule\n"
            ),
            outputs: &["image.hunk"],
            expected_error: error,
        });
    }
    for (name, count) in [
        ("reserve-wide-words", "$10001"),
        ("reserve-small-words", "$ff"),
    ] {
        let source = ".module main\n.cpu 68020\n.section scratch,kind=bss\nbegin:\n.res word,$10001\nfinish:\n.endsection\n.section code,kind=code\n.long finish-begin\n.endsection\n.output \"image.hunk\",format=hunk,sections=code,scratch\n.endmodule\n".replace("$10001", count);
        cases.push(LayoutCase {
            name: name.into(),
            source,
            outputs: &["image.hunk"],
            expected_error: None,
        });
    }
    // Same valid Bin output before and after both fixes. Exercise preparation,
    // placement and repeated padding with real instructions; no record writer.
    let body = ".byte 1\n.align 16\n moveq #42,d0\n addq.l #1,d0\n.byte $11,$22\n".repeat(256);
    cases.push(LayoutCase {
        name: "aligned-control".into(),
        source: format!(".module main\n.cpu 68020\n.region ram,$1000,$ffff\n.section code,kind=code\n{body}.endsection\n.place code in ram\n.endmodule\n"),
        outputs: &["image.bin"],
        expected_error: None,
    });
    cases.extend(pack_cases());
    cases.extend(pack_timing_cases());
    // Native currently accepts one CLI output kind per invocation.
    cases
        .into_iter()
        .flat_map(|case| {
            if case.outputs.len() != 3 {
                return vec![case];
            }
            [
                (&["image.bin"][..], "bin"),
                (&["image.hex"][..], "hex"),
                (&["image.srec"][..], "srec"),
            ]
            .into_iter()
            .map(|(outputs, suffix)| LayoutCase {
                name: format!("{}-{suffix}", case.name),
                source: case.source.clone(),
                outputs,
                expected_error: None,
            })
            .collect()
        })
        .collect()
}

// Keep .pack controls in the existing geometry matrix: exact BIN output for
// positive cases and live Rust diagnostics for each malformed placement.
fn pack_cases() -> Vec<LayoutCase> {
    let mut cases = Vec::new();
    for (stem, region, code, data, end, selected, error) in [
        ("order", "ram", "code", "data", "$10ff", "data, code", None),
        (
            "dotted",
            "ram.zone",
            "code.text",
            "data.bytes",
            "$10ff",
            "data.bytes, code.text",
            None,
        ),
        (
            "missing",
            "ram",
            "code",
            "data",
            "$10ff",
            "code, missing",
            Some("Unknown section in placement directive"),
        ),
        (
            "duplicate",
            "ram",
            "code",
            "data",
            "$10ff",
            "code, code",
            Some("Section has already been placed"),
        ),
        (
            "overflow",
            "ram",
            "code",
            "data",
            "$1002",
            "data, code",
            Some("Section placement overflows region"),
        ),
    ] {
        let prefix = format!(".module main\n.cpu 68020\n.region {region},$1000,{end}\n.section {code}\n.byte $10,$11\n.endsection\n.section {data}\n.byte $22,$33\n.endsection\n");
        let place = selected
            .split(',')
            .map(|section| format!(".place {} in {region}\n", section.trim()))
            .collect::<String>();
        for (name, placement) in [
            (
                format!("pack-{stem}"),
                format!(".pack in {region} : {selected}\n"),
            ),
            (format!("pack-{stem}-place-control"), place),
        ] {
            cases.push(LayoutCase {
                name,
                source: format!("{prefix}{placement}.endmodule\n"),
                outputs: &["image.bin"],
                expected_error: error,
            });
        }
    }
    let prefix = ".module main\n.cpu 68020\n.region ram,$1001,$10ff,align=2\n.section code,align=8\n.byte $10,$11\n.endsection\n.section data,align=2\n.byte $22,$33\n.endsection\n";
    for (name, placement) in [
        ("pack-alignment", ".pack in ram : data,code\n"),
        (
            "pack-alignment-place-control",
            ".place data in ram\n.place code in ram\n",
        ),
    ] {
        cases.push(LayoutCase {
            name: name.into(),
            source: format!("{prefix}{placement}.endmodule\n"),
            outputs: &["image.bin"],
            expected_error: None,
        });
    }
    cases
}

fn pack_timing_cases() -> Vec<LayoutCase> {
    let header = ".module main\n.cpu 68020\n";
    let declarations = ".region ram,$1000,$10ff\n.section code\n.byte $10,$11\n.endsection\n.section data\n.byte $22,$33\n.endsection\n";
    let mut cases = Vec::new();
    for (stem, before, pack, place, after, expected_error) in [
        (
            "group-after-place",
            format!("{declarations}.section tail\n.byte $44\n.endsection\n.place data in ram\n"),
            ".pack in ram : code,tail\n",
            ".place code in ram\n.place tail in ram\n",
            "".to_string(),
            None,
        ),
        (
            "prior-place-duplicate",
            format!("{declarations}.place code in ram\n"),
            ".pack in ram : data,code\n",
            ".place data in ram\n.place code in ram\n",
            "".to_string(),
            Some("Section has already been placed"),
        ),
        (
            "inactive-missing",
            declarations.to_string(),
            ".if 0\n.pack in nowhere : missing\n.endif\n.pack in ram : data,code\n",
            ".if 0\n.place missing in nowhere\n.endif\n.place data in ram\n.place code in ram\n",
            "".to_string(),
            None,
        ),
        (
            "forward-declarations",
            "".to_string(),
            ".pack in ram : data,code\n",
            ".place data in ram\n.place code in ram\n",
            declarations.to_string(),
            None,
        ),
    ] {
        for (name, placement) in [
            (format!("pack-{stem}"), pack),
            (format!("pack-{stem}-place-control"), place),
        ] {
            cases.push(LayoutCase {
                name,
                source: format!("{header}{before}{placement}{after}.endmodule\n"),
                outputs: &["image.bin"],
                expected_error,
            });
        }
    }
    cases
}

#[test]
fn native_layout_pack_execution_timing_rust_controls() {
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    let cases = pack_timing_cases();
    for pair in cases.as_chunks::<2>().0 {
        let packed = oracle(&dir, &pair[0]);
        let placed = oracle(&dir, &pair[1]);
        assert_eq!(packed, placed, "{}", pair[0].name);
        if pair[0].expected_error.is_none() {
            let expected = if pair[0].name == "pack-group-after-place" {
                vec![0x22, 0x33, 0x10, 0x11, 0x44]
            } else {
                vec![0x22, 0x33, 0x10, 0x11]
            };
            assert_eq!(packed, [expected], "{}", pair[0].name);
        }
    }
}

#[test]
fn native_layout_pack_matches_ordered_place_rust_controls() {
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    let cases = pack_cases();
    for pair in cases.as_chunks::<2>().0 {
        let packed = oracle(&dir, &pair[0]);
        let placed = oracle(&dir, &pair[1]);
        assert_eq!(packed, placed, "{}", pair[0].name);
        if pair[0].name == "pack-alignment" {
            assert_eq!(packed, [vec![0x22, 0x33, 0, 0, 0, 0, 0x10, 0x11]]);
        } else if pair[0].expected_error.is_none() {
            assert_eq!(packed, [vec![0x22, 0x33, 0x10, 0x11]]);
        }
    }
}

fn scratch() -> PathBuf {
    let dir = std::env::temp_dir().join(format!(
        "opforge-layout-{}-{}",
        std::process::id(),
        SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    fs::create_dir(&dir).unwrap();
    dir
}

fn oracle(dir: &Path, case: &LayoutCase) -> Vec<Vec<u8>> {
    let dir = dir.join(&case.name);
    fs::create_dir(&dir).unwrap();
    let input = dir.join("entry.asm");
    fs::write(&input, &case.source).unwrap();
    let mut args = vec!["opForge".into(), input.to_string_lossy().into_owned()];
    // The original fixtures deliberately omit .cpu; choose the same package
    // for both executors. Explicit CPU directives remain authoritative.
    args.extend(["--cpu".into(), case.initial_cpu().into()]);
    for output in case.outputs.iter().filter(|name| !name.ends_with("hunk")) {
        let flag = match output.rsplit('.').next().unwrap() {
            "bin" => "--bin",
            "hex" => "--hex",
            "srec" => "--srec",
            _ => unreachable!(),
        };
        args.extend([flag.into(), dir.join(output).to_string_lossy().into_owned()]);
    }
    let cli = Cli::parse_from(args);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.clone());
    let result = run_with_validated_cli_with_context(&cli, &config);
    if let Some(expected_error) = case.expected_error {
        let Err(CliRunError::Assembler { error, .. }) = result else {
            panic!("{} must fail in the live Rust oracle", case.name);
        };
        assert!(
            error.error().message().contains(expected_error)
                || format!("{:?}", error.diagnostics()).contains(expected_error),
            "{}: {}; {:?}",
            case.name,
            error.error().message(),
            error.diagnostics()
        );
        return vec![];
    }
    result.unwrap();
    case.outputs
        .iter()
        .map(|name| fs::read(dir.join(name)).unwrap())
        .collect()
}

#[test]
fn native_layout_rust_oracles() {
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    for case in cases() {
        let outputs = oracle(&dir, &case);
        if case.name == "align-flat-records-bin" {
            assert_eq!(outputs[0], [&[1][..], &[0; 15][..], &[2][..]].concat());
        }
        if case.name == "ds-bss-records-bin" {
            assert_eq!(outputs[0], [4]);
        }
        if case.name == "ds-bss-records-hex" {
            let hex = String::from_utf8(outputs[0].clone()).unwrap();
            assert_eq!(hex, ":0120000004DB\n:00000001FF\n");
        }
        if case.name == "ds-flat-records-bin" {
            assert_eq!(outputs[0], [1, 0, 0, 0, 0, 2]);
        }
        if case.name == "ds-flat-records-hex" {
            let hex = String::from_utf8(outputs[0].clone()).unwrap();
            assert!(hex.contains(":0110030001EB\n:0110080002E5\n"));
        }
        if case.name == "align-flat-records-hex" {
            let hex = String::from_utf8(outputs[0].clone()).unwrap();
            assert!(hex.contains(":0110000001EE\n:0110100002DD\n"));
        }
        if matches!(
            case.name.as_str(),
            "6502-region-after-switch" | "68020-region-high-control"
        ) {
            assert_eq!(outputs[0], b":020000040012E8\n:01000000AA55\n:00000001FF\n");
        }
    }
}

fn fnv1a64(bytes: &[u8]) -> u64 {
    fnv1a64_update(0xcbf29ce484222325, bytes)
}

#[test]
#[ignore = "fresh native layout and comparative timing; requires configured FS-UAE"]
fn native_layout_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    let image = if let Some(path) = std::env::var_os("OPFORGE_LAYOUT_IMAGE") {
        fs::read(path).unwrap()
    } else {
        let build = build_native_packages(
            &engine::build_default_asm_registry(),
            &dir.join("native"),
            &root.join("native/motorola68000/amigaos/main.asm"),
            &EmbedSelection::Targets(vec!["68020".into()]),
        )
        .unwrap();
        super::compact_cli_input::assemble_cli(&root, &build)
    };
    if let Some(path) = std::env::var_os("OPFORGE_LAYOUT_SAVE_IMAGE") {
        fs::write(path, &image).unwrap();
    }
    let selected = std::env::var("OPFORGE_LAYOUT_CASES").ok();
    let cases = cases();
    if let Some(names) = &selected {
        assert!(names
            .split(',')
            .all(|name| cases.iter().any(|case| case.name == name)));
    }
    let packages = test_family_packages(&["mos6502", "motorola68000"]);
    let mut failures = Vec::new();
    for case in cases.iter().filter(|case| {
        selected
            .as_ref()
            .is_none_or(|names| names.split(',').any(|name| name == case.name))
    }) {
        let oracle = oracle(&dir, case);
        let files = std::iter::once(OpforgeNativeCliGuestFile {
            relative_path: "entry.asm",
            bytes: case.source.as_bytes(),
        })
        .chain(
            packages
                .iter()
                .map(|(path, bytes)| OpforgeNativeCliGuestFile {
                    relative_path: path,
                    bytes,
                }),
        )
        .collect::<Vec<_>>();
        let paths: Vec<_> = case
            .outputs
            .iter()
            .map(|name| format!("Work/{name}"))
            .collect();
        let artifacts: Vec<_> = paths
            .iter()
            .zip(&oracle)
            .map(|(path, bytes)| OpforgeNativeCliExpectedArtifact {
                relative_path: path,
                rust_oracle: bytes,
            })
            .collect();
        let mut command = format!(
            "--cpu {} Work:entry.asm -P Work:cpu-support",
            case.initial_cpu()
        );
        for output in case.outputs.iter().filter(|name| !name.ends_with("hunk")) {
            command.push_str(&format!(
                " --{} Work:{output}",
                output.rsplit('.').next().unwrap()
            ));
        }
        let native = OpforgeNativeCliParityCase {
            name: &case.name,
            cpu_override: "68020",
            extra_assembly_defines: &[],
            source_override: Some(case.source.as_bytes()),
            command_template: Some(&command),
            package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
            extra_guest_files: &files,
            proof: if case.expected_error.is_some() {
                OpforgeNativeCliProof::ExpectedFailureWithDiagnostic
            } else {
                OpforgeNativeCliProof::ExactArtifacts(&artifacts)
            },
        };
        let result = run_prebuilt_compact_cli_case_from_env(&root, &native, &image);
        match result {
            Ok(FsUaeSmokeOutcome::Completed { runs })
                if runs.len() == 1
                    && runs[0].protocol_completed
                    && runs[0].exit_code
                        == Some(if case.expected_error.is_some() { 20 } else { 0 }) =>
            {
                eprintln!("LAYOUT_RESULT name={} source_fnv={:016x} source_bytes={} image_fnv={:016x} image_bytes={} exit={:?} seconds={:?} proof_verified=true", case.name, fnv1a64(case.source.as_bytes()), case.source.len(), fnv1a64(&image), image.len(), runs[0].exit_code, runs[0].start_to_done_host_seconds);
            }
            Ok(FsUaeSmokeOutcome::Completed { runs }) => failures.push(format!(
                "{}: invalid completion, {} runs",
                case.name,
                runs.len()
            )),
            Ok(FsUaeSmokeOutcome::Skipped(reason)) => {
                failures.push(format!("{}: skipped: {reason}", case.name))
            }
            Err(error) => {
                eprintln!("LAYOUT_FAILURE {}: {error}", case.name);
                failures.push(format!("{}: {error}", case.name));
            }
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}

#[test]
#[ignore = "fresh correctness-only pack breadth; requires configured FS-UAE and OPFORGE_LAYOUT_IMAGE"]
fn native_layout_pack_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let image = fs::read(
        std::env::var_os("OPFORGE_LAYOUT_IMAGE")
            .expect("OPFORGE_LAYOUT_IMAGE must name the frozen native CLI image"),
    )
    .unwrap();
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    let cases = pack_cases()
        .into_iter()
        .chain(pack_timing_cases())
        .map(|case| {
            let expected = oracle(&dir, &case).into_iter().next();
            super::native_source_cases::Case {
                name: case.name,
                cpu: "68020".into(),
                files: vec![("entry.asm", case.source)],
                expected,
            }
        })
        .collect::<Vec<_>>();
    assert_eq!(cases.len(), 20);
    super::native_source_cases::run(&root, &image, &cases);
}
