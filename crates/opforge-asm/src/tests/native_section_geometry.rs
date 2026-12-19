//! Section placement is shared by flat output, mapped source replay and Hunk output.
use super::native_iterable_loops::{oracle_with_module_roots, scratch};
use super::native_source_cases::Case;
use super::*;

fn flat_cases() -> Vec<Case> {
    let mut cases = vec![Case {
        name: "section-geometry-raw-origin-scalar-arithmetic".into(),
        cpu: "68020".into(),
        files: vec![(
            "entry.asm",
            ".module main\n.cpu 68020\n.org $1200\nbase\n.long base+5,base*2,base-3\n.byte $77\n.long $-base\n.endmodule\n".into(),
        ), ("library/unused.asm", ".module unused\n.cpu 68020\n.endmodule\n".into())],
        expected: Some(vec![0, 0, 0x12, 5, 0, 0, 0x24, 0, 0, 0, 0x11, 0xfd, 0x77, 0, 0, 0, 13]),
    }];
    for (name, body, tail) in [
        (
            "mapped-before-concrete-shrinking-conditional",
            ".if $<4\n.byte $aa,$bb,$cc,$dd\n.else\n.byte $55\n.endif\n.word $\n.byte 7\n",
            vec![0x55, 0, 7, 7],
        ),
        (
            "mapped-before-concrete-growing-counted-loop",
            ".for ($<4 ? 1 : 3)\n.byte $5a\n.endfor\n.word $\n",
            vec![0x5a, 0x5a, 0x5a, 0, 9],
        ),
    ] {
        let mut expected = vec![1, 2, 3, 4, 0, 6];
        expected.extend(tail);
        cases.push(Case {
            name: format!("section-geometry-{name}"),
            cpu: "68020".into(),
            files: vec![
                ("entry.asm", ".module main\n.cpu 68020\n.use provider map { logical -> code }\n.region ram,0,$ffff\n.section code,kind=code\n.byte 1,2,3,4\n.word provider.anchor\n.endsection\n.place code in ram\n.endmodule\n".into()),
                ("library/provider.asm", format!(".module provider\n.cpu 68020\n.pub\n.section logical,kind=code,logical\nanchor .block\n{body}.bend\n.endsection\n.endmodule\n")),
            ],
            expected: Some(expected),
        });
    }
    // A provisional mapped extent must not leave a hole or move later sections.
    let shrinking = &mut cases[1];
    shrinking.files[0].1 = shrinking.files[0].1.replace(
        ".place code in ram\n.endmodule",
        ".section data,kind=data\n.word $,scratch\n.endsection\n.section bss,kind=bss,align=4\nscratch .res byte,1\n.endsection\n.place code in ram\n.place data in ram\n.place bss in ram\n.endmodule",
    );
    shrinking.expected.as_mut().unwrap().extend([0, 10, 0, 16]);
    for cpu in ["6502", "68020"] {
        for base in [0, 0x1000] {
            let address = base + 6u32;
            let address_bytes = if cpu == "6502" {
                address.to_le_bytes()
            } else {
                address.to_be_bytes()
            };
            let mut expected = vec![0x11, 0x22];
            expected.extend(address_bytes);
            expected.push(0x77);
            expected.extend(address_bytes);
            cases.push(Case {
                name: format!("section-geometry-mapped-long-{cpu}-{base:x}"),
                cpu: cpu.into(),
                files: vec![
                    ("entry.asm", format!(".module main\n.cpu {cpu}\n.use provider as worker map {{ code -> app }}\n.region image, ${base:x}, $1fff\n.section app,kind=code\n.byte $11,$22\n.long worker.entry\n.endsection\n.place app in image\n.endmodule\n")),
                    ("library/provider.asm", format!(".module provider\n.cpu {cpu}\n.pub\n.section code,kind=code,logical\ndead .block\n.byte $dd,$ee\n.bend\nentry .block\n.byte $77\n.emit long, entry\n.bend\n.endsection\n.endmodule\n")),
                ],
                expected: Some(expected),
            });
        }
    }
    cases
}

const REOPENED: &str = r#".module main
.cpu 68020
.section data,kind=data,align=4
payload
.byte $11
.align 4
.byte $22
.endsection
.section bss,kind=bss,align=8
.res byte,1
.align 8
scratch .res byte,3
.endsection
.section code,kind=code,align=8
entry
.long payload*2,scratch*2
.long finish-entry
finish
.endsection
.section data,kind=data,align=4
.byte $33
.endsection
.section code,kind=code,align=8
.word $beef
.align 4
.endsection
.region ram,$1000,$1fff
.place code in ram
.place data in ram
.place bss in ram
.output "build/geometry.bin",format=bin,sections=code,data
.endmodule
"#;

fn reopened_hunk_source() -> String {
    REOPENED
        .replace("payload*2,scratch*2", "payload+1,scratch+2")
        .replace(
            "geometry.bin\",format=bin,sections=code,data",
            "geometry.hunk\",format=hunk,sections=code,data,bss",
        )
}

fn reopened_bin_source() -> String {
    // Native flat selections still require physical declaration order. Keep the
    // data-first geometry above for Hunk's independent serialization-order test.
    let start = REOPENED.find(".section code,kind=code,align=8\n").unwrap();
    let end = start + REOPENED[start..].find(".endsection\n").unwrap() + ".endsection\n".len();
    let code = &REOPENED[start..end];
    REOPENED.replacen(code, "", 1).replacen(
        ".section data,kind=data,align=4\n",
        &format!("{code}.section data,kind=data,align=4\n"),
        1,
    )
}

fn artifact_oracle(source: &str, output: &str) -> Vec<u8> {
    artifacts_oracle(source, &[output]).pop().unwrap()
}

fn artifacts_oracle(source: &str, outputs: &[&str]) -> Vec<Vec<u8>> {
    use clap::Parser;
    use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};
    let dir = scratch();
    fs::create_dir(dir.0.join("build")).unwrap();
    fs::write(dir.0.join("entry.asm"), source).unwrap();
    let mut args = vec![
        "opforge".to_owned(),
        dir.0.join("entry.asm").to_string_lossy().into_owned(),
    ];
    if let Some(listing) = outputs.iter().find(|path| path.ends_with(".lst")) {
        args.push("--list".into());
        args.push(dir.0.join(listing).to_string_lossy().into_owned());
    }
    let cli = Cli::parse_from(args);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.0.clone());
    run_with_validated_cli_with_context(&cli, &config).unwrap();
    outputs
        .iter()
        .map(|path| {
            let mut bytes = fs::read(dir.0.join(path))
                .unwrap_or_else(|err| panic!("read Rust artifact {path}: {err}"));
            if path.ends_with(".lst") {
                let title_end = bytes.iter().position(|&byte| byte == b'\n').unwrap();
                assert!(bytes[..title_end].starts_with(b"opForge Assembler v"));
                bytes.splice(
                    ..title_end,
                    b"opForge Assembler | native | BS54".iter().copied(),
                );
            }
            bytes
        })
        .collect()
}

#[test]
#[ignore = "requires FS-UAE and an explicitly supplied current compact CLI image"]
fn native_mixed_flat_and_hunk_outputs_fs_uae() {
    const BIN: &str = "build/out.bin";
    const HUNK: &str = "build/out.hunk";
    const PRG: &str = "build/out.prg";
    const LISTING: &str = "build/out.lst";
    const EXPORTED_CODE: &str = "build/sections/code.bin";
    const EXPORTED_DATA: &str = "build/sections/data.bin";
    const ADDRESSED_BIN: &str = "build/addressed.bin";
    const AUTOMATIC_BIN: &str = "entry-1000.bin";
    const ADDRESSED_HEX: &str = "build/addressed.hex";
    let mut inputs = Vec::new();
    for cpu in ["6502", "68020"] {
        let instruction = if cpu == "68020" {
            "    move.l #payload,d0\n"
        } else {
            ""
        };
        let body = format!(
            ".module main\n.cpu {cpu}\n.region ram,$1000,$1fff\n\
             .section code,kind=code\n.byte $11,$22\n.long payload\n{instruction}.endsection\n\
             .section data,kind=data\n.byte $33\npayload .byte $77\n.endsection\n"
        );
        for (name, outputs, spare, listing) in [
            ("bin-only", &[BIN][..], false, false),
            ("hunk-only", &[HUNK][..], false, false),
            ("mixed-bin-first", &[BIN, HUNK][..], false, false),
            ("mixed-hunk-first", &[HUNK, BIN][..], false, false),
            (
                "mixed-prg-exports",
                &[PRG, EXPORTED_CODE, HUNK, EXPORTED_DATA][..],
                false,
                false,
            ),
            ("mixed-flat-section", &[HUNK, BIN][..], true, false),
            (
                "mixed-listed-flat-section",
                &[BIN, HUNK, LISTING][..],
                true,
                true,
            ),
        ] {
            let mut source = body.clone();
            let flat_sections = if spare {
                source.push_str(".section spare,kind=data\n.emit long, payload\n.endsection\n");
                "code,data,spare"
            } else {
                "code,data"
            };
            source.push_str(&format!(".pack in ram : {flat_sections}\n"));
            for &path in outputs {
                if path == EXPORTED_CODE {
                    source.push_str(".exportsections dir=\"build/sections\",format=bin\n");
                }
                if [EXPORTED_CODE, EXPORTED_DATA, LISTING].contains(&path) {
                    continue;
                }
                let format = path.rsplit_once('.').unwrap().1;
                let sections = if path == HUNK {
                    "code,data"
                } else {
                    flat_sections
                };
                source.push_str(&format!(
                    ".output \"{path}\",format={format},sections={sections}\n"
                ));
            }
            source.push_str(".endmodule\n");
            let oracle = artifacts_oracle(&source, outputs);
            inputs.push((
                format!("mixed-output-{cpu}-{name}"),
                source,
                outputs,
                oracle,
                listing,
            ));
        }

        let metadata =
            format!(".meta.output.bin \"{ADDRESSED_BIN}:0ffe:1016\"\n.meta.output.fill \"aa\"\n");
        let raw = format!(
            ".module main\n.cpu {cpu}\n{metadata}.org $1000\n.byte $11,$22\n.long payload\n\
             {instruction}.byte $33\npayload .byte $77\n.endmodule\n"
        );
        let placed = format!("{body}{metadata}.pack in ram : code,data\n.endmodule\n");
        let code_start = body.find(".section code").unwrap();
        let data_start = body.find(".section data").unwrap();
        let automatic = format!(
            "{}{}{}.meta.output.bin\n.meta.output.bin \"\"\n\
             .pack in ram : code,data\n.endmodule\n",
            &body[..code_start],
            &body[data_start..],
            &body[code_start..data_start],
        );
        let sparse = format!(
            "{}{metadata}.region later,$1014,$1fff\n.place code in ram\n.place data in later\n.endmodule\n",
            body.replace(".region ram,$1000,$1fff", ".region ram,$1000,$100f"),
        );
        let hunk = format!(
            "{body}{metadata}.section tail,kind=data\n.emit long, payload\n.endsection\n\
             .section unplaced,kind=data\n.byte $ee\n.endsection\n\
             .pack in ram : code,data,tail\n.output \"{HUNK}\",format=hunk,sections=code,data\n.endmodule\n"
        );
        let hex = format!(".meta.output.hex \"{ADDRESSED_HEX}\"\n");
        let raw_hex = raw.replace(&metadata, &hex);
        let sparse_hex = sparse.replace(&metadata, &hex);
        let hunk_hex = hunk
            .replace(&metadata, &hex)
            .replace(".region ram,$1000,$1fff", ".region ram,$1000,$100f")
            .replace(
                ".pack in ram : code,data,tail",
                ".region later,$1014,$1fff\n.place code in ram\n.pack in later : data,tail",
            );
        let hunk_bin_hex = hunk_hex.replace(&hex, &format!("{metadata}{hex}"));
        for (name, source, outputs, listing) in [
            ("metadata-bin-raw", raw, &[ADDRESSED_BIN][..], false),
            ("metadata-bin-placed", placed, &[ADDRESSED_BIN][..], false),
            (
                "metadata-bin-automatic",
                automatic,
                &[AUTOMATIC_BIN][..],
                false,
            ),
            ("metadata-bin-sparse", sparse, &[ADDRESSED_BIN][..], false),
            (
                "metadata-bin-and-hunk",
                hunk.clone(),
                &[ADDRESSED_BIN, HUNK][..],
                false,
            ),
            (
                "metadata-bin-and-hunk-listed",
                hunk,
                &[ADDRESSED_BIN, HUNK, LISTING][..],
                true,
            ),
            ("metadata-hex-raw", raw_hex, &[ADDRESSED_HEX][..], false),
            (
                "metadata-hex-sparse",
                sparse_hex,
                &[ADDRESSED_HEX][..],
                false,
            ),
            (
                "metadata-hex-and-hunk",
                hunk_hex,
                &[ADDRESSED_HEX, HUNK][..],
                false,
            ),
            (
                "metadata-bin-hex-and-hunk",
                hunk_bin_hex,
                &[ADDRESSED_BIN, ADDRESSED_HEX, HUNK][..],
                false,
            ),
        ] {
            let oracle = artifacts_oracle(&source, outputs);
            inputs.push((
                format!("mixed-output-{cpu}-{name}"),
                source,
                outputs,
                oracle,
                listing,
            ));
        }
    }
    for case in flat_cases().into_iter().filter(|case| {
        case.name.starts_with("section-geometry-mapped-long-") && case.name.ends_with("-1000")
    }) {
        let mapped = format!("{}{}", case.files[0].1, case.files[1].1);
        let source = mapped.replacen(
            ".endmodule",
            &format!(".output \"{HUNK}\",format=hunk,sections=app\n.endmodule"),
            1,
        );
        let oracle = artifacts_oracle(&source, &[HUNK]);
        let segments = hunk::segments(&oracle[0]).unwrap();
        assert_eq!(segments[0].relocations, [(2, 0), (7, 0)]);
        inputs.push((
            format!("mixed-output-{}-mapped-two-fixups", case.cpu),
            source,
            &[HUNK][..],
            oracle,
            false,
        ));

        let source = mapped
            .replace(".long worker.entry", ".long worker.entry, payload")
            .replace(
                ".place app in image",
                ".section data,kind=data\npayload .byte $33\n.endsection\n.pack in image : app,data",
            )
            .replacen(
                ".endmodule",
                &format!(
                    ".output \"{BIN}\",format=bin,sections=app,data\n.output \"{HUNK}\",format=hunk,sections=app,data\n.endmodule"
                ),
                1,
            );
        let oracle = artifacts_oracle(&source, &[BIN, HUNK]);
        let segments = hunk::segments(&oracle[1]).unwrap();
        assert_eq!(segments[0].relocations, [(2, 0), (11, 0), (6, 1)]);
        inputs.push((
            format!("mixed-output-{}-mapped-three-fixups", case.cpu),
            source,
            &[BIN, HUNK][..],
            oracle,
            false,
        ));

        // Keep the root reference and the mapped field in distinct Hunk parts.
        // The provider still places its field after app's initialized prefix.
        let body = mapped
            .replace(
                ".section app,kind=code\n.byte $11,$22\n.long worker.entry",
                ".section front,kind=code\n.long worker.entry\n.endsection\n.section app,kind=code\n.byte $11,$22",
            )
            .replace(".place app in image", ".pack in image : front,app");
        for (name, outputs) in [
            ("mapped-hunk-only", &[HUNK][..]),
            ("mapped", &[BIN, HUNK][..]),
        ] {
            let directives = outputs
                .iter()
                .map(|path| {
                    let format = path.rsplit_once('.').unwrap().1;
                    format!(".output \"{path}\",format={format},sections=front,app\n")
                })
                .collect::<String>();
            let source = body.replacen(".endmodule", &format!("{directives}.endmodule"), 1);
            let oracle = artifacts_oracle(&source, outputs);
            inputs.push((
                format!("mixed-output-{}-{name}", case.cpu),
                source,
                outputs,
                oracle,
                false,
            ));
        }
    }
    let packages = crate::native_package_build::test_family_packages(&["mos6502", "motorola68000"]);
    let files: Vec<_> = std::iter::once(OpforgeNativeCliGuestFile {
        relative_path: "build/.keep",
        bytes: b"",
    })
    .chain(
        packages
            .iter()
            .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
                relative_path,
                bytes,
            }),
    )
    .collect();
    let paths: Vec<Vec<_>> = inputs
        .iter()
        .map(|(_, _, outputs, _, _)| outputs.iter().map(|path| format!("Work/{path}")).collect())
        .collect();
    let artifacts: Vec<Vec<_>> = inputs
        .iter()
        .zip(&paths)
        .map(|((_, _, _, oracle, _), paths)| {
            paths
                .iter()
                .zip(oracle)
                .map(
                    |(relative_path, rust_oracle)| OpforgeNativeCliExpectedArtifact {
                        relative_path,
                        rust_oracle,
                    },
                )
                .collect()
        })
        .collect();
    let all_files: Vec<Vec<_>> = inputs
        .iter()
        .map(|(_, source, _, _, _)| {
            std::iter::once(OpforgeNativeCliGuestFile {
                relative_path: "entry.asm",
                bytes: source.as_bytes(),
            })
            .chain(files.iter().copied())
            .collect()
        })
        .collect();
    let cases: Vec<_> = inputs
        .iter()
        .zip(&artifacts)
        .zip(&all_files)
        .map(
            |(((name, source, _, _, listing), artifacts), guest_files)| {
                OpforgeNativeCliParityCase {
                    name,
                    cpu_override: "68020",
                    extra_assembly_defines: &[],
                    source_override: Some(source.as_bytes()),
                    command_template: Some(if *listing {
                        "Work:entry.asm -P Work:cpu-support --list Work:build/out.lst"
                    } else {
                        "Work:entry.asm -P Work:cpu-support"
                    }),
                    package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
                    extra_guest_files: guest_files,
                    proof: OpforgeNativeCliProof::ExactArtifacts(artifacts),
                }
            },
        )
        .collect();
    let image = fs::read(
        std::env::var_os("OPFORGE_SECTION_GEOMETRY_IMAGE")
            .expect("set OPFORGE_SECTION_GEOMETRY_IMAGE to the candidate executable"),
    )
    .unwrap();
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let results = run_prebuilt_compact_cli_breadth_from_env(&root, &cases, &image, cases.len())
        .expect("fresh mixed-output comparison");
    assert_eq!(results.len(), cases.len());
    let mut failures = Vec::new();
    for (case, result) in cases.iter().zip(results) {
        match result.run {
            Some(run)
                if result.error.is_none()
                    && run.protocol_completed
                    && run.success
                    && run.exit_code == Some(0) =>
            {
                eprintln!("{}: fresh exact artifacts", case.name);
            }
            Some(run) => failures.push(format!(
                "{}: completion={} exit={:?}, error={:?}\n{}\n{}",
                case.name,
                run.protocol_completed,
                run.exit_code,
                result.error,
                run.stdout,
                run.stderr
            )),
            None => failures.push(format!("{}: {:?}", case.name, result.error)),
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}

fn shrinking_hunk() -> (String, Vec<u8>) {
    let case = flat_cases().remove(1);
    let source = format!("{}{}", case.files[0].1, case.files[1].1)
        .replace(
            ".byte 1,2,3,4\n.word provider.anchor",
            ".byte 1,2\n.long provider.anchor",
        )
        .replace(".word $,scratch", ".byte $33")
        .replace(".word $\n", ".word $-anchor\n")
        .replacen(
            ".endmodule",
            ".output \"build/shrink.hunk\",format=hunk,sections=code,data,bss\n.endmodule",
            1,
        );
    let hunk = artifact_oracle(&source, "build/shrink.hunk");
    let segments = hunk::segments(&hunk).unwrap();
    assert_eq!(segments.len(), 3);
    assert_eq!(segments[0].payload, [1, 2, 0, 0, 0, 6, 0x55, 0, 1, 7, 0, 0]);
    assert_eq!(segments[0].relocations, [(2, 0)]);
    assert_eq!(
        segments[0].reserved_bytes, 12,
        "discard provisional mapped high-water extent"
    );
    assert_eq!(segments[1].payload, [0x33, 0, 0, 0]);
    assert_eq!(segments[1].reserved_bytes, 4);
    assert_eq!(segments[2].kind, 0x3eb);
    assert_eq!(segments[2].reserved_bytes, 4);
    (source, hunk)
}

fn reopened_oracle() -> (Vec<u8>, Vec<u8>) {
    // Flat scalar arithmetic and affine Hunk addresses share section geometry.
    let binary = artifact_oracle(&reopened_bin_source(), "build/geometry.bin");
    // Rust also accepts the original data-first BIN request. Native's existing
    // physical-contiguity restriction rejects that output; it is not a positive
    // parity case. Retain its live Rust behavior without another emulator boot.
    assert_eq!(artifact_oracle(REOPENED, "build/geometry.bin"), binary);
    let hunk = artifact_oracle(&reopened_hunk_source(), "build/geometry.hunk");
    assert_eq!(
        binary,
        [
            0, 0, 0x20, 0x20, 0, 0, 0x20, 0x40, 0, 0, 0, 12, 0xbe, 0xef, 0, 0, 0x11, 0, 0, 0, 0x22,
            0x33
        ]
    );
    let segments = hunk::segments(&hunk).unwrap();
    assert_eq!(segments.len(), 3);
    assert_eq!(
        segments[0].payload,
        [0, 0, 0, 1, 0, 0, 0, 10, 0, 0, 0, 12, 0xbe, 0xef, 0, 0]
    );
    assert_eq!(segments[0].relocations, [(0, 1), (4, 2)]);
    assert_eq!(segments[1].payload, [0x11, 0, 0, 0, 0x22, 0x33, 0, 0]);
    assert!(segments[1].relocations.is_empty());
    assert_eq!(segments[2].kind, 0x3eb);
    assert_eq!(segments[2].reserved_bytes, 12);
    assert!(segments[2].payload.is_empty());
    (binary, hunk)
}

fn high_slot_hunk() -> (String, Vec<u8>) {
    const OUTPUT: &str = "build/section-capacity.hunk";
    let mut source = String::from(".module main\n.cpu 68020\n.region rom,$1000,$1fff\n");
    // Reserve the low source IDs, then emit the full 16 Hunk parts. The
    // relocation's target is source slot 31 and emitted segment 15.
    for slot in 0..16 {
        source.push_str(&format!(".section spare{slot},kind=code\n.endsection\n"));
    }
    let sections = (0..16)
        .map(|part| format!("part{part}"))
        .collect::<Vec<_>>();
    for (slot, name) in sections.iter().enumerate() {
        let body = match slot {
            0 => ".long endpoint".into(),
            15 => "endpoint: .byte 16".into(),
            _ => format!(".byte {slot}"),
        };
        source.push_str(&format!(".section {name},kind=code\n{body}\n.endsection\n"));
    }
    let names = sections.join(",");
    source.push_str(&format!(
        ".pack in rom : {names}\n.output \"{OUTPUT}\",format=hunk,sections={names}\n.endmodule\n"
    ));
    let bytes = artifact_oracle(&source, OUTPUT);
    let segments = hunk::segments(&bytes).unwrap();
    assert_eq!(segments.len(), 16);
    assert_eq!(segments[0].relocations, [(0, 15)]);
    assert_eq!(segments[15].payload, [16, 0, 0, 0]);
    (source, bytes)
}

#[test]
fn native_section_geometry_rust_oracles() {
    for case in flat_cases() {
        let dir = scratch();
        fs::create_dir(dir.0.join("library")).unwrap();
        for (relative, contents) in &case.files {
            fs::write(dir.0.join(relative), contents).unwrap();
        }
        assert_eq!(
            oracle_with_module_roots(&dir.0, &case.files[0].1, &["library"])
                .unwrap_or_else(|error| panic!("{}: {error}", case.name)),
            case.expected.unwrap(),
            "{}",
            case.name
        );
    }
    reopened_oracle();
    shrinking_hunk();
    high_slot_hunk();
}

#[test]
#[ignore = "requires FS-UAE and an explicitly supplied current compact CLI image"]
fn native_section_geometry_exact_artifacts() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let image = fs::read(
        std::env::var_os("OPFORGE_SECTION_GEOMETRY_IMAGE")
            .expect("set OPFORGE_SECTION_GEOMETRY_IMAGE to the candidate executable"),
    )
    .unwrap();
    let packages = crate::native_package_build::test_family_packages(&["mos6502", "motorola68000"]);
    let package_files = packages
        .iter()
        .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
            relative_path,
            bytes,
        })
        .collect::<Vec<_>>();
    let cases = flat_cases();
    let (binary, hunk) = reopened_oracle();
    let (shrinking_source, shrinking_hunk) = shrinking_hunk();
    let (high_slot_source, high_slot_hunk) = high_slot_hunk();
    let mut failures = Vec::new();
    for reference in [false, true] {
        let suffix = if reference {
            " --reference-modules"
        } else {
            ""
        };
        // Keep running the other route and Hunk control after any failed batch.
        if std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            super::native_source_cases::run_discovery_batch_command_with_packages(
                &root,
                &image,
                &cases,
                3,
                &format!(
                    "Work:entry.asm --bin Work:out.bin -M Work:library -P Work:cpu-support{suffix}"
                ),
                &package_files,
            );
        }))
        .is_err()
        {
            failures.push(format!("flat controls reference={reference}"));
        }
        for (format, source, path, oracle) in [
            (
                "bin",
                reopened_bin_source(),
                "Work/build/geometry.bin",
                &binary,
            ),
            (
                "hunk",
                reopened_hunk_source(),
                "Work/build/geometry.hunk",
                &hunk,
            ),
            (
                "shrinking-hunk",
                shrinking_source.clone(),
                "Work/build/shrink.hunk",
                &shrinking_hunk,
            ),
            (
                "high-slot-hunk",
                high_slot_source.clone(),
                "Work/build/section-capacity.hunk",
                &high_slot_hunk,
            ),
        ] {
            let command = format!("Work:entry.asm -P Work:cpu-support{suffix}");
            let files = [
                OpforgeNativeCliGuestFile {
                    relative_path: "entry.asm",
                    bytes: source.as_bytes(),
                },
                OpforgeNativeCliGuestFile {
                    relative_path: "build/.keep",
                    bytes: b"",
                },
            ]
            .into_iter()
            .chain(package_files.iter().copied())
            .collect::<Vec<_>>();
            let case = OpforgeNativeCliParityCase {
                name: format,
                cpu_override: "68020",
                extra_assembly_defines: &[],
                source_override: Some(source.as_bytes()),
                command_template: Some(&command),
                package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
                extra_guest_files: &files,
                proof: OpforgeNativeCliProof::ExactArtifact {
                    relative_path: path,
                    rust_oracle: oracle,
                },
            };
            match run_prebuilt_compact_cli_case_from_env(&root, &case, &image) {
                Ok(FsUaeSmokeOutcome::Completed { runs })
                    if runs.len() == 1
                        && runs[0].protocol_completed
                        && runs[0].success
                        && runs[0].exit_code == Some(0) => {}
                Ok(FsUaeSmokeOutcome::Completed { runs }) => failures.push(format!(
                    "reopened {format} reference={reference}: {:?}",
                    runs.iter()
                        .map(|run| (
                            run.protocol_completed,
                            run.exit_code,
                            &run.stdout,
                            &run.stderr
                        ))
                        .collect::<Vec<_>>()
                )),
                Ok(FsUaeSmokeOutcome::Skipped(reason)) | Err(reason) => {
                    failures.push(format!("reopened {format} reference={reference}: {reason}"))
                }
            }
        }
    }
    assert!(
        failures.is_empty(),
        "section geometry failures: {failures:?}"
    );
}
