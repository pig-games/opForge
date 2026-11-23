//! Exact raw Hunk and placed-output parity for while through the default CLI.
use super::native_iterable_loops::{build_image, oracle, scratch};
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};

fn raw_hunk(cpu: &str) -> String {
    format!(".module entry\n.cpu {cpu}\n.section code,kind=code\n.while $<2\n.byte 1\n.endwhile\n.while 0\n.byte missing\n.endwhile\n.endsection\n.section data,kind=data\n.byte 7\n.endsection\n.output \"out.hunk\",format=hunk,sections=code,data\n.endmodule\n")
}

pub(super) fn hunk_oracle(dir: &Path, source: &str) -> Vec<u8> {
    let input = dir.join("entry.asm");
    let output = dir.join("out.hunk");
    fs::write(
        &input,
        source.replace("\"out.hunk\"", &format!("\"{}\"", output.display())),
    )
    .unwrap();
    let cli = Cli::parse_from(["opForge".to_string(), input.to_string_lossy().into_owned()]);
    let config = validate_cli(&cli).unwrap();
    run_with_validated_cli_with_context(&cli, &config).unwrap();
    fs::read(output).unwrap()
}

fn body(has_while: bool) -> &'static str {
    if has_while {
        ".while 0\n.byte missing\n.endwhile\n.byte 7\n"
    } else {
        ".byte 7\n"
    }
}

fn layout(cpu: &str, mode: u8, has_while: bool) -> String {
    let code = if mode == 3 {
        if has_while {
            "start .byte 7\n.while $-start<2\n.byte 7\n.endwhile\n"
        } else {
            "start .byte 7,7,7\n"
        }
    } else {
        body(has_while)
    };
    if mode == 3 {
        return format!(".module entry\n.cpu {cpu}\n.region rom_a,$1000,$1002\n.region rom_b,$1003,$10ff\n.section app_a\n{code}.endsection\n.section app_b\n.byte 8\n.endsection\n.place app_a in rom_a\n.place app_b in rom_b\n.endmodule\n.end\n");
    }
    assert!(matches!(mode, 2 | 4));
    let second_dep = if mode == 4 {
        format!(".module dep_b\n.cpu {cpu}\n.pub\n.section code_b,logical\nentry .block\n.byte 10\n.bend\n.endsection\n.endmodule\n")
    } else {
        String::new()
    };
    let second_map = if mode == 4 {
        ".use dep_b (entry) as right map { code_b -> app_b }\n"
    } else {
        ""
    };
    let second_section = if mode == 4 {
        ".section app_b\n.byte 8\n.word right.entry\n.endsection\n.place app_b in rom_b\n"
    } else {
        ""
    };
    let regions = if mode == 4 {
        ".region rom_a,$1000,$1003\n.region rom_b,$1004,$10ff\n"
    } else {
        ".region rom_a,$1000,$10ff\n"
    };
    format!(".module dep_a\n.cpu {cpu}\n.pub\n.section code_a,logical\nentry .block\n.byte 9\n.bend\n.endsection\n.endmodule\n{second_dep}.module entry\n.cpu {cpu}\n{regions}.use dep_a (entry) as left map {{ code_a -> app_a }}\n{second_map}.section app_a\n{code}.word left.entry\n.endsection\n.place app_a in rom_a\n{second_section}.endmodule\n")
}

// Retain runtime control and statement-time values in mapped concrete sections.
// Literal controls preserve the same section geometry and imported pointers.
fn mapped_state_layout(cpu: &str, mode: u8, runtime: bool) -> String {
    assert!(matches!(mode, 2 | 4));
    let mut source = layout(cpu, mode, false);
    let body = if runtime {
        "loop_start .byte 0\n.while $-loop_start<1\n.byte 1\n.endwhile\ncounter .var 2\nsnapshot .const counter\n.byte snapshot\ncounter += 1\n.byte counter,snapshot\n"
    } else {
        ".byte 0,1,2,3,2\n"
    };
    source = source.replace(
        ".section app_a\n.byte 7\n",
        &format!(".section app_a\n{body}"),
    );
    if mode == 4 {
        source = source.replace(
            ".region rom_a,$1000,$1003\n.region rom_b,$1004,$10ff",
            ".region rom_a,$1000,$1009\n.region rom_b,$100a,$10ff",
        );
        source = source.replace(
            ".section app_b\n.byte 8\n",
            if runtime {
                ".section app_b\n.byte counter\ncounter += 1\n.byte counter,snapshot\n"
            } else {
                ".section app_b\n.byte 3,4,2\n"
            },
        );
    }
    let tail = match (runtime, mode) {
        (true, 2) => "counter += 1\n.section app_a\n.byte counter,snapshot\n.endsection\n",
        (true, 4) => ".section app_a\n.byte counter,snapshot\n.endsection\n",
        (false, _) => ".section app_a\n.byte 4,2\n.endsection\n",
        _ => unreachable!(),
    };
    let end = source.rfind(".endmodule\n").unwrap();
    source.insert_str(end, tail);
    source
}

#[test]
fn native_while_layouts_rust_oracles() {
    let dir = scratch();
    for cpu in ["68020", "6502"] {
        let image = hunk_oracle(&dir.0, &raw_hunk(cpu));
        let parts = hunk::segments(&image).unwrap();
        assert_eq!(parts.len(), 2);
        assert_eq!(parts[0].kind, 0x3e9);
        assert_eq!(parts[0].payload, [1, 1, 1, 0]);
        assert_eq!(parts[1].kind, 0x3ea);
        assert_eq!(parts[1].payload, [7, 0, 0, 0]);
        for mode in [2, 3, 4] {
            let accepted = oracle(&dir.0, &layout(cpu, mode, false)).unwrap();
            let with_while = oracle(&dir.0, &layout(cpu, mode, true)).unwrap();
            assert_eq!(
                with_while, accepted,
                "{cpu}/mode{mode}: loop and control output"
            );
        }
        for mode in [2, 4] {
            let literal = oracle(&dir.0, &mapped_state_layout(cpu, mode, false)).unwrap();
            let runtime = oracle(&dir.0, &mapped_state_layout(cpu, mode, true)).unwrap();
            assert_eq!(
                runtime, literal,
                "{cpu}/mode{mode}: mapped runtime state and literal control"
            );
        }
    }
}

pub(super) fn native_case(
    root: &Path,
    image: &[u8],
    name: &str,
    source: &str,
    command: &str,
    expected: &[u8],
    rejected: bool,
) {
    let files = [OpforgeNativeCliGuestFile {
        relative_path: "entry.asm",
        bytes: source.as_bytes(),
    }];
    let output = if command.contains("--hunk") {
        "Work/out.hunk"
    } else {
        "Work/out.bin"
    };
    let case = OpforgeNativeCliParityCase {
        name,
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(source.as_bytes()),
        command_template: Some(command),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: if rejected {
            OpforgeNativeCliProof::ExpectedFailureWithDiagnostic
        } else {
            OpforgeNativeCliProof::ExactArtifact {
                relative_path: output,
                rust_oracle: expected,
            }
        },
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(root, &case, image).unwrap();
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("fresh real-native completion required");
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].protocol_completed);
    assert_eq!(runs[0].success, !rejected);
    assert_eq!(runs[0].exit_code, Some(if rejected { 20 } else { 0 }));
    eprintln!(
        "WHILE_LAYOUT name={name} rejected={rejected} source_bytes={} output_bytes={} seconds={:?} image_bytes={}",
        source.len(), expected.len(), runs[0].start_to_done_host_seconds, image.len()
    );
}

#[test]
#[ignore = "requires FS-UAE; exact whole-Hunk and mapped-output while controls"]
fn native_while_layouts_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_WHILE_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let cpus = std::env::var("OPFORGE_WHILE_LAYOUT_CPUS").unwrap_or_else(|_| "68020,6502".into());
    let selection = std::env::var("OPFORGE_WHILE_LAYOUT_CASES")
        .unwrap_or_else(|_| "raw-hunk,mode2,mode3,mode4,mapped-state2,mapped-state4".into());
    let selected = selection.split(',').map(str::trim).collect::<Vec<_>>();
    for case in &selected {
        assert!(
            matches!(
                *case,
                "raw-hunk" | "mode2" | "mode3" | "mode4" | "mapped-state2" | "mapped-state4"
            ),
            "unknown while layout selector {case}"
        );
    }
    let mut attempted = 0;
    let mut failures = Vec::new();
    let mut flat_cases = Vec::new();
    for cpu in cpus.split(',').map(str::trim) {
        assert!(matches!(cpu, "68020" | "6502"), "unknown fixture CPU {cpu}");
        if selected.contains(&"raw-hunk") {
            attempted += 1;
            if std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                let source = raw_hunk(cpu);
                let expected = hunk_oracle(&dir.0, &source);
                native_case(
                    &root,
                    &image,
                    "while-raw-hunk",
                    &source,
                    "Work:entry.asm --hunk Work:out.hunk",
                    &expected,
                    false,
                );
            }))
            .is_err()
            {
                failures.push(format!("{cpu}/while-raw-hunk"));
            }
        }
        for mode in [2, 3, 4] {
            if !selected.contains(&format!("mode{mode}").as_str()) {
                continue;
            }
            for has_while in [false, true] {
                let name = format!(
                    "while-mode{mode}-{}",
                    if has_while { "positive" } else { "control" }
                );
                attempted += 1;
                // Retain each preparation failure and continue constructing the
                // other cases. The shared breadth runner attempts every prepared
                // case with its own fresh protocol and live Rust artifact oracle.
                match std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                    let source = layout(cpu, mode, has_while);
                    let expected = oracle(&dir.0, &source).unwrap();
                    super::native_source_cases::Case {
                        name: format!("{name}-{cpu}"),
                        cpu: cpu.into(),
                        files: vec![("entry.asm", source)],
                        expected: Some(expected),
                    }
                })) {
                    Ok(case) => flat_cases.push(case),
                    Err(_) => failures.push(format!("{cpu}/{name}/oracle")),
                }
            }
        }
        for mode in [2, 4] {
            if !selected.contains(&format!("mapped-state{mode}").as_str()) {
                continue;
            }
            for runtime in [false, true] {
                let name = format!(
                    "mapped-state{mode}-{}-{cpu}",
                    if runtime { "runtime" } else { "literal" }
                );
                attempted += 1;
                match std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                    let source = mapped_state_layout(cpu, mode, runtime);
                    let expected = oracle(&dir.0, &source).unwrap();
                    super::native_source_cases::Case {
                        name: name.clone(),
                        cpu: cpu.into(),
                        files: vec![("entry.asm", source)],
                        expected: Some(expected),
                    }
                })) {
                    Ok(case) => flat_cases.push(case),
                    Err(_) => failures.push(format!("{name}/oracle")),
                }
            }
        }
    }
    if !flat_cases.is_empty()
        && std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            super::native_source_cases::run(&root, &image, &flat_cases);
        }))
        .is_err()
    {
        failures.push("mapped-output batch (see case results)".into());
    }
    assert!(attempted > 0, "while layout selection must attempt a case");
    assert!(
        failures.is_empty(),
        "while layout cases failed: {failures:?}; all selected cases were attempted"
    );
}
