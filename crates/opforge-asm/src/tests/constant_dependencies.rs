//! Production reference regressions for immutable absolute dependency resolution.
use super::*;

fn bytes(source: &str) -> Vec<u8> {
    let assembler = run_passes(&source.lines().collect::<Vec<_>>());
    assembler
        .image()
        .entries()
        .unwrap()
        .into_iter()
        .map(|(_, byte)| byte)
        .collect()
}

#[test]
fn constant_dependencies_mixed_definition_forms() {
    assert_eq!(
        bytes("first = second+1\nsecond .const third+1\nthird = 7\n.byte first,second,third"),
        [9, 8, 7]
    );
}

#[test]
fn constant_dependencies_forward_typed_immutable_aliases() {
    assert_eq!(bytes("Info .struct\nvalue .byte ?\n.endstruct\nfirst .const second\nsecond .const third\nthird .const Info {value:later}\nlater .const 66\n.byte first.value,second.value,third.value"), [66,66,66]);
    assert_eq!(bytes("Info .struct\nvalue .byte ?\n.endstruct\nfirst .const second\nsecond .const {7,8}\n.byte first[1]"), [8]);
    // Ordinary scalar forward aliases retain their existing semantics.
    assert_eq!(
        bytes("first .const second\nsecond .const 66\n.byte first"),
        [66]
    );
    assert_eq!(bytes("first .const second/2\nremainder .const second%2\nsecond .const -5\n.byte first&255,remainder&255"), [254,255]);
}

#[test]
fn constant_dependencies_typed_snapshots_remain_source_ordered() {
    assert_eq!(bytes("Info .struct\nvalue .byte ?\n.endstruct\nvariable := 7\nsaved .const Info {value:variable}\nvariable := 9\n.byte saved.value,variable"), [7,9]);
    assert_eq!(bytes("Info .struct\nvalue .byte ?\n.endstruct\n.org 3\nsaved .const Info {value:$}\n.byte 0,saved.value"), [0,3]);
    // Struct declarations have no defaults: literal fields are mandatory.
    for body in [
        "Info .struct\nvalue .byte ?\n.endstruct\nfirst .const second\nsecond .const Info {}\n.byte first.value",
        "Info .struct\nvalue .byte 7\n.endstruct",
    ] {
        let assembler = run_pass1(&body.lines().collect::<Vec<_>>());
        assert!(assembler.diagnostics.iter().any(|d| d.severity == Severity::Error), "unsupported struct default accepted: {body}");
    }
}

#[test]
fn constant_dependencies_forward_typed_alias_retains_imported_block() {
    let source = ".module provider\n.pub\nroutine .block\nInfo .struct\nvalue .byte ?\n.endstruct\nsaved1 .const later\nlater .const Info {value:66}\n.byte 11\n.bend\nunused .block\n.byte 99\n.bend\n.endmodule\n.module app\n.use provider as lib\ncopy .const lib.routine.saved1\n.byte copy.value,provider.routine.saved1.value\n.endmodule";
    assert_eq!(bytes(source), [11, 66, 66]);
}

#[test]
fn constant_dependencies_forward_typed_alias_errors_are_not_placeholders() {
    for body in [
        "first .const second\nsecond .const first\n.byte first.value",
        "first .const missing\n.byte first.value",
        "Info .struct\nvalue .byte ?\n.endstruct\nfirst .const second\nsecond .const Info {value:missing}\n.byte first.value",
        "Info .struct\nvalue .byte ?\n.endstruct\nfirst .const second\nsecond .var Info {value:66}\n.byte first.value",
        "Info .struct\nvalue .byte ?\n.endstruct\nfirst .const second\nsecond .const Info {value:$}\n.byte first.value",
    ] {
        for body in [body.to_owned(), format!(".module main\n{body}\n.endmodule")] {
            let mut assembler = run_pass1(&body.lines().collect::<Vec<_>>());
            if !assembler.diagnostics.iter().any(|diagnostic| diagnostic.severity == Severity::Error) {
                let lines = body.lines().map(str::to_owned).collect::<Vec<_>>();
                let mut output = Vec::new();
                let mut listing = ListingWriter::new(&mut output, false);
                let _ = assembler.pass2(&lines, &mut listing);
            }
            assert!(assembler.diagnostics.iter().any(|diagnostic| diagnostic.severity == Severity::Error), "invalid alias accepted: {body}");
        }
    }
}

#[test]
fn constant_dependencies_refresh_instruction_width_and_labels() {
    assert_eq!(bytes(".cpu m6502\n.org $1000\naddress = base+offset\nbase = page<<8\npage = 2\noffset = 4\nstart:\n lda address\nfinish:\n.word finish,start,finish-start"),
        [0xad,4,2,3,0x10,0,0x10,3,0]);
}

#[test]
fn constant_dependencies_keep_block_bindings_separate() {
    assert_eq!(bytes("left .block\nfirst = later+1\nlater = seed+1\nseed = 2\n.byte first\n.endblock\nright .block\nfirst .const later+2\nlater = seed+1\nseed = 6\n.byte first\n.endblock"), [4,9]);
}

#[test]
fn constant_dependencies_resolve_import_alias_in_definition_scope() {
    assert_eq!(bytes(".module library\n.pub\nvalue = seed+1\nseed = root+1\nroot = 5\n.endmodule\n.module consumer\n.use library as lib\nresult = lib.value+1\n.byte result\n.endmodule"), [8]);
}

#[test]
fn constant_dependencies_ignore_inactive_definitions() {
    assert_eq!(
        bytes(".if 0\nfirst = absent+1\n.endif\nfirst = second+1\nsecond = 4\n.byte first"),
        [5]
    );
}

#[test]
fn constant_dependencies_preserve_mutable_snapshots_and_layout_values() {
    assert_eq!(bytes(".org $1000\ntrigger = next+1\nnext = last+1\nlast = 1\nvariable := 3\nsaved = variable+1\nvariable := 8\n.byte saved,variable\nposition = $\n.word position\nvals .const {10,20,30}\n.byte vals[2]"), [4,8,2,0x10,30]);
}

#[test]
fn constant_dependencies_reject_cycles() {
    for body in [
        "left = right+1\nright = left+1",
        "left = $+right\nright = left",
        "self = self+1",
    ] {
        let assembler = run_pass1(&body.lines().collect::<Vec<_>>());
        assert!(
            assembler
                .diagnostics
                .iter()
                .any(|diagnostic| diagnostic.severity == Severity::Error),
            "cycle accepted: {body}"
        );
    }
}

#[test]
fn constant_dependencies_forward_scalar_loop_counts() {
    for cpu in ["m6502", "m68000", "m68020"] {
        assert_eq!(
            bytes(&format!(
                ".cpu {cpu}\n.for count\n.byte 7\n.endfor\ncount = 2"
            )),
            [7, 7]
        );
        assert_eq!(
            bytes(&format!(
                ".cpu {cpu}\n.bfor count\n.byte 9\n.endfor\ncount = base+1\nbase = 1"
            )),
            [9, 9]
        );
    }
}

#[test]
fn constant_dependencies_forward_count_nested_loops() {
    assert_eq!(
        bytes(".for outer\n.for inner\n.byte 3\n.endfor\n.endfor\nouter = 2\ninner = 2"),
        [3, 3, 3, 3]
    );
    assert_eq!(
        bytes(".for 2\n.for inner\n.byte 4\n.endfor\n.endfor\ninner = 2"),
        [4, 4, 4, 4]
    );
}

#[test]
fn constant_dependencies_forward_count_scope() {
    assert_eq!(bytes("left .block\n.for count\n.byte 1\n.endfor\ncount = 2\n.endblock\nright .block\n.for count\n.byte 2\n.endfor\ncount = 3\n.endblock"), [1,1,2,2,2]);
}

#[test]
fn constant_dependencies_count_subtraction_uses_enclosing_module() {
    for directive in [".for", ".bfor"] {
        assert_eq!(
            bytes(&format!(
                ".module table\nhigh = 5\nlow = 2\nroutine .block\n{directive} high-low-1\n.byte 7\n.endfor\n.bend\n.endmodule"
            )),
            [7, 7]
        );
    }
}

#[test]
fn constant_dependencies_count_subtraction_keeps_forward_local_shadow() {
    assert_eq!(
        bytes(".module table\nhigh = 9\nlow = 2\nroutine .block\n.for high-low-1\n.byte 7\n.endfor\nhigh = 5\n.bend\n.endmodule"),
        [7, 7]
    );
}

#[test]
fn constant_dependencies_count_subtraction_rejects_resolved_negative() {
    for source in [
        ".for -1\n.byte 7\n.endfor",
        "high = 2\nlow = 5\n.for high-low-1\n.byte 7\n.endfor",
        ".module table\nhigh = 2\nlow = 5\nroutine .block\n.for high-low-1\n.byte 7\n.endfor\n.bend\n.endmodule",
    ] {
        // Retain an ordinary statement for the processing-trace contract.
        let source = if source.starts_with(".module table\n") {
            source.replacen(".module table\n", ".module table\n.byte 1\n", 1)
        } else {
            format!(".byte 1\n{source}")
        };
        let lines: Vec<String> = source.lines().map(str::to_string).collect();
        let mut assembler = Assembler::new();
        if assembler.pass1(&lines).errors == 0 {
            // Enclosing names are deliberately provisional during pass one.
            let mut listing_bytes = Vec::new();
            let mut listing = ListingWriter::new(&mut listing_bytes, false);
            let _ = assembler.pass2(&lines, &mut listing).unwrap();
        }
        assert!(
            assembler.diagnostics.iter().any(|diagnostic| diagnostic
                .error
                .message()
                .contains("Expected non-negative value for .for count")),
            "negative count accepted: {source}; diagnostics: {:?}",
            assembler.diagnostics
        );
    }
}

#[test]
fn constant_dependencies_forward_count_mutable_snapshot() {
    assert_eq!(bytes("variable := 2\nsaved = variable\nvariable := 4\n.for saved\n.byte 1\n.endfor\ntrigger = next+1\nnext = 1"), [1,1]);
}

#[test]
fn constant_dependencies_forward_count_inactive_definition_stays_missing() {
    let lines = [
        ".for count",
        ".byte 1",
        ".endfor",
        ".if 0",
        "count = 2",
        ".endif",
    ]
    .map(str::to_string);
    let mut assembler = Assembler::new();
    assert_eq!(assembler.pass1(&lines).errors, 0);
    let mut out = Vec::new();
    let mut listing = ListingWriter::new(&mut out, false);
    assert_eq!(assembler.pass2(&lines, &mut listing).unwrap().errors, 0);
    assert!(assembler.symbols.entry("count").is_none());
    assert!(assembler.image().entries().unwrap().is_empty());
}

#[test]
fn constant_dependencies_forward_count_new_graph_fails_closed() {
    let assembler = run_pass1(&[
        ".bfor count",
        "new = later+1",
        ".byte new",
        ".endfor",
        "count = 2",
        "later = 3",
    ]);
    assert!(assembler.diagnostics.iter().any(|d| d
        .error
        .message()
        .contains("activated a new constant definition")));
}

#[test]
fn constant_dependencies_forward_count_limit_checked_before_allocation() {
    let mut assembler = Assembler::new();
    assembler.max_loop_iterations = 1;
    let lines = [".for count", ".byte 1", ".endfor", "count = 2147483647"].map(str::to_string);
    assert!(assembler.pass1(&lines).errors > 0);
    assert!(assembler
        .diagnostics
        .iter()
        .any(|d| d.error.message().contains("maximum iteration limit")));
}

#[test]
fn constant_dependencies_forward_count_references() {
    fn listing_body(bytes: &[u8]) -> &str {
        std::str::from_utf8(bytes)
            .expect("listing is UTF-8")
            .strip_prefix(LISTING_VERSION_HEADER_PREFIX)
            .expect("listing starts with an assembler version header")
            .split_once('\n')
            .expect("version header precedes the listing body")
            .1
    }

    let root = workspace_root();
    let reference = root.join("examples/reference/opcore");
    let output = root
        .join("target")
        .join(format!("forward-count-references-{}", process::id()));
    fs::create_dir_all(&output).unwrap();
    let update = std::env::var("opForge_UPDATE_REFERENCE").is_ok();
    assemble_example_with_base(
        &root.join("examples/opcore/loop_forward_constant.asm"),
        &output,
        "loop_forward_constant",
        false,
    )
    .unwrap();
    for extension in ["hex", "lst"] {
        let name = format!("loop_forward_constant.{extension}");
        let data = fs::read(output.join(&name)).unwrap();
        let path = reference.join(name);
        if update {
            fs::write(&path, &data).unwrap();
        }
        let expected = fs::read(&path).unwrap();
        if extension == "lst" {
            assert_eq!(
                listing_body(&expected),
                listing_body(&data),
                "reference {}",
                path.display()
            );
        } else {
            assert_eq!(expected, data, "reference {}", path.display());
        }
    }
    let error =
        assemble_example_error(&root.join("examples/opcore/loop_pass_instability_error.asm"))
            .unwrap();
    let path = reference.join("loop_pass_instability_error.err");
    if update {
        fs::write(&path, format!("{error}\n")).unwrap();
    }
    assert_eq!(
        fs::read_to_string(path).unwrap().trim_end(),
        error.trim_end()
    );
}

#[test]
fn constant_dependencies_forward_count_repeated_observation_scale() {
    let start = std::time::Instant::now();
    assert_eq!(
        bytes(".for outer\n.for inner\n.byte 1\n.endfor\n.endfor\nouter = 10000\ninner = 1").len(),
        10000
    );
    eprintln!("10000 counted-loop occurrences: {:?}", start.elapsed());
}

#[test]
fn constant_dependencies_emission_rejects_unexpected_zero_count_loop() {
    let lines = [".byte 0", ".for 0", ".byte 1", ".endfor"].map(str::to_string);
    let mut assembler = Assembler::new();
    assert_eq!(assembler.pass1(&lines).errors, 0);
    assembler.loop_iteration_trace_pass1.clear();
    let mut out = Vec::new();
    let mut listing = ListingWriter::new(&mut out, false);
    assert!(assembler.pass2(&lines, &mut listing).unwrap().errors > 0);
    assert!(assembler.diagnostics.iter().any(|d| d
        .error
        .message()
        .contains("unexpected loop during emission")));
}

#[test]
fn constant_dependencies_emission_rejects_unconsumed_loop_trace() {
    let lines = [".byte 1"].map(str::to_string);
    let mut assembler = Assembler::new();
    assert_eq!(assembler.pass1(&lines).errors, 0);
    assembler.loop_iteration_trace_pass1.push((1, 0));
    let mut out = Vec::new();
    let mut listing = ListingWriter::new(&mut out, false);
    assert!(assembler.pass2(&lines, &mut listing).unwrap().errors > 0);
    assert!(assembler
        .diagnostics
        .iter()
        .any(|d| d.error.message().contains("loop traversal changed")));
}

#[test]
fn constant_dependencies_forward_count_rejects_new_loop_in_retained_iteration() {
    let assembler = run_pass1(&[
        ".for target+1",
        ".byte 0",
        ".if later",
        ".for 1",
        ".byte 1",
        ".endfor",
        ".endif",
        ".endfor",
        "later:",
        "target = 1",
    ]);
    assert!(assembler.diagnostics.iter().any(|diagnostic| diagnostic
        .error
        .message()
        .contains("loop iteration count changed between passes")));
}

#[test]
fn constant_dependencies_count_keeps_iterator_shadowing() {
    assert_eq!(bytes(".for index in {0,1}\n.for index\n.byte 7\n.endfor\n.endfor\nindex = 2\ntrigger = tail+1\ntail = 1"), [7]);
}

#[test]
fn constant_dependencies_scoped_constants_keep_iterator_snapshots() {
    assert_eq!(bytes(".bfor index in {0,1}\nsaved .const index\n.byte saved\n.for saved\n.byte 7\n.endfor\n.endfor\nindex = 2\ntrigger = tail+1\ntail = 1"), [0,1,7]);
}

#[test]
fn constant_dependencies_forward_guards_replay_loop_branches() {
    for cpu in ["m6502", "m68000", "m68020"] {
        for directive in [".for", ".bfor"] {
            for header in ["2", "item in {1,2}"] {
                for guard in [
                    ".if later",
                    ".if 0\n.elseif later",
                    ".if 0\n.elseif 0\n.elseif later",
                ] {
                    assert_eq!(bytes(&format!(".cpu {cpu}\n{guard}\n{directive} {header}\n.byte 7\n.endfor\n.else\n.for 1\n.byte 8\n.endfor\n.endif\nlater=1\n.byte 9")), [7,7,9]);
                }
            }
        }
    }
}

#[test]
fn constant_dependencies_forward_guards_nested_scoped_constants() {
    assert_eq!(bytes(".module main\n.if later\n.if 1\n.bfor item in {1,2}\nsaved=item\n.byte saved\n.for 1\n.byte 7\n.endfor\n.endfor\n.endif\n.endif\nlater=1\n.byte 9\n.endmodule"), [1,7,2,7,9]);
    assert_eq!(bytes("local .block\n.if later\n.for 2\n.byte 7\n.endfor\n.endif\nlater=1\n.endblock\n.byte 9"), [7,7,9]);
}

#[test]
fn constant_dependencies_forward_guards_remove_loops() {
    assert_eq!(bytes(".if later==0\n.for 2\n.byte 7\n.endfor\n.else\n.for 1\n.byte 8\n.endfor\n.endif\nlater=1\n.byte 9"), [8,9]);
}

#[test]
fn constant_dependencies_forward_guard_replay_retains_contextual_count_checks() {
    let assembler = run_pass1(&[
        ".cpu m68020",
        ".if later",
        ".byte 1",
        ".for end",
        ".byte 7",
        ".endfor",
        ".endif",
        "later=1",
        "end:",
        ".byte 9",
    ]);
    assert!(assembler.diagnostics.iter().any(|diagnostic| diagnostic
        .error
        .message()
        .contains("loop iteration count changed between passes")));
}

#[test]
fn constant_dependencies_contextual_guards_cannot_certify_new_loops() {
    for source in [
        ".cpu m68020\n.for index in {0,1}\n.if index==last\n.for 1\n.byte 7\n.endfor\n.endif\n.endfor\nlast=1\n.byte 9",
        ".cpu m68020\n.byte 1\n.if later\n.if 1\n.for 1\n.byte 7\n.endfor\n.endif\n.endif\nlater:\n.byte 9",
        ".cpu m68020\n.byte 1\n.if later\n.for 1\n.byte 7\n.endfor\n.endif\nlater:\n.byte 9",
        ".cpu m68020\n.if later\n.for 1\n.byte 7\n.endfor\n.endif\nlater:=1\n.byte 9",
        ".cpu m68020\n.if later\n.for 1\n.byte 7\n.endfor\n.endif\nlater=$+1\n.byte 9",
    ] {
        let assembler = run_pass1(&source.lines().collect::<Vec<_>>());
        assert!(
            assembler.diagnostics.iter().any(|diagnostic| diagnostic
                .error
                .message()
                .contains("loop iteration count changed between passes")),
            "contextual guard accepted: {source}"
        );
    }
}

#[test]
fn constant_dependencies_forward_guards_compose_with_count_replay() {
    for cpu in ["m6502", "m68000", "m68020"] {
        assert_eq!(bytes(&format!(".cpu {cpu}\n.for count\n.byte 7\n.endfor\ncount=2\n.if enabled\n.bfor item in {{1,2}}\nlocal .const item+3\n.byte local\n.endfor\n.endif\nenabled=1")), [7,7,4,5]);
        assert_eq!(
            bytes(&format!(
                ".cpu {cpu}\n.if enabled\n.for count\n.byte 7\n.endfor\ncount=2\n.endif\nenabled=1"
            )),
            [7, 7]
        );
        assert_eq!(bytes(&format!(".cpu {cpu}\n.if enabled\n.for outer\n.for inner\n.byte 7\n.endfor\n.endfor\nouter=2\ninner=2\n.endif\nenabled=1")), [7,7,7,7]);
    }
}

#[test]
fn constant_dependencies_guard_count_second_retry_definitions_fail_closed() {
    let assembler = run_pass1(&[
        ".if enabled",
        ".bfor count",
        "local .const 3",
        ".byte local",
        ".endfor",
        "count=2",
        ".endif",
        "enabled=1",
    ]);
    assert!(
        assembler.diagnostics.iter().any(|d| d
            .error
            .message()
            .contains("activated a new constant definition")),
        "{:?}",
        assembler.diagnostics
    );
}

#[test]
fn constant_dependencies_guard_activated_graph_rejects_cycles() {
    let assembler = run_pass1(&[
        ".if enabled",
        "left=right+1",
        "right=left+1",
        ".for left",
        ".byte 7",
        ".endfor",
        ".endif",
        "enabled=1",
    ]);
    assert!(
        assembler.diagnostics.iter().any(|d| d
            .error
            .message()
            .contains("cyclic immutable constant dependency")),
        "{:?}",
        assembler.diagnostics
    );
}

#[test]
fn constant_dependencies_guard_activated_count_limit_checked() {
    let mut assembler = Assembler::new();
    assembler.max_loop_iterations = 1;
    let lines = [
        ".if enabled",
        ".for count",
        ".byte 7",
        ".endfor",
        "count=2",
        ".endif",
        "enabled=1",
    ]
    .map(str::to_string);
    assert!(assembler.pass1(&lines).errors > 0);
    assert!(assembler
        .diagnostics
        .iter()
        .any(|d| d.error.message().contains("maximum iteration limit")));
}

#[test]
fn constant_dependencies_guard_activated_definition_preserves_mutable_ownership() {
    let assembler = run_pass1(&[
        "value:=1",
        ".if enabled",
        "value .const 2",
        ".for 1",
        ".byte value",
        ".endfor",
        ".endif",
        "enabled=1",
    ]);
    assert!(
        assembler.diagnostics.iter().any(|d| d
            .error
            .message()
            .contains("symbol has already been defined")),
        "{:?}",
        assembler.diagnostics
    );
}

#[test]
fn constant_dependencies_guard_activated_scalar_dag_count() {
    assert_eq!(bytes(".if enabled\n.for count\n.byte 7\n.endfor\ncount=middle+1\nmiddle=base+1\nbase=0\n.endif\nenabled=1"), [7,7]);
}

#[test]
fn constant_dependencies_guard_activated_rejects_active_immutable_owners() {
    for source in [
        "fixed=1\n.if enabled\nfixed=2\n.endif\nenabled=1\n.byte fixed",
        ".if enabled\nvalue=2\nvalue=3\n.endif\nenabled=1\n.byte value",
        "value .const 1\n.if enabled\nvalue .const 2\n.endif\nenabled=1",
        "fixed=1\n.if enabled\nfixed=2\n.for 1\n.byte fixed\n.endfor\n.endif\nenabled=1",
        ".if enabled\nvalue=2\nvalue=3\n.for 1\n.byte value\n.endfor\n.endif\nenabled=1",
    ] {
        let lines = source.lines().map(str::to_string).collect::<Vec<_>>();
        let mut assembler = Assembler::new();
        let pass1 = assembler.pass1(&lines);
        if pass1.errors == 0 {
            let mut listing_out = Vec::new();
            let mut listing = ListingWriter::new(&mut listing_out, false);
            assembler.pass2(&lines, &mut listing).expect("pass2");
        }
        assert!(
            assembler.diagnostics.iter().any(|diagnostic| diagnostic
                .error
                .message()
                .contains("symbol has already been defined")),
            "active immutable owner accepted: {source}\n{:?}",
            assembler.diagnostics
        );
    }
}

#[test]
fn constant_dependencies_guard_activated_allows_alternative_immutable_owner() {
    for inactive_value in ["3", "missing"] {
        assert_eq!(
            bytes(&format!(
                ".if enabled\nvalue=2\n.else\nvalue={inactive_value}\n.endif\nenabled=1\n.byte value"
            )),
            [2]
        );
    }
    assert_eq!(
        bytes(".if enabled\nleft .block\nvalue=2\n.byte value\n.endblock\nright .block\nvalue=3\n.byte value\n.endblock\n.endif\nenabled=1"),
        [2, 3]
    );
}

#[test]
fn constant_dependencies_guard_activated_missing_constant_stays_error() {
    let assembler = run_pass1(&[
        ".if enabled",
        "count=missing+1",
        ".for count",
        ".byte 7",
        ".endfor",
        ".endif",
        "enabled=1",
    ]);
    assert!(
        assembler
            .diagnostics
            .iter()
            .any(|d| d.error.message().contains("Label not found: missing")),
        "{:?}",
        assembler.diagnostics
    );
}

#[test]
fn constant_dependencies_guard_activated_output_is_not_provisional() {
    let assembler = run_pass1(&[
        ".if enabled",
        ".byte missing",
        ".for 1",
        ".byte 7",
        ".endfor",
        ".endif",
        "enabled=1",
    ]);
    assert!(
        assembler
            .diagnostics
            .iter()
            .any(|d| d.error.message().contains("Label not found: missing")),
        "{:?}",
        assembler.diagnostics
    );
}

#[test]
fn constant_dependencies_guard_contextual_replacement_loses_certificate() {
    let assembler = run_pass1(&[
        ".cpu m68020",
        ".if enabled",
        "count=finish+1",
        ".for count",
        ".byte 7",
        ".endfor",
        ".else",
        "count=2",
        ".endif",
        "enabled=1",
        "finish:",
    ]);
    assert!(
        assembler.diagnostics.iter().any(|d| d
            .error
            .message()
            .contains("loop iteration count changed between passes")),
        "{:?}",
        assembler.diagnostics
    );
}

#[test]
fn constant_dependencies_guard_selected_iterable_owner_replays() {
    for (selected, initial, expected) in [
        ("{2,4}", "{6}", vec![2, 4]),
        ("{6}", "{2,4}", vec![6]),
        ("{}", "{2,4}", vec![]),
        ("{2,4}", "{}", vec![2, 4]),
        ("2..5", "6..7", vec![2, 3, 4]),
        ("6..7", "2..5", vec![6]),
    ] {
        for directive in [".for", ".bfor"] {
            assert_eq!(bytes(&format!(".module main\n.cpu 68020\n.if enabled\nitems={selected}\n.else\nitems={initial}\n.endif\nenabled=1\n{directive} item in items\n.byte item\n.endfor\n.endmodule")), expected);
        }
    }
}

#[test]
fn constant_dependencies_guard_selected_iterable_aliases_keep_provenance() {
    assert_eq!(bytes(".cpu 68020\nseed=2\n.if enabled\nitems={seed,seed+2}\n.else\nitems={6}\n.endif\nalias=items\nnested=alias\nenabled=1\n.for item in nested\n.byte item\n.endfor"), [2,4]);
}

#[test]
fn constant_dependencies_guard_selected_iterable_inactive_invalid_is_ignored() {
    assert_eq!(bytes(".cpu 68020\n.if enabled\nitems={2,4}\n.else\nitems={6}\n.endif\nenabled=1\n.if 0\nbad={absent}\n.endif\n.for item in items\n.byte item\n.endfor"), [2,4]);
}

#[test]
fn constant_dependencies_guard_selected_iterable_contextual_owners_stay_strict() {
    for definitions in [
        ".if enabled\nitems={variable,4}\n.else\nitems={6}\n.endif",
        "snapshot=variable\n.if enabled\nitems={snapshot,4}\n.else\nitems={6}\n.endif",
        ".if enabled\nitems={$,4}\n.else\nitems={6}\n.endif",
    ] {
        let source = format!(".cpu 68020\nvariable := 2\n{definitions}\nenabled=1\n.for item in items\n.byte item\n.endfor");
        let assembler = run_pass1(&source.lines().collect::<Vec<_>>());
        assert!(
            assembler.diagnostics.iter().any(|d| d
                .error
                .message()
                .contains("loop iteration count changed between passes")),
            "{source}: {:?}",
            assembler.diagnostics
        );
    }
}

#[test]
fn constant_dependencies_guard_selected_iterable_nested_loop_membership() {
    for (selected, initial, expected) in [
        ("{2,4}", "{6}", vec![2, 2, 4, 4]),
        ("{6}", "{2,4}", vec![6, 6]),
    ] {
        assert_eq!(bytes(&format!(".cpu 68020\n.if enabled\nitems={selected}\n.else\nitems={initial}\n.endif\nenabled=1\n.for item in items\n.for 2\n.byte item\n.endfor\n.endfor")), expected);
    }
}

#[test]
fn constant_dependencies_guard_selected_iterable_count_expanded_definitions_fail_closed() {
    let assembler = run_pass1(&[
        ".cpu 68020",
        ".if enabled",
        "items={2,4}",
        ".else",
        "items={6}",
        ".endif",
        "enabled=1",
        ".bfor item in items",
        "local=item",
        ".byte local",
        ".endfor",
    ]);
    assert!(
        assembler.diagnostics.iter().any(|d| d
            .error
            .message()
            .contains("activated a new constant definition")),
        "{:?}",
        assembler.diagnostics
    );
}

#[test]
fn constant_dependencies_guard_selected_iterable_rejects_prior_owner_certificate() {
    let assembler = run_pass1(&[
        ".cpu 68020",
        "variable := 2",
        ".if enabled",
        "items={snapshot,4}",
        "snapshot=variable",
        ".else",
        "snapshot=2",
        "items={6}",
        ".endif",
        "enabled=1",
        ".for item in items",
        ".byte item",
        ".endfor",
    ]);
    assert!(
        assembler.diagnostics.iter().any(|d| d
            .error
            .message()
            .contains("loop iteration count changed between passes")),
        "{:?}",
        assembler.diagnostics
    );
}

#[test]
fn constant_dependencies_guard_selected_iterable_rejects_future_contextual_owner() {
    let assembler = run_pass1(&[
        ".cpu 68020",
        ".if enabled",
        "items={snapshot,4}",
        "snapshot=$",
        ".else",
        "snapshot=2",
        "items={6}",
        ".endif",
        "enabled=1",
        ".for item in items",
        ".byte item",
        ".endfor",
    ]);
    assert!(
        assembler.diagnostics.iter().any(|d| d
            .error
            .message()
            .contains("loop iteration count changed between passes")),
        "{:?}",
        assembler.diagnostics
    );
}

#[test]
fn constant_dependencies_guard_selected_iterable_nested_literal_iterables() {
    for (selected, initial, expected) in [
        ("{2,4}", "{6}", vec![2, 2, 4, 4]),
        ("{6}", "{2,4}", vec![6, 6]),
    ] {
        for nested in ["sub in {1,2}", "sub in 1..3"] {
            for directive in [".for", ".bfor"] {
                assert_eq!(bytes(&format!(".cpu 68020\n.if enabled\nitems={selected}\n.else\nitems={initial}\n.endif\nenabled=1\n.for item in items\n{directive} {nested}\n.byte item\n.endfor\n.endfor")), expected);
            }
        }
    }
}

#[test]
fn constant_dependencies_guard_selected_iterable_nested_contextual_iterables_stay_strict() {
    for nested in ["sub in {item}", "sub in {variable}"] {
        let source = format!(".cpu 68020\nvariable := 1\n.if enabled\nitems={{2,4}}\n.else\nitems={{6}}\n.endif\nenabled=1\n.for item in items\n.for {nested}\n.byte sub\n.endfor\n.endfor");
        let assembler = run_pass1(&source.lines().collect::<Vec<_>>());
        assert!(
            assembler.diagnostics.iter().any(|d| d
                .error
                .message()
                .contains("loop iteration count changed between passes")),
            "{source}: {:?}",
            assembler.diagnostics
        );
    }
}
