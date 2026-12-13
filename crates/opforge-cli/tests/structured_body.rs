// SPDX-License-Identifier: GPL-3.0-or-later

use std::{
    fs,
    process::{Command, Output},
};

fn run_assembler(source: &str) -> (tempfile::TempDir, Output) {
    run_with_options(source, &[])
}

fn run_with_options(source: &str, options: &[&str]) -> (tempfile::TempDir, Output) {
    let directory = tempfile::tempdir().unwrap();
    fs::write(directory.path().join("input.asm"), source).unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(directory.path())
        .env_remove("OPFORGE_OPASM_PACKAGE")
        .env_remove("OPFORGE_CPU")
        .args(["--cpu", "68000", "-i", "input.asm", "--bin", "output.bin"])
        .args(options)
        .output()
        .unwrap();
    (directory, output)
}

fn assemble(source: &str) -> Vec<u8> {
    let (directory, output) = run_assembler(source);
    assert!(
        output.status.success(),
        "stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    fs::read(directory.path().join("output.bin")).unwrap()
}

const ITERATE: &str = "ITERATE .macro List<Instruction> content\n    .byte .len(.content)\n    .for instruction in .content\n        .splice .instruction\n    .endfor\n.endmacro\n";

#[test]
fn empty_inline_and_block_bodies_have_ordered_list_semantics() {
    assert_eq!(
        assemble(&format!(
            "{ITERATE}    .ITERATE content=.block\n    .bend\n"
        )),
        [0]
    );
    let inline = assemble(&format!("{ITERATE}    .ITERATE move.l d0,d1\n"));
    let block = assemble(&format!(
        "{ITERATE}    .ITERATE content=.block\n        move.l d0,d1\n    .bend\n"
    ));
    assert_eq!(inline, [1, 0x22, 0x00]);
    assert_eq!(inline, block);
}

#[test]
fn nested_child_keeps_its_comma_arguments_and_separate_body() {
    let fixture = include_str!("fixtures/structured_body/nested.asm");
    assert_eq!(assemble(fixture), [1, 3, 7, 1, 0x22, 0x00]);
    let inline = fixture.replace(
        "    .PARENT content=.block\n        .CHILD 3, 7, move.l d0,d1\n    .bend",
        "    .PARENT .CHILD 3, 7, move.l d0,d1",
    );
    assert_eq!(assemble(&inline), [1, 3, 7, 1, 0x22, 0x00]);
}

#[test]
fn inspecting_and_skipping_a_child_does_not_execute_it() {
    assert_eq!(
        assemble(include_str!("fixtures/structured_body/inspect.asm")),
        [2, 1, 2]
    );
}

#[test]
fn scalar_macros_and_standalone_block_scopes_still_work() {
    assert_eq!(assemble("PAIR .macro first, second=7\n .byte .first,.second\n.endmacro\nSCOPE .block\nVALUE .const 9\n.bend\n .PAIR 3\n .byte SCOPE.VALUE\n"), [3, 7, 9]);
}

#[test]
fn a_spliced_instruction_reports_its_caller_source_line() {
    let directory = tempfile::tempdir().unwrap();
    let source = "EMIT .macro List<Instruction> content\n .splice .content\n.endmacro\n\n .EMIT content=.block\n .byte missing_caller_symbol\n .bend\n";
    fs::write(directory.path().join("input.asm"), source).unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(directory.path())
        .env_remove("OPFORGE_OPASM_PACKAGE")
        .env_remove("OPFORGE_CPU")
        .env("NO_COLOR", "1")
        .args([
            "--cpu",
            "68000",
            "--diagnostics-style",
            "classic",
            "-i",
            "input.asm",
        ])
        .output()
        .unwrap();
    assert!(
        !output.status.success(),
        "undefined caller symbol unexpectedly assembled"
    );
    let diagnostics = format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(
        diagnostics.contains("6 |  .byte missing_caller_symbol"),
        "{diagnostics}"
    );
}

#[test]
fn included_source_captures_a_nested_child_block() {
    let directory = tempfile::tempdir().unwrap();
    fs::write(
        directory.path().join("input.asm"),
        format!(
            ".include \"{}\"\n",
            directory.path().join("child.inc").display()
        ),
    )
    .unwrap();
    fs::write(
        directory.path().join("child.inc"),
        include_str!("fixtures/structured_body/nested.asm"),
    )
    .unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(directory.path())
        .env_remove("OPFORGE_OPASM_PACKAGE")
        .env_remove("OPFORGE_CPU")
        .args(["--cpu", "68000", "-i"])
        .arg(directory.path().join("input.asm"))
        .args(["--bin", "output.bin"])
        .output()
        .unwrap();
    assert!(output.status.success(), "{:?}", output);
    assert_eq!(
        fs::read(directory.path().join("output.bin")).unwrap(),
        [1, 3, 7, 1, 0x22, 0x00]
    );
}

#[test]
fn conditional_splice_skips_a_recursive_child_without_expanding_it() {
    let source = "RECURSE .macro first, second, List<Instruction> content\n .RECURSE .first, .second, .content\n.endmacro\nSELECT .macro List<Instruction> content\n .for child in .content\n  .if .child.mnemonic == \"move.l\"\n   .splice .child\n  .endif\n .endfor\n.endmacro\n .SELECT content=.block\n  .RECURSE 3, 7, move.l d0,d1\n  move.l d0,d1\n .bend\n";
    assert_eq!(assemble(source), [0x22, 0x00]);
}

#[test]
fn forwarding_a_list_retains_the_original_caller_scope() {
    let source = "EMIT .macro List<Instruction> content\nVALUE .const 23\n .splice .content\n.endmacro\nFORWARD .macro List<Instruction> content\nVALUE .const 19\n .EMIT .content\n .for child in .content\n  .splice .child\n .endfor\n.endmacro\nCALLER .block\nVALUE .const 42\n .FORWARD content=.block\n  .byte VALUE\n .bend\n .byte VALUE\n.bend\n";
    assert_eq!(assemble(source), [42, 42, 42]);
}

#[test]
fn let_binds_lists_and_nodes_without_changing_caller_scope() {
    let source = r#"
EMIT .macro List<Instruction> content
VALUE .const 99
    .let pending = .content
    .byte .len(.pending)
    .for .len(.pending)
        .byte 10
    .endfor
    .for child in .pending
        .let entry = .child
        .if .ENTRY.mnemonic == "byte"
            .splice .{entry}
        .endif
    .endfor
.endmacro

FORWARD .macro List<Instruction> content
VALUE .const 88
    .let copy = .content
    .let forwarded = .copy
    .EMIT .forwarded
.endmacro

CALLER .block
VALUE .const 7
    .FORWARD content=.block
        .byte VALUE
        move.l d0,d1
        .byte VALUE + 1
    .bend
.bend
"#;
    assert_eq!(assemble(source), [3, 10, 10, 10, 7, 8]);
}

#[test]
fn let_bindings_are_local_to_each_macro_call_and_conditional_branch() {
    let source = r#"
EMIT .macro List<Instruction> content
    .let splice = .content
    .for child in .content
        .if 0
            .let splice = .child
        .else
            .byte .len(.splice)
        .endif
        .match 2
        .case 1
            .let splice = .child
        .default
            .byte .len(.splice)
        .endmatch
    .endfor
    .splice .splice
.endmacro
    .EMIT .byte 7
    .EMIT .byte 8
"#;
    assert_eq!(assemble(source), [1, 1, 7, 1, 1, 8]);
}

#[test]
fn let_rejects_scalar_values_and_parameter_name_collisions() {
    for (declaration, message) in [
        (".let local", ".let requires an initializer"),
        (
            ".let local = 42",
            ".let expects a captured instruction list or node",
        ),
        (
            ".let content = .content",
            ".let name is already bound in this scope",
        ),
    ] {
        let (_, output) = run_assembler(&format!(
            "EMIT .macro List<Instruction> content\n {declaration}\n.endmacro\n .EMIT .byte 1\n"
        ));
        assert!(!output.status.success());
        let diagnostics = format!(
            "{}{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
        assert!(diagnostics.contains(message), "{diagnostics}");
    }
}

#[test]
fn iflet_binds_the_selected_node_and_restarts_unset_on_each_call() {
    let source = r#"
Toolbar .macro value
    .byte .value
.endmacro

PROBE .macro List<Instruction> children
VALUE .const 99
    .var toolbar
    .for child in .children
        .if .child.mnemonic == "Toolbar"
            .assign toolbar = .child
        .endif
    .endfor
    .iflet bar = .toolbar
        .splice .bar
    .else
        .byte 0
    .endif
.endmacro

CALLER .block
VALUE .const 7
    .PROBE children=.block
        .Toolbar 1
        .Toolbar VALUE
        .byte $ff
    .bend
    .PROBE .byte $ff
    .PROBE .Toolbar VALUE
.bend
"#;
    assert_eq!(assemble(source), [7, 0, 7]);
}

#[test]
fn iflet_can_distinguish_an_empty_capture_from_an_unset_slot() {
    let source = r#"
PROBE .macro List<Instruction> children
    .var missing
    .iflet items = .children
        .byte .len(.items)
        .iflet item = .missing
            .error "unexpectedly set"
        .else
            .byte 1
        .endif
    .else
        .error "empty list is still present"
    .endif
.endmacro
    .PROBE children=.block
    .bend
"#;
    assert_eq!(assemble(source), [0, 1]);
}

const REQUIRED_TOOLBAR: &str = r#"
Toolbar .macro value
    .byte .value
.endmacro

REQUIRE .macro List<Instruction> children
    .var toolbar
    .for child in .children
        .if .child.mnemonic == "Toolbar"
            .assign toolbar = .child
        .endif
    .endfor
    CHECK
.endmacro
"#;

#[test]
fn presence_guard_and_guardlet_skip_errors_and_bind_in_the_surrounding_scope() {
    let template = REQUIRED_TOOLBAR.replace(
        "CHECK",
        r#".guard .isset(toolbar)
        .error "missing toolbar"
    .endguard
    .guardlet selected = .toolbar
        .error "missing toolbar"
    .endguard
    .splice .selected"#,
    );
    let source = format!("{template}\n .REQUIRE .Toolbar 7\n");
    assert_eq!(assemble(&source), [7]);

    let source = r#"
REQUIRE .macro List<Instruction> children
    .guardlet items = .children
        .error "missing children"
    .endguard
    .for child in .items
        .splice .child
    .endfor
.endmacro
    .REQUIRE .byte 8
"#;
    assert_eq!(assemble(source), [8]);
}

#[test]
fn missing_optional_bindings_can_report_a_custom_assembly_error() {
    for check in [
        ".guard .isset(toolbar)\n .error \"missing toolbar\"\n .endguard",
        ".guardlet selected = .toolbar\n .error \"missing toolbar\"\n .endguard",
        ".iflet selected = .toolbar\n .splice .selected\n .else\n .error \"missing toolbar\"\n .endif",
    ] {
        let template = REQUIRED_TOOLBAR.replace("CHECK", check);
        let source = format!("{template}\n .REQUIRE .byte 1\n");
        let (directory, output) = run_assembler(&source);
        assert!(!output.status.success());
        assert!(!directory.path().join("output.bin").exists());
        let diagnostics = format!(
            "{}{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
        assert!(diagnostics.contains("missing toolbar"), "{diagnostics}");
    }
}

#[test]
fn a_scalar_guard_runs_its_body_only_when_the_condition_is_false() {
    let source = r#"
    .guard flag == 1
        .error "late flag was not one"
    .endguard
    .guard 0
        .byte 3
    .endguard
    .if 0
        .guard 0
            .error "inactive guard"
        .endguard
    .endif
flag .const 1
"#;
    assert_eq!(assemble(source), [3]);
}

#[test]
fn initialized_macro_vars_and_label_first_assembler_vars_coexist() {
    let source = r#"
EMIT .macro List<Instruction> children
toolbar .var 6
    .var toolbar = .children
toolbar .set 7
    .byte toolbar
    .iflet selected = .toolbar
        .splice .selected
    .endif
.endmacro
    .EMIT .byte 8
"#;
    assert_eq!(assemble(source), [7, 8]);
}

#[test]
fn string_match_does_not_require_unused_case_operands_before_an_include() {
    let directory = tempfile::tempdir().unwrap();
    fs::write(
        directory.path().join("input.asm"),
        r#".cpu 68000
.match "Toolbar"
.case "Toolbar", missing
    .include "selected.inc"
.endmatch
"#,
    )
    .unwrap();
    fs::write(directory.path().join("selected.inc"), ".byte 7\n").unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(directory.path())
        .env_remove("OPFORGE_OPASM_PACKAGE")
        .env_remove("OPFORGE_CPU")
        .arg(directory.path().join("input.asm"))
        .args(["--bin", "output.bin"])
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
    assert_eq!(fs::read(directory.path().join("output.bin")).unwrap(), [7]);
}

#[test]
fn assign_rejects_immutable_let_bindings() {
    for initializer in [".children", ".current"] {
        let source = format!(
            "EMIT .macro List<Instruction> children\n\
             .var current = .children\n\
             .let saved = {initializer}\n\
             .assign saved = .children\n\
             .endmacro\n\
             .EMIT .byte 1\n"
        );
        let (directory, output) = run_assembler(&source);
        assert!(!output.status.success());
        assert!(!directory.path().join("output.bin").exists());
        let diagnostics = String::from_utf8_lossy(&output.stderr);
        assert!(
            diagnostics.contains("Cannot assign to an immutable structured macro local"),
            "{diagnostics}"
        );
    }
}

#[test]
fn data_lists_bind_across_templates_without_a_syntax_or_cpu_dependency() {
    let source = r#"
.cpu 6502
.statement PACK byte:tag "," List<byte>:values
    .byte .tag, .len({.values}), .values
.endstatement
.macro Send(tag, List<byte> data)
    PACK .tag, .data
.endmacro
Count .segment List<expr> items
    .byte .len({.items}), .items
.endsegment
    .Send tag=9, data="text", $a0, 0
    .Count "text", $a0, 0
    .Send 8, {1,2}, {"A,;",{3,4}}, 5
    .Count 1+2, {7,8}[1]
"#;
    assert_eq!(
        assemble(source),
        b"\x09\x06text\xa0\0\x03text\xa0\0\x08\x08\x01\x02A,;\x03\x04\x05\x02\x03\x08"
    );
}

#[test]
fn data_list_shape_and_element_checks_fail_before_body_emission() {
    for source in [
        "M .macro List<byte> a, b\n.endmacro\n .M 1,2",
        "M .segment List<byte> a=3\n.endsegment\n .M",
        "M .macro List<bad> a\n.endmacro\n .M 1",
        "M .macro InstructionList a\n.endmacro\n .M 1",
        "M .macro List<byte> a\n.endmacro\n .M 1,{2,256}",
        "M .macro List<expr> a\n.endmacro\n .M 1,2+",
        "M .segment List<word> a\n.endsegment\n .M 1,2,65536",
        "M .macro x,List<byte> a\n.endmacro\n .M 1",
        ".statement SEND List<byte>:a\n.endstatement\n SEND 1,,3",
        ".statement SEND List<byte>:a\n.endstatement\n SEND {}",
        ".statement SEND List<byte>:a byte:b\n.endstatement\n SEND 1,2",
        ".statement SEND List<Instruction>:a\n.endstatement\n SEND 1",
        ".statement SEND List<byte>:a\n.endstatement\n.statement SEND byte:a\n.endstatement\n SEND 1",
        ".statement SEND List<word>:a\n.endstatement\n SEND 1,\"x\"",
    ] {
        let (dir, output) = run_assembler(&format!("{source}\n .byte 9\n"));
        assert!(!output.status.success() && !dir.path().join("output.bin").exists(), "{source}");
    }
}

#[test]
fn active_template_warnings_report_definition_lines_and_keep_emitting() {
    let source = r#".cpu 6502
.statement PACK List<byte>:values
    .guard .len({.values}) <= 2
        .warning "long row"
    .endguard
    .byte .values
.endstatement
Send .macro
    .warning "in macro"
    PACK "Hi",0
.endmacro
Trailer .segment
    .WARNING "in segment"
    .byte 9
.endsegment
    .Send
    .Trailer
    .if enabled
        .warning "inactive"
    .endif
enabled .const 0
    .warning "in file"
    PACK 7
Unused .macro
    .warning "unused"
.endmacro
"#;
    let (dir, output) = run_with_options(
        source,
        &["--no-env", "--format", "json", "--list", "out.lst"],
    );
    assert!(output.status.success(), "{output:?}");
    let rows = serde_json::Deserializer::from_slice(&output.stderr)
        .into_iter::<serde_json::Value>()
        .collect::<Result<Vec<_>, _>>()
        .unwrap();
    let expected = [
        (9, 14, "in macro"),
        (4, 18, "long row"),
        (13, 14, "in segment"),
        (22, 14, "in file"),
    ];
    assert_eq!(rows.len(), expected.len(), "{rows:?}");
    for (row, (line, col, message)) in rows.iter().zip(expected) {
        assert_eq!(row["severity"], "warning");
        assert_eq!(row["message"], message);
        assert_eq!(row["file"], "input.asm");
        assert_eq!(row["line"], line);
        assert_eq!(row["col_start"], col);
    }
    assert_eq!(
        fs::read(dir.path().join("output.bin")).unwrap(),
        b"Hi\0\x09\x07"
    );
    let listing = fs::read_to_string(dir.path().join("out.lst")).unwrap();
    assert!(listing.contains("Errors: 0  Warnings: 4"), "{listing}");
}

#[test]
fn source_warnings_respect_cli_policy_and_malformed_messages_are_errors() {
    let source = "Emit .macro\n    .warning \"check layout\"\n    .byte 7\n.endmacro\n    .Emit\n";
    for (option, success) in [("--no-warn", true), ("--Werror", false)] {
        let (dir, output) = run_with_options(source, &["--no-env", option]);
        assert_eq!(output.status.success(), success, "{output:?}");
        assert_eq!(fs::read(dir.path().join("output.bin")).unwrap(), [7]);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(stderr.contains("check layout"), !success, "{stderr}");
    }
    for operands in ["", "7", "\"a\", \"b\""] {
        let source =
            format!(".statement SEND\n .warning {operands}\n.endstatement\n SEND\n .byte 1\n");
        let (dir, output) = run_with_options(&source, &["--no-env", "--no-warn"]);
        assert!(!output.status.success() && !dir.path().join("output.bin").exists());
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            stderr.contains(".warning requires one quoted message"),
            "{stderr}"
        );
    }
}

#[test]
fn identifier_lists_bind_names_for_statements_macros_and_segments() {
    let source = r#"
.statement ROW byte:tag "," List<ident>:names
    .byte .tag
    .for entry in .names
        .byte .entry, .tag
    .endfor
.endstatement
Emit .segment List<ident> names
    .for key in .names ; preserve spelling before values exist
        .byte ".key",0
    .endfor
.endsegment
Send .macro List<ident> fields
    ROW 7, .fields
    .for field in .fields
        .byte .field
    .endfor
.endmacro
    .Send Left, MixedCase, Right
    .Emit names=Left, MixedCase, Right
Left .const 1
MixedCase .const 3
Right .const 4
"#;
    assert_eq!(
        assemble(source),
        b"\x07\x01\x07\x03\x07\x04\x07\x01\x03\x04Left\0MixedCase\0Right\0"
    );
}

#[test]
fn identifier_lists_reject_non_identifiers_and_ambiguous_loops() {
    for values in [
        "", "42", "X,Y+2", "X,,Y", "X,", "X,\"Y\"", "X,(Y)", "{X,Y}", "X Y",
    ] {
        for template in [
            ".statement SEND List<ident>:names\n .byte 1\n.endstatement\n SEND",
            "Send .macro List<ident> names\n .byte 1\n.endmacro\n .Send",
            "Send .segment List<ident> names\n .byte 1\n.endsegment\n .Send",
        ] {
            let (_, result) = run_assembler(&format!("{template} {values}\n"));
            assert!(!result.status.success(), "{template} {values}");
        }
    }
    for body in [
        " .for names in .names\n .byte 1\n .endfor",
        " .for id in .names\n .byte 1\n .endfor extra",
        " .for id in .names\n .byte 1",
        " .for id in .names\n .for child in .names\n .byte 1\n .endfor\n .endfor",
    ] {
        let (_, result) = run_assembler(&format!(
            "Send .macro List<ident> names\n{body}\n.endmacro\n .Send One,Two\n"
        ));
        assert!(!result.status.success(), "{body}");
    }
}

#[test]
fn identifier_lists_keep_definition_sites_and_ordinary_numeric_loops() {
    let source = r#".statement REPORT List<ident>:names
    .for entry in .names
        .warning ".entry"
        .for 2
            .byte .entry
        .endfor
    .endfor ; still the lexical loop
    .warning "done"
.endstatement
    REPORT Foo, Bar
Foo .const 3
Bar .const 4
"#;
    let (dir, output) = run_with_options(source, &["--no-env", "--format", "json"]);
    assert!(output.status.success(), "{output:?}");
    let rows = serde_json::Deserializer::from_slice(&output.stderr)
        .into_iter::<serde_json::Value>()
        .collect::<Result<Vec<_>, _>>()
        .unwrap();
    assert_eq!(rows.len(), 3, "{rows:?}");
    for (row, (line, name)) in rows.iter().zip([(3, "Foo"), (3, "Bar"), (8, "done")]) {
        assert_eq!(row["line"], line);
        assert_eq!(row["message"], name);
    }
    assert_eq!(
        fs::read(dir.path().join("output.bin")).unwrap(),
        [3, 3, 4, 4]
    );
}
