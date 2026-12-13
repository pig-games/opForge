// SPDX-License-Identifier: GPL-3.0-or-later

use std::{fs, process::Command};

fn assemble(source: &str) -> Vec<u8> {
    let directory = tempfile::tempdir().unwrap();
    fs::write(directory.path().join("input.asm"), source).unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(directory.path())
        .env_remove("OPFORGE_OPASM_PACKAGE")
        .env_remove("OPFORGE_CPU")
        .args(["--cpu", "68000", "-i", "input.asm", "--bin", "output.bin"])
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    fs::read(directory.path().join("output.bin")).unwrap()
}

#[test]
fn splice_resolves_shadowed_symbols_and_defines_labels_in_caller_scope() {
    let source = "EMIT .macro List<Instruction> content
VALUE .const 99
 .byte VALUE
 .splice .content
 .byte VALUE
.endmacro
CALLER .block
VALUE .const 7
 .EMIT content=.block
captured_label:
 .byte VALUE
 .bend
 .word captured_label
.bend
";
    assert_eq!(assemble(source), [99, 7, 99, 0, 1]);
}

#[test]
fn nested_spliced_macro_captures_the_original_caller_scope() {
    let source = "OUTER .macro List<Instruction> content
VALUE .const 99
 .splice .content
.endmacro
CHILD .macro first, second, List<Instruction> content
VALUE .const 88
 .byte .first,.second
 .splice .content
 .byte VALUE
.endmacro
CALLER .block
VALUE .const 7
 .OUTER .CHILD 3,4,.byte VALUE
 .byte VALUE
.bend
";
    assert_eq!(assemble(source), [3, 4, 7, 88, 7]);
}

#[test]
fn caller_context_is_restored_across_individual_node_splices() {
    let source = "EMIT .macro List<Instruction> content
VALUE .const 99
 .for item in .content
  .splice .item
  .byte VALUE
 .endfor
.endmacro
CALLER .block
VALUE .const 7
 .EMIT content=.block
 .byte VALUE
 .byte VALUE+1
 .bend
.bend
";
    assert_eq!(assemble(source), [7, 99, 8, 99]);
}

#[test]
fn forwarding_a_list_retains_its_original_capture_scope() {
    let source = "FORWARD .macro List<Instruction> content
VALUE .const 99
 .EMIT .content
.endmacro
EMIT .macro List<Instruction> content
VALUE .const 88
 .splice .content
.endmacro
CALLER .block
VALUE .const 7
 .FORWARD .byte VALUE
.bend
";
    assert_eq!(assemble(source), [7]);
}
