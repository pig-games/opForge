// SPDX-License-Identifier: GPL-3.0-or-later

use std::fs;
use std::process::{Command, Output};

fn assemble(source: &str, args: &[&str], vars: &[(&str, &str)]) -> (Output, Vec<u8>) {
    let dir = tempfile::tempdir().expect("temporary project");
    let input = dir.path().join("main.asm");
    let output_path = dir.path().join("main.bin");
    fs::write(&input, source).unwrap();
    fs::write(dir.path().join("leaf.i"), "    .byte $42\n").unwrap();
    let mut command = Command::new(env!("CARGO_BIN_EXE_opforge"));
    // Isolate configuration without removing PATH or instrumentation variables.
    for key in [
        "OPFORGE_COND_DEBUG",
        "OPFORGE_CPU",
        "OPFORGE_DEFINES",
        "OPFORGE_DEPENDENCIES_APPEND",
        "OPFORGE_DEPENDENCIES_FILE",
        "OPFORGE_ERROR_APPEND",
        "OPFORGE_ERROR_FILE",
        "OPFORGE_FILL_BYTE",
        "OPFORGE_INCLUDE_PATHS",
        "OPFORGE_INPUT_ASM_EXTS",
        "OPFORGE_INPUT_INC_EXTS",
        "OPFORGE_LABELS_FILE",
        "OPFORGE_LABELS_FORMAT",
        "OPFORGE_LINE_NUMBERS",
        "OPFORGE_MAKE_PHONY",
        "OPFORGE_MAX_LOOP_ITERATIONS",
        "OPFORGE_MODULE_PATHS",
        "OPFORGE_NO_ERROR",
        "OPFORGE_NO_WARN",
        "OPFORGE_OPASM_PACKAGE",
        "OPFORGE_PP_MACRO_DEPTH",
        "OPFORGE_QUIET",
        "OPFORGE_SYNTAX",
        "OPFORGE_TAB_SIZE",
        "OPFORGE_VERBOSE_LIST",
        "OPFORGE_WALL",
        "OPFORGE_WERROR",
    ] {
        command.env_remove(key);
    }
    command
        .args(["--infile"])
        .arg(&input)
        .arg("--bin")
        .arg(&output_path)
        .args(args)
        .env("NO_COLOR", "1");
    for (key, value) in vars {
        command.env(key, value);
    }
    let output = command.output().expect("run CLI");
    let bytes = fs::read(output_path).unwrap_or_default();
    (output, bytes)
}

fn success(output: &Output) {
    assert!(
        output.status.success(),
        "stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
}

const MOT: &str = "    INCLUDE \"leaf.i\"\n";

#[test]
fn syntax_defaults_and_environment_and_explicit_precedence() {
    let (output, _) = assemble(MOT, &["--cpu", "68000"], &[]);
    assert!(!output.status.success());
    let (output, bytes) = assemble(MOT, &["--cpu", "68000"], &[("OPFORGE_SYNTAX", "mot")]);
    success(&output);
    assert_eq!(bytes, [0x42]);
    let (output, _) = assemble(
        MOT,
        &["--cpu", "68000", "--syntax", "opforge"],
        &[("OPFORGE_SYNTAX", "mot")],
    );
    assert!(!output.status.success());
    for value in ["opforge", "invalid"] {
        let (output, bytes) = assemble(
            MOT,
            &["--cpu", "68000", "--syntax", "mot"],
            &[("OPFORGE_SYNTAX", value)],
        );
        success(&output);
        assert_eq!(bytes, [0x42]);
    }
}

#[test]
fn invalid_syntax_is_reported_and_empty_is_absent() {
    let (output, _) = assemble(
        "    .byte 1\n",
        &["--cpu", "68000"],
        &[("OPFORGE_SYNTAX", "invalid")],
    );
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("OPFORGE_SYNTAX"));
    let (output, bytes) = assemble(
        "    .byte 1\n",
        &["--cpu", "68000"],
        &[("OPFORGE_SYNTAX", " ")],
    );
    success(&output);
    assert_eq!(bytes, [1]);
}

#[test]
fn no_env_skips_configuration_and_invalid_values() {
    let invalid = [
        ("OPFORGE_SYNTAX", "invalid"),
        ("OPFORGE_CPU", "invalid"),
        ("OPFORGE_DEFINES", "invalid==="),
        ("OPFORGE_QUIET", "invalid"),
        ("OPFORGE_WERROR", "invalid"),
        ("OPFORGE_NO_WARN", "invalid"),
        ("OPFORGE_WALL", "invalid"),
        ("OPFORGE_ERROR_APPEND", "invalid"),
        ("OPFORGE_NO_ERROR", "invalid"),
        ("OPFORGE_DEPENDENCIES_APPEND", "invalid"),
        ("OPFORGE_MAKE_PHONY", "invalid"),
        ("OPFORGE_LINE_NUMBERS", "invalid"),
        ("OPFORGE_VERBOSE_LIST", "invalid"),
        ("OPFORGE_COND_DEBUG", "invalid"),
        ("OPFORGE_TAB_SIZE", "invalid"),
        ("OPFORGE_MAX_LOOP_ITERATIONS", "invalid"),
        ("OPFORGE_PP_MACRO_DEPTH", "invalid"),
        ("OPFORGE_LABELS_FORMAT", "invalid"),
        ("OPFORGE_FILL_BYTE", "invalid"),
        ("OPFORGE_OPASM_PACKAGE", "/nonexistent/package.opasm"),
        ("OPFORGE_INCLUDE_PATHS", "/nonexistent/includes"),
        ("OPFORGE_ERROR_FILE", "/nonexistent/error.txt"),
        ("OPFORGE_DEPENDENCIES_FILE", "/nonexistent/deps.txt"),
        ("OPFORGE_LABELS_FILE", "/nonexistent/labels.txt"),
        ("OPFORGE_MODULE_PATHS", "/nonexistent/modules"),
        ("OPFORGE_INPUT_ASM_EXTS", "invalid"),
        ("OPFORGE_INPUT_INC_EXTS", "invalid"),
    ];
    let (output, bytes) = assemble("    .byte 1\n", &["--no-env", "--cpu", "68000"], &invalid);
    success(&output);
    assert_eq!(bytes, [1]);
    let (output, _) = assemble(
        MOT,
        &["--no-env", "--cpu", "68000"],
        &[("OPFORGE_SYNTAX", "mot")],
    );
    assert!(!output.status.success());
    let (output, bytes) = assemble(
        MOT,
        &["--no-env", "--cpu", "68000", "--syntax", "mot"],
        &invalid,
    );
    success(&output);
    assert_eq!(bytes, [0x42]);
}

#[test]
fn cpu_and_defines_have_explicit_overrides_and_source_cpu_wins() {
    let (output, bytes) = assemble(
        "    nop\n    .byte VALUE, OTHER\n",
        &["--cpu", "68000", "--define", "value=3"],
        &[
            ("OPFORGE_CPU", "invalid"),
            ("OPFORGE_DEFINES", "VALUE=1,OTHER=2"),
        ],
    );
    success(&output);
    assert_eq!(bytes, [0x4e, 0x71, 3, 2]);
    let (output, bytes) = assemble("    nop\n", &[], &[("OPFORGE_CPU", "68000")]);
    success(&output);
    assert_eq!(bytes, [0x4e, 0x71]);
    let (output, bytes) = assemble(
        "    .cpu 6502\n    nop\n",
        &["--cpu", "68000"],
        &[("OPFORGE_CPU", "68000")],
    );
    success(&output);
    assert_eq!(bytes, [0xea]);
}
