// SPDX-License-Identifier: GPL-3.0-or-later

use std::fs;
use std::path::Path;
use std::process::{Command, Output};

use tempfile::tempdir;
use vm::runtime_bootstrap::CPU_SUPPORT_COMMON_PACKAGE;
#[cfg(feature = "vm-runtime-opasm-unbundled")]
use vm::runtime_bootstrap::CPU_SUPPORT_DIRECTORY;

fn write_packages(directory: &Path, families: &[&str]) {
    for (family, support) in engine::build_cpu_support_packages().unwrap() {
        if families.contains(&family) {
            let family_dir = directory.join(family);
            fs::create_dir_all(&family_dir).unwrap();
            fs::write(family_dir.join(CPU_SUPPORT_COMMON_PACKAGE), support.common).unwrap();
            for (cpu, bytes) in support.cpus {
                fs::write(family_dir.join(format!("{cpu}.opasm")), bytes).unwrap();
            }
        }
    }
}

fn assemble(executable: &Path, directory: &Path, source: &str, options: &[&str]) -> Output {
    fs::write(directory.join("input.asm"), source).unwrap();
    Command::new(executable)
        .current_dir(directory)
        .env_remove("OPFORGE_OPASM_PACKAGE")
        .env_remove("OPFORGE_CPU")
        .args(["-i", "input.asm", "--bin", "output.bin"])
        .args(options)
        .output()
        .unwrap()
}

fn assert_output(directory: &Path, output: Output, expected: &[u8]) {
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert_eq!(fs::read(directory.join("output.bin")).unwrap(), expected);
}

#[test]
fn explicit_directory_loads_cpu_families_as_the_source_switches() {
    let directory = tempdir().unwrap();
    let root = directory.path();
    write_packages(&root.join("vm"), &["intel8080", "mos6502", "motorola68000"]);
    fs::write(root.join("vm/intel8080/z80.opasm"), b"unused CPU").unwrap();
    let source =
        "    mvi a,$42\n.cpu 6502\n    lda #$42\n.cpu 65c02\n    stz $10\n.cpu 68020\n    nop\n.cpu 6502\n    nop\n";
    let output = assemble(
        Path::new(env!("CARGO_BIN_EXE_opforge")),
        root,
        source,
        &["--cpu", "8085", "-P", "vm"],
    );
    assert_output(
        root,
        output,
        &[0x3e, 0x42, 0xa9, 0x42, 0x64, 0x10, 0x4e, 0x71, 0xea],
    );
}

#[test]
fn source_preamble_can_select_a_family_without_the_implicit_default_package() {
    let directory = tempdir().unwrap();
    let root = directory.path();
    let executable = Path::new(env!("CARGO_BIN_EXE_opforge"));
    write_packages(&root.join("vm"), &["intel8080", "mos6502", "motorola68000"]);
    fs::write(root.join("vm/intel8080/8085.opasm"), b"unused default").unwrap();
    fs::write(root.join("vm/intel8080/z80.opasm"), b"inactive CPU").unwrap();
    fs::remove_file(root.join("vm/motorola68000/m68020.opasm")).unwrap();
    let source = "; select only what runs\n.module main\n.if 0\n.cpu z80\n.endif\n.cpu 6502\n    nop\n.endmodule\n";
    let output = assemble(executable, root, source, &["--package-path", "vm"]);
    assert_output(root, output, &[0xea]);

    let missing_initial = assemble(executable, root, source, &["--cpu", "68020", "-P", "vm"]);
    assert!(!missing_initial.status.success());
    assert!(String::from_utf8_lossy(&missing_initial.stderr).contains("m68020.opasm"));

    let missing = assemble(executable, root, ".cpu 6502\n.cpu 68020\n", &["-P", "vm"]);
    assert!(!missing.status.success());
    assert!(String::from_utf8_lossy(&missing.stderr).contains("m68020.opasm"));
    fs::write(root.join("vm/motorola68000/m68020.opasm"), b"invalid").unwrap();
    let corrupt = assemble(executable, root, ".cpu 6502\n.cpu 68020\n", &["-P", "vm"]);
    assert!(!corrupt.status.success());
    assert!(String::from_utf8_lossy(&corrupt.stderr).contains("Cannot load runtime package"));
}

#[test]
fn zilog_source_assembles_identically_with_split_and_combined_packages() {
    let directory = tempdir().unwrap();
    let root = directory.path();
    let executable = Path::new(env!("CARGO_BIN_EXE_opforge"));
    write_packages(&root.join("vm"), &["intel8080"]);
    fs::write(
        root.join("combined.opasm"),
        engine::build_default_runtime_package_bytes().unwrap(),
    )
    .unwrap();

    for package in [["-P", "vm"], ["--opasm-package", "combined.opasm"]] {
        let source = ".module main
.cpu z80
.org $1000
 SUB 10h
 SUB A,10h
 ADD A,B
 ADD HL,BC
 IN A,(0C0h)
 ADD B
 SUB B
 PUSH IX
.endmodule
";
        assert_output(
            root,
            assemble(executable, root, source, &package),
            &[
                0xd6, 0x10, 0xd6, 0x10, 0x80, 0x09, 0xdb, 0xc0, 0x80, 0x90, 0xdd, 0xe5,
            ],
        );
        let intel = ".module main
.cpu 8085
.org $1000
 SUI 10h
 SUB B
 ADD B
.endmodule
";
        assert_output(
            root,
            assemble(executable, root, intel, &package),
            &[0xd6, 0x10, 0x90, 0x80],
        );
        let options = [package[0], package[1], "--hex", "output.hex"];
        for (name, source, reference) in [
            (
                "z80_simple",
                include_str!("../../../examples/z80/z80_simple.asm"),
                include_str!("../../../examples/reference/z80/z80_simple.hex"),
            ),
            (
                "z80_allmodes",
                include_str!("../../../examples/z80/z80_allmodes.asm"),
                include_str!("../../../examples/reference/z80/z80_allmodes.hex"),
            ),
        ] {
            let output = assemble(executable, root, source, &options);
            assert!(
                output.status.success(),
                "{name} with {package:?}: {}",
                String::from_utf8_lossy(&output.stderr)
            );
            let actual = fs::read_to_string(root.join("output.hex")).unwrap();
            assert!(
                actual.lines().eq(reference.lines()),
                "{name} with {package:?}: {actual}"
            );
        }
    }
}

#[cfg(feature = "vm-runtime-opasm-unbundled")]
#[test]
fn unbundled_executable_loads_sibling_packages_from_another_working_directory() {
    let directory = tempdir().unwrap();
    let root = directory.path();
    let install = root.join("install");
    fs::create_dir(&install).unwrap();
    let source_executable = Path::new(env!("CARGO_BIN_EXE_opforge"));
    let executable = install.join(source_executable.file_name().unwrap());
    fs::copy(source_executable, &executable).unwrap();
    write_packages(&install.join(CPU_SUPPORT_DIRECTORY), &["mos6502"]);
    let output = assemble(&executable, root, ".cpu 6502\n    nop\n", &[]);
    assert_output(root, output, &[0xea]);
}
