// SPDX-License-Identifier: GPL-3.0-or-later

use std::{fs, path::Path, process::Command};

fn build(dir: &Path, input: &str, options: &[&str]) -> Result<Vec<u8>, String> {
    let output = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(dir)
        .env("NO_COLOR", "1")
        .args(["--no-env", "--cpu", "68000", "-i", input, "-b", "out.bin"])
        .args(options)
        .output()
        .unwrap();
    if !output.status.success() {
        return Err(String::from_utf8_lossy(&output.stderr).into_owned());
    }
    Ok(fs::read(dir.join("out.bin")).unwrap())
}

#[test]
fn short_source_does_not_select_motorola_notation() {
    let tmp = tempfile::tempdir().unwrap();
    let dir = tmp.path();
    fs::write(dir.join("start.S"), "    INCLUDE \"data.i\"\n").unwrap();
    fs::write(dir.join("data.i"), ".byte 9\n").unwrap();
    assert!(build(dir, "start.S", &[]).unwrap_err().contains("INCLUDE"));
    assert_eq!(build(dir, "start.S", &["--syntax", "mot"]).unwrap(), [9]);
    assert!(build(dir, "start.S", &["--input-asm-ext", "asm"])
        .unwrap_err()
        .contains("source extensions"));
}

#[test]
fn folder_root_and_module_discovery_accept_both_spellings_and_reject_collisions() {
    let tmp = tempfile::tempdir().unwrap();
    let dir = tmp.path();
    let main = ".module main\n.use symbols\n.use constants\n.byte symbols.first,constants.second\n.endmodule\n";
    fs::write(dir.join("main.I"), main).unwrap();
    fs::write(
        dir.join("symbols.s"),
        ".module symbols\n.pub\nfirst = 1\n.endmodule\n",
    )
    .unwrap();
    fs::write(
        dir.join("constants.i"),
        ".module constants\n.pub\nsecond = 2\n.endmodule\n",
    )
    .unwrap();
    assert_eq!(build(dir, ".", &[]).unwrap(), [1, 2]);
    assert!(build(dir, "main.I", &[])
        .unwrap_err()
        .contains("source extensions"));
    fs::write(dir.join("main.asm"), ".byte 3\n").unwrap();
    assert!(build(dir, ".", &[]).unwrap_err().contains("multiple main"));
    assert_eq!(build(dir, ".", &["--input-inc-ext", "inc"]).unwrap(), [3]);
    fs::copy(dir.join("constants.i"), dir.join("constants.inc")).unwrap();
    assert!(build(dir, ".", &["--input-asm-ext", "s"])
        .unwrap_err()
        .contains("Ambiguous module"));
}
