// SPDX-License-Identifier: GPL-3.0-or-later
use std::{fs, process::Command};

fn build(root: &str, body: &str, flags: &[&str]) -> Result<Vec<u8>, String> {
    let dir = tempfile::tempdir().unwrap();
    let base = dir.path();
    for dir in ["gfx", "lib", "sdk"] {
        fs::create_dir(base.join(dir)).unwrap();
    }
    fs::write(base.join("main.s"), root).unwrap();
    fs::write(base.join("gfx/call.i"), body).unwrap();
    fs::write(base.join("gfx/map.bin"), [0, 0xff, 3]).unwrap();
    fs::write(base.join("lib/map.bin"), [42]).unwrap();
    fs::write(base.join("sdk/both.i"), ".byte 3\n").unwrap();
    fs::write(base.join("gfx/both.i"), ".byte 6\n").unwrap();
    fs::write(base.join("sdk/fallback.bin"), [99]).unwrap();
    fs::write(base.join("sdk/dup.i"), ".byte 8\n").unwrap();
    fs::write(base.join("lib/dup.i"), ".byte 9\n").unwrap();
    fs::write(base.join("sdk/start.i"), ".syntax opforge\n.byte 5\n").unwrap();
    fs::write(
        base.join("lib/template.i"),
        "LOAD .macro file\n .incbin .file\n .incbin .callerpath(.file)\n.endmacro\n",
    )
    .unwrap();
    let compat = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../support/compat");
    let result = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(base)
        .args(["--no-env", "--cpu", "68000", "-M"])
        .arg(compat)
        .args(["-I", "sdk", "-b", "out.bin", "main.s"])
        .args(flags)
        .output()
        .unwrap();
    if !result.status.success() {
        assert!(!base.join("out.bin").exists());
        return Err(String::from_utf8_lossy(&result.stderr).to_string());
    }
    Ok(fs::read(base.join("out.bin")).unwrap())
}

#[test]
fn binary_file_calls_use_the_physical_invocation() {
    let root = ".include \"lib/template.i\"\n.include \"gfx/call.i\"\n";
    assert_eq!(
        build(root, " .LOAD \"map.bin\"\n", &[]).unwrap(),
        [42, 0, 255, 3]
    );
    let mot = ["--syntax", "mot"];
    let root =
        ".module main\n.use compat.mot (INCBIN as LOAD)\n.include \"gfx/call.i\"\n.endmodule\n";
    for spelling in [" INCBIN", " LOAD"] {
        assert_eq!(
            build(root, &format!("{spelling} \"map.bin\" ; binary\n"), &mot).unwrap(),
            [0, 255, 3]
        );
        for filename in ["fallback.bin", "../lib/map.bin", "SYS:map.bin"] {
            assert!(build(root, &format!("{spelling} \"{filename}\"\n"), &mot).is_err());
        }
    }
    assert!(build(root, " .incbin .callerpath(\"map.bin\")\n", &mot).is_err());
    assert!(build(".include \"gfx/call.i\"\n", " INCBIN \"map.bin\"\n", &[]).is_err());
    assert_eq!(
        build(".include \"gfx/call.i\"\n", " INCBIN \"map.bin\"\n", &mot).unwrap(),
        [0, 255, 3]
    );
}

const MOT: &[&str] = &["--syntax", "mot"];

#[test]
fn assignments_and_location_counter() {
    let body = "WIDTH EQU 10\nV SET 3\nV SET V+2\n .byte WIDTH,V\nhere EQU *\nnext EQU *+1\n .byte here,next\n";
    assert_eq!(build(body, "", MOT).unwrap(), [10, 5, 2, 3]);
    for bad in [
        "A EQU 1 + 2",
        "A SET *2",
        "A EQU 2**3",
        "A EQU 1 * 2",
        "A EQU 1+2<<3",
        "A EQU 1!2+1",
    ] {
        assert!(build(&format!("{bad}\n .byte A\n"), "", MOT).is_err());
    }
}

#[test]
fn local_branches_and_trailing_comments() {
    let body = "Start:\n.loop:\n nop * header\n bne.s .loop\nNext\n.loop:\n nop\n bne.s .loop\n moveq #1,d0 * comment\n";
    assert_eq!(
        build(body, "", MOT).unwrap(),
        [0x4e, 0x71, 0x66, 0xfc, 0x4e, 0x71, 0x66, 0xfc, 0x70, 1]
    );
    assert!(build(".loop:\n nop\n", "", MOT).is_err());
    assert!(build(body, "", &[]).is_err());
    assert!(build(" DC.B 1 * 2\n", "", MOT).is_err());
    assert!(build(" moveq #1,d0 * 2\n", "", MOT).is_err());
    assert_eq!(build(" DC.B \"1 * 2\",0\n", "", MOT).unwrap(), b"1 * 2\0");
}

#[test]
fn sdk_paths_require_unique_candidates() {
    let root = ".include \"gfx/call.i\"\n";
    assert_eq!(build(root, " INCLUDE <start.i>\n", MOT).unwrap(), [5]);
    assert!(build(root, " INCLUDE <both.i>\n", MOT)
        .unwrap_err()
        .contains("Ambiguous"));
    for path in ["\"start.i\"", "'start.i'"] {
        assert_eq!(
            build(root, &format!(" INCLUDE {path}\n"), MOT).unwrap(),
            [5]
        );
    }
    assert_eq!(build(root, " INCLUDE \"both.i\"\n", MOT).unwrap(), [6]);
    assert!(build(
        root,
        " INCLUDE \"dup.i\"\n",
        &["--syntax", "mot", "-I", "lib"]
    )
    .unwrap_err()
    .contains("Ambiguous"));
    for path in [
        "<SDK:start.i>",
        "<../sdk/start.i>",
        "'../sdk/start.i'",
        "'SDK:start.i'",
    ] {
        assert!(build(root, &format!(" INCLUDE {path}\n"), MOT).is_err());
    }
}

#[test]
fn profile_state_does_not_change_ordinary_conditional_assignments() {
    for (name, flags) in [("ordinary", MOT), ("__mot_section_open", &[][..])] {
        let body = format!("{name} :?= 3\n.byte {name}\n{name} := 5\n.byte {name}\n");
        assert_eq!(build(&body, "", flags).unwrap(), [5, 5]);
    }
}

#[test]
fn explicit_section_placement_and_memory() {
    let body=".region ram,0,$ff\n SECTION gfx,DATA_C\n DC.B 1,2\n SECTION text,CODE_F\n nop\n.endsection\n.place gfx in ram\n.place text in ram\n.output \"out.bin\",format=bin,sections=gfx,text\n";
    assert_eq!(build(body, "", MOT).unwrap(), [1, 2, 0x4e, 0x71]);
    assert!(build(" SECTION bad,DATA_X\n.endsection\n", "", MOT).is_err());
    let paired = body
        .replace(" SECTION gfx,DATA_C", ".section gfx,kind=data,memory=chip")
        .replace(
            " SECTION text,CODE_F",
            ".endsection\n.section text,kind=code,memory=fast",
        );
    assert_eq!(build(&paired, "", MOT).unwrap(), [1, 2, 0x4e, 0x71]);
    assert!(build(
        &body.replace(" SECTION gfx,DATA_C", ".section gfx,kind=data"),
        "",
        MOT
    )
    .is_err());
    assert!(build(".section bad,kind=data\n .byte 1\n", "", MOT).is_err());
}

#[test]
fn only_checked_source_templates_can_use_the_include_fallback() {
    let source = ".use compat.mot (INCLUDE as READ)\n READ \"start.i\"\n";
    assert_eq!(build(source, "", MOT).unwrap(), [5]);
    let custom = "READ .macro\n .include .callerpath(\"start.i\")\n.endmacro\n .READ\n";
    for profile in [MOT, &[]] {
        assert!(build(custom, "", profile)
            .unwrap_err()
            .contains("file not found"));
    }
}
