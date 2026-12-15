// SPDX-License-Identifier: GPL-3.0-or-later
use std::{fs, process::Command};

fn build(source: &[u8], cpu: &str, flags: &[&str]) -> Result<Vec<u8>, String> {
    let dir = tempfile::tempdir().unwrap();
    let base = dir.path();
    for root in ["assets", "dup"] {
        fs::create_dir(base.join(root)).unwrap();
        fs::write(base.join(root).join("pixels.bin"), [7, 9]).unwrap();
    }
    fs::write(base.join("main.s"), source).unwrap();
    fs::write(base.join("nested.i"), b".syntax mot\n* gro\xdf\n dc.b 6\n").unwrap();
    let result = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(base)
        .args(["--no-env", "--cpu", cpu])
        .args(flags)
        .args(["-b", "out.bin", "main.s"])
        .output()
        .unwrap();
    if result.status.success() {
        Ok(fs::read(base.join("out.bin")).unwrap())
    } else {
        assert!(!base.join("out.bin").exists());
        Err(String::from_utf8_lossy(&result.stderr).into_owned())
    }
}
const MOT: &[&str] = &["--syntax", "mot"];
const SPEED: &[&str] = &["--syntax", "mot", "--syntax-optimizations", "vasm-speed"];

#[test]
fn legacy_comment_bytes_are_physical_file_and_family_local() {
    let source = b"; caf\xe9\r\n .byte 1\r\n";
    assert!(build(source, "68080", &[])
        .unwrap_err()
        .contains("encoding"));
    assert!(build(source, "6502", MOT).is_err());
    assert!(build(b".syntax opforge\n; caf\xe9\n .byte 2\n", "68080", MOT).is_err());
    assert!(build(b" dc.b \"\xe9\"\n", "68080", MOT).is_err());
    assert_eq!(build(source, "68080", MOT).unwrap(), [1]);
    assert_eq!(
        build(
            b".syntax mot\n include \"nested.i\"\n dc.b 5\t* Gr\xfc\xdfe\n",
            "68080",
            &[]
        )
        .unwrap(),
        [6, 5]
    );
}

#[test]
fn assigned_directory_requires_explicit_roots_and_unambiguous_binary() {
    let source =
        b" incdir \"Drive:Game/\"\nimage incbin \"pixels.bin\"\nendimage\n .word endimage-image\n";
    assert!(build(source, "68080", MOT).is_err());
    assert_eq!(
        build(source, "68080", &["--syntax", "mot", "-Iassets"]).unwrap(),
        [7, 9, 0, 2]
    );
    assert!(build(source, "68080", &["--syntax", "mot", "-Iassets", "-Idup"]).is_err());
    assert!(build(
        b" incdir \"../other\"\n .byte 0\n",
        "68080",
        &["--syntax", "mot", "-Iassets"]
    )
    .is_err());
}

#[test]
fn comments_products_and_case_distinct_local_labels() {
    let source =
        b"entry\n bra.b .ok\n.OK nop * done\n.ok\n bra.b .OK\n dc.w 3*4,24/3\n dc.b \"*\",0\n";
    assert_eq!(
        build(source, "68080", SPEED).unwrap(),
        [0x60, 2, 0x4e, 0x71, 0x60, 0xfc, 0, 12, 0, 8, 42, 0]
    );
    for source in [
        " dc.w 2 * 3\n",
        " dc.w *\n",
        " ds.l 65536*65536\n",
        " ds.b 2*0\n",
        " A EQU 1 * 2\n",
    ] {
        assert!(build(source.as_bytes(), "68080", MOT).is_err(), "{source}");
    }
}

#[test]
fn defined_switch_is_distinct_from_its_value() {
    let source = b" ifd OPTION\n dc.b 5\n endc\n ifnd OPTION\n dc.b 3\n endc\n";
    assert_eq!(build(source, "68080", MOT).unwrap(), [3]);
    for flag in ["-DOPTION=0", "-DOPTION=1"] {
        assert_eq!(
            build(source, "68080", &["--syntax", "mot", flag]).unwrap(),
            [5]
        );
    }
}

#[test]
fn earlier_shrinks_do_not_invalidate_an_explicit_short_branch() {
    let mut source = String::from("entry:\n");
    source.push_str(&" lea done,a0\n".repeat(150));
    source.push_str(" beq.b done\n nop\ndone:\n rts\n");
    let bytes = build(source.as_bytes(), "68080", SPEED).unwrap();
    assert_eq!(&bytes[600..], [0x67, 2, 0x4e, 0x71, 0x4e, 0x75]);
    assert!(build(b" beq.b far\n .fill byte,300,0\nfar: rts\n", "68080", SPEED).is_err());
    assert_eq!(
        build(b" lea wave+(12*4),a0\n rts\nwave: dc.w 0\n", "68080", SPEED).unwrap()[..4],
        [0x41, 0xfa, 0, 52]
    );
}

#[test]
fn speed_shortcuts_preserve_signed_limits_and_address_modes() {
    // Apollo vasm 2.0g -m68080 -m68881 -Fbin -opt-speed -wfail.
    let source=b"VERSION equ 454\n move.w VERSION,d5\n cmp.l #$12,16(a0)\n add.l #$808,d0\n cmp.w #0,d2\n lea -3(a0),a0\n adda.w #64,a0\n move.l (a0,d0*4),a0\n add.l #32768,d1\n lea 3(a0),a1\n";
    assert_eq!(
        build(source, "68080", SPEED).unwrap(),
        [
            0x3a, 0x38, 1, 0xc6, 0x4e, 0x28, 0, 18, 0, 16, 6, 0xc0, 8, 8, 0x4a, 0x42, 0x57, 0x88,
            0x41, 0xe8, 0, 64, 0x20, 0x70, 4, 0, 0xd2, 0xbc, 0, 0, 0x80, 0, 0x43, 0xe8, 0, 3
        ]
    );
}

#[test]
fn active_search_policy_stays_with_its_file() {
    let source = b" if 0\n incdir \"Drive:Game/\"\n endc\n incbin \"pixels.bin\"\n";
    assert!(build(source, "68080", &["--syntax", "mot", "-Iassets"]).is_err());
    let source = b" incdir \"A:\"\n incdir \"B:\"\n incbin \"pixels.bin\"\n";
    assert!(build(source, "68080", &["--syntax", "mot", "-Iassets"]).is_err());
}

#[test]
fn column_one_template_and_explicit_widths_survive_the_preset() {
    let source = b"emit .macro\n .byte 9\n.endmacro\nglobal:\n.emit\n .byte 1\n beq.w global\n";
    assert_eq!(
        build(source, "68080", SPEED).unwrap(),
        [9, 1, 0x67, 0, 0xff, 0xfc]
    );
    assert!(build(b" beq.auto next\nnext: nop\n", "68080", MOT).is_err());
    assert!(build(
        b".syntax opforge\n beq.auto next\nnext: nop\n",
        "68080",
        SPEED
    )
    .is_err());
}
