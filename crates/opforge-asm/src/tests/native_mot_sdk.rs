// SPDX-License-Identifier: GPL-3.0-or-later
//! Physical unmodified provider and live Desktop oracles for the native SDK path.
use super::native_source_cases::{self, Case};

const MOT: &str = include_str!("../../../../support/compat/mot.i");

fn case(name: &str, body: &str, expected: Option<&[u8]>) -> Case {
    Case {
        name: name.into(),
        cpu: "68020".into(),
        files: vec![
            (
                "entry.asm",
                format!(".syntax mot\n.module app\n.cpu 68020\n{body}\n.endmodule\n"),
            ),
            ("mot.i", MOT.into()),
        ],
        expected: expected.map(<[u8]>::to_vec),
    }
}

fn helpers() -> Vec<Case> {
    let mut cases = vec![
        case("sdk-offsets", " STRUCTURE Menu,10\n APTR Ptr1\n APTR Ptr2\n STRUCT Field,3\n LABEL SizeMenu\n .byte Menu,Ptr1,Ptr2,Field,SizeMenu,SOFFSET", Some(&[0,10,14,18,21,21])),
        case("sdk-fields", " STRUCTURE Header,20\n BYTE H\n LABEL HeaderSize\n STRUCTURE T,HeaderSize\n BYTE F0\n UBYTE F1\n WORD F2\n UWORD F3\n LONG F4\n ULONG F5\n LABEL Total\n .byte F0,F1,F2,F3,F4,F5,Total,SOFFSET", Some(&[21,22,23,25,27,31,35,35])),
        case("sdk-enum", " ENUM\n EITEM First\n EITEM Second\n ENUM 21\n EITEM Third\n .byte First,Second,Third,EOFFSET", Some(&[0,1,21,22])),
        case("sdk-bitdef", " BITDEF Test,Flag,3\n .byte TestB_Flag,TestF_Flag", Some(&[3,8])),
        case("sdk-alias", " .use compat.mot (BITDEF as BIT)\n BIT My,Flag,7\n .byte MyB_Flag,MyF_Flag", Some(&[7,128])),
        case("sdk-wildcard-move", " .use compat.mot (*)\n MOVE.L D0,A1\n move.w d4,A2\n move.l d1,d0\n move.w (a1),d2", Some(&[0x22,0x40,0x34,0x44,0x20,0x01,0x34,0x11])),
        case("sdk-address-alias", " .use compat.mot (MOVE.L as COPY)\n COPY d0,a1", Some(&[0x22,0x40])),
        case("sdk-branch-alias", " .use compat.mot (SHORT_BEQ as Skip, SHORT_BCS as Carry, RESTORE_A as Restore)\nstart:\n Restore (sp)+,a6\n Skip start\n Carry start", Some(&[0x2c,0x5f,0x67,0xfc,0x65,0xfa])),
    ];
    for (name, body) in [
        ("sdk-numeric-name", " STRUCTURE 42,10"),
        ("sdk-reserved-offset", " STRUCTURE T,0\n APTR SOFFSET"),
        ("sdk-reserved-enum", " ENUM\n EITEM EOFFSET"),
        ("sdk-negative-enum", " ENUM -2"),
        ("sdk-negative-struct", " STRUCTURE T,0\n STRUCT Item,-1"),
        ("sdk-invalid-word", " WORD 3"),
        ("sdk-bit-overflow", " BITDEF T,F,32"),
        ("sdk-bit-name", " BITDEF T,1,1"),
        (
            "sdk-bit-alias",
            " .use compat.mot (BITDEF as BIT)\n BIT T,F,32",
        ),
        (
            "sdk-field-alias",
            " .use compat.mot (WORD as LONG)\n STRUCTURE T,0\n LONG N",
        ),
        (
            "sdk-move-alias",
            " .use compat.mot (MOVE.L as COPY)\n COPY d0,a8",
        ),
        (
            "sdk-restore-alias",
            " .use compat.mot (RESTORE_A as Restore)\n Restore (sp)+,a7",
        ),
        ("sdk-assign", " INCLUDE <SDK:start.i>"),
        ("sdk-traversal", " INCLUDE '../start.i'"),
    ] {
        cases.push(case(name, &format!("{body}\n .byte 1"), None));
    }
    cases
}

const ROOTS: &[&str] = &["-I", "Work:sdk", "-I", "Work:lib"];

fn includes() -> Vec<Case> {
    [
        ("sdk-angle", " INCLUDE <start.i>", Some(5)),
        ("sdk-single", " INCLUDE 'start.i'", Some(5)),
        ("sdk-quoted", " INCLUDE \"start.i\"", Some(5)),
        ("sdk-local-wins", " INCLUDE \"both.i\"", Some(6)),
        ("sdk-angle-ambiguous", " INCLUDE <both.i>", None),
        ("sdk-roots-ambiguous", " INCLUDE \"dup.i\"", None),
        ("sdk-dotted", " .include \"both.i\"", Some(6)),
        (
            "sdk-alias-include",
            " .use compat.mot (INCLUDE as READ)\n READ \"start.i\"",
            Some(5),
        ),
        (
            "sdk-user-template",
            "READ .macro\n .include .callerpath(\"start.i\")\n.endmacro\n .READ",
            None,
        ),
        ("sdk-incbin-local", " INCBIN \"start.i\"", None),
    ]
    .into_iter()
    .map(|(name, body, byte)| {
        let expected = byte.map(|n| vec![n]);
        let mut fixture = case(name, " .include \"gfx/call.i\"", expected.as_deref());
        fixture.files.extend([
            ("gfx/call.i", format!(".syntax mot\n{body}\n")),
            ("gfx/both.i", ".byte 6\n".into()),
            ("sdk/start.i", ".syntax opforge\n.byte 5\n".into()),
            ("sdk/both.i", ".byte 3\n".into()),
            ("sdk/dup.i", ".byte 8\n".into()),
            ("lib/dup.i", ".byte 9\n".into()),
        ]);
        fixture
    })
    .collect()
}

#[test]
fn desktop_sdk_oracles() {
    for case in helpers() {
        native_source_cases::checked_oracle_with_args(&case, &[]);
    }
    for case in includes() {
        native_source_cases::checked_oracle_with_args(&case, ROOTS);
    }
}

#[test]
#[ignore = "requires FS-UAE"]
fn native_mot_sdk_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    // Collect diagnostics for both groups even when one case fails.
    let mut cases = helpers();
    let mut args = vec![&[][..]; cases.len()];
    cases.extend(includes());
    args.resize(cases.len(), ROOTS);
    native_source_cases::run_with_args(&root, &image, &cases, &args, &vec![None; cases.len()]);
}
