// SPDX-License-Identifier: GPL-3.0-or-later
//! Standalone Hunk units. The output basename is an exact part of the proof.
use super::native_source_cases::{self, Case};

fn cases() -> Vec<Case> {
    fn unit(body: &[u32]) -> Vec<u8> {
        [999u32, 2, 0x6f75742e, 0x62696e00, 1000, 1, 0x434f4445, 1001]
            .iter()
            .chain(body)
            .chain([&1010])
            .flat_map(|x| x.to_be_bytes())
            .collect()
    }
    let probe = |name: &str, source: &str, expected: Option<Vec<u8>>| Case {
        name: format!("unit-{name}"),
        cpu: "68020".into(),
        files: vec![
            ("entry.asm", source.to_owned()),
            (
                "mot.i",
                include_str!("../../../../support/compat/mot.i").to_owned(),
            ),
        ],
        expected,
    };
    let mut cases = vec![
        probe(
            "explicit",
            ".cpu 68020\n.export _Answer\n nop\n_Answer: moveq #42,d0\n rts\n",
            Some(unit(&[
                2, 0x4e71702a, 0x4e754e71, 1007, 0x01000002, 0x5f416e73, 0x77657200, 2, 0,
            ])),
        ),
        probe(
            "reloc",
            ".cpu 68020\n.export _Table\n_Table:\n .long _Table+4\n rts\n",
            Some(unit(&[
                2, 4, 0x4e754e71, 1004, 1, 0, 0, 0, 1007, 0x01000002, 0x5f546162, 0x6c650000, 0, 0,
            ])),
        ),
        probe(
            "multi",
            ".syntax mot\n.cpu 68020\n XDEF _Zed,_Bee\n_Zed:\n nop\n_Bee:\n rts\n",
            Some(unit(&[
                1, 0x4e714e75, 1007, 0x01000001, 0x5f426565, 2, 0x01000001, 0x5f5a6564, 0, 0,
            ])),
        ),
        probe(
            "case-field",
            ".syntax mot\n.cpu 68020\n XDEF _Version\nDRI_VERSION EQU 2\ndri_Version EQU 4\n_Version:\n moveq #dri_Version,d0\n rts\n DC.W DRI_VERSION,dri_Version\n",
            Some(unit(&[
                2, 0x70044e75, 0x00020004, 1007, 0x01000002, 0x5f566572, 0x73696f6e, 0, 0,
            ])),
        ),
        probe(
            "odd",
            ".cpu 68020\n .byte 42\n",
            Some(unit(&[1, 0x2a000000])),
        ),
    ];
    let mut branch = probe(
        "transformed-relative",
        ".cpu 68080\nagain: nop\n dbra.l d0,again\n dbra.l d1,done\n nop\ndone: rts\n",
        Some(unit(&[4, 0x4e7151c8, 0xfffd51c9, 0x00054e71, 0x4e754e71])),
    );
    branch.cpu = "68080".into();
    cases.push(branch);
    for (name, declaration) in [
        ("missing", ".export _Missing"),
        ("wrong-case", ".export _answer"),
        ("duplicate", ".export _Answer\n.export _Answer"),
        ("absolute", "Number = 4\n.export Number"),
        ("expression", ".export _Answer+4"),
        ("qualified", ".export a.b"),
        ("invalid", " XDEF _Answer+4"),
        ("private", " XDEF __mot_equ_0\n__mot_equ_0: nop"),
        ("duplicate-xdef", " XDEF _Answer,_Answer"),
        ("reserved-alias", " .use compat.mot (DC.B as XDEF)\n XDEF 1"),
        ("unresolved", " XREF _Unknown\n DC.W _Unknown"),
    ] {
        cases.push(probe(
            name,
            &format!(".syntax mot\n.cpu 68020\n{declaration}\n_Answer: rts\n"),
            None,
        ));
    }
    cases
}

#[test]
fn desktop_object_controls() {
    for case in cases() {
        native_source_cases::object_oracle(&case);
    }
}

#[test]
#[ignore = "requires FS-UAE"]
fn native_units_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    native_source_cases::run_objects(&root, &image, &cases());
}
