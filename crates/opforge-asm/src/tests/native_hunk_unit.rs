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
            "instruction-and-local",
            ".cpu 68020\n.extern _Ref\nhere: move.l #_Ref+4,d0\n .long _Ref-4,here\n rts\n",
            Some(unit(&[
                4, 0x203c0000, 0x0004ffff, 0xfffc0000, 0x00004e75, 1004, 1, 0, 10, 0, 1007,
                0x81000001, 0x5f526566, 2, 2, 6, 0,
            ])),
        ),
        probe(
            "import-alias",
            ".syntax mot\n.cpu 68020\n.extern _Vec\nVal EQU _Vec\n .long Val\n rts\n",
            Some(unit(&[
                2, 0, 0x4e754e71, 1007, 0x81000001, 0x5f566563, 1, 0, 0,
            ])),
        ),
        probe(
            "external-data",
            ".cpu 68020\n.extern _Ref\n .long _Ref+4,_Ref\n",
            Some(unit(&[
                2, 4, 0, 1007, 0x81000001, 0x5f526566, 2, 0, 4, 0,
            ])),
        ),
        probe(
            "external-word",
            ".cpu 68020\n.extern _Vec\n jsr _Vec(a6)\n jsr _Vec+4(a6)\n",
            Some(unit(&[
                2, 0x4eae0000, 0x4eae0004, 1007, 0x83000001, 0x5f566563, 2, 2, 6, 0,
            ])),
        ),
        probe(
            "absolute-import",
            ".cpu 68020\n.extern _Vec, allow_absolute\n_Vec = -78\n jsr _Vec(a6)\n",
            Some(unit(&[
                1, 0x4eaeffb2, 1007, 0x02000001, 0x5f566563, 0xffffffb2, 0,
            ])),
        ),
        probe(
            "xref",
            ".syntax mot\n.cpu 68020\n XDEF _Run\n XREF _Vec,_Ext\n_Vec EQU -78\n_Run:\n jsr _Vec(a6)\n jsr _Ext(a6)\n DC.L _Ext\n",
            Some(unit(&[
                3, 0x4eaeffb2, 0x4eae0000, 0, 1007, 0x83000001, 0x5f457874, 1, 6, 0x81000001,
                0x5f457874, 1, 8, 0x02000001, 0x5f566563, 0xffffffb2, 0x01000001, 0x5f52756e, 0,
                0,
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
        ("strict", ".extern _Vec\n_Vec EQU -78"),
        ("bad-policy", ".extern _Vec, anything"),
        ("duplicate-import", " XREF _Vec\n XREF _Vec"),
        ("conflict", " XREF _Vec\n XDEF _Vec"),
        ("late-import", "_Vec EQU 1\n XREF _Vec"),
        ("mutable-import", " XREF _Vec\n_Vec SET 1"),
        ("label-import", " XREF _Vec\n_Vec: nop"),
        ("not-scalar", " XREF _Vec\n_Vec EQU _Answer"),
        ("unknown", " jsr _Missing(a6)"),
        (
            "unsupported-condition",
            ".extern _Vec\n .if _Vec\n nop\n .endif",
        ),
        (
            "import-comparison",
            ".extern _Vec\n .if _Vec==0\n nop\n .endif",
        ),
        ("import-fill", ".extern _Vec\n .fill byte, _Vec+2, 0"),
        ("import-reserve", ".extern _Vec\n .res byte, _Vec+2"),
        ("import-align", ".extern _Vec\n .align _Vec+4"),
        ("import-count", ".extern _Vec\n .for _Vec+1\n nop\n .endfor"),
        (
            "import-while",
            ".extern _Vec\n .while _Vec\n nop\n .endwhile",
        ),
        ("import-nonlinear", ".extern _Vec\n jsr _Vec*2(a6)"),
        ("unsupported-branch", ".extern _Vec\n bne _Vec"),
        ("unsupported-pc", ".extern _Vec\n jsr _Vec(pc)"),
        ("overflow-displacement", ".extern _Vec\n jsr _Vec+32768(a6)"),
        (
            "underflow-displacement",
            ".extern _Vec\n jsr _Vec-32769(a6)",
        ),
        ("unsupported-base", " XREF _Vec\n jsr _Vec(a5)"),
        ("unsupported-instruction", " XREF _Vec\n jmp _Vec(a6)"),
        ("unsupported-expression", " XREF _Vec\n .long _Vec*2"),
        ("xref-alias", " .use compat.mot (DC.B as XREF)\n XREF 1"),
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
