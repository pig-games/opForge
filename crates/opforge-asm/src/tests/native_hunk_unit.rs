// SPDX-License-Identifier: GPL-3.0-or-later
//! Standalone Hunk units. The output basename is an exact part of the proof.
use super::native_source_cases::{self, Case};

fn probe(name: &str, source: &str, expected: Option<Vec<u8>>) -> Case {
    Case {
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
    }
}

fn cases() -> Vec<Case> {
    fn unit(body: &[u32]) -> Vec<u8> {
        [999u32, 2, 0x6f75742e, 0x62696e00, 1000, 1, 0x434f4445, 1001]
            .iter()
            .chain(body)
            .chain([&1010])
            .flat_map(|x| x.to_be_bytes())
            .collect()
    }
    let mut cases = vec![
        probe(
            "filled-align",
            ".cpu 68020\n .byte $12\n .align 4,$a5,3\n .byte $34\n .align 8,$fe\n",
            Some(unit(&[2, 0x12a5a534, 0xfefefefe])),
        ),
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
        ("import-pad", ".extern _Vec\n .align 4, _Vec"),
        ("import-offset", ".extern _Vec\n .align 4, 0, _Vec"),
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

fn section_cases() -> Vec<Case> {
    fn object(words: &[u32]) -> Option<Vec<u8>> {
        Some(
            [999u32, 2, 0x6f75742e, 0x62696e00]
                .iter()
                .chain(words)
                .flat_map(|x| x.to_be_bytes())
                .collect(),
        )
    }
    let body = r#".cpu 68020
.export _C
.export _D
.export _B
.extern _E
.section text,kind=code,memory=fast
 nop
_C:
 .long _D+4,_E
 rts
.endsection
.section gfx,kind=data,memory=chip
 .long _B
_D:
 .long _E-4,_C
 .byte $23
.endsection
.section work,kind=bss
 .res byte, 6
_B:
 .res byte, 2
.endsection
.output "out.bin",format=hunk-object,sections=text,gfx,work
"#;
    let mot = format!(
        ".syntax mot\n{}",
        body.replace(
            ".section text,kind=code,memory=fast",
            " SECTION text,CODE_F"
        )
        .replace(".section gfx,kind=data,memory=chip", " SECTION gfx,DATA_C")
        .replace(".section work,kind=bss", " SECTION work,BSS")
        .replace(".endsection\n", "")
    );
    // Offsets: _C=2, _D=4 and _B=6. Both initialized hunks reference
    // _E. The data relocations group by target index, not by field offset.
    let mixed = object(&[
        1000, 1, 0x74657874, 0x800003e9, 3, 0x4e710000, 0x00080000, 0x00004e75, 1004, 1, 1, 2, 0,
        1007, 0x81000001, 0x5f450000, 1, 6, 0x01000001, 0x5f430000, 2, 0, 1010, 1000, 1,
        0x67667800, 0x400003ea, 4, 6, 0xfffffffc, 2, 0x23000000, 1004, 1, 0, 8, 1, 2, 0, 0, 1007,
        0x81000001, 0x5f450000, 1, 4, 0x01000001, 0x5f440000, 4, 0, 1010, 1000, 1, 0x776f726b,
        1003, 2, 1007, 0x01000001, 0x5f420000, 6, 0, 1010,
    ]);
    let simple = ".cpu 68020\n.section gfx,kind=data\n .byte $23\n.endsection\n.output \"out.bin\",format=hunk-object,sections=gfx\n";
    let data = object(&[1000, 1, 0x67667800, 1002, 1, 0x23000000, 1010]);
    let reservation = ".cpu 68020\n.section ram,kind=bss,memory=chip\n .res byte,5\n.endsection\n.output \"out.bin\",format=hunk-object,sections=ram\n";
    let absolute = r#".syntax mot
.cpu 68020
 XREF _V
 SECTION text,CODE
 rts
 SECTION gfx,DATA
_V EQU -78
 DC.L _V
.output "out.bin",format=hunk-object,sections=gfx,text
"#;
    let reversed = object(&[
        1000, 1, 0x67667800, 1002, 1, 0xffffffb2, 1007, 0x02000001, 0x5f560000, 0xffffffb2, 0,
        1010, 1000, 1, 0x74657874, 1001, 1, 0x4e754e71, 1010,
    ]);
    let reopened = simple.replace(
        "kind=data",
        "kind=data,memory=chip\n .byte $42\n.endsection\n.section gfx,kind=data",
    );
    // Neither the legacy switch nor an explicit close or expanded switch
    // in the inactive arm can change text. The include leaves gfx active,
    // and reopening text appends to its prior bytes.
    let switches = r#".syntax mot
.cpu 68020
 SECTION text,CODE
 nop
 IF 0
 SECTION unused,BSS
.endsection
.section unused,kind=bss,memory=any,autoclose
 ENDC
 DS.W 1
 INCLUDE "child.i"
 DC.B $23
 SECTION text,CODE
 rts
.output "out.bin",format=hunk-object,sections=text,gfx
"#;
    let mut included = probe(
        "switch-include",
        switches,
        object(&[
            1000, 1, 0x74657874, 1001, 2, 0x4e710000, 0x4e754e71, 1010, 1000, 1, 0x67667800, 1002,
            2, 0, 0x00002300, 1010,
        ]),
    );
    included.files.push((
        "child.i",
        ".syntax mot\n SECTION gfx,DATA\n DS.B 2\n DS.L 1\n".into(),
    ));
    let automatic = ".syntax mot\n.cpu 68020\n SECTION gfx,DATA\n DC.B $23\n.output \"out.bin\",format=hunk-object,sections=gfx\n";
    let mut cases = vec![
        included,
        probe("automatic", automatic, data.clone()),
        probe(
            "private-switch",
            &automatic.replace(
                " SECTION gfx,DATA",
                "MotSwitchSection .segment\n .error \"caller helper\"\n.endsegment\n SECTION gfx,DATA\n SECTION gfx,DATA",
            ),
            data.clone(),
        ),
        probe(
            "hidden-switch",
            &automatic.replace(" DC.B $23", " .MotSwitchSection\n DC.B $23"),
            None,
        ),
        probe(
            "private-flag",
            r#".syntax mot
.module main
.cpu 68020
.use helper (*)
 SECTION text,CODE
 .word Value
.output "out.bin",format=hunk-object,sections=text,gfx
.endmodule
.module helper
.cpu 68020
.pub
 SECTION gfx,DATA
Value = 42
 DC.B $23
.endmodule
"#,
            object(&[
                1000, 1, 0x74657874, 1001, 1, 0x002a4e71, 1010,
                1000, 1, 0x67667800, 1002, 1, 0x23000000, 1010,
            ]),
        ),
        // One pasted expansion followed by an unexpanded alias must share state.
        probe(
            "pasted-switch",
            &automatic.replace(
                " SECTION gfx,DATA",
                ".use compat.mot (SECTION as Switch)\n__mot_section_open :?= 0\n .if __mot_section_open\n  .endsection\n .endif\n__mot_section_open := 1\n .section gfx,kind=data,memory=any,autoclose\n Switch gfx,DATA",
            ),
            data.clone(),
        ),
        // Only the statement can switch. The assembler may close the last
        // section at EOF, but a second raw open must fail even for the same name.
        probe(
            "raw-open-twice",
            &automatic.replace(
                " SECTION gfx,DATA",
                ".section gfx,kind=data,autoclose\n.section gfx,kind=data,autoclose",
            ),
            None,
        ),
        probe(
            "first-active",
            &automatic.replace(
                " SECTION gfx,DATA",
                " IF 0\n SECTION ignored,BSS\n ENDC\n SECTION gfx,DATA",
            ),
            data.clone(),
        ),
        probe(
            "module-end",
            &format!(
                ".syntax mot\n.module main\n{}.endmodule\n",
                automatic.strip_prefix(".syntax mot\n").unwrap()
            ),
            data.clone(),
        ),
        probe(
            "no-profile-switch",
            &simple.replace("kind=data", "kind=data,autoclose"),
            None,
        ),
        probe("strict-open", &simple.replace(".endsection\n", ""), None),
        probe(
            "strict-profile",
            &automatic.replace(" SECTION gfx,DATA", ".section gfx,kind=data"),
            None,
        ),
        probe(
            "mixed-open",
            &automatic.replace(" SECTION gfx,DATA", ".section text\n SECTION gfx,DATA"),
            None,
        ),
        probe(
            "duplicate-close",
            &automatic.replace(" DC.B $23", " DC.B $23\n.endsection\n.endsection"),
            None,
        ),
        probe(
            "nonzero-fallback",
            &reservation.replace("byte,5", "byte,5,1"),
            None,
        ),
        probe(
            "strict-res",
            &simple.replace(".byte $23", ".res byte,1"),
            None,
        ),
        probe("data", simple, data.clone()),
        probe(
            "quoted",
            &simple.replace("hunk-object", "\"hunk-object\""),
            data.clone(),
        ),
        probe("mixed", body, mixed.clone()),
        probe("mot", &mot, mixed.clone()),
        probe(
            "mot-statements",
            include_str!("../../../../tools/fixtures/mot/sections.s"),
            mixed,
        ),
        probe(
            "bss",
            reservation,
            object(&[1000, 1, 0x72616d00, 0x400003eb, 2, 1010]),
        ),
        probe("reordered-absolute", absolute, reversed),
        probe(
            "reopen",
            &reopened,
            object(&[1000, 1, 0x67667800, 0x400003ea, 1, 0x42230000, 1010]),
        ),
        probe(
            "empty",
            &simple.replace(" .byte $23\n", ""),
            object(&[1000, 1, 0x67667800, 1002, 0, 1010]),
        ),
        probe(
            "unowned",
            &absolute
                .replace("_V EQU -78\n", "")
                .replace(" XREF _V", " XREF _V\n_V EQU -78"),
            None,
        ),
        probe(
            "initialized-bss",
            &reservation.replace(".res byte,5", ".byte 5"),
            None,
        ),
        probe("bad-suffix", &mot.replace("DATA_C", "DATA_S"), None),
        probe(
            "unknown-section",
            &simple.replace("sections=gfx", "sections=other"),
            None,
        ),
        probe(
            "debug",
            &simple.replace("sections=gfx", "sections=gfx,debug=line"),
            None,
        ),
    ];
    for (name, spec) in [
        ("slow", "memory=slow"),
        ("bad-memory", "memory=other"),
        ("bad-align", "align=8"),
        (
            "reopen-conflict",
            "memory=chip\n.endsection\n.section gfx,kind=data,memory=fast",
        ),
    ] {
        cases.push(probe(
            name,
            &simple.replace("kind=data", &format!("kind=data,{spec}")),
            None,
        ));
    }
    // Each literal overload must produce the Hunk type and memory bits,
    // with padding in code, zeroes in data and no stored bytes in BSS.
    for (kind, tag, body, payload) in [
        ("CoDe", 1001, " nop", Some(0x4e714e71)),
        ("DaTa", 1002, " .byte $23", Some(0x23000000)),
        ("BsS", 1003, " .res byte,1", None),
    ] {
        for (suffix, flags) in [("", 0), ("_c", 1 << 30), ("_F", 1 << 31)] {
            let spec = format!("{kind}{suffix}");
            let mut words = vec![1000, 1, 0x67667800, flags | tag, 1];
            words.extend(payload);
            words.push(1010);
            cases.push(probe(
                &spec,
                &automatic
                    .replace("SECTION gfx,DATA", &format!("SeCtIoN gfx,{spec} ; header"))
                    .replace(" DC.B $23", body),
                object(&words),
            ));
        }
    }
    for (name, header, valid) in [
        ("alias", " .use compat.mot (SECTION as Switch)\n Switch gfx,DaTa", true),
        ("qualified", " .use compat.mot as m\n m.SECTION gfx,DATA", true),
        ("alias-space", " .use compat.mot (SECTION as Switch)\n Switch gfx, DATA", false),
        ("qualified-label", " .use compat.mot as m\nL: m.SECTION gfx,DATA", false),
        ("extra-field", " SECTION gfx,DATA,CHIP", false),
        ("no-kind", " SECTION gfx", false),
        ("bad-name", " SECTION gfx.foo,DATA", false),
        ("bad-flag", " SECTION gfx,DATA_X", false),
        ("column-one", "SECTION gfx,DATA", false),
        ("labelled", "L: SECTION gfx,DATA", false),
        ("wrong-op", " .use compat.mot (SECTION as XDEF)\n XDEF gfx,DATA", false),
        ("shadow", ".statement SECTION ident:n \",\" ident:k\n .section .n,kind=data,autoclose\n.endstatement\n SECTION gfx,DATA", false),
    ] {
        cases.push(probe(
            &format!("switch-{name}"),
            &automatic.replace(" SECTION gfx,DATA", header).replace(" DC.B $23", " .byte $23"),
            if valid { data.clone() } else { None },
        ));
    }
    let example = include_str!("../../../../tools/fixtures/mot/sections.s");
    for (name, invalid) in [
        ("odd-reservation", "DS.B 1"),
        ("initialized-repeat", "DCB.B 2"),
        ("zero-count", "DS.B 0"),
    ] {
        cases.push(probe(name, &example.replace("DS.B 2", invalid), None));
    }
    cases.push(probe(
        "missing-export",
        &body.replace("sections=text,gfx,work", "sections=text,gfx"),
        None,
    ));
    cases
}

#[test]
fn desktop_unit_sections() {
    for case in section_cases() {
        native_source_cases::declared_oracle(&case);
    }
}

#[test]
#[ignore = "requires FS-UAE"]
fn unit_sections_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    native_source_cases::run_declared(&root, &image, &section_cases());
}

fn implicit_order() -> Case {
    // Pinned vasm -Fhunkexe: reopening DATA appends, BSS has no payload.
    let source = r#".syntax mot
.cpu 68020
 rts
 SECTION data,DATA_F
 dc.b 1
 SECTION text,CODE
 rts
 SECTION reserve,BSS_F
 ds.b 3
 SECTION data,DATA_F
 dc.b 2
.output "out.bin",format=hunk
"#;
    let expected = [
        1011u32, 0, 4, 0, 3, 1, 0x80000001, 1, 0x80000001, 1001, 1, 0x4e750000, 1010, 1002, 1,
        0x01020000, 1010, 1001, 1, 0x4e750000, 1010, 1003, 1, 1010,
    ]
    .into_iter()
    .flat_map(u32::to_be_bytes)
    .collect();
    probe("implicit-order", source, Some(expected))
}

fn implicit_relocations() -> Case {
    // Same fields/addends as pinned vasm; vasm uses compact RELOC32SHORT.
    let source = r#".syntax mot
.cpu 68020
 lea payload,a0
 dc.l reserved
 SECTION data,DATA_F
payload: dc.l start
 SECTION reserve,BSS_F
reserved: ds.b 3
 SECTION text,CODE
start: rts
 SECTION data,DATA_F
 dc.l reserved+1
.output "out.bin",format=hunk
"#;
    let expected = [
        1011u32, 0, 4, 0, 3, 3, 0x80000002, 0x80000001, 1, 1001, 3, 0x41f90000, 0, 0x00000000,
        1004, 1, 1, 2, 1, 2, 6, 0, 1010, 1002, 2, 0, 1, 1004, 1, 2, 4, 1, 3, 0, 0, 1010, 1003, 1,
        1010, 1001, 1, 0x4e750000, 1010,
    ]
    .into_iter()
    .flat_map(u32::to_be_bytes)
    .collect();
    probe("implicit-relocations", source, Some(expected))
}

fn implicit_cli_cases() -> Vec<Case> {
    let mut cases = vec![implicit_order(), implicit_relocations()];
    for case in &mut cases {
        case.name.push_str("-cli");
        let body = &mut case.files[0].1;
        *body = body
            .strip_suffix(".output \"out.bin\",format=hunk\n")
            .unwrap()
            .into();
    }
    cases
}

fn implicit_unit() -> Case {
    let source = r#".syntax mot
.cpu 68020
entry: dc.l payload
 SECTION gfx,DATA_C
payload: dc.l entry+2
"#;
    let expected = [
        999u32, 2, 0x6f75742e, 0x62696e00, 1000, 1, 0x434f4445, 1001, 1, 0, 1004, 1, 1, 0, 0, 1010,
        1000, 1, 0x67667800, 0x400003ea, 1, 2, 1004, 1, 0, 0, 0, 1010,
    ]
    .into_iter()
    .flat_map(u32::to_be_bytes)
    .collect();
    probe("implicit-unit", source, Some(expected))
}

fn implicit_capacity() -> Case {
    // All 32 slots in use. The implicit slot is first on disk, the last
    // declared DATA slot has emitted index 31. Check both directions.
    let mut source = String::from(".syntax mot\n.cpu 68020\nfirst: dc.l last\n");
    let mut words = vec![1011u32, 0, 32, 0, 31, 1];
    words.extend([0x80000001; 31]);
    words.extend([1001, 1, 0, 1004, 1, 31, 0, 0, 1010]);
    for part in 1..31 {
        source.push_str(&format!(" SECTION part{part},DATA_F\n dc.l {part}\n"));
        words.extend([1002, 1, part, 1010]);
    }
    source.push_str(" SECTION tail,DATA_F\nlast: dc.l first\n.output \"out.bin\",format=hunk\n");
    words.extend([1002, 1, 0, 1004, 1, 0, 0, 0, 1010]);
    probe(
        "implicit-capacity",
        &source,
        Some(words.into_iter().flat_map(u32::to_be_bytes).collect()),
    )
}

fn implicit_declared_cases() -> Vec<Case> {
    let mut unit = implicit_unit();
    unit.name.push_str("-declared");
    unit.files[0]
        .1
        .push_str(".output \"out.bin\",format=hunk-object\n");
    let early = probe(
        "implicit-early",
        ".syntax mot\n.cpu 68020\n.output \"out.bin\",format=hunk\n SECTION text,CODE_C\n rts\n",
        Some(
            [1011u32, 0, 1, 0, 0, 0x40000001, 1001, 1, 0x4e750000, 1010]
                .into_iter()
                .flat_map(u32::to_be_bytes)
                .collect(),
        ),
    );
    vec![
        implicit_order(),
        implicit_relocations(),
        early,
        unit,
        implicit_capacity(),
    ]
}

#[test]
fn desktop_implicit_hunk_statement_sections_in_source_order() {
    native_source_cases::declared_oracle(&implicit_order());
}

#[test]
fn desktop_implicit_hunk_reopened_sections_relocate_to_declaration_indices() {
    native_source_cases::declared_oracle(&implicit_relocations());
}

#[test]
fn desktop_implicit_hunk_cli_and_unit() {
    for case in implicit_cli_cases() {
        native_source_cases::hunk_oracle(&case);
    }
    native_source_cases::object_oracle(&implicit_unit());
    for case in implicit_declared_cases().iter().skip(2) {
        native_source_cases::declared_oracle(case);
    }
}

#[test]
#[ignore = "requires FS-UAE"]
fn implicit_hunk_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    native_source_cases::run_declared(&root, &image, &implicit_declared_cases());
    native_source_cases::run_hunks(&root, &image, &implicit_cli_cases());
    native_source_cases::run_objects(&root, &image, &[implicit_unit()]);
}

// HUNK_HEADER and a single HUNK_CODE take 32 bytes before the payload.
// The trailing HUNK_END adds four. Check both the exact end of a packed
// write and a final longword after an odd payload and three padding bytes.
fn boundary_hunk(name: &str, bytes: usize) -> Case {
    let source = ".cpu 68020\n .incbin \"payload.bin\"\n";
    let asset: String = (0..bytes).map(|i| char::from((i % 127) as u8)).collect();
    let words = bytes.div_ceil(4) as u32;
    let mut expected = [1011, 0, 1, 0, 0, words, 1001, words]
        .into_iter()
        .flat_map(u32::to_be_bytes)
        .collect::<Vec<_>>();
    expected.extend_from_slice(asset.as_bytes());
    expected.resize(32 + words as usize * 4, 0);
    expected.extend_from_slice(&1010u32.to_be_bytes());
    let mut case = probe(name, source, Some(expected));
    case.files.push(("payload.bin", asset));
    case
}

fn disk_hunks() -> [Case; 6] {
    // The small tail is emitted before gfx reopens. Its file offset is
    // above the entire 8 MiB guest memory budget, so pass two must seek back across resident-page eviction.
    let source = r#".syntax mot
.cpu 68020
entry: dc.l payload
 SECTION gfx,DATA_F
 dc.l $f00d
 SECTION tail,DATA_C
 dc.l entry+2
 SECTION gfx,DATA_F
payload: incbin "large.bin"
 incbin "end.bin"
 .align 8
"#;
    let asset: String = (0..8 * 1024 * 1024 + 1)
        .map(|index| char::from((index % 127) as u8))
        .collect();
    let mut expected = [
        1011u32, 0, 3, 0, 2, 1, 0x80200002, 0x40000001, 1001, 1, 4, 1004, 1, 1, 0, 0, 1010, 1002,
        0x200002, 0xf00d,
    ]
    .into_iter()
    .flat_map(u32::to_be_bytes)
    .collect::<Vec<_>>();
    expected.extend_from_slice(asset.as_bytes());
    expected.extend_from_slice(b"OK\0");
    expected.extend(
        [1010u32, 1002, 1, 2, 1004, 1, 0, 0, 0, 1010]
            .into_iter()
            .flat_map(u32::to_be_bytes),
    );
    let mut case = probe("disk-hunk", source, Some(expected));
    // Identical payload, but the second asset starts one byte before a
    // 64 KiB boundary. A spill during that asset must retain both the
    // committed prefix and the bytes acquired since the last publication.
    let mut split = probe(
        "split-hunk",
        &source.replace(
            "incbin \"large.bin\"",
            "incbin \"first.bin\"\n incbin \"rest.bin\"",
        ),
        case.expected.clone(),
    );
    let (first, rest) = asset.split_at(65535);
    split.files.push(("first.bin", first.to_owned()));
    split.files.push(("rest.bin", rest.to_owned()));
    split.files.push(("end.bin", "OK".into()));
    case.files.push(("large.bin", asset));
    case.files.push(("end.bin", "OK".into()));
    [
        case,
        split,
        boundary_hunk("whole-pages", 33 * 32768 - 36),
        boundary_hunk("final-long", 33 * 32768 - 35),
        // The large Fast RAM buffer packs four storage pages per DOS write.
        boundary_hunk("whole-batches", 9 * 131072 - 36),
        boundary_hunk("batch-tail", 9 * 131072 - 35),
    ]
}

#[test]
fn desktop_disk_hunk() {
    for case in disk_hunks() {
        native_source_cases::hunk_oracle(&case);
    }
}

#[test]
#[ignore = "requires FS-UAE"]
fn disk_hunk_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    native_source_cases::run_hunks(&root, &image, &disk_hunks());
}

fn position_hunk() -> Case {
    // The source is in CODE. Only the two references to saved in DATA
    // need load-time relocation, at offsets 8 and 22 in CODE.
    let source = r#".syntax mot
.cpu 68080
 move.l value,a0
 move.w value,saved
 move.l value,$DFF1EC
 lea saved,a1
 rts
value:
 dc.l $aabbccdd
 SECTION data,DATA
saved:
 dc.l 0
"#;
    let expected = [
        1011u32, 0, 2, 0, 1, 8, 1, 1001, 8, 0x207a001a, 0x33fa0016, 0, 0x23fa000e, 0x00dff1ec,
        0x43f90000, 0x00004e75, 0xaabbccdd, 1004, 2, 1, 8, 22, 0, 1010, 1002, 1, 0, 1010,
    ]
    .into_iter()
    .flat_map(u32::to_be_bytes)
    .collect();
    let mut case = probe("position", source, Some(expected));
    case.cpu = "68080".into();
    case
}

fn far_guard_label_hunk() -> Case {
    // The data statement places its label on a guard. A sizing pass must
    // retain it when a forward d16(PC) candidate widens to abs.l.
    let source = ".syntax mot\n.cpu 68080\n move.l table,a6\nresume:\n rts\n .fill byte,38000,0\ntable: dc.l 0\n";
    let mut expected = [
        1011u32, 0, 1, 0, 0, 9503, 1001, 9503, 0x2c790000, 0x94784e75,
    ]
    .into_iter()
    .flat_map(u32::to_be_bytes)
    .collect::<Vec<_>>();
    expected.resize(32 + 38012, 0);
    expected.extend(
        [1004u32, 1, 0, 2, 0, 1010]
            .into_iter()
            .flat_map(u32::to_be_bytes),
    );
    let mut case = probe("far-guard-label", source, Some(expected));
    case.cpu = "68080".into();
    case
}

fn immediate_hunk() -> Case {
    // The addresses at CODE+2 and CODE+40 relocate. The length is a
    // scalar difference within DATA. Only the signed byte fits MOVEQ.
    let source = r#".syntax mot
.cpu 68080
 move.l #track+64,$DFF400
 move.l #(track_e-track-64)/8,$DFF404
 move.w #$FFFF,$DFF408
 move.w #80,$DFF40C
 move.l #(track_e-track)/2,d0
 move.l #track+4,d1
 move.l #(track_e-track),d2
 move.l #640*360*4/16,d3
 rts
 SECTION assets,DATA_F
track: .fill byte,128,0
track_e:
"#;
    let mut expected = [
        1011u32, 0, 2, 0, 1, 15, 0x80000020, 1001, 15, 0x23fc0000, 0x004000df, 0xf40023fc, 8,
        0xdff404, 0x33fcffff, 0xdff408, 0x33fc0050, 0xdff40c, 0x7040223c, 4, 0x243c0000,
        0x0080263c, 0x0000e100, 0x4e750000, 1004, 2, 1, 2, 40, 0, 1010, 1002, 32,
    ]
    .into_iter()
    .flat_map(u32::to_be_bytes)
    .collect::<Vec<_>>();
    expected.resize(expected.len() + 128, 0);
    expected.extend(1010u32.to_be_bytes());
    let mut case = probe("address-immediate", source, Some(expected));
    case.cpu = "68080".into();
    case
}

fn indexed_hunk() -> Case {
    // Scale products contain register tokens, no address relocations.
    let source = ".syntax mot\n.cpu 68080\n move.l (A0,D0*4),A0\n move.w (a0,d0*2),d1\n lea (a1,d0),a2\n move.l (a0,d2*4),-(a7)\n rts\n";
    let expected = [
        1011u32, 0, 1, 0, 0, 5, 1001, 5, 0x20700400, 0x32300200, 0x45f10000, 0x2f302400,
        0x4e750000, 1010,
    ]
    .into_iter()
    .flat_map(u32::to_be_bytes)
    .collect();
    let mut case = probe("scaled-index", source, Some(expected));
    case.cpu = "68080".into();
    case
}

fn extended_short_hunk() -> Case {
    // An explicit extended short form transforms the already projected
    // displacement 232 to 105. The same-section target needs no relocation.
    let source =
        ".syntax opforge\n.cpu 68080\n bsr.s+ forward\n .fill byte,232,0\nforward:\n rts\n";
    let mut expected = [1011u32, 0, 1, 0, 0, 59, 1001, 59]
        .into_iter()
        .flat_map(u32::to_be_bytes)
        .collect::<Vec<_>>();
    expected.extend([0x61, 0x69]);
    expected.resize(32 + 234, 0);
    expected.extend([0x4e, 0x75, 0, 0, 3, 0xf2]);
    let mut case = probe("explicit-extended-short", source, Some(expected));
    case.cpu = "68080".into();
    case
}

fn ordinary_short_hunk() -> Case {
    let source = ".syntax opforge\n.cpu 68080\nstart: bra.b next\n nop\nnext: bne.s start\n rts\n";
    let expected = [
        1011u32, 0, 1, 0, 0, 2, 1001, 2, 0x60024e71, 0x66fa4e75, 1010,
    ]
    .into_iter()
    .flat_map(u32::to_be_bytes)
    .collect();
    let mut case = probe("explicit-ordinary-short", source, Some(expected));
    case.cpu = "68080".into();
    case
}

fn position_hunks() -> [Case; 6] {
    [
        position_hunk(),
        far_guard_label_hunk(),
        immediate_hunk(),
        indexed_hunk(),
        ordinary_short_hunk(),
        extended_short_hunk(),
    ]
}

#[test]
fn desktop_position_hunk() {
    for case in position_hunks() {
        native_source_cases::speed_hunk_oracle(&case).unwrap();
    }
}

#[test]
#[ignore = "requires FS-UAE"]
fn position_hunk_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    native_source_cases::run_speed_hunks(&root, &image, &position_hunks());
}
