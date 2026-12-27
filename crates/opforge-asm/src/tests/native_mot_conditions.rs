// SPDX-License-Identifier: GPL-3.0-or-later
//! DevPac control rows and prior declarations, evaluated by the same source
//! on Desktop and AmigaOS. The byte expectations mirror the vasm controls.
use super::native_source_cases::{self, Case};

fn probe(name: &str, body: &str, include: &str, expected: Option<&[u8]>) -> Case {
    Case {
        name: format!("conditions-{name}"),
        cpu: "68020".into(),
        files: vec![
            (
                "entry.asm",
                format!(".syntax mot\n.module main\n.cpu 68020\n{body}\n.endmodule\n"),
            ),
            ("child.i", include.into()),
            (
                "mot.i",
                include_str!("../../../../support/compat/mot.i").into(),
            ),
        ],
        expected: expected.map(Vec::from),
    }
}

fn cases() -> Vec<Case> {
    let mut cases = vec![
        probe("flat-edges", " DS.B 2\n DC.B 7\n DS.B 1", "", Some(&[0,0,7,0])),
        probe("sections", ".region ram,0,$ff\n SECTION gfx,DATA\n DC.B 1,2\n SECTION text,CODE\n nop\n.endsection\n.place gfx in ram\n.place text in ram","",Some(&[1,2,0x4e,0x71])),
        probe("bss",".region ram,0,$ff\n.region rom,$100,$1ff\n SECTION vars,BSS\nstart:\n .ds 4\nfinish:\n SECTION image,DATA\n .byte finish-start\n.endsection\n.place vars in ram\n.place image in rom","",Some(&[4])),
        probe("nested",
            " if 1\n dc.b 1\n else\n dc.b 99\n endc\n ifeq 3-3\n dc.b 2\n endc\n ifne -1\n rept 2\n rept 2\n dc.b 3\n endr\n endr\n endc\n rept 0\n dc.b 99\n endr\n dc.b 4",
            "",Some(&[1,2,3,3,3,3,4])),
        probe("assignment-char", "Letter EQU 'A'\n .byte Letter", "", Some(&[65])),
        probe("assignment-import", ".use compat.mot(EQU,SET)\nLimit eQu 2\nTotal sEt Limit+1\n DC.B Total,Limit", "", Some(&[3,2])),
        probe("assignment",
            "Limit EQU 3\nValue SET 1\nValue SET Value+Limit\n dc.b Value,Limit\nOrigin EQU *\n dc.b Origin",
            "",Some(&[4,3,2])),
        probe("compact", "A EQU 2*3\nB EQU ('D'<<24)!('O'<<16)!('S'<<8)!(3)\nC EQU ~0\nD EQU 1<<15\nE EQU (3+1)&$fffffffe\n DC.L A,B,C,D,E",
            "",Some(&[0,0,0,6,0x44,0x4f,0x53,3,255,255,255,255,0,0,0x80,0,0,0,0,4])),
        probe("prior", " ifd later\n dc.b 99\n endc\n ifnd later\n dc.b 1\n endc\nlater EQU 0\n ifd later\n dc.b 2\n endc\nhere:\n ifd here\n dc.b 3\n endc",
            "",Some(&[1,2,3])),
        probe("twice", " INCLUDE \"child.i\"\n INCLUDE \"child.i\"\n ifd MARK_I\n dc.b 5\n endc", ".syntax mot\n ifnd MARK_I\nMARK_I SET 1\n dc.b 4\n endc\n",Some(&[4,5])),
        probe("mixed"," INCLUDE \"child.i\"\n ifd FromChild\n dc.b 6\n endc", ".syntax opforge\nFromChild = 0\n",Some(&[6])),
        probe("inactive", " if 0\nignored EQU 1\n endc\n ifnd ignored\n dc.b 7\n endc", "",Some(&[7])),
        probe("preprocessor", "Flag EQU 1\n .ifdef Flag\n dc.b 99\n .endif\n ifd Flag\n dc.b 3\n endc", "",Some(&[3])),
        probe("quoted", " IFC 'abc','abc'\n dc.b 1\n ENDC\n IFNC 'AB','ab'\n dc.b 2\n ENDC", "",Some(&[1,2])),
        probe("repeated-macro", "emit macro\n rept \\1\n dc.b \\2\n endr\n endm\n emit 3,42", "",Some(&[42,42,42])),
        probe("argument", "StartAt MACRO\n IFC '\\1',''\nCOUNT SET 10\n ENDC\n IFNC '\\1',''\nCOUNT SET \\1\n ENDC\n ENDM\n StartAt\n dc.b COUNT\n StartAt 17\n dc.b COUNT", "",Some(&[10,17])),
        probe("macro-name","emit MACRO\n DC.B 1\n ENDM\n IFD emit\n DC.B 2\n ELSE\n DC.B 3\n ENDC", "",Some(&[3])),
    ];
    for (name, body) in [
        ("memory-class", " SECTION video,DATA_X\n.endsection"),
        ("other-family", ".cpu 6502\n.region ram,0,$ff\n.section gfx,kind=data,autoclose\n .byte 1\n.endsection\n.place gfx in ram"),
        ("open-explicit-section", ".section gfx,kind=data\n DC.B 1"),
        ("guard-expression", " ifd flag+1\n endc"),
        ("guard-number", " ifnd 1\n endc"),
        ("guard-case", "Flag EQU 1\n ifd FLAG\n dc.b 1\n endc"),
        ("ambiguous", " ifeq *\n endc"),
        ("unquoted", " IFC 'a',b\n endc"),
        ("extra", " IFNC 'a','b','c'\n endc"),
        ("column-one", "ifc 'a','b'\n endc"),
        ("unmatched", " endr"),
        ("equ-alias", ".use compat.mot(EQU as Define)\nBad Define 1+2<<3\n .byte Bad"),
        ("set-alias", ".use compat.mot(SET as Change)\nBad Change 1 + 2\n .byte Bad"),
        ("equ-label", "Bad: EQU 1\n .byte Bad"),
        ("equ-shadow", " .statement EQU label:name expr:value\n .name = 2\n .endstatement\nBad EQU 1\n .byte Bad"),
        ("precedence", "Bad EQU 1+2<<3"),
        ("guard-in-macro", "emit MACRO\n IFD flag\n ENDC\n ENDM"),
        ("guard-in-loop", " REPT 1\n IFND flag\n ENDC\n ENDR"),
        ("cpu-in-loop", " REPT 2\n .cpu 6502\n .byte 1\n ENDR"),
    ] {
        cases.push(probe(name, body, "", None));
    }
    cases
}

#[test]
fn mot_conditions_desktop() {
    for case in cases() {
        native_source_cases::checked_oracle_with_args(&case, &[]);
    }
}

#[test]
#[ignore = "requires FS-UAE"]
fn mot_conditions_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    native_source_cases::run_source_language_batch(&root, &image, &cases(), 48);
}

fn case_spellings() -> Vec<Case> {
    vec![
        probe("case-two", "ALPHA EQU 2\nAlpha EQU 7\n DC.B ALPHA,Alpha", "", Some(&[2,7])),
        probe("case-three", "AREA EQU 1\nArea EQU AREA+1\narea EQU Area+1\n DC.B area,Area,AREA", "", Some(&[3,2,1])),
        probe("case-include", " INCLUDE \"child.i\"\nField EQU field\n DC.W Field,field", ".syntax mot\nfield EQU 42\n", Some(&[0,42,0,42])),
        probe("case-field", "UWORD MACRO\n\\1 EQU SOFFSET\nSOFFSET SET SOFFSET+2\n ENDM\nDRI_VERSION EQU 2\nSOFFSET SET 4\n UWORD dri_Version\n DC.W DRI_VERSION,dri_Version", "", Some(&[0,2,0,4])),
        // Column-one owners and mixed-case equates survive instruction classification.
        probe(
            "case-insn-equ",
            "Value eQu 4\nVALUE EqU 2\n moveq #VALUE,d0\n bne.s ok\n nop\nok: addq.w #1,d0\n dc.b Value,VALUE",
            "",
            Some(&[0x70, 0x02, 0x66, 0x02, 0x4e, 0x71, 0x52, 0x40, 0x04, 0x02]),
        ),
        probe(
            "classic-local",
            "Init: moveq #1,d0\n.step addq.w #1,d0\n bne.s .step\n rts",
            "",
            Some(&[0x70, 0x01, 0x52, 0x40, 0x66, 0xfc, 0x4e, 0x75]),
        ),
        probe(
            "branch-label",
            "Start bra.s Done\n nop\nDone moveq #2,d0\n rts",
            "",
            Some(&[0x60, 0x02, 0x4e, 0x71, 0x70, 0x02, 0x4e, 0x75]),
        ),
        // The two qualified macro leaves share a bucket. Check the exact name and case.
        probe(
            "macro-collision",
            "EmitAI MACRO\n dc.b 1,\\1\n ENDM\nEmitIA MACRO\n dc.b 2,\\1\n ENDM\n EmitIA 3\n nop\n EmitAI 4\n EmitIA 5",
            "",
            Some(&[0x02, 0x03, 0x4e, 0x71, 0x01, 0x04, 0x02, 0x05]),
        ),
        probe(
            "macro-folded",
            "EmitAI MACRO\n dc.b 1\n ENDM\nEmitIA MACRO\n dc.b 2\n ENDM\n emitia",
            "",
            None,
        ),
        probe("case-insn", "Flag EQU 1\nFLAG EQU 2\n moveq #FLAG,d0\n moveq #Flag,d1", "", Some(&[0x70,2,0x72,1])),
        probe("case-wrong", "ALPHA EQU 2\nAlpha EQU 7\n DC.B alpha", "", None),
        probe("case-late", "ALPHA EQU 2\n DC.B alpha\nAlpha EQU 7", "", None),
        probe("case-repeat", "ALPHA EQU 2\nAlpha EQU 7\nAlpha EQU 9", "", None),
        probe("case-guard-unknown", "Flag EQU 1\n IFND FLAG\n DC.B 1\n ENDC", "", None),
        probe("case-guard-value", "Flag EQU 1\n IFND FLAG\nFLAG EQU 12\n ENDC", "", None),
        probe("case-guard", "testname EQU 3\n IFND TestName\nTestName EQU testname\n ENDC\n DC.B TestName,testname", "", Some(&[3,3])),
    ]
}

#[test]
fn spelling_desktop() {
    for case in case_spellings() {
        native_source_cases::checked_oracle_with_args(&case, &[]);
    }
}

#[test]
#[ignore = "requires FS-UAE"]
fn spelling_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    native_source_cases::run_source_language_batch(&root, &image, &case_spellings(), 48);
}
