// SPDX-License-Identifier: GPL-3.0-or-later
use super::*;

#[test]
fn m68080_banked_memory_add_cmp_words() {
    // INT 250, 281–283, 308–310, 312/315/318. Use different EA and
    // REG numbers so swapping fields cannot pass via a symmetric pair.
    let cases: &[(&str, &[u8])] = &[
        ("    ADD.L (A0),D15", &[0x71, 0x01, 0xde, 0x90]),
        ("    CMP.L (A0),D15", &[0x71, 0x01, 0xbe, 0x90]),
        ("    ADD.L D15,(A0)", &[0x71, 0x04, 0xdf, 0x90]),
        ("    ADD.B (A2)+,D16", &[0x71, 0x02, 0xd0, 0x1a]),
        ("    CMP.B (A2)+,D16", &[0x71, 0x02, 0xb0, 0x1a]),
        ("    ADD.B D16,(A2)+", &[0x71, 0x08, 0xd1, 0x1a]),
        ("    ADD.W -(A5),D27", &[0x71, 0x03, 0xd6, 0x65]),
        ("    CMP.W -(A5),D27", &[0x71, 0x03, 0xb6, 0x65]),
        ("    ADD.W D27,-(A5)", &[0x71, 0x0c, 0xd7, 0x65]),
        ("    CMP.W -(A5),E19", &[0x71, 0x03, 0xb6, 0x65]),
        ("    ADD.B E22,-(A1)", &[0x71, 0x0c, 0xdd, 0x21]),
        ("    ADD.L (A0),D7", &[0xde, 0x90]),
        ("    CMP.L (A0),D7", &[0xbe, 0x90]),
        ("    ADD.L D7,(A0)", &[0xdf, 0x90]),
    ];
    check_memory_words(
        cases,
        &[
            "    CMP.L D15,(A0)",
            "    CMP.W D31,-(A2)",
            "    ADD.L D15,(A8)",
            "    CMP.B (A9)+,D16",
            "    ADD.W (A0),D32",
            "    ADD.L D31,(A0),D8",
        ],
    );
}

#[test]
fn m68080_banked_memory_sub_and_or_eor_words() {
    // INT 250, 252–260, 264–274, 285–289 and 293–303. Pair the
    // data directions with distinct REG and EA indices and alias names.
    check_memory_words(
        &[
            ("    SUB.L (A0),D15", &[0x71, 0x01, 0x9e, 0x90]),
            ("    SUB.L D15,(A0)", &[0x71, 0x04, 0x9f, 0x90]),
            ("    AND.B (A2)+,D16", &[0x71, 0x02, 0xc0, 0x1a]),
            ("    AND.B D16,(A2)+", &[0x71, 0x08, 0xc1, 0x1a]),
            ("    OR.W -(A5),D27", &[0x71, 0x03, 0x86, 0x65]),
            ("    OR.W E19,-(A5)", &[0x71, 0x0c, 0x87, 0x65]),
            ("    EOR.L D15,(A0)", &[0x71, 0x04, 0xbf, 0x90]),
            ("    EOR.B E15,-(A3)", &[0x71, 0x08, 0xbf, 0x23]),
            ("    EOR.W D24,(A7)+", &[0x71, 0x0c, 0xb1, 0x5f]),
            ("    SUB.B (A7),E0", &[0x71, 0x01, 0x90, 0x17]),
            ("    SUB.W D30,-(A1)", &[0x71, 0x0c, 0x9d, 0x61]),
            ("    OR.W D7,(A2)+", &[0x8f, 0x5a]),
            ("    AND.L -(A1),D7", &[0xce, 0xa1]),
            ("    SUB.B D0,(A6)", &[0x91, 0x16]),
            ("    EOR.L D7,(A0)", &[0xbf, 0x90]),
        ],
        &[
            "    EOR.L (A0),D15",
            "    EOR.B (A3)+,E15",
            "    SUB.L D15,(A8)",
            "    AND.B -(A9),D16",
            "    OR.W (A0),D32",
            "    EOR.L E24,(A1)",
            "    SUB.L D31,(A0),D8",
        ],
    );
}

fn check_memory_words(cases: &[(&str, &[u8])], invalid: &[&str]) {
    for lockstep in [false, true] {
        for (line, expected) in cases {
            let (entries, diagnostics) =
                assemble_source_entries_with_runtime_mode(&[".cpu 68080", line], lockstep).unwrap();
            assert!(diagnostics.is_empty(), "{line}: {diagnostics:?}");
            assert_eq!(
                entries.iter().map(|(_, byte)| *byte).collect::<Vec<_>>(),
                *expected,
                "{line}, lockstep={lockstep}"
            );
        }
        for &line in invalid {
            let (_, diagnostics) =
                assemble_source_entries_with_runtime_mode(&[".cpu 68080", line], lockstep).unwrap();
            assert!(!diagnostics.is_empty(), "{line}, lockstep={lockstep}");
        }
    }
    for cpu in [".cpu 68000", ".cpu 68020", ".cpu 68040"] {
        for (line, expected) in cases {
            if expected.len() == 2 {
                continue;
            }
            let (_, diagnostics) =
                assemble_source_entries_with_runtime_mode(&[cpu, line], false).unwrap();
            assert!(!diagnostics.is_empty(), "{line}, {cpu}");
        }
    }
}

#[test]
fn m68080_current_indexed_lea_and_banked_address_compare_words() {
    // Current INT decoder LEA/CMP rows and BANK layout; the first two
    // expectations are the confirmed corpus gaps, expressed as exact words.
    let cases: &[(&str, &[u8])] = &[
        ("    LEA 16(A4,D2.L*4),A15", &[0x4f, 0x74, 0x2c, 0x10]),
        ("    CMP.L A15,D24", &[0x71, 0x0f, 0xc1, 0x87]),
        ("    LEA 16(A4,D2.L*4),B7", &[0x4f, 0x74, 0x2c, 0x10]),
        ("    LEA -128(A0,A7.W*8),A8", &[0x41, 0x70, 0xf6, 0x80]),
        ("    LEA 127(A7,D0.L*1),A9", &[0x43, 0x77, 0x08, 0x7f]),
        ("    CMP.L B7,D24", &[0x71, 0x0f, 0xc1, 0x87]),
        ("    CMP.L A8,D8", &[0x71, 0x05, 0xc1, 0x80]),
        ("    CMP.L B2,D19", &[0x71, 0x0a, 0xc7, 0x82]),
        ("    CMP.L B2,E11", &[0x71, 0x0a, 0xc7, 0x82]),
        ("    CMP.L A15,D31", &[0x71, 0x0f, 0xcf, 0x87]),
        ("    CMP.L A15,D0", &[0xc1, 0x87]),
        ("    LEA 16(A4,D2.L*4),A7", &[0x4f, 0xf4, 0x2c, 0x10]),
    ];
    for lockstep in [false, true] {
        for (line, expected) in cases {
            let (entries, diagnostics) =
                assemble_source_entries_with_runtime_mode(&[".cpu 68080", line], lockstep).unwrap();
            assert!(diagnostics.is_empty(), "{line}: {diagnostics:?}");
            assert_eq!(
                entries.iter().map(|(_, byte)| *byte).collect::<Vec<_>>(),
                *expected,
                "{line}, lockstep={lockstep}"
            );
        }
        for line in [
            "    LEA 16(A4,D2.L*3),A15",
            "    LEA 16(A4,D2.L*4),A16",
            "    LEA 16(A12,D2.L*4),A15",
            "    LEA 16(A4,D10.L*4),A15",
            "    CMP.B A15,D24",
            "    CMP.W A15,D24",
            "    CMP.L A16,D24",
            "    CMP.L A15,D32",
            "    CMP.L A15,A8",
            "    MOVE.L A15,D24",
            "    MOVEA.L D24,A15",
        ] {
            let (_, diagnostics) =
                assemble_source_entries_with_runtime_mode(&[".cpu 68080", line], lockstep).unwrap();
            assert!(!diagnostics.is_empty(), "{line}, lockstep={lockstep}");
        }
    }
    for cpu in ["68000", "68020", "68040"] {
        for line in [cases[0].0, cases[1].0] {
            let cpu_line = format!(".cpu {cpu}");
            let (_, diagnostics) =
                assemble_source_entries_with_runtime_mode(&[&cpu_line, line], false).unwrap();
            assert!(!diagnostics.is_empty(), "{line}, cpu={cpu}");
        }
    }
    assert_eq!(
        assemble_bytes(m68020_cpu_id, "    LEA 16(A4,D2.L),A7"),
        [0x4f, 0xf4, 0x28, 0x10]
    );
}
