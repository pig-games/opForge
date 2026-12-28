// SPDX-License-Identifier: GPL-3.0-or-later
use super::*;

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
