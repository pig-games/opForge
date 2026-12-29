// SPDX-License-Identifier: GPL-3.0-or-later
//! INT 228–231 and 250. Compare symbolic targets against independent words.
use super::*;

fn check_words(lines: &[&str], words: &[u16]) {
    let expected: Vec<_> = words.iter().flat_map(|w| w.to_be_bytes()).collect();
    for lockstep in [false, true] {
        let (entries, diagnostics) =
            assemble_source_entries_with_runtime_mode(lines, lockstep).unwrap();
        assert!(diagnostics.is_empty(), "{lines:?} {diagnostics:?}");
        assert_eq!(
            entries.iter().map(|(_, byte)| *byte).collect::<Vec<_>>(),
            expected,
            "{lines:?} lockstep={lockstep}"
        );
    }
}

#[test]
fn integer_conditions_and_aliases() {
    // All four condition bits, D7 and an even displacement of six.
    let mut source = String::from(".cpu 68080\n.org $1000\n");
    let mut expected = Vec::new();
    for (suffix, opcode) in [
        ("T", 0x50cf),
        ("F", 0x51cf),
        ("RA", 0x51cf),
        ("HI", 0x52cf),
        ("LS", 0x53cf),
        ("CC", 0x54cf),
        ("HS", 0x54cf),
        ("CS", 0x55cf),
        ("LO", 0x55cf),
        ("NE", 0x56cf),
        ("EQ", 0x57cf),
        ("VC", 0x58cf),
        ("VS", 0x59cf),
        ("PL", 0x5acf),
        ("MI", 0x5bcf),
        ("GE", 0x5ccf),
        ("LT", 0x5dcf),
        ("GT", 0x5ecf),
        ("LE", 0x5fcf),
    ] {
        source.push_str(&format!(
            "    DB{suffix}.L D7,end_{suffix}\n    NOP\n    NOP\nend_{suffix}:\n"
        ));
        expected.extend([opcode, 7, 0x4e71, 0x4e71]);
    }
    check_words(&source.lines().collect::<Vec<_>>(), &expected);
}

#[test]
fn banked_targets_are_relative_to_the_third_word() {
    // AA = BB. Displacements are +4 and -12, before setting bit 0.
    for (reg, prefix, low) in [
        ("D8", 0x7105, 0),
        ("D15", 0x7105, 7),
        ("D16", 0x710a, 0),
        ("D23", 0x710a, 7),
        ("D24", 0x710f, 0),
        ("D31", 0x710f, 7),
        ("E23", 0x710f, 7),
    ] {
        let forward = format!("    DBF.L {reg},last");
        let backward = format!("    DBNE.L {reg},first");
        check_words(
            &[
                ".cpu 68080",
                ".org $1000",
                "first:",
                &forward,
                "    nop",
                "last:",
                &backward,
            ],
            &[
                prefix,
                0x51c8 | low,
                5,
                0x4e71,
                prefix,
                0x56c8 | low,
                0xfff5,
            ],
        );
    }
}

#[test]
fn invalid_counters_targets_and_profiles() {
    for (cpu, line) in [
        (m68080_cpu_id, "    DBNE.L A0,$0008"),
        (m68080_cpu_id, "    DBNE.L A8,$0008"),
        (m68080_cpu_id, "    DBNE.L D32,$0008"),
        (m68080_cpu_id, "    DBEQ.L D0,$0007"),
        (m68080_cpu_id, "    DBRA.L D31,$0009"),
        (m68080_cpu_id, "    DBHI.L D0,$8002"),
        (m68080_cpu_id, "    DBEQ.L D16,$8004"),
        (m68040_cpu_id, "    DBNE.L D0,$0008"),
        (m68020_cpu_id, "    DBF.L D0,$0008"),
    ] {
        assert_eq!(
            assemble_line_status(cpu, line).0,
            LineStatus::Error,
            "{line}"
        );
    }
}

#[test]
fn word_counters_have_clear_marker_bits() {
    check_words(
        &[
            ".cpu 68080",
            ".fpu 68080",
            ".org $1000",
            "    DBNE D15,next",
            "next:",
            "    DBNE.W D7,last",
            "    FDBEQ D0,last",
            "    FDBNE.W D1,last",
            "last:",
            "    FDBRA.L D7,next",
        ],
        &[
            0x7105, 0x56cf, 2, 0x56cf, 14, 0xf248, 1, 8, 0xf249, 14, 2, 0xf24f, 0, 0xffed,
        ],
    );
}

#[test]
fn odd_word_targets_cannot_switch_counter_width() {
    for name in [
        "DBRA", "DBF", "DBNE", "DBLO", "DBHI.W", "FDBNE", "FDBEQ.W", "FDBRA",
    ] {
        let line = format!("    {name} D0,odd");
        let (_, diagnostics) = assemble_source_entries_with_runtime_mode(
            &[
                ".cpu 68080",
                ".fpu 68080",
                &line,
                "    .byte 0",
                "odd:",
                "    NOP",
            ],
            false,
        )
        .unwrap();
        assert!(
            diagnostics.iter().any(|d| d.contains("must be even")),
            "{name} {diagnostics:?}"
        );
    }
    // Keep classic assembly unchanged. There is no counter-width bit on a 68020.
    check_words(
        &[
            ".cpu 68020",
            ".fpu 68881",
            "    DBNE D0,odd",
            "    FDBNE D0,odd",
            "    .byte 0",
            "odd:",
            "    .byte 0",
        ],
        &[0x56c8, 9, 0xf248, 14, 3, 0],
    );
}

#[test]
fn floating_predicates_keep_their_own_condition_word() {
    // PRM condition codes 0..31, then the FDBRA synonym for FDBF.
    let names = "F EQ OGT OGE OLT OLE OGL OR UN UEQ UGT UGE ULT ULE NE T \
                 SF SEQ GT GE LT LE GL GLE NGLE NGL NLE NLT NGE NGT SNE ST RA";
    let mut source = String::from(".cpu 68080\n.fpu 68080\n.org $1000\n");
    let mut expected = Vec::new();
    for (code, cc) in names.split_whitespace().enumerate() {
        let condition = if cc == "RA" { 0 } else { code as u16 };
        for (i, suffix) in ["", ".W", ".L"].iter().enumerate() {
            source.push_str(&format!(
                "    FDB{cc}{suffix} D3,end_{cc}_{i}\nend_{cc}_{i}:\n"
            ));
            expected.extend([0xf24b, condition, if i == 2 { 3 } else { 2 }]);
        }
    }
    check_words(&source.lines().collect::<Vec<_>>(), &expected);
    for (fpu, line) in [
        (".fpu none", "    FDBEQ.W D0,$0008"),
        (".fpu none", "    FDBNE D0,$0008"),
        (".fpu none", "    FDBRA.L D0,$0008"),
        (".fpu 68080", "    FDBNE.L D8,$0008"),
        (".fpu 68080", "    FDBNE.W A1,$0008"),
    ] {
        let (_, diagnostic) =
            assemble_source_entries_with_runtime_mode(&[".cpu 68080", fpu, line], false).unwrap();
        assert!(!diagnostic.is_empty(), "{fpu} {line}");
    }
}
