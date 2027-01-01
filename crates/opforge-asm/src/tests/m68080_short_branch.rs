// SPDX-License-Identifier: GPL-3.0-or-later
//! INT 236–247. Low byte $00 and $FF select extension words. The low
//! bit distinguishes the two remaining byte-displacement ranges.
use super::*;

#[test]
fn ordinary_and_extended_short_ranges_are_disjoint() {
    let mut source = String::from(".cpu 68080\n.org $1000\n");
    let mut expected = Vec::new();
    for (name, op) in [
        ("BRA", 0x60),
        ("BSR", 0x61),
        ("BHI", 0x62),
        ("BLS", 0x63),
        ("BCC", 0x64),
        ("BHS", 0x64),
        ("BCS", 0x65),
        ("BLO", 0x65),
        ("BNE", 0x66),
        ("BEQ", 0x67),
        ("BVC", 0x68),
        ("BVS", 0x69),
        ("BPL", 0x6a),
        ("BMI", 0x6b),
        ("BGE", 0x6c),
        ("BLT", 0x6d),
        ("BGT", 0x6e),
        ("BLE", 0x6f),
    ] {
        for (suffix, target, byte) in [
            ("B", "$-126", 0x80),
            ("S", "$+128", 0x7e),
            ("B+", "$-254", 0x81),
            ("S+", "$-130", 0xfd),
            ("S+", "$+130", 0x01),
            ("B+", "$+256", 0x7f),
        ] {
            source.push_str(&format!(" {name}.{suffix} {target}\n"));
            expected.extend([op, byte]);
        }
    }
    let lines = source.lines().collect::<Vec<_>>();
    for lockstep in [false, true] {
        let (entries, diagnostics) =
            assemble_source_entries_with_runtime_mode(&lines, lockstep).unwrap();
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
        assert_eq!(
            entries
                .into_iter()
                .map(|(_, byte)| byte)
                .collect::<Vec<_>>(),
            expected
        );
    }
}

#[test]
fn ordinary_short_branches_cannot_select_an_extended_or_long_form() {
    for line in [
        " BRA.B $0003",
        " BSR.S $0001",
        " BNE.B $0081",
        " BHS.S $0005",
        " BLO.B $0001",
        " BLE.S $0003",
        " BRA.S $0002",
        " BRA.B $0082",
        " BEQ.S $+142",
        " BNE.B+ $-128",
        " BNE.S+ $+258",
    ] {
        let (status, error) = assemble_line_status(m68080_cpu_id, line);
        assert_eq!(status, LineStatus::Error, "{line} {error:?}");
        let mnemonic = line.split_whitespace().next().unwrap();
        let expected = if mnemonic.ends_with('+') {
            format!("{mnemonic} extended-short displacement out of range")
        } else {
            format!("{mnemonic} branch displacement out of range")
        };
        assert!(
            error
                .as_deref()
                .is_some_and(|message| message.contains(&expected)),
            "{line} {error:?}"
        );
    }
    // The conventional encodings remain a separate CPU policy.
    for cpu in [m68000_cpu_id, m68020_cpu_id, m68040_cpu_id] {
        assert_eq!(assemble_bytes(cpu, " BRA.B $0003"), [0x60, 0x01]);
    }
}
