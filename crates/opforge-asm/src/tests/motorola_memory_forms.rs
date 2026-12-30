// SPDX-License-Identifier: GPL-3.0-or-later
//! Motorola effective addresses and section pointer relocation.
use super::*;

#[test]
fn m68080_move3q_uses_the_line_one_memory_field() {
    let source = [
        ".cpu 68080",
        "    MOVE3Q #-1,(A0)+",
        "    move3q #1,(A1)",
        "    MOVE3Q #2,-(A2)",
        "    MOVE3Q #3,12(A3)",
        "    MOVE3Q #4,-8(A4,D2.L*4)",
        "    MOVE3Q #5,$1234.W",
        "    MOVE3Q #6,$12345678.L",
        "    MOVE3Q #3+4,(A7)+",
        "    MOVE3Q #$ffffffff,($FFFF8000).W",
        "    MOVE3Q #1,$7fff",
        "    MOVE3Q #2,$8000",
        "    MOVE3Q #3,(16.W,A4,D2.L*4)",
        "    MOVE3Q #4,8.L(A0,D3.L*8)",
    ];
    let expected = [
        0x1058_u16, 0x1251, 0x1462, 0x166b, 0x000c, 0x1874, 0x2cf8, 0x1a78, 0x1234, 0x1c79, 0x1234,
        0x5678, 0x1e5f, 0x1078, 0x8000, 0x1278, 0x7fff, 0x1479, 0, 0x8000, 0x1674, 0x2d20, 0x0010,
        0x1870, 0x3f30, 0, 8,
    ];
    for lockstep in [false, true] {
        let (entries, diagnostics) =
            assemble_source_entries_with_runtime_mode(&source, lockstep).unwrap();
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
        let bytes: Vec<_> = entries.iter().map(|(_, byte)| *byte).collect();
        assert_eq!(bytes, expected.map(u16::to_be_bytes).concat());
    }
}

#[test]
fn m68080_move3q_requires_a_writable_memory_destination_and_a_nonzero_value() {
    let rejected = [
        "    MOVE3Q #0,(A0)",
        "    MOVE3Q #-2,(A0)",
        "    MOVE3Q #8,(A0)",
        "    MOVE3Q #1,D0",
        "    MOVE3Q #1,A0",
        "    MOVE3Q #1,(A8)",
        "    MOVE3Q #1,4(PC)",
        "    MOVE3Q #1,4(PC,D2.L)",
        "    MOVE3Q #1,$8000.W",
        "    MOVE3Q #1,4(A1,D9.L)",
        "    MOVE3Q #1,4(A1,D2.L*3)",
        "    MOVE3Q #1,#2",
        "    MOVE3Q D1,(A0)",
        "    MOVE3Q.B #1,(A0)",
        "    MOVE3Q.W #1,(A0)",
        "    MOVE3Q.L #1,(A0)",
        "    MOV3Q #1,(A0)",
    ];
    for lockstep in [false, true] {
        let mut source = vec![".cpu 68080", "    .apollo on"];
        source.extend(rejected);
        let (entries, diagnostics) =
            assemble_source_entries_with_runtime_mode(&source, lockstep).unwrap();
        assert!(entries.is_empty(), "{entries:?}");
        for (i, line) in rejected.iter().enumerate() {
            assert!(
                diagnostics
                    .iter()
                    .any(|d| d.starts_with(&format!("{}:", i + 3))),
                "{line}: {diagnostics:?}"
            );
        }
        let (entries, diagnostics) = assemble_source_entries_with_runtime_mode(
            &[".cpu 68020", "    MOVE3Q #1,(A0)"],
            lockstep,
        )
        .unwrap();
        assert!(entries.is_empty() && !diagnostics.is_empty(), "{entries:?}");
    }
}

#[test]
fn m68080_move3q_hunk_cannot_use_an_unrelocated_section_offset_as_absolute_short() {
    let assembler = run_passes(&[
        ".module main",
        ".cpu 68080",
        ".section entry, kind=code",
        " MOVE3Q #1,Cell.W",
        " RTS",
        "Cell: .long 0",
        ".endsection",
        ".output \"forms.hunk\",format=hunk,sections=entry",
        ".endmodule",
    ]);
    let output = assembler.root_metadata.linker_outputs.first().unwrap();
    assert!(build_linker_output_payload(output, assembler.sections()).is_err());
}

#[test]
fn m68080_move3q_and_long_memory_operands_relocate_after_the_opcode_words() {
    let assembler = run_passes(&[
        ".module main",
        ".cpu 68080",
        ".section entry, kind=code",
        " MOVE3Q #-1,Cell.L",
        " MOVE3Q #7,Cell",
        " MOVE3Q #1,$2000.W",
        " MOVE3Q #2,$12345678.L",
        " MOVEX.L D1,Cell.L",
        " FSTORE.D FP2,Cell.L",
        " VAND Cell.L,V1,V2",
        " RTS",
        ".endsection",
        ".section bss, kind=bss",
        "Cell .res long,1",
        ".endsection",
        ".output \"forms.hunk\",format=hunk,sections=entry,bss",
        ".endmodule",
    ]);
    let entry = &assembler.sections()["entry"];
    let expected = [
        0x1079_u16, 0, 0, 0x1e79, 0, 0, 0x1278, 0x2000, 0x1479, 0x1234, 0x5678, 0x0eb9, 0x1810, 0,
        0, 0xfc39, 0x2042, 0, 0, 0xfe39, 0x1208, 0, 0, 0x4e75,
    ];
    assert_eq!(entry.bytes, expected.map(u16::to_be_bytes).concat());
    assert_eq!(entry.output_fixups.len(), 5);
    for (fixup, offset) in entry.output_fixups.iter().zip([2, 8, 26, 34, 42]) {
        assert_eq!(fixup.offset, offset);
        assert_eq!(fixup.target_section_name(), Some("bss"));
    }
}

#[test]
fn motorola_memory_numeric_absolute_destination_is_legal() {
    for cpu in ["68000", "68020"] {
        let source = format!(
            concat!(
                ".module main\n",
                ".cpu {cpu}\n",
                ".section entry,kind=code\n",
                "start .block\n",
                " move.l (a0),$1000\n",
                " cmpa.l #$1000,a0\n",
                " rts\n",
                ".bend\n",
                ".endsection\n",
                ".output \"forms.hunk\",format=hunk,sections=entry\n",
                ".endmodule\n"
            ),
            cpu = cpu
        );
        let assembler = run_passes(&source.lines().collect::<Vec<_>>());
        assert_eq!(
            assembler.sections()["entry"].bytes,
            [0x21, 0xd0, 0x10, 0, 0xb1, 0xfc, 0, 0, 0x10, 0, 0x4e, 0x75],
            "{cpu}"
        );
    }
}
#[test]
fn motorola_memory_symbol_operands_retain_pointer_relocations() {
    for cpu in ["68000", "68020"] {
        let source = format!(
            concat!(
                ".module main\n",
                ".cpu {cpu}\n",
                ".section entry,kind=code\n",
                " move.l (a0),Cell\n",
                " cmpa.l #Cell,a0\n",
                " move.l d0,Cell\n",
                " rts\n",
                ".endsection\n",
                ".section bss,kind=bss\n",
                "Cell .res long,1\n",
                ".endsection\n",
                ".output \"forms.hunk\",format=hunk,sections=entry,bss\n",
                ".endmodule\n"
            ),
            cpu = cpu
        );
        let assembler = run_passes(&source.lines().collect::<Vec<_>>());
        let entry = &assembler.sections()["entry"];
        assert_eq!(
            entry.bytes,
            [0x23, 0xd0, 0, 0, 0, 0, 0xb1, 0xfc, 0, 0, 0, 0, 0x23, 0xc0, 0, 0, 0, 0, 0x4e, 0x75,],
            "{cpu}"
        );
        assert_eq!(entry.output_fixups.len(), 3);
        for (fixup, offset) in entry.output_fixups.iter().zip([2, 8, 14]) {
            assert_eq!(fixup.offset, offset);
            assert_eq!(fixup.target_section_name(), Some("bss"));
        }
    }
}

#[test]
fn motorola_memory_absolute_destination_update_and_width_controls() {
    for cpu in ["68000", "68020"] {
        let source = format!(
            concat!(
                ".cpu {cpu}\n",
                " move.w (a1),$7fff\n",
                " move.b (a2)+,$8000\n",
                " move.l -(a3),$123456\n",
                " move.l (a0),($1000).l\n",
                " move.l (a0),(-1).w\n"
            ),
            cpu = cpu
        );
        let assembler = run_passes(&source.lines().collect::<Vec<_>>());
        let mut entries = assembler.image().entries().unwrap();
        entries.sort_by_key(|(address, _)| *address);
        assert_eq!(
            entries
                .into_iter()
                .map(|(_, byte)| byte)
                .collect::<Vec<_>>(),
            [
                0x31, 0xd1, 0x7f, 0xff, 0x13, 0xda, 0, 0, 0x80, 0, 0x23, 0xe3, 0, 0x12, 0x34, 0x56,
                0x23, 0xd0, 0, 0, 0x10, 0, 0x21, 0xd0, 0xff, 0xff,
            ],
            "{cpu}"
        );
    }
}
#[test]
fn motorola_memory_absolute_word_refuses_out_of_range_explicit_width() {
    for cpu in ["68000", "68020"] {
        let mut assembler = Assembler::new();
        let result = assembler.pass1(&[format!(".cpu {cpu}"), " move.l (a0),($8000).w".into()]);
        assert_eq!(result.errors, 1, "{cpu}");
        assert!(assembler.image().entries().unwrap().is_empty(), "{cpu}");
    }
}
#[test]
fn motorola_memory_absolute_long_obeys_cpu_address_width() {
    let mut assembler = Assembler::new();
    let result = assembler.pass1(&[".cpu 68000".into(), " move.l (a0),$1000000".into()]);
    assert_eq!(result.errors, 1);
    let assembler = run_passes(&[".cpu 68020", " move.l (a0),$1000000"]);
    let mut entries = assembler.image().entries().unwrap();
    entries.sort_by_key(|(address, _)| *address);
    assert_eq!(
        entries
            .into_iter()
            .map(|(_, byte)| byte)
            .collect::<Vec<_>>(),
        [0x23, 0xd0, 1, 0, 0, 0]
    );
}
#[test]
fn motorola_address_alu_long_pointer_immediates_share_relocation_policy() {
    for cpu in ["68000", "68020"] {
        let source = format!(
            concat!(
                ".module main\n",
                ".cpu {cpu}\n",
                ".section entry,kind=code\n",
                " adda.l #Cell,a0\n",
                " suba.l #Cell,a1\n",
                " cmpa.l #Cell,a2\n",
                ".endsection\n",
                ".section bss,kind=bss\n",
                "Cell .res long,1\n",
                ".endsection\n",
                ".output \"forms.hunk\",format=hunk,sections=entry,bss\n",
                ".endmodule\n"
            ),
            cpu = cpu
        );
        let assembler = run_passes(&source.lines().collect::<Vec<_>>());
        let entry = &assembler.sections()["entry"];
        assert_eq!(
            entry.bytes,
            [0xd1, 0xfc, 0, 0, 0, 0, 0x93, 0xfc, 0, 0, 0, 0, 0xb5, 0xfc, 0, 0, 0, 0]
        );
        assert_eq!(entry.output_fixups.len(), 3);
        for (fixup, offset) in entry.output_fixups.iter().zip([2, 8, 14]) {
            assert_eq!(fixup.offset, offset);
            assert_eq!(fixup.target_section_name(), Some("bss"));
        }
    }
}
