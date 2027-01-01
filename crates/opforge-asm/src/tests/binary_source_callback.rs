//! Immediate section addresses stored in imported frame displacements.
use super::*;
use crate::native_runtime_package::inspect;
use vm::binary_source_package::BinarySourcePackage;

const CALLBACKS: &str = r#".module probe
.cpu m68020
.use app
.section code,kind=code
entry
 move.l #allocateOutput,app.Frame.Allocate(a0)
 move.l #payload,app.Frame.Context(a0)
 move.l #reserved,app.Frame.Work(a0)
allocateOutput
 rts
.align 4
.endsection
.section data,kind=data
payload .byte $aa,$bb,$cc
.endsection
.section bss,kind=bss
reserved .res long,3
.endsection
.output "build/sections.hunk",format=hunk,sections=code,bss,data
.endmodule
.module app
.cpu m68020
.pub
Frame .struct
Pad .long ?
Allocate .long ?
Context .long ?
Work .long ?
.endstruct
.endmodule
"#;

const BLOCK_CALLBACKS: &str = r#".module probe
.cpu m68020
Frame .struct
Pad .long ?
Allocate .long ?
Context .long ?
AddReloc .long ?
Work .long ?
.endstruct
.section code,kind=code
execute .block
 move.l #allocateOutput,Frame.Allocate(a0)
 move.l #Context,Frame.Context(a0)
 move.l #appendReloc,Frame.AddReloc(a0)
 move.l #reserved,Frame.Work(a0)
 rts
.bend
allocateOutput .block
 rts
.bend
appendReloc .block
 rts
.bend
.align 4
.endsection
.section data,kind=data
Context .byte $aa,$bb,$cc
.endsection
.section bss,kind=bss
reserved .res long,3
.endsection
.output "build/sections.hunk",format=hunk,sections=code,bss,data
.endmodule
"#;

fn constants_source() -> String {
    CALLBACKS
        .replace(".use app\n", ".use app\nLimit=8\n")
        .replace("#allocateOutput", "#Limit")
        .replace("#payload", "#8")
        .replace("#reserved", "#Limit+1")
}

#[test]
fn compact_callback_constants_rust_hunk_oracle() {
    let oracle = hunk_sections::rust_hunk_source(&constants_source());
    assert!(oracle.windows(24).any(|bytes| bytes
        == [
            0x21, 0x7c, 0, 0, 0, 8, 0, 4, 0x21, 0x7c, 0, 0, 0, 8, 0, 8, 0x21, 0x7c, 0, 0, 0, 9, 0,
            12,
        ]));
    assert!(
        !be_u32s(&oracle).any(|word| word == 0x3ec),
        "absolute constants and literals must not create Hunk relocations"
    );
}

#[test]
#[ignore = "requires configured FS-UAE; symbolic absolute constants and numeric immediates"]
fn compact_callback_constants_fs_uae() {
    hunk_sections::native_hunk_source(&constants_source());
}

#[test]
#[ignore = "requires configured FS-UAE; compound immediate address remains fail-closed"]
fn compact_callback_compound_address_barrier_fs_uae() {
    let source = CALLBACKS.replace("#allocateOutput", "#allocateOutput+2");
    assert_native_files_rejection(
        &[("input.asm", &source)],
        "m68020",
        Some("[file 00000001, line 00000006]"),
    );
}

#[test]
fn compact_callback_block_scope_rust_hunk_oracle() {
    let oracle = hunk_sections::rust_hunk_source(BLOCK_CALLBACKS);
    assert!(oracle
        .windows(8)
        .any(|bytes| bytes == [0x21, 0x7c, 0, 0, 0, 34, 0, 4]));
    assert!(oracle
        .windows(8)
        .any(|bytes| bytes == [0x21, 0x7c, 0, 0, 0, 36, 0, 12]));
}

#[test]
#[ignore = "requires configured FS-UAE; forward block-scoped callbacks and same-module frame"]
fn compact_callback_block_scope_fs_uae() {
    hunk_sections::native_hunk_source(BLOCK_CALLBACKS);
}

#[test]
fn compact_callback_section_addresses_rust_hunk_oracle() {
    let oracle = hunk_sections::rust_hunk_source(CALLBACKS);
    assert!(oracle.windows(24).any(|bytes| bytes
        == [
            0x21, 0x7c, 0, 0, 0, 24, 0, 4, 0x21, 0x7c, 0, 0, 0, 0, 0, 8, 0x21, 0x7c, 0, 0, 0, 0, 0,
            12,
        ]));
    let words: Vec<_> = be_u32s(&oracle).collect();
    assert!(
        words
            .windows(12)
            .any(|words| words == [0x3ec, 1, 0, 2, 1, 1, 18, 1, 2, 10, 0, 0x3f2,]),
        "CODE, BSS and DATA targets must each retain their immediate relocation"
    );
}

#[test]
fn compact_callback_package_sequence_inventory() {
    let core = RuntimeModelCore::from_registry(&default_registry()).unwrap();
    let resolved = core.resolve_pipeline("m68020", None).unwrap();
    let numeric = BinarySourcePackage::prepare(&core, &resolved).unwrap();
    let wire = prepare_package(&core, &resolved).unwrap();
    let rows = u32::from_be_bytes(wire[16..20].try_into().unwrap()) as usize;
    let count = u32::from_be_bytes(wire[20..24].try_into().unwrap()) as usize;
    let move_id = numeric
        .names
        .iter()
        .position(|name| name == "move")
        .unwrap() as u16;
    let qualifier = numeric
        .qualifiers
        .iter()
        .position(|name| name == "l")
        .unwrap() as u8
        + 1;
    let mut immediate_rows = Vec::new();
    for index in 0..count {
        let row = rows + index * crate::native_runtime_package::ROW;
        if u16::from_be_bytes(wire[row..row + 2].try_into().unwrap()) == move_id
            && wire[row + 2] == qualifier
            && wire[row + 3] == 8
        {
            let priority = inspect::detail_word(&wire, row, 0).unwrap();
            if [99, 107, 120, 121].contains(&priority) {
                assert_eq!(wire[row + 5], 9, "member candidate must execute");
                let immediate_fixup = matches!(priority, 99 | 107);
                let short = matches!(priority, 107 | 120);
                let count = inspect::detail_word(&wire, row, 4).unwrap();
                assert_eq!(count, if immediate_fixup { 4 } else { 3 });
                let stages = inspect::inputs(&wire, row).unwrap();
                let inputs_at =
                    |index: usize| inspect::stage_inputs(&wire, stages[index]).unwrap()[0];
                let last = usize::from(count - 1);
                assert_eq!(
                    [wire[stages[0]], wire[stages[1]], wire[stages[last]]],
                    [0, 1, if short { 1 } else { 2 }]
                );
                let inputs = inputs_at(0);
                assert_eq!(&wire[inputs..inputs + 2], &[19, 1]);
                let expression = if immediate_fixup {
                    assert_eq!(wire[stages[2]], 2, "relocatable immediate");
                    let opcode = inputs_at(1);
                    assert_eq!(&wire[opcode..opcode + 4], &[3, 0, 0, 0]);
                    assert_eq!(
                        &wire[opcode + 4..opcode + 8],
                        &[0, 0, if short { 0x21 } else { 0x23 }, 0xfc]
                    );
                    inputs_at(2)
                } else {
                    inspect::stage_inputs(&wire, stages[0]).unwrap()[1]
                };
                assert_eq!(&wire[expression..expression + 4], &[0, 0, 0, 0]);
                let field_name = if short { "w" } else { "l" };
                let field = numeric
                    .names
                    .iter()
                    .position(|name| name == field_name)
                    .unwrap() as u16;
                assert_eq!(&wire[inputs + 2..inputs + 4], &field.to_be_bytes());
                let last_inputs = inputs_at(last);
                assert_eq!(
                    &wire[last_inputs..last_inputs + 2],
                    &[if short { 2 } else { 16 }, 1]
                );
                assert_eq!(
                    &wire[last_inputs + 2..last_inputs + 4],
                    &field.to_be_bytes()
                );
                if short {
                    assert_ne!(&wire[last_inputs + 8..last_inputs + 10], &[255, 255]);
                }
            }
            if inspect::detail_word(&wire, row, 0).unwrap() == 111 {
                let sequence = inspect::inputs(&wire, row).unwrap();
                let stage = sequence[0];
                let projections = inspect::stage_inputs(&wire, stage).unwrap();
                let inputs = projections[0];
                assert_eq!(wire[stage], 0, "first stage must match without emitting");
                assert_eq!(
                    u16::from_be_bytes(wire[stage + 4..stage + 6].try_into().unwrap()),
                    3
                );
                assert_eq!(
                    &wire[inputs..inputs + 12],
                    &[14, 1, 0, 2, 0, 0, 0, 0, 255, 255, 0, 0],
                    "pure tuple arity precedes scalar target matching"
                );
                let target_inputs = projections[1];
                assert_eq!(
                    &wire[target_inputs..target_inputs + 12],
                    &[15, 0, 0, 0, 0, 0, 0, 0, 255, 255, 0, 0],
                    "callback source must retain a general target expression, including addends"
                );
                assert_eq!(
                    [
                        wire[stage],
                        wire[sequence[1]],
                        wire[sequence[2]],
                        wire[sequence[3]]
                    ],
                    [0, 1, 2, 1],
                    "the target fixup must precede the trailing displacement field"
                );
                let fixup = sequence[2];
                assert_eq!(
                    u16::from_be_bytes(wire[fixup + 4..fixup + 6].try_into().unwrap()),
                    1,
                    "the fixup consumes exactly the matched source target"
                );
                let fixup_inputs = inspect::stage_inputs(&wire, fixup).unwrap()[0];
                assert_eq!(
                    &wire[fixup_inputs..fixup_inputs + 12],
                    &wire[target_inputs..target_inputs + 12],
                    "match and fixup must retain the same source operand and target metadata"
                );
            }
            immediate_rows.push((
                inspect::detail_word(&wire, row, 0).unwrap(),
                wire[row + 5],
                wire[inspect::detail(&wire, row).unwrap() + 9],
                inspect::detail_word(&wire, row, 12).unwrap(),
            ));
        }
    }
    assert!(
        immediate_rows.contains(&(111, 9, 0, 0)),
        "canonical address/fixup/displacement sequence must be executable"
    );
    assert_eq!(
        immediate_rows
            .iter()
            .filter(|row| row.1 == 6)
            .copied()
            .collect::<Vec<_>>(),
        [],
        "all immediate member rows must export executable recipes"
    );
    for priority in [99, 120, 121] {
        assert!(immediate_rows.contains(&(priority, 9, 0, 0)));
    }
    assert_eq!(
        immediate_rows.iter().filter(|row| row.0 == 111).count(),
        1,
        "the exact-address priority must be unique"
    );
    assert!(
        immediate_rows.iter().position(|row| row.0 == 111).unwrap()
            < immediate_rows.iter().position(|row| row.0 == 115).unwrap(),
        "the relocation sequence must precede the numeric fallback"
    );
}

#[test]
#[ignore = "requires configured FS-UAE; immediate CODE/DATA/BSS frame pointers"]
fn compact_callback_section_addresses_fs_uae() {
    hunk_sections::native_hunk_source(CALLBACKS);
}
