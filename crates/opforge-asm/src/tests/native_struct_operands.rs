// SPDX-License-Identifier: GPL-3.0-or-later
//! Check the entire executable, including the absence of spurious relocations.
use super::native_source_cases::{self, Case};

const TYPES: &str = ".module types\n.cpu 68020\n.pub\nFrame .struct\nhead .long ?\ntail .word ?\n.endstruct\nAlias .const Frame\nframeBytes = Frame.tail + 2\n.endmodule\n";

fn hunk(code: [u32; 2], site: Option<u32>) -> Vec<u8> {
    // Two CODE words and six BSS words. The buffer starts at BSS byte 8.
    let mut words = vec![0x3f3, 0, 2, 0, 1, 2, 6, 0x3e9, 2];
    words.extend(code);
    if let Some(offset) = site {
        words.extend([0x3ec, 1, 1, offset, 0]);
    }
    words.extend([0x3f2, 0x3eb, 6, 0x3f2]);
    words.into_iter().flat_map(u32::to_be_bytes).collect()
}

fn cases() -> Vec<Case> {
    let mut cases = vec![];
    let mut add = |name: &str, statement: &str, expected| {
        let entry = format!(".module main\n.cpu 68020\n.use types as imported\n.section code,kind=code\n {statement}\n rts\n.endsection\n.section bss,kind=bss\n.res byte,8\nbuffer .res byte,16\n.endsection\n.output \"out.bin\",format=hunk,sections=code,bss\n.endmodule\n");
        cases.push(Case {
            name: format!("struct-operand-{name}"),
            cpu: "68020".into(),
            files: vec![("entry.asm", entry), ("types.asm", TYPES.to_string())],
            expected,
        });
    };
    for (name, operand) in [
        ("constant", "imported.frameBytes"),
        ("declared-size", "imported.Frame"),
        ("length", ".len(imported.Frame)"),
        ("alias-length", ".len(imported.Alias)"),
    ] {
        add(
            name,
            &format!("move.l #{operand},d3"),
            Some(hunk([0x263c0000, 0x00064e75], None)),
        );
    }
    for (name, operand, displacement) in [
        ("stack-literal", "-6", 0xfffa),
        ("stack-size", "-.len(imported.Frame)", 0xfffa),
        ("stack-constant", "-imported.frameBytes", 0xfffa),
        ("positive", ".len(imported.Frame)", 6),
        ("arithmetic", ".len(imported.Alias)+2", 8),
    ] {
        add(
            name,
            &format!("lea {operand}(sp),sp"),
            Some(hunk([0x4fef0000 | displacement, 0x4e750000], None)),
        );
    }
    add(
        "stack-tuple",
        "lea (-.len(imported.Frame),sp),sp",
        Some(hunk([0x4feffffa, 0x4e750000], None)),
    );
    add(
        "field",
        "move.l #imported.Frame.tail,d3",
        Some(hunk([0x263c0000, 0x00044e75], None)),
    );
    add(
        "address",
        "move.l buffer+imported.Frame.tail,d3",
        Some(hunk([0x26390000, 0x000c4e75], Some(2))),
    );
    add(
        "size-address",
        "move.l buffer+.len(imported.Frame),d3",
        Some(hunk([0x26390000, 0x000e4e75], Some(2))),
    );
    add(
        "data-address",
        ".long buffer+imported.Frame.tail",
        Some(hunk([12, 0x4e750000], Some(0))),
    );
    add("alias", "move.l #imported.Alias,d3", None);
    add("compound", "move.l #imported.Frame+1,d3", None);
    add("two-bases", "move.l buffer+buffer,d3", None);
    cases
}

#[test]
fn struct_operand_hunk_desktop() {
    for case in cases() {
        native_source_cases::declared_oracle(&case);
    }
}

#[test]
#[ignore = "requires fresh, serialized FS-UAE Hunk comparisons"]
fn struct_operand_hunk_fs_uae() {
    let (root, image) = native_source_cases::guest_image_for(&["68020"]);
    native_source_cases::run_declared(&root, &image, &cases());
}
