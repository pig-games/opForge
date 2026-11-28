// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

use super::*;

const LISTING_SECTION_SOURCE: &[u8] = b".module main\n.cpu 6502\n.region rom, $8000, $80ff\n.section code, align=1\n; inside comment\n\n.byte $11,$22,$33\n.endsection\n.place code in rom\n.endmodule\n";

#[test]
fn native_listing_sections_hunk_lea_symbol_addend_discriminator() {
    // Level B: execute the real Rust assembler/Hunk path used to build native
    // code and inspect both address forms in its emitted CODE payload.
    let source = b".module listing.bound.probe\n.cpu 68020\n.section code, kind=code\n\tlea ProbeBuffer+24000,a4\n\tlea ProbeBuffer.l,a5\n\tadda.l #24000,a5\n\trts\nreserveProbe:\n\tmove.l d1,-(sp)\n\tmove.l a4,d1\n\tsub.l a2,d1\n\tcmp.l d0,d1\n\tmovem.l (sp)+,d1\n\trts\npointerProbe:\n\tcmpa.l a4,a2\n\tcmpa.l a6,a5\n\ttst.b (a1)+\n\tbsr.w privateWrapper\n\trts\nprivateWrapper:\n\trts\n.endsection\n.section bss, kind=bss\n.res byte,16098\nProbeBuffer: .res byte,24001\n.endsection\n.output \"build/probe.hunk\", format=hunk, sections=code,bss\n.endmodule\n";
    let oracle_dir = create_temp_dir("native-listing-lea-addend");
    struct OracleDir(std::path::PathBuf);
    impl Drop for OracleDir {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }
    let _oracle_guard = OracleDir(oracle_dir.clone());
    fs::create_dir_all(oracle_dir.join("build")).expect("create Hunk probe directory");
    let input = oracle_dir.join("input.asm");
    fs::write(&input, source).expect("write Hunk probe source");
    let cli = Cli::parse_from([
        "opForge".to_string(),
        input.to_string_lossy().into_owned(),
        "--cpu".to_string(),
        "m68020".to_string(),
    ]);
    let mut config = validate_cli(&cli).expect("validate Hunk probe CLI");
    config.out_dir = Some(oracle_dir.clone());
    run_with_validated_cli_with_context(&cli, &config).expect("assemble Hunk probe");
    let hunk = fs::read(oracle_dir.join("build/probe.hunk")).expect("read Hunk probe");
    let expected_code = [
        0x49, 0xf9, 0x00, 0x00, 0x9c, 0xa2, 0x4b, 0xf9, 0x00, 0x00, 0x3e, 0xe2, 0xdb, 0xfc, 0x00,
        0x00, 0x5d, 0xc0, 0x4e, 0x75,
    ];
    assert!(
        hunk.windows(expected_code.len())
            .any(|bytes| bytes == expected_code),
        "Hunk CODE must retain the nonzero BSS offset and full $9CA2 LEA addend: {hunk:02X?}"
    );
    let expected_reserve = [
        0x2f, 0x01, 0x22, 0x0c, 0x92, 0x8a, 0xb2, 0x80, 0x4c, 0xdf, 0x00, 0x02, 0x4e, 0x75,
    ];
    assert!(
        hunk.windows(expected_reserve.len())
            .any(|bytes| bytes == expected_reserve),
        "Hunk CODE must preserve reserve subtraction/CMP CCR through MOVEM restore: {hunk:02X?}"
    );
    let expected_pointer_loop = [
        0xb5, 0xcc, 0xbb, 0xce, 0x4a, 0x19, 0x61, 0x00, 0x00, 0x04, 0x4e, 0x75, 0x4e, 0x75,
    ];
    assert!(
        hunk.windows(expected_pointer_loop.len())
            .any(|bytes| bytes == expected_pointer_loop),
        "Hunk CODE must retain CMPA/TST pointer forms and the resolved private BSR.W: {hunk:02X?}"
    );
    let words = hunk
        .chunks_exact(4)
        .map(|chunk| u32::from_be_bytes(chunk.try_into().expect("Hunk word")))
        .collect::<Vec<_>>();
    let expected_reloc32 = [0x0000_03ec, 2, 1, 2, 8, 0];
    assert!(
        words
            .windows(expected_reloc32.len())
            .any(|group| group == expected_reloc32),
        "Hunk RELOC32 must relocate both LEA extension offsets 2 and 8 from CODE to BSS: {words:08X?}"
    );
}

#[test]
fn native_listing_sections_live_rust_annotations_and_boundary_label_ownership() {
    // Level A: live Rust fixes exact BIN/listing output and independently
    // proves labels on section boundaries retain their pre-dispatch ownership.
    let oracle = build_listing_section_oracle();
    assert_eq!(oracle.image, [0x11, 0x22, 0x33]);
    let listing = std::str::from_utf8(&oracle.listing).expect("listing UTF-8");
    let lines = listing.lines().collect::<Vec<_>>();
    assert!(lines
        .iter()
        .find(|line| line.contains(".section code, align=1"))
        .expect("opening section listing row")
        .ends_with("; [section code]"));
    assert!(lines
        .iter()
        .find(|line| line.contains("; inside comment"))
        .expect("inside comment listing row")
        .ends_with("; [section code]"));
    assert!(lines
        .iter()
        .find(|line| line.contains(".byte $11,$22,$33"))
        .expect("inside data listing row")
        .ends_with("; [section code]"));
    let comment_index = lines
        .iter()
        .position(|line| line.contains("; inside comment"))
        .expect("inside comment row index");
    assert!(lines[comment_index + 1].ends_with("; [section code]"));
    assert!(!lines
        .iter()
        .find(|line| line.contains(".endsection"))
        .expect("closing section listing row")
        .contains("; [section "));

    let assembler = run_passes(&[
        ".module main",
        ".cpu 6502",
        ".region rom, $8000, $80ff",
        "open_label: .section code, align=1",
        ".byte $11,$22,$33",
        "close_label: .endsection",
        ".place code in rom",
        ".endmodule",
    ]);
    let symbols = assembler.symbols();
    let symbol_value = |name: &str| {
        symbols
            .entries()
            .iter()
            .find(|entry| entry.name.eq_ignore_ascii_case(name))
            .map(|entry| entry.val)
    };
    assert_eq!(symbol_value("main.open_label"), Some(0));
    assert_eq!(symbol_value("main.close_label"), Some(0x8003));
}

struct ListingSectionOracle {
    image: Vec<u8>,
    listing: Vec<u8>,
}

fn build_listing_section_oracle() -> ListingSectionOracle {
    build_listing_oracle_from_source(
        LISTING_SECTION_SOURCE,
        "native-listing-sections-oracle",
        "6502",
        "out.bin",
        &[],
    )
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_sections_placed_bin_fs_uae() {
    let flat =
        b".module main\n.cpu 6502\n.org $8000\n; inside comment\n\n.byte $11,$22,$33\n.endmodule\n";
    let reopened = concat!(
        ".module main\n.cpu 6502\n.region rom, $8000, $80ff\n",
        ".section Code.Start\n.byte $11\n.endsection\n; outside\n",
        ".section Tables\n.byte $22\n.endsection\n",
        ".section Code.Start\n; reopened\n.byte $33\n.endsection\n",
        ".place Tables in rom\n.place Code.Start in rom\n.endmodule\n",
    );
    let repeated = concat!(
        ".module main\n.cpu 6502\n.region rom, $8000, $80ff\n",
        ".section Code.Start\n.for 2\n; inside the loop\n\n.byte $11\n.endfor\n",
        ".endsection\n.place Code.Start in rom\n.endmodule\n",
    );
    let macro_rows = concat!(
        ".module main\n.cpu 6502\n.region rom, $8000, $80ff\n",
        "emit .macro value\n.for 2\n; macro body .value\n.byte .value\n.endfor\n.endmacro\n",
        ".section Code.Start\n.emit $11\n.endsection\n.place Code.Start in rom\n.endmodule\n",
    );
    let qualified_macro = concat!(
        ".module library\n.cpu 6502\n.pub\n",
        "emit .macro value\n; library macro .value\n.byte .value\n.endmacro\n.endmodule\n",
        ".module main\n.cpu 6502\n.use library as lib\n.org $8000\n.lib.emit $2A\n.endmodule\n",
    );
    let segment_rows = concat!(
        ".module main\n.cpu 6502\n.region rom, $8000, $80ff\n",
        "emit .segment value\n  .byte .value\n; segment row\n.ends\n",
        ".section Code.Start\nEntry: .emit $11\n.endsection\n.place Code.Start in rom\n.endmodule\n",
    );
    let statement_rows = concat!(
        ".module main\n.cpu 6502\n.use library(EMIT)\n.region rom, $8000, $80ff\n",
        ".section Code.Start\nEntry: EMIT $11\n.endsection\n.place Code.Start in rom\n.endmodule\n",
        ".module library\n.pub\n.statement EMIT byte:value\n  .byte .value\n",
        "; statement row\n.endstatement\n.endmodule\n",
    );
    let deferred_rows = concat!(
        ".module main\n.cpu 6502\n.region rom, $8000, $80ff\n.section Code.Start\n",
        ".match 1\n.case 0\n.while 1/0\n; skipped loop row\n.byte $ee\n.endwhile\n",
        ".default\n.for 2\n; placed repeat\n.byte $11\n.endfor\n.endmatch\n",
        ".endsection\n.place Code.Start in rom\n.endmodule\n",
    );
    let scoped_rows = concat!(
        ".module main\n.cpu 6502\n.region rom, $8000, $80ff\n.section Code.Start\n",
        "items: .bfor i in {2,4}\nEntry: .byte i\n; placed scoped repeat\n",
        "value .const i+10\n.endfor\n.byte items[1].value\n",
        ".endsection\n.place Code.Start in rom\n.endmodule\n",
    );
    let cases = [
        ("listing-flat", flat.as_slice()),
        ("listing-section", LISTING_SECTION_SOURCE),
        ("listing-reopened-section", reopened.as_bytes()),
        ("listing-repeated-section", repeated.as_bytes()),
        ("listing-macro-section", macro_rows.as_bytes()),
        ("listing-qualified-macro", qualified_macro.as_bytes()),
        ("listing-segment-section", segment_rows.as_bytes()),
        ("listing-statement-section", statement_rows.as_bytes()),
        ("listing-deferred-section", deferred_rows.as_bytes()),
        ("listing-scoped-section", scoped_rows.as_bytes()),
    ];
    run_listing_output_cases("6502", "out.bin", cases, &[]);
}

fn mapped_long_listing_source(cpu: &str, base: u32) -> String {
    format!(
        ".module main\n.cpu {cpu}\n.use provider as worker map {{ code -> app }}\n\
         .region image, ${base:x}, $1fff\n.section app,kind=code\n.byte $11,$22\n\
         .long worker.entry\n.endsection\n.place app in image\n.endmodule\n\
         .module provider\n.cpu {cpu}\n.pub\n.section code,kind=code,logical\n\
         entry .block\n.byte $77\n.emit long, entry\n.bend\n.endsection\n.endmodule\n"
    )
}

#[test]
fn placed_listings_show_flat_addresses_and_selected_hunk_addends() {
    for (cpu, bytes) in [("6502", "06 10 00 00"), ("68020", "00 00 10 06")] {
        let raw = mapped_long_listing_source(cpu, 0x1000);
        let selected = raw.replace(
            ".place app in image\n",
            ".place app in image\n.output \"selected.bin\",format=bin,sections=app\n",
        );
        for (source, output) in [(&raw, "out.bin"), (&selected, "selected.bin")] {
            let oracle = build_listing_oracle_from_source(
                source.as_bytes(),
                "placed-flat-listing",
                cpu,
                output,
                &[],
            );
            let listing = std::str::from_utf8(&oracle.listing).unwrap();
            assert!(listing.lines().any(|row| {
                row.starts_with(&format!("1002    {bytes}")) && row.contains(".long worker.entry")
            }));
            assert!(listing.lines().any(|row| {
                row.starts_with(&format!("1007    {bytes}")) && row.contains(".emit long, entry")
            }));
        }
    }

    let oracle = build_listing_oracle_from_source(
        placed_hunk_listing_instructions().as_bytes(),
        "placed-hunk-listing",
        "68020",
        "out.hunk",
        &[],
    );
    let listing = std::str::from_utf8(&oracle.listing).unwrap();
    assert!(listing.contains("8000    22 3C 00 00 00 04"));
    assert!(listing.contains("8008    20 3C 00 00 80 19"));
    let footer = listing.split_once("GENERATED OUTPUT").unwrap().1;
    assert!(footer.contains("8000    22 3C 00 00 00 04 4E 75 20 3C 00 00 80 19 11 22"));
    assert!(footer.contains("8010    33 00 00 00 04"));
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_mapped_long_fs_uae() {
    let inputs = [
        ("listing-mapped-6502-zero", "6502", 0),
        ("listing-mapped-6502-placed", "6502", 0x1000),
        ("listing-mapped-68020-zero", "68020", 0),
        ("listing-mapped-68020-placed", "68020", 0x1000),
    ];
    let sources = inputs.map(|(_, cpu, base)| mapped_long_listing_source(cpu, base));
    let packages: Vec<_> = namespace_listing_packages("mos6502", "m6502")
        .into_iter()
        .chain(namespace_listing_packages("motorola68000", "m68020"))
        .collect();
    run_listing_output_cases_with_packages(
        "68020",
        "out.bin",
        std::array::from_fn::<_, 4, _>(|index| (inputs[index].0, sources[index].as_bytes())),
        &[],
        &packages,
    );
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_sections_hunk_fs_uae() {
    let body = concat!(
        ".module main\n.cpu 68020\n",
        ".section Main.Code, kind=code\nentry: rts\n.endsection\n",
        ".section Data, kind=data\n.byte $11,$22,$33\n.long buffer\n.endsection\n",
        ".section Reserve, kind=bss\n.res byte,4\nbuffer: .res byte,8\n.endsection\n",
    );
    let output = ".output \"out.hunk\", format=hunk, sections=Main.Code,Data,Reserve\n.endmodule\n";
    let unplaced = format!("{body}{output}");
    let omitted = unplaced.replace(
        "sections=Main.Code,Data,Reserve",
        "sections=Main.Code,Reserve",
    );
    let placement = concat!(
        ".region rom, $8000, $80ff\n.place Main.Code in rom\n",
        ".place Data in rom\n.place Reserve in rom\n",
    );
    let placed = format!("{body}{placement}{output}");
    let placed_omitted = placed
        .replace(".long buffer\n", ".long buffer\n.word buffer\n")
        .replace(
            "sections=Main.Code,Data,Reserve",
            "sections=Main.Code,Reserve",
        );
    let placed_instructions = placed_hunk_listing_instructions();
    run_listing_output_cases_with_packages(
        "68020",
        "out.hunk",
        [
            ("listing-hunk-unplaced", unplaced.as_bytes()),
            ("listing-hunk-omitted", omitted.as_bytes()),
            ("listing-hunk-placed", placed.as_bytes()),
            ("listing-hunk-placed-omitted", placed_omitted.as_bytes()),
            (
                "listing-hunk-placed-instructions",
                placed_instructions.as_bytes(),
            ),
        ],
        &[],
        &namespace_listing_packages("motorola68000", "m68020"),
    );
}

fn placed_hunk_listing_instructions() -> &'static str {
    concat!(
        ".module main\n.cpu 68020\n",
        ".section Main.Code, kind=code\n    move.l #buffer,d1\n    rts\n.endsection\n",
        ".section Spare, kind=code\n    move.l #buffer,d0\n.endsection\n",
        ".section Data, kind=data\n.byte $11,$22,$33\n.long buffer\n.endsection\n",
        ".section Reserve, kind=bss\n.res byte,4\nbuffer: .res byte,8\n.endsection\n",
        ".region rom,$8000,$80ff\n.pack in rom : Main.Code,Spare,Data,Reserve\n",
        ".output \"out.hunk\",format=hunk,sections=Main.Code,Data,Reserve\n.endmodule\n",
    )
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_template_includes_fs_uae() {
    let cases = [
        ("listing-include-physical", ".include \"child.inc\"\n"),
        (
            "listing-include-macro",
            "load .macro file\n.include .file\n.byte 8\n.endmacro\n.load \"child.inc\"\n",
        ),
        (
            "listing-include-segment",
            "load .segment file\n.include .file\n.byte 8\n.ends\n.load \"child.inc\"\n",
        ),
        (
            "listing-include-statement",
            concat!(
                ".statement emit byte:arg\n.include \"child.inc\"\n",
                ".byte .arg\n.endstatement\n emit $08\n",
            ),
        ),
        (
            "listing-include-nested-macro",
            concat!(
                "load .macro file\n.include .file\n.byte 8\n.endmacro\n",
                "outer .macro file\n.load .file\n.byte 6\n.endmacro\n",
                ".outer \"parent.inc\"\n",
            ),
        ),
    ];
    run_flat_listing_cases(
        "6502",
        cases,
        &[
            ("child.inc", b"; child\n.byte 9\n\n"),
            ("parent.inc", b"; parent\n.include \"child.inc\"\n.byte 5\n"),
        ],
    );
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_conditional_includes_fs_uae() {
    let cases = [
        ("listing-include-physical", ".include \"child.inc\"\n"),
        (
            "listing-include-conditional",
            ".if 1\n.include \"child.inc\"\n.endif\n",
        ),
        (
            "listing-include-inactive-before-sibling",
            ".if 0\n.include \"missing.inc\"\n.endif\n.include \"child.inc\"\n",
        ),
        (
            "listing-include-nested-conditional",
            ".if 1\n.include \"parent.inc\"\n.endif\n",
        ),
        (
            "listing-include-empty-conditional",
            ".if 1\n.include \"empty.inc\"\n.endif\n",
        ),
        (
            "listing-include-unused-template-before-sibling",
            "load .macro\n.include \"missing.inc\"\n.endmacro\n.include \"child.inc\"\n",
        ),
    ];
    run_flat_listing_cases(
        "6502",
        cases,
        &[
            ("child.inc", b"; child\n.byte 9\n\n"),
            ("parent.inc", b"; parent\n.include \"child.inc\"\n.byte 5\n"),
            ("empty.inc", b""),
        ],
    );
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_materialized_unscoped_loops_6502_fs_uae() {
    check_materialized_unscoped_loop_listings("6502");
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_materialized_unscoped_loops_68020_fs_uae() {
    check_materialized_unscoped_loop_listings("68020");
}

fn check_materialized_unscoped_loop_listings(cpu: &str) {
    let cases = [
        (
            "listing-include-counted-for",
            concat!(
                ".for 2\n; counted visit\n.include \"child.inc\"\n.byte 6\n.endfor\n",
                ".for 0\n.include \"missing.inc\"\n.endfor\n",
            ),
        ),
        (
            "listing-include-zero-while",
            ".while 0\n.include \"missing.inc\"\n.endwhile\n",
        ),
        (
            "listing-include-live-pc-while",
            ".while $<$8002\n.include \"child.inc\"\n.endwhile\n",
        ),
        ("listing-unscoped-for-control", ".for 2\n.byte 9\n.endfor\n"),
    ];
    run_flat_listing_cases(cpu, cases, &[("child.inc", b"; child\n.byte 9\n\n")]);
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_materialized_scoped_loops_6502_fs_uae() {
    check_materialized_scoped_loop_listings("6502");
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_materialized_scoped_loops_68020_fs_uae() {
    check_materialized_scoped_loop_listings("68020");
}

fn check_materialized_scoped_loop_listings(cpu: &str) {
    let cases = [
        (
            "listing-include-iterable-for",
            ".for i in {2,4}\n.byte i\n.include \"child.inc\"\n.endfor\n",
        ),
        (
            "listing-include-scoped-for",
            "items: .bfor item in {2,4}\n.include \"member.inc\"\n.endfor\n.byte items[1].value\n",
        ),
        (
            "listing-include-scoped-while",
            concat!(
                "n .var 0\nitems: .bwhile n<2\n.include \"while.inc\"\n",
                "main.n .set main.n+1\n.endwhile\n.byte items[1].value,n\n",
            ),
        ),
        (
            "listing-include-zero-scoped-for",
            "items: .bfor 0\n.include \"missing.inc\"\n.endfor\n.byte .len(items)\n",
        ),
        (
            "listing-include-scoped-nested-loop",
            ".bfor 2\n.for 2\n.byte 4\n.endfor\n.include \"child.inc\"\n.endfor\n",
        ),
    ];
    run_flat_listing_cases(
        cpu,
        cases,
        &[
            ("child.inc", b"; child\n.byte 9\n\n"),
            ("member.inc", b"entry: .byte item\nvalue .const item+10\n"),
            ("while.inc", b"entry: .byte n\nvalue .const n+10\n"),
        ],
    );
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_materialized_template_loops_fs_uae() {
    run_flat_listing_cases(
        "6502",
        [
            (
                "listing-include-template-macro-loop",
                "load .macro\n; start\n.for 2\n; loop\n.include \"child.inc\"\n.endfor\n.byte 8\n.endmacro\n.load\n",
            ),
            (
                "listing-include-template-segment-loop",
                "load .segment\n.for 2\n; loop\n.include \"child.inc\"\n.endfor\n.byte 8\n.ends\n.load\n",
            ),
            (
                "listing-include-template-statement-loop",
                concat!(
                    ".statement load byte:value\n.for 2\n; loop\n",
                    ".include \"child.inc\"\n.endfor\n.byte .value\n.endstatement\n load 8\n",
                ),
            ),
            (
                "listing-include-template-zero-loop",
                "load .segment\n.for 0\n.include \"missing.inc\"\n.endfor\n.byte 8\n.ends\n.load\n",
            ),
        ],
        &[("child.inc", b"; child\n.byte 9\n\n")],
    );
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_deferred_include_tail_fs_uae() {
    let simple_macro = "sendbyte .macro\n.byte 8\n; inside sendbyte\n.endmacro\n";
    let inactive_include = ".if 0\n.include \"missing.inc\"\n.endif\n";
    let active_include = ".if 1\n.include \"child.inc\"\n.endif\n";
    let cases = [
        ("listing-tail-ordinary-include-control", format!("{simple_macro}.include \"child.inc\"\n.sendbyte\n")),
        ("listing-tail-inactive-include", format!("{simple_macro}{inactive_include}.sendbyte\n")),
        ("listing-tail-active-include", format!("{simple_macro}{active_include}.sendbyte\n")),
        ("listing-tail-definition", format!("{inactive_include}{simple_macro}.sendbyte\n")),
        (
            "listing-tail-nested-macro",
            format!("{simple_macro}outer .macro\n.include \"child.inc\"\n.sendbyte\n.endmacro\n.outer\n"),
        ),
        (
            "listing-tail-empty-nested-segment",
            concat!(
                "empty .segment\n.ends\nouter .macro\n.include \"child.inc\"\n",
                ".empty\n.byte 8\n.endmacro\n.outer\n",
            ).into(),
        ),
        (
            "listing-tail-nested-segment-include",
            concat!(
                "inner .segment\n.include \"child.inc\"\n.byte 8\n.ends\n",
                "outer .macro\n.include \"child.inc\"\n.inner\n.endmacro\n.outer\n",
            ).into(),
        ),
        (
            "listing-tail-inactive-template-include",
            format!(
                "{simple_macro}outer .macro\n{inactive_include}.sendbyte\n.endmacro\n.outer\n"
            ),
        ),
        (
            "listing-tail-second-template-loop",
            concat!(
                "visit .macro count,file\n.for .count\n; inside repeat\n.include .file\n",
                ".byte 6\n.endfor\n.endmacro\n.visit 2,\"child.inc\"\n.visit 0,\"missing.inc\"\n",
            ).into(),
        ),
        (
            "listing-tail-after-zero-template-loop",
            format!(
                "visit .segment\n.for 0\n.include \"missing.inc\"\n.endfor\n.ends\n.visit\n{simple_macro}.sendbyte\n"
            ),
        ),
        (
            "listing-tail-physical-loop-calls",
            format!(
                "load .macro file\n.include .file\n.endmacro\n{active_include}\
                 .for 2\n.load \"child.inc\"\n.endfor\n.for 0\n.load \"missing.inc\"\n.endfor\n"
            ),
        ),
    ];
    run_flat_listing_cases(
        "6502",
        std::array::from_fn::<_, 11, _>(|index| (cases[index].0, cases[index].1.as_str())),
        &[("child.inc", b"; child\n.byte 9\n\n")],
    );
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_labeled_section_boundaries_placed_fs_uae() {
    let source = concat!(
        ".module main\n.cpu 6502\n.region rom, $8000, $80ff\n",
        "open_label: .section code, align=1\n.byte $11,$22,$33\n",
        ".word open_label,close_label\nclose_label .endsection\n",
        ".place code in rom\n.endmodule\n",
    );
    let live = concat!(
        ".module main\n.cpu 6502\n.region rom,$20,$2f\n",
        "open_label: .section code\nstart: .byte 9\n",
        ".while $-start<2\n.include \"one.inc\"\n.endwhile\n",
        "close_label: .endsection\n.place code in rom\n.endmodule\n",
    );
    let bare = live
        .replace("open_label: ", "")
        .replace("close_label: ", "");
    run_listing_output_cases(
        "6502",
        "out.bin",
        [
            ("listing-boundary-labels-placed", source.as_bytes()),
            ("listing-boundary-labels-live-placement", live.as_bytes()),
            ("listing-boundary-labels-bare-control", bare.as_bytes()),
        ],
        &[("one.inc", b".byte $\n")],
    );
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_labeled_section_boundaries_hunk_fs_uae() {
    let source = concat!(
        ".module main\n.cpu 68020\nopen_label: .section Code, kind=code\n rts\n",
        "close_label: .endsection\n.section Data, kind=data\n",
        ".long open_label,close_label\n.endsection\n",
        ".output \"out.hunk\", format=hunk, sections=Code,Data\n.endmodule\n",
    );
    let standalone = source
        .replace("open_label: .section", "open_label:\n.section")
        .replace("close_label: .endsection", "close_label:\n.endsection");
    let close_only = source
        .replace("open_label: ", "")
        .replace(".long open_label,close_label", ".long close_label");
    run_listing_output_cases(
        "68020",
        "out.hunk",
        [
            ("listing-boundary-labels-hunk", source.as_bytes()),
            (
                "listing-boundary-labels-hunk-standalone",
                standalone.as_bytes(),
            ),
            (
                "listing-boundary-labels-hunk-close-only",
                close_only.as_bytes(),
            ),
        ],
        &[],
    );
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_warning_context_fs_uae() {
    run_flat_listing_cases(
        "6502",
        [
            (
                "listing-warning-two-operands",
                "; context before\n  .byte $123,$145\n; context after\n.byte $11\n",
            ),
            (
                "listing-warning-grouped-expression",
                "; context before\n\t.byte ($123+0)\n; context after\n",
            ),
            (
                "listing-warning-context-hidden-loop",
                ".if 0\n.for 2\n.byte 0\n.endfor\n.endif\n.byte $123\n",
            ),
            (
                "listing-warning-revisited-row",
                ".for i in {1,300,304}\n.byte i\n.endfor\n",
            ),
            (
                "listing-warning-static-include",
                "; parent before\n.include \"include.i\"\n; parent after\n",
            ),
            (
                "listing-warning-early-macro",
                "emit .macro value\n.byte .value\n.endmacro\n.emit $123\n",
            ),
        ],
        &[("include.i", b".byte 256\n; child after\n")],
    );
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_precutoff_loop_calls_fs_uae() {
    let cases = [
            (
                "listing-precutoff-counted-template-call",
                "loadbyte .macro path\n.include .path\n.byte 8\n.endmacro\n.for 2\n.loadbyte \"child.inc\"\n.endfor\n",
            ),
            (
                "listing-precutoff-zero-template-call",
                "loadbyte .macro path\n.include .path\n.byte 8\n.endmacro\n.for 0\n.loadbyte \"missing.inc\"\n.endfor\n",
            ),
            (
                "listing-precutoff-nested-template-call",
                concat!(
                    "first .macro\n; first body\n.byte 6\n.endmacro\n",
                    "loadbyte .macro\n.first\n.include \"missing.inc\"\n.first\n.endmacro\n",
                    ".for 0\n.loadbyte\n.endfor\n",
                ),
            ),
            (
                "listing-precutoff-call-without-include",
                "emit .macro\n; macro body\n.byte 8\n.endmacro\n.for 0\n.emit\n.endfor\n.include \"child.inc\"\n",
            ),
            (
                "listing-loop-call-after-cutoff",
                "loadbyte .macro path\n.include .path\n.byte 8\n.endmacro\n.include \"child.inc\"\n.for 2\n.loadbyte \"child.inc\"\n.endfor\n",
            ),
        ];
    for cpu in ["6502", "68020"] {
        run_flat_listing_cases(cpu, cases, &[("child.inc", b"; child\n.byte 9\n\n")]);
    }
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_precutoff_generated_loop_calls_fs_uae() {
    let cases = [
        (
            "listing-generated-counted",
            concat!(
                "loadbyte .macro path\n",
                ".include .path\n",
                ".byte 8\n",
                ".endmacro\n",
                "generate .macro path\n",
                ".for 2\n",
                ".loadbyte .path\n",
                ".endfor\n",
                ".endmacro\n",
                ".generate \"child.inc\"\n",
            ),
        ),
        (
            "listing-generated-zero-nested",
            concat!(
                "first .macro\n",
                "; first body\n",
                ".byte 6\n",
                ".endmacro\n",
                "loadbyte .macro\n",
                ".first\n",
                ".include \"missing.inc\"\n",
                ".first\n",
                ".endmacro\n",
                "generate .segment\n",
                ".for 0\n",
                ".loadbyte\n",
                ".endfor\n",
                ".endsegment\n",
                ".generate\n",
            ),
        ),
        (
            "listing-generated-counted-no-arguments",
            concat!(
                "loadbyte .segment\n",
                ".include \"child.inc\"\n",
                ".byte 8\n",
                ".endsegment\n",
                "generate .macro\n",
                ".for 1\n",
                ".loadbyte\n",
                ".endfor\n",
                ".endmacro\n",
                ".generate\n",
            ),
        ),
        (
            "listing-generated-after-cutoff",
            concat!(
                "loadbyte .macro path\n",
                ".include .path\n",
                ".byte 8\n",
                ".endmacro\n",
                "generate .macro path\n",
                ".for 2\n",
                ".loadbyte .path\n",
                ".endfor\n",
                ".endmacro\n",
                ".include \"child.inc\"\n",
                ".generate \"child.inc\"\n",
            ),
        ),
    ];
    for cpu in ["6502", "68020"] {
        run_flat_listing_cases(cpu, cases, &[("child.inc", b"; child\n.byte 9\n\n")]);
    }
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_warning_skipped_context_6502_fs_uae() {
    run_listing_warning_skipped_context("6502");
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_warning_skipped_context_68020_fs_uae() {
    run_listing_warning_skipped_context("68020");
}

fn run_listing_warning_skipped_context(cpu: &str) {
    run_flat_listing_cases(
        cpu,
        [
            (
                "zero-extent-authored-warning",
                concat!(
                    ".for 0\n.include \"missing.inc\"\n; hidden trivia\n.endfor\n",
                    ".byte 300\n.for 2\n.include \"child.inc\"\n.endfor\n",
                ),
            ),
            (
                "zero-extent-quiet",
                concat!(
                    ".for 0\n.include \"missing.inc\"\n; hidden trivia\n.endfor\n",
                    ".for 2\n.include \"child.inc\"\n.endfor\n",
                ),
            ),
            (
                "warnings-on-both-sides-of-skipped-nested-extent",
                concat!(
                    ".byte 300\n.for 0\n; outer trivia\n",
                    ".for 0\n.include \"missing.inc\"\n; inner trivia\n.endfor\n",
                    ".endfor\n.byte 301\n; trailing context\n",
                ),
            ),
            (
                "skipped-extent-revisited-in-materialized-loop",
                concat!(
                    ".byte 300\n.for 2\n.include \"child.inc\"\n",
                    ".for 0\n.include \"missing.inc\"\n; inner trivia\n.endfor\n",
                    ".byte 301\n.endfor\n.byte 302\n",
                ),
            ),
        ],
        &[("child.inc", b".byte 44\n")],
    );
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_warning_physical_includes_fs_uae() {
    let cases = [
        ("eof", ".for 1\n.include \"child-eof.inc\"\n.endfor\n"),
        (
            "long-context",
            ".for 1\n.include \"child-long-context.inc\"\n.endfor\n",
        ),
        (
            "revisit",
            ".for 2\n.include \"child-single.inc\"\n.endfor\n",
        ),
        (
            "two-sites",
            concat!(
                ".for 2\n.include \"child-single.inc\"\n.endfor\n",
                ".for 1\n.include \"child-single.inc\"\n.endfor\n",
            ),
        ),
        (
            "after-skipped-body",
            concat!(
                ".for 0\n.include \"missing.inc\"\n; not executed\n.endfor\n",
                ".for 2\n.include \"child-context.inc\"\n.endfor\n",
            ),
        ),
        (
            "nested-repeat-preserves-preorder",
            ".for 2\n.include \"parent.inc\"\n.endfor\n",
        ),
        (
            "authored-with-physical",
            ".byte 256\n.for 1\n.include \"child-context.inc\"\n.endfor\n.byte 257\n",
        ),
        (
            "physical-index-after-seek-and-revisit",
            ".for 1\n.include \"child-loop.inc\"\n.endfor\n",
        ),
    ];
    let support: &[(&str, &[u8])] = &[
        (
            "child-eof.inc",
            b".byte 300\n; child 2\n; child 3\n; child 4\n; child 5\n; child 6\n; child 7\n; child 8\n",
        ),
        (
            "child-long-context.inc",
            b".byte 300\n; child 2\n; child 3\n; child 4\n; child 5\n; child 6\n; child 7\n; child 8\n; child 9\n; child 10\n; child 11\n",
        ),
        ("child-single.inc", b".byte 300\n"),
        ("child-context.inc", b"; child\n.byte 300\n; child after\n"),
        (
            "parent.inc",
            b"; parent\n.include \"child-context.inc\"\n.byte 511\n",
        ),
        (
            "child-loop.inc",
            b".for 0\n; skipped\n.endfor\n.for 2\n.byte 300\n.endfor\n",
        ),
    ];
    for cpu in ["6502", "68020"] {
        run_flat_listing_cases(cpu, cases, support);
    }
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_warning_runtime_template_6502_fs_uae() {
    run_listing_warning_runtime_template("6502");
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_warning_runtime_template_68020_fs_uae() {
    run_listing_warning_runtime_template("68020");
}

fn run_listing_warning_runtime_template(cpu: &str) {
    const EMIT: &str = "emit .macro\n.byte 256\n.endmacro\n";
    let after_child = format!("{EMIT}.for 1\n.include \"warn.inc\"\n.emit\n.endfor\n");
    let revisit = format!("{EMIT}.for 2\n.include \"quiet.inc\"\n.emit\n.endfor\n");
    let separate_sites = format!("{EMIT}.for 1\n.include \"quiet.inc\"\n.emit\n.emit\n.endfor\n");
    let nested = concat!(
        "inner .macro\n.byte 301\n.endmacro\n",
        "outer .macro\n.inner\n.byte 300\n.endmacro\n",
        ".for 1\n.include \"quiet.inc\"\n.outer\n.endfor\n",
    );
    let inactive_missing = concat!(
        "emit .macro\n.if 0\n.include \"missing.inc\"\n.endif\n.byte 256\n.endmacro\n",
        ".for 1\n.include \"quiet.inc\"\n.emit\n.endfor\n",
    );
    let long_context = concat!(
        "emit .macro\n.byte 256\n",
        "; body 2\n; body 3\n; body 4\n; body 5\n; body 6\n; body 7\n",
        "; body 8\n; body 9\n; body 10\n; body 11\n; body 12\n",
        "; body 13\n; body 14\n; body 15\n.endmacro\n",
        ".for 1\n.include \"quiet.inc\"\n.emit\n.endfor\n",
    );
    run_flat_listing_cases(
        cpu,
        [
            ("late-template-after-warning-child", after_child.as_str()),
            ("late-template-revisit", revisit.as_str()),
            ("late-template-distinct-sites", separate_sites.as_str()),
            ("late-template-nested-order", nested),
            ("late-template-skipped-include", inactive_missing),
            ("late-template-long-warning-context", long_context),
        ],
        &[("warn.inc", b".byte 300\n"), ("quiet.inc", b".byte 44\n")],
    );
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_warning_optional_numeric_template_carets_fs_uae() {
    for cpu in ["6502", "68020"] {
        run_flat_listing_cases(
            cpu,
            [
                (
                    "authored-template-literal-warning-caret",
                    "emit .macro\n\t.byte 44, ($100+0), 301\n.endmacro\n.emit\n",
                ),
                (
                    "authored-template-required-recipe-warning-caret",
                    "emit .macro value\n\t.byte 44, (.value+0), 301\n.endmacro\n.emit $100\n",
                ),
                (
                    "authored-template-literal-quiet",
                    "emit .macro\n\t.byte 44, (1+0), 2\n.endmacro\n.emit\n",
                ),
            ],
            &[],
        );
    }
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_warning_runtime_carriers_6502_fs_uae() {
    run_listing_warning_runtime_carriers("6502");
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_warning_runtime_carriers_68020_fs_uae() {
    run_listing_warning_runtime_carriers("68020");
}

fn run_listing_warning_runtime_carriers(cpu: &str) {
    run_flat_listing_cases(
        cpu,
        [
            (
                "segment-inactive",
                concat!(
                    "emit .segment\n",
                    ".if 0\n",
                    ".include \"missing.inc\"\n",
                    ".byte 300\n",
                    ".endif\n",
                    ".byte 301\n",
                    ".endsegment\n",
                    ".if 1\n",
                    ".include \"quiet.inc\"\n",
                    ".endif\n",
                    ".emit\n",
                ),
            ),
            (
                "segment-label",
                concat!(
                    "emit .segment\n",
                    ".byte 300\n",
                    ".endsegment\n",
                    ".if 1\n",
                    ".include \"quiet.inc\"\n",
                    ".endif\n",
                    "Entry: .emit\n",
                    ".byte Entry-$8000\n",
                ),
            ),
            (
                "segment-late",
                concat!(
                    "emit .segment\n",
                    ".byte 300\n",
                    ".endsegment\n",
                    ".if 1\n",
                    ".include \"quiet.inc\"\n",
                    ".endif\n",
                    ".emit\n",
                ),
            ),
            (
                "segment-long-label",
                concat!(
                    "emit .segment\n",
                    ".byte 300\n",
                    "; body 2\n",
                    "; body 3\n",
                    "; body 4\n",
                    "; body 5\n",
                    "; body 6\n",
                    "; body 7\n",
                    "; body 8\n",
                    "; body 9\n",
                    "; body 10\n",
                    "; body 11\n",
                    "; body 12\n",
                    "; body 13\n",
                    "; body 14\n",
                    "; body 15\n",
                    ".endsegment\n",
                    ".if 1\n",
                    ".include \"quiet.inc\"\n",
                    ".endif\n",
                    "Entry: .emit\n",
                    ".byte Entry-$8000\n",
                ),
            ),
            (
                "statement-distinct-sites",
                concat!(
                    ".statement emit word:value\n",
                    ".byte .value\n",
                    ".endstatement\n",
                    ".if 1\n",
                    ".include \"quiet.inc\"\n",
                    ".endif\n",
                    " emit $123\n",
                    " emit $145\n",
                ),
            ),
            (
                "statement-inactive",
                concat!(
                    ".statement emit word:value\n",
                    ".if 0\n",
                    ".include \"missing.inc\"\n",
                    ".byte 300\n",
                    ".endif\n",
                    ".byte .value\n",
                    ".endstatement\n",
                    ".if 1\n",
                    ".include \"quiet.inc\"\n",
                    ".endif\n",
                    " emit $123\n",
                ),
            ),
            (
                "statement-late",
                concat!(
                    ".statement emit word:value\n",
                    ".byte .value\n",
                    ".endstatement\n",
                    ".if 1\n",
                    ".include \"quiet.inc\"\n",
                    ".endif\n",
                    " emit $123\n",
                ),
            ),
            (
                "statement-long",
                concat!(
                    ".statement emit word:value\n",
                    ".byte .value\n",
                    "; body 2\n",
                    "; body 3\n",
                    "; body 4\n",
                    "; body 5\n",
                    "; body 6\n",
                    "; body 7\n",
                    "; body 8\n",
                    "; body 9\n",
                    "; body 10\n",
                    "; body 11\n",
                    "; body 12\n",
                    "; body 13\n",
                    "; body 14\n",
                    "; body 15\n",
                    ".endstatement\n",
                    ".if 1\n",
                    ".include \"quiet.inc\"\n",
                    ".endif\n",
                    " emit $123\n",
                ),
            ),
        ],
        &[("quiet.inc", b".byte 44\n")],
    );
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_runtime_labeled_carriers_6502_fs_uae() {
    run_listing_runtime_labeled_carriers("6502");
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_runtime_labeled_carriers_68020_fs_uae() {
    run_listing_runtime_labeled_carriers("68020");
}

fn run_listing_runtime_labeled_carriers(cpu: &str) {
    run_flat_listing_cases(
        cpu,
        [
            (
                "segment-label-leading-blank",
                concat!(
                    "emit .segment\n",
                    "\n",
                    "; leading trivia\n",
                    ".byte 300\n",
                    ".endsegment\n",
                    ".if 1\n",
                    ".include \"quiet.inc\"\n",
                    ".endif\n",
                    "Entry: .emit\n",
                    ".byte Entry-$8000\n",
                ),
            ),
            (
                "segment-label-empty",
                concat!(
                    "empty .segment\n",
                    ".endsegment\n",
                    "warn .segment\n",
                    ".byte 301\n",
                    ".endsegment\n",
                    ".if 1\n",
                    ".include \"quiet.inc\"\n",
                    ".endif\n",
                    "Entry: .empty\n",
                    ".warn\n",
                    ".byte Entry-$8000\n",
                ),
            ),
            (
                "statement-label",
                concat!(
                    ".statement Narrow word:value\n",
                    ".byte .value\n",
                    ".endstatement\n",
                    ".if 1\n",
                    ".include \"quiet.inc\"\n",
                    ".endif\n",
                    "Entry: Narrow $123\n",
                    ".byte Entry-$8000\n",
                ),
            ),
            (
                "statement-label-leading-blank",
                concat!(
                    ".statement Narrow word:value\n",
                    "\n",
                    "; leading trivia\n",
                    ".byte .value\n",
                    ".endstatement\n",
                    ".if 1\n",
                    ".include \"quiet.inc\"\n",
                    ".endif\n",
                    "Entry: Narrow $123\n",
                    ".byte Entry-$8000\n",
                ),
            ),
        ],
        &[("quiet.inc", b".byte 44\n")],
    );
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_runtime_authored_parent_6502_fs_uae() {
    run_listing_runtime_authored_parent("6502");
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_runtime_authored_parent_68020_fs_uae() {
    run_listing_runtime_authored_parent("68020");
}

fn run_listing_runtime_authored_parent(cpu: &str) {
    run_flat_listing_cases(
        cpu,
        [
            (
                "authored-generated-include-warning-child",
                concat!(
                    "inner .macro\n",
                    ".byte 301\n",
                    ".endmacro\n",
                    "outer .macro\n",
                    ".include \"warn.inc\"\n",
                    ".inner\n",
                    ".endmacro\n",
                    ".outer\n",
                ),
            ),
            (
                "authored-generated-include-distinct-inner-sites",
                concat!(
                    "inner .macro\n",
                    ".byte 301\n",
                    ".endmacro\n",
                    "outer .macro\n",
                    ".include \"quiet.inc\"\n",
                    ".inner\n",
                    ".inner\n",
                    ".endmacro\n",
                    ".outer\n",
                ),
            ),
            (
                "authored-warning-before-and-after-generated-include",
                concat!(
                    "inner .macro\n",
                    ".byte 303\n",
                    ".endmacro\n",
                    "outer .macro\n",
                    ".byte 300\n",
                    ".include \"around.inc\"\n",
                    ".byte 301\n",
                    ".inner\n",
                    ".endmacro\n",
                    ".outer\n",
                ),
            ),
            (
                "authored-generated-include-quiet",
                concat!(
                    "inner .macro\n",
                    ".byte 47\n",
                    ".endmacro\n",
                    "outer .macro\n",
                    ".byte 44\n",
                    ".include \"quiet-same.inc\"\n",
                    ".byte 45\n",
                    ".inner\n",
                    ".endmacro\n",
                    ".outer\n",
                ),
            ),
        ],
        &[
            ("quiet.inc", b".byte 44\n"),
            ("warn.inc", b".byte 300\n"),
            ("around.inc", b".byte 302\n"),
            ("quiet-same.inc", b".byte 46\n"),
        ],
    );
}

fn run_inactive_namespace_listing(cpu: &str, case: usize) {
    let cases = [
        (
            "listing-inactive-namespace-template",
            ".if 0\n.namespace hidden\nput .macro\n.byte 9\n.endmacro\n.endnamespace\n.endif\n.namespace hidden\n.put\n.endnamespace\n",
        ),
        (
            "listing-mixed-namespace-activity",
            ".if 0\n.namespace hidden\n.endif\nvalue .const 9\n.if 0\nput .macro\n.byte 8\n.endmacro\n.endnamespace\n.endif\n.namespace hidden\n.put\n.endnamespace\n.byte hidden.value\n",
        ),
    ];
    run_flat_listing_cases(cpu, [cases[case]], &[]);
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_inactive_namespace_closed_6502_fs_uae() {
    run_inactive_namespace_listing("6502", 0);
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_inactive_namespace_mixed_6502_fs_uae() {
    run_inactive_namespace_listing("6502", 1);
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_inactive_namespace_closed_68020_fs_uae() {
    run_inactive_namespace_listing("68020", 0);
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_inactive_namespace_mixed_68020_fs_uae() {
    run_inactive_namespace_listing("68020", 1);
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_authored_generated_skipped_rows_fs_uae() {
    for cpu in ["6502", "68020"] {
        run_flat_listing_cases(
            cpu,
            [
                (
                    "authored-after-include-for-warning",
                    concat!(
                        "outer .macro value\n",
                        ".include \"child.inc\"\n",
                        ".for 0\n",
                        ".include \"inactive-missing.inc\"\n",
                        ".endfor\n",
                        ".byte .value\n",
                        "; trailing macro context\n",
                        ".endmacro\n",
                        ".outer 300\n",
                    ),
                ),
                (
                    "authored-after-include-for-quiet",
                    concat!(
                        "outer .macro value\n",
                        ".include \"child.inc\"\n",
                        ".for 0\n",
                        ".include \"inactive-missing.inc\"\n",
                        ".endfor\n",
                        ".byte .value\n",
                        "; trailing macro context\n",
                        ".endmacro\n",
                        ".outer 44\n",
                    ),
                ),
                (
                    "authored-after-include-while-warning",
                    concat!(
                        "outer .macro value\n",
                        ".include \"child.inc\"\n",
                        ".while 0\n",
                        ".include \"inactive-missing.inc\"\n",
                        ".endwhile\n",
                        ".byte .value\n",
                        "; trailing macro context\n",
                        ".endmacro\n",
                        ".outer 300\n",
                    ),
                ),
                (
                    "authored-after-include-while-quiet",
                    concat!(
                        "outer .macro value\n",
                        ".include \"child.inc\"\n",
                        ".while 0\n",
                        ".include \"inactive-missing.inc\"\n",
                        ".endwhile\n",
                        ".byte .value\n",
                        "; trailing macro context\n",
                        ".endmacro\n",
                        ".outer 44\n",
                    ),
                ),
                (
                    "authored-after-include-plain-warning",
                    concat!(
                        "outer .macro value\n",
                        ".include \"child.inc\"\n",
                        "; ordinary row one\n",
                        "; ordinary row two\n",
                        "; ordinary row three\n",
                        ".byte .value\n",
                        "; trailing macro context\n",
                        ".endmacro\n",
                        ".outer 300\n",
                    ),
                ),
            ],
            &[("child.inc", b".byte 9\n")],
        );
    }
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_warning_before_authored_generated_skip_fs_uae() {
    for cpu in ["6502", "68020"] {
        run_flat_listing_cases(
            cpu,
            [
                (
                    "authored-after-include-for-warning-before-skip",
                    concat!(
                        "outer .macro value\n",
                        ".include \"child.inc\"\n",
                        ".byte .value\n",
                        ".for 0\n",
                        ".include \"inactive-missing.inc\"\n",
                        ".endfor\n",
                        "; trailing macro context\n",
                        ".endmacro\n",
                        ".outer 300\n",
                    ),
                ),
                (
                    "authored-after-include-while-warning-before-skip",
                    concat!(
                        "outer .macro value\n",
                        ".include \"child.inc\"\n",
                        ".byte .value\n",
                        ".while 0\n",
                        ".include \"inactive-missing.inc\"\n",
                        ".endwhile\n",
                        "; trailing macro context\n",
                        ".endmacro\n",
                        ".outer 300\n",
                    ),
                ),
            ],
            &[("child.inc", b".byte 9\n")],
        );
    }
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_labelled_namespace_fs_uae() {
    let cases = [
        ("labelled-with-explicit-operand", "marker .const 9\n.if 0\nmarker: .namespace hidden\n.endif\nvalue .const 4\n.endnamespace\n.byte hidden.value,marker\n"),
    ];
    for cpu in ["6502", "68020"] {
        for case in cases {
            run_flat_listing_cases(cpu, [case], &[]);
        }
    }
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_listing_deferred_namespace_fs_uae() {
    let cases = [
        ("deferred-mixed-false", ".if later\n.namespace hidden\n.endif\nvalue .const 9\n.if later\n.endnamespace\n.endif\nlater=0\n.byte hidden.value\n"),
        ("deferred-mixed-true", ".if later\n.namespace hidden\n.endif\nvalue .const 9\n.if later\n.endnamespace\n.endif\nlater=1\n.byte hidden.value\n"),
    ];
    for cpu in ["6502", "68020"] {
        for case in cases {
            run_flat_listing_cases(cpu, [case], &[]);
        }
    }
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE listing comparison"]
fn native_deferred_labelled_namespace_listing_fs_uae() {
    let cases = [
        ("true-address", ".byte 1\n.if later\nvisible: .namespace\nvalue .const 9\n.endnamespace\n.endif\nlater=1\n.word visible\n.byte visible.value\n"),
        ("explicit-true", ".byte 1\n.if later\nmarker: .namespace hidden\nvalue .const 9\n.endnamespace\n.endif\nlater=1\n.word marker\n.byte hidden.value\n"),
        ("explicit-false-mixed", "marker .const 9\n.if later\nmarker: .namespace hidden\n.endif\nvalue .const 4\n.endnamespace\nlater=0\n.byte hidden.value,marker\n"),
        ("true-existing", "hidden .const 9\n.if later\nhidden: .namespace\n.endnamespace\n.endif\nlater=1\n.byte hidden\n"),
        ("true-existing-after", ".byte 1\n.if later\nhidden: .namespace\n.endnamespace\n.endif\nhidden .const other+5\nlater=1\nother=4\n.byte hidden\n"),
        ("layout-alias-before", "base:\n.byte 1\nvisible .const base+3\n.byte 2\n.if later\nvisible: .namespace\n.endnamespace\n.endif\nlater=1\n.word visible\n"),
        ("layout-alias-after", "base:\n.byte 1\n.byte 2\n.if later\nvisible: .namespace\n.endnamespace\n.endif\nvisible .const base+3\nlater=1\n.word visible\n"),
    ];
    for (cpu, family, canonical) in [
        ("6502", "mos6502", "m6502"),
        ("68020", "motorola68000", "m68020"),
    ] {
        let sources = cases.map(|(_, body)| {
            format!(".module main\n.cpu {cpu}\n.org $8000\n{body}.byte 7\n.endmodule\n")
        });
        let packages = namespace_listing_packages(family, canonical);
        run_listing_output_cases_with_packages(
            cpu,
            "out.bin",
            std::array::from_fn::<_, 7, _>(|index| (cases[index].0, sources[index].as_bytes())),
            &[],
            &packages,
        );
    }
}

#[test]
#[ignore = "requires a prebuilt compact CLI and fresh FS-UAE Hunk and listing proof"]
fn native_deferred_labelled_namespace_hunk_fs_uae() {
    let cases = [
        ("hunk-collision-on", "hidden .const 9\n", ".long", 1, ""),
        ("hunk-collision-off", "hidden .const 9\n", ".long", 0, ""),
        ("hunk-fresh-on", "", ".long", 1, ""),
        ("hunk-collision-narrow", "hidden .const 9\n", ".word", 1, ""),
        (
            "hunk-placed-fresh-on",
            "",
            ".long",
            1,
            ".region ram,$8000,$8fff\n.place text in ram\n.place data in ram\n",
        ),
    ];
    for (cpu, family, canonical) in [
        ("6502", "mos6502", "m6502"),
        ("68020", "motorola68000", "m68020"),
    ] {
        let sources = cases.map(|(_, constant, width, condition, placement)| {
            format!(
                ".module main\n.cpu {cpu}\n{constant}\
                 .section text,kind=code\n.long $11223344\n\
                 .if later\nhidden: .namespace\n.endnamespace\n.endif\n.endsection\n\
                 .section data,kind=data\n{width} hidden\n.endsection\n\
                 later={condition}\n{placement}\
                 .output \"out.hunk\",format=hunk,sections=text,data\n.endmodule\n"
            )
        });
        let packages = namespace_listing_packages(family, canonical);
        run_listing_output_cases_with_packages(
            cpu,
            "out.hunk",
            std::array::from_fn::<_, 5, _>(|index| (cases[index].0, sources[index].as_bytes())),
            &[],
            &packages,
        );
    }
}

fn namespace_listing_packages(family: &str, cpu: &str) -> [(String, Vec<u8>); 2] {
    [
        crate::native_package_build::test_common_package(family),
        crate::native_package_build::test_cpu_package(family, cpu),
    ]
}

fn run_flat_listing_cases<const N: usize>(
    cpu: &str,
    cases: [(&str, &str); N],
    support: &[(&str, &[u8])],
) {
    let sources = cases.map(|(_, body)| {
        format!(".module main\n.cpu {cpu}\n.org $8000\n{body}.byte 7\n.endmodule\n")
    });
    run_listing_output_cases(
        cpu,
        "out.bin",
        std::array::from_fn::<_, N, _>(|index| (cases[index].0, sources[index].as_bytes())),
        support,
    );
}

fn run_listing_output_cases<const N: usize>(
    cpu: &str,
    output: &str,
    inputs: [(&str, &[u8]); N],
    support: &[(&str, &[u8])],
) {
    run_listing_output_cases_with_packages(cpu, output, inputs, support, &[]);
}

fn run_listing_output_cases_with_packages<const N: usize>(
    cpu: &str,
    output: &str,
    inputs: [(&str, &[u8]); N],
    support: &[(&str, &[u8])],
    packages: &[(String, Vec<u8>)],
) {
    use crate::fs_uae_smoke::{
        run_prebuilt_compact_cli_breadth_from_env, OpforgeNativeCliExpectedArtifact,
        OpforgeNativeCliGuestFile, OpforgeNativeCliPackageMode, OpforgeNativeCliParityCase,
        OpforgeNativeCliProof,
    };

    let image = fs::read(
        std::env::var_os("OPFORGE_LISTING_SECTION_IMAGE").expect("set the compact CLI image"),
    )
    .expect("read the compact CLI image");
    let mut command = format!("--cpu {cpu} Work:entry.asm --list Work:out.lst");
    if output == "out.bin" {
        command.push_str(" --bin Work:out.bin");
    }
    if !support.is_empty() {
        command.push_str(" -I Work:");
    }
    if !packages.is_empty() {
        command.push_str(" -P Work:cpu-support");
    }
    let image_path = format!("Work/{output}");
    let oracles = inputs.map(|(name, source)| {
        let mut oracle = build_listing_oracle_from_source(source, name, cpu, output, support);
        let title_end = oracle
            .listing
            .iter()
            .position(|&byte| byte == b'\n')
            .unwrap();
        assert!(oracle.listing[..title_end].starts_with(b"opForge Assembler v"));
        oracle.listing.splice(
            ..title_end,
            b"opForge Assembler | native | BS53".iter().copied(),
        );
        oracle
    });
    let files = inputs.map(|(_, source)| {
        std::iter::once(OpforgeNativeCliGuestFile {
            relative_path: "entry.asm",
            bytes: source,
        })
        .chain(
            support
                .iter()
                .map(|&(relative_path, bytes)| OpforgeNativeCliGuestFile {
                    relative_path,
                    bytes,
                }),
        )
        .chain(
            packages
                .iter()
                .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
                    relative_path,
                    bytes,
                }),
        )
        .collect::<Vec<_>>()
    });
    let artifacts = oracles.each_ref().map(|oracle| {
        [
            OpforgeNativeCliExpectedArtifact {
                relative_path: &image_path,
                rust_oracle: &oracle.image,
            },
            OpforgeNativeCliExpectedArtifact {
                relative_path: "Work/out.lst",
                rust_oracle: &oracle.listing,
            },
        ]
    });
    let cases = std::array::from_fn::<_, N, _>(|index| OpforgeNativeCliParityCase {
        name: inputs[index].0,
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(inputs[index].1),
        command_template: Some(&command),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files[index],
        proof: OpforgeNativeCliProof::ExactArtifacts(&artifacts[index]),
    });
    let results =
        run_prebuilt_compact_cli_breadth_from_env(&workspace_root(), &cases, &image, cases.len())
            .expect("run the listing cases");
    let mut failures = Vec::new();
    assert_eq!(results.len(), cases.len());
    for (case, result) in cases.iter().zip(results) {
        match result.run {
            Some(run)
                if result.error.is_none()
                    && run.success
                    && run.protocol_completed
                    && run.exit_code == Some(0) =>
            {
                eprintln!("{}: fresh exact {output} and listing", case.name);
            }
            Some(run) => failures.push(format!(
                "{}: completion={}, exit={:?}, error={:?}\n{}\n{}",
                case.name,
                run.protocol_completed,
                run.exit_code,
                result.error,
                run.stdout,
                run.stderr
            )),
            None => failures.push(format!("{}: {:?}", case.name, result.error)),
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}

fn build_listing_oracle_from_source(
    source: &[u8],
    temp_label: &str,
    cpu: &str,
    output: &str,
    support: &[(&str, &[u8])],
) -> ListingSectionOracle {
    let oracle_dir = create_temp_dir(temp_label);
    struct OracleDir(std::path::PathBuf);
    impl Drop for OracleDir {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }
    let _oracle_guard = OracleDir(oracle_dir.clone());
    let input_path = oracle_dir.join("input.asm");
    let image_path = oracle_dir.join(output);
    let list_path = oracle_dir.join("out.lst");
    fs::write(&input_path, source).expect("write listing oracle source");
    for &(relative, contents) in support {
        fs::write(oracle_dir.join(relative), contents).expect("write listing oracle include");
    }
    let mut args = vec![
        "opForge".to_string(),
        input_path.to_string_lossy().into_owned(),
        "--list".to_string(),
        list_path.to_string_lossy().into_owned(),
        "--cpu".to_string(),
        cpu.to_string(),
    ];
    if output == "out.bin" {
        args.extend([
            "--bin".to_string(),
            image_path.to_string_lossy().into_owned(),
        ]);
    }
    if !support.is_empty() {
        args.extend(["-I".to_string(), oracle_dir.to_string_lossy().into_owned()]);
    }
    let cli = Cli::parse_from(args);
    let mut config = validate_cli(&cli).expect("validate listing-section Rust CLI");
    config.out_dir = Some(oracle_dir.clone());
    run_with_validated_cli_with_context(&cli, &config).expect("run listing-section live Rust CLI");
    ListingSectionOracle {
        image: fs::read(image_path).expect("read listing-section Rust output image"),
        listing: fs::read(list_path).expect("read listing-section Rust listing"),
    }
}
