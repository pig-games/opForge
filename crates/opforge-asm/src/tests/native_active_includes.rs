//! Active source acquisition uses live Rust file-tree oracles and fresh native proof.
use super::native_iterable_loops::{build_image, oracle, run_case, scratch};
use super::*;

const POSITIVE_CASE_NAMES: &[&str] = &[
    "active-expanded-includes",
    "nested-selected-loop-slot-growth",
    "nested-repeated-empty-expansion-includes",
    "inactive-malformed-loop-include",
    "source-and-binary-actions",
    "template-loop-acquisition",
    "physical-loop-hidden-acquisition",
    "scoped-loop-acquisition",
    "scoped-while-acquisition",
    "inactive-composed-block-reference",
    "ordinary-template-forward-count",
];
const POSITIVE_CPUS: &[&str] = &["68020", "6502"];

fn control_source() -> String {
    let mut source = String::from(
        ".module provider\n.cpu 68020\n.pub\nEMIT .macro value=7\n.byte .value\n.endmacro\n.endmodule\n.module app\n.cpu 68020\n.use provider (EMIT)\n",
    );
    for value in 0..1200 {
        source.push_str(&format!(".EMIT {}\n", value % 256));
    }
    source.push_str(".endmodule\n");
    source
}

#[test]
fn native_active_include_control_rust_oracle() {
    let source = control_source();
    let dir = scratch();
    let bytes = oracle(&dir.0, &source).expect("control Rust oracle");
    let expected = (0..1200)
        .map(|value| (value % 256) as u8)
        .collect::<Vec<_>>();
    assert_eq!(bytes, expected);
    if let Some(path) = std::env::var_os("OPFORGE_INCLUDE_CONTROL_SOURCE") {
        fs::write(path, source.as_bytes()).expect("write control source");
    }
}

#[test]
#[ignore = "requires configured FS-UAE; active-include performance control"]
fn native_active_include_control_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_TEMPLATE_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    run_case(
        &root,
        &dir.0,
        &image,
        "active-include-control",
        "68020",
        &control_source(),
        false,
    );
}

pub(super) fn selected_names(variable: &str, available: &[&'static str]) -> Vec<&'static str> {
    let Some(value) = std::env::var_os(variable) else {
        return available.to_vec();
    };
    let value = value.to_string_lossy();
    let requested = value.split(',').map(str::trim).collect::<Vec<_>>();
    assert!(
        !requested.is_empty() && requested.iter().all(|name| !name.is_empty()),
        "{variable} must select at least one comma-separated value"
    );
    requested
        .into_iter()
        .map(|name| {
            available
                .iter()
                .copied()
                .find(|supported| *supported == name)
                .unwrap_or_else(|| {
                    panic!("unsupported {variable} value {name:?}; supported: {available:?}")
                })
        })
        .collect()
}

fn tree(cpu: &str) -> Vec<(&'static str, String)> {
    vec![
        ("entry.asm", format!(".module app\n.cpu {cpu}\n.use provider (LOAD as imported_load, INLINE as imported_inline)\n.if 0\n.include \"missing-branch.inc\"\n.endif\n.for 0\n.include \"missing-loop.inc\"\n.endfor\n.while 0\n.include \"missing-while.inc\"\n.endwhile\n.if 1\n.include \"active.inc\"\n.else\n.include \"missing-else.inc\"\n.endif\n.byte acquired\n.EMIT\nLOAD .macro file\n.include .file\n.endmacro\nINLINE .segment file\n.include .file\n.endsegment\n.LOAD \"macro.inc\"\n.INLINE \"segment.inc\"\n.for item in {{0,1}}\n.if item\n.include \"loop.inc\"\n.else\n.byte 0\n.if 0\n.include \"missing-iterator.inc\"\n.endif\n.endif\n.endfor\n.imported_load \"sibling.inc\"\n.imported_inline \"sibling.inc\"\n.endmodule\n")),
        ("active.inc", "acquired=11\nEMIT .macro\n.byte 12\n.endmacro\n.byte 10\n".into()),
        ("macro.inc", ".byte 13\n".into()),
        ("segment.inc", ".byte 14\n".into()),
        ("loop.inc", ".byte 15\n".into()),
        ("provider.asm", format!(".module provider\n.cpu {cpu}\n.pub\n.include \"templates/definitions.inc\"\n.endmodule\n")),
        ("templates/definitions.inc", "LOAD .macro file\n.include .file\n.endmacro\nINLINE .segment file\n.include .file\n.endsegment\n".into()),
        ("templates/sibling.inc", ".byte 16\n".into()),
        // A caller-relative resolution would produce different bytes.
        ("sibling.inc", ".byte 99\n".into()),
    ]
}

fn edge_tree(cpu: &str) -> Vec<(&'static str, String)> {
    vec![
        ("entry.asm", format!(".module app\n.cpu {cpu}\n.if 1\n.include \"edge/root.inc\"\n.endif\n.endmodule\n")),
        ("edge/root.inc", ".if 0\n.module unused\n.use absent\n.endif\nUNUSED .macro\n.include \"missing-unused.inc\"\n.endmacro\n.byte 20\nEMPTY .macro\n.endmacro\nOUTER .macro\n.EMPTY\n.include \"nested.inc\"\n.byte 21\n.endmacro\n.OUTER\n.include \"nested.inc\"\n.byte 23\n".into()),
        ("edge/nested.inc", ".if 1\n.include \"leaf.inc\"\n.endif\n".into()),
        ("edge/leaf.inc", ".byte 22\n".into()),
    ]
}

fn malformed_inactive_loop_include_tree(cpu: &str) -> Vec<(&'static str, String)> {
    vec![(
        "entry.asm",
        format!(
            ".module app\n.cpu {cpu}\n.for 1\n.if 0\n.include 123\n.endif\n.byte 24\n.endfor\n.endmodule\n"
        ),
    )]
}

fn pc_bounded_while_include_tree(cpu: &str) -> Vec<(&'static str, String)> {
    vec![
        (
            "entry.asm",
            format!(
                ".module app\n.cpu {cpu}\n.for 1\n.if 0\n.include 123\n.endif\n.byte 24\n.endfor\n.while $ < 2\n.include \"while.inc\"\n.endwhile\n.endmodule\n"
            ),
        ),
        ("while.inc", ".byte 25\n".into()),
    ]
}

type SourceTree = Vec<(&'static str, String)>;
type PositiveCase = (&'static str, SourceTree, Vec<u8>);

fn placed_alignment_tree(cpu: &str, origin: u32) -> SourceTree {
    vec![
        (
            "entry.asm",
            format!(
                ".module app\n.cpu {cpu}\n.region rom,${origin:x},$7f\n.section code\n\
                 start .byte 9\n.align 4\n.byte 8\n\
                 .while $-start<5\n.include \"one.inc\"\n.endwhile\n\
                 .endsection\n.place code in rom\n.endmodule\n"
            ),
        ),
        ("one.inc", ".byte $\n".into()),
    ]
}

fn actual_state_cases(cpu: &str) -> Vec<PositiveCase> {
    let tree = |body: &str, leaf: Option<&str>| {
        let mut files = vec![(
            "entry.asm",
            format!(".module app\n.cpu {cpu}\n{body}.endmodule\n"),
        )];
        if let Some(leaf) = leaf {
            files.push(("one.inc", leaf.into()));
        }
        files
    };
    let byte = Some(".byte 7\n");
    let match_call = |body: &str, selector: &str, arm: u32| {
        tree(
            &format!(
                "LOAD .macro\n{body}\n.endmacro\n.org $1000\nstart: .byte $11\n.match {selector}\n.case {arm}\n.LOAD\n.endmatch\n.byte $33\nlater .const 1\n"
            ),
            Some(".byte $22\n"),
        )
    };
    let loop_after = |instruction: &str| {
        format!("start: {instruction}\n.while $-start<2\n.include \"one.inc\"\n.endwhile\n")
    };
    let placed_instruction = |body: &str| {
        tree(
            &format!(".region rom,$20,$2f\n.section code\n{body}.endsection\n.place code in rom\n"),
            Some(".byte $\n"),
        )
    };
    let target_placement = |bank: u32, body: &str, limit: u32| {
        let switch = if cpu == "6502" { ".cpu 68020\n" } else { "" };
        let region_start = bank + 0x21;
        let region_end = bank + 0x7f;
        tree(
            &format!(
                "{switch}.region rom,${region_start:x},${region_end:x}\n.section code,align=2\n{body}\n.while ($&$3f)<{limit}\n.include \"one.inc\"\n.endwhile\n.endsection\n.place code in rom,align=32\n"
            ),
            Some(".byte $>>16\n"),
        )
    };
    let instruction_guard = loop_after("nop");
    let (instruction_bytes, immediate, immediate_bytes) = if cpu == "68020" {
        (vec![0x4e, 0x71, 0x22], "moveq #7,d0", vec![0x70, 7, 0x22])
    } else {
        (vec![0xea, 0x21, 0x22], "lda #7", vec![0xa9, 7, 0x22])
    };
    let (wide_immediate, wide_immediate_bytes) = if cpu == "68020" {
        (
            "movea.l #$12345678,a0",
            vec![0x20, 0x7c, 0x12, 0x34, 0x56, 0x78, 0x26],
        )
    } else {
        ("lda #$fb", vec![0xa9, 0xfb, 0x22])
    };
    let immediate_guard = loop_after(immediate);
    let placed = concat!(
        ".region rom,$20,$2f\n.section code\nstart .byte 9\n",
        ".while $-start<2\n.include \"one.inc\"\n.endwhile\n",
        ".endsection\n.place code in rom\n",
    );
    let mut cases = vec![
        (
            "actual-state-pc-match-case",
            tree(
                concat!(
                    ".org $1000\nstart: .byte $11\n.match $-start\n",
                    ".case 2\n.include \"missing.inc\"\n",
                    ".case 1,3\n.include \"one.inc\"\n",
                    ".default\n.include \"also-missing.inc\"\n",
                    ".endmatch\n.byte $33\n",
                ),
                Some(".byte $22\n"),
            ),
            vec![0x11, 0x22, 0x33],
        ),
        (
            "actual-state-pc-match-macro-include",
            match_call(".include \"one.inc\"", "$-start", 1),
            vec![0x11, 0x22, 0x33],
        ),
        (
            "actual-state-pc-match-inactive-macro-include",
            match_call(".include \"one.inc\"", "$-start", 2),
            vec![0x11, 0x33],
        ),
        (
            "actual-state-pc-match-byte-macro",
            match_call(".byte $22", "$-start", 1),
            vec![0x11, 0x22, 0x33],
        ),
        (
            "actual-state-forward-match-byte-macro",
            match_call(".byte $22", "later", 1),
            vec![0x11, 0x22, 0x33],
        ),
        (
            "actual-state-pc-match-default",
            tree(
                concat!(
                    ".org $1000\nstart: .byte $11\n.match $-start\n",
                    ".case 2,3\n.include \"missing.inc\"\n",
                    ".default\n.include \"one.inc\"\n.endmatch\n.byte $33\n",
                ),
                Some(".byte $22\n"),
            ),
            vec![0x11, 0x22, 0x33],
        ),
        (
            "actual-state-pc-match-no-arm",
            tree(
                concat!(
                    ".org $1000\nstart: .byte $11\n.match $-start\n",
                    ".case 2,3\n.include \"missing.inc\"\n.endmatch\n.byte $33\n",
                ),
                None,
            ),
            vec![0x11, 0x33],
        ),
        (
            "actual-state-pc-match-wide",
            tree(
                concat!(
                    ".org $1000\nstart: .byte $11\n.match $-start+((2<<16)<<16)\n",
                    ".case ((4<<16)<<16)+$-start\n.include \"one.inc\"\n",
                    ".default\n.include \"missing.inc\"\n.endmatch\n.byte $33\n",
                ),
                Some(".byte $22\n"),
            ),
            vec![0x11, 0x22, 0x33],
        ),
        (
            "actual-state-pc-if-taken",
            tree(
                ".org $1000\nstart: .byte $11\n.if $-start == 1\n.include \"one.inc\"\n.endif\n.byte $33\n",
                Some(".byte $22\n"),
            ),
            vec![0x11, 0x22, 0x33],
        ),
        (
            "actual-state-pc-if-untaken",
            tree(
                ".org $1000\nstart: .byte $11\n.if $-start == 2\n.include \"missing.inc\"\n.endif\n.byte $33\n",
                None,
            ),
            vec![0x11, 0x33],
        ),
        (
            "actual-state-pc-elseif",
            tree(
                concat!(
                    ".org $1000\nstart: .byte $11\n.if 0\n.include \"absent.inc\"\n",
                    ".elseif $-start == 1\n.include \"one.inc\"\n.endif\n.byte $33\n",
                ),
                Some(".byte $22\n"),
            ),
            vec![0x11, 0x22, 0x33],
        ),
        (
            "actual-state-pc-if-else",
            tree(
                concat!(
                    ".org $1000\nstart: .byte $11\n.if $-start == 2\n.include \"absent.inc\"\n",
                    ".else\n.include \"one.inc\"\n.endif\n.byte $33\n",
                ),
                Some(".byte $22\n"),
            ),
            vec![0x11, 0x22, 0x33],
        ),
        (
            "actual-state-pc-if-incbin",
            tree(
                ".org $1000\nstart: .byte $11\n.if $-start == 1\n.incbin \"one.inc\"\n.endif\n.byte $33\n",
                Some("\x22"),
            ),
            vec![0x11, 0x22, 0x33],
        ),
        (
            "actual-state-literal-if",
            tree(
                ".org $1000\nstart: .byte $11\n.if 1\n.include \"one.inc\"\n.endif\n.byte $33\n",
                Some(".byte $22\n"),
            ),
            vec![0x11, 0x22, 0x33],
        ),
        (
            "actual-state-pc-while",
            tree(
                ".org 0\n.while $<2\n.include \"one.inc\"\n.endwhile\n",
                byte,
            ),
            vec![7, 7, 7],
        ),
        (
            "actual-state-false-missing-file",
            tree(
                ".org 2\n.while $<2\n.include \"missing.inc\"\n.endwhile\n.byte 9\n",
                None,
            ),
            vec![9],
        ),
        (
            "actual-state-alignment",
            tree(
                ".org 1\n.align 4\n.while $<4\n.include \"one.inc\"\n.endwhile\n.byte 9\n",
                byte,
            ),
            vec![7, 9],
        ),
        (
            "actual-state-package-width",
            tree(
                ".org 0\n.while $<4\n.include \"one.inc\"\n.endwhile\n",
                Some("    nop\n"),
            ),
            if cpu == "68020" {
                [0x4e, 0x71].repeat(3)
            } else {
                vec![0xea; 5]
            },
        ),
        (
            "actual-state-flat-instruction-prefix",
            tree(&format!(".org $20\n{instruction_guard}"), Some(".byte $\n")),
            instruction_bytes.clone(),
        ),
        (
            "actual-state-flat-immediate-prefix",
            tree(&format!(".org $20\n{immediate_guard}"), Some(".byte $\n")),
            immediate_bytes.clone(),
        ),
        (
            "actual-state-flat-label",
            tree(
                ".org 0\nstart: .byte 9\n.while $-start<2\n.include \"one.inc\"\n.endwhile\n",
                byte,
            ),
            vec![9, 7, 7],
        ),
        (
            "actual-state-placement-absolute-origin",
            tree(
                concat!(
                    ".region decoy,$10,$1f\n.region rom,$21,$7f\n.section code,align=2\n.byte 9\n",
                    ".while ($&$3f)<2\n.include \"one.inc\"\n.endwhile\n",
                    ".endsection\n.place code in rom,align=32\n",
                ),
                Some(".byte $\n"),
            ),
            vec![9, 0x41, 0x42],
        ),
        (
            "actual-state-placement-target-low",
            target_placement(0, ".byte 9", 2),
            vec![9, 0, 0],
        ),
        (
            "actual-state-placement-target-wide",
            target_placement(0x120000, ".byte 9", 2),
            vec![9, 0x12, 0x12],
        ),
        (
            "actual-state-placement-target-wide-instruction",
            target_placement(0x120000, " moveq #7,d0", 3),
            vec![0x70, 7, 0x12, 0x12],
        ),
        (
            "actual-state-placement-absolute-symbol",
            tree(
                concat!(
                    ".region rom,$21,$7f\n.section code\nstart .byte 9\n",
                    ".while $<start+2+(start&$3f)\n.include \"one.inc\"\n.endwhile\n",
                    ".endsection\n.place code in rom,align=32\n",
                ),
                Some(".byte $\n"),
            ),
            vec![9, 0x41, 0x42],
        ),
        (
            "actual-state-placement-address-alias",
            tree(
                concat!(
                    ".region rom,$21,$7f\n.section code\nstart .byte 9\n",
                    "origin .const start\n",
                    ".while $<origin+2+(origin&$3f)\n.include \"one.inc\"\n.endwhile\n",
                    ".endsection\n.place code in rom,align=32\n",
                ),
                Some(".byte $\n"),
            ),
            vec![9, 0x41, 0x42],
        ),
        (
            "actual-state-placement-address-difference",
            tree(
                concat!(
                    ".region rom,$21,$7f\n.section code\nstart .byte 9\nmark .byte 8\n",
                    "limit .const mark-start+2\n",
                    ".while $-start<limit\n.include \"one.inc\"\n.endwhile\n",
                    ".endsection\n.place code in rom,align=32\n",
                ),
                Some(".byte $\n"),
            ),
            vec![9, 8, 0x42, 0x43],
        ),
        (
            "actual-state-placement-absolute-symbol-typed",
            tree(
                concat!(
                    ".region rom,$21,$7f\n.section code\nstart .byte 9\n",
                    ".while $<start+.len({1,2})+(start&$3f)\n",
                    ".include \"one.inc\"\n.endwhile\n",
                    ".endsection\n.place code in rom,align=32\n",
                ),
                Some(".byte $\n"),
            ),
            vec![9, 0x41, 0x42],
        ),
        (
            "actual-state-placement-absolute-symbol-false",
            tree(
                concat!(
                    ".region rom,$21,$7f\n.section code\n.byte 9\nanchor .byte 8\n",
                    ".while (anchor&$3f)<1\n.include \"missing.inc\"\n.endwhile\n",
                    ".endsection\n.place code in rom,align=32\n",
                ),
                None,
            ),
            vec![9, 8],
        ),
        (
            "actual-state-placement-absolute-false",
            tree(
                concat!(
                    ".region rom,$21,$7f\n.section code\n.byte 9\n",
                    ".while ($&$3f)>$10\n.include \"missing.inc\"\n.endwhile\n",
                    ".endsection\n.place code in rom,align=32\n",
                ),
                None,
            ),
            vec![9],
        ),
        ("actual-state-placement", tree(placed, byte), vec![9, 7, 7]),
        (
            "actual-state-placement-instruction-prefix",
            placed_instruction(&instruction_guard),
            instruction_bytes,
        ),
        (
            "actual-state-placement-immediate-prefix",
            placed_instruction(&immediate_guard),
            immediate_bytes,
        ),
        (
            "actual-state-placement-wide-immediate-prefix",
            placed_instruction(&loop_after(wide_immediate)),
            wide_immediate_bytes,
        ),
        (
            "actual-state-placement-aligned-prefix",
            placed_alignment_tree(cpu, 0x40),
            vec![9, 0, 0, 0, 8, 0x45],
        ),
        (
            "actual-state-placement-emission",
            tree(placed, Some(".byte $\n")),
            vec![9, 0x21, 0x22],
        ),
        (
            "actual-state-placement-false-missing-file",
            tree(
                concat!(
                    ".region rom,$20,$2f\n.section code\nstart .byte 9\n.byte 8\n",
                    ".while $-start<1\n.include \"missing.inc\"\n.endwhile\n",
                    ".endsection\n.place code in rom\n",
                ),
                None,
            ),
            vec![9, 8],
        ),
    ];
    let (direct, named, declaration, expected) = if cpu == "68020" {
        (
            "move.l $12345678,d0",
            "move.l address,d0",
            "address .const $12345678",
            vec![0x20, 0x39, 0x12, 0x34, 0x56, 0x78, 0x26],
        )
    } else {
        (
            "jmp $1234",
            "jmp address",
            "address .const $1234",
            vec![0x4c, 0x34, 0x12, 0x23],
        )
    };
    let body = loop_after(direct);
    let named_body = format!("{declaration}\n{}", loop_after(named));
    cases.extend([
        (
            "actual-state-flat-direct-literal",
            tree(&format!(".org $20\n{body}"), Some(".byte $\n")),
            expected.clone(),
        ),
        (
            "actual-state-placement-direct-literal",
            placed_instruction(&body),
            expected.clone(),
        ),
        (
            "actual-state-flat-direct-constant",
            tree(&format!(".org $20\n{named_body}"), Some(".byte $\n")),
            expected.clone(),
        ),
        (
            "actual-state-placement-direct-constant",
            placed_instruction(&named_body),
            expected,
        ),
    ]);
    if cpu == "68020" {
        let body = concat!(
            "start: move.l #$12345678,d0\n",
            ".while $-start<7\n.include \"one.inc\"\n.endwhile\n",
        );
        let bytes = vec![0x20, 0x3c, 0x12, 0x34, 0x56, 0x78, 0x26, 0x27];
        cases.extend([
            (
                "actual-state-flat-literal-with-target-candidates",
                tree(&format!(".org $20\n{body}"), Some(".byte $\n")),
                bytes.clone(),
            ),
            (
                "actual-state-placement-literal-with-target-candidates",
                placed_instruction(body),
                bytes,
            ),
        ]);
    }
    cases
}

fn match_include_availability_cases(cpu: &str) -> Vec<(super::native_source_cases::Case, bool)> {
    // Native requires availability beyond the first matching operand when the
    // case controls an INCLUDE. Rust short-circuits and emits the same bytes.
    let short_circuited = [
        (
            "match-unresolved-selected-include",
            ".case 1,missing\n.include \"one.inc\"\n",
        ),
        (
            "match-unresolved-inactive-include",
            ".case 1,missing\n.byte $22\n.case 2\n.include \"absent.inc\"\n",
        ),
        (
            "match-unresolved-inactive-bare-include",
            ".case 1,missing\n.byte $22\n.case 2\n.include absent.inc\n",
        ),
        (
            "match-invalid-trailing-operand",
            ".case 1,1/0\n.include \"one.inc\"\n",
        ),
    ]
    .into_iter()
    .map(|(name, body)| (name, body, Some(vec![0x11, 0x22, 0x33]), true));
    [
        (
            "match-reached-unresolved-selected-include",
            ".case missing,1\n.include \"one.inc\"\n",
            None,
        ),
        (
            "match-reached-unresolved-inactive-include",
            ".case 2,missing\n.byte $22\n.case 1\n.include \"absent.inc\"\n",
            None,
        ),
        (
            "match-reached-unresolved-inactive-bare-include",
            ".case 2,missing\n.byte $22\n.case 1\n.include absent.inc\n",
            None,
        ),
        (
            "match-resolved-selected-include",
            ".case 1,3\n.include \"one.inc\"\n",
            Some(vec![0x11, 0x22, 0x33]),
        ),
        (
            "match-compound-trailing-operand",
            ".case 1,{1,2}\n.include \"one.inc\"\n",
            Some(vec![0x11, 0x22, 0x33]),
        ),
        (
            "match-unresolved-after-last-include",
            ".case 2\n.include \"absent.inc\"\n.case 1,missing\n.byte $22\n",
            Some(vec![0x11, 0x22, 0x33]),
        ),
        (
            "match-unreached-unresolved-case",
            ".case 1\n.include \"one.inc\"\n.case missing\n.include \"absent.inc\"\n",
            Some(vec![0x11, 0x22, 0x33]),
        ),
        (
            "match-unresolved-before-binary-include",
            ".case 1,missing\n.incbin \"one.inc\"\n",
            Some([b"\x11".as_slice(), b".byte $22\n", b"\x33"].concat()),
        ),
    ]
    .into_iter()
    .map(|(name, body, expected)| (name, body, expected, false))
    .chain(short_circuited)
    .map(|(name, body, expected, native_requires_trailing_operands)| {
        (
            super::native_source_cases::Case {
                name: name.into(),
                cpu: cpu.into(),
                files: vec![
                    (
                        "entry.asm",
                        format!(".module app\n.cpu {cpu}\n.org $1000\nstart: .byte $11\n.match $-start\n{body}.endmatch\n.byte $33\n.endmodule\n"),
                    ),
                    ("one.inc", ".byte $22\n".into()),
                ],
                expected,
            },
            native_requires_trailing_operands,
        )
    })
    .collect()
}

fn narrow_placement_case() -> super::native_source_cases::Case {
    super::native_source_cases::Case {
        name: "actual-state-placement-target-narrow-rejection".into(),
        cpu: "68020".into(),
        files: vec![
            (
                "entry.asm",
                concat!(
                    ".module app\n.cpu 68020\n.region rom,$120021,$12007f\n.cpu 6502\n",
                    ".section code,align=2\n.byte 9\n.while ($&$3f)<2\n",
                    ".include \"one.inc\"\n.endwhile\n.endsection\n",
                    ".place code in rom,align=32\n.endmodule\n",
                )
                .into(),
            ),
            ("one.inc", ".byte $>>16\n".into()),
        ],
        expected: None,
    }
}

#[test]
fn native_actual_state_acquisition_rust_oracles() {
    for cpu in POSITIVE_CPUS {
        for (name, files, expected) in actual_state_cases(cpu) {
            let dir = scratch();
            assert_eq!(live_oracle(&dir.0, &files), expected, "{name} cpu={cpu}");
        }
        for (case, _) in match_include_availability_cases(cpu) {
            let dir = scratch();
            let result = oracle_result(&dir.0, &case.files);
            match case.expected {
                Some(expected) => assert_eq!(result, Ok(expected), "{} cpu={cpu}", case.name),
                None => {
                    assert!(
                        result.as_ref().is_err_and(|error| error
                            .contains("INCLUDE activity depends on unresolved symbols")),
                        "{} cpu={cpu}: {result:?}",
                        case.name
                    )
                }
            }
        }
    }
    let dir = scratch();
    let error = oracle_result(&dir.0, &narrow_placement_case().files).unwrap_err();
    assert!(error.contains(".place/.pack address $120040 exceeds max $FFFF"));
}

#[test]
#[ignore = "fresh actual-state acquisition proof; requires OPFORGE_TEMPLATE_IMAGE"]
fn native_actual_state_acquisition_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let image =
        fs::read(std::env::var_os("OPFORGE_TEMPLATE_IMAGE").expect("frozen native CLI image"))
            .unwrap();
    let flat_only = std::env::var("OPFORGE_ACTUAL_INCLUDE_LAYOUT").as_deref() == Ok("flat");
    let selected = std::env::var("OPFORGE_ACTUAL_INCLUDE_CASES").ok();
    let is_selected = |case: &super::native_source_cases::Case| {
        selected
            .as_ref()
            .is_none_or(|names| names.split(',').any(|item| item.trim() == case.name))
    };
    let (native_rejections, match_cases): (Vec<_>, Vec<_>) = POSITIVE_CPUS
        .iter()
        .flat_map(|&cpu| match_include_availability_cases(cpu))
        .filter(|(case, _)| is_selected(case))
        .partition(|(_, native_requires_trailing_operands)| *native_requires_trailing_operands);
    let cases = POSITIVE_CPUS
        .iter()
        .flat_map(|&cpu| {
            actual_state_cases(cpu)
                .into_iter()
                .filter(|(name, _, _)| !flat_only || !name.starts_with("actual-state-placement"))
                .map(
                    move |(name, files, expected)| super::native_source_cases::Case {
                        name: name.into(),
                        cpu: cpu.into(),
                        files,
                        expected: Some(expected),
                    },
                )
        })
        .chain((!flat_only).then(narrow_placement_case))
        .filter(is_selected)
        .chain(match_cases.into_iter().map(|(case, _)| case))
        .collect::<Vec<_>>();
    assert!(
        !cases.is_empty() || !native_rejections.is_empty(),
        "no actual-state acquisition cases selected"
    );
    let packages = crate::native_package_build::test_family_packages(&["mos6502", "motorola68000"]);
    let files = packages
        .iter()
        .map(|(name, bytes)| OpforgeNativeCliGuestFile {
            relative_path: name,
            bytes,
        })
        .collect::<Vec<_>>();
    if !cases.is_empty() {
        super::native_source_cases::run_source_language_batch_with_packages(
            &root, &image, &cases, 8, &files,
        );
    }
    if !native_rejections.is_empty() {
        let cases = native_rejections
            .into_iter()
            .map(|(case, _)| case)
            .collect::<Vec<_>>();
        verify_native_match_include_rejections(&root, &image, &cases, &files);
    }
}

fn verify_native_match_include_rejections(
    root: &Path,
    image: &[u8],
    cases: &[super::native_source_cases::Case],
    packages: &[OpforgeNativeCliGuestFile<'_>],
) {
    let guest_files = cases
        .iter()
        .map(|case| {
            assert_eq!(
                oracle_result(&scratch().0, &case.files).as_ref(),
                Ok(case.expected.as_ref().unwrap()),
                "{} cpu={}",
                case.name,
                case.cpu
            );
            case.files
                .iter()
                .map(|(path, source)| OpforgeNativeCliGuestFile {
                    relative_path: path,
                    bytes: source.as_bytes(),
                })
                .chain(packages.iter().copied())
                .collect::<Vec<_>>()
        })
        .collect::<Vec<_>>();
    let parity_cases = cases
        .iter()
        .zip(&guest_files)
        .map(|(case, files)| OpforgeNativeCliParityCase {
            name: &case.name,
            cpu_override: "68020",
            extra_assembly_defines: &[],
            source_override: Some(case.files[0].1.as_bytes()),
            command_template: Some("Work:entry.asm --bin Work:out.bin -P Work:cpu-support"),
            package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
            extra_guest_files: files,
            proof: OpforgeNativeCliProof::ExpectedFailureContaining(
                "binary source: unsupported or invalid input",
            ),
        })
        .collect::<Vec<_>>();
    let results = run_prebuilt_compact_cli_breadth_from_env(root, &parity_cases, image, 8)
        .expect("fresh Native match include rejections");
    assert_eq!(results.len(), cases.len());
    for (case, result) in cases.iter().zip(results) {
        let label = format!("{} cpu={}", case.name, case.cpu);
        assert!(result.error.is_none(), "{label}: {:?}", result.error);
        let run = result.run.expect("fresh guest result");
        assert!(run.protocol_completed, "{label}");
        assert_eq!(run.exit_code, Some(20), "{label}");
        let include_line = case.files[0]
            .1
            .lines()
            .position(|line| line.starts_with(".include "))
            .expect("match include location")
            + 1;
        let origin = format!("[file 00000001, line {include_line:08X}]");
        assert!(
            run.stdout.contains(&origin),
            "{label}: expected {origin} in {:?}",
            run.stdout
        );
        eprintln!("{label}: {}", run.stdout.trim());
    }
}

#[test]
#[ignore = "fresh placement disagreement proof; requires OPFORGE_TEMPLATE_IMAGE"]
fn native_absolute_origin_disagreement_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let image =
        fs::read(std::env::var_os("OPFORGE_TEMPLATE_IMAGE").expect("frozen native CLI image"))
            .unwrap();
    let guards = [
        ("absolute-origin-guard-disagreement", ".byte 9", "$<$22"),
        (
            "absolute-symbol-guard-disagreement",
            "start .byte 9",
            "$<start+2+((start&$20)>>5)",
        ),
    ];
    let mut cases = Vec::new();
    for &cpu in POSITIVE_CPUS {
        for (name, prefix, guard) in guards {
            let entry = format!(
                ".module app\n.cpu {cpu}\n.region rom,$20,$7f\n.section code\n{prefix}\n\
                 .while {guard}\n.include \"one.inc\"\n.endwhile\n\
                 .endsection\n.place code in rom\n.endmodule\n"
            );
            let files = vec![("entry.asm", entry), ("one.inc", ".byte $\n".into())];
            let dir = scratch();
            let error =
                oracle_result(&dir.0, &files).expect_err("Rust guard changed after placement");
            assert!(
                error.contains("loop iteration count changed"),
                "{name} cpu={cpu}: {error}"
            );
            cases.push(super::native_source_cases::Case {
                name: name.into(),
                cpu: cpu.into(),
                files,
                expected: None,
            });
        }
        let files = placed_alignment_tree(cpu, 0x41);
        let dir = scratch();
        let error =
            oracle_result(&dir.0, &files).expect_err("Rust padding changed after placement");
        assert!(
            error.contains("loop iteration count changed between passes (pass1: 1, pass2: 2)"),
            "placed alignment cpu={cpu}: {error}"
        );
        cases.push(super::native_source_cases::Case {
            name: "placed-alignment-guard-disagreement".into(),
            cpu: cpu.into(),
            files,
            expected: None,
        });
    }
    let files = vec![
        (
            "entry.asm",
            concat!(
                ".module app\n.cpu 6502\n.region rom,$100,$1ff\n.section code\n",
                "start .byte 9\n    lda start\n.byte 8\n",
                ".while $-start<4\n.include \"one.inc\"\n.endwhile\n",
                ".endsection\n.place code in rom\n.endmodule\n",
            )
            .into(),
        ),
        ("one.inc", ".byte $&$ff\n".into()),
    ];
    let dir = scratch();
    let error = oracle_result(&dir.0, &files).expect_err("Rust instruction width changed");
    assert!(
        error.contains("loop iteration count changed between passes (pass1: 1, pass2: 0)"),
        "{error}"
    );
    cases.push(super::native_source_cases::Case {
        name: "placed-instruction-width-guard-disagreement".into(),
        cpu: "6502".into(),
        files,
        expected: None,
    });
    super::native_source_cases::run_source_language_batch(&root, &image, &cases, 8);
}

#[test]
#[ignore = "fresh paged acquisition proof; requires OPFORGE_TEMPLATE_IMAGE"]
fn native_actual_state_paged_acquisition_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let image =
        fs::read(std::env::var_os("OPFORGE_TEMPLATE_IMAGE").expect("frozen native CLI image"))
            .unwrap();
    let cases = POSITIVE_CPUS.iter().map(|&cpu| {
        // The complete prepared prefix crosses a 32 KiB prepared-store page.
        let body = ".byte $aa\n".repeat(3000);
        let entry = format!(
            ".module app\n.cpu {cpu}\n.org 0\n{body}.while $<3002\n.include \"one.inc\"\n.endwhile\n.endmodule\n"
        );
        let mut expected = vec![0xaa; 3000];
        expected.extend([7; 3]);
        super::native_source_cases::Case {
            name: "actual-state-paged-prefix".into(),
            cpu: cpu.into(),
            files: vec![("entry.asm", entry), ("one.inc", ".byte 7\n".into())],
            expected: Some(expected),
        }
    }).collect::<Vec<_>>();
    super::native_source_cases::run_with_capture(&root, &image, &cases);
}

fn positive_cases(cpu: &str) -> Vec<PositiveCase> {
    vec![
        (
            "active-expanded-includes",
            tree(cpu),
            vec![10, 11, 12, 13, 14, 0, 15, 16, 16],
        ),
        (
            "nested-selected-loop-slot-growth",
            vec![
                ("entry.asm", format!(".module app\n.cpu {cpu}\n.for outer in {{1,2}}\n.include \"child.inc\"\n.endfor\n.endmodule\n")),
                ("child.inc", ".for inner in {3,4}\n.include \"grand.inc\"\n.endfor\n".into()),
                ("grand.inc", ".for last in {5,6}\n.include \"leaf.inc\"\n.endfor\n".into()),
                ("leaf.inc", ".byte outer*100+inner*10+last\n".into()),
            ],
            vec![135, 136, 145, 146, 235, 236, 245, 246],
        ),
        (
            "nested-repeated-empty-expansion-includes",
            edge_tree(cpu),
            vec![20, 22, 21, 22, 23],
        ),
        (
            "inactive-malformed-loop-include",
            malformed_inactive_loop_include_tree(cpu),
            vec![24],
        ),
        (
            "source-and-binary-actions",
            vec![
                ("entry.asm", format!(".module app\n.cpu {cpu}\n.if 1\n.include \"parts/part.inc\"\n.endif\n.endmodule\n")),
                ("parts/part.inc", "LOAD .macro file\n.incbin .file\n.endmacro\n.LOAD \"assets.bin\"\n.byte 27\n".into()),
                ("parts/assets.bin", "ab".into()),
                // Detect caller-relative binary acquisition as well.
                ("assets.bin", "cd".into()),
            ],
            vec![b'a', b'b', 27],
        ),
        (
            "template-loop-acquisition",
            vec![
                ("entry.asm", format!(".module app\n.cpu {cpu}\n.include \"templates/loops.inc\"\n.REPEAT 2,\"data.inc\"\n.REPEAT 0,\"missing.inc\"\n.SELECT \"data.inc\"\n.endmodule\n")),
                ("templates/loops.inc", "REPEAT .macro times,file\n.for .times\n.include .file\n.endfor\n.endmacro\nSELECT .segment file\n.for item in {0,1}\n.if item\n.include .file\n.else\n.byte 0\n.endif\n.endfor\n.endsegment\n".into()),
                ("templates/data.inc", ".byte 31\n".into()),
                ("data.inc", ".byte 99\n".into()),
            ],
            vec![31, 31, 0, 31],
        ),
        (
            "physical-loop-hidden-acquisition",
            vec![
                ("entry.asm", format!(".module app\n.cpu {cpu}\nLOAD .macro file\n.include .file\n.endmacro\n.for item in {{0,1,2}}\n.if item\n.LOAD \"leaf.inc\"\n.else\n.byte 0\n.endif\n.endfor\n.for 0\n.LOAD \"missing.inc\"\n.endfor\n.endmodule\n")),
                ("leaf.inc", ".byte item+34\n".into()),
            ],
            vec![0, 35, 36],
        ),
        (
            "scoped-loop-acquisition",
            vec![
                ("entry.asm", format!(".module app\n.cpu {cpu}\n.bfor index in {{1,2}}\n.include \"scoped.inc\"\n.endfor\n.bfor 0\n.include \"missing.inc\"\n.endfor\n.endmodule\n")),
                ("scoped.inc", "value=index+40\n.byte value\n".into()),
            ],
            vec![41, 42],
        ),
        (
            "ordinary-template-forward-count",
            vec![("entry.asm", format!(".module app\n.cpu {cpu}\nEMIT .macro value\n.byte .value\n.endmacro\n.for later\n.EMIT 43\n.endfor\nlater=2\n.endmodule\n"))],
            vec![43, 43],
        ),
        (
            "inactive-composed-block-reference",
            vec![
                ("entry.asm", format!(".module app\n.cpu {cpu}\n.use provider\nSCAN .macro suffix\n.for 1\n.if 0\n.byte provider.routine.saved@1.value\n.endif\n.include \"leaf.inc\"\n.endfor\n.endmacro\n.SCAN 1\n.endmodule\n")),
                ("provider.asm", format!(".module provider\n.cpu {cpu}\n.pub\nroutine .block\nInfo .struct\nvalue .byte ?\n.endstruct\nsaved1 .const Info {{value:66}}\n.byte 99\n.bend\n.endmodule\n")),
                ("leaf.inc", ".byte 60\n".into()),
            ],
            vec![60],
        ),
        (
            "scoped-while-acquisition",
            vec![
                ("entry.asm", format!(".module app\n.cpu {cpu}\nn .var 0\n.bwhile n<2\n.include \"while.inc\"\napp.n .set app.n+1\n.endwhile\n.bwhile 0\n.include \"missing.inc\"\n.endwhile\n.byte n\n.endmodule\n")),
                ("while.inc", "value .const n+44\n.byte value\n".into()),
            ],
            vec![44, 45, 2],
        ),
    ]
}

#[test]
fn native_active_includes_pc_bounded_while_rust_oracle() {
    // Rust-only coverage: native execution-stream traversal remains pending.
    for cpu in selected_names("OPFORGE_INCLUDE_CPUS", POSITIVE_CPUS) {
        let dir = scratch();
        assert_eq!(
            live_oracle(&dir.0, &pc_bounded_while_include_tree(cpu)),
            [24, 25, 25],
            "pc-bounded while include cpu={cpu}"
        );
    }
}

pub(super) fn oracle_result(dir: &Path, files: &[(&str, String)]) -> Result<Vec<u8>, String> {
    for (path, text) in files {
        let path = dir.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }
    oracle(dir, &files[0].1)
}

pub(super) fn live_oracle(dir: &Path, files: &[(&str, String)]) -> Vec<u8> {
    oracle_result(dir, files).expect("live active-include Rust oracle")
}

fn failure_trees() -> Vec<(&'static str, Vec<(&'static str, String)>)> {
    let entry = |body: &str| format!(".module app\n.cpu 68020\n{body}.endmodule\n");
    vec![
        (
            "active-missing-file",
            vec![(
                "entry.asm",
                entry(".if 1\n.include \"missing-active.inc\"\n.endif\n"),
            )],
        ),
        (
            "active-include-cycle",
            vec![
                (
                    "entry.asm",
                    entry(".if 1\n.include \"cycle.inc\"\n.endif\n"),
                ),
                ("cycle.inc", ".include \"cycle.inc\"\n".into()),
            ],
        ),
        (
            "forward-include-guard",
            vec![
                (
                    "entry.asm",
                    entry(".if later\n.include \"forward.inc\"\n.endif\nlater=1\n"),
                ),
                ("forward.inc", ".byte 7\n".into()),
            ],
        ),
        (
            "acquired-module-change",
            vec![
                (
                    "entry.asm",
                    entry(".if 1\n.include \"module.inc\"\n.endif\n"),
                ),
                ("module.inc", ".module other\n".into()),
            ],
        ),
        (
            "acquired-use-change",
            vec![
                ("entry.asm", entry(".if 1\n.include \"use.inc\"\n.endif\n")),
                ("use.inc", ".use absent\n".into()),
            ],
        ),
        (
            "expanded-module-change",
            vec![(
                "entry.asm",
                entry("CHANGE .macro\n.module other\n.endmacro\n.CHANGE\n"),
            )],
        ),
        (
            "expanded-use-change",
            vec![(
                "entry.asm",
                entry("CHANGE .macro\n.use absent\n.endmacro\n.CHANGE\n"),
            )],
        ),
    ]
}

#[test]
fn native_active_includes_failure_rust_oracles() {
    let cases = failure_trees();
    let available = cases.iter().map(|(name, _)| *name).collect::<Vec<_>>();
    let selected = selected_names("OPFORGE_INCLUDE_FAILURE_CASES", &available);
    let mut attempted = 0;
    for (name, files) in cases {
        if !selected.contains(&name) {
            continue;
        }
        attempted += 1;
        let dir = scratch();
        assert!(
            oracle_result(&dir.0, &files).is_err(),
            "Rust accepted {name}"
        );
    }
    assert!(
        attempted > 0,
        "no active-include failure cases were attempted"
    );
}

#[test]
fn native_active_includes_rust_oracles() {
    let selected_cases = selected_names("OPFORGE_INCLUDE_CASES", POSITIVE_CASE_NAMES);
    let selected_cpus = selected_names("OPFORGE_INCLUDE_CPUS", POSITIVE_CPUS);
    let mut attempted = 0;
    for cpu in selected_cpus {
        for (name, files, expected) in positive_cases(cpu) {
            if !selected_cases.contains(&name) {
                continue;
            }
            attempted += 1;
            let dir = scratch();
            assert_eq!(live_oracle(&dir.0, &files), expected, "{name} cpu={cpu}");
        }
    }
    assert!(
        attempted > 0,
        "no active-include positive cases were attempted"
    );
}

pub(super) fn run_binary_files(
    root: &Path,
    image: &[u8],
    name: &str,
    cpu: &str,
    files: &[(&str, String)],
    expected_bytes: &[u8],
) {
    let oracle_dir = scratch();
    let rust_oracle = live_oracle(&oracle_dir.0, files);
    assert_eq!(rust_oracle, expected_bytes, "{name} cpu={cpu}");
    let guest_files = files
        .iter()
        .map(|(path, text)| OpforgeNativeCliGuestFile {
            relative_path: path,
            bytes: text.as_bytes(),
        })
        .collect::<Vec<_>>();
    let case = OpforgeNativeCliParityCase {
        name,
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(files[0].1.as_bytes()),
        command_template: Some("Work:entry.asm --bin Work:out.bin"),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &guest_files,
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/out.bin",
            rust_oracle: &rust_oracle,
        },
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(root, &case, image)
        .expect("fresh active-include CLI completion");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required")
    };
    assert_eq!(runs.len(), 1);
    assert!(
        runs[0].protocol_completed,
        "{cpu}: missing fresh completion"
    );
    assert!(runs[0].success, "{cpu}: {}", runs[0].stdout);
    assert_eq!(runs[0].exit_code, Some(0));
    eprintln!(
        "ACTIVE_INCLUDE_CASE name={name} cpu={cpu} seconds={:?} image_bytes={}",
        runs[0].start_to_done_host_seconds,
        image.len()
    );
}

#[test]
#[ignore = "requires configured FS-UAE; active expanded source acquisition"]
fn native_active_includes_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_TEMPLATE_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let selected_cases = selected_names("OPFORGE_INCLUDE_CASES", POSITIVE_CASE_NAMES);
    let selected_cpus = selected_names("OPFORGE_INCLUDE_CPUS", POSITIVE_CPUS);
    let mut attempted = 0;
    let mut failures = Vec::new();
    for cpu in selected_cpus {
        for (name, files, expected_bytes) in positive_cases(cpu) {
            if !selected_cases.contains(&name) {
                continue;
            }
            attempted += 1;
            let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                run_binary_files(&root, &image, name, cpu, &files, &expected_bytes);
            }));
            if result.is_err() {
                failures.push(format!("{name} cpu={cpu}"));
            }
        }
    }
    assert!(
        attempted > 0,
        "no active-include native cases were attempted"
    );
    assert!(
        failures.is_empty(),
        "active include native proof failures: {failures:?}"
    );
}

pub(super) fn run_rejected_files(root: &Path, image: &[u8], name: &str, files: &[(&str, String)]) {
    let oracle_dir = scratch();
    assert!(
        oracle_result(&oracle_dir.0, files).is_err(),
        "Rust accepted {name}"
    );
    let guest_files = files
        .iter()
        .map(|(path, text)| OpforgeNativeCliGuestFile {
            relative_path: path,
            bytes: text.as_bytes(),
        })
        .collect::<Vec<_>>();
    let case = OpforgeNativeCliParityCase {
        name,
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(files[0].1.as_bytes()),
        command_template: Some("Work:entry.asm --bin Work:out.bin"),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &guest_files,
        proof: OpforgeNativeCliProof::ExpectedFailureWithDiagnostic,
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(root, &case, image)
        .expect("fresh active-include rejection completion");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required")
    };
    assert_eq!(runs.len(), 1);
    assert!(
        runs[0].protocol_completed,
        "{name}: missing fresh completion"
    );
    assert!(!runs[0].success, "{name}: native unexpectedly succeeded");
    assert_eq!(runs[0].exit_code, Some(20));
    eprintln!(
        "ACTIVE_INCLUDE_FAILURE name={name} seconds={:?}",
        runs[0].start_to_done_host_seconds
    );
}

#[test]
#[ignore = "requires configured FS-UAE; active source acquisition rejection"]
fn native_active_includes_failures_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_TEMPLATE_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let cases = failure_trees();
    let available = cases.iter().map(|(name, _)| *name).collect::<Vec<_>>();
    let selected = selected_names("OPFORGE_INCLUDE_FAILURE_CASES", &available);
    let mut attempted = 0;
    let mut failures = Vec::new();
    for (name, files) in cases {
        if !selected.contains(&name) {
            continue;
        }
        attempted += 1;
        let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            run_rejected_files(&root, &image, name, &files);
        }));
        if result.is_err() {
            failures.push(name);
        }
    }
    assert!(
        attempted > 0,
        "no active-include native failure cases were attempted"
    );
    assert!(
        failures.is_empty(),
        "active include rejection failures: {failures:?}"
    );
}
