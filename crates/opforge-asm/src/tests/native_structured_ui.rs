//! Native correctness cases for the same source used by the desktop UI demo.
use super::native_iterable_loops::{build_image, oracle, scratch};
use super::native_source_cases::{run_diagnostic_batch_with_export, Case};
use super::*;

const EDITOR: &str = include_str!("../../../../examples/structured_ui/editor.asm");
const TOOLBAR_CALL: &str = "        .Toolbar children=.Button \"Build\", \"buildProject\"\n";
const MISSING_TOOLBAR: &str = "EditorPane requires a Toolbar";

const IMMUTABLE_ASSIGNMENT: &str = "Cannot assign to an immutable structured macro local";

const INLINE_SPLICE: &str = r#".cpu 68000
.org 0
EMIT .macro List<Instruction> content
    .byte .len(.content),0
    .splice .content
.endmacro
    .EMIT move.l d0,d1
.end
"#;

const CALLER_SCOPE_SPLICE: &str = r#".cpu 68000
.org 0
EMIT .macro List<Instruction> content
VALUE .const 99
    .splice .content
.endmacro
CALLER .block
VALUE .const 7
    .EMIT content=.block
        .byte VALUE
    .bend
.bend
.end
"#;

const EMPTY_INLINE_SPLICE: &str = r#".cpu 68000
.org 0
EMIT .macro List<Instruction> content
    .byte 1
    .splice .content
    .byte 2
.endmacro
    .EMIT
.end
"#;

const EMPTY_BLOCK_SPLICE: &str = r#".cpu 68000
.org 0
EMIT .macro List<Instruction> content
    .byte 1
    .splice .content
    .byte 2
.endmacro
    .EMIT content=.block
    .bend
.end
"#;

const BLOCK_INSTRUCTION_SPLICE: &str = r#".cpu 68000
.org 0
EMIT .macro List<Instruction> content
    .byte .len(.content),0
    .splice .content
.endmacro
    .EMIT content=.block
        move.l d0,d1
    .bend
.end
"#;

const REPEATED_SPLICE: &str = r#".cpu 68000
.org 0
EMIT .macro List<Instruction> content
VALUE .const 99
    .splice .content
    .byte VALUE
    .splice .content
.endmacro
CALLER .block
VALUE .const 7
    .EMIT content=.block
        .byte VALUE,VALUE+1
    .bend
.bend
.end
"#;

const CALLER_LABEL_SPLICE: &str = r#".cpu 68000
.org 0
EMIT .macro List<Instruction> content
VALUE .const 99
    .byte VALUE
    .splice .content
    .byte VALUE
.endmacro
CALLER .block
VALUE .const 7
    .EMIT content=.block
captured_label:
        .byte VALUE
    .bend
    .word captured_label
.bend
.end
"#;

const FORWARDED_SPLICE: &str = r#".cpu 68000
.org 0
FORWARD .macro List<Instruction> content
VALUE .const 99
    .EMIT .content
.endmacro
EMIT .macro List<Instruction> content
VALUE .const 88
    .splice .content
.endmacro
CALLER .block
VALUE .const 7
    .FORWARD content=.block
        .byte VALUE
    .bend
    .byte VALUE
.bend
.end
"#;

const NESTED_BLOCK_SPLICE: &str = r#".cpu 68000
.org 0
OUTER .macro List<Instruction> content
VALUE .const 99
    .splice .content
.endmacro
CHILD .macro first, second, List<Instruction> content
VALUE .const 88
    .byte .first,.second
    .splice .content
    .byte VALUE
.endmacro
CALLER .block
VALUE .const 7
    .OUTER content=.block
        .CHILD 3,4,content=.block
            .byte VALUE
        .bend
    .bend
    .byte VALUE
.bend
.end
"#;

const UNSPLICED_NESTED_CALL: &str = r#".cpu 68000
.org 0
FAIL .macro
    .error "capture executed a nested macro"
.endmacro
IGNORE .macro List<Instruction> content
    .byte 9
.endmacro
    .IGNORE content=.block
        .FAIL
    .bend
.end
"#;

const ASSIGN_TO_LET: &str = r#".cpu 68000
.org 0
EMIT .macro List<Instruction> content
    .let saved = .content
    .assign saved = .content
.endmacro
    .EMIT .byte 1
.end
"#;

fn fixture(name: &str, source: impl Into<String>, expected: Option<Vec<u8>>) -> Case {
    Case {
        name: name.into(),
        cpu: "68000".into(),
        files: vec![("entry.asm", source.into())],
        expected,
    }
}

fn capture_fixtures() -> Vec<Case> {
    vec![
        fixture(
            "structured-bare-splice-rejection",
            ".cpu 68000\n.org 0\nEMIT .macro List<Instruction> content\n    .let saved = .content\n    .splice saved\n.endmacro\n    .EMIT .byte 7\n.end\n",
            None,
        ),
        fixture(
            "structured-empty-inline-splice",
            EMPTY_INLINE_SPLICE,
            Some(vec![1, 2]),
        ),
        fixture(
            "structured-empty-block-splice",
            EMPTY_BLOCK_SPLICE,
            Some(vec![1, 2]),
        ),
        fixture(
            "structured-inline-splice",
            INLINE_SPLICE,
            Some(vec![1, 0, 0x22, 0x00]),
        ),
        fixture(
            "structured-block-instruction-splice",
            BLOCK_INSTRUCTION_SPLICE,
            Some(vec![1, 0, 0x22, 0x00]),
        ),
        fixture(
            "structured-mixed-raw-assembly",
            r#".cpu 68000
.org 0
EMIT .macro List<Instruction> content
VALUE .const 99
    .byte .len(.content),0
    .for item in .content
        .splice .item
    .endfor
.endmacro
MARK .macro
    nop
.endmacro
CALLER .block
VALUE .const 7
    .EMIT content=.block
        moveq #VALUE,d0
        bra.s done
        .MARK
        .word VALUE
done:   rts
    .bend
    .word done
.bend
.end
"#,
            Some(vec![5, 0, 0x70, 7, 0x60, 4, 0x4e, 0x71, 0, 7, 0x4e, 0x75, 0, 10]),
        ),
        fixture(
            "structured-block-caller-scope",
            CALLER_SCOPE_SPLICE,
            Some(vec![7]),
        ),
        fixture(
            "structured-repeated-splice",
            REPEATED_SPLICE,
            Some(vec![7, 8, 99, 7, 8]),
        ),
        fixture(
            "structured-caller-label-splice",
            CALLER_LABEL_SPLICE,
            Some(vec![99, 7, 99, 0, 1]),
        ),
        fixture(
            "structured-forwarded-splice",
            FORWARDED_SPLICE,
            Some(vec![7, 7]),
        ),
        fixture(
            "structured-nested-block-splice",
            NESTED_BLOCK_SPLICE,
            Some(vec![3, 4, 7, 88, 7]),
        ),
        fixture(
            "structured-unspliced-nested-call",
            UNSPLICED_NESTED_CALL,
            Some(vec![9]),
        ),
    ]
}

fn generated_capture_fixtures() -> Vec<Case> {
    let source = |wrapper: &str, callee: &str, calls: &str| {
        format!(
            ".cpu 68000\n.org 0\nEMIT .macro List<Instruction> content\nVALUE .const 99\n{callee}.endmacro\nMAKE .macro value\nVALUE .const 33\n{wrapper}.endmacro\nCALLER .block\nVALUE .const 7\n{calls}    .byte VALUE\n.bend\n.end\n"
        )
    };
    vec![
        fixture(
            "structured-generated-block-caller-scope",
            source(
                "    .EMIT content=.block\n        .byte .value,VALUE\n    .bend\n    .byte VALUE\n",
                "    .byte .len(.content)\n    .splice .content\n    .byte VALUE\n",
                "    .MAKE 5\n",
            ),
            Some(vec![1, 5, 33, 99, 33, 7]),
        ),
        fixture(
            "structured-generated-block-raw-instructions",
            source(
                "    .EMIT content=.block\n        moveq #.value,d1\n        moveq #VALUE,d0\n    .bend\n",
                "    .byte .len(.content),0\n    .splice .content\n",
                "    .MAKE 5\n",
            ),
            Some(vec![2, 0, 0x72, 5, 0x70, 33, 7]),
        ),
        fixture(
            "structured-generated-block-empty",
            source(
                "    .EMIT content=.block\n    .bend\n    .byte VALUE\n",
                "    .byte .len(.content)\n    .splice .content\n    .byte VALUE\n",
                "    .MAKE 5\n",
            ),
            Some(vec![0, 99, 33, 7]),
        ),
        fixture(
            "structured-generated-block-lazy",
            source(
                "    .EMIT content=.block\n        .FAIL\n    .bend\n    .byte VALUE\n",
                "    .byte .len(.content)\n",
                "FAIL .macro\n    .error \"generated capture expanded eagerly\"\n.endmacro\n    .MAKE 5\n",
            ),
            Some(vec![1, 33, 7]),
        ),
        fixture(
            "structured-generated-block-repeated",
            source(
                "    .EMIT content=.block\n        .byte .value,VALUE\n    .bend\n    .byte VALUE\n",
                "    .splice .content\n    .byte VALUE\n    .splice .content\n",
                "    .MAKE 5\n    .MAKE 6\n",
            ),
            Some(vec![5, 33, 99, 5, 33, 33, 6, 33, 99, 6, 33, 33, 7]),
        ),
        fixture(
            "structured-generated-block-nested",
            ".cpu 68000\n.org 0\nLEAF .macro List<Instruction> content\nVALUE .const 88\n    .byte .len(.content)\n    .splice .content\n    .byte VALUE\n.endmacro\nEMIT .macro List<Instruction> content\nVALUE .const 99\n    .byte .len(.content)\n    .splice .content\n    .byte VALUE\n.endmacro\nMAKE .macro value\nVALUE .const 33\n    .EMIT content=.block\n        .LEAF content=.block\n            .byte .value,VALUE\n        .bend\n        .byte VALUE+1\n    .bend\n    .byte VALUE\n.endmacro\nCALLER .block\nVALUE .const 7\n    .MAKE 5\n    .byte VALUE\n.bend\n.end\n",
            Some(vec![2, 1, 5, 33, 88, 34, 99, 33, 7]),
        ),
    ]
}

fn local_fixtures() -> Vec<Case> {
    let source = |body: &str, calls: &str| {
        format!(
            ".cpu 68000\n.org 0\nEMIT .macro List<Instruction> content\n{body}.endmacro\n{calls}.end\n"
        )
    };
    vec![
        fixture("structured-assign-immutable", ASSIGN_TO_LET, None),
        fixture(
            "structured-assign-immutable-snapshot",
            source(
                "    .var current = .content\n    .let saved = .current\n    .assign saved = .content\n",
                "    .EMIT .byte 1\n",
            ),
            None,
        ),
        fixture(
            "structured-assign-immutable-inactive",
            source(
                "    .let saved = .content\n    .if 0\n        .assign saved = .content\n    .endif\n",
                "    .EMIT .byte 1\n",
            ),
            None,
        ),
        fixture(
            "structured-assign-immutable-inactive-local",
            source(
                "    .if 0\n        .let saved = .content\n        .assign saved = .content\n    .endif\n",
                "    .EMIT .byte 1\n",
            ),
            None,
        ),
        fixture(
            "structured-let-alias-chain",
            source(
                "    .let first = .content\n    .let saved = .first\n    .splice .saved\n",
                "    .EMIT .byte 7\n",
            ),
            Some(vec![7]),
        ),
        fixture(
            "structured-var-initializer",
            source(
                "    .var pending = .content\n    .splice .pending\n",
                "    .EMIT .byte 8\n",
            ),
            Some(vec![8]),
        ),
        fixture(
            "structured-var-declare-assign",
            source(
                "    .var pending\n    .assign pending = .content\n    .splice .pending\n",
                "    .EMIT .byte 9\n",
            ),
            Some(vec![9]),
        ),
        fixture(
            "structured-var-branch-assignment",
            source(
                "    .var pending\n    .var unset\n    .if 0\n        .assign pending = .unset\n    .else\n        .if 1\n            .assign pending = .content\n        .endif\n    .endif\n    .splice .pending\n",
                "    .EMIT .byte 10\n",
            ),
            Some(vec![10]),
        ),
        fixture(
            "structured-local-branch-shadow",
            source(
                "    .var pending = .content\n    .if 1\n        .let pending = .content\n        .splice .pending\n    .endif\n    .assign pending = .content\n    .splice .pending\n",
                "    .EMIT .byte 15\n",
            ),
            Some(vec![15, 15]),
        ),
        fixture(
            "structured-local-else-expiry",
            source(
                "    .var pending = .content\n    .if 0\n        .let pending = .content\n    .else\n        .assign pending = .content\n        .splice .pending\n    .endif\n    .assign pending = .content\n    .splice .pending\n",
                "    .EMIT .byte 16\n",
            ),
            Some(vec![16, 16]),
        ),
        fixture(
            "structured-let-snapshot",
            source(
                "    .var pending = .content\n    .let saved = .pending\n    .assign pending = .content\n    .splice .saved\n    .splice .pending\n",
                "    .EMIT .byte 11\n",
            ),
            Some(vec![11, 11]),
        ),
        fixture(
            "structured-local-invocation-scope",
            source(
                "    .let saved = .content\n    .var pending\n    .assign pending = .saved\n    .splice .pending\n",
                "    .EMIT .byte 12\n    .EMIT .byte 13\n",
            ),
            Some(vec![12, 13]),
        ),
        fixture(
            "structured-local-caller-scope",
            source(
                "VALUE .const 99\n    .var pending\n    .assign pending = .content\n    .let saved = .pending\n    .splice .saved\n    .byte VALUE\n",
                "CALLER .block\nVALUE .const 7\n    .EMIT content=.block\n        .byte VALUE\n    .bend\n.bend\n",
            ),
            Some(vec![7, 99]),
        ),
        fixture(
            "structured-local-scalar-var-coexistence",
            source(
                "pending .var 6\n    .var pending = .content\npending .set 7\n    .byte pending\n    .splice .pending\n",
                "    .EMIT .byte 14\n",
            ),
            Some(vec![7, 14]),
        ),
        fixture(
            "structured-local-forwarded-alias",
            ".cpu 68000\n.org 0\nFORWARD .macro List<Instruction> content\nVALUE .const 99\n    .let saved = .content\n    .CHILD .saved\n.endmacro\nCHILD .macro List<Instruction> content\nVALUE .const 88\n    .var pending = .content\n    .splice .pending\n.endmacro\nCALLER .block\nVALUE .const 7\n    .FORWARD content=.block\n        .byte VALUE\n    .bend\n.bend\n.end\n",
            Some(vec![7]),
        ),
    ]
}

// Keep this inspection slice independent of EditorPane's optional-value controls.
// Every positive native case still carries its own freshly assembled Rust oracle.
fn inspection_fixtures() -> Vec<Case> {
    let source = |body: &str, calls: &str| {
        format!(
            ".cpu 68000\n.org 0\nEMIT .macro List<Instruction> children\n{body}.endmacro\nButton .macro value\n    .byte .value\n.endmacro\nStatus .macro value\n    .byte .value\n.endmacro\nFAIL .macro\n    .error \"inspection eagerly consumed a child\"\n.endmacro\n{calls}.end\n"
        )
    };
    let replay = "    .byte .len(.children)\n    .for child in .children\n        .splice .child\n    .endfor\n";
    vec![
        fixture(
            "structured-inspection-empty-guard-rejection",
            source(
                "    .guard .len(.children)\n        .error \"children required\"\n    .endguard\n",
                "    .EMIT children=.block\n    .bend\n",
            ),
            None,
        ),
        fixture(
            "structured-inspection-original-mnemonic",
            source(
                "    .byte .len(.children)\n    .for child in .children\n        .match .child.mnemonic\n        .case \"Button\"\n            .byte 1\n        .case \"button\"\n            .byte 2\n        .case \"bUtToN\"\n            .byte 3\n        .case \"move.l\"\n            .byte 4\n        .case \"MOVE.L\"\n            .byte 5\n        .endmatch\n    .endfor\n",
                "    .EMIT children=.block\n\n        ; comments and empty lines are not children\n        .Button 7 ; trailing comment\n        .button 8\n\n        .bUtToN 9\n        move.l d0,d1\n        MOVE.L d1,d2\n        ; all statements remain unconsumed templates\n    .bend\n",
            ),
            Some(vec![5, 1, 2, 3, 4, 5]),
        ),
        fixture(
            "structured-inspection-nested-loop-local-scope",
            source(
                "    .var selected\n    .for outer in .children\n        .for inner in .children\n            .let saved = .inner\n            .splice .saved\n            .assign selected = .inner\n        .endfor\n        .splice .outer\n    .endfor\n    .splice .selected\n",
                "    .EMIT children=.block\n        .Button 7\n        .Status 8\n    .bend\n",
            ),
            Some(vec![7, 8, 7, 7, 8, 8, 8]),
        ),
        fixture(
            "structured-inspection-empty-inline",
            source(replay, "    .EMIT\n"),
            Some(vec![0]),
        ),
        fixture(
            "structured-inspection-empty-block",
            source(replay, "    .EMIT children=.block\n    .bend\n"),
            Some(vec![0]),
        ),
        fixture(
            "structured-inspection-inline",
            source(replay, "    .EMIT children=.Button 7\n"),
            Some(vec![1, 7]),
        ),
        fixture(
            "structured-inspection-positive-guard",
            source(
                "    .guard .len(.children) > 0\n        .error \"children required\"\n    .endguard\n    .byte .len(.children)\n    .for child in .children\n        .splice .child\n    .endfor\n",
                "    .EMIT children=.block\n        .Button 7\n        .Status 8\n        .Button 9\n    .bend\n",
            ),
            Some(vec![3, 7, 8, 9]),
        ),
        fixture(
            "structured-inspection-match-lazy-ordered",
            source(
                "    .byte .len(.children)\n    .for child in .children\n        .match .child.mnemonic\n        .case \"Button\"\n            .byte 1\n            .splice .child\n        .case \"Status\"\n            .byte 2\n            .splice .child\n        .endmatch\n    .endfor\n",
                "    .EMIT children=.block\n        .Status 8\n        .FAIL\n        .Button 7\n        .Status 9\n    .bend\n",
            ),
            Some(vec![4, 2, 8, 1, 7, 2, 9]),
        ),
        fixture(
            "structured-inspection-local-selection-caller-scope",
            source(
                "VALUE .const 99\n    .var selected\n    .for child in .children\n        .match .child.mnemonic\n        .case \"Button\"\n            .assign selected = .child\n        .endmatch\n    .endfor\n    .let saved = .selected\n    .splice .saved\n    .splice .selected\n    .byte VALUE\n",
                "CALLER .block\nVALUE .const 7\n    .EMIT children=.block\n        .FAIL\n        .Button VALUE+1\n        .Button VALUE\n    .bend\n.bend\n",
            ),
            Some(vec![7, 7, 99]),
        ),
        fixture(
            "structured-inspection-nested-toolbar-replay",
            source(
                replay,
                "Toolbar .macro List<Instruction> children\nVALUE .const 88\n    .byte 240,.len(.children)\n    .for child in .children\n        .splice .child\n    .endfor\n    .byte 241\n.endmacro\nCALLER .block\nVALUE .const 7\n    .EMIT children=.block\n        .Toolbar children=.block\n            .Button VALUE\n            .Status VALUE+1\n        .bend\n        .Toolbar children=.Button VALUE+2\n        .Status VALUE+3\n    .bend\n.bend\n",
            ),
            Some(vec![3, 240, 2, 7, 8, 241, 240, 1, 9, 241, 10]),
        ),
    ]
}

fn text_inspection_fixtures() -> Vec<Case> {
    let source = |calls: &str| {
        format!(
            ".cpu 68000\n.org 0\nEMIT .macro List<Instruction> children\n    .for child in .children\n        .byte .child.text,0\n    .endfor\n.endmacro\n{calls}.end\n"
        )
    };
    let terminated = |text: &str| {
        let mut bytes = text.as_bytes().to_vec();
        bytes.push(0);
        Some(bytes)
    };
    vec![
        fixture(
            "structured-text-inline",
            source("    .EMIT move.l d0,d1 ; trailing comment\n"),
            terminated("move.l d0,d1"),
        ),
        fixture(
            "structured-text-block-spacing",
            source("    .EMIT children=.block\n\n        ; comment-only rows are skipped\n\t  move.l  d0, d1  \t ; trailing comment\n    .bend\n"),
            terminated("move.l  d0, d1"),
        ),
        fixture(
            "structured-text-quoted-semicolon",
            source("    .EMIT children=.block\n        .MISSING \"a; b\", \"say \\\"hi\\\"\" ; trailing comment\n    .bend\n"),
            terminated(".MISSING \"a; b\", \"say \\\"hi\\\"\""),
        ),
        fixture(
            "structured-text-nested-first-row",
            source("NEST .macro List<Instruction> children\n    .error \"inspection expanded the nested call\"\n.endmacro\n    .EMIT children=.block\n        .NEST children=.block ; only this row is inspected\n            .byte 7\n        .bend\n    .bend\n"),
            terminated(".NEST children=.block"),
        ),
        fixture(
            "structured-text-generated-substitution",
            source("MAKE .macro value\n    .EMIT children=.block\n        .MISSING .value, \"a; b\" ; generated comment\n    .bend\n.endmacro\n    .MAKE 7\n"),
            terminated(".MISSING 7, \"a; b\""),
        ),
        fixture(
            "structured-text-match",
            r#".cpu 68000
.org 0
EMIT .macro List<Instruction> children
    .for child in .children
        .match .child.text
        .case "move.l  d0, d1"
            .byte .child.mnemonic,0,.child.text,0
        .endmatch
    .endfor
.endmacro
    .EMIT children=.block
        move.l d0,d1
        move.l  d0, d1
    .bend
.end
"#,
            terminated("move.l\0move.l  d0, d1"),
        ),
        fixture(
            "structured-text-layout-selected",
            ".cpu 68000\n.org 0\nEMIT .macro List<Instruction> children\n    .var selected\n    .if LATER\n        .assign selected = .children\n    .endif\n    .for child in .selected\n        .let saved = .child\n        .byte .saved.text,0\n    .endfor\n.endmacro\n    .EMIT children=.block\n        .MISSING 1 ; lazy first node\n        .MISSING 2\n    .bend\nLATER .const 1\n.end\n",
            terminated(".MISSING 1\0.MISSING 2"),
        ),
    ]
}

fn layout_text_fixtures() -> Vec<Case> {
    let source = |flag: u8, after_selection: &str| {
        format!(
            r#".cpu 68000
.org 0
EMIT .macro enabled, List<Instruction> children
    .var selected
    .for child in .children
        .match .child.mnemonic
        .case "Short"
            .if .enabled
                .assign selected = .child
            .endif
        .case "Long"
            .if !.enabled
                .assign selected = .child
            .endif
        .endmatch
    .endfor
{after_selection}.endmacro
    .EMIT LATER, children=.block
        .Short 1 ; only captured spelling is read
        .Long "long; text", 2
    .bend
LATER .const {flag}
.end
"#
        )
    };
    let terminated = |text: &str| {
        let mut bytes = text.as_bytes().to_vec();
        bytes.push(0);
        Some(bytes)
    };
    vec![
        fixture(
            "structured-layout-text-forward-true",
            source(1, "    .byte .selected.text,0\n"),
            terminated(".Short 1"),
        ),
        fixture(
            "structured-layout-text-forward-false",
            source(0, "    .byte .selected.text,0\n"),
            terminated(".Long \"long; text\", 2"),
        ),
        fixture(
            "structured-layout-text-alias-snapshot",
            source(
                1,
                "    .let saved = .selected\n    .for child in .children\n        .assign selected = .child\n    .endfor\n    .byte .saved.text,0,.selected.text,0\n",
            ),
            terminated(".Short 1\0.Long \"long; text\", 2"),
        ),
        fixture(
            "structured-layout-text-directive",
            source(0, "    .text .selected.text\n    .byte 0\n"),
            terminated(".Long \"long; text\", 2"),
        ),
        fixture(
            "structured-layout-text-match",
            source(
                0,
                r#"    .match .selected.text
    .case ".Short 1"
        .byte 1
    .case ".Long \"long; text\", 2"
        .byte 2
    .endmatch
"#,
            ),
            Some(vec![2]),
        ),
        fixture(
            "structured-layout-text-unset",
            ".cpu 68000\n.org 0\nEMIT .macro List<Instruction> children\n    .var selected\n    .for child in .children\n        .if LATER\n            .assign selected = .child\n        .endif\n    .endfor\n    .byte .selected.text,0\n.endmacro\n    .EMIT children=.Short 1\nLATER .const 0\n.end\n",
            None,
        ),
    ]
}

fn long_layout_text_fixtures() -> Vec<Case> {
    let source = |flag: u8, text: &str, declarations: &str, body: &str| {
        format!(
            r#".module main
.cpu 68000
.org 0
{declarations}EMIT .macro enabled, List<Instruction> children
    .var selected
    .for child in .children
        .match .child.mnemonic
        .case "Long"
            .if .enabled
                .assign selected = .child
            .endif
        .case "Short"
            .if !.enabled
                .assign selected = .child
            .endif
        .endmatch
    .endfor
{body}.endmacro
    .EMIT LATER, children=.block
        {text}  ; the captured comment is excluded
        .Short 2
    .bend
LATER .const {flag}
.endmodule
.end
"#
        )
    };
    let text_at_length = |length: usize| {
        let mut text = r#".Long  "a; b", "say \"hi\"", "#.to_string();
        // Long authored operands pack into small name tokens on Amiga.
        let spelling = "CapturedOperand_".repeat(15);
        while length - text.len() > spelling.len() {
            text.push_str(&spelling[..224]);
            text.push_str(", ");
        }
        text.push_str(&spelling[..length - text.len()]);
        text
    };
    let terminated = |text: &str| {
        let mut bytes = text.as_bytes().to_vec();
        bytes.push(0);
        Some(bytes)
    };
    let mut cases = Vec::new();
    for length in [244, 245, 248, 249, 488, 600, 1000, 4000] {
        let text = text_at_length(length);
        assert_eq!(text.len(), length);
        cases.push(fixture(
            &format!("structured-layout-text-length-{length}"),
            source(1, &text, "", "    .byte .selected.text,0\n"),
            terminated(&text),
        ));
    }
    let text = text_at_length(600);
    cases.push(fixture(
        "structured-layout-text-long-forward-false",
        source(0, &text, "", "    .byte .selected.text,0\n"),
        terminated(".Short 2"),
    ));
    cases.push(fixture(
        "structured-layout-text-long-alias",
        source(
            1,
            &text,
            "",
            "    .let saved = .selected\n    .for child in .children\n        .assign selected = .child\n    .endfor\n    .text .saved.text\n    .byte 0,.selected.text,0\n",
        ),
        terminated(&format!("{text}\0.Short 2")),
    ));
    let prefix = text_at_length(1500);
    let text = format!("{prefix}|tail");
    cases.push(fixture(
        "structured-layout-text-long-string-list",
        source(1, &text, "", "    .text .split(.selected.text, \"|\")[0]\n"),
        Some(prefix.into_bytes()),
    ));
    cases.push(fixture(
        "structured-layout-text-long-list",
        source(
            1,
            &text,
            "",
            "spelling .var .selected.text\nsizes .var { .len(spelling), 17 }\n    .word sizes[0],sizes[1],.len(sizes)\n",
        ),
        Some(vec![0x05, 0xe1, 0, 17, 0, 2]),
    ));
    cases.push(fixture(
        "structured-layout-text-long-struct",
        source(
            1,
            &text,
            "Measure .struct\nsize .word ?\ntag .byte ?\n.endstruct\n",
            "spelling .var .selected.text\nmetric .var main.Measure{size:.len(spelling),tag:7}\n    .word metric.size\n    .byte metric.tag\n",
        ),
        Some(vec![0x05, 0xe1, 7]),
    ));
    cases
}

fn optional_binding_fixtures() -> Vec<Case> {
    let source = |body: &str, calls: &str| {
        format!(".cpu 68000\n.org 0\nEMIT .macro List<Instruction> content\n{body}.endmacro\n{calls}.end\n")
    };
    vec![
        fixture("structured-iflet-present-empty", source(
            "    .iflet saved = .content\n        .byte 1\n        .splice .saved\n    .else\n        .byte 2\n    .endif\n",
            "    .EMIT\n    .EMIT .byte 7\n"), Some(vec![1, 1, 7])),
        fixture("structured-iflet-absent", source(
            "    .var absent\n    .iflet saved = .absent\n        .error \"absent branch executed\"\n    .else\n        .byte 2\n    .endif\n",
            "    .EMIT\n"), Some(vec![2])),
        fixture("structured-iflet-branch-expiry", source(
            "    .var saved = .content\n    .iflet saved = .content\n        .splice .saved\n    .else\n        .assign saved = .content\n    .endif\n    .assign saved = .content\n    .splice .saved\n",
            "    .EMIT .byte 7\n"), Some(vec![7, 7])),
        fixture("structured-iflet-else-expiry", source(
            "    .var absent\n    .var saved = .content\n    .iflet saved = .absent\n        .error \"absent branch executed\"\n    .else\n        .assign saved = .content\n        .splice .saved\n    .endif\n",
            "    .EMIT .byte 8\n"), Some(vec![8])),
        fixture("structured-assign-immutable-iflet", source(
            "    .iflet saved = .content\n        .assign saved = .content\n    .endif\n",
            "    .EMIT .byte 1\n"), None),
        fixture("structured-guardlet-after-endguard", source(
            "    .guardlet saved = .content\n        .error \"content required\"\n    .endguard\n    .splice .saved\n    .byte 3\n",
            "    .EMIT\n    .EMIT .byte 9\n"), Some(vec![3, 9, 3])),
        fixture("structured-guardlet-rejection", source(
            "    .var absent\n    .guardlet saved = .absent\n        .error \"optional binding required\"\n    .endguard\n    .splice .saved\n",
            "    .EMIT\n"), None),
        fixture("structured-assign-immutable-guardlet", source(
            "    .guardlet saved = .content\n        .error \"content required\"\n    .endguard\n    .assign saved = .content\n",
            "    .EMIT .byte 1\n"), None),
        fixture("structured-guardlet-pending-scope", source(
            "    .var absent\n    .var outer = .content\n    .if 1\n        .guardlet outer = .absent\n            .splice .outer\n        .endguard\n        .iflet saved = .outer\n            .error \"absent guard binding was present\"\n        .else\n            .byte 3\n        .endif\n    .endif\n    .splice .outer\n",
            "    .EMIT .byte 7\n"), Some(vec![7, 3, 7])),
        fixture("structured-guardlet-wrong-close", source(
            "    .guardlet saved = .content\n        .byte 9\n    .endif\n",
            "    .EMIT .byte 7\n"), None),
        fixture("structured-deferred-error-inactive", source(
            "    .if later\n        .error \"deferred error branch executed\"\n    .endif\n    .byte 7\n",
            "    .EMIT\nlater .const 0\n"), Some(vec![7])),
        fixture("structured-iflet-nested-scope", source(
            "    .var absent\n    .iflet saved = .content\n        .iflet saved = .absent\n            .error \"absent nested branch executed\"\n        .else\n            .splice .saved\n        .endif\n        .splice .saved\n    .endif\n",
            "    .EMIT .byte 6\n"), Some(vec![6, 6])),
    ]
}

fn isset_guard_fixtures() -> Vec<Case> {
    let source = |body: &str, calls: &str| {
        format!(".cpu 68000\n.org 0\nEMIT .macro List<Instruction> content\n{body}.endmacro\n{calls}.end\n")
    };
    let empty_body = "    .var toolbar = .content\n    .guard .isset(toolbar)\n        .error \"empty local must be present\"\n    .endguard\n    .guard .isset(.content)\n        .error \"empty formal must be present\"\n    .endguard\n    .guard .isset(content)\n        .error \"empty named formal must be present\"\n    .endguard\n    .byte 1\n    .splice .toolbar\n";
    vec![
        fixture(
            "structured-isset-guard-set",
            source(
                "    .var toolbar\n    .assign toolbar = .content\n    .guard .isset(toolbar)\n        .error \"assigned toolbar required\"\n    .endguard\n    .splice .toolbar\n",
                "    .EMIT .byte 7\n",
            ),
            Some(vec![7]),
        ),
        fixture(
            "structured-isset-guard-unset",
            source(
                "    .var toolbar\n    .guard .isset(toolbar)\n        .error \"isset guard requires toolbar\"\n    .endguard\n    .byte 9\n",
                "    .EMIT .byte 7\n",
            ),
            None,
        ),
        fixture(
            "structured-isset-guard-empty-inline",
            source(empty_body, "    .EMIT\n"),
            Some(vec![1]),
        ),
        fixture(
            "structured-isset-guard-empty-block",
            source(empty_body, "    .EMIT content=.block\n    .bend\n"),
            Some(vec![1]),
        ),
        fixture(
            "structured-isset-guard-dotted-local",
            source(
                "    .var toolbar = .content\n    .guard .isset(.toolbar)\n        .error \"dotted toolbar required\"\n    .endguard\n    .splice .toolbar\n",
                "    .EMIT .byte 8\n",
            ),
            Some(vec![8]),
        ),
    ]
}

fn deferred_binding_fixtures() -> Vec<Case> {
    let source = |calls: &str| {
        format!(
            ".cpu 68000\n.org 0\nEMIT .macro enabled, List<Instruction> content\nVALUE .const 99\n    .var selected\n    .if .enabled\n        .assign selected = .content\n    .endif\n    .guardlet saved = .selected\n        .error \"forward flag requires a capture\"\n    .endguard\n    .splice .saved\n    .byte VALUE\n.endmacro\n{calls}.end\n"
        )
    };
    let candidate_source = |calls: &str| {
        format!(
            ".cpu 68000\n.org 0\nNode .macro value\n    .byte .value\n.endmacro\nEMIT .macro enabled, List<Instruction> content\nVALUE .const 99\n    .var selected = .content\n    .for child in .content\n        .if .enabled\n            .assign selected = .child\n        .else\n            .assign selected = .content\n        .endif\n    .endfor\n    .guardlet saved = .selected\n        .error \"forward flag requires a capture\"\n    .endguard\n    .splice .saved\n    .byte VALUE\n.endmacro\n{calls}.end\n"
        )
    };
    vec![
        fixture(
            "structured-deferred-assign-guardlet-set",
            source(
                "CALLER .block\nVALUE .const 7\n    .EMIT enabled=LATER, content=.byte VALUE\n.bend\nLATER .const 1\n",
            ),
            Some(vec![7, 99]),
        ),
        fixture(
            "structured-deferred-assign-guardlet-unset",
            source(
                "CALLER .block\nVALUE .const 7\n    .EMIT enabled=LATER, content=.byte VALUE\n.bend\nLATER .const 0\n",
            ),
            None,
        ),
        fixture(
            "structured-deferred-assign-guardlet-repeated",
            source(
                "FIRST .block\nVALUE .const 7\n    .EMIT enabled=LATER, content=.byte VALUE\n.bend\nSECOND .block\nVALUE .const 8\n    .EMIT enabled=LATER, content=.byte VALUE\n.bend\nLATER .const 1\n",
            ),
            Some(vec![7, 99, 8, 99]),
        ),
        fixture(
            "structured-deferred-assign-guardlet-fresh-local",
            source(
                "CALLER .block\nVALUE .const 7\n    .EMIT enabled=SET_LATER, content=.byte VALUE\n    .EMIT enabled=UNSET_LATER, content=.byte VALUE\n.bend\nSET_LATER .const 1\nUNSET_LATER .const 0\n",
            ),
            None,
        ),
        fixture(
            "structured-deferred-assign-guardlet-candidates",
            candidate_source(
                "FIRST .block\nVALUE .const 7\n    .EMIT enabled=CHOOSE_LIST, content=.block\n        .Node VALUE\n        .Node VALUE+1\n    .bend\n.bend\nSECOND .block\nVALUE .const 17\n    .EMIT enabled=CHOOSE_NODE, content=.block\n        .Node VALUE\n        .Node VALUE+1\n    .bend\n.bend\nCHOOSE_LIST .const 0\nCHOOSE_NODE .const 1\n",
            ),
            Some(vec![7, 8, 99, 18, 99]),
        ),
        fixture(
            "structured-deferred-assign-guardlet-label-selector",
            candidate_source(
                "CALLER .block\nVALUE .const 7\n    .EMIT enabled=FLAG_END-FLAG_BEGIN, content=.block\n        .Node VALUE\n        .Node VALUE+1\n    .bend\n.bend\nFLAG_BEGIN .byte 0\nFLAG_END\n",
            ),
            Some(vec![8, 99, 0]),
        ),
        fixture(
            "structured-deferred-assign-unset-source",
            ".cpu 68000\n.org 0\nEMIT .macro List<Instruction> content\n    .var selected\n    .var missing\n    .if LATER\n        .assign selected = .missing\n    .endif\n    .byte 1\n.endmacro\n    .EMIT .byte 7\nLATER .const 1\n.end\n",
            None,
        ),
        fixture(
            "structured-deferred-presence-iflet",
            source(
                "CALLER .block\nVALUE .const 7\n    .EMIT enabled=LATER, content=.byte VALUE\n.bend\nLATER .const 1\n",
            )
            .replace(
                "    .guardlet saved = .selected\n",
                "    .guard .isset(selected)\n",
            )
            .replace(
                "    .splice .saved\n",
                "    .iflet saved = .selected\n        .splice .saved\n    .else\n        .error \"forward-selected capture required\"\n    .endif\n",
            ),
            Some(vec![7, 99]),
        ),
    ]
}

fn layout_inspection_fixtures() -> Vec<Case> {
    let source = |calls: &str| {
        format!(
            r#".cpu 68000
.org 0
Node .macro value
    .byte .value
.endmacro
Status .macro value
    .byte .value
.endmacro
FAIL .macro
    .error "unselected child was expanded"
.endmacro
EMIT .macro enabled, List<Instruction> content
VALUE .const 99
    .var selected
    .if .enabled
        .assign selected = .content
    .endif
    .guardlet saved = .selected
        .error "layout inspection requires a capture"
    .endguard
    .byte .len(.selected), .len(.saved)
    .for child in .saved
        .match .child.mnemonic
        .case "Node"
            .byte 1
            .splice .child
        .case "Status"
            .byte 2
            .splice .child
        .endmatch
    .endfor
    .byte VALUE
.endmacro
{calls}.end
"#
        )
    };
    vec![
        fixture(
            "structured-layout-inspection-length-only",
            ".cpu 68000
.org 0
EMIT .macro List<Instruction> content
    .var selected
    .if LATER
        .assign selected = .content
    .endif
    .byte .len(.selected)
.endmacro
    .EMIT content=.block
        .byte 7
        .byte 8
    .bend
LATER .const 1
.end
",
            Some(vec![2]),
        ),
        fixture(
            "structured-layout-inspection-loop-only",
            ".cpu 68000
.org 0
EMIT .macro List<Instruction> content
    .var selected
    .if LATER
        .assign selected = .content
    .endif
    .for child in .selected
        .splice .child
    .endfor
.endmacro
    .EMIT content=.block
        .byte 7
        .byte 8
    .bend
LATER .const 1
.end
",
            Some(vec![7, 8]),
        ),
        fixture(
            "structured-layout-inspection-list",
            source(
                "CALLER .block
VALUE .const 7
    .EMIT enabled=LATER, content=.block
        .Node VALUE
        .Status VALUE+1
    .bend
.bend
LATER .const 1
",
            ),
            Some(vec![2, 2, 1, 7, 2, 8, 99]),
        ),
        fixture(
            "structured-layout-inspection-empty",
            source(
                "    .EMIT enabled=LATER, content=.block
    .bend
LATER .const 1
",
            ),
            Some(vec![0, 0, 99]),
        ),
        fixture(
            "structured-layout-inspection-unset",
            source(
                "    .EMIT enabled=LATER, content=.Node 7
LATER .const 0
",
            ),
            None,
        ),
        fixture(
            "structured-layout-inspection-lazy",
            source(
                "CALLER .block
VALUE .const 17
    .EMIT enabled=LATER, content=.block
        .Status VALUE+1
        .FAIL
        .Node VALUE
    .bend
.bend
LATER .const 1
",
            ),
            Some(vec![3, 3, 2, 18, 1, 17, 99]),
        ),
        fixture(
            "structured-layout-inspection-repeated",
            source(
                "FIRST .block
VALUE .const 7
    .EMIT enabled=LATER, content=.block
        .Node VALUE
        .Status VALUE+1
    .bend
.bend
SECOND .block
VALUE .const 17
    .EMIT enabled=LATER, content=.Node VALUE
.bend
    .EMIT enabled=LATER, content=.block
    .bend
LATER .const 1
",
            ),
            Some(vec![2, 2, 1, 7, 2, 8, 99, 1, 1, 1, 17, 99, 0, 0, 99]),
        ),
    ]
}

fn fixtures(dir: &Path) -> Vec<Case> {
    let expected = oracle(dir, EDITOR).expect("desktop EditorPane oracle");
    let missing_toolbar = EDITOR.replacen(TOOLBAR_CALL, "", 1);
    assert_ne!(
        missing_toolbar, EDITOR,
        "EditorPane fixture must invoke Toolbar"
    );
    let mut cases = vec![
        fixture(
            "structured-ui-native-control",
            ".cpu 68000\n.org 0\n.byte $7b\n.end\n",
            Some(vec![0x7b]),
        ),
        fixture("structured-ui-editor", EDITOR, Some(expected)),
        fixture("structured-ui-missing-toolbar", missing_toolbar, None),
    ];
    cases.extend(capture_fixtures());
    cases.extend(generated_capture_fixtures());
    cases.extend(local_fixtures());
    cases.extend(inspection_fixtures());
    cases.extend(text_inspection_fixtures());
    cases.extend(layout_text_fixtures());
    cases.extend(long_layout_text_fixtures());
    cases.extend(optional_binding_fixtures());
    cases.extend(isset_guard_fixtures());
    cases.extend(deferred_binding_fixtures());
    cases.extend(layout_inspection_fixtures());
    cases
}

fn line_containing(source: &str, text: &str) -> u32 {
    source
        .lines()
        .position(|line| line.contains(text))
        .map(|index| index as u32 + 1)
        .expect("diagnostic line in case source")
}

#[test]
fn native_structured_ui_rust_oracles() {
    let dir = scratch();
    for case in fixtures(&dir.0) {
        let actual = oracle(&dir.0, &case.files[0].1);
        match case.expected {
            Some(expected) => assert_eq!(actual.unwrap(), expected, "{}", case.name),
            None => assert!(actual.is_err(), "Rust accepted {}", case.name),
        }
    }
}

#[test]
fn native_structured_inspection_rust_oracles() {
    let dir = scratch();
    for case in inspection_fixtures() {
        let actual = oracle(&dir.0, &case.files[0].1);
        match case.expected {
            Some(expected) => assert_eq!(
                actual.unwrap_or_else(|error| panic!("{}: {error:?}", case.name)),
                expected,
                "{}",
                case.name
            ),
            None => assert!(actual.is_err(), "Rust accepted {}", case.name),
        }
    }
}

fn run_native_cases(cases: &[Case]) {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_MACRO_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let diagnostics = cases
        .iter()
        .map(|case| {
            let source = &case.files[0].1;
            match case.name.as_str() {
                "structured-bare-splice-rejection" => Some((
                    line_containing(source, ".splice saved"),
                    "Expected .splice .name",
                )),
                "structured-inspection-empty-guard-rejection" => Some((
                    line_containing(source, "children required"),
                    "children required",
                )),
                "structured-isset-guard-unset" => Some((
                    line_containing(source, "isset guard requires toolbar"),
                    "isset guard requires toolbar",
                )),
                "structured-layout-inspection-unset" => Some((
                    line_containing(source, "layout inspection requires a capture"),
                    "layout inspection requires a capture",
                )),
                "structured-layout-text-unset" => Some((
                    line_containing(source, ".byte .selected.text"),
                    "Structured macro local is unset",
                )),
                "structured-deferred-assign-unset-source" => Some((
                    line_containing(source, ".assign selected = .missing"),
                    "Structured macro local is unset",
                )),
                "structured-deferred-assign-guardlet-unset"
                | "structured-deferred-assign-guardlet-fresh-local" => Some((
                    line_containing(source, "forward flag requires a capture"),
                    "forward flag requires a capture",
                )),
                "structured-guardlet-rejection" => Some((
                    line_containing(source, "optional binding required"),
                    "optional binding required",
                )),
                "structured-guardlet-wrong-close" => Some((
                    line_containing(source, ".endif"),
                    "Missing .endguard for .guardlet",
                )),
                "structured-ui-missing-toolbar" => {
                    Some((line_containing(source, MISSING_TOOLBAR), MISSING_TOOLBAR))
                }
                name if name.starts_with("structured-assign-immutable") => Some((
                    line_containing(source, ".assign saved"),
                    IMMUTABLE_ASSIGNMENT,
                )),
                _ => None,
            }
        })
        .collect::<Vec<_>>();
    let packages = crate::native_package_build::test_family_packages(&["motorola68000"]);
    let files = packages
        .iter()
        .map(|(name, bytes)| OpforgeNativeCliGuestFile {
            relative_path: name,
            bytes,
        })
        .collect::<Vec<_>>();
    let export = std::env::var_os("OPFORGE_EDITOR_GUEST_BINARY").map(PathBuf::from);
    let export = export
        .as_deref()
        .filter(|_| cases.iter().any(|case| case.name == "structured-ui-editor"));
    run_diagnostic_batch_with_export(
        &root,
        &image,
        cases,
        cases.len().min(64),
        &files,
        &diagnostics,
        export.map(|path| ("structured-ui-editor", path)),
    );
}

#[test]
#[ignore = "requires configured FS-UAE; grouped capture, repeated and caller-scope splicing"]
fn native_capture_splice_fs_uae() {
    run_native_cases(&capture_fixtures());
}

#[test]
#[ignore = "requires configured FS-UAE; structured locals and exact immutable-assignment diagnostics"]
fn native_structured_locals_fs_uae() {
    run_native_cases(&local_fixtures());
}

#[test]
#[ignore = "requires configured FS-UAE; structured UI and exact rejection diagnostics"]
fn native_structured_ui_fs_uae() {
    let dir = scratch();
    run_native_cases(&fixtures(&dir.0));
}

#[test]
#[ignore = "requires configured FS-UAE; structured length, ordered iteration and lazy mnemonic inspection"]
fn native_structured_inspection_fs_uae() {
    run_native_cases(&inspection_fixtures());
}

#[test]
fn native_structured_optional_binding_rust_oracles() {
    let dir = scratch();
    for case in optional_binding_fixtures() {
        let actual = oracle(&dir.0, &case.files[0].1);
        match case.expected {
            Some(expected) => assert_eq!(
                actual.unwrap_or_else(|error| panic!("{}: {error:?}", case.name)),
                expected,
                "{}",
                case.name
            ),
            None => assert!(actual.is_err(), "Rust accepted {}", case.name),
        }
    }
}

#[test]
#[ignore = "requires configured FS-UAE; optional binding presence, scope and exact rejection"]
fn native_structured_optional_binding_fs_uae() {
    run_native_cases(&optional_binding_fixtures());
}

#[test]
fn native_structured_isset_guard_rust_oracles() {
    let dir = scratch();
    for case in isset_guard_fixtures() {
        let actual = oracle(&dir.0, &case.files[0].1);
        match case.expected {
            Some(expected) => assert_eq!(
                actual.unwrap_or_else(|error| panic!("{}: {error:?}", case.name)),
                expected,
                "{}",
                case.name
            ),
            None => assert!(
                actual.unwrap_err().contains("isset guard requires toolbar"),
                "Rust must report the authored rejection for {}",
                case.name
            ),
        }
    }
}

#[test]
#[ignore = "requires configured FS-UAE; isset guard presence and exact authored rejection"]
fn native_structured_isset_guard_fs_uae() {
    run_native_cases(&isset_guard_fixtures());
}

#[test]
fn native_structured_deferred_binding_rust_oracles() {
    let dir = scratch();
    for case in deferred_binding_fixtures() {
        let actual = oracle(&dir.0, &case.files[0].1);
        match case.expected {
            Some(expected) => assert_eq!(
                actual.unwrap_or_else(|error| panic!("{}: {error:?}", case.name)),
                expected,
                "{}",
                case.name
            ),
            None => {
                let expected = if case.name == "structured-deferred-assign-unset-source" {
                    "Structured macro local is unset"
                } else {
                    "forward flag requires a capture"
                };
                assert!(
                    actual.unwrap_err().contains(expected),
                    "Rust must report the authored rejection for {}",
                    case.name
                );
            }
        }
    }
}

#[test]
#[ignore = "requires configured FS-UAE; forward-selected assignment, guardlet and caller-scope replay"]
fn native_structured_deferred_binding_fs_uae() {
    run_native_cases(&deferred_binding_fixtures());
}

#[test]
fn structured_unset_locals_still_fail_after_sizing() {
    let dir = scratch();
    for (operation, expected) in [
        (
            ".assign target = .absent",
            "Structured macro local is unset",
        ),
        (
            ".splice .absent",
            "Cannot splice an unset structured macro local",
        ),
    ] {
        let source = format!(
            ".cpu 68000\n.org 0\nEMIT .macro List<Instruction> content\n    .var absent\n    .var target\n    {operation}\n.endmacro\n    .EMIT .byte 7\n.end\n"
        );
        let actual = oracle(&dir.0, &source)
            .err()
            .unwrap_or_else(|| panic!("{operation} unexpectedly assembled"));
        assert!(actual.contains(expected), "{operation}: {actual}");
    }
}

#[test]
fn native_structured_layout_inspection_rust_oracles() {
    let dir = scratch();
    for case in layout_inspection_fixtures() {
        let actual = oracle(&dir.0, &case.files[0].1);
        match case.expected {
            Some(expected) => assert_eq!(
                actual.unwrap_or_else(|error| panic!("{}: {error:?}", case.name)),
                expected,
                "{}",
                case.name
            ),
            None => assert!(
                actual
                    .unwrap_err()
                    .contains("layout inspection requires a capture"),
                "Rust must report the authored rejection for {}",
                case.name
            ),
        }
    }
}

#[test]
#[ignore = "requires configured FS-UAE; layout-selected capture count, ordered iteration and caller-scope replay"]
fn native_structured_layout_inspection_fs_uae() {
    run_native_cases(&layout_inspection_fixtures());
}

#[test]
fn native_structured_bare_splice_rust_rejection() {
    let dir = scratch();
    let case = capture_fixtures()
        .into_iter()
        .find(|case| case.name == "structured-bare-splice-rejection")
        .unwrap();
    let error = oracle(&dir.0, &case.files[0].1).unwrap_err();
    assert!(error.contains("Expected .splice .name"), "{error}");
}

#[test]
fn native_generated_capture_rust_oracles() {
    let dir = scratch();
    for case in generated_capture_fixtures() {
        let expected = case.expected.expect("generated capture positive fixture");
        let actual = oracle(&dir.0, &case.files[0].1)
            .unwrap_or_else(|error| panic!("{}: {error:?}", case.name));
        assert_eq!(actual, expected, "{}", case.name);
    }
}

#[test]
#[ignore = "requires configured FS-UAE; macro-generated groups and caller-scope replay"]
fn native_generated_capture_fs_uae() {
    run_native_cases(&generated_capture_fixtures());
}

#[test]
fn native_structured_text_rust_oracles() {
    let dir = scratch();
    for case in text_inspection_fixtures() {
        let expected = case.expected.expect("text inspection positive fixture");
        let actual = oracle(&dir.0, &case.files[0].1)
            .unwrap_or_else(|error| panic!("{}: {error:?}", case.name));
        assert_eq!(actual, expected, "{}", case.name);
    }
}

#[test]
#[ignore = "requires configured FS-UAE; exact captured node source text"]
fn native_structured_text_fs_uae() {
    run_native_cases(&text_inspection_fixtures());
}

#[test]
fn native_structured_layout_text_rust_oracles() {
    let dir = scratch();
    for case in layout_text_fixtures() {
        let actual = oracle(&dir.0, &case.files[0].1);
        match case.expected {
            Some(expected) => assert_eq!(
                actual.unwrap_or_else(|error| panic!("{}: {error:?}", case.name)),
                expected,
                "{}",
                case.name
            ),
            None => {
                let error = actual.unwrap_err();
                assert!(error.contains("Structured macro local is unset"), "{error}");
            }
        }
    }
}

#[test]
#[ignore = "requires configured FS-UAE; direct text reads from layout-selected nodes"]
fn native_structured_layout_text_fs_uae() {
    run_native_cases(&layout_text_fixtures());
}

#[test]
fn native_structured_long_layout_text_rust_oracles() {
    let dir = scratch();
    for case in long_layout_text_fixtures() {
        let expected = case.expected.expect("long text positive fixture");
        let actual = oracle(&dir.0, &case.files[0].1)
            .unwrap_or_else(|error| panic!("{}: {error:?}", case.name));
        assert_eq!(actual, expected, "{}", case.name);
    }
}

#[test]
#[ignore = "requires configured FS-UAE; long direct text reads from layout-selected nodes"]
fn native_structured_long_layout_text_fs_uae() {
    run_native_cases(&long_layout_text_fixtures());
}
