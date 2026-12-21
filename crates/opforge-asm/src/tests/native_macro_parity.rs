//! Bounded macro parity matrix. Every native positive consumes a live Rust oracle.
//! Focused scoped-loop composition lives in native_scoped_while; broader gaps remain.
use super::native_iterable_loops::{build_image, oracle, scratch};
use super::native_source_cases;
use super::*;

struct Case {
    name: &'static str,
    body: &'static str,
    expected: &'static [u8],
}

const POSITIVE: &[Case] = &[
    Case {
        name: "named-call-segment-and-macro",
        body: r#"PAIR .macro first, second=2, third=3
.byte .first, @2, .third
.endmacro
INLINE .segment first, second=2, third=3
.byte .@
.endsegment
TEXT .segment value
.byte .value
.endsegment
symbol .const 7
.PAIR THIRD=8, first=1
.PAIR(4, third = 9, second=5)
.INLINE(THIRD=6, first=7)
.INLINE 8, third=9
.INLINE symbol==7, third=4
.INLINE symbol==7
.TEXT value="a=b,c"
"#,
        expected: b"\x01\x02\x08\x04\x05\x09\x07\x02\x06\x08\x02\x09\x01\x02\x04\x01a=b,c",
    },
    Case {
        name: "substituted-argument-scoped-iterator-priority",
        body: "SHADOW .macro value\nitem .const 7\n.byte @1\n.endmacro\n.bfor item in {2,4}\n.SHADOW item\n.byte item\n.endfor\n",
        // The active iterator wins here in the live Rust expansion, even though
        // the macro also declares a local with the same spelling.
        expected: &[2, 2, 4, 4],
    },
    Case {
        name: "substituted-declaration-all-arguments",
        body: "MAKE .macro name\n@1 .const 7\n.byte .@\n.endmacro\n.MAKE ArGuMeNt\n",
        expected: &[7],
    },
    Case {
        name: "substituted-argument-scope-control",
        body: "item .const 3\n.namespace held\nvalue .const 5\n.endnamespace\nREAD .macro value\n.byte @1\n.endmacro\nSHADOW .macro value\nitem .const 7\n.byte @1,.@\n.endmacro\n.READ item\n.READ held.value\n.SHADOW item\n.byte item\n",
        expected: &[3, 5, 7, 7, 3],
    },
    Case {
        name: "substituted-declaration-positional-literal-emission",
        body: "MAKE .macro name\n@1 .const 7\n.byte 7\n.endmacro\n.MAKE ArGuMeNt\n",
        expected: &[7],
    },
    Case {
        name: "substituted-declaration-positional-literal-reference",
        body: "MAKE .macro name\n@1 .const 7\n.byte ArGuMeNt\n.endmacro\n.MAKE ArGuMeNt\n",
        expected: &[7],
    },
    Case {
        name: "substituted-declaration-plain-named-literal-emission",
        body: "MAKE .macro nAmE\n.name .const 7\n.byte 7\n.endmacro\n.MAKE ArGuMeNt\n",
        expected: &[7],
    },
    Case {
        name: "substituted-declaration-braced-literal-emission",
        body: "MAKE .macro name\n.{name} .const 7\n.byte 7\n.endmacro\n.MAKE ArGuMeNt\n",
        expected: &[7],
    },
    Case {
        name: "substituted-declaration-plain-named",
        body: "MAKE .macro nAmE\n.name .const 7\n.byte .NAME\n.endmacro\n.MAKE ArGuMeNt\n",
        expected: &[7],
    },
    Case {
        name: "substituted-declaration-static-head-formal",
        body: "MAKE .macro byte\n.byte $0101\n.endmacro\n.MAKE .word\n",
        expected: &[1, 1],
    },
    Case {
        name: "substituted-declaration-literal-control",
        body: "MAKE .macro\nlocal .const 7\n.byte local\n.endmacro\n.MAKE\n.MAKE\n",
        expected: &[7, 7],
    },
    Case {
        name: "substituted-declaration-positional",
        body: "MAKE .macro name\n@1 .const 7\n.byte @1\n.endmacro\n.MAKE ArGuMeNt\n",
        expected: &[7],
    },
    Case {
        name: "substituted-declaration-named",
        body: "MAKE .macro name\n.{name} .const 7\n.byte .{name}\n.endmacro\n.MAKE ArGuMeNt\n",
        expected: &[7],
    },
    Case {
        name: "substituted-declaration-default",
        body: "MAKE .macro name=DeFaUlT\n@1 .const 7\n.byte @1\n.endmacro\n.MAKE\n",
        expected: &[7],
    },
    Case {
        name: "string-escaped-marker-order",
        body: r#"ESCAPED_MARKER .macro value
.byte "\x40\x31", "@1"
.endmacro
.byte "\x40\x31"
.ESCAPED_MARKER 7
"#,
        expected: b"@1@17",
    },
    Case {
        name: "string-argument-escape-order",
        body: r#"ARGUMENT_ESCAPE .macro value
.byte "@1"
.endmacro
.byte "\x41"
.ARGUMENT_ESCAPE '\x41'
"#,
        expected: b"A'A'",
    },
    Case {
        name: "opaque-substitution-spelling",
        body: concat!(r#"TEXT .macro a,b
.byte "[@1][@2][.@]"
.endmacro
FALLBACK .macro value=MiXeD
.byte "<@1>"
.endmacro
COPY .macro value
.byte @1
.endmacro
"#, ".TEXT AbC, deF  \n", r#"
.TEXT( AbC , deF )
.FALLBACK
.COPY "Q\";\\";tail
"#),
        expected: b"[AbC][deF][AbC, deF  ][AbC][deF][ AbC , deF ]<MiXeD>Q\";\\",
    },
    Case {
        name: "argument-forms-defaults",
        body: "PAIR .macro a,b=2\n.byte .a,.b\n.endmacro\n.macro SINGLE(value=5)\n.byte .value\n.endmacro\n.PAIR 1\n.PAIR(3,4)\n.PAIR 6\n.SINGLE\n.SINGLE(7)\n",
        expected: &[1, 2, 3, 4, 6, 2, 5, 7],
    },
    Case {
        name: "all-positional-substitutions",
        body: "NINE .macro a,b,c,d,e,f,g,h,i\n.byte .1,.2,.3,.4,.5,.6,.7,.8,.9\n.byte @1,@2,@3,@4,@5,@6,@7,@8,@9\n.endmacro\n.NINE 1,2,3,4,5,6,7,8,9\n",
        expected: &[1, 2, 3, 4, 5, 6, 7, 8, 9, 1, 2, 3, 4, 5, 6, 7, 8, 9],
    },
    Case {
        name: "positional-sigil-boundaries",
        // Positional sigils consume one digit: @0 is literal, @10 is @1 + "0".
        // Keep sigils on separate lines too: one form must not select the
        // other's fragment plan. Ordinary numeric lines must stay packed.
        body: "BOUNDARY .macro first\n.byte \"@0/@10/.10\"\n.byte @10\n.byte .10\n.byte @10,.10\n.byte 100\n.endmacro\n.BOUNDARY 7\n",
        expected: b"@0/70/70\x46\x46\x46\x46\x64",
    },
    Case {
        name: "namespace-shadow-and-fallback",
        body: "CHOOSE .macro\n.byte 1\n.endmacro\nGLOBAL_ONLY .macro\n.byte 4\n.endmacro\n.namespace outer\nCHOOSE .macro\n.byte 2\n.endmacro\nANCESTOR_ONLY .macro\n.byte 5\n.endmacro\n.namespace inner\nCHOOSE .macro\n.byte 3\n.endmacro\n.CHOOSE\n.ANCESTOR_ONLY\n.GLOBAL_ONLY\n.endnamespace\n.CHOOSE\n.namespace sibling\n.CHOOSE\n.ANCESTOR_ONLY\n.GLOBAL_ONLY\n.endnamespace\n.endnamespace\n.CHOOSE\n",
        expected: &[3, 5, 4, 2, 2, 5, 4, 1],
    },
    Case {
        name: "multiple-default-overrides",
        body: "DEFAULTS .macro first=6,second=8\n.byte .first,.{second}\n.endmacro\n.DEFAULTS\n.DEFAULTS 3\n.DEFAULTS(4,9)\n",
        expected: &[6, 8, 3, 8, 4, 9],
    },
    Case {
        name: "nested-fragments-and-text",
        body: "INNER .macro left,right\n.byte .left,.right\n.endmacro\nTEXT .macro n\n.byte \"<.n/@1/.{n}>\"\n.endmacro\nOUTER .macro a,b=2\n.INNER .a,.{b}\n.INNER @1,.2\n.TEXT .a\n.endmacro\nFORWARD .macro x,y\n.INNER .@\n.endmacro\n.OUTER 3,4\n.OUTER 5\n.FORWARD(6,7)\n",
        expected: b"\x03\x04\x03\x04<3/3/3>\x05\x02\x05\x02<5/5/5>\x06\x07",
    },
    Case {
        name: "invocation-hygiene-and-segment",
        body: "LOCAL .macro value\nlocal .const .value\n.byte local\n.endmacro\nINLINE .segment value\n.byte .value\n.endsegment\nfirst .LOCAL 9\nsecond .LOCAL 11\n.word first.local,second.local\n.INLINE 7\n",
        // Word order is selected separately for each package below.
        expected: &[9, 11],
    },
    Case {
        name: "zero-parameter-segment-iterator-shadow",
        body: "item .const 9\nVALUES .segment\n.for item in {2,4,6}\n.byte item\n.endfor\n.byte item\n.ends\n.VALUES\n.byte item\n",
        expected: &[2, 4, 6, 9, 9],
    },
    Case {
        name: "segment-nested-iterator-input-and-restore",
        body: "NESTED .segment\n.for item in {2,4}\n.for item in {item,item+1}\n.byte item\n.endfor\n.byte item\n.endfor\n.ends\n.NESTED\n",
        expected: &[2, 3, 2, 4, 5, 4],
    },
    Case {
        name: "captured-loop-contextual-in",
        body: "in .const 9\nCOLUMN_ZERO .segment\n.for in in {2,4}\n.byte in\n.endfor\n.byte in\n.ends\nINDENTED .segment\n    .for item in {3,5}\n    .byte item\n    .endfor\n.byte in\n.ends\n.COLUMN_ZERO\n.INDENTED\n.byte in\n",
        expected: &[2, 4, 9, 3, 5, 9, 9],
    },
    Case {
        name: "zero-parameter-segment-counted-loop",
        body: "COUNTED .segment\n.for 2\n.byte 7\n.endfor\n.byte 100\n.ends\n.COUNTED\n",
        expected: &[7, 7, 100],
    },
    Case {
        name: "macro-loop-condition-composition",
        body: "EMIT .macro value\n.if .value==2\n.byte .value+10\n.elseif .value==4\n.byte .value+20\n.else\n.byte .value+30\n.endif\n.endmacro\nREPEAT .macro count,value\n.for .count\n.EMIT .value\n.endfor\n.endmacro\nFORWARD_LOOP .segment\n.for item in {2,4,6}\n.REPEAT 2,item\n.endfor\n.ends\n.FORWARD_LOOP\n.if 0\n.EMIT missing\n.endif\n",
        expected: &[12, 12, 24, 24, 36, 36],
    },
    Case {
        name: "macro-nested-conditional-gates",
        body: "CAPTURE_DIAGNOSTIC .macro field,value,wordValue\n.ifdef DEBUG\n.ifdef MEM\n.ifdef PREP\n.if .wordValue\n.byte .value\n.else\n.byte .field\n.endif\n.endif\n.endif\n.endif\n.endmacro\n.CAPTURE_DIAGNOSTIC 0,7,1\n",
        expected: &[],
    },
];

// Exercise both source-selected and runtime repetition without changing macro hygiene.
const LOOP_POSITIVE: &[Case] = &[
    Case {
        name: "macro-local-declaration-mixed-runtime-scoped",
        body: "EMIT .macro\n.byte 1\n.endmacro\n.for 1\n.EMIT\n.bfor 1\nlocal .const 9\n.byte local\n.endfor\n.endfor\n",
        expected: &[1, 9],
    },
    Case {
        name: "macro-local-declaration-mixed-runtime-zero",
        body: "EMIT .macro\n.byte 1\n.endmacro\n.for 1\n.EMIT\n.for 0\nlocal .const 9\n.byte local\n.endfor\n.endfor\n",
        expected: &[1],
    },
    Case {
        name: "macro-local-declaration-outside-loop",
        body: "EMIT .macro\nitem .const 9\n.byte item\n.endmacro\n.EMIT\n.EMIT\n",
        expected: &[9, 9],
    },
    Case {
        name: "macro-local-declaration-scoped-for",
        body: "EMIT .macro\nitem .const 9\n.byte item\n.endmacro\n.bfor index in {2,4}\n.EMIT\n.byte index\n.endfor\n",
        expected: &[9, 2, 9, 4],
    },
    Case {
        name: "macro-local-declaration-scoped-while",
        body: "EMIT .macro\nitem .const 9\n.byte item\n.endmacro\nrunning .var 1\n.bwhile running\n.EMIT\nentry.running .set 0\n.endwhile\n",
        expected: &[9],
    },
    Case {
        name: "macro-local-declaration-nested-scoped",
        body: "EMIT .macro\nitem .const 9\n.byte item\n.endmacro\n.for 1\n.bfor 1\n.EMIT\n.endfor\n.endfor\n",
        expected: &[9],
    },
    Case {
        name: "macro-local-declaration-zero-for",
        body: "EMIT .macro\nitem .const 9\n.byte item\n.endmacro\n.for 0\n.EMIT\n.endfor\n.byte 7\n",
        expected: &[7],
    },
    Case {
        name: "macro-local-declaration-zero-while",
        body: "EMIT .macro\nitem .const 9\n.byte item\n.endmacro\n.while 0\n.EMIT\n.endwhile\n.byte 7\n",
        expected: &[7],
    },
    Case {
        name: "macro-local-declaration-inactive-while",
        body: "EMIT .macro\nitem .const 9\n.byte item\n.endmacro\n.if 0\n.while 1\n.EMIT\n.endwhile\n.endif\n.byte 7\n",
        expected: &[7],
    },
    Case {
        name: "macro-local-declaration-inactive-body",
        body: "EMIT .macro\n.if 0\nitem .const 9\n.endif\n.byte 7\n.endmacro\n.for 2\n.EMIT\n.endfor\n",
        expected: &[7, 7],
    },
    Case {
        name: "macro-local-declaration-ordinary-body",
        body: "EMIT .macro\n.byte 9\n.endmacro\n.for 2\n.EMIT\n.endfor\n",
        expected: &[9, 9],
    },
];

// Existing register/value role and name-collision matrices remain in
// binary_source_macro_calls.rs and binary_source_macro_name_collisions.rs.
// This matrix adds consumed substitution/visibility/loop combinations.
const BAD: &[(&str, &str)] = &[
    (
        "named-call-unknown",
        "PAIR .macro first=1\n.byte .first\n.endmacro\n.PAIR typo=2\n",
    ),
    (
        "named-call-duplicate",
        "PAIR .segment first, second=2\n.byte .first,.second\n.endsegment\n.PAIR 1, FIRST=2\n",
    ),
    (
        "named-call-positional-after-named",
        "PAIR .macro first, second\n.byte .first,.second\n.endmacro\n.PAIR first=1, 2\n",
    ),
    (
        "named-call-missing-required",
        "PAIR .segment first, second\n.byte .first,.second\n.endsegment\n.PAIR(second=2)\n",
    ),
    (
        "named-call-missing-value",
        "PAIR .macro first=1\n.byte .first\n.endmacro\n.PAIR first=\n",
    ),
    (
        "macro-local-declaration-in-unscoped-loop",
        "EMIT .macro\nitem .const 9\n.byte item\n.endmacro\n.for item in {2,4}\n.EMIT\n.byte item\n.endfor\n",
    ),
    (
        "macro-local-declaration-in-unscoped-while",
        "EMIT .macro\nitem .const 9\n.byte item\n.endmacro\nrunning .var 1\n.while running\n.EMIT\nentry.running .set 0\n.endwhile\n",
    ),
    (
        "macro-local-declaration-indented",
        "EMIT .macro\n    item .const 9\n.byte item\n.endmacro\n.for 1\n.EMIT\n.endfor\n",
    ),
    (
        "macro-local-declaration-assignment",
        "EMIT .macro\nitem=9\n.byte item\n.endmacro\n.for 1\n.EMIT\n.endfor\n",
    ),
    (
        "macro-local-declaration-label",
        "EMIT .macro\nitem: .byte 9\n.endmacro\n.for 1\n.EMIT\n.endfor\n",
    ),
    (
        "macro-local-declaration-nested-unscoped",
        "EMIT .macro\nitem .const 9\n.byte item\n.endmacro\n.bfor 1\n.for 1\n.EMIT\n.endfor\n.endfor\n",
    ),
    (
        "macro-local-declaration-direct-with-call",
        "EMPTY .macro\n.byte 1\n.endmacro\n.for 1\n.EMPTY\n    item .const 9\n.endfor\n",
    ),
    (
        "macro-local-declaration-runtime-while",
        ".org 0\nEMIT .macro\nitem .const 9\n.byte item\n.endmacro\n.while $<2\n.EMIT\n.byte 0\n.endwhile\n",
    ),
    (
        "macro-local-declaration-runtime-for",
        ".for 1\nitem .const 9\n.byte item\n.endfor\n",
    ),
    (
        "macro-local-declaration-mixed-runtime-unscoped",
        "EMIT .macro\n.byte 1\n.endmacro\n.bfor 1\n.EMIT\n.for 1\nlocal .const 9\n.byte local\n.endfor\n.endfor\n",
    ),
    (
        "missing-required-argument",
        "PAIR .macro a,b\n.byte .a,.b\n.endmacro\n.PAIR 1\n",
    ),
    (
        "zero-positional-sigil-as-value",
        "ZERO .macro value\n.byte @0\n.endmacro\n.ZERO 7\n",
    ),
    ("unclosed-definition", "BROKEN .macro value\n.byte .value\n"),
    ("unmatched-endmacro", ".endmacro\n.byte 1\n"),
    (
        "malformed-call",
        "PAIR .macro a,b\n.byte .a,.b\n.endmacro\n.PAIR(1,2\n",
    ),
    ("direct-recursion", "SELF .macro\n.SELF\n.endmacro\n.SELF\n"),
    (
        "mutual-recursion",
        "LEFT .macro\n.RIGHT\n.endmacro\nRIGHT .macro\n.LEFT\n.endmacro\n.LEFT\n",
    ),
];

fn source(cpu: &str, body: &str) -> String {
    format!(".module entry\n.cpu {cpu}\n{body}.endmodule\n")
}

pub(super) fn combined_positive_source(cpu: &str) -> String {
    let mut body = String::new();
    for case in POSITIVE {
        let namespace = case.name.replace('-', "_");
        body.push_str(&format!(
            ".namespace {namespace}\n{}.endnamespace\n",
            case.body
        ));
    }
    source(cpu, &body)
}

fn visibility_source(cpu: &str, private: bool) -> String {
    let visibility = if private { ".priv" } else { ".pub" };
    format!(
        ".module library\n.cpu {cpu}\n{visibility}\nEMIT .macro value\n.byte .value\n.endmacro\n.endmodule\n.module entry\n.cpu {cpu}\n.use library as lib\n.lib.EMIT 13\n.endmodule\n"
    )
}

fn call_head_controls(cpu: &str) -> Vec<(&'static str, String, Option<Vec<u8>>)> {
    let composed = "EMIT1 .macro value\n.byte .value\n.endmacro\nOUTER .macro suffix,value\n.EMIT@1 .value\n.endmacro\n.OUTER 1,42\n";
    let mut cases = vec![
        (
            "literal-generated-call-head",
            composed.replace(".EMIT@1", ".EMIT1"),
            Some(vec![42]),
        ),
        (
            "composed-generated-call-head",
            composed.into(),
            Some(vec![42]),
        ),
        (
            "composed-call-zero-arguments",
            "EMIT1 .macro\n.byte 11\n.endmacro\nOUTER .macro suffix\n.EMIT@1\n.endmacro\n.OUTER 1\n".into(),
            Some(vec![11]),
        ),
        (
            "composed-call-default-target",
            "EMIT1 .macro value=12\n.byte .value\n.endmacro\nOUTER .macro suffix\n.EMIT@1\n.endmacro\n.OUTER 1\n".into(),
            Some(vec![12]),
        ),
        (
            "composed-call-case-fold",
            composed.replace(".EMIT@1", ".eMiT@1"),
            Some(vec![42]),
        ),
        (
            "composed-call-nested-wrapper",
            format!("{composed}WRAP .macro suffix,value\n.OUTER .suffix,.value\n.endmacro\n.WRAP 1,43\n"),
            Some(vec![42, 43]),
        ),
        (
            "composed-call-multiple-fragments",
            "EMIT1 .macro value\n.byte .value\n.endmacro\nOUTER .macro middle,suffix,value\n.E@1IT@2 .value\n.endmacro\n.OUTER M,1,44\n".into(),
            Some(vec![44]),
        ),
        (
            "composed-call-namespace-ancestor",
            "EMIT1 .macro\n.byte 1\n.endmacro\n.namespace outer\nEMIT1 .macro\n.byte 2\n.endmacro\n.namespace inner\nOUTER .macro suffix\n.EMIT@1\n.endmacro\n.OUTER 1\n.endnamespace\n.endnamespace\n".into(),
            Some(vec![2]),
        ),
        (
            "composed-call-namespace-shadow",
            "EMIT1 .macro\n.byte 1\n.endmacro\n.namespace inner\nEMIT1 .macro\n.byte 3\n.endmacro\nOUTER .macro suffix\n.EMIT@1\n.endmacro\n.OUTER 1\n.endnamespace\n".into(),
            Some(vec![3]),
        ),
        (
            "composed-call-inactive-missing-head",
            "OUTER .macro suffix\n.if 0\n.MISSING@1\n.endif\n.byte 7\n.endmacro\n.OUTER 1\n".into(),
            Some(vec![7]),
        ),
        (
            "composed-call-active-missing-head",
            "OUTER .macro suffix\n.MISSING@1\n.endmacro\n.OUTER 1\n".into(),
            None,
        ),
        (
            "composed-call-missing-required-argument",
            composed.replace(".EMIT@1 .value", ".EMIT@1"),
            None,
        ),
        (
            "composed-call-captured-label",
            composed.replace(".EMIT@1 .value", "marked .EMIT@1 .value\n.byte marked"),
            Some(vec![42, 0]),
        ),
    ]
    .into_iter()
    .map(|(name, body, expected)| (name, source(cpu, &body), expected))
    .collect::<Vec<_>>();
    cases.push((
        "composed-call-qualified-preloaded",
        visibility_source(cpu, false)
            .replace("EMIT", "EMIT1")
            .replace(
                ".use library as lib\n",
                ".use library as lib\n.use library (EMIT1 as unused)\n",
            )
            .replace(
                ".lib.EMIT1 13",
                "WRAP .macro suffix\n.lib.EMIT@1 13\n.endmacro\n.WRAP 1",
            ),
        Some(vec![13]),
    ));
    cases
}

fn operand_head_controls(cpu: &str) -> Vec<(&'static str, String, Option<Vec<u8>>)> {
    let instruction = if cpu == "68020" {
        "lea .block,a0"
    } else {
        "lda .block"
    };
    let body = format!("PROBE .macro block\n.ifdef NEVER_CAPTURE_BODY\n {instruction}\n.endif\n.endmacro\n.PROBE 0\n");
    [
        ("macro-operand-block-inactive", "block", false),
        ("macro-operand-renamed-inactive", "arena", false),
        ("macro-operand-macro-inactive", "macro", false),
        ("macro-operand-endmacro-inactive", "endmacro", false),
        ("macro-operand-segment-inactive", "segment", false),
        ("macro-operand-endsegment-inactive", "endsegment", false),
        ("macro-operand-block-active", "block", true),
        ("macro-operand-renamed-active", "arena", true),
    ]
    .into_iter()
    .map(|(name, parameter, active)| {
        let mut body = body.replace("block", parameter);
        let mut expected = vec![];
        if active {
            body = body
                .replace(".ifdef NEVER_CAPTURE_BODY\n", "")
                .replace(".endif\n", "")
                .replace(".PROBE 0", ".PROBE $1234");
            expected = if cpu == "68020" {
                vec![0x41, 0xf9, 0, 0, 0x12, 0x34]
            } else {
                vec![0xad, 0x34, 0x12]
            };
        }
        (name, source(cpu, &body), Some(expected))
    })
    .chain(std::iter::once((
        "indented-template-headers",
        source(
            cpu,
            concat!(
                "    FIRST .segment\n.byte 7\n    .endsegment\n",
                "    SECOND .macro value\n.byte .value\n    .endmacro\n",
                ".FIRST\n.SECOND 9\n",
            ),
        ),
        Some(vec![7, 9]),
    )))
    .collect()
}

fn qualified_controls(cpu: &str) -> Vec<(&'static str, String, Option<Vec<u8>>)> {
    let public = visibility_source(cpu, false);
    // memory.reserve grows from 256 bytes by doubling. Eight cold targets,
    // each with sixteen body statements, cross several body/plan capacities
    // while the small local wrapper and its continuation remain active.
    let mut growth_library = String::new();
    let mut growth_calls = String::new();
    let mut growth_expected = vec![5];
    for index in 0..8 {
        growth_library.push_str(&format!("EMIT{index} .macro\n"));
        for _ in 0..16 {
            growth_library.push_str(&format!(".byte {index}\n"));
            growth_expected.push(index as u8);
        }
        growth_library.push_str(".endmacro\n");
        growth_calls.push_str(&format!(".lib.EMIT{index}\n"));
    }
    growth_expected.push(6);
    vec![
        (
            "qualified-macro-private-full-path",
            visibility_source(cpu, true)
                .replace(".use library as lib", ".use library")
                .replace(".lib.EMIT", ".library.EMIT"),
            None,
        ),
        (
            "qualified-macro-nested-scope",
            public.replace(".lib.EMIT 13", "inner .block\n.lib.EMIT 13\n.bend"),
            Some(vec![13]),
        ),
        // Cold qualified calls seed imported templates while preserving active
        // local expansion plans, frames, labels, and parent continuations.
        (
            "qualified-macro-captured-call",
            public.replace(
                ".lib.EMIT 13",
                "WRAP .macro\n.lib.EMIT 13\n.endmacro\n.WRAP",
            ),
            Some(vec![13]),
        ),
        (
            "qualified-macro-cold-nested-continuation",
            public.replace(".lib.EMIT 13", "INNER .macro\n.byte 1\n.lib.EMIT 13\n.byte 2\n.endmacro\nOUTER .macro\n.byte 3\n.INNER\n.byte 4\n.endmacro\n.OUTER\n.byte 5"),
            Some(vec![3, 1, 13, 2, 4, 5]),
        ),
        (
            "qualified-macro-cold-multiple-targets",
            public.replace(".endmodule\n.module entry", "SECOND .macro value\n.byte .value\n.endmacro\n.endmodule\n.module entry")
                .replace(".lib.EMIT 13", "WRAP .macro\n.lib.EMIT 13\n.lib.SECOND 14\n.lib.EMIT 15\n.byte 16\n.endmacro\n.WRAP"),
            Some(vec![13, 14, 15, 16]),
        ),
        (
            "qualified-macro-cold-preserved-label",
            public.replace(".lib.EMIT 13", "WRAP .macro\n.byte 1\nmarked .lib.EMIT 13\n.byte marked\n.endmacro\n.WRAP"),
            Some(vec![1, 13, 1]),
        ),
        (
            "qualified-macro-cold-defaults-opaque-arguments",
            public.replace("EMIT .macro value\n.byte .value", "EMIT .macro text=\"D\",value=7\n.byte .text,.value")
                .replace(".lib.EMIT 13", "WRAP .macro\n.lib.EMIT\n.lib.EMIT \"A,B\",(2+3)\n.byte 9\n.endmacro\n.WRAP"),
            Some(vec![b'D', 7, b'A', b',', b'B', 5, 9]),
        ),
        (
            "qualified-macro-cold-composed-head",
            public.replace("EMIT", "EMIT1")
                .replace(".lib.EMIT1 13", "WRAP .macro suffix\n.lib.EMIT@1 13\n.byte 14\n.endmacro\n.WRAP 1"),
            Some(vec![13, 14]),
        ),
        (
            "qualified-macro-cold-alias-full-path-namespace",
            public.replace(".lib.EMIT 13", ".namespace inner\nWRAP .macro\n.lib.EMIT 13\n.library.EMIT 14\n.byte 15\n.endmacro\n.WRAP\n.endnamespace"),
            Some(vec![13, 14, 15]),
        ),
        (
            "qualified-macro-cold-local-statement",
            public.replace(".lib.EMIT 13", ".statement PUT byte:value\n.byte .value\n.endstatement\nWRAP .macro\n.byte 1\n.lib.EMIT 13\n.byte 2\n.endmacro\n.WRAP\n PUT 3"),
            Some(vec![1, 13, 2, 3]),
        ),
        (
            "qualified-macro-cold-arena-growth",
            public.replace("EMIT .macro value\n.byte .value\n.endmacro\n", &growth_library)
                .replace(".lib.EMIT 13", &format!("WRAP .macro\n.byte 5\n{growth_calls}.byte 6\n.endmacro\n.WRAP")),
            Some(growth_expected),
        ),
        (
            "qualified-macro-captured-preloaded-call",
            public
                .replace(
                    ".use library as lib\n",
                    ".use library as lib\n.use library (EMIT as unused)\n",
                )
                .replace(
                    ".lib.EMIT 13",
                    "WRAP .macro\n.lib.EMIT 13\n.endmacro\n.WRAP",
                ),
            Some(vec![13]),
        ),
        (
            "qualified-macro-captured-private-call",
            visibility_source(cpu, true).replace(
                ".lib.EMIT 13",
                "WRAP .macro\n.lib.EMIT 13\n.endmacro\n.WRAP",
            ),
            None,
        ),
        (
            "qualified-macro-unused-captured-missing",
            public.replace(
                ".lib.EMIT 13",
                "WRAP .macro\n.lib.MISSING 13\n.endmacro\n.byte 9",
            ),
            Some(vec![9]),
        ),
        (
            "named-call-qualified-macro",
            public.replace(".lib.EMIT 13", ".lib.EMIT value=13"),
            Some(vec![13]),
        ),
        (
            "qualified-macro-local-shadow",
            public.replace(
                ".lib.EMIT 13",
                "EMIT .macro value\n.byte 99\n.endmacro\n.lib.EMIT 13",
            ),
            Some(vec![13]),
        ),
        (
            "qualified-macro-inactive-missing",
            public.replace(".lib.EMIT 13", ".if 0\n.lib.MISSING 13\n.endif\n.byte 9"),
            Some(vec![9]),
        ),
        (
            "qualified-macro-unreserved-name",
            public.replace("EMIT", "foreign"),
            Some(vec![13]),
        ),
        (
            "qualified-macro-selected-preload",
            public.replace(
                ".use library as lib\n",
                ".use library as lib\n.use library (EMIT as unused)\n",
            ),
            Some(vec![13]),
        ),
        (
            "qualified-macro-full-path",
            public
                .replace(".use library as lib", ".use library")
                .replace(".lib.EMIT", ".library.EMIT"),
            Some(vec![13]),
        ),
        (
            "qualified-macro-unqualified-selection",
            public
                .replace(".use library as lib", ".use library (EMIT)")
                .replace(".lib.EMIT", ".EMIT"),
            Some(vec![13]),
        ),
    ]
}

// Anonymous macro scopes own their nested blocks without becoming independently
// selectable imported units. Labeled calls and real outer blocks remain units.
fn block_selection_controls(cpu: &str) -> Vec<(&'static str, String, Option<Vec<u8>>)> {
    let emit = "EMIT .macro\ninside .block\n.byte 7\n.bend\n.byte 8\n.endmacro\n";
    let imported = |provider: &str, reference: &str| {
        format!(
            ".module main\n.cpu {cpu}\n.use provider\n.byte 9\n{reference}.endmodule\n.module provider\n.cpu {cpu}\n.pub\n{provider}.endmodule\n"
        )
    };
    let anonymous = format!("{emit}.EMIT\n");
    vec![
        (
            "block-selection-imported-anonymous",
            imported(&anonymous, ""),
            Some(vec![7, 8, 9]),
        ),
        (
            "block-selection-imported-labeled-unused",
            imported(&format!("{emit}call .EMIT\n"), ""),
            Some(vec![9]),
        ),
        (
            "block-selection-imported-labeled-referenced",
            imported(&format!("{emit}call .EMIT\n"), ".byte provider.call\n"),
            Some(vec![7, 8, 9, 0]),
        ),
        (
            "block-selection-real-outer-unused",
            imported(&format!("{emit}outer .block\n.EMIT\n.bend\n"), ""),
            Some(vec![9]),
        ),
        (
            "block-selection-real-outer-referenced",
            imported(
                &format!("{emit}outer .block\n.EMIT\n.bend\n"),
                ".byte provider.outer\n",
            ),
            Some(vec![7, 8, 9, 0]),
        ),
        (
            "block-selection-namespace-nesting",
            imported(
                &format!("{emit}.namespace outer\n.namespace inner\n.EMIT\n.endnamespace\n.endnamespace\n"),
                "",
            ),
            Some(vec![7, 8, 9]),
        ),
        (
            "block-selection-macro-namespace-nesting",
            imported(
                "EMIT .macro\n.namespace outer\n.namespace inner\ninside .block\n.byte 7\n.bend\n.byte 8\n.endnamespace\n.endnamespace\n.endmacro\n.EMIT\n",
                "",
            ),
            Some(vec![7, 8, 9]),
        ),
        (
            "block-selection-unused-sibling-after-anonymous",
            imported(
                &format!("{anonymous}sibling .block\n.byte 5\n.bend\n.byte 6\n"),
                "",
            ),
            Some(vec![7, 8, 6, 9]),
        ),
        (
            "block-selection-nested-anonymous-macros",
            imported(
                &format!("{emit}WRAP .macro\n.EMIT\n.byte 6\n.endmacro\n.WRAP\n"),
                "",
            ),
            Some(vec![7, 8, 6, 9]),
        ),
        (
            "block-selection-repeated-anonymous-calls",
            imported(&format!("{emit}.EMIT\n.EMIT\n"), ""),
            Some(vec![7, 8, 7, 8, 9]),
        ),
        (
            "block-selection-nested-named-blocks",
            imported(
                "EMIT .macro\ninside .block\n.byte 7\ninner .block\n.byte 6\n.bend\n.bend\n.byte 8\n.endmacro\n.EMIT\n",
                "",
            ),
            Some(vec![7, 6, 8, 9]),
        ),
        (
            "block-selection-imported-member-retains-outer",
            imported(
                "outer .block\n.byte 7\ninner .block\nvalue .const 6\n.byte 8\n.bend\n.bend\n",
                ".byte provider.outer.inner.value\n",
            ),
            Some(vec![7, 8, 9, 6]),
        ),
        (
            "block-selection-entry-anonymous",
            format!(".module main\n.cpu {cpu}\n{anonymous}.byte 9\n.endmodule\n"),
            Some(vec![7, 8, 9]),
        ),
        (
            "block-selection-imported-segment",
            imported(
                "EMIT .segment\ninside .block\n.byte 7\n.bend\n.byte 8\n.endsegment\n.EMIT\n",
                "",
            ),
            // Segment expansion has no anonymous macro ownership boundary.
            Some(vec![8, 9]),
        ),
    ]
}

fn expected(case: &Case, cpu: &str) -> Vec<u8> {
    let mut bytes = case.expected.to_vec();
    if case.name == "invocation-hygiene-and-segment" {
        bytes.extend_from_slice(if cpu == "68020" {
            &[0, 9, 0, 11, 7]
        } else {
            &[9, 0, 11, 0, 7]
        });
    }
    bytes
}

fn combined_positive_expected(cpu: &str) -> Vec<u8> {
    POSITIVE
        .iter()
        .flat_map(|case| expected(case, cpu))
        .collect()
}

#[test]
fn native_macro_parity_rust_oracles() {
    let dir = scratch();
    for cpu in ["68020", "6502"] {
        for case in POSITIVE.iter().chain(LOOP_POSITIVE) {
            assert_eq!(
                oracle(&dir.0, &source(cpu, case.body)).unwrap(),
                expected(case, cpu),
                "{cpu}/{}",
                case.name
            );
        }
        assert_eq!(
            oracle(&dir.0, &combined_positive_source(cpu)).unwrap(),
            combined_positive_expected(cpu),
            "{cpu}/combined-positive"
        );
        assert_eq!(
            oracle(&dir.0, &visibility_source(cpu, false)).unwrap(),
            [13]
        );
        assert!(
            oracle(&dir.0, &visibility_source(cpu, true)).is_err(),
            "private macro accepted: {cpu}"
        );
        for (name, source, expected) in qualified_controls(cpu)
            .into_iter()
            .chain(call_head_controls(cpu))
            .chain(operand_head_controls(cpu))
            .chain(block_selection_controls(cpu))
        {
            let actual = oracle(&dir.0, &source);
            match expected {
                Some(bytes) => assert_eq!(
                    actual.unwrap_or_else(|error| panic!("{cpu}/{name}: {error}")),
                    bytes,
                    "{cpu}/{name}"
                ),
                None => assert!(actual.is_err(), "Rust accepted {cpu}/{name}"),
            }
        }
        for (name, body) in BAD {
            assert!(
                oracle(&dir.0, &source(cpu, body)).is_err(),
                "Rust accepted {cpu}/{name}"
            );
        }
    }
}

#[test]
#[ignore = "requires configured FS-UAE; complete macro matrix with fresh live Rust oracles"]
fn native_macro_parity_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_MACRO_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let filter = std::env::var("OPFORGE_MACRO_FILTER").unwrap_or_default();
    let cpus = std::env::var("OPFORGE_MACRO_CPUS").unwrap_or_else(|_| "68020,6502".into());
    let mut cases = Vec::new();
    let mut check = |name: &str, cpu: &str, source: String, expected: Option<Vec<u8>>| {
        if !filter.is_empty() && !filter.split(',').any(|item| name.contains(item)) {
            return;
        }
        cases.push(native_source_cases::Case {
            name: name.into(),
            cpu: cpu.into(),
            files: vec![("entry.asm", source)],
            expected,
        });
    };
    for cpu in cpus.split(',').map(str::trim) {
        assert!(
            matches!(cpu, "68020" | "6502"),
            "unknown macro fixture CPU {cpu}"
        );
        for case in POSITIVE.iter().chain(LOOP_POSITIVE) {
            check(
                case.name,
                cpu,
                source(cpu, case.body),
                Some(expected(case, cpu)),
            );
        }
        check(
            "combined-positive",
            cpu,
            combined_positive_source(cpu),
            Some(combined_positive_expected(cpu)),
        );
        check(
            "public-qualified-macro",
            cpu,
            visibility_source(cpu, false),
            Some(vec![13]),
        );
        check(
            "private-qualified-macro",
            cpu,
            visibility_source(cpu, true),
            None,
        );
        for (name, source, expected) in qualified_controls(cpu)
            .into_iter()
            .chain(call_head_controls(cpu))
            .chain(operand_head_controls(cpu))
            .chain(block_selection_controls(cpu))
        {
            check(name, cpu, source, expected);
        }
        for (name, body) in BAD {
            check(name, cpu, source(cpu, body), None);
        }
    }
    assert!(
        !cases.is_empty(),
        "macro filter selected no cases: {filter}"
    );
    // Recompute each live Rust oracle, then preserve independent fresh
    // artifact/exit proofs while sharing emulator startup across the matrix.
    let packages = crate::native_package_build::test_family_packages(&["motorola68000", "mos6502"]);
    let files = packages
        .iter()
        .map(|(name, bytes)| OpforgeNativeCliGuestFile {
            relative_path: name,
            bytes,
        })
        .collect::<Vec<_>>();
    native_source_cases::run_source_language_batch_with_packages(&root, &image, &cases, 64, &files);
}

// String cases share the source-tree runner, so every native proof is checked
// against a fresh Rust assembly rather than a stored native artifact.
fn string_cases(cpu: &str) -> Vec<native_source_cases::Case> {
    let positives: &[(&str, &str, &[u8])] = &[
        (
            "string-opcode-keeps-compact-scalar-reservations",
            "Sample .struct\nName .res 108\nTail .byte ?\n.endstruct\n.byte Sample, Sample.Tail\n",
            &[109, 108],
        ),
        (
            "split-multibyte-empty-and-missing-fields",
            r#"parts .const .split("::a::::b::", "::")
.byte .len(parts), .len(parts[0]), .len(parts[2]), .len(parts[4])
.text parts[1], parts[3], .split("whole", "::")[0]
.byte .len(.split("", "::"))
"#,
            b"\x05\x00\x00\x00abwhole\x01",
        ),
        (
            "split-escaped-delimiter-and-byte-index",
            r#"parts .const .split("A\n\tB\n\tC", "\n\t")
.text parts[0], parts[1], parts[2]
.byte "A\n\tB"[1], "A\n\tB"[3], .len("A\n\tB"), .len("\x80\xFF")
"#,
            b"ABC\nB\x04\x02",
        ),
        (
            "string-exact-comparison",
            r#".byte "Ab"=="Ab", "Ab"=="ab", "Ab"!="ab", "Ab"!="Ab"
.byte "a"=="ab", "ab"=="a", "a"!="ab", ""==""
.byte "\n"=="\x0A", "a\0b"=="a\0c", "a\0b"!="a\0c"
"#,
            &[1, 0, 1, 0, 0, 0, 1, 1, 1, 0, 1],
        ),
        (
            "string-evaluated-text-null-and-escapes",
            r#"parts .const .split("A\n|B\t|C\\\"|D\0E", "|")
.text parts[0], parts[1], parts[2], parts[3]
.null parts[1]
.null .split("Q:R", ":")[1]
"#,
            b"A\nB\tC\\\"D\0EB\t\0R\0",
        ),
        (
            "string-macro-segment-composition",
            r#"EMIT .macro value
.text .split(.value, "::")[1]
.byte .len(.value), .value[0]
.endmacro
TAIL .segment value
.null .split(.value, "::")[0]
.endsegment
.EMIT "A::BC"
.TAIL "D::EF"
"#,
            b"BC\x05AD\0",
        ),
        (
            "string-symbols-retain-text-and-character-projection",
            r#"name .const "longer"
letter .const 'A'
alias .const name
.text alias, letter
.byte letter, .len(letter)
.null .split(name, "g")[1]
"#,
            b"longerAA\x01er\0",
        ),
        (
            "string-conditional-empty-literal",
            r#".if .len("")
.byte 1
.else
.byte 2
.endif
"#,
            &[2],
        ),
        (
            "string-conditional-compares-split-field",
            r#"parts = .split("LIBS:dos.library", ":")
.if parts[0] == "LIBS"
    .null parts[1]
.endif
"#,
            b"dos.library\0",
        ),
        (
            "string-conditional-default-argument",
            r#"INLINE .segment lib="", version=-1, revision=-1
.if .len(.lib)
.text .lib
.else
.byte 2
.endif
.if .version != -1
.byte 3
.endif
.if .revision != -1
.byte 4
.endif
.endsegment
.INLINE
"#,
            &[2],
        ),
    ];
    let mut cases = positives
        .iter()
        .map(|(name, body, expected)| native_source_cases::Case {
            name: (*name).into(),
            cpu: cpu.into(),
            files: vec![("entry.asm", source(cpu, body))],
            expected: Some(expected.to_vec()),
        })
        .collect::<Vec<_>>();
    cases.push(native_source_cases::Case {
        name: "string-conditional-imported-default".into(),
        cpu: cpu.into(),
        files: vec![(
            "entry.asm",
            format!(
                r#".module main
.cpu {cpu}
.use provider as lib
.lib.emit
.endmodule
.module provider
.cpu {cpu}
.pub
EMIT .segment name=""
.if .len(.name)
.text .name
.else
.byte 2
.endif
.endsegment
.endmodule
"#
            ),
        )],
        expected: Some(vec![2]),
    });
    cases.push(native_source_cases::Case {
        name: "string-module-exports".into(),
        cpu: cpu.into(),
        files: vec![(
            "entry.asm",
            format!(
                r#".module main
.cpu {cpu}
.use dictionary as words
.text words.parts[1]
.null words.display
.endmodule
.module dictionary
.cpu {cpu}
.pub
display .const "left:right"
parts .const .split(display, ":")
.endmodule
"#
            ),
        )],
        expected: Some(b"rightleft:right\0".to_vec()),
    });
    for (name, body) in [
        ("string-empty-separator", ".text .split(\"abc\", \"\")[0]\n"),
        (
            "string-list-index-out-of-bounds",
            ".text .split(\"a:b\", \":\")[2]\n",
        ),
        ("string-byte-index-out-of-bounds", ".byte \"ab\"[2]\n"),
        (
            "string-null-embedded-nul",
            ".null .split(\"A\\0B:C\", \":\")[0]\n",
        ),
    ] {
        cases.push(native_source_cases::Case {
            name: name.into(),
            cpu: cpu.into(),
            files: vec![("entry.asm", source(cpu, body))],
            expected: None,
        });
    }
    cases
}

#[test]
fn native_string_parity_rust_oracles() {
    let dir = scratch();
    for cpu in ["68020", "6502"] {
        for case in string_cases(cpu) {
            let actual = oracle(&dir.0, &case.files[0].1);
            match case.expected {
                Some(expected) => assert_eq!(
                    actual.unwrap_or_else(|error| panic!("{cpu}/{}: {error}", case.name)),
                    expected,
                    "{cpu}/{}",
                    case.name
                ),
                None => assert!(actual.is_err(), "Rust accepted {cpu}/{}", case.name),
            }
        }
    }
}

#[test]
#[ignore = "requires configured FS-UAE; focused string matrix with fresh Rust oracles"]
fn native_string_parity_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_STRING_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let filter = std::env::var("OPFORGE_STRING_FILTER").unwrap_or_default();
    let cpus = std::env::var("OPFORGE_STRING_CPUS").unwrap_or_else(|_| "68020,6502".into());
    let mut cases = Vec::new();
    for cpu in cpus.split(',').map(str::trim) {
        assert!(
            matches!(cpu, "68020" | "6502"),
            "unknown string fixture CPU {cpu}"
        );
        cases.extend(string_cases(cpu).into_iter().filter(|case| {
            filter.is_empty() || filter.split(',').any(|item| case.name.contains(item))
        }));
    }
    assert!(
        !cases.is_empty(),
        "string filter selected no cases: {filter}"
    );
    let packages = crate::native_package_build::test_family_packages(&["motorola68000", "mos6502"]);
    let files = packages
        .iter()
        .map(|(name, bytes)| OpforgeNativeCliGuestFile {
            relative_path: name,
            bytes,
        })
        .collect::<Vec<_>>();
    native_source_cases::run_source_language_batch_with_packages(&root, &image, &cases, 32, &files);
}
