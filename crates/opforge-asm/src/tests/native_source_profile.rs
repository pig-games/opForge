// SPDX-License-Identifier: GPL-3.0-or-later
//! Physical providers, not multiple modules in one source.
use super::native_iterable_loops::scratch;
use super::native_source_cases::{self, Case};

fn dotted() -> Vec<Case> {
    let source = ".module data\n.cpu 68020\n.pub\n.statement ROW.B List<expr>:items\n .byte .checked(.items)\n.endstatement\n.statement ROW.W List<expr>:items\n .word .checked(.items)\n.endstatement\n.priv\n.statement HIDDEN.B\n .byte 1\n.endstatement\n.endmodule\n";
    let mut cases = Vec::new();
    for (name, selection, call, expected) in [
        (
            "selected",
            "(ROW.B,ROW.W)",
            " ROW.B 1,2\n ROW.W $0304",
            true,
        ),
        (
            "aliased",
            "(ROW.B,ROW.W as Words)",
            " ROW.B 1,2\n Words $0304",
            true,
        ),
        ("wildcard", "(*)", " ROW.B 1,2\n ROW.W $0304", true),
        ("qualified", "as d", " d.ROW.B 1,2\n d.ROW.W $0304", true),
        ("hidden", "(HIDDEN.B)", " HIDDEN.B", false),
        ("unselected", "as d", " ROW.B 1,2", false),
        ("unknown", "(MISSING.B)", " .byte 1", false),
    ] {
        cases.push(Case {
            name: name.into(),
            cpu: "68020".into(),
            files: vec![
                (
                    "entry.asm",
                    format!(".module app\n.cpu 68020\n.use data {selection}\n{call}\n.endmodule\n"),
                ),
                ("data.i", source.into()),
            ],
            expected: expected.then(|| vec![1, 2, 3, 4]),
        });
    }
    // A dotted statement is also an ordinary user keyword outside a profile.
    for keyword in ["AB.B", "DC.B", "ROW.B"] {
        let entry =
            format!(".module app\n.cpu 68020\n.use data ({keyword})\n {keyword} 1\n.endmodule\n");
        cases.push(Case {
            name: format!("single-{keyword}"),
            cpu: "68020".into(),
            files: vec![
                ("entry.asm", entry),
                ("data.i", source.replace("ROW.B", keyword)),
            ],
            expected: Some(vec![1]),
        });
    }
    let entry = ".module app\n.cpu 68020\n.use data (*)\n .byte 1\n .emitValue 2\n .emitBlock 3\n.endmodule\n";
    let provider = ".module data\n.cpu 68020\n.pub\n.statement BYTE ident:field\n.field = SOFFSET\nSOFFSET := SOFFSET+1\n.endstatement\nemitValue .macro value\n .byte .value\n.endmacro\nemitBlock .segment value\n .byte .value\n.endsegment\n.endmodule\n";
    cases.push(Case {
        name: "wildcard-directives".into(),
        cpu: "68020".into(),
        files: vec![("entry.asm", entry.into()), ("data.i", provider.into())],
        expected: Some(vec![1, 2, 3]),
    });
    cases
}

fn guest(cases: &[Case]) {
    let (root, image) = native_source_cases::profile_guest_image();
    native_source_cases::run_source_language_batch(&root, &image, cases, 48);
}

#[test]
#[ignore = "requires FS-UAE"]
fn dotted_providers_fs_uae() {
    guest(&dotted());
}

const MOT: &str = include_str!("../../../../support/compat/mot.i");

fn mot_case(name: &str, body: &str, expected: Option<&[u8]>) -> Case {
    Case {
        name: name.into(),
        cpu: "68020".into(),
        files: vec![
            (
                "entry.asm",
                format!(".syntax mot\n.module app\n.cpu 68020\n{body}\n.endmodule\n"),
            ),
            ("mot.i", MOT.into()),
        ],
        expected: expected.map(Vec::from),
    }
}

fn mot() -> Vec<Case> {
    let mut cases = vec![
        mot_case(
            "automatic",
            " DC.B \"ab\",$a0\n EVEN\n DC.W -1,2\n DC.L $89abcdef",
            Some(&[97, 98, 160, 0, 255, 255, 0, 2, 137, 171, 205, 239]),
        ),
        mot_case(
            "filled",
            " DCB.B 3,$42\n CNOP 0,4\n DCB.W 1,$0102\n DS.L 1",
            Some(&[66, 66, 66, 0, 1, 2, 0, 0, 0, 0]),
        ),
        mot_case(
            "wildcard-mot",
            " .use compat.mot (*)\n DC.B 1\n EVEN",
            Some(&[1, 0]),
        ),
        mot_case(
            "rename",
            " .use compat.mot (DC.B as Bytes)\n Bytes 3,4\n DC.W $0102",
            Some(&[3, 4, 1, 2]),
        ),
        mot_case("unaligned", " DC.B 1\n DC.W 2", None),
        mot_case(
            "private-guards",
            "MotRequireEven .segment operation\n .error \"caller helper\"\n.endsegment\nstart: DC.W 1\n DC.L 2\n DCB.W 1\n DCB.L 1\n DS.W 1\n DS.L 1\n DC.B start",
            Some(&[0, 1, 0, 0, 0, 2, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]),
        ),
        mot_case(
            "private-fields",
            "MotField .segment field, amount\n .error \"caller helper\"\n.endsegment\n STRUCTURE base,1\n UBYTE first\n WORD second\n APTR third\n STRUCT last,3\n LABEL total\n DC.B first,second,third,last,total",
            Some(&[1, 2, 4, 8, 11]),
        ),
        mot_case("hidden-field", " EVEN\n .MotField hidden,4", None),
        mot_case(
            "coexist",
            " .use compat.mot (EVEN)\n DC.B 1\n EVEN\n move.l d0,d1",
            Some(&[1, 0, 0x22, 0]),
        ),
        mot_case("one", " DC.B 1", Some(&[1])),
        mot_case(
            "bytes",
            " .use compat.mot (DC.B as Bytes)\n Bytes 1",
            Some(&[1]),
        ),
        mot_case(
            "fill-alias",
            " .use compat.mot (DC.B as FILL)\n FILL 1",
            Some(&[1]),
        ),
        mot_case("ordinary", " .byte 1\n EVEN\n .word 2", Some(&[1, 0, 0, 2])),
        mot_case("qual", " .use compat.mot as m\n m.DC.B 1", Some(&[1])),
        mot_case(
            "selected-mot",
            " .use compat.mot (DC.B)\n DC.B 1",
            Some(&[1]),
        ),
        mot_case("bad-duplicate", " .syntax opforge\n .byte 2", None),
    ];
    for (name, body) in [
        ("alias-count", " .use compat.mot (DCB.B as Pad)\n Pad 0,7"),
        ("qualified-count", " .use compat.mot as m\n m.DCB.B 1+1,7"),
        ("alias-cnop", " .use compat.mot (CNOP as Round)\n Round 0,8"),
        ("wrong-name", " .use compat.mot (DC.B as DC.W)\n DC.W 1"),
        ("space", " DCB.W 1, 2"),
        ("ds-zero", " DS.B 0"),
        ("value-width", " DCB.B 1,256"),
        ("expression", " DC.B 1*2"),
        ("label-even", " .byte 1\n here: EVEN"),
        ("path", " INCLUDE \"../input.i\""),
        ("implicit-padding", " .byte 1\n DC.W 2"),
        ("assign", " INCBIN \"Work:entry.asm\""),
        ("neg-count", " DCB.L -1,0"),
        ("word-string", " DC.W \"AB\""),
        ("str-escape", r#" DC.B "a\b""#),
        ("cnop-padding", " .byte 1\n CNOP 0,4"),
    ] {
        cases.push(mot_case(name, body, None));
    }
    let mut disabled = mot_case("disabled", " .use compat.mot as m\n m.DC.B 1", None);
    disabled.files[0].1 = disabled.files[0].1.replace(".syntax mot\n", "");
    cases.push(disabled);
    let mut fake = mot_case(
        "changed",
        " .use compat.mot (DC.W as Words)\n Words 1",
        None,
    );
    fake.files[1].1 = MOT.replace(".word .checked(.values)", ".word 42");
    cases.push(fake);
    let mut other = mot_case("wrong-cpu", " .use compat.mot as m\n m.DCB.B 1", None);
    other.files[0].1 = other.files[0].1.replace("68020", "6502");
    other.cpu = "6502".into();
    cases.push(other);
    let mut binary = mot_case("binary", " INCBIN \"asset.bin\"", Some(b"1234"));
    binary.files.push(("asset.bin", "1234".into()));
    cases.push(binary);
    let mut nested = mot_case("binary-nested", " INCLUDE \"parts/child.i\"", Some(b"1234"));
    nested.files.extend([
        (
            "parts/child.i",
            ".syntax mot\n INCBIN \"asset.bin\"\n".into(),
        ),
        ("parts/asset.bin", "1234".into()),
        ("asset.bin", "wrong".into()),
    ]);
    cases.push(nested);
    let mut plain = mot_case(
        "other-family",
        " .statement Custom byte:n\n .byte .n\n .endstatement\n Custom 42",
        Some(&[42]),
    );
    plain.files[0].1 = plain.files[0].1.replace("68020", "6502");
    plain.files.truncate(1);
    plain.cpu = "6502".into();
    cases.push(plain);
    cases.push(mot_case(
        "reserved-alias",
        " .use compat.mot (DC.B as XDEF)\n XDEF 1",
        None,
    ));
    cases.push(mot_case(
        "symbol",
        "base: DC.B 1,2\n DC.W base+2\n DC.L base+4",
        Some(&[1, 2, 0, 2, 0, 0, 0, 4]),
    ));
    cases.push(mot_case(
        "little",
        " dc.b \"a;b\", 0 ; comment\n even\n dc.w $1234",
        Some(&[97, 59, 98, 0, 18, 52]),
    ));
    cases.push(mot_case(
        "switch",
        " DCB.B 2,1\n .cpu 6502\n DCB.B 2,1",
        None,
    ));
    cases.push(mot_case(
        "shadow",
        " .statement Fake byte:value\n .byte .value\n .endstatement\n Fake 42\n DC.B 1",
        Some(&[42, 1]),
    ));
    let mut mixed = mot_case(
        "mixed",
        " INCLUDE \"inner.i\"\n DC.B 4",
        Some(&[1, 2, 3, 4]),
    );
    mixed.files.extend([
        (
            "inner.i",
            "; converted\n.syntax opforge\n .byte 1\n .include \"leaf.i\"\n .byte 3\n".into(),
        ),
        ("leaf.i", ".syntax mot\n DC.B 2\n".into()),
    ]);
    cases.push(mixed);
    let mut implicit = mot_case("implicit", "", Some(&[1, 0]));
    implicit.files[0].1 = "; comment\n.syntax mot\n.cpu 68020\n DC.B 1\n EVEN\n".into();
    cases.push(implicit);
    for (name, src) in [
        ("bad-late", ".cpu 68020\n .byte 1\n .syntax mot\n"),
        ("bad-header", ".syntax unknown\n.cpu 68020\n .byte 2\n"),
    ] {
        let mut bad = mot_case(name, "", None);
        bad.files[0].1 = src.into();
        cases.push(bad);
    }
    cases
}
#[test]
#[ignore = "requires FS-UAE"]
fn native_mot_fs_uae() {
    guest(&mot());
}

#[test]
fn profile_desktop_oracles() {
    for case in dotted().into_iter().chain(mot()) {
        let output = super::native_active_includes::oracle_result(&scratch().0, &case.files);
        assert_eq!(
            output.as_ref().ok(),
            case.expected.as_ref(),
            "{}: {output:?}",
            case.name
        );
    }
}
#[test]
fn provider_fingerprint() {
    // Same pair as opforge.platform.digest, over the complete module body.
    let normalized = MOT.replace("\r\n", "\n");
    let (_, source) = normalized.split_once(".syntax opforge\n").unwrap();
    let mut a = 0x811c9dc5u32;
    let mut b = 0x9e3779b9u32;
    for byte in source.bytes().map(u32::from) {
        a = (a ^ byte).wrapping_mul(16777619);
        b = (b ^ byte).rotate_right(5).wrapping_add(a);
    }
    let review = include_str!("../../../../native/motorola68000/amigaos/packages/source_review.i");
    assert!(
        review.contains(&format!("#${a:08x}, 4(a1)"))
            && review.contains(&format!("#${b:08x}, 8(a1)")),
        "review mot.i changes and update both fingerprints to {a:08x} {b:08x}"
    );
}

#[test]
fn shared_rule_vocabulary() {
    let rules = include_str!("../../../opforge-families/src/m68k/mot_rules.tsv");
    let native =
        include_str!("../../../../native/motorola68000/amigaos/packages/source_import.asm");
    // The binary operand scanner addresses the spelling inside this rule directly.
    let native = native.replace("\nBinaryKeyword\t.byte ", ", ");
    for name in rules
        .lines()
        .filter_map(|line| line.split_once('\t').map(|pair| pair.0))
        .filter(|n| !n.starts_with('@'))
    {
        assert!(
            native.contains(&format!(", {}, \"{name}\"", name.len())),
            "missing native spelling or reservation for {name}"
        );
    }
    let selection = native
        .lines()
        .find(|line| line.starts_with("ImportNames"))
        .unwrap()
        .split('"')
        .nth(1)
        .unwrap();
    for keyword in selection.split(',') {
        assert!(
            MOT.lines()
                .any(|line| line.split_whitespace().take(2).eq([".statement", keyword])),
            "{keyword}"
        );
        assert!(
            rules.lines().any(|line| line
                .split('\t')
                .next()
                .unwrap()
                .eq_ignore_ascii_case(keyword)),
            "{keyword}"
        );
    }
}

#[test]
#[ignore = "requires FS-UAE"]
fn profile_library_path_fs_uae() {
    // The project contains no provider and no explicit import. Library assets
    // must not replace the identically named files beside the call.
    let mut case = mot_case(
        "profile-library",
        " INCLUDE \"rows.i\"\n INCBIN \"asset.bin\"",
        Some(b"AB"),
    );
    case.files[1].0 = "library/mot.i";
    case.files.extend([
        ("rows.i", ".syntax mot\n DC.B $41\n".into()),
        ("asset.bin", "B".into()),
        ("library/rows.i", ".byte 0\n".into()),
        ("library/asset.bin", "wrong".into()),
    ]);
    let (root, image) = native_source_cases::profile_guest_image();
    native_source_cases::run_discovery_batch(&root, &image, &[case], 1);
}
