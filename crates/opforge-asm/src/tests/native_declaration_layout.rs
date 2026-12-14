// SPDX-License-Identifier: GPL-3.0-or-later
//! Unambiguous declarations are independent of indentation.
use super::native_source_cases::{self, Case};

fn cases() -> Vec<Case> {
    let mut cases = Vec::new();
    for cpu in ["68020", "6502"] {
        let mut add = |name: &str, body: &str, expected: Option<&[u8]>| {
            cases.push(Case {
                name: format!("declaration-{name}-{cpu}"),
                cpu: cpu.into(),
                files: vec![(
                    "entry.asm",
                    format!(".module main\n.cpu {cpu}\n{body}\n.endmodule\n"),
                )],
                expected: expected.map(Vec::from),
            });
        };
        add(
            "assign",
            "\tamount = 2\n    count := 3\n    count += amount\n    flag :?= 4\n    flag :?= 9\n .byte amount,count,flag",
            Some(&[2, 5, 4]),
        );
        add(
            "updates",
            "    idx := 2\n    idx *= 4\n    idx >>= 1\n    idx -= 1\n    idx ^= 1\n .byte idx",
            Some(&[2]),
        );
        add(
            "compact",
            "    count:=3\n    limit:?=2\n .byte count,limit",
            Some(&[3, 2]),
        );
        add(
            "named",
            "    val .const 5\n    idx .var 7\n    tmp .set 9\n .byte val,idx,tmp",
            Some(&[5, 7, 9]),
        );
        add(
            "label",
            " label: .byte 1\n    last:\n .byte last-label",
            Some(&[1, 1]),
        );
        add(
            "statement",
            " .statement PUT byte:n\n .byte .n\n .endstatement\n    mark: PUT 4\n .byte mark",
            Some(&[4, 0]),
        );
        add(
            "templates",
            "    Work .segment\n        result := 3\n    .endsegment\n    EmitOne .macro\n        .byte 7\n    .endmacro\n    .Work\n    .EmitOne\n    .byte result",
            Some(&[7, 3]),
        );
        add(
            "boolean",
            " .if (0)\n .byte 0\n .elseif (256)\n .byte 1\n .endif\n .if !(0)\n .byte 2\n .endif\n .if !(-1)\n .byte 3\n .endif\n .if ($ffffffff+1)\n .byte 4\n .endif",
            Some(&[1, 2, 4]),
        );
        add(
            "literal",
            " .statement TESTK i\"kind\" \",\" ident:name\n .byte .name\n .endstatement\nMixed = 7\n TESTK KiNd,Mixed",
            Some(&[7]),
        );
        add(
            "literal-exact",
            " .statement TESTK \"kind\"\n .byte 1\n .endstatement\n TESTK KiNd",
            None,
        );
        add(
            "literal-tie",
            " .statement TESTK i\"kind\"\n .byte 1\n .endstatement\n .statement TESTK \"kind\"\n .byte 2\n .endstatement\n TESTK kind",
            None,
        );
        add(
            "literal-separated",
            " .statement TESTK i \"kind\"\n .byte 1\n .endstatement\n TESTK kind",
            None,
        );
        add(
            "label-expr",
            " .statement BIND label:key expr:value\n   .key = .value\n .endstatement\nfirst BIND 2 + 3 * 4\n   second: BIND (first - 2)\n .byte first,second",
            Some(&[14, 12]),
        );
        add(
            "label-only",
            " .statement FLAG label:key\n   .key = 7\n .endstatement\nitem: FLAG\n .byte item",
            Some(&[7]),
        );
        add(
            "expr",
            " .statement SHOW expr:value\n .byte .value\n .endstatement\n SHOW 7+2",
            Some(&[9]),
        );
        add(
            "no-label",
            " .statement FLAG label:key\n .byte 1\n .endstatement\n FLAG",
            None,
        );
        add(
            "expr-list",
            " .statement SHOW expr:value\n .byte 1\n .endstatement\n SHOW 7,2",
            None,
        );
        add(
            "expr-broken",
            " .statement SHOW expr:value\n .byte 1\n .endstatement\n SHOW 7+",
            None,
        );
        add(
            "expr-string",
            " .statement SHOW expr:value\n .byte 1\n .endstatement\n SHOW \"abc\"",
            None,
        );
        add(
            "literal-uppercase",
            " .statement TESTK \"KiNd\"\n .byte 5\n .endstatement\n TESTK KiNd",
            Some(&[5]),
        );
        add("declared", " .if .declared(Zero)\n .byte 9\n .endif\nZero = 0\n .if (.declared(Zero) + .declared(Missing)) == 1\n .byte 1\n .endif\n .if 0\nignored = 1\n .endif\n .if !(.declared(ignored))\n .byte 2\n .endif\nhere:\n .if 0\n .byte 9\n .elseif .declared(here)\n .byte 3\n .endif", Some(&[1,2,3]));
        add("declared-template", " .statement TEST ident:key\n .if .declared(.key)\n .byte 7\n .endif\n .endstatement\n TEST item\nitem = 0\n TEST item", Some(&[7]));
        add(
            "declared-arg",
            " .if .declared(1+2)\n .byte 1\n .endif",
            None,
        );
        add("declared-segment", "check .segment key\n .if .declared(.key)\n .byte 5\n .endif\n .endsegment\n .check item\nitem := 0\n .check item", Some(&[5]));
        add("declared-macro", "check .macro key\n .if .declared(.key)\n .byte 6\n .endif\n .endmacro\n .check item\nitem := 0\n .check item", Some(&[6]));
        add("bare", "    unknown", None);
        add("constant", "    item = 1\n    item := 2", None);
        cases.push(Case {
            name: format!("declaration-import-{cpu}"),
            cpu: cpu.into(),
            files: vec![
                ("entry.asm", format!(".module main\n.cpu {cpu}\n.use helper(BIND as PUT)\nitem PUT 2+3\n .byte item\n.endmodule\n")),
                ("helper.s", ".pub\n .statement BIND label:key expr:value\n .key = .value\n .endstatement\n".into()),
            ],
            expected: Some(vec![5]),
        });
    }
    cases
}

#[test]
fn declaration_layout_desktop() {
    for case in cases() {
        native_source_cases::checked_oracle_with_args(&case, &[]);
    }
}

#[test]
#[ignore = "requires FS-UAE"]
fn declaration_layout_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    native_source_cases::run_source_language_batch(&root, &image, &cases(), 56);
}

// 512 useful rows fit the bounded declaration index. Explicit modules
// must not spend additional slots on unreachable filename fallbacks.
fn discovery_limit() -> Case {
    let unused = (0..510)
        .map(|i| format!(".module unused{i}\n.endmodule\n"))
        .collect::<String>();
    Case {
        name: "discovery-explicit-rows".into(),
        cpu: "68020".into(),
        files: vec![
            (
                "entry.asm",
                ".module main\n.cpu 68020\n.use helper (value)\n .byte value\n.endmodule\n".into(),
            ),
            ("names.i", unused),
            ("helper.s", ".pub\nvalue = 7\n".into()),
        ],
        expected: Some(vec![7]),
    }
}

#[test]
fn discovery_limit_desktop() {
    native_source_cases::checked_oracle_with_args(&discovery_limit(), &[]);
}

#[test]
#[ignore = "requires FS-UAE"]
fn discovery_limit_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    native_source_cases::run_source_language_batch(&root, &image, &[discovery_limit()], 1);
}
