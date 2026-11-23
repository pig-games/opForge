// SPDX-License-Identifier: GPL-3.0-or-later
//! C2 output checkpoint: each native artifact carries its fresh Rust CLI oracle.
use super::*;
use crate::native_package_build::{build_native_packages, EmbedSelection};
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};

const HUNK_BODY: &str = ".module main\n.cpu 68020\n.section code,kind=code\n move.l #payload,d0\n lea buffer,a0\n rts\n.endsection\n.section data,kind=data\npayload: .byte $12,$34,$56,$78\n.endsection\n.section bss,kind=bss\nbuffer: .res byte,12\n.endsection\n";
const PLACED_BODY: &str = ".module main\n.cpu 68020\n.region first,$1000,$1001\n.region second,$1002,$10ff\n.section code,kind=code\n.byte $11,$22\n.endsection\n.section data,kind=data\n.byte $33,$44\n.endsection\n.place code in first\n.place data in second\n";

struct OutputCase {
    name: &'static str,
    source: String,
    explicit_bin: bool,
    artifacts: Vec<(&'static str, Option<Vec<u8>>)>,
}

// Selected logical sources, not declaration count, own mapping conflicts.
fn geometry_logical_source(reopen: bool, references: Option<&str>) -> String {
    let second = if reopen { "code" } else { "Code" };
    let provider = format!(".module dep\n.cpu 68020\n.pub\n.section code,logical\nlower .block\n.byte $11\n.bend\n.endsection\n.section {second},logical\nupper .block\n.byte $22\n.bend\n.endsection\n.endmodule\n");
    match references {
        None => provider,
        Some(references) => format!(".module main\n.cpu 68020\n.region rom,$1000,$10ff\n.use dep (lower,upper) as d map {{ code -> app }}\n.section app\n.word {references}\n.endsection\n.place app in rom\n.output \"logical-result\",format=bin,sections=app\n.endmodule\n{provider}"),
    }
}

const ROOT_MAP: &str = ".mapfile \"layout.map\",symbols=none\n";
const ROOT_USES_HELPER: &str = ".module EnTrY\n.cpu 68020\n.use helper (item) as h\n.byte h.item\n";
const HELPER_BODY: &str = ".module helper\n.pub\nitem = 1\n";

fn root_provider_sources(name: &str) -> &'static [(&'static str, &'static str)] {
    match name {
        "map-geometry-root-separate-provider" => &[(
            "helper.asm",
            concat!(".module helper\n.pub\nitem = 1\n", ".endmodule\n"),
        )],
        "map-geometry-reject-separate-provider" => &[(
            "helper.asm",
            ".module helper\n.pub\nitem = 1\n.mapfile \"layout.map\",symbols=none\n.endmodule\n",
        )],
        _ => &[],
    }
}

const EXPORT_SECTIONS_BODY: &str = r#".module main
.cpu 68020
.region ram,$1000,$10ff
.section Code.Main
.word data_start
.byte $ea
.endsection
.section Data,kind=data,align=2
data_start: .byte 1,2,3
.endsection
.section Code.Main
.ds 2
.byte $ee
.endsection
.section Loose.Data,kind=data
.byte $42
.ds 2
.byte $43
.endsection
.section Empty
.endsection
.section zero,kind=bss
.res byte,4
.endsection
.pack in ram : Code.Main,Data,zero
.output "build/selected.bin",format=bin,sections=Code.Main,Data,contiguous=true
"#;

fn export_sections_cases() -> Vec<OutputCase> {
    let selected = vec![0x10, 0x06, 0xea, 0, 0, 0xee, 1, 2, 3];
    let code = vec![0x10, 0x06, 0xea, 0, 0, 0xee];
    let loose = vec![0x42, 0, 0, 0x43];
    let body = HUNK_BODY.replace(" move.l #payload,d0\n lea buffer,a0", " moveq #42,d0")
        + ".section Loose.Data,kind=data\n.byte $a1,$b2\n.endsection\n";
    let exports = ".exportsections dir=\"build/exact\",format=bin,include=bss\n.endmodule\n";
    let hunk_exports = vec![
        ("build/exact/Loose.Data.bin", Some(vec![0xa1, 0xb2])),
        ("build/exact/bss.bin", Some(vec![])),
        ("build/exact/code.bin", Some(vec![0x70, 0x2a, 0x4e, 0x75])),
        ("build/exact/data.bin", Some(vec![0x12, 0x34, 0x56, 0x78])),
    ];
    let mut hunk_outputs = hunk_exports.clone();
    hunk_outputs.push(("picked.hunk", None));
    vec![
        OutputCase {
            name: "export-sections-placement-and-padding",
            source: format!(
                "{EXPORT_SECTIONS_BODY}{}",
                concat!(
                    ".exportsections dir=\"build/default\",format=bin\n",
                    ".exportsections FORMAT=BIN,include=BSS,DIR=\"build/nested/all\"\n",
                    ".endmodule\n",
                )
            ),
            explicit_bin: false,
            artifacts: vec![
                ("build/selected.bin", Some(selected.clone())),
                ("build/default/Code.Main.bin", Some(code.clone())),
                ("build/default/Data.bin", Some(vec![1, 2, 3])),
                ("build/default/Empty.bin", Some(vec![])),
                ("build/default/Loose.Data.bin", Some(loose.clone())),
                ("build/nested/all/Code.Main.bin", Some(code)),
                ("build/nested/all/Data.bin", Some(vec![1, 2, 3])),
                ("build/nested/all/Empty.bin", Some(vec![])),
                ("build/nested/all/Loose.Data.bin", Some(loose)),
                ("build/nested/all/zero.bin", Some(vec![])),
            ],
        },
        OutputCase {
            name: "export-sections-absent-bin-control",
            source: format!("{EXPORT_SECTIONS_BODY}.endmodule\n"),
            explicit_bin: false,
            artifacts: vec![("build/selected.bin", Some(selected))],
        },
        OutputCase {
            name: "export-sections-source-hunk-selection",
            source: format!(
                "{body}.output \"picked.hunk\",format=hunk,sections=code,data,bss\n{exports}"
            ),
            explicit_bin: false,
            artifacts: hunk_outputs,
        },
        OutputCase {
            name: "export-sections-compiled-provider-hunk",
            source: HUNK_BODY
                .replace(".cpu 68020\n", ".cpu 68020\n.use provider (Value) as p\n")
                .replace(" rts\n.endsection", " rts\n.byte p.Value\n.endsection")
                + ".output \"selection.hunk\",format=hunk,sections=code,data,bss\n.exportsections dir=\"build\",format=bin\n.endmodule\n.module provider\n.cpu 68020\n.pub\nValue .const 7\n.section SideData,kind=data\n.byte $42,$43\n.endsection\n.endmodule\n",
            explicit_bin: false,
            artifacts: vec![
                ("selection.hunk", None),
                ("build/SideData.bin", Some(vec![0x42, 0x43])),
                ("build/code.bin", Some(vec![0x20, 0x3c, 0, 0, 0, 0, 0x41, 0xf9, 0, 0, 0, 0, 0x4e, 0x75, 7])),
                ("build/data.bin", Some(vec![0x12, 0x34, 0x56, 0x78])),
            ],
        },
        OutputCase {
            name: "export-sections-source-hunk-control",
            source: format!("{body}{exports}"),
            explicit_bin: false,
            artifacts: hunk_exports,
        },
    ]
}

fn output_cases() -> Vec<OutputCase> {
    let empty_map =
        b"Regions\nname start end used free align\n\nSections\nname base size kind region\n";
    let placed_map = b"Regions\nname start end used free align\nfirst 1000 1001 2 0 1\nsecond 1002 10FF 2 252 1\n\nSections\nname base size kind region\ncode 1000 2 code first\ndata 1002 2 data second\n";
    let gap = PLACED_BODY.replace("second,$1002", "second,$1004");
    let geometry = ".module main\n.cpu 68020\n.region rom,$1000,$10ff\n.section code\n.byte $11\n.endsection\n.section Code\n.byte $22,$33\n.endsection\n.place code in rom\n.place Code in rom\n";
    let selections = ".output \"lower-case\",format=bin,sections=code\n.output \"upper-case\",format=bin,sections=Code\n";
    let mut cases = vec![
        OutputCase {
            name: "map-symbols-file-derived-scope",
            source: ".cpu 68020\n.org $1000\nMiXeD: .byte $12\n.mapfile \"symbols.map\", symbols=all\n".into(),
            explicit_bin: true,
            artifacts: vec![
                ("explicit.bin", Some(vec![0x12])),
                ("symbols.map", Some(b"Regions\nname start end used free align\n\nSections\nname base size kind region\n\nSymbols\nname value visibility\nentry.MiXeD 1000 private\n".to_vec())),
            ],
        },
        OutputCase {
            name: "map-geometry-empty-default",
            source: ".cpu 68020\n.mapfile \"nested/empty.map\"\n".into(),
            explicit_bin: false,
            artifacts: vec![("nested/empty.map", Some(empty_map.to_vec()))],
        },
        OutputCase {
            name: "map-geometry-labeled",
            source: ".module main\n.cpu 68020\n.org $1000\nwhere: .mapfile \"layout.map\"\n.word where\n.endmodule\n".into(),
            explicit_bin: true,
            artifacts: vec![("explicit.bin", Some(vec![0x10, 0x00])), ("layout.map", Some(empty_map.to_vec()))],
        },
        OutputCase {
            name: "map-geometry-mutable-active",
            source: ".module main\n.cpu 68020\ngate .var 0\ngate += 1\n.if gate\n.mapfile \"layout.map\"\n.endif\n.endmodule\n".into(),
            explicit_bin: false,
            artifacts: vec![("layout.map", Some(empty_map.to_vec()))],
        },
        OutputCase {
            name: "map-geometry-mutable-inactive",
            source: ".module main\n.cpu 68020\ngate .var 1\ngate -= 1\n.if gate\n.mapfile \"inactive\",symbols=invalid\n.endif\n.endmodule\n".into(),
            explicit_bin: false,
            artifacts: vec![],
        },
        OutputCase {
            name: "map-geometry-placed-and-bin",
            source: format!("{PLACED_BODY}.mapfile \"first.map\"\n.mapfile \"nested/second.map\", symbols=none\n.endmodule\n"),
            explicit_bin: true,
            artifacts: vec![("explicit.bin", Some(vec![0x11, 0x22, 0x33, 0x44])), ("first.map", Some(placed_map.to_vec())), ("nested/second.map", Some(placed_map.to_vec()))],
        },
        OutputCase {
            name: "map-geometry-full-region-unplaced-bss",
            source: ".module main\n.cpu 68020\n.region RAM,0,$ffffffff\n.section Empty\n.endsection\n.section Space,kind=bss\n.res byte,4\n.endsection\n.mapfile \"layout.map\", symbols=none\n.endmodule\n".into(),
            explicit_bin: false,
            artifacts: vec![("layout.map", Some(b"Regions\nname start end used free align\nRAM 0000 FFFFFFFF 0 4294967296 1\n\nSections\nname base size kind region\nEmpty ---- 0 code -\nSpace ---- 4 bss -\n".to_vec()))],
        },
        OutputCase {
            name: "map-geometry-root-stem-preferred",
            source: format!("{HELPER_BODY}.endmodule\n{ROOT_USES_HELPER}{ROOT_MAP}.endmodule\n"),
            explicit_bin: false,
            artifacts: vec![("layout.map", Some(empty_map.to_vec()))],
        },
        OutputCase {
            name: "map-geometry-root-separate-provider",
            source: format!("{ROOT_USES_HELPER}{ROOT_MAP}.endmodule\n"),
            explicit_bin: false,
            artifacts: vec![("layout.map", Some(empty_map.to_vec()))],
        },
        OutputCase {
            name: "map-geometry-reached-logical",
            source: include_str!("../../fixtures/logical-selection/inactive-operand.asm")
                .replace(".output \"logical-result\",format=bin,sections=app", ".mapfile \"logical.map\"\n.output \"logical-result\",format=bin,sections=app"),
            explicit_bin: false,
            artifacts: vec![("logical.map", Some(b"Regions\nname start end used free align\nrom 1000 10FF 3 253 1\n\nSections\nname base size kind region\nCode ---- 0 code -\napp 1000 3 code rom\ncode ---- 1 code -\n".to_vec())), ("logical-result", Some(vec![0x10, 0x02, 0x11]))],
        },
        OutputCase {
            name: "map-geometry-inactive",
            source: ".module main\n.cpu 68020\n.if 0\n.mapfile \"inactive\", symbols=invalid\n.endif\n.byte 1\n.endmodule\n".into(),
            explicit_bin: false,
            artifacts: vec![],
        },
        OutputCase {
            name: "source-hunk-minimal",
            source: HUNK_BODY.replace(" move.l #payload,d0\n lea buffer,a0", " moveq #42,d0") + ".output \"minimal\",format=hunk,sections=code,data,bss\n.endmodule\n",
            explicit_bin: false,
            artifacts: vec![("minimal", None)],
        },
        OutputCase {
            name: "source-mapped-flat",
            source: ".module main\n.cpu 68020\n.region rom,$1000,$10ff\n.use dep (entry) as d map { code -> app_code }\n.section app_code\n.byte $22\n.word d.entry\n.byte $33\n.endsection\n.place app_code in rom\n.output \"mapped\",format=bin,sections=app_code\n.endmodule\n.module dep\n.cpu 68020\n.pub\n.section code,logical\n.byte $b0\nentry .block\n.byte $11\n.bend\nunused .block\n.byte $99\n.bend\n.byte $b1\n.endsection\n.endmodule\n".into(),
            explicit_bin: false,
            artifacts: vec![("mapped", Some(vec![0x22,0x10,0x05,0x33,0xb0,0x11,0xb1]))],
        },
        OutputCase {
            name: "source-hunk-relocations-bss",
            source: format!("{HUNK_BODY}.output \"literal-image\",format=hunk,sections=code,data,bss\n.endmodule\n"),
            explicit_bin: false,
            artifacts: vec![("literal-image", None)],
        },
        OutputCase {
            name: "source-multiple-hunks-literal-names",
            source: format!("{HUNK_BODY}.output \"first.image\",format=hunk,sections=code,data,bss\n.output \"second\",format=hunk,sections=code,data,bss\n.endmodule\n"),
            explicit_bin: false,
            artifacts: vec![("first.image", None), ("second", None)],
        },
        OutputCase {
            name: "source-placed-bin-literal-name",
            source: format!("{PLACED_BODY}.output \"plain-image\",format=bin,sections=code,data\n.endmodule\n"),
            explicit_bin: false,
            artifacts: vec![("plain-image", Some(vec![0x11, 0x22, 0x33, 0x44]))],
        },
        OutputCase {
            name: "source-nested-output-path",
            source: format!("{PLACED_BODY}.output \"nested/outputs/image\",format=bin,sections=code,data\n.endmodule\n"),
            explicit_bin: false,
            artifacts: vec![("nested/outputs/image", Some(vec![0x11, 0x22, 0x33, 0x44]))],
        },
        OutputCase {
            name: "source-placed-prg-literal-name",
            source: format!("{PLACED_BODY}.output \"program-image\",format=prg,sections=code,data\n.endmodule\n"),
            explicit_bin: false,
            artifacts: vec![("program-image", Some(vec![0x00, 0x10, 0x11, 0x22, 0x33, 0x44]))],
        },
        OutputCase {
            name: "explicit-bin-adds-source-bin",
            source: format!("{PLACED_BODY}.output \"source-image\",format=bin,sections=code,data\n.endmodule\n"),
            explicit_bin: true,
            artifacts: vec![("explicit.bin", Some(vec![0x11, 0x22, 0x33, 0x44])), ("source-image", Some(vec![0x11, 0x22, 0x33, 0x44]))],
        },
        OutputCase {
            name: "data-output-before-declarations",
            source: PLACED_BODY.replace(".region first", ".output \"data-only\",format=bin,sections=data\n.region first") + ".endmodule\n",
            explicit_bin: false,
            artifacts: vec![("data-only", Some(vec![0x33, 0x44]))],
        },
        OutputCase {
            name: "inactive-invalid-output",
            source: ".module main\n.cpu 68020\n.if 0\n.output \"inactive\",format=invalid,sections=missing\n.endif\n.byte $12\n.endmodule\n".into(),
            explicit_bin: false,
            artifacts: vec![],
        },
        OutputCase {
            name: "output-free-validation",
            source: ".module main\n.cpu 68020\n.byte $12,$34\n.endmodule\n".into(),
            explicit_bin: false,
            artifacts: vec![],
        },
    ];
    cases.push(OutputCase {
        name: "placement-cli-unplaced-bin",
        source: ".module main\n.cpu 68020\n.section code\n.byte $11,$22\n.endsection\n.endmodule\n"
            .into(),
        explicit_bin: true,
        artifacts: vec![("explicit.bin", Some(vec![]))],
    });
    cases.push(OutputCase {
        name: "placement-source-selected-only",
        source: PLACED_BODY.replace(".place data in second\n", "")
            + ".output \"chosen\",format=bin,sections=code\n.endmodule\n",
        explicit_bin: false,
        artifacts: vec![("chosen", Some(vec![0x11, 0x22]))],
    });
    for (name, source) in [
        ("geometry-case-output-selection", format!("{geometry}{selections}.endmodule\n")),
        ("geometry-case-output-quoted", format!("{geometry}{}.endmodule\n", selections.replace("sections=code", "sections=\" code \"").replace("sections=Code", "sections=\" Code \""))),
        ("geometry-case-macro-regions", format!("{}{selections}.endmodule\n", geometry.replace(".region rom,$1000,$10ff", "REGIONS .macro\n.region rom,$1000,$1000\n.region ROM,$1001,$10ff\n.endmacro\n.REGIONS").replace(".place Code in rom", ".place Code in ROM"))),
        ("geometry-case-output-forward", geometry.replace(".region rom", &format!("{selections}.region rom")) + ".endmodule\n"),
        ("geometry-case-macro-fixed", format!(".module main\n.cpu 68020\n.region rom,$1000,$10ff\nMAKE .macro\n.section code\n.byte $11\n.endsection\n.section Code\n.byte $22,$33\n.endsection\n.endmacro\n.MAKE\n.place code in rom\n.place Code in rom\n{selections}.endmodule\n")),
        ("geometry-case-macro-substituted", format!(".module main\n.cpu 68020\n.region rom,$1000,$10ff\nMAKE .macro target,value\n.section .target\n.byte .value\n.endsection\n.endmacro\n.MAKE code,$11\n.MAKE Code,$22\n.section Code\n.byte $33\n.endsection\n.place code in rom\n.place Code in rom\n{selections}.endmodule\n")),
        ("geometry-case-import-map", ".module main\n.cpu 68020\n.region rom,$1000,$10ff\n.use dep (lower,upper) as d map { lower_code -> App_lower, upper_code -> app_upper }\n.section App_lower\n.word d.lower\n.endsection\n.section app_upper\n.word d.upper\n.endsection\n.place App_lower in rom\n.place app_upper in rom\n.output \"lower-case\",format=bin,sections=App_lower\n.output \"upper-case\",format=bin,sections=app_upper\n.endmodule\n.module dep\n.cpu 68020\n.pub\n.section lower_code,logical\nlower .block\n.byte $11\n.bend\n.endsection\n.section upper_code,logical\nupper .block\n.byte $22,$33\n.bend\n.endsection\n.endmodule\n".to_owned()),
    ] {
        let (lower, upper) = if name == "geometry-case-import-map" {
            (vec![0x10, 0x02, 0x11], vec![0x10, 0x05, 0x22, 0x33])
        } else { (vec![0x11], vec![0x22, 0x33]) };
        cases.push(OutputCase { name, source, explicit_bin: false, artifacts: vec![("lower-case", Some(lower)), ("upper-case", Some(upper))] });
    }
    let mapped = cases
        .iter()
        .find(|case| case.name == "geometry-case-import-map")
        .unwrap()
        .source
        .clone();
    cases.push(OutputCase {
        name: "geometry-case-import-map-renamed",
        source: mapped.replace("App_lower", "lower_app"),
        explicit_bin: false,
        artifacts: vec![
            ("lower-case", Some(vec![0x10, 0x02, 0x11])),
            ("upper-case", Some(vec![0x10, 0x05, 0x22, 0x33])),
        ],
    });
    cases.push(OutputCase {
        name: "geometry-case-import-map-no-comma",
        source: mapped.replace("App_lower, upper_code", "App_lower upper_code"),
        explicit_bin: false,
        artifacts: vec![
            ("lower-case", Some(vec![0x10, 0x02, 0x11])),
            ("upper-case", Some(vec![0x10, 0x05, 0x22, 0x33])),
        ],
    });
    for (name, params) in [
        ("geometry-case-import-map-parameter", "with (VALUE=3+4)"),
        (
            "geometry-case-import-map-struct-parameter",
            "with (VALUE=map{value:7})",
        ),
    ] {
        let source = mapped
            .replace("as d map", &format!("as d {params} map"))
            .replace(".byte $11", ".byte $11+VALUE-7");
        let source = if name == "geometry-case-import-map-struct-parameter" {
            source
                .replacen(
                    ".region rom",
                    "map .struct\nvalue .byte ?\n.endstruct\n.region rom",
                    1,
                )
                .replace("$11+VALUE-7", "$11+VALUE.value-7")
        } else {
            source
        };
        cases.push(OutputCase {
            name,
            source,
            explicit_bin: false,
            artifacts: vec![
                ("lower-case", Some(vec![0x10, 0x02, 0x11])),
                ("upper-case", Some(vec![0x10, 0x05, 0x22, 0x33])),
            ],
        });
    }
    for (name, count) in [
        ("geometry-case-import-map-three", 3u8),
        ("geometry-case-import-map-four", 4u8),
    ] {
        let entries = (0..count)
            .map(|i| format!("entry{i}"))
            .collect::<Vec<_>>()
            .join(",");
        let maps = (0..count)
            .map(|i| format!("logical{i} -> App{i}"))
            .collect::<Vec<_>>()
            .join(",");
        let sections = (0..count)
            .map(|i| format!("App{i}"))
            .collect::<Vec<_>>()
            .join(",");
        let mut source = format!(".module main\n.cpu 68020\n.region rom,$1000,$10ff\n.use dep ({entries}) as d map {{ {maps} }}\n");
        let mut expected = Vec::new();
        for i in 0..count {
            source.push_str(&format!(
                ".section App{i}\n.word d.entry{i}\n.endsection\n.place App{i} in rom\n"
            ));
            expected.extend_from_slice(&[0x10, 2 + 3 * i, 0x11 + i]);
        }
        source.push_str(&format!(".output \"mapped-list\",format=bin,sections={sections}\n.endmodule\n.module dep\n.cpu 68020\n.pub\n"));
        for i in 0..count {
            source.push_str(&format!(
                ".section logical{i},logical\nentry{i} .block\n.byte {}\n.bend\n.endsection\n",
                0x11 + i
            ));
        }
        source.push_str(".endmodule\n");
        cases.push(OutputCase {
            name,
            source,
            explicit_bin: false,
            artifacts: vec![("mapped-list", Some(expected))],
        });
    }
    cases.push(OutputCase {
        name: "geometry-case-import-single",
        source: ".module main\n.cpu 68020\n.region rom,$1000,$10ff\n.use dep (entry) as d map { code -> App }\n.section App\n.word d.entry\n.endsection\n.place App in rom\n.output \"upper-case\",format=bin,sections=App\n.endmodule\n.module dep\n.cpu 68020\n.pub\n.section code,logical\nentry .block\n.byte $11\n.bend\n.endsection\n.endmodule\n".to_owned(),
        explicit_bin: false,
        artifacts: vec![("upper-case", Some(vec![0x10, 0x02, 0x11]))],
    });
    cases.push(OutputCase {
        name: "geometry-case-import-single-lower",
        source: cases
            .iter()
            .find(|case| case.name == "geometry-case-import-single")
            .unwrap()
            .source
            .replace("App", "app"),
        explicit_bin: false,
        artifacts: vec![("upper-case", Some(vec![0x10, 0x02, 0x11]))],
    });
    for (name, reopen, references, expected) in [
        (
            "geometry-logical-lower-only",
            false,
            Some("d.lower"),
            Some(vec![0x10, 0x02, 0x11]),
        ),
        (
            "geometry-logical-upper-only",
            false,
            Some("d.upper"),
            Some(vec![0x10, 0x02, 0x22]),
        ),
        (
            "geometry-logical-reopen-mapped",
            true,
            Some("d.lower,d.upper"),
            Some(vec![0x10, 0x04, 0x10, 0x05, 0x11, 0x22]),
        ),
        ("geometry-logical-unmapped", false, None, None),
        ("geometry-logical-reopen-unmapped", true, None, None),
    ] {
        cases.push(OutputCase {
            name,
            source: geometry_logical_source(reopen, references),
            explicit_bin: false,
            artifacts: expected
                .map(|bytes| vec![("logical-result", Some(bytes))])
                .unwrap_or_default(),
        });
    }
    for (name, references) in [
        (
            "geometry-logical-reopen-data-mapped",
            Some("d.lower,d.upper"),
        ),
        ("geometry-logical-reopen-data-unmapped", None),
    ] {
        cases.push(OutputCase {
            name,
            source: geometry_logical_source(true, references)
                .replace(
                    ".section code,logical",
                    ".section code,kind=data,align=1,logical",
                )
                .replace(".section app\n", ".section app,kind=data\n"),
            explicit_bin: false,
            artifacts: if references.is_some() {
                vec![(
                    "logical-result",
                    Some(vec![0x10, 0x04, 0x10, 0x05, 0x11, 0x22]),
                )]
            } else {
                vec![]
            },
        });
    }
    // These controls distinguish reached addresses from retained block storage.
    for (name, source, expected) in [
        (
            "selection-inactive-operand",
            include_str!("../../fixtures/logical-selection/inactive-operand.asm"),
            vec![0x10, 0x02, 0x11],
        ),
        (
            "selection-default-map",
            include_str!("../../fixtures/logical-selection/default-map.asm"),
            vec![0x11, 0x10, 0x00],
        ),
        (
            "selection-scalar-only",
            include_str!("../../fixtures/logical-selection/scalar-only.asm"),
            vec![0x00, 0x07, 0x22],
        ),
        (
            "selection-same-id-conditional-label-0",
            include_str!("../../fixtures/logical-selection/same-id-conditional-label-0.asm"),
            vec![0x10, 0x02, 0x22],
        ),
        (
            "selection-same-id-conditional-label-1",
            include_str!("../../fixtures/logical-selection/same-id-conditional-label-1.asm"),
            vec![0x10, 0x02, 0x11],
        ),
        (
            "selection-same-owner-address-candidate-0",
            include_str!("../../fixtures/logical-selection/same-owner-address-candidate-0.asm"),
            vec![0x00, 0x07, 0x11],
        ),
        (
            "selection-inactive-importer",
            include_str!("../../fixtures/logical-selection/inactive-importer.asm"),
            vec![0x10, 0x02, 0x10, 0x04, 0x11],
        ),
        (
            "selection-internal-provider-reference",
            include_str!("../../fixtures/logical-selection/internal-provider-reference.asm"),
            vec![0x10, 0x02, 0x10, 0x04, 0x10, 0x06, 0x22],
        ),
        (
            "selection-same-root-importers",
            include_str!("../../fixtures/logical-selection/same-root-importers.asm"),
            vec![0x10, 0x02, 0x10, 0x06, 0x10, 0x06, 0x11],
        ),
        (
            "selection-same-root-importers-reversed",
            include_str!("../../fixtures/logical-selection/same-root-importers-reversed.asm"),
            vec![0x10, 0x02, 0x10, 0x06, 0x10, 0x06, 0x11],
        ),
        (
            "selection-same-root-imports-reversed",
            include_str!("../../fixtures/logical-selection/same-root-imports-reversed.asm"),
            vec![0x10, 0x02, 0x10, 0x04, 0x11, 0x10, 0x04],
        ),
    ] {
        cases.push(OutputCase {
            name,
            source: source.into(),
            explicit_bin: false,
            artifacts: vec![("logical-result", Some(expected))],
        });
    }
    cases.push(OutputCase {
        name: "selection-folded-target-no-append",
        source: include_str!("../../fixtures/logical-selection/default-map.asm")
            .replace("as d\n", "as d map { code -> CODE }\n")
            .replace(".section code\n", ".section CODE\n")
            .replace(".place code ", ".place CODE ")
            .replace("sections=code", "sections=CODE"),
        explicit_bin: false,
        artifacts: vec![("logical-result", Some(vec![0, 0]))],
    });
    let unmapped = geometry_logical_source(false, None);
    for (name, concrete, placed) in [
        ("geometry-logical-unmapped-concrete-control", true, false),
        ("geometry-logical-unmapped-placed-control", false, true),
        (
            "geometry-logical-unmapped-concrete-placed-control",
            true,
            true,
        ),
    ] {
        let mut source = if concrete {
            unmapped.replace(",logical", "")
        } else {
            unmapped.clone()
        };
        if placed {
            source = source
                .replace(".pub\n", ".region rom,0,$ff\n.pub\n")
                .replace(
                    ".endmodule\n",
                    ".place code in rom\n.place Code in rom\n.endmodule\n",
                );
        }
        cases.push(OutputCase {
            name,
            source,
            explicit_bin: false,
            artifacts: vec![],
        });
    }
    // Storage retained outside a block is not itself a reached address.
    cases.push(OutputCase {
        name: "geometry-logical-unowned-unreached",
        source: geometry_logical_source(false, Some("d.lower"))
            .replace("upper .block\n.byte $22\n.bend", "upper: .byte $22"),
        explicit_bin: false,
        artifacts: vec![("logical-result", Some(vec![0x10, 0x02, 0x11]))],
    });
    for (name, body, options, expected) in [
        (
            "flat-options-contiguous-true",
            PLACED_BODY.to_string(),
            "contiguous=yes",
            vec![0x11, 0x22, 0x33, 0x44],
        ),
        (
            "flat-options-concatenate-gap",
            gap.clone(),
            "contiguous=false",
            vec![0x11, 0x22, 0x33, 0x44],
        ),
        (
            "flat-options-image-fill",
            gap.clone(),
            "image=\"$0ffe..$1007\",fill=$a5",
            vec![0xa5, 0xa5, 0x11, 0x22, 0xa5, 0xa5, 0x33, 0x44, 0xa5, 0xa5],
        ),
        (
            "flat-options-quoted-values",
            gap.clone(),
            "image=\" \u{a0}$_0f_f_e \u{2003}.. 1007h \u{3000}\",fill=\"A5H\",contiguous=\"YeS\"",
            vec![0xa5, 0xa5, 0x11, 0x22, 0xa5, 0xa5, 0x33, 0x44, 0xa5, 0xa5],
        ),
        (
            "flat-options-image-zero",
            gap.clone(),
            "fill=0,image=\"$1000..$1005\",contiguous=true",
            vec![0x11, 0x22, 0, 0, 0x33, 0x44],
        ),
        (
            "flat-options-sorted-selection",
            gap.clone(),
            "contiguous=0",
            vec![0x11, 0x22, 0x33, 0x44],
        ),
    ] {
        let selection = if name == "flat-options-sorted-selection" {
            "data,code"
        } else {
            "code,data"
        };
        cases.push(OutputCase {
            name,
            source: format!("{body}.output \"flat-result\",format=bin,sections={selection},{options}\n.endmodule\n"),
            explicit_bin: false,
            artifacts: vec![("flat-result", Some(expected))],
        });
    }
    for (name, body, format, options, expected) in [
        ("flat-options-prg-image-load", gap.clone(), "prg", "image=\"$0ffe..$1007\",fill=0", vec![0,0x10,0,0,0x11,0x22,0,0,0x33,0x44,0,0]),
        ("flat-options-prg-load-override", gap.clone(), "prg", "contiguous=no,loadaddr=$0801", vec![1,8,0x11,0x22,0x33,0x44]),
        ("flat-options-bss-empty-image", ".module main\n.cpu 68020\n.region rom,$1000,$10ff\n.section empty,kind=data\n.endsection\n.section bss,kind=bss\n.res byte,4\n.endsection\n.place empty in rom\n.place bss in rom\n".into(), "bin", "image=\"$1000..$1003\",fill=$ff", vec![255;4]),
        ("flat-options-high-image", ".module main\n.cpu 68020\n.region tail,$fffffffd,$ffffffff\n.section code,kind=code\n.byte $11,$22\n.endsection\n.place code in tail\n".into(), "bin", "image=\"$fffffffc..$ffffffff\",fill=$ff", vec![255,0x11,0x22,255]),
    ] {
        let selection = if name == "flat-options-bss-empty-image" { "bss,empty" } else if name == "flat-options-high-image" { "code" } else { "code,data" };
        cases.push(OutputCase { name, source: format!("{body}.output \"flat-result\",format={format},sections={selection},{options}\n.endmodule\n"), explicit_bin: false, artifacts: vec![("flat-result", Some(expected))] });
    }
    for (name, options) in [
        (
            "flat-options-format-last",
            "sections=data,code,contiguous=false,format=bin",
        ),
        (
            "flat-options-format-middle",
            "contiguous=false,format=bin,sections=data,code",
        ),
    ] {
        cases.push(OutputCase {
            name,
            source: format!("{gap}.output \"flat-result\",{options}\n.endmodule\n"),
            explicit_bin: false,
            artifacts: vec![("flat-result", Some(vec![0x11, 0x22, 0x33, 0x44]))],
        });
    }
    for (name, directive) in [
        (
            "flat-options-grouped-path",
            ".output (\"flat-result\"),format=bin,sections=code,data",
        ),
        (
            "flat-options-labeled-output",
            "result_label .output \"flat-result\",format=bin,sections=code,data",
        ),
        (
            "flat-options-grouped-key",
            ".output \"flat-result\",(format)=bin,sections=code,data",
        ),
        (
            "flat-options-grouped-option",
            ".output \"flat-result\",(format=bin),sections=code,data",
        ),
    ] {
        cases.push(OutputCase {
            name,
            source: format!("{PLACED_BODY}{directive}\n.endmodule\n"),
            explicit_bin: false,
            artifacts: vec![("flat-result", Some(vec![0x11, 0x22, 0x33, 0x44]))],
        });
    }
    cases.push(OutputCase {
        name: "flat-options-referenced-output-label",
        source: ".module main\n.cpu 68020\n.region rom,$1000,$10ff\n.section code,kind=code\n.byte $11,$22\nresult_label .output \"flat-result\",format=bin,sections=code\n.word result_label\n.endsection\n.place code in rom\n.endmodule\n".into(),
        explicit_bin: false,
        artifacts: vec![("flat-result",Some(vec![0x11,0x22,0x10,0x02]))],
    });
    cases.push(OutputCase {
        name: "flat-options-inside-label-control",
        source: ".module main\n.cpu 68020\n.region rom,$1000,$10ff\n.section code,kind=code\n.byte $11,$22\nresult_label:\n.word result_label\n.endsection\n.place code in rom\n.output \"flat-result\",format=bin,sections=code\n.endmodule\n".into(),
        explicit_bin: false,
        artifacts: vec![("flat-result", Some(vec![0x11, 0x22, 0x10, 0x02]))],
    });
    for (name, ending) in [
        (
            "flat-options-outside-label-control",
            "outside_label:\n.output \"flat-result\",format=bin,sections=code",
        ),
        (
            "flat-options-outside-output-label",
            "outside_label .output \"flat-result\",format=bin,sections=code",
        ),
    ] {
        cases.push(OutputCase {
            name,
            source: format!(".module main\n.cpu 68020\n.region rom,$1000,$10ff\n.section code,kind=code\n.byte $11,$22\n.word outside_label\n.endsection\n.place code in rom\n{ending}\n.endmodule\n"),
            explicit_bin: false,
            artifacts: vec![("flat-result",Some(vec![0x11,0x22,0,0]))],
        });
    }
    cases.push(OutputCase {
        name: "flat-options-exact-256",
        source: format!("{PLACED_BODY}.output \"dddddddddddddd/dddddddddddddd/dddddddddddddd/dddddddddddddd/dddddddddddddd/dddddddddddddd/dddddddddddddd/dddddddddddddd/dddddddddddddd/eeeeeeeeeeeee/\"-ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff,format=bin,sections=code\n.endmodule\n"),
        explicit_bin: false,
        artifacts: vec![("dddddddddddddd/dddddddddddddd/dddddddddddddd/dddddddddddddd/dddddddddddddd/dddddddddddddd/dddddddddddddd/dddddddddddddd/dddddddddddddd/eeeeeeeeeeeee/-ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff",Some(vec![0x11,0x22]))],
    });
    cases.push(OutputCase {
        name: "flat-options-exact-256-wrapped",
        source: format!("{PLACED_BODY}boundary_label .output \"ddddddddddddd/ddddddddddddd/ddddddddddddd/ddddddddddddd/ddddddddddddd/ddddddddddddd/ddddddddddddd/ddddddddddddd/ddddddddddddd/eeeeeeeeeeee/\"-ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff,format=bin,sections=code\n.endmodule\n"),
        explicit_bin: false,
        artifacts: vec![("ddddddddddddd/ddddddddddddd/ddddddddddddd/ddddddddddddd/ddddddddddddd/ddddddddddddd/ddddddddddddd/ddddddddddddd/ddddddddddddd/eeeeeeeeeeee/-ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff",Some(vec![0x11,0x22]))],
    });
    cases.push(OutputCase {
        name: "flat-options-expression-subtraction",
        source: format!("{gap}.output \"flat-result\",format=bin,sections=code,data,image=\"$1000..$1005\",fill=(5-2)+0\n.endmodule\n"),
        explicit_bin: false,
        artifacts: vec![("flat-result", Some(vec![0x11, 0x22, 3, 3, 0x33, 0x44]))],
    });
    for (name, option) in [
        ("flat-options-expression-grouped-rhs", "fill=((5-2)+0)"),
        (
            "flat-options-expression-grouped-option",
            "((fill=((5-2)+0)))",
        ),
    ] {
        cases.push(OutputCase {
            name,
            source: format!("{gap}.output \"flat-result\",format=bin,sections=code,data,image=\"$1000..$1005\",{option}\n.endmodule\n"),
            explicit_bin: false,
            artifacts: vec![("flat-result", Some(vec![0x11, 0x22, 3, 3, 0x33, 0x44]))],
        });
    }
    cases.push(OutputCase {
        name: "flat-options-expression-source-snapshots",
        source: format!("{gap}shade .var 3\nload .var $2000\n.output \"first-result\",format=prg,sections=code,data,image=\"$1000..$1005\",fill=shade+0,loadaddr=load+0\nshade += 4\nload += $1000\n.output \"second-result\",format=prg,sections=code,data,image=\"$1000..$1005\",fill=shade+0,loadaddr=load+0\n.endmodule\n"),
        explicit_bin: false,
        artifacts: vec![("first-result", Some(vec![0, 0x20, 0x11, 0x22, 3, 3, 0x33, 0x44])), ("second-result", Some(vec![0, 0x30, 0x11, 0x22, 7, 7, 0x33, 0x44]))],
    });
    cases.push(OutputCase {
        name: "flat-options-inactive-malformed-expression",
        source: format!("{PLACED_BODY}.if 0\n.output \"inactive\",format=bin,sections=code,image=\"bad\",fill=1/0\n.endif\n.output \"flat-result\",format=bin,sections=code,data\n.endmodule\n"),
        explicit_bin: false,
        artifacts: vec![("flat-result", Some(vec![0x11, 0x22, 0x33, 0x44]))],
    });
    let mut large = vec![0xa5; 4100];
    large[2..4].copy_from_slice(&[0x11, 0x22]);
    large[6..8].copy_from_slice(&[0x33, 0x44]);
    cases.push(OutputCase { name: "flat-options-streaming-image", source: format!("{gap}.output \"flat-result\",format=bin,fill=$a5,image=\"$0ffe..$2001\",sections=data,code\n.endmodule\n"), explicit_bin: false, artifacts: vec![("flat-result",Some(large))] });
    let mapped = cases
        .iter()
        .find(|case| case.name == "source-mapped-flat")
        .unwrap();
    cases.push(OutputCase {
        name: "export-sections-mapped-extents",
        source: mapped.source.replacen(
            ".endmodule",
            ".exportsections dir=\"build/mapped\",format=bin\n.endmodule",
            1,
        ),
        explicit_bin: false,
        artifacts: vec![
            (
                "mapped",
                Some(vec![0x22, 0x10, 0x05, 0x33, 0xb0, 0x11, 0xb1]),
            ),
            (
                "build/mapped/app_code.bin",
                Some(vec![0x22, 0x10, 0x05, 0x33, 0xb0, 0x11, 0xb1]),
            ),
            ("build/mapped/code.bin", Some(vec![0xb0, 0x11, 0xb1])),
        ],
    });
    cases.extend(export_sections_cases());
    cases
}

fn output_rejections() -> Vec<(&'static str, String)> {
    let gap = PLACED_BODY.replace("second,$1002", "second,$1004");
    let mut cases: Vec<_> = [
        ("flat-options-reject-gap", "contiguous=true", gap),
        ("flat-options-reject-full-u32-image", "image=\"0..$ffffffff\",fill=0", PLACED_BODY.into()),
        ("flat-options-reject-boolean", "contiguous=maybe", PLACED_BODY.into()),
        ("flat-options-reject-boolean-0x", "contiguous=0x1", PLACED_BODY.into()),
        ("flat-options-reject-boolean-hex", "contiguous=$1", PLACED_BODY.into()),
        ("flat-options-reject-boolean-leading-zero", "contiguous=01", PLACED_BODY.into()),
        ("flat-options-reject-text-subtraction", "image=\"$1000..$1003\",fill=5-2", PLACED_BODY.into()),
        ("flat-options-reject-fill-alone", "fill=1", PLACED_BODY.into()),
        ("flat-options-reject-image-no-fill", "image=\"$1000..$1003\"", PLACED_BODY.into()),
        ("flat-options-reject-fill-overflow", "image=\"$1000..$1003\",fill=256", PLACED_BODY.into()),
        ("flat-options-reject-image-reversed", "image=\"$1003..$1000\",fill=0", PLACED_BODY.into()),
        ("flat-options-reject-image-clips", "image=\"$1001..$1003\",fill=0", PLACED_BODY.into()),
        ("flat-options-reject-image-syntax", "image=\"$1000\",fill=0", PLACED_BODY.into()),
    ].into_iter().map(|(name, options, body)| (name, format!("{body}.output \"flat-result\",format=bin,sections=code,data,{options}\n.endmodule\n"))).collect();
    cases.push((
        "geometry-logical-both-reachable",
        geometry_logical_source(false, Some("d.lower,d.upper")),
    ));
    cases.push((
        "geometry-logical-unowned-reached",
        geometry_logical_source(false, Some("d.lower,d.upper"))
            .replace("upper .block\n.byte $22\n.bend", "upper: .byte $22"),
    ));
    for (name, option) in [
        ("geometry-logical-reopen-kind-conflict", "kind=data"),
        ("geometry-logical-reopen-align-conflict", "align=2"),
    ] {
        cases.push((
            name,
            geometry_logical_source(true, Some("d.lower,d.upper")).replace(
                ".section code,logical\nupper",
                &format!(".section code,{option},logical\nupper"),
            ),
        ));
    }
    for (name, source) in [
        (
            "selection-scalar-selects-block",
            include_str!("../../fixtures/logical-selection/scalar-selects-block.asm"),
        ),
        (
            "selection-cross-section-inner",
            include_str!("../../fixtures/logical-selection/cross-section-inner.asm"),
        ),
        (
            "selection-unused-second-import",
            include_str!("../../fixtures/logical-selection/unused-second-import.asm"),
        ),
        (
            "selection-same-owner-address-candidate-1",
            include_str!("../../fixtures/logical-selection/same-owner-address-candidate-1.asm"),
        ),
    ] {
        cases.push((name, source.into()));
    }
    cases.push((
        "selection-active-operand-collision",
        include_str!("../../fixtures/logical-selection/inactive-operand.asm")
            .replace("gate .var 0", "gate .var 1"),
    ));
    cases.push((
        "selection-explicit-self-map",
        include_str!("../../fixtures/logical-selection/default-map.asm")
            .replace("as d\n", "as d map { code -> code }\n"),
    ));
    for (name, directive) in [
        (
            "map-geometry-reject-mode",
            ".mapfile \"layout.map\",symbols=unknown",
        ),
        (
            "map-geometry-reject-option",
            ".mapfile \"layout.map\",unknown=none",
        ),
        (
            "map-geometry-reject-duplicate",
            ".mapfile \"layout.map\",symbols=none,symbols=none",
        ),
        (
            "map-geometry-reject-nested",
            ".namespace inner\n.mapfile \"layout.map\"\n.endnamespace",
        ),
    ] {
        cases.push((name, format!("{PLACED_BODY}{directive}\n.endmodule\n")));
    }
    cases.push((
        "map-geometry-reject-provider",
        ".module main\n.cpu 68020\n.use dep (item) as d\n.byte d.item\n.endmodule\n.module dep\n.pub\nitem = 1\n.mapfile \"layout.map\"\n.endmodule\n".into(),
    ));
    cases.extend([
        (
            "map-geometry-reject-before-matching-stem",
            format!("{HELPER_BODY}{ROOT_MAP}.endmodule\n{ROOT_USES_HELPER}.endmodule\n"),
        ),
        (
            "map-geometry-reject-separate-provider",
            format!("{ROOT_USES_HELPER}.endmodule\n"),
        ),
    ]);
    // Logical map keys and mapped-target collision checks both fold case.
    let mapped = output_cases()
        .into_iter()
        .find(|case| case.name == "geometry-case-import-map")
        .unwrap();
    cases.push((
        "geometry-case-reject-incomplete-split-maps",
        mapped.source.replace(
            ".use dep (lower,upper) as d map { lower_code -> App_lower, upper_code -> app_upper }",
            ".use dep (lower) as lo map { lower_code -> App_lower }\n.use dep (upper) as hi map { upper_code -> app_upper }",
        ).replace("d.lower", "lo.lower").replace("d.upper", "hi.upper"),
    ));
    for (name, mapping) in [
        ("geometry-case-reject-empty-map", "map { }"),
        (
            "geometry-case-reject-trailing-map-comma",
            "map { lower_code -> App_lower, upper_code -> app_upper, }",
        ),
        (
            "geometry-case-reject-map-arrow",
            "map { lower_code App_lower, upper_code -> app_upper }",
        ),
        (
            "geometry-case-reject-map-target",
            "map { lower_code -> App_lower, upper_code -> }",
        ),
        (
            "geometry-case-reject-map-close",
            "map { lower_code -> App_lower, upper_code -> app_upper",
        ),
    ] {
        cases.push((
            name,
            mapped.source.replace(
                "map { lower_code -> App_lower, upper_code -> app_upper }",
                mapping,
            ),
        ));
    }
    for (name, duplicate) in [
        ("geometry-case-reject-duplicate-map-key", "lower_code"),
        ("geometry-case-reject-folded-map-key", "LOWER_CODE"),
    ] {
        cases.push((
            name,
            mapped.source.replace(
                "map { lower_code -> App_lower,",
                &format!("map {{ {duplicate} -> App_lower, lower_code -> App_lower,"),
            ),
        ));
    }
    cases.push((
        "geometry-case-reject-folded-map-target",
        mapped
            .source
            .replace("App_lower", "app_lower")
            .replace("app_upper", "App_lower"),
    ));
    cases.push(("flat-options-reject-macro-scope", format!("{PLACED_BODY}SAVE .macro value\n.output \"flat-result\",format=bin,sections=code,data,fill=.value+0\n.endmacro\n.SAVE 3\n.endmodule\n")));
    cases.extend(export_sections_rejections());
    cases
}

fn export_sections_rejections() -> Vec<(&'static str, String)> {
    let mut cases: Vec<_> = [
        ("export-sections-reject-missing-format", "dir=\"build/out\""),
        (
            "export-sections-reject-duplicate-key",
            "dir=\"build/out\",DIR=\"build/other\",format=bin",
        ),
        (
            "export-sections-reject-format",
            "dir=\"build/out\",format=prg",
        ),
        (
            "export-sections-reject-mode",
            "dir=\"build/out\",format=bin,include=yes",
        ),
        (
            "export-sections-reject-unknown",
            "dir=\"build/out\",format=bin,unknown=1",
        ),
    ]
    .into_iter()
    .map(|(name, options)| {
        (
            name,
            format!(".module main\n.cpu 68020\n.exportsections {options}\n.endmodule\n"),
        )
    })
    .collect();
    cases.push((
        "export-sections-reject-non-root",
        ".module helper\n.exportsections dir=\"build/out\",format=bin\n.endmodule\n.module entry\n.byte 1\n.endmodule\n".into(),
    ));
    cases.push((
        "export-sections-reject-unresolved",
        ".module main\n.cpu 68020\n.section code\n.byte missing\n.endsection\n.exportsections dir=\"build/out\",format=bin\n.endmodule\n".into(),
    ));
    cases
}

fn reject_rust_output(base: &Path, name: &str, source: &str) {
    let dir = base.join(name);
    fs::create_dir(&dir).unwrap();
    let input = dir.join("entry.asm");
    fs::write(&input, source).unwrap();
    for (path, content) in root_provider_sources(name) {
        fs::write(dir.join(path), content).unwrap();
    }
    let cli = Cli::parse_from(["opForge", input.to_str().unwrap(), "--cpu", "68020"]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.clone());
    assert!(
        run_with_validated_cli_with_context(&cli, &config).is_err(),
        "Rust accepted {name}"
    );
}

fn scratch() -> PathBuf {
    let path = std::env::temp_dir().join(format!(
        "opforge-compact-cli-outputs-{}-{}",
        std::process::id(),
        SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    fs::create_dir(&path).unwrap();
    path
}

fn rust_oracle(base: &Path, case: &OutputCase) -> Vec<Vec<u8>> {
    let dir = base.join(case.name);
    fs::create_dir(&dir).unwrap();
    let input = dir.join("entry.asm");
    fs::write(&input, &case.source).unwrap();
    for (path, content) in root_provider_sources(case.name) {
        fs::write(dir.join(path), content).unwrap();
    }
    let mut argv = vec![
        "opForge".to_string(),
        input.to_string_lossy().into_owned(),
        "--cpu".into(),
        "68020".into(),
    ];
    if case.explicit_bin {
        argv.extend([
            "--bin".into(),
            dir.join("explicit.bin").to_string_lossy().into_owned(),
        ]);
    }
    let cli = Cli::parse_from(argv);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.clone());
    run_with_validated_cli_with_context(&cli, &config)
        .expect("assemble actual source with Rust CLI");
    let outputs: Vec<_> = case
        .artifacts
        .iter()
        .map(|(name, expected)| {
            let bytes =
                fs::read(dir.join(name)).expect("read live Rust artifact with literal filename");
            if let Some(expected) = expected {
                assert_eq!(&bytes, expected, "{}", case.name);
            } else {
                assert_eq!(hunk::allocation(&bytes).unwrap().segments, 3);
            }
            bytes
        })
        .collect();
    fn files(dir: &Path, root: &Path, names: &mut Vec<String>) {
        for entry in fs::read_dir(dir).unwrap() {
            let path = entry.unwrap().path();
            if path.is_dir() {
                files(&path, root, names);
            } else {
                names.push(
                    path.strip_prefix(root)
                        .unwrap()
                        .to_string_lossy()
                        .into_owned(),
                );
            }
        }
    }
    let mut filenames = Vec::new();
    files(&dir, &dir, &mut filenames);
    filenames.sort();
    let mut expected: Vec<_> = case
        .artifacts
        .iter()
        .map(|(name, _)| name.to_string())
        .chain(std::iter::once("entry.asm".into()))
        .chain(
            root_provider_sources(case.name)
                .iter()
                .map(|(path, _)| path.to_string()),
        )
        .collect();
    expected.sort();
    assert_eq!(
        filenames, expected,
        "{}: exact Rust output inventory",
        case.name
    );
    outputs
}

#[test]
fn compact_cli_outputs_live_rust_oracles() {
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    for case in output_cases() {
        rust_oracle(&dir, &case);
    }
    for (name, source) in output_rejections() {
        reject_rust_output(&dir, name, &source);
    }
    // Output-free mode still parses and validates the actual source.
    let invalid = dir.join("invalid.asm");
    fs::write(
        &invalid,
        ".module main\n.cpu 68020\nunknown_instruction d0\n.endmodule\n",
    )
    .unwrap();
    let cli = Cli::parse_from(["opForge", invalid.to_str().unwrap(), "--cpu", "68020"]);
    let config = validate_cli(&cli).unwrap();
    assert!(run_with_validated_cli_with_context(&cli, &config).is_err());
}

// Compile the product output owner in both release and telemetry composition.
// The latter exercises the owner-relative DOS operand in the retained observer.
#[test]
fn compact_cli_output_owner_host_assembles() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    let build = build_native_packages(
        &engine::build_default_asm_registry(),
        &dir.join("native"),
        &root.join("native/motorola68000/amigaos/main.asm"),
        &EmbedSelection::ExternalOnly,
    )
    .unwrap();
    for defines in [
        &[][..],
        &[
            "OPFORGE_DEBUG_CONTRACTS=1",
            "OPFORGE_MEMORY_TELEMETRY=1",
            "OPFORGE_PREPARATION_PROGRESS=1",
        ][..],
    ] {
        let image = super::compact_cli_input::assemble_cli_with_defines(&root, &build, defines);
        assert_eq!(&image[..4], &0x3f3u32.to_be_bytes());
    }
}

#[test]
#[ignore = "fresh real-native C2 output proof; requires configured FS-UAE"]
fn compact_cli_source_outputs_and_validation() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    // A frozen native source tree can reproduce a baseline without changing the workspace.
    let assembly_root = std::env::var_os("OPFORGE_CLI_OUTPUT_ASSEMBLY_ROOT")
        .map(PathBuf::from)
        .unwrap_or_else(|| root.clone());
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    let image = if let Some(path) = std::env::var_os("OPFORGE_CLI_OUTPUT_IMAGE") {
        fs::read(path).expect("read frozen output baseline image")
    } else {
        let registry = engine::build_default_asm_registry();
        let build = build_native_packages(
            &registry,
            &dir.join("native"),
            &assembly_root.join("native/motorola68000/amigaos/main.asm"),
            &EmbedSelection::Targets(vec!["68020".into()]),
        )
        .unwrap();
        super::compact_cli_input::assemble_cli(&assembly_root, &build)
    };
    let selected = std::env::var("OPFORGE_CLI_OUTPUT_CASES").ok();
    let wanted = |name: &str| {
        selected
            .as_ref()
            .is_none_or(|names| names.split(',').any(|item| item == name))
    };
    struct Prepared {
        name: String,
        source: String,
        explicit_bin: bool,
        artifacts: Vec<(String, Vec<u8>)>,
        failure: Option<&'static str>,
    }
    let mut prepared = Vec::new();
    for case in output_cases().into_iter().filter(|case| wanted(case.name)) {
        let oracle = rust_oracle(&dir, &case);
        prepared.push(Prepared {
            name: case.name.into(),
            source: case.source,
            explicit_bin: case.explicit_bin,
            artifacts: case
                .artifacts
                .iter()
                .zip(oracle)
                .map(|((name, _), bytes)| (format!("Work/{name}"), bytes))
                .collect(),
            failure: None,
        });
    }
    for (name, source) in output_rejections() {
        if wanted(name) {
            reject_rust_output(&dir, name, &source);
            prepared.push(Prepared {
                name: name.into(),
                source,
                explicit_bin: false,
                artifacts: vec![],
                failure: Some(""),
            });
        }
    }
    let mut negatives = vec![(
        "output-free-invalid-source",
        ".module main\n.cpu 68020\nunknown_instruction d0\n.endmodule\n".into(),
    )];
    negatives.extend([
        ("reject-output-option", format!("{PLACED_BODY}.output \"unsupported\",format=bin,fill=$ff,sections=code,data\n.endmodule\n")),
        ("reject-unplaced-bin", format!("{HUNK_BODY}.output \"unplaced\",format=bin,sections=code,data\n.endmodule\n")),
        ("reject-different-hunk-selection", format!("{HUNK_BODY}.output \"first\",format=hunk,sections=code,data,bss\n.output \"second\",format=hunk,sections=code\n.endmodule\n")),
        ("source-output-write-failure", format!("{PLACED_BODY}.output \"entry.asm/image\",format=bin,sections=code,data\n.endmodule\n")),
    ]);
    for (name, source) in negatives {
        if wanted(name) {
            prepared.push(Prepared {
                name: name.into(),
                source,
                explicit_bin: false,
                artifacts: vec![],
                failure: Some(if name == "output-free-invalid-source" {
                    ""
                } else if matches!(name, "source-output-write-failure" | "reject-unplaced-bin") {
                    "opforge: output failed"
                } else {
                    "binary source: unsupported or invalid input"
                }),
            });
        }
    }
    assert!(
        !prepared.is_empty(),
        "output selector must match a real case"
    );
    let files: Vec<_> = prepared
        .iter()
        .map(|case| {
            std::iter::once(OpforgeNativeCliGuestFile {
                relative_path: "entry.asm",
                bytes: case.source.as_bytes(),
            })
            .chain(
                root_provider_sources(&case.name)
                    .iter()
                    .map(|(path, text)| OpforgeNativeCliGuestFile {
                        relative_path: path,
                        bytes: text.as_bytes(),
                    }),
            )
            .collect::<Vec<_>>()
        })
        .collect();
    let artifacts: Vec<Vec<_>> = prepared
        .iter()
        .map(|case| {
            case.artifacts
                .iter()
                .map(|(path, bytes)| OpforgeNativeCliExpectedArtifact {
                    relative_path: path,
                    rust_oracle: bytes,
                })
                .collect()
        })
        .collect();
    let absent = [
        "Work/entry.bin",
        "Work/entry.hunk",
        "Work/entry.lst",
        "Work/entry.hex",
        "Work/entry.srec",
        "Work/inactive",
    ];
    let native: Vec<_> = prepared
        .iter()
        .zip(&files)
        .zip(&artifacts)
        .map(|((case, files), artifacts)| OpforgeNativeCliParityCase {
            name: &case.name,
            cpu_override: "68020",
            extra_assembly_defines: &[],
            source_override: Some(case.source.as_bytes()),
            command_template: Some(if case.explicit_bin {
                "--cpu 68020 Work:entry.asm --bin Work:explicit.bin"
            } else {
                "--cpu 68020 Work:entry.asm"
            }),
            package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
            extra_guest_files: files,
            proof: match case.failure {
                Some("") => OpforgeNativeCliProof::ExpectedFailureWithDiagnostic,
                Some(message) => OpforgeNativeCliProof::ExpectedFailureContaining(message),
                None if artifacts.is_empty() => {
                    OpforgeNativeCliProof::SuccessfulExitWithoutArtifacts(&absent)
                }
                None => OpforgeNativeCliProof::ExactArtifacts(artifacts),
            },
        })
        .collect();
    let results = run_prebuilt_compact_cli_breadth_from_env(&root, &native, &image, 64).unwrap();
    assert_eq!(results.len(), prepared.len());
    let mut failures = Vec::new();
    for (case, result) in prepared.iter().zip(results) {
        if let Some(run) = &result.run {
            eprintln!(
                "{}: fresh={} exit={:?}",
                case.name, run.protocol_completed, run.exit_code
            );
        }
        let failure = if let Some(error) = result.error {
            Some(format!("{}: {error}", case.name))
        } else if !result.run.is_some_and(|run| {
            run.protocol_completed
                && run.exit_code == Some(if case.failure.is_some() { 20 } else { 0 })
        }) {
            Some(format!("{}: absent fresh expected-exit proof", case.name))
        } else {
            None
        };
        if let Some(failure) = failure {
            eprintln!("{failure}");
            failures.push(failure);
        } else {
            eprintln!("{}: fresh native proof passed", case.name);
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}

#[test]
fn compact_cli_geometry_case_live_rust_oracles() {
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    let cases: Vec<_> = output_cases()
        .into_iter()
        .filter(|case| case.name.starts_with("geometry-case-"))
        .collect();
    assert_eq!(cases.len(), 15);
    for case in cases {
        rust_oracle(&dir, &case);
    }
    let rejections: Vec<_> = output_rejections()
        .into_iter()
        .filter(|(name, _)| name.starts_with("geometry-case-"))
        .collect();
    assert_eq!(rejections.len(), 9);
    for (name, source) in rejections {
        reject_rust_output(&dir, name, &source);
    }
}

#[test]
fn compact_cli_geometry_logical_live_rust_oracles() {
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    let cases: Vec<_> = output_cases()
        .into_iter()
        .filter(|case| case.name.starts_with("geometry-logical-"))
        .collect();
    assert_eq!(cases.len(), 11);
    for case in cases {
        rust_oracle(&dir, &case);
    }
    let rejections: Vec<_> = output_rejections()
        .into_iter()
        .filter(|(name, _)| name.starts_with("geometry-logical-"))
        .collect();
    assert_eq!(rejections.len(), 4);
    for (name, source) in rejections {
        reject_rust_output(&dir, name, &source);
    }
}

#[test]
fn compact_cli_selection_live_rust_oracles() {
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    let positives: Vec<_> = output_cases()
        .into_iter()
        .filter(|case| case.name.starts_with("selection-"))
        .collect();
    assert_eq!(positives.len(), 12);
    for case in positives {
        rust_oracle(&dir, &case);
    }
    let negatives: Vec<_> = output_rejections()
        .into_iter()
        .filter(|(name, _)| name.starts_with("selection-"))
        .collect();
    assert_eq!(negatives.len(), 6);
    for (name, source) in negatives {
        reject_rust_output(&dir, name, &source);
    }
}

#[test]
fn compact_cli_export_sections_live_rust_oracles() {
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    for case in output_cases()
        .into_iter()
        .filter(|case| case.name.starts_with("export-sections-"))
    {
        rust_oracle(&dir, &case);
    }
    for (name, source) in export_sections_rejections() {
        reject_rust_output(&dir, name, &source);
        assert!(!dir.join(name).join("build").exists(), "{name}");
    }
}
