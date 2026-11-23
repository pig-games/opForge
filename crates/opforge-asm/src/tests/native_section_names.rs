//! Section names remain separate from expression symbols and nominal types.
use super::native_iterable_loops::{build_image, oracle, scratch};
use super::native_source_cases::{run_source_language_batch, Case};
use super::*;

fn cases() -> Vec<Case> {
    let mut cases = Vec::new();
    for cpu in ["68020", "6502"] {
        for (name, declarations, body, after, expected) in [
            (
                "nominal-before",
                "Data .struct\nvalue .byte ?\n.endstruct\n",
                "saved=Data{value:7}\n.byte saved.value,Data.value\n",
                "",
                Some(vec![7, 0]),
            ),
            (
                "nominal-after",
                "",
                ".byte 9\n",
                "Data .struct\nvalue .byte ?\n.endstruct\n",
                Some(vec![9]),
            ),
            ("scalar", "data=23\n", ".byte data\n", "", Some(vec![23])),
            (
                "reopened",
                "Data .struct\nvalue .byte ?\n.endstruct\n",
                ".byte 7\n",
                ".section data,kind=data\n.byte 8\n.endsection\n",
                Some(vec![7, 8]),
            ),
            (
                "conflicting-kind",
                "",
                ".byte 7\n",
                ".section data,kind=code\n.byte 8\n.endsection\n",
                None,
            ),
        ] {
            let source = format!(".module main\n.cpu {cpu}\n{declarations}.section data,kind=data\n{body}.endsection\n{after}.region ram,0,$ffff\n.place data in ram\n.endmodule\n");
            cases.push(Case {
                name: format!("section-name-{name}-{cpu}"),
                cpu: cpu.into(),
                files: vec![("entry.asm", source)],
                expected,
            });
        }
    }
    for cpu in ["68020", "6502"] {
        for (name, dependency, arguments) in [
            ("typed-import", ".pub\nVALUE=STEP.value\n", " with (STEP=Data{value:7})"),
            ("shared-section", ".pub\nVALUE=STEP.value\n.section data,kind=data\npayload .block\n.byte 5\n.bend\n.endsection\n", " with (STEP=Data{value:7})"),
            ("plain-import", ".pub\nVALUE=7\n.section data,kind=data\npayload .block\n.byte 5\n.bend\n.endsection\n", ""),
        ] {
            let dependency = format!(".module dep\n.cpu {cpu}\n{dependency}.endmodule\n");
            let root = format!(".module main\n.cpu {cpu}\nData .struct\nvalue .byte ?\n.endstruct\n.use dep{arguments}\n.section data,kind=data\n.byte dep.VALUE\n.endsection\n.region ram,0,$ffff\n.place data in ram\n.endmodule\n");
            for external in [false, true] {
                let files = if external {
                    vec![("entry.asm", root.clone()), ("dep.asm", dependency.clone())]
                } else {
                    vec![("entry.asm", format!("{dependency}{root}"))]
                };
                cases.push(Case {
                    name: format!("section-name-{name}-{cpu}-external-{external}"),
                    cpu: cpu.into(),
                    files,
                    expected: Some(vec![7]),
                });
            }
        }
    }
    for cpu in ["68020", "6502"] {
        cases.push(Case {
            name: format!("section-name-qualified-kind-{cpu}"),
            cpu: cpu.into(),
            files: vec![("entry.asm", format!(".module main\n.cpu {cpu}\n.section bytes,kind=foo.data\n.byte 7\n.endsection\n.region ram,0,$ffff\n.place bytes in ram\n.endmodule\n"))],
            expected: None,
        });
    }
    cases
}

fn dotted_cases() -> Vec<Case> {
    let mut cases = Vec::new();
    for cpu in ["68020", "6502"] {
        for (name, body, expected) in [
            ("distinct", ".section left.data,kind=data\n.byte 7\n.endsection\n.section right.data,kind=data\n.byte 9\n.endsection\n", vec![7, 9]),
            ("reopen", ".section left.data,kind=data\n.byte 7\n.endsection\n.section right.data,kind=data\n.byte 9\n.endsection\n.section left.data,kind=data\n.byte 8\n.endsection\n", vec![7, 8, 9]),
            ("namespace", ".namespace inner\n.section left.data,kind=data\n.byte 7\n.endsection\n.endnamespace\n.section right.data,kind=data\n.byte 9\n.endsection\n", vec![7, 9]),
        ] {
            cases.push(Case {
                name: format!("dotted-section-{name}-{cpu}"),
                cpu: cpu.into(),
                files: vec![("entry.asm", format!(".module main\n.cpu {cpu}\n{body}.region ram,0,$ffff\n.place left.data in ram\n.place right.data in ram\n.endmodule\n"))],
                expected: Some(expected),
            });
        }
        for (name, logical, import, expected) in [
            ("concrete-import", "", ".use dep\n", vec![7, 9, 0, 0]),
            (
                "mapped-import",
                ",logical",
                ".use dep map { left.data -> mapped.data }\n",
                vec![7, 9, 0, 0],
            ),
            (
                "nested-mapped-import",
                ",logical",
                ".use dep map { left.data -> mapped.data }\n",
                vec![7, 9, 0, 0],
            ),
        ] {
            let destination = if logical.is_empty() {
                "left.data"
            } else {
                "mapped.data"
            };
            let declaration = if name == "nested-mapped-import" {
                ".namespace inner\n.section mapped.data,kind=data\n.endsection\n.endnamespace\n"
            } else if logical.is_empty() {
                ""
            } else {
                ".section mapped.data,kind=data\n.endsection\n"
            };
            cases.push(Case {
                name: format!("dotted-section-{name}-{cpu}"),
                cpu: cpu.into(),
                files: vec![
                    ("entry.asm", format!(".module main\n.cpu {cpu}\n{import}{declaration}.section right.data,kind=data\n.byte 9\n.word dep.entry\n.endsection\n.region ram,0,$ffff\n.place {destination} in ram\n.place right.data in ram\n.endmodule\n")),
                    ("dep.asm", format!(".module dep\n.cpu {cpu}\n.pub\n.section left.data,kind=data{logical}\nentry .block\n.byte 7\n.bend\n.endsection\n.endmodule\n")),
                ],
                expected: Some(expected),
            });
        }
    }
    for cpu in ["68020", "6502"] {
        cases.push(Case {
            name: format!("dotted-section-import-alias-{cpu}"),
            cpu: cpu.into(),
            files: vec![
                ("entry.asm", format!(".module main\n.cpu {cpu}\n.use dep as alias\n.section alias.data,kind=data\n.byte 7\n.endsection\n.section dep.data,kind=data\n.byte 9\n.endsection\n.region ram,0,$ffff\n.place alias.data in ram\n.place dep.data in ram\n.endmodule\n")),
                ("dep.asm", format!(".module dep\n.cpu {cpu}\n.pub\ndata=23\n.endmodule\n")),
            ],
            expected: Some(vec![7, 9]),
        });
        cases.push(Case {
            name: format!("dotted-section-owner-collision-{cpu}"),
            cpu: cpu.into(),
            files: vec![("entry.asm", format!(".module main\n.cpu {cpu}\n.section data,kind=data\n.byte 7\n.endsection\n.section main.data,kind=data\n.byte 9\n.endsection\n.region ram,0,$ffff\n.place data in ram\n.place main.data in ram\n.endmodule\n"))],
            expected: Some(vec![7, 9]),
        });
        cases.push(Case {
            name: format!("dotted-section-qualified-kind-collision-{cpu}"),
            cpu: cpu.into(),
            files: vec![("entry.asm", format!(".module main\n.cpu {cpu}\nfoo .block\ndata=1\n.bend\n.section bytes,kind=foo.data\n.byte 7\n.endsection\n.region ram,0,$ffff\n.place bytes in ram\n.endmodule\n"))],
            expected: None,
        });
    }
    for cpu in ["68020", "6502"] {
        cases.push(Case {
            name: format!("dotted-section-reverse-collision-ordered-{cpu}"),
            cpu: cpu.into(),
            files: vec![("entry.asm", format!(".module main\n.cpu {cpu}\n.section main.data,kind=data\n.byte 9\n.endsection\n.section data,kind=data\n.byte 7\n.endsection\n.region ram,0,$ffff\n.place main.data in ram\n.place data in ram\n.endmodule\n"))],
            expected: Some(vec![9, 7]),
        });
        cases.push(Case {
            name: format!("dotted-section-two-map-owners-{cpu}"),
            cpu: cpu.into(),
            files: vec![
                ("entry.asm", format!(".module main\n.cpu {cpu}\n.use first map {{logical.code -> left.data}}\n.use second map {{logical.code -> right.data}}\n.section left.data,kind=data\n.word first.entry\n.endsection\n.section right.data,kind=data\n.word second.entry\n.endsection\n.region ram,0,$ffff\n.place left.data in ram\n.place right.data in ram\n.endmodule\n")),
                ("first.asm", format!(".module first\n.cpu {cpu}\n.pub\n.section logical.code,kind=data,logical\nentry .block\n.byte 7\n.bend\n.endsection\n.endmodule\n")),
                ("second.asm", format!(".module second\n.cpu {cpu}\n.pub\n.section logical.code,kind=data,logical\nentry .block\n.byte 9\n.bend\n.endsection\n.endmodule\n")),
            ],
            expected: None,
        });
    }
    for index in 0..cases.len() {
        if !cases[index]
            .name
            .starts_with("dotted-section-two-map-owners-")
        {
            continue;
        }
        let case = &cases[index];
        let files = case
            .files
            .iter()
            .map(|(path, source)| {
                let source = match *path {
                    "entry.asm" => source
                        .replace("first map {logical.code", "first map {first.code")
                        .replace("second map {logical.code", "second map {second.code"),
                    "first.asm" => source.replace("logical.code", "first.code"),
                    "second.asm" => source.replace("logical.code", "second.code"),
                    _ => unreachable!(),
                };
                (*path, source)
            })
            .collect();
        let expected = if case.cpu == "68020" {
            vec![0, 2, 7, 0, 5, 9]
        } else {
            vec![2, 0, 7, 5, 0, 9]
        };
        cases.push(Case {
            name: format!("dotted-section-distinct-map-owners-{}", case.cpu),
            cpu: case.cpu.clone(),
            files,
            expected: Some(expected),
        });
    }
    cases
}

// Flat emission order follows placed addresses, independently of declaration order.
fn reordered_flat_cases() -> Vec<Case> {
    let mut cases = Vec::new();
    for cpu in ["68020", "6502"] {
        cases.push(Case {
            name: format!("section-reorder-control-{cpu}"),
            cpu: cpu.into(),
            files: vec![("entry.asm", format!(".module main\n.cpu {cpu}\n.section first,kind=data\n.byte 9\n.endsection\n.section second,kind=data\n.byte 7\n.endsection\n.region ram,0,$ffff\n.place second in ram\n.place first in ram\n.endmodule\n"))],
            expected: Some(vec![7, 9]),
        });
        cases.push(Case {
            name: format!("dotted-section-reverse-collision-{cpu}"),
            cpu: cpu.into(),
            files: vec![("entry.asm", format!(".module main\n.cpu {cpu}\n.section main.data,kind=data\n.byte 9\n.endsection\n.section data,kind=data\n.byte 7\n.endsection\n.region ram,0,$ffff\n.place data in ram\n.place main.data in ram\n.endmodule\n"))],
            expected: Some(vec![7, 9]),
        });
        let addresses = if cpu == "68020" {
            vec![1, 0, 1, 4, 1, 4, 1, 0]
        } else {
            vec![0, 1, 4, 1, 4, 1, 0, 1]
        };
        for (name, body, placement, expected) in [
            (
                "permutation",
                ".section first\n.byte 1\n.endsection\n.section second\n.byte 2\n.endsection\n.section third\n.byte 3\n.endsection\n",
                ".region ram,$100,$1ff\n.place third in ram\n.place first in ram\n.place second in ram\n",
                Some(vec![3, 1, 2]),
            ),
            (
                "reopened",
                ".section first\n.byte 9\n.endsection\n.section second\n.byte 7\n.endsection\n.section first\n.byte 10\n.endsection\n",
                ".region ram,$100,$1ff\n.place second in ram\n.place first in ram\n",
                Some(vec![7, 9, 10]),
            ),
            (
                "addresses",
                ".section first\na .word $,b\n.endsection\n.section second\nb .word $,a\n.endsection\n",
                ".region ram,$100,$1ff\n.place second in ram\n.place first in ram\n",
                Some(addresses),
            ),
            (
                "sparse-regions",
                ".section first\n.byte 9\n.endsection\n.section second\n.byte 7\n.endsection\n",
                ".region high,$108,$10f\n.region low,$100,$107\n.place first in high\n.place second in low\n",
                Some(vec![7, 0, 0, 0, 0, 0, 0, 0, 9]),
            ),
            (
                "sparse-fill",
                ".meta.output.fill \"aa\"\n.section first\n.byte 9\n.endsection\n.section second\n.byte 7\n.endsection\n",
                ".region high,$108,$10f\n.region low,$100,$107\n.place first in high\n.place second in low\n",
                Some(vec![7, 0xaa, 0xaa, 0xaa, 0xaa, 0xaa, 0xaa, 0xaa, 9]),
            ),
            (
                "empty",
                ".section empty\n.endsection\n.section data\n.byte 7,8\n.endsection\n",
                ".region ram,$100,$1ff\n.place data in ram\n.place empty in ram\n",
                Some(vec![7, 8]),
            ),
            (
                "duplicate",
                ".section data\n.byte 7\n.endsection\n",
                ".region ram,$100,$1ff\n.place data in ram\n.place data in ram\n",
                None,
            ),
            (
                "missing-region",
                ".section data\n.byte 7\n.endsection\n",
                ".place data in missing\n",
                None,
            ),
            (
                "overflow",
                ".section first\n.byte 9\n.endsection\n.section second\n.byte 7\n.endsection\n",
                ".region ram,$100,$100\n.place second in ram\n.place first in ram\n",
                None,
            ),
            (
                "overlap",
                ".section data\n.byte 7\n.endsection\n",
                ".region first,$100,$107\n.region second,$104,$10f\n.place data in first\n",
                None,
            ),
        ] {
            cases.push(Case {
                name: format!("section-flat-placement-{name}-{cpu}"),
                cpu: cpu.into(),
                files: vec![("entry.asm", format!(".module main\n.cpu {cpu}\n{body}{placement}.endmodule\n"))],
                expected,
            });
        }
    }
    cases
}

#[test]
#[ignore = "requires fresh FS-UAE flat placement order, sparse output and bounds proof"]
fn native_section_flat_placement_order_fs_uae() {
    run_native(&reordered_flat_cases());
}

fn dotted_hunk(cpu: &str) -> String {
    format!(".module main\n.cpu {cpu}\n.section left.data,kind=data\n.byte 7\n.endsection\n.section right.data,kind=code\n.byte 9\n.endsection\n.output \"out.hunk\",format=hunk,sections=right.data,left.data\n.endmodule\n")
}

fn dotted_hunk_oracle(dir: &Path, cpu: &str) -> Vec<u8> {
    let bytes = super::native_while_layouts::hunk_oracle(dir, &dotted_hunk(cpu));
    let segments = hunk::segments(&bytes).unwrap();
    assert_eq!(segments.len(), 2);
    assert_eq!(segments[0].payload, [9, 0, 0, 0]);
    assert_eq!(segments[1].payload, [7, 0, 0, 0]);
    bytes
}

#[test]
fn native_section_names_rust_oracles() {
    let dir = scratch();
    for cpu in ["68020", "6502"] {
        dotted_hunk_oracle(&dir.0, cpu);
    }
    for case in cases()
        .into_iter()
        .chain(dotted_cases())
        .chain(reordered_flat_cases())
    {
        let dir = scratch();
        for (path, source) in &case.files {
            fs::write(dir.0.join(path), source).unwrap();
        }
        let actual = oracle(&dir.0, &case.files[0].1);
        match case.expected {
            Some(expected) => assert_eq!(actual.unwrap(), expected, "{}", case.name),
            None => assert!(actual.is_err(), "{}", case.name),
        }
    }
}

#[test]
#[ignore = "requires fresh FS-UAE section-name namespace and rejection proof"]
fn native_section_names_fs_uae() {
    run_native(&cases());
}

fn run_native(cases: &[Case]) {
    let (root, image) = native_image();
    run_source_language_batch(&root, &image, cases, 16);
}

fn native_image() -> (PathBuf, Vec<u8>) {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_SCOPED_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    (root, image)
}

#[test]
#[ignore = "requires fresh FS-UAE dotted section names, mapping and placement proof"]
fn native_dotted_section_names_fs_uae() {
    let (root, image) = native_image();
    run_source_language_batch(&root, &image, &dotted_cases(), 16);
    let dir = scratch();
    for cpu in ["68020", "6502"] {
        let expected = dotted_hunk_oracle(&dir.0, cpu);
        super::native_while_layouts::native_case(
            &root,
            &image,
            &format!("dotted-section-hunk-{cpu}"),
            &dotted_hunk(cpu),
            "Work:entry.asm --hunk Work:out.hunk",
            &expected,
            false,
        );
    }
}
