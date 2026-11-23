//! Labeled counted/iterable repetition and indexed iteration members.
//! Native artifact expectations are assembled from the same source in each run.
use super::native_iterable_loops::{build_image, oracle, run_case, scratch};
use super::native_while_layouts::{hunk_oracle, native_case};
use super::*;

const POSITIVE: &[(&str, &str, &[u8])] = &[
    ("counted-address-members", "start\nitems .bfor 2\n.byte 7\nentry .byte 9\nvalue .const 13\n.endfor\n.byte items[0]-start,items[1]-start\n.byte items[1].entry-start,items[0].value,items[1].value\n", &[7,9,7,9,0,2,3,13,13]),
    ("iterable-members", "start\nitems .bfor item in {2,5}\n.byte item\nentry .byte item+1\nvalue .const item+10\n.endfor\n.byte items[1]-start,items[1].entry-start\n.byte items[0].value,items[1].value\n", &[2,3,5,6,2,3,12,15]),
    ("range-and-single", "start\nitems .bfor item in 1..=3:2\nentry .byte item\n.endfor\none .bfor item in {0}\nvalue .const item+6\nentry .byte value\n.endfor\n.byte items[1]-start,one[0]-start,one[0].entry-start,one[0].value\n", &[1,3,6,1,2,2,6]),
    ("nested-labeled", "start\nouter .bfor item in {2,4}\nentry .byte item\ninner .bfor child in {7,8}\nentry .byte child\nvalue .const item+child\n.endfor\n.byte inner[1]-entry,inner[1].entry-entry,inner[1].value\n.endfor\n.byte outer[1]-start,outer[1].entry-start\n", &[2,7,8,2,2,10,4,7,8,2,2,12,6,6]),
    ("qualified-original-binding", "original=19\nitems .bfor original in {2,4}\nvalue .const original\n.byte original,main.original\n.endfor\n.byte original,items[1].value\n", &[2,19,4,19,19,4]),
    ("record-alias", "start\nitems .bfor item in {2,4}\nentry .byte item\nvalue .const item+10\n.endfor\nsaved .const items[0]\n.byte saved-start,(saved).entry-start,(saved).value,items[1].value\n", &[2,4,0,0,12,14]),
    ("nested-member-chain", "outer .bfor item in {2,4}\ninner .bfor child in {7,8}\nvalue .const item+child\n.byte value\n.endfor\n.endfor\n.byte outer[0].inner[1].value,outer[1].inner[0].value\n", &[9,10,11,12,10,11]),
    ("conditional-members", "items .bfor item in {0,1}\n.if item==0\nvalue .const 10\n.else\nvalue .const 20\n.endif\n.byte value\n.endfor\n.byte items[0].value,items[1].value\n", &[10,20,10,20]),
    ("empty-labeled", "empty .bfor 0\n.byte missing\n.endfor\nnone .bfor item in {}\n.byte missing\n.endfor\n.byte 7\n", &[7]),
];

const BAD: &[(&str, &str)] = &[
    (
        "address-index-out-of-bounds",
        "items .bfor 1\n.byte 7\n.endfor\n.byte items[1]\n",
    ),
    (
        "member-index-out-of-bounds",
        "items .bfor 1\nentry .byte 7\n.endfor\n.byte items[1].entry\n",
    ),
    (
        "negative-member-index",
        "items .bfor 1\nentry .byte 7\n.endfor\n.byte items[-1].entry\n",
    ),
    (
        "missing-member",
        "items .bfor 1\nentry .byte 7\n.endfor\n.byte items[0].missing\n",
    ),
    (
        "empty-index",
        "items .bfor 0\nentry .byte 7\n.endfor\n.byte items[0]\n",
    ),
    (
        "member-escape",
        "items .bfor 1\nvalue=3\n.endfor\n.byte value\n",
    ),
    (
        "scalar-iterable",
        "items .bfor item in 3\n.byte item\n.endfor\n",
    ),
];

// Unchanged anonymous scalar workload for isolated before/after measurements.
// Selecting this test fixture never changes production behavior.
const SCALAR_CONTROL: &str = "start\n.bfor item in 0..1024\nentry\n.if item&1\nvalue .const item+3\n.else\nvalue .const item+5\n.endif\n.byte value&255\n.word entry-start\n moveq #item&127,d0\n nop\n.endfor\n";

fn source(cpu: &str, body: &str) -> String {
    format!(".module main\n.cpu {cpu}\n{body}.endmodule\n")
}

fn combined_positive() -> (String, Vec<u8>) {
    let mut body = String::new();
    let mut expected = Vec::new();
    for (index, (_, scenario, bytes)) in POSITIVE.iter().enumerate() {
        let scenario = scenario.replace(
            "main.original",
            &format!("main.named_case_{index}.original"),
        );
        body.push_str(&format!(
            ".namespace named_case_{index}\n{scenario}.endnamespace\n"
        ));
        expected.extend_from_slice(bytes);
    }
    (body, expected)
}

fn raw_hunk(cpu: &str) -> String {
    format!(".module main\n.cpu {cpu}\n.section code,kind=code\nitems .bfor item in {{2,4}}\n.byte item\nentry .byte item+1\nvalue .const item+10\n.endfor\n.long items[1].entry\n.byte items[1].value\n.endsection\n.section data,kind=data\n.byte 9\n.endsection\n.output \"out.hunk\",format=hunk,sections=code,data\n.endmodule\n")
}

fn dotted_hunk(cpu: &str) -> String {
    alias_hunk(cpu).replace("(saved).entry", "saved.entry")
}

fn alias_hunk(cpu: &str) -> String {
    raw_hunk(cpu).replace(
        ".long items[1].entry\n",
        ".long items[1].entry\nsaved .const items[1]\n.long saved+4\n.long (saved).entry+1\n",
    )
}

#[test]
fn native_named_scoped_loops_rust_oracles() {
    let dir = scratch();
    for cpu in ["68020", "6502"] {
        for (name, body, expected) in POSITIVE {
            assert_eq!(
                oracle(&dir.0, &source(cpu, body))
                    .unwrap_or_else(|error| panic!("{cpu}/{name}: {error}")),
                *expected,
                "{cpu}/{name}"
            );
        }
        for (name, body) in BAD {
            assert!(
                oracle(&dir.0, &source(cpu, body)).is_err(),
                "Rust accepted {cpu}/{name}"
            );
        }
        let (body, expected) = combined_positive();
        assert_eq!(
            oracle(&dir.0, &source(cpu, &body)).unwrap(),
            expected,
            "{cpu}/combined-positive"
        );
    }
}

#[test]
fn native_named_scoped_loops_hunk_rust_oracles() {
    let dir = scratch();
    for cpu in ["68020", "6502"] {
        let image = hunk_oracle(&dir.0, &raw_hunk(cpu));
        let segments = hunk::segments(&image).unwrap();
        assert_eq!(segments.len(), 2);
        assert_eq!(segments[0].kind, 0x3e9);
        let address = if cpu == "6502" {
            [3, 0, 0, 0]
        } else {
            [0, 0, 0, 3]
        };
        let expected: Vec<_> = [2, 3, 4, 5]
            .into_iter()
            .chain(address)
            .chain([14, 0, 0, 0])
            .collect();
        assert_eq!(segments[0].payload, expected);
        assert_eq!(segments[0].relocations, [(4, 0)]);
        assert_eq!(segments[1].payload, [9, 0, 0, 0]);
        assert!(segments[1].relocations.is_empty());

        let image = hunk_oracle(&dir.0, &dotted_hunk(cpu));
        assert_eq!(image, hunk_oracle(&dir.0, &alias_hunk(cpu)));
        let segments = hunk::segments(&image).unwrap();
        let word = |value: u32| {
            if cpu == "6502" {
                value.to_le_bytes()
            } else {
                value.to_be_bytes()
            }
        };
        let expected: Vec<_> = [2, 3, 4, 5]
            .into_iter()
            .chain(word(3))
            .chain(word(6))
            .chain(word(4))
            .chain([14, 0, 0, 0])
            .collect();
        assert_eq!(segments[0].payload, expected);
        assert_eq!(segments[0].relocations, [(4, 0), (8, 0), (12, 0)]);
        assert_eq!(segments[1].payload, [9, 0, 0, 0]);
    }
}

#[test]
#[ignore = "requires configured FS-UAE; labeled scoped repetition and indexed members"]
fn native_named_scoped_loops_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_NAMED_SCOPED_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let filter = std::env::var("OPFORGE_NAMED_SCOPED_FILTER").unwrap_or_default();
    let cpus = std::env::var("OPFORGE_NAMED_SCOPED_CPUS").unwrap_or_else(|_| "68020,6502".into());
    let selected =
        |name: &str| filter.is_empty() || filter.split(',').any(|part| name.contains(part.trim()));
    let (combined, _) = combined_positive();
    let mut failures = Vec::new();
    let mut attempted = 0;
    for cpu in cpus.split(',').map(str::trim) {
        assert!(
            matches!(cpu, "68020" | "6502"),
            "unknown named scoped fixture CPU {cpu}"
        );
        for (name, body, bad) in std::iter::once(("combined-positive", combined.as_str(), false))
            .chain(
                POSITIVE
                    .iter()
                    .filter(|_| !filter.is_empty())
                    .map(|(n, b, _)| (*n, *b, false)),
            )
            .chain(BAD.iter().map(|(n, b)| (*n, *b, true)))
        {
            if !selected(name) {
                continue;
            }
            attempted += 1;
            if std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                run_case(
                    &root,
                    &dir.0,
                    &image,
                    &format!("named-scoped-{cpu}/{name}"),
                    cpu,
                    &source(cpu, body),
                    bad,
                );
            }))
            .is_err()
            {
                failures.push(format!("{cpu}/{name}"));
            }
        }
        for (name, source) in [
            ("raw-hunk", raw_hunk(cpu)),
            ("raw-alias-hunk", alias_hunk(cpu)),
            ("raw-dotted-alias-hunk", dotted_hunk(cpu)),
        ] {
            if !selected(name) {
                continue;
            }
            attempted += 1;
            if std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                let expected = hunk_oracle(&dir.0, &source);
                native_case(
                    &root,
                    &image,
                    &format!("named-scoped-{cpu}/{name}"),
                    &source,
                    "Work:entry.asm --hunk Work:out.hunk",
                    &expected,
                    false,
                );
            }))
            .is_err()
            {
                failures.push(format!("{cpu}/{name}"));
            }
        }
        if cpu == "68020" && !filter.is_empty() && selected("scalar-control") {
            attempted += 1;
            if std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                run_case(
                    &root,
                    &dir.0,
                    &image,
                    "named-scoped-scalar-control",
                    cpu,
                    &source(cpu, SCALAR_CONTROL),
                    false,
                );
            }))
            .is_err()
            {
                failures.push("68020/scalar-control".into());
            }
        }
    }
    assert!(
        attempted > 0,
        "named scoped filter selected no cases: {filter}"
    );
    assert!(
        failures.is_empty(),
        "named scoped cases failed: {failures:?}; all selected cases were attempted"
    );
}

// Dotted aliases lower to the shared numeric postfix grammar. Complete qualified
// declarations retain priority; grouping explicitly requests member semantics.
const DOTTED_POSITIVE: &[(&str, &str, &[u8])] = &[
    ("lexical-aliases", ".namespace first\nitems .bfor 1\nvalue .const 12\n.byte 2\n.endfor\nsaved .const items[0]\n.byte saved.value\n.endnamespace\n.namespace second\nitems .bfor 1\nvalue .const 24\n.byte 3\n.endfor\nsaved .const items[0]\n.byte saved.value\n.endnamespace\n", &[2,12,3,24]),
    ("inactive-forward", ".if 0\n.byte saved.value\n.endif\nitems .bfor 1\nvalue .const 12\n.byte 2\n.endfor\nsaved .const items[0]\n.byte saved.value\n", &[2,12]),
    ("plain-record", "items .bfor item in {2,4}\nvalue .const item+10\n.byte item\n.endfor\nsaved .const items[0]\n.byte saved.value\n", &[2,4,12]),
    ("namespace-record", ".namespace library\nitems .bfor item in {2,4}\nvalue .const item+10\n.byte item\n.endfor\nsaved .const items[1]\n.endnamespace\n.byte library.saved.value,main.library.saved.value\n", &[2,4,14,14]),
    ("nested-record", "start\nouter .bfor item in {2,4}\ninner .bfor child in {7,8}\nentry .byte child\nvalue .const item+child\n.endfor\n.endfor\nsaved .const outer[1]\nchild .const saved.inner[1]\n.byte saved.inner[0].value,child.value,child.entry-start\n", &[7,8,7,8,11,12,3]),
    ("qualified-scalar", "scalar .const 5\nscalar.child .const 17\n.byte scalar.child\n", &[17]),
    ("record-qualified-collision", "items .bfor 1\nvalue .const 12\n.byte 2\n.endfor\nsaved .const items[0]\nsaved.value .const 99\n.byte saved.value,(saved).value\n", &[2,99,12]),
    ("forward-qualified-record", "items .bfor 1\nvalue .const 12\n.byte 2\n.endfor\nsaved .const items[0]\n.byte saved.value,(saved).value\nsaved.value .const 99\n", &[2,99,12]),
    ("forward-qualified-scalar", "scalar .const 5\n.byte scalar.child\nscalar.child .const 17\n", &[17]),
];

const DOTTED_BAD: &[(&str, &str)] = &[
    ("scalar-prefix-owner-rejects-member", "items .bfor 1\ninner .bfor 1\nvalue .const 12\n.byte 2\n.endfor\nchild .const inner[0]\n.endfor\nsaved .const items[0]\nsaved.child .const 5\n.byte saved.child.value\n"),
    ("missing-record-member", "items .bfor 1\nvalue .const 12\n.byte 2\n.endfor\nsaved .const items[0]\n.byte saved.missing\n"),
    ("longest-record-missing-member", "items .bfor 1\ninner .bfor 1\nvalue .const 12\n.byte 2\n.endfor\nchild .const inner[0]\n.endfor\nother .bfor 1\nother_value .const 9\n.byte 3\n.endfor\nsaved .const items[0]\nsaved.child .const other[0]\n.byte saved.child.value\n"),
];

const FORWARD_RECORD: &str = ".byte saved.value\nitems .bfor item in {2,4}\nvalue .const item+10\n.byte item\n.endfor\nsaved .const items[0]\n";
const FORWARD_GROUPED_RECORD: &str = ".byte (saved).value\nitems .bfor item in {2,4}\nvalue .const item+10\n.byte item\n.endfor\nsaved .const items[0]\n";

const FORWARD_BINDINGS: &[(&str, &str, &[u8])] = &[
    ("forward-record", FORWARD_RECORD, &[12, 2, 4]),
    ("forward-record-grouped", FORWARD_GROUPED_RECORD, &[12, 2, 4]),
    ("forward-record-qualified-priority", ".byte saved.value\nitems .bfor item in {2,4}\nvalue .const item+10\n.byte item\n.endfor\nsaved .const items[0]\nsaved.value .const 99\n", &[99,2,4]),
    ("forward-record-longest-owner", ".byte saved.child.value\nitems .bfor 1\nvalue .const 12\n.byte 2\n.endfor\nsaved .const items[0]\nsaved.child .const items[0]\n", &[12,2]),
];

fn combined_dotted() -> (String, Vec<u8>) {
    let mut body = String::new();
    let mut expected = Vec::new();
    for (index, (_, scenario, bytes)) in DOTTED_POSITIVE.iter().enumerate() {
        let scenario = scenario
            .replace("main.", &format!("main.dotted_case_{index}."))
            .replace("scalar", &format!("scalar_case_{index}"))
            .replace("saved", &format!("saved_case_{index}"));
        body.push_str(&format!(
            ".namespace dotted_case_{index}\n{scenario}.endnamespace\n"
        ));
        expected.extend_from_slice(bytes);
    }
    (body, expected)
}

#[test]
fn native_named_record_dotted_alias_rust_oracle() {
    let dir = scratch();
    for cpu in ["68020", "6502"] {
        for (name, body, expected) in DOTTED_POSITIVE {
            assert_eq!(
                oracle(&dir.0, &source(cpu, body))
                    .unwrap_or_else(|error| panic!("{cpu}/{name}: {error}")),
                *expected,
                "{cpu}/{name}"
            );
        }
        for (name, body) in DOTTED_BAD {
            assert!(
                oracle(&dir.0, &source(cpu, body)).is_err(),
                "Rust accepted {cpu}/{name}"
            );
        }
        let (body, expected) = combined_dotted();
        assert_eq!(oracle(&dir.0, &source(cpu, &body)).unwrap(), expected);
    }
}

#[test]
fn native_named_record_forward_binding_rust_oracle() {
    let dir = scratch();
    for cpu in ["68020", "6502"] {
        for (name, body, expected) in FORWARD_BINDINGS {
            assert_eq!(
                oracle(&dir.0, &source(cpu, body)).unwrap(),
                *expected,
                "{cpu}/{name}"
            );
        }
        let body = "scalar .const 5\n.byte scalar.child\nscalar.child .const 17\n";
        assert_eq!(oracle(&dir.0, &source(cpu, body)).unwrap(), [17]);
    }
}

#[test]
fn native_named_record_forward_grouped_rust_oracle() {
    let dir = scratch();
    for cpu in ["68020", "6502"] {
        assert_eq!(
            oracle(&dir.0, &source(cpu, FORWARD_GROUPED_RECORD)).unwrap(),
            [12, 2, 4]
        );
    }
}

#[test]
#[ignore = "requires fresh FS-UAE numeric forward-binding and ownership proofs"]
fn native_named_record_forward_binding_batch_fs_uae() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_NAMED_SCOPED_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let (combined, expected) = combined_dotted();
    let mut cases = Vec::new();
    for cpu in ["68020", "6502"] {
        for (name, body, bytes) in std::iter::once((
            "combined-dotted",
            combined.as_str(),
            Some(expected.as_slice()),
        ))
        .chain(
            FORWARD_BINDINGS
                .iter()
                .map(|(name, body, bytes)| (*name, *body, Some(*bytes))),
        )
        .chain(DOTTED_BAD.iter().map(|(name, body)| (*name, *body, None)))
        {
            cases.push(super::native_source_cases::Case {
                name: format!("forward-binding-{cpu}-{name}"),
                cpu: cpu.into(),
                files: vec![("entry.asm", source(cpu, body))],
                expected: bytes.map(<[u8]>::to_vec),
            });
        }
    }
    super::native_source_cases::run(&root, &image, &cases);
}

#[test]
#[ignore = "requires configured FS-UAE; dotted aliases and qualified symbol priority"]
fn native_named_record_dotted_alias_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_NAMED_SCOPED_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let filter = std::env::var("OPFORGE_NAMED_SCOPED_FILTER").unwrap_or_default();
    let cpus = std::env::var("OPFORGE_NAMED_SCOPED_CPUS").unwrap_or_else(|_| "68020,6502".into());
    let selected =
        |name: &str| filter.is_empty() || filter.split(',').any(|part| name.contains(part.trim()));
    let (combined, _) = combined_dotted();
    let mut failures = Vec::new();
    let mut attempted = 0;
    for cpu in cpus.split(',').map(str::trim) {
        assert!(matches!(cpu, "68020" | "6502"));
        for (name, body, bad) in std::iter::once(("combined-dotted", combined.as_str(), false))
            .chain(
                DOTTED_POSITIVE
                    .iter()
                    .filter(|_| !filter.is_empty())
                    .map(|(n, b, _)| (*n, *b, false)),
            )
            .chain(DOTTED_BAD.iter().map(|(n, b)| (*n, *b, true)))
            .chain(
                FORWARD_BINDINGS
                    .iter()
                    .map(|(name, body, _)| (*name, *body, false)),
            )
        {
            if !selected(name) {
                continue;
            }
            attempted += 1;
            if std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                run_case(
                    &root,
                    &dir.0,
                    &image,
                    &format!("dotted-{cpu}/{name}"),
                    cpu,
                    &source(cpu, body),
                    bad,
                );
            }))
            .is_err()
            {
                failures.push(format!("{cpu}/{name}"));
            }
        }
    }
    assert!(attempted > 0, "dotted filter selected no cases: {filter}");
    assert!(
        failures.is_empty(),
        "dotted cases failed: {failures:?}; all selected cases were attempted"
    );
}

fn anonymous_block_cases() -> Vec<super::native_source_cases::Case> {
    let mut cases = [
        ("minimal", ".block\nvalue .const 7\n.byte value\n.bend\n", Some(vec![7])),
        ("named-control", "Named .block\nvalue .const 7\n.byte value\n.bend\n", Some(vec![7])),
        ("inactive", ".if 0\n.block\n.byte Missing\n.bend\n.endif\n.byte 1\n", Some(vec![1])),
        ("nested", ".block\nvalue .const 1\n.byte value\n.block\nvalue .const 2\n.byte value\n.bend\n.byte value\n.bend\n", Some(vec![1,2,1])),
        ("nested-named-control", "Outer .block\nvalue .const 1\n.byte value\nInner .block\nvalue .const 2\n.byte value\n.bend\n.byte value\n.bend\n", Some(vec![1,2,1])),
        ("named-child", ".block\nNamed .block\nchild .const 9\n.byte child\n.bend\n.byte Named.child\n.bend\n.byte 3\n", Some(vec![9,9,3])),
        ("anonymous-in-named", "Outer .block\nvalue .const 1\n.block\nvalue .const 2\n.byte value\n.bend\n.byte value\n.bend\n", Some(vec![2,1])),
        ("forward", ".block\n.word forward\n.byte 1\nforward: .byte 2\n.bend\n", Some(vec![3,16,1,2])),
        ("macro", "emit .macro\nlocal .const 9\n.block\ninside .const 4\n.byte inside\n.bend\n.byte local\n.endmacro\n.emit\n.emit\n", Some(vec![4,9,4,9])),
        ("loop", ".block\n.bfor 2\n.block\nlocal .const 5\n.byte local\n.bend\n.endfor\n.bend\n", Some(vec![5,5])),
        ("stray-close", ".bend\n", None),
        ("missing-close", ".block\n.byte 1\n", None),
    ].into_iter().map(|(name,body,expected)|super::native_source_cases::Case {
        name:format!("anonymous-block-{name}"),cpu:"6502".into(),
        files:vec![("entry.asm",format!(".module main\n.cpu 6502\n.org $1000\n{body}.endmodule\n"))],expected,
    }).collect::<Vec<_>>();
    cases.push(super::native_source_cases::Case {
        name:"anonymous-block-visibility-restore".into(),cpu:"6502".into(),
        files:vec![("entry.asm",".module main\n.cpu 6502\n.org $1000\n.use provider as p\n.byte p.Published\n.endmodule\n.module provider\n.cpu 6502\n.pub\n.block\n.priv\nlocal .const 3\n.bend\nPublished .const 7\n.endmodule\n".into())],expected:Some(vec![7]),
    });
    cases
}

#[test]
fn native_anonymous_blocks_rust_controls() {
    let dir = scratch();
    for case in anonymous_block_cases() {
        let actual = oracle(&dir.0, &case.files[0].1);
        match case.expected {
            Some(expected) => assert_eq!(
                actual.unwrap_or_else(|error| panic!("{}: {error}", case.name)),
                expected,
                "{}",
                case.name
            ),
            None => assert!(actual.is_err(), "{} must reject", case.name),
        }
    }
}

#[test]
#[ignore = "fresh anonymous block breadth; requires FS-UAE and OPFORGE_ANONYMOUS_BLOCK_IMAGE"]
fn native_anonymous_blocks_fs_uae() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let image =
        fs::read(std::env::var_os("OPFORGE_ANONYMOUS_BLOCK_IMAGE").expect("frozen native image"))
            .unwrap();
    super::native_source_cases::run(&root, &image, &anonymous_block_cases());
}

fn anonymous_forward_loop_cases() -> Vec<super::native_source_cases::Case> {
    // Retain the map BIN prerequisite exactly, then vary one structural factor.
    // Every expected byte sequence is independently fixed before native execution.
    let original = "emit .macro\nlocal .const 9\n.byte local\n.endmacro\n.block\nHead: .byte 1\n.bend\n lda Forward\n.bfor 2\n.emit\n.endfor\nForward: .byte 3\n";
    let bytes = vec![1, 0xad, 6, 0, 9, 9, 3];
    [
        ("original", original.to_string(), bytes.clone()),
        (
            "no-anonymous-block",
            original.replace(".block\nHead: .byte 1\n.bend\n", "Head: .byte 1\n"),
            bytes.clone(),
        ),
        (
            "no-forward-load",
            original.replace(" lda Forward\n", ""),
            vec![1, 9, 9, 3],
        ),
        (
            "literal-load-bytes",
            original.replace(" lda Forward\n", ".byte $ad,6,0\n"),
            bytes.clone(),
        ),
        (
            "two-literal-calls",
            original.replace(".bfor 2\n.emit\n.endfor\n", ".emit\n.emit\n"),
            bytes.clone(),
        ),
        (
            "macro-byte-body",
            original.replace("local .const 9\n.byte local\n", ".byte 9\n"),
            bytes.clone(),
        ),
        (
            "loop-byte-body",
            original.replace(".bfor 2\n.emit\n.endfor\n", ".bfor 2\n.byte 9\n.endfor\n"),
            bytes.clone(),
        ),
        (
            "plain-forward",
            "Head: .byte 1\n lda Forward\n.byte 9,9\nForward: .byte 3\n".into(),
            bytes,
        ),
    ]
    .into_iter()
    .map(|(name, body, expected)| super::native_source_cases::Case {
        name: format!("anonymous-forward-{name}"),
        cpu: "6502".into(),
        files: vec![("entry.asm", source("6502", &format!(".org 0\n{body}")))],
        expected: Some(expected),
    })
    .collect()
}

fn qualify_anonymous_forward_loop_cases(cases: &mut [super::native_source_cases::Case]) {
    let dir = scratch();
    for case in cases {
        let actual = oracle(&dir.0, &case.files[0].1)
            .unwrap_or_else(|error| panic!("{}: {error}", case.name));
        assert_eq!(Some(&actual), case.expected.as_ref(), "{}", case.name);
        case.expected = Some(actual);
    }
}

#[test]
fn native_anonymous_forward_loop_rust_controls() {
    let mut cases = anonymous_forward_loop_cases();
    assert_eq!(cases.len(), 8);
    qualify_anonymous_forward_loop_cases(&mut cases);
}

#[test]
#[ignore = "requires frozen OPFORGE_ANONYMOUS_BLOCK_IMAGE; anonymous/forward/macro/loop isolation"]
fn native_anonymous_forward_loop_isolation_fs_uae() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let image =
        fs::read(std::env::var_os("OPFORGE_ANONYMOUS_BLOCK_IMAGE").expect("frozen native image"))
            .unwrap();
    let mut cases = anonymous_forward_loop_cases();
    assert_eq!(cases.len(), 8);
    qualify_anonymous_forward_loop_cases(&mut cases);
    super::native_source_cases::run(&root, &image, &cases);
}
