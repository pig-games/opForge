//! Imported numeric routes must retain their provider and member suffix.
use super::native_active_includes::live_oracle;
use super::native_iterable_loops::{build_image, oracle, scratch};
use super::native_source_cases::{self, Case};
use super::*;

const PROVIDERS: &str = r#".module catalog
.cpu 68020
.pub
VALUE .const 11
.endmodule
.module catalog.deep
.cpu 68020
.pub
VALUE .const 29
Info .struct
value .byte ?
.endstruct
SAVED .const Info{value:43}
.endmodule
"#;

fn cases() -> Vec<Case> {
    [
        (
            "numeric-namespace-overlapping-module-aliases",
            // Registered ancestors must not divert a distinct descendant alias.
            ".use catalog as c\n.use catalog.deep as d\n .byte c.VALUE,d.VALUE\n",
            vec![11, 29],
        ),
        (
            "numeric-namespace-fully-qualified-descendant",
            ".use catalog.deep\n.byte catalog.deep.VALUE,catalog.deep.SAVED.value\n",
            vec![29, 43],
        ),
        (
            "numeric-namespace-selected-wildcard-shadow",
            // Selected and wildcard scalar routes share a provider. Local reuse
            // must still win in a nested scope; qualified struct suffixes are
            // covered independently above.
            ".use catalog.deep (VALUE as chosen)\n.use catalog.deep (*)\n.byte chosen,VALUE\n.namespace inner\nchosen .const 7\n.byte chosen\n.endnamespace\n.byte chosen\n",
            vec![29, 29, 7, 29],
        ),
    ]
    .into_iter()
    .map(|(name, body, expected)| case(name, body, expected))
    .collect()
}

fn namespace_length_fallback() -> Case {
    // The unchanged afe21bcb native image rejects the long closing directive
    // at line 13, after the dotted member itself has resolved.
    namespace_length_case(
        "numeric-namespace-overlong-dotted-candidate-ancestor-fallback",
        "schema.value.more",
        vec![7],
    )
}

fn namespace_length_bare_case() -> Case {
    // The unchanged afe21bcb native image rejects at line 12: qualifying the
    // bare LONGVALUE occurrence exceeds 255 bytes before ancestor lookup.
    namespace_length_case(
        "numeric-namespace-overlong-candidate-ancestor-fallback",
        "schema.value.more,LONGVALUE",
        vec![7, 9],
    )
}

fn namespace_length_case(name: &str, operands: &str, expected: Vec<u8>) -> Case {
    let nested = "n".repeat(240);
    case(
        name,
        &format!(
            ".namespace outer\nLONGVALUE .const 9\n.namespace schema\nInfo .struct\nmore .byte ?\n.endstruct\nvalue .const Info{{more:7}}\n.endnamespace\n.namespace {nested}\n.byte {operands}\n.endnamespace\n.endnamespace\n"
        ),
        expected,
    )
}

fn namespace_length_cases() -> Vec<Case> {
    let mut cases = vec![namespace_length_bare_case(), namespace_length_fallback()];
    for (name, length, body, expected) in [
        ("literal-long-close", 240, ".namespace outer\n.namespace $NS\n.byte 1\n.endnamespace\n.endnamespace\n", Some(vec![1])),
        ("maximum-scope", 245, ".namespace outer\nLONGVALUE .const 9\n.namespace $NS\n.byte LONGVALUE\n.endnamespace\n.endnamespace\n", Some(vec![9])),
        ("forward-bare", 240, ".namespace outer\n.namespace $NS\n.byte LONGVALUE\n.endnamespace\nLONGVALUE .const 9\n.endnamespace\n", Some(vec![9])),
        ("module-ancestor", 240, "LONGVALUE .const 9\n.namespace outer\n.namespace $NS\n.byte LONGVALUE\n.endnamespace\n.endnamespace\n", Some(vec![9])),
        ("multiple-oversized-ancestors", 240, ".namespace outer\nLONGVALUE .const 9\n.namespace $NS\n.namespace xyz\n.byte LONGVALUE\n.endnamespace\n.endnamespace\n.endnamespace\n", Some(vec![9])),
        ("nearest-ancestor", 230, ".namespace outer\nLONGVALUE .const 9\n.namespace $NS\nLONGVALUE .const 17\n.namespace innerscope\n.byte LONGVALUE\n.endnamespace\n.endnamespace\n.endnamespace\n", Some(vec![17])),
        ("declaration-at-limit", 240, ".namespace outer\nITEM .const 9\n.namespace $NS\nITEM .const 17\n.byte ITEM\n.endnamespace\n.byte ITEM\n.endnamespace\n", Some(vec![17,9])),
        ("snapshot", 240, ".namespace outer\nLONGVALUE .const 9\n.namespace $NS\ns .const LONGVALUE\n.byte s\n.endnamespace\n.endnamespace\n", Some(vec![9])),
        ("mutable-read", 240, ".namespace outer\nLONGVALUE .var 9\n.namespace $NS\ns .const LONGVALUE\n.byte LONGVALUE,s\n.endnamespace\n.endnamespace\n", Some(vec![9,9])),
        ("compound-bare-base", 240, ".namespace outer\nInfo .struct\nmore .byte ?\n.endstruct\nLONGVALUE .const Info{more:7}\n.namespace $NS\n.byte LONGVALUE.more\n.endnamespace\n.endnamespace\n", Some(vec![7])),
        ("forward-compound-base", 240, ".namespace outer\nInfo .struct\nmore .byte ?\n.endstruct\n.namespace $NS\n.byte LONGVALUE.more\n.endnamespace\nLONGVALUE .const Info{more:7}\n.endnamespace\n", Some(vec![7])),
        ("separate-owners", 240, ".namespace first\nLONGVALUE .const 9\n.namespace $NS\n.byte LONGVALUE\n.endnamespace\n.endnamespace\n.namespace other\nLONGVALUE .const 17\n.namespace $NS\n.byte LONGVALUE\n.endnamespace\n.endnamespace\n", Some(vec![9,17])),
        ("imported-member", 240, ".use catalog.deep as d\n.namespace outer\nLONGVALUE .const 9\n.namespace $NS\n.byte d.SAVED.value,LONGVALUE\n.endnamespace\n.endnamespace\n", Some(vec![43,9])),
        ("selected-import", 240, ".use catalog.deep (VALUE as LONGVALUE)\n.namespace outer\n.namespace $NS\n.byte LONGVALUE\n.endnamespace\n.endnamespace\n", Some(vec![29])),
        ("inactive-missing", 240, ".namespace outer\n.namespace $NS\n.if 0\n.byte MISSING_LONG\n.endif\n.byte 1\n.endnamespace\n.endnamespace\n", Some(vec![1])),
        ("missing", 240, ".namespace outer\n.namespace $NS\n.byte MISSING_LONG\n.endnamespace\n.endnamespace\n", None),
        ("missing-field", 240, ".namespace outer\nInfo .struct\nmore .byte ?\n.endstruct\nLONGVALUE .const Info{more:7}\n.namespace $NS\n.byte LONGVALUE.missing\n.endnamespace\n.endnamespace\n", None),
        ("inactive-ancestor", 240, ".namespace outer\n.if 0\nLONGVALUE .const 9\n.endif\n.namespace $NS\n.byte LONGVALUE\n.endnamespace\n.endnamespace\n", None),
    ] {
        let mut item = case(
            &format!("numeric-namespace-length-{name}"),
            &body.replace("$NS", &"n".repeat(length)),
            vec![],
        );
        item.expected = expected;
        cases.push(item);
    }
    cpu_cases(cases)
}

fn namespace_length_limits() -> Vec<Case> {
    [
        ("constant", "LARGE .const 9\n.byte 1\n"),
        ("block", "LARGE .block\n.byte 1\n.bend\n"),
        ("namespace", ".namespace LARGE\n.byte 1\n.endnamespace\n"),
        ("template", "LARGE .macro\n.byte 2\n.endmacro\n.byte 1\n"),
        ("struct", "LARGE .struct\nx .byte ?\n.endstruct\n.byte 1\n"),
        ("anonymous-loop", ".bfor 1\n.byte 1\n.endfor\n"),
    ]
    .into_iter()
    .map(|(name, body)| {
        case(
            &format!("numeric-namespace-length-limit-{name}"),
            &format!(
                ".namespace outer\n.namespace {}\n{body}.endnamespace\n.endnamespace\n",
                "n".repeat(240)
            ),
            vec![1],
        )
    })
    .collect()
}

fn aliased_block_member_case() -> Case {
    // Block-owned compound exports share the same qualified-prefix lookup.
    Case {
        name: "numeric-namespace-aliased-block-member".into(),
        cpu: "68020".into(),
        files: vec![("entry.asm", ".module app\n.cpu 68020\n.use records as r\n.byte r.routine.saved.value\n.endmodule\n.module records\n.cpu 68020\n.pub\nroutine .block\nInfo .struct\nvalue .byte ?\n.endstruct\nsaved .const Info{value:43}\n.byte $a5\n.bend\n.endmodule\n".into())],
        expected: Some(vec![0xa5, 43]),
    }
}

fn case(name: &str, body: &str, expected: Vec<u8>) -> Case {
    Case {
        name: name.into(),
        cpu: "68020".into(),
        files: vec![(
            "entry.asm",
            format!(".module app\n.cpu 68020\n{body}.endmodule\n{PROVIDERS}"),
        )],
        expected: Some(expected),
    }
}

fn overlapping_prefix_case() -> Case {
    // a202f115 rejects this at preparation step 2. The failing reference is
    // d.SAVED.value: import admission hydrates the canonical base, but the
    // member plan must also resolve the original alias prefix to that base.
    case(
        "numeric-namespace-longest-module-prefix",
        ".use catalog\n.use catalog.deep\n.use catalog.deep as d\n.byte catalog.VALUE,catalog.deep.VALUE,d.VALUE,catalog.deep.SAVED.value,d.SAVED.value\n",
        vec![11, 29, 29, 43, 43],
    )
}

fn alias_member_collision_case() -> Case {
    // 8e6331b6 rejects at preparation step 2; Rust selects the imported
    // member despite the local declaration with the original alias spelling.
    case(
        "numeric-namespace-alias-member-lexical-collision",
        ".use catalog.deep as d\n.namespace inner\nd.SAVED.value .const 7\n.byte d.SAVED.value\n.endnamespace\n.byte d.SAVED.value\n",
        vec![43, 43],
    )
}

fn cpu_cases(cases: Vec<Case>) -> Vec<Case> {
    cases
        .into_iter()
        .flat_map(|item| {
            ["68020", "6502"].map(|cpu| Case {
                name: item.name.clone(),
                cpu: cpu.into(),
                files: item
                    .files
                    .iter()
                    .map(|(path, source)| {
                        (*path, source.replace(".cpu 68020", &format!(".cpu {cpu}")))
                    })
                    .collect(),
                expected: item.expected.clone(),
            })
        })
        .collect()
}

fn alias_collision_cases() -> Vec<Case> {
    let mut cases = vec![alias_member_collision_case()];
    for (name, body, expected) in [
        ("module-whole", ".use catalog.deep as d\nd.SAVED.value .const 7\n.byte d.SAVED.value\n", Some(vec![43])),
        ("forward-whole", ".use catalog.deep as d\n.byte d.SAVED.value\nd.SAVED.value .const 7\n.byte d.SAVED.value\n", Some(vec![43,43])),
        ("scalar", ".use catalog.deep as d\nd.VALUE .const 7\n.byte d.VALUE\n", Some(vec![29])),
        ("base", ".use catalog.deep as d\nd.SAVED .const catalog.deep.Info{value:7}\n.byte d.SAVED.value\n", Some(vec![43])),
        ("bare-local", ".use catalog.deep as d\nd .const 7\n.byte d,d.SAVED.value\n", Some(vec![7,43])),
        ("implicit-leaf", ".use catalog.deep\ndeep.SAVED.value .const 7\n.byte deep.SAVED.value\n", Some(vec![43])),
        ("snapshot", ".use catalog.deep as d\nd.SAVED.value .const 7\nchosen .const d.SAVED.value\n.byte chosen\n", Some(vec![43])),
        ("local-without-import", "local.value .const 7\n.namespace inner\n.byte local.value\n.endnamespace\n", Some(vec![7])),
        ("missing-export", ".use catalog.deep as d\nd.MISSING.value .const 7\n.byte d.MISSING.value\n", None),
        ("missing-field", ".use catalog.deep as d\nd.SAVED.missing .const 7\n.byte d.SAVED.missing\n", None),
        ("canonical-relative-whole", ".use catalog.deep as d\n.namespace inner\n.namespace catalog\n.namespace deep\n.namespace SAVED\nvalue .const 7\n.endnamespace\n.endnamespace\n.endnamespace\n.byte d.SAVED.value,catalog.deep.SAVED.value\n.endnamespace\n", Some(vec![43,43])),
        ("canonical-relative-base", ".use catalog.deep as d\n.namespace inner\n.namespace catalog\n.namespace deep\nSAVED .const catalog.deep.Info{value:7}\n.endnamespace\n.endnamespace\n.byte d.SAVED.value,catalog.deep.SAVED.value\n.endnamespace\n", Some(vec![43,43])),
        ("overlapping-imports", ".use catalog.deep as d\n.use catalog\nd.SAVED.value .const 7\n.byte d.SAVED.value,catalog.VALUE\n", Some(vec![43,11])),
        ("missing-relative-export", ".use catalog.deep as d\n.namespace inner\n.namespace d\n.namespace MISSING\nvalue .const 7\n.endnamespace\n.endnamespace\n.byte d.MISSING.value\n.endnamespace\n", None),
        ("ambiguous-local-whole", ".use catalog as c\n.use catalog.deep as d\ncatalog.deep.SAVED.value .const 7\n.byte catalog.deep.SAVED.value\n", None),
        ("inactive-ambiguous", ".use catalog as c\n.use catalog.deep as d\n.if 0\n.byte catalog.deep.SAVED.value\n.endif\n.byte 1\n", Some(vec![1])),
        ("inactive-missing", ".use catalog.deep as d\n.if 0\n.byte d.MISSING.value\n.endif\n.byte 1\n", Some(vec![1])),
        ("ambiguous-local-base", ".use catalog as c\n.use catalog.deep as d\nLocal .struct\nvalue .byte ?\n.endstruct\n.namespace inner\n.namespace catalog\n.namespace deep\nSAVED .const app.Local{value:7}\n.endnamespace\n.endnamespace\n.byte catalog.deep.SAVED.value\n.endnamespace\n", None),
        ("private-base", ".use catalog.deep as d\nd.HIDDEN.value .const 7\n.byte d.HIDDEN.value\n", None),
    ] {
        let mut item = case(&format!("numeric-namespace-alias-collision-{name}"),body,vec![]);
        item.expected = expected;
        if name == "private-base" {
            item.files[0].1 = item.files[0].1.replace("SAVED .const Info{value:43}","SAVED .const Info{value:43}\n.priv\nHIDDEN .const Info{value:17}");
        }
        cases.push(item);
    }
    cpu_cases(cases)
}

#[test]
fn native_numeric_namespace_alias_collision_rust_oracles() {
    assert_oracles(alias_collision_cases());
}

#[test]
fn native_numeric_namespace_length_rust_oracles() {
    assert_oracles(namespace_length_cases());
    assert_oracles(namespace_length_limits());
}

fn overlapping_prefix_cases() -> Vec<Case> {
    let imports = ".use catalog\n.use catalog.deep\n.use catalog.deep as d\n";
    let mut cases = vec![overlapping_prefix_case()];
    for (name, expression, expected) in [
        ("ancestor", "catalog.VALUE", 11),
        ("descendant", "catalog.deep.VALUE", 29),
        ("alias", "d.VALUE", 29),
        ("descendant-member", "catalog.deep.SAVED.value", 43),
        ("alias-member", "d.SAVED.value", 43),
    ] {
        cases.push(case(
            &format!("numeric-namespace-overlap-{name}"),
            &format!("{imports}.byte {expression}\n"),
            vec![expected],
        ));
    }
    for (index, order) in [[0, 2, 1], [1, 0, 2], [1, 2, 0], [2, 0, 1], [2, 1, 0]]
        .into_iter()
        .enumerate()
    {
        let imports = [
            ".use catalog\n",
            ".use catalog.deep\n",
            ".use catalog.deep as d\n",
        ];
        let body = order.map(|i| imports[i]).concat();
        cases.push(case(
            &format!("numeric-namespace-overlap-order-{index}"),
            &format!("{body}.byte d.SAVED.value,catalog.deep.VALUE,catalog.VALUE,catalog.deep.SAVED.value,d.VALUE,d.SAVED.value\n"),
            vec![43, 29, 11, 43, 29, 43],
        ));
    }
    for (name, body, expected) in [
        (
            "alias-member-alone",
            ".use catalog.deep as d\n.byte d.SAVED.value\n",
            vec![43],
        ),
        (
            "implicit-leaf-member",
            ".use catalog.deep\n.byte deep.SAVED.value\n",
            vec![43],
        ),
        (
            "folded-alias-member",
            ".use catalog.deep as d\n.byte D.saved.VALUE,d.SAVED.value\n",
            vec![43, 43],
        ),
        (
            "alias-member-nested-namespace",
            ".use catalog.deep as d\n.byte d.bundle.SAVED.value\n",
            vec![61],
        ),
        (
            "alias-member-snapshot",
            ".use catalog.deep as d\nchosen .const d.SAVED.value\n.byte chosen,d.SAVED.value\n",
            vec![43, 43],
        ),
    ] {
        let mut item = case(&format!("numeric-namespace-{name}"), body, expected);
        if name == "alias-member-nested-namespace" {
            item.files[0].1 = item.files[0].1.replace("SAVED .const Info{value:43}", "SAVED .const Info{value:43}\n .namespace bundle\nSAVED .const catalog.deep.Info{value:61}\n.endnamespace");
        }
        cases.push(item);
    }
    for (name, body) in [
        (
            "ambiguous-full-path",
            ".use catalog as c\n.use catalog.deep as d\n.byte catalog.deep.VALUE\n",
        ),
        (
            "ambiguous-full-path-member",
            ".use catalog as c\n.use catalog.deep as d\n.byte catalog.deep.SAVED.value\n",
        ),
        (
            "duplicate-alias",
            ".use catalog as d\n.use catalog.deep as d\n.byte d.VALUE\n",
        ),
        (
            "missing-member",
            ".use catalog.deep as d\n.byte d.SAVED.missing\n",
        ),
        (
            "private-member-base",
            ".use catalog.deep as d\n.byte d.HIDDEN.value\n",
        ),
    ] {
        let mut item = case(&format!("numeric-namespace-{name}"), body, vec![]);
        item.expected = None;
        if name == "private-member-base" {
            item.files[0].1 = item.files[0].1.replace(
                "SAVED .const Info{value:43}",
                "SAVED .const Info{value:43}\n.priv\nHIDDEN .const Info{value:17}",
            );
        }
        cases.push(item);
    }
    cpu_cases(cases)
}

#[test]
fn native_numeric_namespace_rust_oracles() {
    for case in cases().into_iter().chain([
        overlapping_prefix_case(),
        alias_member_collision_case(),
        aliased_block_member_case(),
        namespace_length_bare_case(),
        namespace_length_fallback(),
    ]) {
        let dir = scratch();
        assert_eq!(
            live_oracle(&dir.0, &case.files),
            case.expected.unwrap(),
            "{}",
            case.name
        );
    }
}

#[test]
fn native_numeric_namespace_overlapping_prefix_rust_oracles() {
    assert_oracles(overlapping_prefix_cases());
}

fn assert_oracles(cases: Vec<Case>) {
    for case in cases {
        let dir = scratch();
        let actual = oracle(&dir.0, &case.files[0].1);
        match case.expected {
            Some(expected) => {
                assert_eq!(
                    actual
                        .unwrap_or_else(|error| panic!("{} cpu={}: {error}", case.name, case.cpu)),
                    expected,
                    "{} cpu={}",
                    case.name,
                    case.cpu
                )
            }
            None => assert!(actual.is_err(), "{} cpu={}", case.name, case.cpu),
        }
    }
}

#[test]
#[ignore = "requires configured FS-UAE; numeric import provider and member routing"]
fn native_numeric_namespace_fs_uae() {
    run_native(&cases());
}

#[test]
#[ignore = "requires configured FS-UAE; overlapping module qualifiers and aliased member bases"]
fn native_numeric_namespace_overlapping_prefix_fs_uae() {
    run_native(&overlapping_prefix_cases());
}

#[test]
#[ignore = "requires configured FS-UAE; local declarations cannot capture imported member aliases"]
fn native_numeric_namespace_alias_collision_fs_uae() {
    run_native(&alias_collision_cases());
}

#[test]
#[ignore = "requires configured FS-UAE; aliased block-owned compound member"]
fn native_numeric_namespace_aliased_block_member_fs_uae() {
    run_native(&[aliased_block_member_case()]);
}

#[test]
#[ignore = "requires configured FS-UAE; bounded namespace candidates retain ancestor lookup"]
fn native_numeric_namespace_length_fs_uae() {
    run_native(&namespace_length_cases());
}

#[test]
#[ignore = "requires configured FS-UAE; native declaration length remains bounded"]
fn native_numeric_namespace_length_limits_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_TEMPLATE_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let cases = namespace_length_limits();
    assert_oracles(namespace_length_limits());
    let mut failures = Vec::new();
    for case in cases {
        if std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            native_source_cases::run_rejection(
                &root,
                &image,
                &case.cpu,
                &case.name,
                &case.files[0].1,
            );
        }))
        .is_err()
        {
            failures.push(case.name);
        }
    }
    assert!(
        failures.is_empty(),
        "native capacity failures: {failures:?}"
    );
}

fn run_native(cases: &[Case]) {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_TEMPLATE_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    if let Some(path) = std::env::var_os("OPFORGE_TEMPLATE_PACKAGE") {
        assert!(
            std::env::var_os("OPFORGE_TEMPLATE_IMAGE").is_some(),
            "an external package comparison requires OPFORGE_TEMPLATE_IMAGE"
        );
        let package = fs::read(path).unwrap();
        native_source_cases::run_with_packages(
            &root,
            &image,
            cases,
            &[OpforgeNativeCliGuestFile {
                relative_path: super::compact_self_host_export::SELF_HOST_ARCHIVE,
                bytes: &package,
            }],
        );
    } else {
        native_source_cases::run(&root, &image, cases);
    }
}
