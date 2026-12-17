//! Imported templates resolve exposed names to public canonical definitions.
use super::native_iterable_loops::{build_image, oracle, scratch};
use super::native_source_cases;
use super::*;

fn source(cpu: &str, imports: &str, body: &str, public: bool) -> String {
    let visibility = if public { ".pub" } else { ".priv" };
    format!(
        ".module provider\n.cpu {cpu}\n{visibility}\nforeign .macro value=7\n.byte .value\n.endmacro\ninline .segment value=9\n.byte .value\n.ends\n.endmodule\n.module app\n.cpu {cpu}\n{imports}{body}.endmodule\n"
    )
}

fn positive(cpu: &str) -> String {
    source(
        cpu,
        ".use provider (foreign as renamed, inline as renamed_segment)\n.use provider (foreign) as selected\n",
        // Aliases have distinct leaves, remain visible through lexical parents,
        // and do not capture a local reuse of the original spelling.
        "foreign .macro\n.byte 42\n.endmacro\n.namespace inner\n.byte renamed\n.ReNaMeD 3\n.renamed\n.renamed_segment 4\n.renamed_segment\n.selected.foreign 5\n.endnamespace\nWRAP .macro value\n.renamed .value\n.endmacro\n.WRAP 6\n.foreign\n.byte renamed\n",
        true,
    )
    // The canonical name owns both facets. Their import proxies must remain
    // separate even though both resolve the same exposed alias spelling.
    .replacen(".pub\n", ".pub\nforeign = 11\n", 1)
}

// All three names start with the same letter. The two aliases have
// lengths 7 and 15, and share a filter bit with the local name. A miss
// must leave the local intact, and a hit still needs exact comparison.
fn colliding_leaves(cpu: &str) -> String {
    format!(
        ".module provider\n.cpu {cpu}\n.pub\nalpha = 11\nbeta = 3\n.endmodule\n\
         .module app\n.cpu {cpu}\n.use provider (alpha as renamed, beta as renamedLongName)\n\
         redwood = 7\n.byte renamed, RENAMEDLONGNAME, redwood, ReNaMeD\n.endmodule\n"
    )
}

fn negatives(cpu: &str) -> Vec<(&'static str, String)> {
    vec![
        (
            "hidden-original-macro",
            source(
                cpu,
                ".use provider (foreign as renamed)\n",
                ".foreign\n",
                true,
            ),
        ),
        (
            "hidden-original-segment",
            source(
                cpu,
                ".use provider (inline as renamed)\n",
                ".inline\n",
                true,
            ),
        ),
        (
            "private-template-alias",
            source(
                cpu,
                ".use provider (foreign as renamed)\n",
                ".renamed\n",
                false,
            ),
        ),
        (
            "unselected-qualified-template",
            source(
                cpu,
                ".use provider (foreign) as selected\n",
                ".selected.inline\n",
                true,
            ),
        ),
    ]
}

#[test]
fn native_template_imports_rust_oracles() {
    let dir = scratch();
    for cpu in ["68020", "6502"] {
        assert_eq!(
            oracle(&dir.0, &positive(cpu)).unwrap(),
            [11, 3, 7, 4, 9, 5, 6, 42, 11]
        );
        assert_eq!(
            oracle(&dir.0, &colliding_leaves(cpu)).unwrap(),
            [11, 3, 7, 11]
        );
        for (name, source) in negatives(cpu) {
            assert!(
                oracle(&dir.0, &source).is_err(),
                "Rust accepted {cpu}/{name}"
            );
        }
    }
}

#[test]
#[ignore = "requires configured FS-UAE; selected template aliases and visibility"]
fn native_template_imports_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_TEMPLATE_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let filter = std::env::var("OPFORGE_TEMPLATE_CASES").unwrap_or_else(|_| "all".into());
    let mut selected = Vec::new();
    for cpu in ["68020", "6502"] {
        if filter == "all" || filter.split(',').any(|item| item == "colliding-leaves") {
            selected.push(native_source_cases::Case {
                name: "colliding-leaves".into(),
                cpu: cpu.into(),
                files: vec![("entry.asm", colliding_leaves(cpu))],
                expected: Some(vec![11, 3, 7, 11]),
            });
        }
        let cases = std::iter::once(("lexical-template-aliases", positive(cpu), false)).chain(
            negatives(cpu)
                .into_iter()
                .map(|(name, source)| (name, source, true)),
        );
        for (name, source, bad) in cases {
            if filter != "all" && !filter.split(',').any(|item| item == name) {
                continue;
            }
            selected.push(native_source_cases::Case {
                name: name.into(),
                cpu: cpu.into(),
                files: vec![("entry.asm", source)],
                expected: (!bad).then(|| vec![11, 3, 7, 4, 9, 5, 6, 42, 11]),
            });
        }
    }
    assert!(!selected.is_empty(), "template selector matched no case");
    native_source_cases::run_source_language_batch(&root, &image, &selected, 64);
}
