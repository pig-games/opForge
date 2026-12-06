//! Native correctness cases for the same source used by the desktop UI demo.
use super::native_iterable_loops::{build_image, oracle, scratch};
use super::native_source_cases::{run_diagnostic_batch_with_packages, Case};
use super::*;

const EDITOR: &str = include_str!("../../../../examples/structured_ui/editor.asm");
const TOOLBAR_CALL: &str = "        .Toolbar children=.Button \"Build\", \"buildProject\"\n";
const MISSING_TOOLBAR: &str = "EditorPane requires a Toolbar";

const IMMUTABLE_ASSIGNMENT: &str = "Cannot assign to an immutable structured macro local";

const INLINE_SPLICE: &str = r#".cpu 68000
.org 0
EMIT .macro InstructionList content
    .splice .content
.endmacro
    .EMIT move.l d0,d1
.end
"#;

const CALLER_SCOPE_SPLICE: &str = r#".cpu 68000
.org 0
EMIT .macro InstructionList content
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

const ASSIGN_TO_LET: &str = r#".cpu 68000
.org 0
EMIT .macro InstructionList content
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

fn fixtures(dir: &Path) -> Vec<Case> {
    let expected = oracle(dir, EDITOR).expect("desktop EditorPane oracle");
    let missing_toolbar = EDITOR.replacen(TOOLBAR_CALL, "", 1);
    assert_ne!(
        missing_toolbar, EDITOR,
        "EditorPane fixture must invoke Toolbar"
    );
    vec![
        fixture(
            "structured-ui-native-control",
            ".cpu 68000\n.org 0\n.byte $7b\n.end\n",
            Some(vec![0x7b]),
        ),
        fixture("structured-ui-editor", EDITOR, Some(expected)),
        fixture("structured-ui-missing-toolbar", missing_toolbar, None),
        fixture(
            "structured-inline-splice",
            INLINE_SPLICE,
            Some(vec![0x22, 0x00]),
        ),
        fixture(
            "structured-block-caller-scope",
            CALLER_SCOPE_SPLICE,
            Some(vec![7]),
        ),
        fixture("structured-assign-immutable", ASSIGN_TO_LET, None),
    ]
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
#[ignore = "requires configured FS-UAE; structured UI and its missing-toolbar diagnostic"]
fn native_structured_ui_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_MACRO_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let cases = fixtures(&dir.0);
    let diagnostics = [
        None,
        None,
        Some((
            line_containing(&cases[2].files[0].1, MISSING_TOOLBAR),
            MISSING_TOOLBAR,
        )),
        None,
        None,
        Some((
            line_containing(ASSIGN_TO_LET, ".assign saved"),
            IMMUTABLE_ASSIGNMENT,
        )),
    ];
    let packages = crate::native_package_build::test_family_packages(&["motorola68000"]);
    let files = packages
        .iter()
        .map(|(name, bytes)| OpforgeNativeCliGuestFile {
            relative_path: name,
            bytes,
        })
        .collect::<Vec<_>>();
    run_diagnostic_batch_with_packages(&root, &image, &cases, cases.len(), &files, &diagnostics);
}
