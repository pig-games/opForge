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

const EMPTY_INLINE_SPLICE: &str = r#".cpu 68000
.org 0
EMIT .macro InstructionList content
    .byte 1
    .splice .content
    .byte 2
.endmacro
    .EMIT
.end
"#;

const EMPTY_BLOCK_SPLICE: &str = r#".cpu 68000
.org 0
EMIT .macro InstructionList content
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
EMIT .macro InstructionList content
    .splice .content
.endmacro
    .EMIT content=.block
        move.l d0,d1
    .bend
.end
"#;

const REPEATED_SPLICE: &str = r#".cpu 68000
.org 0
EMIT .macro InstructionList content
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
EMIT .macro InstructionList content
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
FORWARD .macro InstructionList content
VALUE .const 99
    .EMIT .content
.endmacro
EMIT .macro InstructionList content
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
OUTER .macro InstructionList content
VALUE .const 99
    .splice .content
.endmacro
CHILD .macro first, second, InstructionList content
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
IGNORE .macro InstructionList content
    .byte 9
.endmacro
    .IGNORE content=.block
        .FAIL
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

fn capture_fixtures() -> Vec<Case> {
    vec![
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
            Some(vec![0x22, 0x00]),
        ),
        fixture(
            "structured-block-instruction-splice",
            BLOCK_INSTRUCTION_SPLICE,
            Some(vec![0x22, 0x00]),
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
        fixture("structured-assign-immutable", ASSIGN_TO_LET, None),
    ];
    cases.extend(capture_fixtures());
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
                "structured-ui-missing-toolbar" => {
                    Some((line_containing(source, MISSING_TOOLBAR), MISSING_TOOLBAR))
                }
                "structured-assign-immutable" => Some((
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
    run_diagnostic_batch_with_packages(&root, &image, cases, cases.len(), &files, &diagnostics);
}

#[test]
#[ignore = "requires configured FS-UAE; grouped capture, repeated and caller-scope splicing"]
fn native_capture_splice_fs_uae() {
    run_native_cases(&capture_fixtures());
}

#[test]
#[ignore = "requires configured FS-UAE; structured UI and exact rejection diagnostics"]
fn native_structured_ui_fs_uae() {
    let dir = scratch();
    run_native_cases(&fixtures(&dir.0));
}
