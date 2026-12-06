//! Native quoted and typed string-data parity authority.

use super::*;

const WORD_STRING_BODY: &str = ".word $4142\n.word 'AB'\n.word \"AB\"\n.word 'A'*256 | 'B'\nletterPair .const 'AB'\nletter .const 'A'\n.word letterPair\n.long letterPair\n.word letter\n.byte letterPair\n.word 'ABC'\n";

fn rust_word_string_bytes(cpu: &str, body: &str) -> Vec<u8> {
    let dir = super::native_iterable_loops::scratch();
    let source = format!(".module main\n.cpu {cpu}\n.org 0\n{body}.endmodule\n");
    super::native_iterable_loops::oracle(&dir.0, &source)
        .expect("assemble Rust word-string authority")
}

#[test]
fn native_word_string_data_rust_oracle() {
    // Proof level A: direct quoted operands emit source-order bytes, while
    // typed string symbols scalar-coerce before package-endian unit packing.
    // This does not prove native routing or execution.
    assert_eq!(
        rust_word_string_bytes("6502", WORD_STRING_BODY),
        vec![
            0x42, 0x41, 0x41, 0x42, 0x41, 0x42, 0x42, 0x41, 0x42, 0x41, 0x42, 0x41, 0, 0, 0x41, 0,
            0x42, 0x41, 0x42, 0x43
        ]
    );
    assert_eq!(
        rust_word_string_bytes("68020", WORD_STRING_BODY),
        vec![
            0x41, 0x42, 0x41, 0x42, 0x41, 0x42, 0x41, 0x42, 0x41, 0x42, 0, 0, 0x41, 0x42, 0, 0x41,
            0x42, 0x41, 0x42, 0x43
        ]
    );
}

#[test]
fn native_word_string_data_rejects_non_scalar_typed_strings() {
    use super::native_iterable_loops::{oracle, scratch};

    let dir = scratch();
    for literal in ["''", "'ABC'"] {
        for directive in ["byte", "word", "long"] {
            let source = format!(
                ".module main\n.cpu 6502\ntext .const {literal}\n.{directive} text\n.endmodule\n"
            );
            assert!(
                oracle(&dir.0, &source).is_err(),
                ".{directive} typed {literal} must fail scalar projection"
            );
        }
    }
}

#[test]
#[ignore = "requires configured FS-UAE; direct and typed string-data emission"]
fn native_word_string_data_fs_uae() {
    use super::native_iterable_loops::{build_image, oracle, scratch};
    use super::native_source_cases::{self, Case};
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_WORD_STRING_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let mut cases = Vec::new();
    for cpu in ["6502", "68020"] {
        let source = format!(".module main\n.cpu {cpu}\n.org 0\n{WORD_STRING_BODY}.endmodule\n");
        let expected = rust_word_string_bytes(cpu, WORD_STRING_BODY);
        assert_eq!(oracle(&dir.0, &source).unwrap(), expected);
        cases.push(Case {
            name: format!("word-string-emission-{cpu}"),
            cpu: cpu.into(),
            files: vec![("entry.asm", source)],
            expected: Some(expected),
        });
        for (name, literal) in [("empty", "''"), ("long", "'ABC'")] {
            for directive in ["byte", "word", "long"] {
                let source = format!(".module main\n.cpu {cpu}\n.org 0\ntext .const {literal}\n.{directive} text\n.endmodule\n");
                assert!(oracle(&dir.0, &source).is_err());
                cases.push(Case {
                    name: format!("word-string-{name}-{directive}-{cpu}"),
                    cpu: cpu.into(),
                    files: vec![("entry.asm", source)],
                    expected: None,
                });
            }
        }
    }
    native_source_cases::run_source_language_batch(&root, &image, &cases, 8);
}
