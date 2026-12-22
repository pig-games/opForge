//! F5: namespaces and canonical bare labels bind during preparation.
use super::*;

const COPY: &str = include_str!("../../fixtures/binary-source/namespaced-copy.asm");
const CONTROL: &str = include_str!("../../fixtures/binary-source/namespaced-control.asm");
const MIXED: &str = r#".cpu m6502
.org $1000
root = 9
start
.namespace pool
.byte value
value = 3
work .block
.namespace local
value = 7
data .byte value,pool.value,root
.endn
.byte value
.bend
.endnamespace
pool = 12
.namespace pool
other = value+1
.byte other
.endn
anchor .namespace otherSpace
.byte pool,pool.other
.endn
labelSpace .namespace
.byte 1
.endnamespace
.word anchor,labelSpace,start,pool.work.local.data
.end
"#;

fn bytes(source: &str) -> Vec<u8> {
    let (entries, diagnostics) =
        assemble_source_entries_with_runtime_mode(&source.lines().collect::<Vec<_>>(), true)
            .expect("live Rust oracle");
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
    entries.into_iter().map(|(_, byte)| byte).collect()
}

#[test]
fn binary_namespaces_routine_oracles() {
    assert_eq!(
        bytes(COPY),
        [
            0x20, 7, 0x10, 0x20, 0x13, 0x10, 0x60, 0xa2, 0, 0xb5, 0x20, 0x95, 0x30, 0xe8, 0xe0, 4,
            0xd0, 0xf7, 0x60, 0xa2, 0, 0xa9, 0, 0x55, 0x30, 0xe8, 0xe0, 4, 0xd0, 0xf9, 0x29, 15,
            0x60, 9, 0x10, 0x17, 0x10, 15, 0,
        ]
    );
    assert_eq!(
        bytes(CONTROL),
        [
            2, 0x80, 0, 0, 0, 0xff, 0, 0x80, 0, 0, 0x3a, 0, 0x4e, 0x75, 2, 0x80, 0, 0, 0xff, 0,
            0x0a, 0x80, 0, 0, 0x3a, 0, 0x4e, 0x75, 0x10, 0, 0x10, 14, 0, 14, 0, 14, 0, 0xff, 0xff,
            0,
        ]
    );
}

#[test]
fn binary_namespaces_mixed_oracle() {
    assert_eq!(
        bytes(MIXED),
        [3, 7, 3, 9, 3, 4, 12, 4, 1, 6, 0x10, 8, 0x10, 0, 0x10, 1, 0x10]
    );
}

// A dotted opener gives every component a lookup scope with one matching close.
// Include the original single-byte case alongside reopening, forward references,
// nested paths, labelled openers and a namespace that also has a value.
const DOTTED: &[(&str, &str, &[u8])] = &[
    ("m6502", ".namespace outer.inner\n.byte 1\n.endn", &[1]),
    (
        "m6502",
        r#"root = 9
.namespace garden
seed = 3
.endn
.namespace Garden.Plot
.byte Seed,root,leaf
leaf = 7
.endnamespace
.byte root,GARDEN.PLOT.leaf
.namespace garden
.namespace plot
.byte leaf,seed
.endn
.endn
.namespace garden.plot
fruit = 11
.byte LEAF,fruit
.endn
.byte garden.plot.fruit"#,
        &[3, 9, 7, 9, 7, 7, 3, 7, 11, 11],
    ),
    (
        "m68020",
        r#"root = 5
box .block
root = 11
.namespace part
level = 7
.endn
.namespace part.id.tail
val = 42
.byte level,root,box.part.id.tail.val
.endnamespace
.byte root,box.part.id.tail.val
.bend
.byte root,box.part.id.tail.val"#,
        &[7, 11, 42, 11, 42, 5, 42],
    ),
    (
        "m6502",
        r#".namespace garden.plot
leaf = 7
.namespace garden.plot
leaf = 13
.byte leaf
.endn
.byte leaf,garden.plot.garden.plot.leaf
.endn
.byte garden.plot.leaf"#,
        &[13, 7, 13, 7],
    ),
    (
        "m6502",
        r#".byte garden.plot.leaf
.namespace garden.plot
leaf = 7
.byte leaf
.endn
.namespace garden
seed = 9
.namespace plot
.byte seed
.endn
.endn"#,
        &[7, 7, 9],
    ),
    (
        "m68020",
        r#"entrypoint .namespace garden.plot
leaf = 7
.byte leaf
.endn
.word entrypoint
.byte garden.plot.leaf"#,
        &[7, 16, 0, 7],
    ),
    (
        "m6502",
        r#"garden.plot .namespace
leaf = 7
.byte leaf
.endn
.word garden.plot
.byte garden.plot.leaf"#,
        &[7, 0, 16, 7],
    ),
    (
        "m6502",
        r#".namespace box
garden.plot .namespace
leaf = 7
.byte leaf
.endn
.endn
.word garden.plot
.byte box.garden.plot.leaf"#,
        &[7, 0, 16, 7],
    ),
    (
        "m6502",
        r#".namespace garden.plot.tunnel
.byte item
.endn
.namespace garden.plot
item = 15
.endn"#,
        &[15],
    ),
    (
        "m6502",
        r#"garden = 13
garden.plot = 15
.namespace garden.plot
leaf = 11
.byte garden,garden.plot,leaf
.endn
.byte garden.plot.leaf"#,
        &[13, 15, 11, 11],
    ),
    (
        "m6502",
        r#".if 0
.namespace garden.plot
.byte 91
.endn
.endif
.byte 17"#,
        &[17],
    ),
    (
        "m6502",
        r#".if 1
garden.plot .namespace
.byte 12
.endn
.endif
.word garden.plot"#,
        &[12, 0, 16],
    ),
];

fn namespace_source(cpu: &str, body: &str) -> String {
    format!(".cpu {cpu}\n.org $1000\n{body}\n.end\n")
}

#[test]
fn binary_namespaces_dotted_oracles() {
    for &(cpu, body, expected) in DOTTED {
        assert_eq!(bytes(&namespace_source(cpu, body)), expected, "{body}");
    }
}

#[test]
#[ignore = "requires configured FS-UAE; dotted namespace lookup and single-frame close"]
fn binary_namespaces_dotted_fs_uae() {
    for &(cpu, body, _) in DOTTED {
        assert_binary_source(namespace_source(cpu, body), cpu.into());
    }
}

// An instruction spelling at column one can bind a value. The same
// spelling in instruction position still emits the opcode.
const MNEMONIC_LABELS: &[(&str, &[u8])] = &[
    ("nop\n.byte 1", &[1]),
    ("nop\n nop\n.word nop", &[0xea, 0x00, 0x10]),
];

#[test]
fn binary_namespaces_mnemonic_labels_oracles() {
    for &(body, expected) in MNEMONIC_LABELS {
        assert_eq!(bytes(&namespace_source("m6502", body)), expected, "{body}");
    }
}

#[test]
#[ignore = "requires configured FS-UAE; bare and indented mnemonic positions"]
fn binary_namespaces_mnemonic_labels_fs_uae() {
    for &(body, _) in MNEMONIC_LABELS {
        assert_binary_source(namespace_source("m6502", body), "m6502".into());
    }
}

const REJECTIONS: &[(&str, &str)] = &[
    ("separated_colon", " label : .byte 1"),
    ("indented_unknown", " label"),
    ("reserved_label", "nop\nnop\n.byte 1"),
    ("missing", ".namespace"),
    ("operand", ".namespace 4"),
    ("extra", ".namespace one,two"),
    ("block_close", ".namespace space\n.endblock"),
    ("namespace_close", "space .block\n.endn"),
    ("underflow", ".endnamespace"),
    ("unclosed", ".namespace space\n.byte 1"),
    (
        "duplicate",
        ".namespace space\nvalue = 1\n.endn\n.namespace space\nvalue = 2\n.endn",
    ),
    (
        "no_label",
        ".namespace space\n.byte 1\n.endn\n.word space",
    ),
    ("close_operands", ".namespace space\n.endn 1"),
    ("empty_component", ".namespace garden..plot\n.byte 1\n.endn"),
    ("trailing_dot", ".namespace garden.\n.byte 1\n.endn"),
    ("leading_dot", ".namespace .garden\n.byte 1\n.endn"),
    ("dotted_underflow", ".namespace garden.plot\n.endn\n.endn"),
    ("dotted_block_close", ".namespace garden.plot\n.bend"),
    ("dotted_unclosed", ".namespace garden.plot\n.byte 1"),
    ("dotted_no_label", ".namespace garden.plot\n.endn\n.word garden.plot"),
    (
        "dotted_duplicate",
        ".namespace garden.plot\nleaf = 7\n.endn\n.namespace garden\n.namespace plot\nleaf = 8\n.endn\n.endn",
    ),
];

#[test]
fn binary_namespaces_rejection_oracles() {
    for (name, body) in REJECTIONS {
        let source = namespace_source("m6502", body);
        let result =
            assemble_source_entries_with_runtime_mode(&source.lines().collect::<Vec<_>>(), true);
        let accepted = matches!(result, Ok((_, ref diagnostics)) if diagnostics.is_empty());
        assert!(!accepted, "{name}");
    }
}
#[test]
#[ignore = "requires configured FS-UAE; namespaced copy/fold"]
fn binary_namespaces_copy_fs_uae() {
    assert_binary_source(COPY.into(), "m6502".into());
}
#[test]
#[ignore = "requires configured FS-UAE; namespaced control word"]
fn binary_namespaces_control_fs_uae() {
    assert_binary_source(CONTROL.into(), "m68000".into());
}
#[test]
#[ignore = "requires configured FS-UAE; reopening and mixed naming"]
fn binary_namespaces_mixed_fs_uae() {
    assert_binary_source(MIXED.into(), "m6502".into());
}
#[test]
#[ignore = "requires OPFORGE_NAMESPACE_REJECTION and configured FS-UAE"]
fn binary_namespaces_rejection_fs_uae() {
    let key = std::env::var("OPFORGE_NAMESPACE_REJECTION").unwrap();
    let (_, body) = REJECTIONS.iter().find(|(name, _)| *name == key).unwrap();
    assert_native_rejection(&namespace_source("m6502", body), "m6502");
}
