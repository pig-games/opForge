// SPDX-License-Identifier: GPL-3.0-or-later
#![cfg(not(feature = "vm-runtime-opasm-unbundled"))]

use libopforge::asm::{encode_68080_instruction, FragmentRequirement};

#[test]
fn fixed_fragments_have_no_padding_or_state_between_calls() {
    for (text, expected) in [
        ("nop", &[0x4e, 0x71][..]),
        ("add.l d1,d0", &[0xd0, 0x81]),
        ("move.l d0,(a0)", &[0x20, 0x80]),
        (" addq.l #3,d0 ", &[0x56, 0x80]),
        ("PADD.B D0,D1,D2", &[0xfe, 0x00, 0x12, 0x10]),
        ("moveq #-1,d0", &[0x70, 0xff]),
    ] {
        assert_eq!(encode_68080_instruction(text).unwrap(), expected);
        assert!(encode_68080_instruction("addq.l #9,d0").is_err());
    }
}

#[test]
fn fragment_rejects_references_layout_and_non_instructions() {
    for text in [
        "bra _external",
        "move.l #foo,d0",
        "move.l _a,d0",
        "move.l #foo-foo,d0",
    ] {
        let err = encode_68080_instruction(text).unwrap_err();
        assert_eq!(
            err.requirement,
            FragmentRequirement::UnresolvedSymbol,
            "{text}"
        );
        assert_eq!(err.diagnostic.line, 1);
        assert_eq!(err.diagnostic.source.as_deref(), Some(text));
    }
    for text in ["bra 4", "move.l #$,d0", "move.l (pc),d0"] {
        assert_eq!(
            encode_68080_instruction(text).unwrap_err().requirement,
            FragmentRequirement::Layout,
            "{text}"
        );
    }
    for text in [
        "",
        "nop.b",
        "move.l #0,d0",
        "add.l #1,d0",
        "sub.l #1,d0",
        "badop",
        "nop\0",
        "nop\r",
        "nop\nnop",
        "nop; nop",
        "a: nop",
        ".org 4",
        ".byte 1",
        ".include \"x\"",
        "move.l 1234,d0",
        "nop junk",
        "moveq #256,d0",
        "add.l d1,d0,",
        "add.l d1,d0 nop",
        "move.l (a0)+,d1",
        &"x".repeat(257),
    ] {
        assert!(encode_68080_instruction(text).is_err(), "{text}");
    }
}

#[test]
fn external_long_immediate_is_an_explicit_host_fixup() {
    use libopforge::asm::{encode_68080_fragment, FragmentFixup};
    for (name, register, opcode) in [("_External", "d0", 0x20), ("MixedCase_2", "D7", 0x2e)] {
        let source = format!("MOVE.L #{name},{register}");
        let fragment = encode_68080_fragment(&source).unwrap();
        assert_eq!(fragment.bytes, [opcode, 0x3c, 0, 0, 0, 0]);
        assert_eq!(
            fragment.fixup,
            Some(FragmentFixup::Absolute32Be {
                offset: 2,
                symbol: name.into(),
                addend: 0,
            })
        );
        assert_eq!(
            encode_68080_instruction(&source).unwrap_err().requirement,
            FragmentRequirement::UnresolvedSymbol
        );
        let fixed = encode_68080_fragment("nop").unwrap();
        assert_eq!(fixed.bytes, [0x4e, 0x71]);
        assert_eq!(fixed.fixup, None);
    }
    for source in [
        "move.l #foo+4,d0",
        "move.l #foo-bar,d0",
        "move.l #foo.w,d0",
        "move.l #foo,a0",
        "move.w #foo,d0",
        "move.l #d1,d0",
        "move.l foo,d0",
        "move.l #0,d0",
        "move.l #foo,(a0)",
        "bra foo",
        "move.l #$,d0",
        "add.l #foo,d0",
    ] {
        assert!(encode_68080_fragment(source).is_err(), "{source}");
    }
}
