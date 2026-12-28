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
    for (expr, name, register, opcode, addend) in [
        ("_External", "_External", "d0", 0x20, 0),
        ("MixedCase_2", "MixedCase_2", "D7", 0x2e, 0),
        ("4+_External", "_External", "d0", 0x20, 4),
        ("MixedCase_2 + $10", "MixedCase_2", "D7", 0x2e, 16),
        ("_External-4", "_External", "d0", 0x20, 0xffff_fffc),
        ("-4+_External", "_External", "d0", 0x20, 0xffff_fffc),
        ("foo+0", "foo", "d0", 0x20, 0),
        ("foo+2147483647", "foo", "d0", 0x20, 0x7fff_ffff),
        ("foo-2147483648", "foo", "d0", 0x20, 0x8000_0000),
        ("-2147483648+foo", "foo", "d0", 0x20, 0x8000_0000),
    ] {
        let source = format!("MOVE.L #{expr},{register}");
        let fragment = encode_68080_fragment(&source).unwrap_or_else(|e| panic!("{source}: {e:?}"));
        assert_eq!(fragment.bytes, [opcode, 0x3c, 0, 0, 0, 0]);
        assert_eq!(
            fragment.fixup,
            Some(FragmentFixup::Absolute32Be {
                offset: 2,
                symbol: name.into(),
                addend,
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
}

#[test]
fn symbolic_memory_and_address_registers_have_one_absolute_long_field() {
    use libopforge::asm::{encode_68080_fragment, FragmentFixup};
    for (source, opcode, addend) in [
        ("move.l _Table,d0", [0x20, 0x39], 0),
        ("move.l 4+_Table,d7", [0x2e, 0x39], 4),
        ("move.l d1,_Table-4", [0x23, 0xc1], 0xffff_fffc),
        ("move.l d7,4+_Table", [0x23, 0xc7], 4),
        ("movea.l #_Table,a1", [0x22, 0x7c], 0),
        ("move.l #_Table+4,a2", [0x24, 0x7c], 4),
        ("movea.l _Table,a3", [0x26, 0x79], 0),
        ("move.l _Table,a4", [0x28, 0x79], 0),
        ("lea _Table,a5", [0x4b, 0xf9], 0),
        ("lea.l _Table,a6", [0x4d, 0xf9], 0),
        ("lea 4+_Table,a0", [0x41, 0xf9], 4),
    ] {
        let fragment = encode_68080_fragment(source).unwrap_or_else(|e| panic!("{source}: {e:?}"));
        assert_eq!(
            fragment.bytes,
            [opcode[0], opcode[1], 0, 0, 0, 0],
            "{source}"
        );
        assert_eq!(
            fragment.fixup,
            Some(FragmentFixup::Absolute32Be {
                offset: 2,
                symbol: "_Table".into(),
                addend,
            }),
            "{source}"
        );
        assert_eq!(
            encode_68080_instruction(source).unwrap_err().requirement,
            FragmentRequirement::UnresolvedSymbol,
            "{source}"
        );
    }
}

#[test]
fn pc_relative_templates_require_an_opt_in_host_and_preserve_signed_addends() {
    use libopforge::asm::{encode_68080_fragment, encode_68080_relaxable_fragment, FragmentFixup};
    for (source, opcode, addend) in [
        ("lea _Table(pc),a0", [0x41, 0xfa], 0),
        ("move.l _Table+4(pc),d7", [0x2e, 0x3a], 4),
        ("movea.l _Table-4(PC),a1", [0x22, 0x7a], -4),
        ("move.l 4+_Table(pc),a2", [0x24, 0x7a], 4),
        ("lea.l -4+_Table(pc),a3", [0x47, 0xfa], -4),
        ("lea _Table+2147483647(pc),a0", [0x41, 0xfa], i32::MAX),
        ("lea _Table-2147483648(pc),a0", [0x41, 0xfa], i32::MIN),
    ] {
        assert!(encode_68080_instruction(source).is_err());
        assert!(encode_68080_fragment(source).is_err());
        let fragment =
            encode_68080_relaxable_fragment(source).unwrap_or_else(|e| panic!("{source}: {e:?}"));
        assert_eq!(fragment.bytes, [opcode[0], opcode[1], 0, 0]);
        assert_eq!(
            fragment.fixup,
            Some(FragmentFixup::PcRelative16Be {
                offset: 2,
                symbol: "_Table".into(),
                addend,
            })
        );
    }
    for source in [
        "lea 4(pc),a0",
        "lea _x.w(pc),a0",
        "lea _x(pc,d0),a0",
        "move.l d0,_x(pc)",
        "move.l #_x(pc),d0",
        "lea _x(a0),a0",
        "move.w _x(pc),d0",
        "bra _x",
        "lea _x+_y(pc),a0",
        "lea _x+2147483648(pc),a0",
        "lea _x-2147483649(pc),a0",
        "lea _x(pc),d0",
        "lea d0(pc),a0",
        "move.l (pc),d0",
    ] {
        assert!(encode_68080_relaxable_fragment(source).is_err(), "{source}");
    }
    for source in ["nop", "move.l #_Table,d1"] {
        assert_eq!(
            encode_68080_relaxable_fragment(source).unwrap(),
            encode_68080_fragment(source).unwrap()
        );
    }
}

#[test]
fn symbolic_fragments_reject_unrepresentable_offsets_and_other_expressions() {
    use libopforge::asm::encode_68080_fragment;
    for source in [
        "move.l #foo+2147483648,d0",
        "move.l #foo-2147483649,d0",
        "move.l #4294967296+foo,d0",
        "move.l #-2147483649+foo,d0",
    ] {
        let err = encode_68080_fragment(source).unwrap_err();
        assert_eq!(err.requirement, FragmentRequirement::None, "{source}");
        let first_digit = source.find(|c: char| c.is_ascii_digit()).unwrap();
        assert_eq!(err.diagnostic.column, Some(first_digit + 1), "{source}");
    }
    for source in [
        "move.l #foo+bar,d0",
        "move.l #4-foo,d0",
        "move.l #foo+1+2,d0",
        "move.l #foo+,d0",
        "move.l #-foo+1,d0",
        "move.l #foo+4-4,d0",
        "move.l #foo+$,d0",
        "move.l #foo+4,pc",
        "move.l #d1+4,d0",
        "move.l #foo-bar,d0",
        "move.l #foo.w,d0",
        "move.l #foo,foo",
        "move.w #foo,d0",
        "move.l #d1,d0",
        "move.w foo,d0",
        "move.l foo,bar",
        "move.l foo,(a0)",
        "move.l d0,#foo",
        "move.l d0,foo+bar",
        "move.l d0,4-foo",
        "move.l 1234,d0",
        "movea.l foo,d0",
        "movea.w foo,a0",
        "lea #foo,a0",
        "lea foo,d0",
        "lea foo(pc),a0",
        "lea 42,a0",
        "move.l #0,d0",
        "move.l #foo,(a0)",
        "bra foo",
        "move.l #$,d0",
        "add.l #foo,d0",
    ] {
        assert!(encode_68080_fragment(source).is_err(), "{source}");
    }
}
