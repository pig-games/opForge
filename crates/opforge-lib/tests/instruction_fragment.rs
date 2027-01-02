// SPDX-License-Identifier: GPL-3.0-or-later
#![cfg(not(feature = "vm-runtime-opasm-unbundled"))]

use libopforge::asm::{
    encode_fragment, FragmentError, FragmentFixup, FragmentMode, FragmentRequirement,
    InstructionFragment,
};

fn encode_68080_instruction(source: &str) -> Result<Vec<u8>, FragmentError> {
    encode_fragment("68080", FragmentMode::Fixed, source).map(|f| f.bytes)
}
fn encode_68080_fragment(source: &str) -> Result<InstructionFragment, FragmentError> {
    encode_fragment("68080", FragmentMode::Absolute, source)
}
fn encode_68080_relaxable_fragment(source: &str) -> Result<InstructionFragment, FragmentError> {
    encode_fragment("68080", FragmentMode::Relaxable, source)
}

#[test]
fn fixed_fragments_have_no_padding_or_state_between_calls() {
    for (text, expected) in [
        ("nop", &[0x4e, 0x71][..]),
        ("add.l d1,d0", &[0xd0, 0x81]),
        ("move.l d0,(a0)", &[0x20, 0x80]),
        (" addq.l #3,d0 ", &[0x56, 0x80]),
        ("VADD.B V0,V1,V2", &[0xfe, 0x00, 0x12, 0x10]),
        ("moveq #-1,d0", &[0x70, 0xff]),
    ] {
        assert_eq!(encode_68080_instruction(text).unwrap(), expected);
        assert!(encode_68080_instruction("addq.l #9,d0").is_err());
    }
}

#[test]
fn fixed_effective_addresses_are_complete_in_all_fragment_modes() {
    // Include instructions outside the baseline mnemonic table, two extension
    // words, and a zero displacement (which still occupies one word).
    for (source, expected) in [
        ("rts", &[0x4e, 0x75][..]),
        ("swap d5", &[0x48, 0x45]),
        ("move.l d0,a0", &[0x20, 0x40]),
        ("movea.l d0,a0", &[0x20, 0x40]),
        ("move.w d0,sp", &[0x3e, 0x40]),
        ("movea d0,a0", &[0x30, 0x40]),
        ("move.l (a1),a0", &[0x20, 0x51]),
        ("move.l (a0,d0.l*4),a2", &[0x24, 0x70, 0x0c, 0]),
        ("lea.l -12(sp),a3", &[0x47, 0xef, 0xff, 0xf4]),
        ("add.l d0,a0", &[0xd1, 0xc0]),
        ("add.l 4(a1,d3.l),a0", &[0xd1, 0xf1, 0x38, 4]),
        ("sub.l d1,a0", &[0x91, 0xc1]),
        ("cmp.w (a1),sp", &[0xbe, 0xd1]),
        ("movem.l d2-d4/a2-a3,-(sp)", &[0x48, 0xe7, 0x38, 0x30]),
        ("movem.l (sp)+,d2-d4/a2-a3", &[0x4c, 0xdf, 0x0c, 0x1c]),
        ("movem d2-d4/a2-a3,-(sp)", &[0x48, 0xa7, 0x38, 0x30]),
        ("movem.w (a1)+,d1/d3/a6", &[0x4c, 0x99, 0x40, 0x0a]),
        ("movem.l d0-d3,(a0)", &[0x48, 0xd0, 0, 15]),
        (
            "movem.l d2-d4/a2-a3,(a0,d1.l*4)",
            &[0x48, 0xf0, 0x0c, 0x1c, 0x1c, 0],
        ),
        (
            "movem.l d2-d4/a2-a3,([4,sp],8)",
            &[0x48, 0xf7, 0x0c, 0x1c, 1, 0x62, 0, 4, 0, 8],
        ),
        ("mulu.l d0,d1:d2", &[0x4c, 0, 0x24, 1]),
        ("muls.l (a0),d3:d2", &[0x4c, 0x10, 0x2c, 3]),
        ("divu.l d1,d2", &[0x4c, 0x41, 0x20, 2]),
        ("divs.l d1,d2", &[0x4c, 0x41, 0x28, 2]),
        ("divu.l #5,d2", &[0x4c, 0x7c, 0x20, 2, 0, 0, 0, 5]),
        ("divu.l 6(a3,d2.l*4),d3", &[0x4c, 0x73, 0x30, 3, 0x2c, 6]),
        ("divs.l 0(a4,d1.w),d4", &[0x4c, 0x74, 0x48, 4, 0x10, 0]),
        ("divul.l d1,d0:d2", &[0x4c, 0x41, 0x20, 0]),
        ("divs.l #5,d4:d3", &[0x4c, 0x7c, 0x3c, 4, 0, 0, 0, 5]),
        ("divul.l #4,d0:d1", &[0x4c, 0x7c, 0x10, 0, 0, 0, 0, 4]),
        ("divu.l 6(a3,d2.l*4),d6:d3", &[0x4c, 0x73, 0x34, 6, 0x2c, 6]),
        (
            "cas2.l d1:d2,d3:d4,(a0):(a1)",
            &[0x0e, 0xfc, 0x80, 0xc1, 0x91, 2],
        ),
        // Current 68080 package words also checked by the standalone tests.
        ("cmp.l a15,d24", &[0x71, 0x0f, 0xc1, 0x87]),
        ("cmp.l b7,e16", &[0x71, 0x0f, 0xc1, 0x87]),
        ("lea.l 16(a4,d2.l*4),a15", &[0x4f, 0x74, 0x2c, 0x10]),
        ("movex.l a8,d25", &[0x0e, 0x88, 0x11, 0xd0]),
        ("movz.w d27,4(a12)", &[0x0e, 0x6c, 0x39, 0xd6, 0, 4]),
        ("move2.w (a8)+,.pair(d10,d25)", &[0x0e, 0x58, 0x25, 0x71]),
        ("move2.l .pair(d18,a12),(a9)+", &[0x0e, 0x99, 0x2d, 0x9c]),
        ("divsl.l (a8),d5:d6", &[0x4c, 0x50, 0x69, 5]),
        ("maac.l 6(a8),d17,acc0", &[0x4c, 0x28, 0x11, 0xa0, 0, 6]),
        (
            "maac.l #0x12345678,d2,acc0",
            &[0x4c, 0x3c, 0x20, 0x20, 0x12, 0x34, 0x56, 0x78],
        ),
        ("movec d1,acc1", &[0x4e, 0x7b, 0x18, 0x1d]),
        ("add.l d8,d9", &[0x71, 5, 0xd2, 0x80]),
        ("add.l e0,d9", &[0x71, 5, 0xd2, 0x80]),
        ("move.l #1,d8", &[0x71, 5, 0x70, 1]),
        ("mulu.l d17,d31:d19", &[0x4c, 1, 0x36, 0x9f]),
        ("add.l #1,d8,d9", &[0x73, 1, 6, 0x80, 0, 0, 0, 1]),
        ("extb.l d2", &[0x49, 0xc2]),
        ("exg d2,a3", &[0xc5, 0x8b]),
        ("eor.l d2,d0", &[0xb5, 0x80]),
        ("not.l (a0)", &[0x46, 0x90]),
        ("cmp.l (a0),d7", &[0xbe, 0x90]),
        ("lea (a0),a1", &[0x43, 0xd0]),
        ("move.l (a0)+,d1", &[0x22, 0x18]),
        ("move.l (a1)+,-(sp)", &[0x2f, 0x19]),
        ("movea.l (a1)+,a0", &[0x20, 0x59]),
        ("cmpm.l (a0)+,(a1)+", &[0xb3, 0x88]),
        ("addx.l -(a1),-(a2)", &[0xd5, 0x89]),
        ("move16 (a0)+,(a1)+", &[0xf6, 0x20, 0x90, 0x00]),
        ("move.l $10(a0),d1", &[0x22, 0x28, 0x00, 0x10]),
        ("move.l 0(a4),d5", &[0x2a, 0x2c, 0x00, 0x00]),
        (
            "move.l 32767(a0),-32768(a7)",
            &[0x2f, 0x68, 0x7f, 0xff, 0x80, 0x00],
        ),
        ("LEA -12(SP),A3", &[0x47, 0xef, 0xff, 0xf4]),
        ("addq.l #1,+4(a3)", &[0x52, 0xab, 0x00, 0x04]),
        ("subq.l #2,-(a6)", &[0x55, 0xa6]),
        // Literal sources follow Apollo GAS width selection. Explicit
        // ADDI and SUBI retain the extension even for quick values.
        ("move.l #12345,d0", &[0x20, 0x3c, 0, 0, 0x30, 0x39]),
        ("move.l #0,d0", &[0x70, 0]),
        ("move.l #-0x80,d0", &[0x70, 0x80]),
        ("move.l #0XFFFFFFFF,d1", &[0x72, 0xff]),
        ("move.l #127,d1", &[0x72, 0x7f]),
        ("move.l #128,d0", &[0x20, 0x3c, 0, 0, 0, 0x80]),
        ("move.l #-129,d0", &[0x20, 0x3c, 0xff, 0xff, 0xff, 0x7f]),
        ("move.l #1,a0", &[0x20, 0x7c, 0, 0, 0, 1]),
        ("move.l #0,(a0)+", &[0x20, 0xfc, 0, 0, 0, 0]),
        ("move.b #-1,d1", &[0x12, 0x3c, 0, 0xff]),
        ("move.w #65535,d0", &[0x30, 0x3c, 0xff, 0xff]),
        ("add.l #2,d0", &[0x54, 0x80]),
        ("add.l #8,a0", &[0x50, 0x88]),
        ("add.l #9,d0", &[0x06, 0x80, 0, 0, 0, 9]),
        ("addi.l #2,d0", &[0x06, 0x80, 0, 0, 0, 2]),
        ("sub.l #1,d0", &[0x53, 0x80]),
        ("subi.w #1,d0", &[0x04, 0x40, 0, 1]),
        ("cmp #2,d0", &[0x0c, 0x40, 0, 2]),
        ("and.l #255,d0", &[0x02, 0x80, 0, 0, 0, 0xff]),
        ("and.l #$ff,d0", &[0x02, 0x80, 0, 0, 0, 0xff]),
        ("or.b #-1,(a0)", &[0, 0x10, 0, 0xff]),
        ("eor.l #0x80000000,d0", &[0x0a, 0x80, 0x80, 0, 0, 0]),
        ("lsl.l #2,d0", &[0xe5, 0x88]),
        ("lsr.b #8,d0", &[0xe0, 0x08]),
        ("btst #7,d0", &[8, 0, 0, 7]),
        ("bset #31,d1", &[8, 0xc1, 0, 31]),
        (
            "and.l #0xFF,8(a0,d0.l*4)",
            &[2, 0xb0, 0, 0, 0, 0xff, 0x0c, 8],
        ),
        (
            "move.l #1,([4,sp])",
            &[0x2f, 0xbc, 0, 0, 0, 1, 1, 0x61, 0, 4],
        ),
        ("vsub.b v0,v1,v2", &[0xfe, 0x00, 0x12, 0x12]),
        ("storemask v1,d0,(a0)+", &[0xfe, 0x18, 0x10, 0x04]),
        ("VAND (a2)+,V17,V31", &[0xfe, 0xda, 0x1f, 0x08]),
        ("VMOVE16 V2,(A1)+", &[0x0e, 0xc2, 0x54, 0x19]),
        // GCC can move a pointer into an address register before indexing it.
        ("move.l (a0,d0.l*4),d1", &[0x22, 0x30, 0x0c, 0]),
        ("move.l 8(a0,d0.l*4),d1", &[0x22, 0x30, 0x0c, 8]),
        ("move.w (a1,d2.w*2),d3", &[0x36, 0x31, 0x22, 0]),
        ("move.b (-128,sp,a3.w*8),d2", &[0x14, 0x37, 0xb6, 0x80]),
        ("move.l d1,(127,a2,d7.l)", &[0x25, 0x81, 0x78, 0x7f]),
        (
            "move.l (-129,a0,d1.l*4),d1",
            &[0x22, 0x30, 0x1d, 0x20, 0xff, 0x7f],
        ),
        (
            "move.l 128(a0,d1.l*4),d1",
            &[0x22, 0x30, 0x1d, 0x20, 0, 0x80],
        ),
        (
            "move.l (32768,a0,d1.l*4),d1",
            &[0x22, 0x30, 0x1d, 0x30, 0, 0, 0x80, 0],
        ),
        (
            "move.l (a0,d0.l*4),(a1,d0.l*4)",
            &[0x23, 0xb0, 0x0c, 0, 0x0c, 0],
        ),
        ("add.l (a0,d1.l*4),d0", &[0xd0, 0xb0, 0x1c, 0]),
        (
            "move.l (a0,d0.l*4),([4,sp],4)",
            &[0x2f, 0xb0, 0x0c, 0, 1, 0x62, 0, 4, 0, 4],
        ),
        // Apollo GCC "m", "=m" and "+m". The address in memory must be
        // dereferenced even when both displacement fields are null.
        ("move.b ([a0]),d3", &[0x16, 0x30, 0x01, 0x51]),
        ("move.w ([0,a1],0),d7", &[0x3e, 0x31, 0x01, 0x51]),
        ("add.l ([8,sp]),d0", &[0xd0, 0xb7, 0x01, 0x61, 0, 8]),
        (
            "move.l ([4,sp],4),d0",
            &[0x20, 0x37, 0x01, 0x62, 0, 4, 0, 4],
        ),
        (
            "move.l d0,([4,sp],8)",
            &[0x2f, 0x80, 0x01, 0x62, 0, 4, 0, 8],
        ),
        (
            "move.l ([8,a5],4),a2",
            &[0x24, 0x75, 0x01, 0x62, 0, 8, 0, 4],
        ),
        (
            "not.l ([4,sp],-4)",
            &[0x46, 0xb7, 0x01, 0x62, 0, 4, 0xff, 0xfc],
        ),
        (
            "addq.l #1,([4,sp],-4)",
            &[0x52, 0xb7, 0x01, 0x62, 0, 4, 0xff, 0xfc],
        ),
        ("move.l ([4,sp],d0.l*4),d0", &[0x20, 0x37, 0x0d, 0x25, 0, 4]),
        ("move.l ([a0,d0.l*4]),d0", &[0x20, 0x30, 0x0d, 0x11]),
        ("move.l ([sp,d0.l*4],8),d0", &[0x20, 0x37, 0x0d, 0x12, 0, 8]),
        (
            "move.l ([-8,a5,d0.l*4],8),d0",
            &[0x20, 0x35, 0x0d, 0x22, 0xff, 0xf8, 0, 8],
        ),
        (
            "move.l d1,([4,sp,a2.w*8],-8)",
            &[0x2f, 0x81, 0xa7, 0x22, 0, 4, 0xff, 0xf8],
        ),
        (
            "move.l ([sp,d0.l*4],8),([4,a3],d1.l*2,-8)",
            &[0x27, 0xb7, 0x0d, 0x12, 0, 8, 0x1b, 0x26, 0, 4, 0xff, 0xf8],
        ),
        ("move.l ([a0],d3.l),d1", &[0x22, 0x30, 0x39, 0x15]),
        (
            "MOVE.L ([-4,A6],A3.W*2,-8),D2",
            &[0x24, 0x36, 0xb3, 0x26, 0xff, 0xfc, 0xff, 0xf8],
        ),
        (
            "move.l ( [4,sp] ),([8,sp])",
            &[0x2f, 0xb7, 0x01, 0x61, 0, 4, 0x01, 0x61, 0, 8],
        ),
        (
            "move.l ([8,sp],d0.l*4),([4,sp],8)",
            &[0x2f, 0xb7, 0x0d, 0x25, 0, 8, 0x01, 0x62, 0, 4, 0, 8],
        ),
        (
            "move.l ([-32768,a2],32767),d1",
            &[0x22, 0x32, 0x01, 0x62, 0x80, 0, 0x7f, 0xff],
        ),
        (
            "move.l d2,([32768,a3],-32769)",
            &[
                0x27, 0x82, 0x01, 0x73, 0, 0, 0x80, 0, 0xff, 0xff, 0x7f, 0xff,
            ],
        ),
        (
            "move.l ([-2147483648,a4],2147483647),d4",
            &[
                0x28, 0x34, 0x01, 0x73, 0x80, 0, 0, 0, 0x7f, 0xff, 0xff, 0xff,
            ],
        ),
        (
            "move.l ([-2147483648,sp,d1.w*8],2147483647),([2147483647,a1],sp.l*2,-2147483648)",
            &[
                0x23, 0xb7, 0x17, 0x33, 0x80, 0, 0, 0, 0x7f, 0xff, 0xff, 0xff, 0xfb, 0x37, 0x7f,
                0xff, 0xff, 0xff, 0x80, 0, 0, 0,
            ],
        ),
    ] {
        assert_eq!(
            encode_68080_instruction(source).unwrap(),
            expected,
            "{source}"
        );
        for encode in [encode_68080_fragment, encode_68080_relaxable_fragment] {
            let fragment = encode(source).unwrap_or_else(|e| panic!("{source}: {e:?}"));
            assert_eq!(fragment.bytes, expected, "{source}");
            assert_eq!(fragment.fixup, None, "{source}");
        }
    }
}

#[test]
fn fixed_address_admission_cannot_hide_a_reference_or_bypass_package_checks() {
    use FragmentRequirement::{Layout, None, UnresolvedSymbol};
    for (source, requirement) in [
        ("move.l _x(a0),d1", UnresolvedSymbol),
        ("move.l d1,4+_x(sp)", UnresolvedSymbol),
        ("lea _x-_x(a0),a1", UnresolvedSymbol),
        ("addq.l #_x,(a1)+", UnresolvedSymbol),
        ("move.l ($,a0),d1", Layout),
        ("move.l (pc)+,d0", Layout),
        ("move.l d1,-(pc)", Layout),
        ("lea 0(pc),a0", Layout),
        ("jmp 4(pc)", Layout),
        ("bsr.l (a0)", Layout),
        ("bne.s d0", Layout),
        ("dbra.l d0,d1", Layout),
        ("fbne.w d0", Layout),
        ("fdbne d0,d1", Layout),
        ("move.l 32768(a0),d1", None),
        ("move.l d1,-32769(sp)", None),
        ("move.l $ffffffff(a0),d1", None),
        ("move.l 4+2(a0),d1", None),
        ("move.l (d1,a0),d0", None),
        ("move.l 4(a0,d0),d1", None),
        ("move.l (a0,d0),d1", None),
        ("move.l a0(d1.l*4),d0", None),
        ("move.l (a0,d0.l*3),d1", None),
        ("move.l (a0,d0.l*2*4),d1", None),
        ("move.l (pc,d0.l*4),d1", Layout),
        ("move.l (4+1,a0,d0.l),d1", None),
        ("move.l (2147483648,a0,d0.l),d1", None),
        ("move.l (-2147483649,a0,d0.l),d1", None),
        ("move.l (_x,a0,d0.l*4),d1", UnresolvedSymbol),
        ("move.l (d0)+,d1", None),
        ("move.l -(a0)+,d1", None),
        ("move.l d1,4(a0)+", None),
        ("move.l d0,+(a1)", None),
        ("move.l #1+2,(a0)+", None),
        ("addq.l #9,(a0)+", None),
        ("addq.l d1,d0", None),
        ("lea (a0)+,a1", None),
        ("swap a0", None),
        ("rts d0", None),
        ("move16 (a0)+", None),
        ("padd.b d0,d1,d2", None),
        ("psub.b d0,d1,d2", None),
        ("store d1,(a0)+", None),
        ("vadd.b d0,d1,d2", None),
        ("vadd.b (v0),v1,v2", None),
        ("move.l v0,d0", None),
        ("vmove16 v2,4(a0)", None),
        ("vadd.b (pc),v1,v2", Layout),
        ("move.l ([4,pc]),d0", Layout),
        ("move.l ([$,sp],4),d0", Layout),
        ("move.l (_x,pc),([4,sp])", Layout),
        ("move.l ([_x,sp]),d0", UnresolvedSymbol),
        ("move.l ([4,sp],_offset),d0", UnresolvedSymbol),
        ("move.l ([4,sp],d1.l*4,_offset),d0", UnresolvedSymbol),
        ("move.l [4,sp],d0", None),
        ("move.l (([4,sp]),4),d0", None),
        ("move.l ([4,sp]),[8,sp]", None),
        ("move.l ([4,sp],d0.l*4),d0 *", None),
        ("move.l ([4,sp],),d0", None),
        ("move.l ([4,sp],d0),d0", None),
        ("move.l ([4,sp],d0.l*3),d0", None),
        ("move.l ([4,sp],d0.l*2*4),d0", None),
        ("move.l ([4,sp,d1.l*4],d2.l),d0", None),
        ("move.l ([a0,d1]),d0", None),
        ("move.l ([a0,d1.l*0]),d0", None),
        ("move.l ([4,pc,d1.l]),d0", Layout),
        ("move.l ([a0,d1.w*2],_offset),d0", UnresolvedSymbol),
        ("move.l ([,a0]),d0", None),
        ("move.l ([4,d0]),d0", None),
        ("move.l ([4,a8]),d0", None),
        ("move.l ([4+2,sp]),d0", None),
        ("move.l ([4,sp],-2147483649),d0", None),
        ("move.l ([2147483648,sp]),d0", None),
        ("move.l #1+2,([4,sp])", None),
        ("addq.l #9,([4,sp])", None),
        ("move.l ([4,sp]),+(a1)", None),
        ("vmove16 ([4,sp],4),v0", None),
        ("fmove.s ([4,sp],4),fp0", None),
        ("move.l ([4,sp]),d0,d1", None),
        ("swap ([4,sp])", None),
        ("bra ([4,sp])", Layout),
    ] {
        assert_eq!(
            encode_68080_instruction(source).unwrap_err().requirement,
            requirement,
            "{source}"
        );
        for encode in [encode_68080_fragment, encode_68080_relaxable_fragment] {
            assert_eq!(
                encode(source).unwrap_err().requirement,
                requirement,
                "{source}"
            );
        }
    }
}

#[test]
fn address_destination_aliases_preserve_bytes_and_host_obligations() {
    for (short, full) in [
        ("move", "movea"),
        ("add", "adda"),
        ("sub", "suba"),
        ("cmp", "cmpa"),
    ] {
        for size in ["w", "l"] {
            for source in [
                "d2",
                "(a1)",
                "(a1)+",
                "-(sp)",
                "4(a1,d3.l*2)",
                "#12345",
                "_Table+4",
                "_Table-4(pc)",
            ] {
                let encode = |op| {
                    let line = format!("{op}.{size} {source},a0");
                    encode_68080_relaxable_fragment(&line)
                        .unwrap_or_else(|e| panic!("{line}: {e:?}"))
                };
                assert_eq!(encode(short), encode(full), "{short}.{size} {source}");
            }
        }
    }
}

#[test]
fn compound_registers_cannot_hide_symbols_labels_or_expressions() {
    for source in [
        "move.b d0,a0",
        "move.l d0,a8",
        "add.l d15,(a8)",
        "move.l 4(a8),_X",
        "move2.l (a8),.pair(v1,a9)",
        "movem.l d0/d1,(a8)",
        "maac.l 6(a8),d17,_acc",
        "add.b d1,a1",
        "move.l d0:d1,d2",
        "movem.l d0/d0,-(sp)",
        "movem.l d00/d1,-(sp)",
        "movem.l d0-d07,-(sp)",
        "movem.l d1-d3/d2,(a0)",
        "movem.l d2-d0,(a0)",
        "movem.l d0-a1,(a0)",
        "movem.l d0/d8,(a0)",
        "movem.l d0/pc,(a0)",
        "movem.l d0/d1,(sp)+",
        "movem.l d0//d1,(a0)",
        "movem.l d0/_bad,_Table",
        "movem.l d0/d1,d2/d3",
        "movem.l _Table(pc),d0/d8",
        "move.l _Table,d8",
        "mulu.l d0,d1:d1",
        "divu.l ([4,sp],8),d1:d2",
        "divu.l d0,d1:_sym",
        "divu.l d0,d1:d2:d3",
        "mulu.l d0,d1/d2",
        "mulu.l d0,d1:a2",
        "mulu.l d0,d1:d2+1",
        "cas2.l d1:d2,d3:d4,(a0):(_bad)",
        "mulu.l (a0,d1.l),d1:_sym",
        "here: nop",
        "nop: rts",
        "move.l d0,d1 // comment",
        "nop /*comment*/",
    ] {
        assert!(encode_68080_instruction(source).is_err(), "{source}");
        assert!(encode_68080_fragment(source).is_err(), "{source}");
        assert!(encode_68080_relaxable_fragment(source).is_err(), "{source}");
    }
}

#[test]
fn memory_indirect_diagnostics_use_the_original_source_columns() {
    let text = "  move.l ([8,sp]),([4,sp],_unresolved)";
    let error = encode_68080_relaxable_fragment(text).unwrap_err();
    assert_eq!(error.requirement, FragmentRequirement::UnresolvedSymbol);
    assert_eq!(error.diagnostic.source.as_deref(), Some(text));
    assert_eq!(error.diagnostic.column, Some(text.find('_').unwrap() + 1));
    assert_eq!(encode_68080_instruction("nop").unwrap(), [0x4e, 0x71]);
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
        "move.l #0x,d0",
        "move.l #0x12g,d0",
        "move.l #0x100000000,d0",
        "move.l #-2147483649,d0",
        "move.b #-129,d0",
        "move.b #256,d0",
        "move.w #65536,d0",
        "move.l #1,#2",
        "add.b #1,a0",
        "lsl.l #0,d0",
        "ror.w #9,d0",
        "btst #256,d0",
        "and.l #1+2,d0",
        "and.l #1,v0",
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
        "  .nop",
        &"x".repeat(257),
    ] {
        assert!(encode_68080_instruction(text).is_err(), "{text}");
    }
}

#[test]
fn external_long_immediate_is_an_explicit_host_fixup() {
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
        ("move.b d2,_Table", [0x13, 0xc2], 0),
        ("move.w _Table,d0", [0x30, 0x39], 0),
        ("movea.w _Table,a0", [0x30, 0x79], 0),
        ("move.l _Table,(a0)", [0x20, 0xb9], 0),
        ("move.l #_Table,(a0)", [0x20, 0xbc], 0),
        ("add.l _Table,d0", [0xd0, 0xb9], 0),
        ("add.l d1,_Table", [0xd3, 0xb9], 0),
        ("and.w _Table,d1", [0xc2, 0x79], 0),
        ("eor.b d0,_Table", [0xb1, 0x39], 0),
        ("addq.l #2,_Table", [0x54, 0xb9], 0),
        ("add.l #2,_Table+4", [0x54, 0xb9], 4),
        ("cmpa.l #_Table,a1", [0xb3, 0xfc], 0),
        ("cmp.l _Table,d1", [0xb2, 0xb9], 0),
        ("clr.l _Table", [0x42, 0xb9], 0),
        ("pea _Table", [0x48, 0x79], 0),
        ("jmp _Table", [0x4e, 0xf9], 0),
        ("jsr _Table-4", [0x4e, 0xb9], 0xffff_fffc),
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
fn absolute_fields_can_flank_fixed_indexed_extensions() {
    for (source, words, offset, symbol, addend, widths) in [
        (
            "move.l (a0,d0.l),_dst",
            &[0x23f0_u16, 0x0800, 0, 0][..],
            4,
            "_dst",
            0,
            4,
        ),
        (
            "move.l ([4,sp]),_dst",
            &[0x23f7, 0x0161, 4, 0, 0],
            6,
            "_dst",
            0,
            4,
        ),
        (
            "move.l #_src,([4,sp])",
            &[0x2fbc, 0, 0, 0x0161, 4],
            2,
            "_src",
            0,
            4,
        ),
        (
            "move.l 4+_src,([4,sp],8)",
            &[0x2fb9, 0, 0, 0x0162, 4, 8],
            2,
            "_src",
            4,
            6,
        ),
        (
            "move.w ([4,sp],8),_dst.123-4",
            &[0x33f7, 0x0162, 4, 8, 0, 0],
            8,
            "_dst.123",
            -4,
            4,
        ),
        (
            "move.b .LC0,(a2,d0.w*2)",
            &[0x15b9, 0, 0, 0x0200],
            2,
            ".LC0",
            0,
            6,
        ),
        (
            "move.l ([-32769,a0],d1.l*4,32768),_dst",
            &[0x23f0, 0x1d37, 0xffff, 0x7fff, 0, 0x8000, 0, 0],
            12,
            "_dst",
            0,
            4,
        ),
        (
            "add.l #_src-8,8(a0,d0.l*4)",
            &[0x06b0, 0, 0, 0x0c08],
            2,
            "_src",
            -8,
            4,
        ),
        (
            "move.l _src,([4,a3,d2.l*4],8)",
            &[0x27b9, 0, 0, 0x2d22, 4, 8],
            2,
            "_src",
            0,
            6,
        ),
    ] {
        let expected = words
            .iter()
            .copied()
            .flat_map(u16::to_be_bytes)
            .collect::<Vec<_>>();
        assert!(encode_68080_instruction(source).is_err(), "{source}");
        for (mode, mask) in [
            (FragmentMode::Absolute, 4),
            (FragmentMode::Relaxable, widths),
        ] {
            let fragment = encode_fragment("68080", mode, source)
                .unwrap_or_else(|e| panic!("{source}: {e:?}"));
            assert_eq!(fragment.bytes, expected, "{source}");
            assert_eq!(fragment.widths, mask, "{source}");
            assert_eq!(
                fragment.fixup,
                Some(FragmentFixup::Absolute32Be {
                    offset,
                    symbol: symbol.into(),
                    addend: addend as u32,
                }),
                "{source}"
            );
        }
    }
}

#[test]
fn indexed_extensions_cannot_hide_a_second_reference_or_change_field_kind() {
    for source in [
        "move.l _src,([_base,sp],8)",
        "move.l (_base,a0,d0.l),_dst",
        "move.l ([4,sp],_offset),_dst",
        "move.l _src(pc),([4,sp])",
        "move.l _src,(pc,d0.l)",
        "move.l _src+2147483648,([4,sp])",
        "move.b #_src,(a0,d0.l)",
        "move.w #_src,([4,sp])",
        "addq.l #_src,(a0,d0.l)",
        "add.l _src,(a0,d0.l)",
        "movem.l _src,([4,sp])",
    ] {
        for encode in [encode_68080_fragment, encode_68080_relaxable_fragment] {
            let err = encode(source).expect_err(source);
            assert_ne!(err.requirement, FragmentRequirement::Internal, "{source}");
        }
    }
}

#[test]
fn absolute_fields_preserve_extension_words_before_and_after_the_field() {
    for (source, words, offset, addend) in [
        ("move.l 4(a0),MiXeD-4", [0x23e8_u16, 4, 0, 0], 4, -4),
        ("move.l -8+MiXeD,12(a1)", [0x2379, 0, 0, 12], 2, -8),
        ("move.l #MiXeD+8,-16(a0)", [0x217c, 0, 0, 0xfff0], 2, 8),
        ("btst #7,MiXeD+8", [0x0839, 7, 0, 0], 4, 8),
        ("move.b #-1,MiXeD-4", [0x13fc, 0xff, 0, 0], 4, -4),
        ("movem.l d0-d3,MiXeD+8", [0x48f9, 0x000f, 0, 0], 4, 8),
        ("movem.l d2-d4/a2-a3,MiXeD+4", [0x48f9, 0x0c1c, 0, 0], 4, 4),
        ("movem.w MiXeD-4,a1-a3", [0x4cb9, 0x0e00, 0, 0], 4, -4),
        ("cas.l d0,d1,MiXeD", [0x0ef9, 0x0040, 0, 0], 4, 0),
        ("cmp2.l MiXeD,d1", [0x04f9, 0x1000, 0, 0], 4, 0),
        ("moves.l d2,MiXeD", [0x0eb9, 0x2800, 0, 0], 4, 0),
        (
            "movem.l d0-d3,MiXeD-2147483648",
            [0x48f9, 0xf, 0, 0],
            4,
            i32::MIN,
        ),
        (
            "move.l MiXeD+2147483647,12(a1)",
            [0x2379, 0, 0, 12],
            2,
            i32::MAX,
        ),
    ] {
        let expected = words
            .into_iter()
            .flat_map(u16::to_be_bytes)
            .collect::<Vec<_>>();
        assert!(encode_68080_instruction(source).is_err(), "{source}");
        for encode in [encode_68080_fragment, encode_68080_relaxable_fragment] {
            let fragment = encode(source).unwrap_or_else(|e| panic!("{source}: {e:?}"));
            assert_eq!(fragment.bytes, expected, "{source}");
            assert_eq!(
                fragment.fixup,
                Some(FragmentFixup::Absolute32Be {
                    offset,
                    symbol: "MiXeD".into(),
                    addend: addend as u32
                }),
                "{source}"
            );
        }
    }
}

#[test]
fn applying_the_absolute_fixups_matches_a_resolved_standalone_assembly() {
    let mut source = String::from(".module main\n.cpu 68080\nTable = $123456\n");
    let mut resolved = Vec::new();
    for line in [
        "move.l 4(a0),Table+8",
        "move.l Table-4,-12(a1)",
        "movem.l d0-d3,Table",
        "cmp.l Table,d1",
        "jsr Table+4",
    ] {
        source.push_str(&format!(" {line}\n"));
        let mut fragment = encode_68080_fragment(line).unwrap();
        let Some(FragmentFixup::Absolute32Be {
            offset,
            symbol,
            addend,
        }) = fragment.fixup
        else {
            panic!("expected an absolute fixup for {line}");
        };
        assert_eq!(symbol, "Table");
        let at = offset as usize;
        fragment.bytes[at..at + 4]
            .copy_from_slice(&0x123456_u32.wrapping_add(addend).to_be_bytes());
        resolved.extend(fragment.bytes);
    }
    check_standalone(source, resolved);
}

#[test]
fn integer_branches_defer_one_symbol_to_a_layout_capable_host() {
    let mut source = String::from(".module main\n.cpu 68080\n.org $1000\nTarget:\n");
    let mut resolved = Vec::new();
    for (name, opcode) in [
        ("bra", 0x60),
        ("bsr", 0x61),
        ("bhi", 0x62),
        ("bls", 0x63),
        ("bcc", 0x64),
        ("bhs", 0x64),
        ("bcs", 0x65),
        ("blo", 0x65),
        ("bne", 0x66),
        ("beq", 0x67),
        ("bvc", 0x68),
        ("bvs", 0x69),
        ("bpl", 0x6a),
        ("bmi", 0x6b),
        ("bge", 0x6c),
        ("blt", 0x6d),
        ("bgt", 0x6e),
        ("ble", 0x6f),
    ] {
        let line = format!("{name} Target");
        assert!(encode_68080_instruction(&line).is_err());
        assert!(encode_68080_fragment(&line).is_err());
        let mut fragment = encode_68080_relaxable_fragment(&line).unwrap();
        assert_eq!(fragment.bytes, [opcode, 0, 0, 0], "{line}");
        assert_eq!(
            fragment.fixup,
            Some(FragmentFixup::BranchBe {
                offset: 2,
                symbol: "Target".into(),
                addend: 0,
            })
        );
        // Compare the provisional word form with a real, resolved assembly.
        source.push_str(&format!(" {name}.w Target\n"));
        let disp = -(resolved.len() as i16 + 2);
        fragment.bytes[2..].copy_from_slice(&disp.to_be_bytes());
        resolved.extend(fragment.bytes);
    }
    check_standalone(source, resolved);
}

#[test]
fn branch_labels_and_addends_survive_without_projection_or_state_leaks() {
    for (expr, name, addend) in [
        ("1b", "1b", 0),
        ("1f", "1f", 0),
        ("12b+2", "12b", 2),
        ("4+12f", "12f", 4),
        (".L2", ".L2", 0),
        ("_L2", "_L2", 0),
        ("L2", "L2", 0),
        (".LCase_3 + $20", ".LCase_3", 32),
        ("4+.L3", ".L3", 4),
        ("-4 + .L3", ".L3", -4),
        (".L42-2147483648", ".L42", i32::MIN),
        ("_Mixed+2147483647", "_Mixed", i32::MAX),
        ("-2147483648+_Mixed", "_Mixed", i32::MIN),
    ] {
        let line = format!("  bNe\t{expr} ");
        assert!(encode_68080_instruction(&line).is_err());
        assert!(encode_68080_fragment(&line).is_err());
        let fragment = encode_68080_relaxable_fragment(&line).unwrap();
        assert_eq!(fragment.bytes, [0x66, 0, 0, 0]);
        assert_eq!(
            fragment.fixup,
            Some(FragmentFixup::BranchBe {
                offset: 2,
                symbol: name.into(),
                addend,
            })
        );
    }
    let error = encode_68080_relaxable_fragment("beq .L42+2147483648").unwrap_err();
    assert_eq!(error.diagnostic.column, Some(10));
    assert_eq!(
        error.diagnostic.source.as_deref(),
        Some("beq .L42+2147483648")
    );
    assert!(error.diagnostic.message().contains("signed 32-bit"));
    assert_eq!(encode_68080_instruction("nop").unwrap(), [0x4e, 0x71]);
}

#[test]
fn explicit_widths_counters_and_float_branches_keep_host_targets() {
    macro_rules! branches {
        ($( $line:literal, $bytes:expr, $kind:ident, $offset:literal, $symbol:literal, $addend:expr; )+) => {
            $(
                assert!(encode_68080_instruction($line).is_err(), $line);
                assert!(encode_68080_fragment($line).is_err(), $line);
                let fragment = encode_68080_relaxable_fragment($line).unwrap();
                assert_eq!(fragment.bytes, $bytes, $line);
                assert_eq!(fragment.fixup, Some(FragmentFixup::$kind {
                    offset: $offset, symbol: $symbol.into(), addend: $addend,
                }), $line);
            )+
        };
    }
    branches! {
        "bra.s 1f", [0x60, 0], FixedBranchBe, 1, "1f", 0;
        "bsr.b .L1", [0x61, 0], FixedBranchBe, 1, ".L1", 0;
        "bhi.w foo", [0x62, 0, 0, 0], FixedBranchBe, 2, "foo", 0;
        "bra.w _x", [0x60, 0, 0, 0], FixedBranchBe, 2, "_x", 0;
        "bra.l foo", [0x60, 0xff, 0, 0, 0, 0], FixedBranchBe, 2, "foo", 0;
        "beq.l .L1-2", [0x67, 0xff, 0, 0, 0, 0], FixedBranchBe, 2, ".L1", -2;
        "dbf d0,foo", [0x51, 0xc8, 0, 0], CounterBranchBe, 2, "foo", 0;
        "dbra d0,.L1", [0x51, 0xc8, 0, 0], CounterBranchBe, 2, ".L1", 0;
        "dbne d1,foo", [0x56, 0xc9, 0, 0], CounterBranchBe, 2, "foo", 0;
        "dbne d1,12b+4", [0x56, 0xc9, 0, 0], CounterBranchBe, 2, "12b", 4;
        "dbne.w d15,1b", [0x71, 5, 0x56, 0xcf, 0, 0], FixedCounterBe, 4, "1b", 0;
        "dbra.l d31,-2+1f", [0x71, 15, 0x51, 0xcf, 0, 1], FixedCounterBe, 4, "1f", -2;
        "fbne foo", [0xf2, 0x8e, 0, 0], WordLongBranchBe, 2, "foo", 0;
        "fbne.w foo", [0xf2, 0x8e, 0, 0], FixedBranchBe, 2, "foo", 0;
        "fbne.w 0b", [0xf2, 0x8e, 0, 0], FixedBranchBe, 2, "0b", 0;
        "fbne.l 2f+8", [0xf2, 0xce, 0, 0, 0, 0], FixedBranchBe, 2, "2f", 8;
        "fdbeq d0,1f", [0xf2, 0x48, 0, 1, 0, 0], FixedCounterBe, 4, "1f", 0;
        "fdbra.l d3,.L1", [0xf2, 0x4b, 0, 0, 0, 1], FixedCounterBe, 4, ".L1", 0;
    }
}

#[test]
fn branch_admission_requires_one_valid_direct_target() {
    for line in [
        "bra",
        "bra 4",
        "bra 01f",
        "bra 4294967296f",
        "bra 1f+1b",
        "bra 1b+1b",
        "bra foo+1b",
        "bra .L1+1b",
        "bra 1b+foo",
        "bra 1f+2+4",
        "bra 1B",
        "bra 0b101",
        "bra #1b",
        "bra (1f)",
        "dbra.b d0,target",
        "dbra a0,1f",
        "dbra d8:d9,1b",
        "dbra d0,#target",
        "dbne d0,foo,bar",
        "dbne foo,1b",
        "dbra.l d32,1f",
        "fbne.s 1f",
        "fbne.b 1f",
        "fbne d0,1f",
        "fbzzz 1b",
        "fdbne.b d0,1f",
        "fdbne d8,1b",
        "fdbne d0,1f+2147483648",
        "bra $",
        "bra $12",
        "bra pc",
        "bsr a0",
        "bne (a0)",
        "bne (target)",
        "bne target(pc)",
        "bra #target",
        "bne #.L1",
        "bra foo.l",
        "bne.x foo",
        "bra foo+bar",
        "bra foo-foo",
        "bra 4-foo",
        "bra foo+1+2",
        "bra foo,bar",
        "bra .L1+_L1",
        "bra foo.L2",
        "bra _count.1234",
        "bra .L1.l",
        "bra .L",
        "bra . L2",
        "bra .byte",
        "bra .L3 junk",
        "bra .L2+2147483648",
        "bra .L3-2147483649",
        "bra .L2\nnop",
        "bra .L2; nop",
        ".L2: nop",
        "move.l .L2.l,d0",
        "lea .L2.l(pc),a0",
    ] {
        assert!(encode_68080_relaxable_fragment(line).is_err(), "{line}");
    }
}

#[test]
fn applying_pc_fields_matches_standalone_assembly_at_each_extension_address() {
    let mut source = String::from(".module main\n.cpu 68080\n.org $1000\nTable:\n");
    let mut resolved = Vec::new();
    for line in [
        "movem.l Table+8(pc),d0-d3",
        "move.w Table(pc),0(a3)",
        "move.l Table-4(pc),-12(a1)",
        "movem.w Table(pc),a1-a2",
        "add.l Table(pc),d2",
        "pea Table(pc)",
        "jsr Table+2(pc)",
        "jmp Table(pc)",
    ] {
        source.push_str(&format!(" {line}\n"));
        let mut fragment = encode_68080_relaxable_fragment(line).unwrap();
        let Some(FragmentFixup::PcRelative16Be {
            offset,
            symbol,
            addend,
        }) = fragment.fixup
        else {
            panic!("expected a PC-relative field for {line}");
        };
        assert_eq!(symbol, "Table");
        let at = offset as usize;
        let pc = 0x1000 + (resolved.len() + at) as i32;
        let disp = i16::try_from(0x1000 + addend - pc).unwrap();
        fragment.bytes[at..at + 2].copy_from_slice(&disp.to_be_bytes());
        resolved.extend(fragment.bytes);
    }
    check_standalone(source, resolved);
}

#[test]
fn shared_indexed_and_mask_forms_match_the_standalone_package() {
    let mut source = String::from(".module main\n.cpu 68080\n.org $1000\n");
    let mut bytes = Vec::new();
    for line in [
        "move.l 8(a0,d0.l*4),d1",
        "move.l (8,a0,d0.l*4),d1",
        "movem.l d2-d4/a2-a3,-(sp)",
        "movem.l (sp)+,d2-d4/a2-a3",
        "movem.l 8(a1),d2-d4/a2-a3",
    ] {
        source.push_str(&format!(" {line}\n"));
        bytes.extend(encode_68080_instruction(line).unwrap());
    }
    check_standalone(source, bytes);
}

fn check_standalone(mut source: String, resolved: Vec<u8>) {
    use libopforge::asm::{Assembler, BinOutputSpec};
    use libopforge::io::{MemoryOutputSink, MemorySourceProvider};
    use std::path::Path;

    source.push_str(".endmodule\n");
    let input = MemorySourceProvider::new().with_file("/virtual/main.asm", source);
    let output = MemoryOutputSink::new();
    let report = Assembler::builder(Path::new("/virtual/main.asm"))
        .source_provider(&input)
        .output_sink(&output)
        .default_outputs(false)
        .bin_specs(&[BinOutputSpec {
            name: Some("/virtual/actual.bin".into()),
            range: None,
        }])
        .assemble()
        .unwrap();
    assert_eq!(report.error_count(), 0, "{:?}", report.diagnostics());
    assert_eq!(output.bytes("/virtual/actual.bin").unwrap(), resolved);
}

#[test]
fn pc_relative_templates_require_an_opt_in_host_and_preserve_signed_addends() {
    for (source, opcode, addend) in [
        ("lea _Table(pc),a0", [0x41, 0xfa], 0),
        ("move.l _Table+4(pc),d7", [0x2e, 0x3a], 4),
        ("movea.l _Table-4(PC),a1", [0x22, 0x7a], -4),
        ("move.l 4+_Table(pc),a2", [0x24, 0x7a], 4),
        ("lea.l -4+_Table(pc),a3", [0x47, 0xfa], -4),
        ("lea _Table+2147483647(pc),a0", [0x41, 0xfa], i32::MAX),
        ("lea _Table-2147483648(pc),a0", [0x41, 0xfa], i32::MIN),
        ("pea _Table(pc)", [0x48, 0x7a], 0),
        ("jsr _Table+4(pc)", [0x4e, 0xba], 4),
        ("jmp -2+_Table(pc)", [0x4e, 0xfa], -2),
        ("move.b _Table(pc),(a3)+", [0x16, 0xfa], 0),
        ("move.w _Table(pc),d2", [0x34, 0x3a], 0),
        ("movea.w _Table(pc),a1", [0x32, 0x7a], 0),
        ("move.l _Table(pc),-(a4)", [0x29, 0x3a], 0),
        ("add.l _Table(pc),d2", [0xd4, 0xba], 0),
        ("sub.b _Table(pc),d3", [0x96, 0x3a], 0),
        ("cmpa.w _Table(pc),a0", [0xb0, 0xfa], 0),
        ("and.w _Table(pc),d0", [0xc0, 0x7a], 0),
        ("or.b _Table(pc),d3", [0x86, 0x3a], 0),
        ("muls.w _Table(pc),d1", [0xc3, 0xfa], 0),
        ("divu.w _Table(pc),d7", [0x8e, 0xfa], 0),
        ("tst.l _Table(pc)", [0x4a, 0xba], 0),
        ("not.w _Table(pc)", [0x46, 0x7a], 0),
        ("clr.b _Table(pc)", [0x42, 0x3a], 0),
        ("chk.w _Table(pc),d1", [0x43, 0xba], 0),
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
        "move.w _x(pc),_y",
        "move.l _x(pc),_x(pc)",
        "move.l _x(pc),_y(a0)",
        "move.l _x(pc),4(pc)",
        "move.l _x(pc),$(a0)",
        "move.l _x(pc),32768(a0)",
        "move.l _x(pc),-32769(a1)",
        "move.l _x(pc),4(a0,d0)",
        "move.l _x(pc),#1",
        "movem.l _x(pc),d2-d0",
        "movem.l _x(pc),d2-_y",
        "movem.l d0-d2,_x(pc)",
        "jsr _x+4+4(pc)",
        "jmp _x.l(pc)",
        "pea _x(pc,d1)",
        "bra _x(pc)",
        "dbne d0,_x(pc)",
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
fn pc_templates_preserve_fixed_words_before_or_after_the_field() {
    for (source, words, offset, addend) in [
        ("movem.w MiXeD(pc),a1-a2", [0x4cba_u16, 0x0600, 0], 4, 0),
        ("movem.l MiXeD(pc),d0/d2/a0-a1", [0x4cfa, 0x0305, 0], 4, 0),
        ("movem.l MiXeD(pc),d1", [0x4cfa, 0x0002, 0], 4, 0),
        ("movem.l MiXeD-8(pc),d0-d3", [0x4cfa, 0x000f, 0], 4, -8),
        ("move.w MiXeD(pc),0(a3)", [0x377a, 0, 0], 2, 0),
        ("move.l MiXeD(pc),-32768(a5)", [0x2b7a, 0, 0x8000], 2, 0),
        ("move.b 4+MiXeD(pc),32767(a1)", [0x137a, 0, 0x7fff], 2, 4),
    ] {
        assert!(encode_68080_instruction(source).is_err(), "{source}");
        assert!(encode_68080_fragment(source).is_err(), "{source}");
        let fragment = encode_68080_relaxable_fragment(source).unwrap();
        assert_eq!(
            fragment.bytes,
            words
                .into_iter()
                .flat_map(u16::to_be_bytes)
                .collect::<Vec<_>>(),
            "{source}"
        );
        assert_eq!(
            fragment.fixup,
            Some(FragmentFixup::PcRelative16Be {
                offset,
                symbol: "MiXeD".into(),
                addend,
            }),
            "{source}"
        );
    }
}

#[test]
fn symbolic_fragments_reject_unrepresentable_offsets_and_other_expressions() {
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
        "move.l foo,bar",
        "move.l foo,foo",
        "move.l #foo+4,bar-4",
        "move.l foo,foo(a1)",
        "move.l foo,4(pc)",
        "move.l 4(pc),foo",
        "move.l ($,a0),foo",
        "move.l 32768(a0),foo",
        "move.l foo,-32769(a1)",
        "move.l 1+2(a0),foo",
        "move.l foo,4(a0,d0)",
        "move.l #0,#foo",
        "move.l (a0)+,#foo",
        "movem.l d0-d2,#foo",
        "movem.l d2-d0,foo",
        "movem.l d0-bar,foo",
        "movem.l v1,foo",
        "vmove16 foo,v2",
        "vmove16 foo(pc),v2",
        "vadd.b v32,v1,v2",
        "vadd.b foo,v1,v2",
        "addq.l #1,#foo",
        "addq.l #foo,bar",
        "addq.l #9,foo",
        "cas.l d0,bar,foo",
        "pea #foo",
        "jmp foo.w",
        "jsr foo+4+1",
        "move.l d0,#foo",
        "move.l d0,foo+bar",
        "move.l d0,4-foo",
        "move.l 1234,d0",
        "movea.l foo,d0",
        "movea.w #foo,a0",
        "lea #foo,a0",
        "lea foo,d0",
        "lea foo(pc),a0,a1",
        "lea 42,a0",
        "move.l #0x100000000,foo",
        "move.w #foo,(a0)",
        "move.l #$,d0",
        "add.l #foo,d0",
    ] {
        for encode in [encode_68080_fragment, encode_68080_relaxable_fragment] {
            assert!(encode(source).is_err(), "{source}");
        }
    }
}

#[test]
fn target_names_and_widths_are_explicit() {
    for line in ["move.b #K,d0", "move.w #K+1,d1"] {
        let e = encode_68080_relaxable_fragment(line).unwrap_err();
        assert_eq!(e.requirement, FragmentRequirement::Fixup);
        assert_eq!(e.diagnostic.code, "asm.fragment.fixup");
    }
    for cpu in ["m68080", "68080", "mc68080"] {
        assert_eq!(
            encode_fragment(cpu, FragmentMode::Fixed, "movel d1,d0")
                .unwrap()
                .bytes,
            [0x20, 0x01]
        );
    }
    for cpu in ["", "68000", "bogus"] {
        assert_eq!(
            encode_fragment(cpu, FragmentMode::Fixed, "nop")
                .unwrap_err()
                .requirement,
            FragmentRequirement::UnsupportedCpu
        );
    }
    for (source, name, delta) in [
        ("lea .L2(pc),a0", ".L2", 0),
        ("lea .LC0+4(pc),a0", ".LC0", 4),
        ("jsr _count.1234-2(pc)", "_count.1234", -2),
    ] {
        let f = encode_68080_relaxable_fragment(source).unwrap();
        assert_eq!(
            f.fixup,
            Some(FragmentFixup::PcRelative16Be {
                symbol: name.into(),
                offset: 2,
                addend: delta
            })
        );
    }
    for (source, name, widths) in [
        ("move.l #.LC0,d0", ".LC0", 4),
        ("move.l .L2,d0", ".L2", 6),
        ("move.l 4+_count.1234,d0", "_count.1234", 6),
        ("movel _count.1234,d0", "_count.1234", 6),
        ("move.l d0,_count.1234", "_count.1234", 4),
        ("jsr X", "X", 6),
        ("clr.l X", "X", 4),
        ("movem.l d0-d3,X", "X", 4),
        ("movem.l X,d0-d3", "X", 6),
    ] {
        let f = encode_68080_relaxable_fragment(source).unwrap();
        assert_eq!(f.widths, widths, "{source}");
        assert!(
            matches!(f.fixup,Some(FragmentFixup::Absolute32Be{symbol,..}) if symbol==name),
            "{source}"
        );
    }
}
