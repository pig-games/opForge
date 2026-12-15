// SPDX-License-Identifier: GPL-3.0-or-later
//! Physical Motorola instruction operands and per-reader label scope.
use super::native_source_cases::{self, Case};

fn case(name: &str, cpu: &str, body: &str, hex: Option<&str>) -> Case {
    Case {
        name: name.into(),
        cpu: cpu.into(),
        files: vec![
            (
                "entry.asm",
                format!(".syntax mot\n.module app\n.cpu {cpu}\n{body}\n.endmodule\n"),
            ),
            (
                "mot.i",
                include_str!("../../../../support/compat/mot.i").into(),
            ),
        ],
        expected: hex.map(|s| {
            s.split_ascii_whitespace()
                .map(|b| u8::from_str_radix(b, 16).unwrap())
                .collect()
        }),
    }
}

const BRANCH_AND_RESTORE: &str = "global:
.loop:
 movem.l a6,-(sp) * Save on stack
 movem.l (sp)+,a6 * Restore from stack
 beq global
 bcs .loop * repeat this loop";

fn operands() -> Vec<Case> {
    let mut cases = vec![
        case(
            "local",
            "68020",
            "Start:
.loop:
 nop * header
 bne.s .loop
Next
.loop:
 nop
 bne.s .loop
 moveq #1,d0 * comment",
            Some("4e 71 66 fc 4e 71 66 fc 70 01"),
        ),
        case(
            "plain",
            "68020",
            BRANCH_AND_RESTORE,
            Some("48 e7 00 02 4c df 40 00 67 00 ff f6 65 00 ff f2"),
        ),
        case(
            "jsr",
            "68020",
            "Offset = -78
 jsr Offset(a6) * Call vector",
            Some("4e ae ff b2"),
        ),
        case(
            "widths",
            "68020",
            " btst #5,$7fff\n btst #5,$8000\n btst #5,$ffff7fff\n btst #5,$ffff8000\n btst #5,$7fff.l",
             Some("08 38 00 05 7f ff 08 39 00 05 00 00 80 00 08 39 00 05 ff ff 7f ff 08 38 00 05 80 00 08 39 00 05 00 00 7f ff"),
        ),
        case(
            "move-widths",
            "68020",
            " move.b #$20,$dff09c\n move.l #$20,$dff09c\n move.w #32,$7ffe",
            Some("13 fc 00 20 00 df f0 9c 23 fc 00 00 00 20 00 df f0 9c 31 fc 00 20 7f fe"),
        ),
        case("local-absolute", "68020", "Main:\n.loop:\n nop\n move.b #1,.loop", Some("4e 71 13 fc 00 01 00 00 00 00")),
        case("local-name", "68020", "Foo_bar:\n.a:\n nop\nFoo:\n.bar_a:\n nop\n bne.s .bar_a", Some("4e 71 4e 71 66 fc")),
        case("quoted-star", "68020", " DC.B \"1 * 2\",0", Some("31 20 2a 20 32 00")),
        case("no-owner", "68020", ".orphan:\n nop", None),
        case("arithmetic", "68020", " moveq #1,d0 * 2", None),
        case("data-star", "68020", " DC.W 1 * factor", None),
        case("overflow", "68020", " btst #5,$100000000", None),
        case("mixed-moves", "68020", " DC.B 1,2\n MOVE.L D0,A1\n move.l d1,d0\n move.w d4,A2\n move.w (a1),d2\n DC.W 3", Some("01 02 22 40 20 01 34 44 34 11 00 03")),
        case("move-label", "68020", "first: MOVE.L D0,A1\n move.w d4,A2\n .byte first", Some("22 40 34 44 00")),
        case("move-alias", "68020", ".use compat.mot (MOVE.L as MOVE.W)\n move.w d0,a1", None),
    ];
    let mut nested = case(
        "restore-owner",
        "68020",
        "outer:\n.loop:\n nop\n .include \"inner.i\"\n bne.s .loop",
        Some("4e 71 4e 71 66 fc 66 f8"),
    );
    nested.files.push((
        "inner.i",
        ".syntax mot\ninner:\n.loop:\n nop\n bne.s .loop\n".into(),
    ));
    cases.push(nested);
    cases.extend(widths());
    cases
}

// These are ordinary member operands. Preserve the difference between
// -1 and $ffffffff even though both transport the same low word.
fn widths() -> Vec<Case> {
    [
        (
            "high-word",
            " btst #5,$ffff8000.w",
            Some("08 38 00 05 80 00"),
        ),
        (
            "high-long",
            " btst #5,$ffff7fff.l",
            Some("08 39 00 05 ff ff 7f ff"),
        ),
        (
            "max-long",
            " btst #5,$ffffffff.l",
            Some("08 39 00 05 ff ff ff ff"),
        ),
        ("negative-long", "address = -1\n btst #5,address.l", None),
        ("large-long", " btst #5,$100000000.l", None),
        ("high-word-range", " btst #5,$ffff7fff.w", None),
    ]
    .into_iter()
    .map(|(name, body, expected)| {
        let mut probe = case(name, "68020", body, expected);
        probe.files[0].1 = probe.files[0].1.replace(".syntax mot", ".syntax opforge");
        probe
    })
    .collect()
}

fn apollo() -> Vec<Case> {
    let explicit = |name, body, expected| {
        let mut probe = case(name, "68080", body, expected);
        probe.files[0].1 = probe.files[0].1.replace(".syntax mot", ".syntax opforge");
        probe
    };
    vec![
        // Independent instruction words from Apollo vasm 2.0g -m68080.
        case(
            "vector-memory",
            "68080",
            "start:
 move16 (A0)+,(A1)+
 load (a0)+,d2
 pmula (a0)+,d2,d2
 pmula (a0)+,d3,d3
 pmula (a0)+,d6,d6
 pmula (a0)+,d7,d7
 pack3216 d2,d3,(a1)+
 pack3216 d6,d7,(a1)+
 unpack1632 (a0)+,d2:d3
 unpack1632 (a1),d2:d3
 unpack1632 (a1),d6:d7
 storem3 d2,d2,(a1)+",
            Some("f6 20 90 00 fe 18 02 01 fe 18 22 19 fe 18 33 19 fe 18 66 19 fe 18 77 19
                  fe 19 23 07 fe 19 67 07 fe 18 02 1e fe 11 02 1e fe 11 06 1e fe 19 22 26"),
        ),
        case(
            "raw-mask",
            "68080",
            "start:
 storem3 d2,d4,(a1)+
 STOREM3 D3,D4,(A1)+
 storem3 d2,#0,(a1)+
 storem3 d7,d7,(a3)+",
            Some("fe 19 24 26 fe 19 34 26 fe 19 20 26 fe 1b 77 26"),
        ),
        case(
            "vector-fields",
            "68080",
            "start:
 pmula (a1),d2,d7
 pack3216 d2,d4,(a3)
 unpack1632 (a0)+,e10:e11
 load (a2)+,e15",
            Some("fe 11 27 19 fe 13 24 07 fe 58 02 1e fe 5a 07 01"),
        ),
        explicit("banked-register", " unpack1632 d0,.pair(e10,e11)", Some("fe 40 02 1e")),
        explicit("banked-colon", " unpack1632 d0,e10:e11", Some("fe 40 02 1e")),
        explicit("memory-pair", " unpack1632 (a0)+,.pair(d2,d3)", Some("fe 18 02 1e")),
        explicit("register-pair", " unpack1632 d0,.pair(d2,d3)", Some("fe 00 02 1e")),
        explicit("register-colon", " unpack1632 d0,d2:d3", Some("fe 00 02 1e")),
        explicit(
            "banked-vector-fields",
            "start:
 unpack1632 (a0)+,d2:d3
 pmula (b2)+,e10,e12
 pack3216 e10,e12,(b2)+
 storem3 e12,d3,(b0)+
 storem3.raw d2,d4,(a1)+",
            Some("fe 18 02 1e ff da 24 19 ff da 24 07 ff 98 43 26 fe 19 24 26"),
        ),
        explicit("bad-raw-mode", " storem3 d2,d4,(a1)+", None),
        explicit("raw-immediate", " storem3.raw d2,#4,(a1)+", None),
        explicit("wrong-call", " unpack1632 (a0)+,.bad(d2,d3)", None),
        explicit("wrong-arity", " unpack1632 (a0)+,.pair(d2,d3,d4)", None),
        case("bad-pair-start", "68080", " unpack1632 (a1),d1:d2", None),
        case("bad-pair-end", "68080", " unpack1632 (a1)+,d2:d4", None),
        case("bad-mode", "68080", " storem3 d2,#4,(a1)+", None),
        case("bad-base", "68080", " storem3 d2,d4,(d1)+", None),
        case(
            "wait",
            "68080",
            "ready:
 btst #5,$dff01f
 beq ready
 move.w #$20,$dff09c
 rts",
            Some("08 39 00 05 00 df f0 1f 67 00 ff f6 33 fc 00 20 00 df f0 9c 4e 75"),
        ),
        case(
            "delay",
            "68080",
            "start:
 move.l #92000,d1
 mulu.l d1,d0 * Multiply d0
 DC.W $4e7a,$1809 * Get current counter
 add.l d0,d1 * Add now
.again:
 DC.W $4e7a,$0809 * Read clock
 cmp.l d1,d0 * Compare count
 bcs .again * Loop again
 rts",
            Some("22 3c 00 01 67 60 4c 01 00 00 4e 7a 18 09 d2 80 4e 7a 08 09 b0 81 65 00 ff f8 4e 75"),
        ),
        case(
            "swap",
            "68080",
            "start:
 bra.s .done
.again:
 load (a0),d1 * Read source
 vperm #$10325476,d1,d1,d1 * Swap bytes
 store d1,(a0)+ * Write result
.done:
 dbra.l d0,.again * Loop again
 perm #@0032,d1,d1 * Exchange pair
 perm #@7777,d1,d1",
            Some("60 10 fe 10 01 01 fe 3f 11 01 10 32 54 76 fe 18 10 04 51 c8 ff ef 4c c1 10 1a 4c c1 1f ff"),
        ),
        case(
            "take",
            "68080",
            "start:
 movem.l a6,-(sp) * Save registers
 movea.l $4.w,a6 * Read Exec
 MOVE.L D0,A1 * Copy argument
 move.w d4,A2
 movem.l (sp)+,a6 * Restore registers
 rts * return",
            Some("48 e7 00 02 2c 78 00 04 22 40 34 44 4c df 40 00 4e 75"),
        ),
        case("invalid-octal", "68080", " perm #@0082,d1,d1", None),
        case("missing-octal", "68080", " perm #@,d1,d1", None),
        case("octal-width", "68080", " perm #@10000,d1,d1", None),
        case("octal-spacing", "68080", " perm #@0032, d1,d1", None),
    ]
}

const SPEED: &[&str] = &[
    "--syntax-alias",
    "SHORT_BEQ=BEQ",
    "--syntax-alias",
    "SHORT_BCS=BCS",
    "--syntax-alias",
    "RESTORE_A=MOVEM.L",
];

fn speed() -> Vec<Case> {
    vec![
        case(
            "aliases",
            "68020",
            BRANCH_AND_RESTORE,
            Some("48 e7 00 02 2c 5f 67 f8 65 f6"),
        ),
        case(
            "expression",
            "68020",
            "start:\n nop\n beq start+2",
            Some("4e 71 67 00 ff fe"),
        ),
        case("repeated-alias", "68020", "start:\n nop\n beq start\n beq start\n movem.l a6,-(sp)\n movem.l (sp)+,a6\n bcs start", Some("4e 71 67 fc 67 fa 48 e7 00 02 2c 5f 65 f2")),
        case("restore-stack", "68020", " movem.l (sp)+,a7", None),
        case(
            "short-range",
            "68020",
            " beq far\n .fill byte, 130, 0\nfar:\n nop",
            None,
        ),
    ]
}

#[test]
fn mot_operands_desktop_oracles() {
    for case in operands().into_iter().chain(apollo()) {
        native_source_cases::checked_oracle_with_args(&case, &[]);
    }
    for case in speed() {
        native_source_cases::checked_oracle_with_args(&case, SPEED);
    }
}

#[test]
#[ignore = "requires FS-UAE"]
fn native_mot_operands_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    native_source_cases::run_source_language_batch(&root, &image, &operands(), 32);
}

#[test]
#[ignore = "requires FS-UAE with 68080 package"]
fn native_apollo_operands_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    native_source_cases::run_source_language_batch(&root, &image, &apollo(), 32);
}

#[test]
#[ignore = "requires FS-UAE"]
fn native_mot_speed_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    let cases = speed();
    native_source_cases::run_with_args(
        &root,
        &image,
        &cases,
        &vec![SPEED; cases.len()],
        &vec![None; cases.len()],
    );
}
