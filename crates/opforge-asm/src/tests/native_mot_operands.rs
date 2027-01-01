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

const CLASSIC: &str = "start:
 move.l $4.w,A6
 fmove.s #6.29*5,FP0
 fmul.s #2,FP1
 fmove.w FP1,(A0)+
 fsub.s #0.1,FP0
 move.l (A0,D0*4),A0\t\t\t*
 divu.l #18200,D3";

fn apollo() -> Vec<Case> {
    let explicit = |name, body, expected| {
        let mut probe = case(name, "68080", body, expected);
        probe.files[0].1 = probe.files[0].1.replace(".syntax mot", ".syntax opforge");
        probe
    };
    let classic =
        |name, body: &str, expected| case(name, "68020", &format!(" .fpu 68881\n{body}"), expected);
    let classic_explicit = |name, body: &str, expected| {
        let mut probe = classic(name, body, expected);
        probe.files[0].1 = probe.files[0].1.replace(".syntax mot", ".syntax opforge");
        probe
    };
    vec![
        // Independent instruction words from Apollo vasm 2.0g -m68080.
        // The default keeps the .S source precision and matches -no-opt.
        classic(
            "classic",
            CLASSIC,
            Some(
                "2c 78 00 04 f2 3c 44 00 41 fb 99 9a f2 3c 44 a3 40 00 00 00
                  f2 18 70 80 f2 3c 44 28 3d cc cc cd 20 70 04 00 4c 7c 30 03 00 00 47 18",
            ),
        ),
        classic_explicit(
            "classic-explicit",
            " move.l $4.w,a6
 fmove.s #$41fb999a.bits,fp0
 fmul.w #2,fp1
 fmove.w fp1,(a0)+
 fsub.s #$3dcccccd.bits,fp0
 move.l (a0,d0.w*4),a0
 divu.l #18200,d3",
            Some(
                "2c 78 00 04 f2 3c 44 00 41 fb 99 9a f2 3c 50 a3 00 02
                  f2 18 70 80 f2 3c 44 28 3d cc cc cd 20 70 04 00 4c 7c 30 03 00 00 47 18",
            ),
        ),
        // Multiple candidates try the same scalar syntax. A different span
        // or a new line must still get its own proof, even at the same offset.
        explicit(
            "scalar-two-lines",
            " move.l #1+2,d0\n move.l #3-2,d1",
            Some("20 3c 00 00 00 03 22 3c 00 00 00 01"),
        ),
        explicit(
            "scalar-two-displacements",
            " move.l (10,a0),(12,a1)",
            Some("23 68 00 0a 00 0c"),
        ),
        explicit(
            "scalar-incomplete-next-line",
            " move.l #1+2,d0\n move.l #1+,d1",
            None,
        ),
        explicit(
            "scalar-missing-destination-term",
            " move.l 4(a0),8(a1)\n move.l 4(a0),8+(a1)",
            None,
        ),
        // Both displacement spellings carry the base in the second item.
        // Test an unsupported earlier row, plus forms where its required
        // class really does match or the operand is incomplete.
        case(
            "tuple-paired",
            "68020",
            " move.l (10,a0),(12,a1)\n move.l 10(a0),12(a1)",
            Some("23 68 00 0a 00 0c 23 68 00 0a 00 0c"),
        ),
        case(
            "tuple-indexed",
            "68080",
            " move.l (10,a0,d0.w),(12,a1)\n move.w (2,a2),(4,a2)",
            Some("23 70 00 0a 00 0c 35 6a 00 02 00 04"),
        ),
        case("tuple-pc-020", "68020", " move.l (10,pc),(12,a1)", None),
        case("tuple-bad-class", "68080", " move.l (10,d0),(12,a1)", None),
        case(
            "tuple-missing-index",
            "68080",
            " move.l (10,a0,),(12,a1)",
            None,
        ),
        // Mixed profile: the long divide before the CPU switch uses the current
        // 68080 reserved-zero tail; the 68881 operations retain classic words.
        case(
            "classic-fields",
            "68080",
            " move.w $1234.w,a3
 move.l $123456.l,a1
 movea.l (a4,d3.l*8),a2
 move.l (a1,d7*2),a6
 divs.l #-7,d5
 .cpu 68020
 .fpu 68881
 fmove.w fp7,(a4)+
 fmul.w #2,fp1",
            Some(
                "36 78 12 34 22 79 00 12 34 56 24 74 3e 00 2c 71 72 00 4c 7c 58 00
                  ff ff ff f9 f2 1c 73 80 f2 3c 50 a3 00 02",
            ),
        ),
        classic(
            "single-rounding",
            " fmove.s #-0.125,fp3
 fsub.s #0.01*3,fp2
 fmul.s #1677721.5,fp7
 fmove.s #16777217.0,fp2
 fmove.s #16777219.0,fp2",
            Some(
                "f2 3c 45 80 be 00 00 00 f2 3c 45 28 3c f5 c2 8f f2 3c 47 a3 49 cc cc cc
                  f2 3c 45 00 4b 80 00 00 f2 3c 45 00 4b 80 00 02",
            ),
        ),
        case(
            "classic-020",
            "68020",
            " .fpu 68881\n move.l (a0,d0*4),a0\n divu.l #18200,d3\n fmove.w fp1,(a0)+",
            Some("20 70 04 00 4c 7c 30 03 00 00 47 18 f2 18 70 80"),
        ),
        classic(
            "bad-word-alias",
            " .use compat.mot (WORD_FMUL as Product)\n Product #32768,FP1",
            None,
        ),
        case(
            "no-single-fpu",
            "68080",
            " .fpu none\n fload.s (a0),fp0",
            None,
        ),
        case("bad-scale", "68080", " move.l (a0,d0.w*3),a0", None),
        case(
            "early-move",
            "68000",
            " move.l $4.w,a6",
            Some("2c 78 00 04"),
        ),
        case("early-scale", "68000", " move.l (a0,d0*4),a0", None),
        case("early-div", "68000", " divu.l #18200,d3", None),
        case(
            "bad-index-arity",
            "68080",
            " move.l (a3,d0.w*2,d1),a0",
            None,
        ),
        classic("bad-decimal", " fsub.s #1.000000000,fp0", None),
        classic("bad-factor", " fmul.s #0.1*2+1,fp0", None),
        classic("bad-product", " fmove.s #50000.0*10000,fp0", None),
        classic("bad-fp", " fmove.w fp1,(d0)+", None),
        case("bad-div", "68080", " divu.l #18200,a3", None),
        case(
            "current-fpu",
            "68080",
            " fload.l #42,fp0\n fmul fp8,fp16,fp24\n fstore.s fp24,(a1)+",
            Some("fc 3c 00 01 00 00 00 2a fc c8 08 eb fc 99 80 22"),
        ),
        case("retired-fmove", "68080", " fmove.s #2,fp0", None),
        case("retired-fmul", "68080", " fmul.s #2,fp1", None),
        case(
            "vector-memory",
            "68080",
            "start:\n vmove16 (a0)+,(a1)+\n mergeb (a2),v17,v30\n packuswb v16,v31,(a2)+\n storemask v3,d17,(a2)",
            Some("0e d8 54 19 fe d2 1e 22 fe da 0f 06 fe 52 31 04"),
        ),
        explicit(
            "vector-fields",
            " vand 4(a2),v1,v2\n mergew v31,v2,v0\n splatb d17,v31",
            Some("fe 2a 12 08 00 04 ff 0f 20 23 ff 41 4f 01"),
        ),
        explicit("bad-pair-start", " mergeb v0,v1,v3", None),
        explicit("bad-pair-end", " unpackpix (a0),v0,v31", None),
        case("bad-mode", "68080", " storemask v1,#4,(a1)+", None),
        case("bad-base", "68080", " storemask v1,d4,(d1)+", None),
        explicit("bad-mask-register", " storemask v1,v2,(a0)", None),
        case("retired-load", "68080", " load (a0)+,d2", None),
        case("retired-pmula", "68080", " pmula (a0)+,d2,d2", None),
        case("retired-pack3216", "68080", " pack3216 d2,d3,(a1)+", None),
        case(
            "retired-unpack1632",
            "68080",
            " unpack1632 (a0)+,d2:d3",
            None,
        ),
        case("retired-storem3", "68080", " storem3 d2,d4,(a1)+", None),
        explicit("retired-storem3-raw", " storem3.raw d2,d4,(a1)+", None),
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
            Some(
                "22 3c 00 01 67 60 4c 01 00 00 4e 7a 18 09 d2 80 4e 7a 08 09 b0 81 65 00 ff f8 4e 75",
            ),
        ),
        case(
            "swap",
            "68080",
            "start:
 bra.s .done
.again:
 vmove16 (a0),v1 * Read source
 vlsr1 v1,v2 * Shift vector
 vmove16 v2,(a0)+ * Write result
.done:
 dbra.l d0,.again * Loop again
 perm #@0032,d1,d1 * Exchange pair
 perm #@7777,d1,d1",
            Some("60 0c 0e d0 54 01 fe 01 12 30 0e c2 54 18 51 c8 ff f3 4c c1 10 1a 4c c1 1f ff"),
        ),
        case(
            "prose-after-registers",
            "68080",
            " VMOVE16 (A0),V31 * Read last
 mergeb (a2),v17,v30 * Split bytes
 add.l (a0),e7 * Get register
 fmul fp8,fp16,fp24 * Double product",
            Some("0e d0 54 c7 fe d2 1e 22 71 01 de 90 fc c8 08 eb"),
        ),
        case(
            "prose-after-identifier",
            "68080",
            " bra.s jump * Skip header\n nop\njump: rts",
            Some("60 02 4e 71 4e 75"),
        ),
        case(
            "fp-register-comment",
            "68080",
            " fload.l #42,FP7 * Init",
            Some("fc 3c 70 01 00 00 00 2a"),
        ),
        case(
            "target-product",
            "68080",
            " jmp target * 2\ntarget: rts",
            Some("4e f9 00 00 00 0c 4e 75"),
        ),
        case("bad-register-prose", "68080", " vmove16 (a0),v32 * Read source", None),
        case("missing-destination", "68080", " vmove16 (a0), * incomplete operand", None),
        case("short-vector-tail", "68080", " vmove16 (a0),v1 * Read", None),
        case("short-fp-tail", "68080", " fload.l #42,fp8 * Init", None),
        case("numeric-vector-tail", "68080", " vmove16 (a0),v1 * 2", None),
        case("attached-vector-star", "68080", " vmove16 (a0),v1*foo bar", None),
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

const PRESET: &[&str] = &["--syntax-optimizations", "vasm-speed"];
const SPEED: &[&str] = &[
    "--syntax-alias",
    "SHORT_BEQ=BEQ",
    "--syntax-alias",
    "SHORT_BCS=BCS",
    "--syntax-alias",
    "RESTORE_A=MOVEM.L",
    "--syntax-alias",
    "WORD_FMUL=FMUL.S",
];

// Current FLOAD stays full width; shortening restore and branches changes both displacements.
const ALL_FOUR: &str = "start:
 movem.l a6,-(sp)
 fload.l #2,fp1
 movem.l (sp)+,a6
 beq start
 bcs start
 rts";
const NORMAL: &str =
    "48 e7 00 02 fc 3c 10 01 00 00 00 02 4c df 40 00 67 00 ff ee 65 00 ff ea 4e 75";
const OPTIMIZED: &str = "48 e7 00 02 fc 3c 10 01 00 00 00 02 2c 5f 67 f0 65 ee 4e 75";

fn speed() -> Vec<Case> {
    vec![
        case("all-four", "68080", ALL_FOUR, Some(OPTIMIZED)),
        case("retired-speed-fmul", "68080", " fmul.s #2,fp1", None),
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
        case(
            "repeated-alias",
            "68020",
            "start:\n nop\n beq start\n beq start\n movem.l a6,-(sp)\n movem.l (sp)+,a6\n bcs start",
            Some("4e 71 67 fc 67 fa 48 e7 00 02 2c 5f 65 f2"),
        ),
        case("restore-stack", "68020", " movem.l (sp)+,a7", None),
        case(
            "short-range",
            "68020",
            " beq far\n .fill byte, 130, 0\nfar:\n nop",
            None,
        ),
    ]
}

fn speed_probes() -> Vec<(Case, &'static [&'static str])> {
    let mut probes: Vec<_> = speed().into_iter().map(|case| (case, SPEED)).collect();
    // Explicit alias remains valid on the classic FPU; the current CPU
    // must not emit the old instruction, even when the speed alias is selected.
    probes.push((
        case(
            "classic-word-fmul-alias",
            "68020",
            " .fpu 68881\n fmul.s #2,fp1",
            Some("f2 3c 50 a3 00 02"),
        ),
        SPEED,
    ));
    for mut probe in speed() {
        probe.name = format!("preset-{}", probe.name);
        probes.push((probe, PRESET));
    }
    probes.push((
        case(
            "selection-same-hash",
            "68080",
            ".use dep (blue as rose, green as ruby)\nrock = 9\n .byte rock,rose,rock,ruby\n .byte rose,ruby\n.endmodule\n.module dep\n.pub\nblue = 1\ngreen = 2",
            Some("09 01 09 02 01 02"),
        ),
        PRESET,
    ));
    probes.push((
        case(
            "route-scope-alias",
            "68080",
            ".use dep (blue, EMITVALUE as nop)\n nop\n nop\n .byte blue\n.endmodule\n.module dep\n.cpu 68080\n.pub\nblue = 1\n.pub\n .statement EMITVALUE\n .byte 2\n .endstatement\n nop\n nop",
            Some("4e 71 4e 71 02 02 01"),
        ),
        PRESET,
    ));
    let mut extended = case(
        "preset-explicit-extended",
        "68080",
        " bsr.s+ distant\n .fill byte, 130, 0\ndistant:\n rts",
        None,
    );
    let mut encoded = vec![0x61, 3];
    encoded.resize(132, 0);
    encoded.extend([0x4e, 0x75]);
    extended.expected = Some(encoded);
    probes.push((extended, PRESET));
    let mut control = case("preset-opforge", "68080", ALL_FOUR, Some(NORMAL));
    control.files[0].1 = control.files[0].1.replace(".syntax mot", ".syntax opforge");
    probes.push((control, PRESET));
    probes.push((case("unchanged", "68080", ALL_FOUR, Some(NORMAL)), &[]));
    let mut unmarked = case("preset-cli", "68080", ALL_FOUR, Some(OPTIMIZED));
    unmarked.files[0].1 = unmarked.files[0].1.replace(".syntax mot\n", "");
    probes.push((
        unmarked,
        &["--syntax", "mot", "--syntax-optimizations", "VASM-SPEED"],
    ));
    probes.push((
        case("bad-preset", "68080", " nop", None),
        &["--syntax-optimizations", "unknown"],
    ));
    probes
}

#[test]
fn mot_operands_desktop_oracles() {
    for case in operands().into_iter().chain(apollo()) {
        native_source_cases::checked_oracle_with_args(&case, &[]);
    }
    for (case, args) in speed_probes() {
        native_source_cases::checked_oracle_with_args(&case, args);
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
    let (root, image) = native_source_cases::guest_image_for(&["68020", "68080", "68000"]);
    native_source_cases::run_source_language_batch(&root, &image, &apollo(), 32);
}

#[test]
#[ignore = "requires FS-UAE"]
fn native_mot_speed_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    let (cases, args): (Vec<_>, Vec<_>) = speed_probes().into_iter().unzip();
    native_source_cases::run_with_args(&root, &image, &cases, &args, &vec![None; cases.len()]);
}

fn jump_hunks() -> Vec<Case> {
    fn single(name: &str, body: &str, mut code: Vec<u8>, relocation: bool) -> Case {
        let words = code.len().div_ceil(4) as u32;
        code.resize(words as usize * 4, 0);
        let mut bytes = [1011, 0, 1, 0, 0, words, 1001, words]
            .into_iter()
            .flat_map(u32::to_be_bytes)
            .collect::<Vec<_>>();
        bytes.extend(code);
        if relocation {
            bytes.extend([1004, 1, 0, 2, 0].into_iter().flat_map(u32::to_be_bytes));
        }
        bytes.extend(1010u32.to_be_bytes());
        let mut probe = case(name, "68080", body, None);
        probe.files[0].1 = format!(".syntax mot\n.cpu 68080\n{body}\n");
        probe.expected = Some(bytes);
        probe
    }
    let mut cases = vec![
        single(
            "jump-next",
            " jsr target\ntarget: rts",
            vec![0x61, 0, 0, 2, 0x4e, 0x75],
            false,
        ),
        single(
            "jump-back",
            "target: rts\n jmp target",
            vec![0x4e, 0x75, 0x60, 0xfc],
            false,
        ),
        single(
            "jump-constant",
            "PLACE EQU 72\n jmp PLACE",
            vec![0x4e, 0xf9, 0, 0, 0, 72],
            false,
        ),
        single(
            "jump-odd",
            " jsr target\n dc.b 0\ntarget: dc.b 0",
            vec![0x4e, 0xb9, 0, 0, 0, 7, 0, 0],
            true,
        ),
    ];
    // These are current-layout choices. Gap 126 keeps a word, and
    // gap 200 cannot use the extended short of a literal branch.
    for (op, gap, mut code) in [
        ("jmp", 124, vec![0x60, 124]),
        ("jsr", 126, vec![0x61, 0, 0, 128]),
        ("jmp", 200, vec![0x60, 0, 0, 202]),
        ("jsr", 32770, vec![0x4e, 0xb9, 0, 0, 0x80, 8]),
    ] {
        code.resize(code.len() + gap, 0);
        code.extend([0x4e, 0x75]);
        cases.push(single(
            &format!("jump-{gap}"),
            &format!(" SECTION text,CODE\n {op} target\n ds.b {gap}\ntarget: rts"),
            code,
            gap == 32770,
        ));
    }
    let mut cross = case("jump-cross", "68080", "", None);
    cross.files[0].1=".syntax mot\n.cpu 68080\n SECTION text,CODE\n jsr target\n rts\n SECTION other,CODE\ntarget: rts\n".into();
    cross.expected = Some(
        [
            1011, 0, 2, 0, 1, 2, 1, 1001, 2, 0x4eb90000, 0x00004e75, 1004, 1, 1, 2, 0, 1010, 1001,
            1, 0x4e750000, 1010,
        ]
        .into_iter()
        .flat_map(u32::to_be_bytes)
        .collect(),
    );
    cases.push(cross);
    cases
}

#[test]
fn desktop_jump_hunks() {
    for case in jump_hunks() {
        native_source_cases::speed_hunk_oracle(&case).unwrap();
    }
}

#[test]
#[ignore = "requires FS-UAE"]
fn jump_hunks_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    native_source_cases::run_speed_hunks(&root, &image, &jump_hunks());
}

fn invaders_cases() -> Vec<(Case, &'static [&'static str])> {
    let mut list: Vec<(Case, &'static [&'static str])> = vec![];
    let mut add = |name, body, expected, flags| {
        list.push((case(name, "68080", body, expected), flags));
    };
    add(
        "locals",
        "entry\n bra.b .ok\n.OK nop * done\n.ok\n bra.b .OK\n dc.w 3*4,24/3\n dc.b \"*\",0",
        Some("60 02 4e 71 60 fc 00 0c 00 08 2a 00"),
        PRESET,
    );
    add(
        "field",
        "First:\t*\nSecond\t\t* label\n even\t\t*\nX EQU 2*3\t* units\n moveq #4,d0\t*\n dc.w X\t* data",
        Some("70 04 00 06"),
        PRESET,
    );
    add(
        "data-comment",
        " dc.w 0,-1, 2 * units\n dc.w 3, 5*2",
        Some("00 00 ff ff 00 02 00 03 00 0a"),
        PRESET,
    );
    add("spaced-product", " dc.w 3, 5 * 2", None, PRESET);
    add(
        "defined-zero",
        " ifd OPTION\n dc.b 5\n endc\n ifnd OPTION\n dc.b 3\n endc",
        Some("05"),
        &["-DOPTION=0"],
    );
    add(
        "product",
        "area ds.w 2*3\nlast\n .byte last-area",
        Some("00 00 00 00 00 00 00 00 00 00 00 00 0c"),
        PRESET,
    );
    add("zero-count", " ds.b 2*0", None, PRESET);
    add("overflow-count", " ds.l 65536*65536", None, PRESET);
    add(
        "grouped-data",
        " dc.l payload+2,(last-payload-2)/2\npayload dc.b 1,2,3,4,5,6\nlast\n dc.w ((8-2)*2)/3",
        Some("00 00 00 0a 00 00 00 02 01 02 03 04 05 06 00 04"),
        PRESET,
    );
    add("open-group", " dc.l (8-4,2", None, PRESET);
    add("extra-close", " dc.w (8-2))/2", None, PRESET);
    add("byte-product", " dc.b (2*3)", None, PRESET);
    add(
        "quick",
        " move.l #72,d3\n add.w #1,d0\n sub.b #2,d1\n cmp.w #0,d2",
        Some("76 48 52 40 55 01 4a 42"),
        PRESET,
    );
    add(
        "wide",
        " cmp.l #$12,16(a0)\n add.l #$808,d0\n lea -3(a0),a0\n adda.w #64,a0\n move.l (a0,d0*4),a0",
        Some("4e 28 00 12 00 10 06 c0 08 08 57 88 41 e8 00 40 20 70 04 00"),
        PRESET,
    );
    // Pinned vasm examples shared with the Desktop classic-operand and
    // resolved-speed suites. The live Rust oracle checks these bytes too.
    add(
        "classic-fields",
        " move.w $dff01c,$10\n cmp.w #400,6.w\n cmp d4,d0\n cmp.l #'FORM',(a0)\n add.l #320400,a1\n add.w #12,6.w\n move.w (a0,d0*2),d1\n lea (a1,d0),a2\n move.l (a0,d2*4),-(a7)",
        Some("31 f9 00 df f0 1c 00 10 0c 78 01 90 00 06 b0 44 0c 90 46 4f 52 4d d3 fc 00 04 e3 90 06 78 00 0c 00 06 32 30 02 00 45 f1 00 00 2f 30 24 00"),
        &[],
    );
    add(
        "binary-index",
        " cmp.l #\"FORM\",(a0)\n and.l #%01111011111011110111101111101111,d2\n btst d0,$dff202+1\n add.l (a5,a6.w*8),a0",
        Some("0c 90 46 4f 52 4d c4 bc 7b ef 7b ef 01 39 00 df f2 03 d1 f5 e6 00"),
        PRESET,
    );
    add(
        "quick-operands",
        "entry move.l #72,d3\n move.l #(6-1),d4\n move.l #-128,d5\n move.l #-129,d6\n add.w #3,(a0)\n sub.l #1,-(a1)\n add.b #7,2(a2)\n add.w #2,d0\n sub #3,d1\n moveq.l #1,d0",
        Some("76 48 78 05 7a 80 2c 3c ff ff ff 7f 56 50 53 a1 5e 2a 00 02 54 40 57 41 70 01"),
        PRESET,
    );
    add(
        "signed-choices",
        " move.l #$ffffffff,d0\n add.l #9,a0\n sub.l #9,a0\n add.l #-1,a0\n sub.l #-8,a0\n suba.w #$8000,a0",
        Some("70 ff 41 e8 00 09 41 e8 ff f7 53 88 41 e8 00 08 90 fc 80 00"),
        PRESET,
    );
    add(
        "manual-alias-control",
        " move.l #72,d3",
        Some("26 3c 00 00 00 48"),
        SPEED,
    );
    add(
        "speed-cpu-control",
        " .cpu 68020\n move.l #72,d3",
        Some("26 3c 00 00 00 48"),
        PRESET,
    );
    add(
        "speed-cpu-restore",
        " .cpu 68020\n move.l #72,d3\n .cpu 68080\n move.l #72,d3",
        Some("26 3c 00 00 00 48 76 48"),
        PRESET,
    );
    add(
        "speed-cpu-inactive",
        " if 0\n .cpu 68020\n endc\n move.l #72,d3",
        Some("76 48"),
        PRESET,
    );
    add(
        "speed-renamed",
        " .use compat.mot (SPEED_MOVEQ as fast)\n fast 1,d0",
        None,
        PRESET,
    );
    add("speed-range", " SPEED_ADDW 9,d1", None, PRESET);
    add(
        "speed-shadow",
        " .statement SPEED_MOVEQ long:value \",\" ident:dst\n .byte 1\n .endstatement\n move.l #1,d0",
        None,
        PRESET,
    );
    add(
        "jump-flat",
        " jsr target\n jmp target\ntarget: rts",
        Some("4e b9 00 00 00 0c 4e f9 00 00 00 0c 4e 75"),
        PRESET,
    );
    add(
        "branch",
        " bra done\n nop\ndone:\n rts",
        Some("60 02 4e 71 4e 75"),
        PRESET,
    );
    add(
        "branch-next",
        " beq.auto next\nnext: rts",
        Some("67 00 00 02 4e 75"),
        PRESET,
    );
    add(
        "branch-odd",
        " beq.auto odd\n .byte 0\nodd: rts",
        None,
        PRESET,
    );
    add(
        "branch-short-over",
        " beq.s far\n .fill byte,256,0\nfar: rts",
        None,
        PRESET,
    );
    add(
        "branch-explicit",
        "start: beq.w start\n bsr.l start",
        Some("67 00 ff fe 61 ff ff ff ff fa"),
        PRESET,
    );
    add(
        "branch-unselected",
        " beq.auto done\n nop\ndone: rts",
        None,
        &[],
    );
    add(
        "pc",
        " lea done,a0\ndone:\n rts",
        Some("41 fa 00 02 4e 75"),
        PRESET,
    );
    add(
        "build-switch",
        " ifnd OMIT\n dc.b 5\n endc",
        Some("05"),
        PRESET,
    );
    for (name, body, flags, expected) in [
        (
            "assigned",
            " incdir \"Drive:Game/\"\nimage incbin \"pixels.bin\"\nendimage\n .word endimage-image",
            &["-I", "Work:assets"][..],
            Some("41 42 00 02"),
        ),
        (
            "digit-asset",
            " incdir \"Drive:Game/\"\nimage incbin \"12Tiles.data\"\nendimage\n .word endimage-image",
            &["-I", "Work:assets"][..],
            Some("58 59 00 02"),
        ),
        (
            "duplicate",
            " incdir \"Drive:Game/\"\n incbin \"pixels.bin\"",
            &["-I", "Work:assets", "-I", "Work:dup"][..],
            None,
        ),
        (
            "inactive",
            " if 0\n incdir \"Drive:Game/\"\n endc\n incbin \"pixels.bin\"",
            &["-I", "Work:assets"][..],
            None,
        ),
    ] {
        let mut c = case(name, "68080", body, expected);
        c.files.extend([
            ("assets/pixels.bin", "AB".into()),
            ("assets/12Tiles.data", "XY".into()),
            ("dup/pixels.bin", "CD".into()),
        ]);
        list.push((c, flags));
    }
    // Each branch is just within the extended short range. Using this pass's
    // PC with last pass's target makes the shrink propagate one site per pass.
    let mut chain = String::from(" .fill byte,256,0\n");
    let mut bytes = vec![0; 256];
    for index in 0..8 {
        chain.push_str(&format!(
            " beq.auto next{index}\n .fill byte,254,0\nnext{index}:\n"
        ));
        bytes.extend([0x67, 0x7f]);
        bytes.resize(bytes.len() + 254, 0);
    }
    chain.push_str(" rts");
    bytes.extend([0x4e, 0x75]);
    let mut cascade = case("forward-cascade", "68080", &chain, None);
    cascade.expected = Some(bytes);
    list.push((cascade, PRESET));

    // The second branch affects the first branch's span. Both displacements
    // must be recomputed at their actual addresses during emission.
    let mut crossing = case(
        "crossing-branches",
        "68080",
        " .fill byte,256,0\n beq.auto left\n beq.auto right\n .fill byte,252,0\nleft: nop\nright: rts",
        None,
    );
    let mut bytes = vec![0; 256];
    bytes.extend([0x67, 0x7f, 0x67, 0x7f]);
    bytes.resize(512, 0);
    bytes.extend([0x4e, 0x71, 0x4e, 0x75]);
    crossing.expected = Some(bytes);
    list.push((crossing, PRESET));

    // Shrinking the last branch brings the middle one into short range.
    // Only then does the first span fit. A fixed limit of two retries
    // would reach strict emission before the first width has settled.
    let mut nested = case(
        "overlapping-forward-spans",
        "68080",
        " .fill byte,256,0\n beq.auto left\n beq.auto middle\n .fill byte,252,0\nleft: beq.auto right\nmiddle: nop\nright: rts",
        None,
    );
    let mut bytes = vec![0; 256];
    bytes.extend([0x67, 0x7f, 0x67, 0x7f]);
    bytes.resize(512, 0);
    bytes.extend([0x67, 0x02, 0x4e, 0x71, 0x4e, 0x75]);
    nested.expected = Some(bytes);
    list.push((nested, PRESET));

    // The same prepared branch has different widths at its two PCs. The
    // register-only neighbor can reuse its size without freezing the branch.
    let mut repeated = case(
        "repeated-sizing",
        "68080",
        " .for 2\n beq.auto done\n move.l d0,d1\n .fill byte,126,0\n .endfor\ndone: rts",
        None,
    );
    let mut bytes = vec![0x67, 0, 1, 4, 0x22, 0];
    bytes.resize(132, 0);
    bytes.extend([0x67, 1, 0x22, 0]);
    bytes.resize(262, 0);
    bytes.extend([0x4e, 0x75]);
    repeated.expected = Some(bytes);
    list.push((repeated, PRESET));

    // A forward branch forces sizing retries. Fixed register tuples and
    // masks can share their extents while the indexed displacement changes.
    let indexed = "move.l counter+1(a0,d0.l*2),d1";
    let product = "move.l (a0,d0.w*counter),d1";
    for (name, values, operations, expected) in [
        (
            "sizing-tuple-mask",
            "1,5",
            "move.l (a0,d0.w),d1\n movem.l d0-d2/a1,-(sp)\n move.l counter-1(a0,d0.w),d1",
            Some("67 18 22 30 00 00 48 e7 e0 40 22 30 00 00 22 30 00 00 48 e7 e0 40 22 30 00 04 4e 75"),
        ),
        (
            "sizing-index-edge",
            "125,126",
            indexed,
            Some("67 08 22 30 0a 7e 22 30 0a 7f 4e 75"),
        ),
        ("sizing-index-limit", "126,127", indexed, None),
        // Literal displacements may qualify for width reuse. Check each
        // endpoint and the first out-of-range value on both sides.
        (
            "sizing-literal-low",
            "0,4",
            "move.l -128(a0,d0.w),d1",
            Some("67 08 22 30 00 80 22 30 00 80 4e 75"),
        ),
        ("sizing-literal-under", "0,4", "move.l -129(a0,d0.w),d1", None),
        (
            "sizing-literal-top",
            "0,4",
            "move.l 127(a0,d0.l*2),d1",
            Some("67 08 22 30 0a 7f 22 30 0a 7f 4e 75"),
        ),
        ("sizing-literal-over", "0,4", "move.l 128(a0,d0.l*2),d1", None),
        // Re-evaluate the product when its identity factor can change.
        (
            "sizing-identity-ok",
            "1,1",
            product,
            Some("67 08 22 30 00 00 22 30 00 00 4e 75"),
        ),
        ("sizing-identity-changed", "1,2", product, None),
    ] {
        let body = format!(
            " beq.auto done\n .for counter in {{{values}}}\n {operations}\n .endfor\ndone: rts"
        );
        list.push((case(name, "68080", &body, expected), PRESET));
    }

    // A forward branch forces another sizing pass over this loop.
    // Reusing an extent must never reuse the previous iteration's immediate.
    list.push((
        case(
            "discovery-mutable-immediate",
            "68080",
            " beq.auto done\n .for counter in {$1001,$1002}\n move.l #counter,d0\n .endfor\ndone: rts",
            Some("67 0c 20 3c 00 00 10 01 20 3c 00 00 10 02 4e 75"),
        ),
        PRESET,
    ));

    // Re-enter one prepared instruction with a different value in the same cell.
    list.push((
        case(
            "repeated-mutable-immediate",
            "68080",
            " .for counter in {$1001,$1002}\n move.l #counter,d0\n .endfor\n rts",
            Some("20 3c 00 00 10 01 20 3c 00 00 10 02 4e 75"),
        ),
        PRESET,
    ));
    for (spelling, gap, prefix) in [
        ("beq.auto", 126, &[0x67, 0x7e][..]),
        ("beq.b", 128, &[0x67, 1][..]),
        ("beq.autoshort", 254, &[0x67, 0x7f][..]),
        ("beq", 256, &[0x67, 0, 1, 2][..]),
        ("beq", 32764, &[0x67, 0, 0x7f, 0xfe][..]),
        ("beq", 32766, &[0x67, 0xff, 0, 0, 0x80, 2][..]),
    ] {
        let body = format!(" {spelling} done\n .fill byte,{gap},0\ndone: rts");
        let mut c = case(&format!("forward-{gap}"), "68080", &body, None);
        let mut bytes = prefix.to_vec();
        bytes.resize(bytes.len() + gap, 0);
        bytes.extend([0x4e, 0x75]);
        c.expected = Some(bytes);
        list.push((c, PRESET));
    }
    for (gap, byte) in [(126, 0x80), (130, 0xfd), (254, 0x81)] {
        let body = format!("first:\n .fill byte,{gap},0\n beq.auto first");
        let mut c = case(&format!("backward-{gap}"), "68080", &body, None);
        let mut bytes = vec![0; gap];
        bytes.extend([0x67, byte]);
        c.expected = Some(bytes);
        list.push((c, PRESET));
    }
    list
}

#[test]
fn invaders_desktop_oracles() {
    for (case, args) in invaders_cases() {
        native_source_cases::checked_oracle_with_args(&case, args);
    }
}

#[test]
#[ignore = "requires FS-UAE"]
fn native_invaders_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    let (cases, args): (Vec<_>, Vec<_>) = invaders_cases().into_iter().unzip();
    native_source_cases::run_with_args(&root, &image, &cases, &args, &vec![None; cases.len()]);
}

fn profile_roots() -> Vec<Case> {
    [
        (
            "indented-version",
            "    VERSION = 454\n .word VERSION",
            "01 c6",
        ),
        ("plain-version", "VERSION = 454\n .word VERSION", "01 c6"),
        ("version-label", "VERSION:\n nop", "4e 71"),
        ("equ-name", "NAME EQU 454\n dc.w NAME", "01 c6"),
        ("equ-length", "EXAMPLE EQU 454\n dc.w EXAMPLE", "01 c6"),
        ("equ-constant", "VALUE EQU 72\n move.l #VALUE,d3", "76 48"),
        (
            "equ-root",
            "VERSION\tEQU 454\t\t\t; Version\n dc.w VERSION",
            "01 c6",
        ),
        (
            "equ-directory",
            "\tincdir \"Sd0:EXAMPLE/\"\nVERSION\tEQU 454\t\t\t; Version\n dc.w VERSION",
            "01 c6",
        ),
        (
            "equ-negative",
            "OPEN EQU -30\nCLOSE EQU -36\nREAD EQU -42\nWRITE EQU -48\n dc.w OPEN,CLOSE,READ,WRITE",
            "ff e2 ff dc ff d6 ff d0",
        ),
        (
            "equ-expression",
            "WIDTH EQU 640\nSIZE1 EQU 278*24*4\nSIZE2 EQU (278+271)*24*4\n dc.l SIZE1,SIZE2",
            "00 00 68 40 00 00 cd e0",
        ),
        (
            "equ-address",
            "SYSTEM EQU 4\n move.l SYSTEM,a6",
            "2c 78 00 04",
        ),
        (
            "equ-immediate",
            "VERSION EQU 72\n move.l #VERSION,d3",
            "76 48",
        ),
        (
            "pc-addend",
            " lea table+2*3,a0\ntable:\n dc.l 1,2",
            "41 fa 00 08 00 00 00 01 00 00 00 02",
        ),
        (
            "pc-addend-back",
            "table:\n dc.l 1,2\n move.l table+4,d1",
            "00 00 00 01 00 00 00 02 22 3a ff fa",
        ),
        (
            "pc-addend-equ",
            "SYSTEM EQU 4\n move.l SYSTEM+2,a1",
            "22 78 00 06",
        ),
        (
            "pc-addend-far",
            " lea table+40000,a1\ntable:\n rts",
            "43 f9 00 00 9c 46 4e 75",
        ),
        (
            "symbol-immediate",
            " move.l #target,d0\ntarget:\n rts",
            "20 3c 00 00 00 06 4e 75",
        ),
        (
            "pc-address",
            " move.l value,a0\nvalue:\n dc.l 1",
            "20 7a 00 02 00 00 00 01",
        ),
        (
            "pc-far",
            " move.l value,$DFF1EC\nvalue:\n dc.l 1",
            "23 fa 00 06 00 df f1 ec 00 00 00 01",
        ),
    ]
    .into_iter()
    .map(|(name, body, bytes)| {
        let mut c = case(name, "68080", body, Some(bytes));
        c.files[0].1 = format!("{body}\n");
        c.files.push(("assets/probe.bin", "x".into()));
        c
    })
    .collect()
}
const ROOT_FLAGS: &[&str] = &[
    "--cpu",
    "68080",
    "--syntax",
    "mot",
    "--syntax-optimizations",
    "vasm-speed",
    "-I",
    "Work:assets",
];

#[test]
fn desktop_profile_roots() {
    for case in profile_roots() {
        native_source_cases::checked_oracle_with_args(&case, ROOT_FLAGS).unwrap();
    }
}

#[test]
#[ignore = "requires FS-UAE"]
fn profile_roots_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    let cases = profile_roots();
    native_source_cases::run_with_args(
        &root,
        &image,
        &cases,
        &vec![ROOT_FLAGS; cases.len()],
        &vec![None; cases.len()],
    );
}
