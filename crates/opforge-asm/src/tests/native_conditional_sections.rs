// SPDX-License-Identifier: GPL-3.0-or-later
//! Conditional section boundaries must affect only the selected branch.
use super::native_source_cases::{self, Case};

fn cases() -> Vec<Case> {
    let open = ".section gfx,kind=data\n.byte $11\n";
    let close = ".byte $22\n.endsection\n.place gfx in ram\n";
    let pair = Some(&[0x11, 0x22][..]);
    let mut cases = Vec::new();
    for cpu in ["68020", "6502"] {
        let mut add = |name: &str, body: String, expected: Option<&[u8]>| {
            cases.push(Case {
                name: format!("conditional-section-{name}-{cpu}"),
                cpu: cpu.into(),
                files: vec![(
                    "entry.asm",
                    format!(".module main\n.cpu {cpu}\n.region ram,0,$ff\n{body}.endmodule\n"),
                )],
                expected: expected.map(Vec::from),
            });
        };
        add("control", format!("{open}{close}"), pair);
        add(
            "skip-close",
            format!("{open}.if 0\n.endsection\n.endif\n{close}"),
            pair,
        );
        add(
            "skip-open",
            format!(".if 0\n.section unused\n.endif\n{open}{close}"),
            pair,
        );
        add(
            "skip-orphan",
            format!(".if 0\n.endsection\n.endif\n{open}{close}"),
            pair,
        );
        // A balanced skipped block must not register a conflicting section kind.
        add(
            "skip-kind",
            format!(".if 0\n.section gfx,kind=bss\n.endsection\n.endif\n{open}{close}"),
            pair,
        );
        add(
            "nested",
            format!("{open}.if 0\n.if 1\n.section unused\n.byte $33\n.endsection\n.endif\n.endif\n{close}"),
            pair,
        );
        add(
            "else",
            format!("{open}.if 1\n.byte $44\n.else\n.endsection\n.endif\n{close}"),
            Some(&[0x11, 0x44, 0x22]),
        );
        let maybe_close =
            ".statement MaybeClose byte:flag\n.if .flag\n.endsection\n.endif\n.endstatement\n";
        add(
            "statement",
            format!(
                "{maybe_close}{open} MaybeClose 0\n.byte $22\n MaybeClose 1\n.place gfx in ram\n"
            ),
            pair,
        );
        add(
            "active-close",
            format!("{open}.byte $22\n.if 1\n.endsection\n.endif\n.place gfx in ram\n"),
            pair,
        );
        add(
            "active-orphan",
            format!(".if 1\n.endsection\n.endif\n{open}{close}"),
            None,
        );
        add(
            "missing-close",
            format!("{open}.if 0\n.endsection\n.endif\n.place gfx in ram\n"),
            None,
        );
    }
    cases
}

#[test]
fn conditional_sections_desktop() {
    for case in cases() {
        native_source_cases::checked_oracle_with_args(&case, &[]);
    }
}

#[test]
#[ignore = "requires FS-UAE"]
fn conditional_sections_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    native_source_cases::run_source_language_batch(&root, &image, &cases(), 32);
}
