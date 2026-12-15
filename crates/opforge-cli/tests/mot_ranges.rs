// SPDX-License-Identifier: GPL-3.0-or-later
use std::{fs, process::Command};

fn assemble(source: &str, cpu: &str, hunk: bool) -> Result<Vec<u8>, String> {
    assemble_options(source, cpu, hunk, &["--syntax-optimizations", "vasm-speed"])
}

fn assemble_options(
    source: &str,
    cpu: &str,
    hunk: bool,
    options: &[&str],
) -> Result<Vec<u8>, String> {
    let dir = tempfile::tempdir().unwrap();
    fs::write(dir.path().join("main.s"), source).unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(dir.path())
        .args(["--no-env", "--cpu", cpu, "--syntax", "mot", "-i", "main.s"])
        .args(options)
        .args(if hunk {
            ["--hunk", "out.bin"]
        } else {
            ["-b", "out.bin"]
        })
        .output()
        .unwrap();
    if output.status.success() {
        Ok(fs::read(dir.path().join("out.bin")).unwrap())
    } else {
        Err(String::from_utf8_lossy(&output.stderr).into_owned())
    }
}

#[test]
fn forward_branch_selects_apollo_short_extended_word_and_long() {
    // Pinned Apollo vasm -m68080 -m68881 -opt-speed -wfail -Fbin.
    for (gap, expected) in [
        (2, vec![0x67, 2]),
        (126, vec![0x67, 0x7e]),
        (128, vec![0x67, 1]),
        (200, vec![0x67, 0x49]),
        (254, vec![0x67, 0x7f]),
        (256, vec![0x67, 0, 1, 2]),
        (32764, vec![0x67, 0, 0x7f, 0xfe]),
        (32766, vec![0x67, 0xff, 0, 0, 0x80, 2]),
    ] {
        let source = format!("first:\n beq.auto done\n .fill byte,{gap},0\ndone:\n rts\n");
        let bytes = assemble(&source, "68080", false).unwrap();
        assert_eq!(&bytes[..expected.len()], expected, "gap {gap}");
        assert_eq!(bytes.len(), expected.len() + gap + 2);
    }
}

#[test]
fn branch_to_next_label_keeps_valid_word_form() {
    // vasm removes this branch; retaining a word form is intentional here.
    assert_eq!(
        assemble(" beq.auto next\nnext:\n rts\n", "68080", false).unwrap(),
        [0x67, 0, 0, 2, 0x4e, 0x75]
    );
}

#[test]
fn explicit_widths_unknown_targets_and_wrong_family_stay_checked() {
    assert_eq!(
        assemble("first:\n beq.w first\n", "68080", false).unwrap(),
        [0x67, 0, 0xff, 0xfe]
    );
    assert!(assemble(
        " beq.s far\n .fill byte,300,0\nfar:\n nop\n",
        "68080",
        false
    )
    .is_err());
    assert!(assemble(" beq.auto missing\n", "68080", false).is_err());
    assert!(assemble(" beq.auto odd\n .byte 0\nodd:\n", "68080", false).is_err());
    assert!(assemble(" beq.auto first\nfirst:\n", "68000", false).is_err());
    assert!(assemble(" beq.auto\n", "68080", false).is_err());
}

#[test]
fn lea_prefers_nearby_symbol_and_preserves_constant_and_explicit_address_width() {
    assert_eq!(
        assemble(" lea.auto next,a0\nnext:\n rts\n", "68080", false).unwrap(),
        [0x41, 0xfa, 0, 2, 0x4e, 0x75]
    );
    assert_eq!(
        assemble(" lea.auto $123456,a0\n", "68080", false).unwrap(),
        [0x41, 0xf9, 0, 0x12, 0x34, 0x56]
    );
    assert_eq!(
        assemble(" lea.auto next.l,a0\nnext:\n rts\n", "68080", false).unwrap(),
        [0x41, 0xf9, 0, 0, 0, 6, 0x4e, 0x75]
    );
    assert!(assemble(" lea.auto next,d0\nnext:\n", "68080", false).is_err());
}

#[test]
fn backward_extended_branches_and_explicit_short_range_stay_checked() {
    for (gap, expected) in [
        (126, [0x67, 0x80]),
        (130, [0x67, 0xfd]),
        (254, [0x67, 0x81]),
    ] {
        let source = format!("first:\n .fill byte,{gap},0\n beq.auto first\n");
        let bytes = assemble(&source, "68080", false).unwrap();
        assert_eq!(&bytes[gap..], expected);
    }
    assert_eq!(
        &assemble(
            " beq.autoshort end\n .fill byte,254,0\nend:\n",
            "68080",
            false
        )
        .unwrap()[..2],
        [0x67, 0x7f]
    );
    assert!(assemble(
        " beq.autoshort end\n .fill byte,256,0\nend:\n",
        "68080",
        false
    )
    .is_err());
}

#[test]
fn changing_conditional_layout_is_bounded() {
    let errors = assemble(
        "start:\n beq.auto end\n .if (end-start)==4\n .fill byte,300,0\n .endif\nend:\n rts\n",
        "68080",
        false,
    )
    .unwrap_err();
    assert!(
        errors.contains("layout did not stabilize after bounded sizing retries"),
        "{errors}"
    );
}

fn code_payload(hunk: &[u8]) -> &[u8] {
    let at = hunk.windows(4).position(|w| w == [0, 0, 3, 0xe9]).unwrap();
    let words = u32::from_be_bytes(hunk[at + 4..at + 8].try_into().unwrap()) as usize;
    &hunk[at + 8..at + 8 + 4 * words]
}

#[test]
fn hunk_lea_same_section_projects_and_cross_section_keeps_relocation() {
    let near = assemble(
        " SECTION text,CODE\n lea.auto payload,a0\npayload:\n rts\n",
        "68080",
        true,
    )
    .unwrap();
    assert_eq!(&code_payload(&near)[..6], [0x41, 0xfa, 0, 2, 0x4e, 0x75]);
    assert!(!near.windows(4).any(|w| w == [0, 0, 3, 0xec]));
    let far = assemble(
        " SECTION text,CODE\n lea.auto payload,a0\n rts\n SECTION values,DATA\npayload:\n dc.l 0\n",
        "68080",
        true,
    )
    .unwrap();
    assert_eq!(
        &code_payload(&far)[..8],
        [0x41, 0xf9, 0, 0, 0, 0, 0x4e, 0x75]
    );
    let reloc = far.windows(4).position(|w| w == [0, 0, 3, 0xec]).unwrap();
    assert_eq!(
        &far[reloc + 4..reloc + 20],
        [0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 2, 0, 0, 0, 0]
    );
}

#[test]
fn preset_selects_extended_explicit_short_without_changing_manual_aliases() {
    for op in ["beq", "beq.b", "beq.s"] {
        let source = format!(" {op} done\n .fill byte,200,0\ndone:\n rts\n");
        let bytes = assemble_options(
            &source,
            "68080",
            false,
            &["--syntax-optimizations", "vasm-speed"],
        )
        .unwrap();
        assert_eq!(&bytes[..2], [0x67, 0x49]);
    }
    let source = " beq done\n .fill byte,200,0\ndone:\n rts\n";
    assert_eq!(
        &assemble_options(source, "68080", false, &[]).unwrap()[..4],
        [0x67, 0, 0, 202]
    );
    assert!(
        assemble_options(source, "68080", false, &["--syntax-alias", "SHORT_BEQ=BEQ"]).is_err()
    );
    assert!(assemble(" lea.autoshort next,a0\nnext:\n", "68080", false).is_err());
}

#[test]
fn lea_forward_signed_word_boundary_matches_reference_selection() {
    // Vasm retains absolute-long at gap32764: its current-layout target is
    // 32770, so displacement32768 cannot use a signed word. It does not
    // hypothesize shrinking this LEA to make that displacement fit.
    for (gap, expected) in [
        (32762, vec![0x41, 0xfa, 0x7f, 0xfc]),
        (32764, vec![0x41, 0xf9, 0, 0, 0x80, 2]),
    ] {
        let source = format!(" lea.auto end,a0\n .fill byte,{gap},0\nend:\n .long 0\n");
        let bytes = assemble(&source, "68080", false).unwrap();
        assert_eq!(&bytes[..expected.len()], expected);
    }
}
