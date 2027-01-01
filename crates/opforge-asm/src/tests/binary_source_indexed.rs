//! Package-defined tuple projections and semantic sequences over packed operands.
use super::*;
use crate::native_runtime_package::inspect;

const BODY: &str = r#"tst.b 0(a0,d3.w)
move.b d0,0(a0,d1.l)
cmpi.b #13,-1(a1,d0.l)
move.w 0(a0,d2.w),d3
move.l 0(a1,d2.l),d4
tst.w 0(a1,a2.w)
lea 0(a0,d2.w),a3
cmp.l 0(a1,d3.l),d4
andi.w #$7fff,0(a0,d1.w)
ori.w #1,0(a1,d2.l)
move.b #1,0(a0,d6.l)
clr.b 0(a0,d6.l)
tst.b (a0,d0.l)
tst.b -128(a2,d7.w)
tst.b 127(a3,a6.l)
"#;

fn source(repetitions: usize) -> String {
    format!(
        ".cpu m68020\n.org 0\n{}\n.end\n",
        BODY.lines()
            .map(|line| format!(" {line}\n"))
            .collect::<String>()
            .repeat(repetitions)
    )
}

fn oracle(source: &str) -> Vec<u8> {
    let (entries, diagnostics) =
        assemble_source_entries_with_runtime_mode(&source.lines().collect::<Vec<_>>(), true)
            .expect("live package-backed Rust oracle");
    assert!(diagnostics.is_empty(), "{diagnostics:?}\n{source}");
    entries.into_iter().map(|(_, byte)| byte).collect()
}

#[test]
fn binary_indexed_rust_oracle() {
    let bytes = oracle(&source(1));
    assert_eq!(
        &bytes[..14],
        [0x4a, 0x30, 0x30, 0, 0x11, 0x80, 0x18, 0, 0x0c, 0x31, 0, 13, 0x08, 0xff]
    );
    assert_eq!(oracle(&source(24)), bytes.repeat(24));
}

fn register_pair_source() -> String {
    ".cpu m68020\n.org 0\n move.b (a3,d4),d5\n move.w (a3,d4),d5\n move.l (a3,d4),d5\n.end\n".into()
}

#[test]
fn binary_indexed_register_pairs_match_explicit_zero_oracle() {
    let pair = oracle(&register_pair_source());
    let explicit = oracle(".cpu m68020\n.org 0\n move.b 0(a3,d4.w),d5\n move.w 0(a3,d4.w),d5\n move.l 0(a3,d4.w),d5\n.end\n");
    assert_eq!(pair, explicit);
    assert_eq!(&pair[4..8], [0x3a, 0x33, 0x40, 0]);
}

const IDENTITY_FORMS: &[(&str, &str)] = &[
    ("move.b (a0,d1.w*1),d0", "move.b 0(a0,d1.w),d0"),
    ("move.w (a0,d1.l*1),d0", "move.w 0(a0,d1.l),d0"),
    // Rust accepts this identity alias, but its ordinary displacement spelling
    // has no portable recipe. Compare the live alias with the known encoding.
    ("move.l (a0,a1.w*1),d0", ".byte $20,$30,$90,0"),
    ("move.w (pc,d2.w*1),d3", "move.w 0(pc,d2.w),d3"),
    ("move.w 4(a0,d1.l*1),d0", "move.w 4(a0,d1.l),d0"),
    ("move.w (a0,d1.w*ONE),d0", "move.w 0(a0,d1.w),d0"),
    ("move.w (a0,d1.w*(1+0)),d0", "move.w 0(a0,d1.w),d0"),
];

fn identity_source(alias: bool) -> String {
    format!(
        ".cpu m68020\n.org 0\nONE = 1\n{}\n.end\n",
        IDENTITY_FORMS
            .iter()
            .map(|(scaled, explicit)| format!(" {}", if alias { *scaled } else { *explicit }))
            .collect::<Vec<_>>()
            .join("\n")
    )
}

#[test]
fn binary_indexed_identity_alias_oracles() {
    for (scaled, explicit) in IDENTITY_FORMS {
        let prefix = ".cpu m68020\n.org 0\nONE = 1\n";
        assert_eq!(
            oracle(&format!("{prefix} {scaled}\n.end\n")),
            oracle(&format!("{prefix} {explicit}\n.end\n")),
            "{scaled}"
        );
    }
    assert_eq!(
        oracle(&identity_source(true)),
        oracle(&identity_source(false))
    );
}

#[test]
#[ignore = "requires configured FS-UAE; package-selected binary identity projection"]
fn binary_indexed_identity_alias_fs_uae() {
    native_source(identity_source(true));
}

const IDENTITY_REJECTIONS: &[&str] = &[
    "move.w (a0,d1.w*0),d0",
    "move.w (a0,d1.b*1),d0",
    "move.w (a0,1*d1.w),d0",
    "move.w (a0,ONE*d1.w),d0",
    "move.w (a0,d1.w*4294967297),d0",
    "move.w (a0,d1.w*1*1),d0",
];

fn identity_rejection_source(body: &str) -> String {
    format!(".cpu m68020\nONE = 1\n {body}\n.end\n")
}

#[test]
fn binary_indexed_identity_rejection_oracles() {
    for body in IDENTITY_REJECTIONS {
        let source = identity_rejection_source(body);
        let result =
            assemble_source_entries_with_runtime_mode(&source.lines().collect::<Vec<_>>(), true);
        assert!(
            !matches!(result, Ok((_, ref diagnostics)) if diagnostics.is_empty()),
            "Rust accepted {body}"
        );
    }
}

#[test]
#[ignore = "requires configured FS-UAE; invalid factor/qualifier must not flatten"]
fn binary_indexed_identity_rejections_fs_uae() {
    for body in IDENTITY_REJECTIONS {
        let source = identity_rejection_source(body);
        let result =
            assemble_source_entries_with_runtime_mode(&source.lines().collect::<Vec<_>>(), true);
        assert!(
            !matches!(result, Ok((_, ref diagnostics)) if diagnostics.is_empty()),
            "Rust accepted {body}"
        );
        eprintln!("IDENTITY_REJECTION {body}");
        compact_rejection(&source);
    }
}

#[test]
#[ignore = "requires configured FS-UAE; package-owned register-first tuple projections"]
fn binary_indexed_register_pairs_fs_uae() {
    native_source(register_pair_source());
}

#[test]
#[ignore = "requires configured FS-UAE; shared tuple changes preserve MOS wrapper recipes"]
fn binary_indexed_mos_wrappers_fs_uae() {
    let source = ".cpu 6502\n.org 0\n lda ($20,x)\n lda ($20),y\n lda $20,x\n.end\n";
    assert_eq!(oracle(source), [0xa1, 0x20, 0xb1, 0x20, 0xb5, 0x20]);
    assert_binary_source(source.into(), "6502".into());
}

#[test]
#[ignore = "requires configured FS-UAE; invalid register-first tuple class and arity"]
fn binary_indexed_pair_rejections_fs_uae() {
    for body in ["move.w (d3,d4),d5", "move.w (a3,d4,d5),d5"] {
        let source = format!(".cpu m68020\n {body}\n.end\n");
        let result =
            assemble_source_entries_with_runtime_mode(&source.lines().collect::<Vec<_>>(), true);
        assert!(
            !matches!(result, Ok((_, ref diagnostics)) if diagnostics.is_empty()),
            "Rust accepted {body}"
        );
        compact_rejection(&source);
    }
}

#[test]
fn binary_indexed_rejection_oracles() {
    for body in [
        "tst.b 0(d0,d1.w)",
        "tst.b 0(a0,d1.b)",
        "cmpi.b #13,128(a0,d1.w)",
    ] {
        let source = format!(".cpu m68020\n {body}\n.end\n");
        let result =
            assemble_source_entries_with_runtime_mode(&source.lines().collect::<Vec<_>>(), true);
        assert!(
            !matches!(result, Ok((_, ref diagnostics)) if diagnostics.is_empty()),
            "accepted {body}"
        );
    }
}

fn native_source(source: String) {
    let expected = oracle(&source);
    let core = RuntimeModelCore::from_registry(&default_registry()).unwrap();
    let resolved = core.resolve_pipeline("m68020", None).unwrap();
    let package = prepare_package(&core, &resolved).unwrap();
    let outcome = crate::fs_uae_smoke::run_compact_cli_from_env(
        &workspace_root(),
        &package,
        source.as_bytes(),
        Some(&expected),
    )
    .expect("fresh indexed operand parity");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required");
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].success && runs[0].protocol_completed);
    let image = &runs[0].captured_artifacts[&PathBuf::from("Work/build/opforge")];
    eprintln!("COMPACT_INDEXED source_bytes={} output_bytes={} package_bytes={} image_bytes={} linked_reserved_bytes={} seconds={:?}", source.len(), expected.len(),package.len(),image.len(),hunk::allocation(image).unwrap().total(),runs[0].start_to_done_host_seconds);
}

#[test]
#[ignore = "requires configured FS-UAE; package-driven indexed operand forms"]
fn binary_indexed_native_parity_fs_uae() {
    native_source(source(1));
}

#[test]
#[ignore = "requires configured FS-UAE; repeated representative indexed workload"]
fn binary_indexed_workload_fs_uae() {
    native_source(source(24));
}

#[test]
#[ignore = "requires configured FS-UAE; invalid indexed base register"]
fn binary_indexed_bad_base_fs_uae() {
    compact_rejection(".cpu m68020\n tst.b 0(d0,d1.w)\n.end\n");
}

#[test]
#[ignore = "requires configured FS-UAE; indexed displacement outside package range"]
fn binary_indexed_bad_range_fs_uae() {
    compact_rejection(".cpu m68020\n cmpi.b #13,128(a0,d1.w)\n.end\n");
}

#[test]
#[ignore = "requires configured FS-UAE; signed tuple versus immediate sequence"]
fn binary_indexed_signed_sequence_fs_uae() {
    native_source(
        ".cpu m68020\n tst.b -1(a1,d0.l)\n cmpi.b #13,0(a1,d0.l)\n cmpi.b #13,-1(a1,d0.l)\n.end\n"
            .into(),
    );
}

#[test]
fn binary_indexed_movea_rust_oracle() {
    let source = ".cpu m68020\n.org 0\n movea.l 0(a1,d0.w),a1\n.end\n";
    assert_eq!(oracle(source), [0x22, 0x71, 0x00, 0x00]);
}

#[test]
#[ignore = "requires configured FS-UAE; indexed MOVEA source"]
fn binary_indexed_movea_native_parity_fs_uae() {
    native_source(".cpu m68020\n.org 0\n movea.l 0(a1,d0.w),a1\n.end\n".into());
}

fn pc_dispatch_source() -> String {
    ".cpu m68020\n.org 0\nentry: lea dispatchTable(pc),a1\n rts\ndispatchTable: .long entry\n.end\n"
        .into()
}

#[test]
fn binary_pc_dispatch_lea_rust_oracle() {
    assert_eq!(
        oracle(&pc_dispatch_source()),
        [0x43, 0xfa, 0, 4, 0x4e, 0x75, 0, 0, 0, 0]
    );
}

#[test]
fn binary_pc_offset_rust_oracles() {
    for source in [
        ".cpu m68020\n.org 0\n lea 4(pc),a1\n.end\n",
        ".cpu m68020\n.org 0\nOFFSET = 4\n lea OFFSET(pc),a1\n.end\n",
    ] {
        assert_eq!(oracle(source), [0x43, 0xfa, 0, 4]);
    }
}

// dispatchTable is at offset 6. The LEA extension is at offset 2.
// One address plus a constant retains its identity at either origin.
const PC_ADDENDS: &[(u16, i32, u16)] = &[
    (0, 2, 6),
    (0x1000, 2, 6),
    (0x1000, -2, 2),
    (0x1000, 32763, 0x7fff),
    (0x1000, -32772, 0x8000),
];
const OUT_OF_RANGE_ADDENDS: [i32; 2] = [32764, -32773];

fn pc_addend_source(origin: u16, addend: i32) -> String {
    format!(
        ".cpu m68020\n.org {origin}\nentry: lea dispatchTable{addend:+}(pc),a1\n rts\ndispatchTable: .long entry\n.end\n"
    )
}

#[test]
fn binary_pc_compound_target_oracles() {
    for &(origin, addend, displacement) in PC_ADDENDS {
        let [hi, lo] = displacement.to_be_bytes();
        let [base_hi, base_lo] = origin.to_be_bytes();
        assert_eq!(
            oracle(&pc_addend_source(origin, addend)),
            [0x43, 0xfa, hi, lo, 0x4e, 0x75, 0, 0, base_hi, base_lo]
        );
    }
    for addend in OUT_OF_RANGE_ADDENDS {
        let source = pc_addend_source(0x1000, addend);
        let result =
            assemble_source_entries_with_runtime_mode(&source.lines().collect::<Vec<_>>(), true);
        assert!(
            !matches!(result, Ok((_, ref errors)) if errors.is_empty()),
            "{source}"
        );
    }
}

#[test]
#[ignore = "requires configured FS-UAE; PC-relative addends and signed range checks"]
fn binary_pc_compound_target_barrier_fs_uae() {
    // The original +2 control once required a rejection because the
    // label identity was lost. Demand the complete byte stream now.
    for &(origin, addend, _) in PC_ADDENDS {
        native_source(pc_addend_source(origin, addend));
    }
    for addend in OUT_OF_RANGE_ADDENDS {
        compact_rejection(&pc_addend_source(0x1000, addend));
    }
}

#[test]
fn binary_pc_dispatch_lea_has_executable_package_row() {
    let core = RuntimeModelCore::from_registry(&default_registry()).unwrap();
    let resolved = core.resolve_pipeline("m68020", None).unwrap();
    let numeric =
        vm::binary_source_package::BinarySourcePackage::prepare(&core, &resolved).unwrap();
    let wire = prepare_package(&core, &resolved).unwrap();
    let offset = u32::from_be_bytes(wire[16..20].try_into().unwrap()) as usize;
    let rows = numeric.candidates.iter().enumerate().filter(|(_, candidate)| {
        numeric.names[usize::from(candidate.mnemonic)] == "lea"
            && numeric.names[usize::from(candidate.shape)] == "direct_register"
            && matches!(&candidate.recipe, vm::binary_source_package::CandidateRecipe::SemanticSequence { stages }
                if stages.iter().any(|stage| stage.fixup && stage.inputs.contains(&vm::binary_source_package::Projection::TupleValue { operand: 0, item: 0 })))
    }).collect::<Vec<_>>();
    assert_eq!(rows.len(), 1);
    let count = u32::from_be_bytes(wire[20..24].try_into().unwrap()) as usize;
    assert!(
        (0..count).any(|index| {
            let row = offset + index * crate::native_runtime_package::ROW;
            u16::from_be_bytes(wire[row..row + 2].try_into().unwrap()) == rows[0].1.mnemonic
                && inspect::detail_word(&wire, row, 0).unwrap() == rows[0].1.priority
                && wire[row + 3] == 6
                && wire[row + 5] == 9
        }),
        "PC LEA must have an executable sequence row"
    );
}

#[test]
#[ignore = "requires configured FS-UAE; forward PC-relative LEA and dispatch table"]
fn binary_pc_dispatch_lea_native_parity_fs_uae() {
    native_source(pc_dispatch_source());
}

fn compact_rejection(source: &str) {
    let core = RuntimeModelCore::from_registry(&default_registry()).unwrap();
    let resolved = core.resolve_pipeline("m68020", None).unwrap();
    let package = prepare_package(&core, &resolved).unwrap();
    let outcome = crate::fs_uae_smoke::run_compact_cli_files_from_env(
        &workspace_root(),
        &package,
        &[("input.asm", source.as_bytes())],
        &[],
        &[],
        None,
        false,
    )
    .expect("fresh compact CLI rejection");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required");
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].protocol_completed);
    assert_eq!(runs[0].exit_code, Some(20));
    assert!(runs[0]
        .stdout
        .contains("binary source: unsupported or invalid input"));
}
