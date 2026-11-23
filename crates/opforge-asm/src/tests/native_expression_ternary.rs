//! Native scalar ternary-selection parity proofs.

use super::*;

const TERNARY_SOURCE: &[u8] = b".byte 0 ? $11 : $22\
\n.byte 7 ? $33 : $44\
\n.byte 0 ? 1 : 0 ? 2 : 3\
\n.byte 1 ? 0 ? 4 : 5 : 6\
\n.byte 0 || 1 ? 7 : 8\n";

fn rust_ternary_bytes() -> Vec<u8> {
    let text = std::str::from_utf8(TERNARY_SOURCE).expect("ternary fixture UTF-8");
    let mut lines = vec![".cpu 65c02"];
    lines.extend(text.lines());
    let (entries, diagnostics) = assemble_source_entries_with_runtime_mode(&lines, true)
        .expect("assemble Rust ternary authority");
    assert!(
        diagnostics.is_empty(),
        "Rust ternary diagnostics: {diagnostics:?}"
    );
    entries.into_iter().map(|(_, byte)| byte).collect()
}

#[test]
fn native_expression_ternary_rust_oracle() {
    // Proof level A. This proves live Rust true/false arm selection, nested
    // right associativity, and condition precedence. It does not prove native
    // runtime execution.
    assert_eq!(rust_ternary_bytes(), [0x22, 0x33, 0x03, 0x05, 0x07]);
}

#[test]
fn native_expression_ternary_runtime_contract() {
    // Level B: the single typed-cell selector tests both scalar words before
    // copying the selected arm's complete cell, including shape/provenance.
    // The record component and scalar harness provide the real-native proof.
    let runtime = normalize_tkpkg_fragment(
        &fs::read_to_string(
            workspace_root().join("native/motorola68000/amigaos/vm/exprvm/values_runtime.asm"),
        )
        .expect("read shared native ExprVM execution loop"),
    );
    assert!(source_contains_in_order(
        &runtime,
        &[
            "conditionReady",
            "LEA CELL_BYTES(A1), A2",
            "MOVE.L Cell.Low(A1), D0",
            "OR.L Cell.High(A1), D0",
            "BNE.W selected",
            "ADDA.L #CELL_BYTES, A2",
            "selected",
            "MOVE.L Cell.Low(A2), Cell.Low(A1)",
            "MOVE.L Cell.High(A2), Cell.High(A1)",
            "MOVE.L Cell.Kind(A2), Cell.Kind(A1)",
            "MOVE.L Cell.Provenance(A2), Cell.Provenance(A1)",
            "SUBQ.L #2, D7",
            "BRA.W next",
        ]
    ));
}
