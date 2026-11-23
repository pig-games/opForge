use types::operand_surface::*;

#[test]
fn operand_surface_native_layout_matches() {
    let native = include_str!("../../../native/motorola68000/amigaos/vm/prvm/abi.asm");
    for (name, value) in [
        ("PRVM_ENTRY_KIND_OPERAND_SURFACE", ENTRY as usize),
        ("PRVM_RESULT_OPERAND_SURFACE", RESULT_KIND as usize),
        ("PRVM_OPERAND_SURFACE_REQUEST_SIZE", REQUEST_BYTES),
        ("PRVM_OPERAND_SURFACE_FRAME_MNEMONIC", REQUEST_MNEMONIC),
        ("PRVM_OPERAND_SURFACE_FRAME_QUALIFIER", REQUEST_QUALIFIER),
        ("PRVM_OPERAND_SURFACE_FRAME_OPERAND", REQUEST_OPERAND),
        ("PRVM_OPERAND_SURFACE_FRAME_RESERVED", REQUEST_RESERVED),
        ("PRVM_OPERAND_SURFACE_ROW_SIZE", ROW_BYTES),
        ("PRVM_OPERAND_SURFACE_PLAN_BASE_SIZE", PLAN_BASE_BYTES),
        ("PRVM_OPERAND_SURFACE_MAX_ROWS", MAX_ROWS),
        ("PRVM_OPERAND_SURFACE_MAX_TOKENS", MAX_TOKENS),
    ] {
        assert!(
            native
                .lines()
                .any(|line| line.trim() == format!("{name} = {value}")),
            "{name}"
        );
    }
    assert!(native.contains("PRVM_OP_OPERAND_SURFACE = $aa"));
}
