// SPDX-License-Identifier: GPL-3.0-or-later
//! Legacy FPU control-register transport, retained because no FC form exists.
use super::*;

pub(super) const CONTROL_CLASS: u16 = 11;
const CONTROL: &str = "enc.m68080.fpu-control-transfer";

pub(super) fn program(owner: &ScopedOwner) -> Result<SemanticProgramDescriptor, OpcpuCodecError> {
    let field = |input, shift, bits| EncodingFieldSpec {
        input,
        shift,
        bits,
        min: 0,
        max: (1 << bits) - 1,
    };
    Ok(SemanticProgramDescriptor {
        owner: owner.clone(),
        id: CONTROL.into(),
        kind: SemanticProgramKind::Encoding,
        program: compile_encoding_program(&[
            EncodingStep::InputFields {
                base_input: 0,
                width: 2,
                endian: EncodingEndian::Big,
                fields: vec![field(1, 0, 3)],
            },
            EncodingStep::InputFields {
                base_input: 2,
                width: 2,
                endian: EncodingEndian::Big,
                fields: vec![field(3, 10, 3)],
            },
        ])?,
    })
}

pub(super) fn selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let literal = MODE_SELECTOR_PLAN_LITERAL_PREFIX;
    let sep = MODE_SELECTOR_PLAN_INPUT_SEPARATOR;
    let seq = MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX;
    let mut selectors = Vec::new();
    for store in [false, true] {
        let (ea_slot, control_slot) = if store { (1, 0) } else { (0, 1) };
        let control = format!("reg{control_slot}.class{CONTROL_CLASS}");
        let second = if store { 0xa000 } else { 0x8000 };
        let mut add = |ea_shape: &str, ea_match: &str, mode: u16, ea_low: &str, extension: &str| {
            let shape = if store {
                format!("register_{ea_shape}")
            } else {
                format!("{ea_shape}_register")
            };
            selectors.push(ModeSelectorDescriptor {
                owner: owner.clone(), mnemonic: "FMOVE.L".into(), shape_key: shape, mode_key: "semantic".into(),
                operand_plan: format!("{seq}match:_{sep}{ea_match},{control};encode:{CONTROL}{sep}{literal}{},{ea_low},{literal}{second},{control}{extension}", 0xf200|mode),
                priority: 0, unstable_widen: false, width_rank: 0,
            });
        };
        let ea = format!("reg{ea_slot}.class0");
        add("register", &ea, 0, &ea, "");
        if !store {
            add(
                "immediate",
                "expr0",
                0x38,
                &format!("{literal}4"),
                &format!(";encode:{PARAM_SCALAR_LONG}{sep}expr0"),
            );
        }
        for ea in current_vector::memory_forms(ea_slot, store) {
            add("direct", &ea.matches, ea.mode, &ea.low, &ea.extension);
        }
    }
    selectors
}
