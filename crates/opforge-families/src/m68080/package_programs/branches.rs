// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Apollo branch choices for the opt-in source adapter. Class zero permits
//! widening, class one accepts ordinary and extended short forms, and class
//! two substitutes an ordinary byte or word branch for a relocatable jump.
use super::*;
use crate::m68k::package_programs::FIXUP_ABSOLUTE_LONG;
use package::{
    compile_branch_program, BranchCandidateSpec, BranchProgramSpec,
    MODE_SELECTOR_PLAN_SEMANTIC_BRANCH_PREFIX,
};

const PROGRAM: &str = "branch.m68080.auto";
const ALIGN: &str = "scalar.branch-aligned";

pub(super) fn program(owner: &ScopedOwner) -> Result<SemanticProgramDescriptor, OpcpuCodecError> {
    let candidate = |id, width, suffix: &[u8], adjustment, reserved: &[i32]| BranchCandidateSpec {
        id,
        automatic_classes: match id {
            0 => 0b111,
            1 | 2 => 0b011,
            3 => 0b101,
            _ => 0b001,
        },
        opcode_override: None,
        suffix: suffix.to_vec(),
        displacement_width: width,
        endian: EncodingEndian::Big,
        position_adjustment: adjustment,
        unresolved_placeholder: 2,
        reserved_values: reserved.to_vec(),
    };
    Ok(SemanticProgramDescriptor {
        owner: owner.clone(),
        id: PROGRAM.to_string(),
        kind: SemanticProgramKind::Branch,
        program: compile_branch_program(&BranchProgramSpec {
            opcode_input: 0,
            target_input: 0,
            unresolved_candidate: 0,
            project_provisional_target: true,
            candidates: vec![
                candidate(0, 1, &[], 2, &[0]),
                // For d = target - (pc + 2), the extended encodings are
                // d - 127 and d + 129. Exclude d = 0 and the long marker.
                candidate(1, 1, &[], 129, &[-127]),
                candidate(2, 1, &[], -127, &[-1]),
                candidate(3, 2, &[0], 2, &[]),
                candidate(4, 4, &[0xff], 2, &[]),
            ],
        })?,
    })
}

pub(super) fn alignment(owner: &ScopedOwner) -> Result<ValueProgramDescriptor, OpcpuCodecError> {
    Ok(ValueProgramDescriptor {
        owner: owner.clone(),
        id: ALIGN.to_string(),
        opcode_version: VALUE_VM_OPCODE_VERSION_V1,
        program: compile_value_program(
            ValueProgramSource::Input(0),
            &[ValueConstraint::Aligned(2)],
        )?,
    })
}

fn choices() -> impl Iterator<Item = (String, u32, u8)> {
    EXTENDED_SHORT_BRANCHES
        .iter()
        .flat_map(|&(name, opcode)| {
            let root = name.trim_end_matches(".S+");
            [("MOTA", 0), ("MOTS", 1)]
                .into_iter()
                .map(move |(suffix, class)| (format!("{root}.{suffix}"), opcode, class))
        })
        .chain([("JSR.MOTJ".into(), 0x61, 2), ("JMP.MOTJ".into(), 0x60, 2)])
}

pub(super) fn forms() -> impl Iterator<Item = String> {
    choices().map(|(name, _, _)| name)
}

pub(super) fn selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let mut result = choices().map(|(mnemonic, opcode, class)| ModeSelectorDescriptor {
        owner: owner.clone(),
        mnemonic,
        shape_key: "direct".to_string(),
        mode_key: "semantic".to_string(),
        operand_plan: format!(
            "{MODE_SELECTOR_PLAN_SEMANTIC_BRANCH_PREFIX}{PROGRAM}{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}{opcode},{MODE_SELECTOR_PLAN_REQUIRED_VALUE_PROGRAM_PREFIX}{ALIGN}:expr0,auto,{class}"
        ),
        priority: 0,
        unstable_widen: class == 2,
        width_rank: 0,
    }).collect::<Vec<_>>();
    // Only the jump selectors offer an absolute fallback. A checked
    // branch competing with a wider row needs a same-section proof.
    for (name, opcode) in [("JSR.MOTJ", 0x4eb9), ("JMP.MOTJ", 0x4ef9)] {
        result.push(ModeSelectorDescriptor {
            owner: owner.clone(),
            mnemonic: name.into(),
            shape_key: "direct".into(),
            mode_key: "semantic".into(),
            operand_plan: format!(
                "{MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX}match:_@target:expr0;encode:{PARAM_SCALAR_WORD}@literal:{opcode};fixup:{FIXUP_ABSOLUTE_LONG}@target:expr0"
            ),
            priority: 1,
            unstable_widen: true,
            width_rank: 2,
        });
    }
    result
}
