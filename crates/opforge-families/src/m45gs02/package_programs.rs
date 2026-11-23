// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Package recipes for the 45GS02 adaptive relative branches.

use crate::families::mos6502::AddressMode;
use package::{
    compile_branch_program, BranchCandidateSpec, BranchProgramSpec, EncodingEndian,
    ModeSelectorDescriptor, OpcpuCodecError, SemanticProgramDescriptor, SemanticProgramKind,
    VmProgramDescriptor, MODE_SELECTOR_PLAN_SEMANTIC_BRANCH_PREFIX, SEMANTIC_VM_OP_EMIT_OPERAND,
    SEMANTIC_VM_OP_END,
};
use types::hierarchy::ScopedOwner;

use super::instructions::{lookup_instruction, CPU_INSTRUCTION_TABLE};

pub fn append_adaptive_branches(
    tables: &mut Vec<VmProgramDescriptor>,
    selectors: &mut Vec<ModeSelectorDescriptor>,
    programs: &mut Vec<SemanticProgramDescriptor>,
) -> Result<(), OpcpuCodecError> {
    let owner = ScopedOwner::Cpu(super::module::CPU_ID.as_str().to_owned());
    let candidate = |id, width, position_adjustment, opcode_override| BranchCandidateSpec {
        id,
        automatic_classes: 1,
        opcode_override,
        suffix: Vec::new(),
        displacement_width: width,
        endian: EncodingEndian::Little,
        position_adjustment,
        unresolved_placeholder: 0,
        reserved_values: Vec::new(),
    };

    for short in CPU_INSTRUCTION_TABLE
        .iter()
        .filter(|entry| entry.mode == AddressMode::Relative)
    {
        let Some(long) = lookup_instruction(short.mnemonic, AddressMode::RelativeLong) else {
            continue;
        };
        let mnemonic = short.mnemonic;
        // The adaptive program owns both widths during layout. The table
        // entries still serve callers that already have resolved operands.
        selectors.retain(|selector| {
            selector.owner != owner
                || !selector.mnemonic.eq_ignore_ascii_case(mnemonic)
                || selector.shape_key != "direct"
                || !matches!(selector.mode_key.as_str(), "Relative" | "RelativeLong")
        });
        let id = format!("branch.relative.{}", mnemonic.to_ascii_lowercase());
        programs.push(SemanticProgramDescriptor {
            owner: owner.clone(),
            id: id.clone(),
            kind: SemanticProgramKind::Branch,
            program: compile_branch_program(&BranchProgramSpec {
                opcode_input: 0,
                target_input: 0,
                unresolved_candidate: 1,
                project_provisional_target: true,
                candidates: vec![
                    candidate(0, 1, 2, None),
                    candidate(1, 2, 3, Some(long.opcode)),
                ],
            })?,
        });
        tables.push(VmProgramDescriptor {
            owner: owner.clone(),
            mnemonic: mnemonic.to_owned(),
            mode_key: "semantic".into(),
            program: vec![SEMANTIC_VM_OP_EMIT_OPERAND, 0, SEMANTIC_VM_OP_END],
        });
        selectors.push(ModeSelectorDescriptor {
            owner: owner.clone(),
            mnemonic: mnemonic.to_owned(),
            shape_key: "direct".into(),
            mode_key: "semantic".into(),
            operand_plan: format!(
                "{MODE_SELECTOR_PLAN_SEMANTIC_BRANCH_PREFIX}{id}@{},expr0,auto,0",
                short.opcode
            ),
            priority: 0,
            unstable_widen: true,
            width_rank: 0,
        });
    }
    Ok(())
}
