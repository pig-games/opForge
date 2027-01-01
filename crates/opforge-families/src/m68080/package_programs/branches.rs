// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Apollo byte branches and branch choices for the opt-in source adapter. Class zero permits
//! widening, class one accepts ordinary and extended short forms, and class
//! two substitutes an ordinary byte or word branch for a relocatable jump.
use super::*;
use crate::m68k::package_programs::{BRANCH_OPCODE_BASES, FIXUP_ABSOLUTE_LONG};
use package::{
    compile_branch_program, BranchCandidateSpec, BranchProgramSpec,
    MODE_SELECTOR_PLAN_SEMANTIC_BRANCH_PREFIX,
};

const SHORT: &str = "fix.m68080.short";
const EXTENDED: &str = "fix.m68080.extended-short";
const PROGRAM: &str = "branch.m68080.auto";
const ALIGN: &str = "scalar.branch-aligned";

// INT 236–247. Compute d from the PC after the opcode. Bit 0 selects the
// extended range, except for $FF (long). $00 is the word marker.
pub(super) fn short_programs(
    owner: &ScopedOwner,
) -> Result<Vec<SemanticProgramDescriptor>, OpcpuCodecError> {
    [
        (SHORT, 2, [(-128, -2, 0), (2, 126, 0)]),
        (EXTENDED, 1, [(-256, -132, 129), (128, 254, -127)]),
    ]
    .into_iter()
    .map(|(id, placeholder, ranges)| {
        let mappings = ranges
            .into_iter()
            .map(|(min, max, adjustment)| FixupRangeMapping {
                min,
                max,
                adjustment,
            })
            .collect();
        Ok(SemanticProgramDescriptor {
            owner: owner.clone(),
            id: id.into(),
            kind: SemanticProgramKind::Fixup,
            program: compile_fixup_program(&[FixupEncodingStep {
                input: 0,
                width: 1,
                endian: EncodingEndian::Big,
                base: FixupBase::Position {
                    adjustment: 2,
                    target_references_only: false,
                },
                range: FixupRange::Signed,
                unresolved: UnresolvedValuePolicy::Placeholder(placeholder),
                relocation: PortableRelocationKind::None,
                transform: Some(FixupTransform::RangeMap {
                    alignment: 2,
                    mappings,
                }),
            }])?,
        })
    })
    .collect()
}

pub(super) fn short_forms(extended: bool) -> impl Iterator<Item = (String, u8)> {
    let suffixes = if extended { ["S+", "B+"] } else { ["S", "B"] };
    BRANCH_OPCODE_BASES.iter().flat_map(move |&(name, opcode)| {
        suffixes.map(|suffix| (format!("{name}.{suffix}"), opcode))
    })
}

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

fn choices() -> impl Iterator<Item = (String, u8, u8)> {
    BRANCH_OPCODE_BASES
        .iter()
        .flat_map(|&(root, opcode)| {
            [("MOTA", 0), ("MOTS", 1)]
                .into_iter()
                .map(move |(suffix, class)| (format!("{root}.{suffix}"), opcode, class))
        })
        .chain([("JSR.MOTJ".into(), 0x61, 2), ("JMP.MOTJ".into(), 0x60, 2)])
}

pub(super) fn forms() -> impl Iterator<Item = String> {
    choices().map(|(name, _, _)| name).chain(
        short_forms(false)
            .chain(short_forms(true))
            .map(|(name, _)| name),
    )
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
    for (extended, fixup, diagnostic) in [
        (false, SHORT, DIAG_SHORT_DISPLACEMENT),
        (true, EXTENDED, DIAG_EXTENDED_SHORT_DISPLACEMENT),
    ] {
        result.extend(short_forms(extended).map(|(mnemonic, opcode)| ModeSelectorDescriptor {
            owner: owner.clone(),
            mnemonic,
            shape_key: "direct".into(),
            mode_key: "semantic".into(),
            operand_plan: format!(
                "{MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX}encode:{PARAM_SCALAR_BYTE}@literal:{opcode};fixup:{fixup}@expr0{MODE_SELECTOR_PLAN_DIAGNOSTIC_SEPARATOR}{diagnostic}"
            ),
            priority: 0,
            unstable_widen: false,
            width_rank: 0,
        }));
    }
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
