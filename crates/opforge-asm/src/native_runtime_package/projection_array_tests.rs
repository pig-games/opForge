use super::*;

fn candidate(inputs: Vec<Projection>) -> NumericCandidate {
    NumericCandidate {
        state_guard: 0,
        mnemonic: 0,
        qualifier: None,
        shape: 1,
        mode: 2,
        owner_rank: 0,
        priority: 0,
        width_rank: 0,
        unstable_widen: false,
        member_excluded: 0,
        known_name_excluded: Vec::new(),
        roles: inputs.clone(),
        value_diagnostics: None,
        structural_diagnostic: None,
        recipe: CandidateRecipe::SemanticInputs { program: 7, inputs },
    }
}

fn programs() -> Programs<'static> {
    let mut programs = Programs::default();
    programs
        .add(
            PROGRAM_TABLE,
            &[vm::bytecode::OP_EMIT_OPERAND, 0, vm::bytecode::OP_END],
        )
        .unwrap();
    programs
        .add(SemanticProgramKind::Encoding as u16, &[0xff])
        .unwrap();
    programs.tables.insert((0, None, 2), 0);
    programs.semantics.insert(7, 1);
    programs
}

fn offset(bytes: &[u8], at: usize) -> usize {
    u32::from_be_bytes(bytes[at..at + 4].try_into().unwrap()) as usize
}

#[test]
fn roles_execution_and_sequence_stages_share_finalized_ordered_arrays() {
    let names = vec!["instruction".into(), "direct_register".into()];
    let programs = programs();
    let inputs = vec![
        Projection::Expression(0),
        Projection::Register {
            operand: 1,
            class: 3,
        },
    ];
    let candidate = candidate(inputs.clone());
    let mut wire = vec![0; ROW * 2];
    let mut arrays = ProjectionArrays::default();
    for row in [0, ROW] {
        write_candidate(&mut wire, row, &candidate, &names, &programs, &mut arrays).unwrap();
        assert_eq!(wire[row + 5], 4);
        assert_eq!(offset(&wire, row + 12), ROW * 2);
        assert_eq!(offset(&wire, row + ROLE_INPUTS), ROW * 2);
    }
    let sequence_start = wire.len();
    let stages = vec![
        SemanticStage {
            program: Some(7),
            fixup: false,
            inputs: inputs.clone(),
        },
        SemanticStage {
            program: Some(7),
            fixup: false,
            inputs,
        },
    ];
    assert_eq!(
        write_sequence(&mut wire, &stages, &programs, &mut arrays).unwrap(),
        Some(sequence_start as u32)
    );
    for stage in [sequence_start, sequence_start + 12] {
        assert_eq!(offset(&wire, stage + 8), ROW * 2);
    }
    assert_eq!(
        wire.len(),
        sequence_start + 24,
        "only stage descriptors are new"
    );
    assert_eq!(arrays.0.len(), 1);

    let mut reversed = candidate.clone();
    reversed.roles.reverse();
    write_roles(&mut wire, 0, &reversed.roles, &programs, &mut arrays).unwrap();
    let reversed_offset = offset(&wire, ROLE_INPUTS);
    assert_ne!(reversed_offset, ROW * 2, "array order is part of identity");
    assert_eq!(
        &wire[reversed_offset..reversed_offset + 12],
        &wire[ROW * 2 + 12..ROW * 2 + 24]
    );
}

#[test]
fn rejected_arrays_and_sequences_never_publish_offsets() {
    let names = vec!["instruction".into(), "direct_register".into()];
    let programs = programs();
    let mut wire = vec![0; ROW];
    let mut arrays = ProjectionArrays::default();
    let rejected = candidate(vec![Projection::Expression(0), Projection::Expression(3)]);
    write_candidate(&mut wire, 0, &rejected, &names, &programs, &mut arrays).unwrap();
    assert_eq!(wire[5], 6);
    assert_eq!(offset(&wire, 12), 0);
    assert_eq!(offset(&wire, ROLE_INPUTS), 0);
    assert_eq!(wire.len(), ROW);
    assert!(arrays.0.is_empty());

    let valid = candidate(vec![Projection::Expression(0)]);
    write_candidate(&mut wire, 0, &valid, &names, &programs, &mut arrays).unwrap();
    let original = wire.clone();
    let original_arrays = arrays.0.clone();
    let matched = SemanticStage {
        program: None,
        fixup: false,
        inputs: vec![Projection::Constant(321)],
    };
    for stages in [
        vec![matched.clone()], // A match-only sequence is not executable.
        vec![
            matched.clone(),
            SemanticStage {
                program: Some(99),
                ..matched.clone()
            },
        ],
        vec![
            matched.clone(),
            SemanticStage {
                program: Some(7),
                fixup: false,
                inputs: vec![Projection::Expression(0), Projection::Expression(3)],
            },
        ],
    ] {
        assert_eq!(
            write_sequence(&mut wire, &stages, &programs, &mut arrays).unwrap(),
            None
        );
        assert_eq!(wire, original);
        assert_eq!(arrays.0, original_arrays);
    }
    let stages = [SemanticStage {
        program: Some(7),
        ..matched
    }];
    let start = wire.len();
    write_sequence(&mut wire, &stages, &programs, &mut arrays)
        .unwrap()
        .unwrap();
    let input = offset(&wire, start + 8);
    assert_eq!(input, start + 12, "rejected staging left no stale offset");
    assert_eq!(&wire[input + 4..input + 8], &321i32.to_be_bytes());
}

#[test]
fn branch_identity_flags_are_finalized_before_sharing() {
    let names = vec!["instruction".into(), "direct_register".into()];
    let programs = programs();
    let inputs = vec![Projection::Constant(8), Projection::Expression(0)];
    let ordinary = candidate(inputs.clone());
    let mut branch = ordinary.clone();
    branch.recipe = CandidateRecipe::SemanticBranch { program: 7, inputs };
    let mut wire = vec![0; ROW * 2];
    let mut arrays = ProjectionArrays::default();
    write_candidate(&mut wire, 0, &ordinary, &names, &programs, &mut arrays).unwrap();
    let scalar = offset(&wire, 12);
    let scalar_bytes = wire[scalar..scalar + 24].to_vec();
    write_candidate(&mut wire, ROW, &branch, &names, &programs, &mut arrays).unwrap();
    let affine = offset(&wire, ROW + 12);
    assert_eq!(wire[ROW + 5], 5);
    assert_ne!(scalar, affine);
    assert_eq!(offset(&wire, ROW + ROLE_INPUTS), scalar);
    assert_eq!(&wire[scalar..scalar + 24], scalar_bytes);
    assert_eq!(&wire[affine..affine + 22], &scalar_bytes[..22]);
    assert_eq!(
        &wire[affine + 22..affine + 24],
        &SCALAR_ADDRESS_IDENTITY.to_be_bytes()
    );
}
