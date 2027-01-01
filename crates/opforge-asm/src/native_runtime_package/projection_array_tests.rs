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

#[test]
fn native_record_limits_preserve_full_tables_and_reject_overwide_inputs() {
    assert_eq!(table_count(65535).unwrap(), 65535);
    assert!(table_count(65536).is_err());
    let names = vec!["instruction".into(), "direct_register".into()];
    let programs = programs();
    let mut tables = CandidateTables::default();
    let full = candidate(vec![Projection::Expression(0); PROJECTION_LIMIT]);
    let row = write_candidate(&full, &names, &programs, &mut tables).unwrap();
    assert_eq!((row.recipe, row.input_count, row.role_count), (4, 16, 16));
    let before = tables.clone();
    let oversized = candidate(vec![Projection::Expression(1); PROJECTION_LIMIT + 1]);
    let row = write_candidate(&oversized, &names, &programs, &mut tables).unwrap();
    assert_eq!((row.recipe, row.input_count, row.role_count), (6, 0, 0));
    assert_eq!(tables, before);
}

#[test]
fn rejected_shape_does_not_publish_an_unreachable_sequence() {
    let names = vec!["instruction".into(), "unknown_shape".into()];
    let mut rejected = candidate(vec![]);
    rejected.recipe = CandidateRecipe::SemanticSequence {
        stages: vec![SemanticStage {
            program: Some(7),
            fixup: false,
            inputs: vec![Projection::Constant(1)],
        }],
    };
    let mut tables = CandidateTables::default();
    let row = write_candidate(&rejected, &names, &programs(), &mut tables).unwrap();
    assert_eq!((row.recipe, row.input_count, row.inputs), (6, 0, 0));
    assert_eq!(tables, CandidateTables::default());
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
    let mut reversed = candidate.clone();
    reversed.roles.reverse();
    let mut sequence = candidate.clone();
    sequence.recipe = CandidateRecipe::SemanticSequence {
        stages: vec![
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
        ],
    };
    let mut tables = CandidateTables::default();
    let mut records = Vec::new();
    for source in [&candidate, &candidate, &sequence, &reversed] {
        records.push((
            source,
            write_candidate(source, &names, &programs, &mut tables).unwrap(),
        ));
    }
    let wire = inspect::publish(tables, records);
    let rows = inspect::rows(&wire).unwrap();
    let physical = inspect::candidate_storage(&wire).unwrap();
    assert_eq!(physical["slot_bytes"], 4 * ROW);
    assert_eq!(physical["stage_count"], 1);
    assert_eq!(physical["stage_link_bytes"], 4);
    assert_eq!(physical["projection_count"], 2);
    assert_eq!(physical["projection_link_bytes"], 8);
    let inputs = inspect::inputs(&wire, rows[0]).unwrap();
    assert_eq!(wire[rows[0] + 5], 4);
    assert_eq!(wire[rows[1] + 5], 4);
    assert_eq!(inspect::inputs(&wire, rows[1]).unwrap(), inputs);
    assert_eq!(inspect::roles(&wire, rows[0]).unwrap(), inputs);
    assert_eq!(inspect::roles(&wire, rows[1]).unwrap(), inputs);
    assert_eq!(
        inspect::long(&wire, rows[0] + ROW_INPUTS).unwrap(),
        inspect::long(&wire, rows[1] + ROLE_INPUTS).unwrap()
    );
    let stages = inspect::inputs(&wire, rows[2]).unwrap();
    assert_eq!(stages.len(), 2);
    assert_eq!(
        stages[0], stages[1],
        "identical stage descriptors are shared"
    );
    for stage in stages {
        assert_eq!(inspect::stage_inputs(&wire, stage).unwrap(), inputs);
    }
    assert_eq!(inspect::long(&wire, PROJECTION_COUNT).unwrap(), 2);
    assert_eq!(inspect::long(&wire, STAGE_COUNT).unwrap(), 1);
    assert_eq!(
        inspect::roles(&wire, rows[3]).unwrap(),
        [inputs[1], inputs[0]],
        "array order is part of identity"
    );
    assert_ne!(
        inspect::long(&wire, rows[3] + ROLE_INPUTS).unwrap(),
        inspect::long(&wire, rows[0] + ROLE_INPUTS).unwrap()
    );
    assert_eq!(
        &wire[inputs[0]..inputs[0] + 12],
        &[0, 0, 0, 0, 0, 0, 0, 0, 255, 255, 0, 0]
    );
    assert_eq!(
        &wire[inputs[1]..inputs[1] + 12],
        &[1, 1, 0, 3, 0, 0, 0, 0, 255, 255, 0, 0]
    );
}

#[test]
fn rejected_arrays_and_sequences_never_publish_offsets() {
    let names = vec!["instruction".into(), "direct_register".into()];
    let programs = programs();
    let rejected = candidate(vec![Projection::Expression(0), Projection::Expression(3)]);
    let mut tables = CandidateTables::default();
    let original = tables.clone();
    let record = write_candidate(&rejected, &names, &programs, &mut tables).unwrap();
    assert_eq!(record.recipe, 6);
    assert_eq!(record.inputs, 0);
    assert_eq!(record.roles, 0);
    assert_eq!(
        tables, original,
        "rejected projections never enter the dictionaries"
    );
    let valid = candidate(vec![Projection::Expression(0)]);
    let record = write_candidate(&valid, &names, &programs, &mut tables).unwrap();
    let original = tables.clone();
    let matched = SemanticStage {
        program: None,
        fixup: false,
        inputs: vec![Projection::Constant(321)],
    };
    for stages in [
        vec![matched.clone()],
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
            write_sequence(&stages, &programs, &mut tables).unwrap(),
            None
        );
        assert_eq!(
            tables, original,
            "rejected sequence publishes no records or links"
        );
    }
    let stages = [SemanticStage {
        program: Some(7),
        ..matched
    }];
    let sequence_inputs = write_sequence(&stages, &programs, &mut tables)
        .unwrap()
        .unwrap();
    let sequence = inspect::source(CandidateRecipe::None);
    let wire = inspect::publish(
        tables,
        vec![
            (&valid, record),
            (
                &sequence,
                Candidate {
                    recipe: 9,
                    input_count: 1,
                    inputs: sequence_inputs,
                    ..Candidate::default()
                },
            ),
        ],
    );
    let rows = inspect::rows(&wire).unwrap();
    let stage = inspect::inputs(&wire, rows[1]).unwrap()[0];
    let input = inspect::stage_inputs(&wire, stage).unwrap()[0];
    assert_eq!(&wire[input + 4..input + 8], &321i32.to_be_bytes());
    assert_eq!(
        inspect::long(&wire, PROJECTION_COUNT).unwrap(),
        2,
        "rejected staging leaves no stale projections"
    );
}

#[test]
fn branch_identity_flags_are_finalized_before_sharing() {
    let names = vec!["instruction".into(), "direct_register".into()];
    let programs = programs();
    let inputs = vec![Projection::Constant(8), Projection::Expression(0)];
    let ordinary = candidate(inputs.clone());
    let mut branch = ordinary.clone();
    branch.recipe = CandidateRecipe::SemanticBranch { program: 7, inputs };
    let mut tables = CandidateTables::default();
    let ordinary_row = write_candidate(&ordinary, &names, &programs, &mut tables).unwrap();
    let branch_row = write_candidate(&branch, &names, &programs, &mut tables).unwrap();
    let wire = inspect::publish(
        tables,
        vec![(&ordinary, ordinary_row), (&branch, branch_row)],
    );
    let rows = inspect::rows(&wire).unwrap();
    let scalar = inspect::inputs(&wire, rows[0]).unwrap();
    let affine = inspect::inputs(&wire, rows[1]).unwrap();
    assert_eq!(wire[rows[1] + 5], 5);
    assert_eq!(
        scalar[0], affine[0],
        "unchanged opcode projection is shared"
    );
    assert_ne!(scalar[1], affine[1]);
    assert_eq!(inspect::roles(&wire, rows[1]).unwrap(), scalar);
    assert_eq!(
        &wire[scalar[1]..scalar[1] + 10],
        &wire[affine[1]..affine[1] + 10]
    );
    assert_eq!(&wire[scalar[1] + 10..scalar[1] + 12], &[0, 0]);
    assert_eq!(
        &wire[affine[1] + 10..affine[1] + 12],
        &SCALAR_ADDRESS_IDENTITY.to_be_bytes()
    );
}
