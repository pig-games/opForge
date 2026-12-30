use super::*;

#[test]
fn m68020_package_paths_are_aligned_and_match_serialized_projection_targets() {
    let core = RuntimeModelCore::from_registry(&engine::build_default_asm_registry()).unwrap();
    let resolved = core.resolve_pipeline("m68020", None).unwrap();
    let numeric = BinarySourcePackage::prepare(&core, &resolved).unwrap();
    let programs = Programs::prepare(&numeric).unwrap();
    let wire = prepare_package(&core, &resolved).unwrap();
    let rows_start = u32::from_be_bytes(wire[16..20].try_into().unwrap()) as usize;
    assert!(
        !programs.paths.is_empty(),
        "exercise actual CPU package paths"
    );
    let mut extents = Vec::new();
    for (operations, (offset, bytes)) in &programs.paths {
        let offset = *offset as usize;
        assert_eq!(offset % 4, 0, "native path alignment: {operations:?}");
        assert!(offset >= HEADER);
        assert!(offset + bytes.len() <= rows_start);
        assert_eq!(&wire[offset..offset + bytes.len()], bytes, "{operations:?}");
        let mut projection = Vec::new();
        assert!(write_projection(
            &mut projection,
            &Projection::ExpressionPath {
                operand: 0,
                operations: operations.clone()
            },
            &programs,
        )
        .unwrap());
        assert_eq!(projection[0], 26);
        assert_eq!(
            u16::from_be_bytes(projection[2..4].try_into().unwrap()) as usize,
            bytes.len()
        );
        assert_eq!(
            u32::from_be_bytes(projection[4..8].try_into().unwrap()) as usize,
            offset
        );
        extents.push((offset, offset + bytes.len()));
    }
    extents.sort_unstable();
    for pair in extents.windows(2) {
        assert!(pair[0].1 <= pair[1].0, "path payloads must not overlap");
    }

    // The unchanged full-extension MOVE.W uses this displacement path. Check
    // its step bytes independently of the producer's path serializer.
    let word_id = numeric
        .names
        .iter()
        .position(|name| name.eq_ignore_ascii_case("w"))
        .unwrap() as u16;
    let member = vec![
        ExpressionPathOperation::Indirect,
        ExpressionPathOperation::TupleChild(0),
        ExpressionPathOperation::Member(word_id),
    ];
    let (offset, _) = programs
        .paths
        .get(&member)
        .expect("real full-extension member path");
    assert_eq!(
        &wire[*offset as usize..*offset as usize + 12],
        &[
            1,
            0,
            0,
            0,
            3,
            0,
            0,
            0,
            7,
            0,
            (word_id >> 8) as u8,
            word_id as u8
        ],
    );
}

#[test]
fn m68080_tex_paths_lower_and_serialize_both_product_children() {
    use ExpressionPathOperation::*;

    let core = RuntimeModelCore::from_registry(&engine::build_default_asm_registry()).unwrap();
    let resolved = core.resolve_pipeline("m68080", None).unwrap();
    let numeric = BinarySourcePackage::prepare(&core, &resolved).unwrap();
    let programs = Programs::prepare(&numeric).unwrap();
    let wire = prepare_package(&core, &resolved).unwrap();
    let cases = [
        (
            vec![Indirect, TupleChild(0), Register(1)],
            vec![1, 0, 0, 0, 3, 0, 0, 0, 4, 0, 0, 1],
        ),
        (
            vec![Indirect, TupleChild(1), Register(1)],
            vec![1, 0, 0, 0, 3, 1, 0, 0, 4, 0, 0, 1],
        ),
        (
            vec![Indirect, TupleChild(2), BinaryLeft, Register(1)],
            vec![1, 0, 0, 0, 3, 2, 0, 0, 8, 0, 0, 0, 4, 0, 0, 1],
        ),
        (
            vec![Indirect, TupleChild(2), BinaryRight, Register(0)],
            vec![1, 0, 0, 0, 3, 2, 0, 0, 9, 0, 0, 0, 4, 0, 0, 0],
        ),
        (
            vec![Indirect, TupleChild(0), Register(11)],
            vec![1, 0, 0, 0, 3, 0, 0, 0, 4, 0, 0, 11],
        ),
        (
            vec![Indirect, TupleChild(1), Register(11)],
            vec![1, 0, 0, 0, 3, 1, 0, 0, 4, 0, 0, 11],
        ),
        (
            vec![Indirect, TupleChild(2), BinaryLeft, Register(11)],
            vec![1, 0, 0, 0, 3, 2, 0, 0, 8, 0, 0, 0, 4, 0, 0, 11],
        ),
    ];
    for (operations, expected) in cases {
        for (mnemonic, operand) in [("tex", 0), ("rex", 1)] {
            let projection = Projection::ExpressionPath {
                operand,
                operations: operations.clone(),
            };
            assert!(
                numeric.candidates.iter().any(|candidate| {
                    numeric.names[usize::from(candidate.mnemonic)] == mnemonic
                        && candidate.qualifier.is_none()
                        && matches!(&candidate.recipe, CandidateRecipe::SemanticSequence { stages }
                        if stages.iter().any(|stage| stage.inputs.contains(&projection)))
                }),
                "{mnemonic} must lower to a runnable selector with {operations:?}"
            );
        }
        let (offset, bytes) = programs.paths.get(&operations).unwrap();
        let offset = *offset as usize;
        assert_eq!(bytes, &expected);
        assert_eq!(&wire[offset..offset + expected.len()], expected);
    }

    // The width multiplier accepts only D0-D7, including in the native package.
    for (mnemonic, operand) in [("tex", 0), ("rex", 1)] {
        let upper_width = Projection::ExpressionPath {
            operand,
            operations: vec![Indirect, TupleChild(2), BinaryRight, Register(12)],
        };
        assert!(!numeric.candidates.iter().any(|candidate| {
            numeric.names[usize::from(candidate.mnemonic)] == mnemonic
                && matches!(&candidate.recipe, CandidateRecipe::SemanticSequence { stages }
                    if stages.iter().any(|stage| stage.inputs.contains(&upper_width)))
        }));
    }

    let invalid_name = Projection::ExpressionPath {
        operand: 0,
        operations: vec![BinaryRight, NamedRegister(u16::MAX)],
    };
    assert!(bind_member(&invalid_name, &numeric.names, &mut BTreeMap::new()).is_err());
}

#[test]
fn indexed_displacement_paths_preserve_roles_sign_and_signed_width() {
    use ExpressionPathOperation::*;

    let core = RuntimeModelCore::from_registry(&engine::build_default_asm_registry()).unwrap();
    for dialect in [None, Some("intel8080")] {
        let resolved = core.resolve_pipeline("z80", dialect).unwrap();
        let numeric = BinarySourcePackage::prepare(&core, &resolved).unwrap();
        let programs = Programs::prepare(&numeric).unwrap();
        let wire = prepare_package(&core, &resolved).unwrap();
        assert_eq!(&wire[..4], b"BS54");
        assert_eq!(wire[115] & 4, 4);
        for subtract in [false, true] {
            let op = if subtract { 19 } else { 18 };
            let base = vec![
                Indirect,
                AdditiveChild {
                    subtract,
                    right: false,
                },
                Register(3),
            ];
            let value = vec![
                Indirect,
                AdditiveChild {
                    subtract,
                    right: true,
                },
                SignedWord {
                    negate: subtract,
                    bits: 8,
                },
            ];
            for (steps, expected) in [
                (&base, [1, 0, 0, 0, 11, op, 0, 0, 4, 0, 0, 3]),
                (
                    &value,
                    [1, 0, 0, 0, 12, op, 0, 0, 13, u8::from(subtract), 0, 8],
                ),
            ] {
                let (offset, bytes) = programs.paths.get(steps).expect("live indexed path");
                assert_eq!(bytes, &expected);
                assert_eq!(&wire[*offset as usize..*offset as usize + 12], expected);
            }
            let rows = numeric.candidates.iter().filter(|candidate| {
                numeric.names[usize::from(candidate.mnemonic)].eq_ignore_ascii_case("ld")
                    && [0, 1].into_iter().any(|operand| {
                        [base.clone(), value.clone()].into_iter().all(|operations| {
                            candidate.roles.contains(&Projection::ExpressionPath {
                                operand,
                                operations,
                            })
                        })
                    })
            });
            assert_eq!(rows.count(), 3, "all admitted indexed LD shapes");
        }
    }
}

#[test]
fn absolute_address_evidence_has_a_separate_four_slot_role() {
    let core = RuntimeModelCore::from_registry(&engine::build_default_asm_registry()).unwrap();
    for dialect in [None, Some("intel8080")] {
        let resolved = core.resolve_pipeline("z80", dialect).unwrap();
        let numeric = BinarySourcePackage::prepare(&core, &resolved).unwrap();
        let programs = Programs::prepare(&numeric).unwrap();
        let wire = prepare_package(&core, &resolved).unwrap();
        assert_eq!(&wire[..4], b"BS54");
        assert_eq!(wire[114], 4, "excluded index class is published once");
        assert_eq!(wire[115] & 16, 16);
        assert_eq!(programs.absolute_class, Some(3));
        let guarded = numeric.candidates.iter().filter(|row| {
            row.roles
                .iter()
                .any(|role| matches!(role, Projection::AbsoluteValue { index_class: 3, .. }))
        });
        assert_eq!(guarded.count(), 6);
        let mut projection = Vec::new();
        assert!(write_projection(
            &mut projection,
            &Projection::AbsoluteValue {
                operand: 3,
                index_class: 3,
            },
            &programs
        )
        .unwrap());
        assert_eq!(&projection[..8], &[20, 3, 0, 2, 0, 0, 0, 3]);
    }
}
