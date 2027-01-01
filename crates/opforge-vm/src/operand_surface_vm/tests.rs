use super::*;
use types::operand_surface::{encode_plan, NumericOperandSourceForm, ANY_QUALIFIER, DOTTED_CALLEE};

fn plan() -> Vec<u8> {
    encode_plan(&[NumericOperandSourceForm {
        mnemonic: 0,
        qualifier: 0,
        operand: 0,
        callee: 1,
        separator: 5,
        flags: ANY_QUALIFIER | DOTTED_CALLEE,
    }])
    .unwrap()
}
fn facets(kinds: &[u16]) -> Vec<[u8; 20]> {
    kinds
        .iter()
        .enumerate()
        .map(|(i, kind)| {
            let mut token = [0; 20];
            token[..2].copy_from_slice(&kind.to_be_bytes());
            token[4..8].copy_from_slice(&(i as u32 * 2).to_be_bytes());
            token[8..12].copy_from_slice(&(i as u32 * 2 + 1).to_be_bytes());
            token
        })
        .collect()
}
fn run(
    program: &[u8],
    tokens: &[[u8; 20]],
    capacity: usize,
    budget: usize,
) -> Result<Vec<Descriptor>, DescriptorError> {
    execute(
        wire::ENTRY,
        program,
        1024,
        tokens,
        0,
        1,
        0,
        capacity,
        budget,
    )
}
#[test]
fn descriptors_preserve_children_callee_and_existing_wire_layout() {
    let tokens = facets(&[14, 0, 15, 5, 14, 0, 15]);
    let result = run(&plan(), &tokens, 32, 17).unwrap(); // init + row + 14 facets/scans + publish
    assert_eq!(
        result,
        [Descriptor {
            kind: 23,
            flags: 2,
            token_start: 0,
            token_end: 7,
            source_start: 0,
            source_end: 13,
            aux: [1, 3, 0]
        }]
    );
    assert_eq!(result[0].encode()[20..24], 1u32.to_be_bytes());
    assert_eq!(run(&plan(), &tokens, 31, 100).unwrap_err().status, 7);
    for budget in 0..17 {
        assert_eq!(run(&plan(), &tokens, 32, budget).unwrap_err().status, 12);
    }
}
#[test]
fn no_match_skips_structural_scan_and_needs_no_result_capacity() {
    let tokens = facets(&[14, 0]);
    assert!(execute(wire::ENTRY, &plan(), 1024, &tokens, 9, 0, 0, 0, 4)
        .unwrap()
        .is_empty());
    assert!(run(&plan(), &facets(&[0]), 0, 4).unwrap().is_empty());
    assert!(run(&encode_plan(&[]).unwrap(), &tokens, 0, 3)
        .unwrap()
        .is_empty());
}
#[test]
fn matched_scanning_rejects_invalid_outer_syntax_and_group_types() {
    for kinds in [
        &[5, 0][..],
        &[0, 5],
        &[0, 5, 0, 5, 0],
        &[0, 4, 0],
        &[14, 0, 11],
        &[14, 0],
        &[15, 0],
    ] {
        assert_eq!(
            run(&plan(), &facets(kinds), 32, 100).unwrap_err().status,
            5,
            "{kinds:?}"
        );
    }
    for kinds in [
        &[14, 0, 5, 0, 15, 5, 0][..],
        &[12, 0, 4, 0, 13, 5, 10, 0, 11],
    ] {
        assert_eq!(run(&plan(), &facets(kinds), 32, 100).unwrap().len(), 1);
    }
    // Opaque facets carry punctuation only in the source, never as token structure.
    assert_eq!(run(&plan(), &facets(&[3, 5, 3]), 32, 100).unwrap().len(), 1);
}
#[test]
fn full_plan_and_facet_validation_precede_selection() {
    let mut bad = plan();
    bad[11] = 128;
    let error = execute(wire::ENTRY, &bad, 1024, &[], 9, 0, 0, 0, 100).unwrap_err();
    assert_eq!((error.status, error.offset), (6, 11));
    for mutation in 0..5 {
        let mut tokens = facets(&[0, 5, 0]);
        match mutation {
            0 => tokens[0][..2].copy_from_slice(&41u16.to_be_bytes()),
            1 => tokens[0][2] = 1,
            2 => tokens[0][12] = 1,
            3 => tokens[1][4..8].copy_from_slice(&0u32.to_be_bytes()),
            _ => tokens[2][8..12].copy_from_slice(&1025u32.to_be_bytes()),
        }
        assert_eq!(
            execute(wire::ENTRY, &plan(), 1024, &tokens, 9, 0, 0, 0, 100)
                .unwrap_err()
                .status,
            5
        );
    }
    assert_eq!(
        execute(0, &plan(), 0, &[], 0, 0, 0, 32, 100)
            .unwrap_err()
            .status,
        4
    );
    assert_eq!(
        run(&plan(), &facets(&vec![0; 257]), 32, 1000)
            .unwrap_err()
            .status,
        4
    );
}
#[test]
fn delimiter_stack_uses_token_limit_and_selectors_match_numeric_context() {
    let mut kinds = vec![14; 100];
    kinds.push(0);
    kinds.extend(vec![15; 100]);
    kinds.extend([5, 0]);
    assert_eq!(run(&plan(), &facets(&kinds), 32, 1000).unwrap().len(), 1);
    let mut rows = types::operand_surface::validate_plan(&plan(), 2, 0).unwrap();
    rows[0].flags = 0;
    rows[0].qualifier = 2;
    let program = encode_plan(&rows).unwrap();
    assert!(run(&program, &facets(&[0, 5, 0]), 0, 100)
        .unwrap()
        .is_empty());
    assert_eq!(
        execute(
            wire::ENTRY,
            &program,
            6,
            &facets(&[0, 5, 0]),
            0,
            2,
            0,
            32,
            100
        )
        .unwrap()[0]
            .flags,
        0
    );
}

fn model() -> crate::execution_model::HierarchyExecutionModel {
    let mut registry = registry::registry::ModuleRegistry::new();
    families::register_motorola68000_family_stack(&mut registry);
    families::register_mos6502_family_stack(&mut registry);
    crate::execution_model::HierarchyExecutionModel::from_registry(&registry).unwrap()
}
fn statement(
    model: &crate::execution_model::HierarchyExecutionModel,
    source: &str,
) -> opcore::parser::LineAst {
    crate::vm_opasm::parse_statement_line_with_model(
        model,
        "m68020",
        None,
        source,
        1,
        &registry::register_checker_none(),
    )
    .unwrap()
    .0
}

#[test]
fn production_parser_uses_plan_for_pairs_and_preserves_wrapped_children() {
    use opcore::parser::{Expr, LineAst};
    let model = model();
    for source in [
        " CAS2.W D0:D1,D2:D3,(A0):(A1)",
        "label CAS2.L D0:D1,D2:D3,(A0):(A1)",
    ] {
        let LineAst::Statement(ast) = statement(&model, source) else {
            panic!("not an instruction");
        };
        assert_eq!(ast.operands.len(), 3);
        for operand in &ast.operands {
            assert!(
                matches!(operand,Expr::Call { name,args,.. } if name==".pair" && args.len()==2)
            );
        }
        assert!(
            matches!(&ast.operands[2],Expr::Call { args,.. } if args.iter().all(|child| matches!(child,Expr::Indirect(..))))
        );
    }
    for mnemonic in ["DIVS.L", "DIVU.L", "DIVSL.L", "DIVUL.L", "DIVS.W"] {
        let LineAst::Statement(ast) = statement(&model, &format!(" {mnemonic} D0,D1:D2")) else {
            panic!();
        };
        assert!(
            matches!(&ast.operands[1],Expr::Call { name,.. } if name==".pair"),
            "{mnemonic}"
        );
    }
    let LineAst::Statement(explicit) =
        statement(&model, " CAS2.W .pair(D0,D1),.pair(D2,D3),.pair((A0),(A1))")
    else {
        panic!();
    };
    assert!(explicit
        .operands
        .iter()
        .all(|expr| matches!(expr,Expr::Call { name,.. } if name==".pair")));
    // Source grammar introduces no register promotion or target class decision.
    let LineAst::Statement(names) = statement(&model, " CAS2.W first:second,D2:D3,(A0):(A1)")
    else {
        panic!();
    };
    assert!(
        matches!(&names.operands[0],Expr::Call{args,..} if args.iter().all(|arg| matches!(arg,Expr::Identifier(..))))
    );
    let route = model
        .resolve_parser_vm_route_for_assembler("m68020", None)
        .unwrap();
    assert!(std::sync::Arc::ptr_eq(
        &route,
        &model
            .resolve_parser_vm_route_for_assembler("m68020", None)
            .unwrap()
    ));
}

#[test]
fn production_context_is_selected_by_package_metadata_not_mnemonic_code() {
    use opcore::parser::{Expr, LineAst};
    let mut registry = registry::registry::ModuleRegistry::new();
    families::register_motorola68000_family_stack(&mut registry);
    let mut chunks = crate::builder::build_hierarchy_chunks_from_registry(&registry).unwrap();
    chunks
        .operand_source_forms
        .push(package::OperandSourceFormDescriptor {
            owner: types::hierarchy::ScopedOwner::Family("motorola68000".into()),
            mnemonic: "CUSTOM".into(),
            qualifier: package::OperandSourceQualifier::Exact("W".into()),
            operand: 0,
            form: package::OperandSourceForm::OuterSeparatedCall {
                separator: wire::COLON,
                callee: ".joined".into(),
            },
        });
    let model = crate::execution_model::HierarchyExecutionModel::from_chunks(chunks).unwrap();
    let LineAst::Statement(ast) = statement(&model, " CUSTOM.W left:right") else {
        panic!()
    };
    assert!(
        matches!(&ast.operands[0],Expr::Call{name,args,..} if name==".joined" && args.len()==2)
    );
    for source in [" CUSTOM.L left:right", " FSINCOS FP0,FP1:FP2"] {
        let parsed = crate::vm_opasm::parse_statement_line_with_model(
            &model,
            "m68020",
            None,
            source,
            1,
            &registry::register_checker_none(),
        );
        assert!(
            !matches!(parsed,Ok((LineAst::Statement(ast),_,_)) if ast.operands.iter().any(|expr|matches!(expr,Expr::Call {name,..} if name==".joined" || name==".pair"))),
            "{source}"
        );
    }
}

#[test]
fn directional_postfix_descriptors_preserve_original_prefix_and_signed_direction() {
    let mut rows = wire::validate_plan(&plan(), 2, 0).unwrap();
    rows[0].separator = wire::POSTFIX_DIRECTION;
    let program = encode_plan(&rows).unwrap();
    for (kinds, count, direction) in [
        (&[0][..], 1, 0),
        (&[0, 24][..], 1, 1),
        (&[0, 25][..], 1, u32::MAX),
    ] {
        let d = &run(&program, &facets(kinds), 32, 100).unwrap()[0];
        assert_eq!(d.flags, 2 | wire::DIRECTION_RESULT);
        assert_eq!(d.aux, [1, count, direction]);
        assert_eq!(d.token_end, kinds.len() as u32);
    }
    for kinds in [&[24][..], &[0, 24, 25], &[0, 24, 0], &[0, 4, 0]] {
        assert_eq!(
            run(&program, &facets(kinds), 32, 100).unwrap_err().status,
            5
        );
    }
}

#[test]
fn directional_source_plan_reaches_atomic_and_postfix_operands() {
    use opcore::parser::{Expr, LineAst};
    let model = model();
    for (source, expected) in [
        (" MAAC D1,D2,ACC0", "0"),
        (" MAAC.L D1,D2<<,ACC0", "1"),
        (" MAAAC D1,D2>>,ACC0,ACC1", "4294967295"),
    ] {
        let ast = crate::vm_opasm::parse_statement_line_with_model(
            &model,
            "m68080",
            None,
            source,
            1,
            &registry::register_checker_none(),
        )
        .unwrap()
        .0;
        let LineAst::Statement(ast) = ast else {
            panic!("instruction: {source}")
        };
        assert!(
            matches!(&ast.operands[1], Expr::Call { name, args, .. }
            if name == ".direction" && matches!(&args[1], Expr::Number(value, _) if value == expected)),
            "{source}: {:?}",
            ast.operands
        );
    }
}
