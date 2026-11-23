use super::*;
fn row() -> OperandSourceFormDescriptor {
    OperandSourceFormDescriptor {
        owner: ScopedOwner::Family("test".into()),
        mnemonic: "CAS2".into(),
        qualifier: OperandSourceQualifier::Any,
        operand: 0,
        form: OperandSourceForm::OuterSeparatedCall {
            separator: 5,
            callee: ".PAIR".into(),
        },
    }
}
#[test]
fn source_form_scoped_codec_roundtrip_and_overlap() {
    let mut rows = vec![row()];
    canonicalize_operand_source_forms(&mut rows);
    let bytes = scoped_schema::encode_scoped_schema_chunk(&rows).unwrap();
    let decoded: Vec<OperandSourceFormDescriptor> =
        scoped_schema::decode_scoped_schema_chunk(&bytes).unwrap();
    assert_eq!(decoded, rows);
    let mut exact = rows[0].clone();
    exact.qualifier = OperandSourceQualifier::Exact("L".into());
    assert!(validate_operand_source_forms(&[rows[0].clone(), exact.clone()]).is_err());
    exact.owner = ScopedOwner::Cpu("test-cpu".into());
    assert!(validate_operand_source_forms(&[rows[0].clone(), exact]).is_ok());
    let mut corrupt = bytes;
    corrupt.push(0);
    assert!(
        scoped_schema::decode_scoped_schema_chunk::<OperandSourceFormDescriptor>(&corrupt).is_err()
    );
}

#[test]
fn source_form_lowering_uses_caller_dictionary_and_canonical_order() {
    let mut exact = row();
    exact.mnemonic = "DIVS".into();
    exact.qualifier = OperandSourceQualifier::Exact("L".into());
    exact.operand = 1;
    let rows = [exact, row()];
    let lower = |rows: Vec<&OperandSourceFormDescriptor>| {
        lower_operand_source_forms(
            rows,
            |name| match name {
                "cas2" => Ok(0),
                "divs" => Ok(1),
                "pair" => Ok(2),
                _ => Err("unexpected identity".into()),
            },
            |qualifier| {
                if qualifier == "l" {
                    Ok(0)
                } else {
                    Err("unexpected qualifier".into())
                }
            },
        )
        .unwrap()
    };
    let a = lower(rows.iter().collect());
    let b = lower(rows.iter().rev().collect());
    assert_eq!(a, b);
    let numeric = types::operand_surface::validate_plan(&a, 3, 1).unwrap();
    assert_eq!(numeric[0].mnemonic, 0);
    assert_eq!(numeric[0].flags, 3);
    assert_eq!(numeric[1].qualifier, 1);
    assert_eq!(numeric[1].flags, 2);
    assert!(lower_operand_source_forms([&rows[0]], |_| Ok(0), |_| Ok(255)).is_err());
}
