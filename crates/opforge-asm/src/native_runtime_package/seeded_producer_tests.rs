use super::*;

use crate::native_package_build::{catalog_cpu_aliases, catalog_name_seed, package_targets};

fn catalog() -> (
    RuntimeModelCore,
    Vec<ResolvedHierarchy>,
    Vec<String>,
    BTreeMap<String, String>,
) {
    let mut registry = registry::ModuleRegistry::new();
    families::register_intel8080_family_stack(&mut registry);
    families::register_motorola6800_family_stack(&mut registry);
    families::register_motorola68000_family_stack(&mut registry);
    families::register_mos6502_family_stack(&mut registry);
    let core = RuntimeModelCore::from_registry(&registry).unwrap();
    let pipelines = package_targets(&registry)
        .unwrap()
        .iter()
        .map(|target| {
            core.resolve_pipeline(&target.cpu, Some(&target.dialect))
                .unwrap()
        })
        .collect::<Vec<_>>();
    let seed = catalog_name_seed(&core, &pipelines).unwrap();
    let aliases = catalog_cpu_aliases(&registry).unwrap();
    (core, pipelines, seed, aliases)
}

fn remap_projection(projection: &mut Projection, map: &impl Fn(u16) -> u16) {
    match projection {
        Projection::ExpressionPath { operations, .. } => {
            for operation in operations {
                match operation {
                    ExpressionPathOperation::Member(name)
                    | ExpressionPathOperation::QualifiedRegister {
                        qualifier: name, ..
                    } => *name = map(*name),
                    _ => {}
                }
            }
        }
        Projection::CallRegisterIndex {
            pair: Some((_, name)),
            ..
        }
        | Projection::TupleNamedRegister { name, .. }
        | Projection::NamedRegister { name, .. }
        | Projection::BareRegisterUpdate { name, .. }
        | Projection::TargetMember {
            qualifier: name, ..
        }
        | Projection::Member {
            qualifier: name, ..
        }
        | Projection::MemberShape {
            qualifier: name, ..
        }
        | Projection::TupleQualifiedRegister {
            qualifier: name, ..
        } => *name = map(*name),
        Projection::ValueProgram {
            program, source, ..
        }
        | Projection::RequiredValueProgram {
            program, source, ..
        } => {
            *program = map(*program);
            remap_projection(source, map);
        }
        _ => {}
    }
}

// Test-only normalization exhaustively rebases name references. Numeric facets
// remain untouched, making full equality sensitive to any facet/order change.
fn normalize(package: &mut BinarySourcePackage, baseline: &BinarySourcePackage) {
    let ids = baseline
        .names
        .iter()
        .enumerate()
        .map(|(id, name)| (name.as_str(), id as u16))
        .collect::<BTreeMap<_, _>>();
    let names = package.names.clone();
    let map = |id: u16| ids[names[usize::from(id)].as_str()];
    let mut surface_rows = types::operand_surface::validate_plan(
        &package.operand_source_plan,
        package.names.len(),
        package.qualifiers.len(),
    )
    .unwrap();
    for row in &mut surface_rows {
        row.mnemonic = map(row.mnemonic);
        row.callee = map(row.callee);
    }
    package.operand_source_plan = types::operand_surface::encode_plan(&surface_rows).unwrap();
    for directive in &mut package.state.directives {
        directive.head = map(directive.head);
        for option in &mut directive.options {
            for name in option
                .names
                .iter_mut()
                .chain(option.rules.iter_mut().flat_map(|rule| &mut rule.names))
            {
                *name = map(*name);
            }
        }
    }
    for row in &mut package.aliases {
        row.spelling = map(row.spelling);
        row.mnemonic = map(row.mnemonic);
    }
    for row in &mut package.registers {
        row.name = map(row.name);
    }
    for row in &mut package.table_programs {
        row.mnemonic = map(row.mnemonic);
        row.mode = map(row.mode);
    }
    for name in package
        .semantic_programs
        .iter_mut()
        .map(|row| &mut row.name)
        .chain(package.value_programs.iter_mut().map(|row| &mut row.name))
    {
        *name = map(*name);
    }
    for row in &mut package.member_bindings {
        row.mnemonic = map(row.mnemonic);
        row.field = map(row.field);
    }
    for candidate in &mut package.candidates {
        candidate.mnemonic = map(candidate.mnemonic);
        candidate.shape = map(candidate.shape);
        candidate.mode = map(candidate.mode);
        for (_, name) in &mut candidate.known_name_excluded {
            *name = map(*name);
        }
        for role in &mut candidate.roles {
            remap_projection(role, &map);
        }
        match &mut candidate.recipe {
            CandidateRecipe::SemanticInputs { program, inputs }
            | CandidateRecipe::SemanticBranch { program, inputs } => {
                *program = map(*program);
                for input in inputs {
                    remap_projection(input, &map);
                }
            }
            CandidateRecipe::SemanticSequence { stages } => {
                for stage in stages {
                    stage.program = stage.program.map(map);
                    for input in &mut stage.inputs {
                        remap_projection(input, &map);
                    }
                }
            }
            CandidateRecipe::Unsupported { plan } => *plan = map(*plan),
            _ => {}
        }
    }
    package.names = baseline.names.clone();
    package
        .aliases
        .sort_by_key(|row| (row.spelling, row.spelling_qualifier));
    package
        .registers
        .sort_by_key(|row| (row.owner_rank, row.name));
    package
        .table_programs
        .sort_by_key(|row| (row.owner_rank, row.mnemonic, row.qualifier, row.mode));
    package
        .semantic_programs
        .sort_by_key(|row| (row.owner_rank, row.name));
    package
        .value_programs
        .sort_by_key(|row| (row.owner_rank, row.name));
    package.member_bindings.sort();
    package.candidates.sort_by_key(|row| {
        (
            row.owner_rank,
            row.mnemonic,
            row.qualifier,
            row.shape,
            row.priority,
            row.width_rank,
            row.mode,
        )
    });
}

fn wire_u16(bytes: &[u8], offset: usize) -> u16 {
    u16::from_be_bytes(bytes[offset..offset + 2].try_into().unwrap())
}

fn wire_u32(bytes: &[u8], offset: usize) -> u32 {
    u32::from_be_bytes(bytes[offset..offset + 4].try_into().unwrap())
}

#[test]
fn name_fingerprint_preserves_order_and_boundaries() {
    let names = ["ab".into(), "c".into()];
    let reordered = ["c".into(), "ab".into()];
    let reframed = ["a".into(), "bc".into()];
    assert_ne!(name_domain(&names), name_domain(&reordered));
    assert_ne!(name_domain(&names), name_domain(&reframed));
}

#[test]
fn seeded_catalog_preserves_pipeline_semantics_and_shared_wire_identity() {
    let (core, pipelines, seed, aliases) = catalog();
    let mut catalog_packages = Vec::new();
    assert!(seed.len() < u16::MAX as usize);
    eprintln!(
        "seed: {} names, {} spelling bytes, {} pipelines; core prefix {}",
        seed.len(),
        seed.iter().map(String::len).sum::<usize>(),
        pipelines.len(),
        core.interned_ids.len()
    );
    for resolved in &pipelines {
        let baseline = BinarySourcePackage::prepare(&core, resolved).unwrap();
        let mut seeded =
            BinarySourcePackage::prepare_with_name_seed(&core, resolved, &seed).unwrap();
        assert_eq!(seeded.names, seed);
        // The candidate order within each selectable mnemonic/qualifier/shape
        // must be unchanged before normalization reorders unrelated groups.
        let groups = |package: &BinarySourcePackage| {
            let mut groups = BTreeMap::<_, Vec<_>>::new();
            for row in &package.candidates {
                groups
                    .entry((
                        package.names[row.mnemonic as usize].clone(),
                        row.qualifier,
                        package.names[row.shape as usize].clone(),
                    ))
                    .or_default()
                    .push((
                        row.owner_rank,
                        row.priority,
                        row.width_rank,
                        package.names[row.mode as usize].clone(),
                    ));
            }
            groups
        };
        assert_eq!(groups(&seeded), groups(&baseline));
        normalize(&mut seeded, &baseline);
        assert_eq!(
            seeded, baseline,
            "{} {}",
            resolved.cpu_id, resolved.dialect_id
        );
        let wire = prepare_package_with_name_seed(&core, resolved, &seed, &aliases).unwrap();
        assert_eq!(wire.names, seed);
        assert_eq!(&wire.bytes[..4], b"BS54");
        assert_eq!(wire_u16(&wire.bytes, 62) as usize, seed.len());
        let domain =
            u64::from_be_bytes(wire.bytes[NAME_DOMAIN..NAME_DOMAIN + 8].try_into().unwrap());
        assert_ne!(domain, 0);
        assert_eq!(domain, name_domain(&seed));
        let mut facets = BTreeMap::new();
        let mut offset = wire_u32(&wire.bytes, 8) as usize;
        for _ in 0..wire_u32(&wire.bytes, DICTIONARY_COUNT) {
            let len = wire_u16(&wire.bytes, offset) as usize;
            let id = wire_u16(&wire.bytes, offset + 2);
            let qualifier = wire.bytes[offset + 4];
            let roles = wire.bytes[offset + 5];
            let spelling = std::str::from_utf8(&wire.bytes[offset + 6..offset + 6 + len]).unwrap();
            if roles & DictionaryRoleFlags::CPU_ARGUMENT.0 != 0 {
                assert_eq!(roles, DictionaryRoleFlags::CPU_ARGUMENT.0);
                assert_eq!(qualifier, 0);
                assert!(facets
                    .insert(spelling, seed[id as usize].as_str())
                    .is_none());
            }
            offset += (6 + len).next_multiple_of(2);
        }
        assert_eq!(
            facets,
            aliases
                .iter()
                .map(|(spelling, canonical)| (spelling.as_str(), canonical.as_str()))
                .collect()
        );
        catalog_packages.push(wire.bytes);
    }
    set_catalog_dictionary_capacity(&mut catalog_packages);
    let capacity = catalog_packages
        .iter()
        .map(|wire| wire_u32(wire, DICTIONARY_COUNT))
        .max()
        .unwrap();
    for wire in &catalog_packages {
        assert_eq!(wire_u32(wire, DICTIONARY_CAPACITY), capacity);
    }
    for (cpu, mnemonic, opcode) in [
        ("8085", "nop", 0x00),
        ("8085", "rim", 0x20),
        ("8085", "sim", 0x30),
        ("m6502", "nop", 0xea),
        ("m68000", "nop", 0x4e),
    ] {
        let resolved = core.resolve_pipeline(cpu, None).unwrap();
        let package = BinarySourcePackage::prepare_with_name_seed(&core, &resolved, &seed).unwrap();
        let row = package
            .table_programs
            .iter()
            .find(|row| package.names[row.mnemonic as usize] == mnemonic)
            .unwrap();
        let bytes = vm::bytecode::execute_program(&row.bytes, &[]).unwrap();
        assert_eq!(bytes[0], opcode);
        if cpu == "m68000" {
            assert_eq!(bytes, [0x4e, 0x71]);
        }
    }
}

#[test]
fn seeded_catalog_rejects_invalid_prefix_capacity_and_missing_identities() {
    let (core, _, seed, aliases) = catalog();
    let resolved = core.resolve_pipeline("m68020", None).unwrap();
    let mut invalid = seed.clone();
    invalid.swap(0, 1);
    assert!(
        BinarySourcePackage::prepare_with_name_seed(&core, &resolved, &invalid)
            .unwrap_err()
            .contains("core prefix")
    );
    let mut invalid = seed.clone();
    invalid.push(seed[0].clone());
    assert!(
        BinarySourcePackage::prepare_with_name_seed(&core, &resolved, &invalid)
            .unwrap_err()
            .contains("unique")
    );
    let mut invalid = seed.clone();
    invalid.push("MixedCaseTail".into());
    assert!(
        BinarySourcePackage::prepare_with_name_seed(&core, &resolved, &invalid)
            .unwrap_err()
            .contains("canonical")
    );
    let mut capacity = seed.clone();
    while capacity.len() < u16::MAX as usize {
        capacity.push(format!("capacity.identity.{}", capacity.len()));
    }
    assert_eq!(
        BinarySourcePackage::prepare_with_name_seed(&core, &resolved, &capacity)
            .unwrap()
            .names
            .len(),
        u16::MAX as usize
    );
    let mut invalid = capacity;
    invalid.push("overflow".into());
    assert!(
        BinarySourcePackage::prepare_with_name_seed(&core, &resolved, &invalid)
            .unwrap_err()
            .contains("capacity")
    );
    let prefix = seed[..core.interned_ids.len()].to_vec();
    assert!(
        BinarySourcePackage::prepare_with_name_seed(&core, &resolved, &prefix)
            .unwrap_err()
            .contains("missing")
    );
    let numeric = BinarySourcePackage::prepare(&core, &resolved).unwrap();
    let acquisition = prepare_package_with_names(&core, &resolved).unwrap();
    let acquisition_only = acquisition
        .names
        .iter()
        .find(|name| !numeric.names.contains(name))
        .expect("acquisition must own appended identities");
    let missing_acquisition = seed
        .iter()
        .filter(|name| *name != acquisition_only)
        .cloned()
        .collect::<Vec<_>>();
    assert!(missing_acquisition.starts_with(&prefix));
    assert!(
        prepare_package_with_name_seed(&core, &resolved, &missing_acquisition, &aliases)
            .err()
            .unwrap()
            .contains("acquisition identity")
    );
}

#[test]
fn operand_source_exact_qualifier_has_acquisition_dictionary_witness() {
    let mut registry = registry::ModuleRegistry::new();
    families::register_motorola68000_family_stack(&mut registry);
    let mut core = RuntimeModelCore::from_registry(&registry).unwrap();
    let descriptor = core
        .operand_source_forms
        .iter_mut()
        .find(|row| row.mnemonic == "cas2" && row.operand == 0)
        .unwrap();
    descriptor.qualifier = package::OperandSourceQualifier::Exact("surfaceonly".into());
    let resolved = core.resolve_pipeline("m68020", None).unwrap();
    let mut numeric = BinarySourcePackage::prepare(&core, &resolved).unwrap();
    let rows = types::operand_surface::validate_plan(
        &numeric.operand_source_plan,
        numeric.names.len(),
        numeric.qualifiers.len(),
    )
    .unwrap();
    let row = rows.iter().find(|row| row.qualifier != 0).unwrap();
    let wire = prepare_package(&core, &resolved).unwrap();
    let mut offset = u32::from_be_bytes(wire[8..12].try_into().unwrap()) as usize;
    let count = u32::from_be_bytes(wire[12..16].try_into().unwrap()) as usize;
    let mut witnesses = Vec::new();
    for _ in 0..count {
        let bytes = u16::from_be_bytes(wire[offset..offset + 2].try_into().unwrap()) as usize;
        let name = u16::from_be_bytes(wire[offset + 2..offset + 4].try_into().unwrap());
        let qualifier = wire[offset + 4];
        if qualifier == row.qualifier {
            witnesses.push((name, wire[offset + 6..offset + 6 + bytes].to_vec()));
        }
        offset = (offset + 6 + bytes + 1) & !1;
    }
    assert!(
        witnesses.contains(&(row.mnemonic, b"cas2.surfaceonly".to_vec())),
        "exact OSFM qualifier must survive acquisition in the existing qualified-head dictionary"
    );
    // An explicit alias owns its existing qualifier mapping. The producer must
    // reject an unreachable source-form domain instead of overwriting that alias
    // or emitting a package the native reader will reject.
    numeric
        .aliases
        .push(vm::binary_source_package::NumericAlias {
            spelling: row.mnemonic,
            spelling_qualifier: Some(row.qualifier - 1),
            mnemonic: row.mnemonic,
            qualifier: None,
        });
    let error = prepare_numeric_package(
        &core,
        &resolved,
        numeric,
        None,
        package_target(&resolved).unwrap(),
    )
    .err()
    .expect("explicit alias must retain precedence");
    assert!(error.contains("qualifier is unreachable"), "{error}");
}

#[test]
fn current_mac_rows_lower_to_native_sequences_for_directional_and_quad_operands() {
    let (core, _, seed, aliases) = catalog();
    let resolved = core.resolve_pipeline("m68080", None).unwrap();
    let wire = prepare_package_with_name_seed(&core, &resolved, &seed, &aliases).unwrap();
    let offset = wire_u32(&wire.bytes, 16) as usize;
    let count = wire_u32(&wire.bytes, 20) as usize;
    for (mnemonic, shape) in [
        ("maac", 11),
        ("msac", 11),
        ("maaac", 18),
        ("masac", 18),
        ("mssac", 18),
    ] {
        let id = wire.names.iter().position(|name| name == mnemonic).unwrap() as u16;
        let matching = wire.bytes[offset..offset + count * ROW]
            .as_chunks::<ROW>()
            .0
            .iter()
            .filter(|row| wire_u16(*row, 0) == id && row[3] == shape)
            .collect::<Vec<_>>();
        assert!(!matching.is_empty(), "{mnemonic} missing shape {shape}");
        assert!(
            matching.iter().all(|row| row[5] == 9),
            "{mnemonic} has non-semantic native rows"
        );
    }
}
