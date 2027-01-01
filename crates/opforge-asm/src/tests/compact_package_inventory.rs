//! Host-only BS55 inventory; generation and explicit rejection rows are not native proof.
use super::{prepare_package, DIAGNOSTIC_POOL, DS_DIRECTIVE, HEADER, ROW};
use crate::native_runtime_package::inspect;
use serde_json::{json, Value};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    path::Path,
};
use vm::{
    binary_source_package::{BinarySourcePackage, CandidateRecipe},
    runtime_model_core::RuntimeModelCore,
};

const BRANCH_PLAN_OFFSET: usize = 204;
const BRANCH_PLAN_BYTES_OFFSET: usize = 208;

fn number(bytes: &[u8], offset: usize, width: usize) -> Result<usize, String> {
    let end = offset.checked_add(width).ok_or("offset overflow")?;
    let field = bytes.get(offset..end).ok_or("truncated integer")?;
    match width {
        2 => Ok(u16::from_be_bytes(field.try_into().unwrap()) as usize),
        4 => Ok(u32::from_be_bytes(field.try_into().unwrap()) as usize),
        _ => Err("invalid integer width".into()),
    }
}

fn region(bytes: &[u8], offset: usize, count: usize, width: usize) -> Result<&[u8], String> {
    let end = count
        .checked_mul(width)
        .and_then(|size| offset.checked_add(size))
        .ok_or("region overflow")?;
    bytes
        .get(offset..end)
        .ok_or_else(|| "truncated region".into())
}

fn inventory(bytes: &[u8], package: &BinarySourcePackage) -> Result<Value, String> {
    if bytes.len() < HEADER
        || bytes.get(..4) != Some(b"BS55")
        || number(bytes, 4, 4)? != bytes.len()
    {
        return Err("invalid BS55 header".into());
    }
    if number(bytes, DS_DIRECTIVE, 2)? >= number(bytes, 62, 2)? {
        return Err("invalid DS directive ID".into());
    }
    let runtime_bytes = number(bytes, 72, 4)?;
    let span = opcore::tokenizer::Span {
        line: 0,
        col_start: 0,
        col_end: 0,
    };
    for (field, validate) in [
        (
            super::STATEMENT_COMPILE,
            vm::packed_statement_vm::validate_compile_program
                as fn(&[u8], opcore::tokenizer::Span) -> Result<(), opcore::parser::ParseError>,
        ),
        (
            super::STATEMENT_MATCH,
            vm::packed_statement_vm::validate_match_program,
        ),
        (
            super::STATEMENT_HEAD,
            vm::packed_statement_vm::validate_head_program,
        ),
    ] {
        let offset = number(bytes, field, 4)?;
        let length = number(bytes, field + 4, 4)?;
        if offset < runtime_bytes || offset % 2 != 0 || length == 0 {
            return Err("invalid statement preparation region".into());
        }
        let program = region(bytes, offset, length, 1)?;
        validate(program, span).map_err(|_| "invalid statement preparation program")?;
        if field == super::STATEMENT_HEAD
            && [number(program, 2, 2)?, number(program, 4, 2)?]
                .iter()
                .any(|id| *id >= number(bytes, 62, 2).unwrap_or(0))
        {
            return Err("invalid statement head identities".into());
        }
    }
    let loop_offset = number(bytes, 196, 4)?;
    let loop_bytes = number(bytes, 200, 4)?;
    let loop_plan = region(bytes, loop_offset, loop_bytes, 1)?;
    let loop_name_count = number(bytes, 62, 2)?;
    if loop_offset < HEADER
        || loop_offset % 2 != 0
        || loop_bytes != 17
        || loop_offset
            .checked_add(loop_bytes)
            .is_none_or(|end| end > number(bytes, 72, 4).unwrap_or(0))
        || loop_plan[0] != 0x99
        || loop_plan[15..] != [0x83, 0]
        || u16::from_be_bytes(loop_plan[1..3].try_into().unwrap()) as usize != number(bytes, 66, 2)?
        || u16::from_be_bytes(loop_plan[5..7].try_into().unwrap()) as usize != number(bytes, 98, 2)?
        || (0..7).any(|index| {
            u16::from_be_bytes(loop_plan[1 + index * 2..3 + index * 2].try_into().unwrap()) as usize
                >= loop_name_count
        })
    {
        return Err("invalid loop header program".into());
    }
    let branch_offset = number(bytes, BRANCH_PLAN_OFFSET, 4)?;
    let branch_bytes = number(bytes, BRANCH_PLAN_BYTES_OFFSET, 4)?;
    if branch_offset < HEADER
        || branch_offset % 2 != 0
        || branch_bytes != package::PACKED_BRANCH_PROGRAM_BYTES
        || branch_offset
            .checked_add(branch_bytes)
            .is_none_or(|end| end > number(bytes, 72, 4).unwrap_or(0))
    {
        return Err("invalid branch plan program".into());
    }
    let branch = region(bytes, branch_offset, branch_bytes, 1)?;
    if branch[..2]
        != [
            package::PACKED_BRANCH_OPCODE,
            package::PACKED_BRANCH_HEAD_COUNT as u8,
        ]
        || branch[branch_bytes - 2..] != [0x83, 0]
        || (0..package::PACKED_BRANCH_HEAD_COUNT).any(|index| {
            let row = &branch[2 + index * 4..6 + index * 4];
            let head = u16::from_be_bytes([row[0], row[1]]) as usize;
            head >= number(bytes, 62, 2).unwrap_or(0)
                || row[2] != index as u8 + 1
                || row[3] != u8::from(matches!(index, 0 | 1 | 4 | 5 | 8))
        })
    {
        return Err("invalid branch plan program".into());
    }
    let text_offset = number(bytes, super::TEXT_PLAN, 4)?;
    let text_bytes = number(bytes, super::TEXT_PLAN_BYTES, 4)?;
    if text_offset < HEADER
        || text_offset % 2 != 0
        || text_bytes != package::package::PACKED_TEXT_PROGRAM_BYTES
        || text_offset
            .checked_add(text_bytes)
            .is_none_or(|end| end > number(bytes, 72, 4).unwrap_or(0))
    {
        return Err("invalid text plan region".into());
    }
    let text = region(bytes, text_offset, text_bytes, 1)?;
    vm::packed_text_vm::name_role(text, &[]).map_err(|_| "invalid text plan program")?;
    let expression_offset = number(bytes, 184, 4)?;
    let expression_bytes = number(bytes, 188, 4)?;
    if expression_offset < HEADER
        || expression_offset % 2 != 0
        || expression_bytes == 0
        || expression_bytes > 65535
        || expression_offset
            .checked_add(expression_bytes)
            .is_none_or(|end| end > number(bytes, 72, 4).unwrap_or(0))
        || region(bytes, expression_offset, expression_bytes, 1)?
            != vm::vm_opcore::expression_parser_program()
    {
        return Err("invalid scalar expression program".into());
    }
    let declaration_offset = number(bytes, 164, 4)?;
    let declaration_bytes = number(bytes, 168, 4)?;
    let declaration = region(bytes, declaration_offset, declaration_bytes, 1)?;
    if declaration_offset < HEADER
        || declaration_offset + declaration_bytes > number(bytes, 72, 4)?
        || declaration.len() != package::packed_declaration_program([0, 1, 2], 3).len()
        || declaration[..2] != [0x98, 3]
        || declaration[13..] != package::packed_declaration_program([0, 1, 2], 3)[13..]
        || number(declaration, 11, 2)? >= number(bytes, 62, 2)?
        || declaration[2..11].as_chunks::<3>().0.iter().any(|row| {
            !(1..=2).contains(&row[2])
                || u16::from_be_bytes(row[..2].try_into().unwrap()) as usize
                    >= number(bytes, 62, 2).unwrap_or(0)
        })
    {
        return Err("invalid scalar declaration policy".into());
    }
    let binding_offset = number(bytes, 144, 4)?;
    let binding_count = number(bytes, 148, 4)?;
    let bindings = region(bytes, binding_offset, binding_count, 8)?;
    let binding_end = binding_offset
        .checked_add(
            binding_count
                .checked_mul(8)
                .ok_or("binding size overflow")?,
        )
        .ok_or("binding end overflow")?;
    if binding_offset < HEADER || binding_end > number(bytes, 72, 4)? {
        return Err("invalid member-binding table region".into());
    }
    if bindings
        .as_chunks::<8>()
        .0
        .iter()
        .any(|binding| binding[6..8] != [0, 0])
    {
        return Err("nonzero member-binding reserved field".into());
    }
    let target_offset = number(bytes, 108, 4)?;
    let target_bytes = number(bytes, 112, 2)?;
    let runtime_bytes = number(bytes, 72, 4)?;
    let head_offset = number(bytes, 152, 4)?;
    let head_bytes = number(bytes, 156, 4)?;
    if head_offset < binding_end
        || head_bytes != package::inline_head_policy_program().len()
        || region(bytes, head_offset, head_bytes, 1)? != package::inline_head_policy_program()
        || head_offset + head_bytes > runtime_bytes
    {
        return Err("invalid inline-head policy".into());
    }
    let diagnostic_pool = number(bytes, DIAGNOSTIC_POOL, 4)?;
    let check_diagnostic = |offset: usize| -> Result<(), String> {
        if offset == 0 {
            return Ok(());
        }
        if diagnostic_pool < HEADER || offset < 3 {
            return Err("invalid diagnostic template offset".into());
        }
        let start = diagnostic_pool + offset - 1;
        let lengths = region(bytes, start, 4, 1)?;
        let length: usize = lengths.iter().map(|&value| usize::from(value)).sum();
        if lengths[0] == 0 && lengths[1] == 0 || start + 4 + length > runtime_bytes {
            return Err("invalid diagnostic template extent".into());
        }
        Ok(())
    };
    if diagnostic_pool != 0 {
        if diagnostic_pool < HEADER
            || diagnostic_pool % 2 != 0
            || diagnostic_pool + 2 > runtime_bytes
        {
            return Err("invalid diagnostic pool".into());
        }
        check_diagnostic(number(bytes, diagnostic_pool, 2)?)?;
    }
    let target = region(bytes, target_offset, target_bytes, 1)?;
    if target_offset < HEADER
        || target_bytes == 0
        || target_bytes > 26
        || target_offset + target_bytes > runtime_bytes
        || number(bytes, 114, 2)? & 0xc0 != 0
        || (bytes[114] != 0) != (bytes[115] & 16 != 0)
        || !target
            .iter()
            .all(|byte| byte.is_ascii_alphanumeric() || matches!(byte, b'_' | b'-'))
    {
        return Err("invalid runtime target identity".into());
    }
    let rows = inspect::rows(bytes)?;
    let programs = region(
        bytes,
        number(bytes, 32, 4)?,
        number(bytes, 36, 4)?,
        crate::native_runtime_package::PROGRAM_BYTES,
    )?;
    for program in programs
        .as_chunks::<{ crate::native_runtime_package::PROGRAM_BYTES }>()
        .0
    {
        region(
            bytes,
            number(program, crate::native_runtime_package::PROGRAM_OFFSET, 4)?,
            number(program, crate::native_runtime_package::PROGRAM_LENGTH, 4)?,
            1,
        )?;
    }
    let builtin_len = number(bytes, 192, 2)?;
    let builtin_split = number(bytes, 174, 2)?;
    let name_count = number(bytes, 62, 2)?;
    if builtin_len == builtin_split
        || builtin_len >= name_count
        || builtin_split >= name_count
        || number(bytes, 194, 2)? >= name_count
    {
        return Err("invalid builtin header".into());
    }
    let mut builtin_entries = 0u8;
    let dictionary_count = number(bytes, 12, 4)?;
    let mut dictionary_offset = number(bytes, 8, 4)?;
    for _ in 0..dictionary_count {
        let length = number(bytes, dictionary_offset, 2)?;
        let entry = length.checked_add(6).ok_or("dictionary length overflow")?;
        let row = region(bytes, dictionary_offset, entry, 1)?;
        if row[5] & 8 != 0 {
            let id = number(row, 2, 2)?;
            let bit = match &row[6..] {
                b"len" if id == builtin_len => 1,
                b"split" if id == builtin_split => 2,
                _ => return Err("invalid builtin dictionary mapping".into()),
            };
            if row[4] != 0 || builtin_entries & bit != 0 {
                return Err("invalid builtin dictionary mapping".into());
            }
            builtin_entries |= bit;
        }
        dictionary_offset = dictionary_offset
            .checked_add(entry)
            .and_then(|end| end.checked_add(end % 2))
            .ok_or("dictionary offset overflow")?;
    }
    if builtin_entries != 3 {
        return Err("missing or duplicate builtin dictionary mapping".into());
    }
    if dictionary_offset != number(bytes, 40, 4)? {
        return Err("dictionary does not end at tokenizer".into());
    }
    let name = |id: usize| {
        package
            .names
            .get(id)
            .map(String::as_str)
            .ok_or_else(|| format!("unknown original name {id}"))
    };
    let mut recipes = BTreeMap::<u8, usize>::new();
    let mut table_modes = BTreeMap::<&str, usize>::new();
    for table in &package.table_programs {
        *table_modes.entry(name(table.mode as usize)?).or_default() += 1;
    }
    let mut unsupported = Vec::new();
    let mut rejection_barriers = 0usize;
    let mut intermediate = Vec::new();
    for candidate in &package.candidates {
        if let CandidateRecipe::Unsupported { plan } = &candidate.recipe {
            intermediate.push(json!({"mnemonic": name(candidate.mnemonic as usize)?,
                "mode": name(candidate.mode as usize)?, "qualifier": candidate.qualifier
                    .map(|q| package.qualifiers.get(q as usize).cloned().ok_or("unknown intermediate qualifier"))
                    .transpose()?, "plan": name(*plan as usize)?}));
        }
    }
    for (index, &offset) in rows.iter().enumerate() {
        let row = region(bytes, offset, ROW, 1)?;
        let detail = region(bytes, inspect::detail(bytes, offset)?, super::DETAIL, 1)?;
        let diagnostic = number(detail, 24, 2)?;
        check_diagnostic(diagnostic)?;
        if row[5] == 10 && (row[3] != 254 || diagnostic == 0) {
            return Err("invalid structural diagnostic row".into());
        }
        let roles = number(detail, 26, 2)?;
        if roles > super::PROJECTION_LIMIT || number(detail, 28, 2)? != 0 {
            return Err("invalid operand role table".into());
        }
        inspect::roles(bytes, offset)?;
        let inputs = inspect::inputs(bytes, offset)?;
        if row[5] == 9 {
            for stage in inputs {
                inspect::stage_inputs(bytes, stage)?;
            }
        }
        inspect::exclusions(bytes, offset)?;
        *recipes.entry(row[5]).or_default() += 1;
        if row[5] != 6 {
            continue;
        }
        let mnemonic = number(row, 0, 2)?;
        let mode = number(detail, 10, 2)?;
        let qualifier = if row[2] == 0 {
            None
        } else {
            Some(
                package
                    .qualifiers
                    .get(usize::from(row[2] - 1))
                    .ok_or("unknown qualifier")?
                    .as_str(),
            )
        };
        let shape = match row[3] {
            0 => "implied",
            1 => "direct",
            2 => "immediate",
            3 => "immediate_register",
            4 => "register_direct",
            5 => "register_register",
            6 => "direct_register",
            8 => "immediate_direct",
            9 => "register",
            10 => "direct_direct",
            11 => "direct_direct_direct",
            12 => "register_register_immediate",
            13 => "direct_direct_immediate",
            14 => "register_immediate",
            15 => "register_register_direct",
            16 => "register_register_register",
            17 => "immediate_register_register_register",
            _ => "unrecognized",
        };
        let mut reasons = Vec::new();
        let mut all_matches_are_rejections = true;
        for candidate in &package.candidates {
            if candidate.mnemonic as usize == mnemonic
                && candidate.mode as usize == mode
                && candidate.qualifier.map(|q| usize::from(q) + 1).unwrap_or(0)
                    == usize::from(row[2])
                && (row[3] == 255 || name(candidate.shape as usize)? == shape)
                && candidate.owner_rank == row[4]
                && candidate.priority as usize == number(detail, 0, 2)?
                && candidate.width_rank == detail[6]
            {
                if let CandidateRecipe::Unsupported { plan } = &candidate.recipe {
                    let plan = name(*plan as usize)?;
                    all_matches_are_rejections &= plan.starts_with("semv.reject.v1:");
                    reasons.push(plan);
                } else {
                    all_matches_are_rejections = false;
                }
            }
        }
        reasons.sort_unstable();
        reasons.dedup();
        let declared_rejection = !reasons.is_empty() && all_matches_are_rejections;
        rejection_barriers += usize::from(declared_rejection);
        unsupported.push(json!({"row": index, "mnemonic": name(mnemonic)?, "qualifier": qualifier,
            "mode": name(mode)?, "wire_shape": row[3], "shape": shape, "owner_rank": row[4],
            "priority": number(detail,0,2)?, "width_rank": detail[6],
            "classification": if declared_rejection { "declared_rejection_barrier" } else { "other_or_unclassified_barrier" },
            "intermediate_plans": reasons}));
    }
    Ok(
        json!({"expression_program_offset": expression_offset, "expression_program_bytes": expression_bytes, "byte_size": bytes.len(), "runtime_byte_size": number(bytes,72,4)?,
        "target_key": std::str::from_utf8(target).map_err(|_| "invalid target UTF-8")?,
        "dictionary_count": dictionary_count, "program_count": programs.len()/crate::native_runtime_package::PROGRAM_BYTES,
        "table_program_count": package.table_programs.len(),
        "table_mode_counts": table_modes,
        "semantic_program_count": package.semantic_programs.len(),
        "value_program_count": package.value_programs.len(),
        "candidate_count": rows.len(), "intermediate_candidate_count": package.candidates.len(),
        "candidate_storage": inspect::candidate_storage(bytes)?,
        "instruction_coverage": if rows.is_empty() { "no_compact_instruction_candidates" } else { "requires_native_qualification" },
        "final_recipe_counts": recipes, "final_unsupported_count": unsupported.len(),
        "declared_rejection_barrier_count": rejection_barriers,
        "other_or_unclassified_barrier_count": unsupported.len()-rejection_barriers,
        "final_unsupported_forms": unsupported, "intermediate_unsupported_plans": intermediate}),
    )
}

// Provisional readable filenames suitable for classic Amiga directory entries.
#[test]
fn inventory_rejects_statement_program_corruption_and_bounds() {
    let core = RuntimeModelCore::from_registry(&engine::build_default_asm_registry()).unwrap();
    let resolved = core.resolve_pipeline("m68020", None).unwrap();
    let package = BinarySourcePackage::prepare(&core, &resolved).unwrap();
    let bytes = prepare_package(&core, &resolved).unwrap();
    assert!(inventory(&bytes, &package).is_ok());
    for field in [
        super::STATEMENT_COMPILE,
        super::STATEMENT_MATCH,
        super::STATEMENT_HEAD,
    ] {
        let program = number(&bytes, field, 4).unwrap();
        let length = number(&bytes, field + 4, 4).unwrap();
        for (offset, value) in [
            (field, (program as u32) | 1),
            (field, HEADER as u32),
            (field + 4, 0),
            (field + 4, u32::MAX),
        ] {
            let mut invalid = bytes.clone();
            invalid[offset..offset + 4].copy_from_slice(&value.to_be_bytes());
            assert!(
                inventory(&invalid, &package).is_err(),
                "region {field}:{offset}"
            );
        }
        for offset in [program, program + length - 1] {
            let mut invalid = bytes.clone();
            invalid[offset] = 0xff;
            assert!(
                inventory(&invalid, &package).is_err(),
                "program {field}:{offset}"
            );
        }
    }
    let head = number(&bytes, super::STATEMENT_HEAD, 4).unwrap();
    let names = number(&bytes, 62, 2).unwrap() as u16;
    for offset in [head + 2, head + 4] {
        let mut invalid = bytes.clone();
        invalid[offset..offset + 2].copy_from_slice(&names.to_be_bytes());
        assert_eq!(
            inventory(&invalid, &package).unwrap_err(),
            "invalid statement head identities"
        );
    }
}

// Provisional readable filenames suitable for classic Amiga directory entries.
#[test]
fn inventory_accepts_current_target_policy_bits_and_rejects_unknown_bits() {
    let core = RuntimeModelCore::from_registry(&engine::build_default_asm_registry()).unwrap();
    let resolved = core.resolve_pipeline("m68020", None).unwrap();
    let package = BinarySourcePackage::prepare(&core, &resolved).unwrap();
    let mut bytes = prepare_package(&core, &resolved).unwrap();
    for flags in (0u16..=15)
        .chain(0x20..=0x2f)
        .chain([0x0110, 0x041f, 0x0130, 0x043f])
    {
        bytes[114..116].copy_from_slice(&flags.to_be_bytes());
        assert!(inventory(&bytes, &package).is_ok(), "flags {flags}");
    }
    for flags in [16u16, 48, 64, 128, 0x8000, u16::MAX] {
        bytes[114..116].copy_from_slice(&flags.to_be_bytes());
        assert_eq!(
            inventory(&bytes, &package).unwrap_err(),
            "invalid runtime target identity"
        );
    }
}

#[test]
fn inventory_rejects_loop_plan_corruption_and_bounds() {
    let core = RuntimeModelCore::from_registry(&engine::build_default_asm_registry()).unwrap();
    let resolved = core.resolve_pipeline("m68020", None).unwrap();
    let package = BinarySourcePackage::prepare(&core, &resolved).unwrap();
    let bytes = prepare_package(&core, &resolved).unwrap();
    let offset = number(&bytes, 196, 4).unwrap();
    assert!(inventory(&bytes, &package).is_ok());
    for field in [offset, offset + 15, offset + 16] {
        let mut invalid = bytes.clone();
        invalid[field] = 255;
        assert!(inventory(&invalid, &package).is_err(), "field {field}");
    }
    for field in (offset + 1..offset + 15).step_by(2) {
        let mut invalid = bytes.clone();
        invalid[field..field + 2].copy_from_slice(&u16::MAX.to_be_bytes());
        assert!(inventory(&invalid, &package).is_err(), "name field {field}");
    }
    for (field, value) in [(196, 200u32), (196, bytes.len() as u32), (200, 12u32)] {
        let mut invalid = bytes.clone();
        invalid[field..field + 4].copy_from_slice(&value.to_be_bytes());
        assert!(inventory(&invalid, &package).is_err(), "field {field}");
    }
    assert!(inventory(&bytes[..219], &package).is_err());
    let mut odd = bytes.clone();
    let plan = odd[offset..offset + 13].to_vec();
    odd[offset + 1..offset + 14].copy_from_slice(&plan);
    odd[196..200].copy_from_slice(&((offset + 1) as u32).to_be_bytes());
    assert_eq!(
        inventory(&odd, &package).unwrap_err(),
        "invalid loop header program"
    );
}

fn filename(cpu: &str, dialect: &str) -> Result<String, String> {
    for id in [cpu, dialect] {
        if id.is_empty()
            || !id
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || b == b'_' || b == b'-')
        {
            return Err(format!("unsafe package filename identifier: {id}"));
        }
    }
    let file = format!("{cpu}--{dialect}.bin");
    if file.len() > 30 {
        return Err(format!("package filename exceeds 30 bytes: {file}"));
    }
    Ok(file)
}

/// Check the emitted wire keys used by native candidate lookup, including
/// synthesized implied rows and unsupported recipe barriers.
#[test]
fn all_preparable_packages_have_ordered_candidate_lookup_keys() {
    let registry = engine::build_default_asm_registry();
    let core = RuntimeModelCore::from_registry(&registry).unwrap();
    let targets = crate::native_package_build::package_targets(&registry).unwrap();
    assert!(!targets.is_empty());
    for target in targets {
        let label = format!("{}:{}", target.cpu, target.dialect);
        let resolved = core
            .resolve_pipeline(&target.cpu, Some(&target.dialect))
            .unwrap_or_else(|error| panic!("{label}: {error}"));
        let bytes =
            prepare_package(&core, &resolved).unwrap_or_else(|error| panic!("{label}: {error}"));
        let count = number(&bytes, 20, 4).unwrap();
        let rows = region(&bytes, number(&bytes, 16, 4).unwrap(), count, ROW).unwrap();
        let keys = rows
            .as_chunks::<ROW>()
            .0
            .iter()
            .map(|row| (row[4], u16::from_be_bytes([row[0], row[1]]), row[2]));
        assert!(keys.is_sorted(), "{label}: candidate rows are out of order");
        let storage = inspect::candidate_storage(&bytes).unwrap();
        println!(
            "{label}: {count} ordered rows, {} candidate bytes",
            storage["total_bytes"]
        );
    }
}

#[test]
#[ignore = "host-only export; set OPFORGE_COMPACT_PACKAGE_EXPORT_DIR to a fresh absolute directory"]
fn compact_package_inventory_export() {
    let destination = std::env::var_os("OPFORGE_COMPACT_PACKAGE_EXPORT_DIR")
        .expect("OPFORGE_COMPACT_PACKAGE_EXPORT_DIR is required");
    let destination = Path::new(&destination);
    assert!(
        destination.is_absolute(),
        "export directory must be absolute"
    );
    assert!(!destination.exists(), "export directory must be fresh");
    let parent = destination
        .parent()
        .unwrap()
        .canonicalize()
        .expect("export parent must exist");
    let destination = parent.join(
        destination
            .file_name()
            .expect("export directory needs a name"),
    );
    let target = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap()
        .join("target");
    let target = target.canonicalize().unwrap_or(target);
    assert!(
        !destination.starts_with(target),
        "exports must survive target cleanup"
    );
    fs::create_dir(&destination).unwrap();
    let registry = engine::build_default_asm_registry();
    let core = RuntimeModelCore::from_registry(&registry).map_err(|error| error.to_string());
    let mut targets = Vec::new();
    let mut filenames = BTreeSet::new();
    let mut rejection_barriers = 0usize;
    let mut total_bytes = 0usize;
    let mut successful = 0usize;
    let mut empty_pipelines = 0usize;
    let mut unsupported = 0usize;
    for cpu in registry.cpu_ids() {
        let family = registry
            .cpu_family_id(cpu)
            .expect("registered CPU has a family");
        let default = registry
            .cpu_default_dialect(cpu)
            .expect("registered CPU has a default dialect");
        let mut dialects = registry.dialect_ids_for_family(family);
        dialects.push(default.to_owned());
        dialects.sort();
        dialects.dedup();
        let aliases: Vec<_> = registry
            .cpu_name_list()
            .into_iter()
            .filter(|name| registry.resolve_cpu_name(name) == Some(cpu) && name != cpu.as_str())
            .collect();
        for dialect in dialects {
            let mut target = json!({"cpu": cpu.as_str(), "family": family.as_str(), "dialect": dialect,
                "default_dialect": default, "is_default": dialect == default, "cpu_aliases": aliases});
            let generated = (|| {
                let file = filename(cpu.as_str(), &dialect)?;
                if !filenames.insert(file.to_ascii_lowercase()) {
                    return Err(format!("duplicate package filename: {file}"));
                }
                let core = core.as_ref().map_err(Clone::clone)?;
                let resolved = core
                    .resolve_pipeline(cpu.as_str(), Some(&dialect))
                    .map_err(|error| error.to_string())?;
                let package = BinarySourcePackage::prepare(core, &resolved)?;
                let bytes = prepare_package(core, &resolved)?;
                let counts = inventory(&bytes, &package)?;
                Ok::<_, String>((bytes, counts, file))
            })();
            match generated {
                Ok((bytes, counts, file)) => {
                    fs::write(destination.join(&file), &bytes).unwrap();
                    successful += 1;
                    empty_pipelines += usize::from(counts["candidate_count"] == 0);
                    total_bytes = total_bytes
                        .checked_add(bytes.len())
                        .expect("total package size overflow");
                    rejection_barriers +=
                        counts["declared_rejection_barrier_count"].as_u64().unwrap() as usize;
                    unsupported += counts["final_unsupported_count"].as_u64().unwrap() as usize;
                    target["status"] = json!("generated");
                    target["file"] = json!(file);
                    target["inventory"] = counts;
                }
                Err(error) => {
                    target["status"] = json!("failed");
                    target["error"] = json!(error);
                }
            }
            targets.push(target);
        }
    }
    let report = json!({"format": "BS55", "scope": "host generation only; no native execution or parity claim",
        "unsupported_reason_note": "Final recipe 6 rows are rejection barriers. Nonempty matches consisting entirely of Unsupported semv.reject.v1 declarations identify package rejections. Other or unclassified barriers do not prove gaps in legal instruction support. Empty plans can mean later wire lowering rejected the form. Zero candidates means no compact instruction coverage, not complete support.",
        "summary": {"targets": targets.len(), "generated": successful, "failed": targets.len()-successful,
            "canonical_cpus": registry.cpu_ids().len(), "pipelines_without_instruction_candidates": empty_pipelines,
            "total_byte_size": total_bytes, "final_unsupported_rows": unsupported, "declared_rejection_barriers": rejection_barriers,
            "other_or_unclassified_barriers": unsupported-rejection_barriers}, "targets": targets});
    fs::write(
        destination.join("inventory.json"),
        serde_json::to_vec_pretty(&report).unwrap(),
    )
    .unwrap();
    println!(
        "Compact package inventory: {} ({} generated, {} failed, {} without instruction candidates)",
        destination.join("inventory.json").display(), successful, targets.len()-successful, empty_pipelines
    );
}
