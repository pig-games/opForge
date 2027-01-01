//! Checked, test-only views of the indexed native package records.
use super::{
    DETAIL, DETAILS, DETAIL_COUNT, EXCLUSIONS, EXCLUSION_END, HEADER, PROJECTIONS,
    PROJECTION_COUNT, PROJECTION_LINKS, ROLE_INPUTS, ROW, ROW_INPUTS, STAGES, STAGE_COUNT,
    STAGE_LINKS,
};

pub(crate) fn word(bytes: &[u8], offset: usize) -> Result<u16, String> {
    Ok(u16::from_be_bytes(
        region(bytes, offset, 2)?.try_into().unwrap(),
    ))
}

pub(crate) fn long(bytes: &[u8], offset: usize) -> Result<usize, String> {
    Ok(u32::from_be_bytes(region(bytes, offset, 4)?.try_into().unwrap()) as usize)
}

fn region(bytes: &[u8], offset: usize, length: usize) -> Result<&[u8], String> {
    bytes
        .get(offset..offset.checked_add(length).ok_or("record span overflow")?)
        .ok_or_else(|| format!("record span outside package: {offset}+{length}"))
}

fn table(
    bytes: &[u8],
    field: usize,
    count_field: usize,
    size: usize,
) -> Result<(usize, usize), String> {
    let offset = long(bytes, field)?;
    let count = long(bytes, count_field)?;
    super::table_count(count)?;
    if offset < HEADER || !offset.is_multiple_of(2) {
        return Err("invalid indexed table offset".into());
    }
    let length = count.checked_mul(size).ok_or("table size overflow")?;
    let next = match field {
        16 => 24,
        24 => 32,
        32 => DETAILS,
        DETAILS => STAGES,
        STAGES => PROJECTIONS,
        PROJECTIONS => STAGE_LINKS,
        _ => return Err("unknown indexed table".into()),
    };
    let end = offset.checked_add(length).ok_or("table end overflow")?;
    if end != long(bytes, next)? || end > long(bytes, 72)? {
        return Err("indexed table overlaps its boundary".into());
    }
    region(bytes, offset, length)?;
    Ok((offset, count))
}

/// Physical sizes count shared records and ID lists once, independent of how
/// often candidate selection or operand binding visits their logical contents.
pub(crate) fn candidate_storage(bytes: &[u8]) -> Result<serde_json::Value, String> {
    let (_, rows) = table(bytes, 16, 20, ROW)?;
    table(bytes, 24, 28, 6)?;
    table(bytes, 32, 36, super::PROGRAM_BYTES)?;
    let (start, details) = table(bytes, DETAILS, DETAIL_COUNT, DETAIL)?;
    let (_, stages) = table(bytes, STAGES, STAGE_COUNT, 12)?;
    let (_, projections) = table(bytes, PROJECTIONS, PROJECTION_COUNT, 12)?;
    let stage_links = long(bytes, STAGE_LINKS)?;
    let projection_links = long(bytes, PROJECTION_LINKS)?;
    let exclusions = long(bytes, EXCLUSIONS)?;
    let end = long(bytes, EXCLUSION_END)?;
    let boundaries = [stage_links, projection_links, exclusions, end];
    if !boundaries.is_sorted()
        || boundaries.iter().any(|offset| !offset.is_multiple_of(2))
        || end > long(bytes, 72)?
        || end > bytes.len()
    {
        return Err("invalid candidate storage boundaries".into());
    }
    Ok(serde_json::json!({
        "slot_bytes": rows * ROW,
        "detail_count": details, "detail_bytes": details * DETAIL,
        "stage_count": stages, "stage_bytes": stages * 12,
        "projection_count": projections, "projection_bytes": projections * 12,
        "stage_link_bytes": projection_links - stage_links,
        "projection_link_bytes": exclusions - projection_links,
        "exclusion_bytes": end - exclusions,
        "total_bytes": rows * ROW + (end - start),
    }))
}

pub(crate) fn rows(bytes: &[u8]) -> Result<Vec<usize>, String> {
    if bytes.len() < HEADER || bytes.get(..4) != Some(b"BS55") || long(bytes, 4)? != bytes.len() {
        return Err("invalid BS55 header".into());
    }
    let (offset, count) = table(bytes, 16, 20, ROW)?;
    Ok((0..count).map(|id| offset + id * ROW).collect())
}

pub(crate) fn detail(bytes: &[u8], row: usize) -> Result<usize, String> {
    let (rows, count) = table(bytes, 16, 20, ROW)?;
    if row < rows || !(row - rows).is_multiple_of(ROW) || (row - rows) / ROW >= count {
        return Err("candidate offset outside row table".into());
    }
    region(bytes, row, ROW)?;
    let (offset, count) = table(bytes, DETAILS, DETAIL_COUNT, DETAIL)?;
    let id = usize::from(word(bytes, row + 6)?);
    if id >= count {
        return Err("detail ID outside table".into());
    }
    Ok(offset + id * DETAIL)
}

pub(crate) fn detail_word(bytes: &[u8], row: usize, field: usize) -> Result<u16, String> {
    if field.checked_add(2).is_none_or(|end| end > DETAIL) {
        return Err("detail field outside record".into());
    }
    word(bytes, detail(bytes, row)? + field)
}

fn links(bytes: &[u8], offset: usize, count: usize, stages: bool) -> Result<Vec<usize>, String> {
    if count == 0 {
        return if offset == 0 {
            Ok(Vec::new())
        } else {
            Err("nonzero empty link span".into())
        };
    }
    let (table_field, count_field, start_field, end_field) = if stages {
        (STAGES, STAGE_COUNT, STAGE_LINKS, PROJECTION_LINKS)
    } else {
        (PROJECTIONS, PROJECTION_COUNT, PROJECTION_LINKS, EXCLUSIONS)
    };
    let (records, record_count) = table(bytes, table_field, count_field, 12)?;
    let start = long(bytes, start_field)?;
    let end = long(bytes, end_field)?;
    let length = count.checked_mul(2).ok_or("link span overflow")?;
    if start < HEADER || !start.is_multiple_of(2) || end < start || end > long(bytes, 72)? {
        return Err("invalid indexed link pool".into());
    }
    if offset < start
        || !offset.is_multiple_of(2)
        || offset.checked_add(length).is_none_or(|limit| limit > end)
    {
        return Err("link span outside indexed pool".into());
    }
    region(bytes, offset, length)?;
    (0..count)
        .map(|index| {
            let id = usize::from(word(bytes, offset + index * 2)?);
            if id >= record_count {
                Err("linked record ID outside table".into())
            } else {
                Ok(records + id * 12)
            }
        })
        .collect()
}

pub(crate) fn inputs(bytes: &[u8], row: usize) -> Result<Vec<usize>, String> {
    let detail = detail(bytes, row)?;
    links(
        bytes,
        long(bytes, row + ROW_INPUTS)?,
        usize::from(word(bytes, detail + 4)?),
        bytes[row + 5] == 9,
    )
}

pub(crate) fn stage_inputs(bytes: &[u8], stage: usize) -> Result<Vec<usize>, String> {
    let (stages, count) = table(bytes, STAGES, STAGE_COUNT, 12)?;
    if stage < stages || !(stage - stages).is_multiple_of(12) || (stage - stages) / 12 >= count {
        return Err("stage offset outside record table".into());
    }
    region(bytes, stage, 12)?;
    links(
        bytes,
        long(bytes, stage + 8)?,
        usize::from(word(bytes, stage + 4)?),
        false,
    )
}

pub(crate) fn roles(bytes: &[u8], row: usize) -> Result<Vec<usize>, String> {
    let detail = detail(bytes, row)?;
    links(
        bytes,
        long(bytes, row + ROLE_INPUTS)?,
        usize::from(word(bytes, detail + 26)?),
        false,
    )
}

pub(crate) fn exclusions(bytes: &[u8], row: usize) -> Result<&[u8], String> {
    let detail = detail(bytes, row)?;
    let offset = long(bytes, detail + 14)?;
    if offset == 0 {
        return Ok(&[]);
    }
    let count = usize::from(word(bytes, offset)?);
    let end = long(bytes, EXCLUSION_END)?;
    if end > long(bytes, 72)? {
        return Err("exclusion pool outside runtime".into());
    }
    let length = 2 + count * 4;
    if count == 0
        || !offset.is_multiple_of(2)
        || offset < long(bytes, EXCLUSIONS)?
        || offset.checked_add(length).is_none_or(|limit| limit > end)
    {
        return Err("exclusion span outside pool".into());
    }
    region(bytes, offset, length)
}

/// Publish test candidates through the same final tables as complete packages.
pub(super) fn publish(
    mut tables: super::CandidateTables,
    candidates: Vec<(&super::NumericCandidate, super::Candidate)>,
) -> Vec<u8> {
    let count = candidates.len();
    let mut bytes = vec![0; super::PATHS_OFFSET + count * ROW];
    let end = bytes.len();
    bytes[..4].copy_from_slice(b"BS55");
    super::set_long(&mut bytes, 16, super::PATHS_OFFSET as u32);
    super::set_long(&mut bytes, 20, count as u32);
    super::set_long(&mut bytes, 24, end as u32);
    super::set_long(&mut bytes, 32, end as u32);
    for (index, (source, record)) in candidates.into_iter().enumerate() {
        let at = super::PATHS_OFFSET + index * ROW;
        tables
            .row(&mut bytes[at..at + ROW], source, record, 0)
            .unwrap();
    }
    tables
        .publish(&mut bytes, super::PATHS_OFFSET..end)
        .unwrap();
    let end = bytes.len() as u32;
    super::set_long(&mut bytes, 4, end);
    super::set_long(&mut bytes, 72, end);
    bytes
}

pub(super) fn candidate(
    source: &super::NumericCandidate,
    names: &[String],
    programs: &super::Programs<'_>,
) -> Vec<u8> {
    let mut tables = super::CandidateTables::default();
    let record = super::write_candidate(source, names, programs, &mut tables).unwrap();
    publish(tables, vec![(source, record)])
}

pub(super) fn sequence(
    stages: &[super::SemanticStage],
    programs: &super::Programs<'_>,
    tables: &mut super::CandidateTables,
) -> Result<Option<Vec<u8>>, String> {
    let Some(inputs) = super::write_sequence(stages, programs, tables)? else {
        return Ok(None);
    };
    let source = source(super::CandidateRecipe::None);
    let record = super::Candidate {
        recipe: 9,
        input_count: stages.len() as u16,
        inputs,
        ..super::Candidate::default()
    };
    Ok(Some(publish(tables.clone(), vec![(&source, record)])))
}

pub(super) fn source(recipe: super::CandidateRecipe) -> super::NumericCandidate {
    super::NumericCandidate {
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
        roles: Vec::new(),
        value_diagnostics: None,
        structural_diagnostic: None,
        recipe,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn fixture() -> Vec<u8> {
        let rows = HEADER + 2;
        let details = rows + ROW;
        let stages = details + DETAIL;
        let projections = stages + 12;
        let stage_links = projections + 24;
        let projection_links = stage_links + 2;
        let exclusions = projection_links + 4;
        let mut bytes = vec![0; exclusions];
        bytes[..4].copy_from_slice(b"BS55");
        let length = bytes.len();
        for (field, value) in [
            (4, length),
            (72, length),
            (16, rows),
            (20, 1),
            (24, details),
            (32, details),
            (DETAILS, details),
            (DETAIL_COUNT, 1),
            (STAGES, stages),
            (STAGE_COUNT, 1),
            (PROJECTIONS, projections),
            (PROJECTION_COUNT, 2),
            (STAGE_LINKS, stage_links),
            (PROJECTION_LINKS, projection_links),
            (EXCLUSIONS, exclusions),
            (EXCLUSION_END, exclusions),
            (rows + ROW_INPUTS, stage_links),
            (rows + ROLE_INPUTS, projection_links),
            (stages + 8, projection_links),
        ] {
            bytes[field..field + 4].copy_from_slice(&(value as u32).to_be_bytes());
        }
        bytes[rows + 5] = 9;
        bytes[details + 4..details + 6].copy_from_slice(&1u16.to_be_bytes());
        bytes[details + 26..details + 28].copy_from_slice(&2u16.to_be_bytes());
        bytes[stages + 4..stages + 6].copy_from_slice(&2u16.to_be_bytes());
        // Projections are deliberately linked in reverse physical order.
        bytes[projection_links..projection_links + 2].copy_from_slice(&1u16.to_be_bytes());
        bytes
    }

    #[test]
    fn inventory_counts_physical_records_once_and_requires_contiguous_tables() {
        let bytes = fixture();
        let sizes = candidate_storage(&bytes).unwrap();
        assert_eq!(sizes["total_bytes"], bytes.len() - HEADER - 2);
        assert_eq!(sizes["projection_count"], 2);
        assert_eq!(sizes["projection_link_bytes"], 4);
        for field in [
            24,
            32,
            DETAILS,
            STAGES,
            PROJECTIONS,
            STAGE_LINKS,
            PROJECTION_LINKS,
            EXCLUSIONS,
            EXCLUSION_END,
        ] {
            let mut bad = bytes.clone();
            bad[field + 3] ^= 1;
            assert!(candidate_storage(&bad).is_err(), "offset {field}");
        }
    }

    #[test]
    fn indexed_views_preserve_link_order_and_actual_record_offsets() {
        let bytes = fixture();
        let row = rows(&bytes).unwrap()[0];
        assert_eq!(detail(&bytes, row).unwrap(), long(&bytes, DETAILS).unwrap());
        let stage = inputs(&bytes, row).unwrap()[0];
        assert_eq!(stage, long(&bytes, STAGES).unwrap());
        let projections = long(&bytes, PROJECTIONS).unwrap();
        assert_eq!(
            stage_inputs(&bytes, stage).unwrap(),
            [projections + 12, projections]
        );
        assert_eq!(roles(&bytes, row).unwrap(), [projections + 12, projections]);
    }

    #[test]
    fn indexed_views_reject_bad_ids_spans_and_empty_offsets() {
        let good = fixture();
        let row = rows(&good).unwrap()[0];
        let stage = inputs(&good, row).unwrap()[0];
        for (field, value, width) in [
            (row + 6, 1, 2),
            (row + ROW_INPUTS, 1, 4),
            (long(&good, STAGE_LINKS).unwrap(), 1, 2),
            (long(&good, PROJECTION_LINKS).unwrap(), 2, 2),
            (detail(&good, row).unwrap() + 4, 0, 2),
        ] {
            let mut bad = good.clone();
            let value = (value as u32).to_be_bytes();
            bad[field..field + width].copy_from_slice(&value[4 - width..]);
            assert!(inputs(&bad, row).is_err() || stage_inputs(&bad, stage).is_err());
        }
        assert!(detail(&good, row + 1).is_err());
        assert!(stage_inputs(&good, stage + 1).is_err());
        assert!(detail_word(&good, row, DETAIL - 1).is_err());
        assert!(word(&good, usize::MAX).is_err());
        assert!(long(&good, good.len() - 3).is_err());
        let mut bad = good;
        bad[STAGE_COUNT..STAGE_COUNT + 4].copy_from_slice(&u32::MAX.to_be_bytes());
        assert!(inputs(&bad, row).is_err());
    }
}
