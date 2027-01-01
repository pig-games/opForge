// SPDX-License-Identifier: GPL-3.0-or-later
//! BS55 keeps the ordered search key inline and shares immutable candidate data.
//! Only a completed candidate, sequence or projection array publishes references.

use super::{long, push_word, qualifier, set_long, set_word, word, NumericCandidate};
use std::collections::BTreeMap;

pub(crate) const ROW: usize = 16;
pub(crate) const ROW_INPUTS: usize = 8;
pub(crate) const ROLE_INPUTS: usize = 12;
pub(crate) const DETAIL: usize = 30;
const RECORD: usize = 12;

pub(crate) const DETAILS: usize = super::WARNING_DIRECTIVE + 2;
pub(crate) const DETAIL_COUNT: usize = DETAILS + 4;
pub(crate) const STAGES: usize = DETAIL_COUNT + 4;
pub(crate) const STAGE_COUNT: usize = STAGES + 4;
pub(crate) const PROJECTIONS: usize = STAGE_COUNT + 4;
pub(crate) const PROJECTION_COUNT: usize = PROJECTIONS + 4;
pub(crate) const STAGE_LINKS: usize = PROJECTION_COUNT + 4;
pub(crate) const PROJECTION_LINKS: usize = STAGE_LINKS + 4;
pub(crate) const EXCLUSIONS: usize = PROJECTION_LINKS + 4;
pub(crate) const EXCLUSION_END: usize = EXCLUSIONS + 4;

// Counts occupy long fields, but the native reader multiplies word counts.
// The link streams have byte offsets instead and can exceed this limit.
pub(super) fn table_count(count: usize) -> Result<u32, String> {
    word(count).map(u32::from)
}

#[derive(Default)]
pub(super) struct Candidate {
    pub shape: u8,
    pub recipe: u8,
    pub inputs: u32,
    pub roles: u32,
    pub program: u16,
    pub input_count: u16,
    pub width: u8,
    pub unstable: bool,
    pub member_excluded: u8,
    pub forms: u16,
    pub tuple_classes: u32,
    pub table: u16,
    pub guard: u16,
    pub role_count: u16,
}

#[derive(Default)]
#[cfg_attr(test, derive(Clone, Debug, Eq, PartialEq))]
struct Dictionary<const WIDTH: usize> {
    ids: BTreeMap<[u8; WIDTH], u16>,
    bytes: Vec<u8>,
}

impl<const WIDTH: usize> Dictionary<WIDTH> {
    fn insert(&mut self, record: [u8; WIDTH]) -> Result<u16, String> {
        if let Some(&id) = self.ids.get(&record) {
            return Ok(id);
        }
        let count = word(self.ids.len() + 1)?;
        self.bytes.extend_from_slice(&record);
        self.ids.insert(record, count - 1);
        Ok(count - 1)
    }
}

// Until placement, offsets within each separate pool are one-based so the
// empty span stays zero even when the first nonempty span starts at byte zero.
#[derive(Default)]
#[cfg_attr(test, derive(Clone, Debug, Eq, PartialEq))]
struct Spans {
    offsets: BTreeMap<Vec<u8>, u32>,
    bytes: Vec<u8>,
}

impl Spans {
    fn insert(&mut self, bytes: Vec<u8>) -> Result<u32, String> {
        if bytes.is_empty() {
            return Ok(0);
        }
        if let Some(&offset) = self.offsets.get(&bytes) {
            return Ok(offset);
        }
        let offset = long(self.bytes.len() + 1)?;
        self.bytes.extend_from_slice(&bytes);
        self.offsets.insert(bytes, offset);
        Ok(offset)
    }
}

#[derive(Default)]
#[cfg_attr(test, derive(Clone, Debug, Eq, PartialEq))]
pub(super) struct CandidateTables {
    details: Dictionary<DETAIL>,
    stages: Dictionary<RECORD>,
    projections: Dictionary<RECORD>,
    stage_links: Spans,
    projection_links: Spans,
    exclusions: Spans,
}

impl CandidateTables {
    pub(super) fn projections(&mut self, bytes: &[u8]) -> Result<u32, String> {
        let (records, rest) = bytes.as_chunks::<RECORD>();
        if !rest.is_empty() {
            return Err("partial native projection".into());
        }
        let mut ids = Vec::with_capacity(records.len() * 2);
        for &record in records {
            push_word(&mut ids, self.projections.insert(record)?);
        }
        self.projection_links.insert(ids)
    }

    pub(super) fn sequence(&mut self, stages: Vec<([u8; RECORD], Vec<u8>)>) -> Result<u32, String> {
        let mut ids = Vec::with_capacity(stages.len() * 2);
        for (mut stage, inputs) in stages {
            set_long(&mut stage, 8, self.projections(&inputs)?);
            push_word(&mut ids, self.stages.insert(stage)?);
        }
        self.stage_links.insert(ids)
    }

    fn exclusions(&mut self, source: &NumericCandidate) -> Result<u32, String> {
        // Only the first three operands can disprove a known-name exclusion.
        let mut bytes = Vec::new();
        for &(operand, name) in &source.known_name_excluded {
            if operand < 3 {
                if bytes.is_empty() {
                    push_word(&mut bytes, 0);
                }
                push_word(&mut bytes, u16::from(operand));
                push_word(&mut bytes, name);
            }
        }
        if !bytes.is_empty() {
            let count = word((bytes.len() - 2) / 4)?;
            set_word(&mut bytes, 0, count);
        }
        self.exclusions.insert(bytes)
    }

    pub(super) fn row(
        &mut self,
        slot: &mut [u8],
        source: &NumericCandidate,
        row: Candidate,
        diagnostic: u16,
    ) -> Result<(), String> {
        let mut detail = [0; DETAIL];
        set_word(&mut detail, 0, source.priority);
        set_word(&mut detail, 2, row.program);
        set_word(&mut detail, 4, row.input_count);
        detail[6] = row.width;
        detail[7] = u8::from(row.unstable);
        detail[8] = row.member_excluded;
        detail[9] = row.forms as u8;
        set_word(&mut detail, 10, source.mode);
        set_word(&mut detail, 12, row.tuple_classes as u16);
        set_long(&mut detail, 14, self.exclusions(source)?);
        set_word(&mut detail, 18, row.table);
        set_word(&mut detail, 20, row.guard);
        detail[22] = (row.forms >> 8) as u8;
        detail[23] = (row.tuple_classes >> 24) as u8;
        set_word(&mut detail, 24, diagnostic);
        set_word(&mut detail, 26, row.role_count);
        set_word(slot, 0, source.mnemonic);
        slot[2] = qualifier(source.qualifier)?;
        slot[3] = row.shape;
        slot[4] = source.owner_rank;
        slot[5] = row.recipe;
        set_word(slot, 6, self.details.insert(detail)?);
        set_long(slot, ROW_INPUTS, row.inputs);
        set_long(slot, ROLE_INPUTS, row.roles);
        Ok(())
    }

    pub(super) fn publish(
        self,
        out: &mut Vec<u8>,
        rows: std::ops::Range<usize>,
    ) -> Result<(), String> {
        let details = append(out, DETAILS, &self.details.bytes)?;
        set_long(out, DETAIL_COUNT, table_count(self.details.ids.len())?);
        let stages = append(out, STAGES, &self.stages.bytes)?;
        set_long(out, STAGE_COUNT, table_count(self.stages.ids.len())?);
        let projections = append(out, PROJECTIONS, &self.projections.bytes)?;
        set_long(
            out,
            PROJECTION_COUNT,
            table_count(self.projections.ids.len())?,
        );
        let stage_links = append(out, STAGE_LINKS, &self.stage_links.bytes)?;
        let projection_links = append(out, PROJECTION_LINKS, &self.projection_links.bytes)?;
        let exclusions = append(out, EXCLUSIONS, &self.exclusions.bytes)?;
        let end = long(out.len())?;
        set_long(out, EXCLUSION_END, end);

        for row in out[rows].as_chunks_mut::<ROW>().0 {
            let base = if row[5] == 9 {
                stage_links
            } else {
                projection_links
            };
            rebase(row, ROW_INPUTS, base)?;
            rebase(row, ROLE_INPUTS, projection_links)?;
        }
        for detail in out[details..stages].as_chunks_mut::<DETAIL>().0 {
            rebase(detail, 14, exclusions)?;
        }
        for stage in out[stages..projections].as_chunks_mut::<RECORD>().0 {
            rebase(stage, 8, projection_links)?;
        }
        Ok(())
    }
}

fn append(out: &mut Vec<u8>, field: usize, bytes: &[u8]) -> Result<usize, String> {
    let at = out.len();
    set_long(out, field, long(at)?);
    out.extend_from_slice(bytes);
    Ok(at)
}

fn rebase(record: &mut [u8], at: usize, base: usize) -> Result<(), String> {
    let offset = u32::from_be_bytes(record[at..at + 4].try_into().unwrap()) as usize;
    if offset != 0 {
        set_long(record, at, long(base + offset - 1)?);
    }
    Ok(())
}
