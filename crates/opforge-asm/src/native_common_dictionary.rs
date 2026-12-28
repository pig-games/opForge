// SPDX-License-Identifier: GPL-3.0-or-later
//! Family dictionary storage for external native CPU archives.

use std::collections::{BTreeMap, BTreeSet};

use crate::native_runtime_package::HEADER as HEADER_BYTES;
const BYTES: usize = 4;
const DICTIONARY: usize = 8;
const DICTIONARY_COUNT: usize = 12;
const TOKENIZER: usize = 40;
const RUNTIME_BYTES: usize = 72;
const COMPACT_DICTIONARY: u32 = 1 << 31;
const COMMON_REF: u16 = 1 << 15;
const DICTIONARY_LIMIT: usize = COMMON_REF as usize;
// Bound the CPU catalog independently from ordinary assembler work buffers.
const MAX_CAPSULE_BYTES: usize = 2 << 20;
pub(super) const MAX_COMPACT_CAPSULE_BYTES: usize = MAX_CAPSULE_BYTES - 8;
const COMMON_DESCRIPTOR_BYTES: usize = 12;
#[cfg(test)]
const COMMON_HEADER_BYTES: usize = 4 + COMMON_DESCRIPTOR_BYTES;
#[cfg(test)]
const COMPACT_DESCRIPTOR_BYTES: usize = COMMON_DESCRIPTOR_BYTES + 4;

// These are the only absolute package offsets that follow the dictionary.
// Offsets inside plans are relative to their owning plan.
const PREPARATION_OFFSETS: [usize; 9] = [TOKENIZER, 80, 88, 100, 116, 136, 222, 230, 238];

pub(super) fn compact_family(capsules: &[&[u8]]) -> Result<(Vec<u8>, Vec<Vec<u8>>), String> {
    let dictionaries = capsules
        .iter()
        .map(|capsule| dictionary(capsule))
        .collect::<Result<Vec<_>, _>>()?;
    let (first, rest) = dictionaries
        .split_first()
        .ok_or("empty native CPU family")?;
    let mut common_set = first.iter().copied().collect::<BTreeSet<_>>();
    for dictionary in rest {
        let entries = dictionary.iter().copied().collect::<BTreeSet<_>>();
        common_set.retain(|entry| entries.contains(entry));
    }

    let mut common = Vec::new();
    let mut common_offsets = BTreeMap::new();
    for &entry in first {
        if common_set.remove(entry) {
            common_offsets.insert(entry, append_cell(&mut common, entry)? | COMMON_REF);
        }
    }
    let mut descriptor = Vec::with_capacity(COMMON_DESCRIPTOR_BYTES);
    descriptor.extend_from_slice(&(common.len() as u32).to_be_bytes());
    for word in digest(&common) {
        descriptor.extend_from_slice(&word.to_be_bytes());
    }
    let mut common_file = b"BCM1".to_vec();
    common_file.extend_from_slice(&descriptor);
    common_file.extend_from_slice(&common);

    let compact = capsules
        .iter()
        .zip(dictionaries)
        .map(|(capsule, cells)| {
            compact_capsule(capsule, cells, &common_offsets, common.len(), &descriptor)
        })
        .collect::<Result<Vec<_>, _>>()?;
    Ok((common_file, compact))
}

fn append_cell(dictionary: &mut Vec<u8>, entry: &[u8]) -> Result<u16, String> {
    let offset = dictionary.len();
    if offset & 1 != 0 || offset + entry.len() > DICTIONARY_LIMIT {
        return Err("native dictionary exceeds 15-bit reference bounds".into());
    }
    dictionary.extend_from_slice(entry);
    Ok(offset as u16)
}

fn dictionary(capsule: &[u8]) -> Result<Vec<&[u8]>, String> {
    if !(HEADER_BYTES..=MAX_CAPSULE_BYTES).contains(&capsule.len())
        || &capsule[..4] != b"BS54"
        || field(capsule, BYTES) != capsule.len()
    {
        return Err("invalid raw BS54 capsule".into());
    }
    let mut cursor = field(capsule, DICTIONARY);
    let end = field(capsule, TOKENIZER);
    let count = field(capsule, DICTIONARY_COUNT);
    if cursor != field(capsule, RUNTIME_BYTES)
        || cursor < HEADER_BYTES
        || cursor & 1 != 0
        || end > capsule.len()
        || end < cursor
        || count > (end - cursor) / 8
    {
        return Err("invalid raw BS54 dictionary bounds".into());
    }
    let mut cells = Vec::with_capacity(count);
    for _ in 0..count {
        let cell = read_cell(&capsule[..end], cursor)?;
        cursor += cell.len();
        cells.push(cell);
    }
    if cursor != end {
        return Err("invalid raw BS54 dictionary extent".into());
    }
    Ok(cells)
}

fn read_cell(bytes: &[u8], offset: usize) -> Result<&[u8], String> {
    let length = bytes
        .get(offset..offset + 2)
        .map(|word| u16::from_be_bytes(word.try_into().unwrap()) as usize)
        .filter(|&length| length != 0)
        .ok_or("invalid BS54 dictionary cell length")?;
    let end = offset + (6 + length).next_multiple_of(2);
    bytes
        .get(offset..end)
        .ok_or_else(|| "truncated BS54 dictionary cell".into())
}

fn compact_capsule(
    raw: &[u8],
    cells: Vec<&[u8]>,
    common: &BTreeMap<&[u8], u16>,
    common_bytes: usize,
    descriptor: &[u8],
) -> Result<Vec<u8>, String> {
    let start = field(raw, DICTIONARY);
    let old_end = field(raw, TOKENIZER);
    let mut local = Vec::new();
    let mut refs = Vec::with_capacity(cells.len() * 2);
    let mut common_cursor = 0usize;
    for cell in cells {
        let reference = match common.get(cell) {
            Some(&reference) => {
                if usize::from(reference & !COMMON_REF) != common_cursor {
                    return Err(
                        "native family dictionary has inconsistent shared cell order".into(),
                    );
                }
                common_cursor += cell.len();
                reference
            }
            None => append_cell(&mut local, cell)?,
        };
        refs.extend_from_slice(&reference.to_be_bytes());
    }
    if common_cursor != common_bytes {
        return Err("native family dictionary did not consume all shared cells".into());
    }
    let mut compact = raw[..start].to_vec();
    compact.extend_from_slice(descriptor);
    compact.extend_from_slice(&(local.len() as u32).to_be_bytes());
    compact.extend_from_slice(&refs);
    compact.extend_from_slice(&local);
    let new_end = compact.len();
    compact.extend_from_slice(&raw[old_end..]);
    if compact.len() > MAX_COMPACT_CAPSULE_BYTES {
        return Err("compact BS54 exceeds native capsule size bound".into());
    }
    let compact_bytes = compact.len() as u32;
    set_field(&mut compact, BYTES, compact_bytes);
    set_field(&mut compact, DICTIONARY, start as u32 | COMPACT_DICTIONARY);
    for offset in PREPARATION_OFFSETS {
        let target = field(raw, offset);
        if !(old_end..raw.len()).contains(&target) {
            return Err("invalid BS54 preparation plan offset".into());
        }
        set_field(&mut compact, offset, (new_end + target - old_end) as u32);
    }
    Ok(compact)
}

fn field(bytes: &[u8], offset: usize) -> usize {
    u32::from_be_bytes(bytes[offset..offset + 4].try_into().unwrap()) as usize
}

fn set_field(bytes: &mut [u8], offset: usize, value: u32) {
    bytes[offset..offset + 4].copy_from_slice(&value.to_be_bytes());
}

fn digest(bytes: &[u8]) -> [u32; 2] {
    // Identical to the native _digestBytes in incremental_read.i.
    let mut lanes = [0x811c9dc5u32, 0x9e3779b9u32];
    for &byte in bytes {
        let byte = u32::from(byte);
        lanes[0] = (lanes[0] ^ byte).wrapping_mul(16777619);
        lanes[1] = (lanes[1] ^ byte).rotate_right(5).wrapping_add(lanes[0]);
    }
    lanes
}

#[cfg(test)]
pub(super) fn restore_capsule(common_file: &[u8], compact: &[u8]) -> Result<Vec<u8>, String> {
    if !(HEADER_BYTES..=MAX_COMPACT_CAPSULE_BYTES).contains(&compact.len())
        || &compact[..4] != b"BS54"
        || field(compact, BYTES) != compact.len()
    {
        return Err("invalid compact BS54 capsule".into());
    }
    let start = field(compact, DICTIONARY) & !(COMPACT_DICTIONARY as usize);
    if field(compact, DICTIONARY) & (COMPACT_DICTIONARY as usize) == 0
        || start != field(compact, RUNTIME_BYTES)
        || start < HEADER_BYTES
        || start & 1 != 0
    {
        return Err("invalid compact BS54 dictionary start".into());
    }
    let descriptor = compact
        .get(start..start + COMPACT_DESCRIPTOR_BYTES)
        .ok_or("truncated compact BS54 descriptor")?;
    if common_file.get(..4) != Some(b"BCM1")
        || common_file.get(4..COMMON_HEADER_BYTES) != Some(&descriptor[..COMMON_DESCRIPTOR_BYTES])
    {
        return Err("compact BS54 uses a different BCM1 dictionary".into());
    }
    let common = &common_file[COMMON_HEADER_BYTES..];
    let common_digest = [field(descriptor, 4) as u32, field(descriptor, 8) as u32];
    if common.len() > DICTIONARY_LIMIT
        || common.len() != field(descriptor, 0)
        || common.len() & 1 != 0
        || digest(common) != common_digest
    {
        return Err("invalid BCM1 dictionary size or digest".into());
    }
    let compact_end = field(compact, TOKENIZER);
    let local_size = field(descriptor, COMMON_DESCRIPTOR_BYTES);
    let refs_start = start + COMPACT_DESCRIPTOR_BYTES;
    if local_size > DICTIONARY_LIMIT || local_size & 1 != 0 || compact_end >= compact.len() {
        return Err("invalid compact BS54 local dictionary bounds".into());
    }
    let refs = field(compact, DICTIONARY_COUNT)
        .checked_mul(2)
        .and_then(|count| compact.get(refs_start..refs_start.checked_add(count)?))
        .ok_or("invalid compact BS54 reference bounds")?;
    let local_start = refs_start + refs.len();
    let local = compact
        .get(local_start..compact_end)
        .filter(|bytes| bytes.len() == local_size)
        .ok_or("invalid compact BS54 local dictionary size")?;

    let mut raw = compact[..start].to_vec();
    let mut common_cursor = 0;
    let mut local_cursor = 0;
    for &reference in refs.as_chunks::<2>().0 {
        let reference = u16::from_be_bytes(reference);
        let (cells, cursor) = if reference & COMMON_REF != 0 {
            (common, &mut common_cursor)
        } else {
            (local, &mut local_cursor)
        };
        if usize::from(reference & !COMMON_REF) != *cursor {
            return Err("compact BS54 dictionary references must consume cells in order".into());
        }
        let cell = read_cell(cells, *cursor)?;
        *cursor += cell.len();
        raw.extend_from_slice(cell);
    }
    if common_cursor != common.len() || local_cursor != local.len() {
        return Err("compact BS54 dictionary did not consume all cells".into());
    }

    let raw_end = raw.len();
    raw.extend_from_slice(&compact[compact_end..]);
    if raw.len() > MAX_CAPSULE_BYTES {
        return Err("restored BS54 exceeds native capsule size bound".into());
    }
    let raw_len = raw.len() as u32;
    set_field(&mut raw, BYTES, raw_len);
    set_field(&mut raw, DICTIONARY, start as u32);
    for offset in PREPARATION_OFFSETS {
        let target = field(compact, offset);
        if !(compact_end..compact.len()).contains(&target) {
            return Err("invalid compact BS54 preparation plan offset".into());
        }
        set_field(&mut raw, offset, (raw_end + target - compact_end) as u32);
    }
    Ok(raw)
}

#[cfg(test)]
mod tests {
    use super::*;

    // Minimal dictionary container with a bounded opaque runtime/preparation
    // payload. The native package validator independently checks that payload.
    fn empty_dictionary_capsule(size: usize) -> Vec<u8> {
        let start = HEADER_BYTES.next_multiple_of(2);
        let mut raw = vec![0; size];
        raw[..4].copy_from_slice(b"BS54");
        set_field(&mut raw, BYTES, size as u32);
        set_field(&mut raw, DICTIONARY, start as u32);
        set_field(&mut raw, RUNTIME_BYTES, start as u32);
        for offset in PREPARATION_OFFSETS {
            set_field(&mut raw, offset, start as u32);
        }
        raw
    }

    #[test]
    fn capsule_extent_limit_is_independent_of_dictionary_extent() {
        let raw = empty_dictionary_capsule(MAX_COMPACT_CAPSULE_BYTES - COMPACT_DESCRIPTOR_BYTES);
        let (common, compact) = compact_family(&[&raw]).unwrap();
        assert_eq!(compact[0].len(), MAX_COMPACT_CAPSULE_BYTES);
        assert_eq!(restore_capsule(&common, &compact[0]).unwrap(), raw);

        let mut over_compact = compact[0].clone();
        over_compact.push(0);
        let over_compact_size = over_compact.len() as u32;
        set_field(&mut over_compact, BYTES, over_compact_size);
        assert_eq!(
            restore_capsule(&common, &over_compact).unwrap_err(),
            "invalid compact BS54 capsule"
        );

        let raw = empty_dictionary_capsule(MAX_CAPSULE_BYTES);
        assert!(dictionary(&raw).is_ok());
        assert_eq!(
            compact_family(&[&raw]).unwrap_err(),
            "compact BS54 exceeds native capsule size bound"
        );
        let raw = empty_dictionary_capsule(MAX_CAPSULE_BYTES + 1);
        assert_eq!(dictionary(&raw).unwrap_err(), "invalid raw BS54 capsule");
    }
}
