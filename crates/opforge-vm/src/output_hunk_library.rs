// SPDX-License-Identifier: GPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};

use crate::output_artifacts::ArtifactBuildError;
use crate::output_hunk::{
    append_relocation_hunks, append_segment_body, hunk_kind_word, longword_count, padded_byte_len,
    push_be_u32,
};
use crate::output_model::{
    HunkMemoryType, HunkOutputInput, LinkerOutputRelocationDisposition, SectionKind,
};

fn invalid(message: &str) -> ArtifactBuildError {
    ArtifactBuildError::new(format!("format=hunklib {message}"), None::<String>)
}

fn word(value: usize) -> Result<u16, ArtifactBuildError> {
    u16::try_from(value).map_err(|_| invalid("index exceeds 16-bit range"))
}

fn push_word(bytes: &mut Vec<u8>, value: u16) {
    bytes.extend_from_slice(&value.to_be_bytes());
}

fn intern(
    strings: &mut Vec<u8>,
    offsets: &mut BTreeMap<String, u16>,
    name: &str,
) -> Result<u16, ArtifactBuildError> {
    if name.as_bytes().contains(&0) {
        return Err(invalid("names cannot contain NUL bytes"));
    }
    if let Some(offset) = offsets.get(name) {
        return Ok(*offset);
    }
    let offset = word(strings.len())?;
    let end = strings
        .len()
        .checked_add(name.len())
        .and_then(|n| n.checked_add(1))
        .ok_or_else(|| invalid("string table size overflow"))?;
    word(end)?;
    strings.extend_from_slice(name.as_bytes());
    strings.push(0);
    offsets.insert(name.to_string(), offset);
    Ok(offset)
}

/// One indexed translation unit. Definitions and names live only in HUNK_INDEX.
/// RKRM DOS §11.7; the size word before index hunk type is also read by vlink.
pub(crate) fn build_hunk_library_payload(
    input: &HunkOutputInput,
    unit_name: &str,
) -> Result<Vec<u8>, ArtifactBuildError> {
    if input.segments.is_empty() || unit_name.is_empty() {
        return Err(invalid("requires a named, nonempty translation unit"));
    }
    if input.relocation_disposition == LinkerOutputRelocationDisposition::Unknown {
        return Err(invalid("requires known relocation disposition"));
    }
    let count = word(input.segments.len())?;
    let mut strings = vec![0];
    let mut offsets = BTreeMap::from([(String::new(), 0)]);
    let unit_offset = intern(&mut strings, &mut offsets, unit_name)?;
    let mut names = BTreeSet::new();
    let mut exports = BTreeSet::new();
    for segment in &input.segments {
        if !names.insert(segment.name.to_ascii_lowercase()) {
            return Err(invalid("requires unique section names"));
        }
        intern(&mut strings, &mut offsets, &segment.name)?;
        if segment.source_lines.is_some() || segment.memory_type == HunkMemoryType::Slow {
            return Err(invalid("does not support debug lines or slow memory"));
        }
        let payload_size = u32::try_from(segment.initialized_bytes.len())
            .map_err(|_| invalid("payload exceeds supported size"))?;
        if (segment.kind == SectionKind::Bss && payload_size != 0)
            || (segment.kind != SectionKind::Bss && segment.allocation_size_bytes != payload_size)
        {
            return Err(invalid(
                "cannot preserve this initialized/allocation size combination",
            ));
        }
        let size = longword_count(segment.allocation_size_bytes)?;
        u16::try_from(size).map_err(|_| invalid("section size exceeds 16-bit longword range"))?;
        if input.relocation_disposition == LinkerOutputRelocationDisposition::ProvenRelocationFree
            && !segment.fixups.is_empty()
        {
            return Err(invalid(
                "relocation-free disposition conflicts with fixup records",
            ));
        }
        if let Some(symbols) = &segment.symbols {
            word(symbols.len())?;
            for (name, offset) in symbols {
                if name.is_empty() || !exports.insert(name.clone()) {
                    return Err(invalid("requires nonempty unique export names"));
                }
                if *offset > segment.allocation_size_bytes || *offset > u32::from(u16::MAX) {
                    return Err(invalid(
                        "export offset exceeds section or 16-bit index range",
                    ));
                }
                intern(&mut strings, &mut offsets, name)?;
            }
        }
    }
    if exports.is_empty() {
        return Err(invalid("requires at least one export"));
    }
    if strings.len() % 2 != 0 {
        strings.push(0);
    }
    let string_size = word(strings.len())?;
    let mut body = Vec::new();
    let mut index = Vec::new();
    push_word(&mut index, string_size);
    index.extend_from_slice(&strings);
    push_word(&mut index, unit_offset);
    // Offsets are longwords from the first byte of HUNK_LIB's payload.
    push_word(&mut index, 0);
    push_word(&mut index, count);
    for segment in &input.segments {
        append_segment_body(&mut body, segment, true)?;
        append_relocation_hunks(&mut body, segment, &input.segments)?;
        push_be_u32(&mut body, 0x3f2); // HUNK_END
        push_word(&mut index, offsets[&segment.name]);
        push_word(
            &mut index,
            longword_count(segment.allocation_size_bytes)? as u16,
        );
        push_word(
            &mut index,
            (hunk_kind_word(segment.kind) | (segment.memory_type.segment_bits() >> 16)) as u16,
        );
        push_word(&mut index, 0); // No external references in this bounded writer.
        push_word(
            &mut index,
            word(segment.symbols.as_ref().map_or(0, BTreeMap::len))?,
        );
        if let Some(symbols) = &segment.symbols {
            for (name, value) in symbols {
                push_word(&mut index, offsets[name]);
                push_word(&mut index, *value as u16);
                push_word(&mut index, 1); // EXT_DEF: section-relative definition.
            }
        }
    }
    index.resize(padded_byte_len(index.len())?, 0);
    let mut bytes = Vec::new();
    push_be_u32(&mut bytes, 0x3fa); // HUNK_LIB
    push_be_u32(
        &mut bytes,
        u32::try_from(body.len() / 4).map_err(|_| invalid("body size overflow"))?,
    );
    bytes.extend_from_slice(&body);
    push_be_u32(&mut bytes, 0x3fb); // HUNK_INDEX
    push_be_u32(
        &mut bytes,
        u32::try_from(index.len() / 4).map_err(|_| invalid("index size overflow"))?,
    );
    bytes.extend_from_slice(&index);
    Ok(bytes)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::output_model::HunkSegmentInput;

    fn input() -> HunkOutputInput {
        HunkOutputInput {
            segments: vec![HunkSegmentInput {
                name: "code".into(),
                kind: SectionKind::Code,
                initialized_bytes: vec![0x4e, 0x75],
                allocation_size_bytes: 2,
                memory_type: HunkMemoryType::Chip,
                fixups: vec![],
                source_lines: None,
                symbols: Some(BTreeMap::from([("module.entry".into(), 0)])),
            }],
            relocation_disposition: LinkerOutputRelocationDisposition::ProvenRelocationFree,
        }
    }

    #[test]
    fn indexed_unit_has_stripped_body_and_complete_index() {
        let bytes = build_hunk_library_payload(&input(), "unit").unwrap();
        let mut expected = Vec::new();
        for value in [0x3fa, 4, 0x4000_03e9, 1, 0x4e75_0000, 0x3f2, 0x3fb, 12] {
            push_be_u32(&mut expected, value);
        }
        push_word(&mut expected, 24);
        expected.extend_from_slice(b"\0unit\0code\0module.entry\0");
        // Unit name, first-body offset, section count, section name, size,
        // type with CHIP bit, reference count, definition count and EXT_DEF.
        for value in [1, 0, 1, 6, 1, 0x43e9, 0, 1, 11, 0, 1] {
            push_word(&mut expected, value);
        }
        assert_eq!(bytes, expected);
    }

    #[test]
    fn rejects_unrepresentable_exports_and_allocation_shapes() {
        let mut value = input();
        value.segments[0]
            .symbols
            .as_mut()
            .unwrap()
            .insert("outside".into(), 3);
        assert!(build_hunk_library_payload(&value, "unit").is_err());
        let mut value = input();
        value.segments[0].allocation_size_bytes = 4;
        assert!(build_hunk_library_payload(&value, "unit").is_err());
        let mut value = input();
        value.segments[0].symbols = None;
        assert!(build_hunk_library_payload(&value, "unit").is_err());
    }
}
