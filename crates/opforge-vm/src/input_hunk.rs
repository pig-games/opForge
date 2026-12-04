// SPDX-License-Identifier: GPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};

use crate::output_artifacts::ArtifactBuildError;
use crate::output_model::{HunkMemoryType, HunkSourceLines, SectionKind};

#[derive(Debug)]
pub(crate) struct HunkInputUnit<'a> {
    pub name: &'a str,
    pub sections: Vec<HunkInputSection<'a>>,
}

#[derive(Debug)]
pub(crate) struct HunkInputSection<'a> {
    pub name: &'a str,
    pub kind: SectionKind,
    pub memory_type: HunkMemoryType,
    pub payload: &'a [u8],
    pub size: u32,
    pub definitions: BTreeMap<&'a str, u32>,
    pub symbols: BTreeMap<&'a str, u32>,
    pub source_lines: Option<&'a HunkSourceLines>,
    pub relocations: Vec<(u32, u32)>,
    pub references: Vec<(u32, &'a str)>,
}

fn invalid(message: &str) -> ArtifactBuildError {
    ArtifactBuildError::new(format!("Hunk input: {message}"), None::<String>)
}

struct Reader<'a> {
    bytes: &'a [u8],
    pos: usize,
}

impl<'a> Reader<'a> {
    fn new(bytes: &'a [u8]) -> Self {
        Self { bytes, pos: 0 }
    }
    fn remaining(&self) -> usize {
        self.bytes.len() - self.pos
    }
    fn take(&mut self, len: usize) -> Result<&'a [u8], ArtifactBuildError> {
        let end = self
            .pos
            .checked_add(len)
            .ok_or_else(|| invalid("size overflow"))?;
        let data = self
            .bytes
            .get(self.pos..end)
            .ok_or_else(|| invalid("truncated record"))?;
        self.pos = end;
        Ok(data)
    }
    fn u32(&mut self) -> Result<u32, ArtifactBuildError> {
        let data = self.take(4)?;
        Ok(u32::from_be_bytes(data.try_into().unwrap()))
    }
    fn u16(&mut self) -> Result<u16, ArtifactBuildError> {
        let data = self.take(2)?;
        Ok(u16::from_be_bytes(data.try_into().unwrap()))
    }
    fn words(&mut self, n: u32) -> Result<&'a [u8], ArtifactBuildError> {
        self.take(
            usize::try_from(n)
                .ok()
                .and_then(|n| n.checked_mul(4))
                .ok_or_else(|| invalid("size overflow"))?,
        )
    }
    fn name(&mut self, words: u32) -> Result<&'a str, ArtifactBuildError> {
        let bytes = self.words(words)?;
        let end = bytes.iter().position(|b| *b == 0).unwrap_or(bytes.len());
        if bytes[end..].iter().any(|b| *b != 0) {
            return Err(invalid("nonzero name padding"));
        }
        std::str::from_utf8(&bytes[..end]).map_err(|_| invalid("name is not UTF-8"))
    }
}

fn kind_memory(word: u32) -> Result<(SectionKind, HunkMemoryType), ArtifactBuildError> {
    let kind = match word & 0x3fff_ffff {
        0x3e9 => SectionKind::Code,
        0x3ea => SectionKind::Data,
        0x3eb => SectionKind::Bss,
        _ => return Err(invalid("unsupported section kind or flags")),
    };
    let memory = match word >> 30 {
        0 => HunkMemoryType::Any,
        1 => HunkMemoryType::Chip,
        2 => HunkMemoryType::Fast,
        _ => return Err(invalid("extended memory attributes are unsupported")),
    };
    Ok((kind, memory))
}

fn fixup_offset(
    section: &HunkInputSection<'_>,
    offset: u32,
    external: bool,
) -> Result<(), ArtifactBuildError> {
    if section.kind == SectionKind::Bss
        || (external && offset & 1 != 0)
        || offset.checked_add(4).is_none_or(|end| end > section.size)
    {
        return Err(invalid(
            "32-bit fixup outside initialized section or unaligned",
        ));
    }
    Ok(())
}

fn section<'a>(
    r: &mut Reader<'a>,
    name: &'a str,
    word: u32,
) -> Result<HunkInputSection<'a>, ArtifactBuildError> {
    let (kind, memory_type) = kind_memory(word)?;
    let count = r.u32()?;
    let size = count
        .checked_mul(4)
        .ok_or_else(|| invalid("section size overflow"))?;
    let payload = if kind == SectionKind::Bss {
        &[][..]
    } else {
        r.words(count)?
    };
    let mut result = HunkInputSection {
        name,
        kind,
        memory_type,
        payload,
        size,
        definitions: BTreeMap::new(),
        symbols: BTreeMap::new(),
        source_lines: None,
        relocations: Vec::new(),
        references: Vec::new(),
    };
    loop {
        match r.u32()? {
            0x3f2 => return Ok(result),
            0x3ec => loop {
                let count = r.u32()?;
                if count == 0 {
                    break;
                }
                let target = r.u32()?;
                // Every offset needs one longword; bound iteration before allocation.
                if count as usize > r.remaining() / 4 {
                    return Err(invalid("truncated relocation list"));
                }
                for _ in 0..count {
                    let offset = r.u32()?;
                    // The linker preserves the addend and forwards this
                    // section-relative field to the Hunk loader.
                    fixup_offset(&result, offset, false)?;
                    result.relocations.push((offset, target));
                }
            },
            0x3ef => loop {
                let header = r.u32()?;
                if header == 0 {
                    break;
                }
                let name = r.name(header & 0x00ff_ffff)?;
                if name.is_empty() {
                    return Err(invalid("empty external symbol name"));
                }
                match header >> 24 {
                    1 => {
                        let value = r.u32()?;
                        if value > size || result.definitions.insert(name, value).is_some() {
                            return Err(invalid("invalid or duplicate definition"));
                        }
                    }
                    129 => {
                        let count = r.u32()?;
                        if count == 0 || count as usize > r.remaining() / 4 {
                            return Err(invalid("invalid external reference list"));
                        }
                        for _ in 0..count {
                            let offset = r.u32()?;
                            fixup_offset(&result, offset, true)?;
                            result.references.push((offset, name));
                        }
                    }
                    _ => return Err(invalid("unsupported external symbol type")),
                }
            },
            0x3f0 => loop {
                let words = r.u32()?;
                if words == 0 {
                    break;
                }
                let name = r.name(words)?;
                let offset = r.u32()?;
                if name.is_empty() || offset > size {
                    return Err(invalid("invalid local symbol"));
                }
                result.symbols.entry(name).or_insert(offset);
            },
            0x3f1 => return Err(invalid("HUNK_DEBUG cannot be preserved")),
            _ => return Err(invalid("unsupported section record")),
        }
    }
}

pub(crate) fn validate(unit: &HunkInputUnit<'_>) -> Result<(), ArtifactBuildError> {
    if unit.sections.is_empty() {
        return Err(invalid("empty translation unit"));
    }
    let mut definitions = BTreeSet::new();
    for section in &unit.sections {
        let mut offsets = section
            .relocations
            .iter()
            .map(|&(offset, _)| offset)
            .chain(section.references.iter().map(|&(offset, _)| offset))
            .collect::<Vec<_>>();
        offsets.sort_unstable();
        if offsets.windows(2).any(|pair| pair[1] - pair[0] < 4) {
            return Err(invalid("overlapping 32-bit fixups"));
        }
        if section
            .relocations
            .iter()
            .any(|(_, target)| *target as usize >= unit.sections.len())
        {
            return Err(invalid("relocation target outside translation unit"));
        }
        for name in section.definitions.keys() {
            if !definitions.insert(*name) {
                return Err(invalid("duplicate unit definition"));
            }
        }
    }
    Ok(())
}

pub(crate) fn read_object(bytes: &[u8]) -> Result<HunkInputUnit<'_>, ArtifactBuildError> {
    let mut r = Reader::new(bytes);
    let unit = read_unit(&mut r)?;
    if r.remaining() != 0 {
        return Err(invalid("expected a single object unit"));
    }
    Ok(unit)
}

fn read_unit<'a>(r: &mut Reader<'a>) -> Result<HunkInputUnit<'a>, ArtifactBuildError> {
    if r.u32()? != 0x3e7 {
        return Err(invalid("expected HUNK_UNIT"));
    }
    let words = r.u32()?;
    let name = r.name(words)?;
    let mut unit = HunkInputUnit {
        name,
        sections: Vec::new(),
    };
    while r.remaining() != 0 {
        let word = r.u32()?;
        if word == 0x3e7 {
            r.pos -= 4;
            break;
        }
        let (name, word) = if word == 0x3e8 {
            let words = r.u32()?;
            (r.name(words)?, r.u32()?)
        } else {
            ("", word)
        };
        unit.sections.push(section(r, name, word)?);
    }
    validate(&unit)?;
    Ok(unit)
}

fn string(pool: &[u8], offset: u16) -> Result<&str, ArtifactBuildError> {
    let offset = usize::from(offset);
    if offset > 0 && pool.get(offset - 1) != Some(&0) {
        return Err(invalid("index string offset is not a string boundary"));
    }
    let bytes = pool
        .get(offset..)
        .ok_or_else(|| invalid("index string offset outside pool"))?;
    let end = bytes
        .iter()
        .position(|b| *b == 0)
        .ok_or_else(|| invalid("unterminated index string"))?;
    std::str::from_utf8(&bytes[..end]).map_err(|_| invalid("index name is not UTF-8"))
}

pub(crate) fn read_library(bytes: &[u8]) -> Result<Vec<HunkInputUnit<'_>>, ArtifactBuildError> {
    let mut file = Reader::new(bytes);
    match file.u32()? {
        0x3e7 => {
            file.pos = 0;
            let mut units = Vec::new();
            while file.remaining() != 0 {
                units.push(read_unit(&mut file)?);
            }
            return Ok(units);
        }
        0x3fa => (),
        _ => return Err(invalid("expected a Hunk static library")),
    }
    let count = file.u32()?;
    let mut body = Reader::new(file.words(count)?);
    if file.u32()? != 0x3fb {
        return Err(invalid("expected HUNK_INDEX"));
    }
    let count = file.u32()?;
    let mut index = Reader::new(file.words(count)?);
    if file.remaining() != 0 {
        return Err(invalid("trailing data after library index"));
    }
    let pool_size = usize::from(index.u16()?);
    if pool_size == 0 || pool_size & 1 != 0 {
        return Err(invalid("invalid index string pool size"));
    }
    let pool = index.take(pool_size)?;
    let mut units = Vec::new();
    while index.remaining() > 2 {
        let name = string(pool, index.u16()?)?;
        if name.is_empty() {
            return Err(invalid("empty library unit name"));
        }
        let offset = usize::from(index.u16()?) * 4;
        if offset != body.pos {
            return Err(invalid("noncanonical or overlapping library unit offset"));
        }
        let count = index.u16()?;
        if count == 0 {
            return Err(invalid("empty library unit"));
        }
        let mut unit = HunkInputUnit {
            name,
            sections: Vec::new(),
        };
        for _ in 0..count {
            let name = string(pool, index.u16()?)?;
            let size = u32::from(index.u16()?) * 4;
            let flags = u32::from(index.u16()?);
            let (kind, memory) = kind_memory((flags & 0x3fff) | ((flags & 0xc000) << 16))?;
            let word = body.u32()?;
            let mut section = section(&mut body, name, word)?;
            if section.size != size || section.kind != kind || section.memory_type != memory {
                return Err(invalid("index section metadata disagrees with body"));
            }
            if !section.definitions.is_empty() {
                return Err(invalid("indexed definitions must reside in HUNK_INDEX"));
            }
            let count = index.u16()?;
            let mut refs = BTreeSet::new();
            for _ in 0..count {
                let name = string(pool, index.u16()?)?;
                if name.is_empty() || !refs.insert(name) {
                    return Err(invalid("invalid duplicate index reference"));
                }
            }
            let actual = section
                .references
                .iter()
                .map(|(_, name)| *name)
                .collect::<BTreeSet<_>>();
            if refs != actual {
                return Err(invalid("index references disagree with body"));
            }
            let count = index.u16()?;
            for _ in 0..count {
                let name = string(pool, index.u16()?)?;
                let value = u32::from(index.u16()?);
                let kind = index.u16()?;
                if kind != 1
                    || name.is_empty()
                    || value > size
                    || section.definitions.insert(name, value).is_some()
                {
                    return Err(invalid("unsupported or invalid indexed definition"));
                }
            }
            unit.sections.push(section);
        }
        validate(&unit)?;
        units.push(unit);
    }
    if index.remaining() == 2 && index.u16()? != 0 {
        return Err(invalid("nonzero index padding"));
    }
    if index.remaining() != 0 || body.remaining() != 0 || units.is_empty() {
        return Err(invalid("incomplete library body or index"));
    }
    Ok(units)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn words(values: &[u32]) -> Vec<u8> {
        values
            .iter()
            .flat_map(|value| value.to_be_bytes())
            .collect()
    }

    #[test]
    fn object_external_reference_and_definition() {
        let bytes = words(&[
            0x3e7, 1, 0x75000000, 0x3e8, 1, 0x63000000, 0x400003e9, 1, 0, 0x3ef, 0x01000001,
            0x64000000, 4, 0x81000001, 0x78000000, 1, 0, 0, 0x3f2,
        ]);
        let unit = read_object(&bytes).unwrap();
        assert_eq!(unit.name, "u");
        assert_eq!(unit.sections[0].name, "c");
        assert_eq!(unit.sections[0].memory_type, HunkMemoryType::Chip);
        assert_eq!(unit.sections[0].definitions["d"], 4);
        assert_eq!(unit.sections[0].references, [(0, "x")]);
        for len in 0..bytes.len() {
            assert!(
                read_object(&bytes[..len]).is_err(),
                "accepted truncation at {len}"
            );
        }
    }

    #[test]
    fn rejects_unrepresentable_records_and_bad_targets() {
        for extra in [
            vec![0x3f1, 0],
            vec![0x3ec, 1, 1, 0, 0],
            vec![0x3ec, 2, 0, 0, 2, 0],
        ] {
            let mut data = vec![0x3e7, 0, 0x3e9, 2, 0, 0];
            data.extend(extra);
            data.push(0x3f2);
            assert!(read_object(&words(&data)).is_err());
        }
    }

    #[test]
    fn unaligned_internal_fixups_pass_through_but_external_addends_require_alignment() {
        let internal = words(&[0x3e7, 0, 0x3e9, 2, 0, 0, 0x3ec, 1, 0, 1, 0, 0x3f2]);
        assert_eq!(
            read_object(&internal).unwrap().sections[0].relocations,
            [(1, 0)]
        );

        let external = words(&[
            0x3e7, 0, 0x3e9, 2, 0, 0, 0x3ef, 0x81000001, 0x66000000, 1, 1, 0, 0x3f2,
        ]);
        assert!(read_object(&external).is_err());
    }

    #[test]
    fn concatenated_units_are_library_members() {
        let mut bytes = words(&[0x3e7, 1, 0x61000000, 0x3e9, 1, 0, 0x3f2]);
        bytes.extend(words(&[0x3e7, 1, 0x62000000, 0x3ea, 1, 0, 0x3f2]));
        let units = read_library(&bytes).unwrap();
        assert_eq!(
            units.iter().map(|unit| unit.name).collect::<Vec<_>>(),
            ["a", "b"]
        );
        assert!(read_object(&bytes).is_err());
    }

    fn library() -> Vec<u8> {
        let mut bytes = words(&[0x3fa, 4, 0x3e9, 1, 0, 0x3f2, 0x3fb, 8]);
        // Even-sized pool, one unit, one section, one section-relative export.
        bytes.extend_from_slice(&[0, 6, b'u', 0, b'c', 0, b'x', 0]);
        for value in [0u16, 0, 1, 2, 1, 0x3e9, 0, 1, 4, 0, 1] {
            bytes.extend_from_slice(&value.to_be_bytes());
        }
        // Index length is 30 bytes, rounded to 32.
        bytes.extend_from_slice(&[0, 0]);
        bytes
    }

    #[test]
    fn indexed_definitions_and_corruption() {
        let bytes = library();
        let units = read_library(&bytes).unwrap();
        assert_eq!(units[0].sections[0].definitions["x"], 0);
        for len in 0..bytes.len() {
            assert!(
                read_library(&bytes[..len]).is_err(),
                "accepted truncation at {len}"
            );
        }
        let mut bad = bytes.clone();
        bad[42..44].copy_from_slice(&1u16.to_be_bytes());
        assert!(read_library(&bad).is_err());
    }
}
