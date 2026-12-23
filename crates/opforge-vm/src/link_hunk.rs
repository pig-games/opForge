// SPDX-License-Identifier: GPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};

use package::EncodingEndian;

use crate::input_hunk::{read_library, read_object, validate, HunkInputSection, HunkInputUnit};
use crate::output_artifacts::ArtifactBuildError;
use crate::output_hunk::build_hunk_payload;
use crate::output_model::{
    HunkOutputView, HunkSegmentView, LinkerOutputRelocationDisposition, OutputFixupRecord,
    OutputFixupSource, OutputFixupTarget,
};

/// Return exact Hunk export spellings for source namespace binding.
pub fn hunk_library_exports(bytes: &[u8]) -> Result<BTreeSet<&str>, ArtifactBuildError> {
    Ok(read_library(bytes)?
        .into_iter()
        .flat_map(|unit| unit.sections)
        .flat_map(|section| section.definitions.into_keys())
        .collect())
}

/// Link relocatable Amiga Hunk objects and indexed libraries into a load file.
/// The first input section supplies the executable entry point. Archive
/// members are included on demand in library order.
pub fn link_hunk_executable(
    objects: &[(&str, &[u8])],
    libraries: &[(&str, &[u8])],
) -> Result<Vec<u8>, ArtifactBuildError> {
    if objects.is_empty() {
        return Err(ArtifactBuildError::new(
            "Hunk link requires a relocatable object",
            None::<String>,
        ));
    }
    let mut link = HunkLink::default();
    for &(path, bytes) in objects {
        let unit =
            read_object(bytes).map_err(|err| ArtifactBuildError::new(err.message(), Some(path)))?;
        link.include(unit)?;
    }

    link.include_libraries(libraries)?;
    link.write()
}

pub(crate) fn link_assembled_hunk(
    input: &HunkOutputView<'_>,
    libraries: &[(&str, &[u8])],
) -> Result<Vec<u8>, ArtifactBuildError> {
    if input.relocation_disposition == LinkerOutputRelocationDisposition::Unknown {
        return build_hunk_payload(input);
    }
    let mut sections = Vec::with_capacity(input.segments.len());
    for segment in &input.segments {
        let mut relocations = Vec::new();
        let mut references = Vec::new();
        for fixup in &segment.fixups {
            let end = fixup.offset.checked_add(4).map(|end| end as usize);
            if !fixup.supports_hunk_reloc32()
                || !fixup.source_section.eq_ignore_ascii_case(&segment.name)
                || fixup.endian != EncodingEndian::Big
                || end.is_none_or(|end| end > segment.initialized_bytes.len())
                // Existing section fixups pass through to HUNK_RELOC32. Only
                // external addends are patched by the static linker.
                || (matches!(fixup.target, OutputFixupTarget::External(_)) && fixup.offset & 1 != 0)
            {
                return Err(ArtifactBuildError::new(
                    "Invalid Hunk link relocation",
                    Some(&segment.name),
                ));
            }
            match &fixup.target {
                OutputFixupTarget::Section(name) => {
                    let ordinal = input
                        .segments
                        .iter()
                        .position(|segment| segment.name.eq_ignore_ascii_case(name))
                        .ok_or_else(|| {
                            ArtifactBuildError::new(
                                "Hunk relocation target is outside output",
                                Some(name),
                            )
                        })?;
                    relocations.push((fixup.offset, ordinal as u32));
                }
                OutputFixupTarget::External(name) => references.push((fixup.offset, name.as_str())),
            }
        }
        sections.push(HunkInputSection {
            name: &segment.name,
            kind: segment.kind,
            memory_type: segment.memory_type,
            size: segment.allocation_size_bytes,
            payload: &segment.initialized_bytes,
            definitions: BTreeMap::new(),
            symbols: segment
                .symbols
                .iter()
                .flat_map(|table| table.iter().map(|(name, value)| (name.as_str(), *value)))
                .collect(),
            source_lines: segment.source_lines.as_ref(),
            relocations,
            references,
        });
    }
    let unit = HunkInputUnit { name: "", sections };
    validate(&unit)?;
    let mut link = HunkLink::default();
    link.include(unit)?;
    link.include_libraries(libraries)?;
    link.write()
}

#[derive(Default)]
struct HunkLink<'a> {
    units: Vec<(usize, HunkInputUnit<'a>)>,
    definitions: BTreeMap<&'a str, (usize, u32)>,
    needed: BTreeSet<&'a str>,
    section_count: usize,
}

impl<'a> HunkLink<'a> {
    fn include_libraries(
        &mut self,
        libraries: &[(&str, &'a [u8])],
    ) -> Result<(), ArtifactBuildError> {
        let mut members = Vec::new();
        let mut providers = BTreeMap::new();
        for &(path, bytes) in libraries {
            let units = read_library(bytes)
                .map_err(|err| ArtifactBuildError::new(err.message(), Some(path)))?;
            for unit in units {
                for name in unit
                    .sections
                    .iter()
                    .flat_map(|section| section.definitions.keys())
                {
                    providers.entry(*name).or_insert(members.len());
                }
                members.push(Some(unit));
            }
        }
        while let Some(index) = self
            .needed
            .iter()
            .filter_map(|name| providers.get(name))
            .min()
        {
            let member = members[*index]
                .take()
                .expect("a needed definition is still unselected");
            self.include(member)?;
        }
        if let Some(name) = self.needed.first() {
            return Err(ArtifactBuildError::new(
                "Unresolved Hunk symbol",
                Some(*name),
            ));
        }
        Ok(())
    }

    fn include(&mut self, unit: HunkInputUnit<'a>) -> Result<(), ArtifactBuildError> {
        let first = self.section_count;
        for (index, section) in unit.sections.iter().enumerate() {
            for (&name, &value) in &section.definitions {
                if self
                    .definitions
                    .insert(name, (first + index, value))
                    .is_some()
                {
                    return Err(ArtifactBuildError::new(
                        format!("Duplicate Hunk definition in {}", unit.name),
                        Some(name),
                    ));
                }
                self.needed.remove(name);
            }
        }
        for &(_, name) in unit.sections.iter().flat_map(|section| &section.references) {
            if !self.definitions.contains_key(name) {
                self.needed.insert(name);
            }
        }
        self.section_count += unit.sections.len();
        self.units.push((first, unit));
        Ok(())
    }

    fn write(self) -> Result<Vec<u8>, ArtifactBuildError> {
        let identifiers = self
            .units
            .iter()
            .flat_map(|(_, unit)| &unit.sections)
            .enumerate()
            .map(|(index, section)| format!("{index}:{}", section.name))
            .collect::<Vec<_>>();
        let mut segments = Vec::with_capacity(self.section_count);
        for (first, unit) in self.units {
            for (index, mut section) in unit.sections.into_iter().enumerate() {
                let id = &identifiers[first + index];
                let mut bytes = section.payload.to_vec();
                let mut fixups =
                    Vec::with_capacity(section.relocations.len() + section.references.len());
                let targets = section
                    .relocations
                    .into_iter()
                    .map(|(offset, target)| (offset, first + target as usize, 0))
                    .chain(section.references.into_iter().map(|(offset, name)| {
                        let (target, value) = self.definitions[name];
                        (offset, target, value)
                    }));
                for (offset, target, value) in targets {
                    let at = offset as usize;
                    let field = &mut bytes[at..at + 4];
                    let addend = u32::from_be_bytes(field.try_into().unwrap()).wrapping_add(value);
                    field.copy_from_slice(&addend.to_be_bytes());
                    fixups.push(OutputFixupRecord::hunk_abs32(
                        id.clone(),
                        offset,
                        addend,
                        identifiers[target].clone(),
                        EncodingEndian::Big,
                        OutputFixupSource::Data,
                    ));
                }
                section.symbols.extend(section.definitions);
                let symbols = section
                    .symbols
                    .into_iter()
                    .map(|(name, value)| (name.to_owned(), value))
                    .collect::<BTreeMap<_, _>>();
                segments.push(HunkSegmentView {
                    name: id.clone(),
                    kind: section.kind,
                    initialized_bytes: bytes.into(),
                    allocation_size_bytes: section.size,
                    memory_type: section.memory_type,
                    fixups,
                    source_lines: section.source_lines.cloned(),
                    symbols: (!symbols.is_empty()).then_some(symbols),
                });
            }
        }
        build_hunk_payload(&HunkOutputView {
            segments,
            relocation_disposition: LinkerOutputRelocationDisposition::RelocationRecordsPresent,
        })
    }
}
