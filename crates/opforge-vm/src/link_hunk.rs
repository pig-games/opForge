// SPDX-License-Identifier: GPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};

use package::EncodingEndian;

use crate::input_hunk::{read_library, read_object, HunkInputUnit};
use crate::output_artifacts::ArtifactBuildError;
use crate::output_hunk::build_hunk_payload;
use crate::output_model::{
    HunkOutputInput, HunkSegmentInput, LinkerOutputRelocationDisposition, OutputFixupRecord,
    OutputFixupSource,
};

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
    while let Some(index) = link
        .needed
        .iter()
        .filter_map(|name| providers.get(name))
        .min()
    {
        let member = members[*index]
            .take()
            .expect("a needed definition is still unselected");
        link.include(member)?;
    }
    if let Some(name) = link.needed.first() {
        return Err(ArtifactBuildError::new(
            "Unresolved Hunk symbol",
            Some(*name),
        ));
    }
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
                segments.push(HunkSegmentInput {
                    name: id.clone(),
                    kind: section.kind,
                    initialized_bytes: bytes,
                    allocation_size_bytes: section.size,
                    memory_type: section.memory_type,
                    fixups,
                    source_lines: None,
                    symbols: (!symbols.is_empty()).then_some(symbols),
                });
            }
        }
        build_hunk_payload(&HunkOutputInput {
            segments,
            relocation_disposition: LinkerOutputRelocationDisposition::RelocationRecordsPresent,
        })
    }
}
