// SPDX-License-Identifier: GPL-3.0-or-later

//! Output model facade over partitioned `.opasm` artifact stages.

use std::collections::{HashMap, HashSet};

use types::image::ImageStore;
use vm::output_components::BUILTIN_OUTPUTS;
use vm::output_model::{OutputFixupRecord, OutputFixupSource, IMPLICIT_HUNK_CODE_SECTION_NAME};

pub use types::artifacts::{
    format_addr, render_dependencies, render_labels, DependencyOutputPolicy, LabelOutputFormat,
    OutputFormat,
};
pub use vm::output_model::{
    anchor_relative_output_path, is_valid_hex_2, resolve_bin_path_checked,
    resolve_output_path_checked, HunkMemoryType, HunkOutputInput, HunkSegmentInput,
    LinkerOutputOptionValue, LinkerOutputRelocationDisposition,
};
pub use vm::vm_opasm::{
    build_export_sections_payloads, build_mapfile_text, parse_bin_output_arg, parse_bin_range_str,
    resolve_bin_path, resolve_output_base, resolve_output_path, BinOutputSpec, BinRange,
    ExportSectionsDirective, ExportSectionsFormat, ExportSectionsInclude, LinkerOutputDirective,
    LinkerOutputFormat, MapFileDirective, MapSymbolsMode, OutputConfig, PlacedSectionInfo,
    PlacementDirective, RegionState, RootMetadata, SectionKind, SectionOptions, SectionState,
};

use crate::error::{AsmError, AsmErrorKind};

const IMAGE_BATCH: usize = 512;

/// Only the pass-two traversal writes the flat image. Group adjacent lines
/// while it has exclusive access, retaining the original order of all writes.
pub(crate) struct Pass2Image<'a> {
    image: &'a mut ImageStore,
    start: u32,
    pending: [u8; IMAGE_BATCH],
    used: usize,
}

impl<'a> Pass2Image<'a> {
    pub(crate) fn new(image: &'a mut ImageStore) -> Self {
        Self {
            image,
            start: 0,
            pending: [0; IMAGE_BATCH],
            used: 0,
        }
    }

    pub(crate) fn store_slice(&mut self, addr: u32, bytes: &[u8]) {
        if bytes.len() > self.pending.len() - self.used
            || self.start.checked_add(self.used as u32) != Some(addr)
        {
            self.flush();
        }
        if bytes.len() >= self.pending.len() {
            self.image.store_slice(addr, bytes);
            return;
        }
        if self.used == 0 {
            self.start = addr;
        }
        let end = self.used + bytes.len();
        self.pending[self.used..end].copy_from_slice(bytes);
        self.used = end;
    }

    fn flush(&mut self) {
        if self.used != 0 {
            self.image
                .store_slice(self.start, &self.pending[..self.used]);
            self.used = 0;
        }
    }
}

impl Drop for Pass2Image<'_> {
    fn drop(&mut self) {
        // Listing and loop errors may end traversal before the last line.
        // ImageStore retains any write error for subsequent readers.
        self.flush();
    }
}

pub(crate) struct HunkListingSections<'a> {
    sections: HashSet<&'a str>,
    all_sections: bool,
}

impl<'a> HunkListingSections<'a> {
    pub(crate) fn from_outputs(
        outputs: &'a [LinkerOutputDirective],
        implicit: bool,
    ) -> Option<Self> {
        let mut hunks = outputs
            .iter()
            .filter(|output| BUILTIN_OUTPUTS.requirements(output).relocations)
            .peekable();
        if !implicit && hunks.peek().is_none() {
            return None;
        }
        let mut sections = HashSet::new();
        let mut all_sections = implicit;
        if implicit {
            sections.insert(IMPLICIT_HUNK_CODE_SECTION_NAME);
        }
        for output in hunks {
            if let Some(names) = output.option_text_list("sections") {
                sections.extend(names.iter().map(String::as_str));
            } else {
                all_sections = true;
            }
        }
        Some(Self {
            sections,
            all_sections,
        })
    }

    pub(crate) fn keeps_addend(&self, fixup: &OutputFixupRecord, source: &str) -> bool {
        fixup.source == OutputFixupSource::Data
            || self.all_sections
            || self.sections.contains(source)
    }
}

pub fn section_kind_name(kind: SectionKind) -> &'static str {
    match kind {
        SectionKind::Code => "code",
        SectionKind::Data => "data",
        SectionKind::Bss => "bss",
    }
}

pub fn build_linker_output_payload(
    output: &LinkerOutputDirective,
    sections: &HashMap<String, SectionState>,
) -> Result<Vec<u8>, AsmError> {
    vm::vm_opasm::build_linker_output_payload(output, sections)
        .map_err(|err| AsmError::new(AsmErrorKind::Directive, err.message(), err.subject()))
}

#[cfg(test)]
mod tests {
    use super::{ImageStore, Pass2Image};

    #[test]
    fn flat_image_does_not_join_wrapped_addresses_or_lose_overflow() {
        let mut image = ImageStore::new();
        {
            let mut writer = Pass2Image::new(&mut image);
            writer.store_slice(u32::MAX, &[1]);
            writer.store_slice(0, &[2]);
            writer.store_slice(1, &[3; 512]);
        }
        let entries = image.entries().unwrap();
        assert_eq!(&entries[..3], &[(u32::MAX, 1), (0, 2), (1, 3)]);
        assert_eq!(entries.last(), Some(&(512, 3)));
        {
            let mut writer = Pass2Image::new(&mut image);
            writer.store_slice(u32::MAX - 1, &[4]);
            writer.store_slice(u32::MAX, &[5, 6]);
            writer.store_slice(0, &[7]);
        }
        assert_eq!(image.num_entries(), 516);
        assert_eq!(
            image.entries().unwrap_err().kind(),
            std::io::ErrorKind::InvalidInput
        );
    }
}
