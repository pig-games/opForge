// SPDX-License-Identifier: GPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet, HashMap};

use crate::output_artifacts::ArtifactBuildError;
use crate::output_components::OutputView;
use crate::output_model::{
    HunkDebugMode, HunkLibraryInput, HunkMemoryType, HunkOutputView, HunkSegmentView,
    HunkSourceLines, LinkerOutputDirective, LinkerOutputFormat, LinkerOutputRelocationDisposition,
    OutputFixupKind, OutputFixupRecord, SectionKind, SectionState, IMPLICIT_HUNK_CODE_SECTION_NAME,
};

#[path = "output_hunk_object.rs"]
mod object;
pub(crate) use object::{encode_hunk_object, validate_hunk_object_options};

const HUNK_HEADER: u32 = 0x0000_03f3;
const HUNK_CODE: u32 = 0x0000_03e9;
const HUNK_DATA: u32 = 0x0000_03ea;
const HUNK_BSS: u32 = 0x0000_03eb;
const HUNK_RELOC32: u32 = 0x0000_03ec;
const HUNK_SYMBOL: u32 = 0x0000_03f0;
const HUNK_DEBUG: u32 = 0x0000_03f1;
const HUNK_END: u32 = 0x0000_03f2;

pub(crate) fn encode_hunk(
    output: &LinkerOutputDirective,
    view: OutputView<'_>,
) -> Result<Vec<u8>, ArtifactBuildError> {
    let input = collect_hunk_output_input(output, view.sections)?;
    if view.libraries.is_empty() {
        return build_hunk_payload(&input);
    }
    link_hunk_output(&input, view.libraries)
}

pub fn build_linked_hunk_output_payload(
    output: &LinkerOutputDirective,
    sections: &HashMap<String, SectionState>,
    archives: &[HunkLibraryInput],
) -> Result<Vec<u8>, ArtifactBuildError> {
    if output.format() != Some(LinkerOutputFormat::Hunk) {
        return Err(ArtifactBuildError::new(
            "Library linking requires format=hunk",
            Some(&output.path),
        ));
    }
    validate_hunk_options(output)?;
    let input = collect_hunk_output_input(output, sections)?;
    link_hunk_output(&input, archives)
}

fn link_hunk_output(
    input: &HunkOutputView<'_>,
    archives: &[HunkLibraryInput],
) -> Result<Vec<u8>, ArtifactBuildError> {
    let paths: Vec<_> = archives
        .iter()
        .map(|archive| archive.path.to_string_lossy())
        .collect();
    let archives: Vec<_> = paths
        .iter()
        .zip(archives)
        .map(|(path, archive)| (path.as_ref(), archive.bytes.as_slice()))
        .collect();
    crate::link_hunk::link_assembled_hunk(input, &archives)
}

pub(crate) fn validate_hunk_library_options(
    output: &LinkerOutputDirective,
) -> Result<(), ArtifactBuildError> {
    if output.option("debug").is_some() {
        return Err(ArtifactBuildError::new(
            ".output debug requires format=hunk",
            Some(&output.path),
        ));
    }
    for key in output.options.keys() {
        if !matches!(key.as_str(), "sections" | "members" | "exports") {
            return Err(ArtifactBuildError::new(
                format!("format=hunklib does not support {key}"),
                Some(output.path.clone()),
            ));
        }
    }
    if output.option("members").is_some()
        && !output
            .option_text("members")
            .is_some_and(|mode| mode.eq_ignore_ascii_case("sections"))
    {
        return Err(ArtifactBuildError::new(
            "format=hunklib supports members=sections",
            Some(output.path.clone()),
        ));
    }
    if output.option("exports").is_some()
        && (output.option("members").is_some()
            || !output
                .option_text("exports")
                .is_some_and(|mode| mode.eq_ignore_ascii_case("first")))
    {
        return Err(ArtifactBuildError::new(
            "format=hunklib supports exports=first for a single archive member",
            Some(&output.path),
        ));
    }
    if output.option_text_list("sections").is_none() {
        return Err(ArtifactBuildError::new(
            "format=hunklib requires explicit sections",
            Some(output.path.clone()),
        ));
    }
    Ok(())
}

pub(crate) fn encode_hunk_library(
    output: &LinkerOutputDirective,
    view: OutputView<'_>,
) -> Result<Vec<u8>, ArtifactBuildError> {
    let split = output.option("members").is_some();
    let mut input = collect_hunk_output_input(output, view.sections)?;
    if output.option("exports").is_some() {
        for section in input.segments.iter_mut().skip(1) {
            section.symbols = None;
        }
    }
    let name = output.path.rsplit(['/', '\\', ':']).next().unwrap_or("");
    crate::output_hunk_library::build_hunk_library_payload(&input, name, split)
}

pub(crate) fn validate_hunk_options(
    output: &LinkerOutputDirective,
) -> Result<(), ArtifactBuildError> {
    if output.option("members").is_some() {
        return Err(ArtifactBuildError::new(
            ".output members requires format=hunklib",
            Some(&output.path),
        ));
    }
    if output.option("exports").is_some() {
        return Err(ArtifactBuildError::new(
            ".output exports requires format=hunklib",
            Some(&output.path),
        ));
    }
    if output.option("debug").is_some() && output.hunk_debug_mode().is_none() {
        return Err(ArtifactBuildError::new(
            "format=hunk supports debug=line or debug=full",
            Some(output.path.clone()),
        ));
    }
    for key in ["image", "fill", "loadaddr", "contiguous"] {
        if output.option(key).is_some() {
            return Err(ArtifactBuildError::new(
                format!("format=hunk does not support {key} in v0.1"),
                Some(output.path.clone()),
            ));
        }
    }
    Ok(())
}

fn collect_hunk_output_input<'a>(
    output: &LinkerOutputDirective,
    sections: &'a HashMap<String, SectionState>,
) -> Result<HunkOutputView<'a>, ArtifactBuildError> {
    let implicit_section_names;
    let section_names = if let Some(section_names) = output.option_text_list("sections") {
        section_names
    } else if sections.contains_key(IMPLICIT_HUNK_CODE_SECTION_NAME) {
        implicit_section_names = crate::output_model::implicit_hunk_section_names(sections);
        &implicit_section_names
    } else {
        return Err(ArtifactBuildError::new(
            "Missing sections option in .output",
            None::<String>,
        ));
    };

    let debug_mode = output.hunk_debug_mode();
    let library = output.format() == Some(LinkerOutputFormat::HunkLibrary);
    let object = output.format() == Some(LinkerOutputFormat::HunkObject);
    let mut segments = Vec::new();
    for section_name in section_names {
        let Some(section) = sections.get(section_name) else {
            return Err(ArtifactBuildError::new(
                "Unknown section referenced by .output",
                Some(section_name.clone()),
            ));
        };
        if let Some(message) = section.hunk_fixup_error.as_ref() {
            return Err(ArtifactBuildError::new(
                message.clone(),
                Some(section_name.clone()),
            ));
        }
        if (library || object) && section.align > 4 {
            return Err(ArtifactBuildError::new(
                format!(
                    "format={} supports section alignment through four bytes",
                    output.format_id
                ),
                Some(section_name.clone()),
            ));
        }
        if !library && !object && section.kind != SectionKind::Bss && section.bytes.is_empty() {
            continue;
        }
        let allocation_size_bytes = section.max_pc.max(section.bytes.len() as u32);
        let debug = section
            .hunk_debug
            .as_deref()
            .filter(|_| debug_mode.is_some());
        segments.push(HunkSegmentView {
            name: section_name.clone(),
            kind: section.kind,
            initialized_bytes: std::borrow::Cow::Borrowed(&section.bytes),
            allocation_size_bytes,
            memory_type: section.hunk_memory_type,
            fixups: section.output_fixups.clone(),
            source_lines: debug.map(|info| info.lines.clone()),
            symbols: if object {
                section.object_exports.as_deref().cloned()
            } else if library {
                section.hunk_exports.as_deref().cloned()
            } else if debug_mode == Some(HunkDebugMode::Full) {
                debug.and_then(|info| info.symbols.clone())
            } else {
                None
            },
        });
    }

    Ok(HunkOutputView {
        segments,
        relocation_disposition: output.relocation_disposition,
    })
}

/// Object files and indexed archives both carry relocatable units. Check
/// their shared invariants before imposing any archive index limits.
pub(crate) fn validate_translation_unit<'a>(
    input: &'a HunkOutputView<'_>,
    unit_name: &str,
    format: LinkerOutputFormat,
) -> Result<Option<&'a str>, ArtifactBuildError> {
    let invalid = |message: &str| {
        ArtifactBuildError::new(
            format!("format={} {message}", format.format_id()),
            None::<String>,
        )
    };
    if input.segments.is_empty() || unit_name.is_empty() {
        return Err(invalid("requires a named, nonempty translation unit"));
    }
    if input.relocation_disposition == LinkerOutputRelocationDisposition::Unknown {
        return Err(invalid("requires known relocation disposition"));
    }
    let mut names = BTreeSet::new();
    let mut exports = BTreeSet::new();
    for segment in &input.segments {
        if !names.insert(segment.name.to_ascii_lowercase()) {
            return Err(invalid("requires unique section names"));
        }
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
        if input.relocation_disposition == LinkerOutputRelocationDisposition::ProvenRelocationFree
            && !segment.fixups.is_empty()
        {
            return Err(invalid(
                "relocation-free disposition conflicts with fixup records",
            ));
        }
        if let Some(symbols) = &segment.symbols {
            for (name, offset) in symbols {
                if name.is_empty() || !exports.insert(name.as_str()) {
                    return Err(invalid("requires nonempty unique export names"));
                }
                if *offset > segment.allocation_size_bytes {
                    return Err(invalid("export offset exceeds section"));
                }
            }
        }
    }
    Ok(exports.first().copied())
}

pub(crate) fn build_hunk_payload(
    input: &HunkOutputView<'_>,
) -> Result<Vec<u8>, ArtifactBuildError> {
    match input.relocation_disposition {
        LinkerOutputRelocationDisposition::ProvenRelocationFree => {
            if input
                .segments
                .iter()
                .any(|segment| !segment.fixups.is_empty())
            {
                return Err(ArtifactBuildError::new(
                    "format=hunk relocation-free disposition conflicts with fixup records",
                    None::<String>,
                ));
            }
        }
        LinkerOutputRelocationDisposition::RelocationRecordsPresent => {}
        LinkerOutputRelocationDisposition::Unknown => {
            return Err(ArtifactBuildError::new(
                "format=hunk requires explicit relocation-free proof in v0.1",
                None::<String>,
            ));
        }
    }

    if input.segments.is_empty() {
        return Err(ArtifactBuildError::new(
            "format=hunk requires at least one emitted segment in v0.1",
            None::<String>,
        ));
    }
    if input.segments[0].kind != SectionKind::Code {
        return Err(ArtifactBuildError::new(
            "format=hunk requires the first emitted segment to be code",
            Some(input.segments[0].name.clone()),
        ));
    }

    let segment_count = u32::try_from(input.segments.len()).map_err(|_| {
        ArtifactBuildError::new(
            "format=hunk segment count exceeds supported range",
            None::<String>,
        )
    })?;

    let mut bytes = Vec::new();
    push_be_u32(&mut bytes, HUNK_HEADER);
    push_be_u32(&mut bytes, 0);
    push_be_u32(&mut bytes, segment_count);
    push_be_u32(&mut bytes, 0);
    push_be_u32(&mut bytes, segment_count - 1);
    for segment in &input.segments {
        let allocation_longwords = longword_count(segment.allocation_size_bytes)?;
        push_be_u32(
            &mut bytes,
            allocation_longwords | segment.memory_type.segment_bits(),
        );
    }

    for segment in &input.segments {
        append_segment_body(&mut bytes, segment, LinkerOutputFormat::Hunk)?;
        if input.relocation_disposition
            == LinkerOutputRelocationDisposition::RelocationRecordsPresent
        {
            append_relocation_hunks(&mut bytes, segment, &input.segments)?;
        }
        if let Some(symbols) = &segment.symbols {
            if !symbols.is_empty() {
                push_be_u32(&mut bytes, HUNK_SYMBOL);
                for (name, offset) in symbols {
                    let name_words = debug_name_words(name)?;
                    push_be_u32(&mut bytes, name_words);
                    append_padded_name(&mut bytes, name, name_words);
                    push_be_u32(&mut bytes, *offset);
                }
                push_be_u32(&mut bytes, 0);
            }
        }
        if let Some(lines) = &segment.source_lines {
            append_line_debug_hunks(&mut bytes, lines)?;
        }
        push_be_u32(&mut bytes, HUNK_END);
    }

    Ok(bytes)
}

pub(crate) fn append_segment_body(
    bytes: &mut Vec<u8>,
    segment: &HunkSegmentView<'_>,
    format: LinkerOutputFormat,
) -> Result<(), ArtifactBuildError> {
    push_be_u32(
        bytes,
        hunk_kind_word(segment.kind)
            | if format != LinkerOutputFormat::Hunk {
                segment.memory_type.segment_bits()
            } else {
                0
            },
    );
    let payload_size_bytes = if segment.kind == SectionKind::Bss {
        segment.allocation_size_bytes
    } else {
        u32::try_from(segment.initialized_bytes.len()).map_err(|_| {
            ArtifactBuildError::new(
                "format=hunk payload exceeds supported size",
                Some(segment.name.clone()),
            )
        })?
    };
    push_be_u32(bytes, longword_count(payload_size_bytes)?);
    if segment.kind != SectionKind::Bss {
        bytes.extend_from_slice(&segment.initialized_bytes);
        let padded_len = padded_byte_len(segment.initialized_bytes.len())?;
        let padding = padded_len - segment.initialized_bytes.len();
        if format == LinkerOutputFormat::HunkObject
            && segment.kind == SectionKind::Code
            && padding == 2
        {
            // The Amiga object convention uses a complete padding word only
            // when the code ends on a word boundary. Odd tails are zero-filled.
            bytes.extend_from_slice(&[0x4e, 0x71]);
        } else {
            bytes.resize(bytes.len() + padding, 0);
        }
    }
    Ok(())
}

fn append_line_debug_hunks(
    bytes: &mut Vec<u8>,
    files: &HunkSourceLines,
) -> Result<(), ArtifactBuildError> {
    for (file, lines) in files {
        let overflow = || {
            ArtifactBuildError::new(
                "format=hunk LINE debug block exceeds supported size",
                Some(file.clone()),
            )
        };
        let name_words = debug_name_words(file)?;
        let line_words = u32::try_from(lines.len())
            .ok()
            .and_then(|count| count.checked_mul(2))
            .ok_or_else(overflow)?;
        let payload_words = (3 + name_words)
            .checked_add(line_words)
            .ok_or_else(overflow)?;
        push_be_u32(bytes, HUNK_DEBUG);
        push_be_u32(bytes, payload_words);
        push_be_u32(bytes, 0); // Offsets are relative to the start of this hunk.
        bytes.extend_from_slice(b"LINE");
        push_be_u32(bytes, name_words);
        append_padded_name(bytes, file, name_words);
        for line in lines {
            push_be_u32(bytes, line.line);
            push_be_u32(bytes, line.offset);
        }
    }
    Ok(())
}

fn debug_name_words(name: &str) -> Result<u32, ArtifactBuildError> {
    let bytes = u32::try_from(name.len())
        .ok()
        .and_then(|len| len.checked_add(1))
        .ok_or_else(|| {
            ArtifactBuildError::new(
                "format=hunk debug name exceeds supported size",
                None::<String>,
            )
        })?;
    longword_count(bytes)
}

fn append_padded_name(bytes: &mut Vec<u8>, name: &str, words: u32) {
    bytes.extend_from_slice(name.as_bytes());
    bytes.resize(bytes.len() + (words as usize * 4 - name.len()), 0);
}

pub(crate) fn append_relocation_hunks(
    bytes: &mut Vec<u8>,
    segment: &HunkSegmentView<'_>,
    all_segments: &[HunkSegmentView<'_>],
) -> Result<(), ArtifactBuildError> {
    let groups = group_relocations(segment, all_segments)?;
    append_relocation_groups(bytes, groups, &segment.name)
}

pub(crate) fn group_relocations(
    segment: &HunkSegmentView<'_>,
    all_segments: &[HunkSegmentView<'_>],
) -> Result<BTreeMap<usize, Vec<u32>>, ArtifactBuildError> {
    group_section_relocations(segment, all_segments, &segment.fixups)
}

/// Executables and archives must account for every fixup as a section
/// relocation. A standalone unit can split external references into HUNK_EXT.
fn group_section_relocations<'a>(
    segment: &HunkSegmentView<'_>,
    all_segments: &[HunkSegmentView<'_>],
    fixups: impl IntoIterator<Item = &'a OutputFixupRecord>,
) -> Result<BTreeMap<usize, Vec<u32>>, ArtifactBuildError> {
    let mut groups = BTreeMap::<usize, Vec<u32>>::new();
    if segment.fixups.is_empty() {
        return Ok(groups);
    }

    let payload_len = u32::try_from(segment.initialized_bytes.len()).map_err(|_| {
        ArtifactBuildError::new(
            "format=hunk payload exceeds supported size",
            Some(segment.name.clone()),
        )
    })?;

    for fixup in fixups {
        if !fixup.source_section.eq_ignore_ascii_case(&segment.name) {
            return Err(ArtifactBuildError::new(
                "format=hunk fixup source section does not match emitted segment",
                Some(segment.name.clone()),
            ));
        }
        if fixup.kind != OutputFixupKind::Abs32 || !fixup.supports_hunk_reloc32() {
            return Err(ArtifactBuildError::new(
                "format=hunk only supports HUNK_RELOC32 records in v0.2",
                Some(segment.name.clone()),
            ));
        }
        let Some(target_section) = fixup.target_section_name() else {
            return Err(ArtifactBuildError::new(
                "format=hunk fixup target is not a section",
                Some(segment.name.clone()),
            ));
        };
        let Some(target_index) = all_segments
            .iter()
            .position(|target| target.name.eq_ignore_ascii_case(target_section))
        else {
            return Err(ArtifactBuildError::new(
                "format=hunk relocation references unknown target section",
                Some(target_section.to_string()),
            ));
        };
        if fixup
            .offset
            .checked_add(4)
            .is_none_or(|end| end > payload_len)
        {
            return Err(ArtifactBuildError::new(
                "format=hunk relocation offset exceeds initialized payload",
                Some(segment.name.clone()),
            ));
        }
        groups.entry(target_index).or_default().push(fixup.offset);
    }

    for offsets in groups.values_mut() {
        offsets.sort_unstable();
    }
    Ok(groups)
}

pub(crate) fn append_relocation_groups(
    bytes: &mut Vec<u8>,
    groups: BTreeMap<usize, Vec<u32>>,
    section_name: &str,
) -> Result<(), ArtifactBuildError> {
    if groups.is_empty() {
        return Ok(());
    }
    push_be_u32(bytes, HUNK_RELOC32);
    for (target_index, offsets) in groups {
        push_be_u32(
            bytes,
            u32::try_from(offsets.len()).map_err(|_| {
                ArtifactBuildError::new(
                    "format=hunk relocation count exceeds supported range",
                    Some(section_name.to_owned()),
                )
            })?,
        );
        push_be_u32(bytes, u32::try_from(target_index).unwrap_or(u32::MAX));
        for offset in offsets {
            push_be_u32(bytes, offset);
        }
    }
    push_be_u32(bytes, 0);
    Ok(())
}

pub(crate) fn hunk_kind_word(kind: SectionKind) -> u32 {
    match kind {
        SectionKind::Code => HUNK_CODE,
        SectionKind::Data => HUNK_DATA,
        SectionKind::Bss => HUNK_BSS,
    }
}

pub(crate) fn push_be_u32(bytes: &mut Vec<u8>, value: u32) {
    bytes.extend_from_slice(&value.to_be_bytes());
}

pub(crate) fn longword_count(byte_len: u32) -> Result<u32, ArtifactBuildError> {
    let padded = byte_len.checked_add(3).ok_or_else(|| {
        ArtifactBuildError::new("format=hunk size arithmetic overflow", None::<String>)
    })?;
    Ok(padded / 4)
}

pub(crate) fn padded_byte_len(byte_len: usize) -> Result<usize, ArtifactBuildError> {
    let rem = byte_len % 4;
    if rem == 0 {
        Ok(byte_len)
    } else {
        byte_len.checked_add(4 - rem).ok_or_else(|| {
            ArtifactBuildError::new("format=hunk size arithmetic overflow", None::<String>)
        })
    }
}
