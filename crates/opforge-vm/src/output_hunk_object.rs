// SPDX-License-Identifier: GPL-3.0-or-later
//! Standalone Amiga relocatable units, without an archive index or a load header.
use super::{
    append_relocation_hunks, append_segment_body, collect_hunk_output_input, longword_count,
    push_be_u32, validate_translation_unit, ArtifactBuildError, HunkOutputInput,
    LinkerOutputDirective, LinkerOutputFormat, OutputView, HUNK_END,
    IMPLICIT_HUNK_CODE_SECTION_NAME,
};
use package::EncodingEndian;

const HUNK_UNIT: u32 = 0x3e7;
const HUNK_NAME: u32 = 0x3e8;
const HUNK_EXT: u32 = 0x3ef;
const EXT_DEF: u32 = 1 << 24;

fn invalid(message: &str) -> ArtifactBuildError {
    ArtifactBuildError::new(format!("format=hunk-object {message}"), None::<String>)
}

pub(crate) fn validate_hunk_object_options(
    output: &LinkerOutputDirective,
) -> Result<(), ArtifactBuildError> {
    for key in output.options.keys() {
        if key != "sections" {
            return Err(ArtifactBuildError::new(
                format!("format=hunk-object does not support {key}"),
                Some(&output.path),
            ));
        }
    }
    if output.option("sections").is_some() && output.option_text_list("sections").is_none() {
        return Err(invalid("requires a section list for sections"));
    }
    Ok(())
}

pub(crate) fn encode_hunk_object(
    output: &LinkerOutputDirective,
    view: OutputView<'_>,
) -> Result<Vec<u8>, ArtifactBuildError> {
    if !view.libraries.is_empty() {
        return Err(invalid("cannot link external libraries"));
    }
    let input = collect_hunk_output_input(output, view.sections)?;
    let unit_name = output.path.rsplit(['/', '\\', ':']).next().unwrap_or("");
    build_hunk_object_payload(&input, unit_name)
}

fn append_name(bytes: &mut Vec<u8>, name: &str, tag: u32) -> Result<(), ArtifactBuildError> {
    if name.is_empty() || name.as_bytes().contains(&0) {
        return Err(invalid("requires nonempty names without NUL bytes"));
    }
    // A name occupying an exact number of longwords has no terminator.
    let words = longword_count(u32::try_from(name.len()).map_err(|_| invalid("name too long"))?)?;
    if tag != 0 && words > 0x00ff_ffff {
        return Err(invalid("export name exceeds 24-bit longword count"));
    }
    push_be_u32(bytes, tag | words);
    super::append_padded_name(bytes, name, words);
    Ok(())
}

fn build_hunk_object_payload(
    input: &HunkOutputInput,
    unit_name: &str,
) -> Result<Vec<u8>, ArtifactBuildError> {
    validate_translation_unit(input, unit_name, LinkerOutputFormat::HunkObject)?;
    let mut bytes = Vec::new();
    push_be_u32(&mut bytes, HUNK_UNIT);
    append_name(&mut bytes, unit_name, 0)?;
    for segment in &input.segments {
        push_be_u32(&mut bytes, HUNK_NAME);
        let name = match segment.name.as_str() {
            IMPLICIT_HUNK_CODE_SECTION_NAME => "CODE",
            name => name,
        };
        append_name(&mut bytes, name, 0)?;
        append_segment_body(&mut bytes, segment, LinkerOutputFormat::HunkObject)?;
        let mut offsets = Vec::with_capacity(segment.fixups.len());
        for fixup in &segment.fixups {
            if fixup.endian != EncodingEndian::Big || fixup.target_section_name().is_none() {
                return Err(invalid("requires big-endian section relocations"));
            }
            let field = segment
                .initialized_bytes
                .get(fixup.offset as usize..)
                .and_then(|bytes| bytes.first_chunk::<4>());
            if field != Some(&fixup.encoded_addend.to_be_bytes()) {
                return Err(invalid(
                    "relocation field is missing or differs from its addend",
                ));
            }
            offsets.push(fixup.offset);
        }
        offsets.sort_unstable();
        if offsets.windows(2).any(|p| p[1] - p[0] < 4) {
            return Err(invalid("overlapping relocation fields"));
        }
        append_relocation_hunks(&mut bytes, segment, &input.segments)?;
        if let Some(exports) = segment
            .symbols
            .as_ref()
            .filter(|exports| !exports.is_empty())
        {
            push_be_u32(&mut bytes, HUNK_EXT);
            for (name, offset) in exports {
                append_name(&mut bytes, name, EXT_DEF)?;
                push_be_u32(&mut bytes, *offset);
            }
            push_be_u32(&mut bytes, 0);
        }
        push_be_u32(&mut bytes, HUNK_END);
    }
    Ok(bytes)
}

#[cfg(test)]
mod tests {
    use std::collections::{BTreeMap, HashMap};

    use super::*;
    use crate::input_hunk::read_object;
    use crate::output_model::{
        HunkMemoryType, LinkerOutputOptionValue, LinkerOutputRelocationDisposition,
        OutputFixupRecord, OutputFixupSource, OutputFixupTarget, SectionKind, SectionState,
    };

    fn request() -> LinkerOutputDirective {
        LinkerOutputDirective {
            path: "obj/test.o".into(),
            format_id: "hunk-object".into(),
            options: BTreeMap::new(),
            relocation_disposition: LinkerOutputRelocationDisposition::ProvenRelocationFree,
        }
    }

    fn emit(
        output: &LinkerOutputDirective,
        sections: &HashMap<String, SectionState>,
    ) -> Result<Vec<u8>, ArtifactBuildError> {
        validate_hunk_object_options(output)?;
        encode_hunk_object(
            output,
            OutputView {
                sections,
                libraries: &[],
            },
        )
    }

    #[test]
    fn implicit_code_has_only_the_requested_exact_export_and_word_padding() {
        // Apollo vasm 2.0g -Fhunk -m68080 -m68881 -opt-speed -kick1hunks
        // -nosym for "nop / _FoO: / moveq #42,d0 / rts" with XDEF _FoO.
        // Our unit name follows the output basename (test.o, vasm uses test.s).
        let code = SectionState {
            bytes: vec![0x4e, 0x71, 0x70, 0x2a, 0x4e, 0x75],
            object_exports: Some(Box::new(BTreeMap::from([("_FoO".into(), 2)]))),
            hunk_exports: Some(Box::new(BTreeMap::from([("module.private".into(), 0)]))),
            ..SectionState::default()
        };
        let sections = HashMap::from([(IMPLICIT_HUNK_CODE_SECTION_NAME.to_owned(), code)]);
        let bytes = emit(&request(), &sections).unwrap();
        let words = [
            0x3e7_u32, 2, 0x74657374, 0x2e6f0000, 0x3e8, 1, 0x434f4445, 0x3e9, 2, 0x4e71702a,
            0x4e754e71, 0x3ef, 0x01000001, 0x5f466f4f, 2, 0, 0x3f2,
        ];
        assert_eq!(
            bytes,
            words
                .into_iter()
                .flat_map(u32::to_be_bytes)
                .collect::<Vec<_>>()
        );
        let unit = read_object(&bytes).unwrap();
        assert_eq!(unit.sections[0].definitions, BTreeMap::from([("_FoO", 2)]));
    }

    #[test]
    fn named_sections_keep_memory_flags_local_addends_and_full_width_exports() {
        let mut output = request();
        output.relocation_disposition = LinkerOutputRelocationDisposition::RelocationRecordsPresent;
        output.options.insert(
            "sections".into(),
            LinkerOutputOptionValue::TextList(vec!["Text".into(), "Data".into(), "Pool".into()]),
        );
        let code = SectionState {
            bytes: vec![0, 0, 0, 4, 0xab],
            output_fixups: vec![OutputFixupRecord::hunk_abs32(
                "Text".into(),
                0,
                4,
                "Pool".into(),
                EncodingEndian::Big,
                OutputFixupSource::Data,
            )],
            ..SectionState::default()
        };
        let data = SectionState {
            kind: SectionKind::Data,
            bytes: vec![1, 2],
            hunk_memory_type: HunkMemoryType::Chip,
            ..SectionState::default()
        };
        let pool = SectionState {
            kind: SectionKind::Bss,
            max_pc: 0x10001,
            hunk_memory_type: HunkMemoryType::Fast,
            object_exports: Some(Box::new(BTreeMap::from([("_tail".into(), 0x10000)]))),
            ..SectionState::default()
        };
        let sections = HashMap::from([
            ("Text".into(), code),
            ("Data".into(), data),
            ("Pool".into(), pool),
        ]);
        let bytes = emit(&output, &sections).unwrap();
        let unit = read_object(&bytes).unwrap();
        assert_eq!(unit.sections.len(), 3);
        assert_eq!(unit.sections[0].name, "Text");
        assert_eq!(unit.sections[0].payload, [0, 0, 0, 4, 0xab, 0, 0, 0]);
        assert_eq!(unit.sections[0].relocations, [(0, 2)]);
        assert_eq!(unit.sections[1].memory_type, HunkMemoryType::Chip);
        assert_eq!(unit.sections[1].payload, [1, 2, 0, 0]);
        assert_eq!(unit.sections[2].memory_type, HunkMemoryType::Fast);
        assert_eq!(unit.sections[2].size, 0x10004);
        assert!(unit.sections[2].payload.is_empty());
        assert_eq!(unit.sections[2].definitions["_tail"], 0x10000);
    }

    #[test]
    fn invalid_options_relocations_and_exports_fail_closed() {
        let mut output = request();
        let key = IMPLICIT_HUNK_CODE_SECTION_NAME;
        let mut code = SectionState {
            bytes: vec![0; 4],
            ..SectionState::default()
        };
        let check = |o: &LinkerOutputDirective, c: &SectionState| {
            assert!(emit(o, &HashMap::from([(key.to_owned(), c.clone())])).is_err());
        };
        output
            .options
            .insert("debug".into(), LinkerOutputOptionValue::Text("full".into()));
        check(&output, &code);
        output.options.clear();
        for (name, offset) in [("", 0), ("bad\0name", 0), ("outside", 5)] {
            code.object_exports = Some(Box::new(BTreeMap::from([(name.into(), offset)])));
            check(&output, &code);
        }
        code.object_exports = None;
        let mut fixup = OutputFixupRecord::hunk_abs32(
            key.into(),
            0,
            0,
            key.into(),
            EncodingEndian::Big,
            OutputFixupSource::Data,
        );
        code.output_fixups.push(fixup.clone());
        check(&output, &code);
        output.relocation_disposition = LinkerOutputRelocationDisposition::RelocationRecordsPresent;
        code.output_fixups.push(fixup.clone());
        check(&output, &code);
        code.output_fixups.pop();
        code.output_fixups[0].encoded_addend = 4;
        check(&output, &code);
        code.output_fixups[0].encoded_addend = 0;
        code.output_fixups[0].endian = EncodingEndian::Little;
        check(&output, &code);
        fixup.target = OutputFixupTarget::External("_external".into());
        code.output_fixups = vec![fixup];
        check(&output, &code);
    }
}
