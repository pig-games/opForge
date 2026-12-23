// SPDX-License-Identifier: GPL-3.0-or-later
//! Standalone Amiga relocatable units, without an archive index or a load header.
use super::{
    append_relocation_groups, append_segment_body, collect_hunk_output_input,
    group_section_relocations, longword_count, push_be_u32, validate_translation_unit,
    ArtifactBuildError, HunkOutputView, LinkerOutputDirective, LinkerOutputFormat, OutputView,
    HUNK_END, IMPLICIT_HUNK_CODE_SECTION_NAME,
};
use crate::output_model::{HunkSegmentView, OutputFixupKind, OutputFixupSource, OutputFixupTarget};
use package::EncodingEndian;
use std::collections::{BTreeMap, BTreeSet};

const HUNK_UNIT: u32 = 0x3e7;
const HUNK_NAME: u32 = 0x3e8;
const HUNK_EXT: u32 = 0x3ef;
const EXT_DEF: u32 = 1 << 24;
const EXT_ABS: u32 = 2 << 24;
const EXT_REF32: u32 = 129 << 24;
const EXT_REF16: u32 = 131 << 24;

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
    build_hunk_object_payload(&input, unit_name, view)
}

fn append_name(bytes: &mut Vec<u8>, name: &str, tag: u32) -> Result<(), ArtifactBuildError> {
    if name.is_empty() || name.as_bytes().contains(&0) {
        return Err(invalid("requires nonempty names without NUL bytes"));
    }
    // A name occupying an exact number of longwords has no terminator.
    let words = longword_count(u32::try_from(name.len()).map_err(|_| invalid("name too long"))?)?;
    if tag != 0 && words > 0x00ff_ffff {
        return Err(invalid("external name exceeds 24-bit longword count"));
    }
    push_be_u32(bytes, tag | words);
    super::append_padded_name(bytes, name, words);
    Ok(())
}

struct References<'a> {
    tag: u32,
    name: &'a str,
    offsets: Vec<u32>,
}

/// Validate the entire field sequence together, including overlaps between
/// different widths, external names and local section relocations.
fn external_references<'a>(
    segment: &'a HunkSegmentView<'_>,
    definitions: &BTreeSet<&str>,
) -> Result<Vec<References<'a>>, ArtifactBuildError> {
    let mut fields: Vec<_> = segment.fixups.iter().collect();
    fields.sort_unstable_by_key(|fixup| fixup.offset);
    let mut group_index = BTreeMap::new();
    let mut groups = Vec::new();
    let mut end = 0;
    for fixup in fields {
        if fixup.endian != EncodingEndian::Big
            || !fixup.source_section.eq_ignore_ascii_case(&segment.name)
        {
            return Err(invalid(
                "requires big-endian relocations in their source section",
            ));
        }
        let external = matches!(fixup.target, OutputFixupTarget::External(_));
        let (width, tag) = match fixup.kind {
            OutputFixupKind::Abs32 if fixup.supports_hunk_reloc32() => (4, EXT_REF32),
            // This tag is verified for displacement fields resolved by the
            // Amiga linker against absolute vector values. Keep the field's
            // original bits, without adding or subtracting a PC bias here.
            OutputFixupKind::ExternalDisplacement16
                if external
                    && fixup.source == OutputFixupSource::Instruction
                    && fixup.encoded_addend <= u32::from(u16::MAX) =>
            {
                (2, EXT_REF16)
            }
            _ => return Err(invalid("unsupported relocation field")),
        };
        if fixup.offset < end {
            return Err(invalid("overlapping relocation fields"));
        }
        end = fixup
            .offset
            .checked_add(width)
            .ok_or_else(|| invalid("relocation offset overflow"))?;
        let bits = fixup.encoded_addend.to_be_bytes();
        if segment
            .initialized_bytes
            .get(fixup.offset as usize..end as usize)
            != Some(&bits[4 - width as usize..])
        {
            return Err(invalid(
                "relocation field is missing or differs from its addend",
            ));
        }
        if let OutputFixupTarget::External(name) = &fixup.target {
            if fixup.offset & 1 != 0 {
                return Err(invalid("external reference must be word-aligned"));
            }
            if definitions.contains(name.as_str()) {
                return Err(invalid(
                    "external reference conflicts with a definition in this unit",
                ));
            }
            // Emit groups in order of first use. A single symbol may have
            // both displacement and absolute references in this section.
            let index = group_index.entry((tag, name)).or_insert_with(|| {
                groups.push(References {
                    tag,
                    name,
                    offsets: Vec::new(),
                });
                groups.len() - 1
            });
            groups[*index].offsets.push(fixup.offset);
        }
    }
    Ok(groups)
}

fn build_hunk_object_payload(
    input: &HunkOutputView<'_>,
    unit_name: &str,
    view: OutputView<'_>,
) -> Result<Vec<u8>, ArtifactBuildError> {
    validate_translation_unit(input, unit_name, LinkerOutputFormat::HunkObject)?;
    let absolute = |segment: &HunkSegmentView<'_>| {
        view.sections[&segment.name]
            .object_absolute_exports
            .as_deref()
    };
    let mut definitions = BTreeSet::new();
    for segment in &input.segments {
        for symbols in [segment.symbols.as_ref(), absolute(segment)]
            .into_iter()
            .flatten()
        {
            for name in symbols.keys() {
                if !definitions.insert(name.as_str()) {
                    return Err(invalid("duplicate object definition"));
                }
            }
        }
    }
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
        let references = external_references(segment, &definitions)?;
        let local = segment
            .fixups
            .iter()
            .filter(|fixup| fixup.target_section_name().is_some());
        let groups = group_section_relocations(segment, &input.segments, local)?;
        append_relocation_groups(&mut bytes, groups, &segment.name)?;
        let exports = [
            (EXT_ABS, absolute(segment)),
            (EXT_DEF, segment.symbols.as_ref()),
        ];
        if !references.is_empty()
            || exports
                .iter()
                .any(|(_, symbols)| symbols.is_some_and(|s| !s.is_empty()))
        {
            push_be_u32(&mut bytes, HUNK_EXT);
            for group in references {
                append_name(&mut bytes, group.name, group.tag)?;
                push_be_u32(
                    &mut bytes,
                    u32::try_from(group.offsets.len())
                        .map_err(|_| invalid("external reference count overflow"))?,
                );
                for offset in group.offsets {
                    push_be_u32(&mut bytes, offset);
                }
            }
            for (tag, symbols) in exports {
                if let Some(symbols) = symbols {
                    for (name, value) in symbols {
                        append_name(&mut bytes, name, tag)?;
                        push_be_u32(&mut bytes, *value);
                    }
                }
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
    fn emitted_hunk_payload_is_independent_of_the_input_section() {
        let output = LinkerOutputDirective {
            path: "out.hunk".into(),
            format_id: "hunk".into(),
            options: Default::default(),
            relocation_disposition: LinkerOutputRelocationDisposition::ProvenRelocationFree,
        };
        let code = SectionState {
            bytes: vec![1, 2, 3, 4],
            ..SectionState::default()
        };
        let name = IMPLICIT_HUNK_CODE_SECTION_NAME.to_owned();
        let sections = HashMap::from([(name.clone(), code)]);
        let input = collect_hunk_output_input(&output, &sections).unwrap();
        assert!(std::ptr::eq(
            input.segments[0].initialized_bytes.as_ref(),
            sections[&name].bytes.as_slice(),
        ));
        let mut bytes = crate::output_hunk::build_hunk_payload(&input).unwrap();
        assert_eq!(&bytes[32..36], &[1, 2, 3, 4]);
        bytes[32] = 0xff;
        assert_eq!(sections[&name].bytes, [1, 2, 3, 4]);
        assert_eq!(
            crate::output_hunk::build_hunk_payload(&input).unwrap()[32],
            1
        );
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

    fn external(name: &str, offset: u32, bits: u32) -> OutputFixupRecord {
        OutputFixupRecord::hunk_abs32(
            IMPLICIT_HUNK_CODE_SECTION_NAME.to_owned(),
            offset,
            bits,
            crate::output_model::external_relocation_base(name),
            EncodingEndian::Big,
            OutputFixupSource::Data,
        )
    }

    fn displacement(name: &str, offset: u32, bits: u32) -> OutputFixupRecord {
        OutputFixupRecord {
            kind: OutputFixupKind::ExternalDisplacement16,
            source: OutputFixupSource::Instruction,
            compatibility: Default::default(),
            ..external(name, offset, bits)
        }
    }

    fn emit_code(code: SectionState) -> Result<Vec<u8>, ArtifactBuildError> {
        let mut output = request();
        output.relocation_disposition = LinkerOutputRelocationDisposition::RelocationRecordsPresent;
        emit(
            &output,
            &HashMap::from([(IMPLICIT_HUNK_CODE_SECTION_NAME.into(), code)]),
        )
    }

    #[test]
    fn local_relocation_external_groups_and_absolute_definition_match_vasm() {
        // Apollo vasm 2.0g -Fhunk -m68080 -m68881 -opt-speed -kick1hunks -nosym
        // XDEF _FoO, XREF _Z, _ABCD, _const, then _const EQU -78.
        // _FoO: dc.l _Z,_ABCD+4,_Z+8,_Z-4,_const,_FoO
        let mut local = external("unused", 20, 0);
        local.target = OutputFixupTarget::Section(IMPLICIT_HUNK_CODE_SECTION_NAME.into());
        let mut code = SectionState {
            bytes: [0u32, 4, 8, 0xffff_fffc, 0xffff_ffb2, 0]
                .into_iter()
                .flat_map(u32::to_be_bytes)
                .collect(),
            output_fixups: vec![
                external("_Z", 12, 0xffff_fffc),
                external("_Z", 8, 8),
                local,
                external("_ABCD", 4, 4),
                external("_Z", 0, 0),
            ],
            object_exports: Some(Box::new(BTreeMap::from([("_FoO".into(), 0)]))),
            object_absolute_exports: Some(Box::new(BTreeMap::from([(
                "_const".into(),
                0xffff_ffb2,
            )]))),
            ..SectionState::default()
        };
        let bytes = emit_code(code.clone()).unwrap();
        let records = [
            0x3ec_u32, 1, 0, 20, 0, 0x3ef, 0x81000001, 0x5f5a0000, 3, 0, 8, 12, 0x81000002,
            0x5f414243, 0x44000000, 1, 4, 0x02000002, 0x5f636f6e, 0x73740000, 0xffffffb2,
            0x01000001, 0x5f466f4f, 0, 0, 0x3f2,
        ];
        assert_eq!(
            bytes[60..],
            records
                .into_iter()
                .flat_map(u32::to_be_bytes)
                .collect::<Vec<_>>()
        );

        // The current opForge reader supports REF32 and DEF. It must still
        // decline ABS until the linker can preserve that kind of definition.
        assert!(read_object(&bytes).is_err());
        code.object_absolute_exports = None;
        let bytes = emit_code(code).unwrap();
        let unit = read_object(&bytes).unwrap();
        assert_eq!(
            unit.sections[0].references,
            [(0, "_Z"), (8, "_Z"), (12, "_Z"), (4, "_ABCD")]
        );
        assert_eq!(unit.sections[0].relocations, [(20, 0)]);
    }

    #[test]
    fn one_symbol_can_have_distinct_reference_widths() {
        // Assembled separately with the same patched vasm options.
        // jsr _Z(a6) / jsr _Z-6(a6) / dc.l _ABCD+4,_Z-4
        let code = SectionState {
            bytes: [0x4eae0000_u32, 0x4eaefffa, 4, 0xfffffffc]
                .into_iter()
                .flat_map(u32::to_be_bytes)
                .collect(),
            output_fixups: vec![
                displacement("_Z", 2, 0),
                displacement("_Z", 6, 0xfffa),
                external("_ABCD", 8, 4),
                external("_Z", 12, 0xfffffffc),
            ],
            object_exports: Some(Box::new(BTreeMap::from([("_FoO".into(), 0)]))),
            ..SectionState::default()
        };
        let bytes = emit_code(code).unwrap();
        let records = [
            0x3ef_u32, 0x83000001, 0x5f5a0000, 2, 2, 6, 0x81000002, 0x5f414243, 0x44000000, 1, 8,
            0x81000001, 0x5f5a0000, 1, 12, 0x01000001, 0x5f466f4f, 0, 0, 0x3f2,
        ];
        assert_eq!(bytes[42..44], [0xff, 0xfa]);
        assert_eq!(
            bytes[52..],
            records
                .into_iter()
                .flat_map(u32::to_be_bytes)
                .collect::<Vec<_>>()
        );
        assert!(read_object(&bytes).is_err());
    }

    #[test]
    fn reject_invalid_external_fields_and_conflicting_definitions() {
        let code = SectionState {
            bytes: vec![0; 8],
            ..SectionState::default()
        };
        let mut local = displacement("_Z", 2, 0);
        local.target = OutputFixupTarget::Section(IMPLICIT_HUNK_CODE_SECTION_NAME.into());
        for fields in [
            vec![external("_Z", 1, 0)],
            vec![external("_Z", 6, 0)],
            vec![external("_Z", 0, 4)],
            vec![external("_Z", u32::MAX, 0)],
            vec![external("_bad\0name", 0, 0)],
            vec![displacement("_Z", 1, 0)],
            vec![displacement("_Z", 8, 0)],
            vec![displacement("_Z", 2, 0x10000)],
            vec![displacement("_Z", 2, 6)],
            vec![local],
            vec![external("_Z", 0, 0), displacement("_Other", 2, 0)],
            vec![OutputFixupRecord {
                source: OutputFixupSource::Data,
                ..displacement("_Z", 2, 0)
            }],
            vec![OutputFixupRecord {
                source_section: "other".into(),
                ..external("_Z", 0, 0)
            }],
            vec![OutputFixupRecord {
                endian: EncodingEndian::Little,
                ..displacement("_Z", 2, 0)
            }],
            vec![OutputFixupRecord {
                compatibility: Default::default(),
                ..external("_Z", 0, 0)
            }],
        ] {
            let bad = SectionState {
                output_fixups: fields,
                ..code.clone()
            };
            assert!(emit_code(bad.clone()).is_err(), "{:?}", bad.output_fixups);
        }
        let mut bad = SectionState {
            object_absolute_exports: Some(Box::new(BTreeMap::from([("_Z".into(), 0)]))),
            output_fixups: vec![external("_Z", 0, 0)],
            ..code
        };
        assert!(emit_code(bad.clone()).is_err());
        bad.output_fixups.clear();
        bad.object_exports = bad.object_absolute_exports.clone();
        assert!(emit_code(bad).is_err());
    }

    #[test]
    fn unresolved_object_fields_cannot_leak_into_executables_or_archives() {
        let key = IMPLICIT_HUNK_CODE_SECTION_NAME;
        for fixup in [external("_value", 0, 0), displacement("_vector", 2, 0)] {
            let code = SectionState {
                bytes: vec![0; 4],
                hunk_exports: Some(Box::new(BTreeMap::from([("entry".into(), 0)]))),
                output_fixups: vec![fixup],
                ..SectionState::default()
            };
            let sections = HashMap::from([(key.to_owned(), code)]);
            let mut output = request();
            output.format_id = "hunk".into();
            let input = collect_hunk_output_input(&output, &sections).unwrap();
            assert!(crate::output_hunk::build_hunk_payload(&input).is_err());
            output.relocation_disposition =
                LinkerOutputRelocationDisposition::RelocationRecordsPresent;
            let input = collect_hunk_output_input(&output, &sections).unwrap();
            assert!(crate::output_hunk::build_hunk_payload(&input).is_err());
            output.format_id = "hunklib".into();
            output.options.insert(
                "sections".into(),
                LinkerOutputOptionValue::TextList(vec![key.into()]),
            );
            assert!(crate::output_hunk::encode_hunk_library(
                &output,
                OutputView {
                    sections: &sections,
                    libraries: &[]
                }
            )
            .is_err());
        }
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
        fixup.target = OutputFixupTarget::External("".into());
        code.output_fixups = vec![fixup];
        check(&output, &code);
    }
}
