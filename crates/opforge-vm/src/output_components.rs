// SPDX-License-Identifier: GPL-3.0-or-later

use std::collections::HashMap;

use crate::output_artifacts::ArtifactBuildError;
use crate::output_hunk;
use crate::output_model::{HunkDebugMode, HunkLibraryInput, LinkerOutputDirective, SectionState};
use types::artifacts::format_addr;

const UNSUPPORTED_LIBRARY_OUTPUT_FORMAT_IDS: &[&str] = &["c64os-library"];

/// Assembly information a provider needs before its output can be emitted.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
pub struct OutputRequirements {
    pub relocations: bool,
    pub source_lines: bool,
    pub symbols: bool,
    pub export_roots: bool,
    pub external_libraries: bool,
}

/// Borrowed completed assembly shared by all output providers.
pub struct OutputView<'a> {
    pub sections: &'a HashMap<String, SectionState>,
    pub libraries: &'a [HunkLibraryInput],
}

type OutputEncoder =
    fn(&LinkerOutputDirective, OutputView<'_>) -> Result<Vec<u8>, ArtifactBuildError>;

/// Statically registered implementation of a linker output format.
pub struct OutputProvider {
    pub format_id: &'static str,
    pub requirements: fn(&LinkerOutputDirective) -> OutputRequirements,
    pub validate: fn(&LinkerOutputDirective) -> Result<(), ArtifactBuildError>,
    pub check: fn(&LinkerOutputDirective, OutputView<'_>) -> Result<(), ArtifactBuildError>,
    pub encode: OutputEncoder,
}

/// A validated request bound to its format provider.
pub struct OutputPlan<'a> {
    provider: &'a OutputProvider,
    request: &'a LinkerOutputDirective,
}

impl OutputPlan<'_> {
    /// Check completed output geometry without materializing a filled image.
    pub fn check(&self, view: OutputView<'_>) -> Result<(), ArtifactBuildError> {
        (self.provider.check)(self.request, view)
    }

    /// Build the complete payload for the caller's output sink.
    pub fn emit(&self, view: OutputView<'_>) -> Result<Vec<u8>, ArtifactBuildError> {
        (self.provider.encode)(self.request, view)
    }
}

/// Selects a provider by the request's format ID.
pub struct OutputRegistry<'a> {
    providers: &'a [OutputProvider],
}

impl<'a> OutputRegistry<'a> {
    #[must_use]
    pub const fn new(providers: &'a [OutputProvider]) -> Self {
        Self { providers }
    }

    fn find(&self, format_id: &str) -> Option<&'a OutputProvider> {
        self.providers
            .iter()
            .find(|provider| provider.format_id.eq_ignore_ascii_case(format_id))
    }

    /// Inspect requirements without changing when output diagnostics are issued.
    #[must_use]
    pub fn requirements(&self, request: &LinkerOutputDirective) -> OutputRequirements {
        self.find(&request.format_id)
            .map_or_else(OutputRequirements::default, |provider| {
                (provider.requirements)(request)
            })
    }

    pub fn plan<'b>(
        &'b self,
        request: &'b LinkerOutputDirective,
    ) -> Result<OutputPlan<'b>, ArtifactBuildError> {
        let provider = self
            .find(&request.format_id)
            .ok_or_else(|| self.unknown_format(&request.format_id))?;
        (provider.validate)(request)?;
        Ok(OutputPlan { provider, request })
    }

    fn unknown_format(&self, format_id: &str) -> ArtifactBuildError {
        if UNSUPPORTED_LIBRARY_OUTPUT_FORMAT_IDS
            .iter()
            .any(|unsupported| unsupported.eq_ignore_ascii_case(format_id))
        {
            return ArtifactBuildError::new(
                format!(
                    ".output format '{}' requests library/object packaging over the module graph, which is not implemented in v0.1",
                    format_id
                ),
                None::<String>,
            );
        }
        let formats: Vec<_> = self
            .providers
            .iter()
            .map(|provider| provider.format_id)
            .collect();
        ArtifactBuildError::new(
            format!(
                "Unknown .output format '{}'; supported formats: {}",
                format_id,
                formats.join(", ")
            ),
            None::<String>,
        )
    }
}

pub static BUILTIN_OUTPUTS: OutputRegistry<'static> = OutputRegistry::new(&[
    OutputProvider {
        format_id: "bin",
        requirements: flat_requirements,
        validate: validate_flat,
        check: check_bin,
        encode: encode_bin,
    },
    OutputProvider {
        format_id: "prg",
        requirements: flat_requirements,
        validate: validate_flat,
        check: check_prg,
        encode: encode_prg,
    },
    OutputProvider {
        format_id: "hunk",
        requirements: hunk_requirements,
        validate: output_hunk::validate_hunk_options,
        check: |output, view| output_hunk::encode_hunk(output, view).map(|_| ()),
        encode: output_hunk::encode_hunk,
    },
    OutputProvider {
        format_id: "hunk-object",
        requirements: |_| OutputRequirements {
            relocations: true,
            ..OutputRequirements::default()
        },
        validate: output_hunk::validate_hunk_object_options,
        check: |output, view| output_hunk::encode_hunk_object(output, view).map(|_| ()),
        encode: output_hunk::encode_hunk_object,
    },
    OutputProvider {
        format_id: "hunklib",
        requirements: archive_requirements,
        validate: output_hunk::validate_hunk_library_options,
        check: |output, view| output_hunk::encode_hunk_library(output, view).map(|_| ()),
        encode: output_hunk::encode_hunk_library,
    },
]);

fn flat_requirements(_: &LinkerOutputDirective) -> OutputRequirements {
    OutputRequirements::default()
}

fn hunk_requirements(output: &LinkerOutputDirective) -> OutputRequirements {
    let debug = output.hunk_debug_mode();
    OutputRequirements {
        relocations: true,
        source_lines: debug.is_some(),
        symbols: debug == Some(HunkDebugMode::Full),
        external_libraries: true,
        ..OutputRequirements::default()
    }
}

fn archive_requirements(_: &LinkerOutputDirective) -> OutputRequirements {
    OutputRequirements {
        relocations: true,
        export_roots: true,
        ..OutputRequirements::default()
    }
}

fn validate_flat(output: &LinkerOutputDirective) -> Result<(), ArtifactBuildError> {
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
    if output.option("debug").is_some() {
        return Err(ArtifactBuildError::new(
            ".output debug requires format=hunk",
            Some(&output.path),
        ));
    }
    Ok(())
}

pub(crate) fn build_linker_output_payload_via_registry(
    output: &LinkerOutputDirective,
    sections: &HashMap<String, SectionState>,
) -> Result<Vec<u8>, ArtifactBuildError> {
    BUILTIN_OUTPUTS.plan(output)?.emit(OutputView {
        sections,
        libraries: &[],
    })
}

fn check_bin(
    output: &LinkerOutputDirective,
    view: OutputView<'_>,
) -> Result<(), ArtifactBuildError> {
    let ordered = collect_linker_sections(output, view.sections)?;
    plan_bin_payload(output, &ordered).map(|_| ())
}

fn check_prg(
    output: &LinkerOutputDirective,
    view: OutputView<'_>,
) -> Result<(), ArtifactBuildError> {
    let ordered = collect_linker_sections(output, view.sections)?;
    plan_bin_payload(output, &ordered)?;
    prg_load_address(output, &ordered).map(|_| ())
}

fn encode_bin(
    output: &LinkerOutputDirective,
    view: OutputView<'_>,
) -> Result<Vec<u8>, ArtifactBuildError> {
    let ordered = collect_linker_sections(output, view.sections)?;
    build_bin_payload(output, &ordered)
}

fn encode_prg(
    output: &LinkerOutputDirective,
    view: OutputView<'_>,
) -> Result<Vec<u8>, ArtifactBuildError> {
    let ordered = collect_linker_sections(output, view.sections)?;
    build_prg_payload(output, &ordered)
}

#[derive(Debug, Clone)]
struct ResolvedLinkerSection {
    name: String,
    base: u32,
    bytes: Vec<u8>,
}

fn collect_linker_sections(
    output: &LinkerOutputDirective,
    sections: &HashMap<String, SectionState>,
) -> Result<Vec<ResolvedLinkerSection>, ArtifactBuildError> {
    let section_names = output.option_text_list("sections").ok_or_else(|| {
        ArtifactBuildError::new("Missing sections option in .output", None::<String>)
    })?;

    let mut resolved = Vec::with_capacity(section_names.len());
    for section_name in section_names {
        let Some(section) = sections.get(section_name) else {
            return Err(ArtifactBuildError::new(
                "Unknown section referenced by .output",
                Some(section_name.clone()),
            ));
        };
        let Some(base) = section.base_addr else {
            return Err(ArtifactBuildError::new(
                "Section referenced by .output must be explicitly placed",
                Some(section_name.clone()),
            ));
        };
        resolved.push(ResolvedLinkerSection {
            name: section_name.clone(),
            base,
            bytes: section.flat_bytes(sections).into_owned(),
        });
    }
    resolved.sort_by_key(|section| section.base);
    Ok(resolved)
}

fn parse_bool_option(
    output: &LinkerOutputDirective,
    key: &str,
    default: bool,
) -> Result<bool, ArtifactBuildError> {
    let Some(value) = output.option_text(key) else {
        return Ok(default);
    };
    if value.eq_ignore_ascii_case("true") || value.eq_ignore_ascii_case("yes") || value == "1" {
        Ok(true)
    } else if value.eq_ignore_ascii_case("false")
        || value.eq_ignore_ascii_case("no")
        || value == "0"
    {
        Ok(false)
    } else {
        Err(ArtifactBuildError::new(
            format!("{key} must be true/false"),
            Some(output.path.clone()),
        ))
    }
}

fn parse_u32_option(
    output: &LinkerOutputDirective,
    key: &str,
) -> Result<Option<u32>, ArtifactBuildError> {
    let Some(value) = output.option_text(key) else {
        return Ok(None);
    };
    opcore::expression::parse_number_text(
        value,
        opcore::tokenizer::Span {
            line: 0,
            col_start: 0,
            col_end: 0,
        },
    )
    .map(Some)
    .map_err(|_| {
        ArtifactBuildError::new(
            format!("Invalid {key} value in .output"),
            Some(output.path.clone()),
        )
    })
}

fn parse_fill_option(output: &LinkerOutputDirective) -> Result<Option<u8>, ArtifactBuildError> {
    let Some(value) = parse_u32_option(output, "fill")? else {
        return Ok(None);
    };
    if value > u8::MAX as u32 {
        return Err(ArtifactBuildError::new(
            "fill must be in range 0..255 in .output",
            Some(output.path.clone()),
        ));
    }
    Ok(Some(value as u8))
}

fn parse_image_span(
    output: &LinkerOutputDirective,
) -> Result<Option<(u32, u32)>, ArtifactBuildError> {
    let Some(value) = output.option_text("image") else {
        return Ok(None);
    };
    let Some((start_text, end_text)) = value.split_once("..") else {
        return Err(ArtifactBuildError::new(
            "image must use start..end (quote it for now)",
            Some(output.path.clone()),
        ));
    };
    let span = opcore::tokenizer::Span {
        line: 0,
        col_start: 0,
        col_end: 0,
    };
    let start = opcore::expression::parse_number_text(start_text.trim(), span).map_err(|_| {
        ArtifactBuildError::new("Invalid image span value", Some(output.path.clone()))
    })?;
    let end = opcore::expression::parse_number_text(end_text.trim(), span).map_err(|_| {
        ArtifactBuildError::new("Invalid image span value", Some(output.path.clone()))
    })?;
    if start > end {
        return Err(ArtifactBuildError::new(
            "Invalid image span range in .output",
            Some(output.path.clone()),
        ));
    }
    Ok(Some((start, end)))
}

enum FlatPayloadPlan {
    Image {
        fill: u8,
        len: usize,
        offsets: Vec<usize>,
    },
    Concatenated {
        len: usize,
    },
}

fn plan_bin_payload(
    output: &LinkerOutputDirective,
    ordered: &[ResolvedLinkerSection],
) -> Result<FlatPayloadPlan, ArtifactBuildError> {
    let image_span = parse_image_span(output)?;
    let fill = parse_fill_option(output)?;
    let contiguous = parse_bool_option(output, "contiguous", true)?;

    if let Some((image_start, image_end)) = image_span {
        let Some(fill) = fill else {
            return Err(ArtifactBuildError::new(
                "image output requires fill in .output",
                None::<String>,
            ));
        };
        let span_len = image_end
            .checked_sub(image_start)
            .and_then(|delta| delta.checked_add(1))
            .ok_or_else(|| {
                ArtifactBuildError::new(
                    "Invalid image span range in .output",
                    Some(output.path.clone()),
                )
            })?;
        let image_len = usize::try_from(span_len).map_err(|_| {
            ArtifactBuildError::new(
                "Image span is too large for this host",
                Some(output.path.clone()),
            )
        })?;
        let mut offsets = Vec::with_capacity(ordered.len());
        for section in ordered {
            if section.bytes.is_empty() {
                offsets.push(0);
                continue;
            }
            let section_len_u32 = u32::try_from(section.bytes.len()).map_err(|_| {
                ArtifactBuildError::new(
                    "Section size is too large for address arithmetic in .output",
                    Some(section.name.clone()),
                )
            })?;
            let start = section.base;
            let end = start.checked_add(section_len_u32 - 1).ok_or_else(|| {
                ArtifactBuildError::new(
                    "Section address range overflows in .output",
                    Some(section.name.clone()),
                )
            })?;
            if start < image_start || end > image_end {
                return Err(ArtifactBuildError::new(
                    "Section falls outside image span in .output",
                    Some(section.name.clone()),
                ));
            }
            let offset_u32 = start.checked_sub(image_start).ok_or_else(|| {
                ArtifactBuildError::new(
                    "Section falls outside image span in .output",
                    Some(section.name.clone()),
                )
            })?;
            let offset = usize::try_from(offset_u32).map_err(|_| {
                ArtifactBuildError::new(
                    "Image offset is too large for this host",
                    Some(section.name.clone()),
                )
            })?;
            let end_offset = offset.checked_add(section.bytes.len()).ok_or_else(|| {
                ArtifactBuildError::new(
                    "Image offset arithmetic overflow in .output",
                    Some(section.name.clone()),
                )
            })?;
            if end_offset > image_len {
                return Err(ArtifactBuildError::new(
                    "Section falls outside image span in .output",
                    Some(section.name.clone()),
                ));
            }
            offsets.push(offset);
        }
        return Ok(FlatPayloadPlan::Image {
            fill,
            len: image_len,
            offsets,
        });
    }

    if fill.is_some() {
        return Err(ArtifactBuildError::new(
            "fill is only allowed with image output in .output",
            None::<String>,
        ));
    }

    if contiguous {
        let mut expected_base: Option<u32> = None;
        for section in ordered.iter().filter(|section| !section.bytes.is_empty()) {
            let base = section.base;
            let section_len_u32 = u32::try_from(section.bytes.len()).map_err(|_| {
                ArtifactBuildError::new(
                    "Section size is too large for address arithmetic in .output",
                    Some(section.name.clone()),
                )
            })?;
            if let Some(expected) = expected_base {
                if base != expected {
                    let message = if base > expected {
                        format!(
                            "contiguous output requires adjacent sections; gap ${}..${}",
                            format_addr(expected),
                            format_addr(base - 1)
                        )
                    } else {
                        format!(
                            "contiguous output requires adjacent sections; overlap ${}..${}",
                            format_addr(base),
                            format_addr(expected - 1)
                        )
                    };
                    return Err(ArtifactBuildError::new(message, Some(section.name.clone())));
                }
            }
            expected_base = Some(base.checked_add(section_len_u32).ok_or_else(|| {
                ArtifactBuildError::new(
                    "Section address range overflows in contiguous output",
                    Some(section.name.clone()),
                )
            })?);
        }
    }

    let total_len = ordered.iter().try_fold(0usize, |acc, section| {
        acc.checked_add(section.bytes.len()).ok_or_else(|| {
            ArtifactBuildError::new(
                "Output payload is too large for this host",
                Some(output.path.clone()),
            )
        })
    })?;
    Ok(FlatPayloadPlan::Concatenated { len: total_len })
}

fn build_bin_payload(
    output: &LinkerOutputDirective,
    ordered: &[ResolvedLinkerSection],
) -> Result<Vec<u8>, ArtifactBuildError> {
    match plan_bin_payload(output, ordered)? {
        FlatPayloadPlan::Image { fill, len, offsets } => {
            let mut image = vec![fill; len];
            for (section, offset) in ordered.iter().zip(offsets) {
                image[offset..offset + section.bytes.len()].copy_from_slice(&section.bytes);
            }
            Ok(image)
        }
        FlatPayloadPlan::Concatenated { len } => {
            let mut data = Vec::with_capacity(len);
            for section in ordered {
                data.extend_from_slice(&section.bytes);
            }
            Ok(data)
        }
    }
}

fn prg_load_address(
    output: &LinkerOutputDirective,
    ordered: &[ResolvedLinkerSection],
) -> Result<u16, ArtifactBuildError> {
    let loadaddr32 = parse_u32_option(output, "loadaddr")?.unwrap_or_else(|| {
        ordered
            .iter()
            .find(|section| !section.bytes.is_empty())
            .or_else(|| ordered.first())
            .map(|section| section.base)
            .unwrap_or(0)
    });
    let loadaddr = match u16::try_from(loadaddr32) {
        Ok(value) => value,
        Err(_) => {
            return Err(ArtifactBuildError::new(
                "PRG load address exceeds 16-bit range",
                Some(output.path.clone()),
            ));
        }
    };
    Ok(loadaddr)
}

fn build_prg_payload(
    output: &LinkerOutputDirective,
    ordered: &[ResolvedLinkerSection],
) -> Result<Vec<u8>, ArtifactBuildError> {
    let mut payload = build_bin_payload(output, ordered)?;
    let loadaddr = prg_load_address(output, ordered)?;
    let mut prg = Vec::with_capacity(payload.len() + 2);
    prg.push((loadaddr & 0x00ff) as u8);
    prg.push((loadaddr >> 8) as u8);
    prg.append(&mut payload);
    Ok(prg)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::output_model::LinkerOutputOptionValue;

    #[test]
    fn registry_plans_and_emits_a_registered_format() {
        let providers = [OutputProvider {
            format_id: "count",
            requirements: |_| OutputRequirements {
                symbols: true,
                ..Default::default()
            },
            validate: |request| {
                request.option("sections").map(|_| ()).ok_or_else(|| {
                    ArtifactBuildError::new("count requires sections", None::<String>)
                })
            },
            check: |_, _| Ok(()),
            encode: |_, view| Ok(vec![view.sections.len() as u8]),
        }];
        let registry = OutputRegistry::new(&providers);
        let mut request = LinkerOutputDirective {
            path: "out.count".into(),
            format_id: "COUNT".into(),
            options: Default::default(),
            relocation_disposition: Default::default(),
        };
        assert!(registry.requirements(&request).symbols);
        assert!(registry.plan(&request).is_err());
        request.options.insert(
            "sections".into(),
            LinkerOutputOptionValue::TextList(vec!["code".into()]),
        );
        let sections = HashMap::from([("code".into(), SectionState::default())]);
        let payload = registry
            .plan(&request)
            .unwrap()
            .emit(OutputView {
                sections: &sections,
                libraries: &[],
            })
            .unwrap();
        assert_eq!(payload, [1]);
    }

    #[test]
    fn flat_check_plans_huge_sparse_image_without_materializing_it() {
        let output = LinkerOutputDirective {
            path: "huge.bin".into(),
            format_id: "bin".into(),
            options: std::collections::BTreeMap::from([
                (
                    "sections".into(),
                    LinkerOutputOptionValue::TextList(vec!["code".into()]),
                ),
                (
                    "image".into(),
                    LinkerOutputOptionValue::Text("$00000000..$fffffffe".into()),
                ),
                ("fill".into(), LinkerOutputOptionValue::Text("$ff".into())),
            ]),
            relocation_disposition: Default::default(),
        };
        let sections = HashMap::from([(
            "code".into(),
            SectionState {
                base_addr: Some(0x1000),
                bytes: vec![0xea],
                ..Default::default()
            },
        )]);
        let ordered = collect_linker_sections(&output, &sections).unwrap();
        match plan_bin_payload(&output, &ordered).unwrap() {
            FlatPayloadPlan::Image { len, offsets, .. } => {
                assert_eq!(len, 0xffff_ffff);
                assert_eq!(offsets, [0x1000]);
            }
            FlatPayloadPlan::Concatenated { .. } => panic!("expected image plan"),
        }
        BUILTIN_OUTPUTS
            .plan(&output)
            .unwrap()
            .check(OutputView {
                sections: &sections,
                libraries: &[],
            })
            .unwrap();
    }

    #[test]
    fn flat_check_and_emit_share_image_bounds_and_payload_geometry() {
        let mut output = LinkerOutputDirective {
            path: "small.bin".into(),
            format_id: "bin".into(),
            options: std::collections::BTreeMap::from([
                (
                    "sections".into(),
                    LinkerOutputOptionValue::TextList(vec!["code".into()]),
                ),
                (
                    "image".into(),
                    LinkerOutputOptionValue::Text("$1000..$1003".into()),
                ),
                ("fill".into(), LinkerOutputOptionValue::Text("$ff".into())),
            ]),
            relocation_disposition: Default::default(),
        };
        let mut sections = HashMap::from([(
            "code".into(),
            SectionState {
                base_addr: Some(0x1001),
                bytes: vec![0xea],
                ..Default::default()
            },
        )]);
        let plan = BUILTIN_OUTPUTS.plan(&output).unwrap();
        plan.check(OutputView {
            sections: &sections,
            libraries: &[],
        })
        .unwrap();
        assert_eq!(
            plan.emit(OutputView {
                sections: &sections,
                libraries: &[]
            })
            .unwrap(),
            [0xff, 0xea, 0xff, 0xff]
        );
        sections.get_mut("code").unwrap().base_addr = Some(0x1004);
        let check_error = plan
            .check(OutputView {
                sections: &sections,
                libraries: &[],
            })
            .unwrap_err();
        let emit_error = plan
            .emit(OutputView {
                sections: &sections,
                libraries: &[],
            })
            .unwrap_err();
        assert_eq!(check_error.message(), emit_error.message());
        output.options.remove("image");
        output.options.remove("fill");
        output.format_id = "prg".into();
        output.options.insert(
            "loadaddr".into(),
            LinkerOutputOptionValue::Text("$10000".into()),
        );
        let plan = BUILTIN_OUTPUTS.plan(&output).unwrap();
        assert_eq!(
            plan.check(OutputView {
                sections: &sections,
                libraries: &[]
            })
            .unwrap_err()
            .message(),
            plan.emit(OutputView {
                sections: &sections,
                libraries: &[]
            })
            .unwrap_err()
            .message()
        );
    }

    #[test]
    fn registry_rejects_unknown_format() {
        let err = BUILTIN_OUTPUTS.unknown_format("elf");
        assert!(err
            .message()
            .contains("supported formats: bin, prg, hunk, hunk-object, hunklib"));
    }
}
