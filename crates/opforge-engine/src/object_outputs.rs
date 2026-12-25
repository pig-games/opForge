// SPDX-License-Identifier: GPL-3.0-or-later

use super::*;
use crate::destination::destination_identity;

pub(super) fn cli_path(base: &str, name: &str, out_dir: Option<&Path>) -> Result<PathBuf, String> {
    if name.is_empty() {
        return Ok(PathBuf::from(format!("{base}.o")));
    }
    let path = Path::new(name);
    if name.trim().is_empty() || path.file_name().is_none() {
        return Err("--hunk-object requires a nonempty filename".to_string());
    }
    if out_dir.is_some() && path.is_absolute() {
        return Err("Output path escapes resolved output root".to_string());
    }
    // Keep an explicit filename verbatim, including an absent extension.
    let root = Path::new(base).parent().unwrap_or(Path::new("."));
    anchor_relative_output_path(root, path)
}

// Check before even a listing file is opened. A source .output and a CLI
// request can coexist, but cannot independently own the same destination.
pub(super) fn check_destinations(
    request: &AssemblyExecutionRequest<'_>,
    plan: &ResolvedOutputPlan,
    assembler: &Assembler,
    dependencies: &[PathBuf],
) -> Result<(), AsmError> {
    let mut reserved: HashSet<_> = dependencies
        .iter()
        .map(|path| destination_identity(path))
        .collect();
    reserved.insert(destination_identity(request.root_path));
    for path in assembler.binary_resource_dependencies() {
        reserved.insert(destination_identity(&path));
    }
    let mut claim = |path: &Path| {
        if !reserved.insert(destination_identity(path)) {
            let message = if request.hunk_object_name_override.is_none() {
                "Output destination conflicts with an input or another output"
            } else {
                "Hunk object destination conflicts with an input or another output"
            };
            return Err(AsmError::new(
                AsmErrorKind::OutputConflict,
                message,
                path.to_str(),
            ));
        }
        Ok(())
    };
    if let Some(sink) = request.output_sink {
        for path in sink.reserved_paths() {
            claim(path)?;
        }
    }
    if let Some(labels) = request.labels_file {
        claim(labels)?;
    }
    if let Some(deps) = request.dependency_output {
        claim(&deps.path)?;
    }
    for path in [plan.list_path(), plan.hex_path(), plan.srec_path()]
        .into_iter()
        .flatten()
    {
        claim(Path::new(path))?;
    }
    let metadata = &assembler.root_metadata;
    let maps = mapfile_targets(&metadata.mapfiles, request.out_dir)?;
    let sections = export_sections_targets(
        &metadata.export_sections,
        assembler.sections(),
        request.out_dir,
    )?;
    for path in maps.iter().chain(&sections) {
        claim(Path::new(path))?;
    }
    if !plan.effective_bin_specs.is_empty() {
        let range = assembler
            .image()
            .output_range()
            .map_err(|err| AsmError::new(AsmErrorKind::Io, &err.to_string(), None))?;
        for bin in plan
            .resolve_bin_outputs(range)
            .map_err(|err| AsmError::new(AsmErrorKind::Cli, &err, None))?
        {
            claim(Path::new(&bin.path))?;
        }
    }

    if let Some((path, _)) = &plan.hunk_path {
        claim(Path::new(path))?;
    }
    for output in &metadata.linker_outputs {
        claim(&resolve_artifact_output_path(
            &output.path,
            request.out_dir,
        )?)?;
    }
    Ok(())
}

pub(super) fn check_exports(
    request: &AssemblyExecutionRequest<'_>,
    assembler: &Assembler,
) -> Result<(), AsmError> {
    let metadata = &assembler.root_metadata;
    if !metadata.object_exports.is_empty() || !metadata.object_imports.is_empty() {
        // Several object outputs can deliberately partition the sections.
        // Each declaration must reach at least one of them after mapping.
        let mut missing: std::collections::BTreeSet<_> =
            metadata.object_exports.keys().map(String::as_str).collect();
        for (qualified, binding) in &metadata.object_imports {
            if *binding == vm::output_model::ObjectImport::DefinedAbsolute {
                missing.insert(qualified.rsplit('.').next().unwrap_or(qualified));
            }
        }
        let implicit = vm::output_model::implicit_hunk_section_names(assembler.sections());
        let selected = metadata
            .linker_outputs
            .iter()
            .filter(|output| output.format() == Some(LinkerOutputFormat::HunkObject))
            .flat_map(|output| output.option_text_list("sections").unwrap_or(&implicit))
            .chain(
                request
                    .hunk_object_name_override
                    .iter()
                    .flat_map(|_| implicit.iter()),
            );
        for name in selected {
            if let Some(section) = assembler.sections().get(name) {
                for exports in [
                    section.object_exports.as_ref(),
                    section.object_absolute_exports.as_ref(),
                ]
                .into_iter()
                .flatten()
                {
                    for symbol in exports.keys() {
                        missing.remove(symbol.as_str());
                    }
                }
            }
        }
        if let Some(name) = missing.first() {
            return Err(AsmError::new(
                AsmErrorKind::Directive,
                ".export label is outside the sections selected for object output",
                Some(name),
            ));
        }
    }
    Ok(())
}
