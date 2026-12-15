// SPDX-License-Identifier: GPL-3.0-or-later

use super::*;

// Check before even a listing file is opened. A source .output and a CLI
// request can coexist, but cannot independently own the same destination.
pub(super) fn check_destinations(
    request: &AssemblyExecutionRequest<'_>,
    plan: &ResolvedOutputPlan,
    assembler: &Assembler,
    dependencies: &[PathBuf],
) -> Result<(), AsmError> {
    let identity = |path: &Path| {
        archive_build::canonical_destination(path).unwrap_or_else(|_| path.to_path_buf())
    };
    let mut reserved: HashSet<_> = dependencies.iter().map(|path| identity(path)).collect();
    reserved.insert(identity(request.root_path));
    for path in assembler.binary_resource_dependencies() {
        reserved.insert(identity(&path));
    }
    if let Some(labels) = request.labels_file {
        reserved.insert(identity(labels));
    }
    if let Some(deps) = request.dependency_output {
        reserved.insert(identity(&deps.path));
    }
    for path in [plan.list_path(), plan.hex_path(), plan.srec_path()]
        .into_iter()
        .flatten()
    {
        reserved.insert(identity(Path::new(path)));
    }
    let metadata = &assembler.root_metadata;
    let maps = mapfile_targets(&metadata.mapfiles, request.out_dir)?;
    let sections = export_sections_targets(
        &metadata.export_sections,
        assembler.sections(),
        request.out_dir,
    )?;
    for path in maps.iter().chain(&sections) {
        reserved.insert(identity(Path::new(path)));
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
            reserved.insert(identity(Path::new(&bin.path)));
        }
    }

    let mut objects = Vec::new();
    if let Some((path, format)) = &plan.hunk_path {
        if *format == LinkerOutputFormat::HunkObject {
            objects.push(PathBuf::from(path));
        } else {
            reserved.insert(identity(Path::new(path)));
        }
    }
    for output in &metadata.linker_outputs {
        let path = resolve_artifact_output_path(&output.path, request.out_dir)?;
        if output.format() == Some(LinkerOutputFormat::HunkObject) {
            objects.push(path);
        } else {
            reserved.insert(identity(&path));
        }
    }
    for path in objects {
        if !reserved.insert(identity(&path)) {
            return Err(AsmError::new(
                AsmErrorKind::Directive,
                "Hunk object destination conflicts with an input or another output",
                path.to_str(),
            ));
        }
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
