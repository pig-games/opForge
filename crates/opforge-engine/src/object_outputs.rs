// SPDX-License-Identifier: GPL-3.0-or-later

use super::*;

#[derive(PartialEq, Eq, Hash)]
enum DestinationIdentity {
    Path(PathBuf),
    #[cfg(unix)]
    File(u64, u64),
}

fn destination_identity(path: &Path) -> DestinationIdentity {
    #[cfg(unix)]
    {
        use std::os::unix::fs::MetadataExt;
        if let Ok(metadata) = std::fs::metadata(path) {
            return DestinationIdentity::File(metadata.dev(), metadata.ino());
        }
    }
    DestinationIdentity::Path(
        archive_build::canonical_destination(path).unwrap_or_else(|_| path.to_path_buf()),
    )
}

/// Compare early CLI writers with source files before the assembly session starts.
pub fn same_destination(left: &Path, right: &Path) -> bool {
    destination_identity(left) == destination_identity(right)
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
            return Err(AsmError::new(
                AsmErrorKind::Directive,
                "Hunk object destination conflicts with an input or another output",
                path.to_str(),
            ));
        }
        Ok(())
    };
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
