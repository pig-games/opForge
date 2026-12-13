// SPDX-License-Identifier: GPL-3.0-or-later

use super::{
    resolve_artifact_output_path, run_assembly_once, AsmError, AsmErrorKind, AsmRunError,
    AsmRunReport, AssemblyExecutionRequest, LinkerOutputDirective, LinkerOutputFormat,
    SectionState,
};
use asm::engine::ArchiveBuildRequest;
use std::collections::{HashMap, HashSet};
use std::io::{self, Write};
use std::path::{Path, PathBuf};
use vm::output_components::{OutputView, BUILTIN_OUTPUTS};

pub(super) struct Attempt<'a> {
    pub(super) missing: Option<ArchiveBuildRequest>,
    pub(super) producer: Option<&'a ArchiveBuildRequest>,
}

pub(super) fn run(request: AssemblyExecutionRequest<'_>) -> Result<AsmRunReport, AsmRunError> {
    if request.suppress_outputs
        || request.source_provider.is_some()
        || request.output_sink.is_some()
    {
        return run_assembly_once(request, None);
    }
    assemble(request, None, &mut Vec::new())
}

fn assemble(
    request: AssemblyExecutionRequest<'_>,
    producer: Option<&ArchiveBuildRequest>,
    stack: &mut Vec<PathBuf>,
) -> Result<AsmRunReport, AsmRunError> {
    let mut attempted = HashSet::new();
    loop {
        let mut attempt = Attempt {
            missing: None,
            producer,
        };
        let result = run_assembly_once(request, Some(&mut attempt));
        let Some(missing) = attempt.missing else {
            return result;
        };
        if stack.contains(&missing.source)
            || request.root_path.canonicalize().ok().as_ref() == Some(&missing.source)
        {
            return Err(build_error(
                "Circular static archive dependency",
                &missing.source,
            ));
        }
        if !attempted.insert((missing.source.clone(), missing.archive.clone())) {
            return Err(build_error(
                "Built archive is still unavailable",
                &missing.archive,
            ));
        }
        if stack.len() >= 64 {
            return Err(build_error(
                "Static archive dependency depth exceeded",
                &missing.source,
            ));
        }
        stack.push(missing.source.clone());
        let produced = assemble(
            AssemblyExecutionRequest {
                root_path: &missing.source,
                cpu_override: None,
                suppress_outputs: true,
                ..request
            },
            Some(&missing),
            stack,
        );
        stack.pop();
        produced?;
    }
}

fn build_error(message: &str, path: &Path) -> AsmRunError {
    AsmRunError::new(
        AsmError::new(AsmErrorKind::Directive, message, path.to_str()),
        Vec::new(),
        Vec::new(),
    )
}

// Missing directory components can be created, with the existing prefix
// canonicalized so a symlink cannot send an output outside its search roots.
pub(super) fn canonical_destination(path: &Path) -> io::Result<PathBuf> {
    let path = if path.as_os_str().is_empty() {
        Path::new(".")
    } else {
        path
    };
    match path.canonicalize() {
        Ok(path) => Ok(path),
        Err(error) if error.kind() == io::ErrorKind::NotFound => {
            let (Some(parent), Some(name)) = (path.parent(), path.file_name()) else {
                return Err(error);
            };
            Ok(canonical_destination(parent)?.join(name))
        }
        Err(error) => Err(error),
    }
}

pub(super) fn publish(
    dependency: &ArchiveBuildRequest,
    outputs: &[LinkerOutputDirective],
    sections: &HashMap<String, SectionState>,
    out_dir: Option<&Path>,
) -> Result<(), AsmError> {
    let subject = dependency.archive.to_str();
    let candidates: HashSet<_> = dependency
        .candidates
        .iter()
        .filter_map(|path| canonical_destination(path).ok())
        .collect();
    let roots: Vec<_> = dependency
        .allowed_roots
        .iter()
        .filter_map(|path| canonical_destination(path).ok())
        .collect();
    let mut selected = None;
    for output in outputs
        .iter()
        .filter(|output| output.format() == Some(LinkerOutputFormat::HunkLibrary))
    {
        let path = resolve_artifact_output_path(&output.path, out_dir)?;
        let Ok(destination) = canonical_destination(&path) else {
            continue;
        };
        if candidates.contains(&destination)
            && roots.iter().any(|root| destination.starts_with(root))
        {
            if selected.is_some() {
                return Err(AsmError::new(
                    AsmErrorKind::Directive,
                    "Multiple producer outputs match the requested static archive",
                    subject,
                ));
            }
            selected = Some((output, destination));
        }
    }
    let Some((output, destination)) = selected else {
        return Err(AsmError::new(
            AsmErrorKind::Directive,
            &format!(
                "{} does not declare a matching hunklib output",
                dependency.source.display()
            ),
            subject,
        ));
    };
    let payload = BUILTIN_OUTPUTS
        .plan(output)
        .and_then(|plan| {
            plan.emit(OutputView {
                sections,
                libraries: &[],
            })
        })
        .map_err(|error| {
            AsmError::new(AsmErrorKind::Directive, error.message(), error.subject())
        })?;
    write_if_missing(&destination, &payload)
        .map_err(|error| AsmError::new(AsmErrorKind::Io, &error.to_string(), destination.to_str()))
}

fn write_if_missing(destination: &Path, payload: &[u8]) -> io::Result<()> {
    let directory = destination
        .parent()
        .expect("canonical archive has a parent");
    std::fs::create_dir_all(directory)?;
    let mut staged = tempfile::NamedTempFile::new_in(directory)?;
    staged.write_all(payload)?;
    match staged.persist_noclobber(destination) {
        Ok(_) => Ok(()),
        Err(error) if error.error.kind() == io::ErrorKind::AlreadyExists => Ok(()),
        Err(error) => Err(error.error),
    }
}
