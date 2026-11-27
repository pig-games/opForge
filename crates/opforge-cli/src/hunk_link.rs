// SPDX-License-Identifier: GPL-3.0-or-later

use std::ffi::OsString;
use std::fs;
use std::io::Write;
use std::path::{Path, PathBuf};

use clap::Parser;
use vm::vm_opasm::link_hunk_executable;

#[derive(Parser)]
#[command(
    name = "opforge link",
    about = "Link Amiga Hunk objects with static libraries"
)]
struct HunkLinkArgs {
    #[arg(required = true, value_name = "OBJECT")]
    objects: Vec<PathBuf>,
    #[arg(long = "library", value_name = "ARCHIVE")]
    libraries: Vec<PathBuf>,
    #[arg(short, long, value_name = "EXECUTABLE")]
    output: PathBuf,
}

pub(super) fn run(args: impl Iterator<Item = OsString>) -> i32 {
    let args = HunkLinkArgs::parse_from(std::iter::once("opforge link".into()).chain(args));
    match link(args) {
        Ok(()) => 0,
        Err(message) => {
            eprintln!("opForge link: {message}");
            1
        }
    }
}

fn link(args: HunkLinkArgs) -> Result<(), String> {
    let output = args.output.canonicalize().ok();
    if let Some(output) = output {
        if args
            .objects
            .iter()
            .chain(&args.libraries)
            .any(|input| input.canonicalize().is_ok_and(|path| path == output))
        {
            return Err(format!(
                "output would replace an input: {}",
                output.display()
            ));
        }
    }
    let objects = read_inputs(&args.objects)?;
    let libraries = read_inputs(&args.libraries)?;
    let bytes =
        link_hunk_executable(&views(&objects), &views(&libraries)).map_err(|err| {
            match err.subject() {
                Some(subject) => format!("{}: {subject}", err.message()),
                None => err.message().to_owned(),
            }
        })?;
    let parent = args
        .output
        .parent()
        .filter(|parent| !parent.as_os_str().is_empty())
        .unwrap_or_else(|| Path::new("."));
    let write = || -> std::io::Result<()> {
        let mut file = tempfile::NamedTempFile::new_in(parent)?;
        file.write_all(&bytes)?;
        file.persist(&args.output)?;
        Ok(())
    };
    write().map_err(|err| format!("{}: {err}", args.output.display()))
}

fn views(inputs: &[(String, Vec<u8>)]) -> Vec<(&str, &[u8])> {
    inputs
        .iter()
        .map(|(path, bytes)| (path.as_str(), bytes.as_slice()))
        .collect()
}

fn read_inputs(paths: &[PathBuf]) -> Result<Vec<(String, Vec<u8>)>, String> {
    paths
        .iter()
        .map(|path| {
            let name = path.display().to_string();
            let bytes = fs::read(path).map_err(|err| format!("{name}: {err}"))?;
            Ok((name, bytes))
        })
        .collect()
}
