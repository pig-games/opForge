// SPDX-License-Identifier: GPL-3.0-or-later

use clap::Parser;
use std::fs;
use std::io::{self, Write};
use std::path::{Path, PathBuf};
use tempfile::NamedTempFile;
use vm::builder::FAMILY_RUNTIME_PACKAGE_MAX_BYTES;
use vm::runtime_bootstrap::CPU_SUPPORT_COMMON_PACKAGE;

#[derive(Parser)]
#[command(about = "Export portable opForge VM runtime packages")]
struct Args {
    /// Output path for a combined package (defaults to target/vm/hierarchy.opasm).
    output: Option<PathBuf>,

    /// Write common and per-CPU packages under this CPU support directory.
    #[arg(long, conflicts_with = "output")]
    family_dir: Option<PathBuf>,
}

fn export_cpu_support(directory: &Path) -> Result<(), Box<dyn std::error::Error>> {
    let mut packages = Vec::new();
    for (family, support) in engine::build_cpu_support_packages()? {
        let family_dir = directory.join(family);
        for (cpu, bytes) in support.cpus {
            let active_bytes = support.common.len() + bytes.len();
            if active_bytes > FAMILY_RUNTIME_PACKAGE_MAX_BYTES {
                return Err(format!(
                    "CPU support for {cpu} needs {active_bytes} bytes, exceeding the {FAMILY_RUNTIME_PACKAGE_MAX_BYTES}-byte package budget"
                ).into());
            }
            packages.push((family_dir.join(format!("{cpu}.opasm")), bytes));
        }
        packages.push((family_dir.join(CPU_SUPPORT_COMMON_PACKAGE), support.common));
    }

    for (path, _) in &packages {
        if path.is_dir() {
            return Err(format!("{} is a directory", path.display()).into());
        }
    }
    let staged = packages
        .into_iter()
        .map(|(path, bytes)| {
            let parent = path
                .parent()
                .expect("CPU support file has a family directory");
            fs::create_dir_all(parent)?;
            let mut file = NamedTempFile::new_in(parent)?;
            file.write_all(&bytes)?;
            Ok((path, bytes.len(), file))
        })
        .collect::<io::Result<Vec<_>>>()?;
    for (path, len, file) in staged {
        file.persist(&path)?;
        println!("wrote {len} bytes to {}", path.display());
    }
    Ok(())
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let args = Args::parse();
    if let Some(directory) = args.family_dir {
        return export_cpu_support(&directory);
    }

    let output_path = args
        .output
        .unwrap_or_else(|| PathBuf::from("target/vm/hierarchy.opasm"));
    if let Some(parent) = output_path.parent() {
        fs::create_dir_all(parent)?;
    }

    let bytes = engine::build_default_runtime_package_bytes()
        .ok_or_else(|| "failed to build default runtime package".to_string())?;
    fs::write(&output_path, &bytes)?;

    println!("wrote {} bytes to {}", bytes.len(), output_path.display());
    Ok(())
}
