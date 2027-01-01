// SPDX-License-Identifier: GPL-3.0-or-later
//! Host-only package/catalog builder; run with --help for options.
use asm::native_package_build::{build_native_packages, select_embeds};
use clap::Parser;
use cli_core::{Cli, CliConfig, CliRunError};
use std::path::{Path, PathBuf};

const RUNTIME_ENGINE: &str = "OPFORGE_LINK_OPFORGE_LIBRARY";
const STATIC_ENGINE: &str = "OPFORGE_LINK_LIBOPFORGE";
const HUNK_SERVICES: &str = "OPFORGE_LINK_HUNK_SERVICES";
const RUNTIME_LIBRARY: &str = "libs/opforge.library";

#[derive(Parser)]
struct Args {
    /// Fresh absolute output directory (parent must already exist).
    #[arg(long)]
    out_dir: PathBuf,
    /// JSON configuration: {"embed":["CPU", "CPU:DIALECT"]}.
    #[arg(long)]
    config: Option<PathBuf>,
    /// Embedded target; repeated values replace configuration defaults.
    #[arg(long, conflicts_with_all=["external_only","embed_all"])]
    embed: Vec<String>,
    #[arg(long, conflicts_with = "embed_all")]
    external_only: bool,
    #[arg(long)]
    embed_all: bool,
    /// Predefine an assembly symbol, with a default value of 1.
    #[arg(
        short = 'D',
        long = "define",
        value_name = "NAME[=VAL]",
        conflicts_with = "catalog_only"
    )]
    defines: Vec<String>,
    /// Build a self-contained executable without opforge.library.
    #[arg(long, conflicts_with = "catalog_only")]
    standalone: bool,
    /// Generate assets and configured source without building AmigaOS binaries.
    #[arg(long)]
    catalog_only: bool,
}
fn main() {
    if let Err(error) = run(Args::parse()) {
        eprintln!("{error}");
        std::process::exit(1);
    }
}
fn run(args: Args) -> Result<(), String> {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .map_err(|e| e.to_string())?;
    let config = args
        .config
        .as_ref()
        .map(std::fs::read_to_string)
        .transpose()
        .map_err(|e| e.to_string())?;
    let selection = select_embeds(
        config.as_deref(),
        &args.embed,
        args.external_only,
        args.embed_all,
    )?;
    let registry = engine::build_default_asm_registry();
    let build = build_native_packages(
        &registry,
        &args.out_dir,
        &root.join("native/motorola68000/amigaos/main.asm"),
        &selection,
    )?;
    if !args.catalog_only {
        let build_dir = build.output_dir.join("build");
        std::fs::create_dir(&build_dir).map_err(|e| e.to_string())?;
        let executable = build_dir.join("opforge");
        let native = root.join("native/motorola68000/amigaos");
        let (cli, mut config) = assembly_config(
            &build.cli_source_path,
            &[&native],
            &args.defines,
            &build.output_dir,
        )?;
        let uses_library = select_engine(&mut config.defines, args.standalone)?;
        if defined(&config.defines, "OPFORGE_NATIVE_68080") {
            verify_apollo_moves(&native, &build_dir)?;
        }
        assemble(&cli, &config, &executable)?;
        if uses_library {
            let library = build.output_dir.join(RUNTIME_LIBRARY);
            let destination = library.parent().expect("library output directory");
            std::fs::create_dir(destination).map_err(|e| e.to_string())?;
            let (library_cli, mut library_config) = assembly_config(
                &root.join("native/motorola68000/libraries/opforge_library.asm"),
                &[&native, &root.join("support/amigaos")],
                &[],
                destination,
            )?;
            library_config.defines.clone_from(&config.defines);
            assemble(&library_cli, &library_config, &library)?;
            println!("Runtime library: {}", library.display());
        }
        let distributed_executable = build.output_dir.join("opforge");
        std::fs::copy(&executable, &distributed_executable).map_err(|e| e.to_string())?;
        if uses_library || !config.defines.is_empty() {
            let manifest = std::fs::read(&build.manifest_path).map_err(|e| e.to_string())?;
            let mut manifest: serde_json::Value =
                serde_json::from_slice(&manifest).map_err(|e| e.to_string())?;
            manifest["assembly_defines"] = serde_json::json!(config.defines);
            if uses_library {
                manifest["runtime_library"] = serde_json::json!(RUNTIME_LIBRARY);
            }
            std::fs::write(
                &build.manifest_path,
                serde_json::to_vec_pretty(&manifest).map_err(|e| e.to_string())?,
            )
            .map_err(|e| e.to_string())?;
        }
        println!("Executable: {}", distributed_executable.display());
    }
    println!(
        "Catalog: {} ({} packages, {} embedded)",
        build.catalog_path.display(),
        build.package_paths.len(),
        build.embedded_files.len()
    );
    Ok(())
}

fn defined(defines: &[String], name: &str) -> bool {
    defines.iter().any(|define| {
        let symbol = define
            .split_once('=')
            .map_or(define.as_str(), |(key, _)| key);
        symbol.trim().eq_ignore_ascii_case(name)
    })
}

// Private module compilation requires the original package throughout each
// object. Assemble the Apollo source with opForge and check the flat groups
// shared with a native bootstrap. Never rewrite a developer's source tree.
fn verify_apollo_moves(native: &Path, work: &Path) -> Result<(), String> {
    let source = native.with_file_name("host").join("moves.asm");
    let (cli, config) = assembly_config(&source, &[], &[], work)?;
    let path = work.join("moves.bin");
    assemble(&cli, &config, &path)?;
    let bytes = std::fs::read(&path).map_err(|e| e.to_string())?;
    std::fs::remove_file(&path).map_err(|e| e.to_string())?;

    let ([a, b, c, d], []) = bytes.as_chunks::<4>() else {
        return Err("moves.asm must produce two eight-byte copy groups".into());
    };
    let mut text = String::from(
        "; Generated from moves.asm using opForge. The private compiler stays on 68020.\n",
    );
    for (name, first, second) in [("replay080", a, b), ("append080", c, d)] {
        text.push_str(&format!(
            "{name}\t.segment\n\t.long ${:08x}, ${:08x}\n\t.endsegment\n",
            u32::from_be_bytes(*first),
            u32::from_be_bytes(*second)
        ));
    }
    let include = native.join("platform/copy_span_68080.i");
    if !std::fs::read_to_string(&include).is_ok_and(|stored| stored == text) {
        let fresh = work.join("copy_span_68080.i");
        std::fs::write(&fresh, text).map_err(|e| e.to_string())?;
        return Err(format!(
            "{} is stale or unavailable. Review {}",
            include.display(),
            fresh.display()
        ));
    }
    Ok(())
}

fn select_engine(defines: &mut Vec<String>, standalone: bool) -> Result<bool, String> {
    let explicit_runtime = defined(defines, RUNTIME_ENGINE);
    if explicit_runtime && standalone {
        return Err(format!("--standalone conflicts with -D {RUNTIME_ENGINE}"));
    }
    if explicit_runtime {
        return Ok(true);
    }
    if standalone || defined(defines, STATIC_ENGINE) || defined(defines, HUNK_SERVICES) {
        return Ok(false);
    }
    defines.push(RUNTIME_ENGINE.into());
    Ok(true)
}

fn assembly_config(
    source: &Path,
    roots: &[&Path],
    defines: &[String],
    destination: &Path,
) -> Result<(Cli, CliConfig), String> {
    let mut args = vec![
        "opForge".to_string(),
        "--no-env".to_string(),
        source.to_string_lossy().into_owned(),
    ];
    for root in roots {
        let path = root.to_string_lossy().into_owned();
        args.extend([
            "--module-path".into(),
            path.clone(),
            "--include-path".into(),
            path,
        ]);
    }
    args.extend(defines.iter().map(|define| format!("--define={define}")));
    let cli = Cli::try_parse_from(args).map_err(|e| e.to_string())?;
    let mut config = cli_core::validate_cli(&cli)
        .map_err(|e| format!("invalid native assembly configuration: {e:?}"))?;
    config.out_dir = Some(destination.to_path_buf());
    Ok((cli, config))
}

fn assemble(cli: &Cli, config: &CliConfig, output: &Path) -> Result<(), String> {
    cli_core::run_with_validated_cli_with_context(cli, config).map_err(|error| {
        let details = match error {
            CliRunError::Assembler { error, .. } => {
                let mut message = error.summary().to_string();
                for diagnostic in error.diagnostics().iter().take(6) {
                    message.push_str(&format!("\n{diagnostic:?}"));
                }
                message
            }
            CliRunError::Workflow { error, .. } => error.to_string(),
            CliRunError::WarningsAsErrors { .. } => "warnings treated as errors".into(),
        };
        format!("assembly of {} failed: {details}", output.display())
    })?;
    if !output.is_file() {
        return Err(format!("assembly did not create {}", output.display()));
    }
    Ok(())
}

#[test]
fn apollo_rejects_stale_bootstrap_groups_without_overwriting_them() {
    use std::fs;
    let profile = "OPFORGE_NATIVE_68080";
    assert!(!defined(&[], profile));
    assert!(defined(&[format!("{profile}=0")], profile));

    let tmp = std::env::temp_dir().join(format!("opforge-page-moves-{}", std::process::id()));
    fs::create_dir(&tmp).unwrap();
    let source = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../native/motorola68000");
    let native = tmp.join("amigaos");
    let relative = "platform/copy_span_68080.i";
    fs::create_dir_all(native.join("platform")).unwrap();
    fs::create_dir(tmp.join("host")).unwrap();
    fs::copy(source.join("host/moves.asm"), tmp.join("host/moves.asm")).unwrap();

    let cached = native.join(relative);
    fs::write(&cached, "stale").unwrap();
    let error = verify_apollo_moves(&native, &tmp).unwrap_err();
    assert!(error.contains("is stale"), "{error}");
    assert_eq!(fs::read_to_string(&cached).unwrap(), "stale");
    let fresh = fs::read(tmp.join("copy_span_68080.i")).unwrap();
    assert_eq!(
        fresh,
        fs::read(source.join("amigaos").join(relative)).unwrap()
    );
    fs::write(cached, fresh).unwrap();
    verify_apollo_moves(&native, &tmp).unwrap();
    fs::remove_dir_all(tmp).unwrap();
}
