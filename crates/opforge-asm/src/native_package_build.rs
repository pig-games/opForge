// SPDX-License-Identifier: GPL-3.0-or-later
//! Host tooling for native runtime package files, catalogs and embedding configuration.
use crate::native_runtime_package::{
    prepare_package_with_name_seed, prepare_package_with_names, set_catalog_dictionary_capacity,
};
use registry::ModuleRegistry;
use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write as _;
use std::fs;
use std::path::{Path, PathBuf};
use vm::builder::build_hierarchy_package_for_export;
use vm::runtime_model_core::RuntimeModelCore;

#[path = "native_common_dictionary.rs"]
mod native_common_dictionary;

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub enum EmbedSelection {
    #[default]
    ExternalOnly,
    Targets(Vec<String>),
    All,
}

/// Explicit command-line selections replace the config's defaults.
pub fn select_embeds(
    config: Option<&str>,
    cli: &[String],
    external_only: bool,
    all: bool,
) -> Result<EmbedSelection, String> {
    if usize::from(!cli.is_empty()) + usize::from(external_only) + usize::from(all) > 1 {
        return Err("--embed, --external-only and --embed-all are mutually exclusive".into());
    }
    let configured = match config {
        Some(text) => {
            let value: serde_json::Value = serde_json::from_str(text).map_err(|e| e.to_string())?;
            let object = value.as_object().ok_or("config must be a JSON object")?;
            if object.keys().any(|key| key != "embed") {
                return Err("unknown config field".into());
            }
            match object.get("embed") {
                None => Vec::new(),
                Some(value) => value
                    .as_array()
                    .ok_or("embed must be an array")?
                    .iter()
                    .map(|v| {
                        v.as_str()
                            .map(str::to_owned)
                            .ok_or_else(|| "embed targets must be strings".to_string())
                    })
                    .collect::<Result<Vec<_>, _>>()?,
            }
        }
        None => Vec::new(),
    };
    Ok(if all {
        EmbedSelection::All
    } else if external_only {
        EmbedSelection::ExternalOnly
    } else if !cli.is_empty() {
        EmbedSelection::Targets(cli.to_vec())
    } else if configured.is_empty() {
        EmbedSelection::ExternalOnly
    } else {
        EmbedSelection::Targets(configured)
    })
}

#[derive(Clone, Debug)]
pub struct NativePackageTarget {
    pub cpu: String,
    pub dialect: String,
    pub family: String,
    pub is_default: bool,
    pub filename: String,
}

pub fn package_targets(registry: &ModuleRegistry) -> Result<Vec<NativePackageTarget>, String> {
    let mut targets = Vec::new();
    let mut filenames = BTreeSet::new();
    for cpu in registry.cpu_ids() {
        if !registry.supports_package_export(cpu) {
            continue;
        }
        let family = registry.cpu_family_id(cpu).ok_or("CPU family missing")?;
        let default = registry
            .cpu_default_dialect(cpu)
            .ok_or("default dialect missing")?;
        let mut dialects = registry.dialect_ids_for_family(family);
        dialects.push(default.to_owned());
        dialects.sort();
        dialects.dedup();
        for dialect in dialects {
            for id in [cpu.as_str(), dialect.as_str(), family.as_str()] {
                if id.is_empty()
                    || id.len() > 26
                    || !id
                        .bytes()
                        .all(|b| b.is_ascii_alphanumeric() || b == b'_' || b == b'-')
                {
                    return Err(format!("unsafe package identifier: {id}"));
                }
            }
            let filename = format!("{}--{dialect}.bin", cpu.as_str());
            if filename.len() > 30 || !filenames.insert(filename.to_ascii_lowercase()) {
                return Err(format!("invalid or duplicate package filename: {filename}"));
            }
            targets.push(NativePackageTarget {
                cpu: cpu.as_str().into(),
                is_default: dialect == default,
                dialect,
                family: family.as_str().into(),
                filename,
            });
        }
    }
    targets.sort_by(|a, b| (&a.cpu, &a.dialect).cmp(&(&b.cpu, &b.dialect)));
    if targets.len() > u16::MAX as usize {
        return Err("too many catalog entries".into());
    }
    Ok(targets)
}

pub fn resolve_embeds(
    registry: &ModuleRegistry,
    selection: &EmbedSelection,
) -> Result<BTreeSet<String>, String> {
    let targets = package_targets(registry)?;
    match selection {
        EmbedSelection::ExternalOnly => Ok(BTreeSet::new()),
        EmbedSelection::All => Ok(targets.iter().map(|t| t.filename.clone()).collect()),
        EmbedSelection::Targets(names) => names
            .iter()
            .map(|name| {
                let (cpu_name, dialect) = name
                    .split_once(':')
                    .map_or((name.as_str(), None), |(c, d)| (c, Some(d)));
                let cpu = registry
                    .resolve_cpu_name(cpu_name)
                    .ok_or_else(|| format!("unknown CPU: {cpu_name}"))?;
                let dialect = dialect.unwrap_or(
                    registry
                        .cpu_default_dialect(cpu)
                        .ok_or("default dialect missing")?,
                );
                targets
                    .iter()
                    .find(|t| t.cpu == cpu.as_str() && t.dialect.eq_ignore_ascii_case(dialect))
                    .map(|t| t.filename.clone())
                    .ok_or_else(|| format!("unknown target: {name}"))
            })
            .collect(),
    }
}

fn quoted_path(path: &Path) -> Result<String, String> {
    let value = path.to_str().ok_or("path must be UTF-8")?;
    if value.contains(['"', '\n', '\r']) {
        return Err("path cannot contain quotes or newlines".into());
    }
    Ok(format!("\"{value}\""))
}

pub(crate) fn catalog_cpu_aliases(
    registry: &ModuleRegistry,
) -> Result<BTreeMap<String, String>, String> {
    let mut aliases = BTreeMap::new();
    for cpu in registry.cpu_ids() {
        if registry.supports_package_export(cpu) {
            aliases.insert(cpu.as_str().to_owned(), cpu.as_str().to_owned());
        }
    }
    for name in registry.cpu_name_list() {
        if let Some(cpu) = registry
            .resolve_cpu_name(&name)
            .filter(|cpu| aliases.contains_key(cpu.as_str()))
        {
            aliases.insert(name, cpu.as_str().to_string());
        }
    }
    for name in aliases.keys() {
        if name.is_empty()
            || name.len() > 255
            || !name.is_ascii()
            || name.contains(['\0', '"', '\n', '\r'])
        {
            return Err(format!("invalid catalog alias: {name:?}"));
        }
    }
    if aliases.len() > u16::MAX as usize {
        return Err("too many catalog aliases".into());
    }
    Ok(aliases)
}

pub const CPU_SUPPORT_DIR: &str = "cpu-support";

pub fn cpu_archive_path(family: &str, cpu: &str) -> String {
    format!("{CPU_SUPPORT_DIR}/{family}/{cpu}.opn")
}

pub fn common_package_path(family: &str) -> String {
    format!("{CPU_SUPPORT_DIR}/{family}/common.opn")
}

const CPU_ARCHIVE_MAGIC: &[u8; 4] = b"BFA2";
const CPU_ARCHIVE_HEADER_BYTES: usize = 8;
const CPU_ARCHIVE_ENTRY_BYTES: usize = 8;

type CpuArchives<'a> = BTreeMap<(&'a str, &'a str), Vec<usize>>;

fn cpu_targets(targets: &[NativePackageTarget]) -> CpuArchives<'_> {
    let mut archives = CpuArchives::new();
    for (index, target) in targets.iter().enumerate() {
        archives
            .entry((&target.family, &target.cpu))
            .or_default()
            .push(index);
    }
    archives
}

type CapsuleRange = (u32, u32);

struct ExternalCpuSupport {
    files: BTreeMap<String, Vec<(String, Vec<u8>)>>,
    target_ranges: Vec<CapsuleRange>,
}

fn external_cpu_support(
    targets: &[NativePackageTarget],
    cpu_groups: &CpuArchives<'_>,
    raw: &[Vec<u8>],
) -> Result<ExternalCpuSupport, String> {
    let mut family_targets = BTreeMap::<&str, Vec<usize>>::new();
    for (index, target) in targets.iter().enumerate() {
        family_targets
            .entry(&target.family)
            .or_default()
            .push(index);
    }

    let mut files = BTreeMap::new();
    let mut target_ranges = vec![(0, 0); targets.len()];
    for (family, indices) in family_targets {
        let capsules = indices
            .iter()
            .map(|&i| raw[i].as_slice())
            .collect::<Vec<_>>();
        let (common, compact) = native_common_dictionary::compact_family(&capsules)?;
        let compact = indices.into_iter().zip(compact).collect::<BTreeMap<_, _>>();
        let mut family_files = vec![(common_package_path(family), common)];
        for (&(_, cpu), members) in cpu_groups
            .range((family, "")..)
            .take_while(|((owner, _), _)| *owner == family)
        {
            if cpu.eq_ignore_ascii_case("common") {
                return Err(format!(
                    "native CPU '{cpu}' conflicts with the family common package"
                ));
            }
            let members_compact = members
                .iter()
                .map(|index| compact[index].as_slice())
                .collect::<Vec<_>>();
            let (archive, ranges) = cpu_archive(&members_compact)?;
            for (&index, range) in members.iter().zip(ranges) {
                target_ranges[index] = range;
            }
            family_files.push((cpu_archive_path(family, cpu), archive));
        }
        files.insert(family.to_owned(), family_files);
    }
    Ok(ExternalCpuSupport {
        files,
        target_ranges,
    })
}

fn cpu_archive(capsules: &[&[u8]]) -> Result<(Vec<u8>, Vec<CapsuleRange>), String> {
    let count = u16::try_from(capsules.len()).map_err(|_| "too many CPU archive entries")?;
    let mut offset =
        (CPU_ARCHIVE_HEADER_BYTES + usize::from(count) * CPU_ARCHIVE_ENTRY_BYTES) as u32;
    let mut entries = Vec::with_capacity(capsules.len());
    for bytes in capsules {
        let size = u32::try_from(bytes.len()).map_err(|_| "CPU capsule is too large")?;
        entries.push((offset, size));
        offset = offset
            .checked_add(size)
            .filter(|&end| end <= i32::MAX as u32)
            .ok_or("CPU archive exceeds native file offset range")?;
    }

    let mut archive = Vec::with_capacity(offset as usize);
    archive.extend_from_slice(CPU_ARCHIVE_MAGIC);
    archive.extend_from_slice(&count.to_be_bytes());
    archive.extend_from_slice(&0u16.to_be_bytes());
    for (offset, size) in &entries {
        archive.extend_from_slice(&offset.to_be_bytes());
        archive.extend_from_slice(&size.to_be_bytes());
    }
    for bytes in capsules {
        archive.extend_from_slice(bytes);
    }
    Ok((archive, entries))
}

#[cfg(test)]
pub(crate) fn checked_archive_capsule(common: &[u8], archive: &[u8], target: &str) -> Vec<u8> {
    let range = checked_archive_capsule_range(archive, target);
    native_common_dictionary::restore_capsule(common, &archive[range])
        .unwrap_or_else(|error| panic!("cannot restore {target}: {error}"))
}

#[cfg(test)]
pub(crate) fn checked_archive_capsule_range(
    archive: &[u8],
    expected_target: &str,
) -> std::ops::Range<usize> {
    const RUNTIME_BYTES: usize = 72;
    const TARGET_OFFSET: usize = 108;
    const TARGET_BYTES: usize = 112;
    let word = |bytes: &[u8], offset| {
        usize::from(u16::from_be_bytes(
            bytes[offset..offset + 2].try_into().unwrap(),
        ))
    };
    let long = |bytes: &[u8], offset| {
        u32::from_be_bytes(bytes[offset..offset + 4].try_into().unwrap()) as usize
    };
    assert!(archive.len() >= 8 && archive.len() <= i32::MAX as usize);
    assert_eq!(&archive[..4], CPU_ARCHIVE_MAGIC);
    let count = word(archive, 4);
    assert!(count > 0);
    assert_eq!(word(archive, 6), 0);
    let mut cursor = 8 + count * 8;
    assert!(cursor <= archive.len());
    let mut selected = None;
    for row in (8..cursor).step_by(8) {
        let (offset, size) = (long(archive, row), long(archive, row + 4));
        assert_eq!(
            offset, cursor,
            "family archive must contain contiguous capsules"
        );
        assert!((crate::native_runtime_package::HEADER
            ..=native_common_dictionary::MAX_COMPACT_CAPSULE_BYTES)
            .contains(&size));
        cursor = offset.checked_add(size).expect("capsule extent");
        let capsule = archive
            .get(offset..cursor)
            .expect("capsule must fit family archive");
        assert_eq!(&capsule[..4], b"BS53");
        assert_eq!(long(capsule, 4), capsule.len());
        assert_eq!(long(capsule, 8), 0x8000_0000 | long(capsule, RUNTIME_BYTES));
        let start = long(capsule, TARGET_OFFSET);
        let end = start
            .checked_add(word(capsule, TARGET_BYTES))
            .expect("target key extent");
        let runtime = long(capsule, RUNTIME_BYTES);
        assert!(
            start >= crate::native_runtime_package::HEADER
                && start < end
                && end - start <= 26
                && end <= runtime
                && runtime <= capsule.len()
        );
        let target = capsule
            .get(start..end)
            .expect("target key must fit capsule");
        if target == expected_target.as_bytes() {
            assert!(
                selected.replace(offset..cursor).is_none(),
                "duplicate {expected_target} capsule"
            );
        }
    }
    assert_eq!(
        cursor,
        archive.len(),
        "unexpected family archive trailing bytes"
    );
    selected.unwrap_or_else(|| panic!("missing {expected_target} capsule in family archive"))
}

fn catalog(
    aliases: &BTreeMap<String, String>,
    targets: &[NativePackageTarget],
    archives: &CpuArchives<'_>,
    payloads: &BTreeMap<String, (PathBuf, usize)>,
) -> Result<String, String> {
    let mut members = vec![(0, 0); targets.len()];
    for members_in_archive in archives.values() {
        for (ordinal, &target) in members_in_archive.iter().enumerate() {
            members[target] = (ordinal, members_in_archive.len());
        }
    }
    let mut out = String::from("; Generated by build_native_packages; data only, offsets relative to Catalog.\nCatalog\n\t.long CatalogEnd-Catalog\n\t.long CatalogEntries-Catalog\n\t.long CatalogAliases-Catalog\n");
    writeln!(
        out,
        "\t.word {}\n\t.word {}\nCatalogEntries",
        targets.len(),
        aliases.len()
    )
    .unwrap();
    for (i, t) in targets.iter().enumerate() {
        writeln!(out,"\t.long CatalogKey{i}-Catalog\n\t.word {}\n\t.word {}\n\t.long CatalogCpu{i}-Catalog\n\t.word {}\n\t.word {}\n\t.long CatalogDialect{i}-Catalog",t.filename.len()-4,u8::from(t.is_default),t.cpu.len(),t.dialect.len()).unwrap();
        if let Some((_, size)) = payloads.get(&t.filename) {
            writeln!(out, "\t.long CatalogPayload{i}-Catalog\n\t.long {size}").unwrap();
        } else {
            out.push_str("\t.long 0\n\t.long 0\n");
        }
        let (ordinal, count) = members[i];
        writeln!(
            out,
            "\t.long CatalogFamily{i}-Catalog\n\t.word {}\n\t.word {ordinal}\n\t.word {count}",
            t.family.len(),
        )
        .unwrap();
    }
    out.push_str("CatalogAliases\n");
    for (i, (name, cpu)) in aliases.iter().enumerate() {
        writeln!(out,"\t.long CatalogAliasName{i}-Catalog\n\t.word {}\n\t.word {}\n\t.long CatalogAliasCpu{i}-Catalog",name.len(),cpu.len()).unwrap();
    }
    for (i, t) in targets.iter().enumerate() {
        writeln!(out,"CatalogKey{i}\n\t.byte \"{}--{}\",0\nCatalogCpu{i}\n\t.byte \"{}\",0\nCatalogDialect{i}\n\t.byte \"{}\",0\nCatalogFamily{i}\n\t.byte \"{}\",0",t.cpu,t.dialect,t.cpu,t.dialect,t.family).unwrap();
    }
    for (i, (name, cpu)) in aliases.iter().enumerate() {
        writeln!(
            out,
            "CatalogAliasName{i}\n\t.byte \"{name}\",0\nCatalogAliasCpu{i}\n\t.byte \"{cpu}\",0"
        )
        .unwrap();
    }
    for (i, t) in targets.iter().enumerate() {
        if let Some((path, _)) = payloads.get(&t.filename) {
            writeln!(
                out,
                "\t.align 2\nCatalogPayload{i}\n\t.incbin {}",
                quoted_path(path)?
            )
            .unwrap();
        }
    }
    out.push_str("\t.align 2\nCatalogEnd\n");
    Ok(out)
}

/// Render the checked-in external-only catalog without generating package assets.
pub fn render_default_catalog(registry: &ModuleRegistry) -> Result<String, String> {
    let targets = package_targets(registry)?;
    catalog(
        &catalog_cpu_aliases(registry)?,
        &targets,
        &cpu_targets(&targets),
        &BTreeMap::new(),
    )
}

/// Package-independent Shell bootstrap assets, derived from shared VM grammar
/// and the engine's default rather than a native target-specific fallback.
pub fn render_target_bootstrap(default_cpu: &str) -> Result<String, String> {
    if default_cpu.is_empty()
        || default_cpu.len() > 255
        || !default_cpu
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'_' | b'-'))
    {
        return Err("invalid bootstrap default identity".into());
    }
    let mut out =
        String::from("; Generated shared target bootstrap; no target package or project inputs.\n");
    for (label, bytes) in [
        (
            "BootstrapTokenizer",
            vm::builder::shared_tokenizer_vm_program_bytes(),
        ),
        (
            "BootstrapParser",
            package::package::target_bootstrap_program(),
        ),
    ] {
        writeln!(out, "{label}").unwrap();
        for row in bytes.chunks(16) {
            out.push_str("\t.byte ");
            for (i, byte) in row.iter().enumerate() {
                if i != 0 {
                    out.push(',');
                }
                write!(out, "${byte:02x}").unwrap();
            }
            out.push('\n');
        }
        writeln!(out, "{label}End").unwrap();
    }
    writeln!(
        out,
        "BootstrapDefault\n\t.byte \"{}\",0\n\t.align 2",
        default_cpu
    )
    .unwrap();
    Ok(out)
}

#[derive(Debug)]
pub struct NativePackageBuild {
    pub output_dir: PathBuf,
    pub catalog_path: PathBuf,
    pub cli_source_path: PathBuf,
    pub manifest_path: PathBuf,
    pub package_paths: Vec<PathBuf>,
    pub embedded_files: BTreeSet<String>,
}

pub(crate) fn catalog_name_seed(
    core: &RuntimeModelCore,
    pipelines: &[types::hierarchy::ResolvedHierarchy],
) -> Result<Vec<String>, String> {
    let mut seed = Vec::new();
    let mut seen = BTreeSet::new();
    for pipeline in pipelines {
        // Retain the first producer's core prefix and append in acquisition order.
        for name in prepare_package_with_names(core, pipeline)?.names {
            if seen.insert(name.clone()) {
                seed.push(name);
            }
        }
    }
    Ok(seed)
}

fn build_catalog_capsules(
    registry: &ModuleRegistry,
    targets: &[NativePackageTarget],
    aliases: &BTreeMap<String, String>,
) -> Result<Vec<Vec<u8>>, String> {
    let bytes = build_hierarchy_package_for_export(registry).map_err(|e| e.to_string())?;
    let core = RuntimeModelCore::from_package_bytes(&bytes).map_err(|e| e.to_string())?;
    let pipelines = targets
        .iter()
        .map(|target| {
            core.resolve_pipeline(&target.cpu, Some(&target.dialect))
                .map_err(|e| e.to_string())
        })
        .collect::<Result<Vec<_>, _>>()?;
    let seed = catalog_name_seed(&core, &pipelines)?;
    let mut packages = pipelines
        .iter()
        .map(|resolved| {
            prepare_package_with_name_seed(&core, resolved, &seed, aliases)
                .map(|package| package.bytes)
        })
        .collect::<Result<Vec<_>, _>>()?;
    set_catalog_dictionary_capacity(&mut packages);
    Ok(packages)
}

#[cfg(test)]
pub(crate) fn test_family_packages(families: &[&str]) -> Vec<(String, Vec<u8>)> {
    use std::sync::OnceLock;

    type Archive = (String, Vec<u8>);
    static CATALOG: OnceLock<BTreeMap<String, Vec<Archive>>> = OnceLock::new();
    let catalog = CATALOG.get_or_init(|| {
        let registry = engine::build_default_asm_registry();
        let targets = package_targets(&registry).unwrap();
        let aliases = catalog_cpu_aliases(&registry).unwrap();
        let packages = build_catalog_capsules(&registry, &targets, &aliases).unwrap();
        external_cpu_support(&targets, &cpu_targets(&targets), &packages)
            .unwrap()
            .files
    });
    families
        .iter()
        .flat_map(|&family| catalog[family].iter().cloned())
        .collect()
}

#[cfg(test)]
pub(crate) fn test_cpu_package(family: &str, cpu: &str) -> (String, Vec<u8>) {
    let path = cpu_archive_path(family, cpu);
    test_family_packages(&[family])
        .into_iter()
        .find(|(name, _)| *name == path)
        .unwrap_or_else(|| panic!("missing test archive for {family}/{cpu}"))
}

#[cfg(test)]
pub(crate) fn test_common_package(family: &str) -> (String, Vec<u8>) {
    let path = common_package_path(family);
    test_family_packages(&[family])
        .into_iter()
        .find(|(name, _)| *name == path)
        .unwrap_or_else(|| panic!("missing test common package for {family}"))
}

/// Generate external CPU archives plus a selected embedded catalog and CLI source.
/// The caller owns registry construction and any subsequent host assembly.
pub fn build_native_packages(
    registry: &ModuleRegistry,
    output_dir: &Path,
    cli_template: &Path,
    selection: &EmbedSelection,
) -> Result<NativePackageBuild, String> {
    if !output_dir.is_absolute() || output_dir.exists() {
        return Err("output directory must be fresh and absolute".into());
    }
    let embedded_files = resolve_embeds(registry, selection)?;
    let targets = package_targets(registry)?;
    let cpu_groups = cpu_targets(&targets);
    let aliases = catalog_cpu_aliases(registry)?;
    let packages = build_catalog_capsules(registry, &targets, &aliases)?;
    let parent = output_dir
        .parent()
        .ok_or("output parent missing")?
        .canonicalize()
        .map_err(|e| e.to_string())?;
    let output_dir = parent.join(
        output_dir
            .file_name()
            .ok_or("output directory name missing")?,
    );
    let manifest_path = output_dir.join("manifest.json");
    let catalog_path = output_dir.join("catalog.i");
    let cli_source_path = output_dir.join("main.asm");
    let template = fs::read_to_string(cli_template).map_err(|e| e.to_string())?;
    let marker = ".include \"packages/catalog.i\"";
    if template.matches(marker).count() != 1 {
        return Err("CLI template must contain exactly one packages/catalog.i include".into());
    }
    // Generated sources and assets form one relocatable build directory.
    let source = template.replace(marker, ".include \"catalog.i\"");
    let payloads = targets
        .iter()
        .zip(&packages)
        .filter(|(t, _)| embedded_files.contains(&t.filename))
        .map(|(t, p)| {
            (
                t.filename.clone(),
                (Path::new("embedded").join(&t.filename), p.len()),
            )
        })
        .collect();
    let catalog = catalog(&aliases, &targets, &cpu_groups, &payloads)?;
    let external = external_cpu_support(&targets, &cpu_groups, &packages)?;
    fs::create_dir(&output_dir).map_err(|e| e.to_string())?;
    let mut package_paths = Vec::new();
    for (relative_path, bytes) in external.files.into_values().flatten() {
        let path = output_dir.join(relative_path);
        fs::create_dir_all(path.parent().expect("CPU archive directory"))
            .map_err(|e| e.to_string())?;
        fs::write(&path, bytes).map_err(|e| e.to_string())?;
        package_paths.push(path);
    }
    if !payloads.is_empty() {
        fs::create_dir(output_dir.join("embedded")).map_err(|e| e.to_string())?;
        for (target, bytes) in targets.iter().zip(packages) {
            if let Some((path, _)) = payloads.get(&target.filename) {
                fs::write(output_dir.join(path), bytes).map_err(|e| e.to_string())?;
            }
        }
    }
    let manifest = serde_json::json!({
        "format": "BS53",
        "external_format": "BFA2",
        "scope": "host catalog build inputs; no native execution or parity claim",
        "embedded_files": embedded_files,
        "targets": targets.iter().zip(external.target_ranges).map(|(target, (offset, bytes))| serde_json::json!({
            "cpu": target.cpu,
            "dialect": target.dialect,
            "family": target.family,
            "is_default": target.is_default,
            "embedded": embedded_files.contains(&target.filename),
            "file": cpu_archive_path(&target.family, &target.cpu),
            "common_file": common_package_path(&target.family),
            "offset": offset,
            "bytes": bytes,
        })).collect::<Vec<_>>()
    });
    fs::write(
        &manifest_path,
        serde_json::to_vec_pretty(&manifest).map_err(|e| e.to_string())?,
    )
    .map_err(|e| e.to_string())?;
    fs::write(&catalog_path, catalog).map_err(|e| e.to_string())?;
    fs::write(&cli_source_path, source).map_err(|e| e.to_string())?;
    Ok(NativePackageBuild {
        output_dir,
        catalog_path,
        cli_source_path,
        manifest_path,
        package_paths,
        embedded_files,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn cli_selection_replaces_config_defaults() {
        assert_eq!(
            select_embeds(None, &[], false, false).unwrap(),
            EmbedSelection::ExternalOnly
        );
        assert_eq!(
            select_embeds(
                Some(r#"{"embed":["missing"]}"#),
                &["chosen".into()],
                false,
                false
            )
            .unwrap(),
            EmbedSelection::Targets(vec!["chosen".into()])
        );
        assert_eq!(
            select_embeds(Some(r#"{"embed":["missing"]}"#), &[], true, false).unwrap(),
            EmbedSelection::ExternalOnly
        );
        assert!(select_embeds(None, &["chosen".into()], false, true).is_err());
    }
    #[test]
    fn aliases_resolve_only_for_supported_packages() {
        let registry = engine::build_default_asm_registry();
        for alias in registry.cpu_name_list() {
            let cpu = registry.resolve_cpu_name(&alias).unwrap();
            let selection = EmbedSelection::Targets(vec![alias.to_ascii_uppercase()]);
            let result = resolve_embeds(&registry, &selection);
            if registry.supports_package_export(cpu) {
                let expected = format!(
                    "{}--{}.bin",
                    cpu.as_str(),
                    registry.cpu_default_dialect(cpu).unwrap()
                );
                assert_eq!(result.unwrap(), BTreeSet::from([expected]));
            } else {
                assert!(result.is_err(), "{alias} has no native package");
            }
        }
    }
    #[test]
    fn unknown_selection_creates_no_output() {
        let registry = engine::build_default_asm_registry();
        let path =
            std::env::temp_dir().join(format!("opforge-invalid-selection-{}", std::process::id()));
        assert!(build_native_packages(
            &registry,
            &path,
            Path::new("absent.asm"),
            &EmbedSelection::Targets(vec!["not-a-cpu".into()])
        )
        .is_err());
        assert!(!path.exists());
    }
    #[test]
    fn cpu_archive_encodes_contiguous_target_ranges_in_order() {
        let (archive, entries) = cpu_archive(&[b"BS53first", b"BS53second"]).unwrap();
        assert_eq!(entries, vec![(24, 9), (33, 10)]);
        assert_eq!(
            archive,
            b"BFA2\0\x02\0\0\0\0\0\x18\0\0\0\x09\0\0\0\x21\0\0\0\x0aBS53firstBS53second"
        );
    }

    #[test]
    fn external_cpu_support_restores_raw_capsules() {
        let registry = engine::build_default_asm_registry();
        let targets = package_targets(&registry).unwrap();
        let aliases = catalog_cpu_aliases(&registry).unwrap();
        let raw = build_catalog_capsules(&registry, &targets, &aliases).unwrap();
        let support = external_cpu_support(&targets, &cpu_targets(&targets), &raw).unwrap();
        for ((target, raw), range) in targets.iter().zip(raw).zip(support.target_ranges) {
            let family = &support.files[&target.family];
            let file = |path| {
                family
                    .iter()
                    .find(|(name, _)| *name == path)
                    .unwrap()
                    .1
                    .as_slice()
            };
            let common = file(common_package_path(&target.family));
            let archive = file(cpu_archive_path(&target.family, &target.cpu));
            let key = target.filename.strip_suffix(".bin").unwrap();
            assert_eq!(checked_archive_capsule(common, archive, key), raw);
            let selected = checked_archive_capsule_range(archive, key);
            assert_eq!(selected.start, range.0 as usize);
            assert_eq!(selected.len(), range.1 as usize);
            let mut corrupted = common.to_vec();
            *corrupted.last_mut().unwrap() ^= 1;
            assert!(
                native_common_dictionary::restore_capsule(&corrupted, &archive[selected]).is_err()
            );
        }
    }

    #[test]
    fn archive_groups_share_only_a_cpu_and_keep_dialect_order() {
        let targets = package_targets(&engine::build_default_asm_registry()).unwrap();
        let groups = cpu_targets(&targets);
        assert_eq!(
            groups[&("intel8080", "z80")]
                .iter()
                .map(|&i| targets[i].dialect.as_str())
                .collect::<Vec<_>>(),
            ["intel8080", "zilog"]
        );
        assert_eq!(groups[&("motorola68000", "m68020")].len(), 1);
        assert_eq!(
            cpu_archive_path("motorola68000", "m68020"),
            "cpu-support/motorola68000/m68020.opn"
        );
        assert_eq!(groups.values().map(Vec::len).sum::<usize>(), targets.len());
    }

    #[test]
    fn default_catalog_is_asset_independent_and_relative() {
        let registry = engine::build_default_asm_registry();
        let text = render_default_catalog(&registry).unwrap();
        assert_eq!(
            text,
            include_str!("../../../native/motorola68000/amigaos/packages/catalog.i")
        );
        assert!(!text.contains(".incbin"));
        assert!(text.contains("CatalogEntries-Catalog"));
        for target in package_targets(&registry).unwrap() {
            assert!(text.contains(&format!("\"{}--{}\",0", target.cpu, target.dialect)));
        }
    }

    #[test]
    fn configured_runtime_product_starts_with_catalog_tail_call() {
        use clap::Parser;
        use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};
        let workspace = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../..")
            .canonicalize()
            .unwrap();
        let native = workspace.join("native/motorola68000/amigaos");
        let scratch = std::env::temp_dir().join(format!(
            "opforge-product-entry-{}-{}",
            std::process::id(),
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        ));
        fs::create_dir(&scratch).unwrap();
        struct Cleanup(PathBuf);
        impl Drop for Cleanup {
            fn drop(&mut self) {
                let _ = fs::remove_dir_all(&self.0);
            }
        }
        let _cleanup = Cleanup(scratch.clone());
        let build = build_native_packages(
            &engine::build_default_asm_registry(),
            &scratch.join("configured"),
            &native.join("main.asm"),
            &EmbedSelection::Targets(vec!["68020".into()]),
        )
        .unwrap();
        let cli = Cli::parse_from([
            "opforge".to_owned(),
            build.cli_source_path.to_string_lossy().into_owned(),
            "-M".into(),
            native.to_string_lossy().into_owned(),
            "-I".into(),
            native.to_string_lossy().into_owned(),
            "-I".into(),
            native.join("debug").to_string_lossy().into_owned(),
            "-D".into(),
            "OPFORGE_LINK_OPFORGE_LIBRARY".into(),
        ]);
        let mut config = validate_cli(&cli).unwrap();
        config.out_dir = Some(build.output_dir.clone());
        run_with_validated_cli_with_context(&cli, &config)
            .expect("assemble current product composition");
        let image = fs::read(build.output_dir.join("build/opforge")).unwrap();
        let segments = crate::fs_uae_smoke::hunk::segments(&image).unwrap();
        let entry = &segments[0];
        assert_eq!(entry.kind, 0x3e9, "load entry must be HUNK_CODE");
        assert_eq!(
            entry.payload.len(),
            12,
            "root contains only the catalog tail call"
        );
        assert_eq!(
            &entry.payload[..2],
            &[0x41, 0xf9],
            "LEA Catalog,A0 must execute first"
        );
        assert_eq!(
            &entry.payload[6..8],
            &[0x4e, 0xf9],
            "JMP cli.start must follow the catalog pointer"
        );
        let mut offsets = entry
            .relocations
            .iter()
            .map(|(offset, _)| *offset)
            .collect::<Vec<_>>();
        offsets.sort_unstable();
        assert_eq!(
            offsets,
            vec![2, 8],
            "both catalog and CLI addresses relocate"
        );
    }

    #[test]
    fn shared_target_bootstrap_matches_checked_in_asset() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../native/motorola68000/amigaos/cli/target_policy.i");
        assert_eq!(
            fs::read_to_string(path).unwrap(),
            render_target_bootstrap(engine::default_cpu().as_str()).unwrap()
        );
    }

    #[test]
    #[ignore = "explicit shared bootstrap asset regeneration"]
    fn export_native_target_bootstrap_asset() {
        let path = std::env::var_os("OPFORGE_TARGET_BOOTSTRAP_EXPORT")
            .map(PathBuf::from)
            .expect("explicit export path");
        assert!(path.is_absolute());
        fs::write(
            path,
            render_target_bootstrap(engine::default_cpu().as_str()).unwrap(),
        )
        .unwrap();
    }
}
