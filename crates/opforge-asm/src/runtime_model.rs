// SPDX-License-Identifier: GPL-3.0-or-later

//! Runtime-model bootstrap helpers for assembler-side VM integration.

use std::borrow::Cow;
use std::cell::{OnceCell, RefCell};
use std::collections::{BTreeMap, HashMap};
use std::path::{Path, PathBuf};
use std::rc::Rc;

use registry::cpu::{CpuFamily, CpuType};
use registry::registry::ModuleRegistry;
#[cfg(not(feature = "vm-runtime-opasm-unbundled"))]
use vm::builder::build_hierarchy_package_from_registry;
use vm::runtime_bootstrap;
use vm::vm_opasm::HierarchyExecutionModel;

pub(crate) enum RuntimeModelRef<'a> {
    Local(&'a HierarchyExecutionModel),
    Family(Rc<HierarchyExecutionModel>),
}

impl std::ops::Deref for RuntimeModelRef<'_> {
    type Target = HierarchyExecutionModel;

    fn deref(&self) -> &Self::Target {
        match self {
            Self::Local(model) => model,
            Self::Family(model) => model,
        }
    }
}

/// One package cache for all traversals of an assembly request.
pub(crate) struct FamilyRuntimeModels {
    dir: PathBuf,
    families: HashMap<CpuFamily, RefCell<Option<LoadedFamily>>>,
    targets: HashMap<CpuType, FamilyPackageTarget>,
}

struct LoadedFamily {
    common: Vec<u8>,
    cpus: BTreeMap<&'static str, Vec<u8>>,
    model: Rc<HierarchyExecutionModel>,
}

struct FamilyPackageTarget {
    family: CpuFamily,
    failure: OnceCell<String>,
}

impl FamilyRuntimeModels {
    pub(crate) fn for_request(registry: &ModuleRegistry, explicit: Option<&Path>) -> Option<Self> {
        let dir = match explicit {
            Some(path) if path.is_dir() => path.to_path_buf(),
            Some(_) => return None,
            None => installed_family_directory()?,
        };
        let targets: HashMap<_, _> = registry
            .cpu_ids()
            .into_iter()
            .filter_map(|cpu| {
                let family = registry.cpu_family_id(cpu)?;
                Some((
                    cpu,
                    FamilyPackageTarget {
                        family,
                        failure: OnceCell::new(),
                    },
                ))
            })
            .collect();
        let families = targets
            .values()
            .map(|target| (target.family, RefCell::new(None)))
            .collect();
        Some(Self {
            dir,
            families,
            targets,
        })
    }

    pub(crate) fn directory(&self) -> &Path {
        &self.dir
    }

    pub(crate) fn loaded_model(&self, cpu: CpuType) -> Option<Rc<HierarchyExecutionModel>> {
        let target = self.targets.get(&cpu)?;
        let family = self.families[&target.family].borrow();
        let family = family.as_ref()?;
        family
            .cpus
            .contains_key(cpu.as_str())
            .then(|| family.model.clone())
    }

    pub(crate) fn model(&self, cpu: CpuType) -> Result<Rc<HierarchyExecutionModel>, String> {
        if let Some(model) = self.loaded_model(cpu) {
            return Ok(model);
        }
        let target = self.targets.get(&cpu).ok_or_else(|| {
            format!(
                "CPU '{}' has no registered runtime package family",
                cpu.as_str()
            )
        })?;
        if let Some(error) = target.failure.get() {
            return Err(error.clone());
        }
        self.load_cpu(target.family, cpu).inspect_err(|error| {
            let _ = target.failure.set(error.clone());
        })
    }

    fn load_cpu(
        &self,
        family: CpuFamily,
        cpu: CpuType,
    ) -> Result<Rc<HierarchyExecutionModel>, String> {
        let family_dir = self.dir.join(family.as_str());
        let common_path = family_dir.join(runtime_bootstrap::CPU_SUPPORT_COMMON_PACKAGE);
        let cpu_path = family_dir.join(format!("{}.opasm", cpu.as_str()));
        let mut state = self.families[&family].borrow_mut();
        let common = match state.as_ref() {
            Some(loaded) => Cow::Borrowed(loaded.common.as_slice()),
            None => Cow::Owned(read_runtime_package(&common_path)?),
        };
        let identity = package::cpu_support_common_identity(&common);
        let mut chunks = package::decode_hierarchy_chunks(&common)
            .and_then(|chunks| {
                package::validate_cpu_support_common(&chunks, family.as_str())?;
                Ok(chunks)
            })
            .map_err(|error| load_error(&common_path, error))?;
        let cpu_bytes = read_runtime_package(&cpu_path)?;
        let cpu_chunks =
            package::decode_cpu_support_cpu(&cpu_bytes, family.as_str(), cpu.as_str(), identity)
                .map_err(|error| load_error(&cpu_path, error))?;
        // Rebuild one family model only when source actually reaches a new CPU.
        // Previously acquired bytes fix the selection for the rest of this request.
        if let Some(loaded) = state.as_ref() {
            for (&member, bytes) in &loaded.cpus {
                let additional =
                    package::decode_cpu_support_cpu(bytes, family.as_str(), member, identity)
                        .map_err(|error| {
                            load_error(&family_dir.join(format!("{member}.opasm")), error)
                        })?;
                package::append_cpu_support_cpu(&mut chunks, additional);
            }
        }
        package::append_cpu_support_cpu(&mut chunks, cpu_chunks);
        let model = vm::vm_opasm::load_model_from_chunks(chunks)
            .map_err(|error| load_error(&cpu_path, error))?;
        model
            .resolve_pipeline(cpu.as_str(), None)
            .map_err(|error| load_error(&cpu_path, error))?;
        let model = Rc::new(model);
        match common {
            Cow::Owned(common) => {
                *state = Some(LoadedFamily {
                    common,
                    cpus: BTreeMap::from([(cpu.as_str(), cpu_bytes)]),
                    model: model.clone(),
                });
            }
            Cow::Borrowed(_) => {
                let loaded = state
                    .as_mut()
                    .expect("borrowed data belongs to the loaded family");
                loaded.cpus.insert(cpu.as_str(), cpu_bytes);
                loaded.model = model.clone();
            }
        }
        Ok(model)
    }
}

fn read_runtime_package(path: &Path) -> Result<Vec<u8>, String> {
    std::fs::read(path)
        .map_err(|error| format!("Cannot read runtime package '{}': {error}", path.display()))
}

fn load_error(path: &Path, error: impl std::fmt::Display) -> String {
    format!("Cannot load runtime package '{}': {error}", path.display())
}

fn installed_family_directory() -> Option<PathBuf> {
    #[cfg(feature = "vm-runtime-opasm-unbundled")]
    {
        let executable = std::env::current_exe().ok()?;
        let directory = executable
            .parent()?
            .join(runtime_bootstrap::CPU_SUPPORT_DIRECTORY);
        #[cfg(feature = "vm-runtime-opasm-artifact")]
        if !directory.is_dir() && runtime_package_artifact_path().is_some_and(|path| path.is_file())
        {
            return None;
        }
        Some(directory)
    }
    #[cfg(not(feature = "vm-runtime-opasm-unbundled"))]
    None
}

#[cfg(not(feature = "vm-runtime-opasm-unbundled"))]
fn bundled_package(registry: &ModuleRegistry) -> Option<Cow<'static, [u8]>> {
    if families::BUILTIN_REGISTRY.matches(registry) {
        Some(Cow::Borrowed(include_bytes!(concat!(
            env!("OUT_DIR"),
            "/builtin.opasm"
        ))))
    } else {
        build_hierarchy_package_from_registry(registry)
            .ok()
            .map(Cow::Owned)
    }
}

pub fn build_execution_model(
    registry: &ModuleRegistry,
    cpu: CpuType,
) -> Option<HierarchyExecutionModel> {
    build_execution_model_for_request(registry, cpu, None)
}

pub fn build_execution_model_for_request(
    registry: &ModuleRegistry,
    cpu: CpuType,
    opasm_package_path: Option<&Path>,
) -> Option<HierarchyExecutionModel> {
    #[cfg(feature = "vm-runtime-opasm-artifact")]
    let cwd_artifact_path = runtime_package_artifact_path();

    #[cfg(feature = "vm-runtime-opasm-artifact")]
    let cwd_artifact_path = cwd_artifact_path.as_deref();

    #[cfg(not(feature = "vm-runtime-opasm-artifact"))]
    let cwd_artifact_path = None;

    let started = crate::phase_profile::path_profile_is_enabled().then(std::time::Instant::now);
    let result = build_execution_model_for_request_with_artifact_path(
        registry,
        cpu,
        opasm_package_path,
        cwd_artifact_path,
    );
    if let Some(started) = started {
        crate::phase_profile::record_execution_path_for_active_scope(
            "vm.model.bootstrap",
            started.elapsed(),
        );
    }
    result
}

pub(crate) fn build_execution_model_for_request_with_artifact_path(
    registry: &ModuleRegistry,
    cpu: CpuType,
    opasm_package_path: Option<&Path>,
    cwd_artifact_path: Option<&Path>,
) -> Option<HierarchyExecutionModel> {
    // Explicit packages are authoritative; their loader never uses bundled fallback bytes.
    if let Some(path) = opasm_package_path {
        return runtime_bootstrap::bootstrap_execution_model_for_request(
            Some(path),
            cwd_artifact_path,
            None,
            false,
        );
    }

    #[cfg(any(feature = "vm-runtime-only", feature = "vm-runtime-opasm-unbundled"))]
    let _ = cpu;

    #[cfg(feature = "vm-runtime-opasm-unbundled")]
    let _ = registry;

    #[cfg(all(
        not(feature = "vm-runtime-opasm-unbundled"),
        not(feature = "vm-runtime-only")
    ))]
    let fallback_package_bytes = if registry.resolve_pipeline(cpu, None).is_ok() {
        bundled_package(registry)
    } else {
        None
    };

    #[cfg(all(
        not(feature = "vm-runtime-opasm-unbundled"),
        feature = "vm-runtime-only"
    ))]
    let fallback_package_bytes = bundled_package(registry);

    #[cfg(feature = "vm-runtime-opasm-unbundled")]
    let fallback_package_bytes: Option<Vec<u8>> = None;

    runtime_bootstrap::bootstrap_execution_model_for_request(
        opasm_package_path,
        cwd_artifact_path,
        fallback_package_bytes.as_deref(),
        fallback_package_bytes.is_some(),
    )
}

#[cfg(feature = "vm-runtime-opasm-artifact")]
pub fn runtime_package_artifact_path_for_dir(base_dir: &Path) -> PathBuf {
    runtime_bootstrap::runtime_package_artifact_path_for_dir(base_dir)
}

#[cfg(feature = "vm-runtime-opasm-artifact")]
fn runtime_package_artifact_path() -> Option<PathBuf> {
    runtime_bootstrap::runtime_package_artifact_path_from_cwd()
}

pub fn load_execution_model_from_path(path: &Path) -> Option<HierarchyExecutionModel> {
    runtime_bootstrap::load_execution_model_from_path(path)
}

#[cfg(all(test, not(feature = "vm-runtime-opasm-unbundled")))]
mod tests {
    use super::*;
    use families::BUILTIN_REGISTRY;

    #[test]
    fn bundled_package_matches_the_authoritative_producer() {
        let mut registry = BUILTIN_REGISTRY.instantiate();
        let package = bundled_package(&registry).unwrap();
        assert!(matches!(package, Cow::Borrowed(_)));
        assert_eq!(
            package.as_ref(),
            build_hierarchy_package_from_registry(&registry).unwrap()
        );
        registry.set_syntax_aliases(&[]).unwrap();
        assert!(BUILTIN_REGISTRY.matches(&registry));
        assert_eq!(
            package.as_ref(),
            build_hierarchy_package_from_registry(&registry).unwrap()
        );
    }

    #[test]
    fn bundled_package_is_invalidated_by_either_kind_of_registration() {
        let mut registry = BUILTIN_REGISTRY.instantiate();
        registry.register_family(Box::new(families::mos6502::module::MOS6502FamilyModule));
        assert!(!BUILTIN_REGISTRY.matches(&registry));
        assert!(matches!(bundled_package(&registry), Some(Cow::Owned(_))));
        let mut registry = BUILTIN_REGISTRY.instantiate();
        registry.register_cpu(Box::new(families::mos6502::module::M6502CpuModule));
        assert!(!BUILTIN_REGISTRY.matches(&registry));
        assert!(matches!(bundled_package(&registry), Some(Cow::Owned(_))));
    }
}
