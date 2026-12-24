// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Family/CPU/Dialect hierarchy schema and resolver for package/runtime use.
//!
//! This mirrors opForge registry semantics for pipeline selection:
//! explicit dialect override, then CPU default dialect, then family canonical.

use std::borrow::Cow;
use std::collections::{HashMap, HashSet};

/// Package validation and lookup both fold only ASCII. Already normalized
/// names can use the bytes of their stored key directly.
pub fn lowercase_key(value: &str) -> Cow<'_, str> {
    if value.bytes().any(|byte| byte.is_ascii_uppercase()) {
        Cow::Owned(value.to_ascii_lowercase())
    } else {
        Cow::Borrowed(value)
    }
}

/// Normalized, case-insensitive identifier key used for package lookups.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct NormalizedId(String);

impl NormalizedId {
    pub fn new(raw: &str) -> Self {
        Self(raw.to_ascii_lowercase())
    }

    pub fn as_str(&self) -> &str {
        &self.0
    }
}

/// Family descriptor from package metadata.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct FamilyDescriptor {
    pub id: String,
    pub canonical_dialect: String,
}

/// CPU descriptor from package metadata.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CpuDescriptor {
    pub id: String,
    pub family_id: String,
    pub default_dialect: Option<String>,
    pub canonical_cpu_id: Option<String>,
}

/// Package-owned execution properties for one canonical CPU.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CpuExecutionProperties {
    pub cpu_id: String,
    pub word_size_bytes: u32,
    pub max_program_address: u32,
    pub data_little_endian: bool,
}

/// Dialect descriptor from package metadata.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DialectDescriptor {
    pub id: String,
    pub family_id: String,
    pub cpu_allow_list: Option<Vec<String>>,
}

/// Ownership model for scoped `REGS` and `FORM` entries.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ScopedOwner {
    Family(String),
    Cpu(String),
    Dialect(String),
}

impl ScopedOwner {
    pub fn owner_tag(&self) -> u8 {
        match self {
            Self::Family(_) => 0,
            Self::Cpu(_) => 1,
            Self::Dialect(_) => 2,
        }
    }

    pub fn owner_id(&self) -> &str {
        match self {
            Self::Family(id) | Self::Cpu(id) | Self::Dialect(id) => id,
        }
    }

    pub fn owner_id_mut(&mut self) -> &mut String {
        match self {
            Self::Family(id) | Self::Cpu(id) | Self::Dialect(id) => id,
        }
    }

    pub fn from_owner_tag(owner_tag: u8, owner_id: String) -> Option<Self> {
        match owner_tag {
            0 => Some(Self::Family(owner_id)),
            1 => Some(Self::Cpu(owner_id)),
            2 => Some(Self::Dialect(owner_id)),
            _ => None,
        }
    }

    pub fn key_parts_lowercase(&self) -> (u8, String) {
        (self.owner_tag(), self.owner_id().to_ascii_lowercase())
    }

    pub fn normalize_owner_id_ascii_lowercase(&mut self) {
        *self.owner_id_mut() = self.owner_id().to_ascii_lowercase();
    }

    pub fn cmp_scope_key(&self, other: &Self) -> std::cmp::Ordering {
        self.owner_tag()
            .cmp(&other.owner_tag())
            .then_with(|| self.owner_id().cmp(other.owner_id()))
    }

    pub fn same_variant(&self, other: &Self) -> bool {
        std::mem::discriminant(self) == std::mem::discriminant(other)
    }

    pub fn same_scope(&self, other: &Self) -> bool {
        self.same_variant(other) && self.owner_id() == other.owner_id()
    }

    /// Compare package owner keys without allocating their lowercase forms.
    pub fn eq_ignore_ascii_case(&self, other: &Self) -> bool {
        self.same_variant(other) && self.owner_id().eq_ignore_ascii_case(other.owner_id())
    }
}

/// Register descriptor with explicit scope ownership.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ScopedRegisterDescriptor {
    pub owner: ScopedOwner,
    pub id: String,
}

/// Form descriptor with explicit scope ownership.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ScopedFormDescriptor {
    pub owner: ScopedOwner,
    pub mnemonic: String,
}

/// Fully-resolved hierarchy context.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ResolvedHierarchy {
    pub family_id: String,
    pub cpu_id: String,
    pub dialect_id: String,
}

/// Fully-resolved hierarchy context with descriptor handles for downstream table lookups.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ResolvedHierarchyContext<'a> {
    pub family_id: &'a str,
    pub cpu_id: &'a str,
    pub dialect_id: &'a str,
    pub family: &'a FamilyDescriptor,
    pub cpu: &'a CpuDescriptor,
    pub dialect: &'a DialectDescriptor,
}

/// Hierarchy errors used by validator and resolver.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum HierarchyError {
    DuplicateFamilyId {
        family_id: String,
    },
    DuplicateCpuId {
        cpu_id: String,
    },
    DuplicateDialectId {
        family_id: String,
        dialect_id: String,
    },
    MissingCpu {
        cpu_id: String,
    },
    MissingFamilyForCpu {
        cpu_id: String,
        family_id: String,
    },
    MissingCanonicalCpu {
        cpu_id: String,
        canonical_cpu_id: String,
    },
    MissingDialectRef {
        owner_kind: &'static str,
        owner_id: String,
        dialect_id: String,
    },
    CrossFamilyDialectSelection {
        owner_kind: &'static str,
        owner_id: String,
        owner_family_id: String,
        dialect_id: String,
        dialect_family_id: String,
    },
    UnknownCpuInDialectAllowList {
        dialect_id: String,
        family_id: String,
        cpu_id: String,
    },
    CpuBlockedByDialectAllowList {
        cpu_id: String,
        dialect_id: String,
    },
}

impl std::fmt::Display for HierarchyError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::DuplicateFamilyId { family_id } => {
                write!(f, "duplicate family id '{}'", family_id)
            }
            Self::DuplicateCpuId { cpu_id } => write!(f, "duplicate cpu id '{}'", cpu_id),
            Self::DuplicateDialectId {
                family_id,
                dialect_id,
            } => write!(
                f,
                "duplicate dialect '{}' in family '{}'",
                dialect_id, family_id
            ),
            Self::MissingCpu { cpu_id } => write!(f, "unknown cpu '{}'", cpu_id),
            Self::MissingFamilyForCpu { cpu_id, family_id } => write!(
                f,
                "cpu '{}' references missing family '{}'",
                cpu_id, family_id
            ),
            Self::MissingCanonicalCpu {
                cpu_id,
                canonical_cpu_id,
            } => write!(
                f,
                "cpu '{}' references missing canonical cpu '{}'",
                cpu_id, canonical_cpu_id
            ),
            Self::MissingDialectRef {
                owner_kind,
                owner_id,
                dialect_id,
            } => write!(
                f,
                "{} '{}' references missing dialect '{}'",
                owner_kind, owner_id, dialect_id
            ),
            Self::CrossFamilyDialectSelection {
                owner_kind,
                owner_id,
                owner_family_id,
                dialect_id,
                dialect_family_id,
            } => write!(
                f,
                "{} '{}' in family '{}' cannot select dialect '{}' from family '{}'",
                owner_kind, owner_id, owner_family_id, dialect_id, dialect_family_id
            ),
            Self::UnknownCpuInDialectAllowList {
                dialect_id,
                family_id,
                cpu_id,
            } => write!(
                f,
                "dialect '{}' in family '{}' has unknown cpu '{}' in allow-list",
                dialect_id, family_id, cpu_id
            ),
            Self::CpuBlockedByDialectAllowList { cpu_id, dialect_id } => write!(
                f,
                "cpu '{}' is not compatible with dialect '{}'",
                cpu_id, dialect_id
            ),
        }
    }
}

impl std::error::Error for HierarchyError {}

/// Validated hierarchy package view with case-insensitive lookup keys.
#[derive(Debug)]
pub struct HierarchyPackage {
    families: HashMap<NormalizedId, FamilyDescriptor>,
    cpus: HashMap<NormalizedId, CpuDescriptor>,
    dialects: HashMap<(NormalizedId, NormalizedId), DialectDescriptor>,
    dialect_families: HashMap<NormalizedId, HashSet<NormalizedId>>,
}

impl HierarchyPackage {
    pub fn new(
        families: Vec<FamilyDescriptor>,
        cpus: Vec<CpuDescriptor>,
        dialects: Vec<DialectDescriptor>,
    ) -> Result<Self, HierarchyError> {
        let mut family_map = HashMap::new();
        for family in families {
            let key = NormalizedId::new(&family.id);
            if family_map.contains_key(&key) {
                return Err(HierarchyError::DuplicateFamilyId {
                    family_id: family.id,
                });
            }
            family_map.insert(key, family);
        }

        let mut dialect_map = HashMap::new();
        let mut dialect_families: HashMap<NormalizedId, HashSet<NormalizedId>> = HashMap::new();
        for dialect in dialects {
            let family_key = NormalizedId::new(&dialect.family_id);
            let dialect_key = NormalizedId::new(&dialect.id);

            let composite = (family_key.clone(), dialect_key.clone());
            if dialect_map.contains_key(&composite) {
                return Err(HierarchyError::DuplicateDialectId {
                    family_id: dialect.family_id,
                    dialect_id: dialect.id,
                });
            }

            dialect_families
                .entry(dialect_key)
                .or_default()
                .insert(family_key);
            dialect_map.insert(composite, dialect);
        }

        let mut cpu_map = HashMap::new();
        for cpu in cpus {
            let cpu_key = NormalizedId::new(&cpu.id);
            if cpu_map.contains_key(&cpu_key) {
                return Err(HierarchyError::DuplicateCpuId { cpu_id: cpu.id });
            }
            cpu_map.insert(cpu_key, cpu);
        }

        let package = Self {
            families: family_map,
            cpus: cpu_map,
            dialects: dialect_map,
            dialect_families,
        };

        package.validate_cross_references()?;
        Ok(package)
    }

    pub fn resolve_pipeline(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
    ) -> Result<ResolvedHierarchy, HierarchyError> {
        let resolved = self.resolve_pipeline_context(cpu_id, dialect_override)?;
        Ok(ResolvedHierarchy {
            family_id: resolved.family_id.to_string(),
            cpu_id: resolved.cpu_id.to_string(),
            dialect_id: resolved.dialect_id.to_string(),
        })
    }

    pub fn resolve_pipeline_context(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
    ) -> Result<ResolvedHierarchyContext<'_>, HierarchyError> {
        let (family, cpu, dialect) = self.resolve_pipeline_parts(cpu_id, dialect_override)?;
        Ok(ResolvedHierarchyContext {
            family_id: &family.id,
            cpu_id: &cpu.id,
            dialect_id: &dialect.id,
            family,
            cpu,
            dialect,
        })
    }

    fn resolve_pipeline_parts<'a>(
        &'a self,
        cpu_id: &str,
        dialect_override: Option<&str>,
    ) -> Result<
        (
            &'a FamilyDescriptor,
            &'a CpuDescriptor,
            &'a DialectDescriptor,
        ),
        HierarchyError,
    > {
        let cpu_key = NormalizedId::new(cpu_id);
        let requested_cpu = self
            .cpus
            .get(&cpu_key)
            .ok_or_else(|| HierarchyError::MissingCpu {
                cpu_id: cpu_id.to_string(),
            })?;
        let cpu = if let Some(canonical_cpu_id) = requested_cpu.canonical_cpu_id.as_deref() {
            self.cpus
                .get(&NormalizedId::new(canonical_cpu_id))
                .ok_or_else(|| HierarchyError::MissingCanonicalCpu {
                    cpu_id: requested_cpu.id.clone(),
                    canonical_cpu_id: canonical_cpu_id.to_string(),
                })?
        } else {
            requested_cpu
        };

        let family_key = NormalizedId::new(&cpu.family_id);
        let family =
            self.families
                .get(&family_key)
                .ok_or_else(|| HierarchyError::MissingFamilyForCpu {
                    cpu_id: cpu.id.clone(),
                    family_id: cpu.family_id.clone(),
                })?;

        let selected = if let Some(override_id) = dialect_override {
            match self.lookup_dialect(&family_key, override_id) {
                Some(dialect) => dialect,
                None => {
                    if let Some(other_family) =
                        self.find_cross_family_dialect(&family_key, &NormalizedId::new(override_id))
                    {
                        return Err(HierarchyError::CrossFamilyDialectSelection {
                            owner_kind: "cpu",
                            owner_id: cpu.id.clone(),
                            owner_family_id: cpu.family_id.clone(),
                            dialect_id: override_id.to_string(),
                            dialect_family_id: other_family,
                        });
                    }
                    return Err(HierarchyError::MissingDialectRef {
                        owner_kind: "dialect override",
                        owner_id: cpu.id.clone(),
                        dialect_id: override_id.to_string(),
                    });
                }
            }
        } else if let Some(default_dialect) = cpu.default_dialect.as_deref() {
            self.lookup_dialect(&family_key, default_dialect)
                .ok_or_else(|| HierarchyError::MissingDialectRef {
                    owner_kind: "cpu default dialect",
                    owner_id: cpu.id.clone(),
                    dialect_id: default_dialect.to_string(),
                })?
        } else {
            self.lookup_dialect(&family_key, &family.canonical_dialect)
                .ok_or_else(|| HierarchyError::MissingDialectRef {
                    owner_kind: "family canonical dialect",
                    owner_id: family.id.clone(),
                    dialect_id: family.canonical_dialect.clone(),
                })?
        };

        if !self.dialect_allows_cpu(selected, &cpu_key) {
            return Err(HierarchyError::CpuBlockedByDialectAllowList {
                cpu_id: cpu.id.clone(),
                dialect_id: selected.id.clone(),
            });
        }

        Ok((family, cpu, selected))
    }

    fn validate_cross_references(&self) -> Result<(), HierarchyError> {
        for cpu in self.cpus.values() {
            let family_key = NormalizedId::new(&cpu.family_id);
            if !self.families.contains_key(&family_key) {
                return Err(HierarchyError::MissingFamilyForCpu {
                    cpu_id: cpu.id.clone(),
                    family_id: cpu.family_id.clone(),
                });
            }
            if let Some(canonical_cpu_id) = cpu.canonical_cpu_id.as_deref() {
                if !self.cpus.contains_key(&NormalizedId::new(canonical_cpu_id)) {
                    return Err(HierarchyError::MissingCanonicalCpu {
                        cpu_id: cpu.id.clone(),
                        canonical_cpu_id: canonical_cpu_id.to_string(),
                    });
                }
            }
            if let Some(default_dialect) = cpu.default_dialect.as_deref() {
                self.validate_dialect_ref(
                    "cpu default dialect",
                    &cpu.id,
                    &cpu.family_id,
                    default_dialect,
                )?;
            }
        }

        for family in self.families.values() {
            self.validate_dialect_ref(
                "family canonical dialect",
                &family.id,
                &family.id,
                &family.canonical_dialect,
            )?;
        }

        for dialect in self.dialects.values() {
            if let Some(allow_list) = dialect.cpu_allow_list.as_deref() {
                for cpu_id in allow_list {
                    let cpu_key = NormalizedId::new(cpu_id);
                    let Some(cpu) = self.cpus.get(&cpu_key) else {
                        return Err(HierarchyError::UnknownCpuInDialectAllowList {
                            dialect_id: dialect.id.clone(),
                            family_id: dialect.family_id.clone(),
                            cpu_id: cpu_id.clone(),
                        });
                    };
                    if !NormalizedId::new(&cpu.family_id).eq(&NormalizedId::new(&dialect.family_id))
                    {
                        return Err(HierarchyError::CrossFamilyDialectSelection {
                            owner_kind: "dialect allow-list",
                            owner_id: dialect.id.clone(),
                            owner_family_id: dialect.family_id.clone(),
                            dialect_id: dialect.id.clone(),
                            dialect_family_id: cpu.family_id.clone(),
                        });
                    }
                }
            }
        }

        Ok(())
    }

    fn validate_dialect_ref(
        &self,
        owner_kind: &'static str,
        owner_id: &str,
        owner_family_id: &str,
        dialect_id: &str,
    ) -> Result<(), HierarchyError> {
        let family_key = NormalizedId::new(owner_family_id);
        let dialect_key = NormalizedId::new(dialect_id);
        if self
            .dialects
            .contains_key(&(family_key.clone(), dialect_key.clone()))
        {
            return Ok(());
        }

        if let Some(other_family) = self.find_cross_family_dialect(&family_key, &dialect_key) {
            return Err(HierarchyError::CrossFamilyDialectSelection {
                owner_kind,
                owner_id: owner_id.to_string(),
                owner_family_id: owner_family_id.to_string(),
                dialect_id: dialect_id.to_string(),
                dialect_family_id: other_family,
            });
        }

        Err(HierarchyError::MissingDialectRef {
            owner_kind,
            owner_id: owner_id.to_string(),
            dialect_id: dialect_id.to_string(),
        })
    }

    fn lookup_dialect(
        &self,
        family_key: &NormalizedId,
        dialect_id: &str,
    ) -> Option<&DialectDescriptor> {
        let dialect_key = NormalizedId::new(dialect_id);
        self.dialects
            .get(&(family_key.clone(), dialect_key))
            .map(|dialect| dialect as _)
    }

    fn find_cross_family_dialect(
        &self,
        family_key: &NormalizedId,
        dialect_key: &NormalizedId,
    ) -> Option<String> {
        self.dialect_families.get(dialect_key).and_then(|families| {
            families
                .iter()
                .find(|candidate| *candidate != family_key)
                .map(|candidate| candidate.as_str().to_string())
        })
    }

    fn dialect_allows_cpu(&self, dialect: &DialectDescriptor, cpu_key: &NormalizedId) -> bool {
        match dialect.cpu_allow_list.as_deref() {
            None => true,
            Some(allow_list) => allow_list
                .iter()
                .any(|cpu_id| NormalizedId::new(cpu_id) == *cpu_key),
        }
    }

    pub fn family_ids(&self) -> Vec<String> {
        let mut ids: Vec<_> = self
            .families
            .values()
            .map(|family| family.id.clone())
            .collect();
        ids.sort();
        ids
    }

    /// Iterate over the registered CPU and alias spellings in unspecified order.
    pub fn cpu_ids(&self) -> impl Iterator<Item = &str> {
        self.cpus.values().map(|cpu| cpu.id.as_str())
    }

    pub fn cpu_descriptors(&self) -> Vec<CpuDescriptor> {
        let mut cpus: Vec<_> = self.cpus.values().cloned().collect();
        cpus.sort_by(|a, b| a.id.cmp(&b.id));
        cpus
    }
}
