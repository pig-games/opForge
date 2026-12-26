// SPDX-License-Identifier: GPL-3.0-or-later

//! Symbol model and symbol-table types shared across libopforge crates.

use std::borrow::Cow;
use std::cell::{Cell, OnceCell, RefCell};
use std::collections::{btree_map::Entry, BTreeMap, HashMap, HashSet};
use std::io::{self, Write};
use std::sync::OnceLock;
use std::time::{Duration, Instant};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SymbolVisibility {
    Public,
    Private,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SymbolKind {
    Label,
    Variable,
}

#[derive(Debug, Clone)]
pub struct Symbol {
    pub name: String,
    pub val: u32,
    pub rw: bool,
    pub updated: bool,
    pub visibility: SymbolVisibility,
    pub module_id: Option<String>,
}

impl Symbol {
    #[must_use]
    pub fn kind(&self) -> SymbolKind {
        if self.rw {
            SymbolKind::Variable
        } else {
            SymbolKind::Label
        }
    }
}

/// Transitional alias for existing internal naming.
pub type SymbolTableEntry = Symbol;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SourceSpan {
    pub line: u32,
    pub col_start: usize,
    pub col_end: usize,
}

#[derive(Debug, Clone)]
pub struct ImportItem {
    pub name: String,
    pub alias: Option<String>,
    pub span: SourceSpan,
}

impl ImportItem {
    /// An unaliased wildcard contributes names only when a public entry matches.
    fn explicit_local_name(&self) -> Option<&str> {
        match self.alias.as_deref() {
            Some(alias) => Some(alias),
            None if self.name == "*" => None,
            None => Some(&self.name),
        }
    }
}

#[derive(Debug, Clone)]
pub struct ImportParam {
    pub name: String,
    pub value_repr: String,
    pub span: SourceSpan,
}

#[derive(Debug, Clone)]
pub struct ImportSectionMap {
    pub logical: String,
    pub concrete: String,
    pub span: SourceSpan,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LogicalSectionKind {
    Code,
    Data,
    Bss,
}

#[derive(Debug, Clone)]
pub struct LogicalSectionContract {
    pub name: String,
    pub kind: LogicalSectionKind,
    pub span: SourceSpan,
}

#[derive(Debug, Clone)]
pub struct ModuleImport {
    pub module_id: String,
    pub alias: Option<String>,
    pub qualifier: Option<String>,
    pub items: Vec<ImportItem>,
    pub selected_roots: Vec<ImportItem>,
    pub params: Vec<ImportParam>,
    pub section_maps: Vec<ImportSectionMap>,
    pub span: SourceSpan,
}

#[derive(Debug, Clone)]
pub struct ModuleInfo {
    pub name: String,
    pub imports: Vec<ModuleImport>,
    pub logical_sections: Vec<LogicalSectionContract>,
    pub symbol_references: HashMap<String, HashSet<String>>,
    pub unowned_references: HashMap<String, HashSet<String>>,
}

impl ModuleInfo {
    fn import_target(&self, qualifier: &str) -> Option<&str> {
        self.imports.iter().find_map(|import| {
            import
                .qualifier
                .as_deref()?
                .eq_ignore_ascii_case(qualifier)
                .then_some(import.module_id.as_str())
        })
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ReachableUnit {
    pub importing_module: String,
    pub module_id: String,
    pub symbol_name: String,
    pub full_name: String,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ImportIssueKind {
    Directive,
    Symbol,
}

#[derive(Debug, Clone)]
pub struct ImportIssue {
    pub line: u32,
    pub column: Option<usize>,
    pub kind: ImportIssueKind,
    pub message: String,
    pub param: Option<String>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ImportResult {
    Ok,
    AliasCollision,
    SelectiveCollision,
}

/// Two imported module paths match the same qualified name.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct AmbiguousImportPath;

struct ImportedPath<'a> {
    module_id: &'a str,
    symbol_name: &'a str,
    full_name: Cow<'a, str>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ImportedSymbolResolution {
    Resolved {
        module_id: String,
        symbol_name: String,
        full_name: String,
    },
    Unresolved,
    Ambiguous,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[must_use]
pub enum SymbolTableResult {
    Ok,
    Duplicate,
    NotFound,
    TableFull,
}

pub const MAX_ENTRIES: usize = 66000;

fn normalized_ascii_upper_lookup_key(name: &str) -> Cow<'_, str> {
    if name.bytes().any(|byte| byte.is_ascii_lowercase()) {
        Cow::Owned(name.to_ascii_uppercase())
    } else {
        Cow::Borrowed(name)
    }
}

/// A lookup may already have the full spelling or be trying a lexical
/// prefix. Keep the two parts separate until a caller needs an owned name.
#[derive(Clone, Copy, Debug)]
pub enum SymbolKey<'a> {
    Full(&'a str),
    Scoped(&'a str, &'a str),
}

impl SymbolKey<'_> {
    pub fn spelling(self) -> String {
        match self {
            Self::Full(name) => name.to_owned(),
            Self::Scoped(scope, name) => {
                let mut full = String::with_capacity(scope.len() + 1 + name.len());
                full.push_str(scope);
                full.push('.');
                full.push_str(name);
                full
            }
        }
    }

    fn byte_len(self) -> usize {
        match self {
            Self::Full(name) => name.len(),
            Self::Scoped(scope, name) => scope.len() + 1 + name.len(),
        }
    }

    fn copy_to(self, bytes: &mut [u8]) {
        match self {
            Self::Full(name) => bytes.copy_from_slice(name.as_bytes()),
            Self::Scoped(scope, name) => {
                bytes[..scope.len()].copy_from_slice(scope.as_bytes());
                bytes[scope.len()] = b'.';
                bytes[scope.len() + 1..].copy_from_slice(name.as_bytes());
            }
        }
    }

    fn matches(self, bytes: &[u8]) -> bool {
        match self {
            Self::Full(name) => bytes == name.as_bytes(),
            Self::Scoped(scope, name) => {
                bytes
                    .strip_prefix(scope.as_bytes())
                    .and_then(|tail| tail.strip_prefix(b"."))
                    == Some(name.as_bytes())
            }
        }
    }

    // Only the slot depends on this shortcut. A hit checks all the bytes.
    fn recent_slot(self, length: usize) -> usize {
        let (Self::Full(name) | Self::Scoped(_, name)) = self;
        let tail = name.as_bytes().last().copied().unwrap_or(b'.');
        (length ^ usize::from(tail)) % RECENT_SYMBOLS
    }

    /// Probe an ASCII-uppercase index without changing the original spelling.
    #[must_use]
    pub fn lookup<T>(self, index: &HashMap<String, T>) -> Option<&T> {
        if index.is_empty() {
            return None;
        }
        let mut buffer = [0; 64];
        let Some(key) = buffer.get_mut(..self.byte_len()) else {
            if let Self::Full(name) = self {
                return index.get(normalized_ascii_upper_lookup_key(name).as_ref());
            }
            let mut key = self.spelling();
            key.make_ascii_uppercase();
            return index.get(&key);
        };
        self.copy_to(key);
        key.make_ascii_uppercase();
        index.get(std::str::from_utf8(key).expect("ASCII case conversion preserves UTF-8"))
    }
}

#[must_use]
pub fn lookup_symbol_key<'a, T>(index: &'a HashMap<String, T>, name: &str) -> Option<&'a T> {
    SymbolKey::Full(name).lookup(index)
}

fn rust_symbol_profile_enabled() -> bool {
    static ENABLED: OnceLock<bool> = OnceLock::new();
    *ENABLED.get_or_init(|| std::env::var_os("OPFORGE_PROFILE_RUST_SYMBOL_PATHS").is_some())
}

#[derive(Debug, Default)]
struct SymbolProfileStat {
    count: Cell<usize>,
    duration: Cell<Duration>,
}

impl SymbolProfileStat {
    fn record(&self, duration: Duration) {
        self.count.set(self.count.get().saturating_add(1));
        self.duration
            .set(self.duration.get().saturating_add(duration));
    }

    fn snapshot(&self) -> SymbolProfileStatSnapshot {
        SymbolProfileStatSnapshot {
            count: self.count.get(),
            duration: self.duration.get(),
        }
    }
}

#[derive(Debug, Default)]
struct SymbolTableRustProfile {
    record_symbol_reference: SymbolProfileStat,
    reachable_units_from_root_references: SymbolProfileStat,
    module_symbol_for_full_name: SymbolProfileStat,
    resolve_import_alias: SymbolProfileStat,
    resolve_selective_import: SymbolProfileStat,
    resolve_imported_symbol: SymbolProfileStat,
    validate_imports: SymbolProfileStat,
}

#[derive(Debug, Clone, Copy, Default)]
pub struct SymbolProfileStatSnapshot {
    pub count: usize,
    pub duration: Duration,
}

#[derive(Debug, Clone, Copy, Default)]
pub struct SymbolTableRustProfileSnapshot {
    pub record_symbol_reference: SymbolProfileStatSnapshot,
    pub reachable_units_from_root_references: SymbolProfileStatSnapshot,
    pub module_symbol_for_full_name: SymbolProfileStatSnapshot,
    pub resolve_import_alias: SymbolProfileStatSnapshot,
    pub resolve_selective_import: SymbolProfileStatSnapshot,
    pub resolve_imported_symbol: SymbolProfileStatSnapshot,
    pub validate_imports: SymbolProfileStatSnapshot,
}

const RECENT_SYMBOLS: usize = 32;
const MAX_RECENT_BYTES: usize = 128;

#[derive(Debug, Clone, Copy)]
struct RecentSymbol {
    spelling: [u8; MAX_RECENT_BYTES],
    length: usize,
    entry_count: usize,
    position: Option<usize>,
}

impl RecentSymbol {
    const EMPTY: Self = Self {
        spelling: [0; MAX_RECENT_BYTES],
        length: 0,
        entry_count: 0,
        position: None,
    };
}

#[derive(Debug, Default)]
pub struct SymbolTable {
    entries: Vec<SymbolTableEntry>,
    index: HashMap<String, usize>,
    recent: OnceCell<RefCell<Box<[RecentSymbol; RECENT_SYMBOLS]>>>,
    module_info: Vec<ModuleInfo>,
    module_index: HashMap<String, usize>,
    last_module: Cell<usize>,
    module_logical_section_index: HashMap<String, HashMap<String, usize>>,
    output_root_references: HashSet<(String, String)>,
    reachable_units_compute_count: Cell<usize>,
    reachable_units_compute_time: Cell<Duration>,
    rust_profile: SymbolTableRustProfile,
}

impl SymbolTable {
    #[must_use]
    pub fn new() -> Self {
        Self::default()
    }

    pub fn register_module(&mut self, name: &str) -> SymbolTableResult {
        let key = normalized_ascii_upper_lookup_key(name);
        if self.module_index.contains_key(key.as_ref()) {
            return SymbolTableResult::Duplicate;
        }
        let key = key.into_owned();
        let idx = self.module_info.len();
        self.module_info.push(ModuleInfo {
            name: name.to_string(),
            imports: Vec::new(),
            logical_sections: Vec::new(),
            symbol_references: HashMap::new(),
            unowned_references: HashMap::new(),
        });
        self.module_index.insert(key, idx);
        self.module_logical_section_index
            .insert(name.to_ascii_uppercase(), HashMap::new());
        SymbolTableResult::Ok
    }

    pub fn add_logical_section(
        &mut self,
        module: &str,
        name: String,
        kind: LogicalSectionKind,
        span: SourceSpan,
    ) {
        let module_key = normalized_ascii_upper_lookup_key(module).into_owned();
        if !self.module_index.contains_key(module_key.as_str()) {
            let _ = self.register_module(module);
        }
        let module_idx = *self
            .module_index
            .get(module_key.as_str())
            .expect("module index");
        let section_key = normalized_ascii_upper_lookup_key(&name).into_owned();
        if let Some(&section_idx) = self
            .module_logical_section_index
            .get(module_key.as_str())
            .and_then(|index| index.get(section_key.as_str()))
        {
            let existing = &mut self.module_info[module_idx].logical_sections[section_idx];
            existing.kind = kind;
            existing.span = span;
            return;
        }
        let section_idx = self.module_info[module_idx].logical_sections.len();
        self.module_info[module_idx]
            .logical_sections
            .push(LogicalSectionContract { name, kind, span });
        self.module_logical_section_index
            .get_mut(module_key.as_str())
            .expect("logical section index")
            .insert(section_key, section_idx);
    }

    #[must_use]
    pub fn has_module(&self, name: &str) -> bool {
        self.module_info(name).is_some()
    }

    pub fn add_import(&mut self, module: &str, import: ModuleImport) -> ImportResult {
        if self.module_info_mut(module).is_none() {
            let _ = self.register_module(module);
        }
        let info = self.module_info_mut(module).expect("module info");

        if import
            .qualifier
            .as_deref()
            .is_some_and(|alias| info.import_target(alias).is_some())
        {
            return ImportResult::AliasCollision;
        }

        for local in import
            .items
            .iter()
            .filter_map(ImportItem::explicit_local_name)
        {
            if info
                .imports
                .iter()
                .flat_map(|existing| existing.items.iter())
                .filter_map(ImportItem::explicit_local_name)
                .any(|existing| existing.eq_ignore_ascii_case(local))
            {
                return ImportResult::SelectiveCollision;
            }
        }

        info.imports.push(import);
        ImportResult::Ok
    }

    #[must_use]
    pub fn module_imports(&self, name: &str) -> Option<&[ModuleImport]> {
        self.module_info(name).map(|info| info.imports.as_slice())
    }

    #[must_use]
    pub fn modules(&self) -> &[ModuleInfo] {
        &self.module_info
    }

    #[must_use]
    pub fn module(&self, name: &str) -> Option<&ModuleInfo> {
        self.module_info(name)
    }

    #[must_use]
    pub fn logical_section(&self, module: &str, name: &str) -> Option<&LogicalSectionContract> {
        let module_key = normalized_ascii_upper_lookup_key(module);
        let module_idx = *self.module_index.get(module_key.as_ref())?;
        let section_key = normalized_ascii_upper_lookup_key(name);
        let section_idx = *self
            .module_logical_section_index
            .get(module_key.as_ref())?
            .get(section_key.as_ref())?;
        self.module_info
            .get(module_idx)?
            .logical_sections
            .get(section_idx)
    }

    pub fn record_symbol_reference(&mut self, source_full_name: &str, target_full_name: &str) {
        let started_at = rust_symbol_profile_enabled().then(Instant::now);
        if !source_full_name.eq_ignore_ascii_case(target_full_name) {
            if let Some(idx) = self.reference_module_position(source_full_name) {
                self.module_info[idx]
                    .symbol_references
                    .entry(source_full_name.to_owned())
                    .or_default()
                    .insert(target_full_name.to_owned());
            }
        }
        if let Some(started_at) = started_at {
            self.rust_profile
                .record_symbol_reference
                .record(started_at.elapsed());
        }
    }

    fn reference_module_position(&self, source: &str) -> Option<usize> {
        let module = self
            .entry(source)
            .and_then(|entry| entry.module_id.as_deref())
            .or_else(|| {
                self.module_symbol_for_full_name(source)
                    .map(|(module, _)| module)
            })?;
        self.module_position(module)
    }

    /// Replace executed reference provenance at the start of a layout pass.
    pub fn clear_reachability_references(&mut self) {
        for module in &mut self.module_info {
            module.symbol_references.clear();
            module.unowned_references.clear();
        }
        self.output_root_references.clear();
    }

    pub fn record_unowned_reference(
        &mut self,
        module: &str,
        section: &str,
        target_full_name: &str,
    ) {
        if let Some(info) = self.module_info_mut(module) {
            info.unowned_references
                .entry(section.to_string())
                .or_default()
                .insert(target_full_name.to_string());
        }
    }

    pub fn record_output_root_reference(&mut self, importing_module: &str, target_full_name: &str) {
        self.output_root_references
            .insert((importing_module.to_string(), target_full_name.to_string()));
    }

    #[must_use]
    pub fn reachable_units_from_root_references<'a>(&'a self) -> Vec<ReachableUnit> {
        let reachability_started_at = Instant::now();
        self.reachable_units_compute_count
            .set(self.reachable_units_compute_count.get().saturating_add(1));
        let profile_enabled = rust_symbol_profile_enabled();
        let profiled_started_at = profile_enabled.then(Instant::now);
        struct Pending<'a> {
            importing_module: &'a str,
            module_id: &'a str,
            symbol_name: &'a str,
            full_name: &'a str,
            key: Cow<'a, str>,
        }
        let pending = |importing_module: &'a str, full_name: &'a str| {
            let (module_id, symbol_name) = self.module_symbol_for_full_name(full_name)?;
            Some(Pending {
                importing_module,
                module_id,
                symbol_name,
                full_name,
                key: normalized_ascii_upper_lookup_key(full_name),
            })
        };
        let mut queue = Vec::new();
        let mut add_root = |importing_module, reference| {
            queue.extend(pending(importing_module, reference));
        };
        let imported_modules: HashSet<_> = self
            .module_info
            .iter()
            .flat_map(|module| &module.imports)
            .map(|import| normalized_ascii_upper_lookup_key(&import.module_id))
            .collect();
        for (importing_module, reference) in &self.output_root_references {
            add_root(importing_module, reference);
        }
        for module in &self.module_info {
            let imported =
                imported_modules.contains(normalized_ascii_upper_lookup_key(&module.name).as_ref());
            if !imported {
                for reference in module.symbol_references.values().flatten() {
                    add_root(&module.name, reference);
                }
            }
            // Nonlogical sections contribute roots even in an imported module.
            // Logical sections need an actual reached unit first.
            for (section, references) in &module.unowned_references {
                if imported
                    && module
                        .logical_sections
                        .iter()
                        .any(|logical| logical.name.eq_ignore_ascii_case(section))
                {
                    continue;
                }
                for reference in references {
                    add_root(&module.name, reference);
                }
            }
        }

        // Stable ordering decides which importer first reaches an equal key.
        // The same folded key tracks visits and orders the final result.
        queue.sort_by(|a, b| a.key.cmp(&b.key));
        let mut reachable = BTreeMap::new();
        while let Some(unit) = queue.pop() {
            let Entry::Vacant(slot) = reachable.entry(unit.key) else {
                continue;
            };
            let references = self
                .module_info(unit.module_id)
                .and_then(|info| info.symbol_references.get(unit.full_name));
            if let Some(references) = references {
                let start = queue.len();
                for reference in references {
                    if let Some(mut next) = pending(unit.importing_module, reference) {
                        if !next.module_id.eq_ignore_ascii_case(unit.module_id) {
                            next.importing_module = unit.module_id;
                        }
                        queue.push(next);
                    }
                }
                // Pop the smallest reference first, including the first of equal keys.
                queue[start..].sort_by(|a, b| a.key.cmp(&b.key));
                queue[start..].reverse();
            }
            slot.insert(ReachableUnit {
                importing_module: unit.importing_module.to_owned(),
                module_id: unit.module_id.to_owned(),
                symbol_name: unit.symbol_name.to_owned(),
                full_name: unit.full_name.to_owned(),
            });
        }
        let reachable = reachable.into_values().collect();
        self.reachable_units_compute_time
            .set(self.reachable_units_compute_time.get() + reachability_started_at.elapsed());
        if let Some(profiled_started_at) = profiled_started_at {
            self.rust_profile
                .reachable_units_from_root_references
                .record(profiled_started_at.elapsed());
        }
        reachable
    }

    fn module_symbol_for_full_name<'a>(&'a self, full_name: &'a str) -> Option<(&'a str, &'a str)> {
        let profile_enabled = rust_symbol_profile_enabled();
        let started_at = profile_enabled.then(Instant::now);
        let resolved = if let Some(entry) = self.entry(full_name) {
            if let Some(module_id) = entry.module_id.as_ref() {
                if entry.name.len() > module_id.len() + 1
                    && entry.name.as_bytes().get(module_id.len()) == Some(&b'.')
                    && entry.name[..module_id.len()].eq_ignore_ascii_case(module_id)
                {
                    Some((module_id.as_str(), &entry.name[module_id.len() + 1..]))
                } else {
                    None
                }
            } else {
                None
            }
        } else {
            None
        }
        .or_else(|| {
            self.module_info
                .iter()
                .filter_map(|module| {
                    full_name
                        .strip_prefix(&module.name)
                        .and_then(|rest| rest.strip_prefix('.'))
                        .map(|symbol| (module.name.as_str(), symbol))
                })
                .max_by_key(|(module, _)| module.len())
        });
        if let Some(started_at) = started_at {
            self.rust_profile
                .module_symbol_for_full_name
                .record(started_at.elapsed());
        }
        resolved
    }

    // Imports and references change, but registered module names and positions
    // are stable. Verify the last name before skipping normalization and hashing.
    fn module_position(&self, name: &str) -> Option<usize> {
        let last = self.last_module.get();
        if self
            .module_info
            .get(last)
            .is_some_and(|info| info.name == name)
        {
            return Some(last);
        }
        let idx = *lookup_symbol_key(&self.module_index, name)?;
        self.last_module.set(idx);
        Some(idx)
    }

    fn module_info(&self, name: &str) -> Option<&ModuleInfo> {
        let idx = self.module_position(name)?;
        Some(&self.module_info[idx])
    }

    fn module_info_mut(&mut self, name: &str) -> Option<&mut ModuleInfo> {
        let idx = self.module_position(name)?;
        Some(&mut self.module_info[idx])
    }

    #[must_use]
    pub fn resolve_import_alias(&self, module: &str, alias: &str) -> Option<&str> {
        let profile_enabled = rust_symbol_profile_enabled();
        let started_at = profile_enabled.then(Instant::now);
        let resolved = self
            .module_info(module)
            .and_then(|info| info.import_target(alias));
        if let Some(started_at) = started_at {
            self.rust_profile
                .resolve_import_alias
                .record(started_at.elapsed());
        }
        resolved
    }

    #[must_use]
    pub fn resolve_selective_import(&self, module: &str, name: &str) -> Option<(&str, &str)> {
        let profile_enabled = rust_symbol_profile_enabled();
        let started_at = profile_enabled.then(Instant::now);
        let resolved = self.module_info(module).and_then(|info| {
            info.imports.iter().find_map(|import| {
                let target = import.module_id.as_str();
                import.items.iter().find_map(|item| {
                    if let Some(local) = item.explicit_local_name() {
                        return local
                            .eq_ignore_ascii_case(name)
                            .then_some((target, item.name.as_str()));
                    }
                    let entry = self.entry_for_key(SymbolKey::Scoped(target, name))?;
                    if entry.visibility != SymbolVisibility::Public {
                        return None;
                    }
                    Some((target, entry.name.rsplit('.').next()?))
                })
            })
        });
        if let Some(started_at) = started_at {
            self.rust_profile
                .resolve_selective_import
                .record(started_at.elapsed());
        }
        resolved
    }

    #[must_use]
    pub fn resolve_imported_symbol(&self, module: &str, name: &str) -> ImportedSymbolResolution {
        match self.imported_path(module, name) {
            Ok(Some(path)) => ImportedSymbolResolution::Resolved {
                module_id: path.module_id.to_owned(),
                symbol_name: path.symbol_name.to_owned(),
                full_name: path.full_name.into_owned(),
            },
            Ok(None) => ImportedSymbolResolution::Unresolved,
            Err(AmbiguousImportPath) => ImportedSymbolResolution::Ambiguous,
        }
    }

    /// Borrow the declaration's spelling where possible. Forward references
    /// retain the imported qualifier even before the target has a symbol.
    pub fn imported_name<'a>(
        &'a self,
        module: &str,
        name: &'a str,
    ) -> Result<Option<Cow<'a, str>>, AmbiguousImportPath> {
        Ok(self.imported_path(module, name)?.map(|path| path.full_name))
    }

    fn imported_path<'a>(
        &'a self,
        module: &str,
        name: &'a str,
    ) -> Result<Option<ImportedPath<'a>>, AmbiguousImportPath> {
        let profile_enabled = rust_symbol_profile_enabled();
        let started_at = profile_enabled.then(Instant::now);
        let target = if let Some((qualifier, rest)) = name.split_once('.') {
            self.module_info(module).map_or(Ok(None), |info| {
                if let Some(target) = info.import_target(qualifier) {
                    Ok(Some((target, rest)))
                } else {
                    Self::resolve_full_import_path(info, name)
                }
            })
        } else {
            Ok(self.resolve_selective_import(module, name))
        };
        let resolved = target.map(|target| {
            target.map(|(module_id, symbol_name)| {
                let key = SymbolKey::Scoped(module_id, symbol_name);
                let full_name = match self.entry_for_key(key) {
                    Some(entry) => Cow::Borrowed(entry.name.as_str()),
                    None => Cow::Owned(key.spelling()),
                };
                ImportedPath {
                    module_id,
                    symbol_name,
                    full_name,
                }
            })
        });
        if let Some(started_at) = started_at {
            self.rust_profile
                .resolve_imported_symbol
                .record(started_at.elapsed());
        }
        resolved
    }

    fn resolve_full_import_path<'a>(
        info: &'a ModuleInfo,
        name: &'a str,
    ) -> Result<Option<(&'a str, &'a str)>, AmbiguousImportPath> {
        // With no matching qualifier, two imported module prefixes are ambiguous
        // even if just one of the resulting symbols is defined so far.
        let mut matches = info.imports.iter().filter_map(|import| {
            let module = import.module_id.as_str();
            let (prefix, rest) = name.split_at_checked(module.len())?;
            let item = rest.strip_prefix('.')?;
            (prefix.eq_ignore_ascii_case(module) && !item.is_empty()).then_some((module, item))
        });
        let first = matches.next();
        if matches.next().is_some() {
            return Err(AmbiguousImportPath);
        }
        Ok(first)
    }

    #[must_use]
    pub fn validate_imports(
        &self,
        known_compile_time_symbols: &HashMap<String, HashMap<String, SymbolVisibility>>,
    ) -> Vec<ImportIssue> {
        let profile_enabled = rust_symbol_profile_enabled();
        let started_at = profile_enabled.then(Instant::now);
        let mut issues = Vec::new();

        for info in &self.module_info {
            for import in &info.imports {
                if !self.has_module(&import.module_id) {
                    issues.push(ImportIssue {
                        line: import.span.line,
                        column: Some(import.span.col_start),
                        kind: ImportIssueKind::Directive,
                        message: "Missing module".to_string(),
                        param: Some(import.module_id.clone()),
                    });
                    continue;
                }
                let dep_info = self.module_info(&import.module_id);
                let mut checked_maps = HashSet::new();
                for map in &import.section_maps {
                    let map_key = normalized_ascii_upper_lookup_key(&map.logical).into_owned();
                    if !checked_maps.insert(map_key) {
                        issues.push(ImportIssue {
                            line: map.span.line,
                            column: Some(map.span.col_start),
                            kind: ImportIssueKind::Directive,
                            message: "Duplicate import section map entry".to_string(),
                            param: Some(map.logical.clone()),
                        });
                        continue;
                    }
                    let Some(dep_info) = dep_info else {
                        continue;
                    };
                    if !dep_info
                        .logical_sections
                        .iter()
                        .any(|section| section.name.eq_ignore_ascii_case(&map.logical))
                    {
                        issues.push(ImportIssue {
                            line: map.span.line,
                            column: Some(map.span.col_start),
                            kind: ImportIssueKind::Directive,
                            message: format!(
                                "Unknown logical section '{}' in module '{}'",
                                map.logical, import.module_id
                            ),
                            param: Some(map.logical.clone()),
                        });
                    }
                }
                let mut checked_import_items = HashSet::new();
                for item in import.items.iter().chain(import.selected_roots.iter()) {
                    if item.explicit_local_name().is_none() {
                        continue;
                    }
                    if !checked_import_items
                        .insert(normalized_ascii_upper_lookup_key(&item.name).into_owned())
                    {
                        continue;
                    }
                    let full_name = format!("{}.{}", import.module_id, item.name);
                    match self.entry(&full_name) {
                        Some(entry) => {
                            if entry.visibility == SymbolVisibility::Private {
                                issues.push(ImportIssue {
                                    line: item.span.line,
                                    column: Some(item.span.col_start),
                                    kind: ImportIssueKind::Symbol,
                                    message: "Symbol is private".to_string(),
                                    param: Some(item.name.clone()),
                                });
                            }
                        }
                        None => {
                            let dep_canonical = import.module_id.to_ascii_lowercase();
                            if let Some(symbols) = known_compile_time_symbols.get(&dep_canonical) {
                                if let Some(visibility) = symbols
                                    .get(normalized_ascii_upper_lookup_key(&item.name).as_ref())
                                {
                                    if *visibility == SymbolVisibility::Private {
                                        issues.push(ImportIssue {
                                            line: item.span.line,
                                            column: Some(item.span.col_start),
                                            kind: ImportIssueKind::Symbol,
                                            message: "Symbol is private".to_string(),
                                            param: Some(item.name.clone()),
                                        });
                                    }
                                    continue;
                                }
                            }
                            issues.push(ImportIssue {
                                line: item.span.line,
                                column: Some(item.span.col_start),
                                kind: ImportIssueKind::Directive,
                                message: "Missing imported symbol".to_string(),
                                param: Some(item.name.clone()),
                            });
                        }
                    }
                }
            }
        }

        let mut visiting = Vec::new();
        let mut visited = HashSet::new();
        for module in &self.module_info {
            self.detect_import_cycles(
                module.name.as_str(),
                &mut visiting,
                &mut visited,
                &mut issues,
            );
        }

        if let Some(started_at) = started_at {
            self.rust_profile
                .validate_imports
                .record(started_at.elapsed());
        }
        issues
    }

    fn detect_import_cycles(
        &self,
        module: &str,
        visiting: &mut Vec<String>,
        visited: &mut HashSet<String>,
        issues: &mut Vec<ImportIssue>,
    ) {
        let module_upper = normalized_ascii_upper_lookup_key(module);
        if visited.contains(module_upper.as_ref()) {
            return;
        }
        if let Some(pos) = visiting
            .iter()
            .position(|name| name.eq_ignore_ascii_case(module))
        {
            let cycle = &visiting[pos..];
            for window in cycle.windows(2) {
                let from = &window[0];
                let to = &window[1];
                self.push_cycle_issue(from, to, issues);
            }
            if let (Some(first), Some(last)) = (cycle.first(), cycle.last()) {
                self.push_cycle_issue(last, first, issues);
            }
            return;
        }

        visiting.push(module.to_string());
        if let Some(info) = self.module_info(module) {
            for import in &info.imports {
                self.detect_import_cycles(&import.module_id, visiting, visited, issues);
            }
        }
        visiting.pop();
        visited.insert(module_upper.into_owned());
    }

    fn push_cycle_issue(&self, from: &str, to: &str, issues: &mut Vec<ImportIssue>) {
        if let Some(info) = self.module_info(from) {
            for import in &info.imports {
                if import.module_id.eq_ignore_ascii_case(to) {
                    issues.push(ImportIssue {
                        line: import.span.line,
                        column: Some(import.span.col_start),
                        kind: ImportIssueKind::Directive,
                        message: "Import cycle detected".to_string(),
                        param: Some(import.module_id.clone()),
                    });
                }
            }
        }
    }

    pub fn add(
        &mut self,
        name: &str,
        val: u32,
        rw: bool,
        visibility: SymbolVisibility,
        module_id: Option<&str>,
    ) -> SymbolTableResult {
        if self.entries.len() >= MAX_ENTRIES {
            return SymbolTableResult::TableFull;
        }

        let key = normalized_ascii_upper_lookup_key(name);
        if let Some(&idx) = self.index.get(key.as_ref()) {
            let entry = &mut self.entries[idx];
            if entry.rw {
                entry.val = val;
                return SymbolTableResult::Ok;
            }
            return SymbolTableResult::Duplicate;
        }
        let key = key.into_owned();

        let idx = self.entries.len();
        self.entries.push(SymbolTableEntry {
            name: name.to_string(),
            val,
            rw,
            updated: false,
            visibility,
            module_id: module_id.map(str::to_string),
        });
        self.index.insert(key, idx);
        SymbolTableResult::Ok
    }

    pub fn update(&mut self, name: &str, val: u32) -> SymbolTableResult {
        if let Some(entry) = self.entry_mut(name) {
            if entry.rw || !entry.updated {
                entry.val = val;
                entry.updated = true;
                return SymbolTableResult::Ok;
            }
            return SymbolTableResult::Duplicate;
        }
        SymbolTableResult::NotFound
    }

    #[must_use]
    pub fn lookup(&self, name: &str) -> Option<u32> {
        self.entry(name).map(|e| e.val)
    }

    #[must_use]
    pub fn entry(&self, name: &str) -> Option<&SymbolTableEntry> {
        self.entry_for_key(SymbolKey::Full(name))
    }

    // Cache only an exact spelling's position or absence. An insertion can
    // resolve a miss. Removal discards every position before indices are reused.
    // Always read the value, visibility and defining module from the live entry.
    fn symbol_position(&self, key: SymbolKey<'_>) -> Option<usize> {
        if self.index.is_empty() {
            return None;
        }
        let length = key.byte_len();
        if length > MAX_RECENT_BYTES {
            return key.lookup(&self.index).copied();
        }
        let mut recent = self
            .recent
            .get_or_init(|| RefCell::new(Box::new([RecentSymbol::EMPTY; RECENT_SYMBOLS])))
            .borrow_mut();
        let cached = &mut recent[key.recent_slot(length)];
        let bytes = &mut cached.spelling[..length];
        if cached.entry_count != self.entries.len()
            || cached.length != length
            || !key.matches(bytes)
        {
            key.copy_to(bytes);
            cached.position = key.lookup(&self.index).copied();
            cached.entry_count = self.entries.len();
            cached.length = length;
        }
        cached.position
    }

    #[must_use]
    pub fn entry_for_key(&self, key: SymbolKey<'_>) -> Option<&SymbolTableEntry> {
        let idx = self.symbol_position(key)?;
        Some(&self.entries[idx])
    }

    pub fn entry_mut(&mut self, name: &str) -> Option<&mut SymbolTableEntry> {
        let idx = self.symbol_position(SymbolKey::Full(name))?;
        Some(&mut self.entries[idx])
    }

    #[must_use]
    pub fn into_entries(self) -> Vec<SymbolTableEntry> {
        self.entries
    }

    #[must_use]
    pub fn entries(&self) -> &[SymbolTableEntry] {
        &self.entries
    }

    /// Retain available symbols while preserving module/import metadata and
    /// entry order. Rebuild lookup indices only when availability changes.
    pub fn retain_entries(&mut self, retain: impl FnMut(&SymbolTableEntry) -> bool) {
        let previous_len = self.entries.len();
        self.entries.retain(retain);
        if self.entries.len() != previous_len {
            self.recent.take();
            self.index.clear();
            for (index, entry) in self.entries.iter().enumerate() {
                self.index.insert(entry.name.to_ascii_uppercase(), index);
            }
        }
    }

    pub fn dump<W: Write>(&self, mut out: W) -> io::Result<()> {
        for entry in &self.entries {
            writeln!(out, "{:<16}: {:04x} ({})", entry.name, entry.val, entry.val)?;
        }
        Ok(())
    }

    #[must_use]
    pub fn reachable_units_compute_count(&self) -> usize {
        self.reachable_units_compute_count.get()
    }

    #[must_use]
    pub fn reachable_units_compute_time(&self) -> Duration {
        self.reachable_units_compute_time.get()
    }

    #[must_use]
    pub fn rust_profile_snapshot(&self) -> SymbolTableRustProfileSnapshot {
        SymbolTableRustProfileSnapshot {
            record_symbol_reference: self.rust_profile.record_symbol_reference.snapshot(),
            reachable_units_from_root_references: self
                .rust_profile
                .reachable_units_from_root_references
                .snapshot(),
            module_symbol_for_full_name: self.rust_profile.module_symbol_for_full_name.snapshot(),
            resolve_import_alias: self.rust_profile.resolve_import_alias.snapshot(),
            resolve_selective_import: self.rust_profile.resolve_selective_import.snapshot(),
            resolve_imported_symbol: self.rust_profile.resolve_imported_symbol.snapshot(),
            validate_imports: self.rust_profile.validate_imports.snapshot(),
        }
    }
}

#[cfg(test)]
mod tests {
    use std::collections::HashMap;

    use super::{
        ImportItem, ImportResult, ImportedSymbolResolution, ModuleImport, SourceSpan, SymbolTable,
        SymbolTableResult, SymbolVisibility,
    };

    #[test]
    fn symbol_and_module_queries_fold_only_ascii_and_keep_the_original_spelling() {
        let mut table = SymbolTable::new();
        for len in [0, 1, 59, 60, 61, 127, 512] {
            let name = format!("é.{}a", "x".repeat(len));
            let query = name.to_ascii_uppercase();
            assert_eq!(table.register_module(&name), SymbolTableResult::Ok);
            assert_eq!(table.module(&query).unwrap().name, name);
            assert!(table.module(&name.to_uppercase()).is_none());
            assert_eq!(
                table.add(&name, 7, true, SymbolVisibility::Private, Some(&name)),
                SymbolTableResult::Ok
            );
            let entry = table.entry_mut(&query).unwrap();
            assert_eq!(entry.name, name);
            entry.val = 8;
            assert_eq!(table.lookup(&name), Some(8));
            let (scope, leaf) = query.split_once('.').unwrap();
            let key = super::SymbolKey::Scoped(scope, leaf);
            assert_eq!(key.spelling(), query);
            assert_eq!(table.entry_for_key(key).unwrap().name, name);
            assert!(table
                .entry_for_key(super::SymbolKey::Scoped("É", leaf))
                .is_none());
            assert_eq!(table.lookup(&name.to_uppercase()), None);
        }
    }

    #[test]
    fn module_lookup_tracks_the_requested_name_across_misses_and_appends() {
        let mut table = SymbolTable::new();
        assert!(table.module("Core").is_none());
        for name in ["Core", "Core.IO", "é.IO"] {
            assert_eq!(table.register_module(name), SymbolTableResult::Ok);
        }
        for (query, expected) in [
            ("CORE.IO", "Core.IO"),
            ("Core", "Core"),
            ("é.io", "é.IO"),
            ("CORE", "Core"),
        ] {
            assert_eq!(table.module(query).unwrap().name, expected);
            assert!(table.module("É.io").is_none());
            assert_eq!(table.module(query).unwrap().name, expected);
        }
        assert_eq!(table.register_module("É.io"), SymbolTableResult::Ok);
        assert_eq!(table.module("É.IO").unwrap().name, "É.io");
        assert_eq!(table.module("é.IO").unwrap().name, "é.IO");
    }

    #[test]
    fn repeated_symbol_queries_follow_insertions_updates_and_reindexing() {
        use super::SymbolKey::{Full, Scoped};
        let mut table = SymbolTable::new();
        let public = SymbolVisibility::Public;
        let key = Scoped("scope", "x");
        assert_eq!(
            table.add("first", 1, false, public, None),
            SymbolTableResult::Ok
        );
        for _ in 0..2 {
            assert!(table.entry_for_key(key).is_none());
        }
        assert_eq!(
            table.add("Scope.X", 2, true, public, None),
            SymbolTableResult::Ok
        );
        for query in [key, Full("scope.x"), Scoped("SCOPE", "X")] {
            assert_eq!(table.entry_for_key(query).unwrap().val, 2);
        }
        assert_eq!(table.update("Scope.X", 3), SymbolTableResult::Ok);
        table.entry_mut("scope.x").unwrap().visibility = SymbolVisibility::Private;
        let current = table.entry_for_key(key).unwrap();
        assert_eq!(current.val, 3);
        assert_eq!(current.visibility, SymbolVisibility::Private);

        // Restore the old length after moving the symbol into the first slot.
        table.retain_entries(|entry| entry.name != "first");
        assert_eq!(
            table.add("other.x", 4, false, public, None),
            SymbolTableResult::Ok
        );
        assert_eq!(table.entry_for_key(key).unwrap().val, 3);
        assert_eq!(table.entry_for_key(Scoped("other", "x")).unwrap().val, 4);
        assert_eq!(table.entry_for_key(key).unwrap().val, 3);
        table.retain_entries(|entry| entry.name != "Scope.X");
        assert_eq!(
            table.add("third.x", 5, false, public, None),
            SymbolTableResult::Ok
        );
        assert!(table.entry_for_key(key).is_none());
    }

    #[test]
    fn symbol_probe_preserves_dots_empty_parts_and_non_ascii_bytes() {
        use super::SymbolKey::{Full, Scoped};
        let mut table = SymbolTable::new();
        for name in ["", ".", ".foo", "a.", "a.b.c", "λ.μ", "a..b"] {
            let value = table.entries().len() as u32;
            assert_eq!(
                table.add(name, value, false, SymbolVisibility::Public, None),
                SymbolTableResult::Ok
            );
        }
        for _ in 0..2 {
            for (query, expected) in [
                (Full(""), ""),
                (Scoped("", ""), "."),
                (Scoped("", "foo"), ".foo"),
                (Scoped("a", ""), "a."),
                (Scoped("a", "b.c"), "a.b.c"),
                (Scoped("a.b", "c"), "a.b.c"),
                (Scoped("λ", "μ"), "λ.μ"),
                (Scoped("a.", "b"), "a..b"),
            ] {
                assert_eq!(table.entry_for_key(query).unwrap().name, expected);
            }
            assert!(table.entry_for_key(Scoped("Λ", "μ")).is_none());
        }
    }

    #[test]
    fn scoped_lookup_preserves_utf8_at_the_spelling_limit() {
        use super::SymbolKey;
        let mut table = SymbolTable::new();
        // Both keys end in the same byte and collide when their lengths agree.
        for len in [127, 128, 129] {
            let scope = "a".repeat(len - ".λ".len());
            let other = "b".repeat(scope.len());
            let name = format!("{scope}.λ");
            assert_eq!(name.len(), len);
            assert_eq!(
                table.add(&name, len as u32, false, SymbolVisibility::Public, None),
                SymbolTableResult::Ok
            );
            for _ in 0..2 {
                assert_eq!(table.lookup(&name), Some(len as u32));
                assert!(table
                    .entry_for_key(SymbolKey::Scoped(&other, "λ"))
                    .is_none());
                assert_eq!(
                    table
                        .entry_for_key(SymbolKey::Scoped(&scope, "λ"))
                        .unwrap()
                        .val,
                    len as u32
                );
            }
        }
    }

    #[test]
    fn add_and_lookup_are_case_insensitive() {
        let mut table = SymbolTable::new();
        assert_eq!(
            table.add("Foo", 0x10, false, SymbolVisibility::Private, None),
            SymbolTableResult::Ok
        );
        assert_eq!(table.lookup("foo"), Some(0x10));
        assert_eq!(table.lookup("FOO"), Some(0x10));
    }

    #[test]
    fn retain_entries_rebuilds_lookup_and_preserves_module_metadata() {
        let mut table = SymbolTable::new();
        assert_eq!(table.register_module("main"), SymbolTableResult::Ok);
        for (name, value) in [("main.First", 1), ("main.Stale", 2), ("main.Last", 3)] {
            assert_eq!(
                table.add(name, value, false, SymbolVisibility::Public, Some("main")),
                SymbolTableResult::Ok
            );
        }
        table.retain_entries(|entry| !entry.name.ends_with("Stale"));
        assert_eq!(table.lookup("MAIN.FIRST"), Some(1));
        assert_eq!(table.lookup("main.stale"), None);
        assert_eq!(table.lookup("main.last"), Some(3));
        assert_eq!(table.entries()[1].name, "main.Last");
        assert!(table.has_module("MAIN"));
        assert_eq!(
            table.add(
                "main.Stale",
                4,
                false,
                SymbolVisibility::Public,
                Some("main")
            ),
            SymbolTableResult::Ok
        );
        assert_eq!(table.lookup("MAIN.STALE"), Some(4));
    }

    #[test]
    fn add_import_detects_alias_collision() {
        let mut table = SymbolTable::new();
        assert_eq!(table.register_module("alpha"), SymbolTableResult::Ok);
        let span = SourceSpan {
            line: 1,
            col_start: 1,
            col_end: 1,
        };
        let import = ModuleImport {
            module_id: "beta".to_string(),
            alias: Some("M".to_string()),
            qualifier: Some("M".to_string()),
            items: Vec::new(),
            selected_roots: Vec::new(),
            params: Vec::new(),
            section_maps: Vec::new(),
            span,
        };
        assert_eq!(table.add_import("alpha", import), ImportResult::Ok);

        let import = ModuleImport {
            module_id: "gamma".to_string(),
            alias: Some("m".to_string()),
            qualifier: Some("m".to_string()),
            items: Vec::new(),
            selected_roots: Vec::new(),
            params: Vec::new(),
            section_maps: Vec::new(),
            span,
        };
        assert_eq!(
            table.add_import("alpha", import),
            ImportResult::AliasCollision
        );
    }

    #[test]
    fn add_import_detects_implicit_qualifier_collision() {
        let mut table = SymbolTable::new();
        assert_eq!(table.register_module("alpha"), SymbolTableResult::Ok);
        let span = SourceSpan {
            line: 1,
            col_start: 1,
            col_end: 1,
        };
        let import = ModuleImport {
            module_id: "opasm.amigaos.engine".to_string(),
            alias: None,
            qualifier: Some("engine".to_string()),
            items: Vec::new(),
            selected_roots: Vec::new(),
            params: Vec::new(),
            section_maps: Vec::new(),
            span,
        };
        assert_eq!(table.add_import("alpha", import), ImportResult::Ok);

        let import = ModuleImport {
            module_id: "example.engine".to_string(),
            alias: None,
            qualifier: Some("ENGINE".to_string()),
            items: Vec::new(),
            selected_roots: Vec::new(),
            params: Vec::new(),
            section_maps: Vec::new(),
            span,
        };
        assert_eq!(
            table.add_import("alpha", import),
            ImportResult::AliasCollision
        );
    }

    #[test]
    fn add_import_detects_explicit_implicit_qualifier_collision() {
        let mut table = SymbolTable::new();
        assert_eq!(table.register_module("alpha"), SymbolTableResult::Ok);
        let span = SourceSpan {
            line: 1,
            col_start: 1,
            col_end: 1,
        };
        let import = ModuleImport {
            module_id: "opasm.amigaos.engine".to_string(),
            alias: None,
            qualifier: Some("engine".to_string()),
            items: Vec::new(),
            selected_roots: Vec::new(),
            params: Vec::new(),
            section_maps: Vec::new(),
            span,
        };
        assert_eq!(table.add_import("alpha", import), ImportResult::Ok);

        let import = ModuleImport {
            module_id: "example.runtime".to_string(),
            alias: Some("Engine".to_string()),
            qualifier: Some("Engine".to_string()),
            items: Vec::new(),
            selected_roots: Vec::new(),
            params: Vec::new(),
            section_maps: Vec::new(),
            span,
        };
        assert_eq!(
            table.add_import("alpha", import),
            ImportResult::AliasCollision
        );
    }

    #[test]
    fn direct_selective_import_does_not_claim_implicit_qualifier() {
        let mut table = SymbolTable::new();
        assert_eq!(table.register_module("alpha"), SymbolTableResult::Ok);
        let span = SourceSpan {
            line: 1,
            col_start: 1,
            col_end: 1,
        };
        let import = ModuleImport {
            module_id: "opasm.amigaos.engine".to_string(),
            alias: None,
            qualifier: None,
            items: vec![ImportItem {
                name: "sessionPass".to_string(),
                alias: None,
                span,
            }],
            selected_roots: vec![ImportItem {
                name: "sessionPass".to_string(),
                alias: None,
                span,
            }],
            params: Vec::new(),
            section_maps: Vec::new(),
            span,
        };
        assert_eq!(table.add_import("alpha", import), ImportResult::Ok);

        let import = ModuleImport {
            module_id: "example.engine".to_string(),
            alias: None,
            qualifier: Some("engine".to_string()),
            items: Vec::new(),
            selected_roots: Vec::new(),
            params: Vec::new(),
            section_maps: Vec::new(),
            span,
        };
        assert_eq!(table.add_import("alpha", import), ImportResult::Ok);
    }

    #[test]
    fn validate_imports_deduplicates_direct_items_that_are_selected_roots() {
        let mut table = SymbolTable::new();
        assert_eq!(table.register_module("alpha"), SymbolTableResult::Ok);
        assert_eq!(
            table.register_module("opasm.amigaos.engine"),
            SymbolTableResult::Ok
        );
        let span = SourceSpan {
            line: 1,
            col_start: 1,
            col_end: 1,
        };
        let item = ImportItem {
            name: "sessionPass".to_string(),
            alias: None,
            span,
        };
        let import = ModuleImport {
            module_id: "opasm.amigaos.engine".to_string(),
            alias: None,
            qualifier: None,
            items: vec![item.clone()],
            selected_roots: vec![item],
            params: Vec::new(),
            section_maps: Vec::new(),
            span,
        };
        assert_eq!(table.add_import("alpha", import), ImportResult::Ok);

        let issues = table.validate_imports(&HashMap::new());

        assert_eq!(issues.len(), 1);
        assert_eq!(issues[0].message, "Missing imported symbol");
        assert_eq!(issues[0].param.as_deref(), Some("sessionPass"));
    }

    #[test]
    fn selected_import_without_reference_is_not_a_reachability_root() {
        let mut table = SymbolTable::new();
        assert_eq!(table.register_module("alpha"), SymbolTableResult::Ok);
        let span = SourceSpan {
            line: 1,
            col_start: 1,
            col_end: 1,
        };
        let import = ModuleImport {
            module_id: "dep".to_string(),
            alias: Some("d".to_string()),
            qualifier: Some("d".to_string()),
            items: Vec::new(),
            selected_roots: vec![ImportItem {
                name: "entry".to_string(),
                alias: None,
                span,
            }],
            params: Vec::new(),
            section_maps: Vec::new(),
            span,
        };
        assert_eq!(table.add_import("alpha", import), ImportResult::Ok);

        let reachable = table.reachable_units_from_root_references();

        assert!(reachable.is_empty());
    }

    #[test]
    fn reachable_units_include_recorded_dependencies_and_cycles_once() {
        let mut table = SymbolTable::new();
        assert_eq!(table.register_module("alpha"), SymbolTableResult::Ok);
        assert_eq!(table.register_module("dep"), SymbolTableResult::Ok);
        assert_eq!(table.register_module("util"), SymbolTableResult::Ok);
        let span = SourceSpan {
            line: 1,
            col_start: 1,
            col_end: 1,
        };
        assert_eq!(
            table.add_import(
                "alpha",
                ModuleImport {
                    module_id: "dep".to_string(),
                    alias: Some("d".to_string()),
                    qualifier: Some("d".to_string()),
                    items: Vec::new(),
                    selected_roots: vec![ImportItem {
                        name: "entry".to_string(),
                        alias: None,
                        span,
                    }],
                    params: Vec::new(),
                    section_maps: Vec::new(),
                    span,
                },
            ),
            ImportResult::Ok
        );
        table.record_symbol_reference("dep.entry", "util.helper");
        table.record_symbol_reference("util.helper", "dep.entry");
        table.record_symbol_reference("alpha.start", "dep.entry");

        let reachable = table.reachable_units_from_root_references();
        let names: Vec<_> = reachable
            .iter()
            .map(|unit| unit.full_name.as_str())
            .collect();

        assert_eq!(names, vec!["dep.entry", "util.helper"]);
    }

    #[test]
    fn reachable_units_start_from_root_module_references() {
        let mut table = SymbolTable::new();
        assert_eq!(table.register_module("main"), SymbolTableResult::Ok);
        assert_eq!(table.register_module("dep"), SymbolTableResult::Ok);
        let span = SourceSpan {
            line: 1,
            col_start: 1,
            col_end: 1,
        };
        assert_eq!(
            table.add_import(
                "main",
                ModuleImport {
                    module_id: "dep".to_string(),
                    alias: Some("d".to_string()),
                    qualifier: Some("d".to_string()),
                    items: Vec::new(),
                    selected_roots: Vec::new(),
                    params: Vec::new(),
                    section_maps: Vec::new(),
                    span,
                },
            ),
            ImportResult::Ok
        );
        table.record_symbol_reference("main.entry", "dep.entry");

        let reachable = table.reachable_units_from_root_references();

        assert_eq!(reachable.len(), 1);
        assert_eq!(reachable[0].full_name, "dep.entry");
    }

    #[test]
    fn reachable_units_preserve_root_order_casing_and_longest_module_prefix() {
        let mut table = SymbolTable::new();
        for module in ["one", "two", "lib", "lib.part", "other"] {
            assert_eq!(table.register_module(module), SymbolTableResult::Ok);
        }
        let span = SourceSpan {
            line: 1,
            col_start: 1,
            col_end: 1,
        };
        for module in ["lib.part", "other"] {
            assert_eq!(
                table.add_import(
                    "two",
                    ModuleImport {
                        module_id: module.to_owned(),
                        alias: None,
                        qualifier: None,
                        items: Vec::new(),
                        selected_roots: Vec::new(),
                        params: Vec::new(),
                        section_maps: Vec::new(),
                        span,
                    }
                ),
                ImportResult::Ok
            );
        }
        // Root ordering is stable and the last of two equal keys is popped first.
        table.record_unowned_reference("one", "text", "lib.part.Start");
        table.record_unowned_reference("two", "text", "lib.part.sTART");
        table.record_symbol_reference("lib.part.sTART", "lib.part.child");
        table.record_symbol_reference("lib.part.child", "lib.part.sTART");
        table.record_symbol_reference("lib.part.child", "other.é");
        table.record_symbol_reference("lib.part.child", "other.É");
        table.record_output_root_reference("one", "library.unknown");
        let units = table.reachable_units_from_root_references();
        let names = units
            .iter()
            .map(|u| {
                (
                    u.importing_module.as_str(),
                    u.module_id.as_str(),
                    u.symbol_name.as_str(),
                    u.full_name.as_str(),
                )
            })
            .collect::<Vec<_>>();
        assert_eq!(
            names,
            [
                ("two", "lib.part", "child", "lib.part.child"),
                ("two", "lib.part", "sTART", "lib.part.sTART"),
                ("lib.part", "other", "É", "other.É"),
                ("lib.part", "other", "é", "other.é"),
            ]
        );
    }

    #[test]
    fn reference_edges_keep_source_case_and_prefer_declared_ownership() {
        use std::collections::HashSet;
        let mut table = SymbolTable::new();
        for module in ["lib", "lib.child"] {
            assert_eq!(table.register_module(module), SymbolTableResult::Ok);
        }
        assert_eq!(
            table.add(
                "lib.child.start",
                1,
                false,
                SymbolVisibility::Public,
                Some("lib")
            ),
            SymbolTableResult::Ok
        );
        table.record_symbol_reference("lib.child.start", "first");
        table.record_symbol_reference("lib.child.start", "second");
        table.record_symbol_reference("LIB.child.start", "third");
        table.record_symbol_reference("lib.child.start", "LIB.CHILD.START");
        table.record_symbol_reference("lib.child.future", "last");
        let parent = &table.module("lib").unwrap().symbol_references;
        assert_eq!(
            parent["lib.child.start"],
            HashSet::from(["first".into(), "second".into()])
        );
        assert_eq!(parent["LIB.child.start"], HashSet::from(["third".into()]));
        let nested = &table.module("lib.child").unwrap().symbol_references;
        assert_eq!(nested.len(), 1);
        assert!(nested["lib.child.future"].contains("last"));
    }

    #[test]
    fn reachable_units_exclude_unreferenced_public_exports() {
        let mut table = SymbolTable::new();
        assert_eq!(table.register_module("main"), SymbolTableResult::Ok);
        assert_eq!(table.register_module("dep"), SymbolTableResult::Ok);
        let span = SourceSpan {
            line: 1,
            col_start: 1,
            col_end: 1,
        };
        assert_eq!(
            table.add_import(
                "main",
                ModuleImport {
                    module_id: "dep".to_string(),
                    alias: Some("d".to_string()),
                    qualifier: Some("d".to_string()),
                    items: Vec::new(),
                    selected_roots: vec![ImportItem {
                        name: "entry".to_string(),
                        alias: None,
                        span,
                    }],
                    params: Vec::new(),
                    section_maps: Vec::new(),
                    span,
                },
            ),
            ImportResult::Ok
        );

        let reachable = table.reachable_units_from_root_references();
        let names: Vec<_> = reachable
            .iter()
            .map(|unit| unit.full_name.as_str())
            .collect();

        assert!(names.is_empty());
    }

    #[test]
    fn resolve_imported_symbol_handles_alias_implicit_full_path_and_selective() {
        let mut table = SymbolTable::new();
        assert_eq!(table.register_module("alpha"), SymbolTableResult::Ok);
        assert_eq!(
            table.register_module("opasm.amigaos.engine"),
            SymbolTableResult::Ok
        );
        assert_eq!(table.register_module("math"), SymbolTableResult::Ok);
        let span = SourceSpan {
            line: 1,
            col_start: 1,
            col_end: 1,
        };
        assert_eq!(
            table.add(
                "opasm.amigaos.engine.sessionPass",
                1,
                false,
                SymbolVisibility::Public,
                Some("opasm.amigaos.engine")
            ),
            SymbolTableResult::Ok
        );
        assert_eq!(
            table.add("math.sum", 2, false, SymbolVisibility::Public, Some("math")),
            SymbolTableResult::Ok
        );
        assert_eq!(
            table.add_import(
                "alpha",
                ModuleImport {
                    module_id: "opasm.amigaos.engine".to_string(),
                    alias: None,
                    qualifier: Some("engine".to_string()),
                    items: Vec::new(),
                    selected_roots: Vec::new(),
                    params: Vec::new(),
                    section_maps: Vec::new(),
                    span,
                }
            ),
            ImportResult::Ok
        );
        assert_eq!(
            table.add_import(
                "alpha",
                ModuleImport {
                    module_id: "math".to_string(),
                    alias: Some("m".to_string()),
                    qualifier: Some("m".to_string()),
                    items: vec![ImportItem {
                        name: "sum".to_string(),
                        alias: Some("total".to_string()),
                        span,
                    }],
                    selected_roots: vec![ImportItem {
                        name: "sum".to_string(),
                        alias: Some("total".to_string()),
                        span,
                    }],
                    params: Vec::new(),
                    section_maps: Vec::new(),
                    span,
                }
            ),
            ImportResult::Ok
        );

        assert_eq!(
            table.resolve_import_alias("ALPHA", "Engine"),
            Some("opasm.amigaos.engine")
        );
        assert_eq!(table.resolve_import_alias("alpha", "M"), Some("math"));
        assert_eq!(
            table.resolve_selective_import("alpha", "ToTaL"),
            Some(("math", "sum"))
        );
        assert_eq!(
            table.resolve_imported_symbol("alpha", "engine.sessionPass"),
            ImportedSymbolResolution::Resolved {
                module_id: "opasm.amigaos.engine".to_string(),
                symbol_name: "sessionPass".to_string(),
                full_name: "opasm.amigaos.engine.sessionPass".to_string(),
            }
        );
        assert_eq!(
            table.resolve_imported_symbol("alpha", "opasm.amigaos.engine.sessionPass"),
            ImportedSymbolResolution::Resolved {
                module_id: "opasm.amigaos.engine".to_string(),
                symbol_name: "sessionPass".to_string(),
                full_name: "opasm.amigaos.engine.sessionPass".to_string(),
            }
        );
        assert!(matches!(
            table.imported_name("alpha", "M.SUM"),
            Ok(Some(std::borrow::Cow::Borrowed("math.sum")))
        ));
        assert_eq!(table.imported_name("alpha", "unknown"), Ok(None));
        for (reference, spelling, qualified) in [
            ("M.SuM", "SuM", "math.sum"),
            ("M.Missing", "Missing", "math.Missing"),
            ("total", "sum", "math.sum"),
        ] {
            assert_eq!(
                table.imported_name("alpha", reference).unwrap().as_deref(),
                Some(qualified)
            );
            assert_eq!(
                table.resolve_imported_symbol("ALPHA", reference),
                ImportedSymbolResolution::Resolved {
                    module_id: "math".into(),
                    symbol_name: spelling.into(),
                    full_name: qualified.into(),
                }
            );
        }
        assert_eq!(
            table.resolve_imported_symbol("alpha", "m.sum"),
            ImportedSymbolResolution::Resolved {
                module_id: "math".to_string(),
                symbol_name: "sum".to_string(),
                full_name: "math.sum".to_string(),
            }
        );
        assert_eq!(
            table.resolve_imported_symbol("alpha", "total"),
            ImportedSymbolResolution::Resolved {
                module_id: "math".to_string(),
                symbol_name: "sum".to_string(),
                full_name: "math.sum".to_string(),
            }
        );
    }

    #[test]
    fn resolve_imported_symbol_reports_ambiguous_full_module_path() {
        let mut table = SymbolTable::new();
        assert_eq!(table.register_module("alpha"), SymbolTableResult::Ok);
        assert_eq!(table.register_module("pkg.core"), SymbolTableResult::Ok);
        assert_eq!(
            table.register_module("pkg.core.util"),
            SymbolTableResult::Ok
        );
        let span = SourceSpan {
            line: 1,
            col_start: 1,
            col_end: 1,
        };
        assert_eq!(
            table.add_import(
                "alpha",
                ModuleImport {
                    module_id: "pkg.core".to_string(),
                    alias: Some("core".to_string()),
                    qualifier: Some("core".to_string()),
                    items: Vec::new(),
                    selected_roots: Vec::new(),
                    params: Vec::new(),
                    section_maps: Vec::new(),
                    span,
                }
            ),
            ImportResult::Ok
        );
        assert_eq!(
            table.add_import(
                "alpha",
                ModuleImport {
                    module_id: "pkg.core.util".to_string(),
                    alias: Some("util".to_string()),
                    qualifier: Some("util".to_string()),
                    items: Vec::new(),
                    selected_roots: Vec::new(),
                    params: Vec::new(),
                    section_maps: Vec::new(),
                    span,
                }
            ),
            ImportResult::Ok
        );

        assert_eq!(
            table.imported_name("alpha", "pkg.core.util.entry"),
            Err(super::AmbiguousImportPath)
        );
        assert_eq!(
            table.resolve_imported_symbol("alpha", "pkg.core.util.entry"),
            ImportedSymbolResolution::Ambiguous
        );
        assert_eq!(
            table.resolve_imported_symbol("alpha", "pkg.missing.entry"),
            ImportedSymbolResolution::Unresolved
        );
        // The byte length of "pkg.core" falls inside the final character.
        assert_eq!(
            table.resolve_imported_symbol("alpha", "pkg.coré.entry"),
            ImportedSymbolResolution::Unresolved
        );
        assert_eq!(
            table.resolve_imported_symbol("alpha", "pkg.core."),
            ImportedSymbolResolution::Unresolved
        );
    }

    #[test]
    fn module_imports_lookup_is_case_insensitive() {
        let mut table = SymbolTable::new();
        assert_eq!(table.register_module("Core.Utils"), SymbolTableResult::Ok);
        let span = SourceSpan {
            line: 1,
            col_start: 1,
            col_end: 1,
        };
        let import = ModuleImport {
            module_id: "math".to_string(),
            alias: Some("M".to_string()),
            qualifier: Some("M".to_string()),
            items: vec![ImportItem {
                name: "add".to_string(),
                alias: None,
                span,
            }],
            selected_roots: vec![ImportItem {
                name: "add".to_string(),
                alias: None,
                span,
            }],
            params: Vec::new(),
            section_maps: Vec::new(),
            span,
        };
        assert_eq!(table.add_import("core.utils", import), ImportResult::Ok);

        let imports = table
            .module_imports("CORE.UTILS")
            .expect("module imports should exist");
        assert_eq!(imports.len(), 1);
        assert_eq!(imports[0].module_id, "math");
        assert_eq!(imports[0].alias.as_deref(), Some("M"));
        assert_eq!(imports[0].qualifier.as_deref(), Some("M"));
    }
}
