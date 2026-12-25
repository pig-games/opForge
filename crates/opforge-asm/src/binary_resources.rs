// SPDX-License-Identifier: GPL-3.0-or-later
//! Session-owned immutable asset cache, reached only from active shared directives.
use std::{
    borrow::Cow,
    collections::HashMap,
    path::{Path, PathBuf},
    sync::Arc,
};
use types::source_map::{SourceMap, SourceOrigin};

#[derive(Debug, Clone)]
pub struct ArchiveBuildRequest {
    pub source: PathBuf,
    pub archive: PathBuf,
    pub candidates: Vec<PathBuf>,
    pub allowed_roots: Vec<PathBuf>,
}

enum AssetError {
    Missing {
        message: String,
        candidates: Vec<PathBuf>,
    },
    Invalid(String),
}

impl AssetError {
    fn message(self) -> String {
        match self {
            Self::Missing { message, .. } | Self::Invalid(message) => message,
        }
    }
}

// Equal text can belong to different template overloads or search roots.
#[derive(PartialEq, Eq, Hash)]
struct RuntimeSourceKey {
    line: u32,
    text: String,
    origins: Box<[SourceOrigin]>,
}

pub(crate) struct BinaryResources {
    source_map: SourceMap,
    // Source adapters can request declaration order during sizing. Only
    // such sessions need the declaration index during the emitting pass.
    pub(crate) needs_declaration_order: std::cell::Cell<bool>,
    original_line_count: usize,
    cache: HashMap<PathBuf, Arc<Vec<u8>>>,
    hunk_exports: HashMap<PathBuf, Arc<Vec<String>>>,
    resolved: HashMap<(u32, String), PathBuf>,
    pub(crate) pending_archive: Option<ArchiveBuildRequest>,
    sources: HashMap<RuntimeSourceKey, Arc<crate::active_sources::RuntimeSource>>,
}
impl BinaryResources {
    pub(crate) fn new(source_map: SourceMap) -> Self {
        let original_line_count = source_map.origins().len();
        Self {
            source_map,
            needs_declaration_order: std::cell::Cell::new(false),
            original_line_count,
            cache: HashMap::new(),
            hunk_exports: HashMap::new(),
            resolved: HashMap::new(),
            pending_archive: None,
            sources: HashMap::new(),
        }
    }
    pub(crate) fn dependencies(&self) -> Vec<PathBuf> {
        self.cache.keys().cloned().collect()
    }

    pub(crate) fn hunk_exports(
        &mut self,
        path: &Path,
        bytes: &[u8],
    ) -> Result<Arc<Vec<String>>, String> {
        if let Some(exports) = self.hunk_exports.get(path) {
            return Ok(exports.clone());
        }
        let exports = vm::vm_opasm::hunk_library_exports(bytes)
            .map_err(|err| format!("{}: {}", path.display(), err.message()))?;
        let exports = Arc::new(exports.into_iter().map(str::to_owned).collect::<Vec<_>>());
        self.hunk_exports
            .insert(path.to_path_buf(), exports.clone());
        Ok(exports)
    }
    pub(crate) fn acquired_source_map(&self) -> Option<SourceMap> {
        if self.source_map.origins().len() <= self.original_line_count {
            return None;
        }
        let mut map = self.source_map.clone();
        for origin in self.source_map.origins() {
            let Some(file) = &origin.file else {
                continue;
            };
            // Many lines can refer to the same include. Decode it once and
            // keep any physical snapshot already supplied by preparation.
            if map.source_files.contains_key(file) {
                continue;
            }
            if let Some(text) = self
                .cache
                .get(Path::new(file))
                .and_then(|bytes| std::str::from_utf8(bytes).ok())
            {
                Arc::make_mut(&mut map.source_files)
                    .insert(file.clone(), text.lines().map(str::to_owned).collect());
            }
        }
        Some(map)
    }
    pub(crate) fn is_acquired_line(&self, line: u32) -> bool {
        line as usize > self.original_line_count
    }

    pub(crate) fn acquired_graph_sites(&self) -> Option<&[types::source_map::AcquiredGraphSite]> {
        self.source_map
            .acquired_graph_sites
            .as_deref()
            .map(Vec::as_slice)
    }

    pub(crate) fn template_owner(&self, line: u32) -> Option<std::sync::Arc<str>> {
        self.origin(line)?.template_owner.clone()
    }

    pub(crate) fn origin(&self, line: u32) -> Option<&SourceOrigin> {
        self.source_map.origin_for_line(line)
    }

    /// Keep the one-based logical line number when a caller has supplied
    /// only part of a source map. Complete ranges borrow the original sites.
    pub(crate) fn origins(&self, first: u32, count: usize) -> Cow<'_, [SourceOrigin]> {
        if let Some(sites) = first
            .checked_sub(1)
            .and_then(|i| self.source_map.origins().get(i as usize..))
            .and_then(|tail| tail.get(..count))
        {
            return Cow::Borrowed(sites);
        }
        Cow::Owned(
            (0..count)
                .map(|offset| {
                    let line = first + offset as u32;
                    self.origin(line)
                        .cloned()
                        .unwrap_or_else(|| SourceOrigin::new(None, line))
                })
                .collect(),
        )
    }

    pub(crate) fn intern_source(
        &mut self,
        key: (u32, String),
        lines: Vec<String>,
        origins: Vec<SourceOrigin>,
    ) -> Arc<crate::active_sources::RuntimeSource> {
        let key = RuntimeSourceKey {
            line: key.0,
            text: key.1,
            origins: origins.into_boxed_slice(),
        };
        if let Some(source) = self.sources.get(&key) {
            return source.clone();
        }
        let first_line = self.source_map.append_origins(&key.origins);
        let source = Arc::new(crate::active_sources::RuntimeSource { lines, first_line });
        self.sources.insert(key, source.clone());
        source
    }

    pub(crate) fn include_reader(
        &self,
    ) -> Result<Arc<dyn types::binary_resource::BinaryResourceReader>, String> {
        self.source_map
            .binary_reader
            .clone()
            .ok_or_else(|| "INCLUDE source provider has no owned reader".into())
    }

    pub(crate) fn same_syntax(&self, other: &SourceMap) -> bool {
        self.source_map.default_syntax == other.default_syntax
            && self.source_map.origins()[..self.original_line_count]
                .iter()
                .map(|o| o.syntax)
                .eq(other.origins().iter().map(|o| o.syntax))
    }

    /// Profile that authorized this row, including reviewed template bodies.
    pub(crate) fn line_profile(&self, line: u32) -> types::source_map::SourceSyntax {
        self.origin(line)
            .map(|origin| origin.reviewed_statement.unwrap_or(origin.syntax))
            .unwrap_or_default()
    }

    pub(crate) fn line_syntax(&self, line: u32) -> types::source_map::SourceSyntax {
        self.origin(line)
            .map(|origin| origin.syntax)
            .unwrap_or_default()
    }

    pub(crate) fn source_max_depth(&self) -> usize {
        self.source_map.source_max_depth
    }

    pub(crate) fn source_config(&self) -> (usize, Vec<String>, types::source_map::SourceSyntax) {
        (
            self.source_map.source_max_depth,
            self.source_map.preprocess_defines.clone(),
            self.source_map.default_syntax,
        )
    }

    pub(crate) fn include_bytes(&mut self, path: &Path) -> Result<Arc<Vec<u8>>, String> {
        if let Some(bytes) = self.cache.get(path) {
            return Ok(bytes.clone());
        }
        let bytes = Arc::new(
            self.include_reader()?
                .read_bytes(path)
                .map_err(|err| format!("Error opening source file {}: {err}", path.display()))?,
        );
        self.cache.insert(path.to_path_buf(), bytes.clone());
        Ok(bytes)
    }
    pub(crate) fn load(&mut self, line: u32, filename: &str) -> Result<Arc<Vec<u8>>, String> {
        self.load_asset(line, filename, "INCBIN")
            .map(|(_, bytes)| bytes)
    }

    pub(crate) fn load_asset(
        &mut self,
        line: u32,
        filename: &str,
        directive: &str,
    ) -> Result<(PathBuf, Arc<Vec<u8>>), String> {
        self.lookup_asset(line, filename, directive)
            .map_err(AssetError::message)
    }

    pub(crate) fn load_library(
        &mut self,
        line: u32,
        filename: &str,
        producer: Option<&str>,
    ) -> Result<(PathBuf, Arc<Vec<u8>>), String> {
        match (self.lookup_asset(line, filename, "LINKLIB"), producer) {
            (Ok(asset), _) => Ok(asset),
            (
                Err(AssetError::Missing {
                    message,
                    candidates,
                }),
                Some(producer),
            ) => {
                if self.pending_archive.is_none() {
                    let (source, _) = self.load_asset(line, producer, "LINKLIB producer")?;
                    let allowed_roots = self
                        .source_map
                        .origin_for_line(line)
                        .and_then(|origin| origin.binary_context.as_ref())
                        .expect("validated library context")
                        .allowed_roots
                        .clone();
                    self.pending_archive = Some(ArchiveBuildRequest {
                        source,
                        archive: PathBuf::from(filename),
                        candidates,
                        allowed_roots,
                    });
                }
                Err(message)
            }
            (Err(error), _) => Err(error.message()),
        }
    }

    fn lookup_asset(
        &mut self,
        line: u32,
        filename: &str,
        directive: &str,
    ) -> Result<(PathBuf, Arc<Vec<u8>>), AssetError> {
        if filename.is_empty() || filename.contains('\0') {
            return Err(AssetError::Invalid(format!(
                "{directive} requires a nonempty filename without NUL"
            )));
        }
        let request = (line, filename.to_string());
        if let Some(path) = self.resolved.get(&request) {
            return Ok((path.clone(), self.cache[path].clone()));
        }
        let origin = self.source_map.origin_for_line(line);
        let context = origin
            .and_then(|origin| origin.binary_context.as_ref())
            .ok_or_else(|| {
                AssetError::Invalid(format!("{directive} source resource context unavailable"))
            })?;
        let reader = self.source_map.binary_reader.as_ref().ok_or_else(|| {
            AssetError::Invalid(format!(
                "{directive} source provider has no owned binary reader"
            ))
        })?;
        let path = Path::new(filename);
        let fallback = origin.is_some_and(|o| o.is_caller_relative() && o.search_binary_roots)
            && !reader.is_file(&context.base_dir.join(path));
        let candidates = if origin.is_some_and(|origin| origin.is_caller_relative()) && !fallback {
            vec![context.base_dir.join(path)]
        } else if path.is_absolute() {
            vec![path.to_path_buf()]
        } else {
            std::iter::once(context.base_dir.join(path))
                .chain(context.allowed_roots.iter().map(|root| root.join(path)))
                .collect()
        };
        let mut found = None;
        for candidate in &candidates {
            if !reader.is_file(candidate) {
                continue;
            }
            let Ok(canonical) = reader.canonicalize(candidate) else {
                continue;
            };
            if !context.allowed_roots.iter().any(|root| {
                let root = if root.as_os_str().is_empty() {
                    Path::new(".")
                } else {
                    root
                };
                reader
                    .canonicalize(root)
                    .is_ok_and(|root| canonical.starts_with(root))
            }) {
                continue;
            }
            if found.as_ref().is_some_and(|first| first != &canonical) {
                return Err(AssetError::Invalid(format!(
                    "Ambiguous {directive} search for {filename}: multiple files match"
                )));
            }
            found = Some(canonical);
            if !fallback {
                break;
            }
        }
        if let Some(canonical) = found {
            let bytes = match self.cache.get(&canonical) {
                Some(bytes) => bytes.clone(),
                None => {
                    let bytes = Arc::new(reader.read_bytes(&canonical).map_err(|error| {
                        AssetError::Invalid(format!(
                            "Error opening binary file {}: {error}",
                            canonical.display()
                        ))
                    })?);
                    self.cache.insert(canonical.clone(), bytes.clone());
                    bytes
                }
            };
            self.resolved.insert(request, canonical.clone());
            return Ok((canonical, bytes));
        }
        let message = format!(
            "{directive} file not found: {filename} (searched: {})",
            candidates
                .iter()
                .map(|path| path.display().to_string())
                .collect::<Vec<_>>()
                .join(", ")
        );
        Err(AssetError::Missing {
            message,
            candidates,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicUsize, Ordering};
    use types::binary_resource::{BinaryResourceContext, BinaryResourceReader};
    #[test]
    fn acquired_source_snapshots_keep_prepared_text_and_append_only_utf8_files() {
        let root = SourceOrigin::new(Some("main.asm".into()), 1);
        let mut map = SourceMap::new(vec![root.clone()]);
        Arc::make_mut(&mut map.source_files).insert("main.asm".into(), vec!["original".into()]);
        let mut resources = BinaryResources::new(map);
        assert!(resources.acquired_source_map().is_none());
        for (path, bytes) in [
            ("main.asm", b"changed".as_slice()),
            ("leaf.inc", b"one\r\ntwo\n"),
            ("raw.bin", &[0xff]),
        ] {
            resources
                .cache
                .insert(path.into(), Arc::new(bytes.to_vec()));
        }
        let extra = [
            root,
            SourceOrigin::new(Some("leaf.inc".into()), 1),
            SourceOrigin::new(Some("leaf.inc".into()), 2),
            SourceOrigin::new(Some("raw.bin".into()), 1),
            SourceOrigin::generated(None, 1),
        ];
        resources.source_map.append_origins(&extra);
        let snapshot = resources.acquired_source_map().unwrap();
        assert_eq!(snapshot.source_files["main.asm"], ["original"]);
        assert_eq!(snapshot.source_files["leaf.inc"], ["one", "two"]);
        assert_eq!(snapshot.source_files.len(), 2);
        assert_eq!(&snapshot.origins()[1..], extra);
        assert_eq!(resources.source_map.source_files.len(), 1);
    }

    #[test]
    fn expansion_borrows_complete_ranges_and_fills_missing_sites() {
        let a = SourceOrigin::new(Some("definitions.inc".into()), 92);
        let b = SourceOrigin::generated(Some("module.asm".into()), 11);
        let resources = BinaryResources::new(SourceMap::new(vec![a.clone(), b.clone()]));
        let sites = resources.origins(2, 1);
        assert!(matches!(sites, Cow::Borrowed(_)));
        assert_eq!(&*sites, std::slice::from_ref(&b));
        assert_eq!(&*resources.origins(2, 2), &[b, SourceOrigin::new(None, 3)]);
        assert_eq!(&*resources.origins(0, 2), &[SourceOrigin::new(None, 0), a]);
    }

    #[test]
    fn acquired_source_identity_retains_definition_origins() {
        let mut resources = BinaryResources::new(SourceMap::default());
        let key = (1, "expansion:.byte 7".into());
        let origin = SourceOrigin::new(Some("first.i".into()), 4);
        let first =
            resources.intern_source(key.clone(), vec![".byte 7".into()], vec![origin.clone()]);
        let replay = resources.intern_source(key.clone(), vec![".byte 7".into()], vec![origin]);
        assert!(Arc::ptr_eq(&first, &replay));
        let second = resources.intern_source(
            key,
            vec![".byte 7".into()],
            vec![SourceOrigin::new(Some("second.i".into()), 8)],
        );
        assert_ne!(first.first_line, second.first_line);
        assert_eq!(
            resources.origin(second.first_line).unwrap().file.as_deref(),
            Some("second.i")
        );
    }
    #[derive(Debug)]
    struct Reader {
        reads: Arc<AtomicUsize>,
        stats: Arc<AtomicUsize>,
    }
    impl BinaryResourceReader for Reader {
        fn read_bytes(&self, _: &Path) -> std::io::Result<Vec<u8>> {
            self.reads.fetch_add(1, Ordering::SeqCst);
            Ok(vec![0, 128, 255])
        }
        fn is_file(&self, path: &Path) -> bool {
            self.stats.fetch_add(1, Ordering::SeqCst);
            path == Path::new("/project/data.bin")
        }
        fn canonicalize(&self, path: &Path) -> std::io::Result<PathBuf> {
            self.stats.fetch_add(1, Ordering::SeqCst);
            Ok(path.to_path_buf())
        }
    }
    #[test]
    fn binary_resource_cache_reads_once_and_reports_only_loaded_assets() {
        let reads = Arc::new(AtomicUsize::new(0));
        let stats = Arc::new(AtomicUsize::new(0));
        let mut origin = SourceOrigin::new(Some("/project/main.asm".into()), 1);
        origin.binary_context = Some(BinaryResourceContext {
            base_dir: "/project".into(),
            allowed_roots: vec!["/project".into()],
        });
        let mut map = SourceMap::new(vec![origin.clone(), origin]);
        map.binary_reader = Some(Arc::new(Reader {
            reads: reads.clone(),
            stats: stats.clone(),
        }));
        let mut resources = BinaryResources::new(map);
        assert_eq!(reads.load(Ordering::SeqCst), 0);
        assert!(resources.dependencies().is_empty());
        let first = resources.load(1, "data.bin").unwrap();
        let initial_stats = stats.load(Ordering::SeqCst);
        assert!(Arc::ptr_eq(&first, &resources.load(1, "data.bin").unwrap()));
        assert_eq!(stats.load(Ordering::SeqCst), initial_stats);
        assert!(Arc::ptr_eq(&first, &resources.load(2, "data.bin").unwrap()));
        assert_eq!(reads.load(Ordering::SeqCst), 1);
        assert_eq!(
            resources.dependencies(),
            [PathBuf::from("/project/data.bin")]
        );
        assert!(resources.load(2, "missing.bin").is_err());
        assert_eq!(reads.load(Ordering::SeqCst), 1);
    }
}
