// SPDX-License-Identifier: GPL-3.0-or-later
//! Text acquisition reached exclusively from active statement traversal.
use crate::error::{AsmError, AsmErrorKind, Diagnostic, Severity};
use crate::{line::AsmLine, preprocess::AsmMacroProcessor};
use opcore::preprocess::{PreprocessFileLoader, Preprocessor};
use std::{
    collections::HashMap,
    path::{Path, PathBuf},
    sync::Arc,
};
use types::{
    binary_resource::BinaryResourceReader,
    source_map::{AcquiredGraphSite, SourceOrigin, StructuredScopeAction, StructuredValueRef},
};

pub(crate) struct RuntimeSource {
    pub(crate) lines: Vec<String>,
    pub(crate) first_line: u32,
}

pub(crate) enum SourceAcquisitionError {
    Message(String),
    Diagnostic(Box<Diagnostic>),
}

impl From<String> for SourceAcquisitionError {
    fn from(message: String) -> Self {
        Self::Message(message)
    }
}

impl From<&str> for SourceAcquisitionError {
    fn from(message: &str) -> Self {
        Self::Message(message.to_string())
    }
}

type TranslationScope = (
    String,
    registry::cpu::CpuFamily,
    types::source_map::SourceSyntax,
);

#[derive(Default)]
pub(crate) struct ActiveSources {
    pub(crate) needs_declaration_order: bool,
    translators: HashMap<TranslationScope, Box<dyn registry::registry::SourceTranslator>>,
    processors: HashMap<String, AsmMacroProcessor>,
    // Bundled defaults are scoped to a single adapter dispatch. Never inject
    // them into a module that can later change CPU or source grammar.
    implicit: HashMap<
        (
            &'static str,
            registry::cpu::CpuFamily,
            types::source_map::SourceSyntax,
        ),
        AsmMacroProcessor,
    >,
    seeds: HashMap<String, opcore::macro_processor::MacroProcessor>,
    current_module: String,
    started: std::collections::HashSet<String>,
    pub(crate) include_stack: Vec<PathBuf>,
    pub(crate) expansion_depth: usize,
    pub(crate) activity_failed: bool,
    pub(crate) captured_definitions: std::collections::HashSet<u32>,
    pub(crate) completed_modules: std::collections::HashSet<String>,
    pub(crate) macro_scope_depths: Vec<usize>,
    pub(crate) structured_locals: HashMap<String, HashMap<usize, String>>,
    pub(crate) structured_scopes: HashMap<(String, String), CapturedScope>,
    pub(crate) suspended_structured_scopes: Vec<CapturedScope>,
    pub(crate) graph_probe: Option<crate::engine::AcquiredModuleGraph>,
    pub(crate) graph_replay_cursor: usize,
}

#[derive(Clone)]
pub(crate) struct CapturedScope {
    stack: opcore::scope::ScopeStack,
    visibility: Vec<types::symbol::SymbolVisibility>,
    macro_depths: Vec<usize>,
}

impl ActiveSources {
    pub(crate) fn set_seeds(
        &mut self,
        seeds: HashMap<String, opcore::macro_processor::MacroProcessor>,
    ) {
        self.seeds = seeds;
    }
    fn structured_local(&self, id: usize) -> Option<&str> {
        self.structured_locals
            .get(&self.current_module)?
            .get(&id)
            .map(String::as_str)
    }

    fn set_structured_local(&mut self, id: usize, value: Option<String>) {
        if let Some(value) = value {
            self.structured_locals
                .entry(self.current_module.clone())
                .or_default()
                .insert(id, value);
        } else if let Some(locals) = self.structured_locals.get_mut(&self.current_module) {
            locals.remove(&id);
        }
    }

    fn structured_value<'a>(&'a self, value: &'a StructuredValueRef) -> Option<&'a str> {
        match value {
            StructuredValueRef::Capture(handle) => Some(handle),
            StructuredValueRef::Local(id) => self.structured_local(*id),
        }
    }

    pub(crate) fn enabled(&self) -> bool {
        self.seeds.contains_key(&self.current_module)
            || self.processors.contains_key(&self.current_module)
    }
    pub(crate) fn configured(&self) -> bool {
        !self.seeds.is_empty() || !self.processors.is_empty()
    }
}

#[derive(Debug)]
struct AcquiredFile {
    reader: Arc<dyn BinaryResourceReader>,
    path: PathBuf,
    text: String,
}
impl PreprocessFileLoader for AcquiredFile {
    fn read_to_string(&self, path: &Path) -> std::io::Result<String> {
        if path == self.path {
            Ok(self.text.clone())
        } else {
            Err(std::io::Error::new(
                std::io::ErrorKind::PermissionDenied,
                "Nested source acquisition must use active traversal",
            ))
        }
    }
    fn read_bytes(&self, path: &Path) -> std::io::Result<Vec<u8>> {
        self.reader.read_bytes(path)
    }
    fn is_file(&self, path: &Path) -> bool {
        self.reader.is_file(path)
    }
    fn canonicalize(&self, path: &Path) -> std::io::Result<PathBuf> {
        self.reader.canonicalize(path)
    }
}

impl AsmLine<'_> {
    fn structured_action(&self, line: u32) -> Option<StructuredScopeAction> {
        self.source_resources()?
            .borrow()
            .origin(line)?
            .structured_scope()
            .cloned()
    }

    pub(crate) fn resolve_structured_inspection(
        &mut self,
        line: u32,
        source: &str,
    ) -> Result<Option<Arc<RuntimeSource>>, String> {
        if !source.contains("$<opforge:local:")
            || self.cond_stack.skipping()
            || self.structured_action(line) != Some(StructuredScopeAction::InspectLine)
        {
            return Ok(None);
        }
        self.begin_source_execution();
        let empty = HashMap::new();
        let locals = self
            .active_sources
            .structured_locals
            .get(&self.active_sources.current_module)
            .unwrap_or(&empty);
        let resolved = self.active_sources.processors[&self.active_sources.current_module]
            .inspect_runtime_structured_line(source, locals, self.pass_number() == 1)
            .map_err(|error| error.message().to_string())?;
        if resolved == source {
            return Ok(None);
        }
        let resources = self
            .source_resources()
            .ok_or("Source resource context unavailable")?;
        let origin = resources
            .borrow()
            .origin(line)
            .cloned()
            .unwrap_or_else(|| SourceOrigin::new(None, line));
        let key = (line, format!("inspection:{resolved}"));
        let expanded = resources
            .borrow_mut()
            .intern_source(key, vec![resolved], vec![origin]);
        Ok(Some(expanded))
    }

    /// Convert a structured presence check to an ordinary assembler condition.
    pub(crate) fn resolve_structured_condition(&mut self, line: u32) -> Option<&'static str> {
        let action = self.structured_action(line)?;
        let selected = match action {
            StructuredScopeAction::BindLocal {
                slot,
                value,
                when_present,
            } => {
                if self.cond_stack.skipping() {
                    return Some(".if 0");
                }
                let value = self
                    .active_sources
                    .structured_value(&value)
                    .map(str::to_string);
                let present = value.is_some();
                self.active_sources.set_structured_local(slot, value);
                present == when_present
            }
            StructuredScopeAction::GuardPresent(value) => {
                !self.cond_stack.skipping()
                    && self.active_sources.structured_value(&value).is_none()
            }
            _ => return None,
        };
        Some(if selected { ".if 1" } else { ".if 0" })
    }

    /// Apply source operations emitted by structured macro expansion.
    pub(crate) fn apply_structured_scope(&mut self, line: u32) -> Result<bool, String> {
        let Some(action) = self.structured_action(line) else {
            return Ok(false);
        };
        let key = |token| {
            (
                self.symbol_scope.module_active.clone().unwrap_or_default(),
                token,
            )
        };
        match action {
            StructuredScopeAction::ClearLocal(id) => {
                self.active_sources.set_structured_local(id, None);
            }
            StructuredScopeAction::SetLocal(id, value) => {
                let value = self
                    .active_sources
                    .structured_value(&value)
                    .map(str::to_string);
                // Sizing can visit a provisional branch before its selector is
                // defined. The final traversal still requires a present value.
                if value.is_none() && self.pass_number() != 1 {
                    return Err("Structured macro local is unset".into());
                }
                self.active_sources.set_structured_local(id, value);
            }
            StructuredScopeAction::BindLocal { .. }
            | StructuredScopeAction::GuardPresent(_)
            | StructuredScopeAction::SpliceLocal(_)
            | StructuredScopeAction::InspectLine
            | StructuredScopeAction::IterateLocal { .. } => return Ok(false),
            StructuredScopeAction::Capture(token) => {
                self.active_sources.structured_scopes.insert(
                    key(token),
                    CapturedScope {
                        stack: self.symbol_scope.scope_stack.clone(),
                        visibility: self.symbol_scope.visibility_stack.clone(),
                        macro_depths: self.active_sources.macro_scope_depths.clone(),
                    },
                );
            }
            StructuredScopeAction::Enter(token) => {
                let mut caller = self
                    .active_sources
                    .structured_scopes
                    .get(&key(token))
                    .cloned()
                    .ok_or("Missing captured caller scope for .splice")?;
                caller
                    .stack
                    .preserve_anonymous_counter(&self.symbol_scope.scope_stack);
                let suspended = CapturedScope {
                    stack: std::mem::replace(&mut self.symbol_scope.scope_stack, caller.stack),
                    visibility: std::mem::replace(
                        &mut self.symbol_scope.visibility_stack,
                        caller.visibility,
                    ),
                    macro_depths: std::mem::replace(
                        &mut self.active_sources.macro_scope_depths,
                        caller.macro_depths,
                    ),
                };
                self.active_sources
                    .suspended_structured_scopes
                    .push(suspended);
            }
            StructuredScopeAction::Leave => {
                let mut suspended = self
                    .active_sources
                    .suspended_structured_scopes
                    .pop()
                    .ok_or("Unmatched captured caller scope boundary")?;
                suspended
                    .stack
                    .preserve_anonymous_counter(&self.symbol_scope.scope_stack);
                self.symbol_scope.scope_stack = suspended.stack;
                self.symbol_scope.visibility_stack = suspended.visibility;
                self.active_sources.macro_scope_depths = suspended.macro_depths;
            }
        }
        Ok(true)
    }

    pub(crate) fn observe_acquired_graph_site(
        &mut self,
        line: u32,
        lines: &[String],
    ) -> Result<bool, &'static str> {
        let resources = self.source_resources().expect("acquired source resources");
        let resources = resources.borrow();
        let planned = resources.acquired_graph_sites();
        if planned.is_none() && self.active_sources.graph_probe.is_none() {
            return Ok(false);
        }
        let site = AcquiredGraphSite {
            owner: self.symbol_scope.module_active.clone(),
            origin: resources
                .origin(line)
                .expect("acquired source origin")
                .clone(),
            lines: lines.to_vec(),
        };
        if let Some(probe) = &mut self.active_sources.graph_probe {
            probe.sites.push(site);
            return Ok(true);
        }
        let cursor = &mut self.active_sources.graph_replay_cursor;
        if planned.and_then(|sites| sites.get(*cursor)) != Some(&site) {
            return Err("acquired module graph changed after discovery");
        }
        *cursor += 1;
        Ok(true)
    }

    pub(crate) fn missing_acquired_graph_site(&self) -> Option<Diagnostic> {
        if self.active_sources.graph_probe.is_some() {
            return None;
        }
        let resources = self.source_resources()?;
        let resources = resources.borrow();
        let site = resources
            .acquired_graph_sites()?
            .get(self.active_sources.graph_replay_cursor)?;
        Some(
            Diagnostic::new(
                site.origin.line,
                Severity::Error,
                AsmError::new(
                    AsmErrorKind::Directive,
                    "acquired module graph changed after discovery",
                    None,
                ),
            )
            .with_file(site.origin.file.clone())
            .with_source(site.lines.first().cloned()),
        )
    }

    /// Discover a source group only after the active CPU and physical profile
    /// are known. The adapter scopes declarations to a module and can use
    /// the physical file identity for file-local state.
    pub(crate) fn translate_source_group(
        &mut self,
        line: u32,
        lines: &[String],
    ) -> Result<Option<Vec<String>>, &'static str> {
        let Some(resources) = self.source_resources() else {
            return Ok(None);
        };
        let physical = resources.borrow();
        let Some(origin) = physical.origin(line) else {
            return Ok(None);
        };
        let Some((family, adapter)) = self.source_translation(origin.syntax) else {
            return Ok(None);
        };
        let key = (
            self.active_sources.current_module.clone(),
            family,
            origin.syntax,
        );
        let processor = self
            .active_sources
            .processors
            .get(&self.active_sources.current_module);
        let seed = self
            .active_sources
            .seeds
            .get(&self.active_sources.current_module);
        let translated = self
            .active_sources
            .translators
            .entry(key)
            .or_insert_with(adapter.translator)
            .translate(
                lines,
                registry::registry::TranslationSite {
                    file: origin.file.clone(),
                    skipping: self.cond_stack.skipping(),
                    cpu: self.cpu,
                    optimizations: self.registry.syntax_preset(),
                    visible: &|name| {
                        processor.is_some_and(|p| p.has_template(name))
                            || seed.is_some_and(|p| p.has_template(name))
                    },
                    has_search_roots: origin
                        .binary_context
                        .as_ref()
                        .is_some_and(|c| c.allowed_roots.iter().any(|r| r != &c.base_dir)),
                    unexpanded: origin.unexpanded.as_deref(),
                },
                &|index| {
                    physical
                        .origin(line + index as u32)
                        .is_some_and(|origin| origin.is_continuation())
                },
                &|name| {
                    physical.needs_declaration_order.set(true);
                    let scope = &self.symbol_scope;
                    if scope.scope_stack.depth() != scope.module_scope_depth {
                        return Err("Declaration tests require a module-level symbol");
                    }
                    // Prior-pass symbol values are visible to expressions but
                    // cannot make a later declaration visible at this point.
                    let full = scope.scope_stack.qualify(name);
                    if !self
                        .declaration_block_owners
                        .contains_key(&full.to_ascii_uppercase())
                    {
                        return Ok(false);
                    }
                    if self
                        .symbols
                        .entry(&full)
                        .is_some_and(|entry| entry.name != full)
                    {
                        return Err("Declaration test differs in case from the original name");
                    }
                    Ok(true)
                },
            )?;
        if let Some(rows) = &translated {
            if rows.is_empty() || rows.len() > lines.len() {
                return Err("Invalid source translation span");
            }
            if (1..rows.len() as u32).any(|i| {
                physical
                    .origin(line + i)
                    .is_none_or(|next| next.file != origin.file || next.syntax != origin.syntax)
            }) {
                return Err("A source translation cannot span physical files or syntax profiles");
            }
        }
        Ok(translated)
    }

    pub(crate) fn acquire_include(
        &mut self,
        line: u32,
        filename: &str,
        require_unique: bool,
    ) -> Result<(PathBuf, Arc<RuntimeSource>), SourceAcquisitionError> {
        let resources = self
            .source_resources()
            .ok_or("INCLUDE source resource context unavailable")?;
        let origin = resources
            .borrow()
            .origin(line)
            .cloned()
            .ok_or("INCLUDE source origin unavailable")?;
        let context = origin
            .binary_context
            .as_ref()
            .ok_or("INCLUDE source resource context unavailable")?;
        let reader = resources.borrow().include_reader()?;
        let (max_depth, defines, syntax) = resources.borrow().source_config();
        let target = Path::new(filename);
        if filename.is_empty() || filename.contains('\0') {
            return Err("INCLUDE requires a nonempty filename without NUL".into());
        }
        let fallback = origin.is_caller_relative()
            && origin.reviewed_statement.is_some()
            && !reader.is_file(&context.base_dir.join(target));
        let candidates: Vec<_> = if origin.is_caller_relative() && !fallback {
            vec![context.base_dir.join(target)]
        } else if target.is_absolute() {
            vec![target.to_path_buf()]
        } else {
            std::iter::once(context.base_dir.join(target))
                .chain(context.allowed_roots.iter().map(|root| root.join(target)))
                .collect()
        };
        let mut matches = candidates.iter().filter_map(|candidate| {
            if !reader.is_file(candidate) {
                return None;
            }
            let canonical = reader.canonicalize(candidate).ok()?;
            context
                .allowed_roots
                .iter()
                .any(|root| {
                    reader
                        .canonicalize(root)
                        .is_ok_and(|root| canonical.starts_with(root))
                })
                .then_some(canonical)
        });
        let path = matches.next().ok_or_else(|| {
            format!(
                "INCLUDE file not found: {filename} (searched: {})",
                candidates
                    .iter()
                    .map(|p| p.display().to_string())
                    .collect::<Vec<_>>()
                    .join(", ")
            )
        })?;
        // A family-translated search must not guess between two owners.
        if (require_unique || fallback) && matches.any(|candidate| candidate != path) {
            return Err(
                format!("Ambiguous INCLUDE search for {filename}: multiple files match").into(),
            );
        }
        let root = origin
            .file
            .as_deref()
            .and_then(|file| reader.canonicalize(Path::new(file)).ok());
        if self.active_sources.include_stack.contains(&path) || root.as_ref() == Some(&path) {
            let mut chain: Vec<_> = self
                .active_sources
                .include_stack
                .iter()
                .map(|p| p.display().to_string())
                .collect();
            if chain.is_empty() {
                if let Some(root) = root {
                    chain.push(root.display().to_string());
                }
            }
            chain.push(path.display().to_string());
            return Err(format!("INCLUDE cycle detected: {}", chain.join(" -> ")).into());
        }
        let parent_depth = self.active_sources.include_stack.len().max(1);
        if parent_depth >= max_depth {
            return Err(format!("INCLUDE nesting exceeded maximum depth ({max_depth})").into());
        }
        let bytes = resources.borrow_mut().include_bytes(&path)?;
        let text = String::from_utf8(bytes.as_ref().clone()).or_else(|error| {
            self.registry
                .source_decoder(self.cpu)
                .and_then(|decode| decode(syntax, error.as_bytes()))
                .ok_or_else(|| format!("INCLUDE source is not UTF-8: {}", path.display()))
        })?;
        let mut pp = Preprocessor::with_max_depth(max_depth);
        pp.default_syntax = syntax;
        pp.defer_all_includes();
        for root in &context.allowed_roots {
            pp.add_include_root(root.clone());
        }
        for define in &defines {
            let (name, value) = define.split_once('=').unwrap_or((define, "1"));
            pp.define(name, value);
        }
        let loader = AcquiredFile {
            reader,
            path: path.clone(),
            text,
        };
        pp.process_file_with_loader(&path.to_string_lossy(), &loader)
            .map_err(|err| {
                let mut diagnostic = Diagnostic::new(
                    err.line().unwrap_or(1),
                    Severity::Error,
                    AsmError::new(AsmErrorKind::Preprocess, err.message(), None),
                )
                .with_column(err.column())
                .with_source(err.source().map(str::to_string));
                diagnostic.file = Some(err.file().unwrap_or(&path.to_string_lossy()).to_string());
                SourceAcquisitionError::Diagnostic(Box::new(diagnostic))
            })?;
        self.begin_source_execution();
        let (lines, origins) = pp.into_lines_with_origins();
        let key = (
            line,
            format!("include:{}\n{}", path.display(), lines.join("\n")),
        );
        let source = resources.borrow_mut().intern_source(key, lines, origins);
        Ok((path, source))
    }

    fn expand_acquired_lines(
        &mut self,
        lines: &[String],
        origins: &[SourceOrigin],
        adapter: Option<registry::registry::SourceAdapter>,
    ) -> Result<(Vec<String>, Vec<SourceOrigin>), String> {
        let module = self.active_sources.current_module.clone();
        let max_depth = self
            .source_resources()
            .map(|resources| resources.borrow().source_max_depth())
            .unwrap_or(64);
        let selection = adapter
            .filter(|_| origins[0].template_owner.is_none())
            .and_then(|a| {
                a.implicit_libraries.iter().find_map(|candidate| {
                    let syntax = a.validator.syntax;
                    let library = candidate.library;
                    let (family, aliases) = self.source_aliases(syntax, library.module)?;
                    let name = (candidate.select)(&lines[0], aliases)?;
                    Some((library, family, syntax, aliases, name))
                })
            });
        let processor = self
            .active_sources
            .processors
            .entry(module)
            .or_insert_with(|| AsmMacroProcessor::for_source_execution(max_depth));
        let (processor, caller) = match selection {
            Some((_, _, _, aliases, name)) if processor.has_statement(name) => {
                if aliases
                    .iter()
                    .any(|a| a.spelling.eq_ignore_ascii_case(name))
                {
                    return Err(format!(
                        "--syntax-alias conflicts with a visible definition of '{name}'"
                    ));
                }
                (processor, None)
            }
            Some((library, family, syntax, aliases, _)) => {
                let key = (library.module, family, syntax);
                let fallback = match self.active_sources.implicit.entry(key) {
                    std::collections::hash_map::Entry::Occupied(entry) => entry.into_mut(),
                    std::collections::hash_map::Entry::Vacant(entry) => entry.insert(
                        AsmMacroProcessor::bundled_statements(library, syntax, aliases, max_depth)?,
                    ),
                };
                fallback.observe_bundled_from(processor, library.source);
                (fallback, Some(processor))
            }
            None => (processor, None),
        };
        let implicit = caller.is_some();
        let (expanded, mut sites) = processor
            .expand_active_lines(lines, origins, adapter.map(|a| a.validator), caller)
            .map_err(|err| err.message().to_string())?;
        if implicit || origins[0].reviewed_statement.is_some() {
            // A private dependency of a bundled statement can expand in a
            // later pass through the caller's processor. Its fileless rows
            // need the same call site as the initial expansion. Preserve
            // physical definitions, syntax and resource lookup authority.
            for site in sites.iter_mut().filter(|site| site.file.is_none()) {
                site.file.clone_from(&origins[0].file);
                site.line = origins[0].line;
            }
        }
        // Preserve the expanded call's search policy as part of the interned
        // origin. An ordinary template with .callerpath() remains caller-only.
        for site in sites.iter_mut().filter(|s| s.is_caller_relative()) {
            if let Some(syntax) = site.reviewed_statement {
                if let Some(family) = self.registry.cpu_family_id(self.cpu) {
                    let key = (self.active_sources.current_module.clone(), family, syntax);
                    site.search_binary_roots = self
                        .active_sources
                        .translators
                        .get(&key)
                        .is_some_and(|adapter| adapter.search_binary_roots(&origins[0].file));
                }
            }
        }
        Ok((expanded, sites))
    }

    pub(crate) fn begin_source_execution(&mut self) {
        if !self
            .active_sources
            .started
            .insert(self.active_sources.current_module.clone())
        {
            return;
        }
        let module = self.active_sources.current_module.clone();
        let max_depth = self
            .source_resources()
            .map(|resources| resources.borrow().source_max_depth())
            .unwrap_or(64);
        let processor = self
            .active_sources
            .processors
            .entry(module.clone())
            .or_insert_with(|| AsmMacroProcessor::for_source_execution(max_depth));
        if let Some(seed) = self.active_sources.seeds.get(&module) {
            processor.seed_templates_from(seed);
        }
    }

    pub(crate) fn active_invocation_len(
        &self,
        line: u32,
        lines: &[String],
    ) -> Result<usize, String> {
        match self
            .active_sources
            .processors
            .get(&self.active_sources.current_module)
        {
            Some(processor) => processor
                .instruction_list_call_len(lines, || {
                    self.source_resources()?.borrow().template_owner(line)
                })
                .map_err(|err| err.message().to_string()),
            None => Ok(1),
        }
    }

    pub(crate) fn expand_active_invocation(
        &mut self,
        line: u32,
        call: &[String],
        adapter: Option<registry::registry::SourceAdapter>,
    ) -> Result<Option<Arc<RuntimeSource>>, String> {
        let source = call[0].as_str();
        if self.active_sources.seeds.is_empty() && self.active_sources.processors.is_empty() {
            return Ok(None);
        }
        let Some(resources) = self.source_resources() else {
            return Ok(None);
        };
        let origin = resources
            .borrow()
            .origin(line)
            .cloned()
            .unwrap_or_else(|| SourceOrigin::new(None, line));
        let (code, _) = opcore::text_utils::split_comment(source);
        let mut words = code.split_whitespace();
        if words
            .next()
            .is_some_and(|word| word.eq_ignore_ascii_case(".module"))
        {
            self.active_sources.current_module = words.next().unwrap_or("").to_ascii_lowercase();
        }
        let module = &self.active_sources.current_module;
        if !self.active_sources.seeds.contains_key(module)
            && !self.active_sources.processors.contains_key(module)
        {
            return Ok(None);
        }
        let iteration = match origin.structured_scope() {
            Some(StructuredScopeAction::IterateLocal { slot, body }) => Some((*slot, *body)),
            _ => None,
        };
        let resolved_splice = match origin.structured_scope() {
            Some(StructuredScopeAction::SpliceLocal(id)) => {
                let Some(handle) = self.active_sources.structured_local(*id) else {
                    // A forward selector can leave the slot provisionally
                    // unset while sizing. Replay after layout resolves it.
                    if self.pass_number() == 1 {
                        return Ok(Some(Arc::new(RuntimeSource {
                            lines: Vec::new(),
                            first_line: line,
                        })));
                    }
                    return Err("Cannot splice an unset structured macro local".into());
                };
                Some([format!(".splice {handle}")])
            }
            _ => None,
        };
        let call = resolved_splice
            .as_ref()
            .map(|lines| lines.as_slice())
            .unwrap_or(call);
        let (lines, origins) = if let Some((slot, body)) = iteration {
            self.begin_source_execution();
            let handle = self
                .active_sources
                .structured_local(slot)
                .map(str::to_string);
            let Some(handle) = handle else {
                if self.pass_number() == 1 {
                    return Ok(Some(Arc::new(RuntimeSource {
                        lines: Vec::new(),
                        first_line: line,
                    })));
                }
                return Err("Structured macro local is unset".into());
            };
            self.active_sources
                .processors
                .get_mut(&self.active_sources.current_module)
                .unwrap()
                .expand_runtime_structured_iteration(body, &handle)
                .map_err(|error| error.message().to_string())?
        } else if crate::output_prepare::is_prepare_output(source) {
            if self.active_sources.activity_failed || !self.cond_stack.source_activity_resolved() {
                return Err("Output preparation depends on unresolved symbols".into());
            }
            self.begin_source_execution();
            self.active_sources
                .processors
                .get_mut(&self.active_sources.current_module)
                .unwrap()
                .expand_output_prepare(source, line, origin)
                .map_err(|err| err.message().to_string())?
        } else {
            let mut origins = vec![origin];
            let resources = resources.borrow();
            for offset in 1..call.len() as u32 {
                origins.push(
                    resources
                        .origin(line + offset)
                        .cloned()
                        .unwrap_or_else(|| SourceOrigin::new(None, line + offset)),
                );
            }
            drop(resources);
            self.expand_acquired_lines(call, &origins, adapter)?
        };
        if lines.len() == 1 && lines[0] == source {
            return Ok(None);
        }
        let max_depth = resources.borrow().source_max_depth();
        if self.active_sources.expansion_depth >= max_depth {
            return Err(format!(
                "Source expansion exceeded maximum depth ({max_depth})"
            ));
        }
        let key = (line, format!("expansion:{}", lines.join("\n")));
        let expanded = resources.borrow_mut().intern_source(key, lines, origins);
        Ok(Some(expanded))
    }

    pub(crate) fn capture_active_definition(
        &mut self,
        lines: &[String],
        first_line: u32,
    ) -> Result<(), String> {
        let resources = self
            .source_resources()
            .ok_or("Source resource context unavailable")?;
        let origins: Vec<_> = (0..lines.len())
            .map(|index| {
                resources
                    .borrow()
                    .origin(first_line + index as u32)
                    .cloned()
                    .unwrap_or_else(|| SourceOrigin::new(None, first_line + index as u32))
            })
            .collect();
        self.expand_acquired_lines(lines, &origins, None)?;
        Ok(())
    }
}
