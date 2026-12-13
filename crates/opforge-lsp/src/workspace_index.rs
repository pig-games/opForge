// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

use std::borrow::Cow;
use std::cmp::Reverse;
use std::collections::HashMap;
use std::fs;
use std::path::{Path, PathBuf};

use crate::lsp::config::LspConfig;
use crate::lsp::document_state::{
    DocumentState, RepetitionStructDecl, StructFieldDecl, StructTypeDecl, SymbolDecl, SymbolKind,
    SymbolVisibility, TypedSymbolDecl, UseImportDecl,
};
use crate::lsp::session::{
    configured_workspace_roots, path_to_file_uri, preferred_workspace_root_for_path, uri_to_path,
};
use libopforge::registry::{default_asm_registry, AsmRegistry};

const MAX_IMPLICIT_ANCESTOR_MODULE_ROOTS: usize = 2;

#[derive(Debug, Clone)]
pub struct IndexedSymbol {
    pub name: String,
    pub kind: SymbolKind,
    pub uri: String,
    pub line: u32,
    pub col_start: u32,
    pub col_end: u32,
    pub scope_path: String,
    pub owner_module: Option<String>,
    pub visibility: SymbolVisibility,
    pub detail: String,
    pub declaration: String,
    pub value_excerpt: Option<String>,
}

#[derive(Debug, Default, Clone)]
pub struct WorkspaceIndex {
    per_uri: HashMap<String, Vec<IndexedSymbol>>,
    by_name: HashMap<String, Vec<IndexedSymbol>>,
    imports_by_uri: HashMap<String, Vec<UseImportDecl>>,
    struct_types_by_uri: HashMap<String, Vec<StructTypeDecl>>,
    typed_symbols_by_uri: HashMap<String, Vec<TypedSymbolDecl>>,
    repetition_structs_by_uri: HashMap<String, Vec<RepetitionStructDecl>>,
    module_to_uris: HashMap<String, Vec<String>>,
}

impl WorkspaceIndex {
    pub fn rebuild(
        &mut self,
        registry: &AsmRegistry,
        config: &LspConfig,
        documents: &HashMap<String, DocumentState>,
    ) {
        self.per_uri.clear();
        self.by_name.clear();
        self.imports_by_uri.clear();
        self.struct_types_by_uri.clear();
        self.typed_symbols_by_uri.clear();
        self.repetition_structs_by_uri.clear();
        self.module_to_uris.clear();

        for doc in documents.values() {
            self.store_document(doc);
        }

        let root_docs = load_documents_from_roots(registry, config);
        for doc in root_docs {
            if !documents.contains_key(&doc.uri) {
                self.store_document(&doc);
            }
        }

        self.rebuild_module_index();
        self.rebuild_name_index();
    }

    pub fn index_document(&mut self, doc: &DocumentState) {
        self.store_document(doc);
        self.rebuild_module_index();
        self.rebuild_name_index();
    }

    pub fn refresh_rooted_document(
        &mut self,
        registry: &AsmRegistry,
        config: &LspConfig,
        uri: &str,
    ) -> bool {
        let Some(path) = uri_to_path(uri) else {
            self.remove_document(uri);
            return false;
        };
        if !path.is_file()
            || !is_source_file(&path)
            || preferred_workspace_root_for_path(config, &path).is_none()
        {
            self.remove_document(uri);
            return false;
        }
        let Some(doc) = build_document_state_from_file(registry, &path) else {
            self.remove_document(uri);
            return false;
        };
        self.index_document(&doc);
        true
    }

    fn store_document(&mut self, doc: &DocumentState) {
        let mut entries = Vec::new();
        for symbol in &doc.symbols {
            entries.push(IndexedSymbol {
                name: symbol.name.clone(),
                kind: symbol.kind.clone(),
                uri: doc.uri.clone(),
                line: symbol.line,
                col_start: symbol.col_start,
                col_end: symbol.col_end,
                scope_path: symbol.scope_path.clone(),
                owner_module: symbol.owner_module.clone(),
                visibility: symbol.visibility.clone(),
                detail: symbol.detail.clone(),
                declaration: symbol.declaration.clone(),
                value_excerpt: symbol.value_excerpt.clone(),
            });
        }
        self.per_uri.insert(doc.uri.clone(), entries);
        self.imports_by_uri
            .insert(doc.uri.clone(), doc.imports.clone());
        self.struct_types_by_uri
            .insert(doc.uri.clone(), doc.struct_types.clone());
        self.typed_symbols_by_uri
            .insert(doc.uri.clone(), doc.typed_symbols.clone());
        self.repetition_structs_by_uri
            .insert(doc.uri.clone(), doc.repetition_structs.clone());
    }

    pub fn remove_document(&mut self, uri: &str) {
        self.per_uri.remove(uri);
        self.imports_by_uri.remove(uri);
        self.struct_types_by_uri.remove(uri);
        self.typed_symbols_by_uri.remove(uri);
        self.repetition_structs_by_uri.remove(uri);
        self.rebuild_module_index();
        self.rebuild_name_index();
    }

    pub fn symbols_named(&self, name: &str) -> Vec<IndexedSymbol> {
        self.by_name
            .get(&name.to_ascii_lowercase())
            .cloned()
            .unwrap_or_default()
    }

    pub fn all_symbols_for_uri(&self, uri: &str) -> Vec<IndexedSymbol> {
        self.per_uri.get(uri).cloned().unwrap_or_default()
    }

    pub fn imports_for_uri(&self, uri: &str) -> Vec<UseImportDecl> {
        self.imports_by_uri.get(uri).cloned().unwrap_or_default()
    }

    pub fn module_document_paths(&self, module_id: &str) -> Vec<PathBuf> {
        let Some(candidate_uris) = self.module_to_uris.get(&canonical_module_id(module_id)) else {
            return Vec::new();
        };

        let mut paths: Vec<PathBuf> = candidate_uris
            .iter()
            .filter_map(|uri| uri_to_path(uri))
            .collect();
        paths.sort();
        paths.dedup();
        paths
    }

    pub fn document_uris(&self) -> Vec<String> {
        let mut uris: Vec<String> = self.per_uri.keys().cloned().collect();
        uris.sort();
        uris
    }

    pub fn symbols_starting_with(&self, prefix: &str) -> Vec<IndexedSymbol> {
        if prefix.is_empty() {
            return Vec::new();
        }
        let prefix_lower = prefix.to_ascii_lowercase();
        let mut out = Vec::new();
        for symbols in self.by_name.values() {
            for symbol in symbols {
                if symbol.name.to_ascii_lowercase().starts_with(&prefix_lower) {
                    out.push(symbol.clone());
                }
            }
        }
        out.sort_by(|a, b| {
            a.name
                .to_ascii_lowercase()
                .cmp(&b.name.to_ascii_lowercase())
                .then(a.uri.cmp(&b.uri))
                .then(a.line.cmp(&b.line))
                .then(a.col_start.cmp(&b.col_start))
        });
        out
    }

    pub fn search_symbols(&self, query: &str, limit: usize) -> Vec<IndexedSymbol> {
        if query.is_empty() {
            return Vec::new();
        }
        let query_lower = query.to_ascii_lowercase();
        let mut ranked: Vec<(u8, IndexedSymbol)> = Vec::new();
        for symbols in self.per_uri.values() {
            for symbol in symbols {
                let name_lower = symbol.name.to_ascii_lowercase();
                let rank = if name_lower == query_lower {
                    Some(0u8)
                } else if name_lower.starts_with(&query_lower) {
                    Some(1u8)
                } else if name_lower.contains(&query_lower) {
                    Some(2u8)
                } else {
                    None
                };
                if let Some(rank) = rank {
                    ranked.push((rank, symbol.clone()));
                }
            }
        }
        ranked.sort_by(|(left_rank, left), (right_rank, right)| {
            left_rank
                .cmp(right_rank)
                .then(
                    left.name
                        .to_ascii_lowercase()
                        .cmp(&right.name.to_ascii_lowercase()),
                )
                .then(left.uri.cmp(&right.uri))
                .then(left.line.cmp(&right.line))
                .then(left.col_start.cmp(&right.col_start))
        });
        let symbols = ranked.into_iter().map(|(_, symbol)| symbol).collect();
        let mut out = dedup_indexed_symbols(symbols);
        out.truncate(limit);
        out
    }

    pub fn imported_symbols_named(
        &self,
        config: &LspConfig,
        current_uri: &str,
        current_doc: Option<&DocumentState>,
        word: &str,
    ) -> Vec<IndexedSymbol> {
        if word.is_empty() {
            return Vec::new();
        }
        let imports = self.imports_for_context(current_uri, current_doc);
        if imports.is_empty() {
            return Vec::new();
        }
        let mut out = Vec::new();
        let (qualifier, leaf) = split_qualified_symbol(word);
        for import in imports {
            if let Some(qualified) = qualifier {
                if !import_matches_qualifier(import, qualified) {
                    continue;
                }
                for symbol in self.qualified_import_symbols_for_request(import, config, current_uri)
                {
                    if symbol.name.eq_ignore_ascii_case(leaf) {
                        out.push(symbol);
                    }
                }
                continue;
            }
            if import.items.is_empty() && !import.wildcard {
                continue;
            }
            if import.wildcard {
                for symbol in self.module_export_symbols_for_request(
                    import.module_id.as_str(),
                    config,
                    current_uri,
                ) {
                    if symbol.name.eq_ignore_ascii_case(leaf) {
                        out.push(symbol);
                    }
                }
                continue;
            }
            for item in &import.items {
                if !item.local_name.eq_ignore_ascii_case(leaf) {
                    continue;
                }
                for symbol in self.module_export_symbols_for_request(
                    import.module_id.as_str(),
                    config,
                    current_uri,
                ) {
                    if symbol.name.eq_ignore_ascii_case(&item.source_name) {
                        out.push(symbol);
                    }
                }
            }
        }
        dedup_indexed_symbols(out)
    }

    pub fn imported_symbols_starting_with(
        &self,
        config: &LspConfig,
        current_uri: &str,
        current_doc: Option<&DocumentState>,
        request_line: u32,
        prefix: &str,
    ) -> Vec<ImportedCompletionSymbol> {
        let imports = self.imports_for_context(current_uri, current_doc);
        if imports.is_empty() {
            return Vec::new();
        }
        let (qualifier, leaf_prefix) = split_qualified_prefix(prefix);
        let leaf_prefix_lower = leaf_prefix.to_ascii_lowercase();
        let mut out = Vec::new();
        let scope = current_doc.map_or_else(String::new, |doc| {
            crate::lsp::document_state::scope_path_at_line(doc, request_line)
        });
        let module = scope
            .split(" / ")
            .find_map(|part| part.strip_prefix("module:"));

        for import in imports {
            if import.owner_module.as_deref() != module {
                continue;
            }
            if let Some(qualified) = qualifier {
                if !import_matches_qualifier(import, qualified) {
                    continue;
                }
                let qualifier_label = import.qualifier.as_deref().unwrap_or(&import.module_id);
                for symbol in self.qualified_import_symbols_for_request(import, config, current_uri)
                {
                    if !symbol
                        .name
                        .to_ascii_lowercase()
                        .starts_with(&leaf_prefix_lower)
                    {
                        continue;
                    }
                    out.push(ImportedCompletionSymbol {
                        label: format!("{qualifier_label}.{}", symbol.name),
                        origin: symbol,
                    });
                }
                continue;
            }

            if import.wildcard {
                for symbol in self.module_export_symbols_for_request(
                    import.module_id.as_str(),
                    config,
                    current_uri,
                ) {
                    if !symbol
                        .name
                        .to_ascii_lowercase()
                        .starts_with(&leaf_prefix_lower)
                    {
                        continue;
                    }
                    out.push(ImportedCompletionSymbol {
                        label: symbol.name.clone(),
                        origin: symbol,
                    });
                }
                continue;
            }

            for item in &import.items {
                if !item
                    .local_name
                    .to_ascii_lowercase()
                    .starts_with(&leaf_prefix_lower)
                {
                    continue;
                }
                for symbol in self.module_export_symbols_for_request(
                    import.module_id.as_str(),
                    config,
                    current_uri,
                ) {
                    if !symbol.name.eq_ignore_ascii_case(&item.source_name) {
                        continue;
                    }
                    out.push(ImportedCompletionSymbol {
                        label: item.local_name.clone(),
                        origin: symbol,
                    });
                }
            }
        }

        out.sort_by(|a, b| {
            a.label
                .to_ascii_lowercase()
                .cmp(&b.label.to_ascii_lowercase())
                .then(a.origin.uri.cmp(&b.origin.uri))
                .then(a.origin.line.cmp(&b.origin.line))
                .then(a.origin.col_start.cmp(&b.origin.col_start))
        });
        dedup_imported_completion(out)
    }

    pub fn member_fields_for_symbol(
        &self,
        config: &LspConfig,
        current_uri: &str,
        current_doc: Option<&DocumentState>,
        request_line: u32,
        base_symbol: &str,
    ) -> Vec<MemberFieldCandidate> {
        if base_symbol.is_empty() {
            return Vec::new();
        }
        let mut out = self.repetition_fields_for_symbol(
            config,
            current_uri,
            current_doc,
            request_line,
            base_symbol,
        );
        if let Some(type_name) = self.resolve_struct_type_for_symbol(
            config,
            current_uri,
            current_doc,
            request_line,
            base_symbol,
        ) {
            let (owner_uri, type_name) = type_name;
            let owner_doc = current_doc.filter(|doc| doc.uri == owner_uri);
            out.extend(self.struct_fields_for_type(&owner_uri, owner_doc, |decl| {
                decl.name.eq_ignore_ascii_case(&type_name)
            }));
        } else if out.is_empty() {
            if let Some(decl) = current_doc
                .into_iter()
                .flat_map(|doc| local_definition_candidates(doc, base_symbol, request_line))
                .find(|decl| decl.kind == SymbolKind::Struct)
            {
                return self.struct_fields_for_type(current_uri, current_doc, |candidate| {
                    candidate.line == decl.line && candidate.col_start == decl.col_start
                });
            }
            for decl in self
                .imported_symbols_named(config, current_uri, current_doc, base_symbol)
                .into_iter()
                .filter(|decl| decl.kind == SymbolKind::Struct)
            {
                let owner_doc = if self.struct_types_by_uri.contains_key(&decl.uri) {
                    None
                } else {
                    uri_to_path(&decl.uri).and_then(|path| {
                        build_document_state_from_file(&default_asm_registry(), &path)
                    })
                };
                out.extend(self.struct_fields_for_type(
                    &decl.uri,
                    owner_doc.as_ref(),
                    |candidate| {
                        candidate.line == decl.line && candidate.col_start == decl.col_start
                    },
                ));
            }
        }
        dedup_member_fields(out)
    }

    fn repetition_fields_for_symbol(
        &self,
        config: &LspConfig,
        current_uri: &str,
        current_doc: Option<&DocumentState>,
        request_line: u32,
        base_symbol: &str,
    ) -> Vec<MemberFieldCandidate> {
        let mut out = Vec::new();
        if let Some(repeat) = find_repetition_struct_in_set(
            self.repetition_structs_for_context(current_uri, current_doc),
            base_symbol,
            request_line,
        ) {
            collect_member_fields_from_struct(
                &mut out,
                current_uri,
                &repeat.symbol_name,
                &repeat.fields,
            );
        }

        if !out.is_empty() {
            return out;
        }
        for imported in self.imported_symbols_named(config, current_uri, current_doc, base_symbol) {
            if let Some(repeats) = self.repetition_structs_by_uri.get(&imported.uri) {
                if let Some(repeat) =
                    find_repetition_struct_in_set(repeats, &imported.name, request_line)
                {
                    collect_member_fields_from_struct(
                        &mut out,
                        imported.uri.as_str(),
                        &repeat.symbol_name,
                        &repeat.fields,
                    );
                }
            }
        }

        out
    }

    fn resolve_struct_type_for_symbol(
        &self,
        config: &LspConfig,
        current_uri: &str,
        current_doc: Option<&DocumentState>,
        request_line: u32,
        base_symbol: &str,
    ) -> Option<(String, String)> {
        if let Some(typed) = find_typed_symbol_in_set(
            self.typed_symbols_for_context(current_uri, current_doc),
            base_symbol,
            request_line,
        ) {
            return Some((current_uri.to_string(), typed.type_name.clone()));
        }

        for imported in self.imported_symbols_named(config, current_uri, current_doc, base_symbol) {
            let Some(typed) = self
                .typed_symbols_by_uri
                .get(&imported.uri)
                .and_then(|symbols| {
                    find_typed_symbol_in_set(symbols, &imported.name, request_line)
                })
            else {
                continue;
            };
            return Some((imported.uri.clone(), typed.type_name.clone()));
        }

        None
    }

    fn struct_fields_for_type(
        &self,
        current_uri: &str,
        current_doc: Option<&DocumentState>,
        matches_type: impl Fn(&StructTypeDecl) -> bool,
    ) -> Vec<MemberFieldCandidate> {
        let mut out = Vec::new();

        for struct_decl in self.struct_types_for_context(current_uri, current_doc) {
            if matches_type(struct_decl) {
                collect_member_fields_from_struct(
                    &mut out,
                    current_uri,
                    &struct_decl.name,
                    &struct_decl.fields,
                );
            }
        }

        out
    }

    fn typed_symbols_for_context<'a>(
        &'a self,
        current_uri: &str,
        current_doc: Option<&'a DocumentState>,
    ) -> &'a [TypedSymbolDecl] {
        if let Some(doc) = current_doc {
            return doc.typed_symbols.as_slice();
        }
        self.typed_symbols_by_uri
            .get(current_uri)
            .map(Vec::as_slice)
            .unwrap_or(&[])
    }

    fn struct_types_for_context<'a>(
        &'a self,
        current_uri: &str,
        current_doc: Option<&'a DocumentState>,
    ) -> &'a [StructTypeDecl] {
        if let Some(doc) = current_doc {
            return doc.struct_types.as_slice();
        }
        self.struct_types_by_uri
            .get(current_uri)
            .map(Vec::as_slice)
            .unwrap_or(&[])
    }

    fn repetition_structs_for_context<'a>(
        &'a self,
        current_uri: &str,
        current_doc: Option<&'a DocumentState>,
    ) -> &'a [RepetitionStructDecl] {
        if let Some(doc) = current_doc {
            return doc.repetition_structs.as_slice();
        }
        self.repetition_structs_by_uri
            .get(current_uri)
            .map(Vec::as_slice)
            .unwrap_or(&[])
    }
}

#[derive(Debug, Clone)]
pub struct ImportedCompletionSymbol {
    pub label: String,
    pub origin: IndexedSymbol,
}

#[derive(Debug, Clone)]
pub struct MemberFieldCandidate {
    pub name: String,
    pub owner_name: String,
    pub uri: String,
    pub line: u32,
    pub col_start: u32,
    pub col_end: u32,
    pub declaration: String,
}

fn load_documents_from_roots(registry: &AsmRegistry, config: &LspConfig) -> Vec<DocumentState> {
    let mut out = Vec::new();
    for root in &config.roots {
        let path = PathBuf::from(root);
        if path.is_file() {
            if let Some(doc) = build_document_state_from_file(registry, &path) {
                out.push(doc);
            }
            continue;
        }
        if path.is_dir() {
            collect_documents_from_dir(registry, &path, &mut out);
        }
    }
    out
}

fn collect_documents_from_dir(registry: &AsmRegistry, dir: &Path, out: &mut Vec<DocumentState>) {
    let Ok(entries) = fs::read_dir(dir) else {
        return;
    };
    for entry in entries.flatten() {
        let Ok(file_type) = entry.file_type() else {
            continue;
        };
        let path = entry.path();
        if file_type.is_dir() {
            if should_skip_workspace_dir(entry.file_name().to_string_lossy().as_ref()) {
                continue;
            }
            collect_documents_from_dir(registry, &path, out);
            continue;
        }
        if !file_type.is_file() {
            continue;
        }
        if !is_source_file(&path) {
            continue;
        }
        if let Some(doc) = build_document_state_from_file(registry, &path) {
            out.push(doc);
        }
    }
}

fn is_source_file(path: &Path) -> bool {
    let ext = path
        .extension()
        .and_then(|e| e.to_str())
        .unwrap_or_default();
    libopforge::io::default_module_extensions().any(|candidate| candidate.eq_ignore_ascii_case(ext))
}

fn should_skip_workspace_dir(name: &str) -> bool {
    matches!(
        name,
        ".git" | "target" | "build" | "node_modules" | ".hg" | ".svn" | "worktrees"
    )
}

fn build_document_state_from_file(registry: &AsmRegistry, path: &Path) -> Option<DocumentState> {
    let text = fs::read_to_string(path).ok()?;
    let uri = path_to_file_uri(path);
    let mut doc = DocumentState::new(uri, Some(path.to_path_buf()), 0, text);
    doc.refresh_derived_state(registry);
    Some(doc)
}

impl WorkspaceIndex {
    fn rebuild_name_index(&mut self) {
        self.by_name.clear();
        for symbols in self.per_uri.values() {
            for symbol in symbols {
                self.by_name
                    .entry(symbol.name.to_ascii_lowercase())
                    .or_default()
                    .push(symbol.clone());
            }
        }
        for symbols in self.by_name.values_mut() {
            symbols.sort_by(|a, b| {
                a.uri
                    .cmp(&b.uri)
                    .then(a.line.cmp(&b.line))
                    .then(a.col_start.cmp(&b.col_start))
            });
        }
    }

    fn imports_for_context<'a>(
        &'a self,
        current_uri: &str,
        current_doc: Option<&'a DocumentState>,
    ) -> &'a [UseImportDecl] {
        if let Some(doc) = current_doc {
            return doc.imports.as_slice();
        }
        self.imports_by_uri
            .get(current_uri)
            .map(Vec::as_slice)
            .unwrap_or(&[])
    }

    fn rebuild_module_index(&mut self) {
        self.module_to_uris.clear();
        let uris: Vec<String> = self.per_uri.keys().cloned().collect();
        for uri in uris {
            let Some(path) = uri_to_path(&uri) else {
                continue;
            };
            let symbols = self.per_uri.get(&uri).cloned().unwrap_or_default();
            let mut module_ids: Vec<String> = symbols
                .iter()
                .filter(|symbol| matches!(symbol.kind, SymbolKind::Module))
                .map(|symbol| symbol.name.clone())
                .collect();
            if let Some(stem) = path.file_stem().and_then(|stem| stem.to_str()) {
                module_ids.push(stem.to_string());
            }
            for module_id in module_ids {
                let key = canonical_module_id(&module_id);
                self.module_to_uris
                    .entry(key)
                    .or_default()
                    .push(uri.clone());
            }
        }
        for uris in self.module_to_uris.values_mut() {
            uris.sort();
            uris.dedup();
        }
    }

    fn module_export_symbols(&self, module_id: &str) -> Vec<IndexedSymbol> {
        let Some(candidate_uris) = self.module_to_uris.get(&canonical_module_id(module_id)) else {
            return Vec::new();
        };
        let mut out = Vec::new();
        for uri in candidate_uris {
            if let Some(symbols) = self.per_uri.get(uri) {
                for symbol in symbols {
                    if !is_module_export_symbol(symbol) {
                        continue;
                    }
                    out.push(symbol.clone());
                }
            }
        }
        out.sort_by(|a, b| {
            a.uri
                .cmp(&b.uri)
                .then(a.line.cmp(&b.line))
                .then(a.col_start.cmp(&b.col_start))
        });
        dedup_indexed_symbols(out)
    }

    fn qualified_import_symbols_for_request(
        &self,
        import: &UseImportDecl,
        config: &LspConfig,
        current_uri: &str,
    ) -> Vec<IndexedSymbol> {
        let symbols =
            self.module_export_symbols_for_request(import.module_id.as_str(), config, current_uri);
        if import.selected_roots.is_empty() {
            return symbols;
        }
        symbols
            .into_iter()
            .filter(|symbol| {
                import
                    .selected_roots
                    .iter()
                    .any(|root| root.source_name.eq_ignore_ascii_case(&symbol.name))
            })
            .collect()
    }

    pub(crate) fn module_export_symbols_for_request(
        &self,
        module_id: &str,
        config: &LspConfig,
        current_uri: &str,
    ) -> Vec<IndexedSymbol> {
        let indexed = self.module_export_symbols(module_id);
        if !indexed.is_empty() {
            return indexed;
        }

        let registry = default_asm_registry();
        let mut out = Vec::new();
        for path in resolve_module_target(module_id, config, current_uri) {
            let Some(doc) = build_document_state_from_file(&registry, &path) else {
                continue;
            };
            for symbol in &doc.symbols {
                if !is_module_export_symbol_decl(symbol) {
                    continue;
                }
                out.push(IndexedSymbol {
                    name: symbol.name.clone(),
                    kind: symbol.kind.clone(),
                    uri: doc.uri.clone(),
                    line: symbol.line,
                    col_start: symbol.col_start,
                    col_end: symbol.col_end,
                    scope_path: symbol.scope_path.clone(),
                    owner_module: symbol.owner_module.clone(),
                    visibility: symbol.visibility.clone(),
                    detail: symbol.detail.clone(),
                    declaration: symbol.declaration.clone(),
                    value_excerpt: symbol.value_excerpt.clone(),
                });
            }
        }
        out.sort_by(|a, b| {
            a.uri
                .cmp(&b.uri)
                .then(a.line.cmp(&b.line))
                .then(a.col_start.cmp(&b.col_start))
        });
        dedup_indexed_symbols(out)
    }
}

pub fn local_definition_candidates(
    doc: &DocumentState,
    word: &str,
    request_line: u32,
) -> Vec<SymbolDecl> {
    local_candidates(doc, word, request_line, false, NameMatch::Exact, |symbol| {
        Some(Cow::Borrowed(symbol.scope_path.as_str()))
    })
}

pub(crate) fn local_template_candidates(
    doc: &DocumentState,
    word: &str,
    request_line: u32,
) -> Vec<SymbolDecl> {
    local_candidates(doc, word, request_line, true, NameMatch::Exact, |symbol| {
        (symbol.kind == SymbolKind::Macro).then(|| Cow::Owned(template_scope(&symbol.scope_path)))
    })
}

pub(super) fn local_templates_starting_with(
    doc: &DocumentState,
    prefix: &str,
    request_line: u32,
) -> Vec<SymbolDecl> {
    local_candidates(
        doc,
        prefix,
        request_line,
        true,
        NameMatch::Prefix,
        |symbol| {
            (symbol.kind == SymbolKind::Macro)
                .then(|| Cow::Owned(template_scope(&symbol.scope_path)))
        },
    )
}

pub(super) fn local_symbols_starting_with(
    doc: &DocumentState,
    prefix: &str,
    request_line: u32,
) -> Vec<SymbolDecl> {
    local_candidates(
        doc,
        prefix,
        request_line,
        false,
        NameMatch::Prefix,
        |symbol| Some(Cow::Borrowed(symbol.scope_path.as_str())),
    )
}

pub(super) fn scope_contains(scope: &str, enclosing: &str) -> bool {
    enclosing.is_empty()
        || scope == enclosing
        || scope
            .strip_prefix(enclosing)
            .is_some_and(|tail| tail.starts_with(" / "))
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum NameMatch {
    Exact,
    Prefix,
}

fn template_scope(path: &str) -> String {
    path.split(" / ")
        .filter(|part| part.starts_with("module:") || part.starts_with("namespace:"))
        .collect::<Vec<_>>()
        .join(" / ")
}

fn local_candidates(
    doc: &DocumentState,
    word: &str,
    request_line: u32,
    templates: bool,
    name_match: NameMatch,
    scope_of_symbol: impl Fn(&SymbolDecl) -> Option<Cow<'_, str>>,
) -> Vec<SymbolDecl> {
    let request_scope = crate::lsp::document_state::scope_path_at_line(doc, request_line);
    let request_module = request_scope
        .split(" / ")
        .find_map(|part| part.strip_prefix("module:"));
    let request_scope = if templates {
        template_scope(&request_scope)
    } else {
        request_scope.clone()
    };
    let (qualifier, leaf) = word
        .trim_start_matches('.')
        .rsplit_once('.')
        .map_or((None, word.trim_start_matches('.')), |(qualifier, leaf)| {
            (Some(qualifier), leaf)
        });
    let prefix = leaf.to_ascii_lowercase();
    let mut out: Vec<_> = doc
        .symbols
        .iter()
        .filter_map(|symbol| {
            let name = symbol.name.trim_start_matches('.');
            let matches = match name_match {
                NameMatch::Exact => name.eq_ignore_ascii_case(leaf),
                NameMatch::Prefix => name.to_ascii_lowercase().starts_with(&prefix),
            };
            if !matches {
                return None;
            }
            let scope = scope_of_symbol(symbol)?;
            let visible = if let Some(qualifier) = qualifier {
                let namespaces = scope
                    .split(" / ")
                    .filter_map(|part| part.strip_prefix("namespace:"))
                    .collect::<Vec<_>>()
                    .join(".");
                namespaces.eq_ignore_ascii_case(qualifier)
                    && symbol
                        .owner_module
                        .as_deref()
                        .is_none_or(|module| Some(module) == request_module)
            } else {
                scope_contains(&request_scope, &scope)
            };
            visible.then_some((scope.len(), symbol))
        })
        .collect();
    // Lexically nearest scope shadows declarations in outer scopes.
    if let Some(depth) = (name_match == NameMatch::Exact)
        .then(|| out.iter().map(|(depth, _)| *depth).max())
        .flatten()
    {
        out.retain(|(candidate, _)| *candidate == depth);
    }
    out.sort_by_key(|(depth, symbol)| {
        (
            Reverse(*depth),
            definition_line_rank(symbol.line, request_line),
            symbol.line,
            symbol.col_start,
        )
    });
    out.into_iter().map(|(_, symbol)| symbol.clone()).collect()
}

fn definition_line_rank(def_line: u32, request_line: u32) -> (u8, u32) {
    if def_line <= request_line {
        (0, request_line.saturating_sub(def_line))
    } else {
        (1, def_line.saturating_sub(request_line))
    }
}

pub fn resolve_module_target(word: &str, config: &LspConfig, current_uri: &str) -> Vec<PathBuf> {
    let mut results = Vec::new();
    let candidates = module_search_roots_for_request(config, current_uri);
    let registry = default_asm_registry();

    for base in &candidates {
        for extension in libopforge::io::default_module_extensions() {
            let path = base.join(format!("{word}.{extension}"));
            if path.is_file() {
                results.push(path);
            }
        }
    }

    if results.is_empty() {
        for base in &candidates {
            if base.is_file() {
                continue;
            }
            let mut docs = Vec::new();
            collect_documents_from_dir(&registry, base, &mut docs);
            for doc in docs {
                let path = doc.path.clone().unwrap_or_default();
                let has_module = doc.symbols.iter().any(|symbol| {
                    matches!(symbol.kind, SymbolKind::Module)
                        && symbol.name.eq_ignore_ascii_case(word)
                });
                if has_module && !path.as_os_str().is_empty() {
                    results.push(path);
                }
            }
            if !results.is_empty() {
                break;
            }
        }
    }

    results.sort();
    results.dedup();
    results
}

pub(crate) fn module_search_roots_for_request(
    config: &LspConfig,
    current_uri: &str,
) -> Vec<PathBuf> {
    let mut candidates: Vec<PathBuf> = configured_workspace_roots(config);
    let current_path = uri_to_path(current_uri);
    let workspace_root = current_path
        .as_deref()
        .and_then(|path| preferred_workspace_root_for_path(config, path));

    if let Some(path) = current_path.as_deref() {
        if let Some(parent) = path.parent() {
            let mut cursor = Some(parent);
            let mut added = 0usize;
            while let Some(dir) = cursor {
                if !candidates.iter().any(|candidate| candidate == dir) {
                    candidates.push(dir.to_path_buf());
                    added += 1;
                    if added >= MAX_IMPLICIT_ANCESTOR_MODULE_ROOTS {
                        break;
                    }
                }
                if workspace_root.as_ref().is_some_and(|root| dir == root) {
                    break;
                }
                cursor = dir.parent();
            }
        }
    }

    for module_path in &config.module_paths {
        let path = PathBuf::from(module_path);
        if path.is_absolute() {
            if !candidates.iter().any(|candidate| candidate == &path) {
                candidates.push(path);
            }
            continue;
        }
        if let Some(root) = workspace_root.as_ref() {
            let candidate = root.join(&path);
            if !candidates.iter().any(|existing| existing == &candidate) {
                candidates.push(candidate);
            }
        } else if let Some(current) = current_path.as_deref() {
            if let Some(parent) = current.parent() {
                let candidate = parent.join(&path);
                if !candidates.iter().any(|existing| existing == &candidate) {
                    candidates.push(candidate);
                }
            }
        }
    }

    candidates
}

fn split_qualified_symbol(word: &str) -> (Option<&str>, &str) {
    if let Some((qualifier, leaf)) = word.split_once('.') {
        if !qualifier.is_empty() && !leaf.is_empty() {
            return (Some(qualifier), leaf);
        }
    }
    (None, word)
}

fn split_qualified_prefix(prefix: &str) -> (Option<&str>, &str) {
    if let Some((qualifier, leaf)) = prefix.split_once('.') {
        if !qualifier.is_empty() {
            return (Some(qualifier), leaf);
        }
    }
    (None, prefix)
}

fn import_matches_qualifier(import: &UseImportDecl, qualifier: &str) -> bool {
    import
        .qualifier
        .as_deref()
        .is_some_and(|candidate| candidate.eq_ignore_ascii_case(qualifier))
}

fn canonical_module_id(module_id: &str) -> String {
    module_id.to_ascii_lowercase()
}

fn is_module_export_symbol(symbol: &IndexedSymbol) -> bool {
    if symbol.visibility != SymbolVisibility::Public
        || symbol
            .scope_path
            .split(" / ")
            .any(|part| part.starts_with("macro:") || part.starts_with("namespace:"))
    {
        return false;
    }
    !matches!(
        symbol.kind,
        SymbolKind::Module | SymbolKind::UseImport | SymbolKind::Section
    )
}

fn is_module_export_symbol_decl(symbol: &SymbolDecl) -> bool {
    if symbol.visibility != SymbolVisibility::Public
        || symbol
            .scope_path
            .split(" / ")
            .any(|part| part.starts_with("macro:") || part.starts_with("namespace:"))
    {
        return false;
    }
    !matches!(
        symbol.kind,
        SymbolKind::Module | SymbolKind::UseImport | SymbolKind::Section
    )
}

fn find_typed_symbol_in_set<'a>(
    symbols: &'a [TypedSymbolDecl],
    name: &str,
    request_line: u32,
) -> Option<&'a TypedSymbolDecl> {
    symbols
        .iter()
        .filter(|symbol| symbol.name.eq_ignore_ascii_case(name))
        .min_by_key(|symbol| {
            (
                definition_line_rank(symbol.line, request_line),
                symbol.line,
                symbol.col_start,
            )
        })
}

fn find_repetition_struct_in_set<'a>(
    reps: &'a [RepetitionStructDecl],
    symbol_name: &str,
    request_line: u32,
) -> Option<&'a RepetitionStructDecl> {
    reps.iter()
        .filter(|decl| decl.symbol_name.eq_ignore_ascii_case(symbol_name))
        .min_by_key(|decl| {
            (
                definition_line_rank(decl.line, request_line),
                decl.line,
                decl.col_start,
            )
        })
}

fn collect_member_fields_from_struct(
    out: &mut Vec<MemberFieldCandidate>,
    uri: &str,
    owner_name: &str,
    fields: &[StructFieldDecl],
) {
    for field in fields {
        out.push(MemberFieldCandidate {
            name: field.name.clone(),
            owner_name: owner_name.to_string(),
            uri: uri.to_string(),
            line: field.line,
            col_start: field.col_start,
            col_end: field.col_end,
            declaration: field.declaration.clone(),
        });
    }
}

fn dedup_indexed_symbols(items: Vec<IndexedSymbol>) -> Vec<IndexedSymbol> {
    let mut out = Vec::new();
    let mut seen = std::collections::HashSet::new();
    for item in items {
        let key = (
            item.name.to_ascii_lowercase(),
            item.uri.clone(),
            item.line,
            item.col_start,
        );
        if seen.insert(key) {
            out.push(item);
        }
    }
    out
}

fn dedup_member_fields(items: Vec<MemberFieldCandidate>) -> Vec<MemberFieldCandidate> {
    let mut out = Vec::new();
    let mut seen = std::collections::HashSet::new();
    for item in items {
        let key = (
            item.name.to_ascii_lowercase(),
            item.owner_name.to_ascii_lowercase(),
            item.uri.clone(),
            item.line,
            item.col_start,
        );
        if seen.insert(key) {
            out.push(item);
        }
    }
    out.sort_by(|a, b| {
        a.name
            .to_ascii_lowercase()
            .cmp(&b.name.to_ascii_lowercase())
            .then(
                a.owner_name
                    .to_ascii_lowercase()
                    .cmp(&b.owner_name.to_ascii_lowercase()),
            )
            .then(a.uri.cmp(&b.uri))
            .then(a.line.cmp(&b.line))
            .then(a.col_start.cmp(&b.col_start))
    });
    out
}

fn dedup_imported_completion(
    items: Vec<ImportedCompletionSymbol>,
) -> Vec<ImportedCompletionSymbol> {
    let mut out = Vec::new();
    let mut seen = std::collections::HashSet::new();
    for item in items {
        let key = (
            item.label.to_ascii_lowercase(),
            item.origin.uri.clone(),
            item.origin.line,
            item.origin.col_start,
        );
        if seen.insert(key) {
            out.push(item);
        }
    }
    out
}

#[cfg(test)]
mod symbol_model_regressions {
    use super::*;

    fn document(uri: &str, text: &str) -> DocumentState {
        let mut doc = DocumentState::new(uri.to_string(), None, 1, text.to_string());
        doc.refresh_derived_state(&crate::build_default_asm_registry());
        doc
    }

    #[test]
    fn assignment_and_template_declarations_select_their_names() {
        let doc = document(
            "file:///tmp/spans.asm",
            "value = 42\n.macro Put(value, extra=2)\n    .byte .value\n.endm\n",
        );
        let value = local_definition_candidates(&doc, "value", 1);
        assert_eq!((value[0].col_start, value[0].col_end), (1, 6));
        let put = local_definition_candidates(&doc, "Put", 5);
        assert_eq!((put[0].col_start, put[0].col_end), (8, 11));
        let parameter = local_definition_candidates(&doc, ".value", 3);
        assert_eq!(parameter.len(), 1);
        assert_eq!(parameter[0].line, 2);
        assert_eq!((parameter[0].col_start, parameter[0].col_end), (12, 17));
    }

    #[test]
    fn template_locals_and_namespaces_resolve_lexically() {
        let doc = document("file:///tmp/scopes.asm", ".macro Put(value)\n.endm\n.namespace Palette\nPut .macro value\n    .var child\n    .assign child = .value\n.endmacro\n    .Put 1\n.endnamespace\n    .Put 2\n    .Palette.Put 3\n");
        assert_eq!(local_definition_candidates(&doc, "Put", 8)[0].line, 4);
        assert_eq!(local_definition_candidates(&doc, "Put", 10)[0].line, 1);
        assert_eq!(
            local_definition_candidates(&doc, "Palette.Put", 11)[0].line,
            4
        );
        assert_eq!(local_definition_candidates(&doc, "child", 6)[0].line, 5);
        assert!(local_definition_candidates(&doc, "child", 10).is_empty());
    }

    #[test]
    fn structured_bindings_follow_body_lifetimes_and_parameter_spans() {
        let doc = document("file:///tmp/bindings.asm", "Test .macro value=value\n    .let stable = .value\n    .for entry in .value\n        .iflet selected = .entry\n            .splice .selected\n        .endif\n        .splice .entry\n    .endfor\n    .guardlet primary = .stable\n        .error \"missing\"\n    .endguard\n    .splice .primary\n.endmacro\n");
        let parameter = local_definition_candidates(&doc, ".value", 2);
        assert_eq!((parameter[0].col_start, parameter[0].col_end), (13, 18));
        assert!(!local_definition_candidates(&doc, ".selected", 5).is_empty());
        assert!(local_definition_candidates(&doc, ".selected", 7).is_empty());
        assert!(!local_definition_candidates(&doc, ".entry", 7).is_empty());
        assert!(local_definition_candidates(&doc, ".entry", 9).is_empty());
        assert!(!local_definition_candidates(&doc, ".stable", 12).is_empty());
        assert!(!local_definition_candidates(&doc, ".primary", 12).is_empty());
    }

    #[test]
    fn member_lookup_keeps_local_type_ownership() {
        let first = document(
            "file:///tmp/first.asm",
            "Point .struct\nx .byte ?\n.endstruct\np .var Point\n",
        );
        let second = document(
            "file:///tmp/second.asm",
            "\nPoint .struct\n\nx .word ?\n.endstruct\np .var Point\n    .word p.x\n",
        );
        let mut workspace = WorkspaceIndex::default();
        workspace.index_document(&first);
        workspace.index_document(&second);
        let fields = workspace.member_fields_for_symbol(
            &LspConfig::default(),
            &second.uri,
            Some(&second),
            7,
            "p",
        );
        assert_eq!(fields.len(), 1);
        assert_eq!(fields[0].uri, second.uri);
        assert_eq!(fields[0].line, 4);
    }

    #[test]
    fn implicit_module_exports_do_not_leak_macro_parameters_or_locals() {
        let doc = document("file:///tmp/exports.asm", "Public .macro parameter\n    .var child\n.endmacro\n.namespace Nested\nhidden = 1\n.endnamespace\nvalue = 42\n");
        let exports: Vec<_> = doc
            .symbols
            .iter()
            .filter(|symbol| is_module_export_symbol_decl(symbol))
            .map(|symbol| symbol.name.as_str())
            .collect();
        assert!(exports.contains(&"Public"));
        assert!(exports.contains(&"value"));
        assert!(!exports.contains(&"parameter"));
        assert!(!exports.contains(&"child"));
        assert!(!exports.contains(&"hidden"));
    }
}
