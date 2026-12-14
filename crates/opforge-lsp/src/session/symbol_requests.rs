// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

use std::borrow::Cow;
use std::fmt;
use std::io;

use libopforge::opcore::{PreprocessFileLoader, Preprocessor};
use serde_json::Map;

use super::*;
use crate::lsp::definition::definition_locations;
use crate::lsp::document_state::{scope_path_at_line, Linkage, SymbolDecl, SymbolKind};
use crate::lsp::hover::{hover_response, indexed_symbol_hover, HoverRequestContext};
use crate::lsp::member_context::member_lookup_context;
use crate::lsp::workspace_index::{
    local_definition_candidates, local_template_candidates, IndexedSymbol,
};

pub(super) struct SymbolToken<'a> {
    pub(super) text: &'a str,
    pub(super) bytes: Range<usize>,
}

impl SymbolToken<'_> {
    fn leaf(&self) -> &str {
        self.text.rsplit('.').next().unwrap_or(self.text)
    }

    fn columns(&self, source: &str, leaf_only: bool) -> Range<u32> {
        let start = if leaf_only {
            self.bytes.end - self.leaf().len()
        } else {
            self.bytes.start
        };
        utf16_column(source, start)..utf16_column(source, self.bytes.end)
    }
}

struct IncludeLookup {
    open_paths: HashMap<PathBuf, PathBuf>,
    paths: Vec<PathBuf>,
    allowed_roots: Vec<PathBuf>,
    provider: Arc<dyn SourceProvider>,
}

impl IncludeLookup {
    fn resolve(&self, from: &Path, target: &str) -> Option<PathBuf> {
        let resolved = resolve_overlay_include_target(
            from,
            target,
            &self.paths,
            self.provider.as_ref(),
            |path| {
                let canonical = fs::canonicalize(path).ok();
                let candidate = canonical.as_deref().unwrap_or(path);
                self.allowed_roots
                    .iter()
                    .any(|root| candidate.starts_with(root))
            },
        )?;
        // Authorize by canonical identity, navigate by the editor's URI.
        Some(self.open_paths.get(&resolved).cloned().unwrap_or(resolved))
    }
}

impl fmt::Debug for IncludeLookup {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("IncludeLookup")
            .field("paths", &self.paths)
            .finish_non_exhaustive()
    }
}

impl PreprocessFileLoader for IncludeLookup {
    fn read_to_string(&self, path: &Path) -> io::Result<String> {
        self.provider.read_string(path)
    }

    fn read_bytes(&self, path: &Path) -> io::Result<Vec<u8>> {
        self.provider.read_bytes(path)
    }

    fn is_file(&self, path: &Path) -> bool {
        self.provider.is_file(path).unwrap_or(false)
    }

    fn canonicalize(&self, path: &Path) -> io::Result<PathBuf> {
        fs::canonicalize(path).or_else(|_| self.provider.canonicalize(path))
    }
}

impl LspSession {
    pub(super) fn handle_hover(&self, params: &Value) -> Value {
        let Some((doc, line, source, character)) = self.document_position(params) else {
            return Value::Null;
        };
        let Some(cursor) = code_cursor_at(source, character) else {
            return Value::Null;
        };
        let token = self.reference_token_at(doc, line, source, cursor);
        if let Some(token) = token.as_ref() {
            if let Some(symbol) = self
                .template_call_symbols(doc, line, source, token, true)
                .first()
            {
                let mut hover = indexed_symbol_hover(symbol, &doc.uri);
                hover["range"] = lsp_range(line, token.columns(source, false));
                return hover;
            }
        }

        let receiver = token
            .as_ref()
            .and_then(|token| self.member_receiver_at(doc, line, source, token, cursor));
        let (word, member) = if let Some(receiver) = &receiver {
            (Cow::Borrowed(receiver.text), None)
        } else {
            (
                Cow::Owned(token_word_at(source, cursor)),
                member_lookup_context(source, cursor),
            )
        };
        let mut hover = hover_response(
            self.context.snapshot(),
            &self.workspace_index,
            Some(doc),
            self.resolve_cpu_for_request(Some(doc), line),
            HoverRequestContext {
                config: &self.config,
                current_uri: &doc.uri,
                request_line: line,
                word: &word,
                member_ctx: member.as_ref(),
            },
        )
        .unwrap_or(Value::Null);
        if let Some(receiver) = receiver.filter(|_| !hover.is_null()) {
            hover["range"] = lsp_range(line, receiver.columns(source, false));
        }
        hover
    }

    pub(super) fn handle_definition(&self, params: &Value) -> Value {
        let Some((doc, line, source, character)) = self.document_position(params) else {
            return json!([]);
        };
        let cursor = byte_index_at_utf16_column(source, character);
        if let Some(target) = self.include_target(doc, line, source, self.source_profile(doc)) {
            let on_filename = non_code_ranges(source).first().is_some_and(|range| {
                range.contains(&cursor)
                    && matches!(source.as_bytes().get(range.start), Some(b'"' | b'\''))
            });
            if on_filename {
                let found = self
                    .include_lookup(doc)
                    .and_then(|lookup| lookup.resolve(doc.path.as_deref()?, &target));
                return found.map_or_else(
                    || json!([]),
                    |path| json!([{"uri": path_to_file_uri(&path), "range": lsp_range(1, 0..0)}]),
                );
            }
        }
        let Some(cursor) = code_cursor_at(source, character) else {
            return json!([]);
        };
        let Some(token) = self.reference_token_at(doc, line, source, cursor) else {
            return json!([]);
        };

        if let Some(target) = self
            .source_import_item_at(doc, line, source, &token)
            .or_else(|| self.template_parameter_at_argument(doc, line, source, &token))
        {
            return json!([symbol_location(&target)]);
        }
        let templates = self.template_call_symbols(doc, line, source, &token, true);
        if !templates.is_empty() {
            let mut seen = HashSet::new();
            return Value::Array(
                templates
                    .iter()
                    .filter(|symbol| {
                        seen.insert((&symbol.uri, symbol.line, symbol.col_start, symbol.col_end))
                    })
                    .map(symbol_location)
                    .collect(),
            );
        }
        let receiver = self.member_receiver_at(doc, line, source, &token, cursor);
        let (word, member) = if let Some(receiver) = &receiver {
            (receiver.text, None)
        } else {
            (token.text, member_lookup_context(source, cursor))
        };
        if member.is_none() {
            if let Some(locations) = self.external_locations(doc, line, word) {
                return locations;
            }
        }
        let definitions = definition_locations(
            &self.config,
            &self.workspace_index,
            Some(doc),
            &doc.uri,
            line,
            word,
            member.as_ref(),
        );
        // Keep member and module lookups from the editor model. A textual include
        // is needed before falling back to an arbitrary workspace name.
        if member.is_none()
            && local_definition_candidates(doc, word, line).is_empty()
            && self.imported_symbols(doc, word).is_empty()
        {
            if let Some(target) = self.included_symbol(doc, word) {
                return json!([symbol_location(&target)]);
            }
        }
        Value::Array(definitions)
    }

    pub(super) fn handle_references(&self, params: &Value) -> Value {
        let Some((target, _, _, _)) = self.requested_symbol(params) else {
            return json!([]);
        };
        let include_declaration = params
            .pointer("/context/includeDeclaration")
            .and_then(Value::as_bool)
            .unwrap_or(true);
        let mut locations = Vec::new();
        self.visit_symbol_uses(&target, |uri, line, source, token, _| {
            let columns = token.columns(source, true);
            if include_declaration
                || uri != target.uri
                || line != target.line
                || columns.start + 1 != target.col_start
            {
                locations.push(json!({"uri": uri, "range": lsp_range(line, columns)}));
            }
        });
        Value::Array(locations)
    }

    pub(super) fn handle_prepare_rename(&self, params: &Value) -> Value {
        let Some((target, line, source, token)) = self.requested_symbol(params) else {
            return Value::Null;
        };
        json!({
            "range": lsp_range(line, token.columns(source, true)),
            "placeholder": target.name,
        })
    }

    pub(super) fn handle_rename(&self, params: &Value) -> Result<Value, (i64, String)> {
        let Some(new_name) = params.get("newName").and_then(Value::as_str) else {
            return Err((-32602, "missing rename newName".to_string()));
        };
        if !is_valid_rename_identifier(new_name) {
            return Err((-32602, "invalid rename identifier".to_string()));
        }
        let Some((target, _, _, _)) = self.requested_symbol(params) else {
            return Ok(Value::Null);
        };
        let mut changes = Map::new();
        self.visit_symbol_uses(&target, |uri, line, source, token, preserve_alias| {
            // An explicit selective alias remains the name used by its callers.
            let leaf = token.leaf();
            if preserve_alias || !leaf.eq_ignore_ascii_case(&target.name) || leaf == new_name {
                return;
            }
            let leaf_only = token.text.starts_with('.');
            let replacement = if leaf_only {
                new_name.to_owned()
            } else {
                let prefix = &token.text[..token.text.len() - leaf.len()];
                format!("{prefix}{new_name}")
            };
            let edit = json!({
                "range": lsp_range(line, token.columns(source, leaf_only)),
                "newText": replacement,
            });
            if let Value::Array(edits) = changes.entry(uri.to_owned()).or_insert_with(|| json!([]))
            {
                edits.push(edit);
            }
        });
        Ok(if changes.is_empty() {
            Value::Null
        } else {
            json!({"changes": changes})
        })
    }

    fn document_position(&self, params: &Value) -> Option<(&DocumentState, u32, &str, usize)> {
        let uri = params.pointer("/textDocument/uri")?.as_str()?;
        let line = params
            .pointer("/position/line")
            .and_then(Value::as_u64)
            .unwrap_or(0) as u32;
        let column = params
            .pointer("/position/character")
            .and_then(Value::as_u64)
            .unwrap_or(0);
        let doc = self.documents.get(uri)?;
        let source = doc.lines.get(line as usize)?;
        Some((doc, line + 1, source, column as usize))
    }

    fn requested_symbol(
        &self,
        params: &Value,
    ) -> Option<(IndexedSymbol, u32, &str, SymbolToken<'_>)> {
        let (doc, line, source, character) = self.document_position(params)?;
        let cursor = code_cursor_at(source, character)?;
        let token = self.reference_token_at(doc, line, source, cursor)?;
        let target = self.resolve_symbol(doc, line, source, &token)?;
        Some((target, line, source, token))
    }

    fn resolve_symbol(
        &self,
        doc: &DocumentState,
        line: u32,
        source: &str,
        token: &SymbolToken<'_>,
    ) -> Option<IndexedSymbol> {
        if let Some(target) = self
            .source_import_item_at(doc, line, source, token)
            .or_else(|| self.template_parameter_at_argument(doc, line, source, token))
        {
            return Some(target);
        }
        let column = token.columns(source, false).start + 1;
        if let Some(decl) = doc.symbols.iter().find(|decl| {
            decl.line == line && decl.col_start == column && decl.kind != SymbolKind::UseImport
        }) {
            return Some(indexed_decl(doc.uri.clone(), decl));
        }
        if let Some(template) = self
            .template_call_symbols(doc, line, source, token, false)
            .into_iter()
            .next()
        {
            return Some(template);
        }
        local_definition_candidates(doc, token.text, line)
            .into_iter()
            .find(|decl| !matches!(decl.kind, SymbolKind::UseImport | SymbolKind::Macro))
            .map(|decl| indexed_decl(doc.uri.clone(), &decl))
            .or_else(|| {
                let mut imports = self.imported_symbols(doc, token.text).into_iter();
                let target = imports.next()?;
                imports.next().is_none().then_some(target)
            })
            .or_else(|| self.included_symbol(doc, token.text))
    }

    fn visit_symbol_uses(
        &self,
        target: &IndexedSymbol,
        mut visit: impl FnMut(&str, u32, &str, &SymbolToken<'_>, bool),
    ) {
        let mut uris = self.workspace_index.document_uris();
        if !uris.contains(&target.uri) {
            uris.push(target.uri.clone());
            uris.sort();
        }
        let name = target.name.to_ascii_lowercase();
        for uri in uris {
            let Some(doc) = self.document_with_symbol(&uri, &name) else {
                continue;
            };
            let aliases: Vec<_> = doc
                .imports
                .iter()
                .flat_map(|import| &import.items)
                .filter(|item| item.source_name.eq_ignore_ascii_case(&target.name))
                .collect();
            for (index, line) in doc.lines.iter().enumerate() {
                let lower = line.to_ascii_lowercase();
                if !lower.contains(&name)
                    && !aliases
                        .iter()
                        .any(|alias| lower.contains(&alias.local_name.to_ascii_lowercase()))
                {
                    continue;
                }
                let line_number = index as u32 + 1;
                for token in symbol_tokens(line).map(|token| {
                    self.macro_receiver(&doc, line_number, &token)
                        .unwrap_or(token)
                }) {
                    let leaf = token.leaf();
                    if !leaf.eq_ignore_ascii_case(&target.name)
                        && !aliases
                            .iter()
                            .any(|alias| leaf.eq_ignore_ascii_case(&alias.local_name))
                    {
                        continue;
                    }
                    if self
                        .resolve_symbol(&doc, line_number, line, &token)
                        .is_some_and(|resolved| {
                            resolved.uri == target.uri
                                && resolved.line == target.line
                                && resolved.col_start == target.col_start
                        })
                    {
                        let is_declaration = uri == target.uri
                            && line_number == target.line
                            && token.columns(line, false).start + 1 == target.col_start;
                        let preserve_alias = !is_declaration
                            && !token.text.trim_start_matches('.').contains('.')
                            && aliases.iter().any(|alias| {
                                alias.explicitly_aliased
                                    && leaf.eq_ignore_ascii_case(&alias.local_name)
                            })
                            && self
                                .source_import_item_at(&doc, line_number, line, &token)
                                .is_none();
                        visit(&uri, line_number, line, &token, preserve_alias);
                    }
                }
            }
        }
    }

    fn reference_token_at<'a>(
        &self,
        doc: &DocumentState,
        line: u32,
        source: &'a str,
        cursor: usize,
    ) -> Option<SymbolToken<'a>> {
        let token = symbol_token_at(source, cursor)?;
        Some(
            self.macro_receiver(doc, line, &token)
                .filter(|receiver| receiver.bytes.contains(&cursor))
                .unwrap_or(token),
        )
    }

    fn member_receiver_at<'a>(
        &self,
        doc: &DocumentState,
        line: u32,
        source: &str,
        token: &SymbolToken<'a>,
        cursor: usize,
    ) -> Option<SymbolToken<'a>> {
        let (base, _) = token.text.rsplit_once('.')?;
        let end = token.bytes.start + base.len();
        if cursor >= end {
            return None;
        }
        let member = member_lookup_context(source, end + 1)?;
        // A dotted module import or mnemonic can look like a field access.
        // Resolve the receiver on its own only when the field is known.
        self.workspace_index
            .member_fields_for_symbol(&self.config, &doc.uri, Some(doc), line, &member.base_symbol)
            .iter()
            .any(|field| field.name.eq_ignore_ascii_case(&member.field_name))
            .then_some(SymbolToken {
                text: base,
                bytes: token.bytes.start..end,
            })
    }

    fn macro_receiver<'a>(
        &self,
        doc: &DocumentState,
        line: u32,
        token: &SymbolToken<'a>,
    ) -> Option<SymbolToken<'a>> {
        let cut = token.text.strip_prefix('.')?.find('.')? + 1;
        let receiver = &token.text[..cut];
        let binding = local_definition_candidates(doc, receiver, line)
            .into_iter()
            .next()?;
        is_macro_binding(&binding).then(|| SymbolToken {
            text: receiver,
            bytes: token.bytes.start..token.bytes.start + cut,
        })
    }

    fn template_parameter_at_argument(
        &self,
        doc: &DocumentState,
        line: u32,
        source: &str,
        token: &SymbolToken<'_>,
    ) -> Option<IndexedSymbol> {
        let tail = source[token.bytes.end..].trim_start().strip_prefix('=')?;
        if tail.starts_with('=') || token.text.contains('.') {
            return None;
        }
        let template = symbol_tokens(source)
            .take_while(|previous| previous.bytes.start < token.bytes.start)
            .filter(|previous| previous.text.starts_with('.'))
            .filter_map(|previous| {
                self.template_call_symbols(doc, line, source, &previous, false)
                    .into_iter()
                    .next()
            })
            .last()?;
        let definition_doc = self.document_for_uri(&template.uri)?;
        let param = definition_doc.symbols.iter().find(|symbol| {
            symbol.line == template.line
                && symbol.col_start > template.col_end
                && symbol.kind == SymbolKind::Assignment
                && symbol.name.eq_ignore_ascii_case(token.text)
        })?;
        Some(indexed_decl(definition_doc.uri.clone(), param))
    }

    fn template_call_symbols(
        &self,
        doc: &DocumentState,
        line: u32,
        source: &str,
        token: &SymbolToken<'_>,
        follow_includes: bool,
    ) -> Vec<IndexedSymbol> {
        let Some(name) = token.text.strip_prefix('.').filter(|name| !name.is_empty()) else {
            return Vec::new();
        };
        if source[token.bytes.end..].starts_with('@') {
            return Vec::new();
        }
        let Some(opcode) = statement_opcode(source, line) else {
            return Vec::new();
        };
        let lookup = |name| self.template_symbols(doc, line, name, follow_includes);
        if opcode.bytes.start == token.bytes.start {
            return lookup(name);
        }
        let before = source[..token.bytes.start].trim_end();
        let initial_argument = before.len() == opcode.bytes.end;
        let capture_position = before.ends_with(['=', ',', '(']);
        if (initial_argument || capture_position)
            && !local_definition_candidates(doc, token.text, line)
                .first()
                .is_some_and(is_macro_binding)
            && opcode
                .text
                .strip_prefix('.')
                .is_some_and(|head| !lookup(head).is_empty())
        {
            return lookup(name);
        }
        Vec::new()
    }

    pub(super) fn template_symbols(
        &self,
        doc: &DocumentState,
        line: u32,
        name: &str,
        follow_includes: bool,
    ) -> Vec<IndexedSymbol> {
        let locals = local_template_candidates(doc, name, line);
        if !locals.is_empty() {
            return locals
                .iter()
                .map(|decl| indexed_decl(doc.uri.clone(), decl))
                .collect();
        }
        let imports: Vec<_> = self
            .imported_symbols(doc, name)
            .into_iter()
            .filter(|symbol| symbol.kind == SymbolKind::Macro)
            .collect();
        if imports.is_empty() && follow_includes {
            return self.included_templates(doc, line, name);
        }
        imports
    }

    fn included_templates(
        &self,
        doc: &DocumentState,
        request_line: u32,
        name: &str,
    ) -> Vec<IndexedSymbol> {
        let is_directive = self
            .context
            .snapshot()
            .directive_keywords
            .iter()
            .any(|keyword| {
                keyword
                    .strip_prefix('.')
                    .is_some_and(|directive| directive.eq_ignore_ascii_case(name))
            });
        if is_directive {
            return Vec::new();
        }
        self.expanded_symbols(doc, request_line, |expanded, line| {
            local_template_candidates(expanded, name, line)
        })
    }

    pub(super) fn expanded_symbols(
        &self,
        doc: &DocumentState,
        request_line: u32,
        collect: impl FnOnce(&DocumentState, u32) -> Vec<SymbolDecl>,
    ) -> Vec<IndexedSymbol> {
        if !doc
            .lines
            .iter()
            .any(|line| parse_include_target_from_source_line(line).is_some())
        {
            return Vec::new();
        }
        let Some(path) = doc.path.as_ref() else {
            return Vec::new();
        };
        let Some(lookup) = self.include_lookup(doc) else {
            return Vec::new();
        };

        // Preserve the active textual include order, scope, and physical locations.
        let mut preprocessor = Preprocessor::new();
        preprocessor.default_syntax = self.config.default_syntax;
        if let Some(parent) = path.parent() {
            preprocessor.add_include_root(parent.to_path_buf());
        }
        for root in &lookup.paths {
            preprocessor.add_include_root(root.clone());
        }
        for define in &self.config.defines {
            let (name, value) = define.split_once('=').unwrap_or((define, "1"));
            preprocessor.define(name, value);
        }
        let file = path.to_string_lossy();
        // A later missing include in an editing buffer can leave earlier definitions usable.
        let _ = preprocessor.process_file_with_loader(&file, &lookup);
        let origins = preprocessor.origins();
        let Some(expanded_line) = origins.iter().position(|origin| {
            origin.file.as_deref() == Some(file.as_ref()) && origin.line == request_line
        }) else {
            return Vec::new();
        };
        let mut expanded = DocumentState::new(
            doc.uri.clone(),
            None,
            doc.version,
            preprocessor.lines().join("\n"),
        );
        expanded.refresh_derived_state(self.context.registry());
        collect(&expanded, expanded_line as u32 + 1)
            .into_iter()
            .filter_map(|mut decl| {
                let origin = origins.get(decl.line as usize - 1)?;
                let original = Path::new(origin.file.as_deref()?);
                let canonical = lookup
                    .canonicalize(original)
                    .unwrap_or_else(|_| original.to_path_buf());
                decl.line = origin.line;
                Some(indexed_decl(path_to_file_uri(&canonical), &decl))
            })
            .collect()
    }

    fn source_import_item_at(
        &self,
        doc: &DocumentState,
        line: u32,
        source: &str,
        token: &SymbolToken<'_>,
    ) -> Option<IndexedSymbol> {
        if !doc.imports.iter().any(|import| import.line == line) {
            return None;
        }
        let LineAst::Use(import) = editor_parse_line(source, line).ok()? else {
            return None;
        };
        let item = import.items.iter().find(|item| {
            item.span.col_start.saturating_sub(1) == token.bytes.start
                && item.name.eq_ignore_ascii_case(token.text)
        })?;
        let mut matches = self
            .workspace_index
            .module_export_symbols_for_request(&import.module_id, &self.config, &doc.uri)
            .into_iter()
            .filter(|symbol| symbol.name.eq_ignore_ascii_case(&item.name));
        let target = matches.next()?;
        matches.next().is_none().then_some(target)
    }

    fn imported_symbols(&self, doc: &DocumentState, word: &str) -> Vec<IndexedSymbol> {
        self.workspace_index
            .imported_symbols_named(&self.config, &doc.uri, Some(doc), word)
    }

    fn include_lookup(&self, doc: &DocumentState) -> Option<IncludeLookup> {
        let active_path = doc.path.as_ref()?;
        let source_root = overlay_root_for_active_file(&self.config, active_path);
        let paths = resolved_overlay_search_paths(
            &include_paths_for_source_root(&self.config, &source_root),
            &source_root,
        );
        let provider = overlay_source_provider(doc, &self.documents);
        let allowed_roots = std::iter::once(active_path.parent()?)
            .chain(paths.iter().map(PathBuf::as_path))
            .filter_map(|root| {
                fs::canonicalize(root)
                    .or_else(|_| provider.canonicalize(root))
                    .ok()
            })
            .collect();
        let open_paths = self
            .documents
            .values()
            .filter_map(|doc| {
                let path = doc.path.as_ref()?;
                Some((provider.canonicalize(path).ok()?, path.clone()))
            })
            .collect();
        Some(IncludeLookup {
            open_paths,
            paths,
            allowed_roots,
            provider,
        })
    }

    fn external_locations(&self, doc: &DocumentState, line: u32, word: &str) -> Option<Value> {
        if doc.bindings.is_empty() {
            return None;
        }
        let scope = scope_path_at_line(doc, line);
        let module = scope.split(" / ").find_map(|s| s.strip_prefix("module:"));
        let mut candidates = doc.bindings.iter().filter(|b| {
            b.module.as_deref() == module && matches!(b.kind, Linkage::External { .. })
        });
        let Some(binding) = candidates.clone().find(|b| b.name == word) else {
            // Do not fall through to case-folded workspace lookup for a
            // misspelled external name.
            return candidates
                .any(|b| b.name.eq_ignore_ascii_case(word))
                .then(|| json!([]));
        };
        if let Linkage::External {
            allow_absolute: true,
        } = binding.kind
        {
            if let Some(local) = local_definition_candidates(doc, word, line)
                .into_iter()
                .find(|s| s.name == word && s.kind == SymbolKind::Assignment)
            {
                return Some(json!([symbol_location(&indexed_decl(
                    doc.uri.clone(),
                    &local
                ))]));
            }
            if let Some(target) = self.find_included_symbol(doc, word, true) {
                return Some(json!([symbol_location(&target)]));
            }
        }
        // A matching private label in an unrelated file is not a provider.
        let mut targets = Vec::new();
        for symbol in self.workspace_index.symbols_named(word) {
            if symbol.kind != SymbolKind::Label || symbol.name != word || symbol.uri == doc.uri {
                continue;
            }
            if self.document_for_uri(&symbol.uri).is_some_and(|provider| {
                provider.bindings.iter().any(|b| {
                    b.kind == Linkage::Export && b.name == word && b.module == symbol.owner_module
                })
            }) {
                targets.push(symbol_location(&symbol));
            }
        }
        if targets.is_empty() && line != binding.line {
            let start = binding.column;
            let end = start + word.encode_utf16().count() as u32;
            targets.push(json!({"uri":doc.uri,"range":lsp_range(binding.line,start..end)}));
        }
        Some(Value::Array(targets))
    }

    fn include_target(
        &self,
        doc: &DocumentState,
        line: u32,
        source: &str,
        syntax: Option<libopforge::SourceSyntax>,
    ) -> Option<String> {
        parse_include_target_from_source_line(source).or_else(|| {
            let syntax = syntax?;
            let cpu = self.resolve_cpu_for_request(Some(doc), line);
            let adapter = self.context.registry().source_adapter(cpu, syntax)?;
            (adapter.include_target)(source)
        })
    }

    fn included_symbol(&self, doc: &DocumentState, word: &str) -> Option<IndexedSymbol> {
        self.find_included_symbol(doc, word, false)
    }

    fn find_included_symbol(
        &self,
        doc: &DocumentState,
        word: &str,
        exact: bool,
    ) -> Option<IndexedSymbol> {
        if word.starts_with('.') {
            return None;
        }
        let lookup = self.include_lookup(doc)?;
        let mut visited = HashSet::from([doc.path.as_ref()?.clone()]);
        let mut queue = vec![Cow::Borrowed(doc)];
        while let Some(including) = queue.pop() {
            let including_path = including.path.as_ref()?;
            let syntax = self.source_profile(&including);
            for target in
                including.lines.iter().enumerate().filter_map(|(i, line)| {
                    self.include_target(&including, i as u32 + 1, line, syntax)
                })
            {
                let Some(path) = lookup.resolve(including_path, &target) else {
                    continue;
                };
                if !visited.insert(path.clone()) {
                    continue;
                }
                let Some(included) = self.document_for_uri(&path_to_file_uri(&path)) else {
                    continue;
                };
                if let Some(decl) = local_definition_candidates(&included, word, u32::MAX)
                    .iter()
                    .find(|s| {
                        !exact
                            || s.name == word
                                && matches!(s.kind, SymbolKind::Label | SymbolKind::Assignment)
                    })
                {
                    return Some(indexed_decl(included.uri.clone(), decl));
                }
                queue.push(included);
            }
        }
        None
    }

    pub(super) fn document_for_uri(&self, uri: &str) -> Option<Cow<'_, DocumentState>> {
        self.load_document(uri, |_| true)
    }

    fn document_with_symbol(&self, uri: &str, name: &str) -> Option<Cow<'_, DocumentState>> {
        self.load_document(uri, |text| text.to_ascii_lowercase().contains(name))
    }

    fn load_document(
        &self,
        uri: &str,
        relevant: impl Fn(&str) -> bool,
    ) -> Option<Cow<'_, DocumentState>> {
        if let Some(doc) = self.documents.get(uri) {
            return relevant(&doc.text).then_some(Cow::Borrowed(doc));
        }
        let path = uri_to_path(uri)?;
        let text = fs::read_to_string(&path).ok()?;
        if !relevant(&text) {
            return None;
        }
        let mut doc = DocumentState::new(uri.to_owned(), Some(path), 0, text);
        doc.refresh_derived_state(self.context.registry());
        Some(Cow::Owned(doc))
    }
}

fn is_macro_binding(symbol: &SymbolDecl) -> bool {
    symbol.kind == SymbolKind::Assignment
        && symbol
            .scope_path
            .split(" / ")
            .any(|part| part.starts_with("macro:"))
}

pub(super) fn indexed_decl(uri: String, decl: &SymbolDecl) -> IndexedSymbol {
    IndexedSymbol {
        name: decl.name.clone(),
        kind: decl.kind.clone(),
        uri,
        line: decl.line,
        col_start: decl.col_start,
        col_end: decl.col_end,
        scope_path: decl.scope_path.clone(),
        owner_module: decl.owner_module.clone(),
        visibility: decl.visibility.clone(),
        detail: decl.detail.clone(),
        declaration: decl.declaration.clone(),
        value_excerpt: decl.value_excerpt.clone(),
    }
}

fn symbol_location(symbol: &IndexedSymbol) -> Value {
    json!({
        "uri": symbol.uri,
        "range": lsp_range(symbol.line, symbol.col_start - 1..symbol.col_end - 1),
    })
}

fn lsp_range(line: u32, columns: Range<u32>) -> Value {
    json!({
        "start": {"line": line - 1, "character": columns.start},
        "end": {"line": line - 1, "character": columns.end},
    })
}

fn utf16_column(source: &str, byte: usize) -> u32 {
    source[..byte].encode_utf16().count() as u32
}

fn symbol_tokens(source: &str) -> impl Iterator<Item = SymbolToken<'_>> {
    let skip = non_code_ranges(source);
    let bytes = source.as_bytes();
    let mut index = 0;
    std::iter::from_fn(move || {
        while index < bytes.len()
            && (!is_symbol_char(bytes[index] as char)
                || skip.iter().any(|range| range.contains(&index)))
        {
            index += 1;
        }
        let start = index;
        while index < bytes.len() && is_symbol_char(bytes[index] as char) {
            index += 1;
        }
        (start < index).then(|| SymbolToken {
            text: &source[start..index],
            bytes: start..index,
        })
    })
}

fn symbol_token_at(source: &str, cursor: usize) -> Option<SymbolToken<'_>> {
    symbol_tokens(source).find(|token| {
        token.bytes.contains(&cursor) || (token.bytes.end == cursor && cursor == source.len())
    })
}

pub(super) fn statement_opcode(source: &str, line: u32) -> Option<SymbolToken<'_>> {
    let mut tokens = symbol_tokens(source);
    let first = tokens.next()?;
    if first.text.starts_with('.') && source[..first.bytes.start].trim().is_empty() {
        return Some(first);
    }
    let LineAst::Statement(statement) = editor_parse_line(source, line).ok()? else {
        return None;
    };
    let label = statement.label?;
    let mnemonic = statement.mnemonic?;
    let second = tokens.next()?;
    (first.text.eq_ignore_ascii_case(&label.name) && second.text.eq_ignore_ascii_case(&mnemonic))
        .then_some(second)
}
