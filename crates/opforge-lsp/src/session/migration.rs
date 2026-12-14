// SPDX-License-Identifier: GPL-3.0-or-later
//! Explicit, buffer-local rewrites. No dependency on successful assembly.
use super::*;
use crate::validation_runner::ValidationFixit;
use libopforge::opcore::{split_comment, FileSyntax};

const TITLE: &str = "Convert selection to opForge notation";

impl LspSession {
    pub(super) fn code_actions(&self, params: &Value) -> Value {
        let wants = |kind: &str| {
            params["context"]["only"].as_array().is_none_or(|kinds| {
                kinds
                    .iter()
                    .filter_map(Value::as_str)
                    .any(|k| k == kind || kind.strip_prefix(k).is_some_and(|s| s.starts_with('.')))
            })
        };
        let mut actions = if wants("quickfix") {
            quick_fix_actions(params)
        } else {
            Vec::new()
        };
        if let Some(doc) = params["textDocument"]["uri"]
            .as_str()
            .and_then(|uri| self.documents.get(uri))
        {
            self.migration_actions(doc, &params["range"], &mut actions);
        }
        actions.retain(|a| wants(a["kind"].as_str().unwrap_or_default()));
        Value::Array(actions)
    }

    // Statements match opcode prefixes before source adaptation. A selection
    // can also be an include whose caller supplies a definition. Be conservative
    // across the indexed workspace, including unsaved edits and import aliases.
    fn possible_template_call(&self, doc: &DocumentState, token: &str) -> bool {
        use crate::lsp::document_state::SymbolKind;
        token.char_indices().any(|(i, c)| {
            let prefix = &token[..i + c.len_utf8()];
            self.workspace_index.symbols_named(prefix).iter().any(|s| {
                s.kind == SymbolKind::Statement || (prefix == token && s.kind == SymbolKind::Macro)
            }) || doc
                .imports
                .iter()
                .flat_map(|import| &import.items)
                .any(|item| item.local_name.eq_ignore_ascii_case(prefix))
        })
    }

    pub(super) fn source_profile(&self, doc: &DocumentState) -> Option<libopforge::SourceSyntax> {
        let mut profile = FileSyntax::new(self.config.default_syntax);
        for line in &doc.lines {
            profile.consume(line).ok()?;
        }
        (profile.syntax() != Default::default()).then_some(profile.syntax())
    }

    fn migration_actions(&self, doc: &DocumentState, range: &Value, out: &mut Vec<Value>) {
        let position = |pos: &Value| {
            let index = usize::try_from(pos["line"].as_u64()?).ok()?;
            let column = usize::try_from(pos["character"].as_u64()?).ok()?;
            let line = doc.lines.get(index)?.trim_end_matches('\r');
            let byte = byte_index_at_utf16_column(line, column);
            (line[..byte].encode_utf16().count() == column).then_some((index, column))
        };
        let (Some(start), Some(end)) = (position(&range["start"]), position(&range["end"])) else {
            return;
        };
        if end < start {
            return;
        }
        let last = if end.0 > start.0 && end.1 == 0 {
            end.0 - 1
        } else {
            end.0
        };
        let Some(syntax) = self.source_profile(doc) else {
            return;
        };
        let expansion = if start.0 == last {
            self.expansion_action(doc, start.0, syntax)
        } else {
            self.expansion_selection_action(doc, start.0, last, syntax)
        };
        if let Some(action) = expansion {
            out.push(action);
            // A checked expansion and a token-only notation fix can coexist.
        }
        let mut edits = Vec::new();
        let mut fixes = Vec::new();
        let blocked = |index: usize, reason: &str| {
            json!({
                "title": TITLE, "kind": "refactor.rewrite",
                "disabled": {"reason": format!("Line {}: {}", index + 1, reason)}
            })
        };
        for index in start.0..=last {
            let line = doc.lines[index].trim_end_matches('\r');
            if split_comment(line).0.trim().is_empty() {
                continue;
            }
            let number = index as u32 + 1;
            let cpu = self.resolve_cpu_for_request(Some(doc), number);
            let Some(adapter) = self.context.registry().source_adapter(cpu, syntax) else {
                return;
            };
            let change = match (adapter.scan)(line) {
                Ok(Some(change)) => change,
                Ok(None) => continue,
                Err(issue) => {
                    out.push(blocked(index, issue.reason()));
                    return;
                }
            };
            if self.possible_template_call(doc, &line[change.token.clone()]) {
                out.push(blocked(index, "Possible user-defined statement, macro or import. Check the definition before converting."));
                return;
            }
            if let Some((target, reason)) = change.local_include() {
                let Some(mut path) = doc
                    .path
                    .as_deref()
                    .and_then(Path::parent)
                    .map(Path::to_owned)
                else {
                    return;
                };
                let symlink = target.split('/').any(|part| {
                    path.push(part);
                    path.is_symlink()
                });
                if symlink
                    || !(path.is_file() || self.documents.contains_key(&path_to_file_uri(&path)))
                {
                    out.push(blocked(index, reason));
                    return;
                }
            }
            let cols = utf16_columns(line, change.token.clone());
            edits.push(json!({
                "range": { "start": {"line": index, "character": cols.start},
                           "end": {"line": index, "character": cols.end} },
                "newText": change.replacement
            }));
            if start.0 == last {
                let file = doc.path.as_ref().map(|p| p.to_string_lossy().into_owned());
                let mut fix = ValidationFixit::from(&change.fixit(file, number));
                fix.col_start = Some(cols.start + 1);
                fix.col_end = Some(cols.end + 1);
                fixes.push(fix);
            }
        }
        if edits.is_empty() {
            return;
        }
        let edit = json!({"documentChanges": [{
            "textDocument": {"uri": doc.uri, "version": doc.version}, "edits": edits
        }]});
        if start.0 == last {
            let fix = &fixes[0];
            let message = format!("Use {} in opForge notation", fix.replacement);
            let hint = ValidationDiagnostic {
                code: "source-notation".into(),
                severity: "hint".into(),
                message: message.clone(),
                file: fix.file.clone(),
                line: fix.line,
                col_start: fix.col_start,
                col_end: fix.col_end,
                fixits: fixes,
            };
            out.push(json!({"title": message, "kind": "quickfix",
                "diagnostics": diagnostics_for_uri(&doc.uri, &[hint]), "edit": edit}));
        }
        if start != end {
            out.push(json!({"title": TITLE, "kind": "refactor.rewrite", "edit": edit}));
        }
    }
}
