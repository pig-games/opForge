// SPDX-License-Identifier: GPL-3.0-or-later
//! Discovery only suggests a command. An explicit request checks the live
//! source graph and returns one versioned edit for the client to preview.
use super::*;
use crate::lsp::validation_runner::validation_builder;
use libopforge::opcore::{split_comment, SourceStatement};
use libopforge::registry::InlineLibrary;
use libopforge::SourceSyntax;

const TITLE: &str = "Expand statement in place";

fn imports(import: &UseImportDecl, declared: &str, visible: &str) -> bool {
    (import.wildcard && visible.eq_ignore_ascii_case(declared))
        || import.items.iter().any(|item| {
            item.source_name.eq_ignore_ascii_case(declared)
                && item.local_name.eq_ignore_ascii_case(visible)
        })
        || import
            .qualifier
            .as_ref()
            .is_some_and(|q| visible.eq_ignore_ascii_case(&format!("{q}.{declared}")))
}

// Replace only the original invocation. The prefix already indents row one,
// and the unmodified suffix (including any comment) follows the last row.
fn reindent_body(body: &str, indent: &str, eol: &str) -> Option<String> {
    let mut lines = body.split('\n');
    let first = lines.next()?;
    let base = &first[..first.len() - first.trim_start().len()];
    let mut replacement = first.trim().to_owned();
    for line in lines {
        replacement.push_str(eol);
        replacement.push_str(indent);
        replacement.push_str(line.strip_prefix(base)?.trim_end());
    }
    Some(replacement)
}

impl LspSession {
    fn inline_candidate(
        &self,
        doc: &DocumentState,
        index: usize,
        syntax: SourceSyntax,
    ) -> Option<(InlineLibrary, Range<usize>)> {
        let cpu = self.resolve_cpu_for_request(Some(doc), index as u32 + 1);
        let adapter = self.context.registry().source_adapter(cpu, syntax)?;
        let code = split_comment(doc.lines.get(index)?.trim_end_matches('\r')).0;
        let mut words = code.split_whitespace();
        let first = words.next()?;
        let labelled = code.starts_with(first);
        let token = if labelled { words.next()? } else { first };
        let start = token.as_ptr() as usize - code.as_ptr() as usize;
        for library in adapter.inline_libraries {
            for name in library.statements {
                if doc.imports.iter().any(|import| {
                    import.module_id.eq_ignore_ascii_case(library.module)
                        && imports(import, name, token)
                }) {
                    let scope =
                        crate::lsp::document_state::scope_path_at_line(doc, index as u32 + 1);
                    if scope.split(" / ").any(|part| part.starts_with("macro:")) {
                        return None;
                    }
                    (adapter.validator.check)(SourceStatement {
                        code,
                        keyword: start..start + token.len(),
                        declared_keyword: name,
                        labelled,
                        profile_bound: true,
                        reviewed_library: true,
                    })
                    .ok()?;
                    return Some((*library, start..code.trim_end().len()));
                }
            }
        }
        None
    }

    pub(super) fn expansion_action(
        &self,
        doc: &DocumentState,
        index: usize,
        syntax: SourceSyntax,
    ) -> Option<Value> {
        doc.path.as_ref()?;
        self.inline_candidate(doc, index, syntax)?;
        Some(json!({
            "title": TITLE, "kind": "refactor.inline",
            "command": {"title": TITLE, "command": "opforge.previewStatementExpansion",
                "arguments": [{"textDocument": {"uri": doc.uri, "version": doc.version}, "line": index}]}
        }))
    }

    pub(super) fn preview_statement(&self, params: &Value) -> Value {
        self.checked_expansion(params)
            .unwrap_or_else(|reason| json!({"disabled":{"reason":reason}}))
    }

    fn checked_expansion(&self, params: &Value) -> Result<Value, &'static str> {
        const STALE: &str = "Document changed. Request a new preview.";
        const UNSAFE: &str = "No verified, active statement at this line.";
        const INVALID: &str = "Check the document and its module paths before expanding.";
        let target = &params["textDocument"];
        let doc = self
            .documents
            .get(target["uri"].as_str().ok_or(STALE)?)
            .ok_or(STALE)?;
        if target["version"].as_i64() != Some(doc.version) {
            return Err(STALE);
        }
        let path = doc.path.as_deref().ok_or(UNSAFE)?;
        let index = usize::try_from(params["line"].as_u64().ok_or(UNSAFE)?).map_err(|_| UNSAFE)?;
        let line = doc.lines.get(index).ok_or(UNSAFE)?.trim_end_matches('\r');
        let syntax = self.source_profile(doc).ok_or(UNSAFE)?;
        let (library, span) = self.inline_candidate(doc, index, syntax).ok_or(UNSAFE)?;
        let root = overlay_root_for_active_file(&self.config, path);
        let includes = resolved_overlay_search_paths(
            &include_paths_for_source_root(&self.config, &root),
            &root,
        );
        let modules =
            crate::lsp::workspace_index::module_search_roots_for_request(&self.config, &doc.uri);
        let provider = overlay_source_provider(doc, &self.documents);
        let prepared = validation_builder(&self.config, path, &includes, &modules)
            .source_provider(provider.as_ref())
            .prepare()
            .map_err(|_| INVALID)?;
        let expansion = prepared
            .preview_statement(index as u32 + 1)
            .map_err(|_| INVALID)?
            .ok_or(UNSAFE)?;
        let source = prepared
            .source_map()
            .source_files
            .get(&expansion.definition_file)
            .ok_or(UNSAFE)?;
        if !source.iter().map(String::as_str).eq(library.source.lines()) {
            return Err("The selected definition differs from the reviewed statement library.");
        }

        let cols = utf16_columns(line, span.clone());
        let eol = if doc.lines[index].ends_with('\r')
            || (index + 1 == doc.lines.len() && index > 0 && doc.lines[index - 1].ends_with('\r'))
        {
            "\r\n"
        } else {
            "\n"
        };
        // The assembler attaches a label to the first row. Keep the physical
        // label (including its colon and spacing) outside the edit instead.
        let prefix = &line[..span.start];
        let body = if prefix.trim().is_empty() {
            expansion.replacement.as_str()
        } else {
            expansion
                .replacement
                .strip_prefix(prefix.trim_end().trim_end_matches(':'))
                .and_then(|s| s.strip_prefix(' '))
                .ok_or(UNSAFE)?
        };
        let replacement = reindent_body(body, prefix, eol).ok_or(UNSAFE)?;
        let after = format!(
            "{}{}{}",
            &line[..span.start],
            replacement,
            &line[span.end..]
        );
        Ok(json!({
            "before": line, "after": after,
            "edit": {"documentChanges": [{
                "textDocument": {"uri":doc.uri, "version":doc.version},
                "edits": [{"range":{"start":{"line":index,"character":cols.start},
                    "end":{"line":index,"character":cols.end}}, "newText":replacement}]
            }]}
        }))
    }
}
