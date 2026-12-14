// SPDX-License-Identifier: GPL-3.0-or-later
//! Discovery only suggests a command. An explicit request checks the live
//! source graph and returns one versioned edit for the client to preview.
use super::*;
use crate::lsp::validation_runner::{validation_builder, OBJECT_NAME};
use libopforge::asm::StatementDefinition;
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

struct InlineCall {
    library: InlineLibrary,
    name: &'static str,
    span: Range<usize>,
    implicit: bool,
}

impl LspSession {
    fn inline_invocation(
        &self,
        doc: &DocumentState,
        index: usize,
        syntax: SourceSyntax,
    ) -> Option<InlineCall> {
        let cpu = self.resolve_cpu_for_request(Some(doc), index as u32 + 1);
        let adapter = self.context.registry().source_adapter(cpu, syntax)?;
        let code =
            (adapter.editor_code)(split_comment(doc.lines.get(index)?.trim_end_matches('\r')).0);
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
                    return Some(InlineCall {
                        library: *library,
                        name,
                        span: start..code.trim_end().len(),
                        implicit: false,
                    });
                }
            }
        }
        // Discovery only. A visible statement may still shadow the fallback.
        // Never infer an embedded definition from the spelling alone.
        let registry = self.context.registry();
        let family = registry.cpu_family_id(cpu)?;
        for implicit in adapter.implicit_libraries {
            let library = implicit.library;
            let aliases = registry.selected_syntax_aliases(family, syntax, library.module);
            if !(implicit.select)(code, aliases).is_some_and(|op| op.eq_ignore_ascii_case(token)) {
                continue;
            }
            let alias = aliases
                .iter()
                .find(|a| a.spelling.eq_ignore_ascii_case(token));
            let declared = alias.map_or(token, |a| a.statement);
            if let Some(name) = library
                .statements
                .iter()
                .find(|name| declared.eq_ignore_ascii_case(name))
            {
                // Instruction aliases may cover just one operand pattern.
                // Leave unrelated encodings for the ordinary assembler.
                if alias.is_some()
                    && (adapter.validator.check)(SourceStatement {
                        code,
                        keyword: start..start + token.len(),
                        declared_keyword: name,
                        labelled,
                        profile_bound: true,
                        reviewed_library: true,
                    })
                    .is_err()
                {
                    continue;
                }
                return Some(InlineCall {
                    library,
                    name,
                    span: start..code.trim_end().len(),
                    implicit: true,
                });
            }
        }
        None
    }

    fn inline_candidate(
        &self,
        doc: &DocumentState,
        index: usize,
        syntax: SourceSyntax,
    ) -> Option<InlineCall> {
        let call = self.inline_invocation(doc, index, syntax)?;
        let span = &call.span;
        let cpu = self.resolve_cpu_for_request(Some(doc), index as u32 + 1);
        let adapter = self.context.registry().source_adapter(cpu, syntax)?;
        let code =
            (adapter.editor_code)(split_comment(doc.lines.get(index)?.trim_end_matches('\r')).0);
        let token = code[span.clone()].split_whitespace().next()?;
        let scope = crate::lsp::document_state::scope_path_at_line(doc, index as u32 + 1);
        if scope.split(" / ").any(|part| part.starts_with("macro:")) {
            return None;
        }
        (adapter.validator.check)(SourceStatement {
            code,
            keyword: span.start..span.start + token.len(),
            declared_keyword: call.name,
            labelled: !code[..span.start].trim().is_empty(),
            profile_bound: true,
            reviewed_library: true,
        })
        .ok()?;
        Some(call)
    }

    pub(super) fn expansion_selection_action(
        &self,
        doc: &DocumentState,
        first: usize,
        last: usize,
        syntax: SourceSyntax,
    ) -> Option<Value> {
        doc.path.as_ref()?;
        if !(first..=last).any(|line| self.inline_invocation(doc, line, syntax).is_some()) {
            return None;
        }
        let title = if first == last {
            TITLE
        } else {
            "Expand selected statements in place"
        };
        Some(json!({"title":title,"kind":"refactor.inline",
            "command":{"title":title,"command":"opforge.previewStatementExpansion",
                "arguments":[{"textDocument":{"uri":doc.uri,"version":doc.version},
                    "range":{"start":{"line":first,"character":0},
                        "end":{"line":last,"character":doc.lines[last].trim_end_matches('\r').encode_utf16().count()}}}]}}))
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
        const INVALID: &str =
            "Check the document, module paths and statement definitions before expanding.";
        let target = &params["textDocument"];
        let doc = self
            .documents
            .get(target["uri"].as_str().ok_or(STALE)?)
            .ok_or(STALE)?;
        if target["version"].as_i64() != Some(doc.version) {
            return Err(STALE);
        }
        let path = doc.path.as_deref().ok_or(UNSAFE)?;
        let syntax = self.source_profile(doc).ok_or(UNSAFE)?;
        let batch = params["wholeFile"] == true || params.get("range").is_some();
        let (first, last) = if params["wholeFile"] == true {
            (0, doc.lines.len().saturating_sub(1))
        } else if let Some(range) = params.get("range") {
            let position = |pos: &Value| -> Result<(usize, usize), &'static str> {
                let line =
                    usize::try_from(pos["line"].as_u64().ok_or(UNSAFE)?).map_err(|_| UNSAFE)?;
                let column = usize::try_from(pos["character"].as_u64().ok_or(UNSAFE)?)
                    .map_err(|_| UNSAFE)?;
                let text = doc.lines.get(line).ok_or(UNSAFE)?.trim_end_matches('\r');
                let byte = byte_index_at_utf16_column(text, column);
                if text[..byte].encode_utf16().count() != column {
                    return Err(UNSAFE);
                }
                Ok((line, column))
            };
            let start = position(&range["start"])?;
            let end = position(&range["end"])?;
            if end < start {
                return Err(UNSAFE);
            }
            (
                start.0,
                if end.0 > start.0 && end.1 == 0 {
                    end.0 - 1
                } else {
                    end.0
                },
            )
        } else {
            let index =
                usize::try_from(params["line"].as_u64().ok_or(UNSAFE)?).map_err(|_| UNSAFE)?;
            doc.lines.get(index).ok_or(UNSAFE)?;
            (index, index)
        };
        let indices: Vec<_> = (first..=last)
            .filter(|&line| !batch || self.inline_invocation(doc, line, syntax).is_some())
            .collect();
        if indices.is_empty() {
            return Err(UNSAFE);
        }
        // Validate every selected invocation before returning any edits.
        let candidates: Vec<_> = indices
            .iter()
            .map(|&line| self.inline_candidate(doc, line, syntax).ok_or(UNSAFE))
            .collect::<Result<_, _>>()?;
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
        let mut edits = Vec::new();
        let mut replacements = Vec::new();
        let numbers: Vec<_> = indices.iter().map(|&line| line as u32 + 1).collect();
        let expansions = prepared
            .preview_statements(&numbers)
            .map_err(|_| INVALID)?
            .ok_or(UNSAFE)?;
        for ((index, call), expansion) in indices.into_iter().zip(candidates).zip(expansions) {
            let InlineCall {
                library,
                span,
                implicit,
                ..
            } = call;
            let line = doc.lines[index].trim_end_matches('\r');
            let reviewed = match (&expansion.definition, implicit) {
                (StatementDefinition::File(file), false) => prepared
                    .source_map()
                    .source_files
                    .get(file)
                    .is_some_and(|lines| {
                        lines.iter().map(String::as_str).eq(library.source.lines())
                    }),
                (StatementDefinition::Bundled(source), true) => *source == library.source,
                _ => false,
            };
            if !reviewed {
                return Err("The selected definition differs from the reviewed statement library.");
            }

            let eol = if doc.lines[index].ends_with('\r')
                || (index + 1 == doc.lines.len()
                    && index > 0
                    && doc.lines[index - 1].ends_with('\r'))
            {
                "\r\n"
            } else {
                "\n"
            };
            // The assembler attaches a label to the first row. Keep its original spelling.
            let prefix = &line[..span.start];
            let body = if prefix.trim().is_empty() {
                expansion.replacement.as_str()
            } else {
                expansion
                    .replacement
                    .trim_start()
                    .strip_prefix(prefix.trim_end().trim_end_matches(':'))
                    .and_then(|s| s.strip_prefix(' '))
                    .ok_or(UNSAFE)?
            };
            // The edit starts after any label. Subsequent lines must contain
            // indentation only, never another copy of that label.
            let indent = if prefix.trim().is_empty() {
                prefix.to_owned()
            } else {
                " ".repeat(prefix.chars().count())
            };
            // Some templates declare symbols in column one. Preserve their
            // original layout and replace the call's indentation as well.
            let (mut span, mut replacement) = if prefix.trim().is_empty()
                && body.starts_with(|c: char| !c.is_whitespace())
                && body.contains('\n')
            {
                (0..span.end, body.replace('\n', eol))
            } else {
                (span, reindent_body(body, &indent, eol).ok_or(UNSAFE)?)
            };
            // An unmarked label followed by a native directive can be
            // mistaken for a macro invocation. Assignments consume the
            // label as their name and must stay unpunctuated.
            let label = prefix.trim_end();
            if !label.is_empty() && !label.ends_with(':') && replacement.starts_with('.') {
                span.start = label.len();
                replacement = format!(":{}{}", &prefix[label.len()..], replacement);
            }
            // Keep the spacing and prose of a profile-specific trailing
            // comment, using the native comment marker.
            let tail = &split_comment(line).0[span.end..];
            if !tail.trim().is_empty() {
                let gap = tail.len() - tail.trim_start().len();
                replacement.push_str(&tail[..gap]);
                replacement.push(';');
                span.end += gap + tail[gap..].chars().next().ok_or(UNSAFE)?.len_utf8();
            }
            let cols = utf16_columns(line, span.clone());
            let after = format!(
                "{}{}{}",
                &line[..span.start],
                replacement,
                &line[span.end..]
            );
            edits.push(
                json!({"range":{"start":{"line":index,"character":cols.start},
            "end":{"line":index,"character":cols.end}},"newText":replacement}),
            );
            replacements.push((index, after));
        }
        let mut lines: Vec<_> = doc.text.split('\n').map(str::to_owned).collect();
        for (index, text) in &replacements {
            let cr = if doc.lines[*index].ends_with('\r') {
                "\r"
            } else {
                ""
            };
            lines[*index] = format!("{text}{cr}");
        }
        let updated = lines.join("\n");
        let (before, after) = if batch {
            (doc.text.as_str(), updated.as_str())
        } else {
            let (index, after) = replacements.first().ok_or(UNSAFE)?;
            (doc.lines[*index].trim_end_matches('\r'), after.as_str())
        };
        let mut result = json!({"before":before,"after":after,
            "edit":{"documentChanges":[{"textDocument":{"uri":doc.uri,"version":doc.version},"edits":edits}]}});
        if params["verifyBinary"] == true {
            if !batch {
                return Err("Binary comparison requires a selection or whole-file preview.");
            }
            // Capture every requested output in memory, including source .output
            // paths. No source-selected output can escape to the filesystem.
            let capture = |text: &str| -> Result<Vec<u8>, &'static str> {
                let mut active = doc.clone();
                active.text = text.to_owned();
                let provider = overlay_source_provider(&active, &self.documents);
                let sink = libopforge::io::MemoryOutputSink::new();
                // Relocations and exports matter for object projects. Compare the
                // entire object instead of requesting a second flat output.
                let name = if self.config.hunk_object {
                    OBJECT_NAME
                } else {
                    "/virtual/opforge-expansion-proof.bin"
                };
                let specs = [libopforge::asm::BinOutputSpec {
                    name: Some(name.into()),
                    range: None,
                }];
                let report = validation_builder(&self.config, path, &includes, &modules)
                    .source_provider(provider.as_ref())
                    .output_sink(&sink)
                    .bin_specs(if self.config.hunk_object { &[] } else { &specs })
                    .default_outputs(false)
                    .assemble()
                    .map_err(|_| INVALID)?;
                if report.error_count() != 0 {
                    return Err(INVALID);
                }
                sink.bytes(name)
                    .ok_or("Binary comparison did not produce an image.")
            };
            let original = capture(before)?;
            let expanded = capture(after)?;
            if original != expanded {
                return Err("Expanded source differs from the original binary image.");
            }
            result["binaryComparison"] = json!({"equal":true,"bytes":original.len()});
        } else {
            // Validate the pasted text in the caller's scope too. It may
            // resolve differently from the original definition-site body.
            let mut active = doc.clone();
            active.text = updated;
            let provider = overlay_source_provider(&active, &self.documents);
            let report = validation_builder(&self.config, path, &includes, &modules)
                .source_provider(provider.as_ref())
                .check()
                .map_err(|_| INVALID)?;
            if report.error_count() != 0 {
                return Err("The expanded source does not assemble in this scope.");
            }
        }
        Ok(result)
    }
}
