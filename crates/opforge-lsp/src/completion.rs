// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

use std::ops::Range;

use serde_json::{json, Value};

use crate::lsp::config::LspConfig;
use crate::lsp::document_state::{scope_path_at_line, DocumentState, SymbolKind};
use crate::lsp::member_context::MemberCompletionContext;
use crate::lsp::workspace_index::{local_symbols_starting_with, scope_contains, WorkspaceIndex};
use libopforge::registry::{CapabilitySnapshot, CpuType};

pub struct CompletionRequestContext<'a> {
    pub config: &'a LspConfig,
    pub current_uri: &'a str,
    pub cursor_line: u32,
    pub prefix: &'a str,
    pub columns: Range<u32>,
    pub member_columns: Option<Range<u32>>,
    pub member_ctx: Option<&'a MemberCompletionContext>,
}

pub fn completion_items(
    snapshot: &CapabilitySnapshot,
    workspace: &WorkspaceIndex,
    doc: Option<&DocumentState>,
    cpu: CpuType,
    ctx: CompletionRequestContext<'_>,
) -> Vec<Value> {
    let mut items: Vec<Value> = Vec::new();
    let prefix_lower = ctx.prefix.to_ascii_lowercase();

    let cpu_view = snapshot.view_for_cpu(cpu);
    for directive in &snapshot.directive_keywords {
        let runtime_owned = snapshot
            .cpu_views
            .values()
            .any(|view| view.runtime_directives.contains(directive));
        if runtime_owned
            && !cpu_view.is_some_and(|view| view.runtime_directives.contains(directive))
        {
            continue;
        }
        if !prefix_lower.is_empty() && !directive.starts_with(&prefix_lower) {
            continue;
        }
        items.push(json!({
            "label": directive,
            "kind": 14,
            "detail": "directive",
        }));
    }

    for alias in &snapshot.cpu_name_aliases {
        if !prefix_lower.is_empty() && !alias.starts_with(&prefix_lower) {
            continue;
        }
        items.push(json!({
            "label": alias,
            "kind": 13,
            "detail": "cpu alias",
        }));
    }

    if let Some(view) = snapshot.view_for_cpu(cpu) {
        for mnemonic in &view.mnemonics {
            if !prefix_lower.is_empty() && !mnemonic.starts_with(&prefix_lower) {
                continue;
            }
            items.push(json!({
                "label": mnemonic,
                "kind": 14,
                "detail": format!("mnemonic ({})", view.mnemonic_owner.get(mnemonic).cloned().unwrap_or_else(|| "pipeline".to_string())),
            }));
        }
        for register in &view.registers {
            if !prefix_lower.is_empty() && !register.to_ascii_lowercase().starts_with(&prefix_lower)
            {
                continue;
            }
            items.push(json!({
                "label": register,
                "kind": 6,
                "detail": "register",
            }));
        }
    }

    if let Some(member_ctx) = ctx.member_ctx {
        let field_prefix = member_ctx.field_prefix.to_ascii_lowercase();
        for field in workspace.member_fields_for_symbol(
            ctx.config,
            ctx.current_uri,
            doc,
            ctx.cursor_line,
            member_ctx.base_symbol.as_str(),
        ) {
            if !field_prefix.is_empty()
                && !field.name.to_ascii_lowercase().starts_with(&field_prefix)
            {
                continue;
            }
            let mut item = json!({
                "label": field.name,
                "kind": 5,
                "detail": format!("field of {}", field.owner_name),
                "documentation": field.declaration,
            });
            if let Some(columns) = &ctx.member_columns {
                set_edit(&mut item, &field.name, ctx.cursor_line, columns.clone());
            }
            items.push(item);
        }
    }

    if let Some(doc) = doc {
        let scope = scope_path_at_line(doc, ctx.cursor_line);
        for symbol in &doc.symbols {
            if symbol.line > ctx.cursor_line
                || (in_macro_scope(&symbol.scope_path)
                    && (symbol.kind == SymbolKind::Assignment
                        || !scope_contains(&scope, &symbol.scope_path)))
            {
                continue;
            }
            let lower = symbol.name.to_ascii_lowercase();
            if !prefix_lower.is_empty() && !lower.starts_with(&prefix_lower) {
                continue;
            }
            items.push(json!({
                "label": symbol.name,
                "kind": 6,
                "detail": format!(
                    "{} · {} · {}",
                    symbol.kind.as_str(),
                    symbol.visibility.as_str(),
                    format_scope_hint(&symbol.scope_path),
                ),
                "documentation": symbol.declaration,
            }));
        }
        if let Some((qualifier, _)) = ctx
            .prefix
            .rsplit_once('.')
            .filter(|(head, _)| !head.is_empty())
        {
            for symbol in local_symbols_starting_with(doc, ctx.prefix, ctx.cursor_line) {
                if symbol.kind == SymbolKind::Macro || in_macro_scope(&symbol.scope_path) {
                    continue;
                }
                items.push(json!({
                    "label": format!("{qualifier}.{}", symbol.name),
                    "kind": 6,
                    "detail": symbol.kind.as_str(),
                    "documentation": symbol.declaration,
                }));
            }
        }
    }

    if !ctx.prefix.is_empty() {
        for imported in workspace.imported_symbols_starting_with(
            ctx.config,
            ctx.current_uri,
            doc,
            ctx.cursor_line,
            ctx.prefix,
        ) {
            let symbol = imported.origin;
            items.push(json!({
                "label": imported.label,
                "kind": 6,
                "detail": format!(
                    "imported {} · {} · {}",
                    symbol.kind.as_str(),
                    symbol.visibility.as_str(),
                    format_scope_hint(&symbol.scope_path),
                ),
                "documentation": symbol.declaration,
            }));
        }

        for symbol in workspace.symbols_starting_with(ctx.prefix) {
            if in_macro_scope(&symbol.scope_path) {
                continue;
            }
            items.push(json!({
                "label": symbol.name,
                "kind": 6,
                "detail": format!(
                    "{} · {} · {}",
                    symbol.kind.as_str(),
                    symbol.visibility.as_str(),
                    format_scope_hint(&symbol.scope_path),
                ),
                "documentation": symbol.declaration,
            }));
        }
    }

    for item in &mut items {
        if item.get("textEdit").is_none() {
            let label = item["label"].as_str().unwrap_or_default().to_owned();
            set_edit(item, &label, ctx.cursor_line, ctx.columns.clone());
        }
    }
    items
}

pub(super) fn in_macro_scope(scope: &str) -> bool {
    scope.split(" / ").any(|part| part.starts_with("macro:"))
}

pub(super) fn set_edit(item: &mut Value, text: &str, line: u32, columns: Range<u32>) {
    item["textEdit"] = json!({
        "newText": text,
        "range": {
            "start": {"line": line - 1, "character": columns.start},
            "end": {"line": line - 1, "character": columns.end},
        },
    });
}

fn format_scope_hint(scope_path: &str) -> String {
    if scope_path.is_empty() {
        "global".to_string()
    } else {
        scope_path.to_string()
    }
}

pub(super) fn dedup_items(items: Vec<Value>) -> Vec<Value> {
    let mut seen = std::collections::HashSet::new();
    let mut out = Vec::new();
    for item in items {
        let key = item
            .get("label")
            .and_then(Value::as_str)
            .unwrap_or_default()
            .to_ascii_lowercase();
        if seen.insert(key) {
            out.push(item);
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn complete(prefix: &str, cpu_name: &str) -> Vec<Value> {
        let registry = crate::build_default_asm_registry();
        let snapshot = CapabilitySnapshot::from_registry(&registry);
        completion_items(
            &snapshot,
            &WorkspaceIndex::default(),
            None,
            registry.resolve_cpu_name(cpu_name).unwrap(),
            CompletionRequestContext {
                config: &LspConfig::default(),
                current_uri: "file:///completion.asm",
                cursor_line: 2,
                prefix,
                columns: 4..4 + prefix.len() as u32,
                member_columns: None,
                member_ctx: None,
            },
        )
    }

    #[test]
    fn documented_directives_complete_with_exact_replacement_edits() {
        let manual = include_str!("../../../documentation/opForge-reference-manual.md");
        // Check every linked spelling in the public quick reference, including aliases.
        // Section titles and numbering are editorial and can change independently.
        const START: &str = "<!-- opforge:directives:start -->";
        const END: &str = "<!-- opforge:directives:end -->";
        let (_, rest) = manual
            .split_once(START)
            .expect("reference manual is missing the opforge:directives:start marker");
        let (inventory, _) = rest
            .split_once(END)
            .expect("reference manual needs opforge:directives:end after the directive list");
        let directives = inventory
            .split("[`")
            .skip(1)
            .map(|link| {
                link.split_once("`](#")
                    .expect("expected a local directive link in the manual's quick reference")
                    .0
            })
            .collect::<Vec<_>>();
        for required in [
            ".syntax",
            ".statement",
            ".let",
            ".assign",
            ".iflet",
            ".guardlet",
            ".splice",
            ".guard",
            ".endguard",
            ".error",
            ".warning",
            ".linklib",
        ] {
            assert!(
                directives.contains(&required),
                "missing directive in manual: {required}"
            );
        }
        for directive in directives {
            let cpu = match directive {
                ".assume" | ".al" | ".as" | ".xl" | ".xs" | ".databank" | ".dbank" | ".dpage" => {
                    "65816"
                }
                ".apollo" => "68080",
                _ => "68000",
            };
            let prefix = &directive[..directive.len() - 1];
            let items = complete(prefix, cpu);
            let item = items
                .iter()
                .find(|item| item["label"] == directive)
                .unwrap_or_else(|| panic!("missing completion for {directive}"));
            assert_eq!(
                item["textEdit"],
                json!({
                    "newText": directive,
                    "range": {
                        "start": {"line": 1, "character": 4},
                        "end": {"line": 1, "character": 4 + prefix.len()},
                    },
                }),
                "replacement edit for {directive}"
            );
        }
    }

    #[test]
    fn runtime_directives_and_mnemonics_follow_cpu_context() {
        assert!(!complete("dc.", "6502")
            .iter()
            .any(|item| item["label"] == "dc.b"));
        assert!(complete(".assum", "65816")
            .iter()
            .any(|item| item["label"] == ".assume"));
        assert!(!complete(".assum", "68000")
            .iter()
            .any(|item| item["label"] == ".assume"));
        assert!(complete(".fp", "68000")
            .iter()
            .any(|item| item["label"] == ".fpu"));
        assert!(!complete(".fp", "65816")
            .iter()
            .any(|item| item["label"] == ".fpu"));
        assert!(complete("moveq", "68000")
            .iter()
            .any(|item| item["label"] == "moveq"));
        assert!(!complete("moveq", "6502")
            .iter()
            .any(|item| item["label"] == "moveq"));
        assert!(complete("lda", "6502")
            .iter()
            .any(|item| item["label"] == "lda"));
    }
}
