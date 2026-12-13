// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

use std::collections::BTreeMap;

use libopforge::opcore::{split_comment, split_macro_arguments};

use super::symbol_requests::{indexed_decl, statement_opcode};
use super::*;
use crate::lsp::completion::{in_macro_scope, set_edit};
use crate::lsp::document_state::{
    scope_path_at_line, template_header, SymbolKind, TemplateParameter,
};
use crate::lsp::workspace_index::{local_templates_starting_with, scope_contains, IndexedSymbol};

#[derive(Default)]
pub(super) struct MacroCompletions {
    pub(super) items: Vec<Value>,
    pub(super) exclusive: bool,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum BindingKind {
    Scalar,
    List,
    Node,
    Mutable,
    Capture,
}

impl LspSession {
    pub(super) fn macro_completion_items(
        &self,
        doc: &DocumentState,
        source: &str,
        cursor: usize,
        context: &CompletionRequestContext<'_>,
    ) -> MacroCompletions {
        let line = context.cursor_line;
        let prefix = context.prefix;
        let columns = &context.columns;
        let start = cursor - prefix.len();
        let opcode = statement_opcode(source, line);
        let head = opcode.as_ref().map_or("", |token| token.text);
        let at_opcode = opcode
            .as_ref()
            .is_some_and(|token| token.bytes.start == start);
        let scope = scope_path_at_line(doc, line);
        let mut result = MacroCompletions::default();
        if in_macro_scope(&scope) && !at_opcode {
            let bindings = macro_bindings(doc, line, &scope);
            if let Some(member) = context.member_ctx {
                if let Some(base) = member.base_symbol.strip_prefix('.') {
                    if bindings
                        .get(&base.to_ascii_lowercase())
                        .is_some_and(|(_, kind)| {
                            matches!(
                                kind,
                                BindingKind::Node | BindingKind::Mutable | BindingKind::Capture
                            )
                        })
                    {
                        let columns = utf16_columns(source, member.field_bytes.clone());
                        for (name, detail) in [
                            ("mnemonic", "Mnemonic of the captured instruction"),
                            ("text", "Source text of the captured instruction"),
                        ] {
                            if starts_with(name, &member.field_prefix) {
                                result
                                    .items
                                    .push(item(name, 5, detail, name, line, &columns));
                            }
                        }
                        result.exclusive = true;
                        return result;
                    }
                }
            }

            let before = source[..start].trim();
            let assign_target =
                head.eq_ignore_ascii_case(".assign") && before.eq_ignore_ascii_case(head);
            let splice = head.eq_ignore_ascii_case(".splice");
            let isset = before
                .strip_suffix('(')
                .is_some_and(|base| base.trim_end().to_ascii_lowercase().ends_with(".isset"));
            if assign_target || splice || isset || prefix.starts_with('.') {
                result.exclusive = assign_target || splice || isset;
                for (name, kind) in bindings.values() {
                    if (assign_target && *kind != BindingKind::Mutable)
                        || (splice && *kind == BindingKind::Scalar)
                    {
                        continue;
                    }
                    let label = if assign_target || (isset && !prefix.starts_with('.')) {
                        name.to_string()
                    } else {
                        format!(".{name}")
                    };
                    if starts_with(&label, prefix) {
                        result
                            .items
                            .push(item(&label, 6, "Macro binding", &label, line, columns));
                    }
                }
                if result.exclusive {
                    return result;
                }
            }
        }

        let mut capture_start = false;
        if let Some(opcode) = opcode.as_ref().filter(|token| token.bytes.end <= start) {
            if let Some(name) = head.strip_prefix('.') {
                let argument_source = split_comment(&source[opcode.bytes.end..]).0;
                let before = &source[opcode.bytes.end..start];
                if let Some(params) = self.invocation_parameters(doc, line, name) {
                    let args = argument_source.trim_start();
                    let args = args.strip_prefix('(').unwrap_or(args);
                    let before = before.trim_start();
                    let before = before.strip_prefix('(').unwrap_or(before);
                    let progress = argument_progress(&params, before, args);
                    capture_start = progress.capture_start;
                    if progress.at_start && !prefix.starts_with('.') {
                        for (index, parameter) in params.iter().enumerate() {
                            if !progress.used.contains(&index)
                                && starts_with(&parameter.name, prefix)
                            {
                                let suffix = &source[cursor..];
                                let suffix = suffix.trim_start_matches(is_symbol_char).trim_start();
                                let text = if suffix.starts_with('=') {
                                    parameter.name.clone()
                                } else {
                                    format!("{}=", parameter.name)
                                };
                                let label = format!("{}=", parameter.name);
                                result.items.push(item(
                                    &label,
                                    5,
                                    "Named macro argument",
                                    &text,
                                    line,
                                    columns,
                                ));
                            }
                        }
                    }
                }
            }
        }

        if let Some(name) = prefix.strip_prefix('.') {
            if at_opcode || capture_start {
                result
                    .items
                    .extend(self.template_completions(doc, line, name).into_iter().map(
                        |(label, symbol)| {
                            let mut completion =
                                item(&label, 3, "Macro or segment", &label, line, columns);
                            completion["documentation"] = json!(symbol.declaration);
                            completion
                        },
                    ));
            }
            if !at_opcode {
                for (name, detail) in [
                    (".len", "Length or struct size"),
                    (".split", "Split a string"),
                    (".isset", "Test a macro binding for presence"),
                ] {
                    if starts_with(name, prefix)
                        && (name != ".isset"
                            || (in_macro_scope(&scope) && head.eq_ignore_ascii_case(".guard")))
                    {
                        result
                            .items
                            .push(item(name, 3, detail, name, line, columns));
                    }
                }
            }
        }
        let statement = head.eq_ignore_ascii_case(".statement")
            && source[..start].split_whitespace().nth(1).is_some();
        if starts_with("List", prefix)
            && !prefix.is_empty()
            && (statement
                || template_header(source)
                    .is_some_and(|(name, offset, _)| offset + name.len() < start))
        {
            if !statement {
                result.items.push(item(
                    "List<Instruction>",
                    25,
                    "Capture instructions for .splice",
                    "List<Instruction>",
                    line,
                    columns,
                ));
            }
            for (name, detail) in [
                ("List<byte>", "Concatenate bytes and strings"),
                ("List<word>", "Capture unsigned 16-bit literals"),
                ("List<long>", "Capture unsigned 32-bit literals"),
                ("List<expr>", "Capture expressions as written"),
            ] {
                result
                    .items
                    .push(item(name, 25, detail, name, line, columns));
            }
        }
        result
    }

    fn invocation_parameters(
        &self,
        doc: &DocumentState,
        line: u32,
        name: &str,
    ) -> Option<Vec<TemplateParameter>> {
        let target = self
            .template_symbols(doc, line, name, true)
            .into_iter()
            .next()?;
        let definition = self.document_for_uri(&target.uri)?;
        let source = definition.lines.get(target.line as usize - 1)?;
        let (_, _, parameters) = template_header(source)?;
        Some(parameters)
    }

    fn template_completions(
        &self,
        doc: &DocumentState,
        line: u32,
        prefix: &str,
    ) -> Vec<(String, IndexedSymbol)> {
        let local_label = |name: &str| match prefix.rsplit_once('.') {
            Some((qualifier, _)) => format!(".{qualifier}.{name}"),
            None => format!(".{name}"),
        };
        let mut items: Vec<_> = local_templates_starting_with(doc, prefix, line)
            .iter()
            .map(|symbol| {
                (
                    local_label(&symbol.name),
                    indexed_decl(doc.uri.clone(), symbol),
                )
            })
            .collect();
        items.extend(
            self.workspace_index
                .imported_symbols_starting_with(&self.config, &doc.uri, Some(doc), line, prefix)
                .into_iter()
                .filter(|import| import.origin.kind == SymbolKind::Macro)
                .map(|import| (format!(".{}", import.label), import.origin)),
        );
        items.extend(
            self.expanded_symbols(doc, line, |expanded, line| {
                local_templates_starting_with(expanded, prefix, line)
            })
            .into_iter()
            .map(|symbol| (local_label(&symbol.name), symbol)),
        );
        items
    }
}

fn starts_with(name: &str, prefix: &str) -> bool {
    name.get(..prefix.len())
        .is_some_and(|head| head.eq_ignore_ascii_case(prefix))
}

fn item(
    label: &str,
    kind: u32,
    detail: &str,
    text: &str,
    line: u32,
    columns: &Range<u32>,
) -> Value {
    let mut value = json!({"label": label, "kind": kind, "detail": detail});
    set_edit(&mut value, text, line, columns.clone());
    value
}

fn macro_bindings<'a>(
    doc: &'a DocumentState,
    line: u32,
    scope: &str,
) -> BTreeMap<String, (&'a str, BindingKind)> {
    let mut bindings = BTreeMap::new();
    for symbol in &doc.symbols {
        if symbol.line >= line
            || symbol.kind != SymbolKind::Assignment
            || !in_macro_scope(&symbol.scope_path)
            || !scope_contains(scope, &symbol.scope_path)
        {
            continue;
        }
        let source = &doc.lines[symbol.line as usize - 1];
        let statement = split_comment(source).0.trim();
        let (head, operand) = statement
            .split_once(char::is_whitespace)
            .unwrap_or((statement, ""));
        let operand = operand.trim();
        let equals_ref = || operand.split_once('=').map(|(_, value)| value.trim());
        let binding_kind = |value: &str| {
            value
                .strip_prefix('.')
                .and_then(|name| bindings.get(&name.to_ascii_lowercase()))
                .map(|(_, kind)| *kind)
        };
        let kind = match head.to_ascii_lowercase().as_str() {
            ".var" => BindingKind::Mutable,
            ".guardlet"
                if scope
                    .split(" / ")
                    .any(|part| part == format!("block:{}", symbol.line)) =>
            {
                continue
            }
            ".iflet" | ".guardlet" => match equals_ref().and_then(binding_kind) {
                Some(BindingKind::List) => BindingKind::List,
                Some(BindingKind::Node) => BindingKind::Node,
                _ => BindingKind::Capture,
            },
            ".let" | ".const" => match equals_ref().and_then(binding_kind) {
                Some(BindingKind::Mutable) => BindingKind::Capture,
                Some(kind) => kind,
                None => BindingKind::Scalar,
            },
            ".for" => {
                let mut words = operand.split_whitespace();
                let iterable = words
                    .nth(2)
                    .filter(|_| words.next().is_none())
                    .unwrap_or("");
                match binding_kind(iterable) {
                    Some(BindingKind::List | BindingKind::Mutable | BindingKind::Capture) => {
                        BindingKind::Node
                    }
                    _ => BindingKind::Scalar,
                }
            }
            _ => {
                let Some((_, _, parameters)) = template_header(source) else {
                    continue;
                };
                if parameters
                    .iter()
                    .any(|param| param.instruction_list && param.name == symbol.name)
                {
                    BindingKind::List
                } else {
                    BindingKind::Scalar
                }
            }
        };
        bindings.insert(
            symbol.name.to_ascii_lowercase(),
            (symbol.name.as_str(), kind),
        );
    }
    bindings
}

struct ArgumentProgress {
    used: HashSet<usize>,
    at_start: bool,
    capture_start: bool,
}

fn argument_progress(params: &[TemplateParameter], before: &str, all: &str) -> ArgumentProgress {
    let mut earlier = split_macro_arguments(before);
    let current = earlier.pop().unwrap_or_default();
    let current = current.trim();
    let find_key = |argument: &str| {
        let (key, value) = argument.split_once('=')?;
        if value.starts_with('=') {
            return None;
        }
        params
            .iter()
            .position(|param| param.name.eq_ignore_ascii_case(key.trim()))
    };
    let mut used = HashSet::new();
    let mut saw_named = false;
    for (index, argument) in earlier.iter().enumerate() {
        if let Some(slot) = find_key(argument) {
            used.insert(slot);
            saw_named = true;
        } else if !saw_named {
            used.insert(index);
        }
    }
    let body = params.iter().position(|param| param.instruction_list);
    let body_consumed = body.is_some_and(|body| used.contains(&body));
    let capture_start = body.is_some_and(|body| {
        !body_consumed
            && ((current.is_empty() && !saw_named && earlier.len() == body)
                || (current.ends_with('=') && find_key(current) == Some(body)))
    });
    for argument in split_macro_arguments(all).iter().skip(earlier.len() + 1) {
        if let Some(slot) = find_key(argument) {
            used.insert(slot);
        }
    }
    ArgumentProgress {
        used,
        at_start: current.is_empty() && !body_consumed,
        capture_start,
    }
}
