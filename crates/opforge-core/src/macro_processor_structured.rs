// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

use super::macro_processor_args_subst::{is_valid_ident, parse_label};
use super::{MacroError, MacroProcessor};
use std::collections::HashMap;
use types::source_map::{SourceOrigin, StructuredScopeAction, StructuredValueRef};

#[derive(Debug, Clone)]
pub(super) struct InstructionList {
    nodes: Vec<InstructionNode>,
}

#[derive(Debug, Clone)]
struct InstructionNode {
    mnemonic: String,
    lines: Vec<String>,
    origins: Vec<SourceOrigin>,
}

#[derive(Debug, Clone)]
pub(super) struct StructuredIteration {
    lines: Vec<String>,
    origins: Vec<SourceOrigin>,
    parameters: HashMap<String, String>,
    scopes: Vec<LocalBindings>,
    variable: String,
}

fn local_token(id: usize) -> String {
    format!("$<opforge:local:{id}>")
}
fn parse_local_token(token: &str) -> Option<usize> {
    token
        .strip_prefix("$<opforge:local:")?
        .strip_suffix('>')?
        .parse()
        .ok()
}

fn list_token(index: usize) -> String {
    format!("$<opforge:list:{index}>")
}
fn node_token(list: usize, node: usize) -> String {
    format!("$<opforge:node:{list}:{node}>")
}
fn directive(line: &str) -> String {
    crate::preprocess::parse_asm_directive_name(line).unwrap_or_default()
}
fn quoted(text: &str) -> String {
    format!("\"{}\"", text.replace('\\', "\\\\").replace('"', "\\\""))
}

impl MacroProcessor {
    /// Store immediate source nodes without executing or expanding their contents.
    pub(super) fn capture_instruction_list(
        &mut self,
        lines: Vec<String>,
        origins: Vec<SourceOrigin>,
    ) -> Result<String, MacroError> {
        if lines.len() == 1 {
            if let Some(index) = parse_list_token(lines[0].trim()) {
                if self.structured_lists.get(index).is_some() {
                    return Ok(list_token(index));
                }
            }
        }
        let mut nodes = Vec::new();
        let mut index = 0;
        while index < lines.len() {
            let (code, _) = crate::text_utils::split_comment(&lines[index]);
            if code.trim().is_empty() {
                index += 1;
                continue;
            }
            let start = index;
            if self.instruction_block_delta(code, index as u32 + 1)? == 1 {
                index += self.instruction_block_len(&lines[index..], index as u32 + 1)?;
            } else {
                index += 1;
            }
            let (code, _) = crate::text_utils::split_comment(&lines[start]);
            let mnemonic = statement_code(code)
                .split_whitespace()
                .next()
                .unwrap_or_default()
                .trim_start_matches('.')
                .to_string();
            nodes.push(InstructionNode {
                mnemonic,
                lines: lines[start..index].to_vec(),
                origins: origins[start..index].to_vec(),
            });
        }
        let token = list_token(self.structured_lists.len());
        self.structured_lists.push(InstructionList { nodes });
        Ok(token)
    }

    pub(super) fn splice_instruction_list(
        &self,
        code: &str,
    ) -> Result<Option<(Vec<String>, Vec<SourceOrigin>)>, MacroError> {
        let trimmed = code.trim();
        let Some((head, value)) = trimmed.split_once(char::is_whitespace) else {
            return Ok(None);
        };
        if !head.eq_ignore_ascii_case(".splice") {
            return Ok(None);
        }
        let value = value.trim().trim_start_matches('.');
        if let Some(index) = parse_list_token(value) {
            if let Some(list) = self.structured_lists.get(index) {
                return Ok(Some(scope_splice(
                    list_token(index),
                    list.nodes.iter().flat_map(|n| n.lines.clone()).collect(),
                    list.nodes.iter().flat_map(|n| n.origins.clone()).collect(),
                )));
            }
        }
        if let Some((list, index)) = parse_node_token(value) {
            if let Some(node) = self
                .structured_lists
                .get(list)
                .and_then(|l| l.nodes.get(index))
            {
                return Ok(Some(scope_splice(
                    list_token(list),
                    node.lines.clone(),
                    node.origins.clone(),
                )));
            }
        }
        Err(MacroError::new(
            ".splice expects a captured instruction list or node",
            None,
            None,
        ))
    }

    fn new_structured_local(&mut self) -> usize {
        let slot = self.next_structured_local;
        self.next_structured_local += 1;
        slot
    }

    fn structured_value_ref(
        &self,
        value: &str,
        line: u32,
        scopes: &[LocalBindings],
    ) -> Result<StructuredValueRef, MacroError> {
        if let Some(binding) = value
            .strip_prefix('.')
            .and_then(|name| local_binding(name, scopes))
        {
            return Ok(match binding {
                LocalBinding::Capture(handle) => StructuredValueRef::Capture(handle.clone()),
                LocalBinding::Slot { id, .. } => StructuredValueRef::Local(*id),
            });
        }
        let list = parse_list_token(value).and_then(|index| self.structured_lists.get(index));
        let node = parse_node_token(value)
            .and_then(|(list, index)| self.structured_lists.get(list)?.nodes.get(index));
        if list.is_some() || node.is_some() {
            return Ok(StructuredValueRef::Capture(value.to_string()));
        }
        Err(MacroError::new(
            "Expected a captured instruction list or node",
            Some(line),
            Some(1),
        ))
    }

    fn bind_structured_local(
        &mut self,
        declaration: &str,
        line: u32,
        parameters: &HashMap<String, String>,
        scopes: &mut [LocalBindings],
        writable: bool,
    ) -> Result<Option<StructuredScopeAction>, MacroError> {
        let directive = if writable { ".var" } else { ".let" };
        let (name, initializer) = declaration
            .split_once('=')
            .map_or((declaration.trim(), None), |(name, value)| {
                (name.trim(), Some(value.trim()))
            });
        if !writable && initializer.is_none() {
            return Err(MacroError::new(
                ".let requires an initializer",
                Some(line),
                Some(1),
            ));
        }
        let name = binding_name(name, line, parameters, scopes.last().unwrap())?;
        let initializer = initializer
            .map(|value| self.structured_value_ref(value, line, scopes))
            .transpose()
            .map_err(|_| {
                MacroError::new(
                    format!("{directive} expects a captured instruction list or node"),
                    Some(line),
                    Some(1),
                )
            })?;
        let (binding, action) = match (writable, initializer) {
            (false, Some(StructuredValueRef::Capture(handle))) => {
                (LocalBinding::Capture(handle), None)
            }
            (_, initializer) => {
                let id = self.new_structured_local();
                let action = initializer.map_or(StructuredScopeAction::ClearLocal(id), |value| {
                    StructuredScopeAction::SetLocal(id, value)
                });
                (LocalBinding::Slot { id, writable }, Some(action))
            }
        };
        scopes.last_mut().unwrap().insert(name, binding);
        Ok(action)
    }

    fn inspect_structured_line(&self, line: &str, scopes: &[LocalBindings]) -> String {
        let (code, _) = crate::text_utils::split_comment(line);
        let head = statement_code(code);
        let statement_end = head
            .find(|ch: char| !ch.is_ascii_alphanumeric() && !matches!(ch, '.' | '_' | '$'))
            .unwrap_or(head.len());
        let mut operand_start = code.len() - head.len() + statement_end;
        if head[..statement_end].eq_ignore_ascii_case(".for")
            && code[operand_start..]
                .split_whitespace()
                .nth(1)
                .is_some_and(|word| word.eq_ignore_ascii_case("in"))
        {
            // Preserve a named loop's variable while resolving its iterable.
            let rest = code[operand_start..].trim_start();
            operand_start =
                code.len() - rest.len() + rest.find(char::is_whitespace).unwrap_or(rest.len());
        }
        let (head, operands) = line.split_at(operand_start);
        let operands = rewrite_code_tokens(operands, |token| {
            if let Some(value) = local_value(token, scopes) {
                return Some(value.to_string());
            }
            if let Some(inner) = token
                .strip_prefix(".len(")
                .and_then(|s| s.strip_suffix(')'))
            {
                let inner = inner.trim();
                if let Some(LocalBinding::Slot { id, .. }) = inner
                    .strip_prefix('.')
                    .and_then(|name| local_binding(name, scopes))
                {
                    return Some(format!(".len({})", local_token(*id)));
                }
                let handle = local_value(inner, scopes).unwrap_or(inner);
                let list = self.structured_lists.get(parse_list_token(handle)?)?;
                return Some(list.nodes.len().to_string());
            }
            if let Some((handle, member)) = token.rsplit_once('.') {
                if let Some(LocalBinding::Slot { id, .. }) = handle
                    .strip_prefix('.')
                    .and_then(|name| local_binding(name, scopes))
                {
                    return Some(format!("{}.{member}", local_token(*id)));
                }
                let handle = local_value(handle, scopes).unwrap_or(handle);
                if let Some((list, index)) = parse_node_token(handle) {
                    let node = self.structured_lists.get(list)?.nodes.get(index)?;
                    let (code, _) = crate::text_utils::split_comment(&node.lines[0]);
                    return match member {
                        "text" => Some(quoted(code.trim())),
                        "mnemonic" => Some(quoted(&node.mnemonic)),
                        _ => None,
                    };
                }
            }
            None
        });
        format!("{head}{operands}")
    }

    /// Resolve inspection against the capture slots selected by this traversal.
    pub fn inspect_runtime_structured_line(
        &self,
        source: &str,
        locals: &HashMap<usize, String>,
        sizing: bool,
    ) -> Result<String, MacroError> {
        let mut missing = false;
        let source = rewrite_code_tokens(source, |token| {
            let (reference, suffix) = if let Some(inner) = token
                .strip_prefix(".len(")
                .and_then(|s| s.strip_suffix(')'))
            {
                (inner, None)
            } else if let Some((reference, member)) = token.rsplit_once('.') {
                (reference, Some(member))
            } else {
                return None;
            };
            let id = parse_local_token(reference)?;
            let Some(handle) = locals.get(&id) else {
                missing = true;
                return Some(if suffix.is_some() {
                    quoted("")
                } else {
                    "0".into()
                });
            };
            Some(match suffix {
                Some(member) => format!("{handle}.{member}"),
                None => format!(".len({handle})"),
            })
        });
        if missing && !sizing {
            return Err(MacroError::new(
                "Structured macro local is unset",
                None,
                None,
            ));
        }
        Ok(self.inspect_structured_line(&source, &[]))
    }

    /// Lower a selected list's loop with the lexical bindings saved at its opener.
    pub fn expand_runtime_structured_iteration(
        &mut self,
        body: usize,
        handle: &str,
    ) -> Result<(Vec<String>, Vec<SourceOrigin>), MacroError> {
        let iteration = self
            .structured_iterations
            .get(body)
            .cloned()
            .ok_or_else(|| MacroError::new("Missing structured iteration body", None, None))?;
        let list = parse_list_token(handle)
            .and_then(|index| {
                self.structured_lists
                    .get(index)
                    .map(|list| (index, list.nodes.len()))
            })
            .ok_or_else(|| {
                MacroError::new(".for expects a captured instruction list", None, None)
            })?;
        let mut scopes = iteration.scopes;
        let mut lines = Vec::new();
        let mut origins = Vec::new();
        for node in 0..list.1 {
            scopes.push(HashMap::from([(
                iteration.variable.clone(),
                LocalBinding::Capture(node_token(list.0, node)),
            )]));
            let (body, body_origins) = self.lower_structured_body(
                &iteration.lines,
                &iteration.origins,
                &iteration.parameters,
                &mut scopes,
            )?;
            scopes.pop();
            lines.extend(body);
            origins.extend(body_origins);
        }
        Ok((lines, origins))
    }

    /// Lower structured iteration to ordinary active source. Splices remain lazy:
    /// runtime conditional traversal decides whether their contents are executed.
    pub(super) fn expand_structured_body(
        &mut self,
        lines: &[String],
        origins: &[SourceOrigin],
        parameters: &HashMap<String, String>,
    ) -> Result<(Vec<String>, Vec<SourceOrigin>), MacroError> {
        self.lower_structured_body(lines, origins, parameters, &mut vec![HashMap::new()])
    }

    fn lower_structured_body(
        &mut self,
        lines: &[String],
        origins: &[SourceOrigin],
        parameters: &HashMap<String, String>,
        scopes: &mut Vec<LocalBindings>,
    ) -> Result<(Vec<String>, Vec<SourceOrigin>), MacroError> {
        let base_depth = scopes.len();
        let mut guard_bindings: Vec<(usize, String, LocalBinding)> = Vec::new();
        let mut out = Vec::new();
        let mut out_origins = Vec::new();
        let mut index = 0;
        while index < lines.len() {
            let source = &lines[index];
            let kind = directive(source);
            match kind.as_str() {
                "ELSE" | "ELSEIF" | "CASE" | "DEFAULT" if scopes.len() > base_depth => {
                    scopes.last_mut().unwrap().clear();
                }
                "ENDIF" | "ENDMATCH" | "ENDGUARD" if scopes.len() > base_depth => {
                    let depth = scopes.len();
                    scopes.pop();
                    if kind == "ENDGUARD"
                        && guard_bindings
                            .last()
                            .is_some_and(|(level, ..)| *level == depth)
                    {
                        let (_, name, binding) = guard_bindings.pop().unwrap();
                        scopes.last_mut().unwrap().insert(name, binding);
                    }
                }
                _ => {}
            }
            let (code, _) = crate::text_utils::split_comment(source);
            let statement = code.trim();
            let (head, rest) = statement
                .split_once(char::is_whitespace)
                .unwrap_or((statement, ""));
            let origin = &origins[index];
            let writable = head.eq_ignore_ascii_case(".var");
            if writable || head.eq_ignore_ascii_case(".let") {
                if let Some(action) =
                    self.bind_structured_local(rest, origin.line, parameters, scopes, writable)?
                {
                    out.push(String::new());
                    out_origins.push(origin.clone().with_structured_scope(action));
                }
                index += 1;
                continue;
            }
            let guardlet = head.eq_ignore_ascii_case(".guardlet");
            if guardlet || head.eq_ignore_ascii_case(".iflet") {
                let (name, value) = rest.split_once('=').ok_or_else(|| {
                    MacroError::new(
                        format!("Expected {head} name = .value"),
                        Some(origin.line),
                        Some(1),
                    )
                })?;
                let value = self.structured_value_ref(value.trim(), origin.line, scopes)?;
                let mut branch = HashMap::new();
                let destination = if guardlet {
                    scopes.last().unwrap()
                } else {
                    &branch
                };
                let name = binding_name(name.trim(), origin.line, parameters, destination)?;
                let slot = self.new_structured_local();
                let binding = match &value {
                    StructuredValueRef::Capture(handle) => LocalBinding::Capture(handle.clone()),
                    StructuredValueRef::Local(_) => LocalBinding::Slot {
                        id: slot,
                        writable: false,
                    },
                };
                if guardlet {
                    guard_bindings.push((scopes.len() + 1, name, binding));
                } else {
                    branch.insert(name, binding);
                }
                scopes.push(branch);
                out.push(head.to_ascii_lowercase());
                out_origins.push(origin.clone().with_structured_scope(
                    StructuredScopeAction::BindLocal {
                        slot,
                        value,
                        when_present: !guardlet,
                    },
                ));
                index += 1;
                continue;
            }
            if head.eq_ignore_ascii_case(".guard") {
                if let Some((predicate, name)) = rest.trim().split_once('(') {
                    if predicate.trim_end().eq_ignore_ascii_case(".isset") {
                        let name = name
                            .strip_suffix(')')
                            .ok_or_else(|| {
                                MacroError::new("Expected .isset(name)", Some(origin.line), Some(1))
                            })?
                            .trim()
                            .trim_start_matches('.');
                        // A dotted formal can already be replaced by its capture
                        // token. A bare formal still needs the named argument.
                        let value = if parse_list_token(name).is_some()
                            || parse_node_token(name).is_some()
                        {
                            self.structured_value_ref(name, origin.line, scopes)
                        } else if let Some(argument) = parameters
                            .get(&name.to_ascii_uppercase())
                            .filter(|_| local_binding(name, scopes).is_none())
                        {
                            self.structured_value_ref(argument, origin.line, scopes)
                        } else {
                            self.structured_value_ref(&format!(".{name}"), origin.line, scopes)
                        }?;
                        scopes.push(HashMap::new());
                        out.push(".guard".to_string());
                        out_origins.push(
                            origin
                                .clone()
                                .with_structured_scope(StructuredScopeAction::GuardPresent(value)),
                        );
                        index += 1;
                        continue;
                    }
                }
            }
            if head.eq_ignore_ascii_case(".assign") {
                let (name, value) = rest.split_once('=').ok_or_else(|| {
                    MacroError::new("Expected .assign name = .value", Some(origin.line), Some(1))
                })?;
                let local = local_binding(name.trim(), scopes).ok_or_else(|| {
                    MacroError::new(
                        ".assign requires a declared structured macro local",
                        Some(origin.line),
                        Some(1),
                    )
                })?;
                let LocalBinding::Slot { id, writable: true } = *local else {
                    return Err(MacroError::new(
                        "Cannot assign to an immutable structured macro local",
                        Some(origin.line),
                        Some(1),
                    ));
                };
                let value = self.structured_value_ref(value.trim(), origin.line, scopes)?;
                out.push(String::new());
                out_origins.push(
                    origin
                        .clone()
                        .with_structured_scope(StructuredScopeAction::SetLocal(id, value)),
                );
                index += 1;
                continue;
            }
            if head.eq_ignore_ascii_case(".splice") {
                let reference = rest.trim();
                if !reference.starts_with('.') && !reference.starts_with("$<opforge:") {
                    return Err(MacroError::new(
                        "Expected .splice .name",
                        Some(origin.line),
                        Some(1),
                    ));
                }
                if let Some(local) =
                    local_binding(reference.strip_prefix('.').unwrap_or(reference), scopes)
                {
                    match local {
                        LocalBinding::Capture(handle) => {
                            out.push(format!(".splice {handle}"));
                            out_origins.push(origin.clone());
                        }
                        LocalBinding::Slot { id, .. } => {
                            out.push(source.clone());
                            out_origins.push(
                                origin
                                    .clone()
                                    .with_structured_scope(StructuredScopeAction::SpliceLocal(*id)),
                            );
                        }
                    }
                    index += 1;
                    continue;
                }
            }

            let line = self.inspect_structured_line(source, scopes);
            let (code, _) = crate::text_utils::split_comment(&line);
            let words: Vec<_> = code.split_whitespace().collect();
            let structured = if words.len() == 4
                && words[0].eq_ignore_ascii_case(".for")
                && words[2].eq_ignore_ascii_case("in")
            {
                parse_list_token(words[3])
                    .and_then(|i| self.structured_lists.get(i).map(|l| (i, l, words[1])))
            } else {
                None
            };
            let dynamic_iteration = if words.len() == 4
                && words[0].eq_ignore_ascii_case(".for")
                && words[2].eq_ignore_ascii_case("in")
            {
                words[3]
                    .strip_prefix('.')
                    .and_then(|name| local_binding(name, scopes))
                    .and_then(|binding| match binding {
                        LocalBinding::Slot { id, .. } => Some((*id, words[1])),
                        LocalBinding::Capture(_) => None,
                    })
            } else {
                None
            };
            if structured.is_some() || dynamic_iteration.is_some() {
                let mut end = index + 1;
                let mut nesting = 1;
                while end < lines.len() {
                    match directive(&lines[end]).as_str() {
                        "FOR" | "BFOR" => nesting += 1,
                        "ENDFOR" => nesting -= 1,
                        _ => {}
                    }
                    if nesting == 0 {
                        break;
                    }
                    end += 1;
                }
                if end == lines.len() {
                    return Err(MacroError::new(
                        "Missing .endfor for instruction list iteration",
                        None,
                        None,
                    ));
                }
                if let Some((slot, variable)) = dynamic_iteration {
                    let body = self.structured_iterations.len();
                    self.structured_iterations.push(StructuredIteration {
                        lines: lines[index + 1..end].to_vec(),
                        origins: origins[index + 1..end].to_vec(),
                        parameters: parameters.clone(),
                        scopes: scopes.clone(),
                        variable: variable.trim_start_matches('.').to_ascii_uppercase(),
                    });
                    out.push(".splice".into());
                    out_origins.push(
                        origin
                            .clone()
                            .with_structured_scope(StructuredScopeAction::IterateLocal {
                                slot,
                                body,
                            }),
                    );
                    index = end + 1;
                    continue;
                }
                let (list_index, list, variable) = structured.unwrap();
                let node_count = list.nodes.len();
                let variable = variable.trim_start_matches('.').to_ascii_uppercase();
                for node_index in 0..node_count {
                    scopes.push(HashMap::from([(
                        variable.clone(),
                        LocalBinding::Capture(node_token(list_index, node_index)),
                    )]));
                    let (nested, nested_origins) = self.lower_structured_body(
                        &lines[index + 1..end],
                        &origins[index + 1..end],
                        parameters,
                        scopes,
                    )?;
                    scopes.pop();
                    out.extend(nested);
                    out_origins.extend(nested_origins);
                }
                index = end + 1;
            } else {
                if matches!(kind.as_str(), "IF" | "IFDEF" | "IFNDEF" | "MATCH" | "GUARD") {
                    scopes.push(HashMap::new());
                }
                let runtime_inspection = line.contains("$<opforge:local:");
                out.push(line);
                out_origins.push(if runtime_inspection {
                    origins[index]
                        .clone()
                        .with_structured_scope(StructuredScopeAction::InspectLine)
                } else {
                    origins[index].clone()
                });
                index += 1;
            }
        }
        if !guard_bindings.is_empty() {
            return Err(MacroError::new(
                "Missing .endguard for .guardlet",
                None,
                None,
            ));
        }
        scopes.truncate(base_depth);
        Ok((out, out_origins))
    }
}

#[derive(Debug, Clone)]
enum LocalBinding {
    Capture(String),
    Slot { id: usize, writable: bool },
}

type LocalBindings = HashMap<String, LocalBinding>;

fn binding_name(
    name: &str,
    line: u32,
    parameters: &HashMap<String, String>,
    locals: &LocalBindings,
) -> Result<String, MacroError> {
    if !name.is_ascii() || !is_valid_ident(name) {
        return Err(MacroError::new(
            "Expected a local name without a leading dot",
            Some(line),
            Some(1),
        ));
    }
    let key = name.to_ascii_uppercase();
    if parameters.contains_key(&key) || locals.contains_key(&key) {
        return Err(MacroError::new(
            ".let name is already bound in this scope",
            Some(line),
            Some(1),
        ));
    }
    Ok(key)
}

fn local_binding<'a>(name: &str, scopes: &'a [LocalBindings]) -> Option<&'a LocalBinding> {
    let name = name
        .strip_prefix('{')
        .and_then(|name| name.strip_suffix('}'))
        .unwrap_or(name);
    let key = name.to_ascii_uppercase();
    scopes.iter().rev().find_map(|scope| scope.get(&key))
}

fn local_value<'a>(reference: &str, scopes: &'a [LocalBindings]) -> Option<&'a str> {
    match local_binding(reference.strip_prefix('.')?, scopes)? {
        LocalBinding::Capture(handle) => Some(handle),
        LocalBinding::Slot { .. } => None,
    }
}

fn statement_code(code: &str) -> &str {
    let (label, offset, indent) = parse_label(code);
    let first = code
        .trim_start()
        .split_whitespace()
        .next()
        .unwrap_or_default();
    if label.is_some() && (indent.is_empty() || first.ends_with(':')) {
        code[offset..].trim_start()
    } else {
        code.trim_start()
    }
}

fn scope_splice(
    key: String,
    mut lines: Vec<String>,
    mut origins: Vec<SourceOrigin>,
) -> (Vec<String>, Vec<SourceOrigin>) {
    let origin = origins
        .first()
        .cloned()
        .unwrap_or_else(|| SourceOrigin::new(None, 1));
    lines.insert(0, String::new());
    origins.insert(
        0,
        origin
            .clone()
            .with_structured_scope(StructuredScopeAction::Enter(key)),
    );
    lines.push(String::new());
    origins.push(origin.with_structured_scope(StructuredScopeAction::Leave));
    (lines, origins)
}

fn parse_list_token(value: &str) -> Option<usize> {
    value
        .strip_prefix("$<opforge:list:")?
        .strip_suffix('>')?
        .parse()
        .ok()
}
fn parse_node_token(value: &str) -> Option<(usize, usize)> {
    let (list, node) = value
        .strip_prefix("$<opforge:node:")?
        .strip_suffix('>')?
        .split_once(':')?;
    Some((list.parse().ok()?, node.parse().ok()?))
}

// Rewrite semantic tokens only, preserving literals and comments byte-for-byte.
fn rewrite_code_tokens(line: &str, mut rewrite: impl FnMut(&str) -> Option<String>) -> String {
    let (code, comment) = crate::text_utils::split_comment(line);
    let mut out = String::new();
    let mut index = 0;
    let bytes = code.as_bytes();
    while index < bytes.len() {
        let start = index;
        if matches!(bytes[index], b'\'' | b'"') {
            let quote = bytes[index];
            index += 1;
            while index < bytes.len() {
                if bytes[index] == b'\\' {
                    index = (index + 2).min(bytes.len());
                    continue;
                }
                let end = bytes[index] == quote;
                index += 1;
                if end {
                    break;
                }
            }
        } else if code[index..].starts_with(".len(") {
            index = code[index..]
                .find(')')
                .map(|n| index + n + 1)
                .unwrap_or(bytes.len());
        } else if code[index..].starts_with("$<opforge:") {
            index = code[index..]
                .find('>')
                .map(|n| index + n + 1)
                .unwrap_or(bytes.len());
            while index < bytes.len()
                && (bytes[index].is_ascii_alphanumeric()
                    || matches!(bytes[index], b'.' | b'_' | b'$'))
            {
                index += 1;
            }
        } else if bytes[index] == b'.' || bytes[index].is_ascii_alphabetic() {
            index += 1;
            if code[start..].starts_with(".{") {
                if let Some(end) = code[index..].find('}') {
                    index += end + 1;
                }
            }
            while index < bytes.len()
                && (bytes[index].is_ascii_alphanumeric()
                    || matches!(bytes[index], b'.' | b'_' | b'$'))
            {
                index += 1;
            }
        } else {
            index += code[index..].chars().next().unwrap().len_utf8();
        }
        let token = &code[start..index];
        out.push_str(&rewrite(token).unwrap_or_else(|| token.to_string()));
    }
    out.push_str(comment);
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn capture_retains_mnemonics_with_opforge_labels() {
        let mut processor = MacroProcessor::new();
        let lines = [
            "    move.l d0,d1",
            "entry: move.l d0,d1",
            "entry move.l d0,d1",
            "    entry: move.l d0,d1",
            "child .Unknown 1,2",
            "    .Unknown 1,2",
        ]
        .map(str::to_string);
        let origins = (1..=lines.len())
            .map(|n| SourceOrigin::new(None, n as u32))
            .collect();
        processor
            .capture_instruction_list(lines.to_vec(), origins)
            .unwrap();
        let nodes = &processor.structured_lists[0].nodes;
        assert_eq!(
            nodes
                .iter()
                .map(|node| node.mnemonic.as_str())
                .collect::<Vec<_>>(),
            ["move.l", "move.l", "move.l", "move.l", "Unknown", "Unknown"]
        );
        for (index, node) in nodes.iter().enumerate() {
            assert_eq!(
                processor.inspect_structured_line(
                    &format!(".byte {}.mnemonic", node_token(0, index)),
                    &[]
                ),
                format!(".byte {}", quoted(&node.mnemonic))
            );
        }
    }

    #[test]
    fn splice_requires_one_complete_handle_and_does_not_read_literals() {
        let mut processor = MacroProcessor::new();
        let list = processor
            .capture_instruction_list(
                vec!["    move.l d0,d1".into()],
                vec![SourceOrigin::new(None, 1)],
            )
            .unwrap();
        assert!(processor
            .splice_instruction_list(&format!(".splice {list} {list}"))
            .is_err());
        assert!(processor
            .splice_instruction_list(&format!(".splice \"{list}\""))
            .is_err());
        assert!(processor
            .splice_instruction_list(&format!(".byte \".splice {list}\""))
            .unwrap()
            .is_none());
        let (lines, _) = processor
            .splice_instruction_list(&format!(".splice {list}"))
            .unwrap()
            .unwrap();
        assert_eq!(lines, ["", "    move.l d0,d1", ""]);
    }

    #[test]
    fn inspection_preserves_literal_and_comment_tokens() {
        let mut processor = MacroProcessor::new();
        let origin = SourceOrigin::new(None, 12);
        let list = processor
            .capture_instruction_list(vec!["    move.l d0,d1".into()], vec![origin.clone()])
            .unwrap();
        let node = node_token(0, 0);
        let source = [
            format!(".byte .len({list}) ; .len({list})"),
            format!(".byte \".len({list})\""),
            format!(".byte {node}.mnemonic"),
        ];
        let (output, output_origins) = processor
            .expand_structured_body(&source, &vec![origin.clone(); 3], &HashMap::new())
            .unwrap();
        assert_eq!(
            output,
            [
                format!(".byte 1 ; .len({list})"),
                format!(".byte \".len({list})\""),
                ".byte \"move.l\"".into()
            ]
        );
        assert_eq!(output_origins, vec![origin; 3]);
    }
}
