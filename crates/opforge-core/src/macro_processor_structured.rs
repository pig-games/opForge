// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

use super::{MacroArgs, MacroError, MacroProcessor};
use types::source_map::{SourceOrigin, StructuredScopeAction};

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
            let (label, offset, indent) = super::macro_processor_args_subst::parse_label(code);
            // Column-zero names are opForge's colonless labels. Indented
            // instructions have no label unless an explicit colon is present.
            let first = code
                .trim_start()
                .split_whitespace()
                .next()
                .unwrap_or_default();
            let statement = if label.is_some() && (indent.is_empty() || first.ends_with(':')) {
                &code[offset..]
            } else {
                code
            };
            let mnemonic = statement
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

    fn inspect_structured_line(&self, line: &str) -> String {
        rewrite_code_tokens(line, |token| {
            if let Some(inner) = token
                .strip_prefix(".len(")
                .and_then(|s| s.strip_suffix(')'))
            {
                let list = self.structured_lists.get(parse_list_token(inner)?)?;
                return Some(list.nodes.len().to_string());
            }
            let (handle, member) = token.rsplit_once('.')?;
            let (list, index) = parse_node_token(handle)?;
            let node = self.structured_lists.get(list)?.nodes.get(index)?;
            let (code, _) = crate::text_utils::split_comment(&node.lines[0]);
            match member {
                "text" => Some(quoted(code.trim())),
                "mnemonic" => Some(quoted(&node.mnemonic)),
                _ => None,
            }
        })
    }

    /// Lower structured iteration to ordinary active source. Splices remain lazy:
    /// runtime conditional traversal decides whether their contents are executed.
    pub(super) fn expand_structured_body(
        &self,
        lines: &[String],
        origins: &[SourceOrigin],
    ) -> Result<(Vec<String>, Vec<SourceOrigin>), MacroError> {
        let mut out = Vec::new();
        let mut out_origins = Vec::new();
        let mut index = 0;
        while index < lines.len() {
            let line = self.inspect_structured_line(&lines[index]);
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
            if let Some((list_index, list, variable)) = structured {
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
                for node_index in 0..list.nodes.len() {
                    let mut named = std::collections::HashMap::new();
                    named.insert(
                        variable.trim_start_matches('.').to_ascii_uppercase(),
                        node_token(list_index, node_index),
                    );
                    let args = MacroArgs {
                        named,
                        positional: Vec::new(),
                        full_list: String::new(),
                    };
                    let body: Vec<_> = lines[index + 1..end]
                        .iter()
                        .map(|l| {
                            let token = node_token(list_index, node_index);
                            let l = rewrite_code_tokens(l, |part| {
                                part.strip_prefix(&format!(".{variable}."))
                                    .map(|member| format!("{token}.{member}"))
                            });
                            super::substitute_line(&l, &args)
                        })
                        .collect();
                    let (nested, nested_origins) =
                        self.expand_structured_body(&body, &origins[index + 1..end])?;
                    out.extend(nested);
                    out_origins.extend(nested_origins);
                }
                index = end + 1;
            } else {
                out.push(line);
                out_origins.push(origins[index].clone());
                index += 1;
            }
        }
        Ok((out, out_origins))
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
                && (bytes[index].is_ascii_alphanumeric() || matches!(bytes[index], b'.' | b'_'))
            {
                index += 1;
            }
        } else if bytes[index] == b'.' || bytes[index].is_ascii_alphabetic() {
            index += 1;
            while index < bytes.len()
                && (bytes[index].is_ascii_alphanumeric() || matches!(bytes[index], b'.' | b'_'))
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
                processor
                    .inspect_structured_line(&format!(".byte {}.mnemonic", node_token(0, index))),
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
            .expand_structured_body(&source, &vec![origin.clone(); 3])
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
