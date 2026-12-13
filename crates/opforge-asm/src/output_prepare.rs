// SPDX-License-Identifier: GPL-3.0-or-later

use opcore::macro_processor::{split_macro_arguments, MacroError, MacroProcessor};
use opcore::text_utils::{split_comment, to_upper, Cursor};
use opcore::tokenizer::{TokenKind, Tokenizer};
use std::collections::HashMap;
use types::source_map::SourceOrigin;

fn output_operands(source: &str) -> Option<&str> {
    let source = source.trim_start();
    let (head, rest) = source.split_at_checked(".output".len())?;
    (head.eq_ignore_ascii_case(".output") && rest.starts_with(char::is_whitespace))
        .then(|| split_comment(rest).0)
}

fn key_value<'a>(option: &'a str, key: &str) -> Option<&'a str> {
    let (left, value) = option.split_once('=')?;
    left.trim()
        .eq_ignore_ascii_case(key)
        .then_some(value.trim())
}

pub(crate) fn is_prepare_output(source: &str) -> bool {
    output_operands(source).is_some_and(|operands| {
        split_macro_arguments(operands)
            .iter()
            .any(|option| key_value(option, "prepare").is_some())
    })
}

pub(crate) fn expand(
    source: &str,
    line: u32,
    origin: SourceOrigin,
    processor: &mut MacroProcessor,
) -> Result<(Vec<String>, Vec<SourceOrigin>), MacroError> {
    let error = |message| MacroError::new(message, Some(line), Some(1));
    let mut operands = split_macro_arguments(output_operands(source).expect("prepare output"));
    let mut call = None;
    operands.retain(|option| {
        let Some(value) = key_value(option, "prepare") else {
            return true;
        };
        call = Some(if call.is_some() {
            Err(error("Duplicate prepare option in .output"))
        } else {
            Ok(value.to_string())
        });
        false
    });
    let call = call.expect("prepare option")?;
    let mut cursor = Cursor::new(&call);
    let name = cursor
        .take_ident()
        .ok_or_else(|| error("Expected prepare segment name"))?;
    let arguments = call[cursor.pos()..].trim();
    let arguments = arguments
        .strip_prefix('(')
        .and_then(|rest| rest.strip_suffix(')'))
        .ok_or_else(|| error("Expected prepare=segment(key=value, ...)"))?;
    let mut named = HashMap::new();
    if !arguments.trim().is_empty() {
        for argument in split_macro_arguments(arguments) {
            let (key, value) = argument
                .split_once('=')
                .ok_or_else(|| error("Expected named prepare argument"))?;
            let key = key.trim();
            let value = value.trim();
            let mut cursor = Cursor::new(key);
            if cursor.take_ident().is_none() || cursor.pos() != key.len() || value.is_empty() {
                return Err(error("Invalid named prepare argument"));
            }
            let value = value
                .strip_prefix('{')
                .and_then(|rest| rest.strip_suffix('}'))
                .unwrap_or(value)
                .trim();
            if value.is_empty() {
                return Err(error("Empty named prepare argument"));
            }
            if named.insert(to_upper(key), value.to_string()).is_some() {
                return Err(error("Duplicate named prepare argument"));
            }
        }
    }

    let path_operand = operands
        .first()
        .ok_or_else(|| error("Expected quoted output path with prepare"))?;
    let mut path = Tokenizer::new(path_operand, line);
    let Ok(TokenKind::String(pathname)) = path.next_token().map(|token| token.kind) else {
        return Err(error("Expected quoted output path with prepare"));
    };
    if !path
        .next_token()
        .is_ok_and(|token| token.kind == TokenKind::End)
    {
        return Err(error("Expected quoted output path with prepare"));
    }
    let path = std::str::from_utf8(&pathname.bytes).map_err(|_| error("Invalid output path"))?;
    let name_arg = path
        .rsplit(['/', ':'])
        .next()
        .filter(|name| !name.is_empty())
        .ok_or_else(|| error("Expected filename in output path"))?;
    let section = format!("__opforge_prepare_{line}");
    let mut found_sections = false;
    for option in &mut operands {
        if let Some(first_section) = key_value(option, "sections") {
            if found_sections {
                return Err(error("Duplicate sections option in .output"));
            }
            *option = format!("sections={section}, {first_section}");
            found_sections = true;
        }
    }
    if !found_sections {
        operands.push(format!("sections={section}"));
    }
    let escaped_name = name_arg
        .replace('\\', "\\\\")
        .replace('"', "\\\"")
        .replace('\n', "\\n")
        .replace('\r', "\\r")
        .replace('\t', "\\t")
        .replace('\0', "\\0");
    let implicit = [
        ("name", format!("\"{escaped_name}\"")),
        ("output_section", section),
    ];
    let (mut lines, mut origins) = processor.expand_named_segment(&name, named, &implicit, line)?;
    lines.push(format!(".output {}", operands.join(", ")));
    origins.push(origin);
    Ok((lines, origins))
}
