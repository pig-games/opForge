// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

use crate::text_utils::{is_ident_start, is_space, to_upper, Cursor};
use std::collections::HashMap;

use super::{MacroArgs, MacroDef, MacroError, MacroInvocation, MacroKind};

use super::macro_processor_args_subst::{
    extract_paren_list, is_valid_ident, parse_label, parse_macro_args,
};

pub(super) fn parse_macro_def_line(
    code: &str,
    line_num: u32,
) -> Result<Option<(String, String, MacroKind)>, MacroError> {
    let (label, idx, _) = parse_label(code);
    let mut cursor = Cursor::with_pos(code, idx);
    cursor.skip_ws();
    if cursor.peek() != Some(b'.') {
        return Ok(None);
    }
    cursor.next();
    cursor.skip_ws();
    let directive = match cursor.take_ident() {
        Some(name) => name.to_ascii_uppercase(),
        None => return Ok(None),
    };
    let kind = match directive.as_str() {
        "MACRO" => MacroKind::Macro,
        "SEGMENT" => MacroKind::Segment,
        _ => return Ok(None),
    };
    cursor.skip_ws();

    if let Some(name) = label {
        let params = code[cursor.pos()..].trim().to_string();
        return Ok(Some((name, params, kind)));
    }

    let name = cursor.take_ident().ok_or_else(|| {
        MacroError::new(
            "Macro name is required after directive",
            Some(line_num),
            Some(cursor.pos() + 1),
        )
    })?;
    cursor.skip_ws();

    let params = if cursor.peek() == Some(b'(') {
        let (inside, end_pos) = extract_paren_list(code, cursor.pos(), line_num)?;
        let rest = code[end_pos..].trim();
        if !rest.is_empty() {
            return Err(MacroError::new(
                "Unexpected tokens after macro parameter list",
                Some(line_num),
                Some(end_pos + 1),
            ));
        }
        inside
    } else {
        code[cursor.pos()..].trim().to_string()
    };

    Ok(Some((name, params, kind)))
}

pub(super) fn parse_macro_end_line(code: &str) -> Option<MacroKind> {
    let (_, idx, _) = parse_label(code);
    let mut cursor = Cursor::with_pos(code, idx);
    cursor.skip_ws();
    if cursor.peek() != Some(b'.') {
        return None;
    }
    cursor.next();
    cursor.skip_ws();
    let directive = cursor.take_ident().unwrap_or_default().to_ascii_uppercase();
    match directive.as_str() {
        "ENDMACRO" | "ENDM" => Some(MacroKind::Macro),
        "ENDSEGMENT" | "ENDS" => Some(MacroKind::Segment),
        _ => None,
    }
}

pub(super) fn parse_macro_invocation(
    code: &str,
    macros: &HashMap<String, MacroDef>,
    namespace_stack: &[Option<String>],
    line_num: u32,
) -> Result<Option<MacroInvocation>, MacroError> {
    let (label, idx, indent) = parse_label(code);
    let mut cursor = Cursor::with_pos(code, idx);
    cursor.skip_ws();
    if cursor.peek().is_none() {
        return Ok(None);
    }
    match cursor.peek() {
        Some(b'.') => {
            cursor.next();
        }
        _ => return Ok(None),
    }
    let Some(next) = cursor.peek() else {
        return Ok(None);
    };
    if !is_ident_start(next) {
        return Ok(None);
    }
    let Some(name) = cursor.take_ident() else {
        return Ok(None);
    };
    let Some(resolved_key) = resolve_macro_lookup_key(&name, namespace_stack, macros) else {
        return Ok(None);
    };

    let mut pos = cursor.pos();
    while code.as_bytes().get(pos).is_some_and(|c| is_space(*c)) {
        pos += 1;
    }

    let (full_list, end_pos) = if code.as_bytes().get(pos) == Some(&b'(') {
        let (inside, end_pos) = extract_paren_list(code, pos, line_num)?;
        (inside, end_pos)
    } else {
        let mut rest = code[pos..].trim_start().to_string();
        if rest.starts_with(',') {
            rest = rest[1..].trim_start().to_string();
            if rest.is_empty() {
                return Err(MacroError::new(
                    "Empty macro argument list",
                    Some(line_num),
                    Some(pos + 1),
                ));
            }
        }
        (rest, code.len())
    };

    if end_pos < code.len() && !code[end_pos..].trim().is_empty() {
        return Err(MacroError::new(
            "Unexpected tokens after macro argument list",
            Some(line_num),
            Some(end_pos + 1),
        ));
    }

    let def = &macros[&resolved_key];
    let mut args = parse_invocation_args(def, &full_list, line_num)?;
    let named = args.iter().any(|arg| named_argument(arg).is_some());
    if named {
        args = bind_named_invocation(def, args, line_num)?;
    }
    let list = def.params.last().and_then(|param| param.list);
    if let Some(super::lists::ListType::Data(kind)) = list {
        let tail = args
            .get_mut(def.params.len() - 1)
            .ok_or_else(|| MacroError::new("Missing list argument", Some(line_num), None))?;
        *tail = kind
            .bind(tail, line_num)
            .map_err(|e| MacroError::new(e, Some(line_num), None))?;
    }
    let full_list = if named || matches!(list, Some(super::lists::ListType::Data(_))) {
        args.join(", ")
    } else {
        full_list
    };
    Ok(Some(MacroInvocation {
        label,
        resolved_key,
        args,
        full_list,
        indent,
    }))
}

/// A captured source list is deliberately the final formal: its inline source
/// owns the remainder of the invocation, including instruction operand commas.
pub(super) fn instruction_list_param(def: &MacroDef) -> Option<usize> {
    def.params
        .last()
        .filter(|p| p.list == Some(super::lists::ListType::Instructions))
        .map(|_| def.params.len() - 1)
}

fn parse_invocation_args(
    def: &MacroDef,
    source: &str,
    line_num: u32,
) -> Result<Vec<String>, MacroError> {
    let Some(body_slot) = def
        .params
        .last()
        .and_then(|p| p.list)
        .map(|_| def.params.len() - 1)
    else {
        return parse_macro_args(source, line_num);
    };
    if source.trim().is_empty() {
        return Ok(Vec::new());
    }
    let parts = super::split_macro_arguments(source);
    let mut args = Vec::new();
    for (index, part) in parts.iter().enumerate() {
        let body_name = def.params[body_slot].name.as_deref().unwrap_or_default();
        let is_body =
            named_argument(part).is_some_and(|(key, _)| key.eq_ignore_ascii_case(body_name));
        let positional_body = index == body_slot
            && named_argument(part).is_none()
            && !args
                .iter()
                .any(|arg: &String| named_argument(arg).is_some());
        if is_body || positional_body {
            args.push(parts[index..].join(","));
            return Ok(args);
        }
        args.extend(parse_macro_args(part, line_num)?);
    }
    Ok(args)
}

fn named_argument(arg: &str) -> Option<(&str, &str)> {
    let (key, value) = arg.split_once('=')?;
    let key = key.trim();
    if !is_valid_ident(key) || key.contains('.') || value.starts_with('=') {
        return None;
    }
    Some((key, value.trim()))
}

fn bind_named_invocation(
    def: &MacroDef,
    args: Vec<String>,
    line_num: u32,
) -> Result<Vec<String>, MacroError> {
    let error = |message: String| MacroError::new(message, Some(line_num), Some(1));
    let mut saw_name = false;
    let mut values = vec![None; def.params.len()];
    for (position, arg) in args.into_iter().enumerate() {
        let (slot, value) = if let Some((key, value)) = named_argument(&arg) {
            saw_name = true;
            let slot = def
                .params
                .iter()
                .position(|param| {
                    param
                        .name
                        .as_deref()
                        .is_some_and(|name| name.eq_ignore_ascii_case(key))
                })
                .ok_or_else(|| error(format!("Unknown macro argument '{key}'")))?;
            if value.is_empty() {
                return Err(error(format!("Missing value for macro argument '{key}'")));
            }
            (slot, value.to_string())
        } else {
            if saw_name {
                return Err(error(
                    "Positional macro arguments must precede named arguments".into(),
                ));
            }
            (position, arg)
        };
        let destination = values
            .get_mut(slot)
            .ok_or_else(|| error("Too many positional macro arguments".into()))?;
        if destination.is_some() {
            let name = def.params[slot].name.as_deref().unwrap_or_default();
            return Err(error(format!("Duplicate macro argument '{name}'")));
        }
        *destination = Some(value);
    }
    values
        .into_iter()
        .zip(&def.params)
        .map(|(actual, formal)| {
            actual.or_else(|| formal.default.clone()).ok_or_else(|| {
                let name = formal.name.as_deref().unwrap_or_default();
                error(format!("Missing macro argument '{name}'"))
            })
        })
        .collect()
}

pub(super) fn resolve_macro_lookup_key(
    name: &str,
    namespace_stack: &[Option<String>],
    macros: &HashMap<String, MacroDef>,
) -> Option<String> {
    let exact = to_upper(name);
    if name.contains('.') {
        return macros.contains_key(&exact).then_some(exact);
    }
    let namespace_parts: Vec<&str> = namespace_stack
        .iter()
        .filter_map(|part| part.as_deref())
        .collect();
    for depth in (1..=namespace_parts.len()).rev() {
        let mut qualified = namespace_parts[..depth].join(".");
        qualified.push('.');
        qualified.push_str(&exact);
        if macros.contains_key(&qualified) {
            return Some(qualified);
        }
    }
    macros.contains_key(&exact).then_some(exact)
}

pub(super) fn build_macro_args(def: &MacroDef, inv: &MacroInvocation) -> MacroArgs {
    let mut positional = Vec::new();
    let mut named = HashMap::new();

    let mut max_len = def.params.len().max(inv.args.len());
    if max_len < 9 {
        max_len = 9;
    }

    for idx in 0..max_len {
        let arg = inv.args.get(idx).cloned().unwrap_or_default();
        let mut value = arg;
        if idx < def.params.len() && value.trim().is_empty() {
            if let Some(default) = &def.params[idx].default {
                value = default.clone();
            }
        }
        positional.push(value.clone());
        if idx < def.params.len() {
            if let Some(name) = &def.params[idx].name {
                named.insert(to_upper(name), value);
            }
        }
    }

    MacroArgs {
        positional,
        named,
        full_list: inv.full_list.clone(),
    }
}

pub(super) fn format_macro_block_start(inv: &MacroInvocation) -> String {
    if let Some(label) = &inv.label {
        format!("{} .block", label)
    } else {
        format!("{}{}", inv.indent, ".block")
    }
}

#[cfg(test)]
mod structured_argument_tests {
    use super::super::{CompileTimeVisibility, MacroParam};
    use super::*;

    fn definition() -> MacroDef {
        MacroDef {
            params: vec![MacroParam {
                name: Some("content".into()),
                default: None,
                list: Some(crate::macro_processor::lists::ListType::Instructions),
            }],
            body: Vec::new(),
            origins: Vec::new(),
            wrap_scope: true,
            visibility: CompileTimeVisibility::Private,
        }
    }

    #[test]
    fn inline_instruction_keeps_operand_commas() {
        assert_eq!(
            parse_invocation_args(&definition(), "move.l d0,d1", 1).unwrap(),
            vec!["move.l d0,d1"]
        );
    }

    #[test]
    fn nested_inline_macro_keeps_its_named_arguments() {
        let args = parse_invocation_args(
            &definition(),
            "content=.Child x=1,y=2,content=move.l d0,d1",
            1,
        )
        .unwrap();
        let bound = bind_named_invocation(&definition(), args, 1).unwrap();
        assert_eq!(bound, vec![".Child x=1,y=2,content=move.l d0,d1"]);
    }
}
