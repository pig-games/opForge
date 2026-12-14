// SPDX-License-Identifier: GPL-3.0-or-later
//! Final data parameters are one source capture, independent of list length.
//! Instruction blocks still belong to the structured source processor.
use super::{macro_processor_args_subst::is_valid_ident, split_macro_arguments, MacroError};
use crate::parser::{Expr, SignatureAtom, StatementSignature};
use crate::services::{parse_expression, tokenize_line};
use crate::tokenizer::{Token, TokenKind};
use std::borrow::Cow;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum ListType {
    Instructions,
    Data(DataList),
}

impl ListType {
    pub(super) fn parse(name: &str) -> Option<Self> {
        if name.eq_ignore_ascii_case("List<Instruction>") {
            Some(Self::Instructions)
        } else {
            DataList::parse(name).map(Self::Data)
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DataList {
    Byte,
    Word,
    Long,
    Expr,
    Ident,
}

impl DataList {
    pub(super) fn parse(name: &str) -> Option<Self> {
        if name.eq_ignore_ascii_case("List<byte>") {
            Some(Self::Byte)
        } else if name.eq_ignore_ascii_case("List<word>") {
            Some(Self::Word)
        } else if name.eq_ignore_ascii_case("List<long>") {
            Some(Self::Long)
        } else if name.eq_ignore_ascii_case("List<expr>") {
            Some(Self::Expr)
        } else if name.eq_ignore_ascii_case("List<ident>") {
            Some(Self::Ident)
        } else {
            None
        }
    }

    /// Keep expressions as source. Width-constrained lists require literals,
    /// so a byte string can be flattened before indexing or measuring it.
    pub fn bind(self, source: &str, line: u32) -> Result<String, String> {
        let mut values = Vec::new();
        for (index, item) in split_macro_arguments(source).iter().enumerate() {
            let item = item.trim();
            let error = |why: &str| format!("list item {}: {why}", index + 1);
            let tokens = tokenize_line(item, line).map_err(|e| error(&e.message))?;
            if self == Self::Ident {
                if !matches!(tokens.tokens.as_slice(),
                    [Token { kind: TokenKind::Identifier(name), .. }] if name == item
                ) {
                    return Err(error("expected a single identifier"));
                }
                // Keep the original spelling, including case. Never resolve a
                // capture to the value or address of a symbol with that name.
                values.push(item.to_owned());
                continue;
            }
            let expr = parse_expression(tokens).map_err(|e| error(&e.message))?;
            if self == Self::Expr {
                values.push(item.to_owned());
            } else {
                self.append(&expr, &mut values).map_err(error)?;
            }
        }
        if values.is_empty() {
            return Err("Expected a nonempty data list".into());
        }
        Ok(values.join(", "))
    }

    fn append(self, expr: &Expr, out: &mut Vec<String>) -> Result<(), &'static str> {
        match expr {
            Expr::String(bytes, _) if self == Self::Byte => {
                out.extend(bytes.iter().map(|b| format!("${b:02x}")));
            }
            Expr::List(items, _) => {
                for item in items {
                    self.append(item, out)?;
                }
            }
            Expr::Number(text, _) => {
                let max = match self {
                    Self::Byte => u8::MAX as i64,
                    Self::Word => u16::MAX as i64,
                    Self::Long => u32::MAX as i64,
                    Self::Expr | Self::Ident => unreachable!(),
                };
                if !crate::expr::parse_number(text).is_some_and(|n| (0..=max).contains(&n)) {
                    return Err("literal outside the unsigned element range");
                }
                out.push(text.clone());
            }
            _ => return Err("expected an unsigned literal or a compatible literal list"),
        }
        Ok(())
    }
}

/// A complete final argument is transported as a single string capture.
/// The original type remains part of the exported statement definition.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum StatementTail {
    List(DataList),
    Expr,
}

impl StatementTail {
    pub fn bind(self, source: &str, line: u32) -> Result<String, String> {
        if let Self::List(list) = self {
            return list.bind(source, line);
        }
        let source = source.trim();
        if split_macro_arguments(source).len() != 1 {
            return Err("expected one expression".into());
        }
        let tokens = tokenize_line(source, line).map_err(|e| e.message)?;
        let expr = parse_expression(tokens).map_err(|e| e.message)?;
        if matches!(
            expr,
            Expr::List(..) | Expr::Tuple(..) | Expr::StructLiteral { .. } | Expr::Error(..)
        ) || matches!(&expr, Expr::String(bytes, _) if bytes.len() != 1)
        {
            return Err("expected a scalar expression".into());
        }
        Ok(source.to_owned())
    }
}

/// A label is the first capture, supplied by the invocation head. Lower it
/// to an identifier without moving the following source columns.
pub(super) fn lower_statement(code: &str) -> (Cow<'_, str>, bool, Option<StatementTail>) {
    let mut result = Cow::Borrowed(code);
    let mut label = false;
    let mut words = code.split_whitespace();
    if words
        .next()
        .is_some_and(|s| s.eq_ignore_ascii_case(".statement"))
    {
        words.next();
        if let Some(first) = words.next() {
            if let Some((ty, name)) = first.split_once(':') {
                if ty.eq_ignore_ascii_case("label") && is_valid_ident(name) {
                    let start = code
                        .find(first)
                        .expect("signature word comes from this line");
                    result
                        .to_mut()
                        .replace_range(start..start + ty.len(), "ident");
                    label = true;
                }
            }
        }
    }
    let Some((prefix, last)) = result.trim_end().rsplit_once(char::is_whitespace) else {
        return (result, label, None);
    };
    let Some((ty, name)) = last
        .split_once(':')
        .filter(|(_, name)| is_valid_ident(name))
    else {
        return (result, label, None);
    };
    let tail = if ty.eq_ignore_ascii_case("expr") {
        Some(StatementTail::Expr)
    } else {
        DataList::parse(ty).map(StatementTail::List)
    };
    if tail.is_some() {
        result = Cow::Owned(format!("{prefix} str:{name}"));
    }
    (result, label, tail)
}

pub(super) fn check_prefix(
    signature: &StatementSignature,
    label: bool,
    line: u32,
) -> Result<(), MacroError> {
    let Some((SignatureAtom::Capture { .. }, prefix)) = signature
        .atoms()
        .get(usize::from(label)..)
        .and_then(|atoms| atoms.split_last())
    else {
        return Err(MacroError::new(
            "Expected a final capture",
            Some(line),
            None,
        ));
    };
    if prefix.chunks(2).any(|p| {
        !matches!(p,
            [SignatureAtom::Capture { .. }, SignatureAtom::Literal(comma, _)] if comma == b","
        )
    }) {
        return Err(MacroError::new(
            "Expected comma-separated scalar captures before the final argument",
            Some(line),
            None,
        ));
    }
    Ok(())
}

impl super::MacroDef {
    pub(super) fn ident_list_parameter(&self) -> Option<&str> {
        self.params
            .last()
            .filter(|param| param.list == Some(ListType::Data(DataList::Ident)))
            .and_then(|param| param.name.as_deref())
    }
}

/// A direct '.for item in .names' over a List<ident> binds a lexical
/// template parameter. Ordinary numeric loops remain in the active stream.
/// Emit each row with its original index so diagnostic locations, syntax
/// and caller-relative paths always belong to the correct template row.
pub(super) fn visit_rows(
    body: &[String],
    parameter: Option<&str>,
    args: &mut super::MacroArgs,
    invocation: super::TemplateInvocation,
    mut emit: impl FnMut(usize, String),
) -> Result<(), MacroError> {
    use super::substitute_line;
    let Some(parameter) = parameter else {
        for (index, line) in body.iter().enumerate() {
            emit(index, substitute_line(line, args, Some(invocation)));
        }
        return Ok(());
    };
    let error = |message| MacroError::new(message, None, None);
    let values = args
        .named
        .get(&parameter.to_ascii_uppercase())
        .ok_or_else(|| error("Missing List<ident> parameter"))?
        .clone();
    let mut index = 0;
    while index < body.len() {
        let line = &body[index];
        let Some(variable) = ident_loop(line, parameter) else {
            emit(index, substitute_line(line, args, Some(invocation)));
            index += 1;
            continue;
        };
        let key = variable.to_ascii_uppercase();
        if !variable.is_ascii() || !is_valid_ident(variable) || args.named.contains_key(&key) {
            return Err(error(
                "Expected a fresh identifier for the List<ident> loop variable",
            ));
        }
        let start = index + 1;
        let mut depth = 1;
        let mut end = start;
        while end < body.len() {
            match crate::preprocess::parse_asm_directive_name(&body[end]).as_deref() {
                Some("FOR") if ident_loop(&body[end], parameter).is_some() => {
                    return Err(error("Nested List<ident> iteration is not supported"))
                }
                Some("FOR" | "BFOR") => depth += 1,
                Some("ENDFOR") => depth -= 1,
                _ => {}
            }
            if depth == 0 {
                break;
            }
            end += 1;
        }
        if end == body.len() {
            return Err(error("Missing .endfor for List<ident> iteration"));
        }
        if !crate::text_utils::split_comment(&body[end])
            .0
            .trim()
            .eq_ignore_ascii_case(".endfor")
        {
            return Err(error(
                "Expected .endfor without a label or operands for List<ident> iteration",
            ));
        }
        for item in values.split(',') {
            args.named.insert(key.clone(), item.trim().to_owned());
            for (offset, line) in body[start..end].iter().enumerate() {
                emit(
                    start + offset,
                    substitute_line(line, args, Some(invocation)),
                );
            }
        }
        args.named.remove(&key);
        index = end + 1;
    }
    Ok(())
}

fn ident_loop<'a>(line: &'a str, parameter: &str) -> Option<&'a str> {
    let mut words = crate::text_utils::split_comment(line)
        .0
        .split_ascii_whitespace();
    let head = words.next()?;
    let variable = words.next()?;
    (head.eq_ignore_ascii_case(".for")
        && words.next()?.eq_ignore_ascii_case("in")
        && words
            .next()?
            .strip_prefix('.')?
            .eq_ignore_ascii_case(parameter)
        && words.next().is_none())
    .then_some(variable)
}
