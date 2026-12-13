// SPDX-License-Identifier: GPL-3.0-or-later
//! Final data parameters are one source capture, independent of list length.
//! Instruction blocks still belong to the structured source processor.
use super::{macro_processor_args_subst::is_valid_ident, split_macro_arguments, MacroError};
use crate::parser::{Expr, SignatureAtom, StatementSignature};
use crate::services::{parse_expression, tokenize_line};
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
                    Self::Expr => unreachable!(),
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

/// A final list is transported as one text capture in the existing matcher.
/// Retain the source type separately from its prepared scalar signature.
pub(super) fn lower_statement(code: &str) -> (Cow<'_, str>, Option<DataList>) {
    let Some((prefix, last)) = code.trim_end().rsplit_once(char::is_whitespace) else {
        return (Cow::Borrowed(code), None);
    };
    let Some((ty, name)) = last.split_once(':') else {
        return (Cow::Borrowed(code), None);
    };
    match DataList::parse(ty).filter(|_| is_valid_ident(name)) {
        Some(kind) => (Cow::Owned(format!("{prefix} str:{name}")), Some(kind)),
        None => (Cow::Borrowed(code), None),
    }
}

pub(super) fn check_prefix(signature: &StatementSignature, line: u32) -> Result<(), MacroError> {
    let Some((SignatureAtom::Capture { .. }, prefix)) = signature.atoms().split_last() else {
        return Err(MacroError::new(
            "Expected a final list capture",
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
            "Expected comma-separated scalar captures before the list",
            Some(line),
            None,
        ));
    }
    Ok(())
}
