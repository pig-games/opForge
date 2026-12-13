// SPDX-License-Identifier: GPL-3.0-or-later
//! The SDK uses case-sensitive equates both as aliases and as distinct values.
//! Preserve the first spelling in the ordinary symbol table. Keep additional
//! exact spellings private to the source profile and the declaring module.
use super::{fields, ident, instruction};
use std::collections::{HashMap, HashSet};

const AMBIGUOUS: &str =
    "Ambiguous Motorola equate case: use an exact spelling after its definition";

#[derive(Default)]
pub(super) struct Equates {
    first: HashMap<String, String>,
    variants: HashMap<String, String>,
    collisions: HashSet<String>,
    used: HashMap<String, HashSet<String>>,
}

impl Equates {
    pub(super) fn declared(
        &self,
        name: &str,
        lines: &[String],
        declared: &dyn Fn(&str) -> Result<bool, &'static str>,
    ) -> Result<bool, &'static str> {
        if let Some(mapped) = self.variants.get(name) {
            return declared(mapped);
        }
        // Recognize a guarded explicit spelling alias. An arbitrary mismatch
        // in a declaration test must still report the original error.
        if let Some(next) = lines.get(1) {
            let (alias, tail) = fields(opcore::text_utils::split_comment(next).0);
            let (op, target) = fields(tail);
            if alias == name
                && op.eq_ignore_ascii_case("equ")
                && target != name
                && target.eq_ignore_ascii_case(name)
                && declared(target)?
            {
                return Ok(false);
            }
        }
        declared(name)
    }

    pub(super) fn rewrite(&mut self, line: &str) -> Result<Option<String>, &'static str> {
        let (head, rest) = fields(line);
        let (second, tail) = fields(rest);
        let assignment = !line.starts_with([' ', '\t'])
            && ident(head)
            && (second.eq_ignore_ascii_case("equ") || second.eq_ignore_ascii_case("set"));
        if assignment && second.eq_ignore_ascii_case("equ") {
            let key = head.to_ascii_uppercase();
            let first = self
                .first
                .entry(key.clone())
                .or_insert_with(|| head.to_owned());
            if first != head && !self.variants.contains_key(head) {
                if self.used.get(&key).is_some_and(|prior| {
                    prior
                        .iter()
                        .any(|name| name != first && !self.variants.contains_key(name))
                }) {
                    return Err(AMBIGUOUS);
                }
                self.collisions.insert(key);
                self.variants.insert(
                    head.to_owned(),
                    format!("__mot_equ_{}", self.variants.len()),
                );
            }
        }
        let labelled = assignment
            || head.ends_with(':')
            || (!line.starts_with([' ', '\t'])
                && super::super::mot::is_data(&second.to_ascii_lowercase()));
        let (op, args) = if labelled {
            (second, tail)
        } else {
            (head, rest)
        };
        let allowed = assignment
            || super::super::mot::is_data(&op.to_ascii_lowercase())
            || matches!(
                op.to_ascii_lowercase().as_str(),
                ".byte" | ".word" | ".long" | ".if" | ".for"
            )
            || instruction(op);
        let mut edits = Vec::new();
        if assignment && second.eq_ignore_ascii_case("equ") {
            if let Some(mapped) = self.variants.get(head) {
                edits.push((0..head.len(), mapped));
            }
        }
        let start = line.trim_end().len() - args.len();
        let args = if assignment { fields(args).0 } else { args };
        let mut quote = None;
        let mut chars = args.char_indices().peekable();
        while let Some((index, c)) = chars.next() {
            if let Some(q) = quote {
                if c == '\\' {
                    chars.next();
                } else if c == q {
                    quote = None;
                }
            } else if c == '\'' || c == '"' {
                quote = Some(c);
            } else if c.is_ascii_alphanumeric() || c == '_' {
                while chars
                    .next_if(|(_, ch)| ch.is_ascii_alphanumeric() || *ch == '_')
                    .is_some()
                {}
                let end = chars.peek().map_or(args.len(), |(i, _)| *i);
                let name = &args[index..end];
                if !ident(name) {
                    continue;
                }
                if args[..index].ends_with('$') {
                    continue;
                }
                let key = name.to_ascii_uppercase();
                if !allowed
                    && (key.starts_with("__MOT_EQU_")
                        || opcore::macro_processor::TemplateInvocation::contains_identifier(&key))
                {
                    return Err("Generated names are private to the Motorola source adapter");
                }
                self.used
                    .entry(key.clone())
                    .or_default()
                    .insert(name.to_owned());
                if self.collisions.contains(&key) && self.first[&key] != name {
                    let mapped = self.variants.get(name).ok_or(AMBIGUOUS)?;
                    if !allowed {
                        return Err("Case-distinct equates cannot be exported or passed to unsupported directives");
                    }
                    edits.push((start + index..start + end, mapped));
                }
            }
        }
        if edits.is_empty() {
            return Ok(None);
        }
        let mut mapped = line.to_owned();
        for (range, value) in edits.into_iter().rev() {
            mapped.replace_range(range, value);
        }
        Ok(Some(mapped))
    }
}
