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
    names: HashMap<String, Spellings>,
    variants: HashMap<String, String>,
}

#[derive(Default)]
struct Spellings {
    first: Option<String>,
    used: HashSet<String>,
    distinct: bool,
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
        let mut edits = Vec::new();
        if assignment && second.eq_ignore_ascii_case("equ") {
            let names = self.names.entry(head.to_ascii_uppercase()).or_default();
            let first = names.first.get_or_insert_with(|| head.to_owned());
            if first != head {
                if !self.variants.contains_key(head) {
                    if names
                        .used
                        .iter()
                        .any(|name| name != first && !self.variants.contains_key(name))
                    {
                        return Err(AMBIGUOUS);
                    }
                    names.distinct = true;
                    self.variants.insert(
                        head.to_owned(),
                        format!("__mot_equ_{}", self.variants.len()),
                    );
                }
                edits.push((0..head.len(), &self.variants[head]));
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
        // Classifying an operation can parse several mnemonic tables. Defer it
        // until a private name or case-distinct spelling needs permission.
        let permits_private_name = || {
            let key = types::hierarchy::lowercase_key(op);
            assignment
                || super::super::mot::is_data(&key)
                || matches!(key.as_ref(), ".byte" | ".word" | ".long" | ".if" | ".for")
                || instruction(op)
        };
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
                if (key.starts_with("__MOT_EQU_")
                    || opcore::macro_processor::TemplateInvocation::contains_identifier(&key))
                    && !permits_private_name()
                {
                    return Err("Generated names are private to the Motorola source adapter");
                }
                let names = self.names.entry(key).or_default();
                if !names.used.contains(name) {
                    names.used.insert(name.to_owned());
                }
                if names.distinct && names.first.as_deref() != Some(name) {
                    let mapped = self.variants.get(name).ok_or(AMBIGUOUS)?;
                    if !permits_private_name() {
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

#[cfg(test)]
mod tests {
    use super::{Equates, AMBIGUOUS};

    #[test]
    fn a_forward_use_must_match_the_first_spelling_before_a_case_split() {
        for (reference, allowed) in [("Count", true), ("count", false), ("COUNT", false)] {
            let mut names = Equates::default();
            let source = format!(" dc.w {reference},{reference}");
            assert_eq!(names.rewrite(&source), Ok(None));
            assert_eq!(names.rewrite("Count equ 1"), Ok(None));
            let split = names.rewrite("count equ 2");
            if allowed {
                assert_eq!(split.unwrap().as_deref(), Some("__mot_equ_0 equ 2"));
                assert_eq!(
                    names.rewrite(" move.w #count,d0").unwrap().as_deref(),
                    Some(" move.w #__mot_equ_0,d0")
                );
                assert_eq!(names.rewrite(" dc.w COUNT"), Err(AMBIGUOUS));
            } else {
                assert_eq!(split, Err(AMBIGUOUS));
            }
        }
    }

    #[test]
    fn an_exact_variant_can_be_reused_before_a_third_spelling() {
        let mut names = Equates::default();
        for row in ["Key equ 1", "key equ 2", " dc.w key,Key", "KEY equ 3"] {
            names.rewrite(row).unwrap();
        }
        let row = " dc.w 'key',Key,key,KEY";
        assert_eq!(
            names.rewrite(row).unwrap().as_deref(),
            Some(" dc.w 'key',Key,__mot_equ_0,__mot_equ_1")
        );
        assert!(names.rewrite(" XDEF key").is_err());
        assert!(names.rewrite(" XDEF __MOT_EQU_0").is_err());
        assert_eq!(names.rewrite(" dc.l __MOT_EQU_0"), Ok(None));
    }
}
