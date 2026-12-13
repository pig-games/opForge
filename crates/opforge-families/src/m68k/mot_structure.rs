// SPDX-License-Identifier: GPL-3.0-or-later
//! Conservative structural lowering for the opt-in Motorola source profile.
use std::{collections::HashMap, sync::Arc};

const OPERAND: &str = "MOT structural directives require an unlabelled scalar expression using decimal/$hex literals, plain symbols, parentheses and + or -";
const MACRO: &str = "MOT MACRO requires a plain name, no named parameters, and only positional \\1 through \\9 substitutions; advanced macro syntax requires manual migration";

#[derive(Clone, Copy)]
enum Group {
    Macro,
    Repeat,
}

#[derive(Clone, Default)]
pub(super) struct Structure {
    groups: Vec<Group>,
    // vasm macro names are case-sensitive, even though directives are not.
    macros: Arc<HashMap<String, String>>,
    unique: Arc<std::collections::HashSet<String>>,
    sequence: u64,
}

impl Structure {
    pub(super) fn capturing(&self) -> bool {
        !self.groups.is_empty()
    }

    /// Reserve a hidden positional parameter only on segments that need a
    /// per-invocation identifier. Their original spelling cannot invoke the
    /// implementation directly and accidentally shift an argument.
    pub(super) fn finish_group(&mut self, rows: &mut [String]) -> Result<(), &'static str> {
        if !rows.iter().any(|row| row.contains("\\@")) {
            return Ok(());
        }
        let name = rows[0]
            .strip_prefix("__mot_macro_")
            .and_then(|s| s.strip_suffix(" .segment"))
            .ok_or(MACRO)?
            .to_owned();
        Arc::make_mut(&mut self.unique).insert(name.clone());
        rows[0] = format!("__mot_unique_{name} .segment");
        for row in &mut rows[1..] {
            if row.contains(".9") {
                return Err("A macro using \\@ accepts at most eight positional arguments");
            }
            for n in (1..=8).rev() {
                *row = row.replace(&format!(".{n}"), &format!(".{}", n + 1));
            }
            *row = row.replace("\\@", ".1");
        }
        Ok(())
    }

    pub(super) fn translate(&mut self, line: &str) -> Result<Option<String>, &'static str> {
        if line.trim().is_empty() || line.trim_start().starts_with([';', '*']) {
            return Ok(None);
        }
        let in_macro = self.groups.iter().any(|g| matches!(g, Group::Macro));
        if in_macro
            && line.as_bytes().windows(2).any(|pair| {
                (pair[0] == b'.' && (pair[1] == b'@' || (b'1'..=b'9').contains(&pair[1])))
                    || (pair[0] == b'@' && (b'1'..=b'9').contains(&pair[1]))
            })
        {
            return Err("MOT macro body contains opForge positional sigils (.1, @1 or .@); migrate this body manually to preserve its literal text");
        }
        let substituted = if in_macro { positional(line)? } else { None };
        let code = substituted.as_deref().unwrap_or(line);
        let trimmed = code.trim();
        if self.capturing() && !in_macro && word(trimmed).0.eq_ignore_ascii_case(".cpu") {
            return Err("CPU changes inside a MOT REPT require manual migration");
        }
        if trimmed.is_empty() || trimmed.starts_with([';', '*', '.']) {
            return Ok(substituted);
        }
        let (first, rest) = word(trimmed);
        let (second, tail) = word(rest);
        let indented = code.starts_with([' ', '\t']);
        let header = if indented && first.eq_ignore_ascii_case("macro") {
            Some((second, tail))
        } else if !indented && second.eq_ignore_ascii_case("macro") {
            Some((first.strip_suffix(':').unwrap_or(first), tail))
        } else {
            None
        };
        if let Some((name, params)) = header {
            if self.capturing() || !ident(name) || (!params.is_empty() && !params.starts_with('*'))
            {
                return Err(MACRO);
            }
            if super::mot_source::instruction(name) {
                return Err("A Motorola macro cannot replace an instruction mnemonic");
            }
            Arc::make_mut(&mut self.macros).insert(name.to_ascii_lowercase(), name.to_string());
            self.groups.push(Group::Macro);
            // Legacy macros don't introduce lexical scopes. A segment preserves
            // that behavior while reusing the shared positional expansion.
            return Ok(Some(format!("__mot_macro_{name} .segment")));
        }
        let structural = |op: &str| {
            matches!(
                op,
                "if" | "ifeq"
                    | "ifne"
                    | "ifd"
                    | "ifnd"
                    | "ifc"
                    | "ifnc"
                    | "else"
                    | "endc"
                    | "endif"
                    | "rept"
                    | "endr"
                    | "endm"
                    | "macro"
            )
        };
        let key = first.to_ascii_lowercase();
        if structural(&second.to_ascii_lowercase()) || (structural(&key) && !indented) {
            return Err("MOT structural directives require indentation and no label");
        }
        let replacement = match key.as_str() {
            // Compare after substitution. A macro can call a second macro
            // defined later in the header, so defer those calls as well.
            "ifc" | "ifnc" if !in_macro => {
                let (left, right) = rest.split_once(',').ok_or(COMPARE)?;
                let equal = quoted(left).ok_or(COMPARE)? == quoted(right).ok_or(COMPARE)?;
                format!(".if {}", u8::from(equal == (key == "ifc")))
            }
            "ifd" | "ifnd" => {
                return Err(
                    "IFD/IFND requires an unlabelled module-level condition outside MACRO and REPT",
                )
            }
            "if" | "ifeq" | "ifne" | "rept" => {
                if !scalar(rest) {
                    return Err(OPERAND);
                }
                match key.as_str() {
                    "if" => format!(".if {rest}"),
                    "ifeq" => format!(".if ({rest}) == 0"),
                    "ifne" => format!(".if ({rest}) != 0"),
                    _ => {
                        self.groups.push(Group::Repeat);
                        format!(".for {rest}")
                    }
                }
            }
            "else" | "endc" | "endif" => {
                if !rest.is_empty() && !rest.starts_with('*') {
                    return Err("MOT ELSE/ENDC/ENDIF do not accept operands or labels");
                }
                if key == "else" {
                    ".else".into()
                } else {
                    ".endif".into()
                }
            }
            "endr" | "endm" => {
                if !rest.is_empty() {
                    return Err("MOT ENDR/ENDM do not accept operands or labels");
                }
                let expected = if key == "endr" {
                    Group::Repeat
                } else {
                    Group::Macro
                };
                if !matches!(
                    (self.groups.last(), expected),
                    (Some(Group::Repeat), Group::Repeat) | (Some(Group::Macro), Group::Macro)
                ) {
                    return Err("MOT ENDR/ENDM has no matching REPT/MACRO in this file");
                }
                self.groups.pop();
                if key == "endr" {
                    ".endfor".into()
                } else {
                    ".endsegment".into()
                }
            }
            "macro" => return Err(MACRO),
            // Column one is the label field. An included macro can have
            // the same name as a data label (e.g. INTNAME in the SDK).
            _ if !indented && ident(first) && super::mot::is_data(&second.to_ascii_lowercase()) => {
                return Ok(substituted);
            }
            _ if !in_macro && self.macros.contains_key(&key) => {
                if self.macros[&key] != first {
                    return Err("MOT macro invocation differs in case from the definition");
                }
                if !indented {
                    return Err("MOT macro invocations require indentation and no label");
                }
                // Parenthesized and named argument lists mean something else
                // to the shared macro engine. Retain only plain legacy calls.
                let rest = macro_operands(rest);
                let rest = rest.strip_suffix(',').unwrap_or(rest);
                if rest.starts_with('(')
                    || rest.contains('=')
                    || rest.replace("<<", "").contains(['<', '>'])
                {
                    return Err(MACRO);
                }
                if self.unique.contains(first) {
                    if opcore::macro_processor::split_macro_arguments(rest).len() > 8 {
                        return Err(MACRO);
                    }
                    if self.capturing() {
                        return Err("A macro using \\@ cannot be bound once for a repeated body");
                    }
                    self.sequence += 1;
                    let comma = if rest.is_empty() { "" } else { "," };
                    format!(
                        ".__mot_unique_{first} __mot_call_{}_{comma}{rest}",
                        self.sequence
                    )
                } else {
                    format!(".__mot_macro_{first} {rest}")
                }
            }
            _ => return Ok(substituted),
        };
        Ok(Some(format!(" {replacement}")))
    }
}

const COMPARE: &str = "IFC/IFNC require two simple quoted strings";

fn quoted(text: &str) -> Option<&str> {
    let text = text.trim();
    let quote @ ('\'' | '"') = text.chars().next()? else {
        return None;
    };
    text[1..]
        .strip_suffix(quote)
        .filter(|s| s.is_ascii() && !s.contains([quote, '\\']))
}

fn macro_operands(rest: &str) -> &str {
    let (operands, comment) = word(rest);
    if comment.starts_with('*') && !operands.contains(['"', '\'']) {
        operands
    } else {
        rest
    }
}

fn word(text: &str) -> (&str, &str) {
    let end = text.find(char::is_whitespace).unwrap_or(text.len());
    (&text[..end], text[end..].trim())
}

pub(super) fn ident(text: &str) -> bool {
    text.bytes()
        .next()
        .is_some_and(|c| c.is_ascii_alphabetic() || c == b'_')
        && text.bytes().all(|c| c.is_ascii_alphanumeric() || c == b'_')
}

/// Restrict the common numeric grammar rather than assuming two assemblers'
/// operators, current-address notation, strings and local names agree.
pub(super) fn scalar(text: &str) -> bool {
    expression(text, false)
}

pub(super) fn assignment(text: &str) -> Option<String> {
    let (value, tail) = word(text);
    if !tail.is_empty() {
        // With vasm's default whitespace rules this is a comment field.
        // Keep single-space arithmetic-looking tails out of the verified subset.
        let gap = &text[value.len()..text.len() - tail.len()];
        if !(gap.contains('\t') || gap.len() >= 2) || !tail.starts_with('*') {
            return None;
        }
    }
    (expression(value, true) && !value.contains('.')).then(|| value.replace('!', "|"))
}

fn expression(text: &str, assignment: bool) -> bool {
    let bytes = text.as_bytes();
    // Vasm binds e.g. 1+2<<3 as 1+(2<<3), unlike opForge. Require
    // parentheses when bitwise and arithmetic operations are combined.
    let mut groups = Vec::new();
    let mut operator = None;
    let (mut i, mut operand) = (0, true);
    while i < bytes.len() {
        if assignment && !operand && matches!(bytes[i], b'+' | b'-' | b'*' | b'!' | b'&' | b'<') {
            let kind = match bytes[i] {
                b'+' | b'-' | b'*' => b'+',
                other => other,
            };
            if operator.replace(kind).is_some_and(|prev| prev != kind) {
                return false;
            }
        }
        match bytes[i] {
            b' ' | b'\t' => return false,
            b'+' | b'-' => {
                operand = true;
                i += 1;
            }
            b'*' | b'!' | b'&' if assignment && !operand => {
                operand = true;
                i += 1;
            }
            b'<' if assignment && !operand && bytes.get(i + 1) == Some(&b'<') => {
                operand = true;
                i += 2;
            }
            b'~' if assignment && operand => {
                i += 1;
            }
            b'\''
                if assignment
                    && operand
                    && bytes.get(i + 1).is_some_and(u8::is_ascii_alphanumeric)
                    && bytes.get(i + 2) == Some(&b'\'') =>
            {
                operand = false;
                i += 3;
            }
            b'(' if operand => {
                groups.push(operator.take());
                i += 1;
            }
            b')' if !operand && !groups.is_empty() => {
                operator = groups.pop().unwrap();
                i += 1;
            }
            _ if operand => {
                let start = i;
                if bytes[i] == b'$' {
                    i += 1;
                    let digits = i;
                    while i < bytes.len() && bytes[i].is_ascii_hexdigit() {
                        i += 1;
                    }
                    if digits == i {
                        return false;
                    }
                } else if bytes[i] == b'.'
                    && bytes.get(i + 1).is_some_and(|c| (b'1'..=b'9').contains(c))
                {
                    i += 2;
                } else {
                    while i < bytes.len() && (bytes[i].is_ascii_alphanumeric() || bytes[i] == b'_')
                    {
                        i += 1;
                    }
                    let token = &text[start..i];
                    if !ident(token)
                        && (token.is_empty() || !token.bytes().all(|c| c.is_ascii_digit()))
                    {
                        return false;
                    }
                }
                operand = false;
            }
            _ => return false,
        }
    }
    !operand && groups.is_empty()
}

fn positional(line: &str) -> Result<Option<String>, &'static str> {
    if !line.contains('\\') {
        return Ok(None);
    }
    let mut out = String::new();
    let mut chars = line.chars().peekable();
    while let Some(c) = chars.next() {
        if c != '\\' {
            out.push(c);
            continue;
        }
        match chars.next() {
            Some('@')
                if !line.contains(['"', '\''])
                    && (out.ends_with(|c: char| c.is_ascii_alphabetic() || c == '_')
                        || chars
                            .peek()
                            .is_some_and(|c| c.is_ascii_alphabetic() || *c == '_')) =>
            {
                out.push_str("\\@");
            }
            // Only unsuffixed macro calls are recognized by this profile.
            Some('0')
                if word(line.trim()).1 == "'\\0',''"
                    && matches!(
                        word(line.trim()).0.to_ascii_lowercase().as_str(),
                        "ifc" | "ifnc"
                    ) => {}
            Some(n @ '1'..='9') if !chars.peek().is_some_and(char::is_ascii_digit) => {
                out.push('.');
                out.push(n);
            }
            _ => return Err(MACRO),
        }
    }
    Ok(Some(out))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn lowers_groups_and_positional_arguments_without_scopes() {
        let mut state = Structure::default();
        assert_eq!(
            state.translate("emit macro").unwrap().as_deref(),
            Some("__mot_macro_emit .segment")
        );
        assert!(state.capturing());
        assert_eq!(
            state.translate(" rept \\1").unwrap().as_deref(),
            Some(" .for .1")
        );
        assert_eq!(
            state.translate(" dc.b \\2").unwrap().as_deref(),
            Some(" dc.b .2")
        );
        assert_eq!(
            state.translate(" endr").unwrap().as_deref(),
            Some(" .endfor")
        );
        assert!(state.capturing());
        assert_eq!(
            state.translate(" endm").unwrap().as_deref(),
            Some(" .endsegment")
        );
        assert!(!state.capturing());
        assert_eq!(
            state.translate(" emit 2,7").unwrap().as_deref(),
            Some(" .__mot_macro_emit 2,7")
        );
        assert!(state.translate(" EMIT 2,7").is_err());
    }

    #[test]
    fn rejects_unverified_syntax() {
        for input in [
            " ifd flag",
            " ifnd flag",
            " ifeq *",
            " rept 0x10",
            " ifne 1,2",
            "ifne 1",
            " endm",
            " endr",
            " macro emit named",
            "name: if 1",
        ] {
            assert!(Structure::default().translate(input).is_err(), "{input}");
        }
        assert!(scalar("-(flag+2)-$10"));
        assert!(!scalar("$"));
        assert!(!scalar("a b"));
    }
}
