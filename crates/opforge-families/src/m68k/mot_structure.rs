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
}

impl Structure {
    pub(super) fn capturing(&self) -> bool {
        !self.groups.is_empty()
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
            if in_macro || !ident(name) || !params.is_empty() {
                return Err(MACRO);
            }
            Arc::make_mut(&mut self.macros).insert(name.to_ascii_lowercase(), name.to_string());
            self.groups.push(Group::Macro);
            // Legacy macros don't introduce lexical scopes. A segment preserves
            // that behavior while reusing the shared positional expansion.
            return Ok(Some(format!("{name} .segment")));
        }
        if matches!(
            second.to_ascii_lowercase().as_str(),
            "if" | "ifeq"
                | "ifne"
                | "ifd"
                | "ifnd"
                | "else"
                | "endc"
                | "endif"
                | "rept"
                | "endr"
                | "endm"
        ) {
            return Err("MOT structural directives require indentation and no label");
        }
        let key = first.to_ascii_lowercase();
        let structural = matches!(
            key.as_str(),
            "if" | "ifeq"
                | "ifne"
                | "ifd"
                | "ifnd"
                | "else"
                | "endc"
                | "endif"
                | "rept"
                | "endr"
                | "endm"
                | "macro"
        );
        if structural && !indented {
            return Err("MOT structural directives require indentation and no label");
        }
        let replacement = match key.as_str() {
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
                if !rest.is_empty() {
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
            _ if self.macros.contains_key(&key) => {
                if self.macros[&key] != first {
                    return Err("MOT macro invocation differs in case from the definition");
                }
                if !indented {
                    return Err("MOT macro invocations require indentation and no label");
                }
                // Parenthesized and named argument lists mean something else
                // to the shared macro engine. Retain only plain legacy calls.
                if rest.starts_with('(') || rest.contains('=') || rest.contains(['<', '>']) {
                    return Err(MACRO);
                }
                format!(".{first} {rest}")
            }
            _ => return Ok(substituted),
        };
        Ok(Some(format!(" {replacement}")))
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
    let bytes = text.as_bytes();
    let (mut i, mut depth, mut operand) = (0, 0usize, true);
    while i < bytes.len() {
        match bytes[i] {
            b' ' | b'\t' => return false,
            b'+' | b'-' => {
                operand = true;
                i += 1;
            }
            b'(' if operand => {
                depth += 1;
                i += 1;
            }
            b')' if !operand && depth > 0 => {
                depth -= 1;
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
    !operand && depth == 0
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
            Some("emit .segment")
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
            Some(" .emit 2,7")
        );
        assert!(state.translate(" EMIT 2,7").unwrap().is_none());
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
