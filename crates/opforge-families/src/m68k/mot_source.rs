// SPDX-License-Identifier: GPL-3.0-or-later
//! Physical source translations that need more context than a spelling edit.
use super::mot_structure::{ident, scalar};
use super::table;
use registry::registry::SourceTranslator;

#[derive(Default)]
struct File {
    global: Option<String>,
    structure: super::mot_structure::Structure,
}

pub(super) fn translator() -> Box<dyn SourceTranslator> {
    Box::<File>::default()
}

impl SourceTranslator for File {
    fn translate(
        &mut self,
        lines: &[String],
        skipping: bool,
        continuation: &dyn Fn(usize) -> bool,
    ) -> Result<Option<Vec<String>>, &'static str> {
        let first = opcore::text_utils::split_comment(&lines[0]).0;
        let mut state = self.structure.clone();
        if first.trim().is_empty() || first.starts_with('*') {
            return Ok(None);
        }
        let code = instruction_code(first);
        let Some(row) = state.translate(code)? else {
            if skipping {
                return Ok(None);
            }
            let row = self.ordinary(code)?;
            return Ok(row
                .or_else(|| (code.len() != first.len()).then(|| code.to_owned()))
                .map(|line| vec![line]));
        };
        let mut output = vec![row];
        while state.capturing() {
            let line = lines
                .get(output.len())
                .ok_or("Unterminated Motorola macro or repetition")?;
            let mut end = output.len() + 1;
            let mut code = opcore::text_utils::split_comment(line).0.to_owned();
            // The common preprocessor splits unquoted backslashes. In a legacy
            // macro body these delimit positional arguments on the same row.
            while end < lines.len() && continuation(end) {
                code.push('\\');
                code.push_str(&lines[end]);
                end += 1;
            }
            let code = instruction_code(&code);
            output.push(state.translate(code)?.unwrap_or_else(|| code.to_owned()));
            output.resize(end, String::new());
        }
        if !skipping {
            self.structure = state;
        }
        Ok(Some(output))
    }
}

fn fields(code: &str) -> (&str, &str) {
    let line = code.trim();
    let end = line.find(char::is_whitespace).unwrap_or(line.len());
    (&line[..end], line[end..].trim_start())
}

fn instruction(name: &str) -> bool {
    table::has_mnemonic(name)
        || table::has_m68010_mnemonic(name)
        || table::has_m68020_mnemonic(name)
        || table::has_m68080_mnemonic(name)
        || table::has_fpu_mnemonic(name)
}

// Only a completed register operand or an operand-free instruction rules out
// multiplication. Never split inside quoted text, data, or immediate values.
fn instruction_code(line: &str) -> &str {
    if !line.contains('*') || line.contains(['"', '\'']) {
        return line;
    }
    let (head, rest) = fields(line);
    let (op, args) = if head.ends_with(':') {
        fields(rest)
    } else {
        (head, rest)
    };
    if !instruction(op) {
        return line;
    }
    let Some((before, comment)) = args.split_once('*') else {
        return line;
    };
    // Leave arithmetic-looking tails for the operand parser to diagnose.
    if !comment.trim_start().starts_with(char::is_alphabetic) {
        return line;
    }
    let register = before
        .rsplit(',')
        .next()
        .unwrap_or("")
        .trim()
        .to_ascii_lowercase();
    let implied = before.is_empty()
        && matches!(
            op.to_ascii_lowercase().as_str(),
            "nop" | "rts" | "rte" | "rtr" | "reset" | "illegal" | "trapv"
        );
    if implied
        || (before.ends_with([' ', '\t'])
            && (matches!(register.as_bytes(), [b'a' | b'd', b'0'..=b'7']) || register == "sp"))
    {
        return line[..line.trim_end().len() - args.len() + before.len()].trim_end();
    }
    line
}

impl File {
    fn ordinary(&mut self, code: &str) -> Result<Option<String>, &'static str> {
        let (head, rest) = fields(code);
        let indented = code.starts_with([' ', '\t']);
        if indented && head.eq_ignore_ascii_case("section") {
            return section(rest).map(Some);
        }
        if indented && head.eq_ignore_ascii_case("include") && rest.starts_with('<') {
            let path = rest
                .strip_prefix('<')
                .and_then(|s| s.strip_suffix('>'))
                .ok_or("Expected INCLUDE <relative/path.i>")?;
            let quoted = format!("\"{path}\"");
            super::mot::relative_path(&quoted)
                .ok_or("SDK includes require a relative path without assigns or traversal")?;
            return Ok(Some(format!(" .include {quoted}")));
        }
        let (second, tail) = fields(rest);
        if !indented
            && ident(head)
            && (second.eq_ignore_ascii_case("equ") || second.eq_ignore_ascii_case("set"))
        {
            let op = if second.eq_ignore_ascii_case("equ") {
                "="
            } else {
                ":="
            };
            let value = if let Some(offset) = tail.strip_prefix('*') {
                if !(offset.is_empty() || offset.starts_with(['+', '-']) && scalar(offset)) {
                    return Err("Ambiguous '*' in EQU or SET");
                }
                ["$", offset].concat()
            } else if scalar(tail) && !tail.contains('.') {
                tail.to_owned()
            } else {
                return Err("EQU/SET requires a compact expression of symbols, literals, + and -");
            };
            return Ok(Some(format!("{head} {op} {value}")));
        }

        // Do not steal a dot-prefixed directive or macro invocation. A local
        // definition needs its colon, and references are instruction operands.
        let name = head.trim_end_matches(':');
        let local = name.strip_prefix('.').filter(|name| ident(name));
        let labelled = head.ends_with(':')
            || (!indented
                && ident(head)
                && (rest.is_empty()
                    || instruction(second)
                    || super::mot::is_data(&second.to_ascii_lowercase())));
        let mut replacement = None;
        if labelled {
            if let Some(local) = local {
                replacement = Some(format!("{}: {rest}", self.local(local)?));
            } else if ident(name) && !instruction(name) {
                self.global = Some(name.to_string());
            }
        }
        let (op, args) = if labelled {
            (second, tail)
        } else {
            (head, rest)
        };
        if args.contains('.') && instruction(op) {
            let prefix = args
                .rsplit_once(',')
                .map_or("", |(s, _)| &args[..s.len() + 1]);
            if let Some(target) = args[prefix.len()..]
                .trim_start()
                .strip_prefix('.')
                .filter(|text| ident(text))
            {
                let start = if labelled {
                    if let Some(local) = local {
                        format!("{}: ", self.local(local)?)
                    } else {
                        format!("{head} ")
                    }
                } else {
                    " ".into()
                };
                replacement = Some(format!("{start}{op} {prefix}{}", self.local(target)?));
            }
        }
        Ok(replacement)
    }

    fn local(&self, name: &str) -> Result<String, &'static str> {
        let owner = self
            .global
            .as_ref()
            .ok_or("Dot-local label needs a preceding global label in the same file")?;
        Ok(format!("__mot_local_{}_{owner}_{name}", owner.len()))
    }
}

fn section(spec: &str) -> Result<String, &'static str> {
    const ERROR: &str =
        "SECTION requires name,CODE|DATA|BSS with optional _C or _F and an explicit .endsection";
    let (name, flags) = spec.split_once(',').ok_or(ERROR)?;
    let flags = flags.to_ascii_lowercase();
    let (kind, memory) = match flags.split_once('_') {
        Some((kind, "c")) => (kind, "chip"),
        Some((kind, "f")) => (kind, "fast"),
        None => (flags.as_str(), "any"),
        _ => return Err(ERROR),
    };
    if !ident(name) || !matches!(kind, "code" | "data" | "bss") {
        return Err(ERROR);
    }
    Ok(format!(" .section {name}, kind={kind}, memory={memory}"))
}
