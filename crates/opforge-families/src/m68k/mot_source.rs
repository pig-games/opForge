// SPDX-License-Identifier: GPL-3.0-or-later
//! Physical source translations that need more context than a spelling edit.
use super::mot_structure::{assignment, ident, scalar};
use super::table;
use registry::registry::SourceTranslator;

mod names;

#[derive(Default)]
struct Module {
    // Includes share active macro declarations, while each physical file
    // resumes its own dot-local label owner after returning from an include.
    structure: super::mot_structure::Structure,
    files: std::collections::HashMap<Option<String>, File>,
    names: names::Equates,
}

#[derive(Default)]
struct File {
    global: Option<String>,
}

pub(super) fn translator() -> Box<dyn SourceTranslator> {
    Box::<Module>::default()
}

impl SourceTranslator for Module {
    fn translate(
        &mut self,
        lines: &[String],
        file: Option<String>,
        skipping: bool,
        continuation: &dyn Fn(usize) -> bool,
        declared: &dyn Fn(&str) -> Result<bool, &'static str>,
    ) -> Result<Option<Vec<String>>, &'static str> {
        let first = opcore::text_utils::split_comment(&lines[0]).0;
        let mut state = self.structure.clone();
        if first.starts_with('*')
            && (skipping || continuation(1))
            && matches!(super::mot::scan(first), Ok(Some(_)))
        {
            // Physical comment text may contain legacy positional sigils.
            // Suppress fragments created at unquoted backslashes as well.
            let count = (1..lines.len()).take_while(|i| continuation(*i)).count();
            return Ok(Some(vec![String::new(); count + 1]));
        }
        if first.trim().is_empty() || first.starts_with('*') {
            return Ok(None);
        }
        if first.starts_with([' ', '\t']) {
            let (op, name) = fields(first);
            let negated = op.eq_ignore_ascii_case("ifnd");
            if negated || op.eq_ignore_ascii_case("ifd") {
                if !ident(name) {
                    return Err("IFD/IFND expects a plain assembler symbol");
                }
                let selected =
                    !skipping && (self.names.declared(name, lines, declared)? != negated);
                return Ok(Some(vec![format!(" .if {}", u8::from(selected))]));
            }
        }
        let code = instruction_code(first);
        let Some(row) = state.translate(code)? else {
            if skipping {
                return Ok(None);
            }
            let mapped = self.names.rewrite(code)?;
            let row = self
                .files
                .entry(file)
                .or_default()
                .ordinary(mapped.as_deref().unwrap_or(code))?;
            return Ok(row
                .or(mapped)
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
            state.finish_group(&mut output)?;
            // Captured macro bodies are visited after positional expansion.
            // Conditions and repetition bodies are already executable rows.
            if output[0].starts_with(" .if ") || output[0].starts_with(" .for ") {
                for row in &mut output {
                    if let Some(mapped) = self.names.rewrite(row)? {
                        *row = mapped;
                    }
                }
            }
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

pub(super) fn instruction(name: &str) -> bool {
    table::has_mnemonic(name)
        || table::has_m68010_mnemonic(name)
        || table::has_m68020_mnemonic(name)
        || table::has_m68080_mnemonic(name)
        || table::has_fpu_mnemonic(name)
}

// Accept trailing prose after complete operands only. Expressions and quoted
// text must never be split on an arithmetic or literal star.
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
    let Some((before, comment)) = args.split_once('*') else {
        return line;
    };
    // Leave arithmetic-looking tails for the operand parser to diagnose.
    if !comment.trim_start().starts_with(char::is_alphabetic) {
        return line;
    }
    let end = line[..line.trim_end().len() - args.len() + before.len()].trim_end();
    let separated = before.ends_with([' ', '\t']);
    let prose = comment
        .split_whitespace()
        .take(2)
        .filter(|word| word.starts_with(char::is_alphabetic))
        .count()
        == 2;
    if matches!(op.to_ascii_lowercase().as_str(), "dc.b" | "dc.w" | "dc.l")
        && separated
        && prose
        && before
            .trim_end()
            .split(',')
            .all(|v| super::mot::unsigned(v.trim_start()).is_some())
    {
        return end;
    }
    if !instruction(op) {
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
    let address = register.strip_suffix('+').unwrap_or(&register);
    let memory = address
        .strip_suffix(')')
        .and_then(|s| s.rsplit_once('('))
        .is_some_and(|(prefix, base)| {
            (matches!(base.as_bytes(), [b'a', b'0'..=b'7']) || base == "sp")
                && (prefix.is_empty() || prefix == "-" || ident(prefix))
        });
    let local = register.strip_prefix('.').is_some_and(ident) && prose;
    if implied
        || (separated
            && (matches!(register.as_bytes(), [b'a' | b'd', b'0'..=b'7'])
                || register == "sp"
                || memory
                || local))
    {
        return end;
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
        if indented && head.eq_ignore_ascii_case("include") && rest.starts_with(['\'', '<']) {
            let (keyword, end) = if rest.starts_with('<') {
                (".include", '>')
            } else {
                ("INCLUDE", '\'')
            };
            let path = rest[1..]
                .strip_suffix(end)
                .ok_or("Expected a complete SDK include path")?;
            let quoted = format!("\"{path}\"");
            super::mot::relative_path(&quoted)
                .ok_or("SDK includes require a relative path without assigns or traversal")?;
            return Ok(Some(format!(" {keyword} {quoted}")));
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
            } else {
                assignment(tail).ok_or("EQU/SET requires a supported compact expression")?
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
        let with_label = |body: String| -> Result<String, &'static str> {
            if !labelled {
                Ok(format!(" {body}"))
            } else if let Some(local) = local {
                Ok(format!("{}: {body}", self.local(local)?))
            } else {
                Ok(format!("{head} {body}"))
            }
        };
        if super::mot::address_move(op, args).is_some()
            && args.bytes().any(|b| b.is_ascii_uppercase())
        {
            return Ok(Some(with_label(format!(
                "{op} {}",
                args.to_ascii_lowercase()
            ))?));
        }
        if let Some(body) = super::mot_operands::translate(op, args)? {
            return Ok(Some(with_label(body)?));
        }
        if args.contains('.') && instruction(op) {
            let prefix = args
                .rsplit_once(',')
                .map_or("", |(s, _)| &args[..s.len() + 1]);
            if let Some(target) = args[prefix.len()..]
                .trim_start()
                .strip_prefix('.')
                .filter(|text| ident(text))
            {
                replacement = Some(with_label(format!("{op} {prefix}{}", self.local(target)?))?);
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
