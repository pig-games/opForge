// SPDX-License-Identifier: GPL-3.0-or-later
//! Physical source translations that need more context than a spelling edit.
use super::mot_structure::{assignment, ident, scalar};
use super::table;
use registry::registry::SourceTranslator;

mod lex;
mod names;
use lex::code as instruction_code;

pub(super) fn decode(default: types::source_map::SourceSyntax, bytes: &[u8]) -> Option<String> {
    lex::decode(default, bytes)
}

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
    search_binary_roots: bool,
    global: Option<String>,
    references: std::collections::HashSet<String>,
}

pub(super) fn translator() -> Box<dyn SourceTranslator> {
    Box::<Module>::default()
}

impl SourceTranslator for Module {
    fn search_binary_roots(&self, file: &Option<String>) -> bool {
        self.files
            .get(file)
            .is_some_and(|state| state.search_binary_roots)
    }

    fn translate(
        &mut self,
        lines: &[String],
        site: registry::registry::TranslationSite<'_>,
        continuation: &dyn Fn(usize) -> bool,
        declared: &dyn Fn(&str) -> Result<bool, &'static str>,
    ) -> Result<Option<Vec<String>>, &'static str> {
        let skipping = site.skipping;
        let file = site.file;
        let first = opcore::text_utils::split_comment(&lines[0]).0;
        let mut state = self.structure.clone();
        let code = instruction_code(first);
        if !first.trim().is_empty() && code.is_empty() {
            // Physical comment text may contain legacy positional sigils.
            // Suppress fragments created at unquoted backslashes as well.
            let count = (1..lines.len()).take_while(|i| continuation(*i)).count();
            return Ok(Some(vec![String::new(); count + 1]));
        }
        if first.trim().is_empty() || first.starts_with('*') {
            return Ok(None);
        }
        if first.starts_with([' ', '\t']) {
            let (op, name) = fields(code);
            if op.eq_ignore_ascii_case("incdir") {
                // A foreign assign has no implicit host authority. Only allow
                // the portable build to supply its search paths explicitly.
                if skipping {
                    return Ok(Some(vec![String::new()]));
                }
                if site.has_search_roots && lex::assign_directory(name) {
                    let state = self.files.entry(file).or_default();
                    if state.search_binary_roots {
                        return Err("Only one INCDIR per physical file is supported");
                    }
                    state.search_binary_roots = true;
                    return Ok(Some(vec![String::new()]));
                }
                return Err(
                    "INCDIR requires a quoted Amiga directory assign and explicit -I search roots",
                );
            }
            let negated = op.eq_ignore_ascii_case("ifnd");
            if negated || op.eq_ignore_ascii_case("ifd") {
                if let Some(original) = site.unexpanded {
                    let (keyword, before) = fields(instruction_code(
                        opcore::text_utils::split_comment(original).0,
                    ));
                    if keyword.eq_ignore_ascii_case(op) && ident(before) && before != name {
                        return Ok(Some(vec![format!(" .if {}", u8::from(!negated))]));
                    }
                }
                if !ident(name) {
                    return Err("IFD/IFND expects a plain assembler symbol");
                }
                let selected =
                    !skipping && (self.names.declared(name, lines, declared)? != negated);
                return Ok(Some(vec![format!(" .if {}", u8::from(selected))]));
            }
        }
        let Some(row) = state.translate(code)? else {
            if skipping {
                return Ok(None);
            }
            let mapped = self.names.rewrite(code)?;
            let row = self.files.entry(file).or_default().ordinary(
                mapped.as_deref().unwrap_or(code),
                site.optimizations == Some("vasm-speed")
                    && site.cpu == crate::m68080::module::CPU_ID,
                site.visible,
            )?;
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
        || name.eq_ignore_ascii_case("move16")
        || table::has_fpu_mnemonic(name)
}

// Accept trailing prose after complete operands only. Expressions and quoted
// text must never be split on an arithmetic or literal star.
pub(super) fn editor_code(line: &str) -> &str {
    let line = instruction_code(line);
    let (op, args) = fields(line);
    // Angle includes use SDK lookup directly, bypassing the statement.
    if op.eq_ignore_ascii_case("include") && args.starts_with('<') {
        return "";
    }
    if !line.starts_with([' ', '\t']) {
        let (_, rest) = fields(line);
        let (op, args) = fields(rest);
        if matches!(op.to_ascii_lowercase().as_str(), "equ" | "set") && assignment(args).is_some() {
            let value = fields(args).0;
            return &line[..line.trim_end().len() - args.len() + value.len()];
        }
    }
    line
}

pub(super) fn include_target(line: &str) -> Option<String> {
    let (op, arg) = fields(opcore::text_utils::split_comment(line).0);
    if !line.starts_with([' ', '\t']) || !op.eq_ignore_ascii_case("include") {
        return None;
    }
    let quoted = if let Some(path) = arg
        .strip_prefix('<')
        .and_then(|s| s.strip_suffix('>'))
        .or_else(|| arg.strip_prefix('\'').and_then(|s| s.strip_suffix('\'')))
    {
        format!("\"{path}\"")
    } else {
        arg.to_owned()
    };
    super::mot::relative_path(&quoted).map(str::to_owned)
}

// Only accept transformations we can reproduce from this physical call.
// In particular, never paste private SDK name mappings into the user's file.
pub(super) fn project_preview(original: &str, actual: &str, body: &mut String) -> bool {
    let code = instruction_code(opcore::text_utils::split_comment(original).0);
    if code == actual {
        return true;
    }
    let mut file = File::default();
    let (op, args) = fields(code);
    if let Some(local) = args.strip_prefix('.').filter(|name| ident(name)) {
        let (_, mapped) = fields(actual);
        let Some((length, rest)) = mapped
            .strip_prefix("__mot_local_")
            .and_then(|s| s.split_once('_'))
        else {
            return false;
        };
        let Some(owner) = rest.strip_suffix(&format!("_{local}")) else {
            return false;
        };
        let Some((owner, _)) = owner.rsplit_once('_') else {
            return false;
        };
        if !ident(owner) || length.parse::<usize>().ok() != Some(owner.len()) || !instruction(op) {
            return false;
        }
        file.global = Some(owner.to_owned());
        let Some(prefix) = body.strip_suffix(mapped) else {
            return false;
        };
        *body = format!("{prefix}{args}");
    }
    file.ordinary(code, false, &|_| false)
        .ok()
        .flatten()
        .as_deref()
        == Some(actual)
}

impl File {
    fn ordinary(
        &mut self,
        code: &str,
        speed: bool,
        visible: &dyn Fn(&str) -> bool,
    ) -> Result<Option<String>, &'static str> {
        let (head, rest) = fields(code);
        let indented = code.starts_with([' ', '\t']);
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
            let value = if let Some(offset) = tail.strip_prefix('*') {
                if !(offset.is_empty() || offset.starts_with(['+', '-']) && scalar(offset)) {
                    return Err("Ambiguous '*' in EQU or SET");
                }
                ["$", offset].concat()
            } else {
                assignment(tail).ok_or("EQU/SET requires a supported compact expression")?
            };
            return Ok(Some(format!("{head} {second} {value}")));
        }

        // An indented dot-name is always a directive or template call.
        // Leave zero-argument block boundaries to the shared parser.
        let name = head.strip_suffix(':').unwrap_or(head);
        let local = name.strip_prefix('.').filter(|name| ident(name));
        if !indented && !head.ends_with(':') && rest.is_empty() && visible(head) {
            return Ok(None);
        }
        let bare_local = !indented
            && local.is_some()
            && self.global.is_some()
            && (self.references.contains(name)
                || instruction(second)
                || super::mot::is_data(&second.to_ascii_lowercase())
                || rest.is_empty()
                    && !matches!(
                        head.to_ascii_lowercase().as_str(),
                        ".end"
                            | ".endif"
                            | ".else"
                            | ".endsection"
                            | ".endmodule"
                            | ".endnamespace"
                            | ".endmacro"
                            | ".endm"
                            | ".endsegment"
                            | ".ends"
                            | ".endstatement"
                            | ".bend"
                            | ".endblock"
                            | ".endfor"
                            | ".endwhile"
                            | ".endswitch"
                            | ".endmatch"
                            | ".pub"
                            | ".priv"
                            | ".break"
                            | ".default"
                            | ".block"
                    ));
        let labelled = bare_local
            || head.ends_with(':')
            || (!indented
                && ident(head)
                && !super::mot::is_keyword(head)
                && (rest.is_empty()
                    || instruction(second)
                    || second.eq_ignore_ascii_case("incbin")
                    || super::mot::is_data(&second.to_ascii_lowercase())));
        let mut replacement = None;
        if labelled {
            if let Some(local) = local {
                replacement = Some(format!("{}: {rest}", self.local(local)?));
            } else if ident(name) && !instruction(name) {
                self.global = Some(name.to_string());
                self.references.clear();
                if !head.ends_with(':') {
                    replacement = Some(format!("{name}: {rest}"));
                }
            }
        }
        let (op, args) = if labelled {
            (second, tail)
        } else {
            (head, rest)
        };
        let mut mapped_args = None;
        if args.contains('.') && instruction(op) {
            let prefix = args
                .rsplit_once(',')
                .map_or("", |(s, _)| &args[..s.len() + 1]);
            if let Some(target) = args[prefix.len()..]
                .trim_start()
                .strip_prefix('.')
                .filter(|text| ident(text))
            {
                self.references.insert(format!(".{target}"));
                mapped_args = Some(format!("{prefix}{}", self.local(target)?));
            }
        }
        let with_label = |body: String| -> Result<String, &'static str> {
            if !labelled {
                Ok(format!(" {body}"))
            } else if let Some(local) = local {
                Ok(format!("{}: {body}", self.local(local)?))
            } else {
                Ok(format!("{name}: {body}"))
            }
        };
        let args = mapped_args.as_deref().unwrap_or(args);
        if mapped_args.is_some() {
            replacement = Some(with_label(format!("{op} {args}"))?);
        }
        if super::mot::address_move(op, args).is_some() || visible(op) {
            return Ok(replacement);
        }
        let operands = super::mot_operands::Operands::new(args);
        if speed {
            if let Some(body) = super::mot_operands::speed(op, &operands)
                .or_else(|| super::mot_speed::translate(op, &operands))
                .or_else(|| super::mot_relax::translate(op, args))
            {
                return Ok(Some(with_label(body)?));
            }
        }
        let normalized = super::mot_operands::translate(op, operands)?;
        if speed {
            let (op, args) = normalized.as_deref().map(fields).unwrap_or((op, args));
            if let Some(body) = super::mot_relax::pc_source(op, args) {
                return Ok(Some(with_label(body)?));
            }
        }
        if let Some(body) = normalized {
            return Ok(Some(with_label(body)?));
        }
        Ok(replacement)
    }

    fn local(&self, name: &str) -> Result<String, &'static str> {
        let owner = self
            .global
            .as_ref()
            .ok_or("Dot-local label needs a preceding global label in the same file")?;
        // Keep the readable suffix while preserving exact local spelling in
        // the assembler's case-folding symbol table.
        let case: String = name
            .bytes()
            .map(|b| if b.is_ascii_uppercase() { '1' } else { '0' })
            .collect();
        Ok(format!("__mot_local_{}_{owner}_{case}_{name}", owner.len()))
    }
}
