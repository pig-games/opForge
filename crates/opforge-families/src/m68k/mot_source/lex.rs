// SPDX-License-Identifier: GPL-3.0-or-later
//! Physical Motorola comments, before the statement and operand parsers.
use super::{fields, instruction};
use types::source_map::SourceSyntax;

pub(super) fn decode(default: SourceSyntax, bytes: &[u8]) -> Option<String> {
    let text: String = bytes.iter().copied().map(char::from).collect();
    let mut profile = opcore::source_syntax::FileSyntax::new(default);
    for line in text.lines() {
        let line = profile.consume(line).ok()?;
        if line.is_ascii() {
            continue;
        }
        let text = opcore::text_utils::split_comment(line).0;
        if !text.is_ascii() && (profile.syntax() != SourceSyntax::Mot || !code(text).is_ascii()) {
            return None;
        }
    }
    (profile.syntax() == SourceSyntax::Mot).then_some(text)
}

// A star inside a quoted item or a compact expression is never a delimiter.
// Bare location-counter operands and assignments stay with the parser.
pub(super) fn code(line: &str) -> &str {
    if !line.contains('*') {
        return line;
    }
    let text = line.trim_start();
    if let Some(after) = text.strip_prefix('*') {
        return if after.trim_start().starts_with('=') {
            line
        } else {
            ""
        };
    }
    let mut quote = None;
    let mut chars = line.char_indices();
    while let Some((i, c)) = chars.next() {
        if let Some(q) = quote {
            if c == q {
                quote = None;
            } else if c == '\\' {
                chars.next();
            }
            continue;
        }
        if matches!(c, '\'' | '"') {
            quote = Some(c);
            continue;
        }
        if c == '*' && i + 1 == line.len() && line[..i].ends_with('"') {
            let (head, rest) = fields(&line[..i]);
            if head.eq_ignore_ascii_case("incbin") || fields(rest).0.eq_ignore_ascii_case("incbin")
            {
                return &line[..i];
            }
        }
        if c != '*' || !line[..i].ends_with([' ', '\t']) {
            continue;
        }
        let end = line[..i].trim_end();
        let gap = &line[end.len()..i];
        let tail = &line[i + 1..];
        let (head, rest) = fields(end);
        let bare = !end.starts_with([' ', '\t']);
        if bare && rest.is_empty() && (head.ends_with(':') || !instruction(head)) {
            return end;
        }
        let (op, args) = if bare { fields(rest) } else { (head, rest) };
        let key = op.to_ascii_lowercase();
        if args.is_empty() {
            if matches!(
                key.as_str(),
                "rts"
                    | "rte"
                    | "rtr"
                    | "nop"
                    | "reset"
                    | "illegal"
                    | "trapv"
                    | "even"
                    | "endc"
                    | "endm"
                    | "endr"
                    | "else"
            ) {
                return end;
            }
            return line;
        }
        if args.ends_with([',', '+', '-', '(', '/', '*', '=']) && !args.ends_with(")+") {
            return line;
        }
        if op.starts_with('.')
            || !(instruction(op)
                || super::super::mot::is_data(&key)
                || matches!(
                    key.as_str(),
                    "incbin"
                        | "include"
                        | "section"
                        | "equ"
                        | "set"
                        | "cnop"
                        | "xdef"
                        | "xref"
                        | "ifd"
                        | "ifnd"
                ))
        {
            return line;
        }
        // Keep ambiguous arithmetic such as "DC.B 1 * 2" out of the
        // comment path. A tab starts a separate vasm comment field.
        let operand = args.rsplit(',').next().unwrap_or("").trim();
        let register = matches!(
            operand.to_ascii_lowercase().as_bytes(),
            [b'd' | b'a', b'0'..=b'7'] | [b'f', b'p', b'0'..=b'7'] | b"sp"
        );
        if tail.trim_start().starts_with(char::is_numeric)
            && !gap.contains('\t')
            && tail.starts_with(' ')
        {
            return line;
        }
        if (args.contains(',')
            && super::super::mot::is_data(&key)
            && tail.trim_start().starts_with(char::is_alphabetic))
            || gap.contains('\t')
            || tail.trim().is_empty()
            || tail.starts_with('*')
            || register
            || operand.ends_with(')')
            || operand.ends_with(")+")
            || matches!(key.as_str(), "section" | "include" | "incbin")
            || tail
                .split_whitespace()
                .take(2)
                .filter(|s| s.starts_with(char::is_alphabetic))
                .count()
                == 2
        {
            return end;
        }
        return line;
    }
    line
}

pub(super) fn assign_directory(operand: &str) -> bool {
    let Some((volume, directory)) = operand
        .strip_prefix('"')
        .and_then(|s| s.strip_suffix('"'))
        .and_then(|s| s.split_once(':'))
    else {
        return false;
    };
    super::ident(volume)
        && (directory.is_empty()
            || directory
                .strip_suffix('/')
                .is_some_and(|s| s.split('/').all(super::ident)))
}
