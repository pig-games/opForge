// SPDX-License-Identifier: GPL-3.0-or-later
//! Opt-in Motorola source notation. Original instruction and DC encoding stays
//! with the package. Explicit alignment lowers to a shared directive.
use super::mot_structure::ident as plain_label;
use opcore::macro_processor::{split_macro_arguments, SourceStatement};
use opcore::parser::{BinaryOp, Expr, UnaryOp};
use opcore::services::{parse_expression, tokenize_line};
use opcore::text_utils::split_comment;
use registry::registry::{SourceHandling, SourceIssue, SourceRewrite};
use std::collections::HashMap;
use std::sync::LazyLock;

static RULES: LazyLock<HashMap<&str, (&str, &str)>> = LazyLock::new(|| {
    include_str!("mot_rules.tsv")
        .lines()
        .map(|line| {
            let (key, rule) = line.split_once('\t').unwrap();
            (key, rule.split_once('\t').unwrap())
        })
        .collect()
});

pub(super) fn is_keyword(name: &str) -> bool {
    RULES.contains_key(name.to_ascii_lowercase().as_str())
}

pub(super) fn unsigned(token: &str) -> Option<u32> {
    if let Some(hex) = token.strip_prefix('$') {
        if !hex.bytes().all(|c| c.is_ascii_hexdigit()) {
            return None;
        }
        u32::from_str_radix(hex, 16).ok()
    } else if token.bytes().all(|c| c.is_ascii_digit()) {
        token.parse().ok()
    } else {
        None
    }
}

fn valid_byte(token: &str) -> bool {
    unsigned(token).is_some_and(|n| n <= 255)
}

/// Only D0..D7 to A0..A7 has been checked for this MOVE alias.
pub(super) fn address_move(op: &str, operand: &str) -> Option<&'static str> {
    let replacement = if op.eq_ignore_ascii_case("move.l") {
        RULES["@move.l"].0
    } else if op.eq_ignore_ascii_case("move.w") {
        RULES["@move.w"].0
    } else {
        return None;
    };
    matches!(
        operand.as_bytes(),
        [b'd' | b'D', b'0'..=b'7', b',', b'a' | b'A', b'0'..=b'7']
    )
    .then_some(replacement)
}

// Apollo vasm tolerates text after a name and may ignore the rest of
// the list. Require a comma between every pair and reject case collisions.
fn linkage_names(operand: &str) -> bool {
    let mut names = std::collections::HashSet::new();
    operand.split(',').all(|part| {
        let name = part.trim_matches([' ', '\t']);
        plain_label(name) && names.insert(name.to_ascii_uppercase())
    })
}

fn section_spec(operand: &str) -> bool {
    let Some((name, flags)) = operand.split_once(',') else {
        return false;
    };
    let flags = flags.to_ascii_lowercase();
    let kind = match flags.split_once('_') {
        Some((kind, "c" | "f")) => kind,
        None => &flags,
        _ => return false,
    };
    plain_label(name) && matches!(kind, "code" | "data" | "bss")
}

/// Check both the spelling seen by the caller and the exported name. A renamed
/// or qualified import must not hide a label or broaden the operand grammar.
pub fn validate_statement(call: SourceStatement<'_>) -> Result<(), &'static str> {
    let tail = &call.code[call.keyword.end..];
    let operand = tail.trim_matches([' ', '\t']);
    let declared = call.declared_keyword.to_ascii_lowercase();
    let visible = call.code[call.keyword.clone()].to_ascii_lowercase();
    if matches!(declared.as_str(), "equ" | "set") || matches!(visible.as_str(), "equ" | "set") {
        // Only canonical calls went through the compact-expression checks
        // and the assignment name mapper. An alias cannot skip either.
        return (visible == declared
            && call.profile_bound
            && call.reviewed_library
            && call.labelled
            && plain_label(call.code[..call.keyword.start].trim_end())
            && tail.starts_with([' ', '\t']))
        .then_some(())
        .ok_or("EQU/SET requires a column-one name and the canonical compat.mot statement");
    }
    if visible != declared && RULES.contains_key(visible.as_str()) {
        // An alias must not make one legacy operation look like another.
        return Err(RULES["@ambiguous"].1);
    }
    if (super::mot_helpers::speed_instruction(&declared).is_some()
        || super::mot_helpers::speed_instruction(&visible).is_some())
        && (!call.profile_bound || declared != visible)
    {
        return Err("Use the checked compat.mot quick helper without an alias");
    }
    if (declared == "mot_mask3" || visible == "mot_mask3")
        && (!call.profile_bound || declared != visible)
    {
        return Err("Use the checked compat.mot mask helper without an alias");
    }
    if call.profile_bound {
        if let Some(result) = super::mot_helpers::validate(&declared, &visible, operand, &call) {
            return result;
        }
    }
    if (matches!(declared.as_str(), "move.l" | "move.w") && call.profile_bound)
        || address_move(&visible, operand).is_some()
    {
        return (call.profile_bound
            && call.reviewed_library
            && address_move(&declared, operand).is_some()
            && (visible == declared || !super::mot_source::instruction(&visible)))
        .then_some(())
        .ok_or("Use the checked compat.mot MOVE alias with D0..D7, A0..A7");
    }
    if matches!(declared.as_str(), "xdef" | "xref" | "section") {
        let valid = if declared == "section" {
            section_spec(operand)
        } else {
            linkage_names(operand)
        };
        return (call.profile_bound
            && call.reviewed_library
            && !call.labelled
            && call.keyword.start != 0
            && tail.starts_with([' ', '\t'])
            && valid
            && !super::mot_source::instruction(&visible))
        .then_some(())
        .ok_or(RULES[declared.as_str()].1);
    }
    if matches!(declared.as_str(), "include" | "incbin") {
        if !call.profile_bound || !call.reviewed_library {
            return Err("Use the supplied compat.mot definition for INCLUDE/INCBIN");
        }
        let labelled_asset = declared == "incbin"
            && visible == declared
            && call.code[..call.keyword.start]
                .trim_end()
                .strip_suffix(':')
                .is_some_and(plain_label);
        return ((!call.labelled || labelled_asset)
            && call.keyword.start != 0
            && tail.starts_with([' ', '\t'])
            && (relative_path(operand).is_some()
                || (declared == "include"
                    && operand.starts_with('\'')
                    && super::mot_source::include_target(call.code).is_some())))
        .then_some(())
        .ok_or(RULES["@path"].1);
    }
    if is_data(&declared) && (declared != "dc.b" || call.profile_bound) {
        if !call.profile_bound {
            return Err(RULES[declared.as_str()].1);
        }
        if !call.reviewed_library {
            return Err("Use the supplied compat.mot definition with its alignment checks");
        }
        let prefix = call.code[..call.keyword.start].trim_end();
        let valid_label = prefix.is_empty()
            || prefix.strip_suffix(':').is_some_and(plain_label)
            || (call.labelled
                && visible == declared
                && plain_label(prefix)
                && !RULES.contains_key(prefix.to_ascii_lowercase().as_str()));
        return (valid_label && tail.starts_with([' ', '\t']) && checked_data(&declared, operand))
            .then_some(())
            .ok_or(RULES[declared.as_str()].1);
    }
    if declared == "cnop" {
        if call.profile_bound && !call.reviewed_library {
            return Err("Use the supplied compat.mot definition with its alignment checks");
        }
        return (matches!(operand, "0,2" | "0,4")
            && call.profile_bound
            && !call.labelled
            && call.keyword.start != 0
            && tail.starts_with([' ', '\t']))
        .then_some(())
        .ok_or(RULES[declared.as_str()].1);
    }
    match declared.as_str() {
        "even" if call.labelled || !operand.is_empty() => Err(RULES["even"].1),
        // Validate the declaration as well as the visible call, even when the
        // alias hides a blocked operation such as a word alignment decision.
        key if visible != declared && RULES.contains_key(key) => {
            scan(&format!(" {declared}{tail}")).map_err(SourceIssue::reason)?;
            scan(call.code).map(|_| ()).map_err(SourceIssue::reason)
        }
        _ => scan(call.code).map(|_| ()).map_err(SourceIssue::reason),
    }
}

pub(super) fn is_data(key: &str) -> bool {
    matches!(
        key,
        "dc.b" | "dc.w" | "dc.l" | "dcb.b" | "dcb.w" | "dcb.l" | "ds.b" | "ds.w" | "ds.l"
    )
}

// Keep the verified expression subset independent of opForge's richer grammar.
// A binary product has two complete operands. A bare location counter, local names,
// escapes, alternate radix spellings and register names require review.
fn data_expression(expr: &Expr) -> bool {
    match expr {
        Expr::Number(text, _) => unsigned(text).is_some(),
        Expr::Identifier(name, _) => plain_label(name),
        Expr::Unary {
            op: UnaryOp::Plus | UnaryOp::Minus,
            expr,
            ..
        } => data_expression(expr),
        Expr::Binary {
            op: BinaryOp::Add | BinaryOp::Subtract | BinaryOp::Multiply | BinaryOp::Divide,
            left,
            right,
            ..
        } => data_expression(left) && data_expression(right),
        _ => false,
    }
}

fn data_item(item: &str, width: u32) -> bool {
    if item.starts_with(['\'', '"']) {
        return width == 8 && valid_bytes(item);
    }
    if item.is_empty()
        || (width == 8 && item.contains(['*', '/']))
        || item.contains(['\'', '"'])
        || item.contains(char::is_whitespace)
    {
        return false;
    }
    let (negative, literal) = if let Some(rest) = item.strip_prefix('-') {
        (true, rest)
    } else {
        (false, item.strip_prefix('+').unwrap_or(item))
    };
    if let Some(value) = unsigned(literal) {
        let max = if negative {
            1_u64 << (width - 1)
        } else {
            (1_u64 << width) - 1
        };
        return u64::from(value) <= max;
    }
    tokenize_line(item, 1)
        .ok()
        .and_then(|tokens| parse_expression(tokens).ok())
        .is_some_and(|expr| data_expression(&expr))
}

fn checked_data(key: &str, operand: &str) -> bool {
    let width = match key.rsplit_once('.').map(|(_, size)| size) {
        Some("b") => 8,
        Some("w") => 16,
        Some("l") => 32,
        _ => return false,
    };
    if key.starts_with("dc.") {
        return split_macro_arguments(operand).iter().all(|item| {
            // Preserve the established conservative comma spacing policy.
            item.trim_end() == item && data_item(item.trim_start(), width)
        }) && !operand.is_empty();
    }
    let parts: Vec<_> = operand.split(',').collect();
    let valid_count = |s| matches!(unsigned(s), Some(1..=65535));
    if key.starts_with("ds.") {
        // Count factors must be positive constants, never unresolved names,
        // zero counts or expressions that can wrap the address space.
        return operand
            .split('*')
            .try_fold(width / 8, |n, factor| n.checked_mul(unsigned(factor)?))
            .is_some_and(|bytes| bytes > 0 && bytes <= i32::MAX as u32);
    }
    match parts.as_slice() {
        [count] => valid_count(count),
        [count, value] => {
            valid_count(count) && unsigned(value).is_some_and(|n| u64::from(n) < (1_u64 << width))
        }
        _ => false,
    }
}

/// Commas, spaces and comment characters are data inside a quoted item.
fn valid_bytes(mut list: &str) -> bool {
    loop {
        if let Some(quote @ (b'\'' | b'"')) = list.bytes().next() {
            let Some((text, rest)) = list[1..].split_once(char::from(quote)) else {
                return false;
            };
            if text.is_empty()
                || !text
                    .bytes()
                    .all(|b| (b' '..=b'~').contains(&b) && b != b'\\')
            {
                return false;
            }
            list = rest;
        } else {
            let end = list.find(',').unwrap_or(list.len());
            if !valid_byte(&list[..end]) {
                return false;
            }
            list = &list[end..];
        }
        if list.is_empty() {
            return true;
        }
        let Some(next) = list.strip_prefix(',') else {
            return false;
        };
        list = next.trim_start_matches([' ', '\t']);
    }
}

pub(super) fn relative_path(operand: &str) -> Option<&str> {
    let path = operand.strip_prefix('"')?.strip_suffix('"')?;
    (path
        .bytes()
        .all(|c| c.is_ascii_alphanumeric() || b"_./-".contains(&c))
        && path.split('/').all(|part| !matches!(part, "" | "." | "..")))
    .then_some(path)
}

/// The spelling scanner and fallback lookup must agree on column-one labels.
struct StatementHead<'a> {
    start: usize,
    labelled: bool,
    token: &'a str,
    operand: &'a str,
}

fn statement_head(line: &str) -> StatementHead<'_> {
    let code = split_comment(line).0;
    let text = code.trim_start_matches([' ', '\t']);
    let label = text.split_once(':').filter(|(name, _)| plain_label(name));
    let statement = label.map_or(text, |(_, rest)| rest.trim_start_matches([' ', '\t']));
    let (token, rest) = statement.split_once([' ', '\t']).unwrap_or((statement, ""));
    StatementHead {
        start: code.len() - statement.len(),
        labelled: label.is_some(),
        token,
        operand: rest.trim_matches([' ', '\t']),
    }
}

/// Select defaults independently of spelling edits. In particular a checked
/// multi-line expansion need not be safe as a one-token migration fix.
pub(super) fn implicit_statement<'a>(
    line: &'a str,
    aliases: &[registry::registry::SyntaxAlias],
) -> Option<&'a str> {
    let StatementHead {
        start,
        token,
        operand,
        ..
    } = statement_head(line);
    let selected = |op: &str, args: &str| {
        if op.eq_ignore_ascii_case("fmul.s") && !super::mot_helpers::word_fmul(args) {
            return false;
        }
        aliases
            .iter()
            .any(|alias| alias.spelling.eq_ignore_ascii_case(op))
    };
    if start == 0 {
        // A selected instruction can follow a plain column-one label.
        // Do not reinterpret a mnemonic itself as a label.
        let op = operand.split_ascii_whitespace().next()?;
        return (plain_label(token)
            && (matches!(op.to_ascii_lowercase().as_str(), "equ" | "set")
                || is_data(&op.to_ascii_lowercase())
                || (selected(op, operand[op.len()..].trim_start())
                    && !super::mot_source::instruction(token))))
        .then_some(op);
    }
    let key = token.to_ascii_lowercase();
    (is_data(&key)
        || matches!(
            key.as_str(),
            "include" | "incbin" | "even" | "cnop" | "xdef" | "xref" | "section"
        )
        || super::mot_helpers::field_op(&key)
        || key == "mot_mask3"
        || super::mot_helpers::speed_instruction(&key).is_some()
        || address_move(token, operand).is_some()
        || selected(token, operand))
    .then_some(token)
}

pub fn scan(line: &str) -> Result<Option<SourceRewrite<'_>>, SourceIssue> {
    // Limit this to whole-line banners and titles. Never infer a comment
    // boundary inside the operand field, where whitespace rules vary.
    if let Some(tail) = line.strip_prefix('*') {
        let text = tail.trim_matches([' ', '\t']);
        if tail.starts_with('*')
            || tail.starts_with("------")
            || (tail.starts_with([' ', '\t']) && text.starts_with("==="))
            || text.bytes().all(|c| c == b'*')
            || (tail.starts_with([' ', '\t']) && !text.starts_with('='))
        {
            return Ok(Some(SourceRewrite {
                token: 0..1,
                replacement: RULES["@comment"].0,
                handling: SourceHandling::Lower,
            }));
        }
    }
    let StatementHead {
        start,
        labelled,
        token,
        operand,
    } = statement_head(line);
    if token.starts_with('*') {
        return Err(SourceIssue::Invalid(RULES["@ambiguous"].1));
    }
    let key = token.to_ascii_lowercase();
    if let Some(replacement) = address_move(token, operand) {
        if start != 0 {
            return Ok(Some(SourceRewrite {
                token: start..start + token.len(),
                replacement,
                handling: SourceHandling::AsWritten,
            }));
        }
    }
    let Some(&(replacement, reason)) = RULES.get(key.as_str()) else {
        if start == 0
            && operand
                .split_ascii_whitespace()
                .next()
                .is_some_and(|s| RULES.contains_key(s.to_ascii_lowercase().as_str()))
        {
            if operand.split_once([' ', '\t']).is_some_and(|(op, args)| {
                let op = op.to_ascii_lowercase();
                is_data(&op)
                    && plain_label(token)
                    && !RULES.contains_key(key.as_str())
                    && checked_data(&op, args.trim_start_matches([' ', '\t']))
            }) {
                return Err(SourceIssue::RequiresStatement(RULES["@string"].1));
            }
            return Err(SourceIssue::Invalid(RULES["@ambiguous"].1));
        }
        return Ok(None);
    };
    if start == 0 {
        return Err(SourceIssue::Invalid(RULES["@ambiguous"].1));
    }
    if is_data(&key) && checked_data(&key, operand) && !(key == "dc.b" && valid_bytes(operand)) {
        return Err(SourceIssue::RequiresStatement(reason));
    }
    let handling = match key.as_str() {
        "incbin" if labelled && relative_path(operand).is_some() => {
            return Err(SourceIssue::RequiresStatement(RULES["@path"].1));
        }
        "include" | "incbin" if !labelled => SourceHandling::LocalFile(
            relative_path(operand).ok_or(SourceIssue::Invalid(RULES["@path"].1))?,
            RULES["@path"].1,
        ),
        "include" | "incbin" => return Err(SourceIssue::Invalid(RULES["@path"].1)),
        "dc.b" if valid_bytes(operand) => SourceHandling::AsWritten,
        "even" if !labelled && operand.is_empty() => SourceHandling::AsWritten,
        "xdef" | "xref" if !labelled && linkage_names(operand) => {
            return Err(SourceIssue::RequiresStatement(reason));
        }
        "section" if !labelled && section_spec(operand) => {
            return Err(SourceIssue::RequiresStatement(reason));
        }
        "cnop" if !labelled && matches!(operand, "0,2" | "0,4") => {
            return Err(SourceIssue::RequiresStatement(reason));
        }
        _ => return Err(SourceIssue::Invalid(reason)),
    };
    Ok(Some(SourceRewrite {
        token: start..start + token.len(),
        replacement,
        handling,
    }))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn token_fixit_preserves_label_and_trailing_text() {
        let line = "data: Dc.B $12,255 ; INCLUDE \"untouched\"";
        let change = scan(line).unwrap().unwrap();
        let fix = change.fixit(Some("scene.s".into()), 7);
        assert_eq!(
            (fix.line, fix.col_start, fix.col_end),
            (7, Some(7), Some(11))
        );
        let mut output = line.to_owned();
        output.replace_range(change.token, &fix.replacement);
        assert_eq!(output, "data: .byte $12,255 ; INCLUDE \"untouched\"");
    }

    #[test]
    fn literal_delimiters_and_alignment_are_token_edits() {
        let line = r#"msg: DC.B "A,B;C * D",0,'x;*',",",$ff ; keep"#;
        let change = scan(line).unwrap().unwrap();
        assert_eq!(&line[change.token], "DC.B");
        assert!(matches!(change.handling, SourceHandling::AsWritten));
        for banner in [
            "* text",
            "****",
            "*",
            "*\tDC.B 1",
            "*------ heading",
            "* === Title",
        ] {
            let change = scan(banner).unwrap().unwrap();
            assert_eq!(change.token, 0..1);
            assert_eq!(change.replacement, ";");
        }
        let even = scan("    Even ; pad").unwrap().unwrap();
        assert!(matches!(even.handling, SourceHandling::AsWritten));
        assert_eq!(even.replacement, ".align 2, 0");
    }

    #[test]
    fn repeat_is_reserved_for_checked_statements_and_never_a_token_fix() {
        for args in ["1,0", "$03,255", "65535,$ff"] {
            assert!(matches!(
                scan(&format!(" DCB.B {args}")),
                Err(SourceIssue::RequiresStatement(_))
            ));
        }
        for args in [
            "0,1", "65536,1", "-1,1", "$10000,1", "1,256", "1,$100", "1,-1", "1, 2", "1,2,3",
            "n,0", "1,byte", "1,'A'", "1,1+2", "1,*",
        ] {
            assert!(
                matches!(
                    scan(&format!(" DCB.B {args}")),
                    Err(SourceIssue::Invalid(_))
                ),
                "{args}"
            );
        }
    }

    #[test]
    fn guarded_data_requires_statement_expansion_and_width_checks() {
        for line in [
            " DC.W $4e7a,$1809",
            " DC.W 1, 2,3",
            " DC.L 0,4294967295",
            " DCB.W 65535,$ffff",
            " DCB.L $ff,$ffffffff",
            " DC.L 1,symbol",
            "label: DC.W 1",
            " CNOP 0,2",
            " CNOP 0,4",
        ] {
            assert!(
                matches!(scan(line), Err(SourceIssue::RequiresStatement(_))),
                "{line}"
            );
        }
        for line in [
            " DC.W 1,,3",
            " DC.W 1 ,2",
            " DC.W $10000,0",
            " DC.L $100000000",
            " DCB.L 0,3",
            " DCB.W 2,$10000",
            " DCB.L 1,2,3",
            " CNOP 2,4",
            " CNOP 0,8",
            " CNOP 0, 4",
        ] {
            assert!(matches!(scan(line), Err(SourceIssue::Invalid(_))), "{line}");
        }
    }

    #[test]
    fn ambiguous_forms_never_produce_fixes() {
        for line in [
            " DC.W $1234",
            " DC.L 5",
            " DC.B 256",
            " DC.B 1 ,2",
            " DC.B *",
            " * comment",
            "*=$400",
            "* = $400",
            "INCLUDE \"a.i\"",
            " include \"SYS:a.i\"",
            " include \"../a.i\"",
            r#" DC.B "a;b"#,
            r#" DC.B "a;b",*"#,
            r#" DC.B "a""b""#,
            r#" DC.B "a\nb""#,
            r#" DC.B "é""#,
            " DC.B ''",
            " DC.B 'X',",
            " DC.B 'X' 1",
            " DC.B 'X' ,1",
            "p: EVEN",
            " EVEN 2",
            "EVEN",
            "label DC.B 1",
            " DS.B 2",
            " SECTION video,data_c",
            " XREF external",
            " IFNE test",
        ] {
            assert!(scan(line).is_err(), "{line}");
        }
        for line in [
            " .include \"a.i\"",
            " .byte 1",
            " move.l d0,d1",
            " ; DC.B 5",
        ] {
            assert!(scan(line).unwrap().is_none(), "{line}");
        }
    }
}
