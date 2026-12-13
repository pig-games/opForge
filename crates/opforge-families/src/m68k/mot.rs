// SPDX-License-Identifier: GPL-3.0-or-later
//! Opt-in Motorola source notation. Original instruction and DC encoding stays
//! with the package. Explicit alignment lowers to a shared directive.
use opcore::macro_processor::SourceStatement;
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

fn unsigned(token: &str) -> Option<u16> {
    if let Some(hex) = token.strip_prefix('$') {
        if !hex.bytes().all(|c| c.is_ascii_hexdigit()) {
            return None;
        }
        u16::from_str_radix(hex, 16).ok()
    } else if token.bytes().all(|c| c.is_ascii_digit()) {
        token.parse().ok()
    } else {
        None
    }
}

fn valid_byte(token: &str) -> bool {
    unsigned(token).is_some_and(|n| n <= 255)
}

fn valid_repeat(operand: &str) -> bool {
    operand
        .split_once(',')
        .is_some_and(|(count, byte)| unsigned(count).is_some_and(|n| n > 0) && valid_byte(byte))
}

/// Check both the spelling seen by the caller and the exported name. A renamed
/// or qualified import must not hide a label or broaden the operand grammar.
pub fn validate_statement(call: SourceStatement<'_>) -> Result<(), &'static str> {
    let tail = &call.code[call.keyword.end..];
    let operand = tail.trim_matches([' ', '\t']);
    let declared = call.declared_keyword.to_ascii_lowercase();
    let visible = call.code[call.keyword].to_ascii_lowercase();
    if visible != declared && RULES.contains_key(visible.as_str()) {
        // An alias must not make one legacy operation look like another.
        return Err(RULES["@ambiguous"].1);
    }
    match declared.as_str() {
        "dcb.b"
            if call.profile_bound
                && !call.labelled
                && tail.starts_with([' ', '\t'])
                && valid_repeat(operand) =>
        {
            Ok(())
        }
        "dcb.b" => Err(RULES["dcb.b"].1),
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
        list = next;
    }
}

fn relative_path(operand: &str) -> Option<&str> {
    let path = operand.strip_prefix('"')?.strip_suffix('"')?;
    (path
        .bytes()
        .all(|c| c.is_ascii_alphanumeric() || b"_./-".contains(&c))
        && path.split('/').all(|part| !matches!(part, "" | "." | "..")))
    .then_some(path)
}

pub fn scan(line: &str) -> Result<Option<SourceRewrite<'_>>, SourceIssue> {
    // Limit this to whole-line banners and titles. Never infer a comment
    // boundary inside the operand field, where whitespace rules vary.
    if let Some(tail) = line.strip_prefix('*') {
        let text = tail.trim_matches([' ', '\t']);
        if text.bytes().all(|c| c == b'*')
            || (tail.starts_with([' ', '\t']) && !text.starts_with('='))
        {
            return Ok(Some(SourceRewrite {
                token: 0..1,
                replacement: RULES["@comment"].0,
                handling: SourceHandling::Lower,
            }));
        }
    }
    let code = split_comment(line).0;
    let text = code.trim_start_matches([' ', '\t']);
    let mut statement = text;
    let label = text.split_once(':').filter(|(name, _)| {
        name.as_bytes()
            .first()
            .is_some_and(|c| c.is_ascii_alphabetic() || *c == b'_')
            && name.bytes().all(|c| c.is_ascii_alphanumeric() || c == b'_')
    });
    if let Some((_, rest)) = label {
        statement = rest.trim_start_matches([' ', '\t']);
    }
    if statement.starts_with('*') {
        return Err(SourceIssue::Invalid(RULES["@ambiguous"].1));
    }
    let (token, rest) = statement.split_once([' ', '\t']).unwrap_or((statement, ""));
    let operand = rest.trim_matches([' ', '\t']);
    let key = token.to_ascii_lowercase();
    let Some(&(replacement, reason)) = RULES.get(key.as_str()) else {
        if code == text
            && label.is_none()
            && operand
                .split_ascii_whitespace()
                .next()
                .is_some_and(|s| RULES.contains_key(s.to_ascii_lowercase().as_str()))
        {
            return Err(SourceIssue::Invalid(RULES["@ambiguous"].1));
        }
        return Ok(None);
    };
    if code == text && label.is_none() {
        return Err(SourceIssue::Invalid(RULES["@ambiguous"].1));
    }
    let handling = match key.as_str() {
        "include" if label.is_none() => SourceHandling::LocalInclude(
            relative_path(operand).ok_or(SourceIssue::Invalid(RULES["@path"].1))?,
            RULES["@path"].1,
        ),
        "include" => return Err(SourceIssue::Invalid(RULES["@path"].1)),
        "dc.b" if valid_bytes(operand) => SourceHandling::AsWritten,
        "even" if label.is_none() && operand.is_empty() => SourceHandling::Lower,
        "dcb.b" if label.is_none() && valid_repeat(operand) => {
            return Err(SourceIssue::RequiresStatement(reason));
        }
        _ => return Err(SourceIssue::Invalid(reason)),
    };
    let start = code.len() - statement.len();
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
        for banner in ["* text", "****", "*", "*\tDC.B 1"] {
            let change = scan(banner).unwrap().unwrap();
            assert_eq!(change.token, 0..1);
            assert_eq!(change.replacement, ";");
        }
        let even = scan("    Even ; pad").unwrap().unwrap();
        assert!(matches!(even.handling, SourceHandling::Lower));
        assert_eq!(even.replacement, ".fill byte, $ & 1, 0");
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
    fn ambiguous_forms_never_produce_fixes() {
        for line in [
            " DC.W $1234",
            " DC.L 5",
            " DC.B 256",
            " DC.B 1, 2",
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
            " DC.B 'X', 1",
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
