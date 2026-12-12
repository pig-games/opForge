// SPDX-License-Identifier: GPL-3.0-or-later
//! Opt-in Motorola source notation. Original instruction and DC encoding stays
//! with the package. Only INCLUDE needs acquisition before instruction parsing.
use opcore::text_utils::split_comment;
use registry::registry::SourceRewrite;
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

fn valid_byte(token: &str) -> bool {
    if let Some(hex) = token.strip_prefix('$') {
        hex.bytes().all(|c| c.is_ascii_hexdigit()) && u8::from_str_radix(hex, 16).is_ok()
    } else {
        token.bytes().all(|c| c.is_ascii_digit()) && token.parse::<u8>().is_ok()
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

pub fn scan(line: &str) -> Result<Option<SourceRewrite<'_>>, &'static str> {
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
        return Err(RULES["@ambiguous"].1);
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
            return Err(RULES["@ambiguous"].1);
        }
        return Ok(None);
    };
    if code == text && label.is_none() || operand.contains('*') {
        return Err(RULES["@ambiguous"].1);
    }
    let local_include = match key.as_str() {
        "include" if label.is_none() => Some((
            relative_path(operand).ok_or(RULES["@path"].1)?,
            RULES["@path"].1,
        )),
        "include" => return Err(RULES["@path"].1),
        "dc.b" if operand.split(',').all(valid_byte) => None,
        "dc.b" => return Err(RULES["@byte"].1),
        _ => return Err(reason),
    };
    let start = code.len() - statement.len();
    Ok(Some(SourceRewrite {
        token: start..start + token.len(),
        replacement,
        local_include,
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
    fn ambiguous_forms_never_produce_fixes() {
        for line in [
            " DC.W $1234",
            " DC.L 5",
            " DC.B 256",
            " DC.B 1, 2",
            " DC.B *",
            "* comment",
            "INCLUDE \"a.i\"",
            " include \"SYS:a.i\"",
            " include \"../a.i\"",
            " DC.B \"a;b\"",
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
