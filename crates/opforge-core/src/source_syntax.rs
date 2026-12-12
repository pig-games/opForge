// SPDX-License-Identifier: GPL-3.0-or-later
//! Header state belongs to one physical file, never to the include stack or CPU.
use types::source_map::SourceSyntax;

pub struct FileSyntax {
    syntax: SourceSyntax,
    declared: bool,
    started: bool,
}

impl FileSyntax {
    pub fn new(syntax: SourceSyntax) -> Self {
        Self {
            syntax,
            declared: false,
            started: false,
        }
    }

    pub fn syntax(&self) -> SourceSyntax {
        self.syntax
    }

    /// Consume the header in place, keeping physical line numbers intact.
    pub fn consume<'a>(&mut self, line: &'a str) -> Result<&'a str, &'static str> {
        let text = line.trim_start();
        let keyword = ".syntax";
        if text
            .get(..keyword.len())
            .is_some_and(|s| s.eq_ignore_ascii_case(keyword))
            && text[keyword.len()..]
                .chars()
                .next()
                .is_none_or(|c| c.is_whitespace() || c == ';')
        {
            if self.declared {
                return Err("duplicate .syntax declaration");
            }
            if self.started {
                return Err("late .syntax declaration, expected file header");
            }
            self.syntax = crate::text_utils::split_comment(&text[keyword.len()..])
                .0
                .trim()
                .parse()
                .map_err(|_| "invalid .syntax declaration, expected mot or opforge")?;
            self.declared = true;
            return Ok("");
        }
        if !text.is_empty() && !text.starts_with(';') {
            self.started = true;
        }
        Ok(line)
    }
}
