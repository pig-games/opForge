// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

use crate::text_utils::Cursor;

use super::macro_processor_args_subst::parse_label;
use super::{CompileTimeVisibility, MacroError, MacroKind, MacroProcessor};

#[cfg(test)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum StatementDirective {
    Def,
    End,
}

/// One view of the label and dotted name, shared by the definition,
/// scope and invocation checks for this line.
pub(super) struct MacroHead<'a> {
    pub(super) code: &'a str,
    pub(super) label: Option<&'a str>,
    pub(super) indent: &'a str,
    pub(super) name: &'a str,
    end: usize,
    pub(super) adjacent: bool,
}

impl<'a> MacroHead<'a> {
    pub(super) fn read(code: &'a str) -> Self {
        let (label, offset, indent) = parse_label(code);
        let mut cursor = Cursor::with_pos(code, offset);
        cursor.skip_ws();
        // Directives allow a gap after the dot. Calls never do.
        let mut name = "";
        let mut adjacent = false;
        if cursor.peek() == Some(b'.') {
            cursor.next();
            let start = cursor.pos();
            cursor.skip_ws();
            adjacent = start == cursor.pos();
            name = cursor.take_ident_ref().unwrap_or_default();
        }
        Self {
            code,
            label,
            indent,
            name,
            end: cursor.pos(),
            adjacent,
        }
    }

    pub(super) fn normalized_incbin(&self) -> Option<String> {
        if !self.name.eq_ignore_ascii_case("incbin") {
            return None;
        }
        crate::preprocess::normalize_incbin_filename(self.code, self.end)
    }

    pub(super) fn tail(&self) -> Cursor<'a> {
        let mut cursor = Cursor::with_pos(self.code, self.end);
        cursor.skip_ws();
        cursor
    }
}

pub(super) enum Boundary {
    Define(MacroKind),
    End(MacroKind),
}

impl MacroProcessor {
    pub(super) fn process_macro_directive(
        &mut self,
        head: &MacroHead<'_>,
        line: u32,
        contextual: bool,
    ) -> Result<Option<Boundary>, MacroError> {
        match head.name.to_ascii_uppercase().as_str() {
            "MACRO" => return Ok(Some(Boundary::Define(MacroKind::Macro))),
            "SEGMENT" => return Ok(Some(Boundary::Define(MacroKind::Segment))),
            "ENDMACRO" | "ENDM" => return Ok(Some(Boundary::End(MacroKind::Macro))),
            "ENDSEGMENT" | "ENDS" => return Ok(Some(Boundary::End(MacroKind::Segment))),
            _ if !contextual => {}
            "PUB" => self.set_visibility(CompileTimeVisibility::Public),
            "PRIV" => self.set_visibility(CompileTimeVisibility::Private),
            "BLOCK" | "MODULE" => self.push_scope(),
            "ENDBLOCK" | "BEND" | "ENDMODULE" => self.pop_scope(line)?,
            "NAMESPACE" => {
                let name = head.tail().take_ident_ref().or(head.label);
                self.push_namespace(name);
            }
            "ENDN" | "ENDNAMESPACE" => self.pop_namespace(line)?,
            _ => {}
        }
        Ok(None)
    }
}

#[cfg(test)]
pub(super) fn parse_statement_directive(code: &str) -> Option<StatementDirective> {
    match MacroHead::read(code).name.to_ascii_uppercase().as_str() {
        "STATEMENT" => Some(StatementDirective::Def),
        "ENDSTATEMENT" => Some(StatementDirective::End),
        _ => None,
    }
}
