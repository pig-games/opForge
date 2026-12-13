// SPDX-License-Identifier: GPL-3.0-or-later
//! Observe a physical statement call during an explicit check. The ordinary
//! matcher, validator and substitution hooks have already succeeded here.
use super::MacroProcessor;
use std::sync::{Arc, Mutex};
use types::source_map::SourceOrigin;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct StatementExpansion {
    pub definition_file: String,
    pub body_line: u32,
    pub replacement: String,
}

#[derive(Default, Debug)]
enum Observation {
    #[default]
    Unseen,
    Single(StatementExpansion),
    Ambiguous,
}

/// Seeded processors share a request-local result across module scopes and layout passes.
#[derive(Debug)]
pub struct StatementPreview {
    file: String,
    line: u32,
    source: String,
    result: Mutex<Observation>,
}

impl MacroProcessor {
    pub fn observe_statement(&mut self, preview: Arc<StatementPreview>) {
        self.statement_preview = Some(preview);
    }
}

impl StatementPreview {
    pub fn new(file: String, line: u32, source: String) -> Self {
        Self {
            file,
            line,
            source,
            result: Default::default(),
        }
    }

    pub(super) fn observe(
        &self,
        origin: &SourceOrigin,
        source: &str,
        definitions: &[SourceOrigin],
        lines: &[String],
    ) {
        if origin.line != self.line || origin.file.as_ref() != Some(&self.file) {
            return;
        }
        let mut result = self.result.lock().unwrap();
        // A preview can contain multiple body lines, but they must belong
        // to one contiguous definition. Never splice in a second origin.
        let candidate = definitions.first().and_then(|first| {
            let file = first.file.as_ref()?;
            if origin.is_generated()
                || origin.is_macro_scope()
                || source != self.source
                || lines.len() != definitions.len()
                // Freezing an invocation-local identifier into source would
                // collide when the next call is renumbered after the edit.
                || lines.iter().any(|line| line.contains(['\n', '\r']) || super::TemplateInvocation::contains_identifier(line))
                || definitions.iter().enumerate().any(|(i, body)| {
                    body.is_generated()
                        || body.is_macro_scope()
                        || body.file.as_ref() != Some(file)
                        || if i == 0 {
                            body.is_continuation()
                        } else {
                            let increment = u32::from(!body.is_continuation());
                            definitions[i - 1].line.checked_add(increment) != Some(body.line)
                        }
                })
            {
                return None;
            }
            Some(StatementExpansion {
                definition_file: file.clone(),
                body_line: first.line,
                replacement: lines.join("\n"),
            })
        });
        match (&*result, candidate) {
            (Observation::Unseen, Some(value)) => *result = Observation::Single(value),
            (Observation::Single(previous), Some(value)) if *previous == value => {}
            _ => *result = Observation::Ambiguous,
        }
    }

    pub fn result(&self) -> Option<StatementExpansion> {
        match &*self.result.lock().unwrap() {
            Observation::Single(value) => Some(value.clone()),
            _ => None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn statement_preview_requires_one_consistent_physical_expansion() {
        let call = SourceOrigin::new(Some("main.s".into()), 8);
        let body = [SourceOrigin::new(Some("library.i".into()), 4)];
        let request = || StatementPreview::new("main.s".into(), 8, " EMIT".into());
        let preview = request();
        let first = [String::from(" .byte 1")];
        preview.observe(&body[0], " EMIT", &body, &first);
        assert!(preview.result().is_none());
        for _ in 0..2 {
            preview.observe(&call, " EMIT", &body, &first);
            assert_eq!(preview.result().unwrap().replacement, first[0]);
        }
        preview.observe(&call, " EMIT", &body, &[" .byte 2".into()]);
        preview.observe(&call, " EMIT", &body, &first);
        assert!(preview.result().is_none());

        let generated = request();
        generated.observe(
            &call,
            " EMIT",
            &body,
            &["__opforge_unique_7_key = 1".into()],
        );
        assert!(generated.result().is_none());

        let multiline = request();
        multiline.observe(&call, " EMIT", &body, &[" .byte 1\n .byte 2".into()]);
        assert!(multiline.result().is_none());
        let block = request();
        let mut origins = [
            body[0].clone(),
            SourceOrigin::new(Some("library.i".into()), 5),
        ];
        let lines = [" .byte 1".into(), " .byte 2".into()];
        block.observe(&call, " EMIT", &origins, &lines);
        assert_eq!(block.result().unwrap().replacement, " .byte 1\n .byte 2");
        origins[1].file = Some("different.i".into());
        block.observe(&call, " EMIT", &origins, &lines);
        assert!(block.result().is_none());

        let substituted = request();
        substituted.observe(&call, " OTHER", &body, &first);
        assert!(substituted.result().is_none());
    }
}
