// SPDX-License-Identifier: GPL-3.0-or-later
//! Observe a physical statement call during an explicit check. The ordinary
//! matcher, validator and substitution hooks have already succeeded here.
use super::MacroProcessor;
use std::sync::{Arc, Mutex};
use types::source_map::SourceOrigin;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum StatementDefinition {
    File(String),
    /// The actual embedded source selected by the assembler, never a path
    /// synthesized from the file or a module name supplied by the editor.
    Bundled(&'static str),
}

#[derive(Clone, Debug)]
pub(super) struct Observer {
    pub(super) requests: Arc<std::collections::HashMap<u32, Arc<StatementPreview>>>,
    bundled_source: Option<&'static str>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct StatementExpansion {
    pub definition: StatementDefinition,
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
    // Inline bound calls with the ordinary expander, isolated from caller
    // names and invocation counters. Only rows from this definition file
    // can contribute to the edit the client reviews.
    fn preview_body(
        &self,
        file: Option<&str>,
        definitions: &[SourceOrigin],
        lines: &[String],
    ) -> Option<String> {
        if definitions.iter().all(|site| site.template_owner.is_none()) {
            return Some(lines.join("\n"));
        }
        let mut isolated = Self::new()
            .with_max_depth(self.max_depth)
            .with_statement_support_hooks(self.statement_support.as_ref()?.hooks);
        for site in definitions {
            if let Some(owner) = &site.template_owner {
                isolated
                    .private
                    .insert(owner.clone(), self.private.get(owner)?.clone());
            }
        }
        let (body, sites) = isolated.expand_contextual(lines, definitions, 1).ok()?;
        if isolated.runtime_tail
            || body.is_empty()
            || body.len() != sites.len()
            || sites.iter().any(|site| {
                site.file.as_deref() != file
                    || site.template_owner.is_some()
                    || site.is_generated()
                    || site.is_macro_scope()
            })
            || body.iter().any(|line| unsafe_line(line))
        {
            return None;
        }
        Some(body.join("\n"))
    }

    pub fn observe_statement(&mut self, preview: Arc<StatementPreview>) {
        self.observe_statements(Arc::new(std::collections::HashMap::from([(
            preview.line,
            preview,
        )])));
    }

    pub fn observe_statements(
        &mut self,
        requests: Arc<std::collections::HashMap<u32, Arc<StatementPreview>>>,
    ) {
        self.statement_preview = Some(Observer {
            requests,
            bundled_source: None,
        });
    }

    /// The fallback processor is shared between modules. Refresh its observer
    /// from the active caller, including when that caller has no request.
    pub fn observe_bundled_from(&mut self, caller: &Self, source: &'static str) {
        self.statement_preview = caller.statement_preview.as_ref().map(|observer| Observer {
            requests: Arc::clone(&observer.requests),
            bundled_source: Some(source),
        });
    }
}

fn unsafe_line(line: &str) -> bool {
    line.contains(['\n', '\r']) || super::TemplateInvocation::contains_identifier(line)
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
        processor: &MacroProcessor,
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
            let file = first.file.as_deref();
            let definition = match processor
                .statement_preview
                .as_ref()
                .and_then(|o| o.bundled_source)
            {
                Some(source)
                    if file.is_none()
                        && definitions
                            .iter()
                            .all(|site| site.reviewed_statement == Some(origin.syntax)) =>
                {
                    StatementDefinition::Bundled(source)
                }
                Some(_) => return None,
                None => StatementDefinition::File(file?.to_owned()),
            };
            // A reviewed single-row List<ident> loop emits the same source
            // row once per item. No other discontinuity is permitted.
            let repeated = first.reviewed_statement == Some(origin.syntax)
                && definitions.iter().all(|site| site == first);
            if origin.is_generated()
                || origin.is_macro_scope()
                || lines.len() != definitions.len()
                // Freezing an invocation-local identifier into source would
                // collide when the next call is renumbered after the edit.
                || lines.iter().any(|line| unsafe_line(line))
                || definitions.iter().enumerate().any(|(i, body)| {
                    body.is_generated()
                        || body.is_macro_scope()
                        || body.file.as_deref() != file
                        || if i == 0 {
                            body.is_continuation()
                        } else {
                            let increment = u32::from(!body.is_continuation() && !repeated);
                            definitions[i - 1].line.checked_add(increment) != Some(body.line)
                        }
                })
            {
                return None;
            }
            let mut replacement = processor.preview_body(file, definitions, lines)?;
            if source != self.source {
                let validator = processor.statement_validator?;
                if validator.syntax != origin.syntax
                    || !(validator.project_preview)(&self.source, source, &mut replacement)
                {
                    return None;
                }
            }
            Some(StatementExpansion {
                definition,
                body_line: first.line,
                replacement,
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
        let processor = MacroProcessor::new();
        let call = SourceOrigin::new(Some("main.s".into()), 8);
        let body = [SourceOrigin::new(Some("library.i".into()), 4)];
        let request = || StatementPreview::new("main.s".into(), 8, " EMIT".into());
        let preview = request();
        let first = [String::from(" .byte 1")];
        preview.observe(&processor, &body[0], " EMIT", &body, &first);
        assert!(preview.result().is_none());
        for _ in 0..2 {
            preview.observe(&processor, &call, " EMIT", &body, &first);
            assert_eq!(preview.result().unwrap().replacement, first[0]);
        }
        preview.observe(&processor, &call, " EMIT", &body, &[" .byte 2".into()]);
        preview.observe(&processor, &call, " EMIT", &body, &first);
        assert!(preview.result().is_none());

        let generated = request();
        generated.observe(
            &processor,
            &call,
            " EMIT",
            &body,
            &["__opforge_unique_7_key = 1".into()],
        );
        assert!(generated.result().is_none());

        let multiline = request();
        multiline.observe(
            &processor,
            &call,
            " EMIT",
            &body,
            &[" .byte 1\n .byte 2".into()],
        );
        assert!(multiline.result().is_none());
        let block = request();
        let mut origins = [
            body[0].clone(),
            SourceOrigin::new(Some("library.i".into()), 5),
        ];
        let lines = [" .byte 1".into(), " .byte 2".into()];
        block.observe(&processor, &call, " EMIT", &origins, &lines);
        assert_eq!(block.result().unwrap().replacement, " .byte 1\n .byte 2");
        origins[1].file = Some("different.i".into());
        block.observe(&processor, &call, " EMIT", &origins, &lines);
        assert!(block.result().is_none());

        let substituted = request();
        substituted.observe(&processor, &call, " OTHER", &body, &first);
        assert!(substituted.result().is_none());
    }
}
