// SPDX-License-Identifier: GPL-3.0-or-later

use opcore::macro_processor::{
    CompileTimeVisibility, ExpandedSource, MacroError, MacroExports, MacroProcessor,
    NativeStatementExport, StatementSupportHooks, TemplateInvocation,
};
use opcore::parser::{StatementCaptureText, StatementSignature};
use opcore::text_utils::to_upper;
use std::cell::RefCell;
use std::collections::{HashMap, HashSet};
use types::processing::{LineProcessingTrace, ProcessingRequestKind};
use vm::packed_statement_vm::parse_statement_definition_from_line;

pub type AsmMacroError = MacroError;

#[derive(Debug, Clone, Default)]
pub struct AsmMacroExports {
    core: MacroExports,
    statements: Vec<NativeStatementExport>,
}

impl AsmMacroExports {
    pub fn bind_private_templates(&mut self, module: &str) {
        self.core
            .bind_private_templates(module, &mut self.statements);
    }

    pub fn require_statement_syntax(
        &mut self,
        syntax: types::source_map::SourceSyntax,
        reviewed: bool,
    ) {
        for statement in &mut self.statements {
            statement.require_syntax(syntax, reviewed);
        }
    }

    pub fn names(&self) -> HashSet<String> {
        let mut names = self.core.names();
        names.extend(self.statements.iter().map(|def| def.keyword().to_string()));
        names
    }

    pub fn visibility_index(&self) -> HashMap<String, CompileTimeVisibility> {
        let mut vis = self.core.visibility_index();
        for def in &self.statements {
            vis.entry(def.keyword().to_string())
                .and_modify(|entry| {
                    if matches!(def.visibility(), CompileTimeVisibility::Public) {
                        *entry = CompileTimeVisibility::Public;
                    }
                })
                .or_insert(def.visibility());
        }
        vis
    }
}

#[derive(Debug, Clone)]
pub struct AsmMacroProcessor {
    inner: MacroProcessor,
    runtime_processing_traces: Vec<StatementEvent>,
}

// Capture the site even when expansion fails. Only a caller requesting
// the traces needs owned strings and a request list for every line.
#[derive(Clone, Copy)]
enum StatementEvent {
    Definition(u32),
    Invocation(u32),
}

thread_local! {
    static STATEMENT_EVENTS: RefCell<Vec<StatementEvent>> = const { RefCell::new(Vec::new()) };
}

impl StatementEvent {
    fn record(self) {
        STATEMENT_EVENTS.with_borrow_mut(|events| events.push(self));
    }

    fn into_trace(self) -> (u8, u32, LineProcessingTrace) {
        let (line, kind) = match self {
            Self::Definition(line) => (line, "preprocess.statement_definition"),
            Self::Invocation(line) => (line, "preprocess.statement_invocation"),
        };
        let mut trace = LineProcessingTrace::default();
        trace.push(ProcessingRequestKind::Processor {
            processor: "asm".to_owned(),
            kind: kind.to_owned(),
        });
        (0, line, trace)
    }
}

impl std::fmt::Debug for StatementEvent {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.into_trace().fmt(f)
    }
}

impl AsmMacroProcessor {
    pub fn needs_active_source(source: &str) -> bool {
        opcore::preprocess::parse_include_target_from_source_line(source).is_some()
            || crate::output_prepare::is_prepare_output(source)
            || MacroProcessor::is_structured_splice(source)
            || MacroProcessor::is_structured_condition(source)
    }

    pub(crate) fn expand_output_prepare(
        &mut self,
        source: &str,
        line: u32,
        origin: types::source_map::SourceOrigin,
    ) -> Result<(Vec<String>, Vec<types::source_map::SourceOrigin>), MacroError> {
        crate::output_prepare::expand(source, line, origin, &mut self.inner)
    }

    pub(crate) fn for_source_execution(max_depth: usize) -> Self {
        let mut processor = Self::new(max_depth);
        processor.inner = processor.inner.with_runtime_streaming();
        processor
    }
    pub(crate) fn has_template(&self, name: &str) -> bool {
        self.inner.has_template(name)
    }

    pub(crate) fn has_statement(&self, name: &str) -> bool {
        self.inner.has_statement(name)
    }

    pub(crate) fn bundled_statements(
        library: registry::registry::InlineLibrary,
        syntax: types::source_map::SourceSyntax,
        aliases: &[registry::registry::SyntaxAlias],
        depth: usize,
    ) -> Result<Self, String> {
        let mut definitions = Self::new(depth);
        let source: Vec<_> = library.source.lines().map(String::from).collect();
        definitions
            .expand(&source)
            .map_err(|err| err.message().to_owned())?;
        let mut exports = definitions.take_native_exports();
        exports.require_statement_syntax(syntax, true);
        exports.bind_private_templates(&format!("bundled:{}", library.module));
        let mut processor = Self::for_source_execution(depth);
        processor.inject_all(&exports);
        for alias in aliases {
            processor.inner.inject_statement_defs_from(
                &exports.statements,
                &[alias.statement.to_owned()],
                &[alias.spelling.to_owned()],
            );
            if !processor.has_statement(alias.spelling) {
                return Err(format!("Missing bundled statement '{}'", alias.statement));
            }
        }
        Ok(processor)
    }

    pub fn source_execution_seed(&self) -> MacroProcessor {
        self.inner.clone()
    }
    pub(crate) fn seed_templates_from(&mut self, seed: &MacroProcessor) {
        self.inner.seed_templates_from(seed);
    }
    pub fn new(max_depth: usize) -> Self {
        Self {
            inner: MacroProcessor::new()
                .with_max_depth(max_depth)
                .with_statement_support_hooks(StatementSupportHooks {
                    classify_directive: vm::packed_statement_vm::classify_directive,
                    parse_definition: asm_parse_statement_definition,
                    expand_invocation: asm_expand_statement_invocation,
                }),
            runtime_processing_traces: Vec::new(),
        }
    }

    pub(crate) fn instruction_list_call_len(
        &self,
        lines: &[String],
        owner: impl FnOnce() -> Option<std::sync::Arc<str>>,
    ) -> Result<usize, MacroError> {
        self.inner.instruction_list_call_len_at(lines, owner)
    }

    pub(crate) fn inspect_runtime_structured_line(
        &self,
        source: &str,
        locals: &std::collections::HashMap<usize, String>,
        sizing: bool,
    ) -> Result<String, MacroError> {
        self.inner
            .inspect_runtime_structured_line(source, locals, sizing)
    }

    pub(crate) fn expand_runtime_structured_iteration(
        &mut self,
        body: usize,
        handle: &str,
    ) -> Result<(Vec<String>, Vec<types::source_map::SourceOrigin>), MacroError> {
        self.inner.expand_runtime_structured_iteration(body, handle)
    }

    pub fn expand(&mut self, lines: &[String]) -> Result<Vec<String>, AsmMacroError> {
        self.trace_expansion(|inner| inner.expand(lines))
    }

    pub fn expand_with_origins(
        &mut self,
        lines: &[String],
        origins: &[types::source_map::SourceOrigin],
    ) -> Result<(Vec<String>, Vec<types::source_map::SourceOrigin>), AsmMacroError> {
        self.trace_expansion(|inner| inner.expand_with_origins(lines, origins))
    }

    pub(crate) fn observe_bundled_from(&mut self, caller: &Self, source: &'static str) {
        self.inner.observe_bundled_from(&caller.inner, source);
    }

    pub(crate) fn expand_active_changes(
        &mut self,
        lines: &[String],
        origins: &[types::source_map::SourceOrigin],
        validator: Option<opcore::macro_processor::StatementValidator>,
        caller: Option<&mut Self>,
    ) -> Result<Option<ExpandedSource>, AsmMacroError> {
        self.trace_expansion(|inner| {
            inner.expand_active_changes(
                lines,
                origins,
                validator,
                caller.map(|owner| &mut owner.inner),
            )
        })
    }

    pub fn inject_from(
        &mut self,
        exports: &AsmMacroExports,
        names: &[String],
        imported_names: &[String],
    ) {
        self.inner.inject_from(&exports.core, names, imported_names);
        self.inner
            .inject_statement_defs_from(&exports.statements, names, imported_names);
    }

    pub fn inject_all(&mut self, exports: &AsmMacroExports) {
        self.inner.inject_all(&exports.core);
        self.inner.inject_all_statement_defs(&exports.statements);
    }

    pub fn inject_qualified(&mut self, exports: &AsmMacroExports, qualifier: &str) {
        self.inner.inject_qualified(&exports.core, qualifier);
        self.inner
            .inject_qualified_statement_defs(&exports.statements, qualifier);
    }

    pub fn take_native_exports(&mut self) -> AsmMacroExports {
        AsmMacroExports {
            core: self.inner.take_native_exports(),
            statements: self.inner.take_native_statement_defs(),
        }
    }

    fn trace_expansion<T>(&mut self, expand: impl FnOnce(&mut MacroProcessor) -> T) -> T {
        STATEMENT_EVENTS.with_borrow_mut(Vec::clear);
        let result = expand(&mut self.inner);
        self.runtime_processing_traces
            .extend(STATEMENT_EVENTS.take());
        result
    }

    pub fn take_runtime_processing_traces(&mut self) -> Vec<(u8, u32, LineProcessingTrace)> {
        std::mem::take(&mut self.runtime_processing_traces)
            .into_iter()
            .map(StatementEvent::into_trace)
            .collect()
    }
}

fn asm_parse_statement_definition(
    code: &str,
    line_num: u32,
) -> Result<(String, StatementSignature), MacroError> {
    StatementEvent::Definition(line_num).record();
    let def = parse_statement_definition_from_line(code, line_num)
        .map_err(|err| MacroError::new(err.message, Some(line_num), Some(err.span.col_start)))?;
    Ok((def.keyword, def.signature))
}

const REQUIRES_ADAPTER: &str =
    "Imported statement requires its source syntax and a compatible active CPU";

fn asm_expand_statement_invocation(
    code: &str,
    line_num: u32,
    depth: usize,
    processor: &mut MacroProcessor,
    origin: &types::source_map::SourceOrigin,
) -> Result<Option<Vec<String>>, AsmMacroError> {
    StatementEvent::Invocation(line_num).record();
    let defs = processor.visible_statements_for(origin);
    let validator = processor.statement_validator();
    let Some(invocation) = select_statement(code, line_num, defs)? else {
        return Ok(None);
    };
    let definition = &defs[invocation.definition];
    let error =
        |message| MacroError::new(message, Some(line_num), Some(invocation.keyword.start + 1));
    if definition
        .required_syntax()
        .is_some_and(|s| Some(s) != validator.map(|v| v.syntax))
    {
        return Err(error(REQUIRES_ADAPTER));
    }
    if let Some(validator) = validator {
        (validator.check)(opcore::macro_processor::SourceStatement {
            code,
            keyword: invocation.keyword.clone(),
            declared_keyword: definition.declared_keyword(),
            labelled: invocation.label.is_some(),
            profile_bound: definition.required_syntax().is_some(),
            reviewed_library: definition.reviewed_library(),
        })
        .map_err(error)?;
    }
    // Only the chosen definition must survive the next mutable operation.
    let definition = definition.clone();
    let (expanded, mut origins) =
        substitute_statement(&definition, invocation, processor.next_invocation())?;
    if definition.reviewed_library() && definition.required_syntax().is_some() {
        for origin in origins.to_mut() {
            origin.reviewed_statement = definition.required_syntax();
        }
    }
    let nested =
        processor.expand_nested_statement_lines_with_origins(&expanded, &origins, depth + 1)?;
    Ok(Some(nested))
}

fn select_statement(
    code: &str,
    line_num: u32,
    defs: &[NativeStatementExport],
) -> Result<Option<vm::statement_invocation_source::Invocation>, MacroError> {
    if defs.is_empty() {
        return Ok(None);
    }
    static PROGRAM: std::sync::LazyLock<Vec<u8>> =
        std::sync::LazyLock::new(package::statement_program::match_program);
    vm::statement_invocation_source::select_source(&PROGRAM, code, line_num, defs)
        .map_err(|err| MacroError::new(err.message, Some(line_num), Some(err.span.col_start)))
}

fn substitute_statement(
    definition: &NativeStatementExport,
    invocation: vm::statement_invocation_source::Invocation,
    id: TemplateInvocation,
) -> Result<opcore::macro_processor::TemplateBody<'_>, MacroError> {
    let captures = invocation.captures;
    let label = invocation.label.filter(|_| !definition.captures_label());
    let (positional, named, full_list) = build_statement_args(&captures);
    let (mut expanded, origins) = id.substitute_body(definition, positional, named, full_list)?;

    if let Some(label) = &label {
        attach_label_to_expansion(label, &mut expanded);
    }

    Ok((expanded, origins))
}

fn build_statement_args(
    captures: &[StatementCaptureText],
) -> (Vec<String>, HashMap<String, String>, String) {
    let mut positional = Vec::new();
    let mut named = HashMap::new();
    for capture in captures {
        positional.push(capture.text.clone());
        named.insert(to_upper(&capture.name), capture.text.clone());
    }
    let full_list = positional.join(", ");
    (positional, named, full_list)
}

fn attach_label_to_expansion(label: &str, expanded: &mut Vec<String>) {
    if let Some(first) = expanded.first_mut() {
        let trimmed = first.trim_start();
        if trimmed.is_empty() {
            *first = label.to_string();
        } else {
            *first = format!("{label} {trimmed}");
        }
    } else {
        expanded.push(label.to_string());
    }
}

#[cfg(test)]
#[path = "preprocess_statement_invocation_tests.rs"]
mod statement_invocation_tests;

#[cfg(test)]
mod tests {
    use opcore::macro_processor::CompileTimeVisibility;

    use super::AsmMacroProcessor;

    #[test]
    fn asm_macro_processor_expands_statement_support() {
        let mut processor = AsmMacroProcessor::new(64);
        let lines = vec![
            ".statement LOAD byte:val".to_string(),
            "    .byte .val".to_string(),
            ".endstatement".to_string(),
            "    LOAD 7".to_string(),
        ];

        let out = processor.expand(&lines).expect("expand");
        assert!(out.contains(&"    .byte 7".to_string()));
    }

    #[test]
    fn asm_macro_exports_preserve_statement_defs_for_import() {
        let mut producer = AsmMacroProcessor::new(64);
        let lines = vec![
            ".pub".to_string(),
            ".statement LOAD byte:val".to_string(),
            "    .byte .val".to_string(),
            ".endstatement".to_string(),
        ];
        let _ = producer.expand(&lines).expect("expand");
        let exports = producer.take_native_exports();

        let mut consumer = AsmMacroProcessor::new(64);
        consumer.inject_all(&exports);
        let out = consumer
            .expand(&["    LOAD 7".to_string()])
            .expect("expand");

        assert!(out.contains(&"    .byte 7".to_string()));
        assert_eq!(
            exports.visibility_index().get("LOAD"),
            Some(&CompileTimeVisibility::Public)
        );
    }

    #[test]
    fn asm_macro_processor_expands_statement_with_boundary_signature() {
        let mut processor = AsmMacroProcessor::new(64);
        let lines = vec![
            ".statement lda \"[\"[{byte:val}]\"],y\"".to_string(),
            "    .byte .val".to_string(),
            ".endstatement".to_string(),
            "    lda [$05],y".to_string(),
        ];

        let out = processor.expand(&lines).expect("expand");
        assert!(out.contains(&"    .byte $05".to_string()));
    }

    #[test]
    fn asm_macro_processor_expands_dotted_statement_with_split_register_digit_args() {
        let mut processor = AsmMacroProcessor::new(64);
        let lines = vec![
            ".statement move.b char:dst[{byte:dstnum}] \",\" char:src[{byte:srcnum}]".to_string(),
            "    .byte 'b'".to_string(),
            "    .byte '.dst', .dstnum".to_string(),
            "    .byte '.src', .srcnum".to_string(),
            ".endstatement".to_string(),
            "    move.b d0,d2".to_string(),
        ];

        let out = processor.expand(&lines).expect("expand");
        assert!(out.contains(&"    .byte 'b'".to_string()));
        assert!(out.contains(&"    .byte 'd', 0".to_string()));
        assert!(out.contains(&"    .byte 'd', 2".to_string()));
    }

    #[test]
    fn prvm_statement_production_definition_labels_reject_and_end_labels_close() {
        for definition in ["label .statement N byte:x", "label: .statement N byte:x"] {
            let error = AsmMacroProcessor::new(64)
                .expand(&[definition.into(), ".endstatement".into()])
                .unwrap_err();
            assert_eq!(error.message(), "Expected .statement definition");
        }
        for end in [
            ".endstatement",
            "label .endstatement",
            "label: .endstatement",
            ".endstatement extra",
        ] {
            let out = AsmMacroProcessor::new(64)
                .expand(&[
                    ".statement N byte:x".into(),
                    ".byte .x".into(),
                    end.into(),
                    "    N 7".into(),
                ])
                .unwrap();
            assert_eq!(out, vec![".byte 7"]);
        }
    }

    #[test]
    fn prvm_statement_expansion_retains_label_definition_origin_and_export_plan() {
        use types::source_map::SourceOrigin;
        let mut producer = AsmMacroProcessor::new(64);
        let lines: Vec<String> = [".pub", ".statement N byte:x", ".byte .x", ".endstatement"]
            .into_iter()
            .map(str::to_owned)
            .collect();
        let origins: Vec<_> = (1..=4)
            .map(|line| SourceOrigin::new(Some("defs/library.asm".into()), line))
            .collect();
        producer.expand_with_origins(&lines, &origins).unwrap();
        let exports = producer.take_native_exports();
        let retained = exports.statements[0]
            .signature()
            .prepared_plan()
            .unwrap()
            .clone();
        let mut consumer = AsmMacroProcessor::new(64);
        consumer.inject_all(&exports);
        let imported = consumer.inner.statement_defs();
        assert!(std::sync::Arc::ptr_eq(
            &retained,
            imported[0].signature().prepared_plan().unwrap()
        ));
        let (out, out_origins) = consumer
            .expand_with_origins(
                &["here: N $ff".into()],
                &[SourceOrigin::new(Some("app/main.asm".into()), 9)],
            )
            .unwrap();
        assert_eq!(out, vec!["here .byte $ff"]);
        assert_eq!(out_origins, vec![origins[2].clone()]);
    }

    #[test]
    fn statement_trace_keeps_each_expansion_including_failures_until_taken() {
        use types::processing::{LineProcessingTrace, ProcessingRequestKind};
        let event = |line, kind: &str| {
            let mut trace = LineProcessingTrace::default();
            trace.push(ProcessingRequestKind::Processor {
                processor: "asm".into(),
                kind: kind.into(),
            });
            (0, line, trace)
        };
        let mut processor = AsmMacroProcessor::new(64);
        processor
            .expand(&[
                ".statement PUT byte:x".into(),
                ".byte .x".into(),
                ".endstatement".into(),
                "    NOP".into(),
            ])
            .unwrap();
        let mut snapshot = processor.clone();
        let mut expected = vec![
            event(1, "preprocess.statement_definition"),
            event(4, "preprocess.statement_invocation"),
        ];
        assert_eq!(snapshot.take_runtime_processing_traces(), expected);
        assert!(processor
            .expand(&["    RTS".into(), ".endmacro".into()])
            .is_err());
        expected.push(event(1, "preprocess.statement_invocation"));
        assert_eq!(processor.take_runtime_processing_traces(), expected);
        assert!(processor.take_runtime_processing_traces().is_empty());
        assert!(snapshot.take_runtime_processing_traces().is_empty());
    }

    #[test]
    fn prvm_statement_empty_body_label_uses_invocation_origin() {
        use types::source_map::SourceOrigin;
        let mut processor = AsmMacroProcessor::new(64);
        let definition = vec![".statement EMPTY".into(), ".endstatement".into()];
        processor
            .expand_with_origins(
                &definition,
                &[
                    SourceOrigin::new(Some("defs/library.asm".into()), 1),
                    SourceOrigin::new(Some("defs/library.asm".into()), 2),
                ],
            )
            .unwrap();
        let caller = SourceOrigin::new(Some("app/main.asm".into()), 9);
        let (lines, origins) = processor
            .expand_with_origins(&["here: EMPTY".into()], std::slice::from_ref(&caller))
            .unwrap();
        assert_eq!(lines, vec!["here"]);
        assert_eq!(origins, vec![caller]);
    }
}
