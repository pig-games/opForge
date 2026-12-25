// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

// Assembler macro processor implementing 64tass-style .macro/.endmacro expansion.

use crate::parser::StatementSignature;
use crate::text_utils::to_upper;
use std::collections::{HashMap, HashSet};
use std::sync::Arc;

mod dependencies;
use dependencies::PrivateTemplates;
mod lists;
pub use lists::{DataList, StatementTail};
mod preview;
pub use preview::{StatementDefinition, StatementExpansion, StatementPreview};

#[path = "macro_processor_args_subst.rs"]
mod macro_processor_args_subst;
#[path = "macro_processor_definitions.rs"]
mod macro_processor_definitions;
#[path = "macro_processor_structured.rs"]
mod macro_processor_structured;
use macro_processor_structured::CapturedInstructions;
#[path = "macro_processor_directives.rs"]
mod macro_processor_directives;
#[cfg(test)]
#[path = "macro_processor_statements.rs"]
mod macro_processor_statements;
pub use macro_processor_args_subst::{macro_arguments, split_macro_arguments};
use macro_processor_args_subst::{parse_macro_params, substitute_line};
use macro_processor_definitions::{
    build_macro_args, format_macro_block_start, instruction_list_param, parse_macro_definition,
    parse_macro_invocation, resolve_macro_lookup_key,
};
#[cfg(test)]
use macro_processor_directives::parse_statement_directive;
use macro_processor_directives::{Boundary, MacroHead};
#[cfg(test)]
use macro_processor_statements::{expand_statement_invocation, parse_statement_def_line};

/// Produced rows and their corresponding source sites.
pub type ExpandedSource = (Vec<String>, Vec<types::source_map::SourceOrigin>);

#[derive(Debug, Clone)]
pub struct MacroError {
    message: String,
    line: Option<u32>,
    column: Option<usize>,
}

impl MacroError {
    pub fn new(message: impl Into<String>, line: Option<u32>, column: Option<usize>) -> Self {
        Self {
            message: message.into(),
            line,
            column,
        }
    }

    pub fn message(&self) -> &str {
        &self.message
    }

    pub fn line(&self) -> Option<u32> {
        self.line
    }

    pub fn column(&self) -> Option<usize> {
        self.column
    }
}

#[derive(Debug, Clone)]
struct MacroParam {
    name: Option<String>,
    default: Option<String>,
    list: Option<lists::ListType>,
}

#[derive(Debug, Clone)]
struct MacroDef {
    params: Vec<MacroParam>,
    body: Vec<String>,
    origins: Vec<types::source_map::SourceOrigin>,
    wrap_scope: bool,
    visibility: CompileTimeVisibility,
}

#[derive(Debug, Clone)]
struct StatementDef {
    keyword: String,
    required_syntax: Option<types::source_map::SourceSyntax>,
    reviewed_library: bool,
    signature: StatementSignature,
    tail: Option<StatementTail>,
    capture_label: bool,
    body: Vec<String>,
    origins: Vec<types::source_map::SourceOrigin>,
    visibility: CompileTimeVisibility,
}

// Definitions are complete at .endstatement. Invocation and import views
// can share them, while syntax and private binding changes stay local.
type StatementDefs = HashMap<String, Vec<Arc<StatementDef>>>;

#[derive(Debug, Clone)]
struct StatementSupport {
    defs: StatementDefs,
    hooks: StatementSupportHooks,
}

#[derive(Debug, Clone)]
struct MacroInvocation {
    label: Option<String>,
    resolved_key: String,
    args: Vec<String>,
    full_list: String,
    indent: String,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum MacroKind {
    Macro,
    Segment,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum StructuralScopeKind {
    Scope,
    Namespace,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CompileTimeVisibility {
    Public,
    Private,
}

impl CompileTimeVisibility {
    fn is_public(self) -> bool {
        matches!(self, Self::Public)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StatementDirectiveKind {
    Def,
    End,
}

/// A selected statement still has its original spelling, before substitution.
#[derive(Clone)]
pub struct SourceStatement<'a> {
    pub code: &'a str,
    pub keyword: std::ops::Range<usize>,
    pub declared_keyword: &'a str,
    pub labelled: bool,
    pub profile_bound: bool,
    /// The imported module block matches the registered source, including its guards.
    pub reviewed_library: bool,
}

#[derive(Debug, Clone, Copy)]
pub struct StatementValidator {
    pub syntax: types::source_map::SourceSyntax,
    /// Project an adapter-normalized call back to physical source, or decline it.
    pub project_preview: fn(&str, &str, &mut String) -> bool,
    pub check: fn(SourceStatement<'_>) -> Result<(), &'static str>,
}

pub type StatementDefinitionParser =
    fn(&str, u32) -> Result<(String, StatementSignature), MacroError>;
pub type StatementInvocationExpander = fn(
    &str,
    u32,
    usize,
    &mut MacroProcessor,
    &types::source_map::SourceOrigin,
) -> Result<Option<Vec<String>>, MacroError>;

#[derive(Debug, Clone, Copy)]
pub struct StatementSupportHooks {
    pub classify_directive: fn(&str) -> Option<StatementDirectiveKind>,
    pub parse_definition: StatementDefinitionParser,
    pub expand_invocation: StatementInvocationExpander,
}

#[cfg(test)]
fn classify_default_statement_directive(code: &str) -> Option<StatementDirectiveKind> {
    match parse_statement_directive(code) {
        Some(macro_processor_directives::StatementDirective::Def) => {
            Some(StatementDirectiveKind::Def)
        }
        Some(macro_processor_directives::StatementDirective::End) => {
            Some(StatementDirectiveKind::End)
        }
        None => None,
    }
}

#[cfg(test)]
pub fn expand_statement_support_invocation(
    code: &str,
    line_num: u32,
    depth: usize,
    processor: &mut MacroProcessor,
    _origin: &types::source_map::SourceOrigin,
) -> Result<Option<Vec<String>>, MacroError> {
    expand_statement_invocation(code, line_num, depth, processor)
}

#[derive(Debug, Clone)]
struct MacroArgs {
    positional: Vec<String>,
    named: HashMap<String, String>,
    full_list: String,
}

/// One identifier for the entire template invocation, including all of its
/// source rows. Numbers are local to the expanding processor, never global.
#[derive(Clone, Copy, Debug)]
pub struct TemplateInvocation(u64);

#[derive(Clone, Debug, Default)]
struct InvocationSequence(u64);

impl InvocationSequence {
    fn next(&mut self) -> TemplateInvocation {
        self.0 += 1;
        TemplateInvocation(self.0)
    }
}

pub fn substitute_macro_line_with_named_args(
    line: &str,
    positional: &[String],
    named: &HashMap<String, String>,
    full_list: &str,
) -> String {
    substitute_line(
        line,
        &MacroArgs {
            positional: positional.to_vec(),
            named: named.clone(),
            full_list: full_list.to_string(),
        },
        None,
    )
}

impl TemplateInvocation {
    const PREFIX: &'static str = "__opforge_unique_";

    pub fn contains_identifier(text: &str) -> bool {
        text.as_bytes()
            .windows(Self::PREFIX.len())
            .any(|token| token.eq_ignore_ascii_case(Self::PREFIX.as_bytes()))
    }

    pub fn substitute_body<'a>(
        self,
        definition: &'a NativeStatementExport,
        positional: Vec<String>,
        named: HashMap<String, String>,
        full_list: String,
    ) -> Result<TemplateBody<'a>, MacroError> {
        let mut args = MacroArgs {
            positional,
            named,
            full_list,
        };
        let parameter = match (definition.tail(), definition.signature().atoms().last()) {
            (
                Some(StatementTail::List(DataList::Ident)),
                Some(crate::parser::SignatureAtom::Capture { name, .. }),
            ) => Some(name.as_str()),
            _ => None,
        };
        let mut rows = Vec::with_capacity(definition.body().len());
        let mut origins = Vec::new();
        lists::visit_rows(
            definition.body(),
            parameter,
            &mut args,
            self,
            |index, line| {
                rows.push(line);
                if parameter.is_some() {
                    origins.extend(definition.body_origins().get(index).cloned());
                }
            },
        )?;
        let sites = if parameter.is_some() {
            std::borrow::Cow::Owned(origins)
        } else {
            std::borrow::Cow::Borrowed(definition.body_origins())
        };
        Ok((rows, sites))
    }
}

pub type TemplateBody<'a> = (
    Vec<String>,
    std::borrow::Cow<'a, [types::source_map::SourceOrigin]>,
);

/// Opaque collection of macro/segment/statement definitions exported by a module.
#[derive(Debug, Clone, Default)]
pub struct MacroExports {
    private: Option<(Arc<str>, Arc<PrivateTemplates>)>,
    macros: HashMap<String, MacroDef>,
}

impl MacroExports {
    /// All exported macro/segment names (uppercased).
    pub fn names(&self) -> HashSet<String> {
        self.macros.keys().cloned().collect()
    }

    /// Exported compile-time symbol visibilities (uppercased names).
    pub fn visibility_index(&self) -> HashMap<String, CompileTimeVisibility> {
        let mut vis = HashMap::new();
        for (name, def) in &self.macros {
            vis.insert(name.clone(), def.visibility);
        }
        vis
    }
}

#[derive(Debug, Clone)]
pub struct NativeStatementExport {
    keyword: String,
    definition: Arc<StatementDef>,
}

impl NativeStatementExport {
    /// The original definition name, even for qualified or renamed imports.
    pub fn declared_keyword(&self) -> &str {
        &self.definition.keyword
    }

    pub fn reviewed_library(&self) -> bool {
        self.definition.reviewed_library
    }

    pub fn require_syntax(&mut self, syntax: types::source_map::SourceSyntax, reviewed: bool) {
        let definition = Arc::make_mut(&mut self.definition);
        definition.reviewed_library = reviewed;
        definition.required_syntax = Some(syntax);
    }

    pub fn required_syntax(&self) -> Option<types::source_map::SourceSyntax> {
        self.definition.required_syntax
    }

    pub fn keyword(&self) -> &str {
        &self.keyword
    }

    pub fn tail(&self) -> Option<StatementTail> {
        self.definition.tail
    }

    pub fn captures_label(&self) -> bool {
        self.definition.capture_label
    }

    pub fn signature(&self) -> &StatementSignature {
        &self.definition.signature
    }

    pub fn body(&self) -> &[String] {
        &self.definition.body
    }

    pub fn body_origins(&self) -> &[types::source_map::SourceOrigin] {
        &self.definition.origins
    }

    pub fn visibility(&self) -> CompileTimeVisibility {
        self.definition.visibility
    }
}

#[derive(Debug, Clone)]
pub struct MacroProcessor {
    invocations: InvocationSequence,
    structured_lists: Vec<CapturedInstructions>,
    structured_iterations: Vec<macro_processor_structured::StructuredIteration>,
    next_structured_local: usize,
    runtime_streaming: bool,
    statement_validator: Option<StatementValidator>,
    statement_preview: Option<preview::Observer>,
    private: HashMap<Arc<str>, Arc<PrivateTemplates>>,
    runtime_tail: bool,
    macros: HashMap<String, MacroDef>,
    statement_support: Option<StatementSupport>,
    injected_names: HashSet<String>,
    visibility_stack: Vec<CompileTimeVisibility>,
    namespace_stack: Vec<Option<String>>,
    structure_stack: Vec<StructuralScopeKind>,
    max_depth: usize,
    statement_output_origins: Vec<types::source_map::SourceOrigin>,
}

impl Default for MacroProcessor {
    fn default() -> Self {
        Self::new()
    }
}

impl MacroProcessor {
    /// Substitute a segment selected by a source directive. The caller schedules
    /// its body through ordinary active source traversal.
    pub fn expand_named_segment(
        &mut self,
        name: &str,
        explicit: HashMap<String, String>,
        context_args: &[(&str, String)],
        line: u32,
    ) -> Result<(Vec<String>, Vec<types::source_map::SourceOrigin>), MacroError> {
        let error = |message: String| MacroError::new(message, Some(line), Some(1));
        let key = resolve_macro_lookup_key(name, &self.namespace_stack, &self.macros)
            .ok_or_else(|| error(format!("Unknown prepare segment '{name}'")))?;
        let def = &self.macros[&key];
        if def.wrap_scope {
            return Err(error(format!("Prepare hook '{name}' must be a .segment")));
        }
        let mut explicit = explicit;
        let mut args = Vec::with_capacity(def.params.len());
        for param in &def.params {
            let param_name = param.name.as_deref().expect("named segment parameter");
            let value = context_args
                .iter()
                .find(|(key, _)| key.eq_ignore_ascii_case(param_name))
                .map(|(_, value)| value.clone())
                .or_else(|| explicit.remove(&to_upper(param_name)))
                .or_else(|| param.default.clone())
                .ok_or_else(|| error(format!("Missing prepare argument '{param_name}'")))?;
            if let Some(lists::ListType::Data(kind)) = param.list {
                args.push(kind.bind(&value, line).map_err(error)?);
            } else {
                args.push(value);
            }
        }
        if let Some(key) = explicit.keys().min() {
            return Err(error(format!(
                "Unknown or reserved prepare argument '{key}'"
            )));
        }
        let invocation = MacroInvocation {
            label: None,
            resolved_key: key,
            full_list: args.join(", "),
            args,
            indent: String::new(),
        };
        let mut args = build_macro_args(def, &invocation);
        let id = self.invocations.next();
        let mut rows = Vec::new();
        let mut origins = Vec::new();
        lists::visit_rows(
            &def.body,
            def.ident_list_parameter(),
            &mut args,
            id,
            |index, line| {
                rows.push(line);
                origins.extend(def.origins.get(index).cloned());
            },
        )?;
        Ok((rows, origins))
    }

    /// Make existing templates available in source order while execution owns
    /// the current lexical scope and newly acquired definitions.
    pub fn seed_templates_from(&mut self, seed: &Self) {
        self.invocations.0 = self.invocations.0.max(seed.invocations.0);
        self.statement_preview.clone_from(&seed.statement_preview);
        self.private.extend(seed.private.clone());
        self.structured_lists.clone_from(&seed.structured_lists);
        self.structured_iterations
            .clone_from(&seed.structured_iterations);
        self.next_structured_local = self.next_structured_local.max(seed.next_structured_local);
        for (name, def) in &seed.macros {
            self.macros
                .entry(name.clone())
                .or_insert_with(|| def.clone());
        }
        if let (Some(target), Some(source)) = (&mut self.statement_support, &seed.statement_support)
        {
            for (name, defs) in &source.defs {
                for def in defs {
                    let current = target.defs.entry(name.clone()).or_default();
                    if !current.iter().any(|existing| {
                        existing.signature == def.signature
                            && existing.keyword == def.keyword
                            && existing.required_syntax == def.required_syntax
                            && existing.body == def.body
                            && existing.origins == def.origins
                    }) {
                        current.push(def.clone());
                    }
                }
            }
        }
    }
    pub fn next_invocation(&mut self) -> TemplateInvocation {
        self.invocations.next()
    }

    pub fn new() -> Self {
        Self {
            invocations: InvocationSequence::default(),
            structured_lists: Vec::new(),
            structured_iterations: Vec::new(),
            next_structured_local: 0,
            runtime_streaming: false,
            statement_validator: None,
            statement_preview: None,
            private: HashMap::new(),
            runtime_tail: false,
            macros: HashMap::new(),
            statement_support: None,
            injected_names: HashSet::new(),
            visibility_stack: vec![CompileTimeVisibility::Private],
            namespace_stack: Vec::new(),
            structure_stack: Vec::new(),
            max_depth: 64,
            statement_output_origins: Vec::new(),
        }
    }

    /// Set the maximum expansion depth for macro/segment/statement recursion.
    ///
    /// This should be wired to the `--pp-macro-depth` CLI option so that
    /// the assembler-level macro expander respects the same depth limit as
    /// the preprocessor.
    pub fn with_max_depth(mut self, depth: usize) -> Self {
        self.max_depth = depth;
        self
    }

    /// Runtime traversal owns activity and visits substituted bodies in order.
    pub fn with_runtime_streaming(mut self) -> Self {
        self.runtime_streaming = true;
        self
    }

    #[cfg(test)]
    pub fn with_statement_support(mut self) -> Self {
        self.statement_support = Some(StatementSupport {
            defs: HashMap::new(),
            hooks: StatementSupportHooks {
                classify_directive: classify_default_statement_directive,
                parse_definition: parse_statement_def_line,
                expand_invocation: expand_statement_support_invocation,
            },
        });
        self
    }

    pub fn with_statement_support_hooks(mut self, hooks: StatementSupportHooks) -> Self {
        self.statement_support = Some(StatementSupport {
            defs: HashMap::new(),
            hooks,
        });
        self
    }

    /// Inject public exports under their paired caller-visible names.
    /// The caller resolves item aliases and module qualifiers from `.use`.
    pub fn inject_from(
        &mut self,
        exports: &MacroExports,
        names: &[String],
        imported_names: &[String],
    ) {
        self.import_dependencies(exports);
        for (name, imported_name) in names.iter().zip(imported_names) {
            let upper = name.to_ascii_uppercase();
            if let Some(def) = exports.macros.get(&upper) {
                if def.visibility.is_public() {
                    let imported = imported_name.to_ascii_uppercase();
                    self.injected_names.insert(imported.clone());
                    self.macros.insert(imported, def.clone());
                }
            }
        }
    }

    /// Inject all exports (for wildcard `.use` without an items list).
    pub fn inject_all(&mut self, exports: &MacroExports) {
        self.import_dependencies(exports);
        for (name, def) in &exports.macros {
            if def.visibility.is_public() {
                self.injected_names.insert(name.clone());
                self.macros.insert(name.clone(), def.clone());
            }
        }
    }

    /// Inject all exports under a qualifier (for bare `.use module` and aliases).
    pub fn inject_qualified(&mut self, exports: &MacroExports, qualifier: &str) {
        self.import_dependencies(exports);
        for (name, def) in &exports.macros {
            if def.visibility.is_public() {
                let qualified = to_upper(&format!("{qualifier}.{name}"));
                self.injected_names.insert(qualified.clone());
                self.macros.insert(qualified, def.clone());
            }
        }
    }

    /// Take the natively-defined (not injected) exports from this processor.
    pub fn take_native_exports(&mut self) -> MacroExports {
        let all_macros = std::mem::take(&mut self.macros);
        let injected = &self.injected_names;
        let macros = all_macros
            .into_iter()
            .filter(|(name, _)| !injected.contains(name))
            .collect();
        MacroExports {
            macros,
            private: None,
        }
    }

    pub fn inject_statement_defs_from(
        &mut self,
        exports: &[NativeStatementExport],
        names: &[String],
        imported_names: &[String],
    ) {
        for (name, imported_name) in names.iter().zip(imported_names) {
            let upper = name.to_ascii_uppercase();
            let imported = imported_name.to_ascii_uppercase();
            let public_defs: Vec<_> = exports
                .iter()
                .filter(|def| def.keyword == upper && def.visibility().is_public())
                .map(|def| def.definition.clone())
                .collect();
            if !public_defs.is_empty() {
                self.injected_names.insert(imported.clone());
                self.statement_support
                    .as_mut()
                    .expect("statement support enabled")
                    .defs
                    .insert(imported, public_defs);
            }
        }
    }

    pub fn inject_all_statement_defs(&mut self, exports: &[NativeStatementExport]) {
        let mut defs_by_name = StatementDefs::new();
        for def in exports {
            if !def.visibility().is_public() {
                continue;
            }
            defs_by_name
                .entry(def.keyword.clone())
                .or_default()
                .push(def.definition.clone());
        }
        for (name, defs) in defs_by_name {
            self.injected_names.insert(name.clone());
            self.statement_support
                .as_mut()
                .expect("statement support enabled")
                .defs
                .insert(name, defs);
        }
    }

    pub fn inject_qualified_statement_defs(
        &mut self,
        exports: &[NativeStatementExport],
        qualifier: &str,
    ) {
        let mut defs_by_name = StatementDefs::new();
        for def in exports {
            if !def.visibility().is_public() {
                continue;
            }
            let qualified = to_upper(&format!("{qualifier}.{}", def.keyword));
            defs_by_name
                .entry(qualified)
                .or_default()
                .push(def.definition.clone());
        }
        for (name, defs) in defs_by_name {
            self.injected_names.insert(name.clone());
            self.statement_support
                .as_mut()
                .expect("statement support enabled")
                .defs
                .insert(name, defs);
        }
    }

    pub fn take_native_statement_defs(&mut self) -> Vec<NativeStatementExport> {
        let all_statements = self
            .statement_support
            .as_mut()
            .map(|support| std::mem::take(&mut support.defs))
            .unwrap_or_default();
        let injected = &self.injected_names;
        let mut exports = Vec::new();
        for (name, defs) in all_statements {
            if injected.contains(&name) {
                continue;
            }
            for def in defs {
                exports.push(NativeStatementExport {
                    keyword: def.keyword.clone(),
                    definition: def,
                });
            }
        }
        exports
    }

    pub fn has_template(&self, name: &str) -> bool {
        self.has_statement(name)
            || self
                .macros
                .contains_key(&to_upper(name.trim_start_matches('.')))
    }

    pub fn has_statement(&self, name: &str) -> bool {
        self.statement_support
            .as_ref()
            .is_some_and(|support| support.defs.contains_key(&to_upper(name)))
    }

    pub fn statement_defs(&self) -> Vec<NativeStatementExport> {
        self.statement_support
            .as_ref()
            .map(|support| {
                support
                    .defs
                    .iter()
                    .flat_map(|(keyword, defs)| {
                        defs.iter().map(move |def| NativeStatementExport {
                            // Invocation consumes the scope key, which can be a
                            // qualified name or an import alias. Declaration export
                            // retains its original identity in take_native_statement_defs.
                            keyword: keyword.clone(),
                            definition: def.clone(),
                        })
                    })
                    .collect()
            })
            .unwrap_or_default()
    }

    pub fn expand_nested_statement_lines_with_origins(
        &mut self,
        lines: &[String],
        origins: &[types::source_map::SourceOrigin],
        depth: usize,
    ) -> Result<Vec<String>, MacroError> {
        if self.runtime_streaming {
            self.statement_output_origins = origins.to_vec();
            return Ok(lines.to_vec());
        }
        let has_definition_origins = !origins.is_empty();
        let (lines, nested_origins) = self.expand_contextual(lines, origins, depth)?;
        // A label synthesized for an empty body has no definition-site origin.
        // Leave it absent so the invocation owner applies its caller origin,
        // just as the streaming path does, rather than publishing None/line 1.
        self.statement_output_origins = if has_definition_origins {
            nested_origins
        } else {
            Vec::new()
        };
        Ok(lines)
    }

    pub fn expand_nested_statement_lines(
        &mut self,
        lines: &[String],
        depth: usize,
    ) -> Result<Vec<String>, MacroError> {
        self.expand_lines(lines, depth)
    }

    pub fn expand(&mut self, lines: &[String]) -> Result<Vec<String>, MacroError> {
        self.expand_lines(lines, 0)
    }

    fn current_visibility(&self) -> CompileTimeVisibility {
        self.visibility_stack
            .last()
            .copied()
            .unwrap_or(CompileTimeVisibility::Private)
    }

    fn push_visibility(&mut self) {
        let current = self.current_visibility();
        self.visibility_stack.push(current);
    }

    fn pop_visibility(&mut self) {
        if self.visibility_stack.len() > 1 {
            self.visibility_stack.pop();
        }
    }

    fn set_visibility(&mut self, visibility: CompileTimeVisibility) {
        if let Some(current) = self.visibility_stack.last_mut() {
            *current = visibility;
        } else {
            self.visibility_stack.push(visibility);
        }
    }

    fn current_namespace_parts(&self) -> Vec<&str> {
        self.namespace_stack
            .iter()
            .filter_map(|part| part.as_deref())
            .collect()
    }

    fn qualify_macro_name(&self, name: &str) -> String {
        let mut parts = self.current_namespace_parts();
        let macro_name = name.to_ascii_uppercase();
        if parts.is_empty() {
            macro_name
        } else {
            parts.push(macro_name.as_str());
            parts.join(".")
        }
    }

    fn push_scope(&mut self) {
        self.push_visibility();
        self.structure_stack.push(StructuralScopeKind::Scope);
    }

    fn pop_scope(&mut self, line_num: u32) -> Result<(), MacroError> {
        match self.structure_stack.last().copied() {
            Some(StructuralScopeKind::Scope) => {
                self.structure_stack.pop();
                self.pop_visibility();
                Ok(())
            }
            Some(StructuralScopeKind::Namespace) | None => Err(MacroError::new(
                ".endblock/.endmodule found without matching .block/.module",
                Some(line_num),
                Some(1),
            )),
        }
    }

    fn push_namespace(&mut self, name: Option<&str>) {
        self.push_visibility();
        self.namespace_stack.push(name.map(str::to_ascii_uppercase));
        self.structure_stack.push(StructuralScopeKind::Namespace);
    }

    fn pop_namespace(&mut self, line_num: u32) -> Result<(), MacroError> {
        match self.structure_stack.last().copied() {
            Some(StructuralScopeKind::Namespace) => {
                self.structure_stack.pop();
                self.namespace_stack.pop();
                self.pop_visibility();
                Ok(())
            }
            Some(StructuralScopeKind::Scope) | None => Err(MacroError::new(
                ".endn/.endnamespace found without matching .namespace",
                Some(line_num),
                Some(1),
            )),
        }
    }

    pub fn expand_with_origins(
        &mut self,
        lines: &[String],
        origins: &[types::source_map::SourceOrigin],
    ) -> Result<ExpandedSource, MacroError> {
        self.expand_contextual(lines, origins, 0)
    }
    /// The caller resolves the CPU and syntax for this active invocation.
    /// Never retain its validator across includes, CPU switches or replay.
    pub fn expand_active_lines(
        &mut self,
        lines: &[String],
        origins: &[types::source_map::SourceOrigin],
        validator: Option<StatementValidator>,
        caller: Option<&mut Self>,
    ) -> Result<ExpandedSource, MacroError> {
        self.expand_active_changes(lines, origins, validator, caller)
            .map(|result| result.unwrap_or_else(|| (lines.to_vec(), origins.to_vec())))
    }

    /// Run all active hooks and state changes, but let the caller reuse a
    /// single untouched input row. An empty expansion is still Some.
    pub fn expand_active_changes(
        &mut self,
        lines: &[String],
        origins: &[types::source_map::SourceOrigin],
        validator: Option<StatementValidator>,
        caller: Option<&mut Self>,
    ) -> Result<Option<ExpandedSource>, MacroError> {
        debug_assert!(self.runtime_streaming);
        // A bundled definition uses a separate processor for isolation, but
        // generated names are still bound in the calling module's scope.
        if let Some(owner) = caller.as_ref() {
            self.invocations.clone_from(&owner.invocations);
        }
        self.statement_validator = validator;
        let result = self.expand_changes(lines, origins, 0);
        self.statement_validator = None;
        if let Some(owner) = caller {
            owner.invocations.clone_from(&self.invocations);
            // The caller traverses the generated lines on the next step.
            for (key, defs) in &self.private {
                owner
                    .private
                    .entry(key.clone())
                    .or_insert_with(|| defs.clone());
            }
        }
        result
    }

    pub fn statement_validator(&self) -> Option<StatementValidator> {
        self.statement_validator
    }

    pub fn is_structured_condition(source: &str) -> bool {
        matches!(source, ".iflet" | ".guard" | ".guardlet")
    }

    pub fn is_structured_splice(source: &str) -> bool {
        Self::is_splice_code(crate::text_utils::split_comment(source).0)
    }

    fn is_splice_code(code: &str) -> bool {
        code.split_whitespace()
            .next()
            .is_some_and(|head| head.eq_ignore_ascii_case(".splice"))
    }

    /// Number of source lines occupied by a typed list invocation.
    pub fn instruction_list_call_len(&self, lines: &[String]) -> Result<usize, MacroError> {
        self.instruction_list_call_len_at(lines, || None)
    }

    /// Use the same definition for block acquisition and actual substitution.
    pub fn instruction_list_call_len_at(
        &self,
        lines: &[String],
        owner: impl FnOnce() -> Option<Arc<str>>,
    ) -> Result<usize, MacroError> {
        let Some(line) = lines.first() else {
            return Ok(0);
        };
        let (code, _) = crate::text_utils::split_comment(line);
        let owner = if self.private.is_empty() {
            None
        } else {
            owner()
        };
        let (macros, namespaces) = self.macro_scope_for(owner.as_deref(), 1)?;
        let Some(inv) = parse_macro_invocation(&MacroHead::read(code), macros, namespaces, 1)?
        else {
            return Ok(1);
        };
        let def = &macros[&inv.resolved_key];
        if instruction_list_param(def)
            .and_then(|slot| inv.args.get(slot))
            .is_some_and(|source| source.trim().eq_ignore_ascii_case(".block"))
        {
            self.instruction_block_len(lines, 1)
        } else {
            Ok(1)
        }
    }

    fn expand_lines(&mut self, lines: &[String], depth: usize) -> Result<Vec<String>, MacroError> {
        self.expand_contextual(lines, &[], depth)
            .map(|(lines, _)| lines)
    }
    fn expand_contextual(
        &mut self,
        lines: &[String],
        origins: &[types::source_map::SourceOrigin],
        depth: usize,
    ) -> Result<ExpandedSource, MacroError> {
        self.expand_changes(lines, origins, depth)
            .map(|result| result.unwrap_or_else(|| (lines.to_vec(), origins.to_vec())))
    }

    fn expand_changes(
        &mut self,
        lines: &[String],
        origins: &[types::source_map::SourceOrigin],
        depth: usize,
    ) -> Result<Option<ExpandedSource>, MacroError> {
        if depth > self.max_depth {
            return Err(MacroError::new(
                format!(
                    "Expansion exceeded maximum depth ({}) (macro or statement)",
                    self.max_depth
                ),
                None,
                None,
            ));
        }

        let mut out = Vec::new();
        let mut out_origins = Vec::new();
        let mut current: Option<(String, MacroDef, MacroKind)> = None;
        let mut current_statement: Option<StatementDef> = None;
        let mut skip_statement_body = false;
        let statement_hooks = self.statement_support.as_ref().map(|support| support.hooks);

        let mut captured_until = 0;
        for (idx, line) in lines.iter().enumerate() {
            if idx < captured_until {
                continue;
            }
            let line_num = idx as u32 + 1;
            let fallback;
            let origin = match origins.get(idx) {
                Some(site) => site,
                None => {
                    fallback = types::source_map::SourceOrigin::new(None, line_num);
                    &fallback
                }
            };
            let (code, _) = crate::text_utils::split_comment(line);
            if self.runtime_tail && !self.runtime_streaming {
                out.push(line.clone());
                out_origins.push(origin.clone());
                continue;
            }

            let head = MacroHead::read(code);
            let outside_definition =
                current.is_none() && current_statement.is_none() && !skip_statement_body;
            let boundary = self.process_macro_directive(&head, line_num, outside_definition)?;
            if let Some(Boundary::Define(kind)) = boundary {
                let (name, params) = parse_macro_definition(&head, line_num)?;
                if current.is_some() {
                    return Err(MacroError::new(
                        "Nested .macro/.segment definitions are not supported",
                        Some(line_num),
                        Some(1),
                    ));
                }
                if current_statement.is_some() {
                    return Err(MacroError::new(
                        "Nested .statement definitions are not supported",
                        Some(line_num),
                        Some(1),
                    ));
                }
                if name.is_empty() {
                    return Err(MacroError::new(
                        "Macro name is required before .macro",
                        Some(line_num),
                        Some(1),
                    ));
                }
                let macro_key = self.qualify_macro_name(&name);
                if self.macros.contains_key(&macro_key) {
                    return Err(MacroError::new(
                        "Macro already defined",
                        Some(line_num),
                        Some(1),
                    ));
                }
                let param_defs = parse_macro_params(&params, line_num)?;
                let wrap_scope = kind == MacroKind::Macro;
                current = Some((
                    macro_key,
                    MacroDef {
                        params: param_defs,
                        body: Vec::new(),
                        origins: Vec::new(),
                        wrap_scope,
                        visibility: self.current_visibility(),
                    },
                    kind,
                ));
                continue;
            }

            if let Some(Boundary::End(kind)) = boundary {
                let Some((name, def, active_kind)) = current.take() else {
                    let message = match kind {
                        MacroKind::Macro => ".endmacro found without matching .macro",
                        MacroKind::Segment => ".endsegment found without matching .segment",
                    };
                    return Err(MacroError::new(message, Some(line_num), Some(1)));
                };
                if kind != active_kind {
                    let message = match kind {
                        MacroKind::Macro => "Expected .endsegment for .segment",
                        MacroKind::Segment => "Expected .endmacro for .macro",
                    };
                    return Err(MacroError::new(message, Some(line_num), Some(1)));
                }
                self.macros.insert(name, def);
                continue;
            }

            if let Some(statement_hooks) = statement_hooks {
                if skip_statement_body {
                    if matches!(
                        (statement_hooks.classify_directive)(code),
                        Some(StatementDirectiveKind::End)
                    ) {
                        skip_statement_body = false;
                    }
                    continue;
                }

                if let Some(kind) = (statement_hooks.classify_directive)(code) {
                    match kind {
                        StatementDirectiveKind::Def => {
                            if current_statement.is_some() {
                                return Err(MacroError::new(
                                    "Nested .statement definitions are not supported",
                                    Some(line_num),
                                    Some(1),
                                ));
                            }
                            if current.is_some() {
                                return Err(MacroError::new(
                                    "Cannot define .statement inside .macro/.segment",
                                    Some(line_num),
                                    Some(1),
                                ));
                            }
                            let (declaration, capture_label, tail) = lists::lower_statement(code);
                            match (statement_hooks.parse_definition)(&declaration, line_num) {
                                Ok((keyword, signature)) => {
                                    if tail.is_some() {
                                        lists::check_prefix(&signature, capture_label, line_num)?;
                                    }
                                    current_statement = Some(StatementDef {
                                        tail,
                                        capture_label,
                                        keyword,
                                        required_syntax: None,
                                        reviewed_library: false,
                                        signature,
                                        body: Vec::new(),
                                        origins: Vec::new(),
                                        visibility: self.current_visibility(),
                                    });
                                    continue;
                                }
                                Err(err) => {
                                    return Err(err);
                                }
                            }
                        }
                        StatementDirectiveKind::End => {
                            if let Some(def) = current_statement.take() {
                                let key = to_upper(&def.keyword);
                                self.statement_support
                                    .as_mut()
                                    .expect("statement support enabled")
                                    .defs
                                    .entry(key)
                                    .or_default()
                                    .push(Arc::new(def));
                                continue;
                            }
                            out.push(line.clone());
                            out_origins.push(origin.clone());
                            continue;
                        }
                    }
                }
            }

            if let Some(def) = current_statement.as_mut() {
                def.body.push(line.clone());
                def.origins.push(origin.clone());
                continue;
            }

            if let Some((name, def, _kind)) = current.as_mut() {
                let _ = name;
                def.body.push(line.clone());
                def.origins.push(origin.clone());
                continue;
            }

            if Self::is_structured_condition(code) && origin.structured_scope().is_some() {
                self.runtime_tail |= !self.runtime_streaming;
                out.push(line.clone());
                out_origins.push(origin.clone());
                continue;
            }

            if Self::is_splice_code(code) {
                // Only active traversal knows whether an enclosing conditional
                // selects this splice. Keep subsequent source in lexical order.
                if !self.runtime_streaming {
                    self.runtime_tail = true;
                    out.push(line.clone());
                    out_origins.push(origin.clone());
                    continue;
                }
                if let Some((spliced, spliced_origins)) = self.splice_instruction_list(code)? {
                    out.extend(spliced);
                    out_origins.extend(spliced_origins);
                    continue;
                }
            }

            let (macros, namespaces) =
                self.macro_scope_for(origin.template_owner.as_deref(), line_num)?;
            if let Some(mut inv) = parse_macro_invocation(&head, macros, namespaces, line_num)? {
                let def = macros
                    .get(&inv.resolved_key)
                    .cloned()
                    .ok_or_else(|| MacroError::new("Unknown macro", Some(line_num), Some(1)))?;
                let mut structured_capture = None;
                if let Some(slot) = instruction_list_param(&def) {
                    let source = inv.args.get(slot).cloned().unwrap_or_default();
                    let (captured, captured_origins) =
                        if source.trim().eq_ignore_ascii_case(".block") {
                            let length = self.instruction_block_len(&lines[idx..], line_num)?;
                            captured_until = idx + length;
                            let body = lines[idx + 1..idx + length - 1].to_vec();
                            let body_origins = (idx + 1..idx + length - 1)
                                .map(|index| {
                                    origins.get(index).cloned().unwrap_or_else(|| {
                                        types::source_map::SourceOrigin::new(None, index as u32 + 1)
                                    })
                                })
                                .collect();
                            (body, body_origins)
                        } else if source.trim().is_empty() {
                            (Vec::new(), Vec::new())
                        } else {
                            (vec![format!("    {source}")], vec![origin.clone()])
                        };
                    let previous_list_count = self.structured_lists.len();
                    let handle = self.capture_instruction_list(captured, captured_origins)?;
                    inv.args.resize(slot + 1, String::new());
                    if self.structured_lists.len() != previous_list_count {
                        structured_capture = Some(handle.clone());
                    }
                    inv.args[slot] = handle;
                }
                let mut args = build_macro_args(&def, &inv);
                let id = self.invocations.next();
                let mut expanded = Vec::new();
                let mut expanded_origins = Vec::new();
                if let Some(handle) = structured_capture {
                    expanded.push(String::new());
                    expanded_origins.push(origin.clone().with_structured_scope(
                        types::source_map::StructuredScopeAction::Capture(handle),
                    ));
                }
                if def.wrap_scope {
                    expanded.push(format_macro_block_start(&inv));
                    expanded_origins.push(origin.clone().with_macro_scope());
                }
                lists::visit_rows(
                    &def.body,
                    def.ident_list_parameter(),
                    &mut args,
                    id,
                    |index, mut body| {
                        let mut site = def
                            .origins
                            .get(index)
                            .cloned()
                            .unwrap_or_else(|| origin.clone());
                        if origin.template_owner.is_some() {
                            site.reviewed_statement = origin.reviewed_statement;
                        }
                        if crate::preprocess::bind_caller_path(&mut body) {
                            site.use_caller_path(origin);
                        }
                        expanded.push(body);
                        expanded_origins.push(site);
                    },
                )?;
                if def.wrap_scope {
                    expanded.push(format!("{}{}", inv.indent, ".endblock"));
                    expanded_origins.push(origin.clone());
                } else if let Some(label) = &inv.label {
                    if let Some(first) = expanded.first_mut() {
                        let trimmed = first.trim_start();
                        if trimmed.is_empty() {
                            *first = label.clone();
                        } else {
                            *first = format!("{label} {trimmed}");
                        }
                    } else {
                        expanded.push(label.clone());
                        expanded_origins.push(origin.clone());
                    }
                }
                let (expanded, expanded_origins) = if instruction_list_param(&def).is_some() {
                    self.expand_structured_body(&expanded, &expanded_origins, &args.named)?
                } else {
                    (expanded, expanded_origins)
                };
                let (nested, nested_origins) = if self.runtime_streaming {
                    (expanded, expanded_origins)
                } else {
                    self.expand_contextual(&expanded, &expanded_origins, depth + 1)?
                };
                out.extend(nested);
                out_origins.extend(nested_origins);
                continue;
            }

            // A nondefault profile may validate the original invocation with
            // the active CPU. Keep its label and raw operands until traversal.
            if let Some(statement_hooks) = statement_hooks
                .filter(|_| self.runtime_streaming || origin.syntax == Default::default())
            {
                if let Some(mut expanded) =
                    (statement_hooks.expand_invocation)(code, line_num, depth, self, origin)?
                {
                    let mut sites = std::mem::take(&mut self.statement_output_origins);
                    // The preview verifies the definition, even when acquisition
                    // uses the invocation's directory and diagnostic location.
                    let definitions = self.statement_preview.as_ref().map(|_| sites.clone());
                    if sites.len() != expanded.len() {
                        sites = vec![origin.clone(); expanded.len()];
                    }
                    for (body, site) in expanded.iter_mut().zip(&mut sites) {
                        if crate::preprocess::bind_caller_path(body) {
                            site.use_caller_path(origin);
                        }
                    }
                    if let (Some(preview), Some(definitions)) =
                        (&self.statement_preview, definitions)
                    {
                        if let Some(request) = preview.requests.get(&origin.line) {
                            request.observe(self, origin, line, &definitions, &expanded);
                        }
                    }
                    out_origins.extend(sites);
                    out.extend(expanded);
                    continue;
                }
            }

            let normalized = head.normalized_incbin();
            if self.runtime_streaming
                && lines.len() == 1
                && origins.len() == 1
                && normalized.is_none()
            {
                return Ok(None);
            }
            out.push(normalized.unwrap_or_else(|| line.clone()));
            out_origins.push(origin.clone());
            if !self.runtime_streaming
                && crate::preprocess::parse_include_target_from_source_line(line).is_some()
            {
                self.runtime_tail = true;
            }
        }

        if let Some((_name, _def, kind)) = current {
            let message = match kind {
                MacroKind::Macro => "Missing .endmacro for macro definition",
                MacroKind::Segment => "Missing .endsegment for segment definition",
            };
            return Err(MacroError::new(message, None, None));
        }

        if current_statement.is_some() {
            return Err(MacroError::new(
                "Missing .endstatement for statement definition",
                None,
                None,
            ));
        }

        Ok(Some((out, out_origins)))
    }
}

impl MacroProcessor {
    /// Classify structural delimiters by statement/formal meaning, never suffix.
    fn instruction_block_delta(&self, code: &str, line_num: u32) -> Result<i32, MacroError> {
        let (_, offset, _) = macro_processor_args_subst::parse_label(code);
        let statement = code[offset..].trim();
        if statement.eq_ignore_ascii_case(".block") {
            return Ok(1);
        }
        if statement.eq_ignore_ascii_case(".bend") || statement.eq_ignore_ascii_case(".endblock") {
            return Ok(-1);
        }
        if let Some(inv) = parse_macro_invocation(
            &MacroHead::read(code),
            &self.macros,
            &self.namespace_stack,
            line_num,
        )? {
            if instruction_list_param(&self.macros[&inv.resolved_key])
                .and_then(|slot| inv.args.get(slot))
                .is_some_and(|source| source.trim().eq_ignore_ascii_case(".block"))
            {
                return Ok(1);
            }
        }
        Ok(0)
    }

    fn instruction_block_len(&self, lines: &[String], line_num: u32) -> Result<usize, MacroError> {
        let mut nesting = 1i32;
        for (index, line) in lines.iter().enumerate().skip(1) {
            let (code, _) = crate::text_utils::split_comment(line);
            nesting += self.instruction_block_delta(code, line_num + index as u32)?;
            if nesting == 0 {
                return Ok(index + 1);
            }
        }
        Err(MacroError::new(
            "Missing .bend for captured List<Instruction> block",
            Some(line_num),
            Some(1),
        ))
    }
}

#[cfg(test)]
mod tests {
    use super::{CompileTimeVisibility, MacroProcessor};

    #[test]
    fn unchanged_active_input_is_distinct_from_an_empty_expansion() {
        let mut processor = MacroProcessor::new()
            .with_statement_support()
            .with_runtime_streaming();
        let sites = [types::source_map::SourceOrigin::new(
            Some("app.asm".into()),
            17,
        )];
        let mut changes = |line: &str| {
            processor
                .expand_active_changes(&[line.to_owned()], &sites, None, None)
                .unwrap()
        };
        assert_eq!(changes("  nop"), None);
        assert_eq!(
            changes(" .incbin 'f'"),
            Some((vec![" .incbin \"f\"".into()], sites.to_vec()))
        );
        let empty = processor
            .expand_active_changes(
                &[".statement Empty".into(), ".endstatement".into()],
                &[],
                None,
                None,
            )
            .unwrap();
        assert_eq!(empty, Some((vec![], vec![])));
        let called = processor
            .expand_active_changes(&[" Empty".into()], &sites, None, None)
            .unwrap();
        assert_eq!(called, Some((vec![], vec![])));
    }

    #[test]
    fn active_expansion_preserves_sites_and_incbin_names() {
        use types::source_map::SourceOrigin;
        let mut processor = MacroProcessor::new()
            .with_statement_support()
            .with_runtime_streaming();
        let site = SourceOrigin::new(Some("src/template.asm".into()), 17);
        for (line, expected) in [
            (" lda #1 ; keep", " lda #1 ; keep"),
            ("x.y: . IncBin 'a;b' ; drop", "x.y: . IncBin \"a;b\""),
            ("x .inCBin a.bin", "x .inCBin \"a.bin\""),
            (" .incbin .callerpath('x')", " .incbin .callerpath('x')"),
            ("x : .incbin a.bin", "x : .incbin a.bin"),
            (" .incbin", " .incbin"),
            ("x.incbin a.bin", "x.incbin a.bin"),
        ] {
            let (lines, sites) = processor
                .expand_active_lines(&[line.to_owned()], std::slice::from_ref(&site), None, None)
                .unwrap();
            assert_eq!(lines, [expected]);
            assert_eq!(sites, std::slice::from_ref(&site));
        }
        let (_, sites) = processor
            .expand_active_lines(
                &[" nop".into(), " rts".into()],
                std::slice::from_ref(&site),
                None,
                None,
            )
            .unwrap();
        assert_eq!(sites, [site, SourceOrigin::new(None, 2)]);
    }

    #[test]
    fn captured_block_symbols_do_not_open_nested_blocks() {
        let mut mp = MacroProcessor::new();
        mp.expand(&[
            "CAP .macro List<Instruction> content".into(),
            ".endmacro".into(),
            "SCALAR .macro value".into(),
            ".endmacro".into(),
        ])
        .unwrap();
        let source = [
            ".CAP content=.block",
            "    .byte foo.block",
            "    .SCALAR .block",
            ".bend",
        ]
        .map(str::to_string);
        assert_eq!(mp.instruction_list_call_len(&source).unwrap(), 4);
        // Grouping must see three immediate nodes, rather than swallowing the tail.
        let body = ["    .byte foo.block", "    .SCALAR .block", "    .byte 9"].map(str::to_string);
        let origins = (1..=3)
            .map(|line| types::source_map::SourceOrigin::new(None, line))
            .collect();
        let token = mp.capture_instruction_list(body.to_vec(), origins).unwrap();
        let (lines, _) = mp
            .expand_structured_body(
                &[format!(".byte .len({token})")],
                &[types::source_map::SourceOrigin::new(None, 1)],
                &std::collections::HashMap::new(),
            )
            .unwrap();
        assert_eq!(lines, vec![".byte 3"]);
    }

    #[test]
    fn visibility_index_tracks_public_and_private_macros() {
        let mut mp = MacroProcessor::new().with_statement_support();
        let lines = vec![
            ".pub".to_string(),
            "PUB .macro".to_string(),
            "    .byte 1".to_string(),
            ".endmacro".to_string(),
            ".priv".to_string(),
            "PRIV .macro".to_string(),
            "    .byte 2".to_string(),
            ".endmacro".to_string(),
        ];

        let _ = mp.expand(&lines).expect("expand");
        let exports = mp.take_native_exports();
        let visibility = exports.visibility_index();

        assert_eq!(visibility.get("PUB"), Some(&CompileTimeVisibility::Public));
        assert_eq!(
            visibility.get("PRIV"),
            Some(&CompileTimeVisibility::Private)
        );
    }

    #[test]
    fn inject_all_imports_only_public_macros() {
        let mut producer = MacroProcessor::new();
        let lines = vec![
            ".pub".to_string(),
            "PUB .macro".to_string(),
            "    .byte 1".to_string(),
            ".endmacro".to_string(),
            ".priv".to_string(),
            "PRIV .macro".to_string(),
            "    .byte 2".to_string(),
            ".endmacro".to_string(),
        ];

        let _ = producer.expand(&lines).expect("expand");
        let exports = producer.take_native_exports();

        let mut consumer = MacroProcessor::new();
        consumer.inject_all(&exports);

        assert!(consumer.macros.contains_key("PUB"));
        assert!(!consumer.macros.contains_key("PRIV"));
    }

    #[test]
    fn expands_simple_macro_with_params() {
        let mut mp = MacroProcessor::new().with_statement_support();
        let lines = vec![
            "COPY .macro src, dst".to_string(),
            "    lda .src".to_string(),
            "    sta .dst".to_string(),
            ".endmacro".to_string(),
            "    .COPY $12, $34".to_string(),
        ];
        let out = mp.expand(&lines).expect("expand");
        assert!(out.iter().any(|line| line.trim() == ".block"));
        assert!(out.contains(&"    lda $12".to_string()));
        assert!(out.contains(&"    sta $34".to_string()));
        assert!(out.iter().any(|line| line.trim() == ".endblock"));
    }

    #[test]
    fn expands_named_and_default_params() {
        let mut mp = MacroProcessor::new().with_statement_support();
        let lines = vec![
            "M .macro first, second=2".to_string(),
            "    .byte .first, .second".to_string(),
            ".endmacro".to_string(),
            "    .M 1".to_string(),
        ];
        let out = mp.expand(&lines).expect("expand");
        assert!(out.contains(&"    .byte 1, 2".to_string()));
    }

    #[test]
    fn expands_text_and_list_refs() {
        let mut mp = MacroProcessor::new().with_statement_support();
        let lines = vec![
            "MSG .macro text".to_string(),
            "    .byte @1".to_string(),
            "    .word .@".to_string(),
            ".endmacro".to_string(),
            "    .MSG 1+2".to_string(),
        ];
        let out = mp.expand(&lines).expect("expand");
        assert!(out.contains(&"    .byte 1+2".to_string()));
        assert!(out.contains(&"    .word 1+2".to_string()));
    }

    #[test]
    fn embedded_text_placeholder_joins_identifiers_and_quoted_strings() {
        let mut mp = MacroProcessor::new();
        let lines = vec![
            "EMIT .macro suffix".to_string(),
            "symbol@1: .word \"x@1\"".to_string(),
            "    .word symbol@1".to_string(),
            ".endmacro".to_string(),
            "    .EMIT A".to_string(),
        ];
        let expanded = mp.expand(&lines).expect("expand");
        assert!(expanded.iter().any(|line| line == "symbolA: .word \"xA\""));
        assert!(expanded.iter().any(|line| line.trim() == ".word symbolA"));
    }

    #[test]
    fn macro_args_preserve_list_and_range_literals() {
        let mut mp = MacroProcessor::new().with_statement_support();
        let lines = vec![
            "MIX .macro values, span".to_string(),
            "    .byte .len(.values), .len(.span)".to_string(),
            ".endmacro".to_string(),
            "    .MIX {1,2,3}, 0..=6:2".to_string(),
            "    .MIX({4,5}, 1..=3)".to_string(),
        ];
        let out = mp.expand(&lines).expect("expand");
        assert!(out.contains(&"    .byte .len({1,2,3}), .len(0..=6:2)".to_string()));
        assert!(out.contains(&"    .byte .len({4,5}), .len(1..=3)".to_string()));
    }

    #[test]
    fn directives_allow_a_spaced_dot_but_invocations_require_an_adjacent_name() {
        let mut processor = MacroProcessor::new().with_statement_support();
        let lines = [
            ".  MoDuLE main",
            "outer: .\tNaMeSpAcE",
            ". pUb",
            "put: . SeGmEnT val",
            "    .byte .val",
            ". eNdS",
            "    .put 17",
            "    . put 18",
            ".\tEnDn",
            ". EndModule",
        ]
        .map(str::to_owned);
        let expanded = processor.expand(&lines).unwrap();
        assert!(
            expanded.iter().any(|line| line.trim() == ".byte 17"),
            "{expanded:?}"
        );
        assert!(expanded.iter().any(|line| line == "    . put 18"));
        assert!(!expanded.iter().any(|line| line.contains(".byte 18")));
    }

    #[test]
    fn expands_segment_without_scope_block() {
        let mut mp = MacroProcessor::new().with_statement_support();
        let lines = vec![
            "INLINE .segment val".to_string(),
            "    .byte .val".to_string(),
            ".endsegment".to_string(),
            "    .INLINE 7".to_string(),
        ];
        let out = mp.expand(&lines).expect("expand");
        assert!(out.contains(&"    .byte 7".to_string()));
        assert!(!out.iter().any(|line| line.trim() == ".block"));
        assert!(!out.iter().any(|line| line.trim() == ".endblock"));
    }

    #[test]
    fn segment_args_preserve_list_literals() {
        let mut mp = MacroProcessor::new().with_statement_support();
        let lines = vec![
            "INLINE .segment values".to_string(),
            "    .byte .len(.values)".to_string(),
            ".endsegment".to_string(),
            "    .INLINE {10,20,30}".to_string(),
        ];
        let out = mp.expand(&lines).expect("expand");
        assert!(out.contains(&"    .byte .len({10,20,30})".to_string()));
        assert!(!out.iter().any(|line| line.trim() == ".block"));
        assert!(!out.iter().any(|line| line.trim() == ".endblock"));
    }

    #[test]
    fn expands_directive_first_macro_with_paren_call() {
        let mut mp = MacroProcessor::new().with_statement_support();
        let lines = vec![
            ".macro COPY(src, dst)".to_string(),
            "    lda .src".to_string(),
            "    sta .dst".to_string(),
            ".endmacro".to_string(),
            "    .COPY($12, $34)".to_string(),
        ];
        let out = mp.expand(&lines).expect("expand");
        assert!(out.iter().any(|line| line.trim() == ".block"));
        assert!(out.contains(&"    lda $12".to_string()));
        assert!(out.contains(&"    sta $34".to_string()));
        assert!(out.iter().any(|line| line.trim() == ".endblock"));
    }

    #[test]
    fn expands_zero_arg_macro_with_and_without_parens() {
        let mut mp = MacroProcessor::new().with_statement_support();
        let lines = vec![
            "PING .macro".to_string(),
            "    .byte 1".to_string(),
            ".endmacro".to_string(),
            "    .PING".to_string(),
            "    .PING()".to_string(),
        ];
        let out = mp.expand(&lines).expect("expand");
        assert!(out.iter().any(|line| line.trim() == ".block"));
        assert!(out.iter().filter(|line| line.trim() == ".byte 1").count() >= 2);
    }

    #[test]
    fn default_macro_processor_does_not_expand_statement_definitions() {
        let mut mp = MacroProcessor::new();
        let lines = vec![
            ".statement LOAD byte:val".to_string(),
            "    .byte .val".to_string(),
            ".endstatement".to_string(),
            "    LOAD 7".to_string(),
        ];
        let out = mp.expand(&lines).expect("expand");
        assert!(out
            .iter()
            .any(|line| line.trim() == ".statement LOAD byte:val"));
        assert!(out.iter().any(|line| line.trim() == "LOAD 7"));
    }

    #[test]
    fn statement_exports_keep_syntax_and_private_bindings_local_to_the_copy() {
        use types::source_map::{SourceOrigin, SourceSyntax};
        let mut processor = MacroProcessor::new().with_statement_support();
        let lines = [
            ".statement HELPER byte:val",
            "    .byte .val",
            ".endstatement",
            ".pub",
            ".statement EMIT byte:val",
            "    HELPER .val",
            ".endstatement",
        ]
        .map(String::from);
        let origins: Vec<_> = (1..=7).map(|line| SourceOrigin::new(None, line)).collect();
        processor.expand_with_origins(&lines, &origins).unwrap();
        let mut statements = processor.take_native_statement_defs();
        let index = statements
            .iter()
            .position(|s| s.keyword() == "EMIT")
            .unwrap();
        let original = statements[index].clone();
        let mut exports = processor.take_native_exports();
        exports.bind_private_templates("example", &mut statements);
        let bound = statements[index].clone();
        statements[index].require_syntax(SourceSyntax::Mot, true);

        assert_eq!(original.body_origins(), &origins[5..6]);
        assert_eq!(
            bound.body_origins()[0].template_owner.as_deref(),
            Some("example")
        );
        assert_eq!(bound.required_syntax(), None);
        assert!(!bound.reviewed_library());
        assert_eq!(statements[index].required_syntax(), Some(SourceSyntax::Mot));
        assert!(statements[index].reviewed_library());
        assert_eq!(statements[index].body_origins(), bound.body_origins());
    }

    #[test]
    fn expands_statement_with_capture() {
        let mut mp = MacroProcessor::new().with_statement_support();
        let lines = vec![
            ".statement LOAD byte:val".to_string(),
            "    .byte .val".to_string(),
            ".endstatement".to_string(),
            "    LOAD 7".to_string(),
        ];
        let out = mp.expand(&lines).expect("expand");
        assert!(out.contains(&"    .byte 7".to_string()));
        assert!(!out
            .iter()
            .any(|line| line.trim_start().starts_with(".statement")));
    }

    #[test]
    fn expands_statement_with_keyword_parameterization() {
        let mut mp = MacroProcessor::new().with_statement_support();
        let lines = vec![
            ".statement move.b char:dst \",\" char:src".to_string(),
            "    .byte 'b'".to_string(),
            ".endstatement".to_string(),
            "    move.b a,b".to_string(),
        ];
        let out = mp.expand(&lines).expect("expand");
        assert!(out.contains(&"    .byte 'b'".to_string()));
    }

    #[test]
    fn statement_with_label_attaches_correctly() {
        let mut mp = MacroProcessor::new().with_statement_support();
        let lines = vec![
            ".statement LOAD byte:val".to_string(),
            "    .byte .val".to_string(),
            ".endstatement".to_string(),
            "label: LOAD 7".to_string(),
        ];
        let out = mp.expand(&lines).expect("expand");
        assert!(out.iter().any(|line| {
            let trimmed = line.trim_start();
            trimmed.starts_with("label") && line.contains(".byte 7")
        }));
    }

    #[test]
    fn empty_statement_body_expands_to_nothing() {
        let mut mp = MacroProcessor::new().with_statement_support();
        let lines = vec![
            ".statement NOOP".to_string(),
            ".endstatement".to_string(),
            "    NOOP".to_string(),
        ];
        let out = mp.expand(&lines).expect("expand");
        assert!(!out.iter().any(|line| line.contains("NOOP")));
    }

    #[test]
    fn statement_longest_keyword_wins() {
        let mut mp = MacroProcessor::new().with_statement_support();
        let lines = vec![
            ".statement MOVE byte:val".to_string(),
            "    .byte .val".to_string(),
            ".endstatement".to_string(),
            ".statement MOVE.B byte:val".to_string(),
            "    .byte .val + 1".to_string(),
            ".endstatement".to_string(),
            "    MOVE.B 3".to_string(),
        ];
        let out = mp.expand(&lines).expect("expand");
        assert!(out.contains(&"    .byte 3 + 1".to_string()));
        assert!(!out.contains(&"    .byte 3".to_string()));
    }

    #[test]
    fn statement_numeric_literal_spelling_is_preserved() {
        let mut mp = MacroProcessor::new().with_statement_support();
        let lines = vec![
            ".statement LOAD byte:val".to_string(),
            "    .byte .val".to_string(),
            ".endstatement".to_string(),
            "    LOAD 0ffh".to_string(),
            "    LOAD %1010".to_string(),
            "    LOAD $ff".to_string(),
        ];
        let out = mp.expand(&lines).expect("expand");
        assert!(out.contains(&"    .byte 0ffh".to_string()));
        assert!(out.contains(&"    .byte %1010".to_string()));
        assert!(out.contains(&"    .byte $ff".to_string()));
    }

    #[test]
    fn statement_dollar_hex_ending_in_suffix_chars() {
        // Regression: $BB was misinterpreted because the trailing-B binary
        // suffix heuristic in parse_number fired before the $ prefix check,
        // causing byte-capture matching to fail.
        let mut mp = MacroProcessor::new().with_statement_support();
        let lines = vec![
            ".statement PUSHB byte:v".to_string(),
            "    .byte .v".to_string(),
            ".endstatement".to_string(),
            "    PUSHB $AA".to_string(),
            "    PUSHB $BB".to_string(),
            "    PUSHB $AB".to_string(),
            "    PUSHB $0B".to_string(),
            "    PUSHB $FB".to_string(),
        ];
        let out = mp.expand(&lines).expect("expand");
        assert!(out.contains(&"    .byte $AA".to_string()), "missing $AA");
        assert!(out.contains(&"    .byte $BB".to_string()), "missing $BB");
        assert!(out.contains(&"    .byte $AB".to_string()), "missing $AB");
        assert!(out.contains(&"    .byte $0B".to_string()), "missing $0B");
        assert!(out.contains(&"    .byte $FB".to_string()), "missing $FB");
    }

    #[test]
    fn resolves_same_macro_name_by_nearest_namespace_scope() {
        let mut mp = MacroProcessor::new();
        let lines = vec![
            ".namespace outer".to_string(),
            "BEGIN .macro".to_string(),
            "    .byte 1".to_string(),
            ".endmacro".to_string(),
            "    .BEGIN".to_string(),
            "    .namespace inner".to_string(),
            "BEGIN .macro".to_string(),
            "    .byte 2".to_string(),
            ".endmacro".to_string(),
            "    .BEGIN".to_string(),
            "    .endn".to_string(),
            "    .BEGIN".to_string(),
            ".endn".to_string(),
        ];
        let out = mp.expand(&lines).expect("expand");
        let rendered = out.join("\n");
        assert!(
            rendered.contains(".byte 1\n") || rendered.contains(".byte 1\r\n"),
            "expected outer namespace expansion: {rendered}"
        );
        assert!(
            rendered.contains(".byte 2\n") || rendered.contains(".byte 2\r\n"),
            "expected inner namespace expansion: {rendered}"
        );
        let one_count = out.iter().filter(|line| line.trim() == ".byte 1").count();
        let two_count = out.iter().filter(|line| line.trim() == ".byte 2").count();
        assert_eq!(one_count, 2, "outer macro should be selected twice");
        assert_eq!(two_count, 1, "inner macro should be selected once");
    }

    #[test]
    fn namespace_macro_shadows_global_macro() {
        let mut mp = MacroProcessor::new();
        let lines = vec![
            "BEGIN .macro".to_string(),
            "    .byte 1".to_string(),
            ".endmacro".to_string(),
            ".namespace outer".to_string(),
            "BEGIN .macro".to_string(),
            "    .byte 2".to_string(),
            ".endmacro".to_string(),
            "    .BEGIN".to_string(),
            ".endn".to_string(),
            "    .BEGIN".to_string(),
        ];
        let out = mp.expand(&lines).expect("expand");
        let bytes = out
            .iter()
            .filter(|line| line.trim().starts_with(".byte"))
            .map(|line| line.trim().to_string())
            .collect::<Vec<_>>();
        assert_eq!(bytes, [".byte 2", ".byte 1"]);
    }

    #[test]
    fn falls_back_to_global_macro_when_namespace_local_not_found() {
        let mut mp = MacroProcessor::new();
        let lines = vec![
            "GLOBAL .macro".to_string(),
            "    .byte 9".to_string(),
            ".endmacro".to_string(),
            ".namespace outer".to_string(),
            "    .GLOBAL".to_string(),
            ".endn".to_string(),
        ];
        let out = mp.expand(&lines).expect("expand");
        assert!(out.iter().any(|line| line.trim() == ".byte 9"));
    }

    #[test]
    fn supports_name_first_namespace_spelling_for_macro_resolution() {
        let mut mp = MacroProcessor::new();
        let lines = vec![
            "outer .namespace".to_string(),
            "BEGIN .macro".to_string(),
            "    .byte 3".to_string(),
            ".endmacro".to_string(),
            "    .BEGIN".to_string(),
            ".endn".to_string(),
        ];
        let out = mp.expand(&lines).expect("expand");
        assert!(out.iter().any(|line| line.trim() == ".byte 3"));
    }

    #[test]
    fn reports_unmatched_namespace_close() {
        let mut mp = MacroProcessor::new();

        let err = mp
            .expand(&[".endn".to_string()])
            .expect_err("namespace close should fail");

        assert_eq!(
            err.message(),
            ".endn/.endnamespace found without matching .namespace"
        );
    }

    #[test]
    fn reports_unmatched_scope_close() {
        let mut mp = MacroProcessor::new();

        let err = mp
            .expand(&[".endblock".to_string()])
            .expect_err("scope close should fail");

        assert_eq!(
            err.message(),
            ".endblock/.endmodule found without matching .block/.module"
        );
    }
}
