// SPDX-License-Identifier: GPL-3.0-or-later

use std::collections::{HashMap, HashSet};
use std::io;
use std::path::{Path, PathBuf};

use asm::error::{AsmError, AsmErrorKind, AsmRunError, Diagnostic, Severity};
use asm::line::AsmLine;
use asm::phase_profile::{self, PhaseBucket};
use asm::preprocess::{AsmMacroExports, AsmMacroProcessor};
use asm::repetition;
use opcore::conditional::MatchValue;
use opcore::expr::{eval_expr as eval_core_expr, EvalContext};
use opcore::expression::expression_contains;
use opcore::macro_processor::CompileTimeVisibility;
use opcore::modules::{expr_to_ident, extract_module_block, UseDirectiveSpec};
use opcore::parser::{Expr, LineAst, Parser};
use opcore::tokenizer::{ConditionalKind, Span};
use registry::ModuleRegistry;
use types::asm_value::AsmValue;
use types::path_display::stable_path_string;
use types::processing::ProcessingOutcome;
use types::source_map::{SourceMap, SourceOrigin};
use types::symbol::SymbolTable;
use types::symbol::SymbolVisibility;

use crate::{FsSourceProvider, SourceProvider};

#[derive(Debug, Clone)]
struct ModuleFileInfo {
    path: PathBuf,
    source_root: PathBuf,
    has_explicit_modules: bool,
}

#[derive(Debug, Default)]
struct ModuleIndex {
    modules: HashMap<String, Vec<ModuleFileInfo>>,
}

#[derive(Debug)]
struct ModuleSource {
    module_id: String,
    path: PathBuf,
    lines: Vec<String>,
    first_line: u32,
    origins: Vec<SourceOrigin>,
    params: HashMap<String, AsmValue>,
}

#[derive(Clone)]
pub(crate) struct PreparedRootSource {
    pub(crate) lines: Vec<String>,
    pub(crate) origins: Vec<SourceOrigin>,
}

struct ModuleLoadContext<'a> {
    index: &'a ModuleIndex,
    loaded: &'a mut HashSet<String>,
    configurations: &'a mut HashMap<String, HashMap<String, AsmValue>>,
    entry_modules: HashMap<String, ModuleSource>,
    order: &'a mut Vec<(String, ModuleSource)>,
    stack: &'a mut Vec<String>,
    defines: &'a [String],
    include_roots: &'a [PathBuf],
    dependency_files: &'a mut HashSet<PathBuf>,
    pp_macro_depth: usize,
    syntax: types::source_map::SourceSyntax,
    source_provider: &'a dyn SourceProvider,
    acquired: &'a asm::engine::AcquiredModuleGraph,
    siblings: &'a HashMap<String, Vec<ModuleUseRef>>,
    deferred_missing: Option<&'a mut Option<AsmRunError>>,
}

#[derive(Debug, Clone)]
struct ModuleUseRef {
    module_id: String,
    span: Span,
    params: HashMap<String, AsmValue>,
}

fn canonical_module_id(module_id: &str) -> String {
    module_id.to_ascii_lowercase()
}

fn module_search_root(root_path: &Path) -> PathBuf {
    match root_path.parent() {
        Some(parent) if !parent.as_os_str().is_empty() => parent.to_path_buf(),
        _ => PathBuf::from("."),
    }
}

fn module_id_from_path(path: &Path) -> Result<String, AsmRunError> {
    crate::root_module_id_from_lines(path, &[])
}

fn expand_with_processor(
    mp: &mut AsmMacroProcessor,
    lines: &[String],
    origins: &[SourceOrigin],
) -> Result<(Vec<String>, Vec<SourceOrigin>), AsmRunError> {
    let _expand_scope = phase_profile::scope(PhaseBucket::PrepareMacroSegmentStatementExpand);
    match mp.expand_with_origins(lines, origins) {
        Ok(lines) => Ok(lines),
        Err(err) => {
            let err_msg = AsmError::new(AsmErrorKind::Preprocess, err.message(), None);
            let mut diagnostics = Vec::new();
            if let Some(line) = err.line() {
                diagnostics.push(
                    Diagnostic::new(line, Severity::Error, err_msg.clone())
                        .with_column(err.column()),
                );
            }
            Err(AsmRunError::new_with_traces(
                err_msg,
                diagnostics,
                lines.to_vec(),
                mp.take_runtime_processing_traces(),
            ))
        }
    }
}

fn is_wildcard_selective(items: &[String]) -> bool {
    items.len() == 1 && items[0] == "*"
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ActiveConditionalKind {
    If,
    Switch,
}

#[derive(Debug, Clone)]
struct ActiveConditionalFrame {
    kind: ActiveConditionalKind,
    parent_active: bool,
    branch_taken: bool,
    current_active: bool,
    switch_value: Option<MatchValue>,
    uncertain: bool,
    unresolved: bool,
}

#[derive(Debug, Default)]
struct StaticConditionalEvalContext {
    values: HashMap<String, AsmValue>,
    mutable: HashSet<String>,
    module_id: Option<String>,
    struct_body: Vec<LineAst>,
    invalid_struct: bool,
    schemas: HashSet<String>,
    unavailable_iterators: HashSet<String>,
}

impl EvalContext for StaticConditionalEvalContext {
    fn lookup_symbol(&self, name: &str) -> Option<i64> {
        let key = name.to_ascii_uppercase();
        if self.unavailable_iterators.contains(&key) {
            return None;
        }
        match self.values.get(&key) {
            Some(AsmValue::Scalar(value)) => Some(*value),
            _ => None,
        }
    }

    fn current_address(&self) -> Option<i64> {
        None
    }
}

impl StaticConditionalEvalContext {
    fn evaluate(&self, expr: &Expr) -> Result<AsmValue, String> {
        if contains_current_address(expr) {
            return Err("Current address ($) not available".into());
        }
        // Preserve the shared scalar evaluator and its inexpensive context for
        // scalar-only expressions; compound grammar uses the full evaluator.
        if let Ok(value) = eval_core_expr(expr, self) {
            return Ok(AsmValue::Scalar(value));
        }
        // Use the ordinary assembler value evaluator with only values already
        // known at this source site. No labels or assembly address are supplied.
        self.with_evaluator(|evaluator| {
            evaluator
                .eval_value_ast_requiring_defined_symbols(expr)
                .map_err(|error| error.error.message().to_owned())
        })
    }

    fn with_evaluator<T>(
        &self,
        action: impl FnOnce(&mut AsmLine<'_>) -> Result<T, String>,
    ) -> Result<T, String> {
        let registry = ModuleRegistry::new();
        let mut symbols = SymbolTable::new();
        for (name, value) in &self.values {
            if self.schemas.contains(name) || self.unavailable_iterators.contains(name) {
                continue;
            }
            let scalar = match value {
                AsmValue::Scalar(value) => *value as u32,
                _ => 0,
            };
            if symbols.add(name, scalar, false, SymbolVisibility::Public, None)
                != types::symbol::SymbolTableResult::Ok
            {
                return Err("Compile-time symbol table capacity exceeded".into());
            }
        }
        let mut evaluator = AsmLine::new(&mut symbols, &registry);
        if let Some(module_id) = &self.module_id {
            let operand = Expr::Identifier(module_id.clone(), Span::default());
            if evaluator.begin_module_directive_ast(&[operand]) == asm::error::LineStatus::Error {
                return Err(evaluator
                    .error()
                    .expect("module error")
                    .message()
                    .to_owned());
            }
        }
        for (name, value) in &self.values {
            if self.unavailable_iterators.contains(name) {
                continue;
            }
            if self.schemas.contains(name) {
                let AsmValue::Struct(definition) = value else {
                    unreachable!("schemas carry struct definitions")
                };
                if evaluator.register_struct_definition(definition.clone())
                    == asm::error::LineStatus::Error
                {
                    return Err(evaluator
                        .error()
                        .expect("struct error")
                        .message()
                        .to_owned());
                }
            } else {
                evaluator.set_value_symbol(name, value.clone());
            }
        }
        action(&mut evaluator)
    }

    fn record_struct(&mut self, ast: &LineAst, scope_depth: usize) {
        let mnemonic = match ast {
            LineAst::Statement(statement) => statement.mnemonic.as_deref(),
            _ => None,
        };
        if self.struct_body.is_empty() {
            if scope_depth != 0
                || !mnemonic.is_some_and(|name| name.eq_ignore_ascii_case(".struct"))
            {
                return;
            }
            self.invalid_struct = false;
        }
        self.struct_body.push(ast.clone());
        if !mnemonic.is_some_and(|name| name.eq_ignore_ascii_case(".endstruct")) {
            return;
        }
        let body = std::mem::take(&mut self.struct_body);
        if self.invalid_struct {
            return;
        }
        let definition = self.with_evaluator(|evaluator| {
            let mut definition = None;
            for (index, ast) in body.iter().enumerate() {
                definition = evaluator
                    .capture_compile_time_struct_ast(ast, index as u32 + 1)
                    .map_err(|error| error.message().to_owned())?;
            }
            definition.ok_or_else(|| "incomplete struct definition".into())
        });
        if let Ok(definition) = definition {
            let name = match &self.module_id {
                Some(module_id) => definition
                    .name
                    .strip_prefix(&format!("{module_id}."))
                    .unwrap_or(&definition.name),
                None => &definition.name,
            }
            .to_ascii_uppercase();
            // Failed/repeated declarations are diagnosed by ordinary assembly;
            // preparation must not replace an established readonly binding.
            if !self.values.contains_key(&name) {
                self.schemas.insert(name.clone());
                self.values.insert(name, AsmValue::Struct(definition));
            }
        }
    }

    fn evaluate_match(&self, expr: &Expr) -> Result<MatchValue, String> {
        if contains_current_address(expr) {
            return Err("Current address ($) not available".into());
        }
        if !contains_string_literal(expr) {
            if let Ok(value) = eval_core_expr(expr, self) {
                return Ok(MatchValue::Scalar(value as u32));
            }
        }
        self.with_evaluator(|evaluator| {
            evaluator
                .eval_match_value_ast_requiring_defined_symbols(expr)
                .map_err(|error| error.error.message().to_owned())
        })
    }

    fn evaluate_scalar(&self, expr: &Expr) -> Result<i64, String> {
        if contains_current_address(expr) {
            return Err("Current address ($) not available".into());
        }
        if let Ok(value) = eval_core_expr(expr, self) {
            return Ok(value);
        }
        self.with_evaluator(|evaluator| {
            evaluator
                .eval_scalar_ast_requiring_defined_symbols(expr)
                .map_err(|error| error.error.message().to_owned())
        })
    }
}

fn current_branch_is_active(stack: &[ActiveConditionalFrame]) -> bool {
    stack
        .last()
        .map(|frame| frame.current_active)
        .unwrap_or(true)
}

fn eval_static_condition(expr: &Expr, values: &StaticConditionalEvalContext) -> Option<bool> {
    values.evaluate_scalar(expr).ok().map(|value| value != 0)
}

fn record_compile_time_value(ast: &LineAst, values: &mut StaticConditionalEvalContext) {
    if let LineAst::Statement(statement) = ast {
        if statement
            .mnemonic
            .as_deref()
            .is_some_and(|name| name.eq_ignore_ascii_case(".module"))
        {
            values.module_id = statement.operands.first().and_then(expr_to_ident);
        }
    }
    if let LineAst::Assignment(assignment) = ast {
        if !matches!(
            assignment.op,
            opcore::parser::AssignOp::Const
                | opcore::parser::AssignOp::Var
                | opcore::parser::AssignOp::VarIfUndef
        ) {
            let key = assignment.label.name.to_ascii_uppercase();
            // Preserve constants; ordinary assembly reports attempted readonly updates.
            if !values.mutable.contains(&key) {
                return;
            }
            let updated = values
                .values
                .get(&key)
                .and_then(AsmValue::as_scalar)
                .and_then(|left| {
                    let right = values.evaluate_scalar(&assignment.expr).ok()?;
                    opcore::expression::apply_scalar_assignment_op(
                        assignment.op,
                        left,
                        right,
                        assignment.span,
                    )
                    .ok()
                });
            if let Some(value) = updated {
                values.values.insert(key, AsmValue::Scalar(value));
            } else {
                // A failed update must not leave stale input for a later .use.
                values.values.remove(&key);
            }
            return;
        }
    }
    let Some((name, expr, mutable, only_if_undefined)) = compile_time_declaration(ast) else {
        return;
    };
    let key = name.to_ascii_uppercase();
    if only_if_undefined && (values.values.contains_key(&key) || values.mutable.contains(&key)) {
        return;
    }
    if values.values.contains_key(&key) && !values.mutable.contains(&key) {
        return;
    }
    if mutable {
        values.mutable.insert(key.clone());
    }
    if let Ok(value) = values.evaluate(expr) {
        values.values.insert(key, value);
    } else {
        values.values.remove(&key);
    }
}

fn compile_time_declaration(ast: &LineAst) -> Option<(&str, &Expr, bool, bool)> {
    Some(match ast {
        LineAst::Assignment(assignment)
            if matches!(
                assignment.op,
                opcore::parser::AssignOp::Const
                    | opcore::parser::AssignOp::Var
                    | opcore::parser::AssignOp::VarIfUndef
            ) =>
        {
            (
                &assignment.label.name,
                &assignment.expr,
                assignment.op != opcore::parser::AssignOp::Const,
                assignment.op == opcore::parser::AssignOp::VarIfUndef,
            )
        }
        LineAst::Statement(statement) if statement.operands.len() == 1 => {
            let label = statement.label.as_ref()?;
            let mnemonic = statement.mnemonic.as_deref()?;
            if mnemonic.eq_ignore_ascii_case(".const") {
                (&label.name, &statement.operands[0], false, false)
            } else if mnemonic.eq_ignore_ascii_case(".var") || mnemonic.eq_ignore_ascii_case(".set")
            {
                (&label.name, &statement.operands[0], true, false)
            } else {
                return None;
            }
        }
        _ => return None,
    })
}

fn invalidate_compile_time_write(ast: &LineAst, values: &mut StaticConditionalEvalContext) {
    let binding_key = |name: &str| {
        let key = name.to_ascii_uppercase();
        if values.values.contains_key(&key) || values.mutable.contains(&key) {
            return key;
        }
        // An explicit current-module qualifier still names a module binding
        // inside local scopes. Exact dotted binding names retain precedence.
        values
            .module_id
            .as_ref()
            .and_then(|module_id| {
                key.strip_prefix(&format!("{}.", module_id.to_ascii_uppercase()))
                    .filter(|name| values.mutable.contains(*name))
                    .map(str::to_owned)
            })
            .unwrap_or(key)
    };
    let key = if let Some((name, _, mutable, only_if_undefined)) = compile_time_declaration(ast) {
        let key = binding_key(name);
        if (only_if_undefined && values.mutable.contains(&key))
            || (values.values.contains_key(&key)
                && (only_if_undefined || !values.mutable.contains(&key)))
        {
            return;
        }
        if mutable {
            values.mutable.insert(key.clone());
        }
        key
    } else if let LineAst::Assignment(assignment) = ast {
        let key = binding_key(&assignment.label.name);
        if !values.mutable.contains(&key) {
            return;
        }
        key
    } else {
        return;
    };
    values.values.remove(&key);
}

fn parse_graph_line(line: &str, line_num: u32) -> Option<LineAst> {
    match Parser::process_opcore_line_request(line, line_num) {
        ProcessingOutcome::Done(ast) => Some(ast),
        ProcessingOutcome::Return(_) => {
            if !line.as_bytes().contains(&b'.') {
                return None;
            }
            let ast = Parser::from_line(line, line_num)
                .ok()?
                .parse_compat_mixed_line()
                .ok()?;
            match &ast {
                LineAst::Statement(statement)
                    if statement
                        .mnemonic
                        .as_deref()
                        .is_some_and(|name| name.starts_with('.')) =>
                {
                    Some(ast)
                }
                _ => None,
            }
        }
        _ => None,
    }
}

fn update_nested_scope_depth(ast: &LineAst, depth: &mut usize) {
    let LineAst::Statement(statement) = ast else {
        return;
    };
    let Some(name) = statement.mnemonic.as_deref() else {
        return;
    };
    if [".module", ".endmodule"]
        .iter()
        .any(|keyword| name.eq_ignore_ascii_case(keyword))
    {
        *depth = 0;
    } else if [".block", ".namespace", ".macro", ".segment", ".struct"]
        .iter()
        .any(|keyword| name.eq_ignore_ascii_case(keyword))
    {
        *depth += 1;
    } else if [
        ".bend",
        ".endblock",
        ".endn",
        ".endnamespace",
        ".endmacro",
        ".endm",
        ".endsegment",
        ".ends",
        ".endstruct",
    ]
    .iter()
    .any(|keyword| name.eq_ignore_ascii_case(keyword))
    {
        *depth = depth.saturating_sub(1);
    }
}

fn contains_string_literal(expr: &Expr) -> bool {
    expression_contains(expr, |expr| matches!(expr, Expr::String(_, _)))
}

fn contains_current_address(expr: &Expr) -> bool {
    expression_contains(expr, |expr| matches!(expr, Expr::Dollar(_)))
}

fn apply_conditional_ast(
    stack: &mut Vec<ActiveConditionalFrame>,
    kind: ConditionalKind,
    exprs: &[Expr],
    values: &StaticConditionalEvalContext,
    include_unknown: bool,
) {
    let parent_active = current_branch_is_active(stack);
    match kind {
        ConditionalKind::If => {
            let condition = exprs
                .first()
                .and_then(|expr| eval_static_condition(expr, values));
            let uncertain = include_unknown && condition.is_none();
            let branch_active = parent_active && condition.unwrap_or(uncertain);
            stack.push(ActiveConditionalFrame {
                kind: ActiveConditionalKind::If,
                parent_active,
                branch_taken: branch_active && !uncertain,
                current_active: branch_active,
                switch_value: None,
                uncertain,
                unresolved: parent_active && condition.is_none(),
            });
        }
        ConditionalKind::ElseIf => {
            let Some(frame) = stack.last_mut() else {
                return;
            };
            if frame.kind != ActiveConditionalKind::If {
                return;
            }
            let condition = exprs
                .first()
                .and_then(|expr| eval_static_condition(expr, values));
            let uncertain = include_unknown && condition.is_none();
            let branch_active =
                frame.parent_active && !frame.branch_taken && condition.unwrap_or(uncertain);
            frame.current_active = branch_active;
            frame.branch_taken |= branch_active && !uncertain;
            frame.uncertain |= uncertain;
            frame.unresolved |= frame.parent_active && !frame.branch_taken && condition.is_none();
        }
        ConditionalKind::Else => {
            let Some(frame) = stack.last_mut() else {
                return;
            };
            if frame.kind != ActiveConditionalKind::If {
                return;
            }
            let branch_active = frame.parent_active && !frame.branch_taken;
            frame.current_active = branch_active;
            frame.branch_taken |= branch_active;
        }
        ConditionalKind::EndIf => {
            if matches!(
                stack.last().map(|frame| frame.kind),
                Some(ActiveConditionalKind::If)
            ) {
                stack.pop();
            }
        }
        ConditionalKind::Switch => {
            let switch_value = if parent_active {
                exprs
                    .first()
                    .and_then(|expr| values.evaluate_match(expr).ok())
            } else {
                None
            };
            let unresolved = switch_value.is_none();
            stack.push(ActiveConditionalFrame {
                kind: ActiveConditionalKind::Switch,
                parent_active,
                branch_taken: false,
                current_active: false,
                switch_value,
                uncertain: include_unknown && unresolved,
                unresolved: parent_active && unresolved,
            });
        }
        ConditionalKind::Case => {
            let Some(frame) = stack.last_mut() else {
                return;
            };
            if frame.kind != ActiveConditionalKind::Switch {
                return;
            }
            let mut case_match = false;
            let mut case_unknown = frame.switch_value.is_none();
            if frame.parent_active && !frame.branch_taken {
                if let Some(selector) = &frame.switch_value {
                    for expr in exprs {
                        match values.evaluate_match(expr) {
                            Ok(value) if selector.matches(&value) => {
                                case_match = true;
                                break;
                            }
                            Ok(_) => {}
                            Err(_) => {
                                frame.unresolved = true;
                                case_unknown = true;
                                break;
                            }
                        }
                    }
                }
            }
            frame.uncertain |= include_unknown && case_unknown;
            let branch_active = frame.parent_active
                && !frame.branch_taken
                && (case_match || (include_unknown && case_unknown));
            frame.current_active = branch_active;
            frame.branch_taken |= branch_active && !case_unknown;
        }
        ConditionalKind::Default => {
            let Some(frame) = stack.last_mut() else {
                return;
            };
            if frame.kind != ActiveConditionalKind::Switch {
                return;
            }
            let branch_active = frame.parent_active && !frame.branch_taken;
            frame.current_active = branch_active;
            frame.branch_taken |= branch_active;
        }
        ConditionalKind::EndSwitch => {
            if matches!(
                stack.last().map(|frame| frame.kind),
                Some(ActiveConditionalKind::Switch)
            ) {
                stack.pop();
            }
        }
    }
}

// Follow unresolved branches and runtime repetition only to discard values a
// write could change. Local declarations and known inactive branches cannot
// poison module values; repetition is executed later by the ordinary assembler.
#[derive(Default)]
struct UncertainWrites {
    stack: Vec<ActiveConditionalFrame>,
    scope_depth: usize,
    repetitions: Vec<(bool, Option<String>)>,
}

impl UncertainWrites {
    fn in_runtime_repetition(&self) -> bool {
        !self.repetitions.is_empty()
    }

    fn observe(&mut self, ast: &LineAst, values: &mut StaticConditionalEvalContext) {
        if let LineAst::Conditional(cond) = ast {
            apply_conditional_ast(&mut self.stack, cond.kind, &cond.exprs, values, true);
        } else if current_branch_is_active(&self.stack) {
            if let LineAst::Statement(statement) = ast {
                if let Some(name) = statement.mnemonic.as_deref() {
                    if repetition::is_for_like_directive_name(name)
                        || repetition::is_while_like_directive_name(name)
                    {
                        let scoped = repetition::is_scoped_for_directive_name(name)
                            || repetition::is_scoped_while_directive_name(name);
                        let iterator = (repetition::is_for_like_directive_name(name)
                            && statement.operands.len() == 2)
                            .then(|| expr_to_ident(&statement.operands[0]))
                            .flatten()
                            .map(|name| name.to_ascii_uppercase());
                        if let Some(iterator) = &iterator {
                            values.unavailable_iterators.insert(iterator.clone());
                        }
                        self.repetitions.push((scoped, iterator));
                        self.scope_depth += usize::from(scoped);
                        if !values.struct_body.is_empty() {
                            values.invalid_struct = true;
                        }
                        return;
                    }
                    if repetition::is_endfor_directive_name(name)
                        || repetition::is_endwhile_directive_name(name)
                    {
                        if let Some((scoped, _)) = self.repetitions.pop() {
                            self.scope_depth = self.scope_depth.saturating_sub(usize::from(scoped));
                        }
                        values.unavailable_iterators = self
                            .repetitions
                            .iter()
                            .filter_map(|(_, iterator)| iterator.clone())
                            .collect();
                        return;
                    }
                }
            }
            update_nested_scope_depth(ast, &mut self.scope_depth);
            if self.in_runtime_repetition() || self.stack.iter().any(|frame| frame.unresolved) {
                let module_write = values.module_id.as_ref().is_some_and(|module_id| {
                    repetition::line_label(ast).is_some_and(|label| {
                        label
                            .name
                            .to_ascii_uppercase()
                            .starts_with(&format!("{}.", module_id.to_ascii_uppercase()))
                    })
                });
                if self.scope_depth == 0 || module_write {
                    invalidate_compile_time_write(ast, values);
                }
            }
        }
    }
}

fn scan_active_module_items_with_values(
    lines: &[String],
    values: StaticConditionalEvalContext,
) -> Vec<LineAst> {
    scan_module_items(lines, values, false)
}

fn scan_module_items(
    lines: &[String],
    mut values: StaticConditionalEvalContext,
    potential: bool,
) -> Vec<LineAst> {
    let _parse_scope = phase_profile::scope(PhaseBucket::PrepareParseLineAst);
    let mut out = Vec::new();
    let mut stack = Vec::new();
    let mut scope_depth = 0;
    let mut uncertain_writes = UncertainWrites::default();
    for (idx, line) in lines.iter().enumerate() {
        let Some(ast) = parse_graph_line(line, idx as u32 + 1) else {
            if !values.struct_body.is_empty() {
                values.invalid_struct = true;
            }
            continue;
        };
        uncertain_writes.observe(&ast, &mut values);
        if let LineAst::Conditional(cond) = &ast {
            apply_conditional_ast(&mut stack, cond.kind, &cond.exprs, &values, potential);
            if !values.struct_body.is_empty() && stack.iter().any(|frame| frame.unresolved) {
                values.invalid_struct = true;
            }
            continue;
        }
        if current_branch_is_active(&stack) {
            if !uncertain_writes.in_runtime_repetition()
                && !stack
                    .iter()
                    .any(|frame| frame.uncertain || frame.unresolved)
            {
                values.record_struct(&ast, scope_depth);
            }
            update_nested_scope_depth(&ast, &mut scope_depth);
            if scope_depth == 0
                && !uncertain_writes.in_runtime_repetition()
                && !stack
                    .iter()
                    .any(|frame| frame.uncertain || frame.unresolved)
            {
                record_compile_time_value(&ast, &mut values);
            }
            if !potential || scope_depth == 0 {
                out.push(ast);
            }
        }
    }
    out
}

pub(crate) fn scan_module_ids_from_processing(lines: &[String]) -> Vec<String> {
    scan_module_starts_from_processing(lines)
        .into_iter()
        .map(|(id, _)| id)
        .collect()
}

fn scan_module_starts_from_processing(lines: &[String]) -> Vec<(String, usize)> {
    let mut modules = Vec::new();
    let mut stack = Vec::new();
    let values = StaticConditionalEvalContext::default();
    for (index, line) in lines.iter().enumerate() {
        let ProcessingOutcome::Done(ast) =
            Parser::process_opcore_line_request(line, index as u32 + 1)
        else {
            continue;
        };
        if let LineAst::Conditional(cond) = &ast {
            apply_conditional_ast(&mut stack, cond.kind, &cond.exprs, &values, false);
            continue;
        }
        if !current_branch_is_active(&stack) {
            continue;
        }
        let LineAst::Statement(statement) = ast else {
            continue;
        };
        let Some(mnemonic) = statement.mnemonic.as_deref() else {
            continue;
        };
        if !mnemonic.eq_ignore_ascii_case(".module") {
            continue;
        }
        if let Some(expr) = statement.operands.first() {
            if let Some(name) = expr_to_ident(expr) {
                modules.push((name, index));
            }
        }
    }
    modules
}

// Module configuration is needed before the dependency is assembled. Evaluate
// imports in source order using only values already defined by the caller.
fn collect_configured_uses(source: &ModuleSource) -> Result<Vec<ModuleUseRef>, AsmRunError> {
    let mut values = StaticConditionalEvalContext {
        values: source.params.clone(),
        mutable: HashSet::new(),
        module_id: Some(source.module_id.clone()),
        ..StaticConditionalEvalContext::default()
    };
    let mut stack = Vec::new();
    let mut scope_depth = 0;
    let mut uncertain_writes = UncertainWrites::default();
    let mut uses = Vec::new();
    for (idx, line) in source.lines.iter().enumerate() {
        let Some(ast) = parse_graph_line(line, idx as u32 + 1) else {
            if !values.struct_body.is_empty() {
                values.invalid_struct = true;
            }
            continue;
        };
        uncertain_writes.observe(&ast, &mut values);
        if let LineAst::Conditional(cond) = &ast {
            apply_conditional_ast(&mut stack, cond.kind, &cond.exprs, &values, false);
            if !values.struct_body.is_empty() && stack.iter().any(|frame| frame.unresolved) {
                values.invalid_struct = true;
            }
            continue;
        }
        if !current_branch_is_active(&stack) {
            continue;
        }
        if !uncertain_writes.in_runtime_repetition()
            && !stack
                .iter()
                .any(|frame| frame.uncertain || frame.unresolved)
        {
            values.record_struct(&ast, scope_depth);
        }
        update_nested_scope_depth(&ast, &mut scope_depth);
        if scope_depth == 0
            && !uncertain_writes.in_runtime_repetition()
            && !stack
                .iter()
                .any(|frame| frame.uncertain || frame.unresolved)
        {
            record_compile_time_value(&ast, &mut values);
        }
        if let LineAst::Use(use_ast) = ast {
            let mut import = ModuleUseRef {
                module_id: use_ast.module_id,
                span: Span {
                    line: use_ast.span.line + source.first_line - 1,
                    ..use_ast.span
                },
                params: HashMap::new(),
            };
            for param in use_ast.params {
                let key = param.name.to_ascii_uppercase();
                if import.params.contains_key(&key) {
                    return Err(module_import_error(
                        &format!("duplicate .use parameter: {}", param.name),
                        Some(&param.name),
                        &import,
                        &source.path,
                        &source.lines,
                    ));
                }
                if contains_string_literal(&param.value) {
                    return Err(module_import_error(
                        &format!(
                            ".use parameter {}: string values are not supported",
                            param.name
                        ),
                        Some(&param.name),
                        &import,
                        &source.path,
                        &source.lines,
                    ));
                }
                let value = values.evaluate(&param.value).map_err(|err| {
                    module_import_error(
                        &format!(".use parameter {}: {}", param.name, err),
                        Some(&param.name),
                        &import,
                        &source.path,
                        &source.lines,
                    )
                })?;
                import.params.insert(key, value);
            }
            uses.push(import);
        }
    }
    Ok(uses)
}

fn collect_use_directives_with_items_from_processing(
    source: &ModuleSource,
) -> Vec<UseDirectiveSpec> {
    let mut uses = Vec::new();
    let values = StaticConditionalEvalContext {
        values: source.params.clone(),
        mutable: HashSet::new(),
        module_id: Some(source.module_id.clone()),
        ..StaticConditionalEvalContext::default()
    };
    for ast in scan_active_module_items_with_values(&source.lines, values) {
        let LineAst::Use(use_ast) = ast else {
            continue;
        };
        let item_aliases = use_ast
            .items
            .iter()
            .map(|item| item.alias.clone())
            .collect();
        let section_maps = use_ast
            .section_maps
            .iter()
            .map(|section_map| (section_map.logical.clone(), section_map.concrete.clone()))
            .collect();
        uses.push(UseDirectiveSpec {
            module_id: use_ast.module_id,
            alias: use_ast.alias,
            items: use_ast.items.into_iter().map(|item| item.name).collect(),
            item_aliases,
            section_maps,
        });
    }
    uses
}

fn collect_source_files(
    root: &Path,
    source_provider: &dyn SourceProvider,
) -> io::Result<Vec<PathBuf>> {
    let mut files = Vec::new();
    let mut stack = vec![root.to_path_buf()];
    while let Some(dir) = stack.pop() {
        let entries = source_provider.read_dir(&dir)?;

        for path in entries {
            if source_provider.is_dir(&path)? {
                stack.push(path);
                continue;
            }
            let ext = path.extension().and_then(|s| s.to_str()).unwrap_or("");
            if crate::default_module_extensions()
                .any(|candidate| candidate.eq_ignore_ascii_case(ext))
            {
                files.push(path);
            }
        }
    }
    Ok(files)
}

fn build_module_index(
    roots: &[PathBuf],
    entry_path: &Path,
    entry_lines: &[String],
    source_provider: &dyn SourceProvider,
) -> Result<ModuleIndex, AsmRunError> {
    let mut index = ModuleIndex::default();
    for root in roots {
        let files = collect_source_files(root, source_provider).map_err(|err| {
            AsmRunError::new(
                AsmError::new(AsmErrorKind::Io, "Error reading module roots", None),
                vec![],
                vec![err.to_string()],
            )
        })?;

        for path in files {
            let lines = if path == entry_path {
                entry_lines.to_vec()
            } else {
                let contents = source_provider.read_string(&path).map_err(|err| {
                    AsmRunError::new(
                        AsmError::new(AsmErrorKind::Io, "Error reading module source", None),
                        vec![],
                        vec![err.to_string()],
                    )
                })?;
                contents.lines().map(str::to_owned).collect()
            };
            let explicit_modules = scan_module_ids_from_processing(&lines);
            if explicit_modules.is_empty() {
                let implicit_id = module_id_from_path(&path)?;
                let canonical = canonical_module_id(&implicit_id);
                index
                    .modules
                    .entry(canonical)
                    .or_default()
                    .push(ModuleFileInfo {
                        path,
                        source_root: root.clone(),
                        has_explicit_modules: false,
                    });
                continue;
            }
            for module_id in explicit_modules {
                let canonical = canonical_module_id(&module_id);
                index
                    .modules
                    .entry(canonical)
                    .or_default()
                    .push(ModuleFileInfo {
                        path: path.clone(),
                        source_root: root.clone(),
                        has_explicit_modules: true,
                    });
            }
        }
    }

    for infos in index.modules.values_mut() {
        infos.sort_by(|left, right| left.path.cmp(&right.path));
        infos.dedup_by(|left, right| left.path == right.path);
    }

    Ok(index)
}

fn load_module_recursive(
    import: &ModuleUseRef,
    ctx: &mut ModuleLoadContext<'_>,
    importing_path: &Path,
    importing_lines: &[String],
) -> Result<(), AsmRunError> {
    let _module_use_scope = phase_profile::scope(PhaseBucket::PrepareModuleUseImport);
    let module_id = import.module_id.as_str();
    let canonical = canonical_module_id(module_id);
    if let Some(pos) = ctx
        .stack
        .iter()
        .position(|name| canonical_module_id(name) == canonical)
    {
        let mut cycle: Vec<String> = ctx.stack[pos..].to_vec();
        cycle.push(module_id.to_string());
        let message = format!("cyclic module import: {}", cycle.join(" -> "));
        return Err(module_import_error(
            &message,
            Some(module_id),
            import,
            importing_path,
            importing_lines,
        ));
    }
    if let Some(existing) = ctx.configurations.get(&canonical) {
        if existing != &import.params {
            return Err(module_import_error(
                &format!("conflicting .use parameters for module: {module_id}"),
                Some(module_id),
                import,
                importing_path,
                importing_lines,
            ));
        }
    } else {
        ctx.configurations
            .insert(canonical.clone(), import.params.clone());
    }
    if ctx.loaded.contains(&canonical) {
        return Ok(());
    }
    // A module is loaded once. Subsequent visits check the stack and configuration above.
    let source = if let Some(mut source) = ctx.entry_modules.remove(&canonical) {
        source.params.clone_from(&import.params);
        source
    } else {
        let Some(infos) = ctx.index.modules.get(&canonical) else {
            let mut message = format!("unknown module: {module_id}");
            if !ctx.stack.is_empty() {
                let chain = ctx.stack.join(" -> ");
                message.push_str(&format!(" (import stack: {chain})"));
            }
            let error = module_import_error(
                &message,
                Some(module_id),
                import,
                importing_path,
                importing_lines,
            );
            if let Some(deferred) = ctx.deferred_missing.as_deref_mut() {
                deferred.get_or_insert(error);
                return Ok(());
            }
            return Err(error);
        };
        if infos.len() > 1 {
            let mut message = format!("Ambiguous module: {module_id}");
            if !ctx.stack.is_empty() {
                let chain = ctx.stack.join(" -> ");
                message.push_str(&format!(" (import stack: {chain})"));
            }
            let candidates = infos
                .iter()
                .map(|info| {
                    format!(
                        "{} [root: {}]",
                        info.path.to_string_lossy(),
                        info.source_root.to_string_lossy()
                    )
                })
                .collect::<Vec<_>>()
                .join(", ");
            message.push_str(&format!("; candidates: {candidates}"));
            return Err(AsmRunError::new(
                AsmError::new(AsmErrorKind::Directive, &message, None),
                vec![],
                vec![],
            ));
        }
        let info = &infos[0];

        let (source_lines, dependency_files, source_origins) =
            crate::expand_source_file_with_context(
                &info.path,
                ctx.defines,
                ctx.include_roots,
                ctx.pp_macro_depth,
                ctx.syntax,
                ctx.source_provider,
            )?;
        for path in dependency_files {
            ctx.dependency_files.insert(path);
        }
        let module_lines = if info.has_explicit_modules {
            let matching_declarations = scan_module_ids_from_processing(&source_lines)
                .into_iter()
                .filter(|name| name.eq_ignore_ascii_case(module_id))
                .count();
            if matching_declarations > 1 {
                return Err(module_import_error(
                    &format!("Ambiguous module declaration: {module_id}"),
                    Some(module_id),
                    import,
                    importing_path,
                    importing_lines,
                ));
            }
            extract_module_block(&source_lines, module_id).ok_or_else(|| {
                AsmRunError::new(
                    AsmError::new(
                        AsmErrorKind::Directive,
                        "Module not found in source",
                        Some(module_id),
                    ),
                    vec![],
                    vec![],
                )
            })?
        } else {
            source_lines.clone()
        };

        let first_line = source_lines
            .windows(module_lines.len().max(1))
            .position(|window| window == module_lines.as_slice())
            .map_or(1, |offset| offset as u32 + 1);
        ModuleSource {
            module_id: module_id.to_owned(),
            path: info.path.clone(),
            origins: source_origins
                [(first_line - 1) as usize..(first_line - 1) as usize + module_lines.len()]
                .to_vec(),
            lines: module_lines,
            first_line,
            params: import.params.clone(),
        }
    };
    ctx.stack.push(module_id.to_string());
    for dep in collect_configured_uses(&source)? {
        load_module_recursive(&dep, ctx, &source.path, &source.lines)?;
    }
    for dep in ctx
        .acquired
        .uses
        .iter()
        .filter(|dep| dep.owner.eq_ignore_ascii_case(module_id))
    {
        let import = ModuleUseRef {
            module_id: dep.spec.module_id.clone(),
            span: dep.span,
            params: dep.params.clone(),
        };
        let path = dep
            .origin
            .file
            .as_deref()
            .map(Path::new)
            .unwrap_or(&source.path);
        load_module_recursive(&import, ctx, path, &source.lines)?;
    }
    if let Some(siblings) = ctx.siblings.get(&canonical) {
        for sibling in siblings {
            if !ctx
                .configurations
                .contains_key(&canonical_module_id(&sibling.module_id))
            {
                load_module_recursive(sibling, ctx, &source.path, &source.lines)?;
            }
        }
    }

    ctx.loaded.insert(canonical);
    ctx.order.push((module_id.to_string(), source));
    ctx.stack.pop();
    Ok(())
}

fn module_import_error(
    message: &str,
    param: Option<&str>,
    import: &ModuleUseRef,
    importing_path: &Path,
    importing_lines: &[String],
) -> AsmRunError {
    let error = AsmError::new(AsmErrorKind::Directive, message, param);
    let diagnostic = Diagnostic::new(import.span.line, Severity::Error, error.clone())
        .with_column(Some(import.span.col_start))
        .with_col_end(Some(import.span.col_end))
        .with_file(Some(stable_path_string(importing_path)));
    AsmRunError::new(error, vec![diagnostic], importing_lines.to_vec())
}

#[derive(Debug)]
pub struct ModuleGraphResult {
    pub lines: Vec<String>,
    pub source_map: SourceMap,
    pub dependency_files: Vec<PathBuf>,
    pub module_macro_names: HashMap<String, HashMap<String, SymbolVisibility>>,
    pub module_template_seeds: HashMap<String, opcore::macro_processor::MacroProcessor>,
    pub module_parameters: types::asm_value::ModuleParameters,
    pub(crate) deferred_missing: Option<AsmRunError>,
}

pub fn module_search_root_for_path(root_path: &Path) -> PathBuf {
    module_search_root(root_path)
}

pub fn load_module_graph(
    root_path: &Path,
    root_lines: Vec<String>,
    defines: &[String],
    include_roots: &[PathBuf],
    module_roots: &[PathBuf],
    pp_macro_depth: usize,
) -> Result<ModuleGraphResult, AsmRunError> {
    let source_provider = FsSourceProvider;
    load_module_graph_with_provider(
        root_path,
        root_lines,
        defines,
        include_roots,
        module_roots,
        pp_macro_depth,
        &source_provider,
    )
}

pub fn load_module_graph_with_provider(
    root_path: &Path,
    root_lines: Vec<String>,
    defines: &[String],
    include_roots: &[PathBuf],
    module_roots: &[PathBuf],
    pp_macro_depth: usize,
    source_provider: &dyn SourceProvider,
) -> Result<ModuleGraphResult, AsmRunError> {
    load_module_graph_contextual(
        root_path,
        PreparedRootSource {
            lines: root_lines,
            origins: Vec::new(),
        },
        ModuleSourceOptions {
            defines,
            include_roots,
            module_roots,
            pp_macro_depth,
            syntax: Default::default(),
            source_provider,
        },
        &asm::engine::AcquiredModuleGraph::default(),
        false,
    )
}

pub(crate) struct ModuleSourceOptions<'a> {
    pub defines: &'a [String],
    pub include_roots: &'a [PathBuf],
    pub module_roots: &'a [PathBuf],
    pub pp_macro_depth: usize,
    pub syntax: types::source_map::SourceSyntax,
    pub source_provider: &'a dyn SourceProvider,
}

pub(crate) fn load_module_graph_contextual(
    root_path: &Path,
    root_source: PreparedRootSource,
    options: ModuleSourceOptions<'_>,
    acquired: &asm::engine::AcquiredModuleGraph,
    defer_missing: bool,
) -> Result<ModuleGraphResult, AsmRunError> {
    let ModuleSourceOptions {
        defines,
        include_roots,
        module_roots,
        pp_macro_depth,
        syntax,
        source_provider,
    } = options;
    let PreparedRootSource {
        lines: root_lines,
        origins: root_origins,
    } = root_source;
    let fallback = |index: usize| {
        let mut origin = SourceOrigin::new(Some(stable_path_string(root_path)), index as u32 + 1);
        origin.binary_context = Some(types::binary_resource::BinaryResourceContext {
            base_dir: module_search_root(root_path),
            allowed_roots: std::iter::once(module_search_root(root_path))
                .chain(include_roots.iter().cloned())
                .collect(),
        });
        origin
    };
    let root_origins: Vec<_> = (0..root_lines.len())
        .map(|index| {
            root_origins
                .get(index)
                .cloned()
                .unwrap_or_else(|| fallback(index))
        })
        .collect();
    let root_dir = module_search_root(root_path);
    let mut search_roots = Vec::with_capacity(module_roots.len() + 1);
    search_roots.push(root_dir);
    for root in module_roots {
        if !search_roots.iter().any(|existing| existing == root) {
            search_roots.push(root.clone());
        }
    }
    let index = build_module_index(&search_roots, root_path, &root_lines, source_provider)?;

    // Entry modules are graph nodes, not already-loaded dependencies. Keep the
    // caller's prepared lines: rereading the file loses preprocessing results.
    let explicit_modules = scan_module_starts_from_processing(&root_lines);
    let mut entry_modules = HashMap::new();
    let mut entry_order = Vec::new();
    let mut prefix = Vec::new();
    let mut suffix = Vec::new();
    let mut suffix_line = 1;
    if explicit_modules.is_empty() {
        let id = module_id_from_path(root_path)?;
        entry_order.push(id.clone());
        entry_modules.insert(
            canonical_module_id(&id),
            ModuleSource {
                module_id: id.clone(),
                path: root_path.to_path_buf(),
                lines: root_lines.clone(),
                origins: root_origins.clone(),
                first_line: 1,
                params: HashMap::new(),
            },
        );
    } else {
        let mut cursor = 0;
        for (id, start) in explicit_modules {
            let lines = extract_module_block(&root_lines[start..], &id).ok_or_else(|| {
                AsmRunError::new(
                    AsmError::new(AsmErrorKind::Directive, "Entry module not found", Some(&id)),
                    vec![],
                    root_lines.clone(),
                )
            })?;
            let end = start + lines.len();
            if cursor == 0 {
                prefix.extend_from_slice(&root_lines[..start]);
            }
            let block_start = if cursor == 0 { start } else { cursor };
            let canonical = canonical_module_id(&id);
            if entry_modules.contains_key(&canonical) {
                return Err(AsmRunError::new(
                    AsmError::new(AsmErrorKind::Directive, "Duplicate entry module", Some(&id)),
                    vec![],
                    root_lines,
                ));
            }
            entry_order.push(id.clone());
            entry_modules.insert(
                canonical,
                ModuleSource {
                    module_id: id,
                    path: root_path.to_path_buf(),
                    origins: root_origins[block_start..end].to_vec(),
                    lines: root_lines[block_start..end].to_vec(),
                    first_line: block_start as u32 + 1,
                    params: HashMap::new(),
                },
            );
            cursor = end;
        }
        suffix.extend_from_slice(&root_lines[cursor..]);
        suffix_line = cursor as u32 + 1;
    }

    let mut siblings: HashMap<String, Vec<ModuleUseRef>> = HashMap::new();
    for declaration in &acquired.sources {
        let origin = &declaration.origins[0];
        let file = origin.file.as_deref().map(Path::new).unwrap_or(root_path);
        let span = Span {
            line: origin.line,
            col_start: 1,
            col_end: 1,
        };
        let mut import = ModuleUseRef {
            module_id: String::new(),
            span,
            params: HashMap::new(),
        };
        let Some((id, 0)) = scan_module_starts_from_processing(&declaration.lines)
            .into_iter()
            .next()
        else {
            return Err(module_import_error(
                "Invalid acquired .module declaration",
                None,
                &import,
                file,
                &declaration.lines,
            ));
        };
        import.module_id = id.clone();
        let canonical = canonical_module_id(&id);
        if entry_modules.contains_key(&canonical)
            || index.modules.get(&canonical).is_some_and(|infos| {
                infos.iter().any(|info| {
                    info.path != file
                        && !source_provider
                            .canonicalize(&info.path)
                            .is_ok_and(|path| path == file)
                })
            })
        {
            return Err(module_import_error(
                "Duplicate module id",
                Some(&id),
                &import,
                file,
                &declaration.lines,
            ));
        }
        entry_order.push(id.clone());
        entry_modules.insert(
            canonical,
            ModuleSource {
                module_id: id,
                path: file.to_path_buf(),
                lines: declaration.lines.clone(),
                origins: declaration.origins.clone(),
                first_line: origin.line,
                params: HashMap::new(),
            },
        );
        if let Some(owner) = declaration.owner.as_deref() {
            siblings
                .entry(canonical_module_id(owner))
                .or_default()
                .push(import);
        }
    }

    let mut loaded = HashSet::new();
    let mut configurations = HashMap::new();
    let mut order = Vec::new();
    let mut stack = Vec::new();
    let mut dependency_files = HashSet::new();
    let mut deferred_missing = None;
    let mut ctx = ModuleLoadContext {
        index: &index,
        loaded: &mut loaded,
        configurations: &mut configurations,
        entry_modules,
        order: &mut order,
        stack: &mut stack,
        defines,
        include_roots,
        dependency_files: &mut dependency_files,
        pp_macro_depth,
        syntax,
        source_provider,
        acquired,
        siblings: &siblings,
        deferred_missing: defer_missing.then_some(&mut deferred_missing),
    };
    // Prioritize source roots before potential module-scope import targets,
    // including branches whose conditions need configuration parameters. These
    // scheduling hints do not activate imports; configured evaluation still
    // selects dependencies and rejects only actual import cycles.
    let entry_targets: HashSet<String> = ctx
        .entry_modules
        .values()
        .flat_map(|source| {
            scan_module_items(&source.lines, StaticConditionalEvalContext::default(), true)
        })
        .filter_map(|ast| match ast {
            LineAst::Use(use_ast) => Some(canonical_module_id(&use_ast.module_id)),
            _ => None,
        })
        .chain(
            acquired
                .uses
                .iter()
                .map(|dep| canonical_module_id(&dep.spec.module_id)),
        )
        .chain(
            siblings
                .values()
                .flatten()
                .map(|dep| canonical_module_id(&dep.module_id)),
        )
        .collect();
    entry_order.sort_by_key(|id| entry_targets.contains(&canonical_module_id(id)));
    for id in entry_order {
        if ctx.loaded.contains(&canonical_module_id(&id)) {
            continue;
        }
        let import = ModuleUseRef {
            module_id: id,
            span: Span {
                line: 1,
                col_start: 1,
                col_end: 1,
            },
            params: HashMap::new(),
        };
        load_module_recursive(&import, &mut ctx, root_path, &root_lines)?;
    }

    let mut module_exports: HashMap<String, AsmMacroExports> = HashMap::new();
    let mut module_template_seeds = HashMap::new();

    for (module_id, source) in &mut order {
        let module_lines = &source.lines;
        let canonical = canonical_module_id(module_id);
        let mut use_directives: Vec<UseDirectiveSpec> =
            collect_use_directives_with_items_from_processing(source);
        use_directives.extend(
            acquired
                .uses
                .iter()
                .filter(|import| import.owner.eq_ignore_ascii_case(module_id))
                .map(|import| import.spec.clone()),
        );

        let mut mp = AsmMacroProcessor::new(pp_macro_depth);
        for import in &use_directives {
            let dep_canonical = canonical_module_id(&import.module_id);
            if let Some(dep_exports) = module_exports.get(&dep_canonical) {
                if is_wildcard_selective(&import.items) {
                    mp.inject_all(dep_exports);
                } else if !import.items.is_empty() {
                    let imported_names = import
                        .items
                        .iter()
                        .zip(&import.item_aliases)
                        .map(|(name, alias)| {
                            let local = alias.as_deref().unwrap_or(name);
                            match import.alias.as_deref() {
                                Some(qualifier) => format!("{qualifier}.{local}"),
                                None => local.to_string(),
                            }
                        })
                        .collect::<Vec<_>>();
                    mp.inject_from(dep_exports, &import.items, &imported_names);
                } else {
                    mp.inject_qualified(dep_exports, &import.module_id);
                    if let Some(alias) = import.alias.as_deref() {
                        mp.inject_qualified(dep_exports, alias);
                    }
                }
            }
        }

        let (expanded, expanded_origins) =
            expand_with_processor(&mut mp, module_lines, &source.origins)?;
        if expanded
            .iter()
            .any(|line| AsmMacroProcessor::needs_active_source(line))
            || expanded_origins.iter().any(|origin| {
                origin.structured_scope().is_some() || origin.syntax != Default::default()
            })
        {
            module_template_seeds.insert(canonical.clone(), mp.source_execution_seed());
        }
        let mut exports = mp.take_native_exports();
        if let Some((library, syntax)) = families::SOURCE_MODULES
            .iter()
            .find(|(library, _)| library.module == canonical)
        {
            // Bind once to the actual input block. Import aliases retain this
            // evidence, so guards cannot be removed by shadowing a library.
            let expected: Vec<_> = library.source.lines().map(str::to_owned).collect();
            let reviewed =
                extract_module_block(&expected, library.module).as_ref() == Some(module_lines);
            exports.require_statement_syntax(*syntax, reviewed);
        }
        exports.bind_private_templates(&canonical);
        module_exports.insert(canonical, exports);
        source.lines = expanded;
        source.origins = expanded_origins;
    }

    // An implicit module adds at most two generated rows around its source.
    let capacity = prefix.len()
        + suffix.len()
        + order
            .iter()
            .map(|(_, source)| source.lines.len() + 2)
            .sum::<usize>();
    let mut combined = Vec::with_capacity(capacity);
    let mut origins = Vec::with_capacity(capacity);
    for (idx, line) in prefix.into_iter().enumerate() {
        combined.push(line);
        origins.push(
            root_origins
                .get(idx)
                .cloned()
                .unwrap_or_else(|| fallback(idx)),
        );
    }
    for (module_id, source) in order {
        let file_name = stable_path_string(&source.path);
        // Give file-derived modules ordinary scope in the combined stream;
        // actual source lines keep their original physical origins.
        let implicit = scan_module_ids_from_processing(&source.lines).is_empty();
        if implicit {
            combined.push(format!(".module {module_id}"));
            origins.push(SourceOrigin::generated(
                Some(file_name.clone()),
                source.first_line,
            ));
        }
        let line_count = source.lines.len() as u32;
        let mut source_origins = source.origins.into_iter();
        for (idx, line) in source.lines.into_iter().enumerate() {
            combined.push(line);
            origins.push(source_origins.next().unwrap_or_else(|| {
                SourceOrigin::new(Some(file_name.clone()), source.first_line + idx as u32)
            }));
        }
        if implicit {
            combined.push(".endmodule".to_owned());
            origins.push(SourceOrigin::generated(
                Some(file_name),
                source.first_line + line_count.saturating_sub(1),
            ));
        }
    }
    for (idx, line) in suffix.into_iter().enumerate() {
        combined.push(line);
        origins.push(
            root_origins
                .get(suffix_line as usize - 1 + idx)
                .cloned()
                .unwrap_or_else(|| fallback(suffix_line as usize - 1 + idx)),
        );
    }

    let module_macro_names: HashMap<String, HashMap<String, SymbolVisibility>> = module_exports
        .into_iter()
        .map(|(id, exports)| {
            let visibility_index = exports
                .visibility_index()
                .into_iter()
                .map(|(name, visibility)| {
                    let visibility = match visibility {
                        CompileTimeVisibility::Public => SymbolVisibility::Public,
                        CompileTimeVisibility::Private => SymbolVisibility::Private,
                    };
                    (name, visibility)
                })
                .collect();
            (id, visibility_index)
        })
        .collect();

    let mut source_map = SourceMap::new(origins);
    source_map.root_file = Some(stable_path_string(root_path));
    let mut source_files = HashMap::new();
    for file in source_map
        .origins()
        .iter()
        .filter_map(|origin| origin.file.as_ref())
        .chain(source_map.root_file.iter())
    {
        if !source_files.contains_key(file) {
            if let Ok(source) = source_provider.read_string(Path::new(file)) {
                source_files.insert(file.clone(), source.lines().map(str::to_owned).collect());
            }
        }
    }
    source_map.source_files = std::sync::Arc::new(source_files);
    source_map.binary_reader = source_provider.owned_binary_reader();
    source_map.preprocess_defines = defines.to_vec();
    source_map.default_syntax = syntax;
    source_map.source_max_depth = pp_macro_depth;
    Ok(ModuleGraphResult {
        lines: combined,
        source_map,
        dependency_files: {
            let mut files: Vec<PathBuf> = dependency_files.into_iter().collect();
            files.sort();
            files
        },
        module_macro_names,
        module_template_seeds,
        module_parameters: configurations,
        deferred_missing,
    })
}
