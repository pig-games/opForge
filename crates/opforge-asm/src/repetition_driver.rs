// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

use crate::active_sources::SourceAcquisitionError;
use crate::error::{AsmError, AsmErrorKind, Diagnostic};
use crate::line::{repetition, AsmLine, CachedRuntimeParseResult, RuntimeParseCache};
use crate::prepared_line::{PreparedLine, PreparedLoopKind, PreparedSource};
use opcore::expression::{expr_span, AstEvalError, AstEvalErrorKind};
use opcore::scope::ScopeKind;
use types::asm_value::AsmValue;

#[derive(Clone, Copy)]
pub(crate) enum UnscopedRepeatKind {
    For,
    While,
}

fn ast_eval_error_kind_to_asm(kind: AstEvalErrorKind) -> AsmErrorKind {
    match kind {
        AstEvalErrorKind::Expression => AsmErrorKind::Expression,
        AstEvalErrorKind::Directive => AsmErrorKind::Directive,
        AstEvalErrorKind::Symbol => AsmErrorKind::Symbol,
        AstEvalErrorKind::Instruction => AsmErrorKind::Instruction,
    }
}

pub(crate) trait RepetitionPass {
    type Error;

    fn before_label_restriction_error(&mut self, _asm_line: &mut AsmLine<'_>, _line_num: u32) {}

    fn before_unmatched_end_error(&mut self, _asm_line: &mut AsmLine<'_>, _line_num: u32) {}

    fn emit_error(
        &mut self,
        diagnostic: Diagnostic,
        all_lines: &[String],
    ) -> Result<(), Self::Error>;

    fn observe_loop_iterations(
        &mut self,
        line_num: u32,
        iterations: u32,
        all_lines: &[String],
    ) -> Result<(), Self::Error>;

    fn execute_regular_line(
        &mut self,
        request: RegularLineExecution<'_, '_>,
    ) -> Result<(), Self::Error>;
}

pub(crate) struct RegularLineExecution<'a, 'line> {
    pub(crate) asm_line: &'a mut AsmLine<'line>,
    pub(crate) src: &'a str,
    pub(crate) line_num: u32,
    pub(crate) addr: &'a mut u32,
    pub(crate) parsed_line: Option<CachedRuntimeParseResult>,
    pub(crate) prepared_line: Option<&'a PreparedLine>,
    pub(crate) all_lines: &'a [String],
}

#[allow(clippy::too_many_arguments)]
pub(crate) fn execute_lines<C: RepetitionPass>(
    ctx: &mut C,
    lines: &[String],
    start_idx: usize,
    end_idx_exclusive: usize,
    asm_line: &mut AsmLine<'_>,
    addr: &mut u32,
    unscoped_repeat_kind: Option<UnscopedRepeatKind>,
    prepared_source: Option<&PreparedSource>,
    max_loop_iterations: u32,
) -> Result<(), C::Error> {
    execute_lines_with_base(
        ctx,
        lines,
        start_idx,
        end_idx_exclusive,
        asm_line,
        addr,
        unscoped_repeat_kind,
        prepared_source,
        max_loop_iterations,
        1,
        None,
    )
}

fn acquired_module_end(lines: &[String], start: usize, end: usize) -> Option<usize> {
    let mut definition = false;
    for (index, line) in lines.iter().enumerate().take(end).skip(start) {
        match opcore::preprocess::parse_asm_directive_name(line).as_deref() {
            Some("MACRO" | "SEGMENT" | "STATEMENT") => definition = true,
            Some("ENDMACRO" | "ENDM" | "ENDSEGMENT" | "ENDS" | "ENDSTATEMENT") => {
                definition = false
            }
            Some("MODULE") if !definition => return None,
            Some("ENDMODULE") if !definition => return Some(index),
            _ => {}
        }
    }
    None
}

#[allow(clippy::too_many_arguments)]
fn execute_lines_with_base<C: RepetitionPass>(
    ctx: &mut C,
    lines: &[String],
    start_idx: usize,
    end_idx_exclusive: usize,
    asm_line: &mut AsmLine<'_>,
    addr: &mut u32,
    unscoped_repeat_kind: Option<UnscopedRepeatKind>,
    prepared_source: Option<&PreparedSource>,
    max_loop_iterations: u32,
    first_line: u32,
    original_rows: Option<&[String]>,
) -> Result<(), C::Error> {
    let source_mode = asm_line.active_sources.configured();
    let mut idx = start_idx;
    while idx < end_idx_exclusive {
        let line_num = u32::try_from(idx)
            .unwrap_or(u32::MAX.saturating_sub(1))
            .saturating_add(first_line);
        let source = &lines[idx];
        if source_mode && original_rows.is_none() {
            match asm_line.translate_source_group(line_num, &lines[idx..end_idx_exclusive]) {
                Ok(Some(rows)) => {
                    // Reuse physical origins, bypass prepared parses of the old
                    // spelling, and never translate this same group twice.
                    execute_lines_with_base(
                        ctx,
                        &rows,
                        0,
                        rows.len(),
                        asm_line,
                        addr,
                        unscoped_repeat_kind,
                        None,
                        max_loop_iterations,
                        line_num,
                        Some(&lines[idx..idx + rows.len()]),
                    )?;
                    idx += rows.len();
                    continue;
                }
                Ok(None) => {}
                Err(message) => {
                    emit_source_error(ctx, asm_line, line_num, source, message, lines)?;
                    idx += 1;
                    continue;
                }
            }
        }
        if source_mode {
            match asm_line.resolve_structured_inspection(line_num, source) {
                Ok(Some(inspected)) => {
                    execute_lines_with_base(
                        ctx,
                        &inspected.lines,
                        0,
                        inspected.lines.len(),
                        asm_line,
                        addr,
                        unscoped_repeat_kind,
                        None,
                        max_loop_iterations,
                        inspected.first_line,
                        None,
                    )?;
                    idx += 1;
                    continue;
                }
                Ok(None) => {}
                Err(message) => {
                    emit_source_error(ctx, asm_line, line_num, source, &message, lines)?;
                    idx += 1;
                    continue;
                }
            }
        }
        let structured_condition = if source_mode
            && opcore::macro_processor::MacroProcessor::is_structured_condition(source)
        {
            asm_line.begin_source_execution();
            asm_line.resolve_structured_condition(line_num)
        } else {
            None
        };
        let guard = if structured_condition.is_none() {
            lower_guard_condition(source)
        } else {
            None
        };
        let mut lowered;
        let mut rewritten = structured_condition.or(guard.as_deref());
        let src = rewritten.unwrap_or(source);
        if source_mode && src.is_empty() && !asm_line.cond_stack.skipping() {
            match asm_line.apply_structured_scope(line_num) {
                Ok(true) => {
                    idx += 1;
                    continue;
                }
                Ok(false) => {}
                Err(message) => {
                    emit_source_error(ctx, asm_line, line_num, src, &message, lines)?;
                    idx += 1;
                    continue;
                }
            }
        }
        if source_mode && rewritten.is_none() {
            let directive = opcore::preprocess::parse_asm_directive_name(src);
            if directive
                .as_deref()
                .is_some_and(|name| matches!(name, "MODULE" | "ENDMODULE"))
                && asm_line
                    .source_resources()
                    .is_some_and(|resources| resources.borrow().is_acquired_line(line_num))
            {
                if asm_line.cond_stack.skipping() {
                    idx += 1;
                    continue;
                }
                let resources = asm_line
                    .source_resources()
                    .expect("acquired source resources");
                if asm_line.active_sources.activity_failed
                    || !asm_line.cond_stack.source_activity_resolved()
                {
                    emit_source_error(ctx, asm_line, line_num, src, "Module declaration activity depends on unresolved symbols; forward-dependent source acquisition is not supported", lines)?;
                    idx += 1;
                    continue;
                }
                let end = directive
                    .as_deref()
                    .filter(|name| *name == "MODULE")
                    .and_then(|_| acquired_module_end(lines, idx + 1, end_idx_exclusive));
                let Some(end) = end else {
                    emit_source_error(
                        ctx,
                        asm_line,
                        line_num,
                        src,
                        "Acquired .module requires a complete sibling module block in this source",
                        lines,
                    )?;
                    idx += 1;
                    continue;
                };
                let block = &lines[idx..=end];
                let error = match asm_line.observe_acquired_graph_site(line_num, block) {
                    Ok(true) => None,
                    Ok(false) => Some("INCLUDE introducing .module/.use requires module discovery support; active includes currently execute within the current module"),
                    Err(message) => Some(message),
                };
                if let Some(message) = error {
                    emit_source_error(ctx, asm_line, line_num, src, message, lines)?;
                    idx = end + 1;
                    continue;
                }
                if let Some(probe) = &mut asm_line.active_sources.graph_probe {
                    let resources = resources.borrow();
                    let origins = (0..=(end - idx) as u32)
                        .map(|offset| {
                            resources
                                .origin(line_num + offset)
                                .expect("acquired source origin")
                        })
                        .collect();
                    probe.sources.push(crate::engine::AcquiredModuleSource {
                        owner: asm_line.symbol_scope.module_active.clone(),
                        lines: block.to_vec(),
                        origins,
                    });
                }
                idx = end + 1;
                continue;
            }
            if directive
                .as_deref()
                .is_some_and(|name| matches!(name, "MACRO" | "SEGMENT" | "STATEMENT"))
            {
                let end = (idx + 1..end_idx_exclusive).find(|position| {
                    opcore::preprocess::parse_asm_directive_name(&lines[*position])
                        .as_deref()
                        .is_some_and(|name| {
                            matches!(
                                name,
                                "ENDMACRO" | "ENDM" | "ENDSEGMENT" | "ENDS" | "ENDSTATEMENT"
                            )
                        })
                });
                let end = end.unwrap_or(end_idx_exclusive.saturating_sub(1));
                if !asm_line.cond_stack.skipping()
                    && asm_line
                        .active_sources
                        .captured_definitions
                        .insert(line_num)
                {
                    if let Err(message) =
                        asm_line.capture_active_definition(&lines[idx..=end], line_num)
                    {
                        emit_source_error(ctx, asm_line, line_num, src, &message, lines)?;
                    }
                }
                idx = end + 1;
                continue;
            }
            let include_target = opcore::preprocess::parse_include_target_from_source_line(src);
            let mut implicit_statement = None;
            let adapter = if directive.is_none() && !asm_line.cond_stack.skipping() {
                asm_line.source_adapter(line_num)
            } else {
                None
            };
            let mut missing_statement = None;
            if let Some(adapter) = adapter {
                match (adapter.scan)(src) {
                    Ok(Some(edit)) => {
                        if let registry::registry::SourceHandling::BundledStatement {
                            library,
                            ..
                        } = edit.handling
                        {
                            implicit_statement = Some((library, &src[edit.token.clone()]));
                        }
                        if matches!(edit.handling, registry::registry::SourceHandling::Lower) {
                            lowered = src.to_owned();
                            lowered.replace_range(edit.token, edit.replacement);
                            rewritten = Some(&lowered);
                        }
                    }
                    Ok(None) => {}
                    Err(registry::registry::SourceIssue::RequiresStatement(reason)) => {
                        missing_statement = Some(reason);
                    }
                    Err(registry::registry::SourceIssue::Invalid(message)) => {
                        emit_source_error(ctx, asm_line, line_num, src, message, lines)?;
                        idx += 1;
                        continue;
                    }
                }
            }
            let include_target = include_target.as_deref();
            if include_target.is_some()
                || opcore::macro_processor::MacroProcessor::is_structured_splice(src)
            {
                asm_line.begin_source_execution();
            }
            if include_target.is_some()
                && (asm_line.active_sources.activity_failed
                    || !asm_line.cond_stack.source_activity_resolved())
            {
                emit_source_error(ctx, asm_line, line_num, src,
                "INCLUDE activity depends on unresolved symbols; forward-dependent source acquisition is not supported", lines)?;
                idx += 1;
                continue;
            }
            if asm_line.cond_stack.skipping() && include_target.is_some() {
                idx += 1;
                continue;
            }

            let call_len = match asm_line.active_invocation_len(&lines[idx..end_idx_exclusive]) {
                Ok(len) => len,
                Err(message) if !asm_line.cond_stack.skipping() => {
                    emit_source_error(ctx, asm_line, line_num, src, &message, lines)?;
                    idx += 1;
                    continue;
                }
                Err(_) => 1,
            };
            if call_len > 1 && asm_line.cond_stack.skipping() {
                idx += call_len;
                continue;
            }
            if !asm_line.cond_stack.skipping() {
                if matches!(directive.as_deref(), Some("INCLUDE" | "INCBIN"))
                    && opcore::preprocess::caller_path_wrapper(src).is_some()
                {
                    emit_source_error(
                        ctx,
                        asm_line,
                        line_num,
                        src,
                        opcore::preprocess::CALLER_PATH_ERROR,
                        lines,
                    )?;
                    idx += 1;
                    continue;
                }
                let expanded = if let Some(filename) = include_target {
                    asm_line
                        .acquire_include(
                            line_num,
                            filename,
                            original_rows.is_some_and(|rows| {
                                opcore::preprocess::parse_include_target_from_source_line(
                                    &rows[idx],
                                )
                                .is_none()
                            }),
                        )
                        .map(|(path, source)| (Some(path), Some(source)))
                } else {
                    asm_line
                        .expand_active_invocation(
                            line_num,
                            &lines[idx..idx + call_len],
                            adapter.map(|a| a.validator),
                            implicit_statement,
                        )
                        .map(|source| (None, source))
                        .map_err(SourceAcquisitionError::from)
                };
                match expanded {
                    Ok((path, Some(source))) => {
                        let mut root_frame = false;
                        if path.is_some() && asm_line.active_sources.include_stack.is_empty() {
                            if let Some(resources) = asm_line.source_resources() {
                                let borrowed = resources.borrow();
                                if let (Some(origin), Ok(reader)) =
                                    (borrowed.origin(line_num), borrowed.include_reader())
                                {
                                    if let Some(root) = origin.file.and_then(|file| {
                                        reader.canonicalize(std::path::Path::new(&file)).ok()
                                    }) {
                                        asm_line.active_sources.include_stack.push(root);
                                        root_frame = true;
                                    }
                                }
                            }
                        }
                        if let Some(path) = path.as_ref() {
                            asm_line.active_sources.include_stack.push(path.clone());
                        }
                        asm_line.active_sources.expansion_depth += 1;
                        let result = execute_lines_with_base(
                            ctx,
                            &source.lines,
                            0,
                            source.lines.len(),
                            asm_line,
                            addr,
                            unscoped_repeat_kind,
                            None,
                            max_loop_iterations,
                            source.first_line,
                            None,
                        );
                        asm_line.active_sources.expansion_depth -= 1;
                        if path.is_some() {
                            asm_line.active_sources.include_stack.pop();
                        }
                        if root_frame {
                            asm_line.active_sources.include_stack.pop();
                        }
                        result?;
                        idx += call_len;
                        continue;
                    }
                    Err(SourceAcquisitionError::Message(message)) => {
                        emit_source_error(ctx, asm_line, line_num, src, &message, lines)?;
                        idx += call_len;
                        continue;
                    }
                    Err(SourceAcquisitionError::Diagnostic(diagnostic)) => {
                        ctx.emit_error(*diagnostic, lines)?;
                        idx += call_len;
                        continue;
                    }
                    Ok((_, None)) => {
                        if let Some(message) = missing_statement {
                            emit_source_error(ctx, asm_line, line_num, src, message, lines)?;
                            idx += call_len;
                            continue;
                        }
                    }
                }
            }
        }

        // A prepared parse describes the physical spelling, never a lowered line.
        let src = rewritten.unwrap_or(source);
        let prepared_line = if rewritten.is_none() {
            prepared_source.and_then(|source| source.get(idx))
        } else {
            None
        };
        let parsed_line = parse_or_prepare_line(asm_line, src, line_num, prepared_line);
        if let Some(parsed) = parsed_line.as_ref() {
            let statement_parts = repetition::statement_parts(&parsed.ast);

            if let Some((_, mnemonic, _)) = statement_parts.as_ref() {
                if asm_line.cond_stack.skipping() {
                    if repetition::is_for_like_directive_name(mnemonic) {
                        let Some(end_idx) = find_matching_prepared_loop(
                            lines,
                            asm_line,
                            prepared_source,
                            PreparedLoopKind::For,
                            idx,
                            idx.saturating_add(1),
                            end_idx_exclusive,
                        ) else {
                            let message =
                                format!("unterminated {mnemonic} (opened at line {line_num})");
                            ctx.emit_error(
                                Diagnostic::new(
                                    line_num,
                                    crate::error::Severity::Error,
                                    AsmError::new(AsmErrorKind::Directive, &message, None),
                                ),
                                lines,
                            )?;
                            return Ok(());
                        };
                        idx = end_idx.saturating_add(1);
                        continue;
                    }
                    if repetition::is_while_like_directive_name(mnemonic) {
                        let Some(end_idx) = find_matching_prepared_loop(
                            lines,
                            asm_line,
                            prepared_source,
                            PreparedLoopKind::While,
                            idx,
                            idx.saturating_add(1),
                            end_idx_exclusive,
                        ) else {
                            let message =
                                format!("unterminated {mnemonic} (opened at line {line_num})");
                            ctx.emit_error(
                                Diagnostic::new(
                                    line_num,
                                    crate::error::Severity::Error,
                                    AsmError::new(AsmErrorKind::Directive, &message, None),
                                ),
                                lines,
                            )?;
                            return Ok(());
                        };
                        idx = end_idx.saturating_add(1);
                        continue;
                    }
                    if repetition::is_endfor_directive_name(mnemonic)
                        || repetition::is_endwhile_directive_name(mnemonic)
                    {
                        idx = idx.saturating_add(1);
                        continue;
                    }
                }
            }

            if !asm_line.cond_stack.skipping() {
                if let Some(repeat_kind) = unscoped_repeat_kind {
                    if let Some(label) = repetition::line_label(&parsed.ast) {
                        ctx.before_label_restriction_error(asm_line, line_num);
                        let message = match repeat_kind {
                            UnscopedRepeatKind::For => format!(
                                "label '{}' not allowed inside .for (use .bfor for scoped repetition)",
                                label.name
                            ),
                            UnscopedRepeatKind::While => format!(
                                "label '{}' not allowed inside .while (use .bwhile for scoped repetition)",
                                label.name
                            ),
                        };
                        ctx.emit_error(
                            Diagnostic::new(
                                line_num,
                                crate::error::Severity::Error,
                                AsmError::new(AsmErrorKind::Directive, &message, None),
                            )
                            .with_column(Some(label.span.col_start)),
                            lines,
                        )?;
                        idx = idx.saturating_add(1);
                        continue;
                    }
                }
            }

            if let Some((label, mnemonic, operands)) = statement_parts {
                if repetition::is_endfor_directive_name(&mnemonic)
                    || repetition::is_endwhile_directive_name(&mnemonic)
                {
                    ctx.before_unmatched_end_error(asm_line, line_num);
                    let (message, column) = if let Some(label) = label {
                        (
                            "label not allowed on .endfor / .endwhile".to_string(),
                            Some(label.span.col_start),
                        )
                    } else if repetition::is_endwhile_directive_name(&mnemonic) {
                        (".endwhile without matching .while".to_string(), None)
                    } else {
                        (".endfor without matching .for".to_string(), None)
                    };
                    ctx.emit_error(
                        Diagnostic::new(
                            line_num,
                            crate::error::Severity::Error,
                            AsmError::new(AsmErrorKind::Directive, &message, None),
                        )
                        .with_column(column),
                        lines,
                    )?;
                    idx = idx.saturating_add(1);
                    continue;
                }

                if repetition::is_for_like_directive_name(&mnemonic) {
                    let scoped_repeat = repetition::is_scoped_for_directive_name(&mnemonic);
                    let Some(end_idx) = find_matching_prepared_loop(
                        lines,
                        asm_line,
                        prepared_source,
                        PreparedLoopKind::For,
                        idx,
                        idx.saturating_add(1),
                        end_idx_exclusive,
                    ) else {
                        let message =
                            format!("unterminated {mnemonic} (opened at line {line_num})");
                        ctx.emit_error(
                            Diagnostic::new(
                                line_num,
                                crate::error::Severity::Error,
                                AsmError::new(AsmErrorKind::Directive, &message, None),
                            ),
                            lines,
                        )?;
                        return Ok(());
                    };

                    let activity_operands = if operands.len() == 2 {
                        &operands[1..]
                    } else {
                        &operands[..]
                    };
                    if asm_line.active_sources.enabled()
                        && activity_operands.iter().any(|expr| {
                            asm_line
                                .eval_value_ast_requiring_defined_symbols(expr)
                                .is_err()
                        })
                    {
                        emit_source_error(ctx, asm_line, line_num, src, "Loop activity depends on unresolved symbols; forward-dependent source acquisition is not supported", lines)?;
                        idx = end_idx + 1;
                        continue;
                    }
                    let plan = match repetition::evaluate_for_plan(
                        asm_line,
                        &operands,
                        max_loop_iterations,
                    ) {
                        Ok(plan) => plan,
                        Err(err) => {
                            ctx.emit_error(
                                Diagnostic::new(
                                    line_num,
                                    crate::error::Severity::Error,
                                    AsmError::new(
                                        ast_eval_error_kind_to_asm(err.error.kind()),
                                        err.error.message(),
                                        None,
                                    ),
                                )
                                .with_column(Some(err.span.col_start)),
                                lines,
                            )?;
                            idx = end_idx.saturating_add(1);
                            continue;
                        }
                    };

                    asm_line.observe_repetition(
                        line_num,
                        plan.values.len() as u32,
                        &operands,
                        true,
                        plan.provisional_count,
                    );
                    ctx.observe_loop_iterations(
                        line_num,
                        u32::try_from(plan.values.len()).unwrap_or(u32::MAX),
                        lines,
                    )?;

                    let mut iteration_records = Vec::with_capacity(plan.values.len());
                    for (iteration, value) in plan.values.iter().enumerate() {
                        if scoped_repeat {
                            asm_line
                                .symbol_scope
                                .scope_stack
                                .push_anonymous_with_kind(ScopeKind::Repeat);
                            asm_line.push_visibility();
                        }
                        let record_origin = (scoped_repeat && label.is_some()).then(|| {
                            let base_addr = asm_line.current_addr(*addr).unwrap_or(*addr);
                            let section = asm_line.current_section_name().map(str::to_owned);
                            let scope = asm_line
                                .symbol_scope
                                .scope_stack
                                .prefix(asm_line.symbol_scope.scope_stack.depth());
                            (base_addr, section, scope)
                        });
                        if let Some(var_name) = plan.var_name.as_deref() {
                            asm_line.push_loop_var(var_name, *value);
                        }
                        asm_line.repetition_path.push((line_num, iteration as u32));
                        execute_lines_with_base(
                            ctx,
                            lines,
                            idx.saturating_add(1),
                            end_idx,
                            asm_line,
                            addr,
                            if scoped_repeat {
                                None
                            } else {
                                Some(UnscopedRepeatKind::For)
                            },
                            prepared_source,
                            max_loop_iterations,
                            first_line,
                            original_rows,
                        )?;
                        if let Some((base_addr, section, scope)) = record_origin {
                            iteration_records.push(asm_line.capture_repeat_record(
                                base_addr,
                                section.as_deref(),
                                &scope,
                            ));
                        }
                        asm_line.repetition_path.pop();
                        if plan.var_name.is_some() {
                            asm_line.pop_loop_var();
                        }
                        if scoped_repeat {
                            let _ = asm_line
                                .symbol_scope
                                .scope_stack
                                .pop_expected(ScopeKind::Repeat);
                            let _ = asm_line.pop_visibility();
                        }
                    }

                    if scoped_repeat {
                        if let Some(loop_label) = label.as_ref() {
                            let full_name = asm_line.scoped_define_name(&loop_label.name);
                            asm_line
                                .set_value_symbol(&full_name, AsmValue::Values(iteration_records));
                        }
                    }

                    idx = end_idx.saturating_add(1);
                    continue;
                }

                if repetition::is_while_like_directive_name(&mnemonic) {
                    let scoped_repeat = repetition::is_scoped_while_directive_name(&mnemonic);
                    let Some(end_idx) = find_matching_prepared_loop(
                        lines,
                        asm_line,
                        prepared_source,
                        PreparedLoopKind::While,
                        idx,
                        idx.saturating_add(1),
                        end_idx_exclusive,
                    ) else {
                        let message =
                            format!("unterminated {mnemonic} (opened at line {line_num})");
                        ctx.emit_error(
                            Diagnostic::new(
                                line_num,
                                crate::error::Severity::Error,
                                AsmError::new(AsmErrorKind::Directive, &message, None),
                            ),
                            lines,
                        )?;
                        return Ok(());
                    };

                    if asm_line.active_sources.enabled()
                        && operands.iter().any(|expr| {
                            asm_line
                                .eval_value_ast_requiring_defined_symbols(expr)
                                .is_err()
                        })
                    {
                        emit_source_error(ctx, asm_line, line_num, src, "Loop activity depends on unresolved symbols; forward-dependent source acquisition is not supported", lines)?;
                        idx = end_idx + 1;
                        continue;
                    }
                    let mut while_error: Option<AstEvalError> = None;
                    let mut loop_count = 0u32;
                    let mut iteration_records = Vec::new();

                    loop {
                        let should_continue =
                            match repetition::evaluate_while_condition(asm_line, &operands) {
                                Ok(value) => value,
                                Err(err) => {
                                    while_error = Some(err);
                                    break;
                                }
                            };
                        if !should_continue {
                            break;
                        }

                        let next_count = loop_count.saturating_add(1);
                        if next_count > max_loop_iterations {
                            while_error = Some(AstEvalError::directive(
                                format!(
                                    "loop exceeded maximum iteration limit ({max_loop_iterations})"
                                ),
                                operands.first().map(expr_span).unwrap_or_default(),
                            ));
                            break;
                        }
                        loop_count = next_count;

                        if scoped_repeat {
                            asm_line
                                .symbol_scope
                                .scope_stack
                                .push_anonymous_with_kind(ScopeKind::Repeat);
                            asm_line.push_visibility();
                        }
                        let record_origin = (scoped_repeat && label.is_some()).then(|| {
                            let base_addr = asm_line.current_addr(*addr).unwrap_or(*addr);
                            let section = asm_line.current_section_name().map(str::to_owned);
                            let scope = asm_line
                                .symbol_scope
                                .scope_stack
                                .prefix(asm_line.symbol_scope.scope_stack.depth());
                            (base_addr, section, scope)
                        });

                        asm_line.repetition_path.push((line_num, loop_count - 1));
                        execute_lines_with_base(
                            ctx,
                            lines,
                            idx.saturating_add(1),
                            end_idx,
                            asm_line,
                            addr,
                            if scoped_repeat {
                                None
                            } else {
                                Some(UnscopedRepeatKind::While)
                            },
                            prepared_source,
                            max_loop_iterations,
                            first_line,
                            original_rows,
                        )?;

                        if let Some((base_addr, section, scope)) = record_origin {
                            iteration_records.push(asm_line.capture_repeat_record(
                                base_addr,
                                section.as_deref(),
                                &scope,
                            ));
                        }
                        asm_line.repetition_path.pop();
                        if scoped_repeat {
                            let _ = asm_line
                                .symbol_scope
                                .scope_stack
                                .pop_expected(ScopeKind::Repeat);
                            let _ = asm_line.pop_visibility();
                        }
                    }

                    if let Some(err) = while_error {
                        ctx.emit_error(
                            Diagnostic::new(
                                line_num,
                                crate::error::Severity::Error,
                                AsmError::new(
                                    ast_eval_error_kind_to_asm(err.error.kind()),
                                    err.error.message(),
                                    None,
                                ),
                            )
                            .with_column(Some(err.span.col_start)),
                            lines,
                        )?;
                        idx = end_idx.saturating_add(1);
                        continue;
                    }

                    asm_line.observe_repetition(line_num, loop_count, &operands, false, false);
                    ctx.observe_loop_iterations(line_num, loop_count, lines)?;

                    if scoped_repeat {
                        if let Some(loop_label) = label.as_ref() {
                            let full_name = asm_line.scoped_define_name(&loop_label.name);
                            asm_line
                                .set_value_symbol(&full_name, AsmValue::Values(iteration_records));
                        }
                    }

                    idx = end_idx.saturating_add(1);
                    continue;
                }
            }
        }

        let parsed_line =
            parsed_line.filter(|parsed| asm_line.can_process_cached_runtime_parse(parsed));
        ctx.execute_regular_line(RegularLineExecution {
            asm_line,
            src,
            line_num,
            addr,
            parsed_line,
            prepared_line,
            all_lines: lines,
        })?;
        idx = idx.saturating_add(1);
    }

    Ok(())
}

fn lower_guard_condition(source: &str) -> Option<String> {
    let code = source.trim_start();
    let (head, operands) = code.split_once(char::is_whitespace).unwrap_or((code, ""));
    if head.eq_ignore_ascii_case(".guard") {
        let (condition, _) = opcore::text_utils::split_comment(operands);
        Some(format!(".if !({})", condition.trim()))
    } else if head.eq_ignore_ascii_case(".endguard")
        && opcore::text_utils::split_comment(operands)
            .0
            .trim()
            .is_empty()
    {
        Some(".endif".to_string())
    } else {
        None
    }
}

fn emit_source_error<C: RepetitionPass>(
    ctx: &mut C,
    asm_line: &AsmLine<'_>,
    line: u32,
    source: &str,
    message: &str,
    lines: &[String],
) -> Result<(), C::Error> {
    let mut diagnostic = Diagnostic::new(
        line,
        crate::error::Severity::Error,
        AsmError::new(AsmErrorKind::Preprocess, message, None),
    )
    .with_source(Some(source.to_string()));
    if let Some(resources) = asm_line.source_resources() {
        if let Some(origin) = resources.borrow().origin(line) {
            diagnostic.file = origin.file;
            diagnostic.line = origin.line;
        }
    }
    ctx.emit_error(diagnostic, lines)
}

fn parse_or_prepare_line(
    asm_line: &AsmLine<'_>,
    src: &str,
    line_num: u32,
    prepared_line: Option<&PreparedLine>,
) -> Option<CachedRuntimeParseResult> {
    let prepared_line = RuntimeParseCache::enabled()
        .then_some(prepared_line)
        .flatten();

    if let Some(prepared_line) = prepared_line {
        debug_assert_eq!(prepared_line.line_num(), line_num);
        if let Some(parsed) = prepared_line.cached_runtime_parse() {
            return Some(parsed);
        }
    }

    let parsed = repetition::parse_line_for_repetition(asm_line, src, line_num).ok()?;
    if let Some(prepared_line) = prepared_line {
        prepared_line.store_runtime_parse(&parsed);
    }
    Some(parsed)
}

fn find_matching_prepared_loop(
    lines: &[String],
    asm_line: &AsmLine<'_>,
    prepared_source: Option<&PreparedSource>,
    kind: PreparedLoopKind,
    opener_idx: usize,
    start_idx: usize,
    end_idx_exclusive: usize,
) -> Option<usize> {
    let prepared_opener = prepared_source.and_then(|source| source.get(opener_idx));
    if let Some(prepared_opener) = prepared_opener {
        if let Some(cached) = prepared_opener.cached_loop_end(kind) {
            return cached;
        }
    }

    let mut depth = 1usize;
    let mut found = None;
    let mut in_definition = false;
    let source_mode = asm_line.active_sources.configured();
    for (idx, src) in lines
        .iter()
        .enumerate()
        .take(end_idx_exclusive)
        .skip(start_idx)
    {
        if source_mode {
            let directive = opcore::preprocess::parse_asm_directive_name(src);
            if in_definition {
                if directive.as_deref().is_some_and(|name| {
                    matches!(
                        name,
                        "ENDMACRO" | "ENDM" | "ENDSEGMENT" | "ENDS" | "ENDSTATEMENT"
                    )
                }) {
                    in_definition = false;
                }
                continue;
            }
            if directive
                .as_deref()
                .is_some_and(|name| matches!(name, "MACRO" | "SEGMENT" | "STATEMENT"))
            {
                in_definition = true;
                continue;
            }
        }
        let line_num = u32::try_from(idx)
            .unwrap_or(u32::MAX.saturating_sub(1))
            .saturating_add(1);
        let prepared_line = prepared_source.and_then(|source| source.get(idx));
        let Some(parsed) = parse_or_prepare_line(asm_line, src, line_num, prepared_line) else {
            continue;
        };
        let Some((_, mnemonic, _)) = repetition::statement_parts(&parsed.ast) else {
            continue;
        };

        match kind {
            PreparedLoopKind::For => {
                if repetition::is_for_like_directive_name(&mnemonic) {
                    depth = depth.saturating_add(1);
                    continue;
                }
                if repetition::is_endfor_directive_name(&mnemonic) {
                    depth = depth.saturating_sub(1);
                    if depth == 0 {
                        found = Some(idx);
                        break;
                    }
                }
            }
            PreparedLoopKind::While => {
                if repetition::is_while_like_directive_name(&mnemonic) {
                    depth = depth.saturating_add(1);
                    continue;
                }
                if repetition::is_endwhile_directive_name(&mnemonic) {
                    depth = depth.saturating_sub(1);
                    if depth == 0 {
                        found = Some(idx);
                        break;
                    }
                }
            }
        }
    }

    if let Some(prepared_opener) = prepared_opener {
        prepared_opener.store_loop_end(kind, found);
    }
    found
}
