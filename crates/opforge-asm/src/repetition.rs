// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

use super::*;
use registry::parser_from_line_with_registers;
use types::asm_value::AsmValue;
use types::processing::ProcessingOutcome;
use vm::vm_opasm::parse_statement_line_with_model;

pub const DEFAULT_MAX_LOOP_ITERATIONS: u32 = 65_536;

pub struct ForPlan {
    pub var_name: Option<String>,
    pub values: Vec<i64>,
    pub provisional_count: bool,
}

pub fn parse_line_ast_for_repetition(
    asm_line: &AsmLine<'_>,
    src: &str,
    line_num: u32,
) -> Result<LineAst, ParseError> {
    parse_line_for_repetition(asm_line, src, line_num).map(|parsed| Rc::unwrap_or_clone(parsed).ast)
}

pub(crate) fn parse_line_for_repetition(
    asm_line: &AsmLine<'_>,
    src: &str,
    line_num: u32,
) -> Result<CachedRuntimeParseResult, ParseError> {
    let _parse_scope = crate::phase_profile::scope(asm_line.runtime_parse_bucket());

    if let Some(model) = asm_line.current_runtime_model() {
        if let Some(route) = asm_line.runtime_regular_parse_route_key() {
            return asm_line.parse_runtime_line(src, line_num, Some(route));
        }

        let cache_key =
            asm_line.runtime_parse_cache_key(src, line_num, RuntimeParseRouteKey::RepetitionScan);
        if let Some(cached) = asm_line.cached_runtime_parse(cache_key.as_ref()) {
            return Ok(cached);
        }

        let started = std::time::Instant::now();
        let res = parse_statement_line_with_model(
            &model,
            asm_line.cpu.as_str(),
            None,
            src,
            line_num,
            &asm_line.register_checker,
        );
        let elapsed = started.elapsed();
        let bucket = asm_line.runtime_parse_bucket();
        crate::phase_profile::record_execution_path(Some(bucket), "vm.parse", elapsed);
        let (ast, end_span, end_token_text) = res?;
        let parsed = Rc::new(RuntimeParseResult {
            ast,
            end_span,
            end_token_text,
            processing_trace: None,
            lockstep_report: None,
        });
        asm_line.insert_cached_runtime_parse(cache_key, &parsed);
        return Ok(parsed);
    }

    let started = std::time::Instant::now();
    let mut parser =
        parser_from_line_with_registers(src, line_num, asm_line.register_checker.clone())?;
    let ast = match parser.process_opcore_statement_request() {
        ProcessingOutcome::Done(ast) => Ok(ast),
        ProcessingOutcome::Error(err) => Err(err),
        ProcessingOutcome::Return(_) => Err(ParseError {
            message: "Assembler statement delegated during repetition scan".to_string(),
            span: parser.end_span(),
        }),
    }
    .inspect(|_ast| {
        let elapsed = started.elapsed();
        let bucket = asm_line.runtime_parse_bucket();
        crate::phase_profile::record_execution_path(Some(bucket), "rust.parse", elapsed);
    })?;
    Ok(Rc::new(RuntimeParseResult {
        ast,
        end_span: parser.end_span(),
        end_token_text: parser.end_token_text().map(str::to_string),
        processing_trace: None,
        lockstep_report: None,
    }))
}

pub fn statement_parts(ast: &LineAst) -> Option<(Option<Label>, String, Vec<Expr>)> {
    let (label, mnemonic, operands) = statement_parts_ref(ast)?;
    Some((label.cloned(), mnemonic.to_owned(), operands.to_vec()))
}

pub(crate) fn statement_parts_ref(ast: &LineAst) -> Option<(Option<&Label>, &str, &[Expr])> {
    let LineAst::Statement(statement) = ast else {
        return None;
    };
    Some((
        statement.label.as_ref(),
        statement.mnemonic.as_deref()?,
        &statement.operands,
    ))
}

pub fn is_for_directive_name(name: &str) -> bool {
    name.eq_ignore_ascii_case(".for")
}

pub fn is_for_like_directive_name(name: &str) -> bool {
    is_for_directive_name(name) || is_scoped_for_directive_name(name)
}

pub fn is_scoped_for_directive_name(name: &str) -> bool {
    name.eq_ignore_ascii_case(".bfor")
}

pub fn is_endfor_directive_name(name: &str) -> bool {
    name.eq_ignore_ascii_case(".endfor")
}

pub fn is_while_directive_name(name: &str) -> bool {
    name.eq_ignore_ascii_case(".while")
}

pub fn is_while_like_directive_name(name: &str) -> bool {
    is_while_directive_name(name) || is_scoped_while_directive_name(name)
}

pub fn is_scoped_while_directive_name(name: &str) -> bool {
    name.eq_ignore_ascii_case(".bwhile")
}

pub fn is_endwhile_directive_name(name: &str) -> bool {
    name.eq_ignore_ascii_case(".endwhile")
}

pub fn find_matching_endfor(
    lines: &[String],
    asm_line: &AsmLine<'_>,
    start_idx: usize,
    end_idx_exclusive: usize,
) -> Option<usize> {
    let mut depth = 1usize;
    for (idx, line) in lines
        .iter()
        .enumerate()
        .take(end_idx_exclusive)
        .skip(start_idx)
    {
        let line_num = (idx as u32).saturating_add(1);
        let Ok(parsed) = parse_line_for_repetition(asm_line, line, line_num) else {
            continue;
        };
        let Some((_, mnemonic, _)) = statement_parts_ref(&parsed.ast) else {
            continue;
        };
        if is_for_like_directive_name(mnemonic) {
            depth = depth.saturating_add(1);
            continue;
        }
        if is_endfor_directive_name(mnemonic) {
            depth = depth.saturating_sub(1);
            if depth == 0 {
                return Some(idx);
            }
        }
    }
    None
}

pub fn find_matching_endwhile(
    lines: &[String],
    asm_line: &AsmLine<'_>,
    start_idx: usize,
    end_idx_exclusive: usize,
) -> Option<usize> {
    let mut depth = 1usize;
    for (idx, line) in lines
        .iter()
        .enumerate()
        .take(end_idx_exclusive)
        .skip(start_idx)
    {
        let line_num = (idx as u32).saturating_add(1);
        let Ok(parsed) = parse_line_for_repetition(asm_line, line, line_num) else {
            continue;
        };
        let Some((_, mnemonic, _)) = statement_parts_ref(&parsed.ast) else {
            continue;
        };
        if is_while_like_directive_name(mnemonic) {
            depth = depth.saturating_add(1);
            continue;
        }
        if is_endwhile_directive_name(mnemonic) {
            depth = depth.saturating_sub(1);
            if depth == 0 {
                return Some(idx);
            }
        }
    }
    None
}

pub fn evaluate_for_plan(
    asm_line: &AsmLine<'_>,
    operands: &[Expr],
    max_loop_iterations: u32,
) -> Result<ForPlan, AstEvalError> {
    if operands.is_empty() {
        return Err(AstEvalError::directive(
            "Missing loop expression for .for",
            Span::default(),
        ));
    }

    let provisional_count =
        operands.len() == 1 && asm_line.counted_loop_has_provisional_dependencies(&operands[0])?;
    let (var_name, values) = if operands.len() == 1 {
        let count = if provisional_count {
            0
        } else {
            asm_line.eval_expr_for_non_negative_directive(&operands[0], ".for count")?
        };
        if count > max_loop_iterations {
            return Err(AstEvalError::directive(
                format!("loop exceeded maximum iteration limit ({max_loop_iterations})"),
                expr_span(&operands[0]),
            ));
        }
        let values = (0..count).map(i64::from).collect::<Vec<_>>();
        (None, values)
    } else if operands.len() == 2 {
        let var_name = match &operands[0] {
            Expr::Identifier(name, _) | Expr::Register(name, _) => name.clone(),
            _ => {
                return Err(AstEvalError::directive(
                    "Expected loop variable name before 'in'",
                    expr_span(&operands[0]),
                ));
            }
        };
        let iterable = evaluate_for_iterable_value(asm_line, &operands[1])?;
        let mut values = Vec::new();
        let Some(iter) = iterable.iter() else {
            return Err(AstEvalError::directive(
                "expected range or list after 'in', found scalar",
                expr_span(&operands[1]),
            ));
        };
        for value in iter {
            if values.len() >= max_loop_iterations as usize {
                return Err(AstEvalError::directive(
                    format!("loop exceeded maximum iteration limit ({max_loop_iterations})"),
                    expr_span(&operands[1]),
                ));
            }
            values.push(value);
        }
        (Some(var_name), values)
    } else {
        return Err(AstEvalError::directive(
            "Expected '.for <count>' or '.for <var> in <iterable>'",
            expr_span(&operands[0]),
        ));
    };

    let iter_count = u32::try_from(values.len()).unwrap_or(u32::MAX);
    if iter_count > max_loop_iterations {
        return Err(AstEvalError::directive(
            format!("loop exceeded maximum iteration limit ({max_loop_iterations})"),
            expr_span(&operands[0]),
        ));
    }

    Ok(ForPlan {
        var_name,
        values,
        provisional_count,
    })
}

fn evaluate_for_iterable_value(
    asm_line: &AsmLine<'_>,
    expr: &Expr,
) -> Result<AsmValue, AstEvalError> {
    // Preserve signed list elements and range steps identically for inline
    // expressions, named snapshots and the lexical iterator binding.
    asm_line.eval_value_ast(expr)
}

pub fn evaluate_while_condition(
    asm_line: &AsmLine<'_>,
    operands: &[Expr],
) -> Result<bool, AstEvalError> {
    let [condition] = operands else {
        let span = operands.first().map(expr_span).unwrap_or_default();
        return Err(AstEvalError::directive(
            "Expected '.while <condition>'",
            span,
        ));
    };

    let condition = asm_line.eval_expr_for_scalar_context(condition)?;
    Ok(condition != 0)
}

pub fn line_label(ast: &LineAst) -> Option<Label> {
    match ast {
        LineAst::Assignment(assignment) => Some(assignment.label.clone()),
        LineAst::Statement(statement) => statement.label.clone(),
        _ => None,
    }
}
