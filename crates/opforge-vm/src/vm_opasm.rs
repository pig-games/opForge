// SPDX-License-Identifier: GPL-3.0-or-later

//! `.opasm` VM surface.
//!
//! This groups assembler-oriented VM functionality, including statement
//! parsing, selector/encoding helpers, and CPU-family VM helpers.

use opcore::parser::{Expr, LineAst, ParseError};
use opcore::tokenizer::{OperatorKind, Span, Token, TokenKind};
use registry::family::AssemblerContext;
use registry::registry::OperandSet;
use registry::syntax::RegisterChecker;
use std::io;
use std::path::PathBuf;
use std::time::Duration;
use types::artifacts::{LabelOutputFormat, OutputFormat};
use types::image::ImageStore;
use types::symbol::SymbolTable;

pub use crate::builder;
pub use crate::execution_model::apply_token_policy_to_token;
pub use crate::intel8080_vm;
pub use crate::link_hunk::{hunk_library_exports, link_hunk_executable};
pub use crate::listing::{ListingLine, ListingWriter};
pub use crate::native6502;
pub use crate::native6502_abi;
pub use crate::output_artifacts::{
    build_export_sections_payloads, build_linker_output_payload, build_mapfile_text,
    ArtifactBuildError,
};
pub use crate::output_hunk::build_linked_hunk_output_payload;
pub use crate::output_model::{
    parse_bin_output_arg, parse_bin_range_str, resolve_bin_path, resolve_output_base,
    resolve_output_path, BinOutputSpec, BinRange, ExportSectionsDirective, ExportSectionsFormat,
    ExportSectionsInclude, HunkMemoryType, HunkOutputInput, HunkSegmentInput,
    LinkerOutputDirective, LinkerOutputFormat, LinkerOutputRelocationDisposition, MapFileDirective,
    MapSymbolsMode, OutputConfig, PlacedSectionInfo, PlacementDirective, RegionState, RootMetadata,
    SectionKind, SectionOptions, SectionState,
};
pub use crate::selector_encoding_utils;
pub use crate::vm_core::HierarchyExecutionModel;
pub use crate::vm_opasm_parse::{DynExprProcessingHandler, ExprProcessingHandler};

/// Runnable `.opasm` VM stage: tokenize an assembler line for parser-VM
/// processing using the active CPU pipeline.
pub fn tokenize_statement_line_with_model(
    model: &HierarchyExecutionModel,
    cpu_id: &str,
    dialect_override: Option<&str>,
    line: &str,
    line_num: u32,
    register_checker: &RegisterChecker,
) -> Result<(Vec<Token>, Span, Option<String>), ParseError> {
    crate::vm_opasm_parse::tokenize_parser_tokens_with_model(
        model,
        cpu_id,
        dialect_override,
        line,
        line_num,
        register_checker,
    )
}

#[allow(clippy::too_many_arguments)]
pub fn tokenize_statement_line_with_model_and_profile(
    model: &HierarchyExecutionModel,
    cpu_id: &str,
    dialect_override: Option<&str>,
    line: &str,
    line_num: u32,
    register_checker: &RegisterChecker,
    record_profile: impl FnMut(&str, Duration),
) -> Result<(Vec<Token>, Span, Option<String>), ParseError> {
    crate::vm_opasm_parse::tokenize_parser_tokens_with_model_and_profile(
        model,
        cpu_id,
        dialect_override,
        line,
        line_num,
        register_checker,
        record_profile,
    )
}

/// Runnable `.opasm` VM stage: parse an assembler line using the active
/// parser-VM program and optional expression hand-off.
pub fn parse_statement_line_with_model(
    model: &HierarchyExecutionModel,
    cpu_id: &str,
    dialect_override: Option<&str>,
    line: &str,
    line_num: u32,
    register_checker: &RegisterChecker,
) -> Result<(LineAst, Span, Option<String>), ParseError> {
    parse_statement_line_with_model_with_rollout_overrides(
        model,
        cpu_id,
        dialect_override,
        &[],
        &[],
        line,
        line_num,
        register_checker,
    )
}

#[allow(clippy::too_many_arguments)]
pub fn parse_statement_line_with_model_with_rollout_overrides(
    model: &HierarchyExecutionModel,
    cpu_id: &str,
    dialect_override: Option<&str>,
    expr_parser_opt_in_families: &[String],
    expr_parser_force_host_families: &[String],
    line: &str,
    line_num: u32,
    register_checker: &RegisterChecker,
) -> Result<(LineAst, Span, Option<String>), ParseError> {
    crate::vm_opasm_parse::parse_line_with_model_with_rollout_overrides(
        model,
        cpu_id,
        dialect_override,
        expr_parser_opt_in_families,
        expr_parser_force_host_families,
        line,
        line_num,
        register_checker,
    )
}

/// Runnable `.opasm` VM stage: parse an assembler line while delegating nested
/// expression requests through the engine-managed expression handler.
pub fn parse_statement_line_with_model_and_expr_handler<'a>(
    model: &'a HierarchyExecutionModel,
    cpu_id: &'a str,
    dialect_override: Option<&'a str>,
    line: &'a str,
    line_num: u32,
    register_checker: &RegisterChecker,
    expr_handler: Option<DynExprProcessingHandler<'a>>,
) -> Result<(LineAst, Span, Option<String>), ParseError> {
    crate::vm_opasm_parse::parse_line_with_model_with_expr_handler(
        model,
        cpu_id,
        dialect_override,
        line,
        line_num,
        register_checker,
        expr_handler,
    )
}

#[allow(clippy::too_many_arguments)]
pub fn parse_statement_line_with_model_and_expr_handler_with_rollout_overrides<'a>(
    model: &'a HierarchyExecutionModel,
    cpu_id: &'a str,
    dialect_override: Option<&'a str>,
    expr_parser_opt_in_families: &'a [String],
    expr_parser_force_host_families: &'a [String],
    line: &'a str,
    line_num: u32,
    register_checker: &RegisterChecker,
    expr_handler: Option<DynExprProcessingHandler<'a>>,
) -> Result<(LineAst, Span, Option<String>), ParseError> {
    crate::vm_opasm_parse::parse_line_with_model_with_expr_handler_and_rollout_overrides(
        model,
        cpu_id,
        dialect_override,
        expr_parser_opt_in_families,
        expr_parser_force_host_families,
        line,
        line_num,
        register_checker,
        expr_handler,
    )
}

#[allow(clippy::too_many_arguments)]
pub fn parse_statement_tokens_with_model_and_expr_handler_with_rollout_overrides<'a>(
    model: &'a HierarchyExecutionModel,
    cpu_id: &'a str,
    dialect_override: Option<&'a str>,
    expr_parser_opt_in_families: &'a [String],
    expr_parser_force_host_families: &'a [String],
    line: &'a str,
    line_num: u32,
    tokens: Vec<Token>,
    end_span: Span,
    end_token_text: Option<String>,
    expr_handler: Option<DynExprProcessingHandler<'a>>,
) -> Result<(LineAst, Span, Option<String>), ParseError> {
    crate::vm_opasm_parse::parse_tokens_with_model_with_expr_handler_and_rollout_overrides(
        model,
        cpu_id,
        dialect_override,
        expr_parser_opt_in_families,
        expr_parser_force_host_families,
        line,
        line_num,
        tokens,
        end_span,
        end_token_text,
        expr_handler,
    )
}

/// Runnable `.opasm` VM stage: parse a portable assembler line through the
/// active VM-backed CPU pipeline.
pub fn parse_portable_line_for_assembler(
    model: &HierarchyExecutionModel,
    cpu_id: &str,
    dialect_override: Option<&str>,
    line: &str,
    line_num: u32,
) -> Result<crate::portable_contract::PortableLineAst, ParseError> {
    crate::vm_opasm_parse::parse_portable_line_for_assembler(
        model,
        cpu_id,
        dialect_override,
        line,
        line_num,
    )
}

/// Runnable `.opasm` VM stage: map portable runtime tokens into core-token
/// form for assembler parsing.
pub fn map_runtime_tokens_to_core_tokens(
    tokens: &[crate::portable_contract::PortableToken],
    register_checker: &RegisterChecker,
) -> Result<Vec<Token>, ParseError> {
    crate::tokenizer_runtime_utils::runtime_tokens_to_core_tokens(tokens, None, register_checker)
}

/// Runnable `.opasm` VM stage: encode an instruction from resolved operands
/// through the VM-backed selector/encoder pipeline.
pub fn encode_instruction(
    model: &HierarchyExecutionModel,
    cpu_id: &str,
    dialect_override: Option<&str>,
    mnemonic: &str,
    operands: &dyn OperandSet,
) -> Result<Option<Vec<u8>>, crate::runtime_error::RuntimeBridgeError> {
    model.encode_instruction(cpu_id, dialect_override, mnemonic, operands)
}

/// Runnable `.opasm` VM stage: resolve selector candidates from expressions
/// and encode through the VM-backed selector/encoder pipeline.
pub fn encode_instruction_from_exprs(
    model: &HierarchyExecutionModel,
    cpu_id: &str,
    dialect_override: Option<&str>,
    mnemonic: &str,
    operands: &[Expr],
    ctx: &dyn AssemblerContext,
) -> Result<Option<Vec<u8>>, crate::runtime_error::RuntimeBridgeError> {
    model.encode_instruction_from_exprs(cpu_id, dialect_override, mnemonic, operands, ctx)
}

/// Encode an instruction and preserve CPU-neutral package-declared output effects.
pub fn encode_instruction_from_exprs_with_effects(
    model: &HierarchyExecutionModel,
    cpu_id: &str,
    dialect_override: Option<&str>,
    mnemonic: &str,
    operands: &[Expr],
    ctx: &dyn AssemblerContext,
) -> Result<
    Option<(Vec<u8>, crate::runtime_model_types::VmInstructionEffects)>,
    crate::runtime_error::RuntimeBridgeError,
> {
    model.encode_instruction_from_exprs_with_effects(
        cpu_id,
        dialect_override,
        mnemonic,
        operands,
        ctx,
    )
}

pub fn expr_resolution_is_strict_for_family(
    model: &HierarchyExecutionModel,
    family_id: &str,
) -> bool {
    model.expr_resolution_is_strict_for_family(family_id)
}

pub fn defer_native_diagnostics_on_expr_none(
    model: &HierarchyExecutionModel,
    family_id: &str,
) -> bool {
    model.defer_native_diagnostics_on_expr_none(family_id)
}

pub fn selector_gate_only_expr_runtime_for_cpu(
    model: &HierarchyExecutionModel,
    cpu_id: &str,
) -> bool {
    model.selector_gate_only_expr_runtime_for_cpu(cpu_id)
}

/// Runnable `.opasm` VM stage: emit Intel HEX payload bytes from the current
/// assembled image.
pub fn build_hex_output_payload(image: &ImageStore, go_addr: Option<&str>) -> io::Result<Vec<u8>> {
    let mut out = Vec::new();
    image.write_hex_file(&mut out, go_addr)?;
    Ok(out)
}

/// Runnable `.opasm` VM stage: emit Motorola S-record payload bytes from the
/// current assembled image.
pub fn build_srec_output_payload(image: &ImageStore, go_addr: Option<&str>) -> io::Result<Vec<u8>> {
    let mut out = Vec::new();
    image.write_srec_file(&mut out, go_addr)?;
    Ok(out)
}

/// Runnable `.opasm` VM stage: emit raw binary payload bytes from the current
/// assembled image for the requested range.
pub fn build_bin_output_payload(
    image: &ImageStore,
    start: u32,
    end: u32,
    fill_byte: u8,
) -> io::Result<Vec<u8>> {
    image.binary_payload(start, end, fill_byte)
}

/// Runnable `.opasm` VM stage: render label output text or JSON from the
/// current assembled symbol table.
pub fn render_labels(
    format: LabelOutputFormat,
    output_format: OutputFormat,
    symbols: &SymbolTable,
) -> String {
    types::artifacts::render_labels(format, output_format, symbols)
}

/// Runnable `.opasm` VM stage: render dependency output for produced targets.
pub fn render_dependencies(
    output_format: OutputFormat,
    targets: &[String],
    dependencies: &[PathBuf],
    make_phony: bool,
) -> Option<String> {
    types::artifacts::render_dependencies(output_format, targets, dependencies, make_phony)
}

/// Grammar ownership, independent of the selected target. Directive operands
/// are core expressions; only instruction operands admit addressing surfaces.
#[derive(Clone, Copy, Debug, Default)]
pub(crate) enum OperandExprSyntax {
    #[default]
    Core,
    Instruction,
}

#[derive(Clone, Copy, Default)]
pub(crate) struct OperandExprParseHints<'a> {
    pub(crate) syntax: OperandExprSyntax,
    pub(crate) mnemonic: Option<&'a str>,
    pub(crate) operand_index: usize,
}

#[derive(Clone, Default)]
pub(crate) struct OperandExprBoundary {
    pub(crate) end_span: Span,
    pub(crate) end_token_text: Option<String>,
}

type ExprSliceParser<'a> =
    dyn for<'tokens> FnMut(&'tokens [Token], Span, Option<String>) -> Result<Expr, ParseError> + 'a;

pub(crate) fn parse_operand_expr_range(
    tokens: &[Token],
    start: usize,
    end: usize,
    boundary: OperandExprBoundary,
    hints: OperandExprParseHints<'_>,
    expr_parse_ctx: &crate::vm_opasm_parse::VmExprParseContext<'_>,
    operands: &mut Vec<Expr>,
) -> Result<(), ParseError> {
    if start >= end {
        let span = tokens
            .get(start)
            .map(|token| token.span)
            .unwrap_or(boundary.end_span);
        operands.push(Expr::Error("Expected expression".to_string(), span));
        return Ok(());
    }
    expr_parse_ctx
        .model
        .ensure_statement_parser_vm_expr_subcall_contract_for_assembler(
            expr_parse_ctx.cpu_id,
            expr_parse_ctx.dialect_override,
        )
        .map_err(|err| {
            crate::runtime_parse_utils::runtime_bridge_error_to_parse_error(err, boundary.end_span)
        })?;
    let boundary_token = tokens.get(end);
    let expr_end_span = boundary_token
        .map(|token| token.span)
        .unwrap_or(boundary.end_span);
    // The existing expression contract owns directive grammar and atomic
    // instruction operands. Do not ask a family adapter to interpret them.
    let expression_tokens = &tokens[start..end];
    let shared_atom = matches!(
        expression_tokens,
        [Token {
            kind: TokenKind::Number(_)
                | TokenKind::Identifier(_)
                | TokenKind::Register(_)
                | TokenKind::String(_),
            ..
        }]
    );
    // Directive operands already accept an optional immediate marker. Preserve
    // that shared spelling through the wrapper below, without family dispatch.
    let core_expression = matches!(hints.syntax, OperandExprSyntax::Core)
        && !matches!(
            expression_tokens.first().map(|token| &token.kind),
            Some(TokenKind::Hash)
        );
    if matches!(hints.syntax, OperandExprSyntax::Instruction) {
        if let Some(expr) = parse_package_operand_surface(
            expression_tokens,
            hints,
            expr_end_span,
            boundary.end_token_text.as_deref(),
            expr_parse_ctx,
        )? {
            operands.push(expr);
            return Ok(());
        }
    }
    if core_expression || shared_atom {
        types::vm_work::event("operand.shared_expression_calls", 1);
        let expr = crate::vm_opcore::parse_expr_with_authoritative_exvm_contract_and_boundary(
            expr_parse_ctx,
            expression_tokens,
            expr_end_span,
            boundary.end_token_text,
            boundary_token,
        )
        .unwrap_or_else(|err| Expr::Error(err.message, err.span));
        operands.push(expr);
        return Ok(());
    }
    let mut parse_inner =
        |inner_tokens: &[Token], inner_end_span: Span, inner_end_token_text: Option<String>| {
            parse_expr_slice(
                expr_parse_ctx,
                inner_tokens,
                inner_end_span,
                inner_end_token_text,
            )
        };
    if let Some(expr) = parse_generic_operand_wrapper(
        &tokens[start..end],
        expr_end_span,
        boundary.end_token_text.clone(),
        &mut parse_inner,
    ) {
        operands.push(expr);
        return Ok(());
    }
    let family_id = resolve_operand_family_id(expr_parse_ctx, expr_end_span)?;
    if family_allows_m6800_indexed_register_postfix(family_id.as_str()) {
        types::target_callbacks::attempt(
            "family_indexed_postfix",
            &family_id,
            expr_parse_ctx.cpu_id,
            hints.mnemonic.unwrap_or(""),
        )
        .map_err(|message| ParseError {
            message,
            span: expr_end_span,
        })?;
        if let Some(expr) = parse_indexed_register_postfix_operand(&tokens[start..end]) {
            operands.push(expr);
            return Ok(());
        }
    }
    let mut parse_expr =
        |inner_tokens: &[Token], inner_end_span: Span, inner_end_token_text: Option<String>| {
            parse_expr_slice(
                expr_parse_ctx,
                inner_tokens,
                inner_end_span,
                inner_end_token_text,
            )
        };
    let mut parse_wrapped_or_expr =
        |inner_tokens: &[Token], inner_end_span: Span, inner_end_token_text: Option<String>| {
            parse_wrapped_operand_or_expr(
                expr_parse_ctx,
                inner_tokens,
                inner_end_span,
                inner_end_token_text,
            )
        };
    if let Some(expr) = expr_parse_ctx.model.parse_family_operand_surface_expr(
        family_id.as_str(),
        expr_parse_ctx.cpu_id,
        &tokens[start..end],
        hints.mnemonic,
        hints.operand_index,
        expr_end_span,
        boundary.end_token_text.as_deref(),
        &mut parse_expr,
        &mut parse_wrapped_or_expr,
    )? {
        operands.push(expr);
        return Ok(());
    }
    match crate::vm_opcore::parse_expr_with_authoritative_exvm_contract_and_boundary(
        expr_parse_ctx,
        &tokens[start..end],
        expr_end_span,
        boundary.end_token_text,
        boundary_token,
    ) {
        Ok(expr) => operands.push(expr),
        Err(err) => operands.push(Expr::Error(err.message, err.span)),
    }
    Ok(())
}

fn parse_package_operand_surface(
    tokens: &[Token],
    hints: OperandExprParseHints<'_>,
    end_span: Span,
    end_token_text: Option<&str>,
    context: &crate::vm_opasm_parse::VmExprParseContext<'_>,
) -> Result<Option<Expr>, ParseError> {
    let Some(mnemonic) = hints.mnemonic else {
        return Ok(None);
    };
    let Ok(operand) = u8::try_from(hints.operand_index) else {
        return Ok(None);
    };
    if operand > 2 {
        return Ok(None);
    }
    let route = context
        .model
        .resolve_parser_vm_route_for_assembler(context.cpu_id, context.dialect_override)
        .map_err(|err| {
            crate::runtime_parse_utils::runtime_bridge_error_to_parse_error(err, end_span)
        })?;
    let Some((result, callee)) = recognize_operand_surface(
        &route.operand_source,
        tokens,
        mnemonic,
        operand,
        end_span,
        false,
    )?
    else {
        return Ok(None);
    };
    let separator = result.aux[1] as usize;
    let postfix = result.flags & types::operand_surface::DIRECTION_RESULT != 0;
    let boundary = tokens.get(separator).map_or(end_span, |token| token.span);
    let left = parse_wrapped_operand_or_expr(
        context,
        &tokens[..separator],
        boundary,
        if postfix {
            end_token_text.map(str::to_string)
        } else {
            Some(":".into())
        },
    )?;
    let right = if postfix {
        // A synthesized scalar carries the entire original modifier's extent.
        Expr::Number(
            result.aux[2].to_string(),
            tokens
                .get(separator)
                .unwrap_or_else(|| tokens.last().expect("nonempty directional operand"))
                .span,
        )
    } else {
        parse_wrapped_operand_or_expr(
            context,
            &tokens[separator + 1..],
            end_span,
            end_token_text.map(str::to_string),
        )?
    };
    let first = opcore::expression::expr_span(&left);
    let last = opcore::expression::expr_span(&right);
    Ok(Some(Expr::Call {
        name: callee,
        args: vec![left, right],
        span: Span {
            line: first.line,
            col_start: first.col_start,
            col_end: last.col_end,
        },
    }))
}

fn recognize_operand_surface(
    surface: &crate::execution_model::OperandSourceRoute,
    tokens: &[Token],
    mnemonic: &str,
    operand: u8,
    end_span: Span,
    directional_only: bool,
) -> Result<Option<(opcore::macro_lexical::Descriptor, String)>, ParseError> {
    let (base, suffix) = mnemonic
        .split_once('.')
        .map_or((mnemonic, None), |(base, qualifier)| {
            (base, Some(qualifier))
        });
    let Some(mnemonic) = surface
        .names
        .iter()
        .position(|name| name.eq_ignore_ascii_case(base))
    else {
        return Ok(None);
    };
    if (directional_only || tokens.len() == 1)
        && !surface.program[4..surface.program.len() - 2]
            .as_chunks::<{ types::operand_surface::ROW_BYTES }>()
            .0
            .iter()
            .any(|row| {
                row[6] == types::operand_surface::POSTFIX_DIRECTION
                    && u16::from_be_bytes([row[0], row[1]]) == mnemonic as u16
                    && row[3] == operand
            })
    {
        return Ok(None);
    }
    let qualifier = match suffix {
        None => 0,
        Some(suffix) => {
            // Extend this invocation's local qualifier domain for an unlisted
            // spelling. Its fresh ID can match an any-qualifier row only.
            let index = surface
                .qualifiers
                .iter()
                .position(|name| name.eq_ignore_ascii_case(suffix))
                .unwrap_or(surface.qualifiers.len());
            u8::try_from(index + 1).map_err(|_| ParseError {
                message: "Operand source qualifier domain exhausted".into(),
                span: end_span,
            })?
        }
    };
    let start = tokens
        .first()
        .map_or(end_span.col_start, |token| token.span.col_start);
    let span_error = || ParseError {
        message: "Invalid operand source span".into(),
        span: end_span,
    };
    let source_len = tokens
        .last()
        .map_or(0, |token| token.span.col_end.saturating_sub(start));
    let source_len = u32::try_from(source_len).map_err(|_| span_error())?;
    let mut facets = Vec::with_capacity(tokens.len());
    for token in tokens {
        let kind: u16 = match token.kind {
            TokenKind::Comma => 4,
            TokenKind::Colon => 5,
            TokenKind::OpenBracket => 10,
            TokenKind::CloseBracket => 11,
            TokenKind::OpenBrace => 12,
            TokenKind::CloseBrace => 13,
            TokenKind::OpenParen => 14,
            TokenKind::CloseParen => 15,
            TokenKind::Operator(OperatorKind::Shl) => {
                u16::from(types::operand_surface::POSTFIX_DIRECTION)
            }
            TokenKind::Operator(OperatorKind::Shr) => {
                u16::from(types::operand_surface::SHIFT_RIGHT)
            }
            _ => 0, // Nonstructural tokens, including literal payloads, are opaque.
        };
        let begin = u32::try_from(
            token
                .span
                .col_start
                .checked_sub(start)
                .ok_or_else(span_error)?,
        )
        .map_err(|_| span_error())?;
        let end = u32::try_from(
            token
                .span
                .col_end
                .checked_sub(start)
                .ok_or_else(span_error)?,
        )
        .map_err(|_| span_error())?;
        let mut facet = [0; 20];
        facet[..2].copy_from_slice(&kind.to_be_bytes());
        facet[4..8].copy_from_slice(&begin.to_be_bytes());
        facet[8..12].copy_from_slice(&end.to_be_bytes());
        facets.push(facet);
    }
    let results = crate::operand_surface_vm::execute(
        types::operand_surface::ENTRY,
        &surface.program,
        source_len,
        &facets,
        mnemonic as u16,
        qualifier,
        operand,
        32,
        crate::execution_model::MAX_STEPS_PER_LINE,
    )
    .map_err(|error| ParseError {
        message: error.message.into(),
        span: if error.status == 5 {
            Span {
                line: end_span.line,
                col_start: start + error.offset as usize,
                col_end: start + error.offset as usize + 1,
            }
        } else {
            end_span
        },
    })?;
    let Some(result) = results.into_iter().next() else {
        return Ok(None);
    };
    if directional_only && result.flags & types::operand_surface::DIRECTION_RESULT == 0 {
        return Ok(None);
    }
    let callee = &surface.names[result.aux[0] as usize];
    let callee = format!(
        "{}{callee}",
        if result.flags & u16::from(types::operand_surface::DOTTED_CALLEE) != 0 {
            "."
        } else {
            ""
        }
    );
    Ok(Some((result, callee)))
}

/// Compatibility parser entry: run the same package recognition service, but
/// parse its original operand prefix using the independent Rust grammar.
#[allow(clippy::too_many_arguments)]
pub fn rust_directional_operand_surface(
    model: &HierarchyExecutionModel,
    cpu_id: &str,
    dialect_override: Option<&str>,
    mnemonic: Option<&str>,
    operand: usize,
    tokens: &[Token],
    end_span: Span,
    end_token_text: Option<&str>,
) -> Result<Option<Expr>, ParseError> {
    let Some(mnemonic) = mnemonic else {
        return Ok(None);
    };
    let Ok(operand) = u8::try_from(operand) else {
        return Ok(None);
    };
    if operand > 2 {
        return Ok(None);
    }
    let route = model
        .resolve_parser_vm_route_for_assembler(cpu_id, dialect_override)
        .map_err(|err| {
            crate::runtime_parse_utils::runtime_bridge_error_to_parse_error(err, end_span)
        })?;
    let Some((result, name)) = recognize_operand_surface(
        &route.operand_source,
        tokens,
        mnemonic,
        operand,
        end_span,
        true,
    )?
    else {
        return Ok(None);
    };
    let prefix = result.aux[1] as usize;
    let boundary = tokens.get(prefix).map_or(end_span, |token| token.span);
    let left = opcore::parser::Parser::parse_compat_operand_base_from_tokens(
        &tokens[..prefix],
        boundary,
        end_token_text.map(str::to_string),
    );
    if let Expr::Error(message, span) = left {
        return Err(ParseError { message, span });
    }
    let right = Expr::Number(
        result.aux[2].to_string(),
        tokens
            .get(prefix)
            .unwrap_or_else(|| tokens.last().expect("nonempty directional operand"))
            .span,
    );
    let first = opcore::expression::expr_span(&left);
    let last = opcore::expression::expr_span(&right);
    Ok(Some(Expr::Call {
        name,
        args: vec![left, right],
        span: Span {
            line: first.line,
            col_start: first.col_start,
            col_end: last.col_end,
        },
    }))
}

fn resolve_operand_family_id(
    expr_parse_ctx: &crate::vm_opasm_parse::VmExprParseContext<'_>,
    end_span: Span,
) -> Result<String, ParseError> {
    expr_parse_ctx
        .model
        .resolve_pipeline(expr_parse_ctx.cpu_id, expr_parse_ctx.dialect_override)
        .map(|resolved| resolved.family_id)
        .map_err(|err| {
            crate::runtime_parse_utils::runtime_bridge_error_to_parse_error(err, end_span)
        })
}

fn family_allows_m6800_indexed_register_postfix(family_id: &str) -> bool {
    family_id.eq_ignore_ascii_case("motorola6800")
}

fn parse_expr_slice(
    expr_parse_ctx: &crate::vm_opasm_parse::VmExprParseContext<'_>,
    tokens: &[Token],
    end_span: Span,
    end_token_text: Option<String>,
) -> Result<Expr, ParseError> {
    crate::vm_opcore::parse_expr_with_authoritative_exvm_contract_and_boundary(
        expr_parse_ctx,
        tokens,
        end_span,
        end_token_text,
        None,
    )
}

fn parse_generic_operand_wrapper(
    tokens: &[Token],
    end_span: Span,
    end_token_text: Option<String>,
    parse_inner: &mut ExprSliceParser<'_>,
) -> Option<Expr> {
    let first = tokens.first()?;
    if matches!(first.kind, TokenKind::Hash) {
        let inner = parse_inner_or_error(parse_inner, &tokens[1..], end_span, end_token_text);
        if matches!(inner, Expr::Error(_, _)) {
            return Some(inner);
        }
        let inner_span = opcore::expression::expr_span(&inner);
        return Some(Expr::Immediate(
            Box::new(inner),
            Span {
                line: first.span.line,
                col_start: first.span.col_start,
                col_end: tokens
                    .last()
                    .map(|token| token.span.col_end)
                    .unwrap_or(inner_span.col_end),
            },
        ));
    }

    if is_single_wrapped_operand(tokens, TokenKind::OpenParen, TokenKind::CloseParen) {
        if contains_top_level_comma(&tokens[1..tokens.len() - 1]) {
            let close_span = tokens[tokens.len() - 1].span;
            let elements = parse_wrapped_tuple_elements(tokens, close_span, ")", parse_inner);
            let span = Span {
                line: first.span.line,
                col_start: first.span.col_start,
                col_end: close_span.col_end,
            };
            return Some(Expr::Indirect(Box::new(Expr::Tuple(elements, span)), span));
        }
        let close_span = tokens[tokens.len() - 1].span;
        let inner = parse_inner_or_error(
            parse_inner,
            &tokens[1..tokens.len() - 1],
            close_span,
            Some(")".to_string()),
        );
        return Some(Expr::Indirect(
            Box::new(inner),
            Span {
                line: first.span.line,
                col_start: first.span.col_start,
                col_end: close_span.col_end,
            },
        ));
    }

    if is_single_wrapped_operand(tokens, TokenKind::OpenBracket, TokenKind::CloseBracket) {
        if contains_top_level_comma(&tokens[1..tokens.len() - 1]) {
            let close_span = tokens[tokens.len() - 1].span;
            let elements = parse_wrapped_tuple_elements(tokens, close_span, "]", parse_inner);
            let span = Span {
                line: first.span.line,
                col_start: first.span.col_start,
                col_end: close_span.col_end,
            };
            return Some(Expr::IndirectLong(
                Box::new(Expr::Tuple(elements, span)),
                span,
            ));
        }
        let close_span = tokens[tokens.len() - 1].span;
        let inner = parse_inner_or_error(
            parse_inner,
            &tokens[1..tokens.len() - 1],
            close_span,
            Some("]".to_string()),
        );
        return Some(Expr::IndirectLong(
            Box::new(inner),
            Span {
                line: first.span.line,
                col_start: first.span.col_start,
                col_end: close_span.col_end,
            },
        ));
    }

    None
}

fn parse_wrapped_tuple_elements(
    tokens: &[Token],
    close_span: Span,
    close_token_text: &str,
    parse_inner: &mut ExprSliceParser<'_>,
) -> Vec<Expr> {
    parse_tuple_elements(
        tokens,
        1,
        tokens.len().saturating_sub(1),
        close_span,
        close_token_text,
        parse_inner,
    )
}

fn parse_tuple_elements(
    tokens: &[Token],
    start: usize,
    end: usize,
    close_span: Span,
    close_token_text: &str,
    parse_inner: &mut ExprSliceParser<'_>,
) -> Vec<Expr> {
    split_top_level_comma_ranges(tokens, start, end)
        .into_iter()
        .map(|(start, end)| {
            let (element_end_span, element_end_token_text) = if let Some(comma) = tokens
                .get(end)
                .filter(|token| matches!(token.kind, TokenKind::Comma))
            {
                (comma.span, Some(",".to_string()))
            } else {
                (close_span, Some(close_token_text.to_string()))
            };
            if start == end {
                return Expr::Placeholder(element_end_span);
            }
            if let Some(expr) = parse_generic_operand_wrapper(
                &tokens[start..end],
                element_end_span,
                element_end_token_text.clone(),
                &mut *parse_inner,
            ) {
                return expr;
            }
            parse_inner_or_error(
                parse_inner,
                &tokens[start..end],
                element_end_span,
                element_end_token_text,
            )
        })
        .collect()
}

fn parse_inner_or_error(
    parse_inner: &mut ExprSliceParser<'_>,
    tokens: &[Token],
    end_span: Span,
    end_token_text: Option<String>,
) -> Expr {
    match parse_inner(tokens, end_span, end_token_text) {
        Ok(expr) => expr,
        Err(err) => Expr::Error(err.message, err.span),
    }
}

fn is_single_wrapped_operand(tokens: &[Token], open: TokenKind, close: TokenKind) -> bool {
    if tokens.len() < 2 || tokens.first().map(|token| &token.kind) != Some(&open) {
        return false;
    }
    if tokens.last().map(|token| &token.kind) != Some(&close) {
        return false;
    }

    let mut depth = 0i32;
    for (index, token) in tokens.iter().enumerate() {
        if token.kind == open {
            depth += 1;
        } else if token.kind == close {
            depth -= 1;
            if depth == 0 && index != tokens.len() - 1 {
                return false;
            }
            if depth < 0 {
                return false;
            }
        }
    }

    depth == 0
}

fn contains_top_level_comma(tokens: &[Token]) -> bool {
    let mut depth_paren = 0i32;
    let mut depth_bracket = 0i32;
    let mut depth_brace = 0i32;

    for token in tokens {
        if matches!(token.kind, TokenKind::Comma)
            && depth_paren == 0
            && depth_bracket == 0
            && depth_brace == 0
        {
            return true;
        }
        update_group_depths_for_token(
            &token.kind,
            &mut depth_paren,
            &mut depth_bracket,
            &mut depth_brace,
        );
    }

    false
}

fn parse_wrapped_operand_or_expr(
    expr_parse_ctx: &crate::vm_opasm_parse::VmExprParseContext<'_>,
    tokens: &[Token],
    end_span: Span,
    end_token_text: Option<String>,
) -> Result<Expr, ParseError> {
    let mut parse_inner =
        |inner_tokens: &[Token], inner_end_span: Span, inner_end_token_text: Option<String>| {
            parse_expr_slice(
                expr_parse_ctx,
                inner_tokens,
                inner_end_span,
                inner_end_token_text,
            )
        };
    if let Some(expr) =
        parse_generic_operand_wrapper(tokens, end_span, end_token_text.clone(), &mut parse_inner)
    {
        return Ok(expr);
    }

    parse_expr_slice(expr_parse_ctx, tokens, end_span, end_token_text)
}

fn parse_indexed_register_postfix_operand(tokens: &[Token]) -> Option<Expr> {
    if tokens.len() < 2 || tokens.len() > 3 {
        return None;
    }
    let (name, start_span) = match &tokens[0].kind {
        TokenKind::Register(name) | TokenKind::Identifier(name) => (name.clone(), tokens[0].span),
        _ => return None,
    };
    let plus1 = matches!(tokens[1].kind, TokenKind::Operator(OperatorKind::Plus));
    if !plus1 {
        return None;
    }
    let suffix = if tokens.len() == 3 {
        if matches!(tokens[2].kind, TokenKind::Operator(OperatorKind::Plus)) {
            "++"
        } else {
            return None;
        }
    } else {
        "+"
    };
    let end_span = tokens[tokens.len() - 1].span;
    Some(Expr::Register(
        format!("{name}{suffix}"),
        Span {
            line: start_span.line,
            col_start: start_span.col_start,
            col_end: end_span.col_end,
        },
    ))
}

pub(crate) fn update_group_depths_for_token(
    kind: &TokenKind,
    depth_paren: &mut i32,
    depth_bracket: &mut i32,
    depth_brace: &mut i32,
) {
    match kind {
        TokenKind::OpenParen => *depth_paren = depth_paren.saturating_add(1),
        TokenKind::CloseParen => *depth_paren = depth_paren.saturating_sub(1),
        TokenKind::OpenBracket => *depth_bracket = depth_bracket.saturating_add(1),
        TokenKind::CloseBracket => *depth_bracket = depth_bracket.saturating_sub(1),
        TokenKind::OpenBrace => *depth_brace = depth_brace.saturating_add(1),
        TokenKind::CloseBrace => *depth_brace = depth_brace.saturating_sub(1),
        _ => {}
    }
}

pub(crate) fn split_top_level_comma_ranges(
    tokens: &[Token],
    start: usize,
    end: usize,
) -> Vec<(usize, usize)> {
    let mut ranges = Vec::new();
    if start >= end {
        return ranges;
    }

    let mut depth_paren = 0i32;
    let mut depth_bracket = 0i32;
    let mut depth_brace = 0i32;
    let mut current_start = start;

    for (cursor, token) in tokens.iter().enumerate().take(end).skip(start) {
        update_group_depths_for_token(
            &token.kind,
            &mut depth_paren,
            &mut depth_bracket,
            &mut depth_brace,
        );
        if matches!(token.kind, TokenKind::Comma)
            && depth_paren == 0
            && depth_bracket == 0
            && depth_brace == 0
        {
            ranges.push((current_start, cursor));
            current_start = cursor.saturating_add(1);
        }
    }

    ranges.push((current_start, end));
    ranges
}

pub fn load_model_from_registry(
    registry: &registry::registry::ModuleRegistry,
) -> Result<HierarchyExecutionModel, crate::vm_core::RuntimeModelLoadError> {
    crate::vm_core::load_execution_model_from_registry(registry)
}

pub fn load_model_from_chunks(
    chunks: package::HierarchyChunks,
) -> Result<HierarchyExecutionModel, crate::vm_core::RuntimeModelLoadError> {
    crate::vm_core::load_execution_model_from_chunks(chunks)
}

pub fn load_model_from_package_bytes(
    bytes: &[u8],
) -> Result<HierarchyExecutionModel, crate::vm_core::RuntimeModelLoadError> {
    crate::vm_core::load_execution_model_from_package_bytes(bytes)
}

#[cfg(test)]
mod tests {
    use super::*;
    use opcore::tokenizer::NumberLiteral;

    fn span(col_start: usize, col_end: usize) -> Span {
        Span {
            line: 1,
            col_start,
            col_end,
        }
    }

    fn token(kind: TokenKind, col_start: usize, col_end: usize) -> Token {
        Token {
            kind,
            span: span(col_start, col_end),
        }
    }

    fn ident(name: &str, col_start: usize, col_end: usize) -> Token {
        token(TokenKind::Identifier(name.to_string()), col_start, col_end)
    }

    fn number(text: &str, col_start: usize, col_end: usize) -> Token {
        token(
            TokenKind::Number(NumberLiteral {
                text: text.to_string(),
                base: 10,
            }),
            col_start,
            col_end,
        )
    }

    fn parse_test_expr(
        tokens: &[Token],
        end_span: Span,
        end_token_text: Option<String>,
    ) -> Result<Expr, ParseError> {
        match tokens {
            [Token {
                kind: TokenKind::Identifier(name),
                span,
            }] => Ok(Expr::Identifier(name.clone(), *span)),
            [Token {
                kind: TokenKind::Number(num),
                span,
            }] => Ok(Expr::Number(num.text.clone(), *span)),
            [Token {
                kind: TokenKind::Register(name),
                span,
            }] => Ok(Expr::Register(name.clone(), *span)),
            [] => Err(ParseError {
                message: match end_token_text {
                    Some(token) => format!("Expected label or numeric constant, found: {token}"),
                    None => "Unexpected end of expression".to_string(),
                },
                span: end_span,
            }),
            [token, ..] => Err(ParseError {
                message: "Unexpected token in expression".to_string(),
                span: token.span,
            }),
        }
    }

    fn parse_wrapper(tokens: &[Token]) -> Option<Expr> {
        let mut parse_inner = parse_test_expr;
        parse_generic_operand_wrapper(tokens, span(99, 99), None, &mut parse_inner)
    }

    #[test]
    fn vm_opasm_family_gate_allows_indexed_register_postfix_only_for_motorola6800_family() {
        assert!(family_allows_m6800_indexed_register_postfix("motorola6800"));
        assert!(family_allows_m6800_indexed_register_postfix("MOTOROLA6800"));
        assert!(!family_allows_m6800_indexed_register_postfix(
            "motorola68000"
        ));
        assert!(!family_allows_m6800_indexed_register_postfix("intel8080"));
    }

    #[test]
    fn vm_opasm_generic_operand_wrapper_parses_immediate() {
        let tokens = vec![token(TokenKind::Hash, 1, 2), number("42", 2, 4)];

        let Some(Expr::Immediate(inner, wrapper_span)) = parse_wrapper(&tokens) else {
            panic!("expected immediate wrapper");
        };

        assert_eq!(wrapper_span, span(1, 4));
        assert!(matches!(*inner, Expr::Number(ref text, _) if text == "42"));
    }

    #[test]
    fn vm_opasm_generic_operand_wrapper_parses_parenthesized_indirect() {
        let tokens = vec![
            token(TokenKind::OpenParen, 1, 2),
            ident("label", 2, 7),
            token(TokenKind::CloseParen, 7, 8),
        ];

        let Some(Expr::Indirect(inner, wrapper_span)) = parse_wrapper(&tokens) else {
            panic!("expected parenthesized indirect wrapper");
        };

        assert_eq!(wrapper_span, span(1, 8));
        assert!(matches!(*inner, Expr::Identifier(ref name, _) if name == "label"));
    }

    #[test]
    fn vm_opasm_generic_operand_wrapper_parses_bracketed_indirect_long() {
        let tokens = vec![
            token(TokenKind::OpenBracket, 1, 2),
            number("4096", 2, 6),
            token(TokenKind::CloseBracket, 6, 7),
        ];

        let Some(Expr::IndirectLong(inner, wrapper_span)) = parse_wrapper(&tokens) else {
            panic!("expected bracketed indirect wrapper");
        };

        assert_eq!(wrapper_span, span(1, 7));
        assert!(matches!(*inner, Expr::Number(ref text, _) if text == "4096"));
    }

    #[test]
    fn vm_opasm_generic_operand_wrapper_parses_parenthesized_tuple_indirect() {
        let tokens = vec![
            token(TokenKind::OpenParen, 1, 2),
            ident("left", 2, 6),
            token(TokenKind::Comma, 6, 7),
            ident("right", 7, 12),
            token(TokenKind::CloseParen, 12, 13),
        ];

        let Some(Expr::Indirect(inner, wrapper_span)) = parse_wrapper(&tokens) else {
            panic!("expected parenthesized tuple indirect wrapper");
        };

        assert_eq!(wrapper_span, span(1, 13));
        let Expr::Tuple(elements, tuple_span) = *inner else {
            panic!("expected tuple inside indirect wrapper");
        };
        assert_eq!(tuple_span, span(1, 13));
        assert_eq!(elements.len(), 2);
        assert!(matches!(elements[0], Expr::Identifier(ref name, _) if name == "left"));
        assert!(matches!(elements[1], Expr::Identifier(ref name, _) if name == "right"));
    }

    #[test]
    fn vm_opasm_generic_operand_wrapper_parses_bracketed_tuple_indirect_long() {
        let tokens = vec![
            token(TokenKind::OpenBracket, 1, 2),
            ident("base", 2, 6),
            token(TokenKind::Comma, 6, 7),
            number("8", 7, 8),
            token(TokenKind::CloseBracket, 8, 9),
        ];

        let Some(Expr::IndirectLong(inner, wrapper_span)) = parse_wrapper(&tokens) else {
            panic!("expected bracketed tuple indirect wrapper");
        };

        assert_eq!(wrapper_span, span(1, 9));
        let Expr::Tuple(elements, tuple_span) = *inner else {
            panic!("expected tuple inside indirect-long wrapper");
        };
        assert_eq!(tuple_span, span(1, 9));
        assert_eq!(elements.len(), 2);
        assert!(matches!(elements[0], Expr::Identifier(ref name, _) if name == "base"));
        assert!(matches!(elements[1], Expr::Number(ref text, _) if text == "8"));
    }

    #[test]
    fn vm_opasm_generic_operand_wrapper_leaves_postfix_forms_for_later_shape_parsing() {
        let tokens = vec![
            token(TokenKind::OpenParen, 1, 2),
            ident("A0", 2, 4),
            token(TokenKind::CloseParen, 4, 5),
            token(TokenKind::Operator(OperatorKind::Plus), 5, 6),
        ];

        assert!(parse_wrapper(&tokens).is_none());
    }
}
