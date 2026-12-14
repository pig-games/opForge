// SPDX-License-Identifier: GPL-3.0-or-later
//! Rust source-owner adapter for shared PRVM invocation services. Lex the source
//! once; only residual bytes of an owned keyword facet are tokenized again.
use crate::packed_statement_vm::{lower_signature, prepare_tokens, Plan};
use crate::statement_invocation::{
    decode_program, extract_head, fallback_views, prefix_match, Accumulator,
};
use opcore::macro_processor::NativeStatementExport;
use opcore::parser::{ParseError, StatementCaptureText};
use opcore::tokenizer::{Span, Token, TokenKind, Tokenizer};
use types::packed_statement::NONE;

pub struct Invocation {
    pub definition: usize,
    /// Byte range of the matched keyword, excluding any residual operand.
    pub keyword: std::ops::Range<usize>,
    pub label: Option<String>,
    pub captures: Vec<StatementCaptureText>,
}
fn token(lexer: &mut Tokenizer<'_>) -> Result<Token, ParseError> {
    lexer.next_token().map_err(|err| ParseError {
        message: err.message,
        span: err.span,
    })
}
pub fn select_source(
    program: &[u8],
    source: &str,
    line: u32,
    definitions: &[NativeStatementExport],
) -> Result<Option<Invocation>, ParseError> {
    if definitions.is_empty() {
        return Ok(None);
    }
    let mut lexer = Tokenizer::new(source, line);
    // Nonstatement prefixes remain the surrounding source owner's responsibility.
    let Ok(first) = token(&mut lexer) else {
        return Ok(None);
    };
    if !matches!(
        first.kind,
        TokenKind::Identifier(_) | TokenKind::Register(_)
    ) {
        return Ok(None);
    }
    let mut head_tokens = vec![first];
    if head_tokens[0].span.col_start == 1
        || source.as_bytes().get(head_tokens[0].span.col_end - 1) == Some(&b':')
    {
        let next = token(&mut lexer)?;
        let colon = matches!(next.kind, TokenKind::Colon)
            && next.span.col_start == head_tokens[0].span.col_end;
        head_tokens.push(next);
        if colon {
            head_tokens.push(token(&mut lexer)?);
        }
        if !matches!(
            head_tokens.last().unwrap().kind,
            TokenKind::Identifier(_) | TokenKind::Register(_)
        ) {
            return Ok(None);
        }
    }
    let diagnostic = head_tokens[0].span;
    let policy = decode_program(program, diagnostic)?;
    let (heads, head_arena) = prepare_tokens(&head_tokens);
    let Some(mut routing) = extract_head(&policy, &heads, &head_arena, diagnostic)? else {
        return Ok(None);
    };
    let head = &heads[routing.head_token as usize];
    let spelling = &head_arena
        [head.literal_offset as usize..(head.literal_offset + head.literal_bytes) as usize];
    let mut tail_definition = None;
    let mut capture_label = false;
    let mut matches = 0;
    for definition in definitions {
        let key = definition.keyword().as_bytes();
        if prefix_match(&policy, spelling, key, diagnostic)? {
            if key.len() > routing.prefix_bytes as usize {
                routing.prefix_bytes = key.len() as u32;
                matches = 0;
                tail_definition = None;
                capture_label = false;
            }
            if key.len() == routing.prefix_bytes as usize {
                matches += 1;
                capture_label |= definition.captures_label();
                if let Some(kind) = definition.tail() {
                    tail_definition = Some((definition, kind));
                }
            }
        }
    }
    if routing.prefix_bytes == 0 {
        return Ok(None);
    }
    if capture_label && (routing.label_token == NONE || matches != 1) {
        return Err(ParseError {
            message: "Expected a unique statement with an invocation label".into(),
            span: diagnostic,
        });
    }
    let residual = &spelling[routing.prefix_bytes as usize..];
    let mut suffix = Tokenizer::new(std::str::from_utf8(residual).unwrap(), line);
    let mut arguments = Vec::new();
    if capture_label {
        if !residual.is_empty() {
            return Ok(None);
        }
        arguments.push(head_tokens[routing.label_token as usize].clone());
    }
    loop {
        let next = token(&mut suffix)?;
        if matches!(next.kind, TokenKind::End) {
            break;
        }
        arguments.push(next);
    }
    // Translate retained tail columns to the reference matcher coordinate space:
    // its input historically began at the residual keyword's first byte.
    let origin =
        head_tokens[routing.head_token as usize].span.col_start + routing.prefix_bytes as usize - 1;
    if let Some((definition, kind)) = tail_definition {
        let error = |message: String| ParseError {
            message,
            span: head_tokens[routing.head_token as usize].span,
        };
        if matches != 1 {
            return Err(error(
                "A statement with a list or expression tail cannot share an overloaded keyword"
                    .into(),
            ));
        }
        if !residual.is_empty() {
            return Ok(None);
        }
        // Each validated prefix pair consumes one scalar token and one comma.
        let mut start = origin;
        for _ in (1 + usize::from(capture_label))..definition.signature().atoms().len() {
            let mut next = token(&mut lexer)?;
            if next.kind == TokenKind::End {
                return Err(error("Missing statement argument".into()));
            }
            start = next.span.col_end - 1;
            next.span.col_start -= origin;
            next.span.col_end -= origin;
            arguments.push(next);
        }
        let tail = opcore::text_utils::split_comment(&source[start..]).0;
        let raw = kind.bind(tail, line).map_err(|why| {
            let expected = match kind {
                opcore::macro_processor::StatementTail::Expr => "a scalar expression",
                _ => "a valid list",
            };
            error(format!(
                "{} requires {expected}: {why}",
                definition.declared_keyword()
            ))
        })?;
        arguments.push(Token {
            span: Span {
                line,
                col_start: start - origin + 1,
                col_end: start - origin + tail.len() + 1,
            },
            kind: TokenKind::String(opcore::tokenizer::StringLiteral {
                bytes: raw.as_bytes().to_vec(),
                raw,
            }),
        });
    } else {
        loop {
            let mut next = token(&mut lexer).map_err(|mut error| {
                error.span.col_start = error.span.col_start.saturating_sub(origin);
                error.span.col_end = error.span.col_end.saturating_sub(origin);
                error
            })?;
            if matches!(next.kind, TokenKind::End) {
                break;
            }
            next.span.col_start -= origin;
            next.span.col_end -= origin;
            arguments.push(next);
        }
    }
    let (views, arena) = prepare_tokens(&arguments);
    let span = arguments.first().map_or(
        Span {
            line: 0,
            col_start: 0,
            col_end: 0,
        },
        |token| token.span,
    );
    let run_pass = |pass_views: &[_]| {
        let mut accumulator = Accumulator::new(program, pass_views, &arena, span)?;
        for (index, definition) in definitions.iter().enumerate() {
            let key = definition.keyword().as_bytes();
            if key.len() != routing.prefix_bytes as usize
                || !prefix_match(&policy, spelling, key, diagnostic)?
            {
                continue;
            }
            let plan = definition.signature().prepared_plan().map_or_else(
                || lower_signature(definition.signature()),
                |plan| Plan(plan.clone()),
            );
            accumulator.offer(&plan, index as u32, index as u32)?;
        }
        accumulator.finish()
    };
    let mut selected = run_pass(&views)?;
    let fallback = if selected.is_none() && tail_definition.is_none() {
        let fallback = fallback_views(&policy, &views, &arena, span)?;
        selected = run_pass(&fallback)?.map(|mut selected| {
            selected.used_fallback = true;
            selected
        });
        fallback
    } else {
        Vec::new()
    };
    let Some(selected) = selected else {
        if tail_definition.is_some() || capture_label {
            return Err(ParseError {
                message: "Invalid statement arguments".into(),
                span: diagnostic,
            });
        }
        return Ok(None);
    };
    let selected_views = if selected.used_fallback {
        &fallback
    } else {
        &views
    };
    let definition = &definitions[selected.plan_id as usize];
    let plan = definition.signature().prepared_plan().map_or_else(
        || lower_signature(definition.signature()),
        |plan| Plan(plan.clone()),
    );
    let captures = selected
        .captures
        .iter()
        .map(|capture| {
            let view = &selected_views[capture.token_index as usize];
            StatementCaptureText {
                name: String::from_utf8_lossy(
                    &plan.0[capture.name_offset as usize
                        ..(capture.name_offset + capture.name_bytes) as usize],
                )
                .into_owned(),
                text: String::from_utf8_lossy(
                    &arena[view.literal_offset as usize
                        ..(view.literal_offset + view.literal_bytes) as usize],
                )
                .into_owned(),
            }
        })
        .collect();
    let label = (routing.label_token != NONE)
        .then(|| head_tokens[routing.label_token as usize].to_literal_text());
    Ok(Some(Invocation {
        definition: selected.template_id as usize,
        keyword: origin - routing.prefix_bytes as usize..origin,
        label,
        captures,
    }))
}
