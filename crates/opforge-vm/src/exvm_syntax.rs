//! Bounded postfix constructor observations from the canonical EXVM parser.
//! Token spans are byte offsets into the caller's packed syntax-only view.
use super::{run_exvm_expression_parser_program_with_backend, ExvmRuntimeBackend};
use crate::vm_opcore::ExvmExecutionBudgets;
use opcore::parser::ParseError;
use opcore::tokenizer::{Span, Token, TokenKind};
use package::ExvmOperatorKind;

const EVENT_BYTES: usize = 12;
const BUILD_LIMIT: usize = 128;
#[derive(Clone)]
struct Event {
    kind: u8,
    detail: u8,
    arity: u16,
    span: Span,
    name: Option<Span>,
}
pub(super) struct Value {
    span: Span,
    name: Option<String>,
    events: Vec<Event>,
}
struct Backend {
    tokens: Vec<Token>,
    capacity: usize,
    builds: usize,
}
impl Backend {
    fn error(span: Span, message: &str) -> ParseError {
        ParseError {
            message: message.to_owned(),
            span,
        }
    }
    fn build(
        &mut self,
        kind: u8,
        detail: u8,
        children: Vec<Value>,
        span: Span,
        name: Option<Span>,
    ) -> Result<Value, ParseError> {
        self.builds += 1;
        if self.builds > BUILD_LIMIT {
            return Err(Self::error(
                span,
                "EXVM syntax construction budget exceeded",
            ));
        }
        for bound in [span.col_start, span.col_end]
            .into_iter()
            .chain(name.into_iter().flat_map(|s| [s.col_start, s.col_end]))
        {
            if bound > u16::MAX as usize {
                return Err(Self::error(
                    span,
                    "EXVM syntax span exceeds packed token domain",
                ));
            }
        }
        let event_span = children
            .iter()
            .filter_map(|value| value.events.last())
            .fold(span, |span, child| Span {
                col_start: span.col_start.min(child.span.col_start),
                col_end: span.col_end.max(child.span.col_end),
                ..span
            });
        let arity = u16::try_from(children.len())
            .map_err(|_| Self::error(span, "EXVM syntax arity overflow"))?;
        let mut events = Vec::new();
        for child in children {
            events.extend(child.events);
        }
        events.push(Event {
            kind,
            detail,
            arity,
            span: event_span,
            name,
        });
        Ok(Value {
            span,
            name: None,
            events,
        })
    }
    fn name_span(&self, span: Span, last: bool) -> Result<Span, ParseError> {
        let mut names = self.tokens.iter().filter(|t| {
            matches!(t.kind, TokenKind::Identifier(_) | TokenKind::Register(_))
                && t.span.col_start >= span.col_start
                && t.span.col_end <= span.col_end
        });
        let token = if last {
            names.next_back()
        } else {
            names.next()
        };
        token
            .map(|t| t.span)
            .ok_or_else(|| Self::error(span, "EXVM syntax metadata span missing"))
    }
}
impl ExvmRuntimeBackend for Backend {
    type Value = Value;
    type FinalOutput = Vec<u8>;
    fn build_identifier(&mut self, name: String, span: Span) -> Result<Value, ParseError> {
        let mut value = self.build(1, 0, vec![], span, None)?;
        value.name = Some(name);
        Ok(value)
    }
    fn build_register(&mut self, name: String, span: Span) -> Result<Value, ParseError> {
        let mut value = self.build(2, 0, vec![], span, None)?;
        value.name = Some(name);
        Ok(value)
    }
    fn build_number(&mut self, _: String, span: Span) -> Result<Value, ParseError> {
        self.build(3, 0, vec![], span, None)
    }
    fn build_string(&mut self, _: Vec<u8>, span: Span) -> Result<Value, ParseError> {
        self.build(4, 0, vec![], span, None)
    }
    fn build_placeholder(&mut self, span: Span) -> Result<Value, ParseError> {
        self.build(5, 0, vec![], span, None)
    }
    fn build_current_address(&mut self, span: Span) -> Result<Value, ParseError> {
        self.build(6, 0, vec![], span, None)
    }
    fn build_unary(
        &mut self,
        operator: ExvmOperatorKind,
        expr: Value,
        span: Span,
    ) -> Result<Value, ParseError> {
        self.build(7, operator as u8, vec![expr], span, None)
    }
    fn build_binary(
        &mut self,
        operator: ExvmOperatorKind,
        left: Value,
        right: Value,
        span: Span,
    ) -> Result<Value, ParseError> {
        self.build(8, operator as u8, vec![left, right], span, None)
    }
    fn build_ternary(
        &mut self,
        cond: Value,
        yes: Value,
        no: Value,
        span: Span,
    ) -> Result<Value, ParseError> {
        self.build(9, 0, vec![cond, yes, no], span, None)
    }
    fn build_range(
        &mut self,
        start: Value,
        end: Value,
        step: Option<Value>,
        inclusive: bool,
        span: Span,
    ) -> Result<Value, ParseError> {
        let detail = u8::from(inclusive) | (u8::from(step.is_some()) << 1);
        let mut children = vec![start, end];
        children.extend(step);
        self.build(10, detail, children, span, None)
    }
    fn build_list(&mut self, items: Vec<Value>, span: Span) -> Result<Value, ParseError> {
        self.build(11, 0, items, span, None)
    }
    fn build_call(&mut self, _: String, args: Vec<Value>, span: Span) -> Result<Value, ParseError> {
        let name = self.name_span(span, false)?;
        self.build(12, 0, args, span, Some(name))
    }
    fn struct_literal_type_name(&self, value: &Value) -> Option<(String, Span)> {
        value.name.clone().map(|name| (name, value.span))
    }
    fn build_struct_literal(
        &mut self,
        _: String,
        fields: Vec<(String, Value)>,
        span: Span,
    ) -> Result<Value, ParseError> {
        let name = self.name_span(span, false)?;
        // The deferred nominal leaf becomes the struct constructor, as in native.
        self.builds -= 1;
        let mut children = Vec::new();
        let mut lower = name.col_end;
        for (_, value) in fields {
            let value_span = value.events.last().unwrap().span;
            let key = self
                .tokens
                .windows(2)
                .rfind(|pair| {
                    pair[0].span.col_start >= lower
                        && pair[0].span.col_end <= value_span.col_start
                        && matches!(pair[1].kind, TokenKind::Colon)
                })
                .map(|pair| pair[0].span)
                .ok_or_else(|| Self::error(span, "EXVM syntax field span missing"))?;
            lower = value_span.col_end;
            let field_span = Span {
                col_start: key.col_start,
                ..value_span
            };
            children.push(self.build(14, 0, vec![value], field_span, Some(key))?);
        }
        self.build(13, 0, children, span, Some(name))
    }
    fn value_span(&self, value: &Value) -> Span {
        value.span
    }
    fn build_index(&mut self, base: Value, index: Value, span: Span) -> Result<Value, ParseError> {
        self.build(15, 0, vec![base, index], span, None)
    }
    fn build_member(&mut self, base: Value, _: String, span: Span) -> Result<Value, ParseError> {
        let name = self.name_span(span, true)?;
        self.build(16, 0, vec![base], span, Some(name))
    }
    fn finish_value(&mut self, value: Value) -> Result<Vec<u8>, ParseError> {
        if value.events.len() > self.capacity / EVENT_BYTES {
            return Err(Self::error(
                value.span,
                "EXVM syntax output capacity exceeded",
            ));
        }
        let mut bytes = Vec::with_capacity(value.events.len() * EVENT_BYTES);
        for event in value.events {
            bytes.extend([event.kind, event.detail]);
            bytes.extend(event.arity.to_be_bytes());
            let name = event.name.unwrap_or_default();
            for bound in [
                event.span.col_start,
                event.span.col_end,
                name.col_start,
                name.col_end,
            ] {
                bytes.extend(
                    u16::try_from(bound)
                        .map_err(|_| Self::error(event.span, "EXVM syntax span overflow"))?
                        .to_be_bytes(),
                );
            }
        }
        Ok(bytes)
    }
}

pub(crate) fn parse(
    tokens: Vec<Token>,
    end_span: Span,
    program: &[u8],
    budgets: ExvmExecutionBudgets,
    capacity: usize,
) -> Result<Vec<u8>, ParseError> {
    let mut previous = 0;
    for token in &tokens {
        if token.span.col_start < previous
            || token.span.col_start > token.span.col_end
            || token.span.col_end > u16::MAX as usize
        {
            return Err(Backend::error(
                token.span,
                "EXVM syntax token span outside packed domain",
            ));
        }
        previous = token.span.col_end;
    }
    let backend = Backend {
        tokens: tokens.clone(),
        capacity,
        builds: 0,
    };
    run_exvm_expression_parser_program_with_backend(
        tokens, end_span, None, program, budgets, backend,
    )
}
