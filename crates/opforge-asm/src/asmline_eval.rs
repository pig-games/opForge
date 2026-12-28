// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Expression evaluation and error helpers for `AsmLine`.
//!
//! Houses `eval_expr_ast`, the failure/diagnostic helpers, and
//! the `AssemblerContext` trait implementation.

use super::*;
use std::collections::HashMap;
use types::asm_value::{AsmValue, AsmValueError, StructDef, StructInstance};

// Resolve precedence and visibility once, without copying a value just
// to decide whether evaluation needs the typed expression VM.
enum ValueBinding<'a> {
    Loop(i64),
    Value(&'a AsmValue),
    Struct(&'a StructDef),
    Entry(&'a SymbolTableEntry),
}

impl ValueBinding<'_> {
    fn into_value(self, line: &AsmLine<'_>) -> AsmValue {
        match self {
            Self::Loop(value) => AsmValue::Scalar(value),
            Self::Value(value) => value.clone(),
            Self::Struct(def) => AsmValue::Struct(def.clone()),
            Self::Entry(entry) => line.scalar_from_entry(entry),
        }
    }
}

impl<'a> AsmLine<'a> {
    fn apply_signed_binary_op(
        &self,
        op: BinaryOp,
        left: i64,
        right: i64,
        span: Span,
    ) -> Result<i64, AstEvalError> {
        if matches!(op, BinaryOp::Divide | BinaryOp::Mod) && right == 0 {
            return Err(AstEvalError::expression("Divide by zero", span));
        }
        if op == BinaryOp::Power && !(0..=63).contains(&right) {
            return Err(AstEvalError::expression(
                "Exponent out of range for integer power",
                span,
            ));
        }
        opcore::expr::apply_binary(op, left, right, span)
            .map_err(|error| AstEvalError::expression(error.message, error.span.unwrap_or(span)))
    }

    pub(super) fn apply_scalar_assignment_op(
        &self,
        op: AssignOp,
        left: i64,
        right: i64,
        span: Span,
    ) -> Result<i64, AstEvalError> {
        opcore::expression::apply_scalar_assignment_op(op, left, right, span)
    }

    /// Evaluate a value with undefined-symbol errors instead of pass-one
    /// forward-reference placeholders. Preparation callers must supply only
    /// compile-time bindings and reject address-dependent expressions.
    pub fn eval_value_ast_requiring_defined_symbols(
        &mut self,
        expr: &Expr,
    ) -> Result<AsmValue, AstEvalError> {
        let saved_requirement = self.require_defined_symbols;
        self.require_defined_symbols = true;
        let result = self.eval_value_ast(expr);
        self.require_defined_symbols = saved_requirement;
        result
    }

    pub fn eval_scalar_ast_requiring_defined_symbols(
        &mut self,
        expr: &Expr,
    ) -> Result<i64, AstEvalError> {
        let saved_requirement = self.require_defined_symbols;
        self.require_defined_symbols = true;
        let result = self.eval_expr_for_signed_scalar_context(expr);
        self.require_defined_symbols = saved_requirement;
        result
    }

    pub(super) fn eval_match_value_ast(&self, expr: &Expr) -> Result<MatchValue, AstEvalError> {
        match self.eval_value_ast(expr) {
            Ok(AsmValue::String(bytes)) => {
                let scalar = self
                    .eval_string_leaf_for_vm_bridge(&bytes, expr_span(expr))
                    .ok()
                    .map(|value| value as u32);
                Ok(MatchValue::String { bytes, scalar })
            }
            Ok(AsmValue::Scalar(value)) => {
                self.reject_hunk_import_in_scalar_context(expr)?;
                Ok(MatchValue::Scalar(value as u32))
            }
            _ => self
                .eval_expr_for_scalar_context(expr)
                .map(MatchValue::Scalar),
        }
    }

    pub fn eval_match_value_ast_requiring_defined_symbols(
        &mut self,
        expr: &Expr,
    ) -> Result<MatchValue, AstEvalError> {
        let saved_requirement = self.require_defined_symbols;
        self.require_defined_symbols = true;
        let result = self.eval_match_value_ast(expr);
        self.require_defined_symbols = saved_requirement;
        result
    }

    pub fn eval_value_ast(&self, expr: &Expr) -> Result<AsmValue, AstEvalError> {
        // A skipped declaration behind an unresolved guard may replace this
        // shorter owner. Initial layout uses the same unavailable scalar as a
        // forward symbol; strict evaluation and final emission must resolve it.
        if let Some((name, span)) = self.find_private_symbol_in_expr(expr) {
            return Err(ast_eval_from_asm_error(self.visibility_error(&name), span));
        }
        if self.pass == 1 && !self.require_defined_symbols && self.member_binding_is_deferred(expr)
        {
            return Ok(AsmValue::Scalar(0));
        }
        if self.expression_uses_typed_value(expr) || matches!(expr, Expr::List(_, _)) {
            if let Some(result) = self.eval_shared_value(expr) {
                return result;
            }
        }
        match expr {
            Expr::Identifier(name, span) | Expr::Register(name, span) => {
                if let Some(value) = self
                    .resolve_symbol_value(name)
                    .map_err(|err| ast_eval_from_asm_error(err, *span))?
                {
                    return Ok(value);
                }
                self.eval_expr_for_signed_scalar_context(expr)
                    .map(AsmValue::Scalar)
            }
            Expr::List(items, _span) => {
                let mut values = Vec::with_capacity(items.len());
                for item in items {
                    let value = self.eval_expr_for_signed_scalar_context(item)?;
                    values.push(value);
                }
                Ok(AsmValue::List(values))
            }
            Expr::Range {
                start,
                end,
                step,
                inclusive,
                span,
            } => {
                let start = self.eval_expr_for_signed_scalar_context(start)?;
                let end = self.eval_expr_for_signed_scalar_context(end)?;
                let step = match step {
                    Some(step_expr) => Some(self.eval_expr_for_signed_scalar_context(step_expr)?),
                    None => None,
                };
                AsmValue::try_range(start, end, *inclusive, step).map_err(|err| {
                    let message = match err {
                        AsmValueError::ZeroStep => "range step must be non-zero".to_string(),
                        AsmValueError::DirectionMismatch { .. } => {
                            "range step direction conflicts with start..end".to_string()
                        }
                        AsmValueError::EndOverflow => {
                            "range end overflows supported integer range".to_string()
                        }
                    };
                    AstEvalError::expression(message, *span)
                })
            }
            Expr::Index { base, index, span } => {
                let value = self.eval_value_ast(base)?;
                let index_value = self.eval_expr_for_signed_scalar_context(index)?;
                if index_value < 0 {
                    return Err(AstEvalError::expression("Index cannot be negative", *span));
                }
                let index_usize = usize::try_from(index_value)
                    .map_err(|_| AstEvalError::expression("Index out of range", *span))?;
                match value.get_value(index_usize) {
                    Some(element) => Ok(element),
                    None => Err(AstEvalError::expression("Index out of bounds", *span)),
                }
            }
            Expr::StructLiteral {
                type_name,
                fields,
                span,
            } => {
                let def = self.resolve_struct_def_for_literal(type_name, *span)?;
                let mut values: HashMap<String, i64> = HashMap::new();

                for (field_name, field_expr) in fields {
                    let resolved_field = match def
                        .fields
                        .iter()
                        .find(|candidate| candidate.name.eq_ignore_ascii_case(field_name))
                    {
                        Some(field) => field.name.clone(),
                        None => {
                            return Err(AstEvalError::expression(
                                format!(
                                    "unknown field '{}' in struct literal for '{}'",
                                    field_name, def.name
                                ),
                                *span,
                            ))
                        }
                    };
                    let field_key = resolved_field.to_ascii_uppercase();
                    if values.contains_key(&field_key) {
                        return Err(AstEvalError::expression(
                            format!(
                                "duplicate field '{}' in struct literal for '{}'",
                                resolved_field, def.name
                            ),
                            *span,
                        ));
                    }
                    let field_value = self.eval_expr_for_signed_scalar_context(field_expr)?;
                    values.insert(field_key, field_value);
                }

                for required in &def.fields {
                    let required_key = required.name.to_ascii_uppercase();
                    if !values.contains_key(&required_key) {
                        return Err(AstEvalError::expression(
                            format!(
                                "missing required field '{}' in struct literal for '{}'",
                                required.name, def.name
                            ),
                            *span,
                        ));
                    }
                }

                Ok(AsmValue::StructInstance(StructInstance {
                    type_name: def.name,
                    fields: values,
                }))
            }
            Expr::Member { base, field, span } => {
                if let Expr::Identifier(name, name_span) | Expr::Register(name, name_span) = &**base
                {
                    if self.lookup_loop_var(name).is_some() {
                        return Err(AstEvalError::expression(
                            "Member expression requires struct base value",
                            *span,
                        ));
                    }
                    if let Some(value) = self.resolve_scoped_value(name) {
                        if let Some(field_value) = value.field_value(field) {
                            return Ok(AsmValue::Scalar(field_value));
                        }
                        if let AsmValue::StructInstance(instance) = value {
                            return Err(AstEvalError::expression(
                                format!("struct '{}' has no field '{}'", instance.type_name, field),
                                *span,
                            ));
                        }
                    }

                    let entry = self
                        .resolve_scoped_entry(name)
                        .map_err(|err| ast_eval_from_asm_error(err, *name_span))?;
                    let scoped_name = entry.map_or(name.as_str(), |entry| entry.name.as_str());
                    if let Some(def) = self.lookup_struct_def(scoped_name) {
                        if let Some(offset) = def
                            .fields
                            .iter()
                            .find(|candidate| candidate.name.eq_ignore_ascii_case(field.as_str()))
                            .map(|candidate| candidate.offset)
                        {
                            return Ok(AsmValue::Scalar(i64::from(offset)));
                        }
                        return Err(AstEvalError::expression(
                            format!("struct '{}' has no field '{}'", def.name, field),
                            *span,
                        ));
                    }
                    return Err(AstEvalError::expression(
                        format!("no struct type associated with '{name}' for field access"),
                        *span,
                    ));
                }

                let base_value = self.eval_value_ast(base)?;
                if let Some(value) = base_value.field_value_typed(field) {
                    return Ok(value.clone());
                }
                match base_value {
                    AsmValue::Struct(def) => {
                        if let Some(offset) = def
                            .fields
                            .iter()
                            .find(|candidate| candidate.name.eq_ignore_ascii_case(field.as_str()))
                            .map(|candidate| candidate.offset)
                        {
                            Ok(AsmValue::Scalar(i64::from(offset)))
                        } else {
                            Err(AstEvalError::expression(
                                format!("struct '{}' has no field '{}'", def.name, field),
                                *span,
                            ))
                        }
                    }
                    AsmValue::StructInstance(instance) => {
                        if let Some(value) = instance.fields.get(&field.to_ascii_uppercase()) {
                            Ok(AsmValue::Scalar(*value))
                        } else {
                            Err(AstEvalError::expression(
                                format!("struct '{}' has no field '{}'", instance.type_name, field),
                                *span,
                            ))
                        }
                    }
                    _ => Err(AstEvalError::expression(
                        "Member expression requires struct base value",
                        *span,
                    )),
                }
            }
            Expr::Call { name, args, span } => {
                if name.eq_ignore_ascii_case(".declared") {
                    let [Expr::Identifier(symbol, _) | Expr::Register(symbol, _)] = args.as_slice()
                    else {
                        return Err(AstEvalError::expression(
                            ".declared() expects one plain name",
                            *span,
                        ));
                    };
                    if symbol.contains('.') {
                        return Err(AstEvalError::expression(
                            ".declared() expects a module-local name",
                            *span,
                        ));
                    }
                    // Previous-pass values must never make a forward definition visible.
                    if let Some(resources) = self.source_resources() {
                        resources.borrow().needs_declaration_order.set(true);
                    }
                    let scope = &self.symbol_scope;
                    let prefix = scope.scope_stack.prefix(scope.module_scope_depth);
                    let full = if prefix.is_empty() {
                        symbol.clone()
                    } else {
                        format!("{prefix}.{symbol}")
                    };
                    let found = self
                        .declaration_block_owners
                        .contains_key(&full.to_ascii_uppercase());
                    return Ok(AsmValue::Scalar(i64::from(found)));
                }
                if name.eq_ignore_ascii_case(".split") {
                    return self.eval_split(args, *span);
                }
                if !name.eq_ignore_ascii_case(".len") {
                    return Err(AstEvalError::expression(
                        "Unknown compile-time function call",
                        *span,
                    ));
                }
                if args.len() != 1 {
                    return Err(AstEvalError::expression(
                        ".len() expects exactly one argument",
                        *span,
                    ));
                }
                let value = self.eval_value_ast(&args[0])?;
                if let AsmValue::Struct(def) = &value {
                    return Ok(AsmValue::Scalar(i64::from(def.size)));
                }
                match value.len() {
                    Some(length) => Ok(AsmValue::Scalar(i64::try_from(length).unwrap_or(i64::MAX))),
                    None => Err(AstEvalError::expression(
                        ".len() expects a string, range, list or struct type",
                        *span,
                    )),
                }
            }
            Expr::Error(message, span) => Err(AstEvalError::expression(message, *span)),
            Expr::Placeholder(span) => Err(AstEvalError::expression(
                "Placeholder cannot be evaluated as scalar expression",
                *span,
            )),
            Expr::Indirect(inner, _) | Expr::IndirectLong(inner, _) | Expr::Immediate(inner, _) => {
                self.eval_value_ast(inner)
            }
            Expr::Tuple(_, span) => Err(AstEvalError::expression(
                "Tuple cannot be evaluated as expression",
                *span,
            )),
            Expr::Ternary {
                cond,
                then_expr,
                else_expr,
                ..
            } => {
                let cond_val = self.eval_expr_for_signed_scalar_context(cond)?;
                if cond_val != 0 {
                    self.eval_value_ast(then_expr)
                } else {
                    self.eval_value_ast(else_expr)
                }
            }
            Expr::String(bytes, _) => Ok(AsmValue::String(bytes.clone())),
            Expr::Binary { .. } | Expr::Number(_, _) | Expr::Unary { .. } | Expr::Dollar(_) => self
                .eval_expr_for_signed_scalar_context(expr)
                .map(AsmValue::Scalar),
        }
    }

    fn eval_split(&self, args: &[Expr], span: Span) -> Result<AsmValue, AstEvalError> {
        let [text, separator] = args else {
            return Err(AstEvalError::expression(
                ".split() expects exactly two arguments",
                span,
            ));
        };
        let text = self.eval_value_ast(text)?;
        let separator = self.eval_value_ast(separator)?;
        let (AsmValue::String(text), AsmValue::String(separator)) = (text, separator) else {
            return Err(AstEvalError::expression(
                ".split() expects two string arguments",
                span,
            ));
        };
        let parts = opcore::expr_vm::split_string(&text, &separator)
            .map_err(|message| AstEvalError::expression(message, span))?;
        let limit = opcore::expr_vm::PortableExprTypedBudgets::default().max_shape_items;
        let mut values = Vec::new();
        for part in parts {
            if values.len() == limit {
                return Err(AstEvalError::expression(
                    ".split() result exceeds list limit",
                    span,
                ));
            }
            values.push(AsmValue::String(part.to_vec()));
        }
        Ok(AsmValue::Values(values))
    }

    fn lookup_struct_def(&self, name: &str) -> Option<&StructDef> {
        self.struct_table
            .get(name)
            .or_else(|| match self.lookup_value_symbol(name) {
                Some(AsmValue::Struct(def)) => Some(def),
                _ => None,
            })
    }

    pub(super) fn resolve_struct_def_for_literal(
        &self,
        type_name: &str,
        span: Span,
    ) -> Result<StructDef, AstEvalError> {
        if let Some(AsmValue::Struct(def)) = self.resolve_scoped_value(type_name) {
            return Ok(def.clone());
        }
        let entry = self
            .resolve_scoped_entry(type_name)
            .map_err(|err| ast_eval_from_asm_error(err, span))?;
        let scoped_name = entry.map_or(type_name, |entry| entry.name.as_str());
        self.lookup_struct_def(scoped_name).cloned().ok_or_else(|| {
            AstEvalError::expression(
                format!("unknown struct type '{type_name}' for struct literal"),
                span,
            )
        })
    }

    fn resolve_value_binding(&self, name: &str) -> Result<Option<ValueBinding<'_>>, AsmError> {
        if let Some(value) = self.lookup_loop_var(name) {
            return Ok(Some(ValueBinding::Loop(value)));
        }
        if let Some(value) = self.resolve_scoped_value(name) {
            return Ok(Some(ValueBinding::Value(value)));
        }
        let Some(entry) = self.resolve_scoped_entry(name)? else {
            return Ok(None);
        };
        Ok(Some(match self.lookup_struct_def(&entry.name) {
            Some(def) => ValueBinding::Struct(def),
            None => ValueBinding::Entry(entry),
        }))
    }

    pub(super) fn symbol_uses_typed_value(&self, name: &str) -> bool {
        match self.resolve_value_binding(name) {
            Ok(Some(ValueBinding::Value(
                AsmValue::Record { .. }
                | AsmValue::Values(_)
                | AsmValue::String(_)
                | AsmValue::RelocatableScalar { .. },
            ))) => return true,
            Ok(Some(ValueBinding::Entry(entry))) => {
                if self.entry_uses_typed_value(&entry.name) {
                    return true;
                }
                // A visible binding for the complete name wins over any
                // shorter dotted prefix. Only an attached value could
                // make that same owner a record.
                if !name.contains('.') || self.lookup_value_symbol(&entry.name).is_none() {
                    return false;
                }
            }
            _ => {}
        }
        self.record_member_expression(name).is_some()
    }

    fn resolve_symbol_value(&self, name: &str) -> Result<Option<AsmValue>, AsmError> {
        if let Some(binding) = self.resolve_value_binding(name)? {
            return Ok(Some(binding.into_value(self)));
        }
        if let Some(def) = self.lookup_struct_def(name) {
            return Ok(Some(AsmValue::Struct(def.clone())));
        }
        if let Some(value) = self.eval_record_member_name(name) {
            return Ok(value.ok());
        }
        Ok(self
            .eval_dotted_identifier_scalar(name, Span::default())
            .and_then(Result::ok)
            .map(AsmValue::Scalar))
    }

    fn resolve_member_base_value(
        &self,
        name: &str,
        span: Span,
    ) -> Result<Option<AsmValue>, AstEvalError> {
        let binding = self
            .resolve_value_binding(name)
            .map_err(|err| ast_eval_from_asm_error(err, span))?;
        Ok(match binding {
            Some(ValueBinding::Entry(_)) | None => None,
            Some(binding) => Some(binding.into_value(self)),
        })
    }

    fn eval_dotted_identifier_scalar(
        &self,
        name: &str,
        span: Span,
    ) -> Option<Result<i64, AstEvalError>> {
        if !name.contains('.') || name.split('.').any(str::is_empty) {
            return None;
        }

        // Try the longest possible owner first without rebuilding its name.
        for (split, _) in name.rmatch_indices('.') {
            let (base, fields) = name.split_at(split);
            let base_value = match self.resolve_member_base_value(base, span) {
                Ok(Some(value)) => value,
                Ok(None) => continue,
                Err(err) => return Some(Err(err)),
            };

            let mut current = base_value;
            for field in fields[1..].split('.') {
                current = match current {
                    AsmValue::Struct(def) => {
                        if let Some(offset) = def
                            .fields
                            .iter()
                            .find(|candidate| candidate.name.eq_ignore_ascii_case(field))
                            .map(|candidate| candidate.offset)
                        {
                            AsmValue::Scalar(i64::from(offset))
                        } else {
                            return Some(Err(AstEvalError::expression(
                                format!("struct '{}' has no field '{}'", def.name, field),
                                span,
                            )));
                        }
                    }
                    AsmValue::StructInstance(instance) => {
                        if let Some(value) = instance.fields.get(&field.to_ascii_uppercase()) {
                            AsmValue::Scalar(*value)
                        } else {
                            return Some(Err(AstEvalError::expression(
                                format!("struct '{}' has no field '{}'", instance.type_name, field),
                                span,
                            )));
                        }
                    }
                    _ => {
                        return Some(Err(AstEvalError::expression(
                            "Member expression requires struct base value",
                            span,
                        )))
                    }
                };
            }

            return match current {
                AsmValue::Scalar(value) => Some(Ok(value)),
                _ => Some(Err(AstEvalError::expression(
                    "Member expression requires struct base value",
                    span,
                ))),
            };
        }

        None
    }

    pub fn eval_expr_ast(&self, expr: &Expr) -> Result<u32, AstEvalError> {
        self.eval_signed_host_expr(expr).map(|value| value as u32)
    }

    // One semantic walk; address/data callers narrow through eval_expr_ast.
    fn eval_signed_host_expr(&self, expr: &Expr) -> Result<i64, AstEvalError> {
        self.eval_signed_host_term(expr, true)
    }

    fn eval_signed_host_term(&self, expr: &Expr, standalone: bool) -> Result<i64, AstEvalError> {
        if HOST_EXPR_EVAL_FAILPOINT.with(|flag| flag.get()) {
            return Err(AstEvalError::expression(
                "host expression evaluator failpoint",
                expr_span(expr),
            ));
        }

        match expr {
            Expr::Error(message, span) => Err(AstEvalError::expression(message, *span)),
            Expr::Number(text, span) => match parse_number_text(text, *span) {
                Ok(value) => Ok(i64::from(value)),
                Err(error) => opcore::expr::parse_number(text).ok_or(error),
            },
            Expr::Identifier(name, span) | Expr::Register(name, span) => self
                .eval_symbol_leaf_for_vm_bridge(name, *span, standalone)
                .map_err(|message| AstEvalError::expression(message, *span)),
            Expr::List(_, span) => Err(AstEvalError::expression(
                "List cannot be evaluated as scalar expression",
                *span,
            )),
            Expr::Index { .. }
            | Expr::Member { .. }
            | Expr::StructLiteral { .. }
            | Expr::Call { .. } => {
                let value = self.eval_value_ast(expr)?;
                match value {
                    AsmValue::String(bytes) => self
                        .eval_string_leaf_for_vm_bridge(&bytes, expr_span(expr))
                        .map_err(|message| AstEvalError::expression(message, expr_span(expr))),
                    AsmValue::Scalar(value) | AsmValue::RelocatableScalar { value, .. } => {
                        Ok(value)
                    }
                    AsmValue::Record { scalar, .. } => scalar.as_scalar().ok_or_else(|| {
                        AstEvalError::expression("record has no scalar projection", expr_span(expr))
                    }),
                    AsmValue::List(_) | AsmValue::Values(_) => Err(AstEvalError::expression(
                        "List cannot be evaluated as scalar expression",
                        expr_span(expr),
                    )),
                    AsmValue::Range { .. } => Err(AstEvalError::expression(
                        "Range cannot be evaluated as scalar expression",
                        expr_span(expr),
                    )),
                    AsmValue::Struct(_) => Err(AstEvalError::expression(
                        "Struct cannot be evaluated as scalar expression",
                        expr_span(expr),
                    )),
                    AsmValue::StructInstance(_) => Err(AstEvalError::expression(
                        "Struct instance cannot be evaluated as scalar expression",
                        expr_span(expr),
                    )),
                }
            }
            Expr::Placeholder(span) => Err(AstEvalError::expression(
                "Placeholder cannot be evaluated as scalar expression",
                *span,
            )),
            Expr::Indirect(inner, _) | Expr::IndirectLong(inner, _) | Expr::Immediate(inner, _) => {
                self.eval_signed_host_term(inner, standalone)
            }
            Expr::Tuple(_, span) => Err(AstEvalError::expression(
                "Tuple cannot be evaluated as expression",
                *span,
            )),
            Expr::Range { span, .. } => Err(AstEvalError::expression(
                "Range cannot be evaluated as scalar expression",
                *span,
            )),
            Expr::Dollar(_span) => Ok(i64::from(self.start_addr)),
            Expr::String(bytes, span) => {
                let encoded_bytes = self.encode_text_bytes(
                    bytes,
                    *span,
                    "String expression",
                    AsmErrorKind::Expression,
                )?;
                if encoded_bytes.len() == 1 {
                    Ok(i64::from(encoded_bytes[0]))
                } else if encoded_bytes.len() == 2 {
                    Ok(((i64::from(encoded_bytes[0])) << 8) | (i64::from(encoded_bytes[1])))
                } else {
                    Err(AstEvalError::expression(
                        "Multi-character string not allowed in expression.",
                        *span,
                    ))
                }
            }
            Expr::Ternary {
                cond,
                then_expr,
                else_expr,
                ..
            } => {
                let cond_val = self.eval_signed_host_term(cond, false)?;
                if cond_val != 0 {
                    self.eval_signed_host_term(then_expr, false)
                } else {
                    self.eval_signed_host_term(else_expr, false)
                }
            }
            Expr::Unary { op, expr, span: _ } => {
                let inner = self.eval_signed_host_term(expr, false)?;
                opcore::expr::apply_unary(*op, inner, expr_span(expr))
                    .map_err(|error| AstEvalError::expression(error.message, expr_span(expr)))
            }
            Expr::Binary {
                op,
                left,
                right,
                span,
            } => {
                if matches!(op, BinaryOp::Eq | BinaryOp::Ne) {
                    if let Some(equal) = self.compare_string_values(left, right) {
                        return Ok(i64::from(equal == (*op == BinaryOp::Eq)));
                    }
                }
                let left_val = self.eval_signed_host_term(left, false)?;
                let right_val = self.eval_signed_host_term(right, false)?;
                self.apply_signed_binary_op(
                    *op,
                    left_val,
                    right_val,
                    self.line_end_span.unwrap_or(*span),
                )
            }
        }
    }

    fn compare_string_values(&self, left: &Expr, right: &Expr) -> Option<bool> {
        let AsmValue::String(left) = self.eval_value_ast(left).ok()? else {
            return None;
        };
        let AsmValue::String(right) = self.eval_value_ast(right).ok()? else {
            return None;
        };
        Some(left == right)
    }

    pub fn failure_at_span(
        &mut self,
        status: LineStatus,
        kind: AsmErrorKind,
        msg: &str,
        param: Option<&str>,
        span: Span,
    ) -> LineStatus {
        self.failure_at(status, kind, msg, param, Some(span.col_start))
    }

    pub fn failure(
        &mut self,
        status: LineStatus,
        kind: AsmErrorKind,
        msg: &str,
        param: Option<&str>,
    ) -> LineStatus {
        let column = self.line_end_span.map(|span| span.col_start);
        self.failure_at(status, kind, msg, param, column)
    }

    pub fn set_failure_core(
        &mut self,
        status: LineStatus,
        kind: AsmErrorKind,
        msg: &str,
        param: Option<&str>,
        column: Option<usize>,
    ) -> LineStatus {
        self.diagnostics.last_error = Some(AsmError::new(kind, msg, param));
        self.diagnostics.last_error_column = column;
        status
    }

    pub fn failure_at(
        &mut self,
        status: LineStatus,
        kind: AsmErrorKind,
        msg: &str,
        param: Option<&str>,
        column: Option<usize>,
    ) -> LineStatus {
        let status = self.set_failure_core(status, kind, msg, param, column);
        self.diagnostics.last_error_help = None;
        self.diagnostics.last_error_fixits.clear();
        status
    }
}

/// Implement AssemblerContext for AsmLine to provide expression evaluation
/// and symbol lookup to family and CPU handlers.
impl<'a> AssemblerContext for AsmLine<'a> {
    fn eval_expr(&self, expr: &Expr) -> Result<i64, String> {
        if Self::expr_requires_host_eval(expr) {
            return self
                .eval_signed_host_expr(expr)
                .map_err(|e| e.error.message().to_string());
        }

        if let Expr::String(bytes, span) = expr {
            return self.eval_string_leaf_for_vm_bridge(bytes, *span);
        }

        if let Expr::Identifier(name, span) | Expr::Register(name, span) = expr {
            return self.eval_symbol_leaf_for_vm_bridge(name, *span, true);
        }

        if let Some(model) = self.current_runtime_model() {
            if let Ok(pipeline) = Self::resolve_pipeline_for_cpu(self.registry, self.cpu) {
                if self.portable_expr_runtime_enabled_for_family(pipeline.family_id.as_str()) {
                    match vm::vm_opcore::evaluate_expression_for_assembler(
                        &model,
                        self.cpu.as_str(),
                        None,
                        expr,
                        self,
                    ) {
                        Ok(value) => return Ok(value),
                        Err(err) => {
                            let message = err.to_string();
                            if AssemblerContext::pass(self) <= 1
                                && Self::is_vm_unknown_symbol_error(&message)
                            {
                                return self
                                    .eval_signed_host_expr(expr)
                                    .map_err(|e| e.error.message().to_string());
                            }

                            return Err(Self::normalize_vm_eval_error_message(&message));
                        }
                    }
                }
            }
        }

        self.eval_signed_host_expr(expr)
            .map_err(|e| e.error.message().to_string())
    }

    fn symbols(&self) -> &SymbolTable {
        self.symbols
    }

    fn has_symbol(&self, name: &str) -> bool {
        self.lookup_scoped_entry(name).is_some()
    }

    fn symbol_is_finalized(&self, name: &str) -> Option<bool> {
        self.lookup_scoped_entry(name).map(|entry| entry.updated)
    }

    fn symbol_is_absolute_constant(&self, name: &str) -> bool {
        self.is_absolute_symbol(name)
    }

    fn symbol_is_target_reference(&self, name: &str) -> bool {
        if self.lookup_loop_var(name).is_some() {
            return false;
        }
        let Some((resolved, scoped)) = self.relocation_binding(name) else {
            return false;
        };
        if let Some(provenance) = self.layout.symbol_relocations.get(resolved) {
            return !matches!(provenance, crate::state::SymbolRelocation::Absolute);
        }
        scoped.is_some_and(|entry| {
            !entry.rw
                && !self
                    .layout
                    .absolute_constant_symbols
                    .contains(entry.name.as_str())
        })
    }

    fn expression_is_absolute_constant(&self, expr: &Expr) -> bool {
        self.expr_is_absolute_constant_symbol_expr(expr)
    }

    fn expression_supports_position_projection(&self, expr: &Expr) -> bool {
        use crate::state::SymbolRelocation;
        let Some(current) = self.current_section_name() else {
            return true;
        };
        if self.pass <= 1 {
            return true;
        }
        match self.expression_relocation(expr, OutputFixupSource::Instruction) {
            SymbolRelocation::Absolute => true,
            SymbolRelocation::Section(target) => {
                target.eq_ignore_ascii_case(&self.hunk_output_section(current))
            }
            SymbolRelocation::Unsupported => false,
        }
    }

    fn absolute_relocation(
        &self,
        expr: &Expr,
    ) -> Result<Option<registry::family::AbsoluteRelocation>, String> {
        let Some(target_section) = self.hunk_abs32_target_section_for_expr(expr) else {
            return Ok(None);
        };
        let value = match expr {
            Expr::Member { base, field, .. } if Self::is_absolute_size_suffix(field) => {
                self.eval_expr(base)?
            }
            Expr::Identifier(name, span) => {
                if let Some(base) = Self::absolute_size_base(name) {
                    self.eval_expr(&Expr::Identifier(base.to_string(), *span))?
                } else {
                    self.eval_expr(expr)?
                }
            }
            _ => self.eval_expr(expr)?,
        };
        let Some(base) = self.hunk_relocation_base_address(&target_section) else {
            return Ok(None);
        };
        let addend = value.checked_sub(i64::from(base)).ok_or_else(|| {
            "section relocation value underflows the target section base".to_string()
        })?;
        Ok(Some(registry::family::AbsoluteRelocation {
            value,
            addend,
            target: target_section,
        }))
    }

    fn current_address_value(&self) -> AsmValue {
        self.scalar_with_section(i64::from(self.start_addr), self.current_section_name())
    }

    fn current_address(&self) -> u32 {
        self.start_addr
    }

    fn previous_instruction_address(&self) -> Option<u32> {
        if self.profile_phase != AsmProfilePhase::LayoutStabilization {
            return None;
        }
        self.previous_instruction_choice()
            .map(|choice| choice.address)
    }

    fn pass(&self) -> u8 {
        if self.require_defined_symbols {
            2
        } else {
            self.pass
        }
    }

    fn request_layout_stabilization(&self) {
        self.layout_retry_requested.set(true);
    }

    fn should_defer_unstable_symbols(&self) -> bool {
        // Direct AsmLine callers set the pass without an engine profile phase.
        // Pass2 must evaluate, while engine stabilization keeps its own deferral.
        !self.require_defined_symbols
            && (self.profile_phase == AsmProfilePhase::LayoutStabilization
                || (self.pass == 1 && self.profile_phase == AsmProfilePhase::Pass1))
    }

    fn should_defer_unstable_branch_target(&self) -> bool {
        (self.pass == 1 || self.profile_phase == AsmProfilePhase::LayoutStabilization)
            && self
                .symbol_scope
                .scope_stack
                .has_block_deeper_than(self.symbol_scope.module_scope_depth)
    }

    fn force_host_expression_eval(&self, family_id: &str) -> bool {
        self.opthread_expr_eval_force_host_families
            .iter()
            .any(|owner| owner.eq_ignore_ascii_case(family_id))
    }

    fn scalar_value_symbol(&self, name: &str) -> Option<i64> {
        // A forward local binding must not fall through to a parent scalar.
        let entry = self.resolve_scoped_entry(name).ok()??;
        // Only a declaration owns a size symbol. A typed alias carries the
        // schema too, but has no entry under its own name in the struct table.
        self.lookup_scalar_value_symbol(&entry.name).or_else(|| {
            self.struct_table
                .get(&entry.name)
                .map(|definition| i64::from(definition.size))
        })
    }

    fn value_symbol(&self, name: &str) -> Option<AsmValue> {
        self.resolve_symbol_value(name).ok().flatten()
    }

    fn cpu_state_flag(&self, key: &str) -> Option<u32> {
        self.cpu_mode.state_flags.get(key).copied()
    }
}

impl<'a> AsmLine<'a> {
    pub(super) fn eval_string_leaf_for_vm_bridge(
        &self,
        bytes: &[u8],
        span: Span,
    ) -> Result<i64, String> {
        let encoded_bytes = self
            .encode_text_bytes(bytes, span, "String expression", AsmErrorKind::Expression)
            .map_err(|e| e.error.message().to_string())?;

        if encoded_bytes.len() == 1 {
            Ok(i64::from(encoded_bytes[0]))
        } else if encoded_bytes.len() == 2 {
            Ok(i64::from(
                ((encoded_bytes[0] as u32) << 8) | (encoded_bytes[1] as u32),
            ))
        } else {
            Err("Multi-character string not allowed in expression.".to_string())
        }
    }

    fn eval_symbol_leaf_for_vm_bridge(
        &self,
        name: &str,
        span: Span,
        standalone: bool,
    ) -> Result<i64, String> {
        if let Some(value) = self.lookup_loop_var(name) {
            return Ok(value);
        }
        // Keep the lookup result, but defer a visibility error until after
        // typed values and record members have had their usual precedence.
        let binding = self.resolve_scoped_entry(name);
        if let Ok(Some(entry)) = &binding {
            if let Some(value) = self.lookup_scalar_value_symbol(&entry.name) {
                return Ok(value);
            }
            if !self.struct_table.is_empty() && self.struct_table.contains(&entry.name) {
                return if standalone {
                    Ok(i64::from(entry.val))
                } else {
                    Err("Struct cannot be evaluated as scalar expression".into())
                };
            }
        }

        if let Some(value) = self.resolve_scoped_value(name) {
            if let Some(scalar) = value.as_scalar() {
                return Ok(scalar);
            }
            let message = match value {
                AsmValue::String(bytes) => return self.eval_string_leaf_for_vm_bridge(bytes, span),
                AsmValue::Range { .. } => "Range cannot be evaluated as scalar expression",
                AsmValue::Struct(_) => "Struct cannot be evaluated as scalar expression",
                AsmValue::StructInstance(_) => {
                    "Struct instance cannot be evaluated as scalar expression"
                }
                _ => "List cannot be evaluated as scalar expression",
            };
            return Err(message.to_string());
        }

        if let Some(value) = self.eval_record_member_name(name) {
            return value
                .map_err(|error| error.error.message().to_string())?
                .as_scalar()
                .ok_or_else(|| "record member is not scalar".into());
        }
        match binding {
            Ok(Some(entry)) => Ok(i64::from(entry.val)),
            Ok(None) => {
                if let Some(result) = self.eval_dotted_identifier_scalar(name, span) {
                    return result.map_err(|err| err.error.message().to_string());
                }

                if AssemblerContext::pass(self) > 1 {
                    Err(format!("Label not found: {name}"))
                } else {
                    Ok(0)
                }
            }
            Err(err) => Err(err.message().to_string()),
        }
    }

    pub(super) fn normalize_vm_eval_error_message(message: &str) -> String {
        if let Some(name) = Self::vm_unknown_symbol_name(message) {
            return format!("Label not found: {name}");
        }

        let trimmed = message.trim_start();
        let Some((code, payload)) = trimmed.split_once(':') else {
            return message.to_string();
        };
        let code = code.trim();
        if !code.starts_with("ope")
            || code.len() != 6
            || !code[3..].chars().all(|ch| ch.is_ascii_digit())
        {
            return message.to_string();
        }

        let payload = payload.trim_start();
        if Self::vm_eval_message_uses_host_contract(payload) {
            payload.to_string()
        } else {
            message.to_string()
        }
    }

    fn is_vm_unknown_symbol_error(message: &str) -> bool {
        let trimmed = message.trim_start();
        trimmed == "ope004"
            || trimmed.starts_with("ope004:")
            || Self::vm_unknown_symbol_name(message).is_some()
    }

    fn vm_unknown_symbol_name(message: &str) -> Option<&str> {
        let trimmed = message.trim_start();
        let payload = match trimmed.split_once(':') {
            Some((code, payload)) => {
                let code = code.trim();
                if code.starts_with("ope")
                    && code.len() == 6
                    && code[3..].chars().all(|ch| ch.is_ascii_digit())
                {
                    payload.trim_start()
                } else {
                    trimmed
                }
            }
            None => trimmed,
        };

        payload.strip_prefix("undefined symbol: ").map(str::trim)
    }

    fn vm_eval_message_uses_host_contract(message: &str) -> bool {
        matches!(
            message,
            "Index cannot be negative"
                | "Index out of range"
                | "Index out of bounds"
                | "List cannot be evaluated as scalar expression"
                | "Range cannot be evaluated as scalar expression"
                | "Struct cannot be evaluated as scalar expression"
                | "Struct instance cannot be evaluated as scalar expression"
                | "Member expression requires struct base value"
                | "Placeholder cannot be evaluated as scalar expression"
                | "expression value cannot be reduced to scalar expression"
                | "range step must be non-zero"
                | "range step direction conflicts with start..end"
                | "range end overflows supported integer range"
        ) || message.starts_with("struct '")
            || message.starts_with("no struct type associated with '")
            || message.starts_with("unknown field '")
            || message.starts_with("duplicate field '")
            || message.starts_with("missing required field '")
    }

    fn expr_requires_host_eval(expr: &Expr) -> bool {
        match expr {
            Expr::Call { .. } => true,
            Expr::Indirect(inner, _)
            | Expr::IndirectLong(inner, _)
            | Expr::Immediate(inner, _)
            | Expr::Unary { expr: inner, .. } => Self::expr_requires_host_eval(inner),
            Expr::Tuple(items, _) => items.iter().any(Self::expr_requires_host_eval),
            Expr::Ternary {
                cond,
                then_expr,
                else_expr,
                ..
            } => {
                Self::expr_requires_host_eval(cond)
                    || Self::expr_requires_host_eval(then_expr)
                    || Self::expr_requires_host_eval(else_expr)
            }
            Expr::Binary { left, right, .. } => {
                Self::expr_requires_host_eval(left) || Self::expr_requires_host_eval(right)
            }
            Expr::Member { base, .. } => Self::expr_requires_host_eval(base),
            Expr::List(_, _)
            | Expr::Index { .. }
            | Expr::StructLiteral { .. }
            | Expr::Range { .. }
            | Expr::Error(_, _)
            | Expr::Number(_, _)
            | Expr::Identifier(_, _)
            | Expr::Register(_, _)
            | Expr::Placeholder(_)
            | Expr::Dollar(_)
            | Expr::String(_, _) => false,
        }
    }
}
