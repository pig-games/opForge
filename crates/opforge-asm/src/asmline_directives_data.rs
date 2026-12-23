// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

use super::*;

impl<'a> AsmLine<'a> {
    pub fn route_data_directive_ast(
        &mut self,
        directive: &str,
        operands: &[Expr],
    ) -> Option<LineStatus> {
        match directive {
            "INCBIN" => Some(self.incbin_directive_ast(operands)),
            "FILL" => Some(self.fill_directive_ast(operands)),
            "ORG" => Some(self.org_directive_ast(operands)),
            "ALIGN" => Some(self.align_directive_ast(operands)),
            "CONST" | "VAR" | "SET" => Some(self.const_var_set_directive_ast(directive, operands)),
            "CPU" => Some(self.cpu_directive_ast(operands)),
            "ENCODE" => Some(self.begin_encode_directive_ast(operands)),
            "ENDENCODE" => Some(self.end_encode_directive_ast(operands)),
            "ENC" => Some(self.set_text_encoding_directive_ast(".enc", operands)),
            "ENCODING" => Some(self.set_text_encoding_directive_ast(".encoding", operands)),
            "CDEF" => Some(self.cdef_directive_ast(operands)),
            "TDEF" => Some(self.tdef_directive_ast(operands)),
            "EDEF" => Some(self.edef_directive_ast(operands)),
            "EMIT" => Some(self.emit_directive_ast(operands)),
            "RES" => Some(self.res_directive_ast(operands)),
            "BYTE" | "DB" => Some(self.store_arg_list_ast(operands, 1, ".byte")),
            "WORD" | "DW" => Some(self.store_arg_list_ast(operands, 2, ".word")),
            "LONG" => Some(self.store_arg_list_ast(operands, 4, ".long")),
            "TEXT" => Some(self.text_directive_ast(operands)),
            "NULL" => Some(self.null_directive_ast(operands)),
            "PTEXT" => {
                self.mark_current_section_not_relocation_free();
                Some(self.ptext_directive_ast(operands))
            }
            "DS" => Some(self.ds_directive_ast(operands)),
            _ => None,
        }
    }

    /// Keep the full signed value until validation. For an external reference
    /// the encoded field holds the addend, never the unknown linked address.
    pub(super) fn data_field_value(
        &self,
        expr: &Expr,
        size: usize,
        checked: bool,
    ) -> Result<(u32, Option<String>), AstEvalError> {
        let relocation = (size == 4)
            .then(|| self.hunk_abs32_target_section_for_data_expr(expr))
            .flatten()
            .and_then(|target| {
                self.hunk_relocation_base_address(&target)
                    .map(|base| (target, base))
            });
        let value = if relocation.is_some() {
            self.eval_expr_for_relocatable_field(expr)?
        } else {
            self.eval_expr_for_signed_scalar_context(expr)?
        };
        if checked {
            let bits = size * 8;
            let range = -(1_i64 << (bits - 1))..=(1_i64 << bits) - 1;
            if !(range.contains(&value)
                || self.should_defer_unstable_symbols()
                    && registry::family::expr_has_unstable_symbols(expr, self))
            {
                return Err(AstEvalError::expression(
                    format!("Value {value} outside the signed/unsigned {bits}-bit range"),
                    expr_span(expr),
                ));
            }
        }
        let Some((target, base)) = relocation else {
            return Ok((value as u32, None));
        };
        let adjusted = (value as u32).checked_sub(base).ok_or_else(|| {
            AstEvalError::directive(
                "section relocation value underflows the target section base",
                expr_span(expr),
            )
        })?;
        Ok((adjusted, Some(target)))
    }

    fn incbin_directive_ast(&mut self, operands: &[Expr]) -> LineStatus {
        let [Expr::String(path, span)] = operands else {
            return self.failure(
                LineStatus::Error,
                AsmErrorKind::Directive,
                ".incbin requires one quoted filename",
                None,
            );
        };
        let Ok(path) = std::str::from_utf8(path) else {
            return self.failure(
                LineStatus::Error,
                AsmErrorKind::Directive,
                ".incbin filename must be UTF-8",
                None,
            );
        };
        let result = self
            .binary_resources
            .as_ref()
            .ok_or_else(|| "INCBIN source resource context unavailable".to_string())
            .and_then(|resources| resources.borrow_mut().load(self.current_line_num, path));
        let bytes = match result {
            Ok(bytes) => bytes,
            Err(message) => {
                return self.failure_at_span(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    &message,
                    None,
                    *span,
                )
            }
        };
        let Ok(count) = u32::try_from(bytes.len()) else {
            return self.failure_at_span(
                LineStatus::Error,
                AsmErrorKind::Directive,
                "INCBIN file exceeds address range",
                None,
                *span,
            );
        };
        if let Err(error) = self.validate_program_span(count, ".incbin", *span) {
            return self.failure_at_span(
                LineStatus::Error,
                AsmErrorKind::Directive,
                error.error.message(),
                None,
                error.span,
            );
        }
        debug_assert!(self.bytes.is_empty() && self.included_bytes.is_none());
        self.included_bytes = Some(bytes);
        LineStatus::Ok
    }

    pub fn org_directive_ast(&mut self, operands: &[Expr]) -> LineStatus {
        let expr = match operands.first() {
            Some(expr) => expr,
            None => {
                return self.failure(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    "Missing expression for ORG",
                    None,
                )
            }
        };
        let val = match self.eval_expr_for_non_negative_directive(expr, ".org address") {
            Ok(value) => value,
            Err(err) => {
                return self.failure_at_span(
                    LineStatus::Error,
                    ast_eval_error_kind_to_asm(err.error.kind()),
                    err.error.message(),
                    None,
                    err.span,
                )
            }
        };
        if let Err(err) = self.validate_program_address(val, ".org", expr_span(expr)) {
            return self.failure_at_span(
                LineStatus::Error,
                ast_eval_error_kind_to_asm(err.error.kind()),
                err.error.message(),
                None,
                err.span,
            );
        }
        if let Some(section_name) = self.layout.current_section.as_deref() {
            if let Some(section) = self.layout.sections.get(section_name) {
                let current_abs = section.start_pc + section.pc;
                if val < current_abs {
                    return self.failure(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        ".org cannot move backwards inside a section",
                        None,
                    );
                }
            }
        }
        self.start_addr = val;
        self.aux_value = val;
        LineStatus::DirEqu
    }

    pub fn align_directive_ast(&mut self, operands: &[Expr]) -> LineStatus {
        let expr = match operands.first() {
            Some(expr) => expr,
            None => {
                return self.failure(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    "Missing expression for .align",
                    None,
                )
            }
        };
        match self.align_data(expr, &operands[1..]) {
            Ok(status) => status,
            Err(err) => self.failure_at_span(
                LineStatus::Error,
                ast_eval_error_kind_to_asm(err.error.kind()),
                err.error.message(),
                None,
                err.span,
            ),
        }
    }

    fn align_data(&mut self, expr: &Expr, options: &[Expr]) -> Result<LineStatus, AstEvalError> {
        if let Some(extra) = options.get(2) {
            return Err(AstEvalError::directive(
                "Expected .align boundary[, fill[, offset]]",
                expr_span(extra),
            ));
        }
        let boundary = self.eval_expr_for_non_negative_directive(expr, ".align boundary")?;
        if boundary == 0 {
            return Err(AstEvalError::directive(
                "Alignment must be greater than zero",
                expr_span(expr),
            ));
        }
        if !boundary.is_power_of_two() {
            return Err(AstEvalError::directive(
                "Alignment must be a power of two",
                expr_span(expr),
            ));
        }
        let offset = if let Some(target) = options.get(1) {
            let value = self.eval_expr_for_non_negative_directive(target, ".align offset")?;
            if value >= boundary {
                return Err(AstEvalError::directive(
                    ".align offset must be less than the boundary",
                    expr_span(target),
                ));
            }
            value
        } else {
            0
        };
        // Modulo a power of two, including a target earlier in the next period.
        let pad = offset.wrapping_sub(self.start_addr) & (boundary - 1);
        self.validate_program_span(pad, ".align", expr_span(expr))?;
        let Some(fill) = options.first() else {
            self.aux_value = pad;
            return Ok(LineStatus::DirDs);
        };
        if !self.section_kind_allows_data() {
            return Err(AstEvalError::directive(
                ".align with fill is not allowed in kind=bss section",
                expr_span(fill),
            ));
        }
        let value = self.eval_expr_for_non_negative_directive(fill, ".align fill")?;
        let byte = u8::try_from(value).map_err(|_| {
            AstEvalError::directive(".align fill must fit in one byte", expr_span(fill))
        })?;
        if !Self::expr_is_relocation_free_literal(fill) {
            self.mark_current_section_not_relocation_free();
        }
        self.bytes.resize(self.bytes.len() + pad as usize, byte);
        Ok(LineStatus::Ok)
    }

    pub fn const_var_set_directive_ast(
        &mut self,
        directive: &str,
        operands: &[Expr],
    ) -> LineStatus {
        if self.label.is_none() {
            return self.failure_at(
                LineStatus::Error,
                AsmErrorKind::Directive,
                "Must specify symbol before .const/.var/.set",
                None,
                Some(1),
            );
        }
        let expr = match operands.first() {
            Some(expr) => expr,
            None => {
                return self.failure(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    "Missing expression for .const/.var/.set",
                    None,
                )
            }
        };
        let is_rw = directive == "SET" || directive == "VAR";
        let value = match self.eval_constant_definition_value(expr, directive == "CONST") {
            Ok(value) => value,
            Err(error) => {
                return self.failure_at_span(
                    LineStatus::Error,
                    ast_eval_error_kind_to_asm(error.error.kind()),
                    error.error.message(),
                    None,
                    error.span,
                )
            }
        };
        let scalar_val = self.scalar_shadow_for_value_symbol(&value);
        let label = self.label.clone().unwrap_or_default();
        if self.pass == 1 && self.selective_import_conflict(&label) {
            return self.failure_at(
                LineStatus::Error,
                AsmErrorKind::Symbol,
                "Symbol conflicts with selective import",
                Some(&label),
                Some(1),
            );
        }
        let full_name = self.scoped_define_name(&label);
        if !is_rw && !self.claim_constant_owner(&full_name) {
            return self.failure_at(
                LineStatus::Error,
                AsmErrorKind::Symbol,
                "symbol has already been defined",
                Some(&label),
                Some(1),
            );
        }
        let res = if self.pass == 1 {
            self.symbols.add(
                &full_name,
                scalar_val,
                is_rw,
                self.current_visibility(),
                self.symbol_scope.module_active.as_deref(),
            )
        } else {
            match self.symbols.entry_mut(&full_name) {
                Some(entry) if entry.rw != is_rw => types::symbol::SymbolTableResult::Duplicate,
                Some(entry) => {
                    entry.val = scalar_val;
                    entry.updated = true;
                    types::symbol::SymbolTableResult::Ok
                }
                None => self.symbols.add(
                    &full_name,
                    scalar_val,
                    is_rw,
                    self.current_visibility(),
                    self.symbol_scope.module_active.as_deref(),
                ),
            }
        };
        if res == types::symbol::SymbolTableResult::Duplicate {
            return self.failure_at(
                LineStatus::Error,
                AsmErrorKind::Symbol,
                "symbol has already been defined",
                Some(&label),
                Some(1),
            );
        } else if res == types::symbol::SymbolTableResult::TableFull {
            return self.failure_at(
                LineStatus::Error,
                AsmErrorKind::Symbol,
                "could not add symbol, table full",
                Some(&label),
                Some(1),
            );
        }
        self.track_declaration_block_owner(&full_name);
        self.record_symbol_relocation(&full_name, expr);
        self.sync_value_symbol(&full_name, &value);
        if directive == "CONST" {
            self.capture_constant(&full_name, expr);
        }
        if directive == "CONST" && self.expr_is_absolute_constant_symbol_expr(expr) {
            self.layout
                .absolute_constant_symbols
                .insert(full_name.clone());
        } else {
            self.layout.absolute_constant_symbols.remove(&full_name);
        }
        self.aux_value = scalar_val;
        LineStatus::DirEqu
    }

    pub fn cpu_directive_ast(&mut self, operands: &[Expr]) -> LineStatus {
        let cpu_name = match operands.first() {
            Some(Expr::Identifier(name, _)) => name.clone(),
            Some(Expr::Register(name, _)) => name.clone(),
            Some(Expr::Number(name, _)) => name.clone(),
            Some(Expr::String(bytes, _)) => String::from_utf8_lossy(bytes).to_string(),
            _ => {
                let known = self.registry.cpu_name_list();
                let hint = known.join(", ");
                let message = if hint.is_empty() {
                    ".cpu requires a CPU type".to_string()
                } else {
                    format!(".cpu requires a CPU type: {hint}")
                };
                return self.failure(LineStatus::Error, AsmErrorKind::Directive, &message, None);
            }
        };
        match self.registry.resolve_cpu_name(&cpu_name) {
            Some(cpu) => {
                if let Some(models) = &self.runtime_family_models {
                    if let Err(error) = models.model(cpu) {
                        return self.failure(
                            LineStatus::Error,
                            AsmErrorKind::Directive,
                            &error,
                            None,
                        );
                    }
                }
                self.cpu = cpu;
                self.reset_cpu_runtime_profile();
                self.refresh_register_checker();
                LineStatus::Ok
            }
            None => {
                let known = self.registry.cpu_name_list();
                let message = if known.is_empty() {
                    "Unknown CPU type.".to_string()
                } else {
                    format!("Unknown CPU type. Use: {}", known.join(", "))
                };
                self.failure(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    &message,
                    Some(&cpu_name),
                )
            }
        }
    }

    pub fn ds_directive_ast(&mut self, operands: &[Expr]) -> LineStatus {
        if !Self::operands_are_relocation_free_literals(operands) {
            self.mark_current_section_not_relocation_free();
        }

        let expr = match operands.first() {
            Some(expr) => expr,
            None => {
                return self.failure(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    "Missing expression for DS",
                    None,
                )
            }
        };
        let val = match self.eval_expr_for_non_negative_directive(expr, ".ds count") {
            Ok(value) => value,
            Err(err) => {
                return self.failure_at_span(
                    LineStatus::Error,
                    ast_eval_error_kind_to_asm(err.error.kind()),
                    err.error.message(),
                    None,
                    err.span,
                )
            }
        };
        if let Err(err) = self.validate_program_span(val, ".ds", expr_span(expr)) {
            return self.failure_at_span(
                LineStatus::Error,
                ast_eval_error_kind_to_asm(err.error.kind()),
                err.error.message(),
                None,
                err.span,
            );
        }
        self.aux_value = val;
        LineStatus::DirDs
    }
}
