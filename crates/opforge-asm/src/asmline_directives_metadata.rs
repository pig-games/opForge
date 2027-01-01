// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

use super::*;

impl<'a> AsmLine<'a> {
    /// Report the innermost open metadata construct at the end of a source pass.
    /// Implicit modules need this check independently of explicit .endmodule.
    pub(crate) fn metadata_completion_error(&self) -> Option<AsmError> {
        let message = if let Some(cpu) = self.output_state.output_cpu_block.as_deref() {
            format!("Found .{cpu} without .end{cpu}")
        } else if self.output_state.in_output_block {
            "Found .output without .endoutput".to_string()
        } else if self.output_state.in_meta_block {
            "Found .meta without .endmeta".to_string()
        } else {
            return None;
        };
        Some(AsmError::new(AsmErrorKind::Directive, &message, None))
    }

    pub fn route_metadata_directive_ast(
        &mut self,
        directive: &str,
        operands: &[Expr],
    ) -> Option<LineStatus> {
        // Lexical scope replay routes these delimiters even in inactive branches.
        // Metadata is configuration, so inactive controls must not change it.
        if self.cond_stack.skipping() && matches!(directive, "META" | "ENDMETA") {
            return Some(LineStatus::Skip);
        }
        match directive {
            "META" => {
                if !operands.is_empty() {
                    return Some(self.failure(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        "Unexpected operands for .meta",
                        None,
                    ));
                }
                if self.output_state.in_meta_block {
                    return Some(self.failure(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        "Nested .meta is not allowed",
                        None,
                    ));
                }
                if let Some(status) = self.validate_metadata_scope(".meta") {
                    return Some(status);
                }
                self.output_state.in_meta_block = true;
                Some(LineStatus::Ok)
            }
            "ENDMETA" => {
                if !operands.is_empty() {
                    return Some(self.failure(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        "Unexpected operands for .endmeta",
                        None,
                    ));
                }
                if !self.output_state.in_meta_block {
                    return Some(self.failure(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        ".endmeta found without matching .meta",
                        None,
                    ));
                }
                if self.output_state.in_output_block {
                    return Some(self.failure(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        "Cannot close .meta with open .output block",
                        None,
                    ));
                }
                if let Some(status) = self.validate_metadata_scope(".endmeta") {
                    return Some(status);
                }
                self.output_state.in_meta_block = false;
                Some(LineStatus::Ok)
            }
            "OUTPUT" => {
                if self.output_state.in_meta_block {
                    if !operands.is_empty() {
                        return Some(self.failure(
                            LineStatus::Error,
                            AsmErrorKind::Directive,
                            "Unexpected operands for .output",
                            None,
                        ));
                    }
                    if self.output_state.in_output_block {
                        return Some(self.failure(
                            LineStatus::Error,
                            AsmErrorKind::Directive,
                            "Nested .output is not allowed",
                            None,
                        ));
                    }
                    if let Some(status) = self.validate_metadata_scope(".output") {
                        return Some(status);
                    }
                    self.output_state.in_output_block = true;
                    self.output_state.output_cpu_block = None;
                    return Some(LineStatus::Ok);
                }
                Some(self.linker_output_directive_ast(operands))
            }
            "ENDOUTPUT" => {
                if !self.output_state.in_meta_block {
                    return Some(self.failure(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        ".endoutput is only allowed inside a .meta block",
                        None,
                    ));
                }
                if !operands.is_empty() {
                    return Some(self.failure(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        "Unexpected operands for .endoutput",
                        None,
                    ));
                }
                if !self.output_state.in_output_block {
                    return Some(self.failure(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        ".endoutput found without matching .output",
                        None,
                    ));
                }
                if self.output_state.output_cpu_block.is_some() {
                    return Some(self.failure(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        "Cannot close .output with open CPU output block",
                        None,
                    ));
                }
                if let Some(status) = self.validate_metadata_scope(".endoutput") {
                    return Some(status);
                }
                self.output_state.in_output_block = false;
                Some(LineStatus::Ok)
            }
            "NAME" => {
                if !self.output_state.in_meta_block {
                    return Some(self.failure(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        ".name is only allowed inside a .meta block",
                        None,
                    ));
                }
                if self.output_state.in_output_block {
                    if let Some(status) = self.validate_metadata_scope(".output.name") {
                        return Some(status);
                    }
                    let target = self.output_state.output_cpu_block.clone();
                    return Some(self.set_output_entry(
                        target.as_deref(),
                        "NAME",
                        operands,
                        ".name",
                    ));
                }
                if let Some(status) = self.validate_metadata_scope(".name") {
                    return Some(status);
                }
                let value = match self.metadata_value(operands, ".name") {
                    Some(value) => value,
                    None => return Some(LineStatus::Error),
                };
                self.output_state.root_metadata.name = Some(value);
                Some(LineStatus::Ok)
            }
            "VERSION" => {
                if !self.output_state.in_meta_block || self.output_state.in_output_block {
                    return Some(self.failure(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        ".version is only allowed inside a .meta block",
                        None,
                    ));
                }
                if let Some(status) = self.validate_metadata_scope(".version") {
                    return Some(status);
                }
                let value = match self.metadata_value(operands, ".version") {
                    Some(value) => value,
                    None => return Some(LineStatus::Error),
                };
                self.output_state.root_metadata.version = Some(value);
                Some(LineStatus::Ok)
            }
            "LIST" | "HEX" | "BIN" => {
                if !self.output_state.in_output_block {
                    return Some(self.failure(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        &format!(".{directive} is only allowed inside a .output block"),
                        None,
                    ));
                }
                if let Some(status) = self.validate_metadata_scope(".output") {
                    return Some(status);
                }
                let target = self.output_state.output_cpu_block.clone();
                Some(self.set_output_entry(
                    target.as_deref(),
                    directive,
                    operands,
                    &format!(".{directive}"),
                ))
            }
            "FILL" => {
                if self.output_state.in_output_block {
                    if let Some(status) = self.validate_metadata_scope(".output") {
                        return Some(status);
                    }
                    let target = self.output_state.output_cpu_block.clone();
                    return Some(self.set_output_entry(
                        target.as_deref(),
                        directive,
                        operands,
                        &format!(".{directive}"),
                    ));
                }
                None
            }
            _ if self.output_state.in_output_block => {
                if let Some(status) = self.handle_output_cpu_block(directive, operands) {
                    return Some(status);
                }
                Some(LineStatus::NothingDone)
            }
            "MAPFILE" => Some(self.mapfile_directive_ast(operands)),
            "EXTERN" => Some(self.extern_directive_ast(operands)),
            "EXPORT" => Some(self.export_directive_ast(operands)),
            "LINKLIB" => Some(self.linklib_directive_ast(operands)),
            "EXPORTSECTIONS" => Some(self.exportsections_directive_ast(operands)),
            _ if self.output_state.in_meta_block && directive.starts_with("OUTPUT.") => {
                if self.output_state.in_output_block {
                    return Some(self.failure(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        "Inline .output directives are not allowed inside a .output block",
                        None,
                    ));
                }
                if let Some(status) = self.validate_metadata_scope(".output") {
                    return Some(status);
                }
                let parts: Vec<&str> = directive.split('.').collect();
                let output_parts = &parts[1..];
                let (target, key) = match self.parse_output_inline_parts(output_parts) {
                    Ok((target, key)) => (target, key),
                    Err(message) => {
                        return Some(self.failure(
                            LineStatus::Error,
                            AsmErrorKind::Directive,
                            message,
                            None,
                        ))
                    }
                };
                let directive_name = if let Some(target) = target.as_deref() {
                    format!(".output.{target}.{key}")
                } else {
                    format!(".output.{key}")
                };
                Some(self.set_output_entry(target.as_deref(), key, operands, &directive_name))
            }
            _ if directive.starts_with("OUTPUT.") => Some(self.failure(
                LineStatus::Error,
                AsmErrorKind::Directive,
                ".output directives are only allowed inside a .meta block",
                None,
            )),
            _ if directive.starts_with("META.") => {
                if let Some(status) = self.validate_metadata_scope(".meta") {
                    return Some(status);
                }
                let parts: Vec<&str> = directive.split('.').collect();
                if parts.len() < 2 {
                    return Some(self.failure(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        "Invalid .meta directive",
                        None,
                    ));
                }
                let key = parts[1];
                if key.eq_ignore_ascii_case("OUTPUT") {
                    if parts.len() < 3 {
                        return Some(self.failure(
                            LineStatus::Error,
                            AsmErrorKind::Directive,
                            "Missing output key for .meta.output",
                            None,
                        ));
                    }
                    let output_parts = &parts[2..];
                    let (target, output_key) = match self.parse_output_inline_parts(output_parts) {
                        Ok((target, key)) => (target, key),
                        Err(message) => {
                            return Some(self.failure(
                                LineStatus::Error,
                                AsmErrorKind::Directive,
                                message,
                                None,
                            ))
                        }
                    };
                    let directive_name = if let Some(target) = target.as_deref() {
                        format!(".meta.output.{target}.{output_key}")
                    } else {
                        format!(".meta.output.{output_key}")
                    };
                    return Some(self.set_output_entry(
                        target.as_deref(),
                        output_key,
                        operands,
                        &directive_name,
                    ));
                }

                if parts.len() > 2 {
                    return Some(self.failure(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        "Unknown .meta directive",
                        None,
                    ));
                }

                match key.to_ascii_uppercase().as_str() {
                    "NAME" => {
                        let value = match self.metadata_value(operands, ".meta.name") {
                            Some(value) => value,
                            None => return Some(LineStatus::Error),
                        };
                        self.output_state.root_metadata.name = Some(value);
                    }
                    "VERSION" => {
                        let value = match self.metadata_value(operands, ".meta.version") {
                            Some(value) => value,
                            None => return Some(LineStatus::Error),
                        };
                        self.output_state.root_metadata.version = Some(value);
                    }
                    _ => {
                        return Some(self.failure(
                            LineStatus::Error,
                            AsmErrorKind::Directive,
                            "Unknown .meta directive",
                            None,
                        ));
                    }
                }

                Some(LineStatus::Ok)
            }
            _ => None,
        }
    }

    pub fn validate_metadata_scope(&mut self, directive: &str) -> Option<LineStatus> {
        if let Some(status) = self.validate_metadata_module_scope(directive) {
            return Some(status);
        }
        if self.in_imported_module() {
            return Some(self.failure(
                LineStatus::Error,
                AsmErrorKind::Directive,
                &format!("{directive} is only allowed in the root module"),
                None,
            ));
        }
        None
    }

    fn validate_metadata_module_scope(&mut self, directive: &str) -> Option<LineStatus> {
        if !self.in_module() {
            if self.symbol_scope.saw_explicit_module || self.symbol_scope.scope_stack.depth() != 0 {
                return Some(self.failure(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    &format!("{directive} must appear inside a module"),
                    None,
                ));
            }
            return None;
        }
        if self.symbol_scope.scope_stack.depth() != self.symbol_scope.module_scope_depth {
            return Some(self.failure(
                LineStatus::Error,
                AsmErrorKind::Directive,
                &format!("{directive} must appear at module scope"),
                None,
            ));
        }
        None
    }

    fn in_imported_module(&self) -> bool {
        self.output_state
            .root_metadata
            .root_module_id
            .as_deref()
            .zip(self.symbol_scope.module_active.as_deref())
            .is_some_and(|(root, active)| !active.eq_ignore_ascii_case(root))
    }

    fn extern_directive_ast(&mut self, operands: &[Expr]) -> LineStatus {
        use vm::output_model::ObjectImport;
        if let Some(status) = self.validate_metadata_module_scope(".extern") {
            return status;
        }
        let Some((Expr::Identifier(name, span), options)) = operands.split_first() else {
            return self.failure(
                LineStatus::Error,
                AsmErrorKind::Directive,
                ".extern requires one symbol identifier",
                None,
            );
        };
        let policy = match options {
            [] => ObjectImport::Strict,
            [Expr::Identifier(mode, _)] if mode.eq_ignore_ascii_case("allow_absolute") => {
                ObjectImport::AllowAbsolute
            }
            _ => {
                return self.failure(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    "Expected .extern name or .extern name, allow_absolute",
                    None,
                )
            }
        };
        if !linkage_identifier(name) {
            return self.failure_at_span(
                LineStatus::Error,
                AsmErrorKind::Directive,
                ".extern requires an unqualified identifier",
                Some(name),
                *span,
            );
        }
        let full = self.scoped_define_name(name);
        if self
            .output_state
            .root_metadata
            .object_imports
            .insert(full.clone(), policy)
            .is_some()
        {
            return self.failure_at_span(
                LineStatus::Error,
                AsmErrorKind::Directive,
                "Duplicate .extern declaration",
                Some(name),
                *span,
            );
        }
        if matches!(self.profile_phase, AsmProfilePhase::Pass1)
            && self.symbols.entry(&full).is_some()
        {
            return self.failure_at_span(
                LineStatus::Error,
                AsmErrorKind::Symbol,
                ".extern conflicts with a local definition",
                Some(name),
                *span,
            );
        }
        // A previous sizing traversal may already have resolved the optional
        // definition. Do not overwrite that value before its defining line.
        if policy == ObjectImport::AllowAbsolute
            && self.layout.absolute_constant_symbols.contains(&full)
        {
            return LineStatus::Ok;
        }
        if let Err(status) = self.bind_external_symbol(name.clone(), name, *span) {
            return status;
        }
        self.output_state.hunk_imports_seen = true;
        LineStatus::Ok
    }

    /// The optional declaration accepts exactly one later immutable, absolute
    /// integer. Keep the existing symbol slot and its lexical owner.
    pub(super) fn define_optional_import(
        &mut self,
        full: &str,
        label: &Label,
        op: AssignOp,
        expr: &Expr,
        value: &AsmValue,
    ) -> Result<u32, LineStatus> {
        use vm::output_model::ObjectImport;
        let Some(scalar) = value.as_scalar().filter(|n| {
            (-2147483648..=4294967295).contains(n)
                && op == AssignOp::Const
                && self.expr_is_absolute_constant_symbol_expr(expr)
                && self.output_state.root_metadata.object_imports.get(full)
                    == Some(&ObjectImport::AllowAbsolute)
        }) else {
            return Err(self.failure_at_span(
                LineStatus::Error,
                AsmErrorKind::Symbol,
                ".extern conflicts with this definition",
                Some(&label.name),
                label.span,
            ));
        };
        let Some(section) = self
            .layout
            .current_section
            .as_ref()
            .and_then(|name| self.layout.sections.get_mut(name))
        else {
            return Err(self.failure_at_span(
                LineStatus::Error,
                AsmErrorKind::Directive,
                "An absolute external definition requires an active object section",
                Some(&label.name),
                label.span,
            ));
        };
        let bits = scalar as u32;
        section
            .object_absolute_exports
            .get_or_insert_with(Default::default)
            .insert(label.name.clone(), bits);
        let Some(entry) = self.symbols.entry_mut(full) else {
            return Err(self.failure_at_span(
                LineStatus::Error,
                AsmErrorKind::Symbol,
                "Missing earlier .extern binding",
                Some(&label.name),
                label.span,
            ));
        };
        entry.val = bits;
        entry.updated = true;
        self.output_state
            .root_metadata
            .object_imports
            .insert(full.to_owned(), ObjectImport::DefinedAbsolute);
        Ok(bits)
    }

    fn export_directive_ast(&mut self, operands: &[Expr]) -> LineStatus {
        if let Some(status) = self.validate_metadata_module_scope(".export") {
            return status;
        }
        let [Expr::Identifier(name, span) | Expr::Register(name, span)] = operands else {
            return self.failure(
                LineStatus::Error,
                AsmErrorKind::Directive,
                ".export requires one label identifier",
                None,
            );
        };
        if !linkage_identifier(name) {
            return self.failure_at_span(
                LineStatus::Error,
                AsmErrorKind::Directive,
                ".export requires an unqualified label identifier",
                Some(name),
                *span,
            );
        }
        let qualified = self.scoped_define_name(name);
        let exports = &mut self.output_state.root_metadata.object_exports;
        if exports.contains_key(name) {
            return self.failure_at_span(
                LineStatus::Error,
                AsmErrorKind::Directive,
                "Duplicate .export name",
                Some(name),
                *span,
            );
        }
        exports.insert(name.clone(), (qualified, self.current_line_num));
        LineStatus::Ok
    }

    fn linklib_directive_ast(&mut self, operands: &[Expr]) -> LineStatus {
        if let Some(status) = self.validate_metadata_module_scope(".linklib") {
            return status;
        }
        let Some((Expr::String(path, span), bindings)) = operands.split_first() else {
            return self.failure(
                LineStatus::Error,
                AsmErrorKind::Directive,
                ".linklib requires a quoted archive path",
                None,
            );
        };
        let Ok(filename) = std::str::from_utf8(path) else {
            return self.failure_at_span(
                LineStatus::Error,
                AsmErrorKind::Directive,
                ".linklib path must be UTF-8",
                None,
                *span,
            );
        };
        let (producer, bindings) = match bindings {
            [Expr::String(source, source_span), rest @ ..] => {
                let Ok(source) = std::str::from_utf8(source) else {
                    return self.failure_at_span(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        ".linklib producer path must be UTF-8",
                        None,
                        *source_span,
                    );
                };
                (Some(source), rest)
            }
            _ => (None, bindings),
        };
        let loaded = self
            .binary_resources
            .as_ref()
            .ok_or_else(|| ".linklib source resource context unavailable".to_string())
            .and_then(|resources| {
                resources
                    .borrow_mut()
                    .load_library(self.current_line_num, filename, producer)
            });
        let (path, bytes) = match loaded {
            Ok(archive) => archive,
            Err(message) => {
                return self.failure_at_span(
                    LineStatus::Error,
                    AsmErrorKind::Io,
                    &message,
                    None,
                    *span,
                );
            }
        };

        let basename = filename.rsplit(['/', '\\', ':']).next().unwrap_or("");
        let stem = basename.rsplit_once('.').map_or(basename, |(stem, _)| stem);
        let namespace = match bindings {
            [] => Some((stem, *span)),
            [Expr::Identifier(alias, span)] => Some((alias.as_str(), *span)),
            _ => None,
        };
        if let Some((alias, span)) = namespace {
            if let Err(status) = self.bind_linklib_namespace(alias, stem, span, &path, &bytes) {
                return status;
            }
        }
        for binding in bindings.iter().filter(|_| namespace.is_none()) {
            let (name, target, span) = match self.parse_option_kv(".linklib", binding) {
                Ok(binding) => binding,
                Err(status) => return status,
            };
            let external = match target {
                Expr::Identifier(name, _) => Some(name.as_str()),
                Expr::String(bytes, _) => std::str::from_utf8(bytes).ok(),
                _ => None,
            }
            .filter(|name| !name.is_empty() && !name.contains('\0'));
            let Some(external) = external else {
                return self.failure_at_span(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    ".linklib requires a nonempty external symbol name",
                    None,
                    span,
                );
            };
            if let Err(status) = self.bind_external_symbol(name, external, span) {
                return status;
            }
        }
        let archives = &mut self.output_state.root_metadata.hunk_libraries;
        if !archives.iter().any(|existing| existing.path == path) {
            archives.push(vm::output_model::HunkLibraryInput { path, bytes });
        }
        self.output_state.hunk_imports_seen = true;
        LineStatus::Ok
    }

    fn bind_linklib_namespace(
        &mut self,
        alias: &str,
        stem: &str,
        span: Span,
        path: &std::path::Path,
        bytes: &[u8],
    ) -> Result<(), LineStatus> {
        if !linkage_identifier(alias) {
            return Err(self.failure_at_span(
                LineStatus::Error,
                AsmErrorKind::Directive,
                ".linklib namespace must be an identifier (use 'as' to choose a name)",
                Some(alias),
                span,
            ));
        }
        let exports = self
            .binary_resources
            .as_ref()
            .expect("resolved archive resources")
            .borrow_mut()
            .hunk_exports(path, bytes);
        let exports = exports.map_err(|message| {
            self.failure_at_span(
                LineStatus::Error,
                AsmErrorKind::Directive,
                &message,
                None,
                span,
            )
        })?;
        for export in &*exports {
            let suffix = export
                .split_once('.')
                .filter(|(prefix, _)| prefix.eq_ignore_ascii_case(stem))
                .map_or(export.as_str(), |(_, suffix)| suffix);
            if !suffix.split('.').all(linkage_identifier) {
                continue; // Internal section-base aliases are not source identifiers.
            }
            let name = self
                .symbol_scope
                .scope_stack
                .qualify(&format!("{alias}.{suffix}"));
            self.bind_external_symbol(name, export, span)?;
        }
        Ok(())
    }

    pub(super) fn bind_external_symbol(
        &mut self,
        name: String,
        external: &str,
        span: Span,
    ) -> Result<(), LineStatus> {
        let label = Label { name, span };
        let provenance = crate::state::SymbolRelocation::Section(
            vm::output_model::external_relocation_base(external),
        );
        let value = AsmValue::RelocatableScalar {
            value: 0,
            provenance: provenance.clone(),
        };
        let (full_name, _) =
            self.bind_declared_value(&label, &value, false, self.current_visibility())?;
        self.sync_value_symbol(&full_name, &value);
        self.layout.symbol_relocations.insert(full_name, provenance);
        Ok(())
    }

    pub fn expr_text_value(&self, expr: &Expr) -> Option<String> {
        Self::expr_text_value_impl(expr)
    }

    fn expr_text_value_impl(expr: &Expr) -> Option<String> {
        match expr {
            Expr::Identifier(value, _) | Expr::Register(value, _) | Expr::Number(value, _) => {
                Some(value.clone())
            }
            Expr::String(bytes, _) => Some(String::from_utf8_lossy(bytes).to_string()),
            Expr::Binary {
                op: asm_parser::BinaryOp::Subtract,
                left,
                right,
                ..
            } => Some(format!(
                "{}-{}",
                Self::expr_text_value_impl(left)?,
                Self::expr_text_value_impl(right)?
            )),
            _ => None,
        }
    }

    pub fn parse_option_kv<'b>(
        &mut self,
        directive: &str,
        option: &'b Expr,
    ) -> Result<(String, &'b Expr, Span), LineStatus> {
        let Expr::Binary {
            op: asm_parser::BinaryOp::Eq,
            left,
            right,
            span,
        } = option
        else {
            return Err(self.failure_at_span(
                LineStatus::Error,
                AsmErrorKind::Directive,
                &format!("Expected key=value option in {directive}"),
                None,
                expr_span(option),
            ));
        };

        let key = match left.as_ref() {
            Expr::Identifier(name, _) | Expr::Register(name, _) => name.clone(),
            _ => {
                return Err(self.failure_at_span(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    &format!("Invalid option key in {directive}"),
                    None,
                    *span,
                ))
            }
        };

        Ok((key, right, *span))
    }

    pub fn is_key_value_option_expr(&self, expr: &Expr) -> bool {
        matches!(
            expr,
            Expr::Binary {
                op: asm_parser::BinaryOp::Eq,
                left,
                ..
            } if matches!(left.as_ref(), Expr::Identifier(_, _) | Expr::Register(_, _))
        )
    }

    pub fn parse_bool_value(
        &mut self,
        directive: &str,
        key: &str,
        value_expr: &Expr,
        span: Span,
    ) -> Result<bool, LineStatus> {
        let value = match self.expr_text_value(value_expr) {
            Some(value) => value,
            None => {
                return Err(self.failure_at_span(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    &format!("Invalid {key} value in {directive}"),
                    None,
                    span,
                ))
            }
        };
        if value.eq_ignore_ascii_case("true") || value.eq_ignore_ascii_case("yes") || value == "1" {
            Ok(true)
        } else if value.eq_ignore_ascii_case("false")
            || value.eq_ignore_ascii_case("no")
            || value == "0"
        {
            Ok(false)
        } else {
            Err(self.failure_at_span(
                LineStatus::Error,
                AsmErrorKind::Directive,
                &format!("{key} must be true/false"),
                None,
                span,
            ))
        }
    }

    pub fn parse_u32_expr_value(
        &mut self,
        _directive: &str,
        _key: &str,
        value_expr: &Expr,
        _span: Span,
    ) -> Result<u32, LineStatus> {
        let value = match self.eval_expr_for_data_directive(value_expr) {
            Ok(value) => value,
            Err(err) => {
                return Err(self.failure_at_span(
                    LineStatus::Error,
                    ast_eval_error_kind_to_asm(err.error.kind()),
                    err.error.message(),
                    None,
                    err.span,
                ))
            }
        };
        Ok(value)
    }

    pub fn parse_image_span_text(
        &mut self,
        value_expr: &Expr,
        span: Span,
    ) -> Result<(u32, u32), LineStatus> {
        let value = match self.expr_text_value(value_expr) {
            Some(value) => value,
            None => {
                return Err(self.failure_at_span(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    "Invalid image span value",
                    None,
                    span,
                ))
            }
        };
        let Some((start_text, end_text)) = value.split_once("..") else {
            return Err(self.failure_at_span(
                LineStatus::Error,
                AsmErrorKind::Directive,
                "image must use start..end (quote it for now)",
                None,
                span,
            ));
        };

        let start = match parse_number_text(start_text.trim(), span) {
            Ok(value) => value,
            Err(err) => {
                return Err(self.failure_at_span(
                    LineStatus::Error,
                    ast_eval_error_kind_to_asm(err.error.kind()),
                    err.error.message(),
                    None,
                    err.span,
                ))
            }
        };
        let end = match parse_number_text(end_text.trim(), span) {
            Ok(value) => value,
            Err(err) => {
                return Err(self.failure_at_span(
                    LineStatus::Error,
                    ast_eval_error_kind_to_asm(err.error.kind()),
                    err.error.message(),
                    None,
                    err.span,
                ))
            }
        };
        if start > end {
            return Err(self.failure_at_span(
                LineStatus::Error,
                AsmErrorKind::Directive,
                "Invalid image span range",
                None,
                span,
            ));
        }
        Ok((start, end))
    }

    pub fn append_section_names_from_text(
        &mut self,
        directive: &str,
        sections: &mut Vec<String>,
        raw_value: &str,
        span: Span,
    ) -> Result<(), LineStatus> {
        for part in raw_value.split(',') {
            let section = part.trim();
            if section.is_empty() {
                return Err(self.failure_at_span(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    &format!("Invalid empty section name in {directive}"),
                    None,
                    span,
                ));
            }
            if sections
                .iter()
                .any(|existing| existing.eq_ignore_ascii_case(section))
            {
                return Err(self.failure_at_span(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    &format!("Duplicate section name in {directive} sections list"),
                    Some(section),
                    span,
                ));
            }
            sections.push(section.to_string());
        }
        Ok(())
    }

    pub fn mapfile_directive_ast(&mut self, operands: &[Expr]) -> LineStatus {
        if let Some(status) = self.validate_metadata_scope(".mapfile") {
            return status;
        }
        if operands.is_empty() {
            return self.failure(
                LineStatus::Error,
                AsmErrorKind::Directive,
                "Expected .mapfile \"path\" [, symbols=all|public|none]",
                None,
            );
        }

        let path = match self.expr_text_value(&operands[0]) {
            Some(value) => value,
            None => {
                return self.failure_at_span(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    "Invalid mapfile path",
                    None,
                    expr_span(&operands[0]),
                )
            }
        };

        let mut symbols = MapSymbolsMode::None;
        let mut saw_symbols = false;
        for option in &operands[1..] {
            let (key, value_expr, option_span) = match self.parse_option_kv(".mapfile", option) {
                Ok(parts) => parts,
                Err(status) => return status,
            };

            if !key.eq_ignore_ascii_case("symbols") {
                return self.failure_at_span(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    "Unknown .mapfile option key",
                    Some(&key),
                    option_span,
                );
            }
            if saw_symbols {
                return self.failure_at_span(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    "Duplicate symbols option in .mapfile",
                    None,
                    option_span,
                );
            }

            let value = match self.expr_text_value(value_expr) {
                Some(value) => value,
                None => {
                    return self.failure_at_span(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        "Invalid symbols value in .mapfile",
                        None,
                        option_span,
                    )
                }
            };
            symbols = if value.eq_ignore_ascii_case("all") {
                MapSymbolsMode::All
            } else if value.eq_ignore_ascii_case("public") {
                MapSymbolsMode::Public
            } else if value.eq_ignore_ascii_case("none") {
                MapSymbolsMode::None
            } else {
                return self.failure_at_span(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    "Mapfile symbols must be all, public, or none",
                    None,
                    option_span,
                );
            };
            saw_symbols = true;
        }

        self.output_state
            .root_metadata
            .mapfiles
            .push(MapFileDirective { path, symbols });
        LineStatus::Ok
    }

    pub fn exportsections_directive_ast(&mut self, operands: &[Expr]) -> LineStatus {
        if let Some(status) = self.validate_metadata_scope(".exportsections") {
            return status;
        }
        if operands.is_empty() {
            return self.failure(
                LineStatus::Error,
                AsmErrorKind::Directive,
                "Expected .exportsections dir=... format=bin [, include=bss|no_bss]",
                None,
            );
        }

        let mut dir: Option<String> = None;
        let mut format: Option<ExportSectionsFormat> = None;
        let mut include = ExportSectionsInclude::NoBss;
        let mut saw_include = false;

        for option in operands {
            let (key, value_expr, option_span) =
                match self.parse_option_kv(".exportsections", option) {
                    Ok(parts) => parts,
                    Err(status) => return status,
                };

            if key.eq_ignore_ascii_case("dir") {
                if dir.is_some() {
                    return self.failure_at_span(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        "Duplicate dir option in .exportsections",
                        None,
                        option_span,
                    );
                }
                let value = match self.expr_text_value(value_expr) {
                    Some(value) => value,
                    None => {
                        return self.failure_at_span(
                            LineStatus::Error,
                            AsmErrorKind::Directive,
                            "Invalid dir value in .exportsections",
                            None,
                            option_span,
                        )
                    }
                };
                dir = Some(value);
                continue;
            }

            if key.eq_ignore_ascii_case("format") {
                if format.is_some() {
                    return self.failure_at_span(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        "Duplicate format option in .exportsections",
                        None,
                        option_span,
                    );
                }
                let value = match self.expr_text_value(value_expr) {
                    Some(value) => value,
                    None => {
                        return self.failure_at_span(
                            LineStatus::Error,
                            AsmErrorKind::Directive,
                            "Invalid format value in .exportsections",
                            None,
                            option_span,
                        )
                    }
                };
                if !value.eq_ignore_ascii_case("bin") {
                    return self.failure_at_span(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        "exportsections format must be bin",
                        None,
                        option_span,
                    );
                }
                format = Some(ExportSectionsFormat::Bin);
                continue;
            }

            if key.eq_ignore_ascii_case("include") {
                if saw_include {
                    return self.failure_at_span(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        "Duplicate include option in .exportsections",
                        None,
                        option_span,
                    );
                }
                let value = match self.expr_text_value(value_expr) {
                    Some(value) => value,
                    None => {
                        return self.failure_at_span(
                            LineStatus::Error,
                            AsmErrorKind::Directive,
                            "Invalid include value in .exportsections",
                            None,
                            option_span,
                        )
                    }
                };
                include = if value.eq_ignore_ascii_case("bss") {
                    ExportSectionsInclude::Bss
                } else if value.eq_ignore_ascii_case("no_bss") {
                    ExportSectionsInclude::NoBss
                } else {
                    return self.failure_at_span(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        "include must be bss or no_bss",
                        None,
                        option_span,
                    );
                };
                saw_include = true;
                continue;
            }

            return self.failure_at_span(
                LineStatus::Error,
                AsmErrorKind::Directive,
                "Unknown .exportsections option key",
                Some(&key),
                option_span,
            );
        }

        let Some(dir) = dir else {
            return self.failure(
                LineStatus::Error,
                AsmErrorKind::Directive,
                "Missing dir option in .exportsections",
                None,
            );
        };
        let Some(format) = format else {
            return self.failure(
                LineStatus::Error,
                AsmErrorKind::Directive,
                "Missing format option in .exportsections",
                None,
            );
        };

        self.output_state
            .root_metadata
            .export_sections
            .push(ExportSectionsDirective {
                dir,
                format,
                include,
            });
        LineStatus::Ok
    }

    pub fn linker_output_directive_ast(&mut self, operands: &[Expr]) -> LineStatus {
        if let Some(status) = self.validate_metadata_module_scope(".output") {
            return status;
        }
        if operands.len() < 2 {
            return self.failure(
                LineStatus::Error,
                AsmErrorKind::Directive,
                "Expected .output \"file\", format=..., sections=...",
                None,
            );
        }

        let path = match self.expr_text_value(&operands[0]) {
            Some(value) => value,
            None => {
                return self.failure_at_span(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    "Invalid output path",
                    None,
                    expr_span(&operands[0]),
                )
            }
        };

        let mut format_id: Option<String> = None;
        let mut options = std::collections::BTreeMap::new();

        let mut idx = 1usize;
        while idx < operands.len() {
            let option = &operands[idx];
            let (key, value_expr, option_span) = match self.parse_option_kv(".output", option) {
                Ok(parts) => parts,
                Err(status) => return status,
            };
            let canonical_key = key.to_ascii_lowercase();

            if canonical_key == "format" {
                if format_id.is_some() {
                    return self.failure_at_span(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        "Duplicate format option in .output",
                        None,
                        option_span,
                    );
                }
                let value = match self.expr_text_value(value_expr) {
                    Some(value) => value,
                    None => {
                        return self.failure_at_span(
                            LineStatus::Error,
                            AsmErrorKind::Directive,
                            "Invalid format value in .output",
                            None,
                            option_span,
                        )
                    }
                };
                format_id = Some(value);
                idx += 1;
                continue;
            }

            if options.contains_key(&canonical_key) {
                return self.failure_at_span(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    &format!("Duplicate {canonical_key} option in .output"),
                    None,
                    option_span,
                );
            }

            if canonical_key == "sections" {
                let mut sections: Vec<String> = Vec::new();
                let value = match self.expr_text_value(value_expr) {
                    Some(value) => value,
                    None => {
                        return self.failure_at_span(
                            LineStatus::Error,
                            AsmErrorKind::Directive,
                            "Invalid sections value in .output",
                            None,
                            option_span,
                        )
                    }
                };
                if let Err(status) = self.append_section_names_from_text(
                    ".output",
                    &mut sections,
                    &value,
                    option_span,
                ) {
                    return status;
                }
                idx += 1;
                while idx < operands.len() {
                    if self.is_key_value_option_expr(&operands[idx]) {
                        break;
                    }
                    let value = match self.expr_text_value(&operands[idx]) {
                        Some(value) => value,
                        None => {
                            return self.failure_at_span(
                                LineStatus::Error,
                                AsmErrorKind::Directive,
                                "Invalid section name in .output sections list",
                                None,
                                expr_span(&operands[idx]),
                            )
                        }
                    };
                    if let Err(status) = self.append_section_names_from_text(
                        ".output",
                        &mut sections,
                        &value,
                        expr_span(&operands[idx]),
                    ) {
                        return status;
                    }
                    idx += 1;
                }
                options.insert(
                    canonical_key,
                    vm::output_model::LinkerOutputOptionValue::TextList(sections),
                );
                continue;
            }

            let value = match self.expr_text_value(value_expr) {
                Some(value) => value,
                None if canonical_key == "fill" || canonical_key == "loadaddr" => {
                    match self.parse_u32_expr_value(
                        ".output",
                        &canonical_key,
                        value_expr,
                        option_span,
                    ) {
                        Ok(value) => value.to_string(),
                        Err(status) => return status,
                    }
                }
                None => {
                    return self.failure_at_span(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        &format!("Invalid {canonical_key} value in .output"),
                        None,
                        option_span,
                    )
                }
            };
            options.insert(
                canonical_key,
                vm::output_model::LinkerOutputOptionValue::Text(value),
            );
            idx += 1;
        }

        let Some(format_id) = format_id else {
            return self.failure(
                LineStatus::Error,
                AsmErrorKind::Directive,
                "Missing format option in .output",
                None,
            );
        };
        if self.in_imported_module() {
            if format_id.eq_ignore_ascii_case("hunklib") {
                return LineStatus::Ok;
            }
            if let Some(status) = self.validate_metadata_scope(".output") {
                return status;
            }
        }

        self.output_state
            .root_metadata
            .linker_outputs
            .push(LinkerOutputDirective {
                path,
                format_id,
                options,
                relocation_disposition:
                    vm::output_model::LinkerOutputRelocationDisposition::Unknown,
            });
        LineStatus::Ok
    }

    pub fn metadata_value(&mut self, operands: &[Expr], directive: &str) -> Option<String> {
        if operands.len() != 1 {
            self.failure(
                LineStatus::Error,
                AsmErrorKind::Directive,
                &format!("Missing value for {directive}"),
                None,
            );
            return None;
        }
        match operands.first()? {
            Expr::Identifier(name, _) | Expr::Register(name, _) | Expr::Number(name, _) => {
                Some(name.clone())
            }
            Expr::String(bytes, _) => Some(String::from_utf8_lossy(bytes).to_string()),
            _ => {
                self.failure(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    &format!("Invalid value for {directive}"),
                    None,
                );
                None
            }
        }
    }

    pub fn metadata_optional_value(
        &mut self,
        operands: &[Expr],
        directive: &str,
    ) -> Option<String> {
        if operands.is_empty() {
            return Some(String::new());
        }
        if operands.len() != 1 {
            self.failure(
                LineStatus::Error,
                AsmErrorKind::Directive,
                &format!("Invalid value for {directive}"),
                None,
            );
            return None;
        }
        self.metadata_value(operands, directive)
    }

    pub fn metadata_bin_spec(
        &mut self,
        operands: &[Expr],
        directive: &str,
    ) -> Option<BinOutputSpec> {
        let value = self.metadata_optional_value(operands, directive)?;
        match crate::output::parse_bin_output_arg(&value) {
            Ok(spec) => Some(spec),
            Err(message) => {
                self.failure(LineStatus::Error, AsmErrorKind::Directive, message, None);
                None
            }
        }
    }

    pub fn metadata_fill_byte(&mut self, operands: &[Expr], directive: &str) -> Option<u8> {
        let value = self.metadata_value(operands, directive)?;
        if !crate::output::is_valid_hex_2(&value) {
            self.failure(
                LineStatus::Error,
                AsmErrorKind::Directive,
                &format!("Invalid {directive} byte; must be 2 hex digits"),
                None,
            );
            return None;
        }
        match u8::from_str_radix(&value, 16) {
            Ok(byte) => Some(byte),
            Err(_) => {
                self.failure(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    &format!("Invalid {directive} byte; must be 2 hex digits"),
                    None,
                );
                None
            }
        }
    }

    pub fn resolve_cpu_key(&self, name: &str) -> Option<String> {
        self.registry
            .resolve_cpu_name(name)
            .map(|cpu| cpu.as_str().to_ascii_lowercase())
    }

    pub fn parse_output_inline_parts<'b>(
        &self,
        parts: &'b [&'b str],
    ) -> Result<(Option<String>, &'b str), &'static str> {
        match parts.len() {
            0 => Err("Missing output key"),
            1 => {
                if self.resolve_cpu_key(parts[0]).is_some() {
                    Err("Missing output key for CPU-specific output")
                } else {
                    Ok((None, parts[0]))
                }
            }
            2 => {
                if let Some(cpu) = self.resolve_cpu_key(parts[0]) {
                    Ok((Some(cpu), parts[1]))
                } else {
                    Err("Unknown .output directive")
                }
            }
            _ => Err("Unknown .output directive"),
        }
    }

    pub fn set_output_entry(
        &mut self,
        target: Option<&str>,
        key: &str,
        operands: &[Expr],
        directive: &str,
    ) -> LineStatus {
        let key = key.to_ascii_uppercase();
        match key.as_str() {
            "NAME" => {
                let value = match self.metadata_value(operands, directive) {
                    Some(value) => value,
                    None => return LineStatus::Error,
                };
                let config = self.output_state.root_metadata.output_config_mut(target);
                config.name = Some(value);
                LineStatus::Ok
            }
            "LIST" => {
                let value = match self.metadata_optional_value(operands, directive) {
                    Some(value) => value,
                    None => return LineStatus::Error,
                };
                let config = self.output_state.root_metadata.output_config_mut(target);
                config.list_name = Some(value);
                LineStatus::Ok
            }
            "HEX" => {
                let value = match self.metadata_optional_value(operands, directive) {
                    Some(value) => value,
                    None => return LineStatus::Error,
                };
                let config = self.output_state.root_metadata.output_config_mut(target);
                config.hex_name = Some(value);
                LineStatus::Ok
            }
            "BIN" => {
                let spec = match self.metadata_bin_spec(operands, directive) {
                    Some(spec) => spec,
                    None => return LineStatus::Error,
                };
                let config = self.output_state.root_metadata.output_config_mut(target);
                config.bin_specs.push(spec);
                LineStatus::Ok
            }
            "FILL" => {
                let fill = match self.metadata_fill_byte(operands, directive) {
                    Some(fill) => fill,
                    None => return LineStatus::Error,
                };
                let config = self.output_state.root_metadata.output_config_mut(target);
                config.fill_byte = Some(fill);
                LineStatus::Ok
            }
            _ => self.failure(
                LineStatus::Error,
                AsmErrorKind::Directive,
                "Unknown .output directive",
                None,
            ),
        }
    }

    pub fn handle_output_cpu_block(
        &mut self,
        directive: &str,
        operands: &[Expr],
    ) -> Option<LineStatus> {
        let upper = directive.to_ascii_uppercase();
        if let Some(rest) = upper.strip_prefix("END") {
            if let Some(cpu_key) = self.resolve_cpu_key(rest) {
                if !operands.is_empty() {
                    return Some(self.failure(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        &format!("Unexpected operands for .end{}", rest.to_ascii_lowercase()),
                        None,
                    ));
                }
                if self.output_state.output_cpu_block.as_deref() != Some(cpu_key.as_str()) {
                    return Some(self.failure(
                        LineStatus::Error,
                        AsmErrorKind::Directive,
                        &format!(".end{} found without matching .{}", rest, rest),
                        None,
                    ));
                }
                self.output_state.output_cpu_block = None;
                return Some(LineStatus::Ok);
            }
        }
        if let Some(cpu_key) = self.resolve_cpu_key(&upper) {
            if !operands.is_empty() {
                return Some(self.failure(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    &format!("Unexpected operands for .{}", upper.to_ascii_lowercase()),
                    None,
                ));
            }
            if self.output_state.output_cpu_block.is_some() {
                return Some(self.failure(
                    LineStatus::Error,
                    AsmErrorKind::Directive,
                    "Nested CPU output block is not allowed",
                    None,
                ));
            }
            self.output_state.output_cpu_block = Some(cpu_key);
            return Some(LineStatus::Ok);
        }
        None
    }
}

fn linkage_identifier(name: &str) -> bool {
    let mut bytes = name.bytes();
    bytes
        .next()
        .is_some_and(|first| first.is_ascii_alphabetic() || first == b'_')
        && bytes.all(|byte| byte.is_ascii_alphanumeric() || byte == b'_')
}
