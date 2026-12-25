// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Resolve Hunk targets and preserve the section identity of assignments.
//! A snapshot freezes both its value and its section identity; looking up its
//! initializer again at emission would observe later mutations instead.
use super::*;
use crate::state::SymbolRelocation;

impl AsmLine<'_> {
    pub(super) fn resolve_symbol_name_for_relocation<'s>(
        &'s self,
        name: &'s str,
    ) -> Option<&'s str> {
        self.relocation_binding(name).map(|(resolved, _)| resolved)
    }

    /// Keep the binding for target classification even if a private read
    /// forces relocation metadata to use the global spelling.
    pub(super) fn relocation_binding<'s>(
        &'s self,
        name: &'s str,
    ) -> Option<(&'s str, Option<&'s SymbolTableEntry>)> {
        let _scope = self.pass_symbol_lookup_scope();
        let scoped = self.find_scoped_entry(name);
        let resolved = match scoped {
            Ok(Some(entry)) if self.entry_is_visible(entry) => entry.name.as_str(),
            Ok(None) => self
                .symbols
                .entry(name)
                .map_or(name, |entry| entry.name.as_str()),
            Ok(Some(_)) | Err(_) => self.symbols.entry(name)?.name.as_str(),
        };
        Some((resolved, scoped.ok().flatten()))
    }

    pub(super) fn resolved_symbol_section_name(&self, resolved_name: &str) -> Option<String> {
        if let Some(provenance) = self.layout.symbol_relocations.get(resolved_name) {
            return match provenance {
                SymbolRelocation::Section(section) => Some(section.clone()),
                _ => None,
            };
        }
        self.inferred_symbol_section(resolved_name)
            .map(str::to_owned)
    }

    pub(super) fn inferred_symbol_section(&self, resolved_name: &str) -> Option<&str> {
        if let Some(section_name) = self.layout.section_symbol_sections.get(resolved_name) {
            return Some(section_name);
        }
        let entry = self.symbols.entry(resolved_name)?;
        for (section_name, section) in &self.layout.sections {
            let Some(base_addr) = section.base_addr else {
                continue;
            };
            let Some(end_addr) = base_addr.checked_add(section.max_pc) else {
                continue;
            };
            if entry.val >= base_addr && entry.val < end_addr {
                return Some(section_name);
            }
        }
        None
    }

    pub(super) fn is_absolute_size_suffix(field: &str) -> bool {
        field.eq_ignore_ascii_case("W") || field.eq_ignore_ascii_case("L")
    }

    pub(super) fn absolute_size_base(name: &str) -> Option<&str> {
        let (base, field) = name.rsplit_once('.')?;
        Self::is_absolute_size_suffix(field).then_some(base)
    }

    pub(super) fn hunk_abs32_target_section_for_expr(&self, expr: &Expr) -> Option<String> {
        self.hunk_abs32_target_section(expr, OutputFixupSource::Instruction)
    }

    pub(super) fn hunk_abs32_target_section_for_data_expr(&self, expr: &Expr) -> Option<String> {
        self.hunk_abs32_target_section(expr, OutputFixupSource::Data)
    }

    fn hunk_abs32_target_section(&self, expr: &Expr, source: OutputFixupSource) -> Option<String> {
        self.hunk_abs32_target_with_provenance(expr, source, self.typed_expression_provenance(expr))
    }

    fn hunk_abs32_target_with_provenance(
        &self,
        expr: &Expr,
        source: OutputFixupSource,
        typed: Option<SymbolRelocation>,
    ) -> Option<String> {
        if let Some(provenance) = typed {
            return match provenance {
                SymbolRelocation::Section(section) => Some(self.hunk_output_section(&section)),
                _ => None,
            };
        }
        let section = match expr {
            Expr::Dollar(_) => self.layout.current_section.clone(),
            Expr::Identifier(name, _) => {
                // In data a trailing .W or .L is part of the identifier.
                let symbol = match source {
                    OutputFixupSource::Instruction => {
                        Self::absolute_size_base(name).unwrap_or(name)
                    }
                    OutputFixupSource::Data => name.as_str(),
                };
                if self.lookup_loop_var(symbol).is_some() {
                    return None;
                }
                let resolved = self.resolve_symbol_name_for_relocation(symbol)?;
                if self.layout.absolute_constant_symbols.contains(resolved) {
                    return None;
                }
                self.resolved_symbol_section_name(resolved)
            }
            Expr::Unary {
                op: UnaryOp::Plus,
                expr: inner,
                ..
            }
            | Expr::Immediate(inner, _)
            | Expr::Indirect(inner, _)
            | Expr::IndirectLong(inner, _) => self.hunk_abs32_target_section(inner, source),
            Expr::Member { base, field, .. }
                if source == OutputFixupSource::Instruction
                    && Self::is_absolute_size_suffix(field) =>
            {
                self.hunk_abs32_target_section(base, source)
            }
            // Named equates and struct fields can be absolute addends too.
            Expr::Binary {
                op: BinaryOp::Add,
                left,
                right,
                ..
            } if self.expr_is_absolute_constant_symbol_expr(left) => {
                self.hunk_abs32_target_section(right, source)
            }
            Expr::Binary {
                op: BinaryOp::Add | BinaryOp::Subtract,
                left,
                right,
                ..
            } if self.expr_is_absolute_constant_symbol_expr(right) => {
                self.hunk_abs32_target_section(left, source)
            }
            _ => None,
        };
        section.map(|name| self.hunk_output_section(&name))
    }

    #[cfg(not(feature = "vm-runtime-only"))]
    pub(super) fn eval_hunk_abs32_relocation_value(
        &self,
        expr: &Expr,
    ) -> Result<Option<(u32, String)>, AstEvalError> {
        let Some(target_section) = self.hunk_abs32_target_section_for_expr(expr) else {
            return Ok(None);
        };
        let value = self.eval_expr_for_relocatable_field(expr)? as u32;
        let Some(base_addr) = self.hunk_relocation_base_address(&target_section) else {
            return Ok(None);
        };
        let adjusted = value.checked_sub(base_addr).ok_or_else(|| {
            AstEvalError::directive(
                "section relocation value underflows the target section base",
                expr_span(expr),
            )
        })?;
        Ok(Some((adjusted, target_section)))
    }

    #[cfg(feature = "vm-runtime-only")]
    pub(super) fn eval_hunk_abs32_relocation_value(
        &self,
        _expr: &Expr,
    ) -> Result<Option<(u32, String)>, AstEvalError> {
        Ok(None)
    }

    pub(super) fn external_displacement_fixup(
        &self,
        mnemonic: &str,
        operands: &[Expr],
        bytes: &[u8],
        instruction_offset: u32,
    ) -> Option<OutputFixupRecord> {
        use vm::output_model::{external_relocation_symbol, OutputFixupKind, OutputFixupTarget};
        let (expr, field) = self
            .registry
            .external_displacement16(self.cpu, mnemonic, operands, bytes)?;
        let base = self.hunk_abs32_target_section_for_expr(expr)?;
        let symbol = external_relocation_symbol(&base)?;
        let value = i16::try_from(self.eval_expr_for_relocatable_field(expr).ok()?).ok()?;
        if bytes.get(field as usize..)?.get(..2)? != value.to_be_bytes() {
            return None;
        }
        Some(OutputFixupRecord {
            source_section: self.layout.current_section.clone()?,
            source: OutputFixupSource::Instruction,
            offset: instruction_offset.checked_add(field)?,
            kind: OutputFixupKind::ExternalDisplacement16,
            target: OutputFixupTarget::External(symbol.to_owned()),
            encoded_addend: u32::from(value as u16),
            endian: EncodingEndian::Big,
            compatibility: Default::default(),
        })
    }

    pub(super) fn hunk_relocation_base_address(&self, target: &str) -> Option<u32> {
        if vm::output_model::external_relocation_symbol(target).is_some() {
            return Some(0);
        }
        self.layout
            .sections
            .get(target)
            .map(|section| section.base_addr.unwrap_or(0))
    }

    /// Logical source bytes are appended to a concrete Hunk segment. Relocation
    /// addends are relative to that segment's base, including its existing bytes.
    pub(super) fn hunk_output_section(&self, name: &str) -> String {
        self.relayout
            .as_ref()
            .and_then(|plan| plan.mapped_sections.get(name))
            .map_or_else(|| name.into(), Clone::clone)
    }

    pub(super) fn record_symbol_relocation(&mut self, name: &str, expr: &Expr) {
        let provenance = self.expression_relocation(expr, OutputFixupSource::Data);
        self.layout
            .symbol_relocations
            .insert(name.into(), provenance);
    }

    pub(super) fn expression_relocation(
        &self,
        expr: &Expr,
        source: OutputFixupSource,
    ) -> SymbolRelocation {
        // Both questions concern this same operand at this address. Children
        // and subsequent operands still resolve against their own live context.
        let typed = self.typed_expression_provenance(expr);
        if self.expr_is_absolute_with_provenance(expr, typed.as_ref()) {
            return SymbolRelocation::Absolute;
        }
        if let Some(section) = self.hunk_abs32_target_with_provenance(expr, source, typed) {
            SymbolRelocation::Section(section)
        } else {
            SymbolRelocation::Unsupported
        }
    }

    pub(super) fn record_compound_symbol_relocation(
        &mut self,
        name: &str,
        op: AssignOp,
        rhs: &Expr,
        span: Span,
    ) {
        use SymbolRelocation::{Absolute, Section, Unsupported};
        let left = self.expression_relocation(
            &Expr::Identifier(name.into(), span),
            OutputFixupSource::Data,
        );
        let right = self.expression_relocation(rhs, OutputFixupSource::Data);
        let provenance = match (left, right) {
            (Absolute, Absolute) => Absolute,
            (Section(section), Absolute) if matches!(op, AssignOp::Add | AssignOp::Sub) => {
                Section(section)
            }
            (Absolute, Section(section)) if op == AssignOp::Add => Section(section),
            (Section(left), Section(right)) if op == AssignOp::Sub && left == right => Absolute,
            _ => Unsupported,
        };
        self.layout
            .symbol_relocations
            .insert(name.into(), provenance);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn relocation_target_checks_keep_the_scoped_binding_on_a_private_read() {
        let mut symbols = SymbolTable::new();
        assert_eq!(
            symbols.add("Global", 3, true, SymbolVisibility::Public, None),
            SymbolTableResult::Ok
        );
        assert_eq!(
            symbols.add(
                "inner.global",
                7,
                false,
                SymbolVisibility::Private,
                Some("inner")
            ),
            SymbolTableResult::Ok
        );
        let registry = ModuleRegistry::new();
        let mut line = AsmLine::new(&mut symbols, &registry);
        line.symbol_scope.scope_stack.push_named("inner").unwrap();

        // A private read falls back to the global spelling for relocations.
        // Without relocation metadata the scoped entry still decides target status.
        assert!(line.resolve_scoped_entry("GLOBAL").is_err());
        assert_eq!(
            line.resolve_symbol_name_for_relocation("GLOBAL"),
            Some("Global")
        );
        assert!(line.symbol_is_target_reference("GLOBAL"));
        line.layout
            .symbol_relocations
            .insert("Global".into(), SymbolRelocation::Absolute);
        assert!(!line.symbol_is_target_reference("GLOBAL"));

        assert!(!line.symbol_is_target_reference("next"));
        line.layout
            .symbol_relocations
            .insert("next".into(), SymbolRelocation::Section("data".into()));
        assert!(line.symbol_is_target_reference("next"));
        line.push_loop_var("next", 6);
        assert!(!line.symbol_is_target_reference("next"));
    }
}
