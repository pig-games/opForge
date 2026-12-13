// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Preserve assignment relocation meaning independently of the numeric value.
//! A snapshot freezes both its value and its section identity; looking up its
//! initializer again at emission would observe later mutations instead.
use super::*;
use crate::state::SymbolRelocation;

impl AsmLine<'_> {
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
        let provenance = self.expression_relocation(expr);
        self.layout
            .symbol_relocations
            .insert(name.into(), provenance);
    }

    fn expression_relocation(&self, expr: &Expr) -> SymbolRelocation {
        if self.expr_is_absolute_constant_symbol_expr(expr) {
            SymbolRelocation::Absolute
        } else if let Some(section) = self.hunk_abs32_target_section_for_data_expr(expr) {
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
        let left = self.expression_relocation(&Expr::Identifier(name.into(), span));
        let right = self.expression_relocation(rhs);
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
