// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Construct immutable iteration records at scope close. Member evaluation and
//! address arithmetic belong to the shared expression VM, not scope-name replay.
use super::*;
use types::asm_value::ScalarProvenance;

impl AsmLine<'_> {
    pub(super) fn scalar_with_section(&self, value: i64, section: Option<&str>) -> AsmValue {
        section.map_or(AsmValue::Scalar(value), |section| {
            AsmValue::RelocatableScalar {
                value,
                provenance: ScalarProvenance::Section(section.into()),
            }
        })
    }

    // A recorded relocation wins over an absolute declaration. Only
    // unclassified entries need to infer a section from the current layout.
    fn declared_provenance(&self, name: &str) -> Option<&ScalarProvenance> {
        self.layout.symbol_relocations.get(name).or_else(|| {
            self.layout
                .absolute_constant_symbols
                .contains(name)
                .then_some(&ScalarProvenance::Absolute)
        })
    }

    pub(super) fn entry_uses_typed_value(&self, name: &str) -> bool {
        match self.declared_provenance(name) {
            Some(provenance) => *provenance != ScalarProvenance::Absolute,
            None => self.inferred_symbol_section(name).is_some(),
        }
    }

    pub(super) fn scalar_from_entry(&self, entry: &SymbolTableEntry) -> AsmValue {
        let name = entry.name.as_str();
        let value = self
            .lookup_scalar_value_symbol(name)
            .unwrap_or(i64::from(entry.val));
        match self.declared_provenance(name) {
            Some(ScalarProvenance::Absolute) => AsmValue::Scalar(value),
            Some(provenance) => AsmValue::RelocatableScalar {
                value,
                provenance: provenance.clone(),
            },
            None => self.scalar_with_section(value, self.inferred_symbol_section(name)),
        }
    }

    pub(crate) fn capture_repeat_record(
        &self,
        base_addr: u32,
        section: Option<&str>,
        scope: &str,
    ) -> AsmValue {
        let prefix = format!("{scope}.");
        let mut fields = Vec::new();
        for entry in self.symbols.entries() {
            let Some(field) = entry
                .name
                .strip_prefix(&prefix)
                .filter(|name| !name.contains('.'))
            else {
                continue;
            };
            let value = self
                .lookup_value_symbol(&entry.name)
                .cloned()
                .unwrap_or_else(|| self.scalar_from_entry(entry));
            fields.push((field.to_string(), value));
        }
        // Nested named repetitions have compound bindings without scalar symbol
        // table entries. Snapshot these too, retaining their members and targets.
        let prefix = prefix.to_ascii_uppercase();
        for (name, value) in &self.value_symbols {
            let Some(field) = name
                .strip_prefix(&prefix)
                .filter(|name| !name.contains('.'))
            else {
                continue;
            };
            if !fields
                .iter()
                .any(|(existing, _)| existing.eq_ignore_ascii_case(field))
            {
                fields.push((field.to_string(), value.clone()));
            }
        }
        AsmValue::Record {
            scalar: Box::new(self.scalar_with_section(i64::from(base_addr), section)),
            fields,
        }
    }

    pub(super) fn expression_uses_typed_value(&self, expr: &Expr) -> bool {
        match expr {
            Expr::Index { .. } | Expr::Member { .. } => true,
            Expr::Unary { expr: base, .. }
            | Expr::Immediate(base, _)
            | Expr::Indirect(base, _)
            | Expr::IndirectLong(base, _) => self.expression_uses_typed_value(base),
            Expr::Binary { left, right, .. } => {
                self.expression_uses_typed_value(left) || self.expression_uses_typed_value(right)
            }
            Expr::Ternary {
                cond,
                then_expr,
                else_expr,
                ..
            } => [cond, then_expr, else_expr]
                .iter()
                .any(|expr| self.expression_uses_typed_value(expr)),
            Expr::Call { name, args, .. } => {
                name.eq_ignore_ascii_case(".split")
                    || args
                        .iter()
                        .any(|expr| self.expression_uses_typed_value(expr))
            }
            Expr::List(items, _) | Expr::Tuple(items, _) => items
                .iter()
                .any(|expr| self.expression_uses_typed_value(expr)),
            Expr::Identifier(name, _) | Expr::Register(name, _) => {
                self.symbol_uses_typed_value(name)
            }
            _ => false,
        }
    }

    // Qualified declaration ownership precedes remaining member operations.
    pub(super) fn record_member_expression(&self, name: &str) -> Option<Expr> {
        if !name.contains('.') {
            return None;
        }
        let expr = self.member_owner_expression(name, Span::default())?;
        if let Expr::Identifier(owner, _) = &expr {
            if !matches!(
                self.lookup_value_symbol(owner),
                Some(AsmValue::Record { .. } | AsmValue::StructInstance(_) | AsmValue::Struct(_))
            ) {
                return None;
            }
        }
        Some(expr)
    }

    pub(super) fn eval_record_member_name(
        &self,
        name: &str,
    ) -> Option<Result<AsmValue, AstEvalError>> {
        self.eval_shared_value(&self.record_member_expression(name)?)
    }

    pub(super) fn eval_shared_value(&self, expr: &Expr) -> Option<Result<AsmValue, AstEvalError>> {
        let model = self.current_runtime_model()?;
        let normalized = self.normalized_members(expr);
        // Typed record operations have one shared semantic implementation, even
        // when the scalar/operand comparison route is explicitly host-forced.
        Some(
            vm::vm_opcore::evaluate_expression_value_for_assembler(
                &model,
                self.cpu.as_str(),
                None,
                &normalized,
                self,
            )
            .map_err(|message| {
                AstEvalError::expression(
                    Self::normalize_vm_eval_error_message(&message),
                    expr_span(expr),
                )
            }),
        )
    }

    pub(super) fn typed_expression_provenance(&self, expr: &Expr) -> Option<ScalarProvenance> {
        if !self.expression_uses_typed_value(expr) {
            return None;
        }
        let value = match expr {
            Expr::Identifier(name, _) | Expr::Register(name, _) => self
                .eval_record_member_name(name)
                .or_else(|| self.eval_shared_value(expr))?,
            _ => self.eval_shared_value(expr)?,
        };
        value.ok()?.scalar_provenance()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use types::symbol::{SymbolTableResult, SymbolVisibility};

    #[test]
    fn typed_value_classification_prefers_a_complete_name_over_a_record_field() {
        let mut symbols = SymbolTable::new();
        assert_eq!(
            symbols.add("row.field", 9, false, SymbolVisibility::Public, None),
            SymbolTableResult::Ok
        );
        let registry = ModuleRegistry::new();
        let mut asm = AsmLine::new(&mut symbols, &registry);
        let id = |s: &str| Expr::Identifier(s.into(), Span::default());
        let value = AsmValue::String(vec![13, 17]);
        asm.set_value_symbol(
            "row",
            AsmValue::Record {
                scalar: Box::new(AsmValue::Scalar(2)),
                fields: vec![
                    ("field".into(), value.clone()),
                    ("other".into(), value.clone()),
                ],
            },
        );
        assert!(!asm.expression_uses_typed_value(&id("ROW.field")));
        assert_eq!(asm.value_symbol("row.FIELD"), Some(AsmValue::Scalar(9)));
        assert!(asm.expression_uses_typed_value(&id("row.other")));
        asm.push_loop_var("ROW", 5);
        assert!(!asm.expression_uses_typed_value(&id("row.other")));
        asm.pop_loop_var();
        asm.set_value_symbol("ROW.FIELD", value.clone());
        assert!(asm.expression_uses_typed_value(&id("row.field")));
        assert_eq!(asm.value_symbol("row.field"), Some(value));
    }

    #[test]
    fn typed_value_classification_follows_live_bindings_and_entry_provenance() {
        let mut symbols = SymbolTable::new();
        assert_eq!(
            symbols.add("item", 7, false, SymbolVisibility::Public, None),
            SymbolTableResult::Ok
        );
        let registry = ModuleRegistry::new();
        let mut asm = AsmLine::new(&mut symbols, &registry);
        let item = Expr::Identifier("item".into(), Span::default());
        let check = |asm: &AsmLine<'_>, expected, value| {
            assert_eq!(asm.expression_uses_typed_value(&item), expected);
            assert_eq!(AssemblerContext::value_symbol(asm, "item"), Some(value));
        };
        let address = |provenance| AsmValue::RelocatableScalar {
            value: 7,
            provenance,
        };
        check(&asm, false, AsmValue::Scalar(7));
        asm.layout
            .section_symbol_sections
            .insert("item".into(), "data".into());
        check(
            &asm,
            true,
            address(ScalarProvenance::Section("data".into())),
        );
        asm.layout.absolute_constant_symbols.insert("item".into());
        check(&asm, false, AsmValue::Scalar(7));
        asm.layout
            .symbol_relocations
            .insert("item".into(), ScalarProvenance::Unsupported);
        check(&asm, true, address(ScalarProvenance::Unsupported));
        let text = AsmValue::String(vec![1, 2]);
        asm.set_value_symbol("item", text.clone());
        check(&asm, true, text.clone());
        asm.push_loop_var("ITEM", 5);
        check(&asm, false, AsmValue::Scalar(5));
        asm.pop_loop_var();
        check(&asm, true, text);
    }
}
