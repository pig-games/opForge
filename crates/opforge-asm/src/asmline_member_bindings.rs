// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Select actual symbol owners before interpreting remaining member operations.
use super::asmline_constants::value_dependencies;
use super::*;

impl AsmLine<'_> {
    pub(super) fn track_declaration_block_owner(&mut self, name: &str) {
        if matches!(self.profile_phase, AsmProfilePhase::Pass2) {
            if self.active_sources.needs_declaration_order {
                self.declaration_block_owners
                    .insert(name.to_ascii_uppercase(), None);
            }
            return;
        }
        let owner = self.block_unit_stack.iter().rev().find_map(|(index, _)| {
            index
                .and_then(|index| self.reachable_blocks.get(index))
                .map(|block| block.symbol.clone())
        });
        // Assignment updates do not move a mutable declaration's source owner.
        self.declaration_block_owners
            .entry(name.to_ascii_uppercase())
            .or_insert(owner);
    }

    /// Only identifier/member chains are names. Indexes, calls and literals must
    /// retain their expression semantics rather than become textual symbols.
    pub(super) fn member_path(expr: &Expr) -> Option<Cow<'_, str>> {
        match expr {
            Expr::Identifier(name, _) | Expr::Register(name, _) => Some(Cow::Borrowed(name)),
            Expr::Member { base, field, .. } => {
                let mut path = Self::member_path(base)?.into_owned();
                path.push('.');
                path.push_str(field);
                Some(Cow::Owned(path))
            }
            _ => None,
        }
    }

    pub(super) fn member_owner_expression(&self, name: &str, span: Span) -> Option<Expr> {
        let (owner, tail) = self.member_owner(name)?;
        let mut expr = Expr::Identifier(owner, span);
        for field in tail.split('.').filter(|part| !part.is_empty()) {
            expr = Expr::Member {
                base: Box::new(expr),
                field: field.into(),
                span,
            };
        }
        Some(expr)
    }

    // Only evaluation needs a member expression. Deferral checks can use the
    // resolved owner directly, without building and then unwrapping the chain.
    fn member_owner<'n>(&self, name: &'n str) -> Option<(String, &'n str)> {
        if self.lookup_loop_var(name.split('.').next()?).is_some() {
            return None;
        }
        let mut prefix = name;
        loop {
            if self.lookup_loop_var(prefix).is_some() {
                return None;
            }
            let owner = match self.resolve_scoped_name(prefix) {
                Ok(Some(owner)) => Some(owner),
                Ok(None) => self.resolve_scoped_value_name(prefix),
                Err(_) => return None,
            };
            if let Some(owner) = owner {
                return Some((owner, &name[prefix.len()..]));
            }
            prefix = prefix.rsplit_once('.')?.0;
        }
    }

    /// Unresolved guards and forward module qualifiers can postpone owner
    /// selection during collection without providing a symbol or typed value.
    pub(super) fn member_binding_is_deferred(&self, expr: &Expr) -> bool {
        let Some(path) = Self::member_path(expr) else {
            return match expr {
                Expr::Member { base, .. } => {
                    // Non-name bases retain expression semantics. An unknown
                    // base has no scalar/record kind yet; defer it only while
                    // collecting provisional layout.
                    self.member_binding_is_deferred(base)
                        || self.member_base_has_undefined_dependencies(base)
                }
                Expr::Binary { left, right, .. }
                | Expr::Index {
                    base: left,
                    index: right,
                    ..
                } => {
                    self.member_binding_is_deferred(left) || self.member_binding_is_deferred(right)
                }
                Expr::Unary { expr, .. }
                | Expr::Immediate(expr, _)
                | Expr::Indirect(expr, _)
                | Expr::IndirectLong(expr, _) => self.member_binding_is_deferred(expr),
                Expr::List(items, _) | Expr::Tuple(items, _) | Expr::Call { args: items, .. } => {
                    items
                        .iter()
                        .any(|item| self.member_binding_is_deferred(item))
                }
                Expr::StructLiteral { fields, .. } => fields
                    .iter()
                    .any(|(_, value)| self.member_binding_is_deferred(value)),
                _ => false,
            };
        };
        // A forward import qualifier may later replace a scalar lexical prefix.
        // Defer this incomplete path during collection; finalized evaluation
        // must resolve the actual qualified owner or reject scalar members.
        if self.pass == 1
            && self.symbol_scope.module_active.is_some()
            && path.contains('.')
            && self.resolve_scoped_name(&path).ok().flatten().is_none()
            && self.member_owner(&path).is_some_and(|(owner, _)| {
                self.symbols.entry(&owner).is_some() && self.lookup_value_symbol(&owner).is_none()
            })
        {
            return true;
        }
        let path = path.to_ascii_uppercase();
        let owner = self.member_owner(&path).map(|(owner, _)| owner);
        if owner.is_none() {
            if let Expr::Member { base, .. } = expr {
                if self.member_base_has_undefined_dependencies(base) {
                    return true;
                }
            }
        }
        let owner = owner.unwrap_or_default();
        if self
            .deferred_value_names
            .contains(&owner.to_ascii_uppercase())
        {
            return true;
        }
        self.qualified_name_candidates(&path)
            .is_ok_and(|candidates| {
                candidates.into_iter().any(|candidate| {
                    let candidate = candidate.to_ascii_uppercase();
                    self.deferred_declaration_names.iter().any(|name| {
                        name.len() > owner.len()
                            && (candidate == *name || candidate.starts_with(&format!("{name}.")))
                    })
                })
            })
    }

    fn member_base_has_undefined_dependencies(&self, base: &Expr) -> bool {
        if self.pass != 1 {
            return false;
        }
        let mut names = Vec::new();
        value_dependencies(base, &mut names)
            && names.into_iter().any(|name| {
                self.lookup_loop_var(name).is_none()
                    && matches!(self.resolve_scoped_name(name), Ok(None))
            })
    }

    /// Only a dotted name or an expression containing one can require a
    /// different binding. Keep common leaves in the original syntax tree.
    pub(super) fn normalized_members<'e>(&self, expr: &'e Expr) -> Cow<'e, Expr> {
        match expr {
            Expr::Identifier(name, _) | Expr::Register(name, _) if !name.contains('.') => {
                return Cow::Borrowed(expr);
            }
            Expr::Number(..) | Expr::String(..) | Expr::Dollar(_) => return Cow::Borrowed(expr),
            _ => {}
        }
        let mut normalized = expr.clone();
        self.normalize_member_bindings(&mut normalized);
        Cow::Owned(normalized)
    }

    fn normalize_member_bindings(&self, expr: &mut Expr) {
        if let Some(path) = Self::member_path(expr) {
            if path.contains('.') {
                if let Some(normalized) = self.member_owner_expression(&path, expr_span(expr)) {
                    *expr = normalized;
                    return;
                }
            }
        }
        match expr {
            Expr::List(items, _) | Expr::Tuple(items, _) | Expr::Call { args: items, .. } => {
                for item in items {
                    self.normalize_member_bindings(item);
                }
            }
            Expr::Index { base, index, .. }
            | Expr::Binary {
                left: base,
                right: index,
                ..
            } => {
                self.normalize_member_bindings(base);
                self.normalize_member_bindings(index);
            }
            Expr::Member { base, .. }
            | Expr::Unary { expr: base, .. }
            | Expr::Indirect(base, _)
            | Expr::IndirectLong(base, _)
            | Expr::Immediate(base, _) => self.normalize_member_bindings(base),
            Expr::StructLiteral { fields, .. } => {
                for (_, value) in fields {
                    self.normalize_member_bindings(value);
                }
            }
            Expr::Ternary {
                cond,
                then_expr,
                else_expr,
                ..
            } => {
                for value in [cond, then_expr, else_expr] {
                    self.normalize_member_bindings(value);
                }
            }
            Expr::Range {
                start, end, step, ..
            } => {
                self.normalize_member_bindings(start);
                self.normalize_member_bindings(end);
                if let Some(step) = step {
                    self.normalize_member_bindings(step);
                }
            }
            _ => {}
        }
    }
}
