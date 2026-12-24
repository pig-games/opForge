// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Keep the lexical context at each use until all executed declarations are known.

use super::*;
use opcore::scope::ScopeStack;

/// Consecutive uses with the same owner can share a lexical snapshot. Scope
/// kind and anonymous counters are immaterial to spelling at each depth.
pub(crate) struct PendingReferences {
    source: Option<String>,
    module: Option<String>,
    section: Option<String>,
    scope: ScopeStack,
    names: Vec<PendingName>,
}

struct PendingName {
    name: Box<str>,
    searches: Box<[OwnerSearch]>,
}

enum OwnerSearch {
    /// End of a prefix in the original spelling, at a dot or the end.
    Lexical(usize),
    /// An import owns its qualifier even if its target is not defined yet.
    Imported(String),
}

impl PendingName {
    fn candidates<'a>(&'a self, scope: &'a ScopeStack) -> impl Iterator<Item = SymbolKey<'a>> + 'a {
        self.searches.iter().flat_map(move |search| {
            let depth = match search {
                OwnerSearch::Lexical(_) => scope.depth(),
                OwnerSearch::Imported(_) => 0,
            };
            (0..=depth).rev().map(move |d| match search {
                OwnerSearch::Lexical(end) => scope.key_at(d, &self.name[..*end]),
                OwnerSearch::Imported(name) => SymbolKey::Full(name),
            })
        })
    }
}

impl PendingReferences {
    pub(crate) fn resolve(self, symbols: &mut SymbolTable) {
        for reference in self.names {
            let target = reference
                .candidates(&self.scope)
                .find_map(|key| symbols.entry_for_key(key).map(|entry| entry.name.clone()))
                .or_else(|| {
                    let module = self.module.as_deref()?;
                    match symbols.resolve_imported_symbol(module, &reference.name) {
                        ImportedSymbolResolution::Resolved { full_name, .. } => Some(full_name),
                        ImportedSymbolResolution::Unresolved
                        | ImportedSymbolResolution::Ambiguous => None,
                    }
                });
            if let Some(target) = target {
                record_target(
                    symbols,
                    self.source.as_deref(),
                    self.module.as_deref(),
                    self.section.as_deref(),
                    &target,
                );
            }
        }
    }
}

fn record_target(
    symbols: &mut SymbolTable,
    source: Option<&str>,
    module: Option<&str>,
    section: Option<&str>,
    target: &str,
) {
    if let Some(source) = source {
        symbols.record_symbol_reference(source, target);
    } else if let Some(module) = module {
        symbols.record_unowned_reference(module, section.unwrap_or(""), target);
    }
}

impl AsmLine<'_> {
    pub(super) fn record_operand_references(&mut self, operands: &[Expr]) {
        if matches!(self.profile_phase, AsmProfilePhase::Pass2) {
            return;
        }
        for operand in operands {
            self.record_expr_references(operand);
        }
    }

    pub(super) fn record_expr_references(&mut self, expr: &Expr) {
        if let Some(path) = Self::member_path(expr) {
            if path.contains('.') {
                self.record_reference(&path, true);
                return;
            }
        }
        match expr {
            Expr::List(items, _) | Expr::Tuple(items, _) => {
                for item in items {
                    self.record_expr_references(item);
                }
            }
            Expr::Index { base, index, .. } => {
                self.record_expr_references(base);
                self.record_expr_references(index);
            }
            Expr::Member { base, field, .. } => {
                if let Some(base_name) = opcore::expression::expr_text(base) {
                    self.record_named_reference(&format!("{base_name}.{field}"));
                }
                self.record_expr_references(base);
            }
            Expr::StructLiteral {
                type_name,
                fields,
                span,
            } => {
                self.record_schema_replay_use(type_name, *span);
                for (_, value) in fields {
                    self.record_expr_references(value);
                }
            }
            Expr::Call { args, .. } => {
                for arg in args {
                    self.record_expr_references(arg);
                }
            }
            Expr::Indirect(inner, _)
            | Expr::Immediate(inner, _)
            | Expr::IndirectLong(inner, _)
            | Expr::Unary { expr: inner, .. } => self.record_expr_references(inner),
            Expr::Binary { left, right, .. } => {
                self.record_expr_references(left);
                self.record_expr_references(right);
            }
            Expr::Ternary {
                cond,
                then_expr,
                else_expr,
                ..
            } => {
                self.record_expr_references(cond);
                self.record_expr_references(then_expr);
                self.record_expr_references(else_expr);
            }
            Expr::Range {
                start, end, step, ..
            } => {
                self.record_expr_references(start);
                self.record_expr_references(end);
                if let Some(step) = step {
                    self.record_expr_references(step);
                }
            }
            Expr::Identifier(name, _) => self.record_named_reference(name),
            Expr::Number(_, _)
            | Expr::Register(_, _)
            | Expr::Placeholder(_)
            | Expr::Dollar(_)
            | Expr::String(_, _)
            | Expr::Error(_, _) => {}
        }
    }

    pub(crate) fn record_named_reference(&mut self, name: &str) {
        self.record_reference(name, false);
    }

    fn record_reference(&mut self, name: &str, member_path: bool) {
        // Iterators shadow declarations. A member uses its root as the binding.
        let root = if member_path {
            name.split('.').next().unwrap_or(name)
        } else {
            name
        };
        if self.lookup_loop_var(root).is_some() {
            return;
        }
        // Code outside a named block survives pruning even after a label
        // changes current_unit_symbol. Keep its references unowned.
        let source = if self
            .block_unit_stack
            .iter()
            .any(|(index, _)| index.is_some())
        {
            self.current_unit_symbol.as_deref()
        } else {
            None
        };
        let module = self.symbol_scope.module_active.as_deref();
        let section = self.layout.current_section.as_deref();
        if source.is_none() && module.is_none() {
            return;
        }
        if !member_path {
            if let Ok(Some(target)) = self.resolve_scoped_name(name) {
                record_target(self.symbols, source, module, section, &target);
                return;
            }
        }

        // A later declaration may own a longer member prefix. Fix import
        // decisions now, but look up each spelling only after the pass.
        let prefixes = if member_path {
            name.split('.').count()
        } else {
            1
        };
        let mut searches = Vec::with_capacity(prefixes);
        let mut prefix = name;
        loop {
            if prefix.contains('.') {
                match self.resolve_imported_name(prefix) {
                    Ok(Some(target)) => searches.push(OwnerSearch::Imported(target)),
                    Ok(None) => searches.push(OwnerSearch::Lexical(prefix.len())),
                    Err(_) => {} // An ambiguous prefix offered no candidates.
                }
            } else {
                searches.push(OwnerSearch::Lexical(prefix.len()));
            }
            if !member_path {
                break;
            }
            let Some((parent, _)) = prefix.rsplit_once('.') else {
                break;
            };
            prefix = parent;
        }

        let scope = &self.symbol_scope.scope_stack;
        let item = PendingName {
            name: name.into(),
            searches: searches.into_boxed_slice(),
        };
        if let Some(group) = self.pending_unit_references.last_mut() {
            if group.source.as_deref() == source
                && group.module.as_deref() == module
                && group.section.as_deref() == section
                && group.scope.path() == scope.path()
            {
                group.names.push(item);
                return;
            }
        }
        self.pending_unit_references.push(PendingReferences {
            source: source.map(str::to_owned),
            module: module.map(str::to_owned),
            section: section.map(str::to_owned),
            scope: scope.clone(),
            names: vec![item],
        });
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn deferred_owner_order_keeps_imports_absolute_and_member_prefixes_lexical() {
        let mut scope = ScopeStack::new();
        scope.push_named("A.β").unwrap();
        let item = PendingName {
            name: "dev.field.lo".into(),
            searches: Box::new([
                OwnerSearch::Imported("io.port.field.lo".into()),
                OwnerSearch::Lexical("dev.field".len()),
                OwnerSearch::Lexical("dev".len()),
            ]),
        };
        let candidates: Vec<_> = item.candidates(&scope).map(SymbolKey::spelling).collect();
        assert_eq!(
            candidates,
            [
                "io.port.field.lo",
                "A.β.dev.field",
                "A.dev.field",
                "dev.field",
                "A.β.dev",
                "A.dev",
                "dev",
            ]
        );
    }
}
