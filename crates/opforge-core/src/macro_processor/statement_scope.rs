// SPDX-License-Identifier: GPL-3.0-or-later
//! Statements visible to one macro processor. A declaration's original name
//! survives import. The VM matches the alias visible to the caller.
use super::{MacroProcessor, NativeStatementExport, StatementDef, StatementSupportHooks};
use crate::text_utils::to_upper;
use std::collections::HashMap;
use std::sync::{Arc, OnceLock};

type Definitions = HashMap<String, Vec<Arc<StatementDef>>>;

#[derive(Debug, Clone, Default)]
struct Statements {
    by_name: Definitions,
    visible: OnceLock<Arc<[NativeStatementExport]>>,
}

#[derive(Debug, Clone)]
pub(super) struct StatementSupport {
    pub(super) hooks: StatementSupportHooks,
    // Most processors never receive any statements.
    statements: Option<Box<Statements>>,
}

impl StatementSupport {
    pub(super) fn new(hooks: StatementSupportHooks) -> Self {
        Self {
            hooks,
            statements: None,
        }
    }

    pub(super) fn definitions(&self) -> Option<&Definitions> {
        self.statements.as_ref().map(|s| &s.by_name)
    }

    // All mutations go through this accessor or take the entire table.
    fn definitions_mut(&mut self) -> &mut Definitions {
        let table = self.statements.get_or_insert_with(Default::default);
        table.visible.take();
        &mut table.by_name
    }

    pub(super) fn define(&mut self, def: StatementDef) {
        self.definitions_mut()
            .entry(to_upper(&def.keyword))
            .or_default()
            .push(Arc::new(def));
    }

    pub(super) fn seed_from(&mut self, source: &Self) {
        let Some(definitions) = source.definitions() else {
            return;
        };
        let target = self.definitions_mut();
        for (name, defs) in definitions {
            let current = target.entry(name.clone()).or_default();
            for def in defs {
                if !current.iter().any(|existing| {
                    existing.signature == def.signature
                        && existing.keyword == def.keyword
                        && existing.required_syntax == def.required_syntax
                        && existing.body == def.body
                        && existing.origins == def.origins
                }) {
                    current.push(def.clone());
                }
            }
        }
    }

    fn visible(&self) -> &[NativeStatementExport] {
        let Some(table) = self.statements.as_ref() else {
            return &[];
        };
        table.visible.get_or_init(|| {
            table
                .by_name
                .iter()
                .flat_map(|(name, defs)| {
                    defs.iter().map(move |def| NativeStatementExport {
                        keyword: name.clone(),
                        definition: def.clone(),
                    })
                })
                .collect()
        })
    }
}

impl MacroProcessor {
    pub(super) fn visible_statements(&self) -> &[NativeStatementExport] {
        self.statement_support
            .as_ref()
            .map_or(&[], StatementSupport::visible)
    }

    pub fn statement_defs(&self) -> Vec<NativeStatementExport> {
        self.visible_statements().to_vec()
    }

    pub fn has_statement(&self, name: &str) -> bool {
        self.statement_support
            .as_ref()
            .and_then(StatementSupport::definitions)
            .is_some_and(|defs| defs.contains_key(&to_upper(name)))
    }

    fn inject_statement_group(&mut self, name: String, defs: Vec<Arc<StatementDef>>) {
        self.injected_names.insert(name.clone());
        self.statement_support
            .as_mut()
            .expect("statement support enabled")
            .definitions_mut()
            .insert(name, defs);
    }

    pub fn inject_statement_defs_from(
        &mut self,
        exports: &[NativeStatementExport],
        names: &[String],
        imported_names: &[String],
    ) {
        for (name, imported_name) in names.iter().zip(imported_names) {
            let upper = to_upper(name);
            let public_defs: Vec<_> = exports
                .iter()
                .filter(|def| def.keyword == upper && def.visibility().is_public())
                .map(|def| def.definition.clone())
                .collect();
            if !public_defs.is_empty() {
                self.inject_statement_group(to_upper(imported_name), public_defs);
            }
        }
    }

    pub fn inject_all_statement_defs(&mut self, exports: &[NativeStatementExport]) {
        self.inject_public_statements(exports, str::to_owned);
    }

    pub fn inject_qualified_statement_defs(
        &mut self,
        exports: &[NativeStatementExport],
        qualifier: &str,
    ) {
        self.inject_public_statements(exports, |name| to_upper(&format!("{qualifier}.{name}")));
    }

    fn inject_public_statements(
        &mut self,
        exports: &[NativeStatementExport],
        key: impl Fn(&str) -> String,
    ) {
        let mut groups = Definitions::new();
        for def in exports.iter().filter(|d| d.visibility().is_public()) {
            groups
                .entry(key(def.keyword()))
                .or_default()
                .push(def.definition.clone());
        }
        for (name, defs) in groups {
            self.inject_statement_group(name, defs);
        }
    }

    pub fn take_native_statement_defs(&mut self) -> Vec<NativeStatementExport> {
        let Some(table) = self
            .statement_support
            .as_mut()
            .and_then(|s| s.statements.take())
        else {
            return Vec::new();
        };
        let mut exports = Vec::new();
        for (name, defs) in table.by_name {
            if self.injected_names.contains(&name) {
                continue;
            }
            for def in defs {
                exports.push(NativeStatementExport {
                    keyword: def.keyword.clone(),
                    definition: def,
                });
            }
        }
        exports
    }
}
