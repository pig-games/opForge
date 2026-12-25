// SPDX-License-Identifier: GPL-3.0-or-later
//! Bind literal helper calls once the entire defining module is known.
//! The private table never participates in direct caller lookup or re-export.
use super::*;
use types::source_map::SourceOrigin;

type MacroScope<'a> = (&'a HashMap<String, MacroDef>, &'a [Option<String>]);

#[derive(Debug, Default)]
pub(super) struct PrivateTemplates {
    pub(super) macros: HashMap<String, MacroDef>,
    statements: Vec<NativeStatementExport>,
}

impl MacroExports {
    pub fn bind_private_templates(
        &mut self,
        module: &str,
        statements: &mut [NativeStatementExport],
    ) {
        if !self.macros.values().any(|def| def.visibility.is_public())
            && !statements.iter().any(|def| def.visibility().is_public())
        {
            return;
        }
        let macros: HashSet<_> = self
            .macros
            .iter()
            .filter(|(_, def)| !def.visibility.is_public())
            .map(|(key, _)| key.clone())
            .collect();
        let keys: HashSet<_> = statements
            .iter()
            .filter(|def| !def.visibility().is_public())
            .map(|def| to_upper(def.keyword()))
            .collect();
        if macros.is_empty() && keys.is_empty() {
            return;
        }
        let owner: Arc<str> = module.into();
        let mut used = false;
        let mut bind = |body: &[String], origins: &mut [SourceOrigin]| {
            for (row, site) in body.iter().zip(origins) {
                let code = crate::text_utils::split_comment(row).0;
                let (_, offset, _) = macro_processor_args_subst::parse_label(code);
                let operation = code[offset..].trim_start();
                let dot_call = operation.strip_prefix('.').is_some_and(|tail| {
                    let mut cursor = crate::text_utils::Cursor::new(tail);
                    cursor
                        .take_ident()
                        .is_some_and(|name| macros.contains(&to_upper(&name)))
                });
                let head = if code.starts_with(char::is_whitespace) {
                    code.trim_start()
                } else {
                    operation
                };
                let statement = !keys.is_empty()
                    && !head.starts_with('.')
                    && keys.iter().any(|key| {
                        head.get(..key.len())
                            .is_some_and(|prefix| prefix.eq_ignore_ascii_case(key))
                    });
                if dot_call || statement {
                    site.template_owner = Some(owner.clone());
                    used = true;
                }
            }
        };
        for def in self.macros.values_mut() {
            bind(&def.body, &mut def.origins);
        }
        for item in &mut *statements {
            let def = Arc::make_mut(&mut item.definition);
            bind(&def.body, &mut def.origins);
        }
        if used {
            let private = PrivateTemplates {
                macros: macros
                    .into_iter()
                    .map(|name| (name.clone(), self.macros[&name].clone()))
                    .collect(),
                statements: statements
                    .iter()
                    .filter(|def| !def.visibility().is_public())
                    .cloned()
                    .collect(),
            };
            self.private = Some((owner, Arc::new(private)));
        }
    }
}

impl MacroProcessor {
    pub(super) fn import_dependencies(&mut self, exports: &MacroExports) {
        if let Some((id, helpers)) = &exports.private {
            self.private.insert(id.clone(), helpers.clone());
        }
    }

    pub(super) fn macro_scope_for(
        &self,
        owner: Option<&str>,
        line: u32,
    ) -> Result<MacroScope<'_>, MacroError> {
        let Some(owner) = owner else {
            return Ok((&self.macros, &self.namespace_stack));
        };
        // A bound call must never fall back to caller lookup, even if a
        // processor was seeded without the corresponding module.
        let defs = self.private.get(owner).ok_or_else(|| {
            MacroError::new("Missing private template dependency", Some(line), Some(1))
        })?;
        Ok((&defs.macros, &[]))
    }

    pub fn statement_defs_for(&self, site: &SourceOrigin) -> Vec<NativeStatementExport> {
        self.visible_statements_for(site).to_vec()
    }

    /// Private helper calls use only the table of their defining module.
    pub fn visible_statements_for(&self, site: &SourceOrigin) -> &[NativeStatementExport] {
        if let Some(private) = site
            .template_owner
            .as_ref()
            .and_then(|id| self.private.get(id))
        {
            &private.statements
        } else {
            self.visible_statements()
        }
    }
}
