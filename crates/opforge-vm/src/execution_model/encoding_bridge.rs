use super::selector_bridge::SelectorInput;
use super::*;

#[derive(Clone, Copy)]
enum InstructionSpelling {
    Canonical,
    Source,
}

fn package_expr_is_register(
    model: &HierarchyExecutionModel,
    resolved: &ResolvedHierarchy,
    expr: &Expr,
) -> bool {
    match expr {
        Expr::Register(_, _) => true,
        Expr::Identifier(id, _) => model
            .core
            .register_encoding_for_resolved(resolved, id)
            .is_some(),
        _ => false,
    }
}

fn package_shape_input<'a>(
    model: &HierarchyExecutionModel,
    resolved: &ResolvedHierarchy,
    operands: &'a [Expr],
) -> SelectorInput<'a> {
    fn value(expr: &Expr) -> &Expr {
        match expr {
            Expr::Immediate(inner, _) => inner,
            _ => expr,
        }
    }

    let register = |expr: &Expr| package_expr_is_register(model, resolved, expr);
    let component = |expr: &Expr| match expr {
        Expr::Immediate(_, _) => "immediate",
        expr if register(expr) => "register",
        _ => "direct",
    };
    let (shape_key, expr0, expr1) = match operands {
        [] => ("implied".into(), None, None),
        [expr] => (component(expr).into(), Some(value(expr)), None),
        // In a pair the destination is unwrapped only for register_immediate.
        [Expr::Immediate(inner, _), dest] => {
            let key = if register(dest) {
                "immediate_register"
            } else {
                "immediate_direct"
            };
            (key.into(), Some(inner.as_ref()), Some(dest))
        }
        [left, right] => {
            let (key, dest) = match (register(left), register(right), right) {
                (true, true, _) => ("register_register", right),
                (true, false, Expr::Immediate(inner, _)) => ("register_immediate", inner.as_ref()),
                (true, false, _) => ("register_direct", right),
                (false, true, _) => ("direct_register", right),
                (false, false, _) => ("direct_direct", right),
            };
            (key.into(), Some(left), Some(dest))
        }
        [first, second, ..] => {
            let key = operands.iter().map(component).collect::<Vec<_>>().join("_");
            (key.into(), Some(value(first)), Some(value(second)))
        }
    };
    SelectorInput {
        shape_key,
        expr0,
        expr1,
        extra_exprs: operands.get(2..).unwrap_or_default(),
        force: None,
    }
}

impl HierarchyExecutionModel {
    pub fn encode_instruction(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
        mnemonic: &str,
        operands: &dyn OperandSet,
    ) -> Result<Option<Vec<u8>>, RuntimeBridgeError> {
        let candidates = operands.vm_encode_candidates();
        let adapter = OperandSetInstructionAdapter {
            cpu_id,
            dialect_override,
            mnemonic,
            candidates: candidates.as_slice(),
        };
        self.encode_portable_instruction(&adapter)
    }

    pub fn encode_portable_instruction(
        &self,
        request: &dyn PortableInstructionAdapter,
    ) -> Result<Option<Vec<u8>>, RuntimeBridgeError> {
        let resolved = self.pipeline_for_request(request.cpu_id(), request.dialect_override())?;
        let candidates = request.vm_encode_candidates();
        if candidates.is_empty() {
            return Ok(None);
        }
        self.enforce_candidate_budget(candidates)?;
        self.encode_candidates(&resolved, request.mnemonic(), candidates)
    }

    pub fn encode_instruction_from_exprs(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
        mnemonic: &str,
        operands: &[Expr],
        ctx: &dyn AssemblerContext,
    ) -> Result<Option<Vec<u8>>, RuntimeBridgeError> {
        self.encode_instruction_from_exprs_with_effects(
            cpu_id,
            dialect_override,
            mnemonic,
            operands,
            ctx,
        )
        .map(|result| result.map(|(bytes, _)| bytes))
    }

    pub fn encode_instruction_from_exprs_with_effects(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
        mnemonic: &str,
        operands: &[Expr],
        ctx: &dyn AssemblerContext,
    ) -> Result<
        Option<(Vec<u8>, crate::runtime_model_types::VmInstructionEffects)>,
        RuntimeBridgeError,
    > {
        self.encode_expr_instruction(
            cpu_id,
            dialect_override,
            mnemonic,
            operands,
            ctx,
            InstructionSpelling::Canonical,
        )
    }

    /// Encode original source spelling with the selected dialect.
    pub fn encode_source_instruction_from_exprs_with_effects(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
        mnemonic: &str,
        operands: &[Expr],
        ctx: &dyn AssemblerContext,
    ) -> Result<
        Option<(Vec<u8>, crate::runtime_model_types::VmInstructionEffects)>,
        RuntimeBridgeError,
    > {
        let result = self.encode_expr_instruction(
            cpu_id,
            dialect_override,
            mnemonic,
            operands,
            ctx,
            InstructionSpelling::Source,
        )?;
        if result.is_some() {
            return Ok(result);
        }

        let resolved = self.pipeline_for_request(cpu_id, dialect_override)?;
        let input = package_shape_input(self, &resolved, operands);
        if let Some(diagnostic) =
            self.package_structural_rejection(&resolved, mnemonic, &input, ctx)?
        {
            return Err(RuntimeBridgeError::InstructionDiagnostic(diagnostic));
        }
        let code = format!(
            "{}{}",
            package::UNKNOWN_MNEMONIC_DIAGNOSTIC_PREFIX,
            resolved.family_id
        );
        if self.has_declared_diagnostic_code(&code)
            && !self.supports_mnemonic(cpu_id, dialect_override, mnemonic)?
        {
            let message = self.diag_message(
                &code,
                "unsupported instruction mnemonic",
                &[("source_mnemonic", mnemonic)],
            );
            let span = operands.first().map(opcore::expression::expr_span);
            return Err(RuntimeBridgeError::InstructionDiagnostic(
                crate::runtime_diagnostics::RuntimeBridgeDiagnostic::new(code, message, span),
            ));
        }

        Ok(None)
    }

    fn encode_expr_instruction(
        &self,
        cpu_id: &str,
        dialect_override: Option<&str>,
        mnemonic: &str,
        operands: &[Expr],
        ctx: &dyn AssemblerContext,
        spelling: InstructionSpelling,
    ) -> Result<
        Option<(Vec<u8>, crate::runtime_model_types::VmInstructionEffects)>,
        RuntimeBridgeError,
    > {
        let resolved = self.pipeline_for_request(cpu_id, dialect_override)?;
        let supplied = if let Some(resolver) = self.expr_resolver_entry(&resolved.family_id) {
            types::target_callbacks::attempt(
                "family_candidate_resolver",
                &resolved.family_id,
                &resolved.cpu_id,
                mnemonic,
            )
            .map_err(RuntimeBridgeError::Resolve)?;
            match spelling {
                InstructionSpelling::Canonical => resolver
                    .resolver
                    .resolve_candidates(self, &resolved, mnemonic, operands, ctx)?
                    .map(|candidates| (std::borrow::Cow::Borrowed(mnemonic), candidates)),
                InstructionSpelling::Source => resolver
                    .resolver
                    .resolve_source_candidates(self, &resolved, mnemonic, operands, ctx)?
                    .map(|(mapped, candidates)| (std::borrow::Cow::Owned(mapped), candidates)),
            }
        } else {
            None
        };
        let encoded = if let Some((name, candidates)) = supplied {
            self.enforce_candidate_budget(&candidates)?;
            self.core
                .encode_candidates_with_effects(&resolved, &name, &candidates)?
        } else {
            let input = package_shape_input(self, &resolved, operands);
            let mut selected =
                self.select_candidates_from_package_shape(&resolved, mnemonic, input, ctx)?;
            if selected.is_none() {
                // The portable source package resolves spelling aliases before
                // selection. Let the canonical/host route use the same declared
                // alias when no direct candidate exists, without duplicating
                // the entire encode plan for an alternate spelling.
                if let Some(crate::selector_vm::PortableSelectorOutcome::Target(target)) =
                    self.core.resolve_selector_choice(&resolved, mnemonic)?
                {
                    if !target.eq_ignore_ascii_case(mnemonic) {
                        let input = package_shape_input(self, &resolved, operands);
                        selected = self
                            .select_candidates_from_package_shape(&resolved, &target, input, ctx)?;
                    }
                }
            }
            let Some(selected) = selected else {
                return Ok(None);
            };
            self.enforce_candidate_budget(&selected.candidates)?;
            self.core.encode_selected_candidates(
                selected.owners,
                selected.mnemonic_id,
                &selected.candidates,
            )?
        };
        match encoded {
            Some(result) => Ok(Some(result)),
            None => {
                let upper = mnemonic.to_ascii_uppercase();
                let fallback = format!("missing VM program for {}", upper);
                let message = self.diag_message(
                    DIAG_OPTHREAD_MISSING_VM_PROGRAM,
                    fallback.as_str(),
                    &[("mnemonic", upper.as_str())],
                );
                Err(RuntimeBridgeError::Resolve(message))
            }
        }
    }

    pub fn supports_expr_resolution_for_family(&self, family_id: &str) -> bool {
        self.expr_resolver_entry(family_id).is_some()
    }

    pub fn expr_resolution_is_strict_for_family(&self, family_id: &str) -> bool {
        self.expr_resolver_entry(family_id)
            .map(|entry| entry.strict)
            .unwrap_or(false)
    }

    pub fn defer_native_diagnostics_on_expr_none(&self, family_id: &str) -> bool {
        self.expr_resolver_entry(family_id)
            .map(|entry| entry.defer_native_diagnostics_on_none)
            .unwrap_or(false)
    }

    pub fn selector_gate_only_expr_runtime_for_cpu(&self, cpu_id: &str) -> bool {
        if self
            .core
            .selector_gate_only_expr_runtime_cpus
            .contains(cpu_id)
        {
            return true;
        }
        self.core
            .selector_gate_only_expr_runtime_cpus
            .contains(cpu_id.to_ascii_lowercase().as_str())
    }

    pub fn register_expr_resolver_for_family(
        &mut self,
        family_id: &str,
        resolver: ExprResolverFn,
    ) -> Option<Box<dyn FamilyExprResolver>> {
        self.register_expr_resolver_for_family_with_strict_mode(family_id, resolver, true)
    }

    pub fn register_family_expr_resolver(
        &mut self,
        resolver: Box<dyn FamilyExprResolver>,
    ) -> Option<Box<dyn FamilyExprResolver>> {
        self.register_family_expr_resolver_with_strict_mode(resolver, true)
    }

    fn register_expr_resolver_for_family_with_strict_mode(
        &mut self,
        family_id: &str,
        resolver: ExprResolverFn,
        strict: bool,
    ) -> Option<Box<dyn FamilyExprResolver>> {
        let key = family_id.to_ascii_lowercase();
        self.expr_resolvers
            .insert(
                key.clone(),
                ExprResolverEntry {
                    resolver: Box::new(FnFamilyExprResolver {
                        family_id: key,
                        resolver,
                    }),
                    strict,
                    defer_native_diagnostics_on_none: false,
                },
            )
            .map(|entry| entry.resolver)
    }

    fn register_family_expr_resolver_with_strict_mode(
        &mut self,
        resolver: Box<dyn FamilyExprResolver>,
        strict: bool,
    ) -> Option<Box<dyn FamilyExprResolver>> {
        let key = resolver.family_id().to_ascii_lowercase();
        self.expr_resolvers
            .insert(
                key,
                ExprResolverEntry {
                    resolver,
                    strict,
                    defer_native_diagnostics_on_none: false,
                },
            )
            .map(|entry| entry.resolver)
    }

    fn expr_resolver_entry(&self, family_id: &str) -> Option<&ExprResolverEntry> {
        if let Some(entry) = self.expr_resolvers.get(family_id) {
            return Some(entry);
        }
        self.expr_resolvers
            .get(family_id.to_ascii_lowercase().as_str())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn package_shapes_preserve_immediate_destinations_for_direct_pairs() {
        let mut registry = registry::registry::ModuleRegistry::new();
        families::register_mos6502_family_stack(&mut registry);
        let model = HierarchyExecutionModel::from_registry(&registry).unwrap();
        let resolved = model.resolve_pipeline("m6502", None).unwrap();
        let span = Span::default();
        let direct = Expr::Number("7".into(), span);
        let immediate = Expr::Immediate(Box::new(direct.clone()), span);
        let reg = Expr::Register("X".into(), span);
        for (operands, key, wrapped) in [
            (
                vec![direct.clone(), immediate.clone()],
                "direct_direct",
                true,
            ),
            (
                vec![immediate.clone(), immediate.clone()],
                "immediate_direct",
                true,
            ),
            (vec![reg, immediate.clone()], "register_immediate", false),
            (
                vec![direct, immediate.clone(), immediate],
                "direct_immediate_immediate",
                false,
            ),
        ] {
            let input = package_shape_input(&model, &resolved, &operands);
            assert_eq!(input.shape_key, key);
            assert!(!matches!(input.expr0, Some(Expr::Immediate(..))));
            assert_eq!(matches!(input.expr1, Some(Expr::Immediate(..))), wrapped);
            if let Some(third) = operands.get(2) {
                assert!(std::ptr::eq(&input.extra_exprs[0], third));
                assert!(matches!(input.expr(2), Some(Expr::Number(..))));
            }
        }
    }
}
