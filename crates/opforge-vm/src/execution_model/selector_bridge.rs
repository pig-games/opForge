use super::selector_plan::Plan;
use crate::runtime_model_core::{
    lowercase_key, ModeSelectorKey, RuntimeModelCore, ScopedOwnerOrder,
};
use families::hd6309::HD6309CpuHandler;
use families::intel8080::selector::zilog_candidate_from_source;
use families::intel8080::vm_encode_candidates_from_exprs as intel8080_vm_encode_candidates_from_exprs;
use families::m65816::input_shape_requires_runtime_family_support as m65816_input_shape_requires_runtime_family_support;
use families::m6800::module::vm_encode_candidates_for_operands as vm_candidates_m6800;
use families::m6800::M6800FamilyHandler;
use families::m6809::M6809CpuHandler;
use families::mos6502::{
    selector_input_for_cpu as mos6502_selector_input_from_exprs,
    OperandForce as Mos6502OperandForce,
};
use opcore::parser::Expr;
use package::ModeSelectorDescriptor;
use registry::family::{expr_has_unstable_symbols, AssemblerContext, CpuHandler, FamilyHandler};
use registry::registry::VmEncodeCandidate;
use std::collections::HashMap;
use std::sync::OnceLock;

use super::selector_encoding::{selector_to_candidate, structural_rejection};
use super::{
    FamilyExprResolver, HierarchyExecutionModel, ResolvedHierarchy, RuntimeBridgeError,
    SelectorOperandForce, SourceInstructionCandidates,
};
use crate::vm_opcore::AssemblerScalar;

#[derive(Debug)]
pub(super) struct Intel8080ExprResolver;

impl FamilyExprResolver for Intel8080ExprResolver {
    fn family_id(&self) -> &str {
        "intel8080"
    }

    fn resolve_candidates(
        &self,
        model: &HierarchyExecutionModel,
        resolved: &ResolvedHierarchy,
        mnemonic: &str,
        operands: &[Expr],
        ctx: &dyn AssemblerContext,
    ) -> Result<Option<Vec<VmEncodeCandidate>>, RuntimeBridgeError> {
        model.select_candidates_from_exprs_intel8080(resolved, mnemonic, operands, ctx)
    }

    fn resolve_source_candidates(
        &self,
        model: &HierarchyExecutionModel,
        resolved: &ResolvedHierarchy,
        mnemonic: &str,
        operands: &[Expr],
        ctx: &dyn AssemblerContext,
    ) -> Result<Option<SourceInstructionCandidates>, RuntimeBridgeError> {
        let mapped = zilog_candidate_from_source(
            resolved.cpu_id.as_str(),
            resolved.dialect_id.as_str(),
            mnemonic,
            operands,
            ctx,
        )
        .map_err(RuntimeBridgeError::Resolve)?;
        match mapped {
            Some((mnemonic, candidate)) => Ok(Some((mnemonic, vec![candidate]))),
            None => self
                .resolve_candidates(model, resolved, mnemonic, operands, ctx)
                .map(|result| result.map(|candidates| (mnemonic.to_owned(), candidates))),
        }
    }
}

/// Static widening policy belongs to one owner, mnemonic and operand shape.
/// Symbol stability and relocation eligibility still depend on the current pass.
#[derive(Clone, Copy, Debug, Default)]
struct SelectorWidths {
    widest: u8,
    checked_branch: bool,
}

impl SelectorWidths {
    fn for_rows(
        core: &RuntimeModelCore,
        key: ModeSelectorKey,
        rows: &[ModeSelectorDescriptor],
    ) -> Self {
        if !rows.iter().any(|row| row.unstable_widen) {
            return Self::default();
        }
        let (tag, owner, mnemonic, _) = key;
        let widest = rows
            .iter()
            .filter_map(|row| {
                let mode = core.interned_id(&row.mode_key.to_ascii_lowercase())?;
                core.vm_programs
                    .contains_key(&(tag, owner, mnemonic, mode))
                    .then_some(row.width_rank)
            })
            .max()
            .unwrap_or_default();
        let checked_branch = rows.iter().any(|row| {
            row.unstable_widen
                && widest > row.width_rank
                && row
                    .operand_plan
                    .strip_prefix(package::MODE_SELECTOR_PLAN_SEMANTIC_BRANCH_PREFIX)
                    .and_then(|spec| spec.split_once(package::MODE_SELECTOR_PLAN_INPUT_SEPARATOR))
                    .and_then(|(_, inputs)| inputs.split(',').nth(1))
                    .is_some_and(|target| {
                        matches!(package::branch_target_value_program(target), Ok(Some(_)))
                    })
        });
        Self {
            widest,
            checked_branch,
        }
    }
}

type PlanSlot = OnceLock<Result<Plan, String>>;

#[derive(Debug)]
pub(super) struct SelectorGroup {
    widths: SelectorWidths,
    rows: Vec<ModeSelectorDescriptor>,
    plans: OnceLock<Box<[PlanSlot]>>,
}

impl SelectorGroup {
    // Keep the package's original row storage. Only used groups need slots,
    // and only an attempted candidate needs its strings decoded.
    fn plan(&self, index: usize) -> &Result<Plan, String> {
        let slots = self
            .plans
            .get_or_init(|| (0..self.rows.len()).map(|_| PlanSlot::new()).collect());
        slots[index].get_or_init(|| Plan::decode(&self.rows[index].operand_plan))
    }
}

/// The executor takes ownership of the ordered descriptors so a single
/// lookup finds the widening policy, rows and plans. Standalone cores used
/// for package export retain their original descriptor representation.
pub(super) fn take_selector_groups(
    core: &mut RuntimeModelCore,
) -> HashMap<ModeSelectorKey, SelectorGroup> {
    std::mem::take(&mut core.mode_selectors)
        .into_iter()
        .map(|(key, rows)| {
            let widths = SelectorWidths::for_rows(core, key, &rows);
            (
                key,
                SelectorGroup {
                    widths,
                    rows,
                    plans: OnceLock::new(),
                },
            )
        })
        .collect()
}

// Only package selection has already resolved the mnemonic and owner IDs.
// A family resolver may supply a different mnemonic for the encoding table.
pub(super) struct PackageSelection {
    pub(super) owners: ScopedOwnerOrder,
    pub(super) mnemonic_id: u32,
    pub(super) candidates: Vec<VmEncodeCandidate>,
}

pub(super) struct SelectorInput<'a> {
    pub(super) shape_key: std::borrow::Cow<'a, str>,
    pub(super) expr0: Option<&'a Expr>,
    pub(super) expr1: Option<&'a Expr>,
    pub(super) extra_exprs: &'a [Expr],
    pub(super) force: Option<SelectorOperandForce>,
}

impl<'a> SelectorInput<'a> {
    pub(super) fn expr(&self, index: usize) -> Option<&'a Expr> {
        match index {
            0 => self.expr0,
            1 => self.expr1,
            _ => self.extra_exprs.get(index - 2).map(|expr| match expr {
                Expr::Immediate(inner, _) => inner.as_ref(),
                expr => expr,
            }),
        }
    }

    pub(super) fn indirect_tuple(&self, index: usize) -> Option<&'a [Expr]> {
        let Expr::Indirect(inner, _) = self.expr(index)? else {
            return None;
        };
        let Expr::Tuple(items, _) = inner.as_ref() else {
            return None;
        };
        Some(items)
    }

    pub(super) fn expr_count(&self) -> usize {
        usize::from(self.expr0.is_some())
            + usize::from(self.expr1.is_some())
            + self.extra_exprs.len()
    }
}

// A candidate often asks for the same two registers in several forms.
// Cache only the immutable model result, including a miss, for this lookup.
// Keep the length distinct so embedded zero bytes cannot alias a shorter ID.
#[derive(Clone, Copy)]
struct RegisterLookup {
    id: [u8; 8],
    len: u8,
    value: Option<crate::operand_record_vm::PortableRegisterRef>,
}

pub(super) struct SelectorExprContext<'a> {
    // Selectors, registers and programs on this operand list share one
    // package hierarchy, including misses at any of the three levels.
    pub(super) owners: ScopedOwnerOrder,
    registers: std::cell::Cell<[Option<RegisterLookup>; 2]>,
    pub(super) model: &'a HierarchyExecutionModel,
    pub(super) resolved: &'a ResolvedHierarchy,
    pub(super) assembler_ctx: &'a dyn AssemblerContext,
    pub(super) use_portable_eval: bool,
    primary: Option<&'a Expr>,
    compiled: std::cell::OnceCell<Result<AssemblerScalar<'a>, String>>,
}

impl<'a> SelectorExprContext<'a> {
    pub(super) fn register(
        &self,
        id: &str,
    ) -> Option<crate::operand_record_vm::PortableRegisterRef> {
        let lookup = || {
            self.model
                .core
                .register_encoding_with_owners(id, || self.owners)
        };
        let mut bytes = [0; 8];
        if id.len() > bytes.len() {
            return lookup();
        }
        let recent = self.registers.get();
        for entry in recent.into_iter().flatten() {
            if &entry.id[..usize::from(entry.len)] == id.as_bytes() {
                return entry.value;
            }
        }
        let value = lookup();
        bytes[..id.len()].copy_from_slice(id.as_bytes());
        let entry = RegisterLookup {
            id: bytes,
            len: id.len() as u8,
            value,
        };
        self.registers.set([Some(entry), recent[0]]);
        value
    }

    fn is_unknown_symbol_error(message: &str) -> bool {
        let trimmed = message.trim_start();
        trimmed == "ope004" || trimmed.starts_with("ope004:")
    }

    fn allows_host_eval_compat_fallback(message: &str) -> bool {
        Self::is_unknown_symbol_error(message)
    }

    pub(super) fn new(
        model: &'a HierarchyExecutionModel,
        resolved: &'a ResolvedHierarchy,
        assembler_ctx: &'a dyn AssemblerContext,
        primary: Option<&'a Expr>,
    ) -> Self {
        let use_portable_eval =
            crate::rollout::package_runtime_default_enabled_for_family(resolved.family_id.as_str())
                && !assembler_ctx.force_host_expression_eval(resolved.family_id.as_str());
        Self {
            model,
            resolved,
            assembler_ctx,
            use_portable_eval,
            owners: model.scoped_owner_lookup_order(resolved),
            registers: std::cell::Cell::default(),
            primary,
            compiled: std::cell::OnceCell::new(),
        }
    }

    fn run_scalar<T>(
        &self,
        expr: &Expr,
        run: impl FnOnce(&AssemblerScalar<'a>, &dyn AssemblerContext) -> Result<T, String>,
        fallback: impl FnOnce() -> Result<T, String>,
    ) -> Result<T, String> {
        let compile = || {
            AssemblerScalar::compile(
                self.model,
                &self.resolved.cpu_id,
                Some(&self.resolved.dialect_id),
                expr,
            )
        };
        // Only the exact immutable first operand is shared across candidates.
        // Subexpressions and temporary projections keep their own programs.
        let result = if self.primary.is_some_and(|root| std::ptr::eq(root, expr)) {
            self.compiled
                .get_or_init(compile)
                .as_ref()
                .map_err(Clone::clone)
                .and_then(|program| run(program, self.assembler_ctx))
        } else {
            compile().and_then(|program| run(&program, self.assembler_ctx))
        };
        match result {
            Err(message)
                if expr_uses_current_address(expr)
                    || Self::allows_host_eval_compat_fallback(&message) =>
            {
                fallback()
            }
            other => other,
        }
    }

    pub(super) fn eval_expr(&self, expr: &Expr) -> Result<i64, String> {
        let host_eval = || self.assembler_ctx.eval_expr(expr);
        if !self.use_portable_eval {
            return host_eval();
        }
        self.run_scalar(expr, AssemblerScalar::evaluate, host_eval)
    }

    pub(super) fn has_unstable_symbols(&self, expr: &Expr) -> Result<bool, String> {
        if !self.use_portable_eval {
            return Ok(expr_has_unstable_symbols(expr, self.assembler_ctx));
        }
        self.portable_structural_expr_has_unstable_symbols(expr)
    }

    fn portable_structural_expr_has_unstable_symbols(&self, expr: &Expr) -> Result<bool, String> {
        let child_is_unstable =
            |child: &Expr| self.portable_structural_expr_has_unstable_symbols(child);
        match expr {
            Expr::List(items, _) | Expr::Tuple(items, _) => {
                for item in items {
                    if child_is_unstable(item)? {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            Expr::Index { base, index, .. } => {
                Ok(child_is_unstable(base)? || child_is_unstable(index)?)
            }
            Expr::Member { base, .. }
            | Expr::Immediate(base, _)
            | Expr::Indirect(base, _)
            | Expr::IndirectLong(base, _)
            | Expr::Unary { expr: base, .. } => child_is_unstable(base),
            Expr::StructLiteral { fields, .. } => {
                for (_, value) in fields {
                    if child_is_unstable(value)? {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            Expr::Call { args, .. } => {
                for argument in args {
                    if child_is_unstable(argument)? {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            Expr::Ternary {
                cond,
                then_expr,
                else_expr,
                ..
            } => Ok(child_is_unstable(cond)?
                || child_is_unstable(then_expr)?
                || child_is_unstable(else_expr)?),
            Expr::Binary { left, right, .. } => {
                Ok(child_is_unstable(left)? || child_is_unstable(right)?)
            }
            Expr::Range {
                start, end, step, ..
            } => {
                if child_is_unstable(start)? || child_is_unstable(end)? {
                    return Ok(true);
                }
                match step.as_deref() {
                    Some(step) => child_is_unstable(step),
                    None => Ok(false),
                }
            }
            Expr::Number(_, _)
            | Expr::Register(_, _)
            | Expr::Placeholder(_)
            | Expr::String(_, _)
            | Expr::Dollar(_)
            | Expr::Error(_, _) => Ok(false),
            Expr::Identifier(_, _) => self.portable_scalar_expr_has_unstable_symbols(expr),
        }
    }

    fn portable_scalar_expr_has_unstable_symbols(&self, expr: &Expr) -> Result<bool, String> {
        self.run_scalar(expr, AssemblerScalar::has_unstable_symbols, || {
            Ok(expr_has_unstable_symbols(expr, self.assembler_ctx))
        })
    }
}

fn expr_uses_current_address(expr: &Expr) -> bool {
    match expr {
        Expr::Dollar(_) => true,
        Expr::List(items, _) | Expr::Tuple(items, _) => items.iter().any(expr_uses_current_address),
        Expr::Index { base, index, .. } => {
            expr_uses_current_address(base) || expr_uses_current_address(index)
        }
        Expr::Member { base, .. } => expr_uses_current_address(base),
        Expr::StructLiteral { fields, .. } => fields
            .iter()
            .any(|(_, field_expr)| expr_uses_current_address(field_expr)),
        Expr::Call { args, .. } => args.iter().any(expr_uses_current_address),
        Expr::Immediate(inner, _) | Expr::Indirect(inner, _) | Expr::IndirectLong(inner, _) => {
            expr_uses_current_address(inner)
        }
        Expr::Ternary {
            cond,
            then_expr,
            else_expr,
            ..
        } => {
            expr_uses_current_address(cond)
                || expr_uses_current_address(then_expr)
                || expr_uses_current_address(else_expr)
        }
        Expr::Unary { expr, .. } => expr_uses_current_address(expr),
        Expr::Binary { left, right, .. } => {
            expr_uses_current_address(left) || expr_uses_current_address(right)
        }
        Expr::Range {
            start, end, step, ..
        } => {
            expr_uses_current_address(start)
                || expr_uses_current_address(end)
                || step.as_deref().is_some_and(expr_uses_current_address)
        }
        Expr::Number(_, _)
        | Expr::Identifier(_, _)
        | Expr::Register(_, _)
        | Expr::Placeholder(_)
        | Expr::String(_, _)
        | Expr::Error(_, _) => false,
    }
}

fn selector_operand_force_from_mos6502(force: Mos6502OperandForce) -> SelectorOperandForce {
    match force {
        Mos6502OperandForce::DirectPage => SelectorOperandForce::DirectPage,
        Mos6502OperandForce::DataBank => SelectorOperandForce::DataBank,
        Mos6502OperandForce::ProgramBank => SelectorOperandForce::ProgramBank,
        Mos6502OperandForce::Long => SelectorOperandForce::Long,
    }
}

impl HierarchyExecutionModel {
    pub fn select_candidates_from_exprs_m6800(
        &self,
        resolved: &ResolvedHierarchy,
        mnemonic: &str,
        operands: &[Expr],
        ctx: &dyn AssemblerContext,
    ) -> Result<Option<Vec<VmEncodeCandidate>>, RuntimeBridgeError> {
        let family = M6800FamilyHandler::new();
        let parsed = match family.parse_operands(mnemonic, operands) {
            Ok(parsed) => parsed,
            Err(_) => return Ok(None),
        };

        let resolved_operands = if resolved.cpu_id.eq_ignore_ascii_case("hd6309") {
            HD6309CpuHandler::new().resolve_operands(mnemonic, &parsed, ctx)
        } else {
            M6809CpuHandler::new().resolve_operands(mnemonic, &parsed, ctx)
        }
        .map_err(RuntimeBridgeError::Resolve)?;

        let cpu_result = if resolved.cpu_id.eq_ignore_ascii_case("hd6309") {
            HD6309CpuHandler::new().encode_instruction(mnemonic, &resolved_operands, ctx)
        } else {
            M6809CpuHandler::new().encode_instruction(mnemonic, &resolved_operands, ctx)
        };
        let _native_bytes = match cpu_result {
            registry::family::EncodeResult::Ok(bytes) => bytes,
            registry::family::EncodeResult::Error(message, _) => {
                return Err(RuntimeBridgeError::Resolve(message))
            }
            registry::family::EncodeResult::NotFound => {
                match family.encode_instruction(mnemonic, &resolved_operands, ctx) {
                    registry::family::EncodeResult::Ok(bytes) => bytes,
                    registry::family::EncodeResult::Error(message, _) => {
                        return Err(RuntimeBridgeError::Resolve(message))
                    }
                    registry::family::EncodeResult::NotFound => return Ok(None),
                }
            }
        };

        let candidates = vm_candidates_m6800(resolved_operands.as_slice());
        if candidates.is_empty() {
            return Ok(None);
        }
        Ok(Some(candidates))
    }

    pub fn select_candidates_from_exprs_mos6502(
        &self,
        resolved: &ResolvedHierarchy,
        mnemonic: &str,
        operands: &[Expr],
        ctx: &dyn AssemblerContext,
    ) -> Result<Option<Vec<VmEncodeCandidate>>, RuntimeBridgeError> {
        let family_input =
            match mos6502_selector_input_from_exprs(&resolved.cpu_id, mnemonic, operands) {
                Ok(Some(input)) => input,
                Ok(None) | Err(_) => return Ok(None),
            };
        let input = SelectorInput {
            shape_key: family_input.shape_key.into(),
            expr0: family_input.expr0.as_ref(),
            expr1: family_input.expr1.as_ref(),
            extra_exprs: &[],
            force: family_input.force.map(selector_operand_force_from_mos6502),
        };
        Ok(self
            .select_candidates_from_package_shape(resolved, mnemonic, input, ctx)?
            .map(|selection| selection.candidates))
    }

    pub(super) fn select_candidates_from_package_shape(
        &self,
        resolved: &ResolvedHierarchy,
        mnemonic: &str,
        input: SelectorInput<'_>,
        ctx: &dyn AssemblerContext,
    ) -> Result<Option<PackageSelection>, RuntimeBridgeError> {
        let expr_ctx = SelectorExprContext::new(self, resolved, ctx, input.expr0);
        if input.shape_key.is_empty() {
            return Ok(None);
        }

        let upper_mnemonic = mnemonic.to_ascii_uppercase();
        let lower_mnemonic = lowercase_key(mnemonic);
        let Some(mnemonic_id) = self.interned_id(&lower_mnemonic) else {
            return Ok(None);
        };
        let shape_key = lowercase_key(&input.shape_key);
        let Some(shape_id) = self.interned_id(&shape_key) else {
            return Ok(None);
        };
        if !resolved.cpu_id.eq_ignore_ascii_case("65816")
            && m65816_input_shape_requires_runtime_family_support(&input.shape_key)
        {
            return Err(RuntimeBridgeError::Resolve(
                self.non_m65816_force_error(&resolved.cpu_id),
            ));
        }

        let unstable_expr = match input.expr0 {
            Some(expr) => expr_ctx
                .has_unstable_symbols(expr)
                .map_err(RuntimeBridgeError::Resolve)?,
            None => false,
        };
        let mut candidates = Vec::new();
        let mut candidate_error: Option<String> = None;
        let mut saw_selector = false;
        let mut selectors_scanned = 0usize;

        for (owner_tag, owner_id) in expr_ctx.owners {
            let Some(owner_id) = owner_id else {
                continue;
            };
            let key = (owner_tag, owner_id, mnemonic_id, shape_id);
            let Some(group) = self.selector_groups.get(&key) else {
                continue;
            };
            saw_selector = true;
            // The outer loop preserves dialect -> CPU -> family precedence.
            // Within one owner, later diagnostic bands are more specific.
            let mut owner_candidate_error: Option<(u16, String)> = None;

            let widths = group.widths;
            for (index, selector) in group.rows.iter().enumerate() {
                types::vm_work::event("selection.selectors_scanned", 1);
                selectors_scanned += 1;
                if selectors_scanned
                    > self
                        .core
                        .budget_limits
                        .max_selectors_scanned_per_instruction
                {
                    return Err(Self::budget_error(
                        "selector_scan_count",
                        self.core
                            .budget_limits
                            .max_selectors_scanned_per_instruction,
                        selectors_scanned,
                    ));
                }
                if selector.unstable_widen && widths.checked_branch {
                    // Keep the widest row available during discovery.
                    if widths.widest > selector.width_rank {
                        let Some(expr @ Expr::Identifier(_, _)) = input.expr0 else {
                            continue;
                        };
                        if ctx.pass() == 1
                            || unstable_expr
                            || ctx.expression_is_absolute_constant(expr)
                            || !ctx.expression_supports_position_projection(expr)
                            || ctx
                                .absolute_relocation(expr)
                                .map_err(RuntimeBridgeError::Resolve)?
                                .is_none()
                        {
                            continue;
                        }
                    }
                } else if unstable_expr && selector.unstable_widen && widths.widest > 1 {
                    continue;
                }
                types::vm_work::event("selection.candidate_attempts", 1);
                let candidate = selector_to_candidate(
                    selector,
                    group.plan(index),
                    &input,
                    &upper_mnemonic,
                    &expr_ctx,
                );
                // A diagnostic refusal is fatal even when another candidate could succeed.
                types::target_callbacks::check().map_err(RuntimeBridgeError::Resolve)?;
                match candidate {
                    Ok(Some(candidate)) => {
                        types::vm_work::event("selection.candidates_produced", 1);
                        candidates.push(candidate);
                        if candidates.len() > self.core.budget_limits.max_candidate_count {
                            return Err(Self::budget_error(
                                "candidate_count",
                                self.core.budget_limits.max_candidate_count,
                                candidates.len(),
                            ));
                        }
                    }
                    Ok(None) => {
                        types::vm_work::event("selection.candidate_rejected", 1);
                    }
                    Err(message) => {
                        types::vm_work::event("selection.candidate_errors", 1);
                        if owner_candidate_error
                            .as_ref()
                            .is_none_or(|(priority, _)| selector.priority > *priority)
                        {
                            owner_candidate_error = Some((selector.priority, message));
                        }
                    }
                }
            }
            if candidate_error.is_none() {
                candidate_error = owner_candidate_error.map(|(_, message)| message);
            }
        }

        let selected = |candidates| PackageSelection {
            owners: expr_ctx.owners,
            mnemonic_id,
            candidates,
        };
        if !candidates.is_empty() {
            return Ok(Some(selected(candidates)));
        }

        if let Some(force) = input.force {
            if !resolved.cpu_id.eq_ignore_ascii_case("65816") {
                return Err(RuntimeBridgeError::Resolve(
                    self.non_m65816_force_error(&resolved.cpu_id),
                ));
            }
            if let Some(message) = candidate_error {
                return Err(RuntimeBridgeError::Resolve(message));
            }
            if !saw_selector {
                return Err(RuntimeBridgeError::Resolve(
                    self.invalid_force_error(force, &upper_mnemonic),
                ));
            }
        }

        if let Some(message) = candidate_error {
            return Err(RuntimeBridgeError::Resolve(message));
        }

        // A zero-operand instruction has one unambiguous neutral candidate.
        // Packages therefore do not need to repeat an MSEL row for every
        // fixed instruction; the existence of its implied TABL entry is the
        // complete declaration.
        if input.shape_key.eq_ignore_ascii_case("implied") {
            let implied_mode = "implied";
            if let Some(mode_id) = self.interned_id(implied_mode) {
                let has_program = expr_ctx
                    .owners
                    .into_iter()
                    .filter_map(|(owner_tag, owner_id)| owner_id.map(|id| (owner_tag, id)))
                    .any(|(owner_tag, owner_id)| {
                        self.core.vm_programs.contains_key(&(
                            owner_tag,
                            owner_id,
                            mnemonic_id,
                            mode_id,
                        ))
                    });
                if has_program {
                    return Ok(Some(selected(vec![VmEncodeCandidate {
                        mode_key: implied_mode.to_string(),
                        operand_bytes: Vec::new(),
                    }])));
                }
            }
        }

        Ok(None)
    }

    pub(super) fn package_structural_rejection(
        &self,
        resolved: &ResolvedHierarchy,
        mnemonic: &str,
        input: &SelectorInput<'_>,
        ctx: &dyn AssemblerContext,
    ) -> Result<Option<crate::runtime_diagnostics::RuntimeBridgeDiagnostic>, RuntimeBridgeError>
    {
        let canonical_mnemonic = lowercase_key(mnemonic);
        let (Some(mnemonic_id), Some(shape_id)) = (
            self.interned_id(&canonical_mnemonic),
            self.interned_id(package::MODE_SELECTOR_DIAGNOSTIC_SHAPE),
        ) else {
            return Ok(None);
        };
        let expr_ctx = SelectorExprContext::new(self, resolved, ctx, input.expr0);
        let mut selectors_scanned = 0;
        for (owner_tag, owner_id) in expr_ctx.owners {
            let Some(owner_id) = owner_id else {
                continue;
            };
            let key = (owner_tag, owner_id, mnemonic_id, shape_id);
            let Some(group) = self.selector_groups.get(&key) else {
                continue;
            };
            for selector in &group.rows {
                selectors_scanned += 1;
                let limit = self
                    .core
                    .budget_limits
                    .max_selectors_scanned_per_instruction;
                if selectors_scanned > limit {
                    return Err(Self::budget_error(
                        "selector_scan_count",
                        limit,
                        selectors_scanned,
                    ));
                }
                if let Some(diagnostic) = structural_rejection(
                    &selector.operand_plan,
                    input,
                    &canonical_mnemonic,
                    &expr_ctx,
                )
                .map_err(RuntimeBridgeError::Resolve)?
                {
                    return Ok(Some(diagnostic));
                }
            }
        }
        Ok(None)
    }

    pub fn select_candidates_from_exprs_intel8080(
        &self,
        resolved: &ResolvedHierarchy,
        mnemonic: &str,
        operands: &[Expr],
        ctx: &dyn AssemblerContext,
    ) -> Result<Option<Vec<VmEncodeCandidate>>, RuntimeBridgeError> {
        intel8080_vm_encode_candidates_from_exprs(resolved.cpu_id.as_str(), mnemonic, operands, ctx)
            .map_err(RuntimeBridgeError::Resolve)
    }
}
