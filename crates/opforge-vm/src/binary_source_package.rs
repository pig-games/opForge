//! Numeric package view used by the experimental binary-source frontend.

use crate::selector_encoding_utils::{
    parse_register_class_choice, parse_register_index, parse_register_index_projection,
    parse_register_index_xor, RegisterIndexTransform,
};
use package::SemanticProgramKind;
use std::collections::{BTreeMap, BTreeSet};

use package::{
    ModeSelectorDescriptor, MODE_SELECTOR_PLAN_DIAGNOSTIC_SEPARATOR,
    MODE_SELECTOR_PLAN_INDIRECT_VALUE_PREFIX, MODE_SELECTOR_PLAN_MEMBER_FIELD_SEPARATOR,
    MODE_SELECTOR_PLAN_RELATIVE_WORD_FIXUP_PREFIX,
    MODE_SELECTOR_PLAN_REQUIRED_VALUE_PROGRAM_PREFIX, MODE_SELECTOR_PLAN_VALUE_PROGRAM_PREFIX,
    MODE_SELECTOR_PLAN_VALUE_PROGRAM_SEPARATOR,
};
use types::hierarchy::ResolvedHierarchy;

use crate::runtime_model_core::RuntimeModelCore;
use crate::selector_vm::PortableSelectorOutcome;

mod path;
pub use path::ExpressionPathOperation;
mod state;
pub use state::{
    NumericStateAction, NumericStateClause, NumericStateDirective, NumericStateGuard,
    NumericStateOption, NumericStatePlan, NumericStateRule,
};

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct BinarySourcePackage {
    pub names: Vec<String>,
    pub operand_source_plan: Vec<u8>,
    pub state: NumericStatePlan,
    pub qualifiers: Vec<String>,
    pub aliases: Vec<NumericAlias>,
    pub registers: Vec<NumericRegister>,
    pub table_programs: Vec<NumericTableProgram>,
    pub semantic_programs: Vec<NumericSemanticProgram>,
    pub value_programs: Vec<NumericProgram>,
    pub candidates: Vec<NumericCandidate>,
    pub member_bindings: Vec<NumericMemberBinding>,
}

/// Package-selected member fields needed before lexical source names are bound.
/// These survive unsupported candidate recipes because binding precedes selection.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct NumericMemberBinding {
    pub mnemonic: u16,
    pub qualifier: Option<u8>,
    pub operand: u8,
    pub field: u16,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NumericAlias {
    pub spelling: u16,
    pub spelling_qualifier: Option<u8>,
    pub mnemonic: u16,
    pub qualifier: Option<u8>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NumericRegister {
    pub name: u16,
    pub class: u16,
    pub index: u16,
    pub owner_rank: u8,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NumericSemanticProgram {
    pub name: u16,
    pub owner_rank: u8,
    pub kind: SemanticProgramKind,
    pub bytes: Vec<u8>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NumericProgram {
    pub name: u16,
    pub owner_rank: u8,
    pub bytes: Vec<u8>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NumericTableProgram {
    pub mnemonic: u16,
    pub qualifier: Option<u8>,
    pub mode: u16,
    pub owner_rank: u8,
    pub bytes: Vec<u8>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NumericCandidate {
    pub state_guard: u16,
    pub mnemonic: u16,
    pub qualifier: Option<u8>,
    pub shape: u16,
    pub mode: u16,
    pub owner_rank: u8,
    pub priority: u16,
    pub width_rank: u8,
    pub unstable_widen: bool,
    /// Bit N proves operand N cannot have a top-level Member root.
    pub member_excluded: u8,
    /// Known register names that disprove a rejection match conjunct.
    /// Other names and operand forms provide no evidence of a mismatch.
    pub known_name_excluded: Vec<(u8, u16)>,
    /// Complete numeric operand views from the canonical selector, independent
    /// of whether its encoding recipe can be transported or executed.
    pub roles: Vec<Projection>,
    pub recipe: CandidateRecipe,
    pub value_diagnostics: Option<(String, Option<String>)>,
    pub structural_diagnostic: Option<NumericStructuralDiagnostic>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NumericStructuralDiagnostic {
    pub code: String,
    pub arity: u8,
    pub matching_arity: bool,
    pub syntax: Option<(package::StructuralDiagnosticOperand, bool)>,
    pub projections: Vec<Projection>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum CandidateRecipe {
    None,
    Scalar(ScalarPlan),
    SemanticInputs {
        program: u16,
        inputs: Vec<Projection>,
    },
    SemanticBranch {
        program: u16,
        inputs: Vec<Projection>,
    },
    SemanticSequence {
        stages: Vec<SemanticStage>,
    },
    Unsupported {
        plan: u16,
    },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SemanticStage {
    pub program: Option<u16>,
    pub fixup: bool,
    pub inputs: Vec<Projection>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ScalarPlan {
    U8,
    U16,
    Rel8,
}

/// Match-only alternate-class distinct call-pair wire marker.
pub const CALL_INDEX_DISTINCT_CHOICE: u8 = 254;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Projection {
    NameUniqueness {
        operand: u8,
        expected_unique: bool,
    },
    ExpressionPath {
        operand: u8,
        operations: Vec<ExpressionPathOperation>,
    },
    Expression(u8),
    ScalarExpression(u8),
    DefaultScalarExpression,
    BareRegisterUpdate {
        operand: u8,
        name: u16,
        mode: u8,
    },
    SignedScalar(Box<Projection>),
    ImmediateExpression(u8),
    AbsoluteValue {
        operand: u8,
        index_class: u16,
    },
    IndirectValue {
        operand: u8,
        bracketed: bool,
    },
    TupleNamedRegister {
        operand: u8,
        name: u16,
    },
    TargetExpression(u8),
    AtomicTargetExpression(u8),
    TargetMember {
        operand: u8,
        qualifier: u16,
    },
    Register {
        operand: u8,
        class: u16,
    },
    RegisterIndex {
        operand: u8,
        class: u16,
        other: Option<(u8, u16)>,
        shift: u8,
        mask: u16,
    },
    RegisterClassChoice {
        operand: u8,
        first: u16,
        second: u16,
        shift: u8,
        mask: u16,
    },
    IndirectRegister {
        operand: u8,
        class: u16,
    },
    UpdatedIndirectRegister {
        operand: u8,
        class: u16,
        token: u8,
    },
    WrappedRegisterClassChoice {
        operand: u8,
        first: u16,
        second: u16,
        token: u8,
    },
    NamedRegister {
        operand: u8,
        name: u16,
    },
    Member {
        operand: u8,
        qualifier: u16,
    },
    MemberShape {
        operand: u8,
        qualifier: u16,
    },
    TupleRegister {
        operand: u8,
        item: u8,
        class: u16,
    },
    TupleValue {
        operand: u8,
        item: u8,
    },
    TupleMember {
        operand: u8,
        item: u8,
        qualifier: u16,
    },
    TupleIdentityScale {
        operand: u8,
        item: u8,
    },
    TupleArity {
        operand: u8,
    },
    TupleQualifiedRegister {
        operand: u8,
        item: u8,
        class: u16,
        qualifier: u16,
    },
    TupleArityThree {
        operand: u8,
    },
    CallArgumentIndirectRegister {
        operand: u8,
        argument: u8,
        class: u16,
    },
    BoundedRegister {
        operand: u8,
        class: u16,
        min: u16,
        max: u16,
    },
    CallRegisterIndex {
        operand: u8,
        class: u16,
        argument: u8,
        // A constrained pair requires arguments 0 and 1 of a specific binary call.
        // u8::MAX denotes distinct indices; other nonzero values are alignment.
        pair: Option<(u8, u16)>,
        shift: u8,
        mask: u16,
    },
    CallArgumentRegister {
        operand: u8,
        argument: u8,
        class: u16,
    },
    CallRegisterClassChoice {
        operand: u8,
        argument: u8,
        first: u16,
        second: u16,
        shift: u8,
        mask: u16,
    },
    CallArgumentValue {
        operand: u8,
        argument: u8,
    },
    RegisterListMask(Vec<(u16, u8)>),
    RegisterMask {
        operand: u8,
        first_class: u16,
        first_shift: u8,
        second_class: u16,
        second_shift: u8,
        reverse: bool,
    },
    ValueProgram {
        program: u16,
        source: Box<Projection>,
        context: Option<ValueProgramContext<String>>,
    },
    RequiredValueProgram {
        program: u16,
        source: Box<Projection>,
        context: Option<ValueProgramContext<String>>,
    },
    Constant(i64),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum ValueProgramContext<K> {
    Position,
    Symbol,
    State(K),
}

pub(crate) struct ValueProjectionSource<'a> {
    pub(crate) program: &'a str,
    pub(crate) source: &'a str,
    pub(crate) required: bool,
    pub(crate) context: Option<ValueProgramContext<&'a str>>,
}

pub(crate) fn value_projection_source(
    value: &str,
) -> Result<Option<ValueProjectionSource<'_>>, &'static str> {
    let (spec, required) =
        if let Some(spec) = value.strip_prefix(MODE_SELECTOR_PLAN_REQUIRED_VALUE_PROGRAM_PREFIX) {
            (spec, true)
        } else if let Some(spec) = value.strip_prefix(MODE_SELECTOR_PLAN_VALUE_PROGRAM_PREFIX) {
            (spec, false)
        } else {
            return Ok(None);
        };
    let (program, projected) = spec
        .split_once(MODE_SELECTOR_PLAN_VALUE_PROGRAM_SEPARATOR)
        .ok_or("requires a projected source")?;
    if program.is_empty() {
        return Err("has an empty program id");
    }
    let (source, context) = match projected.split_once('~') {
        None => (projected, None),
        Some((source, "pc")) => (source, Some(ValueProgramContext::Position)),
        Some((source, "symbol")) => (source, Some(ValueProgramContext::Symbol)),
        Some((source, context)) => {
            let key = context
                .strip_prefix("state=")
                .filter(|key| !key.is_empty() && !key.contains('~'))
                .ok_or("has an invalid contextual source")?;
            (source, Some(ValueProgramContext::State(key)))
        }
    };
    if source.is_empty() {
        return Err("requires a projected source");
    }
    Ok(Some(ValueProjectionSource {
        program,
        source,
        required,
        context,
    }))
}

impl BinarySourcePackage {
    pub fn prepare(core: &RuntimeModelCore, resolved: &ResolvedHierarchy) -> Result<Self, String> {
        Self::prepare_with_names(core, resolved, NameTable::from_core(core)?)
    }

    /// Lower into an existing identity domain. The seed preserves the complete
    /// existing core prefix and contains every identity the pipeline may use.
    pub fn prepare_with_name_seed(
        core: &RuntimeModelCore,
        resolved: &ResolvedHierarchy,
        seed: &[String],
    ) -> Result<Self, String> {
        Self::prepare_with_names(core, resolved, NameTable::from_seed(core, seed)?)
    }

    fn prepare_with_names(
        core: &RuntimeModelCore,
        resolved: &ResolvedHierarchy,
        mut names: NameTable,
    ) -> Result<Self, String> {
        let mut qualifiers = QualifierTable::default();
        let owners = core.scoped_owner_lookup_order(resolved);
        let mut state = state::prepare(core, resolved, &mut names)?;
        let mut aliases = Vec::new();
        let mut spellings = BTreeSet::new();
        for (forms, owner_name) in [
            (&core.family_forms, &resolved.family_id),
            (&core.cpu_forms, &resolved.cpu_id),
            (&core.dialect_forms, &resolved.dialect_id),
        ] {
            if let Some(active) = forms.get(&owner_name.to_ascii_lowercase()) {
                for form in active {
                    spellings.insert(form.to_ascii_lowercase());
                }
            }
        }
        for spelling in spellings {
            let (spelling_base, spelling_qualifier) = split_qualifier(&spelling);
            let target = match core
                .resolve_selector_choice(resolved, &spelling)
                .map_err(|e| e.to_string())?
            {
                Some(PortableSelectorOutcome::Target(target)) => target,
                Some(PortableSelectorOutcome::Diagnostic(_)) => continue,
                None => spelling.clone(),
            };
            let (base, qualifier) = split_qualifier(&target);
            aliases.push(NumericAlias {
                spelling: names.id(spelling_base),
                spelling_qualifier: spelling_qualifier.map(|value| qualifiers.id(value)),
                mnemonic: names.id(base),
                qualifier: qualifier.map(|value| qualifiers.id(value)),
            });
        }

        let mut registers = Vec::new();
        let mut table_programs = Vec::new();
        let mut semantic_programs = Vec::new();
        let mut value_programs = Vec::new();
        let mut candidates = Vec::new();
        let mut candidate_plans = Vec::new();
        let mut member_bindings = BTreeSet::new();
        for (rank, (tag, owner)) in owners.into_iter().enumerate() {
            let Some(owner) = owner else { continue };
            for (&(key_tag, key_owner, name), value) in &core.register_encodings {
                if (key_tag, key_owner) == (tag, owner) {
                    registers.push(NumericRegister {
                        name: names.core_id(name),
                        class: value.class,
                        index: value.index,
                        owner_rank: rank as u8,
                    });
                }
            }
            let mut tables = core.vm_programs.iter().collect::<Vec<_>>();
            tables.sort_by_key(|(key, _)| **key);
            for (&(key_tag, key_owner, mnemonic, mode), bytes) in tables {
                if (key_tag, key_owner) == (tag, owner) {
                    let spelling = names.name(mnemonic).to_string();
                    let (base, qualifier) = split_qualifier(&spelling);
                    table_programs.push(NumericTableProgram {
                        mnemonic: names.id(base),
                        qualifier: qualifier.map(|value| qualifiers.id(value)),
                        mode: names.core_id(mode),
                        owner_rank: rank as u8,
                        bytes: bytes.clone(),
                    });
                }
            }
            collect_semantic_programs(
                &core.semantic_programs,
                tag,
                owner,
                rank,
                &mut semantic_programs,
                &names,
            );
            collect_programs(
                &core.value_programs,
                tag,
                owner,
                rank,
                &mut value_programs,
                &names,
            );
            let mut selectors = core.mode_selectors.iter().collect::<Vec<_>>();
            selectors.sort_by_key(|(key, _)| **key);
            for (&(key_tag, key_owner, mnemonic, shape), rows) in selectors {
                if (key_tag, key_owner) != (tag, owner) {
                    continue;
                }
                for row in rows {
                    let (guard, nested) = state::unwrap_guard(&row.operand_plan, &mut state)?;
                    let mut row = row.clone();
                    row.operand_plan = nested.to_string();
                    let spelling = names.name(mnemonic).to_string();
                    let (base, qualifier) = split_qualifier(&spelling);
                    let bound_mnemonic = names.id(base);
                    let bound_qualifier = qualifier.map(|value| qualifiers.id(value));
                    for (operand, field) in member_binding_fields(&row.operand_plan) {
                        member_bindings.insert(NumericMemberBinding {
                            mnemonic: bound_mnemonic,
                            qualifier: bound_qualifier,
                            operand,
                            field: names.id(field),
                        });
                    }
                    candidate_plans.push(row.operand_plan.clone());
                    let mut lowered = candidate(
                        &row,
                        mnemonic,
                        shape,
                        rank as u8,
                        &mut names,
                        &mut qualifiers,
                    );
                    lowered.state_guard = guard;
                    candidates.push(lowered);
                }
            }
        }
        registers.sort_by_key(|row| (row.owner_rank, row.name));
        for (candidate, plan) in candidates.iter_mut().zip(candidate_plans) {
            candidate.known_name_excluded = known_name_exclusions(&plan, &registers, &names.names);
        }
        table_programs.sort_by_key(|row| (row.owner_rank, row.mnemonic, row.qualifier, row.mode));
        semantic_programs.sort_by_key(|row| (row.owner_rank, row.name));
        value_programs.sort_by_key(|row| (row.owner_rank, row.name));
        candidates.sort_by_key(|row| {
            (
                row.owner_rank,
                row.mnemonic,
                row.qualifier,
                row.shape,
                row.priority,
                row.width_rank,
                row.mode,
            )
        });
        fn path_qualifiers(
            projection: &Projection,
            names: &NameTable,
            qualifiers: &mut QualifierTable,
        ) {
            match projection {
                Projection::ExpressionPath { operations, .. } => {
                    for operation in operations {
                        if let ExpressionPathOperation::QualifiedRegister { qualifier, .. } =
                            operation
                        {
                            qualifiers.id(&names.names[usize::from(*qualifier)]);
                        }
                    }
                }
                Projection::ValueProgram { source, .. }
                | Projection::RequiredValueProgram { source, .. } => {
                    path_qualifiers(source, names, qualifiers)
                }
                _ => {}
            }
        }
        for candidate in &candidates {
            for role in &candidate.roles {
                path_qualifiers(role, &names, &mut qualifiers);
            }
            match &candidate.recipe {
                CandidateRecipe::SemanticInputs { inputs, .. }
                | CandidateRecipe::SemanticBranch { inputs, .. } => {
                    for input in inputs {
                        path_qualifiers(input, &names, &mut qualifiers);
                    }
                }
                CandidateRecipe::SemanticSequence { stages } => {
                    for stage in stages {
                        for input in &stage.inputs {
                            path_qualifiers(input, &names, &mut qualifiers);
                        }
                    }
                }
                _ => {}
            }
        }
        let active_forms = core.operand_source_forms.iter().filter(|entry| {
            let (tag, owner) = entry.owner.key_parts_lowercase();
            let active_owner = match tag {
                0 => &resolved.family_id,
                1 => &resolved.cpu_id,
                _ => &resolved.dialect_id,
            };
            owner.eq_ignore_ascii_case(active_owner)
        });
        let operand_source_plan = package::lower_operand_source_forms(
            active_forms,
            |name| {
                let id = names.id(name);
                names.validate_domain()?;
                Ok(id)
            },
            |qualifier| Ok(qualifiers.id(qualifier)),
        )?;
        types::operand_surface::validate_plan(
            &operand_source_plan,
            names.names.len(),
            qualifiers.values.len(),
        )
        .map_err(|e| e.to_string())?;
        aliases.sort_by_key(|row| (row.spelling, row.spelling_qualifier));
        names.validate_domain()?;
        if qualifiers.overflow {
            return Err("binary-source qualifier dictionary exceeds u8".into());
        }
        Ok(Self {
            state,
            operand_source_plan,
            names: names.finish(),
            qualifiers: qualifiers.finish(),
            aliases,
            registers,
            table_programs,
            semantic_programs,
            value_programs,
            candidates,
            member_bindings: member_bindings.into_iter().collect(),
        })
    }
}

fn collect_semantic_programs(
    map: &std::collections::HashMap<(u8, u32, u32), (SemanticProgramKind, Vec<u8>)>,
    tag: u8,
    owner: u32,
    rank: usize,
    out: &mut Vec<NumericSemanticProgram>,
    names: &NameTable,
) {
    for (&(key_tag, key_owner, name), (kind, bytes)) in map {
        if (key_tag, key_owner) == (tag, owner) {
            out.push(NumericSemanticProgram {
                kind: *kind,
                name: names.core_id(name),
                owner_rank: rank as u8,
                bytes: bytes.clone(),
            });
        }
    }
}

fn collect_programs(
    map: &std::collections::HashMap<(u8, u32, u32), (u16, Vec<u8>)>,
    tag: u8,
    owner: u32,
    rank: usize,
    out: &mut Vec<NumericProgram>,
    names: &NameTable,
) {
    for (&(key_tag, key_owner, name), (_version, bytes)) in map {
        if (key_tag, key_owner) == (tag, owner) {
            out.push(NumericProgram {
                name: names.core_id(name),
                owner_rank: rank as u8,
                bytes: bytes.clone(),
            });
        }
    }
}

fn candidate(
    row: &ModeSelectorDescriptor,
    mnemonic: u32,
    shape: u32,
    owner_rank: u8,
    names: &mut NameTable,
    qualifiers: &mut QualifierTable,
) -> NumericCandidate {
    let spelling = names.name(mnemonic).to_string();
    let (base, qualifier) = split_qualifier(&spelling);
    NumericCandidate {
        state_guard: 0,
        mnemonic: names.id(base),
        qualifier: qualifier.map(|value| qualifiers.id(value)),
        shape: names.core_id(shape),
        mode: names.id(&row.mode_key),
        owner_rank,
        priority: row.priority,
        width_rank: row.width_rank,
        unstable_widen: row.unstable_widen,
        member_excluded: member_excluded(&row.operand_plan),
        known_name_excluded: Vec::new(),
        roles: role_projections(&row.operand_plan, names),
        recipe: structural_matches(parse_recipe(&row.operand_plan, names)),
        structural_diagnostic: structural_diagnostic(row, names),
        value_diagnostics: row
            .operand_plan
            .split_once(MODE_SELECTOR_PLAN_DIAGNOSTIC_SEPARATOR)
            .and_then(|(_, suffix)| package::value_diagnostic_codes(suffix))
            .map(|(range, alignment)| (range.to_owned(), alignment.map(str::to_owned))),
    }
}

fn structural_diagnostic(
    row: &ModeSelectorDescriptor,
    names: &mut NameTable,
) -> Option<NumericStructuralDiagnostic> {
    use package::StructuralDiagnosticSource::*;
    if row.shape_key != package::MODE_SELECTOR_DIAGNOSTIC_SHAPE {
        return None;
    }
    let (code, sources) = row
        .operand_plan
        .strip_prefix(package::MODE_SELECTOR_PLAN_SEMANTIC_REJECT_PREFIX)?
        .split_once('@')?;
    let mut sources = sources
        .split(',')
        .map(package::structural_diagnostic_source);
    let Some(Arity { count, matches }) = sources.next().flatten() else {
        return None;
    };
    let mut syntax = None;
    let mut projections = Vec::new();
    for source in sources {
        match source? {
            Span(_) => (),
            NonIdentifier(operand) if syntax.is_none() => syntax = Some((operand, false)),
            InvalidRegister(operand) if syntax.is_none() => syntax = Some((operand, true)),
            Projection(source) => projections.push(parse_projection(source, names)?),
            _ => return None,
        }
    }
    Some(NumericStructuralDiagnostic {
        code: code.into(),
        arity: count,
        matching_arity: matches,
        syntax,
        projections,
    })
}

// Binding needs the selector's structural views even when a missing encoder or
// fixed table recipe drops execution inputs. Unknown predicates yield no role
// proof: retaining a known subset would authorize only part of a conjunction.
fn role_projections(plan: &str, names: &mut NameTable) -> Vec<Projection> {
    let projections = match parse_recipe(plan, names) {
        CandidateRecipe::SemanticInputs { inputs, .. }
        | CandidateRecipe::SemanticBranch { inputs, .. } => inputs,
        CandidateRecipe::SemanticSequence { stages } => {
            stages.into_iter().flat_map(|stage| stage.inputs).collect()
        }
        CandidateRecipe::Unsupported { .. } if plan.starts_with("semv.reject.v1:") => {
            let Some(inputs) = match_inputs(plan) else {
                return Vec::new();
            };
            let Some(inputs) = inputs
                .split(',')
                .map(|input| parse_projection(input, names))
                .collect::<Option<Vec<_>>>()
            else {
                return Vec::new();
            };
            inputs
        }
        _ => return Vec::new(),
    };
    let mut result = Vec::new();
    for mut projection in projections {
        while let Projection::ValueProgram { source, .. }
        | Projection::RequiredValueProgram { source, .. }
        | Projection::SignedScalar(source) = projection
        {
            projection = *source;
        }
        // Binding needs the underlying register spans. Layout rechecks the
        // numeric relation before using a projected value.
        if let Projection::BoundedRegister { operand, class, .. } = projection {
            projection = Projection::Register { operand, class };
        }
        if let Projection::CallRegisterIndex {
            operand,
            class,
            argument,
            pair,
            mask,
            ..
        } = projection
        {
            let last = if pair.is_some() { 1 } else { argument };
            for argument in argument..=last {
                let role =
                    if pair.is_some_and(|(relation, _)| relation == CALL_INDEX_DISTINCT_CHOICE) {
                        Projection::CallRegisterClassChoice {
                            operand,
                            argument,
                            first: class,
                            second: mask,
                            shift: 0,
                            mask: u16::MAX,
                        }
                    } else {
                        Projection::CallArgumentRegister {
                            operand,
                            class,
                            argument,
                        }
                    };
                if !result.contains(&role) {
                    result.push(role);
                }
            }
            continue;
        }
        if let Projection::CallRegisterClassChoice {
            operand,
            argument,
            first,
            second,
            ..
        } = projection
        {
            let role = Projection::CallRegisterClassChoice {
                operand,
                argument,
                first,
                second,
                shift: 0,
                mask: u16::MAX,
            };
            if !result.contains(&role) {
                result.push(role);
            }
            continue;
        }
        if let Projection::RegisterClassChoice {
            operand,
            first,
            second,
            ..
        } = projection
        {
            let role = Projection::RegisterClassChoice {
                operand,
                first,
                second,
                shift: 0,
                mask: u16::MAX,
            };
            if !result.contains(&role) {
                result.push(role);
            }
            continue;
        }
        if let Projection::RegisterIndex {
            operand,
            class,
            other,
            ..
        } = projection
        {
            for (operand, class) in std::iter::once((operand, class)).chain(other) {
                let register = Projection::Register { operand, class };
                if !result.contains(&register) {
                    result.push(register);
                }
            }
        } else if !matches!(projection, Projection::Constant(_)) && !result.contains(&projection) {
            if matches!(projection, Projection::DefaultScalarExpression) {
                result.insert(0, projection);
            } else {
                result.push(projection);
            }
        }
    }
    result
}

/// A deliberately partial proof, not an alternative rejection executor. Matching
/// one conjunct cannot establish acceptance; disproving one establishes mismatch.
fn known_name_exclusions(
    plan: &str,
    registers: &[NumericRegister],
    names: &[String],
) -> Vec<(u8, u16)> {
    if !plan.starts_with("semv.reject.v1:") {
        return Vec::new();
    }
    let Some(inputs) = match_inputs(plan) else {
        return Vec::new();
    };
    let mut active = BTreeMap::new();
    // Scope lookup is first-wins even when the shadowed class would match.
    for register in registers {
        active.entry(register.name).or_insert(register);
    }
    let mut excluded = BTreeSet::new();
    for input in inputs.split(',') {
        let Some((operand, predicate)) = KnownRegisterPredicate::parse(input) else {
            continue;
        };
        for (&name, register) in &active {
            if !predicate.matches(register.class, &names[usize::from(name)]) {
                excluded.insert((operand, name));
            }
        }
    }
    excluded.into_iter().collect()
}

enum KnownRegisterPredicate<'a> {
    Class(u16),
    ClassOrRange {
        classes: Vec<u16>,
        prefix: &'a str,
        minimum: u32,
        maximum: u32,
    },
}

impl<'a> KnownRegisterPredicate<'a> {
    // Mirror only these two exact canonical forms. Malformed or future forms
    // yield no proof and remain the unsupported-candidate barrier.
    fn parse(value: &'a str) -> Option<(u8, Self)> {
        if let Some((operand, class)) = value
            .strip_prefix("reg")
            .and_then(|rest| rest.split_once(".class"))
            .filter(|(operand, _)| operand.bytes().all(|b| b.is_ascii_digit()))
        {
            return Some((operand.parse().ok()?, Self::Class(class.parse().ok()?)));
        }
        let rest = value.strip_prefix("register_or_named_range")?;
        let (index_and_classes, pattern) = rest.split_once(".prefix")?;
        let (operand, classes) = index_and_classes.split_once(".classes")?;
        let classes = classes
            .split('+')
            .map(str::parse)
            .collect::<Result<Vec<u16>, _>>()
            .ok()?;
        let (prefix, bounds) = pattern.split_once(".min")?;
        let (minimum, maximum) = bounds.split_once(".max")?;
        let minimum = minimum.parse().ok()?;
        let maximum = maximum.parse().ok()?;
        if prefix.is_empty() || minimum > maximum {
            return None;
        }
        Some((
            operand.parse().ok()?,
            Self::ClassOrRange {
                classes,
                prefix,
                minimum,
                maximum,
            },
        ))
    }

    fn matches(&self, class: u16, name: &str) -> bool {
        match self {
            Self::Class(expected) => class == *expected,
            Self::ClassOrRange {
                classes,
                prefix,
                minimum,
                maximum,
            } => {
                classes.contains(&class)
                    || name
                        .get(..prefix.len())
                        .is_some_and(|head| head.eq_ignore_ascii_case(prefix))
                        && name.get(prefix.len()..).is_some_and(|suffix| {
                            !suffix.is_empty()
                                && suffix.bytes().all(|b| b.is_ascii_digit())
                                && suffix
                                    .parse::<u32>()
                                    .is_ok_and(|value| (*minimum..=*maximum).contains(&value))
                        })
            }
        }
    }
}

fn member_excluded(plan: &str) -> u8 {
    match_inputs(plan)
        .map(|inputs| {
            inputs
                .split(',')
                .fold(0, |mask, source| mask | non_member_mask(source))
        })
        .unwrap_or(0)
}

fn match_inputs(plan: &str) -> Option<&str> {
    for prefix in ["semv.inputs.v1:", "semv.reject.v1:", "semv.branch.v1:"] {
        if let Some(body) = plan.strip_prefix(prefix) {
            let (_, inputs) = body.split_once('@')?;
            return Some(inputs.split('|').next().unwrap_or(inputs));
        }
    }
    let body = plan.strip_prefix("semv.sequence.v1:")?;
    let inputs = body.strip_prefix("match:_@")?;
    inputs.split_once(';').map(|(inputs, _)| inputs)
}

pub(crate) fn absolute_value_source(source: &str) -> Option<(u8, u16)> {
    let (operand, class) = source
        .strip_prefix("absolute_value")?
        .split_once(".index_class")?;
    Some((
        operand
            .parse()
            .ok()
            .filter(|slot| usize::from(*slot) < package::SOURCE_OPERAND_LIMIT)?,
        class.parse().ok().filter(|class| *class < 255)?,
    ))
}

pub(crate) fn signed_path_source(source: &str) -> Option<&str> {
    let source = match value_projection_source(source).ok()? {
        Some(value) if value.context.is_none() => value.source,
        Some(_) => return None,
        None => source,
    };
    let spec = source.strip_prefix(package::MODE_SELECTOR_PLAN_EXPR_PATH_PREFIX)?;
    spec.rsplit_once('/')?
        .1
        .strip_prefix('w')?
        .parse::<u8>()
        .ok()
        .filter(|width| (1..=32).contains(width))?;
    Some(spec)
}

pub(crate) fn indirect_value_source(source: &str) -> Option<(&str, bool)> {
    source
        .strip_prefix(MODE_SELECTOR_PLAN_INDIRECT_VALUE_PREFIX)
        .map(|operand| (operand, false))
        .or_else(|| {
            source
                .strip_prefix("bracket_value")
                .map(|operand| (operand, true))
        })
}

fn non_member_mask(source: &str) -> u8 {
    if let Ok(Some(projected)) = value_projection_source(source) {
        return non_member_mask(projected.source);
    }
    match register_index_projection(source) {
        Some(Projection::RegisterIndex { operand, other, .. }) => {
            (1 << operand) | other.map_or(0, |(operand, _)| 1 << operand)
        }
        Some(Projection::RegisterClassChoice { operand, .. }) => 1 << operand,
        _ => non_member_operand(source)
            .filter(|operand| *operand < 3)
            .map_or(0, |operand| 1 << operand),
    }
}

fn non_member_operand(value: &str) -> Option<u8> {
    if let Some((operand, _)) = indirect_value_source(value) {
        return operand.parse().ok();
    }
    if let Some(rest) = value.strip_prefix("indirect_tuple_named_register") {
        let (operand, name) = rest.split_once(".item1=")?;
        if name.is_empty() {
            return None;
        }
        return operand.parse().ok();
    }
    for prefix in [
        "reg",
        "indirect_reg",
        "unary_plus_indirect_reg",
        "unary_minus_indirect_reg",
    ] {
        if let Some(rest) = value.strip_prefix(prefix) {
            let (operand, class) = rest.split_once(".class")?;
            if !operand.is_empty()
                && operand.bytes().all(|byte| byte.is_ascii_digit())
                && !class.is_empty()
                && class.bytes().all(|byte| byte.is_ascii_digit())
            {
                return operand.parse().ok();
            }
            return None;
        }
    }
    let rest = value.strip_prefix("indirect_tuple_")?;
    let (head, tail) = rest.split_once('.')?;
    if head.is_empty() || tail.is_empty() {
        return None;
    }
    let digits = head
        .rfind(|character: char| !character.is_ascii_digit())
        .map_or(head, |index| &head[index + 1..]);
    if digits.is_empty() {
        return None;
    }
    let kind = &head[..head.len() - digits.len()];
    let fields = tail.split('.').collect::<Vec<_>>();
    let numbered = |field: &str, prefix: &str| {
        field.strip_prefix(prefix).is_some_and(|number| {
            !number.is_empty() && number.bytes().all(|byte| byte.is_ascii_digit())
        })
    };
    let known = match (kind, fields.as_slice()) {
        ("reg", [item, class]) => numbered(item, "item") && numbered(class, "class"),
        ("qualified_reg", [item, qualifier, class]) => {
            numbered(item, "item") && !qualifier.is_empty() && numbered(class, "class")
        }
        ("value" | "identity_scale", [item]) => numbered(item, "item"),
        ("arity", [arity]) => numbered(arity, "value"),
        _ => false,
    };
    if !known {
        return None;
    }
    digits.parse().ok()
}

fn parse_recipe(plan: &str, names: &mut NameTable) -> CandidateRecipe {
    if let Some(fixup) = plan.strip_prefix(MODE_SELECTOR_PLAN_RELATIVE_WORD_FIXUP_PREFIX) {
        return parse_sequence(
            &format!("semv.sequence.v1:match:_@scalar_expr0;encode:enc.none@literal:0;fixup:{fixup}@expr0"),
            names,
        );
    }
    match plan {
        "none" => CandidateRecipe::None,
        "u8" => CandidateRecipe::Scalar(ScalarPlan::U8),
        "u16" => CandidateRecipe::Scalar(ScalarPlan::U16),
        "rel8" => CandidateRecipe::Scalar(ScalarPlan::Rel8),
        _ if plan.starts_with(package::MODE_SELECTOR_PLAN_SEMANTIC_SCALAR_PREFIX) => {
            let body = &plan[package::MODE_SELECTOR_PLAN_SEMANTIC_SCALAR_PREFIX.len()..];
            let program = body.split('|').next().unwrap_or_default();
            CandidateRecipe::SemanticInputs {
                program: names.id(program),
                inputs: vec![Projection::Expression(0)],
            }
        }
        _ if plan.starts_with("semv.sequence.v1:") => parse_sequence(plan, names),
        _ if plan.starts_with("semv.inputs.v1:") => {
            parse_semantic(plan, "semv.inputs.v1:", false, names)
        }
        _ if plan.starts_with("semv.branch.v1:") => {
            parse_semantic(plan, "semv.branch.v1:", true, names)
        }
        _ => CandidateRecipe::Unsupported {
            plan: names.id(plan),
        },
    }
}

// These selectors inspect syntax/register identities without evaluating scalar
// leaves. Tuple register projections are excluded: their identity-scale path
// can evaluate a factor. The pure conjunction can reject an impossible row
// before scalar observation; encode/fixup inputs keep their positional order.
fn pure_structure(input: &Projection) -> bool {
    matches!(
        input,
        Projection::NameUniqueness { .. }
            | Projection::Register { .. }
            | Projection::RegisterIndex { .. }
            | Projection::RegisterClassChoice { .. }
            | Projection::NamedRegister { .. }
            | Projection::BareRegisterUpdate { .. }
            | Projection::IndirectRegister { .. }
            | Projection::UpdatedIndirectRegister { .. }
            | Projection::WrappedRegisterClassChoice { .. }
            | Projection::MemberShape { .. }
            | Projection::TupleNamedRegister { .. }
            | Projection::TupleArity { .. }
            | Projection::TupleArityThree { .. }
            | Projection::TupleMember { .. }
    )
}

fn structural_matches(recipe: CandidateRecipe) -> CandidateRecipe {
    let mut stages = match recipe {
        CandidateRecipe::SemanticInputs { program, inputs } => {
            let mut scalar_seen = false;
            let needs_guard = inputs.iter().any(|input| {
                if pure_structure(input) {
                    scalar_seen
                } else {
                    scalar_seen |= !matches!(input, Projection::Constant(_));
                    false
                }
            });
            if !needs_guard {
                return CandidateRecipe::SemanticInputs { program, inputs };
            }
            vec![SemanticStage {
                program: Some(program),
                fixup: false,
                inputs,
            }]
        }
        CandidateRecipe::SemanticSequence { stages } => stages,
        other => return other,
    };
    let mut guards = Vec::new();
    for input in stages.iter().flat_map(|stage| &stage.inputs) {
        if pure_structure(input) && !guards.contains(input) {
            guards.push(input.clone());
        }
    }
    if guards.is_empty() || guards.len() > 16 {
        return CandidateRecipe::SemanticSequence { stages };
    }
    if stages[0].program.is_none() {
        let remaining: Vec<_> = stages[0]
            .inputs
            .iter()
            .filter(|input| !pure_structure(input))
            .cloned()
            .collect();
        if guards.len() + remaining.len() <= 16 {
            guards.extend(remaining);
            stages[0].inputs = guards;
            return CandidateRecipe::SemanticSequence { stages };
        }
    }
    if stages.len() < 8 {
        stages.insert(
            0,
            SemanticStage {
                program: None,
                fixup: false,
                inputs: guards,
            },
        );
    }
    CandidateRecipe::SemanticSequence { stages }
}

// Only bounded match/encode/fixup sequences are executable. Unknown stages remain
// explicit unsupported candidates; match stages have no executable program.
fn parse_sequence(plan: &str, names: &mut NameTable) -> CandidateRecipe {
    let parsed = (|| {
        let mut stages: Vec<SemanticStage> = Vec::new();
        let mut encoded = false;
        let body = plan.strip_prefix("semv.sequence.v1:")?;
        let sequence = body
            .split_once(MODE_SELECTOR_PLAN_DIAGNOSTIC_SEPARATOR)
            .map_or(body, |(sequence, _)| sequence);
        for stage in sequence.split(';') {
            let (kind, body) = stage.split_once(':')?;
            let (program, inputs) = body.split_once('@')?;
            let program = match kind {
                "match" if program == "_" && !encoded => None,
                "encode" if !program.is_empty() && program != "_" => {
                    encoded = true;
                    Some(names.id(program))
                }
                "fixup" if encoded && !program.is_empty() && program != "_" => {
                    Some(names.id(program))
                }
                _ => return None,
            };
            let mut inputs = inputs
                .split(',')
                .map(|value| parse_projection(value, names))
                .collect::<Option<Vec<_>>>()?;
            if inputs.is_empty() || inputs.len() > 16 || stages.len() == 8 {
                return None;
            }
            if program.is_none() {
                // Match outputs have no positional consumer. Check pure root
                // structure before reading scalars, so a structurally impossible
                // candidate cannot observe values belonging to a later form.
                // MemberShape never evaluates its enclosed expression. Keep all
                // other predicates in order, including value/range checks whose
                // failed observations must remain visible to geometry proofs.
                inputs.sort_by_key(|input| !matches!(input, Projection::MemberShape { .. }));
            }
            if kind == "fixup"
                && !inputs.iter().all(|input| {
                    matches!(
                        input,
                        Projection::Constant(_)
                            | Projection::Expression(_)
                            | Projection::TargetExpression(_)
                            | Projection::TargetMember { .. }
                    ) || matches!(input, Projection::TupleValue { operand, item: 0 } if has_bounded_tuple_match(&stages, *operand))
                    || matches!(input, Projection::TupleMember { operand, item: 0, .. }
                        if stages.iter().any(|stage| !stage.fixup && stage.program.is_none()
                            && stage.inputs.contains(input)
                            && stage.inputs.contains(&Projection::TupleArityThree { operand: *operand })))
                })
            {
                return None;
            }
            if kind == "encode"
                && inputs.iter().any(|input| {
                    matches!(
                        input,
                        Projection::TargetExpression(_)
                            | Projection::AtomicTargetExpression(_)
                            | Projection::TargetMember { .. }
                    )
                })
            {
                return None;
            }
            stages.push(SemanticStage {
                program,
                fixup: kind == "fixup",
                inputs,
            });
        }
        encoded.then_some(CandidateRecipe::SemanticSequence { stages })
    })();
    parsed.unwrap_or_else(|| CandidateRecipe::Unsupported {
        plan: names.id(plan),
    })
}

fn has_bounded_tuple_match(stages: &[SemanticStage], operand: u8) -> bool {
    stages.iter().any(|stage| {
        !stage.fixup
            && stage.program.is_none()
            && (stage.inputs.contains(&Projection::TupleArity { operand })
                || stage
                    .inputs
                    .contains(&Projection::TupleArityThree { operand }))
            && stage.inputs.iter().any(|input| {
                matches!(
                    input,
                    Projection::TupleRegister { operand: other, item, .. }
                        if *other == operand && *item != 0
                ) || matches!(
                    input,
                    Projection::TupleNamedRegister { operand: other, .. } | Projection::TupleMember { operand: other, item: 0, .. } if *other == operand
                )
            })
    })
}

fn parse_semantic(
    plan: &str,
    prefix: &str,
    branch: bool,
    names: &mut NameTable,
) -> CandidateRecipe {
    let body = &plan[prefix.len()..];
    let Some((program, inputs)) = body.split_once('@') else {
        return CandidateRecipe::Unsupported {
            plan: names.id(plan),
        };
    };
    let inputs = inputs.split('|').next().unwrap_or(inputs);
    let parts = inputs.split(',').collect::<Vec<_>>();
    // The branch plan's third field is a requested candidate. Its `auto`
    // spelling becomes the existing numeric SEMV request sentinel.
    if branch
        && (parts.len() != 4
            || parts[0].parse::<u8>().is_err()
            || package::branch_target_value_program(parts[1]).is_err()
            || (parts[2] != "auto" && parts[2].parse::<u8>().is_err())
            || parts[3].parse::<u8>().is_err())
    {
        return CandidateRecipe::Unsupported {
            plan: names.id(plan),
        };
    }
    let inputs = parts
        .into_iter()
        .enumerate()
        .map(|(index, value)| {
            if branch && index == 2 && value == "auto" {
                Some(Projection::Constant(-1))
            } else {
                parse_projection(value, names)
            }
        })
        .collect::<Option<Vec<_>>>();
    let Some(inputs) = inputs else {
        return CandidateRecipe::Unsupported {
            plan: names.id(plan),
        };
    };
    if inputs.iter().any(|input| {
        matches!(
            input,
            Projection::TargetExpression(_)
                | Projection::AtomicTargetExpression(_)
                | Projection::TargetMember { .. }
        )
    }) {
        return CandidateRecipe::Unsupported {
            plan: names.id(plan),
        };
    }
    let program = names.id(program);
    if branch {
        CandidateRecipe::SemanticBranch { program, inputs }
    } else {
        CandidateRecipe::SemanticInputs { program, inputs }
    }
}

fn bounded_tuple_item(value: &str) -> Option<u8> {
    let item = value.parse().ok()?;
    (item <= 2).then_some(item)
}

fn register_index_projection(value: &str) -> Option<Projection> {
    if let Some(spec) = value
        .strip_prefix("reg")
        .filter(|spec| spec.contains(".classes"))
    {
        let (operand, first, second, transform) = parse_register_class_choice(spec, value).ok()?;
        if operand >= package::SOURCE_OPERAND_LIMIT {
            return None;
        }
        return Some(Projection::RegisterClassChoice {
            operand: operand as u8,
            first,
            second,
            shift: transform.shift,
            mask: transform.mask,
        });
    }

    let ((operand, class), other, transform) = if let Some(spec) =
        value.strip_prefix(package::MODE_SELECTOR_PLAN_REGISTER_INDEX_XOR_PREFIX)
    {
        let (left, right, transform) = parse_register_index_xor(spec, value).ok()?;
        (left, Some(right), transform)
    } else {
        let (left, transform) = parse_register_index(value.strip_prefix("reg")?, value).ok()?;
        (left, None, transform)
    };
    if operand >= package::SOURCE_OPERAND_LIMIT
        || class == u16::MAX
        || other.is_some_and(|(operand, class)| {
            operand >= package::SOURCE_OPERAND_LIMIT || class == u16::MAX
        })
    {
        return None;
    }
    let operand = u8::try_from(operand).ok()?;
    if other.is_none() && transform == RegisterIndexTransform::IDENTITY {
        return Some(Projection::Register { operand, class });
    }
    Some(Projection::RegisterIndex {
        operand,
        class,
        other: other.map(|(operand, class)| (operand as u8, class)),
        shift: transform.shift,
        mask: transform.mask,
    })
}

fn parse_projection(value: &str, names: &mut NameTable) -> Option<Projection> {
    if let Some(entries) = parse_register_list_mask(value) {
        return Some(Projection::RegisterListMask(
            entries
                .into_iter()
                .map(|(name, bits)| (names.id(name), bits))
                .collect(),
        ));
    }
    for (prefix, expected_unique) in [
        (package::MODE_SELECTOR_PLAN_DISTINCT_REGISTER_PREFIX, true),
        (package::MODE_SELECTOR_PLAN_DUPLICATE_REGISTER_PREFIX, false),
    ] {
        if let Some(operand) = value.strip_prefix(prefix) {
            let operand: u8 = operand.parse().ok()?;
            return (operand < 3).then_some(Projection::NameUniqueness {
                operand,
                expected_unique,
            });
        }
    }
    if value.starts_with("xp1:") {
        return path::parse(value, names);
    }
    if let Some(mask) = parse_register_mask(value) {
        return Some(mask);
    }
    if let Some(rest) = value.strip_prefix("target_atom:expr") {
        return rest.parse().ok().map(Projection::AtomicTargetExpression);
    }
    if let Some(rest) = value.strip_prefix("target:expr") {
        return rest.parse().ok().map(Projection::TargetExpression);
    }
    if let Some(rest) = value.strip_prefix("target:") {
        let (operand, qualifier) = parse_member_projection(rest)?;
        return Some(Projection::TargetMember {
            operand,
            qualifier: names.id(qualifier),
        });
    }
    if let Some(projected) = value_projection_source(value).ok()? {
        let program = names.id(projected.program);
        let source = Box::new(parse_projection(projected.source, names)?);
        let context = projected.context.map(|context| match context {
            ValueProgramContext::Position => ValueProgramContext::Position,
            ValueProgramContext::Symbol => ValueProgramContext::Symbol,
            ValueProgramContext::State(key) => ValueProgramContext::State(key.to_string()),
        });
        return Some(if projected.required {
            Projection::RequiredValueProgram {
                program,
                source,
                context,
            }
        } else {
            Projection::ValueProgram {
                program,
                source,
                context,
            }
        });
    }
    if let Some(rest) = value.strip_prefix("literal:") {
        return rest.parse().ok().map(Projection::Constant);
    }
    if let Ok(value) = value.parse() {
        return Some(Projection::Constant(value));
    }
    if let Some(rest) = value.strip_prefix("immediate") {
        let operand = rest.parse::<u8>().ok()?;
        return (operand <= 2).then_some(Projection::ImmediateExpression(operand));
    }
    if let Some(source) = value.strip_prefix(package::MODE_SELECTOR_PLAN_SIGNED_SCALAR_PREFIX) {
        if source != package::MODE_SELECTOR_PLAN_DEFAULT_SCALAR_EXPR0
            && indirect_value_source(source).is_none()
            && signed_path_source(source).is_none()
        {
            return None;
        }
        return parse_projection(source, names)
            .map(|source| Projection::SignedScalar(Box::new(source)));
    }
    if value == package::MODE_SELECTOR_PLAN_DEFAULT_SCALAR_EXPR0 {
        return Some(Projection::DefaultScalarExpression);
    }
    if let Some(rest) = value.strip_prefix("bare_register_update") {
        let (operand, name_mode) = rest.split_once('=')?;
        let (name, mode) = name_mode.split_once('.')?;
        let operand = operand.parse().ok()?;
        let mode = mode.parse().ok()?;
        return (operand <= 2 && !name.is_empty() && mode <= 3).then(|| {
            Projection::BareRegisterUpdate {
                operand,
                name: names.id(name),
                mode,
            }
        });
    }
    if let Some(rest) = value.strip_prefix("scalar_expr") {
        return rest.parse().ok().map(Projection::ScalarExpression);
    }
    if let Some(rest) = value.strip_prefix("expr") {
        return rest.parse().ok().map(Projection::Expression);
    }
    if let Some((operand, index_class)) = absolute_value_source(value) {
        return Some(Projection::AbsoluteValue {
            operand,
            index_class,
        });
    }
    if let Some((operand, bracketed)) = indirect_value_source(value) {
        let operand = operand.parse::<u8>().ok()?;
        return (operand < 3).then_some(Projection::IndirectValue { operand, bracketed });
    }
    if let Some(rest) = value.strip_prefix("indirect_tuple_named_register") {
        let (operand, name) = rest.split_once(".item1=")?;
        if name.is_empty() {
            return None;
        }
        return Some(Projection::TupleNamedRegister {
            operand: operand.parse().ok()?,
            name: names.id(name),
        });
    }
    if let Some(rest) = value.strip_prefix("named_register") {
        let (operand, name) = rest.split_once('=')?;
        if name.is_empty() {
            return None;
        }
        return Some(Projection::NamedRegister {
            operand: operand.parse().ok()?,
            name: names.id(name),
        });
    }
    if let Some(spec) = value.strip_prefix(package::MODE_SELECTOR_PLAN_BOUNDED_REGISTER_PREFIX) {
        let (operand, rest) = spec.split_once(".class")?;
        let (class, rest) = rest.split_once(".min")?;
        let (min, max) = rest.split_once(".max")?;
        let (operand, class, min, max) = (
            operand.parse().ok()?,
            class.parse().ok()?,
            min.parse().ok()?,
            max.parse().ok()?,
        );
        return (operand <= 2 && class != u16::MAX && min <= max).then_some(
            Projection::BoundedRegister {
                operand,
                class,
                min,
                max,
            },
        );
    }
    if let Some(spec) =
        value.strip_prefix(package::MODE_SELECTOR_PLAN_CALL_ARG_REGISTER_SEQUENCE_PREFIX)
    {
        let (operand, rest) = spec.split_once(".arg0.arg1.class")?;
        let (class, relation) = rest.split_once('.')?;
        let (relation, callee) = relation.split_once(".callee=")?;
        let (class, other) = if let Some(classes) = class.strip_prefix("es") {
            let (first, second) = classes.split_once('+')?;
            let first = first.parse::<u16>().ok()?;
            let second = second.parse::<u16>().ok()?;
            if first == second || first == u16::MAX || second == u16::MAX || relation != "distinct"
            {
                return None;
            }
            (first, Some(second))
        } else {
            (class.parse().ok()?, None)
        };
        let alignment = if other.is_some() {
            CALL_INDEX_DISTINCT_CHOICE
        } else if relation == "distinct" {
            u8::MAX
        } else {
            let alignment = relation.strip_prefix("align")?.parse::<u8>().ok()?;
            if !alignment.is_power_of_two() {
                return None;
            }
            alignment
        };
        if callee.is_empty()
            || !callee
                .bytes()
                .all(|c| c.is_ascii_alphanumeric() || c == b'_')
        {
            return None;
        }
        let operand = operand.parse().ok()?;
        return (operand <= 2 && class != u16::MAX).then_some(Projection::CallRegisterIndex {
            operand,
            class,
            argument: 0,
            pair: Some((alignment, names.id(callee))),
            shift: 0,
            mask: other.unwrap_or(u16::MAX),
        });
    }
    if let Some(rest) = value.strip_prefix("call_arg_value") {
        let (operand, argument) = rest.split_once(".arg")?;
        let (operand, argument) = (operand.parse::<u8>().ok()?, argument.parse::<u8>().ok()?);
        return (operand <= 2 && argument <= 1)
            .then_some(Projection::CallArgumentValue { operand, argument });
    }
    if let Some(rest) = value
        .strip_prefix("call_arg_register")
        .filter(|rest| rest.contains(".classes"))
    {
        let (operand, rest) = rest.split_once(".arg")?;
        let operand = operand.parse::<u8>().ok()?;
        let (argument, first, second, transform) = parse_register_class_choice(rest, value).ok()?;
        return (operand <= 2 && argument <= 1).then_some(Projection::CallRegisterClassChoice {
            operand,
            argument: argument as u8,
            first,
            second,
            shift: transform.shift,
            mask: transform.mask,
        });
    }
    for (prefix, indirect) in [
        ("call_arg_register", false),
        ("call_arg_indirect_register", true),
    ] {
        if let Some(rest) = value.strip_prefix(prefix) {
            let (operand, rest) = rest.split_once(".arg")?;
            let (argument, class) = rest.split_once(".class")?;
            let operand = operand.parse::<u8>().ok()?;
            let argument = argument.parse::<u8>().ok()?;
            let (class, transform) = parse_register_index_projection(class, value).ok()?;
            if operand > 2 || argument > 1 || class == u16::MAX {
                return None;
            }
            if transform != RegisterIndexTransform::IDENTITY {
                return (!indirect).then_some(Projection::CallRegisterIndex {
                    operand,
                    argument,
                    class,
                    pair: None,
                    shift: transform.shift,
                    mask: transform.mask,
                });
            }
            return Some(if indirect {
                Projection::CallArgumentIndirectRegister {
                    operand,
                    argument,
                    class,
                }
            } else {
                Projection::CallArgumentRegister {
                    operand,
                    argument,
                    class,
                }
            });
        }
    }
    if value.starts_with("reg") {
        return register_index_projection(value);
    }
    for (prefix, token) in [
        ("indirect_reg", 0),
        ("unary_plus_indirect_reg", 18),
        ("unary_minus_indirect_reg", 19),
    ] {
        if let Some(rest) = value
            .strip_prefix(prefix)
            .filter(|rest| rest.contains(".classes"))
        {
            let (operand, first, second, transform) =
                parse_register_class_choice(rest, value).ok()?;
            if transform != RegisterIndexTransform::IDENTITY || operand > 2 || first == second {
                return None;
            }
            return Some(Projection::WrappedRegisterClassChoice {
                operand: operand as u8,
                first,
                second,
                token,
            });
        }
    }
    if let Some(rest) = value.strip_prefix("indirect_reg") {
        let (operand, class) = rest.split_once(".class")?;
        return Some(Projection::IndirectRegister {
            operand: operand.parse().ok()?,
            class: class.parse().ok()?,
        });
    }
    for (prefix, token) in [
        ("unary_plus_indirect_reg", 18),
        ("unary_minus_indirect_reg", 19),
    ] {
        if let Some(rest) = value.strip_prefix(prefix) {
            let (operand, class) = rest.split_once(".class")?;
            return Some(Projection::UpdatedIndirectRegister {
                operand: operand.parse().ok()?,
                class: class.parse().ok()?,
                token,
            });
        }
    }
    if let Some(rest) = value.strip_prefix("member_shape") {
        let (operand, qualifier) = parse_member_spec(rest)?;
        return Some(Projection::MemberShape {
            operand,
            qualifier: names.id(qualifier),
        });
    }
    if let Some((operand, qualifier)) = parse_member_projection(value) {
        return Some(Projection::Member {
            operand,
            qualifier: names.id(qualifier),
        });
    }
    if let Some(rest) = value.strip_prefix("indirect_tuple_qualified_reg") {
        let (operand, rest) = rest.split_once(".item")?;
        let (item, rest) = rest.split_once(".qualifier")?;
        let item = bounded_tuple_item(item)?;
        let (qualifier, class) = rest.split_once(".class")?;
        if qualifier.is_empty() {
            return None;
        }
        return Some(Projection::TupleQualifiedRegister {
            operand: operand.parse().ok()?,
            item,
            class: class.parse().ok()?,
            qualifier: names.id(qualifier),
        });
    }
    if let Some(rest) = value.strip_prefix("indirect_tuple_reg") {
        let (operand, rest) = rest.split_once(".item")?;
        let (item, tail) = rest.split_once(".class")?;
        let item = bounded_tuple_item(item)?;
        return Some(Projection::TupleRegister {
            operand: operand.parse().ok()?,
            item,
            class: tail.parse().ok()?,
        });
    }
    if let Some(rest) = value.strip_prefix("indirect_tuple_member") {
        let (operand, rest) = rest.split_once(".item")?;
        let (item, qualifier) = rest.split_once(".field")?;
        if qualifier.is_empty()
            || !qualifier
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || b == b'_')
        {
            return None;
        }
        let operand = operand.parse::<u8>().ok().filter(|n| *n <= 2)?;
        return Some(Projection::TupleMember {
            operand,
            item: bounded_tuple_item(item)?,
            qualifier: names.id(qualifier),
        });
    }
    if let Some(rest) = value.strip_prefix("indirect_tuple_value") {
        let (operand, item) = rest.split_once(".item")?;
        let item = bounded_tuple_item(item)?;
        return Some(Projection::TupleValue {
            operand: operand.parse().ok()?,
            item,
        });
    }
    if let Some(rest) = value.strip_prefix("indirect_tuple_identity_scale") {
        let (operand, item) = rest.split_once(".item")?;
        return Some(Projection::TupleIdentityScale {
            operand: operand.parse().ok()?,
            item: bounded_tuple_item(item)?,
        });
    }
    if let Some(rest) = value.strip_prefix("indirect_tuple_arity") {
        let (operand, arity) = rest.split_once(".value")?;
        if arity == "3" {
            return Some(Projection::TupleArityThree {
                operand: operand.parse().ok()?,
            });
        }
        if arity != "2" {
            return None;
        }
        return Some(Projection::TupleArity {
            operand: operand.parse().ok()?,
        });
    }
    None
}

pub(crate) fn parse_register_list_mask(source: &str) -> Option<Vec<(&str, u8)>> {
    let mut result = Vec::new();
    for entry in source.strip_prefix("register_list_mask.")?.split('+') {
        let (name, bits) = entry.split_once('=')?;
        let bits = bits.parse::<u8>().ok().filter(|bits| *bits != 0)?;
        if name.is_empty()
            || result.len() >= 16
            || result
                .iter()
                .any(|&(other, _)| name.eq_ignore_ascii_case(other))
        {
            return None;
        }
        result.push((name, bits));
    }
    (!result.is_empty()).then_some(result)
}

fn parse_register_mask(value: &str) -> Option<Projection> {
    let rest = value.strip_prefix("register_mask")?;
    let (operand, mapping) = rest.split_once(".map")?;
    let operand = operand.parse::<u8>().ok()?;
    let (mapping, reverse) = if let Some(mapping) = mapping.strip_suffix(".reverse16") {
        (mapping, true)
    } else {
        (mapping, false)
    };
    let (first, second) = mapping
        .split_once('+')
        .map_or((mapping, None), |(first, second)| (first, Some(second)));
    let (first_class, first_shift) = first.split_once('=')?;
    let first_class = first_class.parse::<u16>().ok()?;
    let first_shift = first_shift.parse::<u8>().ok()?;
    let (second_class, second_shift) = if let Some(second) = second {
        let (class, shift) = second.split_once('=')?;
        let class = class.parse::<u16>().ok()?;
        if class == u16::MAX {
            return None;
        }
        (class, shift.parse::<u8>().ok()?)
    } else {
        (u16::MAX, 0)
    };
    if operand > 2
        || first_class == u16::MAX
        || first_class == second_class
        || first_shift > 15
        || second_shift > 15
    {
        return None;
    }
    Some(Projection::RegisterMask {
        operand,
        first_class,
        first_shift,
        second_class,
        second_shift,
        reverse,
    })
}

fn parse_member_projection(value: &str) -> Option<(u8, &str)> {
    let rest = value.strip_prefix("member")?;
    parse_member_spec(rest)
}

fn parse_member_spec(rest: &str) -> Option<(u8, &str)> {
    let (operand, qualifier) = rest.split_once(MODE_SELECTOR_PLAN_MEMBER_FIELD_SEPARATOR)?;
    if operand.is_empty()
        || !operand.bytes().all(|byte| byte.is_ascii_digit())
        || qualifier.is_empty()
    {
        return None;
    }
    Some((operand.parse().ok()?, qualifier))
}

fn member_binding_fields(plan: &str) -> BTreeSet<(u8, &str)> {
    let plan = plan
        .split_once(MODE_SELECTOR_PLAN_DIAGNOSTIC_SEPARATOR)
        .map_or(plan, |(body, _)| body);
    let bodies: Vec<_> = if let Some(sequence) = plan.strip_prefix("semv.sequence.v1:") {
        sequence
            .split(';')
            .filter_map(|stage| {
                let (kind, body) = stage.split_once(':')?;
                matches!(kind, "match" | "encode" | "fixup").then_some(body)
            })
            .collect()
    } else {
        ["semv.inputs.v1:", "semv.reject.v1:", "semv.branch.v1:"]
            .into_iter()
            .find_map(|prefix| plan.strip_prefix(prefix))
            .into_iter()
            .collect()
    };
    bodies
        .into_iter()
        .filter_map(|body| {
            let (program, inputs) = body.split_once('@')?;
            (!program.is_empty()).then_some(inputs)
        })
        .flat_map(|inputs| inputs.split(','))
        .filter_map(member_binding_field)
        .collect()
}

fn member_binding_field(source: &str) -> Option<(u8, &str)> {
    if let Some(rest) = source.strip_prefix("indirect_tuple_member") {
        let (operand, rest) = rest.split_once(".item")?;
        let (_, qualifier) = rest.split_once(".field")?;
        return Some((operand.parse().ok()?, qualifier));
    }
    if let Some(spec) = source.strip_prefix("xp1:") {
        let mut names = NameTable::default();
        path::parse(source, &mut names)?;
        let (operand, _) = spec.split_once('/')?;
        return Some((
            operand.parse().ok()?,
            spec.rsplit('/').next()?.strip_prefix('m')?,
        ));
    }
    if let Some(projected) = value_projection_source(source).ok()? {
        return member_binding_field(projected.source);
    }
    if let Some(source) = source.strip_prefix("target:") {
        return parse_member_projection(source);
    }
    if let Some(rest) = source.strip_prefix("member_shape") {
        return parse_member_spec(rest);
    }
    parse_member_projection(source)
}

fn split_qualifier(value: &str) -> (&str, Option<&str>) {
    value
        .rsplit_once('.')
        .map_or((value, None), |(base, qualifier)| (base, Some(qualifier)))
}

#[derive(Default)]
struct NameTable {
    names: Vec<String>,
    ids: BTreeMap<String, u16>,
    reverse: BTreeMap<u32, String>,
    overflow: bool,
    frozen: bool,
}
impl NameTable {
    fn from_core(core: &RuntimeModelCore) -> Result<Self, String> {
        let mut reverse = BTreeMap::new();
        for (name, id) in &core.interned_ids {
            reverse.insert(*id, name.clone());
        }
        let mut names = reverse.values().cloned().collect::<Vec<_>>();
        names.sort();
        names.dedup();
        if names.len() > u16::MAX as usize + 1 {
            return Err("binary-source package name dictionary exceeds u16".into());
        }
        let ids = names
            .iter()
            .enumerate()
            .map(|(id, name)| (name.clone(), id as u16))
            .collect();
        Ok(Self {
            names,
            ids,
            reverse,
            overflow: false,
            frozen: false,
        })
    }
    fn from_seed(core: &RuntimeModelCore, seed: &[String]) -> Result<Self, String> {
        let prefix = Self::from_core(core)?;
        if seed.len() > u16::MAX as usize {
            return Err("binary-source name seed exceeds reserved-sentinel capacity".into());
        }
        if !seed.starts_with(&prefix.names) {
            return Err("binary-source name seed does not preserve the exact core prefix".into());
        }
        let mut ids = BTreeMap::new();
        for (index, name) in seed.iter().enumerate() {
            if name != &name.to_ascii_lowercase()
                || ids.insert(name.clone(), index as u16).is_some()
            {
                return Err(
                    "binary-source name seed must contain unique canonical identities".into(),
                );
            }
        }
        Ok(Self {
            names: seed.to_vec(),
            ids,
            reverse: prefix.reverse,
            overflow: false,
            frozen: true,
        })
    }

    fn validate_domain(&self) -> Result<(), String> {
        if self.overflow {
            return Err(if self.frozen {
                "binary-source name seed is missing a pipeline identity"
            } else {
                "binary-source package name dictionary exceeds u16"
            }
            .into());
        }
        Ok(())
    }
    fn id(&mut self, value: &str) -> u16 {
        let key = value.to_ascii_lowercase();
        if let Some(id) = self.ids.get(&key) {
            return *id;
        }
        if self.frozen {
            self.overflow = true;
            return 0;
        }
        let Ok(id) = u16::try_from(self.names.len()) else {
            self.overflow = true;
            return 0;
        };
        self.names.push(key.clone());
        self.ids.insert(key, id);
        id
    }
    fn name(&self, id: u32) -> &str {
        self.reverse.get(&id).map(String::as_str).unwrap_or("")
    }
    fn core_id(&self, id: u32) -> u16 {
        self.ids[self.name(id)]
    }
    fn finish(self) -> Vec<String> {
        self.names
    }
}

#[derive(Default)]
struct QualifierTable {
    values: Vec<String>,
    ids: BTreeMap<String, u8>,
    overflow: bool,
}
impl QualifierTable {
    fn id(&mut self, value: &str) -> u8 {
        let key = value.to_ascii_lowercase();
        if let Some(id) = self.ids.get(&key) {
            return *id;
        }
        let Ok(id) = u8::try_from(self.values.len()) else {
            self.overflow = true;
            return 0;
        };
        self.values.push(key.clone());
        self.ids.insert(key, id);
        id
    }
    fn finish(self) -> Vec<String> {
        self.values
    }
}

#[cfg(test)]
mod tests {
    use super::{
        known_name_exclusions, member_excluded, parse_member_projection, parse_projection,
        parse_register_mask, pure_structure, role_projections, structural_matches, BTreeMap,
        BTreeSet, CandidateRecipe, NameTable, NumericRegister, Projection, SemanticStage,
    };

    #[test]
    fn name_uniqueness_preserves_both_match_and_reject_roles() {
        let mut names = NameTable {
            names: Vec::new(),
            ids: BTreeMap::new(),
            reverse: BTreeMap::new(),
            overflow: false,
            frozen: false,
        };
        for (spelling, operand, expected_unique) in [
            ("distinct_register1", 1, true),
            ("duplicate_register2", 2, false),
        ] {
            let expected = Projection::NameUniqueness {
                operand,
                expected_unique,
            };
            assert_eq!(
                parse_projection(spelling, &mut names),
                Some(expected.clone())
            );
            assert!(pure_structure(&expected));
        }
        assert_eq!(
            role_projections(
                "semv.reject.v1:diagnostic@duplicate_register1,reg1.class0",
                &mut names
            ),
            vec![
                Projection::NameUniqueness {
                    operand: 1,
                    expected_unique: false
                },
                Projection::Register {
                    operand: 1,
                    class: 0
                }
            ]
        );
        for invalid in [
            "distinct_register3",
            "duplicate_register9",
            "distinct_register1.extra",
            "duplicate_register",
        ] {
            assert_eq!(parse_projection(invalid, &mut names), None, "{invalid}");
        }
    }

    #[test]
    fn operand_roles_keep_complete_canonical_views_without_value_programs() {
        let mut names = NameTable {
            names: Vec::new(),
            ids: BTreeMap::new(),
            reverse: BTreeMap::new(),
            overflow: false,
            frozen: false,
        };
        let roles = role_projections(
            "semv.sequence.v1:match:_@indirect_tuple_reg0.item1.class1,indirect_tuple_arity0.value2;encode:future@required_value_program:missing:indirect_tuple_value0.item0,indirect_tuple_reg0.item1.class1",
            &mut names,
        );
        assert_eq!(
            roles,
            vec![
                Projection::TupleRegister {
                    operand: 0,
                    item: 1,
                    class: 1
                },
                Projection::TupleArity { operand: 0 },
                Projection::TupleValue {
                    operand: 0,
                    item: 0
                },
            ]
        );
        assert!(role_projections(
            "semv.sequence.v1:match:_@reg0.class1;encode:future@unknown_predicate",
            &mut names,
        )
        .is_empty());
        assert_eq!(
            role_projections(
                "semv.sequence.v1:match:_@reg0.class1;encode:future@literal:0;fixup:future@expr1",
                &mut names,
            ),
            vec![
                Projection::Register {
                    operand: 0,
                    class: 1
                },
                Projection::Expression(1)
            ]
        );
        assert!(role_projections(
            "semv.sequence.v1:match:_@reg0.class1;encode:future@literal:0;fixup:future@unknown_predicate",
            &mut names,
        ).is_empty());
        assert!(role_projections(
            "semv.sequence.v1:match:invalid@reg0.class1;encode:future@literal:0",
            &mut names,
        )
        .is_empty());
        assert!(role_projections("none", &mut names).is_empty());
    }

    #[test]
    fn immediate_projection_lowers_three_numeric_operand_slots() {
        let mut names = NameTable {
            names: Vec::new(),
            ids: BTreeMap::new(),
            reverse: BTreeMap::new(),
            overflow: false,
            frozen: false,
        };
        for operand in 0..=2 {
            assert_eq!(
                parse_projection(&format!("immediate{operand}"), &mut names),
                Some(Projection::ImmediateExpression(operand))
            );
        }
        for source in [
            "immediate",
            "immediate3",
            "immediate256",
            "immediate-1",
            "immediate0.extra",
        ] {
            assert_eq!(parse_projection(source, &mut names), None, "{source}");
        }
        assert!(
            matches!(super::parse_recipe("semv.inputs.v1:pflush@expr0,immediate1", &mut names),
            CandidateRecipe::SemanticInputs { inputs, .. }
                if inputs == [Projection::Expression(0), Projection::ImmediateExpression(1)])
        );
        assert!(
            matches!(parse_projection("value_program:mask:immediate1", &mut names),
            Some(Projection::ValueProgram { source, .. }) if *source == Projection::ImmediateExpression(1))
        );
        assert!(matches!(
            super::parse_recipe("semv.inputs.v1:pflush@expr0,immediate3", &mut names),
            CandidateRecipe::Unsupported { .. }
        ));
    }

    #[test]
    fn register_mask_projection_requires_bounded_unambiguous_map() {
        assert_eq!(
            parse_register_mask("register_mask1.map0=0+1=8"),
            Some(Projection::RegisterMask {
                operand: 1,
                first_class: 0,
                first_shift: 0,
                second_class: 1,
                second_shift: 8,
                reverse: false,
            })
        );
        assert_eq!(
            parse_register_mask("register_mask0.map0=0+1=8.reverse16"),
            Some(Projection::RegisterMask {
                operand: 0,
                first_class: 0,
                first_shift: 0,
                second_class: 1,
                second_shift: 8,
                reverse: true,
            })
        );
        for invalid in [
            "register_mask3.map0=0+1=8",
            "register_mask1.map0=0+0=8",
            "register_mask1.map0=32+1=8",
            "register_mask1.map0=0+1=32",
            "register_mask1.map0=16+1=8",
            "register_mask1.map0=16+1=8.reverse16",
            "register_mask1.map0=0+1=8.reverse8",
            "register_mask1.map0=0+1=8+2=12",
        ] {
            assert_eq!(parse_register_mask(invalid), None, "{invalid}");
        }
    }

    #[test]
    fn third_operand_indirect_call_arguments_lower_without_identity_rules() {
        let mut names = NameTable {
            names: Vec::new(),
            ids: BTreeMap::new(),
            reverse: BTreeMap::new(),
            overflow: false,
            frozen: false,
        };
        for argument in 0..=1 {
            assert_eq!(
                parse_projection(
                    &format!("call_arg_indirect_register2.arg{argument}.class1"),
                    &mut names
                ),
                Some(Projection::CallArgumentIndirectRegister {
                    operand: 2,
                    argument,
                    class: 1
                })
            );
        }
        assert!(matches!(
            parse_projection("call_arg_register2.arg0.class0", &mut names),
            Some(Projection::CallArgumentRegister { operand: 2, .. })
        ));
        for value in [
            "call_arg_indirect_register3.arg0.class1",
            "call_arg_indirect_register2.arg2.class1",
            "call_arg_indirect_register2.arg0.class65535",
            "call_arg_indirect_register2.arg0.class1.extra",
        ] {
            assert_eq!(parse_projection(value, &mut names), None, "{value}");
        }
        let plan = "semv.sequence.v1:match:_@call_arg_register0.arg0.class0,call_arg_register1.arg1.class0,call_arg_indirect_register2.arg0.class1,call_arg_indirect_register2.arg1.class1;encode:word@literal:3324";
        assert!(matches!(
            super::parse_recipe(plan, &mut names),
            CandidateRecipe::SemanticSequence { .. }
        ));
    }

    #[test]
    fn compact_call_argument_register_projection_is_bounded() {
        let mut names = NameTable {
            names: Vec::new(),
            ids: BTreeMap::new(),
            reverse: BTreeMap::new(),
            overflow: false,
            frozen: false,
        };
        assert_eq!(
            parse_projection("call_arg_register1.arg1.class2", &mut names),
            Some(Projection::CallArgumentRegister {
                operand: 1,
                argument: 1,
                class: 2
            })
        );
        for invalid in [
            "call_arg_register3.arg0.class2",
            "call_arg_register1.arg2.class2",
            "call_arg_register1.arg1.class65535",
            "call_arg_register1.arg1.class2.extra",
            "call_arg_register_sequence1.arg0.arg1.class2.align2",
            "call_arg_register_sequence1.arg0.arg1.class2.align0.callee=group",
            "call_arg_register_sequence1.arg0.arg1.class2.align3.callee=group",
            "call_arg_register_sequence1.arg0.arg2.class2.align2.callee=group",
            "call_arg_register1.arg0.class2.shr16",
            "bounded_reg1.class0.min3.max2",
        ] {
            assert_eq!(parse_projection(invalid, &mut names), None, "{invalid}");
        }
    }

    #[test]
    fn register_constraints_retain_both_call_arguments_and_the_bounded_register() {
        let mut names = NameTable::default();
        let alternate = role_projections("semv.sequence.v1:match:_@call_arg_register_sequence1.arg0.arg1.classes0+12.distinct.callee=pair;encode:word@call_arg_register1.arg0.classes0+12,call_arg_register1.arg1.classes0+12", &mut names);
        assert_eq!(
            alternate,
            [
                Projection::CallRegisterClassChoice {
                    operand: 1,
                    argument: 0,
                    first: 0,
                    second: 12,
                    shift: 0,
                    mask: u16::MAX
                },
                Projection::CallRegisterClassChoice {
                    operand: 1,
                    argument: 1,
                    first: 0,
                    second: 12,
                    shift: 0,
                    mask: u16::MAX
                },
            ]
        );
        let roles = role_projections("semv.sequence.v1:match:_@call_arg_register_sequence1.arg0.arg1.class2.align2.callee=group,bounded_reg0.class3.min0.max7;encode:word@call_arg_register1.arg0.class2.shr4,call_arg_register1.arg0.class2.and15", &mut names);
        assert_eq!(
            roles,
            [
                Projection::CallArgumentRegister {
                    operand: 1,
                    argument: 0,
                    class: 2
                },
                Projection::CallArgumentRegister {
                    operand: 1,
                    argument: 1,
                    class: 2
                },
                Projection::Register {
                    operand: 0,
                    class: 3
                },
            ]
        );
    }

    #[test]
    fn single_class_register_mask_uses_absent_class_sentinel() {
        assert_eq!(
            parse_register_mask("register_mask0.map2=0"),
            Some(Projection::RegisterMask {
                operand: 0,
                first_class: 2,
                first_shift: 0,
                second_class: u16::MAX,
                second_shift: 0,
                reverse: false
            })
        );
        for invalid in [
            "register_mask0.map65535=0",
            "register_mask0.map2=16",
            "register_mask0.map2=0+65535=0",
            "register_mask0.map2=0+",
            "register_mask0.map2=0.reverse8",
        ] {
            assert_eq!(parse_register_mask(invalid), None, "{invalid}");
        }
    }

    #[test]
    fn named_register_projection_normalizes_the_name() {
        let mut names = NameTable {
            names: Vec::new(),
            ids: BTreeMap::new(),
            reverse: BTreeMap::new(),
            overflow: false,
            frozen: false,
        };
        assert_eq!(
            parse_projection("named_register1=INDEX", &mut names),
            Some(Projection::NamedRegister {
                operand: 1,
                name: 0
            })
        );
        assert_eq!(names.names, ["index"]);
        assert_eq!(parse_projection("named_register1=", &mut names), None);
    }

    #[test]
    fn known_name_rejection_proofs_respect_classes_ranges_and_scope() {
        let names = ["r0", "r1", "b0007", "b8"].map(str::to_string);
        let registers = vec![
            NumericRegister {
                name: 0,
                class: 0,
                index: 0,
                owner_rank: 0,
            },
            NumericRegister {
                name: 1,
                class: 1,
                index: 1,
                owner_rank: 0,
            },
            NumericRegister {
                name: 2,
                class: 9,
                index: 7,
                owner_rank: 0,
            },
            NumericRegister {
                name: 3,
                class: 9,
                index: 8,
                owner_rank: 0,
            },
            NumericRegister {
                name: 0,
                class: 1,
                index: 0,
                owner_rank: 1,
            },
        ];
        assert_eq!(
            known_name_exclusions("semv.reject.v1:bad@reg0.class1", &registers, &names),
            [(0, 0), (0, 2), (0, 3)]
        );
        assert_eq!(
            known_name_exclusions(
                "semv.reject.v1:bad@register_or_named_range1.classes0+1.prefixB.min0.max7",
                &registers,
                &names
            ),
            [(1, 3)]
        );
        assert_eq!(
            known_name_exclusions(
                "semv.reject.v1:bad@register_or_named_range0.classes1.prefixb.min0.max7",
                &registers,
                &names
            ),
            [(0, 0), (0, 3)]
        );
        for plan in [
            "semv.reject.v2:bad@reg0.class0",
            "semv.inputs.v1:enc@reg0.class0",
            "semv.reject.v1:bad@unknown0",
            "semv.reject.v1:bad@register_or_named_range0.classes1.prefixb.min8.max7",
            "semv.reject.v1:bad@register_or_named_range0.classes1.prefixb.min0.max7.extra",
        ] {
            assert!(
                known_name_exclusions(plan, &registers, &names).is_empty(),
                "{plan}"
            );
        }
        // Unknown conjuncts do not erase an independently proven mismatch.
        assert_eq!(
            known_name_exclusions("semv.reject.v1:bad@future0,reg1.class1", &registers, &names),
            [(1, 0), (1, 2), (1, 3)]
        );
    }

    #[test]
    fn canonical_member_projection_excludes_field_marker_from_name() {
        assert_eq!(parse_member_projection("member1.fieldW"), Some((1, "W")));
        assert_eq!(parse_member_projection("member1.field"), None);
        assert_eq!(parse_member_projection("member1.W"), None);
    }

    #[test]
    fn structural_matches_precede_scalar_reads_without_reordering_program_inputs() {
        let scalar = Projection::Expression(0);
        let register = Projection::IndirectRegister {
            operand: 1,
            class: 1,
        };
        let inputs = vec![Projection::Constant(7), scalar.clone(), register.clone()];
        let CandidateRecipe::SemanticSequence { stages } =
            structural_matches(CandidateRecipe::SemanticInputs {
                program: 12,
                inputs: inputs.clone(),
            })
        else {
            panic!("a later structural selector requires a match guard")
        };
        assert_eq!(stages.len(), 2);
        assert_eq!(
            stages[0],
            SemanticStage {
                program: None,
                fixup: false,
                inputs: vec![register.clone()]
            }
        );
        assert_eq!(
            stages[1],
            SemanticStage {
                program: Some(12),
                fixup: false,
                inputs
            }
        );
        let fixup = SemanticStage {
            program: Some(13),
            fixup: true,
            inputs: vec![Projection::TargetExpression(0)],
        };
        let encode = SemanticStage {
            program: Some(12),
            fixup: false,
            inputs: vec![scalar.clone(), register.clone()],
        };
        let CandidateRecipe::SemanticSequence { stages } =
            structural_matches(CandidateRecipe::SemanticSequence {
                stages: vec![encode.clone(), fixup.clone()],
            })
        else {
            unreachable!()
        };
        assert_eq!(stages[0].inputs, vec![register]);
        assert_eq!(stages[1], encode);
        assert_eq!(stages[2], fixup);
        // Scalar value programs and product/scale projections are not shape
        // predicates: failed range/value reads must remain geometry observations.
        for input in [
            scalar,
            Projection::TupleValue {
                operand: 0,
                item: 0,
            },
            Projection::TupleIdentityScale {
                operand: 0,
                item: 0,
            },
            Projection::TupleRegister {
                operand: 0,
                item: 0,
                class: 1,
            },
            Projection::TupleQualifiedRegister {
                operand: 0,
                item: 0,
                class: 1,
                qualifier: 1,
            },
        ] {
            assert!(!pure_structure(&input));
        }
    }

    #[test]
    fn member_shape_sequence_preserves_package_field_identity() {
        let mut names = NameTable {
            names: Vec::new(),
            ids: BTreeMap::new(),
            reverse: BTreeMap::new(),
            overflow: false,
            frozen: false,
        };
        let plan = "semv.sequence.v1:match:_@expr0,member_shape1.fieldWidth;encode:word@expr0;fixup:fix.abs32@target:member1.fieldWidth";
        let CandidateRecipe::SemanticSequence { stages } = super::parse_recipe(plan, &mut names)
        else {
            panic!("member-shape match and member target must lower together");
        };
        let field = names.id("Width");
        assert_eq!(
            stages[0].inputs,
            [
                Projection::MemberShape {
                    operand: 1,
                    qualifier: field,
                },
                Projection::Expression(0),
            ]
        );
        assert_eq!(
            stages[2].inputs,
            [Projection::TargetMember {
                operand: 1,
                qualifier: field,
            }]
        );
        for source in [
            "member_shape.fieldWidth",
            "member_shape1.field",
            "member_shape256.fieldWidth",
            "member_shape1.Width",
            "target:member_shape1.fieldWidth",
        ] {
            assert_eq!(
                super::parse_projection(source, &mut names),
                None,
                "{source}"
            );
        }
        for plan in [
            "semv.sequence.v1:encode:word@target:member1.fieldWidth",
            "semv.sequence.v1:encode:word@expr0;fixup:fix.abs32@member_shape1.fieldWidth",
        ] {
            assert!(matches!(
                super::parse_recipe(plan, &mut names),
                CandidateRecipe::Unsupported { .. }
            ));
        }
    }

    #[test]
    fn member_shape_ordering_is_stable_and_confined_to_match_stages() {
        let mut names = NameTable {
            names: Vec::new(),
            ids: BTreeMap::new(),
            reverse: BTreeMap::new(),
            overflow: false,
            frozen: false,
        };
        let plan = "semv.sequence.v1:match:_@expr2,member_shape1.fieldWidth,target:expr0,member_shape2.fieldHeight,expr1;match:_@expr0,reg1.class0,expr2;encode:word@expr2,member_shape1.fieldWidth,expr1;fixup:fix.abs32@expr2,target:member1.fieldWidth,expr0";
        let CandidateRecipe::SemanticSequence { stages } = super::parse_recipe(plan, &mut names)
        else {
            panic!("bounded structural matches and positional programs must lower");
        };
        let width = names.id("Width");
        let height = names.id("Height");
        assert_eq!(
            stages[0].inputs,
            [
                Projection::MemberShape {
                    operand: 1,
                    qualifier: width,
                },
                Projection::MemberShape {
                    operand: 2,
                    qualifier: height,
                },
                Projection::Expression(2),
                Projection::TargetExpression(0),
                Projection::Expression(1),
            ]
        );
        assert_eq!(
            stages[1].inputs,
            [
                Projection::Expression(0),
                Projection::Register {
                    operand: 1,
                    class: 0,
                },
                Projection::Expression(2),
            ]
        );
        assert_eq!(
            stages[2].inputs,
            [
                Projection::Expression(2),
                Projection::MemberShape {
                    operand: 1,
                    qualifier: width,
                },
                Projection::Expression(1),
            ]
        );
        assert_eq!(
            stages[3].inputs,
            [
                Projection::Expression(2),
                Projection::TargetMember {
                    operand: 1,
                    qualifier: width,
                },
                Projection::Expression(0),
            ]
        );
    }

    #[test]
    fn member_binding_metadata_survives_unsupported_sequence_steps() {
        let plan = "semv.sequence.v1:match:_@member_shape1.fieldWidth;encode:future@unknown;fixup:fix@target:member1.fieldWidth,member0.fieldAddress|diagnostic";
        assert_eq!(
            super::member_binding_fields(plan),
            BTreeSet::from([(0, "Address"), (1, "Width")])
        );
        let mut names = NameTable {
            names: Vec::new(),
            ids: BTreeMap::new(),
            reverse: BTreeMap::new(),
            overflow: false,
            frozen: false,
        };
        assert!(matches!(
            super::parse_recipe(plan, &mut names),
            CandidateRecipe::Unsupported { .. }
        ));
        assert_eq!(
            super::member_binding_fields(
                "semv.inputs.v1:encode@value_program:check:member1.fieldWidth,required_value_program:check:member0.fieldAddress"
            ),
            BTreeSet::from([(0, "Address"), (1, "Width")])
        );
        for plan in [
            "semv.inputs.v2:encode@member1.fieldWidth",
            "semv.sequence.v1:future:encode@member1.fieldWidth",
            "semv.inputs.v1:encode@member1.Width,target:member_shape1.fieldWidth,value_program::member0.fieldAddress",
        ] {
            assert!(super::member_binding_fields(plan).is_empty(), "{plan}");
        }
    }

    #[test]
    fn member_exclusions_follow_only_canonical_match_inputs() {
        assert_eq!(
            member_excluded("semv.inputs.v1:enc@indirect_reg1.class1,reg0.class0"),
            0b11
        );
        assert_eq!(
            member_excluded("semv.branch.v1:branch@96,expr0,unary_plus_indirect_reg1.class1,1"),
            0b10
        );
        assert_eq!(
            member_excluded(
                "semv.sequence.v1:match:_@reg0.class0,indirect_tuple_reg1.item1.class1;encode:x@reg1.class0"
            ),
            0b11
        );
        assert_eq!(
            member_excluded("semv.reject.v1:diagnostic@required_value_program:check:reg1.class0"),
            0b10
        );
        assert_eq!(
            member_excluded("semv.inputs.v1:enc@value_program:check:reg0.class0"),
            0b01
        );
        assert_eq!(
            member_excluded(
                "semv.sequence.v1:match:_@indirect_tuple_identity_scale1.item1;encode:x@literal:0"
            ),
            0b10
        );
    }

    #[test]
    fn member_exclusions_stay_conservative_for_unknown_or_later_steps() {
        assert_eq!(member_excluded("semv.inputs.v1:enc@member1.W,expr0"), 0);
        assert_eq!(member_excluded("semv.inputs.v2:enc@reg1.class0"), 0);
        assert_eq!(member_excluded("semv.inputs.v1:enc@unknown_reg1.class0"), 0);
        assert_eq!(
            member_excluded("semv.inputs.v1:enc@indirect_tuple_unknown1.item0"),
            0
        );
        assert_eq!(
            member_excluded("semv.inputs.v1:enc@indirect_tuple_arity1.valueX"),
            0
        );
        assert_eq!(
            member_excluded("semv.inputs.v1:enc@value_program::reg1.class0"),
            0
        );
        assert_eq!(
            member_excluded("semv.sequence.v1:encode:x@reg1.class0;fixup:y@reg0.class0"),
            0
        );
        assert_eq!(
            member_excluded("semv.sequence.v1:match:_@expr0;encode:x@reg1.class0"),
            0
        );
    }
    #[test]
    fn tuple_projections_preserve_bounded_item_indices() {
        let mut names = NameTable {
            names: Vec::new(),
            ids: BTreeMap::new(),
            reverse: BTreeMap::new(),
            overflow: false,
            frozen: false,
        };
        assert_eq!(
            parse_projection("indirect_tuple_reg0.item0.class1", &mut names),
            Some(Projection::TupleRegister {
                operand: 0,
                item: 0,
                class: 1
            })
        );
        assert!(matches!(
            parse_projection(
                "indirect_tuple_qualified_reg0.item1.qualifierw.class0",
                &mut names
            ),
            Some(Projection::TupleQualifiedRegister {
                operand: 0,
                item: 1,
                class: 0,
                ..
            })
        ));
        for source in [
            "indirect_tuple_reg0.item3.class1",
            "indirect_tuple_reg0.item-1.class1",
            "indirect_tuple_value0.item255",
            "indirect_tuple_qualified_reg0.item3.qualifierw.class0",
        ] {
            assert_eq!(parse_projection(source, &mut names), None, "{source}");
        }
    }

    #[test]
    fn indexed_sequence_keeps_match_and_encoder_inputs_separate() {
        let mut names = NameTable {
            names: Vec::new(),
            ids: BTreeMap::new(),
            reverse: BTreeMap::new(),
            overflow: false,
            frozen: false,
        };
        let plan = "semv.sequence.v1:match:_@indirect_tuple_reg0.item1.class1,indirect_tuple_qualified_reg0.item2.qualifierw.class0,indirect_tuple_value0.item0,indirect_tuple_arity0.value3;encode:fields@literal:48,indirect_tuple_reg0.item1.class1;encode:index@indirect_tuple_qualified_reg0.item2.qualifierw.class0,literal:0,literal:0,indirect_tuple_value0.item0";
        let super::CandidateRecipe::SemanticSequence { stages } =
            super::parse_recipe(plan, &mut names)
        else {
            panic!("indexed sequence must lower");
        };
        assert_eq!(stages.len(), 3);
        assert_eq!(stages[0].program, None);
        assert_eq!(stages[0].inputs.len(), 4);
        assert_eq!(stages[1].inputs.len(), 2);
        assert_eq!(stages[2].inputs.len(), 4);
        assert!(stages[1].program.is_some());
        assert!(matches!(
            stages[0].inputs[1],
            Projection::TupleQualifiedRegister {
                operand: 0,
                class: 0,
                ..
            }
        ));
        assert_eq!(
            stages[0].inputs[3],
            Projection::TupleArityThree { operand: 0 }
        );
    }

    #[test]
    fn identity_scale_projection_preserves_item_and_match_predicate() {
        let mut names = NameTable {
            names: Vec::new(),
            ids: BTreeMap::new(),
            reverse: BTreeMap::new(),
            overflow: false,
            frozen: false,
        };
        for item in 0..=2 {
            assert_eq!(
                parse_projection(
                    &format!("indirect_tuple_identity_scale1.item{item}"),
                    &mut names
                ),
                Some(Projection::TupleIdentityScale { operand: 1, item })
            );
        }
        let plan = "semv.sequence.v1:match:_@indirect_tuple_reg0.item0.class1,indirect_tuple_qualified_reg0.item1.qualifierW.class0,indirect_tuple_identity_scale0.item1,indirect_tuple_arity0.value2;encode:fields@literal:48,indirect_tuple_reg0.item0.class1;encode:index@indirect_tuple_qualified_reg0.item1.qualifierW.class0,literal:0,literal:0,literal:0";
        let super::CandidateRecipe::SemanticSequence { stages } =
            super::parse_recipe(plan, &mut names)
        else {
            panic!("canonical identity-scale sequence must lower");
        };
        assert_eq!(
            stages[0].inputs[2],
            Projection::TupleIdentityScale {
                operand: 0,
                item: 1
            }
        );
        assert_eq!(stages[0].inputs[3], Projection::TupleArity { operand: 0 });
        assert_eq!(stages[0].program, None);
        assert!(stages[1..].iter().all(|stage| stage
            .inputs
            .iter()
            .all(|input| { !matches!(input, Projection::TupleIdentityScale { .. }) })));
        for source in [
            "indirect_tuple_identity_scale0.item3",
            "indirect_tuple_identity_scale0.item-1",
            "indirect_tuple_identity_scale0.itemany",
            "indirect_tuple_identity_scale0.item1.left",
            "indirect_tuple_nonidentity_scale0.item1",
        ] {
            assert_eq!(parse_projection(source, &mut names), None, "{source}");
            assert!(
                matches!(
                    super::parse_recipe(
                        &format!("semv.sequence.v1:match:_@{source};encode:x@literal:0"),
                        &mut names
                    ),
                    super::CandidateRecipe::Unsupported { .. }
                ),
                "{source}"
            );
        }
    }

    #[test]
    fn ternary_tuple_fixup_requires_a_proven_scalar_first_item() {
        let mut names = super::NameTable {
            names: Vec::new(),
            ids: BTreeMap::new(),
            reverse: BTreeMap::new(),
            overflow: false,
            frozen: false,
        };
        let plan = "semv.sequence.v1:match:_@indirect_tuple_reg0.item1.class8,indirect_tuple_arity0.value3;encode:x@literal:0;fixup:y@indirect_tuple_value0.item0";
        let super::CandidateRecipe::SemanticSequence { stages } =
            super::parse_recipe(plan, &mut names)
        else {
            panic!("bounded ternary tuple fixup should be executable");
        };
        assert!(stages[2].fixup);
        assert_eq!(
            stages[2].inputs,
            [super::Projection::TupleValue {
                operand: 0,
                item: 0
            }]
        );
    }

    #[test]
    fn tuple_member_fixup_requires_matching_qualified_shape_and_arity() {
        let mut names = NameTable::default();
        for (shape, fixup, valid) in [
            (
                "indirect_tuple_member0.item0.fieldW,indirect_tuple_arity0.value3",
                "indirect_tuple_member0.item0.fieldW",
                true,
            ),
            (
                "indirect_tuple_member0.item0.fieldL,indirect_tuple_arity0.value3",
                "indirect_tuple_member0.item0.fieldW",
                false,
            ),
            (
                "indirect_tuple_member0.item0.fieldW,indirect_tuple_arity0.value2",
                "indirect_tuple_member0.item0.fieldW",
                false,
            ),
            (
                "indirect_tuple_member0.item1.fieldW,indirect_tuple_arity0.value3",
                "indirect_tuple_member0.item1.fieldW",
                false,
            ),
        ] {
            let plan =
                format!("semv.sequence.v1:match:_@{shape};encode:x@literal:0;fixup:y@{fixup}");
            assert_eq!(
                matches!(
                    super::parse_recipe(&plan, &mut names),
                    CandidateRecipe::SemanticSequence { .. }
                ),
                valid,
                "{plan}"
            );
        }
    }

    #[test]
    fn register_class_choice_preserves_one_alternative_role() {
        let mut names = NameTable::default();
        let projection = Projection::RegisterClassChoice {
            operand: 1,
            first: 0,
            second: 4,
            shift: 3,
            mask: 7,
        };
        assert_eq!(
            super::parse_projection("reg1.classes0+4.shr3.and7", &mut names),
            Some(projection)
        );
        let plan = "semv.inputs.v1:encode@reg1.classes0+4.shr3.and7,reg1.classes0+4.and7";
        assert_eq!(
            super::role_projections(plan, &mut names),
            [Projection::RegisterClassChoice {
                operand: 1,
                first: 0,
                second: 4,
                shift: 0,
                mask: u16::MAX
            }]
        );
        assert_eq!(super::member_excluded(plan), 0b10);
        for invalid in [
            "reg1.classes0+0",
            "reg1.classes65535+4",
            "reg1.classes0+65535",
            "reg1.classes0+4.shr16",
            "reg4.classes0+4",
        ] {
            assert_eq!(
                super::parse_projection(invalid, &mut names),
                None,
                "{invalid}"
            );
        }
    }

    #[test]
    fn register_index_plans_lower_execution_and_plain_register_roles() {
        let mut names = NameTable::default();
        assert_eq!(
            super::parse_projection("reg1.class4.shr4.and15", &mut names),
            Some(Projection::RegisterIndex {
                operand: 1,
                class: 4,
                other: None,
                shift: 4,
                mask: 15,
            })
        );
        assert_eq!(
            super::parse_projection("reg1.class4.shr0", &mut names),
            Some(Projection::Register {
                operand: 1,
                class: 4
            })
        );
        let source = "register_index_xor1.class2.with2.class4.shr3.and7";
        assert_eq!(
            super::parse_projection(source, &mut names),
            Some(Projection::RegisterIndex {
                operand: 1,
                class: 2,
                other: Some((2, 4)),
                shift: 3,
                mask: 7,
            })
        );
        let plan = format!("semv.inputs.v1:encode@reg1.class2,{source}");
        assert_eq!(
            super::role_projections(&plan, &mut names),
            [
                Projection::Register {
                    operand: 1,
                    class: 2
                },
                Projection::Register {
                    operand: 2,
                    class: 4
                },
            ]
        );
        assert_eq!(super::member_excluded(&plan), 0b110);
        assert!(matches!(
            super::parse_projection("reg3.class4.shr4", &mut names),
            Some(Projection::RegisterIndex { operand: 3, .. })
        ));
        assert!(matches!(
            super::parse_projection("register_index_xor1.class2.with3.class4.and7", &mut names),
            Some(Projection::RegisterIndex {
                other: Some((3, 4)),
                ..
            })
        ));
        for source in [
            "reg0.class4.shr16",
            "reg0.class4.and65536",
            "reg4.class4.shr4",
            "register_index_xor1.class2.with4.class4.and7",
            "register_index_xor1.class2.with2.class4.shr16",
        ] {
            assert_eq!(
                super::parse_projection(source, &mut names),
                None,
                "{source}"
            );
        }
    }

    #[test]
    fn m68080_current_transfer_and_fmul_export_bounded_register_index_inputs() {
        let mut registry = registry::ModuleRegistry::new();
        families::register_motorola68000_family_stack(&mut registry);
        let core = super::RuntimeModelCore::from_registry(&registry).unwrap();
        let resolved = core.resolve_pipeline("m68080", None).unwrap();
        let package = super::BinarySourcePackage::prepare(&core, &resolved).unwrap();
        for (mnemonic, projection) in [
            (
                "dataldm",
                Projection::RegisterClassChoice {
                    operand: 1,
                    first: 0,
                    second: 12,
                    shift: 4,
                    mask: u16::MAX,
                },
            ),
            (
                "fmul",
                Projection::RegisterIndex {
                    operand: 1,
                    class: 2,
                    other: None,
                    shift: 4,
                    mask: u16::MAX,
                },
            ),
        ] {
            assert!(
                package.candidates.iter().any(|candidate| {
                    package.names[usize::from(candidate.mnemonic)] == mnemonic
                        && matches!(&candidate.recipe, CandidateRecipe::SemanticSequence { stages }
                        if stages.iter().any(|stage| stage.inputs.contains(&projection)))
                }),
                "{mnemonic}"
            );
        }
    }

    #[test]
    fn bounded_sequences_reject_unimplemented_or_unsafe_stages() {
        let over_stages = format!("semv.sequence.v1:{}", ["encode:x@expr0"; 9].join(";"));
        let over_inputs = format!("semv.sequence.v1:encode:x@{}", ["expr0"; 17].join(","));
        for plan in [
            "semv.sequence.v1:match:named@expr0;encode:x@expr0",
            "semv.sequence.v1:encode:x@expr0;match:_@expr0",
            "semv.sequence.v1:match:_@expr0",
            "semv.sequence.v1:encode:x@expr0;fixup:y@value_program:check:literal:0",
            "semv.sequence.v1:encode:x@literal:0;fixup:y@indirect_tuple_value0.item0",
            "semv.sequence.v1:match:_@indirect_tuple_reg0.item0.class1,indirect_tuple_arity0.value3;encode:x@literal:0;fixup:y@indirect_tuple_value0.item0",
            "semv.sequence.v1:match:_@indirect_tuple_reg0.item1.class1,indirect_tuple_arity0.value3;encode:x@literal:0;fixup:y@indirect_tuple_value0.item1",
            "semv.sequence.v1:match:_@indirect_tuple_reg1.item1.class1,indirect_tuple_arity0.value2;encode:x@literal:0;fixup:y@indirect_tuple_value0.item0",
            "semv.sequence.v1:fixup:y@target:expr0",
            "semv.sequence.v1:encode:x@target:expr0;fixup:y@target:expr0",
            "semv.sequence.v1:encode:x@expr0;fixup:y@target:expr2.more",
            "semv.sequence.v1:encode:x@expr0;unknown:y@expr0",
            "semv.sequence.v1:encode:x@",
            &over_stages,
            &over_inputs,
        ] {
            assert!(
                matches!(
                    super::parse_recipe(
                        plan,
                        &mut NameTable {
                            names: Vec::new(),
                            ids: BTreeMap::new(),
                            reverse: BTreeMap::new(),
                            overflow: false,
                    frozen: false,
                        }
                    ),
                    CandidateRecipe::Unsupported { .. }
                ),
                "unexpected lowering: {plan}"
            );
        }
        let within_bounds = format!("semv.sequence.v1:{}", ["encode:x@expr0"; 8].join(";"));
        assert!(matches!(
            super::parse_recipe(
                &within_bounds,
                &mut NameTable {
                    names: Vec::new(),
                    ids: BTreeMap::new(),
                    reverse: BTreeMap::new(),
                    overflow: false,
                    frozen: false,
                }
            ),
            CandidateRecipe::SemanticSequence { .. }
        ));
    }

    #[test]
    fn scalar_expression_fixup_sequence_lowers_both_operands() {
        let mut names = NameTable {
            names: Vec::new(),
            ids: BTreeMap::new(),
            reverse: BTreeMap::new(),
            overflow: false,
            frozen: false,
        };
        let plan = "semv.sequence.v1:match:_@expr0,expr1;encode:word@literal:9212;fixup:fix.abs32@expr0;fixup:fix.abs32@expr1";
        let CandidateRecipe::SemanticSequence { stages } = super::parse_recipe(plan, &mut names)
        else {
            panic!("scalar expression fixup sequence must lower");
        };
        assert_eq!(stages.len(), 4);
        assert_eq!(
            stages[0].inputs,
            [Projection::Expression(0), Projection::Expression(1)]
        );
        assert_eq!(stages[1].inputs, [Projection::Constant(9212)]);
        for (operand, stage) in stages[2..].iter().enumerate() {
            assert!(stage.fixup);
            assert_eq!(stage.inputs, [Projection::Expression(operand as u8)]);
        }
    }

    #[test]
    fn target_fixup_sequence_preserves_stage_and_projection_kinds() {
        let mut names = NameTable {
            names: Vec::new(),
            ids: BTreeMap::new(),
            reverse: BTreeMap::new(),
            overflow: false,
            frozen: false,
        };
        let plan = "semv.sequence.v1:match:_@target:expr0;encode:word@literal:20081;fixup:fix.abs32@target:expr0";
        let CandidateRecipe::SemanticSequence { stages } = super::parse_recipe(plan, &mut names)
        else {
            panic!("target fixup sequence must lower");
        };
        assert_eq!(stages.len(), 3);
        assert!(!stages[0].fixup);
        assert!(!stages[1].fixup);
        assert!(stages[2].fixup);
        assert_eq!(stages[0].inputs, vec![Projection::TargetExpression(0)]);
        assert_eq!(stages[2].inputs, vec![Projection::TargetExpression(0)]);
        assert!(matches!(
            super::parse_projection("target:member1.fieldL", &mut names),
            Some(Projection::TargetMember { operand: 1, .. })
        ));
    }

    #[test]
    fn constant_fixup_sequence_preserves_signed_literals_and_input_order() {
        for value in [i32::MIN, -1, 0, i32::MAX] {
            for constant_first in [false, true] {
                let mut names = NameTable {
                    names: Vec::new(),
                    ids: BTreeMap::new(),
                    reverse: BTreeMap::new(),
                    overflow: false,
                    frozen: false,
                };
                let inputs = if constant_first {
                    format!("literal:{value},target:expr0")
                } else {
                    format!("target:expr0,literal:{value}")
                };
                let plan = format!(
                    "semv.sequence.v1:match:_@target:expr0;encode:word@literal:20081;fixup:fix.pc16@{inputs}"
                );
                let CandidateRecipe::SemanticSequence { stages } =
                    super::parse_recipe(&plan, &mut names)
                else {
                    panic!("constant fixup sequence must lower: {plan}");
                };
                assert_eq!(stages.len(), 3);
                assert!(!stages[0].fixup);
                assert!(!stages[1].fixup);
                assert!(stages[2].fixup);
                assert_eq!(stages[0].inputs, [Projection::TargetExpression(0)]);
                let constant = Projection::Constant(i64::from(value));
                let target = Projection::TargetExpression(0);
                let expected = if constant_first {
                    [constant, target]
                } else {
                    [target, constant]
                };
                assert_eq!(stages[2].inputs, expected);
                assert!(stages[2].program.is_some());
            }
        }
    }

    #[test]
    fn target_fixup_sequence_ignores_diagnostic_suffix() {
        let mut names = NameTable {
            names: Vec::new(),
            ids: BTreeMap::new(),
            reverse: BTreeMap::new(),
            overflow: false,
            frozen: false,
        };
        let plan = "semv.sequence.v1:match:_@expr0,target:expr1;encode:enc.template.field-9@literal:20665,required_value_program:scalar.packed-three-bit-count:expr0;fixup:fix.abs32@target:expr1|encoding.count.range";
        let CandidateRecipe::SemanticSequence { stages } = super::parse_recipe(plan, &mut names)
        else {
            panic!("diagnostic suffix must not obscure an executable fixup sequence");
        };
        assert_eq!(stages.len(), 3);
        assert_eq!(stages[2].inputs, [Projection::TargetExpression(1)]);
    }

    #[test]
    fn atomic_target_match_keeps_its_distinct_projection() {
        let mut names = NameTable {
            names: Vec::new(),
            ids: BTreeMap::new(),
            reverse: BTreeMap::new(),
            overflow: false,
            frozen: false,
        };
        let plan = "semv.sequence.v1:match:_@target_atom:expr0,reg1.class0;encode:enc.template.field-9@literal:8252,reg1.class0;fixup:fix.abs32@target:expr0";
        let CandidateRecipe::SemanticSequence { stages } = super::parse_recipe(plan, &mut names)
        else {
            panic!("atomic symbolic target must lower as a bounded sequence");
        };
        assert_eq!(stages[0].inputs[0], Projection::AtomicTargetExpression(0));
        assert_eq!(stages[2].inputs, [Projection::TargetExpression(0)]);
    }

    #[test]
    fn m68020_branch_candidates_preserve_auto_and_explicit_requests() {
        let mut registry = registry::ModuleRegistry::new();
        families::register_motorola68000_family_stack(&mut registry);
        let core = super::RuntimeModelCore::from_registry(&registry).unwrap();
        let resolved = core.resolve_pipeline("m68020", None).unwrap();
        let package = super::BinarySourcePackage::prepare(&core, &resolved).unwrap();
        let branch = |qualifier: Option<&str>| {
            package
                .candidates
                .iter()
                .find(|candidate| {
                    package.names[usize::from(candidate.mnemonic)] == "beq"
                        && candidate
                            .qualifier
                            .map(|index| &package.qualifiers[usize::from(index)][..])
                            == qualifier
                        && matches!(candidate.recipe, CandidateRecipe::SemanticBranch { .. })
                })
                .expect("BEQ candidate")
        };
        assert!(branch(None).unstable_widen);
        assert!(
            matches!(&branch(None).recipe, CandidateRecipe::SemanticBranch { inputs, .. }
            if inputs == &[Projection::Constant(103), Projection::Expression(0),
                Projection::Constant(-1), Projection::Constant(1)])
        );
        assert!(
            matches!(&branch(Some("w")).recipe, CandidateRecipe::SemanticBranch { inputs, .. }
            if inputs == &[Projection::Constant(103), Projection::Expression(0),
                Projection::Constant(1), Projection::Constant(0)])
        );
        assert!(
            matches!(&branch(Some("s")).recipe, CandidateRecipe::SemanticBranch { inputs, .. }
            if inputs == &[Projection::Constant(103), Projection::Expression(0),
                Projection::Constant(0), Projection::Constant(0)])
        );
    }

    #[test]
    fn auto_request_is_only_valid_in_the_branch_candidate_field() {
        let mut names = NameTable {
            names: Vec::new(),
            ids: BTreeMap::new(),
            reverse: BTreeMap::new(),
            overflow: false,
            frozen: false,
        };
        for plan in [
            "semv.branch.v1:branch.sized@auto,expr0,1,0",
            "semv.branch.v1:branch.sized@103,auto,1,0",
            "semv.branch.v1:branch.sized@103,expr0,1,auto",
            "semv.branch.v1:branch.sized@103,expr0,auto",
            "semv.inputs.v1:other@auto",
        ] {
            assert!(
                matches!(
                    super::parse_recipe(plan, &mut names),
                    CandidateRecipe::Unsupported { .. }
                ),
                "{plan}"
            );
        }
    }

    #[test]
    fn register_triple_cas_candidates_preserve_encoding_and_rejection() {
        let mut registry = registry::ModuleRegistry::new();
        families::register_motorola68000_family_stack(&mut registry);
        let core = super::RuntimeModelCore::from_registry(&registry).unwrap();
        let resolved = core.resolve_pipeline("m68020", None).unwrap();
        let package = super::BinarySourcePackage::prepare(&core, &resolved).unwrap();
        for qualifier in ["b", "w", "l"] {
            let candidates = package
                .candidates
                .iter()
                .filter(|candidate| {
                    package.names[usize::from(candidate.mnemonic)] == "cas"
                        && candidate
                            .qualifier
                            .map(|index| package.qualifiers[usize::from(index)].as_str())
                            == Some(qualifier)
                })
                .collect::<Vec<_>>();
            assert!(candidates.iter().any(|candidate| {
                package.names[usize::from(candidate.shape)] == "register_register_direct"
                    && matches!(&candidate.recipe, CandidateRecipe::SemanticSequence { stages }
                        if stages.iter().any(|stage| stage.inputs.contains(&Projection::IndirectRegister { operand: 2, class: 1 })))
            }), "{qualifier}");
            assert!(
                candidates.iter().any(|candidate| {
                    package.names[usize::from(candidate.shape)] == "register_register_register"
                        && matches!(candidate.recipe, CandidateRecipe::Unsupported { .. })
                }),
                "{qualifier}"
            );
        }
    }

    #[test]
    fn register_immediate_link_candidates_preserve_package_programs() {
        let mut registry = registry::ModuleRegistry::new();
        families::register_motorola68000_family_stack(&mut registry);
        let core = super::RuntimeModelCore::from_registry(&registry).unwrap();
        let resolved = core.resolve_pipeline("m68020", None).unwrap();
        let package = super::BinarySourcePackage::prepare(&core, &resolved).unwrap();
        for qualifier in [None, Some("w"), Some("l")] {
            assert!(package.candidates.iter().any(|candidate| {
                package.names[usize::from(candidate.mnemonic)] == "link"
                    && candidate.qualifier.map(|index| package.qualifiers[usize::from(index)].as_str()) == qualifier
                    && package.names[usize::from(candidate.shape)] == "register_immediate"
                    && matches!(&candidate.recipe, CandidateRecipe::SemanticSequence { stages }
                        if stages.len() == 2
                        && stages[0].program.is_none() && !stages[0].fixup
                        && stages[0].inputs == [Projection::Register { operand: 0, class: 1 }]
                        && !stages[1].fixup
                        && stages[1].inputs == [Projection::Expression(1), Projection::Register { operand: 0, class: 1 }]
                        && stages[1].program.map(|id| package.names[usize::from(id)].as_str())
                            == Some(if qualifier == Some("l") { "enc.link.long" } else { "enc.link.word" }))
            }), "{qualifier:?}");
        }
    }

    #[test]
    fn pack_register_immediate_candidate_remains_executable() {
        let mut registry = registry::ModuleRegistry::new();
        families::register_motorola68000_family_stack(&mut registry);
        let core = super::RuntimeModelCore::from_registry(&registry).unwrap();
        let resolved = core.resolve_pipeline("m68020", None).unwrap();
        let package = super::BinarySourcePackage::prepare(&core, &resolved).unwrap();
        assert!(package.candidates.iter().any(|candidate| {
            package.names[usize::from(candidate.mnemonic)] == "pack"
                && package.names[usize::from(candidate.shape)] == "register_register_immediate"
                && matches!(&candidate.recipe, CandidateRecipe::SemanticSequence { stages }
                    if stages.iter().any(|stage| stage.program.is_some()
                        && stage.inputs == [Projection::Expression(2)]))
        }));
    }

    #[test]
    fn bare_lea_symbol_candidate_is_an_executable_sequence() {
        let mut registry = registry::ModuleRegistry::new();
        families::register_motorola68000_family_stack(&mut registry);
        let core = super::RuntimeModelCore::from_registry(&registry).unwrap();
        let resolved = core.resolve_pipeline("m68020", None).unwrap();
        let package = super::BinarySourcePackage::prepare(&core, &resolved).unwrap();
        assert!(package.candidates.iter().any(|candidate| {
            candidate.priority == 78
                && package.names[usize::from(candidate.mnemonic)] == "lea"
                && matches!(&candidate.recipe, CandidateRecipe::SemanticSequence { stages }
                    if stages.iter().any(|stage| stage.fixup
                        && stage.inputs == [Projection::TargetExpression(0)]))
        }));
    }

    #[test]
    fn qualified_immediate_symbol_candidate_is_an_executable_sequence() {
        let mut registry = registry::ModuleRegistry::new();
        families::register_motorola68000_family_stack(&mut registry);
        let core = super::RuntimeModelCore::from_registry(&registry).unwrap();
        let resolved = core.resolve_pipeline("m68020", None).unwrap();
        let package = super::BinarySourcePackage::prepare(&core, &resolved).unwrap();
        let field = package.names.iter().position(|name| name == "l").unwrap() as u16;
        let mnemonic = package
            .names
            .iter()
            .position(|name| name == "cmpi")
            .unwrap() as u16;
        let qualifier = package
            .qualifiers
            .iter()
            .position(|name| name == "w")
            .unwrap() as u8;
        assert!(package
            .member_bindings
            .contains(&super::NumericMemberBinding {
                mnemonic,
                qualifier: Some(qualifier),
                operand: 1,
                field,
            }));
        assert!(package
            .member_bindings
            .windows(2)
            .all(|pair| pair[0] < pair[1]));
        assert!(package.candidates.iter().any(|candidate| {
            candidate.priority == 325
                && package.names[usize::from(candidate.mnemonic)] == "cmpi"
                && candidate
                    .qualifier
                    .is_some_and(|qualifier| package.qualifiers[usize::from(qualifier)] == "w")
                && matches!(&candidate.recipe, CandidateRecipe::SemanticSequence { stages }
                if stages.len() == 3 && stages[0].inputs.contains(&Projection::MemberShape {
                    operand: 1, qualifier: field,
                }) && stages[2].fixup
                    && stages[2].inputs == [Projection::TargetMember {
                        operand: 1, qualifier: field,
                    }])
        }));
    }
}

#[cfg(test)]
mod operand_source_tests {
    #[test]
    fn operand_source_metadata_lowering_preserves_seeded_numeric_domain() {
        let mut registry = registry::ModuleRegistry::new();
        families::register_motorola68000_family_stack(&mut registry);
        let core = super::RuntimeModelCore::from_registry(&registry).unwrap();
        let resolved = core.resolve_pipeline("m68020", None).unwrap();
        let package = super::BinarySourcePackage::prepare(&core, &resolved).unwrap();
        let seeded =
            super::BinarySourcePackage::prepare_with_name_seed(&core, &resolved, &package.names)
                .unwrap();
        assert_eq!(package.operand_source_plan, seeded.operand_source_plan);
        let chunks = crate::builder::build_hierarchy_chunks_from_registry(&registry).unwrap();
        let wire = package::encode_hierarchy_chunks_from_chunks(&chunks).unwrap();
        let decoded = package::decode_hierarchy_chunks(&wire).unwrap();
        assert_eq!(decoded.operand_source_forms, chunks.operand_source_forms);
        let roundtrip_core = super::RuntimeModelCore::from_chunks(decoded).unwrap();
        let roundtrip = super::BinarySourcePackage::prepare(&roundtrip_core, &resolved).unwrap();
        assert_eq!(package.operand_source_plan, roundtrip.operand_source_plan);
        let mut remapped_seed = super::NameTable::from_core(&core).unwrap().names;
        let prefix_len = remapped_seed.len();
        remapped_seed.push("operand_surface_seed_padding".into());
        remapped_seed.extend(package.names[prefix_len..].iter().rev().cloned());
        let remapped =
            super::BinarySourcePackage::prepare_with_name_seed(&core, &resolved, &remapped_seed)
                .unwrap();
        let semantic_rows = |p: &super::BinarySourcePackage| {
            let mut rows = types::operand_surface::validate_plan(
                &p.operand_source_plan,
                p.names.len(),
                p.qualifiers.len(),
            )
            .unwrap()
            .into_iter()
            .map(|r| {
                (
                    p.names[r.mnemonic as usize].clone(),
                    r.qualifier,
                    r.operand,
                    p.names[r.callee as usize].clone(),
                    r.separator,
                    r.flags,
                )
            })
            .collect::<Vec<_>>();
            rows.sort();
            rows
        };
        assert_eq!(semantic_rows(&package), semantic_rows(&remapped));

        let rows = types::operand_surface::validate_plan(
            &package.operand_source_plan,
            package.names.len(),
            package.qualifiers.len(),
        )
        .unwrap();
        assert_eq!(rows.len(), 7);
        for row in rows {
            assert_eq!(package.names[row.callee as usize], "pair");
            assert_eq!(row.flags, 3);
            assert_eq!(row.qualifier, 0);
        }
    }
}
