//! Resolved package state: profile names and state keys never enter the wire.
use super::NameTable;
use crate::runtime_model_core::RuntimeModelCore;
use types::hierarchy::ResolvedHierarchy;

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct NumericStatePlan {
    pub defaults: Vec<u32>,
    pub actions: Vec<NumericStateAction>,
    pub directives: Vec<NumericStateDirective>,
    pub guards: Vec<NumericStateGuard>,
    keys: Vec<String>,
}
impl NumericStatePlan {
    pub fn key_index(&self, key: &str) -> Option<u16> {
        self.keys
            .iter()
            .position(|candidate| candidate == key)
            .and_then(|index| u16::try_from(index).ok())
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NumericStateAction {
    pub head: u16,
    pub opcode: u8,
    pub length: u8,
    pub offset: u8,
    pub mask: u8,
    pub key: u16,
    pub value: u32,
    pub require: Option<(u8, u32)>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NumericStateDirective {
    pub head: u16,
    pub shape: package::StateDirectiveShape,
    pub options: Vec<NumericStateOption>,
}
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NumericStateOption {
    pub names: Vec<u16>,
    pub scalar_atoms: bool,
    pub rules: Vec<NumericStateRule>,
}
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NumericStateRule {
    pub names: Vec<u16>,
    pub allowed: bool,
    pub scalar: Option<(u32, u32)>,
    pub require: Option<(u8, u32)>,
    pub writes: Vec<(u8, package::StateWriteValue)>,
}
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NumericStateGuard {
    pub clauses: Vec<NumericStateClause>,
}
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NumericStateClause {
    /// True preserves a package diagnostic mismatch; false permits the next candidate.
    pub reject: bool,
    pub key: u16,
    pub values: Vec<u32>,
}

pub(super) fn prepare(
    core: &RuntimeModelCore,
    resolved: &ResolvedHierarchy,
    names: &mut NameTable,
) -> Result<NumericStatePlan, String> {
    for (tag, owner) in core.scoped_owner_lookup_order(resolved) {
        let Some(owner) = owner else { continue };
        let mut found = core
            .state_programs
            .iter()
            .filter_map(|(&(t, o, _), p)| ((t, o) == (tag, owner)).then_some(p));
        let Some(program) = found.next() else {
            continue;
        };
        if found.next().is_some() {
            return Err("binary-source state program owner is ambiguous".into());
        }
        return lower(program, &resolved.cpu_id, names);
    }
    Ok(NumericStatePlan::default())
}

fn lower(
    program: &package::DecodedStateProgram,
    profile: &str,
    names: &mut NameTable,
) -> Result<NumericStatePlan, String> {
    let profile = program
        .profiles
        .iter()
        .position(|p| p.eq_ignore_ascii_case(profile))
        .ok_or("binary-source state profile unknown")?;
    if program.keys.len() > 255 {
        return Err("binary-source state keys exceed 255".into());
    }
    let mut plan = NumericStatePlan::default();
    for key in &program.keys {
        plan.keys.push(key.id.clone());
        plan.defaults.push(
            key.overrides
                .iter()
                .find_map(|(p, v)| (usize::from(*p) == profile).then_some(*v))
                .unwrap_or(key.default),
        );
    }
    let mut lower_names = |spellings: &[String]| -> Result<Vec<u16>, String> {
        spellings
            .iter()
            .map(|spelling| {
                if spelling.is_empty()
                    || !spelling
                        .bytes()
                        .all(|byte| byte.is_ascii_alphanumeric() || byte == b'_')
                {
                    return Err("binary-source state spelling unsupported".into());
                }
                Ok(names.id(spelling))
            })
            .collect()
    };
    for directive in &program.directives {
        let head = lower_names(std::slice::from_ref(&directive.id))?[0];
        let mut options = Vec::with_capacity(directive.options.len());
        for option in &directive.options {
            let mut rules = Vec::with_capacity(option.rules.len());
            for rule in &option.rules {
                rules.push(NumericStateRule {
                    names: lower_names(&rule.names)?,
                    allowed: rule
                        .profile_mask
                        .get(profile / 8)
                        .is_some_and(|byte| byte & (1 << (profile % 8)) != 0),
                    scalar: rule.scalar,
                    require: rule.require,
                    writes: rule.writes.clone(),
                });
            }
            options.push(NumericStateOption {
                names: lower_names(&option.names)?,
                scalar_atoms: option.scalar_atoms,
                rules,
            });
        }
        plan.directives.push(NumericStateDirective {
            head,
            shape: directive.shape,
            options,
        });
    }
    for action in &program.actions {
        if !action
            .head
            .bytes()
            .all(|byte| byte.is_ascii_alphanumeric() || byte == b'_')
        {
            return Err("binary-source state instruction spelling unsupported".into());
        }
        plan.actions.push(NumericStateAction {
            head: names.id(&action.head),
            opcode: action.opcode,
            length: action.length,
            offset: action.offset,
            mask: action.mask,
            key: u16::from(action.key_index),
            value: action.value,
            require: action.require,
        });
    }
    Ok(plan)
}

pub(super) fn unwrap_guard<'a>(
    mut plan: &'a str,
    state: &mut NumericStatePlan,
) -> Result<(u16, &'a str), String> {
    let mut clauses = Vec::new();
    while let Some(body) = plan.strip_prefix(package::MODE_SELECTOR_PLAN_STATE_REQUIRE_PREFIX) {
        let (condition, nested) = body
            .split_once(';')
            .ok_or("binary-source state guard missing nested plan")?;
        if nested.is_empty() {
            return Err("binary-source state guard nested plan empty".into());
        }
        let reject = condition.contains('?');
        let requirement = if let Some((requirement, diagnostic)) = condition.split_once('?') {
            if diagnostic.is_empty() {
                return Err("binary-source state mismatch diagnostic empty".into());
            }
            requirement
        } else {
            condition
        };
        let (key, values) = requirement
            .split_once('=')
            .ok_or("binary-source state guard malformed")?;
        let key = state
            .key_index(key)
            .ok_or("binary-source state guard key unknown")?;
        let values = values
            .split('+')
            .map(|v| {
                v.parse::<u32>()
                    .map_err(|_| "binary-source state guard value invalid".to_string())
            })
            .collect::<Result<Vec<_>, _>>()?;
        clauses.push(NumericStateClause {
            reject,
            key,
            values,
        });
        plan = nested;
    }
    if clauses.is_empty() {
        return Ok((0, plan));
    }
    let guard = NumericStateGuard { clauses };
    let index = if let Some(index) = state.guards.iter().position(|g| g == &guard) {
        index
    } else {
        state.guards.push(guard);
        state.guards.len() - 1
    };
    Ok((
        u16::try_from(index + 1).map_err(|_| "binary-source state guards exhausted")?,
        plan,
    ))
}

#[cfg(test)]
mod tests {
    use super::*;
    use package::{
        compile_state_program, decode_state_program, StateDirectiveRuleSpec, StateDirectiveShape,
        StateDirectiveSpec, StateKeySpec, StateOptionSpec, StateProgramSpec, StateWriteValue,
    };
    fn program() -> package::DecodedStateProgram {
        decode_state_program(
            package::STATE_VM_OPCODE_VERSION_V1,
            &compile_state_program(&StateProgramSpec {
                profiles: (0..6).map(|i| format!("profile{i}")).collect(),
                keys: vec![StateKeySpec {
                    id: "feature".into(),
                    default: 0,
                    overrides: vec![("profile5".into(), 4)],
                }],
                directives: vec![StateDirectiveSpec {
                    id: "feature".into(),
                    shape: StateDirectiveShape::Named,
                    options: vec![StateOptionSpec {
                        names: vec![],
                        scalar_atoms: false,
                        rules: [
                            ("off", 0, (0..6).map(|i| format!("profile{i}")).collect()),
                            ("123", 1, vec!["profile2".into(), "profile3".into()]),
                        ]
                        .into_iter()
                        .map(|(id, value, allowed_profiles)| StateDirectiveRuleSpec {
                            names: vec![id.into()],
                            scalar: None,
                            allowed_profiles,
                            require: None,
                            writes: vec![("feature".into(), StateWriteValue::Constant(value))],
                        })
                        .collect(),
                    }],
                }],
                actions: vec![],
                capabilities: vec![],
            })
            .unwrap(),
        )
        .unwrap()
    }
    #[test]
    fn resolved_state_matches_vm_defaults_and_transitions_for_every_profile() {
        let program = program();
        for profile in &program.profiles {
            let mut names = NameTable {
                names: Vec::new(),
                ids: std::collections::BTreeMap::new(),
                reverse: std::collections::BTreeMap::new(),
                overflow: false,
                frozen: false,
            };
            let plan = lower(&program, profile, &mut names).unwrap();
            let mut reference = crate::state_vm::initial_state(&program, profile).unwrap();
            assert_eq!(plan.defaults, vec![reference["feature"]]);
            for (argument, rule) in program.directives[0].options[0]
                .rules
                .iter()
                .zip(&plan.directives[0].options[0].rules)
            {
                assert_eq!(names.names[usize::from(rule.names[0])], argument.names[0]);
                let result = crate::state_vm::apply_directive(
                    &program,
                    profile,
                    "feature",
                    std::slice::from_ref(&argument.names[0]),
                    &mut reference,
                );
                assert_eq!(result.is_ok(), rule.allowed);
                if rule.allowed {
                    assert_eq!(
                        StateWriteValue::Constant(reference["feature"]),
                        rule.writes[0].1
                    );
                }
            }
        }
    }
    #[test]
    fn package_state_matches_reference_for_all_declared_profiles() {
        let mut registry = registry::ModuleRegistry::new();
        families::register_motorola68000_family_stack(&mut registry);
        let core = RuntimeModelCore::from_registry(&registry).unwrap();
        for program in core.state_programs.values() {
            for profile in &program.profiles {
                let resolved = core.resolve_pipeline(profile, None).unwrap();
                let package = super::super::BinarySourcePackage::prepare(&core, &resolved).unwrap();
                let defaults = crate::state_vm::initial_state(program, profile).unwrap();
                assert_eq!(
                    package.state.defaults,
                    program
                        .keys
                        .iter()
                        .map(|k| defaults[&k.id])
                        .collect::<Vec<_>>()
                );
                for (directive, numeric) in program.directives.iter().zip(&package.state.directives)
                {
                    for (arg, lowered) in directive.options[0]
                        .rules
                        .iter()
                        .zip(&numeric.options[0].rules)
                    {
                        let mut reference = defaults.clone();
                        let outcome = crate::state_vm::apply_directive(
                            program,
                            profile,
                            &directive.id,
                            std::slice::from_ref(&arg.names[0]),
                            &mut reference,
                        );
                        assert_eq!(outcome.is_ok(), lowered.allowed);
                        assert_eq!(package.names[usize::from(lowered.names[0])], arg.names[0]);
                        if lowered.allowed {
                            assert_eq!(
                                StateWriteValue::Constant(
                                    reference[&program.keys[usize::from(lowered.writes[0].0)].id]
                                ),
                                lowered.writes[0].1
                            );
                        }
                    }
                }
                for candidate in &package.candidates {
                    assert!(usize::from(candidate.state_guard) <= package.state.guards.len());
                }
            }
        }
    }

    #[test]
    fn m65816_directive_plan_applies_ordered_transactions_and_preserves_aliases() {
        use crate::state_vm::{
            StateDirectiveInput,
            StateDirectiveValue::{Named, Scalar},
            StateVmError,
        };
        let mut registry = registry::ModuleRegistry::new();
        families::register_mos6502_family_stack(&mut registry);
        let core = RuntimeModelCore::from_registry(&registry).unwrap();
        let resolved = core.resolve_pipeline("65816", None).unwrap();
        let program = core
            .state_programs
            .values()
            .find(|program| program.profiles.contains(&resolved.cpu_id))
            .unwrap();
        let profile = &program.profiles[0];
        let mut state = crate::state_vm::initial_state(program, profile).unwrap();
        for key in ["data_bank_known", "program_bank_known", "direct_page_known"] {
            state.insert(format!("m65816.{key}"), 0);
        }
        let mut apply = |head, inputs: &[StateDirectiveInput<'_>]| {
            crate::state_vm::apply_directive_values(program, profile, head, inputs, &mut state)
        };
        let input = |option, value| StateDirectiveInput {
            option: Some(option),
            value,
        };
        apply("assume", &[input("e", Named("emul"))]).unwrap();
        assert!(matches!(
            apply("assume", &[input("x", Scalar(16)), input("m", Named("WORD")), input("e", Named("yes"))]),
            Err(StateVmError::RequirementFailed { option, .. }) if option == "m"
        ));
        assert!(matches!(
            apply("al", &[]),
            Err(StateVmError::RequirementFailed { .. })
        ));
        apply(
            "assume",
            &[
                input("x", Scalar(16)),
                input("m", Named("WORD")),
                input("DB", Scalar(255)),
                input("PB", Named("auto")),
                input("dp", Scalar(65535)),
                input("e", Named("native")),
            ],
        )
        .unwrap();
        assert_eq!(state["m65816.data_bank_known"], 1);
        assert_eq!(state["m65816.program_bank_known"], 1);
        assert_eq!(state["m65816.direct_page_known"], 1);
        let before_failures = state.clone();
        let mut apply = |head, inputs: &[StateDirectiveInput<'_>]| {
            crate::state_vm::apply_directive_values(program, profile, head, inputs, &mut state)
        };
        assert!(matches!(
            apply("assume", &[input("e", Named("yes")), input("db", Named("auto")), input("dbr", Scalar(0))]),
            Err(StateVmError::DuplicateOption { option, .. }) if option == "dbr"
        ));
        assert!(apply(
            "assume",
            &[input("e", Named("yes")), input("dp", Scalar(-1))]
        )
        .is_err());
        assert!(matches!(
            apply(
                "assume",
                &[input("e", Named("yes")), input("m", Named("word"))]
            ),
            Err(StateVmError::RequirementFailed { .. })
        ));
        assert_eq!(state, before_failures);
        assert_eq!(state["m65816.accumulator_8bit"], 0);
        assert_eq!(state["m65816.index_8bit"], 0);
        assert_eq!(state["m65816.data_bank"], 255);
        assert_eq!(state["m65816.data_bank_explicit"], 1);
        assert_eq!(state["m65816.program_bank_explicit"], 0);
        assert_eq!(state["m65816.direct_page"], 65535);
        let package = super::super::BinarySourcePackage::prepare(&core, &resolved).unwrap();
        let names = |ids: &[u16]| {
            ids.iter()
                .map(|id| package.names[usize::from(*id)].as_str())
                .collect::<Vec<_>>()
        };
        let assume = &package.state.directives[0];
        assert_eq!(assume.shape, StateDirectiveShape::Keyed);
        assert_eq!(names(&assume.options[3].names), ["dbr", "db"]);
        assert_eq!(names(&assume.options[4].names), ["pbr", "pb"]);
        assert_eq!(assume.options[3].rules[1].scalar, Some((0, 255)));
        assert_eq!(assume.options[5].rules[0].scalar, Some((0, 65535)));
    }

    #[test]
    fn ambiguous_owner_and_unknown_profile_fail_closed() {
        let mut registry = registry::ModuleRegistry::new();
        families::register_motorola68000_family_stack(&mut registry);
        let mut core = RuntimeModelCore::from_registry(&registry).unwrap();
        let (&(tag, owner, id), program) = core.state_programs.iter().next().unwrap();
        let program = program.clone();
        let resolved = core.resolve_pipeline(&program.profiles[0], None).unwrap();
        core.state_programs
            .insert((tag, owner, id.wrapping_add(1)), program.clone());
        let mut names = NameTable::from_core(&core).unwrap();
        assert!(prepare(&core, &resolved, &mut names)
            .unwrap_err()
            .contains("ambiguous"));
        assert!(lower(&program, "unknown profile", &mut names)
            .unwrap_err()
            .contains("profile unknown"));
    }

    #[test]
    fn flattened_guards_preserve_soft_hard_failure_and_clause_order() {
        let mut state = NumericStatePlan {
            keys: vec!["feature".into()],
            defaults: vec![0],
            ..Default::default()
        };
        let (soft, _) = unwrap_guard("state.require.v1:feature=1;future", &mut state).unwrap();
        let (hard, _) =
            unwrap_guard("state.require.v1:feature=1?disabled;future", &mut state).unwrap();
        assert_ne!(soft, hard);
        assert!(!state.guards[soft as usize - 1].clauses[0].reject);
        assert!(state.guards[hard as usize - 1].clauses[0].reject);
        let (nested, _) = unwrap_guard(
            "state.require.v1:feature=1;state.require.v1:feature=2?disabled;future",
            &mut state,
        )
        .unwrap();
        let clauses = &state.guards[nested as usize - 1].clauses;
        assert_eq!(
            clauses
                .iter()
                .map(|c| (c.values[0], c.reject))
                .collect::<Vec<_>>(),
            vec![(1, false), (2, true)]
        );
        for (value, expected) in [(0, 2), (1, 1)] {
            let status = clauses
                .iter()
                .find(|c| !c.values.contains(&value))
                .map_or(0, |c| if c.reject { 1 } else { 2 });
            assert_eq!(status, expected);
        }
    }

    #[test]
    fn guards_fail_closed_and_keep_unsupported_nested_plan() {
        let mut state = NumericStatePlan {
            keys: vec!["feature".into()],
            defaults: vec![0],
            ..Default::default()
        };
        assert_eq!(
            unwrap_guard(
                "state.require.v1:feature=1+2?disabled;future.recipe",
                &mut state
            )
            .unwrap(),
            (1, "future.recipe")
        );
        assert_eq!(state.guards[0].clauses[0].values, vec![1, 2]);
        assert_eq!(
            unwrap_guard(
                "state.require.v1:feature=1;state.require.v1:feature=2;future",
                &mut state
            )
            .unwrap(),
            (2, "future")
        );
        assert_eq!(state.guards[1].clauses.len(), 2);
        for plan in [
            "state.require.v1:missing=1;future",
            "state.require.v1:feature=;future",
            "state.require.v1:feature=x;future",
            "state.require.v1:feature=1?;future",
        ] {
            assert!(unwrap_guard(plan, &mut state).is_err(), "{plan}");
        }
    }
}
