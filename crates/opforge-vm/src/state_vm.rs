// SPDX-License-Identifier: GPL-3.0-or-later

//! CPU-neutral execution for package-owned state matrices.

use std::collections::HashMap;

use package::{DecodedStateProgram, StateDirectiveShape, StateWriteValue};

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum PortableStateDirectiveOutcome {
    NotHandled,
    Applied,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum StateDirectiveValue<'a> {
    Named(&'a str),
    Scalar(i64),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct StateDirectiveInput<'a> {
    pub option: Option<&'a str>,
    pub value: StateDirectiveValue<'a>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum StateVmError {
    UnknownProgram(String),
    UnknownProfile(String),
    InvalidOperandCount {
        directive: String,
    },
    InvalidArgument {
        directive: String,
        argument: String,
    },
    InvalidShape {
        directive: String,
    },
    UnknownOption {
        directive: String,
        option: String,
    },
    DuplicateOption {
        directive: String,
        option: String,
    },
    RequirementFailed {
        directive: String,
        option: String,
    },
    IllegalCombination {
        profile: String,
        directive: String,
        argument: String,
    },
}

impl std::fmt::Display for StateVmError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::UnknownProgram(program) => write!(f, "unknown state program '{program}'"),
            Self::UnknownProfile(profile) => write!(f, "unknown state profile '{profile}'"),
            Self::InvalidOperandCount { directive } => {
                write!(
                    f,
                    "state directive '{directive}' requires exactly one argument"
                )
            }
            Self::InvalidArgument {
                directive,
                argument,
            } => write!(
                f,
                "invalid argument '{argument}' for state directive '{directive}'"
            ),
            Self::InvalidShape { directive } => {
                write!(f, "invalid operands for state directive '{directive}'")
            }
            Self::UnknownOption { directive, option } => {
                write!(
                    f,
                    "unknown option '{option}' for state directive '{directive}'"
                )
            }
            Self::DuplicateOption { directive, option } => {
                write!(
                    f,
                    "duplicate option '{option}' for state directive '{directive}'"
                )
            }
            Self::RequirementFailed { directive, option } => {
                write!(
                    f,
                    "state requirement failed for '{option}' in state directive '{directive}'"
                )
            }
            Self::IllegalCombination {
                profile,
                directive,
                argument,
            } => write!(
                f,
                "state directive '{directive}' argument '{argument}' is not legal for profile '{profile}'"
            ),
        }
    }
}

impl std::error::Error for StateVmError {}

fn profile_index(program: &DecodedStateProgram, profile: &str) -> Result<u8, StateVmError> {
    program
        .profiles
        .iter()
        .position(|candidate| candidate.eq_ignore_ascii_case(profile))
        .map(|index| index as u8)
        .ok_or_else(|| StateVmError::UnknownProfile(profile.to_string()))
}

fn profile_allowed(mask: &[u8], profile: u8) -> bool {
    mask.get(profile as usize / 8)
        .is_some_and(|byte| byte & (1 << (profile % 8)) != 0)
}

pub fn initial_state(
    program: &DecodedStateProgram,
    profile: &str,
) -> Result<HashMap<String, u32>, StateVmError> {
    let profile = profile_index(program, profile)?;
    Ok(program
        .keys
        .iter()
        .map(|key| (key.id.clone(), default_value(key, profile)))
        .collect())
}

pub fn apply_directive(
    program: &DecodedStateProgram,
    profile: &str,
    directive: &str,
    arguments: &[String],
    state: &mut HashMap<String, u32>,
) -> Result<PortableStateDirectiveOutcome, StateVmError> {
    let inputs = arguments
        .iter()
        .map(|argument| StateDirectiveInput {
            option: None,
            value: StateDirectiveValue::Named(argument),
        })
        .collect::<Vec<_>>();
    apply_directive_values(program, profile, directive, &inputs, state)
}

/// Apply preclassified values. Callers evaluate expressions and classify lexical
/// atoms using the option descriptors before invoking the state transaction.
pub fn apply_directive_values(
    program: &DecodedStateProgram,
    profile: &str,
    directive: &str,
    inputs: &[StateDirectiveInput<'_>],
    state: &mut HashMap<String, u32>,
) -> Result<PortableStateDirectiveOutcome, StateVmError> {
    let profile_index = profile_index(program, profile)?;
    let Some(descriptor) = program
        .directives
        .iter()
        .find(|candidate| candidate.id.eq_ignore_ascii_case(directive))
    else {
        return Ok(PortableStateDirectiveOutcome::NotHandled);
    };

    let invalid_shape = || StateVmError::InvalidShape {
        directive: directive.into(),
    };
    match descriptor.shape {
        StateDirectiveShape::Named if inputs.len() != 1 => {
            return Err(StateVmError::InvalidOperandCount {
                directive: directive.into(),
            });
        }
        StateDirectiveShape::Positional if inputs.len() != 1 => return Err(invalid_shape()),
        StateDirectiveShape::Keyed if inputs.is_empty() => return Err(invalid_shape()),
        StateDirectiveShape::NoOperands if !inputs.is_empty() => return Err(invalid_shape()),
        _ => {}
    }

    let mut selected = vec![None; descriptor.options.len()];
    for input in inputs {
        let (index, option) = match (descriptor.shape, input.option) {
            (StateDirectiveShape::Keyed, Some(key)) => descriptor
                .options
                .iter()
                .enumerate()
                .find(|(_, option)| {
                    option
                        .names
                        .iter()
                        .any(|name| name.eq_ignore_ascii_case(key))
                })
                .ok_or_else(|| StateVmError::UnknownOption {
                    directive: directive.into(),
                    option: key.into(),
                })?,
            (StateDirectiveShape::Keyed, None) | (_, Some(_)) => return Err(invalid_shape()),
            (_, None) => (0, &descriptor.options[0]),
        };
        if selected[index].is_some() {
            return Err(StateVmError::DuplicateOption {
                directive: directive.into(),
                option: option.names[0].clone(),
            });
        }
        let scalar = match input.value {
            StateDirectiveValue::Named(_) => None,
            StateDirectiveValue::Scalar(value) => u32::try_from(value).ok(),
        };
        let argument = || match input.value {
            StateDirectiveValue::Named(name) => name.into(),
            StateDirectiveValue::Scalar(value) => value.to_string(),
        };
        let rule = option
            .rules
            .iter()
            .find(|rule| match input.value {
                StateDirectiveValue::Named(name) => rule
                    .names
                    .iter()
                    .any(|candidate| candidate.eq_ignore_ascii_case(name)),
                StateDirectiveValue::Scalar(_) => scalar
                    .zip(rule.scalar)
                    .is_some_and(|(value, (min, max))| (min..=max).contains(&value)),
            })
            .ok_or_else(|| StateVmError::InvalidArgument {
                directive: directive.into(),
                argument: argument(),
            })?;
        if !profile_allowed(&rule.profile_mask, profile_index) {
            return Err(StateVmError::IllegalCombination {
                profile: profile.into(),
                directive: directive.into(),
                argument: argument(),
            });
        }
        selected[index] = Some((rule, scalar));
    }

    if descriptor.shape == StateDirectiveShape::NoOperands {
        let rule = &descriptor.options[0].rules[0];
        if !profile_allowed(&rule.profile_mask, profile_index) {
            return Err(StateVmError::IllegalCombination {
                profile: profile.into(),
                directive: directive.into(),
                argument: String::new(),
            });
        }
        selected[0] = Some((rule, None));
    }

    let mut staged = HashMap::new();
    for (option, selection) in descriptor.options.iter().zip(selected) {
        let Some((rule, scalar)) = selection else {
            continue;
        };
        if let Some((key, required)) = rule.require {
            let key = &program.keys[usize::from(key)];
            let effective = staged
                .get(&key.id)
                .or_else(|| state.get(&key.id))
                .copied()
                .unwrap_or_else(|| default_value(key, profile_index));
            if effective != required {
                return Err(StateVmError::RequirementFailed {
                    directive: directive.into(),
                    option: option
                        .names
                        .first()
                        .cloned()
                        .unwrap_or_else(|| descriptor.id.clone()),
                });
            }
        }
        for &(key, value) in &rule.writes {
            let value = match value {
                StateWriteValue::Constant(value) => value,
                StateWriteValue::Scalar => scalar.expect("validated scalar write rule"),
            };
            staged.insert(program.keys[usize::from(key)].id.clone(), value);
        }
    }
    state.extend(staged);
    Ok(PortableStateDirectiveOutcome::Applied)
}

fn default_value(key: &package::DecodedStateKey, profile: u8) -> u32 {
    key.overrides
        .iter()
        .find_map(|(candidate, value)| (*candidate == profile).then_some(*value))
        .unwrap_or(key.default)
}

pub fn capability_allowed(
    program: &DecodedStateProgram,
    profile: &str,
    capability: &str,
    state: &HashMap<String, u32>,
) -> Result<Option<bool>, StateVmError> {
    let profile_index = profile_index(program, profile)?;
    let Some(capability) = program
        .capabilities
        .iter()
        .find(|candidate| candidate.id.eq_ignore_ascii_case(capability))
    else {
        return Ok(None);
    };
    let key = &program.keys[capability.key_index as usize];
    let value = state.get(&key.id).copied().unwrap_or(key.default);
    Ok(Some(capability.rules.iter().any(|rule| {
        profile_allowed(&rule.profile_mask, profile_index) && rule.allowed_values.contains(&value)
    })))
}
