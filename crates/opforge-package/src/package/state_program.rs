// SPDX-License-Identifier: GPL-3.0-or-later

//! CPU-neutral package state matrices.

use std::collections::{HashMap, HashSet};

use types::hierarchy::ScopedOwner;

use super::OpcpuCodecError;

pub const STATE_VM_OPCODE_VERSION_V1: u16 = 0x0001;
const STATE_VM_END: u8 = 0xff;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct StateProgramDescriptor {
    pub owner: ScopedOwner,
    pub id: String,
    pub opcode_version: u16,
    pub program: Vec<u8>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct StateProgramSpec {
    pub profiles: Vec<String>,
    pub keys: Vec<StateKeySpec>,
    pub directives: Vec<StateDirectiveSpec>,
    pub capabilities: Vec<StateCapabilitySpec>,
    pub actions: Vec<StateActionSpec>,
}

/// Set a key after an accepted instruction, unconditionally for zero offset and
/// mask or when the selected emitted byte has any masked bit set.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct StateActionSpec {
    pub head: String,
    pub opcode: u8,
    pub length: u8,
    pub offset: u8,
    pub mask: u8,
    pub key: String,
    pub value: u32,
    pub require: Option<(String, u32)>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct StateKeySpec {
    pub id: String,
    pub default: u32,
    pub overrides: Vec<(String, u32)>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum StateDirectiveShape {
    Named,
    NoOperands,
    Positional,
    Keyed,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct StateDirectiveSpec {
    pub id: String,
    pub shape: StateDirectiveShape,
    /// Keyed options run in this order after all inputs have been validated.
    /// Other shapes must have exactly one unnamed option.
    pub options: Vec<StateOptionSpec>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct StateOptionSpec {
    /// Canonical spelling first, followed by aliases. Empty for non-keyed forms.
    pub names: Vec<String>,
    /// Numeric-only options may evaluate bare atoms as scalars. Enum options
    /// with this false accept a bare atom only through a named matcher.
    pub scalar_atoms: bool,
    pub rules: Vec<StateDirectiveRuleSpec>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct StateDirectiveRuleSpec {
    pub names: Vec<String>,
    /// Inclusive unsigned range, matched against the signed scalar value.
    pub scalar: Option<(u32, u32)>,
    pub allowed_profiles: Vec<String>,
    pub require: Option<(String, u32)>,
    pub writes: Vec<(String, StateWriteValue)>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum StateWriteValue {
    Constant(u32),
    Scalar,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct StateCapabilitySpec {
    pub id: String,
    pub key: String,
    pub rules: Vec<StateCapabilityRuleSpec>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct StateCapabilityRuleSpec {
    pub allowed_profiles: Vec<String>,
    pub allowed_values: Vec<u32>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DecodedStateProgram {
    pub profiles: Vec<String>,
    pub keys: Vec<DecodedStateKey>,
    pub directives: Vec<DecodedStateDirective>,
    pub capabilities: Vec<DecodedStateCapability>,
    pub actions: Vec<DecodedStateAction>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DecodedStateAction {
    pub head: String,
    pub opcode: u8,
    pub length: u8,
    pub offset: u8,
    pub mask: u8,
    pub key_index: u8,
    pub value: u32,
    pub require: Option<(u8, u32)>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DecodedStateKey {
    pub id: String,
    pub default: u32,
    pub overrides: Vec<(u8, u32)>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DecodedStateDirective {
    pub id: String,
    pub shape: StateDirectiveShape,
    pub options: Vec<DecodedStateOption>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DecodedStateOption {
    pub names: Vec<String>,
    pub scalar_atoms: bool,
    pub rules: Vec<DecodedStateDirectiveRule>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DecodedStateDirectiveRule {
    pub names: Vec<String>,
    pub scalar: Option<(u32, u32)>,
    pub profile_mask: Vec<u8>,
    pub require: Option<(u8, u32)>,
    pub writes: Vec<(u8, StateWriteValue)>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DecodedStateCapability {
    pub id: String,
    pub key_index: u8,
    pub rules: Vec<DecodedStateCapabilityRule>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DecodedStateCapabilityRule {
    pub profile_mask: Vec<u8>,
    pub allowed_values: Vec<u32>,
}

fn invalid(detail: impl Into<String>) -> OpcpuCodecError {
    OpcpuCodecError::InvalidChunkFormat {
        chunk: "STVM".to_string(),
        detail: detail.into(),
    }
}

fn push_count(out: &mut Vec<u8>, count: usize, label: &str) -> Result<(), OpcpuCodecError> {
    let count = u8::try_from(count).map_err(|_| OpcpuCodecError::CountOutOfRange {
        context: format!("state VM {label} exceeds u8"),
    })?;
    out.push(count);
    Ok(())
}

fn push_string(out: &mut Vec<u8>, value: &str, label: &str) -> Result<(), OpcpuCodecError> {
    if value.is_empty() {
        return Err(invalid(format!("state VM {label} must not be empty")));
    }
    let bytes = value.as_bytes();
    let len = u8::try_from(bytes.len()).map_err(|_| OpcpuCodecError::CountOutOfRange {
        context: format!("state VM {label} length exceeds u8"),
    })?;
    out.push(len);
    out.extend_from_slice(bytes);
    Ok(())
}

fn push_names(out: &mut Vec<u8>, names: &[String], label: &str) -> Result<(), OpcpuCodecError> {
    push_count(out, names.len(), label)?;
    for name in names {
        push_string(out, name, label)?;
    }
    Ok(())
}

fn push_var_u32(out: &mut Vec<u8>, mut value: u32) {
    loop {
        let mut byte = (value & 0x7f) as u8;
        value >>= 7;
        if value != 0 {
            byte |= 0x80;
        }
        out.push(byte);
        if value == 0 {
            break;
        }
    }
}

fn profile_mask(
    profile_indexes: &HashMap<String, u8>,
    profiles: &[String],
) -> Result<Vec<u8>, OpcpuCodecError> {
    let mut mask = vec![0u8; profile_indexes.len().div_ceil(8)];
    for profile in profiles {
        let index = profile_indexes
            .get(&profile.to_ascii_lowercase())
            .copied()
            .ok_or_else(|| invalid(format!("unknown state VM profile '{profile}'")))?;
        mask[index as usize / 8] |= 1 << (index % 8);
    }
    if mask.iter().all(|byte| *byte == 0) {
        return Err(invalid("state VM profile mask must not be empty"));
    }
    Ok(mask)
}

pub fn compile_state_program(spec: &StateProgramSpec) -> Result<Vec<u8>, OpcpuCodecError> {
    if spec.profiles.is_empty() || spec.keys.is_empty() {
        return Err(invalid(
            "state VM requires at least one profile and one state key",
        ));
    }
    let mut profile_indexes = HashMap::new();
    for (index, profile) in spec.profiles.iter().enumerate() {
        let index = u8::try_from(index).map_err(|_| OpcpuCodecError::CountOutOfRange {
            context: "state VM profile index exceeds u8".to_string(),
        })?;
        if profile.is_empty()
            || profile_indexes
                .insert(profile.to_ascii_lowercase(), index)
                .is_some()
        {
            return Err(invalid("state VM profiles must be nonempty and unique"));
        }
    }
    let mut key_indexes = HashMap::new();
    for (index, key) in spec.keys.iter().enumerate() {
        let index = u8::try_from(index).map_err(|_| OpcpuCodecError::CountOutOfRange {
            context: "state VM key index exceeds u8".to_string(),
        })?;
        if key.id.is_empty()
            || key_indexes
                .insert(key.id.to_ascii_lowercase(), index)
                .is_some()
        {
            return Err(invalid("state VM keys must be nonempty and unique"));
        }
    }

    let mut out = Vec::new();
    push_count(&mut out, spec.profiles.len(), "profile count")?;
    for profile in &spec.profiles {
        push_string(&mut out, profile, "profile id")?;
    }
    push_count(&mut out, spec.keys.len(), "key count")?;
    for key in &spec.keys {
        push_string(&mut out, &key.id, "key id")?;
        push_var_u32(&mut out, key.default);
        push_count(&mut out, key.overrides.len(), "default override count")?;
        let mut seen = HashSet::new();
        for (profile, value) in &key.overrides {
            let index = profile_indexes
                .get(&profile.to_ascii_lowercase())
                .copied()
                .ok_or_else(|| invalid(format!("unknown state VM profile '{profile}'")))?;
            if !seen.insert(index) {
                return Err(invalid("duplicate state VM default override"));
            }
            out.push(index);
            push_var_u32(&mut out, *value);
        }
    }

    push_count(&mut out, spec.directives.len(), "directive count")?;
    let key_index = |key: &str| {
        key_indexes
            .get(&key.to_ascii_lowercase())
            .copied()
            .ok_or_else(|| invalid(format!("unknown state VM key '{key}'")))
    };
    let push_requirement = |out: &mut Vec<u8>, require: &Option<(String, u32)>| {
        out.push(u8::from(require.is_some()));
        if let Some((key, value)) = require {
            out.push(key_index(key)?);
            push_var_u32(out, *value);
        }
        Ok::<_, OpcpuCodecError>(())
    };
    for directive in &spec.directives {
        push_string(&mut out, &directive.id, "directive id")?;
        out.push(match directive.shape {
            StateDirectiveShape::Named => 0,
            StateDirectiveShape::NoOperands => 1,
            StateDirectiveShape::Positional => 2,
            StateDirectiveShape::Keyed => 3,
        });
        push_count(&mut out, directive.options.len(), "directive option count")?;
        for option in &directive.options {
            push_names(&mut out, &option.names, "option name")?;
            out.push(u8::from(option.scalar_atoms));
            push_count(&mut out, option.rules.len(), "option rule count")?;
            for rule in &option.rules {
                push_names(&mut out, &rule.names, "argument name")?;
                out.push(u8::from(rule.scalar.is_some()));
                if let Some((min, max)) = rule.scalar {
                    push_var_u32(&mut out, min);
                    push_var_u32(&mut out, max);
                }
                let mask = profile_mask(&profile_indexes, &rule.allowed_profiles)?;
                push_count(&mut out, mask.len(), "profile mask length")?;
                out.extend_from_slice(&mask);
                push_requirement(&mut out, &rule.require)?;
                push_count(&mut out, rule.writes.len(), "option write count")?;
                for (key, value) in &rule.writes {
                    out.push(key_index(key)?);
                    match value {
                        StateWriteValue::Constant(value) => {
                            out.push(0);
                            push_var_u32(&mut out, *value);
                        }
                        StateWriteValue::Scalar => out.push(1),
                    }
                }
            }
        }
    }

    push_count(&mut out, spec.capabilities.len(), "capability count")?;
    let mut capability_ids = HashSet::new();
    for capability in &spec.capabilities {
        if !capability_ids.insert(capability.id.to_ascii_lowercase()) {
            return Err(invalid("duplicate state VM capability id"));
        }
        push_string(&mut out, &capability.id, "capability id")?;
        out.push(
            *key_indexes
                .get(&capability.key.to_ascii_lowercase())
                .ok_or_else(|| invalid(format!("unknown state VM key '{}'", capability.key)))?,
        );
        push_count(&mut out, capability.rules.len(), "capability rule count")?;
        for rule in &capability.rules {
            if rule.allowed_values.is_empty() {
                return Err(invalid("state VM capability values must not be empty"));
            }
            let mask = profile_mask(&profile_indexes, &rule.allowed_profiles)?;
            push_count(&mut out, mask.len(), "profile mask length")?;
            out.extend_from_slice(&mask);
            push_count(
                &mut out,
                rule.allowed_values.len(),
                "capability value count",
            )?;
            for value in &rule.allowed_values {
                push_var_u32(&mut out, *value);
            }
        }
    }
    push_count(&mut out, spec.actions.len(), "instruction action count")?;
    for action in &spec.actions {
        push_string(&mut out, &action.head, "instruction action head")?;
        let key = key_indexes
            .get(&action.key.to_ascii_lowercase())
            .ok_or_else(|| invalid(format!("unknown state VM key '{}'", action.key)))?;
        out.extend([
            action.opcode,
            action.length,
            action.offset,
            action.mask,
            *key,
        ]);
        push_var_u32(&mut out, action.value);
        push_requirement(&mut out, &action.require)?;
    }

    out.push(STATE_VM_END);
    decode_state_program(STATE_VM_OPCODE_VERSION_V1, &out)?;
    Ok(out)
}

struct ProgramReader<'a> {
    bytes: &'a [u8],
    pc: usize,
}

impl<'a> ProgramReader<'a> {
    fn byte(&mut self, label: &str) -> Result<u8, OpcpuCodecError> {
        let value = *self
            .bytes
            .get(self.pc)
            .ok_or_else(|| invalid(format!("state VM {label} is truncated")))?;
        self.pc += 1;
        Ok(value)
    }

    fn string(&mut self, label: &str) -> Result<String, OpcpuCodecError> {
        let len = self.byte(&format!("{label} length"))? as usize;
        if len == 0 {
            return Err(invalid(format!("state VM {label} must not be empty")));
        }
        let end = self
            .pc
            .checked_add(len)
            .filter(|end| *end <= self.bytes.len())
            .ok_or_else(|| invalid(format!("state VM {label} is truncated")))?;
        let value = std::str::from_utf8(&self.bytes[self.pc..end])
            .map_err(|_| invalid(format!("state VM {label} is not UTF-8")))?
            .to_string();
        self.pc = end;
        Ok(value)
    }

    fn names(&mut self, label: &str) -> Result<Vec<String>, OpcpuCodecError> {
        let count = self.byte(label)?;
        (0..count).map(|_| self.string(label)).collect()
    }

    fn flag(&mut self, label: &str) -> Result<bool, OpcpuCodecError> {
        match self.byte(label)? {
            0 => Ok(false),
            1 => Ok(true),
            _ => Err(invalid(format!("invalid state VM {label}"))),
        }
    }

    fn key(&mut self, count: usize) -> Result<u8, OpcpuCodecError> {
        let key = self.byte("option state key")?;
        if usize::from(key) >= count {
            return Err(invalid("state VM option key index is invalid"));
        }
        Ok(key)
    }

    fn requirement(&mut self, key_count: usize) -> Result<Option<(u8, u32)>, OpcpuCodecError> {
        if self.flag("state requirement flag")? {
            Ok(Some((
                self.key(key_count)?,
                self.var_u32("required state value")?,
            )))
        } else {
            Ok(None)
        }
    }

    fn var_u32(&mut self, label: &str) -> Result<u32, OpcpuCodecError> {
        let mut value = 0u32;
        for shift in (0..=28).step_by(7) {
            let byte = self.byte(label)?;
            if shift == 28 && byte > 0x0f {
                return Err(invalid(format!("state VM {label} varint overflows u32")));
            }
            value |= u32::from(byte & 0x7f) << shift;
            if byte & 0x80 == 0 {
                if shift != 0 && byte == 0 {
                    return Err(invalid(format!("state VM {label} varint is not canonical")));
                }
                return Ok(value);
            }
        }
        Err(invalid(format!("state VM {label} varint is too long")))
    }

    fn mask(
        &mut self,
        expected_len: usize,
        profile_count: usize,
    ) -> Result<Vec<u8>, OpcpuCodecError> {
        let len = self.byte("profile mask length")? as usize;
        if len != expected_len {
            return Err(invalid("state VM profile mask has invalid length"));
        }
        let end = self
            .pc
            .checked_add(len)
            .filter(|end| *end <= self.bytes.len())
            .ok_or_else(|| invalid("state VM profile mask is truncated"))?;
        let mask = self.bytes[self.pc..end].to_vec();
        self.pc = end;
        if mask.iter().all(|byte| *byte == 0) {
            return Err(invalid("state VM profile mask must not be empty"));
        }
        let remainder = profile_count % 8;
        if remainder != 0
            && mask
                .last()
                .is_some_and(|byte| byte & !((1u8 << remainder) - 1) != 0)
        {
            return Err(invalid("state VM profile mask sets unknown profiles"));
        }
        Ok(mask)
    }
}

fn ensure_unique(values: &[String], label: &str) -> Result<(), OpcpuCodecError> {
    let mut seen = HashSet::new();
    if values
        .iter()
        .any(|value| !seen.insert(value.to_ascii_lowercase()))
    {
        return Err(invalid(format!("duplicate state VM {label}")));
    }
    Ok(())
}

fn read_directive(
    reader: &mut ProgramReader<'_>,
    profile_count: usize,
    key_count: usize,
) -> Result<DecodedStateDirective, OpcpuCodecError> {
    let id = reader.string("directive id")?;
    let shape = match reader.byte("directive shape")? {
        0 => StateDirectiveShape::Named,
        1 => StateDirectiveShape::NoOperands,
        2 => StateDirectiveShape::Positional,
        3 => StateDirectiveShape::Keyed,
        _ => return Err(invalid("invalid state VM directive shape")),
    };
    let option_count = reader.byte("directive option count")?;
    if option_count == 0 || (shape != StateDirectiveShape::Keyed && option_count != 1) {
        return Err(invalid("invalid state VM directive option count"));
    }

    let mut options = Vec::with_capacity(option_count.into());
    let mut option_names = HashSet::new();
    for _ in 0..option_count {
        let names = reader.names("option name")?;
        if names.is_empty() == (shape == StateDirectiveShape::Keyed)
            || names
                .iter()
                .any(|name| !option_names.insert(name.to_ascii_lowercase()))
        {
            return Err(invalid("invalid or duplicate state VM option name"));
        }

        let scalar_atoms = reader.flag("option scalar atom policy")?;
        let rule_count = reader.byte("option rule count")?;
        if rule_count == 0 || (shape == StateDirectiveShape::NoOperands && rule_count != 1) {
            return Err(invalid("invalid state VM option rule count"));
        }
        let mut rules = Vec::with_capacity(rule_count.into());
        let mut argument_names = HashSet::new();
        let mut ranges = Vec::new();
        for _ in 0..rule_count {
            let names = reader.names("argument name")?;
            let scalar = if reader.flag("argument scalar range flag")? {
                let min = reader.var_u32("argument scalar minimum")?;
                let max = reader.var_u32("argument scalar maximum")?;
                if min > max || ranges.iter().any(|&(lo, hi)| lo <= max && min <= hi) {
                    return Err(invalid("invalid or overlapping state VM argument range"));
                }
                ranges.push((min, max));
                Some((min, max))
            } else {
                None
            };
            if names
                .iter()
                .any(|name| !argument_names.insert(name.to_ascii_lowercase()))
                || (names.is_empty() && scalar.is_none())
                    != (shape == StateDirectiveShape::NoOperands)
                || scalar.is_some() && shape == StateDirectiveShape::Named
            {
                return Err(invalid("invalid or duplicate state VM argument matcher"));
            }
            let profile_mask = reader.mask(profile_count.div_ceil(8), profile_count)?;
            let require = reader.requirement(key_count)?;
            let write_count = reader.byte("rule write count")?;
            if write_count == 0 {
                return Err(invalid("state VM option rule requires a write"));
            }
            let mut writes = Vec::with_capacity(write_count.into());
            let mut targets = HashSet::new();
            for _ in 0..write_count {
                let key = reader.key(key_count)?;
                if !targets.insert(key) {
                    return Err(invalid("duplicate state VM rule write target"));
                }
                let value = match reader.byte("rule write source")? {
                    0 => StateWriteValue::Constant(reader.var_u32("rule write value")?),
                    1 if scalar.is_some() && names.is_empty() => StateWriteValue::Scalar,
                    _ => return Err(invalid("invalid state VM rule write source")),
                };
                writes.push((key, value));
            }
            rules.push(DecodedStateDirectiveRule {
                names,
                scalar,
                profile_mask,
                require,
                writes,
            });
        }
        if scalar_atoms && ranges.is_empty() {
            return Err(invalid("state VM scalar atom policy requires a range"));
        }
        options.push(DecodedStateOption {
            names,
            scalar_atoms,
            rules,
        });
    }
    Ok(DecodedStateDirective { id, shape, options })
}

pub fn decode_state_program(
    opcode_version: u16,
    program: &[u8],
) -> Result<DecodedStateProgram, OpcpuCodecError> {
    if opcode_version != STATE_VM_OPCODE_VERSION_V1 {
        return Err(invalid(format!(
            "unsupported state VM opcode version {opcode_version}"
        )));
    }
    let mut reader = ProgramReader {
        bytes: program,
        pc: 0,
    };
    let profile_count = reader.byte("profile count")? as usize;
    if profile_count == 0 {
        return Err(invalid("state VM profile list must not be empty"));
    }
    let mut profiles = Vec::with_capacity(profile_count);
    for _ in 0..profile_count {
        profiles.push(reader.string("profile id")?);
    }
    ensure_unique(&profiles, "profile id")?;
    let mask_len = profile_count.div_ceil(8);

    let key_count = reader.byte("key count")? as usize;
    if key_count == 0 {
        return Err(invalid("state VM key list must not be empty"));
    }
    let mut keys = Vec::with_capacity(key_count);
    for _ in 0..key_count {
        let id = reader.string("key id")?;
        let default = reader.var_u32("key default")?;
        let override_count = reader.byte("default override count")? as usize;
        let mut overrides = Vec::with_capacity(override_count);
        let mut seen = HashSet::new();
        for _ in 0..override_count {
            let profile = reader.byte("default override profile")?;
            if profile as usize >= profile_count || !seen.insert(profile) {
                return Err(invalid("state VM default override profile is invalid"));
            }
            overrides.push((profile, reader.var_u32("default override value")?));
        }
        keys.push(DecodedStateKey {
            id,
            default,
            overrides,
        });
    }
    ensure_unique(
        &keys.iter().map(|key| key.id.clone()).collect::<Vec<_>>(),
        "key id",
    )?;

    let directive_count = reader.byte("directive count")? as usize;
    let mut directives = Vec::with_capacity(directive_count);
    for _ in 0..directive_count {
        directives.push(read_directive(&mut reader, profile_count, key_count)?);
    }
    ensure_unique(
        &directives
            .iter()
            .map(|directive| directive.id.clone())
            .collect::<Vec<_>>(),
        "directive id",
    )?;

    let capability_count = reader.byte("capability count")? as usize;
    let mut capabilities = Vec::with_capacity(capability_count);
    for _ in 0..capability_count {
        let id = reader.string("capability id")?;
        let key_index = reader.byte("capability key index")?;
        if key_index as usize >= key_count {
            return Err(invalid("state VM capability key index is invalid"));
        }
        let rule_count = reader.byte("capability rule count")? as usize;
        if rule_count == 0 {
            return Err(invalid("state VM capability rules must not be empty"));
        }
        let mut rules = Vec::with_capacity(rule_count);
        for _ in 0..rule_count {
            let profile_mask = reader.mask(mask_len, profile_count)?;
            let value_count = reader.byte("capability value count")? as usize;
            if value_count == 0 {
                return Err(invalid("state VM capability values must not be empty"));
            }
            let mut allowed_values = Vec::with_capacity(value_count);
            for _ in 0..value_count {
                allowed_values.push(reader.var_u32("capability value")?);
            }
            allowed_values.sort_unstable();
            allowed_values.dedup();
            rules.push(DecodedStateCapabilityRule {
                profile_mask,
                allowed_values,
            });
        }
        capabilities.push(DecodedStateCapability {
            id,
            key_index,
            rules,
        });
    }
    ensure_unique(
        &capabilities
            .iter()
            .map(|capability| capability.id.clone())
            .collect::<Vec<_>>(),
        "capability id",
    )?;

    let action_count = reader.byte("instruction action count")? as usize;
    let mut actions = Vec::with_capacity(action_count);
    let mut action_targets = HashSet::new();
    for _ in 0..action_count {
        let action = DecodedStateAction {
            head: reader.string("instruction action head")?,
            opcode: reader.byte("instruction action opcode")?,
            length: reader.byte("instruction action length")?,
            offset: reader.byte("instruction action offset")?,
            mask: reader.byte("instruction action mask")?,
            key_index: reader.byte("instruction action key")?,
            value: reader.var_u32("instruction action value")?,
            require: reader.requirement(key_count)?,
        };
        if action.offset >= action.length
            || (action.offset == 0) != (action.mask == 0)
            || action.key_index as usize >= key_count
            || !action_targets.insert((
                action.head.to_ascii_lowercase(),
                action.opcode,
                action.length,
                action.key_index,
            ))
        {
            return Err(invalid("invalid state VM instruction action"));
        }
        actions.push(action);
    }

    if reader.byte("END")? != STATE_VM_END || reader.pc != program.len() {
        return Err(invalid("state VM program has an invalid END"));
    }
    Ok(DecodedStateProgram {
        profiles,
        keys,
        directives,
        capabilities,
        actions,
    })
}

pub fn validate_state_program(opcode_version: u16, program: &[u8]) -> Result<(), OpcpuCodecError> {
    decode_state_program(opcode_version, program).map(|_| ())
}

#[cfg(test)]
mod directive_tests {
    use super::*;

    fn rule(
        names: &[&str],
        scalar: Option<(u32, u32)>,
        writes: &[(&str, StateWriteValue)],
    ) -> StateDirectiveRuleSpec {
        StateDirectiveRuleSpec {
            names: names.iter().map(|name| (*name).into()).collect(),
            scalar,
            allowed_profiles: vec!["p0".into()],
            require: None,
            writes: writes
                .iter()
                .map(|(key, value)| ((*key).into(), *value))
                .collect(),
        }
    }

    fn option(
        names: &[&str],
        scalar_atoms: bool,
        rules: Vec<StateDirectiveRuleSpec>,
    ) -> StateOptionSpec {
        StateOptionSpec {
            names: names.iter().map(|name| (*name).into()).collect(),
            scalar_atoms,
            rules,
        }
    }

    fn directive_program_spec() -> StateProgramSpec {
        use StateWriteValue::{Constant, Scalar};

        let mut wide = rule(&["word", "16"], Some((16, 16)), &[("width", Constant(0))]);
        wide.require = Some(("mode".into(), 0));
        StateProgramSpec {
            profiles: vec!["p0".into(), "p1".into()],
            keys: ["mode", "width", "bank", "explicit"]
                .into_iter()
                .map(|id| StateKeySpec {
                    id: id.into(),
                    default: 0,
                    overrides: vec![],
                })
                .collect(),
            directives: vec![
                StateDirectiveSpec {
                    id: "select".into(),
                    shape: StateDirectiveShape::Keyed,
                    options: vec![
                        option(
                            &["mode"],
                            false,
                            vec![rule(
                                &["narrow", "1"],
                                Some((1, 1)),
                                &[("mode", Constant(1)), ("width", Constant(1))],
                            )],
                        ),
                        option(&["width"], false, vec![wide]),
                        option(
                            &["bank", "db"],
                            true,
                            vec![
                                rule(&["auto"], None, &[("explicit", Constant(0))]),
                                rule(
                                    &[],
                                    Some((0, 255)),
                                    &[("bank", Scalar), ("explicit", Constant(1))],
                                ),
                            ],
                        ),
                    ],
                },
                StateDirectiveSpec {
                    id: "named".into(),
                    shape: StateDirectiveShape::Named,
                    options: vec![option(
                        &[],
                        false,
                        vec![rule(&["68881"], None, &[("width", Constant(1))])],
                    )],
                },
                StateDirectiveSpec {
                    id: "clear".into(),
                    shape: StateDirectiveShape::NoOperands,
                    options: vec![option(
                        &[],
                        false,
                        vec![rule(&[], None, &[("width", Constant(0))])],
                    )],
                },
                StateDirectiveSpec {
                    id: "bank".into(),
                    shape: StateDirectiveShape::Positional,
                    options: vec![option(
                        &[],
                        true,
                        vec![rule(&[], Some((0, 255)), &[("bank", Scalar)])],
                    )],
                },
            ],
            capabilities: vec![],
            actions: vec![],
        }
    }

    #[test]
    fn directive_rows_preserve_aliases_raw_names_profiles_and_write_order() {
        use StateWriteValue::{Constant, Scalar};

        let spec = directive_program_spec();
        let bytes = compile_state_program(&spec).expect("compile state program");
        let decoded =
            decode_state_program(STATE_VM_OPCODE_VERSION_V1, &bytes).expect("decode state program");
        let options = &decoded.directives[0].options;
        assert_eq!(
            options
                .iter()
                .map(|option| option.names[0].as_str())
                .collect::<Vec<_>>(),
            ["mode", "width", "bank"]
        );
        assert_eq!(
            options[0].rules[0].writes,
            [(0, Constant(1)), (1, Constant(1))]
        );
        assert_eq!(options[1].rules[0].require, Some((0, 0)));
        assert_eq!(options[1].rules[0].names, ["word", "16"]);
        assert_eq!(options[1].rules[0].scalar, Some((16, 16)));
        assert!(!options[1].scalar_atoms);
        assert_eq!(options[2].names, ["bank", "db"]);
        assert_eq!(options[2].rules[1].scalar, Some((0, 255)));
        assert_eq!(options[2].rules[1].writes, [(2, Scalar), (3, Constant(1))]);
        assert!(options[2].scalar_atoms);
        assert_eq!(decoded.directives[1].shape, StateDirectiveShape::Named);
        assert_eq!(decoded.directives[1].options[0].rules[0].names, ["68881"]);
        assert_eq!(decoded.directives[1].options[0].rules[0].profile_mask, [1]);
        assert_eq!(decoded.directives[2].shape, StateDirectiveShape::NoOperands);
        assert_eq!(decoded.directives[3].shape, StateDirectiveShape::Positional);
        for end in 0..bytes.len() {
            assert!(decode_state_program(STATE_VM_OPCODE_VERSION_V1, &bytes[..end]).is_err());
        }
    }

    #[test]
    fn directive_rows_refuse_ambiguous_and_unusable_specs() {
        let mut spec = directive_program_spec();
        spec.directives[0].options[1].names.push("MODE".into());
        assert!(compile_state_program(&spec).is_err());

        let mut spec = directive_program_spec();
        spec.directives[0].options[2].rules[0].scalar = Some((2, 3));
        assert!(compile_state_program(&spec).is_err());

        let mut spec = directive_program_spec();
        spec.directives[0].options[1].rules[0].writes[0].1 = StateWriteValue::Scalar;
        assert!(compile_state_program(&spec).is_err());

        let mut spec = directive_program_spec();
        spec.directives[0].options[1].rules[0].require = Some(("missing".into(), 0));
        assert!(compile_state_program(&spec).is_err());
    }
}
