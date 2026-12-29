//! Build BS54 runtime packages for the native assembler from the shared runtime model.
//! Lower resolved target metadata into numeric dictionaries, candidate records and
//! VM programs, then serialize an offset-based, big-endian package. CPU semantics
//! come from the shared package definitions; no project source is consumed here.

use std::collections::{BTreeMap, BTreeSet};

// Host-only experiment for merging independently allocated identity domains.
#[cfg(test)]
mod name_domain;

#[cfg(test)]
mod acquisition_package_tests;

#[cfg(test)]
mod seeded_producer_tests;

#[cfg(test)]
mod path_layout_tests;
#[cfg(test)]
mod projection_array_tests;

mod binary_metadata_package;

use package::{
    decode_encoding_program, inline_head_policy_program, macro_descriptor_program,
    macro_fragment_program, packed_branch_program, packed_data_program, packed_declaration_program,
    packed_file_program, packed_loop_program, packed_text_program, validate_fixup_program,
    EncodingStep, SemanticProgramKind, ENCODING_VM_OPCODE_VERSION_V1, FIXUP_VM_OPCODE_VERSION_V1,
};
use types::hierarchy::ResolvedHierarchy;
use vm::binary_source_package::{
    BinarySourcePackage, CandidateRecipe, ExpressionPathOperation, NumericCandidate,
    NumericStatePlan, NumericStructuralDiagnostic, Projection, ScalarPlan, SemanticStage,
    ValueProgramContext, CALL_INDEX_DISTINCT_CHOICE,
};
use vm::runtime_model_core::RuntimeModelCore;

const MISSING: u16 = u16::MAX;
pub(crate) const PROGRAM_TABLE: u16 = 6;
pub(crate) const PROGRAM_VALUE: u16 = 7;
pub(crate) const PROGRAM_BYTES: usize = 12;
const PROGRAM_CONTEXT: usize = 2;
pub(crate) const PROGRAM_OFFSET: usize = 4;
pub(crate) const PROGRAM_LENGTH: usize = 8;
#[cfg(test)]
pub(crate) const TOKENIZER_CASE_RULE: usize = 4;
const TEXT_PLAN: usize = 212;
const TEXT_PLAN_BYTES: usize = 216;
pub(crate) const DS_DIRECTIVE: usize = TEXT_PLAN_BYTES + 4;
pub(crate) const STATEMENT_COMPILE: usize = DS_DIRECTIVE + 2;
pub(crate) const STATEMENT_COMPILE_BYTES: usize = STATEMENT_COMPILE + 4;
pub(crate) const STATEMENT_MATCH: usize = STATEMENT_COMPILE_BYTES + 4;
pub(crate) const STATEMENT_MATCH_BYTES: usize = STATEMENT_MATCH + 4;
pub(crate) const STATEMENT_HEAD: usize = STATEMENT_MATCH_BYTES + 4;
pub(crate) const STATEMENT_HEAD_BYTES: usize = STATEMENT_HEAD + 4;
pub(crate) const OPERAND_SOURCE_PLAN: usize = STATEMENT_HEAD_BYTES + 4;
pub(crate) const OPERAND_SOURCE_BYTES: usize = OPERAND_SOURCE_PLAN + 4;
pub(crate) const NAME_DOMAIN: usize = OPERAND_SOURCE_BYTES + 4;
pub(crate) const DICTIONARY_CAPACITY: usize = NAME_DOMAIN + 8;
pub(crate) const ERROR_DIRECTIVE: usize = DICTIONARY_CAPACITY + 4;
pub(crate) const WARNING_DIRECTIVE: usize = ERROR_DIRECTIVE + 2;
pub(crate) const HEADER: usize = WARNING_DIRECTIVE + 2;
const DICTIONARY_COUNT: usize = 12;
const DIAGNOSTIC_POOL: usize = 160;
const BUILTIN_SPLIT_NAME: usize = 174;
const ROW_DIAGNOSTIC: usize = 34;
const DICTIONARY_LIMIT: u32 = u16::MAX as u32;
// The path reader requires four-byte offsets independently of header growth.
const PATHS_OFFSET: usize = HEADER.next_multiple_of(4);
const BRANCH_PLAN: usize = 204;
const BRANCH_PLAN_BYTES: usize = 208;
pub(crate) const ROW: usize = 44;
const PROJECTION_DEFAULT_SCALAR: u8 = 31;
const PROJECTION_BARE_REGISTER_UPDATE: u8 = 32;
const PROJECTION_CALL_INDEX: u8 = 33;
const PROJECTION_BOUNDED_REGISTER: u8 = 34;
const PROJECTION_CALL_REGISTER_CHOICE: u8 = 35;
const PROJECTION_CALL_VALUE: u8 = 36;
const PROJECTION_TUPLE_MEMBER: u8 = 37;
const SCALAR_EXACT_SIGNED: u16 = 2;
const ROLE_COUNT: usize = 36;
const ROLE_RESERVED: usize = 38;
const ROLE_INPUTS: usize = 40;
const ROLE_LIMIT: usize = 16;
const SCALAR_ADDRESS_IDENTITY: u16 = 1;

// Only finalized ordered descriptor bytes enter this package-local index.
// Rejected candidates and sequences stage their arrays before publishing offsets.
#[derive(Default)]
struct ProjectionArrays(BTreeMap<Vec<u8>, u32>);

impl ProjectionArrays {
    fn intern(&mut self, out: &mut Vec<u8>, bytes: Vec<u8>) -> Result<u32, String> {
        if bytes.is_empty() {
            return Ok(0);
        }
        if let Some(offset) = self.0.get(&bytes) {
            return Ok(*offset);
        }
        let offset = long(out.len())?;
        out.extend_from_slice(&bytes);
        self.0.insert(bytes, offset);
        Ok(offset)
    }
}

struct Program<'a> {
    kind: u16,
    context: u16,
    payload_row: Option<u16>,
    bytes: &'a [u8],
}

#[derive(Default)]
struct Programs<'a> {
    default_scalar: bool,
    list_masks: BTreeMap<Vec<(u16, u8)>, u32>,
    list_mask_bytes: Vec<u8>,
    absolute_class: Option<u16>,
    paths: BTreeMap<Vec<ExpressionPathOperation>, (u32, Vec<u8>)>,
    rows: Vec<Program<'a>>,
    tables: BTreeMap<(u16, Option<u8>, u16), u16>,
    semantics: BTreeMap<u16, u16>,
    values: BTreeMap<(u16, Option<&'a ValueProgramContext<String>>), u16>,
    qualifiers: BTreeMap<u16, u8>,
}

impl<'a> Programs<'a> {
    fn add(&mut self, kind: u16, bytes: &'a [u8]) -> Result<u16, String> {
        let id = word(self.rows.len())?;
        if id == MISSING {
            return Err("binary-source program index exhausted".into());
        }
        self.rows.push(Program {
            kind,
            bytes,
            context: 0,
            payload_row: None,
        });
        Ok(id)
    }

    fn prepare(package: &'a BinarySourcePackage) -> Result<Self, String> {
        let mut result = Self::default();
        for (index, spelling) in package.qualifiers.iter().enumerate() {
            for (id, name) in package.names.iter().enumerate() {
                if name.eq_ignore_ascii_case(spelling) {
                    result.qualifiers.insert(
                        word(id)?,
                        qualifier(Some(u8::try_from(index).map_err(|_| "qualifier overflow")?))?,
                    );
                }
            }
        }
        for row in &package.table_programs {
            let key = (row.mnemonic, row.qualifier, row.mode);
            if !result.tables.contains_key(&key) {
                let id = result.add(PROGRAM_TABLE, &row.bytes)?;
                result.tables.insert(key, id);
            }
        }
        for row in &package.semantic_programs {
            if !result.semantics.contains_key(&row.name) {
                let id = result.add(row.kind as u16, &row.bytes)?;
                result.semantics.insert(row.name, id);
            }
        }
        for row in &package.value_programs {
            if !result.values.contains_key(&(row.name, None)) {
                let id = result.add(PROGRAM_VALUE, &row.bytes)?;
                result.values.insert((row.name, None), id);
            }
        }
        fn collect<'a>(
            projection: &'a Projection,
            state: &NumericStatePlan,
            result: &mut Programs<'a>,
        ) -> Result<(), String> {
            match projection {
                Projection::DefaultScalarExpression => result.default_scalar = true,
                Projection::SignedScalar(source) => collect(source, state, result)?,
                Projection::RegisterListMask(entries) => {
                    result.list_masks.entry(entries.clone()).or_insert(0);
                }
                Projection::AbsoluteValue { index_class, .. } => {
                    if *index_class >= 255
                        || result
                            .absolute_class
                            .is_some_and(|class| class != *index_class)
                    {
                        return Err("inconsistent absolute operand evidence classes".into());
                    }
                    result.absolute_class = Some(*index_class);
                }
                Projection::ExpressionPath {
                    operand,
                    operations,
                } => {
                    let bytes = encode_path(*operand, operations, &result.qualifiers)?;
                    if !result.paths.contains_key(operations) {
                        let offset = PATHS_OFFSET
                            + result
                                .paths
                                .values()
                                .map(|(_, bytes)| bytes.len())
                                .sum::<usize>();
                        result
                            .paths
                            .insert(operations.clone(), (long(offset)?, bytes));
                    }
                }
                Projection::ValueProgram {
                    program,
                    source,
                    context,
                }
                | Projection::RequiredValueProgram {
                    program,
                    source,
                    context,
                } => {
                    if let Some(context) = context {
                        result.add_value_context(*program, context, state)?;
                    }
                    collect(source, state, result)?;
                }
                _ => {}
            }
            Ok(())
        }
        for candidate in &package.candidates {
            for role in &candidate.roles {
                collect(role, &package.state, &mut result)?;
            }
            match &candidate.recipe {
                CandidateRecipe::SemanticInputs { inputs, .. }
                | CandidateRecipe::SemanticBranch { inputs, .. } => {
                    for input in inputs {
                        collect(input, &package.state, &mut result)?;
                    }
                }
                CandidateRecipe::SemanticSequence { stages } => {
                    for stage in stages {
                        for input in &stage.inputs {
                            collect(input, &package.state, &mut result)?;
                        }
                    }
                }
                _ => {}
            }
        }
        let mask_start = PATHS_OFFSET
            + result
                .paths
                .values()
                .map(|(_, bytes)| bytes.len())
                .sum::<usize>();
        for (entries, offset) in &mut result.list_masks {
            *offset = long(mask_start + result.list_mask_bytes.len())?;
            for &(name, bits) in entries {
                push_word(&mut result.list_mask_bytes, name);
                push_word(&mut result.list_mask_bytes, u16::from(bits));
            }
        }
        Ok(result)
    }

    fn add_value_context(
        &mut self,
        name: u16,
        context: &'a ValueProgramContext<String>,
        state: &NumericStatePlan,
    ) -> Result<(), String> {
        let key = (name, Some(context));
        if self.values.contains_key(&key) {
            return Ok(());
        }
        let context_index = match context {
            ValueProgramContext::Position => 1,
            ValueProgramContext::Symbol => u16::MAX,
            ValueProgramContext::State(key) => {
                state.key_index(key).ok_or_else(|| {
                    format!("binary-source value program state key '{key}' unknown")
                })? + 2
            }
        };
        let base = *self
            .values
            .get(&(name, None))
            .ok_or("binary-source contextual value program unknown")?;
        let id = self.add(PROGRAM_VALUE, self.rows[usize::from(base)].bytes)?;
        self.rows[usize::from(id)].context = context_index;
        self.rows[usize::from(id)].payload_row = Some(base);
        self.values.insert(key, id);
        Ok(())
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct DictionaryRoleFlags(u8);

impl DictionaryRoleFlags {
    // Identity is contextual for statement heads and configured directive operands.
    const CONTEXTUAL: Self = Self(0);
    // Package-owned registers and named operand roles have numeric identities.
    const REGISTER_OR_NAMED: Self = Self(1);
    // Member markers retain identity only after a non-head dot.
    const MEMBER: Self = Self(2);
    // Exact STVM spellings retain their identity only in state directive operands.
    const STATE_ARGUMENT: Self = Self(4);
    // Core call names retain identity only before a call argument list.
    const BUILTIN: Self = Self(8);
    // Shared PRVM decides when a word is an assignment operator.
    const ASSIGNMENT_WORD: Self = Self(16);
    const CPU_ARGUMENT: Self = Self(32);
    // A named role without a register row binds lexically until its consumer proves it.
    const LEXICAL_NAMED: Self = Self(64);
    // Operand callees bind only between a dot and an argument list. Unlike
    // core builtins they do not grant any expression evaluator operation.
    const OPERAND_CALL: Self = Self(128);
}

#[derive(Clone, Copy, Debug)]
struct DictionaryBinding {
    id: u16,
    qualifier: u8,
    roles: DictionaryRoleFlags,
}

/// A BS54 block and its complete acquisition-owned name identities.
/// The name index is the existing wire identity; spellings retain interner order.
pub(crate) struct PreparedPackage {
    pub(crate) bytes: Vec<u8>,
    pub(crate) names: Vec<String>,
}

/// Prepare a self-contained BS54 block for one resolved package hierarchy.
/// Offsets and lengths are big-endian and relative to the block start.
/// Unsupported candidate recipes remain explicit rows, never silent omissions.
pub fn prepare_package(
    core: &RuntimeModelCore,
    resolved: &ResolvedHierarchy,
) -> Result<Vec<u8>, String> {
    let prepared = prepare_package_with_names(core, resolved)?;
    drop(prepared.names);
    Ok(prepared.bytes)
}

/// Retain the package-owned names plus the directive, policy, CPU and builtin
/// identities appended by acquisition preparation. No identities are recovered
/// from dictionary witnesses, and exposing them does not change BS54 bytes.
pub(crate) fn prepare_package_with_names(
    core: &RuntimeModelCore,
    resolved: &ResolvedHierarchy,
) -> Result<PreparedPackage, String> {
    let target = package_target(resolved)?;
    prepare_numeric_package(
        core,
        resolved,
        BinarySourcePackage::prepare(core, resolved)?,
        None,
        target,
    )
}

/// Lower a package into the catalog name domain without allocating additional identities.
pub(crate) fn prepare_package_with_name_seed(
    core: &RuntimeModelCore,
    resolved: &ResolvedHierarchy,
    seed: &[String],
    cpu_aliases: &BTreeMap<String, String>,
) -> Result<PreparedPackage, String> {
    let target = package_target(resolved)?;
    let package = BinarySourcePackage::prepare_with_name_seed(core, resolved, seed)?;
    let prepared = prepare_numeric_package(core, resolved, package, Some(cpu_aliases), target)?;
    if prepared.names != seed {
        return Err("acquisition name seed is missing an acquisition identity".into());
    }
    Ok(prepared)
}

fn package_target(resolved: &ResolvedHierarchy) -> Result<String, String> {
    let target = format!("{}--{}", resolved.cpu_id, resolved.dialect_id);
    if resolved.cpu_id.is_empty()
        || resolved.dialect_id.is_empty()
        || target.len() > 26
        || !target
            .bytes()
            .all(|byte| byte.is_ascii_alphanumeric() || matches!(byte, b'_' | b'-'))
    {
        return Err(format!(
            "runtime package target key {target:?} must use nonempty CPU and dialect identifiers containing only ASCII letters, digits, '_' or '-' and fit within 26 bytes"
        ));
    }
    Ok(target)
}

fn prepare_numeric_package(
    core: &RuntimeModelCore,
    resolved: &ResolvedHierarchy,
    package: BinarySourcePackage,
    catalog_aliases: Option<&BTreeMap<String, String>>,
    target: String,
) -> Result<PreparedPackage, String> {
    let operand_source_rows = types::operand_surface::validate_plan(
        &package.operand_source_plan,
        package.names.len(),
        package.qualifiers.len(),
    )
    .map_err(|error| error.to_string())?;
    let mut names = package.names.clone();
    let acquire_name = |names: &mut Vec<String>, value: &str| {
        if catalog_aliases.is_some() && !names.iter().any(|name| name.eq_ignore_ascii_case(value)) {
            return Err(format!(
                "acquisition name seed is missing an acquisition identity: {value}"
            ));
        }
        intern(names, value)
    };
    let mut dictionary = BTreeMap::new();
    for alias in &package.aliases {
        let mut spelling = name(&names, alias.spelling)?.to_string();
        if let Some(q) = alias.spelling_qualifier {
            spelling.push('.');
            spelling.push_str(
                package
                    .qualifiers
                    .get(usize::from(q))
                    .ok_or("invalid spelling qualifier")?,
            );
        }
        bind(
            &mut dictionary,
            spelling,
            alias.mnemonic,
            qualifier(alias.qualifier)?,
            DictionaryRoleFlags::CONTEXTUAL,
        )?;
    }
    // The alias table does not enumerate every canonical qualified spelling
    // (for example, bsr.w). Exact source-form selectors also need their existing
    // numeric qualifier to survive acquisition. Explicit aliases retain precedence.
    let qualified_heads = package
        .candidates
        .iter()
        .map(|row| (row.mnemonic, row.qualifier))
        .chain(
            operand_source_rows
                .iter()
                .map(|row| (row.mnemonic, row.qualifier.checked_sub(1))),
        );
    for (mnemonic, qualifier_id) in qualified_heads {
        let Some(q) = qualifier_id else {
            continue;
        };
        let mut spelling = name(&names, mnemonic)?.to_string();
        spelling.push('.');
        spelling.push_str(
            package
                .qualifiers
                .get(usize::from(q))
                .ok_or("invalid qualified-head qualifier")?,
        );
        if !dictionary.contains_key(&spelling.to_ascii_lowercase()) {
            bind(
                &mut dictionary,
                spelling,
                mnemonic,
                qualifier(Some(q))?,
                DictionaryRoleFlags::CONTEXTUAL,
            )?;
        }
    }
    let mut qualified_classes = BTreeSet::new();
    for candidate in &package.candidates {
        for role in &candidate.roles {
            collect_qualified_classes(role, &mut qualified_classes);
        }
        match &candidate.recipe {
            CandidateRecipe::SemanticInputs { inputs, .. }
            | CandidateRecipe::SemanticBranch { inputs, .. } => {
                for input in inputs {
                    collect_qualified_classes(input, &mut qualified_classes);
                }
            }
            CandidateRecipe::SemanticSequence { stages } => {
                for stage in stages {
                    for input in &stage.inputs {
                        collect_qualified_classes(input, &mut qualified_classes);
                    }
                }
            }
            _ => {}
        }
    }
    let mut registers = BTreeMap::new();
    for row in &package.registers {
        registers.entry(row.name).or_insert((row.class, row.index));
        bind(
            &mut dictionary,
            name(&names, row.name)?.into(),
            row.name,
            0,
            DictionaryRoleFlags::REGISTER_OR_NAMED,
        )?;
        for (class, qualifier_name) in &qualified_classes {
            if row.class != *class {
                continue;
            }
            let suffix = name(&names, *qualifier_name)?;
            let Some(index) = package
                .qualifiers
                .iter()
                .position(|value| value.eq_ignore_ascii_case(suffix))
            else {
                continue;
            };
            bind(
                &mut dictionary,
                format!("{}.{suffix}", name(&names, row.name)?),
                row.name,
                qualifier(Some(u8::try_from(index).map_err(|_| "qualifier overflow")?))?,
                DictionaryRoleFlags::REGISTER_OR_NAMED,
            )?;
        }
    }
    for row in &package.candidates {
        for role in &row.roles {
            bind_member(role, &names, &mut dictionary)?;
        }
        if let CandidateRecipe::SemanticSequence { stages } = &row.recipe {
            for stage in stages {
                for input in &stage.inputs {
                    bind_member(input, &names, &mut dictionary)?;
                }
            }
        }
        if let CandidateRecipe::SemanticInputs { inputs, .. }
        | CandidateRecipe::SemanticBranch { inputs, .. } = &row.recipe
        {
            for input in inputs {
                bind_member(input, &names, &mut dictionary)?;
            }
        }
    }
    for member in &package.member_bindings {
        bind(
            &mut dictionary,
            name(&names, member.field)?.into(),
            member.field,
            0,
            DictionaryRoleFlags::MEMBER,
        )?;
    }
    let mut directive_ids = Vec::new();
    for directive in [
        "cpu", "org", "byte", "word", "long", "end", "align", "res", "for", "endfor", "ds",
        "error", "warning",
    ] {
        let id = acquire_name(&mut names, directive)?;
        bind(
            &mut dictionary,
            directive.into(),
            id,
            0,
            DictionaryRoleFlags::CONTEXTUAL,
        )?;
        directive_ids.push(id);
    }
    let mut while_heads = [0; 4];
    for (head, spelling) in while_heads
        .iter_mut()
        .zip(["while", "endwhile", "bfor", "bwhile"])
    {
        *head = acquire_name(&mut names, spelling)?;
        bind(
            &mut dictionary,
            spelling.into(),
            *head,
            0,
            DictionaryRoleFlags::CONTEXTUAL,
        )?;
    }
    let mut branch_heads = [0; package::package::PACKED_BRANCH_HEAD_COUNT];
    for (head, spelling) in branch_heads.iter_mut().zip([
        "if", "elseif", "else", "endif", "match", "case", "default", "endmatch", "guard",
        "endguard",
    ]) {
        *head = acquire_name(&mut names, spelling)?;
        bind(
            &mut dictionary,
            spelling.into(),
            *head,
            0,
            DictionaryRoleFlags::CONTEXTUAL,
        )?;
    }
    let mut text_heads = [0; package::package::PACKED_TEXT_HEAD_COUNT];
    for (head, spelling) in text_heads.iter_mut().zip([
        "enc",
        "encoding",
        "encode",
        "endencode",
        "cdef",
        "tdef",
        "edef",
        "text",
        "null",
        "ptext",
    ]) {
        *head = acquire_name(&mut names, spelling)?;
        bind(
            &mut dictionary,
            spelling.into(),
            *head,
            0,
            DictionaryRoleFlags::CONTEXTUAL,
        )?;
    }
    let in_name = acquire_name(&mut names, "in")?;
    bind(
        &mut dictionary,
        "in".into(),
        in_name,
        0,
        DictionaryRoleFlags::CONTEXTUAL,
    )?;
    let repeat_name = acquire_name(&mut names, "x")?;
    bind(
        &mut dictionary,
        "x".into(),
        repeat_name,
        0,
        DictionaryRoleFlags::ASSIGNMENT_WORD,
    )?;
    let mut declaration_heads = [0; 3];
    for (head, spelling) in declaration_heads.iter_mut().zip(["const", "var", "set"]) {
        *head = acquire_name(&mut names, spelling)?;
        bind(
            &mut dictionary,
            spelling.into(),
            *head,
            0,
            DictionaryRoleFlags::CONTEXTUAL,
        )?;
    }
    let emit_id = acquire_name(&mut names, "emit")?;
    bind(
        &mut dictionary,
        "emit".into(),
        emit_id,
        0,
        DictionaryRoleFlags::CONTEXTUAL,
    )?;
    let fill_id = acquire_name(&mut names, "fill")?;
    bind(
        &mut dictionary,
        "fill".into(),
        fill_id,
        0,
        DictionaryRoleFlags::CONTEXTUAL,
    )?;
    let file_id = acquire_name(&mut names, "incbin")?;
    bind(
        &mut dictionary,
        "incbin".into(),
        file_id,
        0,
        DictionaryRoleFlags::CONTEXTUAL,
    )?;
    let source_file_id = acquire_name(&mut names, "include")?;
    bind(
        &mut dictionary,
        "include".into(),
        source_file_id,
        0,
        DictionaryRoleFlags::CONTEXTUAL,
    )?;
    let cpu_id = acquire_name(&mut names, &resolved.cpu_id)?;
    bind(
        &mut dictionary,
        resolved.cpu_id.to_ascii_lowercase(),
        cpu_id,
        0,
        DictionaryRoleFlags::CONTEXTUAL,
    )?;
    let mut active_cpu_aliases =
        BTreeMap::from([(resolved.cpu_id.clone(), resolved.cpu_id.clone())]);
    for (spelling, _, _) in core.supported_cpus() {
        if core
            .canonical_cpu_id_for_input(&spelling)
            .is_some_and(|id| id.eq_ignore_ascii_case(&resolved.cpu_id))
        {
            bind(
                &mut dictionary,
                spelling.clone(),
                cpu_id,
                0,
                DictionaryRoleFlags::CONTEXTUAL,
            )?;
            active_cpu_aliases.insert(spelling, resolved.cpu_id.clone());
        }
    }
    let mut cpu_argument_dictionary = BTreeMap::new();
    let cpu_aliases = catalog_aliases.unwrap_or(&active_cpu_aliases);
    for (spelling, canonical) in cpu_aliases {
        let id = acquire_name(&mut names, canonical)?;
        bind(
            &mut cpu_argument_dictionary,
            spelling.clone(),
            id,
            0,
            DictionaryRoleFlags::CPU_ARGUMENT,
        )?;
    }
    let metadata_plan =
        binary_metadata_package::metadata_program(core, &resolved.cpu_id, |spelling| {
            // Keep dictionary and interner ownership in package acquisition. The
            // metadata helper asks for heads in the established acquisition order.
            if let Some(binding) = dictionary.get(spelling) {
                if binding.qualifier != 0 {
                    return Err(format!("qualified metadata head {spelling}"));
                }
                Ok(binding.id)
            } else {
                let head = acquire_name(&mut names, spelling)?;
                bind(
                    &mut dictionary,
                    spelling.into(),
                    head,
                    0,
                    DictionaryRoleFlags::CONTEXTUAL,
                )?;
                Ok(head)
            }
        })?;
    vm::packed_metadata_vm::validate_program(&metadata_plan)
        .map_err(|error| format!("invalid acquired metadata program: {}", error.message))?;
    let mut statement_heads = [0; 2];
    for (slot, spelling) in statement_heads
        .iter_mut()
        .zip(package::statement_program::HEAD_SPELLINGS)
    {
        *slot = acquire_name(&mut names, spelling)?;
        bind(
            &mut dictionary,
            spelling.into(),
            *slot,
            0,
            DictionaryRoleFlags::CONTEXTUAL,
        )?;
    }
    // State operands use a separate lexical context so CPU aliases cannot widen
    // the exact package-owned state argument vocabulary.
    let mut state_argument_dictionary = BTreeMap::new();
    for directive in &package.state.directives {
        bind(
            &mut dictionary,
            name(&names, directive.head)?.to_string(),
            directive.head,
            0,
            DictionaryRoleFlags::CONTEXTUAL,
        )?;
        for option in &directive.options {
            for &id in option
                .names
                .iter()
                .chain(option.rules.iter().flat_map(|rule| &rule.names))
            {
                bind(
                    &mut state_argument_dictionary,
                    name(&names, id)?.to_string(),
                    id,
                    0,
                    DictionaryRoleFlags::STATE_ARGUMENT,
                )?;
            }
        }
    }
    for row in &operand_source_rows {
        if row.qualifier != 0
            && !dictionary
                .values()
                .any(|binding| binding.qualifier == row.qualifier)
        {
            return Err(
                "operand source qualifier is unreachable in the acquisition dictionary".into(),
            );
        }
    }
    let properties = core
        .cpu_execution_properties(&resolved.cpu_id)
        .map_err(|e| e.to_string())?
        .ok_or("binary-source package requires explicit CPU execution properties")?;
    let tokenizer = core
        .tokenizer_vm_program_for_resolved(resolved)
        .ok_or("binary-source package has no tokenizer")?;
    if tokenizer.opcode_version != 1 {
        return Err("binary-source tokenizer opcode version unsupported".into());
    }
    let programs = Programs::prepare(&package)?;
    let mut candidates = package.candidates.clone();
    let mut implied = BTreeSet::new();
    for table in &package.table_programs {
        if name(&names, table.mode)? != "implied"
            || !implied.insert((table.mnemonic, table.qualifier, table.mode))
        {
            continue;
        }
        if candidates.iter().any(|row| {
            row.mnemonic == table.mnemonic
                && row.qualifier == table.qualifier
                && row.mode == table.mode
        }) {
            continue;
        }
        let shape = acquire_name(&mut names, "implied")?;
        candidates.push(NumericCandidate {
            state_guard: 0,
            mnemonic: table.mnemonic,
            qualifier: table.qualifier,
            shape,
            mode: table.mode,
            owner_rank: table.owner_rank,
            priority: 0,
            width_rank: 0,
            unstable_widen: false,
            member_excluded: 0,
            known_name_excluded: Vec::new(),
            roles: Vec::new(),
            value_diagnostics: None,
            structural_diagnostic: None,
            recipe: CandidateRecipe::None,
        });
    }
    let builtin_len = acquire_name(&mut names, "len")?;
    bind(
        &mut dictionary,
        "len".into(),
        builtin_len,
        0,
        DictionaryRoleFlags::BUILTIN,
    )?;
    let builtin_split = acquire_name(&mut names, "split")?;
    bind(
        &mut dictionary,
        "split".into(),
        builtin_split,
        0,
        DictionaryRoleFlags::BUILTIN,
    )?;
    let total_names = word(names.len())?;
    candidates.sort_by_key(|row| {
        (
            row.owner_rank,
            row.mnemonic,
            row.qualifier,
            (row.structural_diagnostic.is_some(), row.shape),
            row.priority,
            row.width_rank,
            row.mode,
        )
    });
    let mut out = vec![0; PATHS_OFFSET];
    out[..4].copy_from_slice(b"BS54");
    set_word(&mut out, 192, builtin_len);
    set_word(&mut out, BUILTIN_SPLIT_NAME, builtin_split);
    set_word(&mut out, 194, fill_id);
    // Structural policies come from canonical projections, never CPU identities.
    let retain_indirect = package
        .candidates
        .iter()
        .any(|candidate| match &candidate.recipe {
            CandidateRecipe::SemanticInputs { inputs, .. }
            | CandidateRecipe::SemanticBranch { inputs, .. } => {
                inputs.iter().any(preserves_indirect)
            }
            CandidateRecipe::SemanticSequence { stages } => stages
                .iter()
                .any(|stage| stage.inputs.iter().any(preserves_indirect)),
            _ => false,
        });
    set_word(
        &mut out,
        114,
        u16::from(retain_indirect)
            | if let Some(class) = programs.absolute_class {
                ((class + 1) << 8) | 16
            } else {
                0
            }
            | if programs.paths.is_empty() { 0 } else { 2 }
            | if programs.list_masks.is_empty() { 0 } else { 8 }
            | if programs.default_scalar { 32 } else { 0 }
            | if programs.paths.keys().any(|path| {
                path.iter()
                    .any(|step| matches!(step, ExpressionPathOperation::AdditiveChild { .. }))
            }) {
                4
            } else {
                0
            },
    );
    let mut paths = programs.paths.values().collect::<Vec<_>>();
    paths.sort_by_key(|(offset, _)| *offset);
    for (_, bytes) in paths {
        out.extend_from_slice(bytes);
    }
    out.extend_from_slice(&programs.list_mask_bytes);
    let rows_offset = out.len();
    reserve(&mut out, candidates.len(), ROW)?;
    let registers_offset = out.len();
    for (name, (class, index)) in &registers {
        for value in [*name, *class, *index] {
            push_word(&mut out, value);
        }
    }
    let programs_offset = out.len();
    reserve(&mut out, programs.rows.len(), PROGRAM_BYTES)?;
    let mut exclusions = BTreeMap::new();
    let mut projection_arrays = ProjectionArrays::default();
    for (index, candidate) in candidates.iter().enumerate() {
        let row = rows_offset + index * ROW;
        if let Some(rejection) = &candidate.structural_diagnostic {
            write_structural_diagnostic(
                &mut out,
                row,
                candidate,
                rejection,
                &programs,
                &mut projection_arrays,
            )?;
        } else {
            write_candidate(
                &mut out,
                row,
                candidate,
                &names,
                &programs,
                &mut projection_arrays,
            )?;
        }
        // This runtime has at most three operands. Predicates on other operands
        // cannot disprove a candidate here and remain unsupported barriers.
        let supported_exclusions: Vec<_> = candidate
            .known_name_excluded
            .iter()
            .copied()
            .filter(|(operand, _)| *operand < 3)
            .collect();
        if !supported_exclusions.is_empty() {
            let offset = if let Some(offset) = exclusions.get(&supported_exclusions) {
                *offset
            } else {
                let offset = long(out.len())?;
                push_word(&mut out, word(supported_exclusions.len())?);
                for (operand, name) in &supported_exclusions {
                    push_word(&mut out, u16::from(*operand));
                    push_word(&mut out, *name);
                }
                exclusions.insert(supported_exclusions, offset);
                offset
            };
            set_long(&mut out, rows_offset + index * ROW + 24, offset);
        }
    }
    let diagnostic_pool = out.len();
    let mut diagnostic_records = BTreeMap::new();
    let unknown_mnemonic_code = format!(
        "{}{}",
        package::UNKNOWN_MNEMONIC_DIAGNOSTIC_PREFIX,
        resolved.family_id,
    );
    if core.has_declared_diagnostic_code(&unknown_mnemonic_code)
        || candidates
            .iter()
            .any(|row| row.value_diagnostics.is_some() || row.structural_diagnostic.is_some())
    {
        push_word(&mut out, 0); // optional unknown mnemonic template
    }
    if core.has_declared_diagnostic_code(&unknown_mnemonic_code) {
        let message = core.diag_message(&unknown_mnemonic_code, "", &[]);
        let (head, tail) = split_diagnostic(&message, "{source_mnemonic}", &unknown_mnemonic_code)?;
        let offset = append_diagnostic(
            &mut out,
            diagnostic_pool,
            &mut diagnostic_records,
            [head, tail, "", ""],
        )?;
        set_word(&mut out, diagnostic_pool, offset);
    }
    for (index, candidate) in candidates.iter().enumerate() {
        if candidate.value_diagnostics.is_none() && candidate.structural_diagnostic.is_none() {
            continue;
        }
        let mnemonic = name(&names, candidate.mnemonic)?.to_ascii_lowercase();
        let offset = if let Some((range, alignment)) = &candidate.value_diagnostics {
            let range_message = core.diag_message(range, "", &[("mnemonic", &mnemonic)]);
            let (range_head, range_tail) = split_diagnostic(&range_message, "{value}", range)?;
            let alignment_message = alignment
                .as_ref()
                .map(|code| core.diag_message(code, "", &[("mnemonic", &mnemonic)]));
            let (align_head, align_tail) = alignment_message
                .as_deref()
                .zip(alignment.as_deref())
                .map(|(message, code)| split_diagnostic(message, "{value}", code))
                .transpose()?
                .unwrap_or_default();
            append_diagnostic(
                &mut out,
                diagnostic_pool,
                &mut diagnostic_records,
                [range_head, range_tail, align_head, align_tail],
            )?
        } else {
            let rejection = candidate.structural_diagnostic.as_ref().unwrap();
            let message = core.diag_message(&rejection.code, "", &[("source_mnemonic", &mnemonic)]);
            let (head, tail) = if rejection.syntax.is_some_and(|(_, capture)| capture) {
                split_diagnostic(&message, "{register}", &rejection.code)?
            } else {
                if !diagnostic_literal(&message) || message.is_empty() {
                    return Err(format!(
                        "invalid native structural diagnostic '{}'",
                        rejection.code
                    ));
                }
                (message.as_str(), "")
            };
            append_diagnostic(
                &mut out,
                diagnostic_pool,
                &mut diagnostic_records,
                [head, tail, "", ""],
            )?
        };
        set_word(&mut out, rows_offset + index * ROW + ROW_DIAGNOSTIC, offset);
    }
    if !diagnostic_records.is_empty() {
        set_long(&mut out, DIAGNOSTIC_POOL, long(diagnostic_pool)?);
        align(&mut out);
    }
    let mut program_offsets = Vec::with_capacity(programs.rows.len());
    for (index, program) in programs.rows.iter().enumerate() {
        let offset = if let Some(payload_row) = program.payload_row {
            program_offsets[usize::from(payload_row)]
        } else {
            let offset = long(out.len())?;
            out.extend_from_slice(program.bytes);
            align(&mut out);
            offset
        };
        program_offsets.push(offset);
        let row = programs_offset + index * PROGRAM_BYTES;
        set_word(&mut out, row, program.kind);
        set_word(&mut out, row + PROGRAM_CONTEXT, program.context);
        set_long(&mut out, row + PROGRAM_OFFSET, offset);
        set_long(&mut out, row + PROGRAM_LENGTH, long(program.bytes.len())?);
    }
    align(&mut out);
    let target_offset = out.len();
    out.extend_from_slice(target.as_bytes());
    align(&mut out);
    let data_offset = out.len();
    let word_bytes = word(properties.word_size_bytes as usize)?;
    if word_bytes == 0 {
        return Err("binary-source word size must be positive".into());
    }
    let data_plan = packed_data_program(
        emit_id,
        fill_id,
        directive_ids[2],
        directive_ids[3],
        directive_ids[4],
        word_bytes,
    );
    out.extend_from_slice(&data_plan);
    align(&mut out);
    let member_bindings_offset = out.len();
    for member in &package.member_bindings {
        push_word(&mut out, member.mnemonic);
        out.extend_from_slice(&[qualifier(member.qualifier)?, member.operand]);
        push_word(&mut out, member.field);
        push_word(&mut out, 0);
    }
    let head_policy_offset = out.len();
    let head_policy = inline_head_policy_program();
    out.extend_from_slice(&head_policy);
    align(&mut out);
    let loop_plan_offset = out.len();
    let loop_plan = packed_loop_program(
        directive_ids[8],
        in_name,
        directive_ids[9],
        while_heads[0],
        while_heads[1],
        while_heads[2],
        while_heads[3],
    );
    out.extend_from_slice(&loop_plan);
    align(&mut out);
    let branch_plan_offset = out.len();
    let branch_plan = packed_branch_program(branch_heads);
    out.extend_from_slice(&branch_plan);
    align(&mut out);
    let text_plan_offset = out.len();
    let text_plan = packed_text_program(text_heads);
    out.extend_from_slice(&text_plan);
    align(&mut out);
    let declaration_plan_offset = out.len();
    let declaration_plan = packed_declaration_program(declaration_heads, repeat_name);
    out.extend_from_slice(&declaration_plan);
    align(&mut out);
    align(&mut out);
    let state_offset = if package.state.defaults.is_empty() {
        0
    } else {
        out.len()
    };
    let state_plan = if package.state.defaults.is_empty() {
        Vec::new()
    } else {
        write_state_plan(&package.state)?
    };
    out.extend_from_slice(&state_plan);
    align(&mut out);
    let expression_offset = out.len();
    let expression_plan = vm::vm_opcore::expression_parser_program();
    if expression_plan.is_empty() || expression_plan.len() > 65535 {
        return Err("binary-source expression program length unsupported".into());
    }
    out.extend_from_slice(expression_plan);
    align(&mut out);
    let operand_source_offset = out.len();
    out.extend_from_slice(&package.operand_source_plan);
    align(&mut out);
    let runtime_bytes = long(out.len())?;
    let dictionary_offset = out.len();
    let dictionary_count =
        long(dictionary.len() + state_argument_dictionary.len() + cpu_argument_dictionary.len())?;
    if dictionary_count > DICTIONARY_LIMIT {
        return Err("binary-source package dictionary exceeds the native limit".into());
    }
    for (spelling, binding) in dictionary
        .iter()
        .chain(state_argument_dictionary.iter())
        .chain(cpu_argument_dictionary.iter())
    {
        push_word(&mut out, word(spelling.len())?);
        push_word(&mut out, binding.id);
        let mut roles = binding.roles.0;
        // Absolute projections may use a lexical name with a register
        // spelling. Preparation proves the register facet for register roles.
        if roles & DictionaryRoleFlags::REGISTER_OR_NAMED.0 != 0
            && (programs.absolute_class.is_some() || !registers.contains_key(&binding.id))
        {
            roles |= DictionaryRoleFlags::LEXICAL_NAMED.0;
        }
        out.extend_from_slice(&[binding.qualifier, roles]);
        out.extend_from_slice(spelling.as_bytes());
        align(&mut out);
    }
    let tokenizer_offset = out.len();
    let state_count = word(tokenizer.state_entry_offsets.len())?;
    if state_count == 0
        || tokenizer.start_state >= state_count
        || tokenizer
            .state_entry_offsets
            .iter()
            .any(|offset| *offset as usize >= tokenizer.program.len())
    {
        return Err("binary-source tokenizer state table is invalid".into());
    }
    push_word(&mut out, tokenizer.start_state);
    push_word(&mut out, state_count);
    // Capsule encoding keeps zero as the historical/default lowercase policy.
    let case_rule = match core.token_policy_for_resolved(resolved).case_rule {
        package::TokenCaseRule::AsciiLower => 0,
        package::TokenCaseRule::Preserve => 1,
        package::TokenCaseRule::AsciiUpper => 2,
    };
    push_word(&mut out, case_rule);
    out.extend_from_slice(&tokenizer.limits.max_steps_per_line.to_be_bytes());
    for offset in &tokenizer.state_entry_offsets {
        out.extend_from_slice(&offset.to_be_bytes());
    }
    out.extend_from_slice(&tokenizer.program);
    let tokenizer_length = out.len() - tokenizer_offset;
    align(&mut out);
    let macro_call_offset = out.len();
    let macro_call = macro_descriptor_program(false);
    out.extend_from_slice(&macro_call);
    let macro_call_length = macro_call.len();
    align(&mut out);
    let macro_header_offset = out.len();
    let macro_header = macro_descriptor_program(true);
    out.extend_from_slice(&macro_header);
    let macro_header_length = macro_header.len();
    align(&mut out);
    let macro_fragment_offset = out.len();
    let macro_fragment = macro_fragment_program();
    out.extend_from_slice(&macro_fragment);
    let macro_fragment_length = macro_fragment.len();
    align(&mut out);
    let file_offset = out.len();
    let file_plan = packed_file_program(&[
        (file_id, package::package::FILE_ACTION_BINARY),
        (source_file_id, package::package::FILE_ACTION_SOURCE),
    ]);
    out.extend_from_slice(&file_plan);
    align(&mut out);
    let metadata_offset = out.len();
    out.extend_from_slice(&metadata_plan);
    align(&mut out);
    let statement_compile_offset = out.len();
    let statement_compile = package::statement_program::compile_program();
    out.extend_from_slice(&statement_compile);
    align(&mut out);
    let statement_match_offset = out.len();
    let statement_match = package::statement_program::match_program();
    out.extend_from_slice(&statement_match);
    align(&mut out);
    let statement_head_offset = out.len();
    let statement_head = package::statement_program::head_program(statement_heads);
    out.extend_from_slice(&statement_head);
    align(&mut out);
    let total = long(out.len())?;
    for (offset, value) in [
        (4, total),
        (176, long(state_offset)?),
        (180, long(state_plan.len())?),
        (184, long(expression_offset)?),
        (188, long(expression_plan.len())?),
        (144, long(member_bindings_offset)?),
        (148, long(package.member_bindings.len())?),
        (164, long(declaration_plan_offset)?),
        (168, long(declaration_plan.len())?),
        (152, long(head_policy_offset)?),
        (156, long(head_policy.len())?),
        (8, long(dictionary_offset)?),
        (DICTIONARY_COUNT, dictionary_count),
        (DICTIONARY_CAPACITY, dictionary_count),
        (16, long(rows_offset)?),
        (20, long(candidates.len())?),
        (24, long(registers_offset)?),
        (28, long(registers.len())?),
        (32, long(programs_offset)?),
        (36, long(programs.rows.len())?),
        (40, long(tokenizer_offset)?),
        (44, long(tokenizer_length)?),
        (68, properties.max_program_address),
        (72, runtime_bytes),
        (80, long(macro_call_offset)?),
        (84, long(macro_call_length)?),
        (88, long(macro_header_offset)?),
        (92, long(macro_header_length)?),
        (100, long(macro_fragment_offset)?),
        (104, long(macro_fragment_length)?),
        (108, long(target_offset)?),
        (116, long(file_offset)?),
        (120, long(file_plan.len())?),
        (128, long(data_offset)?),
        (132, long(data_plan.len())?),
        (136, long(metadata_offset)?),
        (140, long(metadata_plan.len())?),
        (196, long(loop_plan_offset)?),
        (200, long(loop_plan.len())?),
        (BRANCH_PLAN, long(branch_plan_offset)?),
        (BRANCH_PLAN_BYTES, long(branch_plan.len())?),
        (TEXT_PLAN, long(text_plan_offset)?),
        (TEXT_PLAN_BYTES, long(text_plan.len())?),
        (STATEMENT_COMPILE, long(statement_compile_offset)?),
        (STATEMENT_COMPILE_BYTES, long(statement_compile.len())?),
        (STATEMENT_MATCH, long(statement_match_offset)?),
        (STATEMENT_MATCH_BYTES, long(statement_match.len())?),
        (STATEMENT_HEAD, long(statement_head_offset)?),
        (STATEMENT_HEAD_BYTES, long(statement_head.len())?),
        (OPERAND_SOURCE_PLAN, long(operand_source_offset)?),
        (
            OPERAND_SOURCE_BYTES,
            long(package.operand_source_plan.len())?,
        ),
    ] {
        set_long(&mut out, offset, value);
    }
    for (index, id) in directive_ids.iter().enumerate() {
        let offset = match index {
            0..=5 => 48 + index * 2,
            6..=7 => 76 + (index - 6) * 2,
            8 => 66,
            9 => 98,
            10 => DS_DIRECTIVE,
            11 => ERROR_DIRECTIVE,
            12 => WARNING_DIRECTIVE,
            _ => unreachable!(),
        };
        set_word(&mut out, offset, *id);
    }
    set_word(&mut out, 124, emit_id);
    set_word(&mut out, 126, word_bytes);
    set_word(&mut out, 60, cpu_id);
    set_word(&mut out, 62, total_names);
    out[NAME_DOMAIN..NAME_DOMAIN + 8].copy_from_slice(&name_domain(&names).to_be_bytes());
    set_word(&mut out, 64, u16::from(properties.data_little_endian));
    set_word(&mut out, 112, word(target.len())?);
    Ok(PreparedPackage { bytes: out, names })
}

/// Stamp the common dictionary bound before emitting any package in the catalog.
pub(crate) fn set_catalog_dictionary_capacity(packages: &mut [Vec<u8>]) {
    let capacity = packages
        .iter()
        .map(|bytes| {
            u32::from_be_bytes(
                bytes[DICTIONARY_COUNT..DICTIONARY_COUNT + 4]
                    .try_into()
                    .unwrap(),
            )
        })
        .max()
        .unwrap_or(0);
    for bytes in packages {
        set_long(bytes, DICTIONARY_CAPACITY, capacity);
    }
}

fn name_domain(names: &[String]) -> u64 {
    // FNV-1a over ordered, length-framed names. Reserve zero for invalid headers.
    let mut hash = 0xcbf29ce484222325u64;
    for name in names {
        for byte in (name.len() as u64)
            .to_be_bytes()
            .into_iter()
            .chain(name.bytes())
        {
            hash = (hash ^ u64::from(byte)).wrapping_mul(0x100000001b3);
        }
    }
    hash.max(1)
}

fn diagnostic_literal(part: &str) -> bool {
    !part.contains(['{', '}', '\r', '\n', '\0'])
}

fn split_diagnostic<'a>(
    message: &'a str,
    placeholder: &str,
    code: &str,
) -> Result<(&'a str, &'a str), String> {
    message
        .split_once(placeholder)
        .filter(|(head, tail)| {
            !(head.is_empty() && tail.is_empty())
                && diagnostic_literal(head)
                && diagnostic_literal(tail)
        })
        .ok_or_else(|| format!("invalid native diagnostic template '{code}'"))
}

fn append_diagnostic(
    out: &mut Vec<u8>,
    pool: usize,
    interned: &mut BTreeMap<Vec<u8>, u16>,
    parts: [&str; 4],
) -> Result<u16, String> {
    let mut record = parts
        .iter()
        .map(|part| {
            u8::try_from(part.len()).map_err(|_| "native diagnostic part exceeds 255 bytes")
        })
        .collect::<Result<Vec<_>, _>>()?;
    for part in parts {
        record.extend_from_slice(part.as_bytes());
    }
    if let Some(&offset) = interned.get(&record) {
        return Ok(offset);
    }
    let offset = word(out.len() - pool + 1)?;
    out.extend_from_slice(&record);
    interned.insert(record, offset);
    Ok(offset)
}

/// A diagnostic-only row uses the existing projection wire for structural
/// guards, with arity and the optional syntax test in otherwise idle fields.
fn write_structural_diagnostic(
    out: &mut Vec<u8>,
    row: usize,
    candidate: &NumericCandidate,
    rejection: &NumericStructuralDiagnostic,
    programs: &Programs<'_>,
    arrays: &mut ProjectionArrays,
) -> Result<(), String> {
    use package::StructuralDiagnosticOperand::*;
    let syntax = match rejection.syntax {
        None => MISSING,
        Some((path, capture)) => {
            let (operand, path) = match path {
                Direct(operand) => (operand, 0),
                Indirect(operand) => (operand, 1),
                TupleItem { operand, item } if item < 2 => (operand, 2 + item),
                _ => return Err("unsupported structural diagnostic projection".into()),
            };
            u16::from_be_bytes([path | if capture { 0x80 } else { 0 }, operand])
        }
    };
    let mut bytes = Vec::new();
    for projection in &rejection.projections {
        if !matches!(
            projection,
            Projection::Register { .. } | Projection::IndirectRegister { .. }
        ) || !write_projection(&mut bytes, projection, programs)?
        {
            return Err("structural diagnostic requires a register predicate".into());
        }
    }
    let offset = arrays.intern(out, bytes)?;
    set_word(out, row, candidate.mnemonic);
    out[row + 2] = qualifier(candidate.qualifier)?;
    out[row + 3] = 254;
    out[row + 4] = candidate.owner_rank;
    out[row + 5] = 10;
    set_word(out, row + 6, candidate.priority);
    set_word(
        out,
        row + 8,
        u16::from(rejection.arity) | if rejection.matching_arity { 0 } else { 0x0100 },
    );
    set_word(out, row + 10, word(rejection.projections.len())?);
    set_long(out, row + 12, offset);
    set_word(out, row + 20, candidate.mode);
    set_word(out, row + 28, syntax);
    Ok(())
}

fn write_candidate(
    out: &mut Vec<u8>,
    row: usize,
    candidate: &NumericCandidate,
    names: &[String],
    programs: &Programs<'_>,
    arrays: &mut ProjectionArrays,
) -> Result<(), String> {
    let table = programs
        .tables
        .get(&(candidate.mnemonic, candidate.qualifier, candidate.mode))
        .copied()
        .unwrap_or(MISSING);
    let (mut recipe, program, inputs) = match &candidate.recipe {
        CandidateRecipe::None => (0, table, &[][..]),
        CandidateRecipe::Scalar(plan) => (
            match plan {
                ScalarPlan::U8 => 1,
                ScalarPlan::U16 => 2,
                ScalarPlan::Rel8 => 3,
            },
            table,
            &[][..],
        ),
        CandidateRecipe::SemanticInputs { program, inputs } => (
            4,
            programs.semantics.get(program).copied().unwrap_or(MISSING),
            inputs.as_slice(),
        ),
        CandidateRecipe::SemanticBranch { program, inputs } => (
            5,
            programs.semantics.get(program).copied().unwrap_or(MISSING),
            inputs.as_slice(),
        ),
        CandidateRecipe::SemanticSequence { .. } => (9, MISSING, &[][..]),
        CandidateRecipe::Unsupported { .. } => (6, MISSING, &[][..]),
    };
    // Only an exact identity TABL may be elided. A semantic program without
    // TABL must itself start by emitting an opcode, not just operand payload.
    let identity_table = programs
        .rows
        .get(usize::from(table))
        .is_some_and(|row| row.bytes == [vm::bytecode::OP_EMIT_OPERAND, 0, vm::bytecode::OP_END]);
    if recipe == 4 && !identity_table {
        recipe = if table != MISSING {
            7
        } else if !semantic_emits_opcode(programs, program) {
            6
        } else {
            4
        };
    }
    if recipe == 5 && !identity_table {
        recipe = 6;
    }
    if matches!(recipe, 4 | 7)
        && !programs
            .rows
            .get(usize::from(program))
            .is_some_and(native_encoding_program)
    {
        recipe = 6;
    }
    let sequence_needs_prefix = matches!(&candidate.recipe, CandidateRecipe::SemanticSequence { stages }
        if !stages.iter().any(|stage| stage.program.is_some_and(|id| programs.semantics.get(&id).is_some_and(|index| semantic_emits_opcode(programs, *index)))));
    // Native emits the table prefix before the combined sequence payload.
    // Canonical TABLE must therefore emit that payload exactly once at the end.
    if recipe == 9
        && sequence_needs_prefix
        && !programs
            .rows
            .get(usize::from(table))
            .is_some_and(|row| sequence_prefix_table(row.bytes))
    {
        recipe = 6;
    }
    let shape_name = name(names, candidate.shape)?;
    let value_triple_immediate = value_triple_immediate(shape_name, &candidate.recipe);
    let register_quad = shape_name == "immediate_register_register_register";
    let shape = match shape_name {
        "implied" => 0,
        "direct" => 1,
        "immediate" => 2,
        "immediate_register" => 3,
        "immediate_direct" => 8,
        "register" => 9,
        "direct_direct" => 10,
        // These forms use the native value-triple envelope. The candidate's
        // operand projections check the required register classes.
        "direct_direct_direct"
        | "direct_direct_register"
        | "direct_register_register"
        | "register_direct_register"
        | "immediate_direct_register" => 11,
        // The native classifier distinguishes a hash on the third operand
        // before it checks the projected register and memory roles.
        _ if value_triple_immediate == Some(2) => 13,
        _ if value_triple_immediate.is_some() => 11,
        "register_register_immediate" => 12,
        "direct_direct_immediate" => 13,
        "register_immediate" => 14,
        "register_register_direct" => 15,
        "register_register_register" => 16,
        "immediate_register_register_register" if recipe == 9 => 17,
        "register_register_register_register"
        | "direct_register_register_register"
        | "register_direct_register_register"
        | "direct_direct_register_register"
        | "immediate_direct_register_register"
            if recipe == 9 =>
        {
            18
        }
        "register_direct" => 4,
        "register_register" => 5,
        "direct_register" => 6,
        _ => 255,
    };
    if (program == MISSING && recipe != 9) || shape == 255 {
        recipe = 6;
    }
    // Tuple arity is a match predicate, not a scalar input to the SEMV
    // encoder. Each projected leaf validates its package-specified arity and
    // item index before execution; absent arity remains bounded to two/three.
    let execution_inputs = inputs
        .iter()
        .filter(|input| {
            !matches!(
                input,
                Projection::TupleArity { .. } | Projection::TupleArityThree { .. }
            )
        })
        .collect::<Vec<_>>();
    if !filtered_tuple_arities_covered(inputs) {
        recipe = 6;
    }
    let sequence_offset = if let CandidateRecipe::SemanticSequence { stages } = &candidate.recipe {
        let mut bound;
        let stages = if let Some(operand) = value_triple_immediate {
            bound = stages.clone();
            bind_immediate_slot(&mut bound[0].inputs, operand);
            &bound
        } else {
            stages
        };
        let offset = write_sequence(out, stages, programs, arrays)?;
        if offset.is_none() {
            recipe = 6;
        }
        offset
    } else {
        None
    };
    let arities = tuple_arities(inputs.iter());
    let mut projections = Vec::new();
    if recipe != 6 {
        for (index, projection) in execution_inputs.iter().enumerate() {
            let projection = if let Projection::RegisterListMask(_) = projection {
                if index != 0 || execution_inputs.len() != 1 || recipe != 7 {
                    return Err("register-list mask transport requires one TABLE input".into());
                }
                &Projection::Expression(0)
            } else {
                *projection
            };
            let descriptor = projections.len();
            if !write_bound_projection(&mut projections, projection, programs, &arities)? {
                recipe = 6;
                break;
            }
            // The canonical branch envelope fixes scalar input one as its
            // target. Bind optional affine address identity alongside that scalar;
            // the branch VM owns the successful positional proof.
            if recipe == 5 && index == 1 {
                match projection {
                    Projection::Expression(0) => {
                        set_word(&mut projections, descriptor + 10, SCALAR_ADDRESS_IDENTITY);
                    }
                    // Replay must not bypass a mandatory check on the final address.
                    Projection::RequiredValueProgram {
                        source,
                        context: None,
                        ..
                    } if matches!(source.as_ref(), Projection::Expression(0)) => {}
                    _ => {
                        recipe = 6;
                        break;
                    }
                }
            }
        }
    }
    let inputs_offset = if recipe == 6 {
        0
    } else if let Some(offset) = sequence_offset {
        offset
    } else {
        arrays.intern(out, projections)?
    };
    set_word(out, row + 30, candidate.state_guard);
    set_word(out, row, candidate.mnemonic);
    out[row + 2] = qualifier(candidate.qualifier)?;
    // Incomplete sequences must not become terminal coarse-shape barriers.
    out[row + 3] = if (value_triple_immediate.is_some() || register_quad) && recipe != 9 {
        255
    } else {
        shape
    };
    out[row + 4] = candidate.owner_rank;
    out[row + 5] = recipe;
    set_word(out, row + 6, candidate.priority);
    set_word(out, row + 8, program);
    set_word(
        out,
        row + 10,
        if recipe == 6 {
            0
        } else if let CandidateRecipe::SemanticSequence { stages } = &candidate.recipe {
            word(stages.len())?
        } else {
            word(execution_inputs.len())?
        },
    );
    set_long(out, row + 12, inputs_offset);
    out[row + 16] = candidate.width_rank;
    out[row + 17] = u8::from(candidate.unstable_widen);
    out[row + 18] = candidate.member_excluded;
    let (required_forms, tuple_classes) = match &candidate.recipe {
        CandidateRecipe::Unsupported { plan } => {
            let plan = name(names, *plan)?;
            (required_operand_forms(plan), required_tuple_classes(plan))
        }
        CandidateRecipe::SemanticSequence { stages } if recipe == 6 => {
            necessary_sequence_match(stages)
        }
        CandidateRecipe::SemanticInputs { inputs, .. } => (required_wrappers(inputs.iter()), 0),
        CandidateRecipe::SemanticSequence { stages } => (
            required_wrappers(stages.iter().flat_map(|stage| &stage.inputs)),
            0,
        ),
        _ => (0, 0),
    };
    out[row + 19] = required_forms as u8;
    out[row + 32] = (required_forms >> 8) as u8;
    out[row + 33] = (tuple_classes >> 24) as u8;
    set_word(out, row + 20, candidate.mode);
    set_word(out, row + 22, tuple_classes as u16);
    set_word(
        out,
        row + 28,
        if recipe == 7 || (recipe == 9 && sequence_needs_prefix) {
            table
        } else {
            MISSING
        },
    );
    let mut bound_roles;
    let roles = if let Some(operand) = value_triple_immediate.filter(|_| recipe == 9) {
        bound_roles = candidate.roles.clone();
        bind_immediate_slot(&mut bound_roles, operand);
        &bound_roles
    } else if register_quad && recipe != 9 {
        &[][..]
    } else {
        &candidate.roles
    };
    write_roles(out, row, roles, programs, arrays)?;
    Ok(())
}

// The native triple shapes are coarser than these operand orders. Use
// them only when the leading match proves all three slots.
fn value_triple_immediate(shape: &str, recipe: &CandidateRecipe) -> Option<u8> {
    let operand = match shape {
        "immediate_register_register" => 0,
        "register_immediate_direct" => 1,
        "direct_register_immediate" => 2,
        _ => return None,
    };
    let CandidateRecipe::SemanticSequence { stages } = recipe else {
        return None;
    };
    let Some(SemanticStage {
        program: None,
        fixup: false,
        inputs,
    }) = stages.first()
    else {
        return None;
    };
    let has_register = |slot| {
        inputs
            .iter()
            .any(|input| matches!(input, Projection::Register { operand, .. } | Projection::RegisterClassChoice { operand, .. } if *operand == slot))
    };
    let scalar_slot = inputs.iter().any(|mut input| {
        while let Projection::ValueProgram { source, .. }
        | Projection::RequiredValueProgram { source, .. } = input
        {
            input = source;
        }
        matches!(input, Projection::Expression(slot) | Projection::ImmediateExpression(slot) if *slot == operand)
    });
    let registers = if operand == 0 {
        has_register(1) && has_register(2)
    } else {
        let (reg, ea) = if operand == 1 { (0, 2) } else { (1, 0) };
        has_register(reg)
            && inputs.iter().any(|input| {
                matches!(
                    input,
                    Projection::IndirectRegister { operand, .. }
                        | Projection::UpdatedIndirectRegister { operand, .. }
                        | Projection::WrappedRegisterClassChoice { operand, .. }
                        | Projection::MemberShape { operand, .. }
                        | Projection::TupleArity { operand }
                        | Projection::TupleArityThree { operand } if *operand == ea
                )
            })
    };
    (scalar_slot && registers).then_some(operand)
}

// The canonical shape owns the leading hash. Preserve that fact when using
// a coarser native envelope, including through a scalar value program.
fn bind_immediate_slot(inputs: &mut [Projection], operand: u8) {
    for mut input in inputs {
        while let Projection::ValueProgram { source, .. }
        | Projection::RequiredValueProgram { source, .. } = input
        {
            input = source;
        }
        if matches!(input, Projection::Expression(slot) if *slot == operand) {
            *input = Projection::ImmediateExpression(operand);
        }
    }
}

// Role projections are a complete structural conjunction, independent of
// execution inputs. A missing transport for any view keeps the entire proof
// absent; the later encoder still owns rejection and value evaluation.
fn write_roles(
    out: &mut Vec<u8>,
    row: usize,
    roles: &[Projection],
    programs: &Programs<'_>,
    arrays: &mut ProjectionArrays,
) -> Result<(), String> {
    set_word(out, row + ROLE_COUNT, 0);
    set_word(out, row + ROLE_RESERVED, 0);
    set_long(out, row + ROLE_INPUTS, 0);
    if roles.is_empty() || roles.len() > ROLE_LIMIT {
        return Ok(());
    }
    let mut bytes = Vec::new();
    let arities = tuple_arities(roles.iter());
    for role in roles {
        if matches!(role, Projection::DefaultScalarExpression) {
            bytes.extend_from_slice(&[PROJECTION_DEFAULT_SCALAR, 0]);
            bytes.extend_from_slice(&[0; 6]);
            push_word(&mut bytes, MISSING);
            push_word(&mut bytes, 0);
            continue;
        }
        if !write_bound_projection(&mut bytes, role, programs, &arities)? {
            return Ok(());
        }
    }
    let offset = arrays.intern(out, bytes)?;
    set_word(out, row + ROLE_COUNT, word(roles.len())?);
    set_long(out, row + ROLE_INPUTS, offset);
    Ok(())
}

fn sequence_prefix_table(mut bytes: &[u8]) -> bool {
    while let [vm::bytecode::OP_EMIT_U8, _, rest @ ..] = bytes {
        bytes = rest;
    }
    bytes == [vm::bytecode::OP_EMIT_OPERAND, 0, vm::bytecode::OP_END]
}

fn native_encoding_program(program: &Program<'_>) -> bool {
    program.kind == SemanticProgramKind::Encoding as u16
        && decode_encoding_program(ENCODING_VM_OPCODE_VERSION_V1, program.bytes).is_ok()
}

fn semantic_emits_opcode(programs: &Programs<'_>, index: u16) -> bool {
    programs
        .rows
        .get(usize::from(index))
        .is_some_and(|program| {
            program.kind == SemanticProgramKind::Encoding as u16
                && decode_encoding_program(ENCODING_VM_OPCODE_VERSION_V1, program.bytes)
                    .ok()
                    .and_then(|steps| steps.into_iter().next())
                    .is_some_and(|step| {
                        matches!(
                            step,
                            EncodingStep::Literal { .. }
                                | EncodingStep::Fields { .. }
                                | EncodingStep::InputFields { .. }
                        )
                    })
        })
}

// Each nibble is a necessary packed-operand wrapper for an unsupported
// sequence candidate. Native selection may skip a disproven candidate, but
// still fails closed when its wrapper can match.
fn required_operand_forms(plan: &str) -> u16 {
    let Some(predicates) = match_predicates(plan) else {
        return 0;
    };
    let mut forms = [0u8; 3];
    for predicate in predicates.split(',') {
        if let Some(operand) = necessary_scalar_root(predicate) {
            forms[operand] = 6;
        }
        if let Some(operand) = necessary_named_root(predicate) {
            forms[operand] = 7;
        }
        if let Some((operand, form)) = necessary_path_form(predicate) {
            forms[operand] = form;
        }
        if let Some(rest) = predicate.strip_prefix("member_shape") {
            if let Some((operand, field)) = rest.split_once('.') {
                if !operand.is_empty()
                    && operand.bytes().all(|byte| byte.is_ascii_digit())
                    && !field.is_empty()
                    && field
                        .bytes()
                        .all(|byte| byte.is_ascii_alphanumeric() || byte == b'_')
                {
                    if let Ok(operand @ 0..=2) = operand.parse::<usize>() {
                        forms[operand] = if forms[operand] == 0 || forms[operand] == 5 {
                            5
                        } else {
                            0
                        };
                    }
                }
            }
        }
        for (prefix, form) in [
            ("indirect_tuple_reg", 4),
            ("unary_plus_indirect_reg", 2),
            ("unary_minus_indirect_reg", 3),
            ("indirect_reg", 1),
        ] {
            if let Some(rest) = predicate.strip_prefix(prefix) {
                let Some((operand, _)) = rest.split_once('.') else {
                    continue;
                };
                if let Ok(operand @ 0..=2) = operand.parse::<usize>() {
                    if forms[operand] == 0 || forms[operand] == form {
                        forms[operand] = form;
                    } else {
                        forms[operand] = 0;
                    }
                }
            }
        }
    }
    exact_tuple_forms(
        forms,
        predicates.split(',').filter_map(canonical_tuple_arity),
    )
}

// Exact arity strengthens only an unknown or arbitrary-tuple wrapper. Conflicting
// arity conjuncts retain the barrier; unrelated wrapper facts are not replaced.
// Nibbles 10/11 require a complete two/three-item tuple, respectively.
fn exact_tuple_forms(forms: [u8; 3], arities: impl Iterator<Item = (u8, u8)>) -> u16 {
    let mut required = [0u8; 3];
    for (operand, arity) in arities {
        let Some(existing) = required.get_mut(usize::from(operand)) else {
            continue;
        };
        if *existing == 0 {
            *existing = arity;
        } else if *existing != arity {
            *existing = u8::MAX;
        }
    }
    let mut forms = forms;
    for (form, arity) in forms.iter_mut().zip(required) {
        if matches!(*form, 0 | 4) && matches!(arity, 2 | 3) {
            *form = arity + 8;
        }
    }
    u16::from(forms[0]) | u16::from(forms[1]) << 4 | u16::from(forms[2]) << 8
}

fn canonical_tuple_arity(predicate: &str) -> Option<(u8, u8)> {
    let rest = predicate.strip_prefix("indirect_tuple_arity")?;
    let (operand, arity) = rest.split_once(".value")?;
    if operand.is_empty() || !operand.bytes().all(|byte| byte.is_ascii_digit()) {
        return None;
    }
    let operand = operand.parse::<u8>().ok()?;
    let arity = match arity {
        "2" => 2,
        "3" => 3,
        _ => return None,
    };
    Some((operand, arity))
}

// Facts come only from canonical match conjuncts. Unknown stages and predicates
// provide no proof; known conjuncts may still disprove an unsupported candidate.
fn match_predicates(plan: &str) -> Option<&str> {
    if let Some(body) = plan.strip_prefix("semv.sequence.v1:match:_@") {
        return body.split_once(';').map(|(predicates, _)| predicates);
    }
    let body = plan
        .strip_prefix("semv.reject.v1:")
        .or_else(|| plan.strip_prefix("semv.inputs.v1:"))?;
    let (_, predicates) = body.split_once('@')?;
    Some(predicates.split('|').next().unwrap_or(predicates))
}

// Bytes 22, 23 and 33 encode necessary tuple-base classes for operands 0, 1 and 2.
// Zero means unknown; classes beyond the one-byte representation retain the barrier.
fn required_tuple_classes(plan: &str) -> u32 {
    let Some(predicates) = match_predicates(plan) else {
        return 0;
    };
    let mut classes = [0u8; 3];
    for predicate in predicates.split(',') {
        let Some((operand, class)) = predicate
            .strip_prefix("indirect_tuple_reg")
            .and_then(|rest| rest.split_once(".item1.class"))
        else {
            continue;
        };
        if operand.is_empty()
            || class.is_empty()
            || !operand.bytes().all(|byte| byte.is_ascii_digit())
            || !class.bytes().all(|byte| byte.is_ascii_digit())
        {
            continue;
        }
        let (Ok(operand @ 0..=2), Ok(class)) = (operand.parse::<usize>(), class.parse::<u8>())
        else {
            continue;
        };
        // Item 1 may be an index in a register-first pair. Only a required
        // scalar item 0 proves this class belongs to a scalar-first tuple base.
        let scalar = format!("indirect_tuple_value{operand}.item0");
        let scalar_first = plan.match_indices(&scalar).any(|(offset, _)| {
            plan.as_bytes()
                .get(offset + scalar.len())
                .is_none_or(|byte| matches!(byte, b',' | b';' | b'|'))
        });
        if scalar_first {
            if let Some(encoded) = class.checked_add(1) {
                classes[operand] = encoded;
            }
        }
    }
    u32::from_be_bytes([classes[2], 0, classes[0], classes[1]])
}

// A sequence can be downgraded after a later executable stage fails native
// transport. Its leading match-only stages still provide sound, typed facts
// about the operand wrapper and base-register class. A required scalar projection
// in any stage proves the tuple starts with scalar data; it does not prove that
// stage is executable. Unknown projections retain the unsupported barrier.
fn necessary_sequence_match(stages: &[SemanticStage]) -> (u16, u32) {
    let mut forms = [0u8; 3];
    let mut classes = [0u8; 3];
    for stage in stages
        .iter()
        .take_while(|stage| stage.program.is_none() && !stage.fixup)
    {
        for input in &stage.inputs {
            if let Projection::TupleRegister {
                operand,
                item: 1,
                class,
            } = input
            {
                let index = usize::from(*operand);
                let scalar_first = stages
                    .iter()
                    .flat_map(|stage| &stage.inputs)
                    .any(|input| tuple_scalar_first(input, *operand));
                if index < 3 && scalar_first {
                    forms[index] = 4;
                    classes[index] = class
                        .checked_add(1)
                        .and_then(|value| u8::try_from(value).ok())
                        .unwrap_or(0);
                }
            }
        }
    }
    let arities = tuple_arities(
        stages
            .iter()
            .take_while(|stage| stage.program.is_none() && !stage.fixup)
            .flat_map(|stage| &stage.inputs),
    );
    (
        exact_tuple_forms(forms, arities.into_iter()),
        u32::from_be_bytes([classes[2], 0, classes[0], classes[1]]),
    )
}

// Distinguish operand wrappers before any scalar encoding can fail.
fn required_wrappers<'a>(inputs: impl Iterator<Item = &'a Projection>) -> u16 {
    fn wrapper(projection: &Projection) -> Option<(u8, u16)> {
        match projection {
            Projection::AbsoluteValue { operand, .. } => Some((*operand, 12)),
            Projection::IndirectValue { operand, bracketed } => {
                Some((*operand, 12 + u16::from(*bracketed)))
            }
            Projection::ValueProgram { source, .. }
            | Projection::RequiredValueProgram { source, .. } => wrapper(source),
            _ => None,
        }
    }

    let mut forms = [0u16; 3];
    for (operand, form) in inputs.filter_map(wrapper) {
        if let Some(existing) = forms.get_mut(usize::from(operand)) {
            *existing |= form;
        }
    }
    forms
        .into_iter()
        .enumerate()
        .fold(0, |bits, (operand, form)| bits | (form << (operand * 4)))
}

fn tuple_scalar_first(projection: &Projection, operand: u8) -> bool {
    match projection {
        Projection::TupleValue {
            operand: other,
            item: 0,
        } => *other == operand,
        Projection::ValueProgram { source, .. }
        | Projection::RequiredValueProgram { source, .. } => tuple_scalar_first(source, operand),
        _ => false,
    }
}

fn necessary_scalar_root(predicate: &str) -> Option<usize> {
    let operand = predicate
        .strip_prefix("target:expr")
        .or_else(|| predicate.strip_prefix("expr"))?;
    if operand.is_empty() || !operand.bytes().all(|byte| byte.is_ascii_digit()) {
        return None;
    }
    operand.parse::<usize>().ok().filter(|operand| *operand < 3)
}

fn necessary_named_root(predicate: &str) -> Option<usize> {
    let rest = predicate.strip_prefix("register_or_named_range")?;
    let (operand, rest) = rest.split_once(".classes")?;
    let (classes, rest) = rest.split_once(".prefix")?;
    let (prefix, rest) = rest.split_once(".min")?;
    let (minimum, maximum) = rest.split_once(".max")?;
    if operand.is_empty()
        || !operand.bytes().all(|byte| byte.is_ascii_digit())
        || !classes.split('+').all(|class| class.parse::<u16>().is_ok())
        || prefix.is_empty()
        || !prefix
            .bytes()
            .all(|byte| byte.is_ascii_alphanumeric() || byte == b'_')
        || minimum.parse::<u32>().ok()? > maximum.parse::<u32>().ok()?
    {
        return None;
    }
    operand.parse::<usize>().ok().filter(|operand| *operand < 3)
}

// A partial structural proof for two exact expression-path roots. The full
// path stays unsupported; these facts only let native selection disprove it.
fn necessary_path_form(predicate: &str) -> Option<(usize, u8)> {
    let spec = predicate.strip_prefix("xp1:")?;
    let parts = spec.split('/').collect::<Vec<_>>();
    if !(4..=8).contains(&parts.len()) || parts[1..3] != ["i", "t0"] {
        return None;
    }
    let operand = parts[0].parse::<usize>().ok()?;
    if operand > 2 || !parts[0].bytes().all(|byte| byte.is_ascii_digit()) {
        return None;
    }
    let (terminal, containers) = parts[3..].split_last()?;
    let identifier = |value: &str| {
        !value.is_empty()
            && value
                .bytes()
                .all(|byte| byte.is_ascii_alphanumeric() || byte == b'_')
    };
    let valid_terminal = terminal
        .strip_prefix('r')
        .is_some_and(|value| value.parse::<u16>().is_ok())
        || terminal.strip_prefix('m').is_some_and(identifier)
        || terminal.strip_prefix('n').is_some_and(identifier)
        || *terminal == "s"
        || terminal
            .strip_prefix('q')
            .and_then(|value| value.split_once(".c"))
            .is_some_and(|(qualifier, class)| {
                identifier(qualifier) && class.parse::<u16>().is_ok()
            });
    if !valid_terminal
        || !containers.iter().all(|step| {
            matches!(*step, "i" | "b" | "l" | "r")
                || step
                    .strip_prefix('t')
                    .is_some_and(|value| value.parse::<u8>().is_ok())
        })
    {
        return None;
    }
    if parts.len() == 4 && terminal.strip_prefix('m').is_some_and(identifier) {
        Some((operand, 8))
    } else if containers.first() == Some(&"b") {
        Some((operand, 9))
    } else {
        None
    }
}

// Flat semantic inputs omit arity predicates from the encoder ABI. Every such
// predicate must therefore survive in an executed leaf's structural metadata.
fn filtered_tuple_arities_covered(inputs: &[Projection]) -> bool {
    fn covers(input: &Projection, operand: u8, arity: u8) -> bool {
        match input {
            Projection::TupleRegister {
                operand: other,
                item,
                ..
            }
            | Projection::TupleValue {
                operand: other,
                item,
            }
            | Projection::TupleIdentityScale {
                operand: other,
                item,
            }
            | Projection::TupleQualifiedRegister {
                operand: other,
                item,
                ..
            } => *other == operand && *item < arity,
            Projection::TupleNamedRegister { operand: other, .. } => {
                *other == operand && arity == 2
            }
            Projection::ValueProgram { source, .. }
            | Projection::RequiredValueProgram { source, .. } => covers(source, operand, arity),
            _ => false,
        }
    }
    tuple_arities(inputs.iter())
        .into_iter()
        .all(|(operand, arity)| {
            matches!(arity, 2 | 3) && inputs.iter().any(|input| covers(input, operand, arity))
        })
}

fn tuple_arities<'a>(inputs: impl Iterator<Item = &'a Projection>) -> BTreeMap<u8, u8> {
    let mut arities = BTreeMap::new();
    for input in inputs {
        let (operand, arity) = match input {
            Projection::TupleArity { operand } => (*operand, 2),
            Projection::TupleArityThree { operand } => (*operand, 3),
            _ => continue,
        };
        arities
            .entry(operand)
            .and_modify(|existing| {
                if *existing != arity {
                    *existing = u8::MAX;
                }
            })
            .or_insert(arity);
    }
    arities
}

fn write_bound_projection(
    out: &mut Vec<u8>,
    projection: &Projection,
    programs: &Programs<'_>,
    arities: &BTreeMap<u8, u8>,
) -> Result<bool, String> {
    if let Projection::SignedScalar(source) = projection {
        let start = out.len();
        if !write_bound_projection(out, source, programs, arities)? {
            return Ok(false);
        }
        set_word(out, start + 10, SCALAR_EXACT_SIGNED);
        return Ok(true);
    }
    let source = match projection {
        Projection::ValueProgram { source, .. }
        | Projection::RequiredValueProgram { source, .. } => source.as_ref(),
        other => other,
    };
    let tuple = match source {
        Projection::TupleRegister { operand, item, .. }
        | Projection::TupleValue { operand, item }
        | Projection::TupleMember { operand, item, .. }
        | Projection::TupleIdentityScale { operand, item }
        | Projection::TupleQualifiedRegister { operand, item, .. } => Some((*operand, *item)),
        _ => None,
    };
    let bounds = if let Some((operand, item)) = tuple {
        // An absent predicate allows either supported tuple length. A conflicting
        // predicate is kept distinct from that bounded, dynamic arity.
        let arity = arities.get(&operand).copied().unwrap_or(0);
        if !matches!(arity, 0 | 2 | 3) || item > 2 || (arity != 0 && item >= arity) {
            return Ok(false);
        }
        Some((arity, item))
    } else {
        None
    };
    let start = out.len();
    if !write_projection(out, projection, programs)? {
        return Ok(false);
    }
    if let Some((arity, item)) = bounds {
        set_word(out, start + 10, (u16::from(arity) << 8) | u16::from(item));
    }
    Ok(true)
}

// Each descriptor carries only stage kind, program and bounded projection slice.
// Projection-only match stages never invoke an emitting program.
fn write_sequence(
    out: &mut Vec<u8>,
    stages: &[SemanticStage],
    programs: &Programs<'_>,
    arrays: &mut ProjectionArrays,
) -> Result<Option<u32>, String> {
    if stages.is_empty() || stages.len() > 8 {
        return Ok(None);
    }
    let mut descriptors = vec![0; stages.len() * 12];
    let mut inputs = Vec::with_capacity(stages.len());
    let arities = tuple_arities(
        stages
            .iter()
            .filter(|stage| stage.program.is_none() && !stage.fixup)
            .flat_map(|stage| &stage.inputs),
    );
    let mut encoded = false;
    for (index, stage) in stages.iter().enumerate() {
        let descriptor = index * 12;
        let program = stage
            .program
            .and_then(|id| programs.semantics.get(&id).copied())
            .unwrap_or(MISSING);
        let supported = if stage.program.is_some() {
            let valid = programs.rows.get(usize::from(program)).is_some_and(|row| {
                if stage.fixup {
                    row.kind == SemanticProgramKind::Fixup as u16
                        && validate_fixup_program(FIXUP_VM_OPCODE_VERSION_V1, row.bytes).is_ok()
                } else {
                    native_encoding_program(row)
                }
            });
            if !stage.fixup {
                encoded = true;
            }
            valid && (!stage.fixup || encoded)
        } else {
            !encoded && !stage.fixup
        };
        // Rust has no TargetMember match predicate; only fixup stages transport it.
        // Keep those canonical rows as barriers until both executors support matching.
        if !supported
            || stage.inputs.is_empty()
            || stage.inputs.len() > 16
            || (stage.program.is_none()
                && stage
                    .inputs
                    .iter()
                    .any(|input| matches!(input, Projection::TargetMember { .. })))
        {
            return Ok(None);
        }
        descriptors[descriptor] = if stage.fixup {
            2
        } else {
            u8::from(stage.program.is_some())
        };
        set_word(&mut descriptors, descriptor + 2, program);
        set_word(&mut descriptors, descriptor + 4, word(stage.inputs.len())?);
        let mut bytes = Vec::new();
        for input in &stage.inputs {
            if !write_bound_projection(&mut bytes, input, programs, &arities)? {
                return Ok(None);
            }
        }
        inputs.push(bytes);
    }
    if !encoded {
        return Ok(None);
    }
    let start = out.len();
    let offset = long(start)?;
    out.extend_from_slice(&descriptors);
    for (index, bytes) in inputs.into_iter().enumerate() {
        let inputs_offset = arrays.intern(out, bytes)?;
        set_long(out, start + index * 12 + 8, inputs_offset);
    }
    Ok(Some(offset))
}

fn encode_path(
    operand: u8,
    operations: &[ExpressionPathOperation],
    qualifiers: &BTreeMap<u16, u8>,
) -> Result<Vec<u8>, String> {
    if operand > 2 || !(1..=8).contains(&operations.len()) {
        return Err("invalid expression path bounds".into());
    }
    let mut bytes = Vec::new();
    for (index, operation) in operations.iter().enumerate() {
        let terminal = index + 1 == operations.len();
        let (opcode, arg, param, is_terminal) = match operation {
            ExpressionPathOperation::Indirect => (1, 0, 0, false),
            ExpressionPathOperation::Bracket => (2, 0, 0, false),
            ExpressionPathOperation::TupleChild(item) if *item <= 2 => (3, *item, 0, false),
            ExpressionPathOperation::Register(class) => (4, 0, *class, true),
            ExpressionPathOperation::QualifiedRegister { qualifier, class } => (
                5,
                *qualifiers
                    .get(qualifier)
                    .ok_or("expression path qualifier missing")?,
                *class,
                true,
            ),
            ExpressionPathOperation::Scale => (6, 0, 0, true),
            ExpressionPathOperation::ScaleOrIdentity => (6, 1, 0, true),
            ExpressionPathOperation::Member(field) => (7, 0, *field, true),
            ExpressionPathOperation::BinaryLeft => (8, 0, 0, false),
            ExpressionPathOperation::BinaryRight => (9, 0, 0, false),
            ExpressionPathOperation::NamedRegister(name) => (10, 0, *name, true),
            ExpressionPathOperation::AdditiveChild { subtract, right } => (
                if *right { 12 } else { 11 },
                if *subtract { 19 } else { 18 },
                0,
                false,
            ),
            ExpressionPathOperation::SignedWord { negate, bits }
                if (1..=if *negate { 31 } else { 32 }).contains(bits) =>
            {
                (13, u8::from(*negate), u16::from(*bits), true)
            }
            ExpressionPathOperation::TupleArity(arity) if (2..=3).contains(arity) => {
                (14, 0, u16::from(*arity), true)
            }
            ExpressionPathOperation::Placeholder => (15, 0, 0, true),
            _ => return Err("invalid expression path operation".into()),
        };
        if terminal != is_terminal {
            return Err("invalid expression path framing".into());
        }
        bytes.extend_from_slice(&[opcode, arg]);
        push_word(&mut bytes, param);
    }
    Ok(bytes)
}

fn write_projection(
    out: &mut Vec<u8>,
    projection: &Projection,
    programs: &Programs<'_>,
) -> Result<bool, String> {
    let (projection, value_program) = match projection {
        Projection::ValueProgram {
            program,
            source,
            context,
        }
        | Projection::RequiredValueProgram {
            program,
            source,
            context,
        } => {
            let Some(index) = programs.values.get(&(*program, context.as_ref())) else {
                return Ok(false);
            };
            (source.as_ref(), *index)
        }
        projection => (projection, MISSING),
    };
    if let Projection::CallRegisterIndex {
        operand,
        argument,
        class,
        pair,
        shift,
        mask,
    } = projection
    {
        if *operand > 2 || *argument > 1 || *class == MISSING || *shift >= 16 {
            return Ok(false);
        }
        let (alignment, selector) = match *pair {
            Some((alignment, callee))
                if alignment == CALL_INDEX_DISTINCT_CHOICE
                    && *argument == 0
                    && *mask != MISSING
                    && *mask != *class
                    && *shift == 0
                    && callee != MISSING
                    && value_program == MISSING =>
            {
                (alignment, callee)
            }
            Some((alignment, callee))
                if (alignment.is_power_of_two() || alignment == u8::MAX)
                    && *argument == 0
                    && callee != MISSING =>
            {
                (alignment, callee)
            }
            Some(_) => return Ok(false),
            None => (0, u16::from(*argument)),
        };
        out.extend_from_slice(&[PROJECTION_CALL_INDEX, *operand]);
        push_word(out, *class);
        out.extend_from_slice(&[alignment, *shift]);
        push_word(out, *mask);
        push_word(out, value_program);
        push_word(out, selector);
        return Ok(true);
    }
    if let Projection::CallArgumentRegister {
        operand,
        argument,
        class,
    }
    | Projection::CallArgumentIndirectRegister {
        operand,
        argument,
        class,
    } = projection
    {
        if *operand > 2 || *argument > 1 || *class == MISSING {
            return Ok(false);
        }
        out.extend_from_slice(&[
            if matches!(projection, Projection::CallArgumentIndirectRegister { .. }) {
                27
            } else {
                24
            },
            *operand,
        ]);
        push_word(out, *class);
        out.extend_from_slice(&0i32.to_be_bytes());
        push_word(out, value_program);
        push_word(out, u16::from(*argument));
        return Ok(true);
    }
    if let Projection::RegisterListMask(entries) = projection {
        if value_program != MISSING {
            return Ok(false);
        }
        let offset = programs.list_masks[entries];
        out.extend_from_slice(&[30, 0]);
        push_word(out, word(entries.len())?);
        out.extend_from_slice(&offset.to_be_bytes());
        push_word(out, MISSING);
        push_word(out, 0);
        return Ok(true);
    }
    if let Projection::RegisterMask {
        operand,
        first_class,
        first_shift,
        second_class,
        second_shift,
        reverse,
    } = projection
    {
        if value_program != MISSING
            || *operand > 2
            || *first_class == MISSING
            || *first_class == *second_class
            || *first_shift > 15
            || *second_shift > 15
            || (*second_class == MISSING && *second_shift != 0)
        {
            return Ok(false);
        }
        out.extend_from_slice(&[18, *operand]);
        push_word(out, *first_class);
        push_word(out, *second_class);
        out.extend_from_slice(&[*first_shift, *second_shift]);
        push_word(out, MISSING);
        push_word(out, u16::from(*reverse));
        return Ok(true);
    }
    if let Projection::CallRegisterClassChoice {
        operand,
        argument,
        first,
        second,
        shift,
        mask,
    } = projection
    {
        if *operand > 2
            || *argument > 1
            || *first == MISSING
            || *second == MISSING
            || first == second
            || *shift >= 16
        {
            return Ok(false);
        }
        out.extend_from_slice(&[PROJECTION_CALL_REGISTER_CHOICE, *operand]);
        push_word(out, *first);
        push_word(out, *second);
        push_word(out, *mask);
        push_word(out, value_program);
        out.extend_from_slice(&[*shift, *argument]);
        return Ok(true);
    }
    if let Projection::CallArgumentValue { operand, argument } = projection {
        if *operand > 2 || *argument > 1 {
            return Ok(false);
        }
        out.extend_from_slice(&[PROJECTION_CALL_VALUE, *operand]);
        push_word(out, 0);
        out.extend_from_slice(&0i32.to_be_bytes());
        push_word(out, value_program);
        push_word(out, u16::from(*argument));
        return Ok(true);
    }
    if let Projection::RegisterClassChoice {
        operand,
        first,
        second,
        shift,
        mask,
    } = projection
    {
        if usize::from(*operand) >= package::SOURCE_OPERAND_LIMIT
            || *first == MISSING
            || *second == MISSING
            || first == second
            || *shift >= 16
        {
            return Ok(false);
        }
        // A missing second operand and a present second class denotes an
        // alternative class for the same operand, never an XOR lookup.
        out.extend_from_slice(&[29, *operand]);
        push_word(out, *first);
        push_word(out, *second);
        push_word(out, *mask);
        push_word(out, value_program);
        out.extend_from_slice(&[*shift, u8::MAX]);
        return Ok(true);
    }
    if let Projection::RegisterIndex {
        operand,
        class,
        other,
        shift,
        mask,
    } = projection
    {
        let (other_operand, other_class) = match other {
            Some((index, class))
                if usize::from(*index) < package::SOURCE_OPERAND_LIMIT && *class != MISSING =>
            {
                (*index, *class)
            }
            Some(_) => return Ok(false),
            None => (u8::MAX, MISSING),
        };
        if usize::from(*operand) >= package::SOURCE_OPERAND_LIMIT
            || *class == MISSING
            || *shift >= 16
        {
            return Ok(false);
        }
        out.extend_from_slice(&[29, *operand]);
        push_word(out, *class);
        push_word(out, other_class);
        push_word(out, *mask);
        push_word(out, value_program);
        out.extend_from_slice(&[*shift, other_operand]);
        return Ok(true);
    }
    let (kind, operand, field, literal) = match projection {
        Projection::NameUniqueness {
            operand,
            expected_unique,
        } => {
            if value_program != MISSING {
                return Ok(false);
            }
            (28, *operand, 0, i32::from(*expected_unique))
        }
        Projection::ExpressionPath {
            operand,
            operations,
        } => {
            let Some((offset, bytes)) = programs.paths.get(operations) else {
                return Ok(false);
            };
            (26, *operand, word(bytes.len())?, *offset as i32)
        }
        Projection::Expression(operand) => (0, *operand, 0, 0),
        Projection::ImmediateExpression(operand) => {
            if *operand > 2 {
                return Ok(false);
            }
            (25, *operand, 0, 0)
        }
        Projection::AbsoluteValue {
            operand,
            index_class,
        } => (20, *operand, 2, i32::from(*index_class)),
        Projection::IndirectValue { operand, bracketed } => {
            (20, *operand, u16::from(*bracketed), 0)
        }
        Projection::TupleNamedRegister { operand, name } => (21, *operand, *name, 0),
        Projection::ScalarExpression(operand) => (22, *operand, 0, 0),
        Projection::DefaultScalarExpression => (22, 0, 0, 0),
        Projection::TargetExpression(operand) => (15, *operand, 0, 0),
        Projection::AtomicTargetExpression(operand) => (17, *operand, 0, 0),
        Projection::TargetMember { operand, qualifier } => (16, *operand, *qualifier, 0),
        Projection::Register { operand, class } => (1, *operand, *class, 0),
        Projection::IndirectRegister { operand, class } => (8, *operand, *class, 0),
        Projection::UpdatedIndirectRegister {
            operand,
            class,
            token,
        } => (
            match *token {
                18 => 9,
                19 => 10,
                _ => return Ok(false),
            },
            *operand,
            *class,
            0,
        ),
        // A nonzero low literal word marks the alternate wrapped class; the
        // high word carries the second class. Existing wrapped projections
        // retain a zero literal and the same wire kind.
        Projection::WrappedRegisterClassChoice {
            operand,
            first,
            second,
            token,
        } => {
            if first == second || *first == MISSING || *second == MISSING {
                return Ok(false);
            }
            (
                match *token {
                    0 => 8,
                    18 => 9,
                    19 => 10,
                    _ => return Ok(false),
                },
                *operand,
                *first,
                (i32::from(*second) << 16) | 1,
            )
        }
        Projection::Member { operand, qualifier } => (2, *operand, *qualifier, 0),
        Projection::MemberShape { operand, qualifier } => (19, *operand, *qualifier, 0),
        // Canonical tuple-register sources accept an optional identity product.
        // Its expected value is transported in the high word; the low word
        // remains the qualified-register dictionary id (zero when absent).
        Projection::TupleRegister { operand, class, .. } => (11, *operand, *class, 1 << 16),
        Projection::TupleValue { operand, .. } => (12, *operand, 0, 0),
        Projection::TupleMember {
            operand, qualifier, ..
        } => (PROJECTION_TUPLE_MEMBER, *operand, *qualifier, 0),
        Projection::TupleIdentityScale { operand, .. } => (23, *operand, 1, 0),
        Projection::TupleArity { operand } => (14, *operand, 2, 0),
        Projection::TupleArityThree { operand } => (14, *operand, 3, 0),
        Projection::TupleQualifiedRegister {
            operand,
            class,
            qualifier,
            ..
        } => {
            let Some(qualifier) = programs.qualifiers.get(qualifier) else {
                return Ok(false);
            };
            (13, *operand, *class, (1 << 16) | i32::from(*qualifier))
        }
        Projection::BoundedRegister {
            operand,
            class,
            min,
            max,
        } => {
            if *class == MISSING || min > max {
                return Ok(false);
            }
            (
                PROJECTION_BOUNDED_REGISTER,
                *operand,
                *class,
                (i32::from(*min) << 16) | i32::from(*max),
            )
        }
        Projection::NamedRegister { operand, name } => (4, *operand, *name, 0),
        Projection::BareRegisterUpdate {
            operand,
            name,
            mode,
        } => (
            PROJECTION_BARE_REGISTER_UPDATE,
            *operand,
            *name,
            i32::from(*mode),
        ),
        Projection::Constant(value) => {
            let Ok(value) = i32::try_from(*value) else {
                return Ok(false);
            };
            (3, 0, 0, value)
        }
        Projection::ValueProgram { .. } | Projection::RequiredValueProgram { .. } => {
            return Ok(false)
        }
        Projection::RegisterIndex { .. }
        | Projection::RegisterClassChoice { .. }
        | Projection::SignedScalar(_)
        | Projection::RegisterListMask(_)
        | Projection::RegisterMask { .. }
        | Projection::CallRegisterIndex { .. }
        | Projection::CallArgumentRegister { .. }
        | Projection::CallArgumentIndirectRegister { .. }
        | Projection::CallRegisterClassChoice { .. }
        | Projection::CallArgumentValue { .. } => unreachable!(),
    };
    let limit = if matches!(
        projection,
        Projection::Register { .. } | Projection::AbsoluteValue { .. }
    ) {
        package::SOURCE_OPERAND_LIMIT
    } else {
        3
    };
    if usize::from(operand) >= limit {
        return Ok(false);
    }
    out.extend_from_slice(&[kind, operand]);
    push_word(out, field);
    out.extend_from_slice(&literal.to_be_bytes());
    push_word(out, value_program);
    push_word(out, 0);
    Ok(true)
}

fn preserves_indirect(projection: &Projection) -> bool {
    match projection {
        Projection::IndirectValue { .. }
        | Projection::AbsoluteValue { .. }
        | Projection::TupleNamedRegister { .. }
        | Projection::ScalarExpression(_) => true,
        Projection::SignedScalar(source) => preserves_indirect(source),
        Projection::ValueProgram { source, .. }
        | Projection::RequiredValueProgram { source, .. } => preserves_indirect(source),
        _ => false,
    }
}

fn collect_qualified_classes(projection: &Projection, classes: &mut BTreeSet<(u16, u16)>) {
    match projection {
        Projection::ExpressionPath { operations, .. } => {
            for operation in operations {
                if let ExpressionPathOperation::QualifiedRegister { class, qualifier } = operation {
                    classes.insert((*class, *qualifier));
                }
            }
        }
        Projection::TupleQualifiedRegister {
            class, qualifier, ..
        } => {
            classes.insert((*class, *qualifier));
        }
        Projection::ValueProgram { source, .. }
        | Projection::RequiredValueProgram { source, .. } => {
            collect_qualified_classes(source, classes)
        }
        _ => {}
    }
}

fn bind_member(
    projection: &Projection,
    names: &[String],
    dictionary: &mut BTreeMap<String, DictionaryBinding>,
) -> Result<(), String> {
    match projection {
        Projection::ExpressionPath { operations, .. } => {
            for operation in operations {
                let (id, role) = match operation {
                    ExpressionPathOperation::Member(id)
                    | ExpressionPathOperation::QualifiedRegister { qualifier: id, .. } => {
                        (*id, DictionaryRoleFlags::MEMBER)
                    }
                    ExpressionPathOperation::NamedRegister(id) => {
                        (*id, DictionaryRoleFlags::REGISTER_OR_NAMED)
                    }
                    _ => continue,
                };
                bind(dictionary, name(names, id)?.into(), id, 0, role)?;
            }
            Ok(())
        }
        Projection::CallRegisterIndex {
            pair: Some((_, callee)),
            ..
        } => bind(
            dictionary,
            name(names, *callee)?.into(),
            *callee,
            0,
            DictionaryRoleFlags::OPERAND_CALL,
        ),
        Projection::NamedRegister { name, .. }
        | Projection::TupleNamedRegister { name, .. }
        | Projection::BareRegisterUpdate { name, .. } => bind(
            dictionary,
            self::name(names, *name)?.into(),
            *name,
            0,
            DictionaryRoleFlags::REGISTER_OR_NAMED,
        ),
        Projection::Member { qualifier, .. }
        | Projection::MemberShape { qualifier, .. }
        | Projection::TargetMember { qualifier, .. }
        | Projection::TupleMember { qualifier, .. }
        | Projection::TupleQualifiedRegister { qualifier, .. } => bind(
            dictionary,
            name(names, *qualifier)?.into(),
            *qualifier,
            0,
            DictionaryRoleFlags::MEMBER,
        ),
        Projection::ValueProgram { source, .. }
        | Projection::RequiredValueProgram { source, .. } => bind_member(source, names, dictionary),
        _ => Ok(()),
    }
}
fn bind(
    dictionary: &mut BTreeMap<String, DictionaryBinding>,
    spelling: String,
    id: u16,
    qualifier: u8,
    roles: DictionaryRoleFlags,
) -> Result<(), String> {
    let spelling = spelling.to_ascii_lowercase();
    if let Some(previous) = dictionary.get_mut(&spelling) {
        if (previous.id, previous.qualifier) != (id, qualifier) {
            return Err(format!("conflicting binary lexical binding for {spelling}"));
        }
        if (previous.roles == DictionaryRoleFlags::OPERAND_CALL)
            != (roles == DictionaryRoleFlags::OPERAND_CALL)
        {
            return Err(format!("conflicting operand call binding for {spelling}"));
        }
        previous.roles.0 |= roles.0;
    } else {
        dictionary.insert(
            spelling,
            DictionaryBinding {
                id,
                qualifier,
                roles,
            },
        );
    }
    Ok(())
}
fn name(names: &[String], id: u16) -> Result<&str, String> {
    names
        .get(usize::from(id))
        .map(String::as_str)
        .ok_or_else(|| "binary package name index out of bounds".into())
}

#[cfg(test)]
mod dictionary_role_contract_tests {
    use super::*;

    #[test]
    fn catalog_metadata_programs_are_sorted_bounded_and_pipeline_selected() {
        use package::package as meta;

        const METADATA_PLAN: usize = 136;
        const METADATA_PLAN_BYTES: usize = METADATA_PLAN + 4;
        let core = RuntimeModelCore::from_registry(&engine::build_default_asm_registry()).unwrap();
        let mut target_count = None;
        for cpu in ["65c02", "6502", "68020"] {
            let resolved = core.resolve_pipeline(cpu, None).unwrap();
            let prepared = prepare_package_with_names(&core, &resolved).unwrap();
            let read_long = |at: usize| {
                u32::from_be_bytes(prepared.bytes[at..at + 4].try_into().unwrap()) as usize
            };
            let at = read_long(METADATA_PLAN);
            let bytes = read_long(METADATA_PLAN_BYTES);
            let program = &prepared.bytes[at..at + bytes];
            vm::packed_metadata_vm::validate_program(program).unwrap();
            let read_word = |at: usize| u16::from_be_bytes(program[at..at + 2].try_into().unwrap());
            let count = read_word(package::package::METADATA_PROGRAM_COUNT);
            let targets = read_word(package::package::METADATA_PROGRAM_TARGET_COUNT);
            if let Some(expected) = target_count {
                assert_eq!(targets, expected);
            }
            target_count = Some(targets);
            let selected = read_word(meta::METADATA_PROGRAM_SELECTED_TARGET);
            assert!(selected > 0);
            assert!(count > meta::METADATA_HEAD_COUNT as u16);
            let list_rows = (0..usize::from(count))
                .map(|index| meta::METADATA_PROGRAM_ROWS + index * meta::METADATA_ROW_BYTES)
                .filter(|&at| program[at + meta::METADATA_ROW_KEY] == meta::METADATA_KEY_LIST)
                .map(|at| {
                    assert_eq!(
                        program[at + meta::METADATA_ROW_ROLE],
                        meta::METADATA_ROLE_OUTPUT
                    );
                    assert_eq!(
                        program[at + meta::METADATA_ROW_OPERAND],
                        meta::METADATA_OPERAND_OPTIONAL
                    );
                    let head = usize::from(read_word(at + meta::METADATA_ROW_HEAD));
                    (
                        prepared.names[head].as_str(),
                        program[at + meta::METADATA_ROW_CONTEXT],
                        read_word(at + meta::METADATA_ROW_TARGET),
                    )
                })
                .collect::<Vec<_>>();
            assert!(list_rows.contains(&("meta.output.list", 1, 0)));
            assert!(list_rows.contains(&("output.list", 2, 0)));
            assert!(list_rows.contains(&("list", 12, 0)));
            assert!(list_rows.contains(&(format!("meta.output.{cpu}.list").as_str(), 1, selected)));
            eprintln!(
                "{cpu}: metadata rows={count} bytes={bytes} targets={targets} names={}",
                prepared.names.len()
            );
        }
    }

    #[test]
    fn accumulator_roles_survive_fixed_opcode_and_unsupported_encoding_recipes() {
        let mut registry = registry::ModuleRegistry::new();
        families::register_mos6502_family_stack(&mut registry);
        let core = RuntimeModelCore::from_registry(&registry).unwrap();
        let resolved = core.resolve_pipeline("m6502", None).unwrap();
        let package = BinarySourcePackage::prepare(&core, &resolved).unwrap();
        let mut names = package.names.clone();
        let accumulator = package
            .candidates
            .iter()
            .find(|candidate| {
                names[usize::from(candidate.mnemonic)].eq_ignore_ascii_case("ASL")
                    && candidate.roles.iter().any(|role| {
                        matches!(role,
                    Projection::NamedRegister { operand: 0, name }
                        if names[usize::from(*name)].eq_ignore_ascii_case("A"))
                    })
            })
            .expect("canonical ASL accumulator selector owns its exact A role");
        let expected_name = accumulator
            .roles
            .iter()
            .find_map(|role| match role {
                Projection::NamedRegister { operand: 0, name } => Some(*name),
                _ => None,
            })
            .unwrap();
        let table_bytes = [vm::bytecode::OP_EMIT_U8, 0x0a, vm::bytecode::OP_END];
        let mut programs = Programs::default();
        programs.rows.push(Program {
            kind: PROGRAM_TABLE,
            context: 0,
            payload_row: None,
            bytes: &table_bytes,
        });
        programs.tables.insert(
            (
                accumulator.mnemonic,
                accumulator.qualifier,
                accumulator.mode,
            ),
            0,
        );
        let mut fixed = accumulator.clone();
        fixed.recipe = CandidateRecipe::None;
        let mut wire = vec![0; ROW];
        write_candidate(
            &mut wire,
            0,
            &fixed,
            &names,
            &programs,
            &mut ProjectionArrays::default(),
        )
        .unwrap();
        assert_eq!(wire[5], 0, "fixed opcode execution remains operand-free");
        assert_eq!(&wire[10..16], &[0; 6]);
        assert_eq!(
            u16::from_be_bytes(wire[ROLE_COUNT..ROLE_COUNT + 2].try_into().unwrap()),
            1
        );
        let offset =
            u32::from_be_bytes(wire[ROLE_INPUTS..ROLE_INPUTS + 4].try_into().unwrap()) as usize;
        assert_eq!(wire[offset], 4, "role uses the existing named projection");
        assert_eq!(
            u16::from_be_bytes(wire[offset + 2..offset + 4].try_into().unwrap()),
            expected_name
        );
        assert_eq!(&wire[offset + 8..offset + 10], &MISSING.to_be_bytes());
        let unsupported_plan = intern(&mut names, "opaque-future-encoding").unwrap();
        fixed.recipe = CandidateRecipe::Unsupported {
            plan: unsupported_plan,
        };
        let mut unsupported = vec![0; ROW];
        write_candidate(
            &mut unsupported,
            0,
            &fixed,
            &names,
            &programs,
            &mut ProjectionArrays::default(),
        )
        .unwrap();
        assert_eq!(unsupported[5], 6);
        assert_eq!(&unsupported[ROLE_COUNT..], &wire[ROLE_COUNT..]);

        let prepared = prepare_package(&core, &resolved).unwrap();
        assert_eq!(&prepared[..4], b"BS54");
        let rows = u32::from_be_bytes(prepared[16..20].try_into().unwrap()) as usize;
        let count = u32::from_be_bytes(prepared[20..24].try_into().unwrap()) as usize;
        let records = prepared[rows..rows + count * ROW].as_chunks::<ROW>().0;
        assert!(
            records.iter().any(|row| {
                u16::from_be_bytes(row[..2].try_into().unwrap()) == accumulator.mnemonic
                    && row[3] == 9
                    && u16::from_be_bytes(row[ROLE_COUNT..ROLE_COUNT + 2].try_into().unwrap()) == 1
            }),
            "generated accumulator row retains independent role metadata"
        );
        let mut accumulator_offsets = BTreeSet::new();
        let mut accumulator_rows = 0;
        for row in records {
            if u16::from_be_bytes(row[ROLE_COUNT..ROLE_COUNT + 2].try_into().unwrap()) != 1 {
                continue;
            }
            let offset =
                u32::from_be_bytes(row[ROLE_INPUTS..ROLE_INPUTS + 4].try_into().unwrap()) as usize;
            if prepared[offset] == 4
                && prepared[offset + 1] == 0
                && u16::from_be_bytes(prepared[offset + 2..offset + 4].try_into().unwrap())
                    == expected_name
            {
                accumulator_rows += 1;
                accumulator_offsets.insert(offset);
            }
        }
        assert!(accumulator_rows > 1);
        assert_eq!(
            accumulator_offsets.len(),
            1,
            "identical accumulator roles share one immutable table"
        );
        eprintln!(
            "operand-role package m6502: {} bytes, {count} rows",
            prepared.len()
        );
    }

    #[test]
    fn expression_path_wire_validates_bounds_and_framing() {
        use ExpressionPathOperation::*;
        let qualifiers = BTreeMap::from([(12, 3)]);
        assert_eq!(
            encode_path(
                1,
                &[
                    Indirect,
                    TupleChild(0),
                    Bracket,
                    TupleChild(2),
                    QualifiedRegister {
                        qualifier: 12,
                        class: 0
                    }
                ],
                &qualifiers
            )
            .unwrap(),
            [1, 0, 0, 0, 3, 0, 0, 0, 2, 0, 0, 0, 3, 2, 0, 0, 5, 3, 0, 0]
        );
        assert_eq!(
            encode_path(0, &[Indirect, TupleChild(2), ScaleOrIdentity], &qualifiers).unwrap(),
            [1, 0, 0, 0, 3, 2, 0, 0, 6, 1, 0, 0]
        );
        for operations in [
            vec![],
            vec![Indirect],
            vec![BinaryLeft],
            vec![BinaryRight],
            vec![NamedRegister(1), Register(0)],
            vec![Scale, Register(0)],
            vec![TupleChild(3), Scale],
            vec![Indirect; 9],
            vec![QualifiedRegister {
                qualifier: 99,
                class: 0,
            }],
        ] {
            assert!(encode_path(0, &operations, &qualifiers).is_err());
        }
        assert!(encode_path(3, &[Scale], &qualifiers).is_err());
        let mut programs = Programs::default();
        programs.paths.insert(
            vec![Indirect, Member(4)],
            (200, vec![1, 0, 0, 0, 7, 0, 0, 4]),
        );
        let mut wire = Vec::new();
        assert!(write_projection(
            &mut wire,
            &Projection::ExpressionPath {
                operand: 1,
                operations: vec![Indirect, Member(4)]
            },
            &programs
        )
        .unwrap());
        assert_eq!(wire, [26, 1, 0, 8, 0, 0, 0, 200, 255, 255, 0, 0]);
    }

    #[test]
    fn name_uniqueness_projection_wire_is_bounded_and_identity_free() {
        let mut programs = Programs::default();
        programs.values.insert((7, None), 3);
        for expected_unique in [false, true] {
            let mut wire = Vec::new();
            assert!(write_projection(
                &mut wire,
                &Projection::NameUniqueness {
                    operand: 2,
                    expected_unique
                },
                &programs
            )
            .unwrap());
            assert_eq!(
                wire,
                [
                    28,
                    2,
                    0,
                    0,
                    0,
                    0,
                    0,
                    u8::from(expected_unique),
                    255,
                    255,
                    0,
                    0
                ]
            );
        }
        let mut wire = vec![42];
        assert!(!write_projection(
            &mut wire,
            &Projection::NameUniqueness {
                operand: 3,
                expected_unique: true
            },
            &programs
        )
        .unwrap());
        assert_eq!(wire, [42]);
        assert!(!write_projection(
            &mut wire,
            &Projection::ValueProgram {
                program: 7,
                context: None,
                source: Box::new(Projection::NameUniqueness {
                    operand: 0,
                    expected_unique: true
                })
            },
            &programs
        )
        .unwrap());
        assert_eq!(wire, [42]);
    }

    #[test]
    fn register_class_choice_uses_same_operand_sentinel() {
        let programs = Programs::default();
        let mut wire = Vec::new();
        let projection = Projection::RegisterClassChoice {
            operand: 1,
            first: 0,
            second: 4,
            shift: 3,
            mask: 7,
        };
        assert!(write_projection(&mut wire, &projection, &programs).unwrap());
        assert_eq!(wire, [29, 1, 0, 0, 0, 4, 0, 7, 255, 255, 3, 255]);
        let mut wire = Vec::new();
        assert!(!write_projection(
            &mut wire,
            &Projection::RegisterClassChoice {
                operand: 1,
                first: 4,
                second: 4,
                shift: 3,
                mask: 7,
            },
            &programs
        )
        .unwrap());
        assert!(wire.is_empty());
    }

    #[test]
    fn wrapped_register_choice_preserves_existing_wire_kind() {
        let programs = Programs::default();
        for (token, kind) in [(0, 8), (18, 9), (19, 10)] {
            let projection = Projection::WrappedRegisterClassChoice {
                operand: 1,
                first: 1,
                second: 11,
                token,
            };
            let mut wire = Vec::new();
            assert!(write_projection(&mut wire, &projection, &programs).unwrap());
            assert_eq!(wire, [kind, 1, 0, 1, 0, 11, 0, 1, 255, 255, 0, 0]);
        }
    }

    #[test]
    fn register_index_projection_preserves_both_register_requirements() {
        let programs = Programs::default();
        for (other, other_class, other_operand) in
            [(None, [255, 255], 255), (Some((2, 5)), [0, 5], 2)]
        {
            let mut wire = Vec::new();
            let projection = Projection::RegisterIndex {
                operand: 1,
                class: 4,
                other,
                shift: 3,
                mask: 31,
            };
            assert!(write_projection(&mut wire, &projection, &programs).unwrap());
            assert_eq!(
                wire,
                [
                    29,
                    1,
                    0,
                    4,
                    other_class[0],
                    other_class[1],
                    0,
                    31,
                    255,
                    255,
                    3,
                    other_operand
                ]
            );
        }
        let invalid = Projection::RegisterIndex {
            operand: 1,
            class: 4,
            other: Some((2, 5)),
            shift: 16,
            mask: 7,
        };
        let mut wire = Vec::new();
        assert!(!write_projection(&mut wire, &invalid, &programs).unwrap());
        assert!(wire.is_empty());
    }

    #[test]
    fn fourth_register_projection_is_bounded() {
        let programs = Programs::default();
        let mut wire = Vec::new();
        for (operand, encoded) in [(3, true), (4, false)] {
            assert_eq!(
                write_projection(
                    &mut wire,
                    &Projection::Register { operand, class: 4 },
                    &programs,
                )
                .unwrap(),
                encoded
            );
            assert_eq!(
                write_projection(
                    &mut wire,
                    &Projection::RegisterIndex {
                        operand,
                        class: 4,
                        other: Some((3, 4)),
                        shift: 4,
                        mask: 15,
                    },
                    &programs,
                )
                .unwrap(),
                encoded
            );
        }
        assert_eq!(&wire[..2], &[1, 3]);
        assert_eq!(&wire[12..14], &[29, 3]);
        assert_eq!(wire.len(), 24);
    }

    #[test]
    fn immediate_projection_wire_preserves_wrapper_and_value_program() {
        let mut programs = Programs::default();
        programs.values.insert((7, None), 3);
        for operand in 0..=2 {
            let mut wire = Vec::new();
            assert!(write_projection(
                &mut wire,
                &Projection::ImmediateExpression(operand),
                &programs
            )
            .unwrap());
            assert_eq!(wire, [25, operand, 0, 0, 0, 0, 0, 0, 255, 255, 0, 0]);
            for projection in [
                Projection::ValueProgram {
                    program: 7,
                    context: None,
                    source: Box::new(Projection::ImmediateExpression(operand)),
                },
                Projection::RequiredValueProgram {
                    program: 7,
                    context: None,
                    source: Box::new(Projection::ImmediateExpression(operand)),
                },
            ] {
                wire.clear();
                assert!(write_projection(&mut wire, &projection, &programs).unwrap());
                assert_eq!(wire, [25, operand, 0, 0, 0, 0, 0, 0, 0, 3, 0, 0]);
            }
        }
        let mut wire = vec![42];
        assert!(
            !write_projection(&mut wire, &Projection::ImmediateExpression(3), &programs).unwrap()
        );
        assert_eq!(wire, [42]);
    }

    #[test]
    fn sequence_prefix_requires_one_trailing_payload_slot() {
        use vm::bytecode::{OP_EMIT_OPERAND as INPUT, OP_EMIT_U8 as BYTE, OP_END as END};
        assert!(sequence_prefix_table(&[BYTE, 0x90, INPUT, 0, END]));
        assert!(sequence_prefix_table(&[INPUT, 0, END]));
        for program in [
            vec![BYTE, 0x90, END],
            vec![INPUT, 1, END],
            vec![INPUT, 0, INPUT, 0, END],
            vec![INPUT, 0, BYTE, 0x90, END],
            vec![BYTE],
        ] {
            assert!(!sequence_prefix_table(&program), "{program:?}");
        }
    }

    #[test]
    fn member_shape_and_target_share_the_package_field_dictionary_role() {
        let names = vec!["Width".to_string()];
        let mut dictionary = BTreeMap::new();
        for projection in [
            Projection::MemberShape {
                operand: 1,
                qualifier: 0,
            },
            Projection::TargetMember {
                operand: 1,
                qualifier: 0,
            },
        ] {
            bind_member(&projection, &names, &mut dictionary).unwrap();
        }
        assert_eq!(dictionary.len(), 1);
        assert_eq!(dictionary["width"].id, 0);
        assert_eq!(dictionary["width"].roles, DictionaryRoleFlags::MEMBER);
    }

    #[test]
    fn operand_calls_use_the_declared_callee_identity_exclusively() {
        let names = vec!["group".to_string()];
        let mut dictionary = BTreeMap::new();
        let projection = Projection::CallRegisterIndex {
            operand: 1,
            class: 2,
            argument: 0,
            pair: Some((2, 0)),
            shift: 0,
            mask: u16::MAX,
        };
        bind_member(&projection, &names, &mut dictionary).unwrap();
        assert_eq!(dictionary["group"].id, 0);
        assert_eq!(dictionary["group"].roles, DictionaryRoleFlags::OPERAND_CALL);
        assert!(bind(
            &mut dictionary,
            "group".into(),
            0,
            0,
            DictionaryRoleFlags::BUILTIN
        )
        .is_err());
    }

    #[test]
    fn dictionary_roles_merge_only_the_same_canonical_identity() {
        let mut dictionary = BTreeMap::new();
        for roles in [
            DictionaryRoleFlags::REGISTER_OR_NAMED,
            DictionaryRoleFlags::MEMBER,
            DictionaryRoleFlags::CONTEXTUAL,
        ] {
            bind(&mut dictionary, "Shared".into(), 7, 0, roles).unwrap();
        }
        assert_eq!(dictionary["shared"].roles.0, 3);
        for (id, qualifier) in [(8, 0), (7, 1)] {
            assert!(bind(
                &mut dictionary,
                "SHARED".into(),
                id,
                qualifier,
                DictionaryRoleFlags::CONTEXTUAL,
            )
            .is_err());
        }
        assert_eq!(dictionary["shared"].id, 7);
        assert_eq!(dictionary["shared"].qualifier, 0);
        assert_eq!(dictionary["shared"].roles.0, 3);
    }
}
fn intern(names: &mut Vec<String>, value: &str) -> Result<u16, String> {
    if let Some(index) = names
        .iter()
        .position(|name| name.eq_ignore_ascii_case(value))
    {
        return word(index);
    }
    let id = word(names.len())?;
    if id == MISSING {
        return Err("binary package name space exhausted".into());
    }
    names.push(value.to_ascii_lowercase());
    Ok(id)
}
fn qualifier(value: Option<u8>) -> Result<u8, String> {
    value.map_or(Ok(0), |value| {
        value
            .checked_add(1)
            .ok_or_else(|| "binary qualifier overflow".into())
    })
}
fn word(value: usize) -> Result<u16, String> {
    u16::try_from(value).map_err(|_| "binary package u16 overflow".into())
}
fn long(value: usize) -> Result<u32, String> {
    u32::try_from(value).map_err(|_| "binary package u32 overflow".into())
}
fn push_word(out: &mut Vec<u8>, value: u16) {
    out.extend_from_slice(&value.to_be_bytes());
}
fn set_word(out: &mut [u8], offset: usize, value: u16) {
    out[offset..offset + 2].copy_from_slice(&value.to_be_bytes());
}
fn set_long(out: &mut [u8], offset: usize, value: u32) {
    out[offset..offset + 4].copy_from_slice(&value.to_be_bytes());
}
fn align(out: &mut Vec<u8>) {
    if !out.len().is_multiple_of(2) {
        out.push(0);
    }
}
fn reserve(out: &mut Vec<u8>, count: usize, width: usize) -> Result<(), String> {
    let end = count
        .checked_mul(width)
        .and_then(|size| out.len().checked_add(size))
        .ok_or("binary package size overflow")?;
    long(end)?;
    out.resize(end, 0);
    Ok(())
}

#[cfg(test)]
mod sequence_wire_tests {
    use super::*;

    #[test]
    fn ieee_conversion_is_exported_in_valid_ordinary_and_sequence_programs() {
        use package::{compile_encoding_program, EncodingEndian};
        let steps = [
            EncodingStep::Literal {
                value: 0xaa,
                width: 1,
                endian: EncodingEndian::Big,
            },
            EncodingStep::IntegerToIeee754 {
                input: 0,
                width: 4,
                endian: EncodingEndian::Big,
            },
        ];
        let ieee = compile_encoding_program(&steps).unwrap();
        let supported = compile_encoding_program(&steps[..1]).unwrap();
        for (program, expected_recipe) in [
            (ieee.as_slice(), 4),
            (supported.as_slice(), 4),
            (&ieee[..ieee.len() - 1], 6),
        ] {
            let mut programs = Programs::default();
            let id = programs
                .add(SemanticProgramKind::Encoding as u16, program)
                .unwrap();
            programs.semantics.insert(7, id);
            let candidate = NumericCandidate {
                state_guard: 0,
                mnemonic: 0,
                qualifier: None,
                shape: 1,
                mode: 2,
                owner_rank: 0,
                priority: 0,
                width_rank: 0,
                unstable_widen: false,
                member_excluded: 0,
                known_name_excluded: Vec::new(),
                roles: Vec::new(),
                value_diagnostics: None,
                structural_diagnostic: None,
                recipe: CandidateRecipe::SemanticInputs {
                    program: 7,
                    inputs: vec![Projection::Expression(0)],
                },
            };
            let mut wire = vec![0; ROW];
            let mut arrays = ProjectionArrays::default();
            write_candidate(
                &mut wire,
                0,
                &candidate,
                &["instruction".into(), "direct".into(), "direct".into()],
                &programs,
                &mut arrays,
            )
            .unwrap();
            assert_eq!(wire[5], expected_recipe);
            let sequence = [SemanticStage {
                program: Some(7),
                fixup: false,
                inputs: vec![Projection::Expression(0)],
            }];
            let original = wire.clone();
            let result = write_sequence(&mut wire, &sequence, &programs, &mut arrays).unwrap();
            assert_eq!(result.is_none(), expected_recipe == 6);
            if expected_recipe == 6 {
                assert_eq!(wire, original, "rejected sequence published bytes");
            }
        }
    }

    #[test]
    fn fixup_stage_writes_target_projection_and_rejects_invalid_program() {
        use package::{
            compile_fixup_program, EncodingEndian, FixupBase, FixupEncodingStep, FixupRange,
            PortableRelocationKind, UnresolvedValuePolicy,
        };

        let bytes = compile_fixup_program(&[FixupEncodingStep {
            input: 0,
            width: 4,
            endian: EncodingEndian::Big,
            base: FixupBase::Value,
            range: FixupRange::BitPattern,
            unresolved: UnresolvedValuePolicy::Placeholder(0),
            relocation: PortableRelocationKind::Absolute,
            transform: None,
        }])
        .unwrap();
        let mut programs = Programs::default();
        programs
            .add(SemanticProgramKind::Encoding as u16, &[0xff])
            .unwrap();
        programs
            .add(SemanticProgramKind::Fixup as u16, &bytes)
            .unwrap();
        programs.semantics.insert(1, 0);
        programs.semantics.insert(2, 1);
        let stages = [
            SemanticStage {
                program: Some(1),
                fixup: false,
                inputs: vec![Projection::Constant(0x41f9)],
            },
            SemanticStage {
                program: Some(2),
                fixup: true,
                inputs: vec![Projection::TargetExpression(0)],
            },
        ];
        let mut wire = vec![0; 32];
        assert_eq!(
            write_sequence(
                &mut wire,
                &stages,
                &programs,
                &mut ProjectionArrays::default()
            )
            .unwrap(),
            Some(32)
        );
        assert_eq!(wire[44], 2);
        assert_eq!(&wire[68..80], &[15, 0, 0, 0, 0, 0, 0, 0, 255, 255, 0, 0]);
        let member_stages = [
            stages[0].clone(),
            SemanticStage {
                program: Some(2),
                fixup: true,
                inputs: vec![Projection::TargetMember {
                    operand: 0,
                    qualifier: 3,
                }],
            },
        ];
        assert_eq!(
            write_sequence(
                &mut wire,
                &member_stages,
                &programs,
                &mut ProjectionArrays::default()
            )
            .unwrap(),
            Some(80)
        );
        assert_eq!(&wire[116..128], &[16, 0, 0, 3, 0, 0, 0, 0, 255, 255, 0, 0]);
        let original = wire.clone();
        programs.rows[1].kind = SemanticProgramKind::Encoding as u16;
        assert_eq!(
            write_sequence(
                &mut wire,
                &stages,
                &programs,
                &mut ProjectionArrays::default()
            )
            .unwrap(),
            None
        );
        assert_eq!(wire, original);
        assert_eq!(
            write_sequence(
                &mut wire,
                &member_stages,
                &programs,
                &mut ProjectionArrays::default()
            )
            .unwrap(),
            None
        );
        assert_eq!(wire, original);
        programs.rows[1].kind = SemanticProgramKind::Fixup as u16;
        programs.rows[1].bytes = &[];
        assert_eq!(
            write_sequence(
                &mut wire,
                &member_stages,
                &programs,
                &mut ProjectionArrays::default()
            )
            .unwrap(),
            None
        );
        assert_eq!(wire, original);
    }

    #[test]
    fn member_shape_wire_preserves_package_field_without_value_program() {
        let mut programs = Programs::default();
        programs
            .add(SemanticProgramKind::Encoding as u16, &[0xff])
            .unwrap();
        programs.semantics.insert(7, 0);
        let stages = [
            SemanticStage {
                program: None,
                fixup: false,
                inputs: vec![Projection::MemberShape {
                    operand: 1,
                    qualifier: 42,
                }],
            },
            SemanticStage {
                program: Some(7),
                fixup: false,
                inputs: vec![Projection::Constant(1)],
            },
        ];
        let mut wire = Vec::new();
        assert_eq!(
            write_sequence(
                &mut wire,
                &stages,
                &programs,
                &mut ProjectionArrays::default()
            )
            .unwrap(),
            Some(0)
        );
        assert_eq!(wire[0], 0);
        assert_eq!(&wire[24..36], &[19, 1, 0, 42, 0, 0, 0, 0, 255, 255, 0, 0]);
    }

    #[test]
    fn member_target_match_keeps_an_unsupported_barrier_without_partial_wire() {
        let mut programs = Programs::default();
        programs
            .add(SemanticProgramKind::Encoding as u16, &[0xff])
            .unwrap();
        programs.semantics.insert(7, 0);
        let stages = [
            SemanticStage {
                program: None,
                fixup: false,
                inputs: vec![Projection::TargetMember {
                    operand: 1,
                    qualifier: 42,
                }],
            },
            SemanticStage {
                program: Some(7),
                fixup: false,
                inputs: vec![Projection::Constant(1)],
            },
        ];
        let mut wire = vec![0xa5; 16];
        let original = wire.clone();
        assert_eq!(
            write_sequence(
                &mut wire,
                &stages,
                &programs,
                &mut ProjectionArrays::default()
            )
            .unwrap(),
            None
        );
        assert_eq!(wire, original);
    }

    #[test]
    fn tuple_class_proof_uses_only_bounded_canonical_match_conjuncts() {
        for (predicate, expected) in [
            ("indirect_tuple_reg0.item1.class8", 0x0900),
            ("indirect_tuple_reg1.item1.class0", 1),
            (
                "indirect_tuple_reg0.item1.class1,indirect_tuple_reg1.item1.class2",
                0x0203,
            ),
            ("future,indirect_tuple_reg0.item1.class1", 0x0200),
        ] {
            assert_eq!(
                required_tuple_classes(&format!(
                    "semv.sequence.v1:match:_@{predicate};encode:x@indirect_tuple_value0.item0,indirect_tuple_value1.item0"
                )),
                expected
            );
        }
        assert_eq!(required_tuple_classes("semv.inputs.v1:x@indirect_tuple_reg0.item0.class1,indirect_tuple_reg0.item1.class0,indirect_tuple_arity0.value2"), 0);
        for predicate in [
            "indirect_tuple_reg0.item2.class8",
            "indirect_tuple_reg2.item1.class8",
            "indirect_tuple_reg0.item1.class255",
            "indirect_tuple_reg0.item1.class256",
            "indirect_tuple_reg0.item1.class-1",
            "indirect_tuple_reg0.item1.class8.future",
            "indirect_tuple_reg+0.item1.class8",
            "indirect_tuple_reg0.item1.class+8",
            "indirect_tuple_reg.item1.class8",
            "indirect_tuple_reg0.item1.class",
        ] {
            assert_eq!(
                required_tuple_classes(&format!("semv.reject.v1:bad@{predicate}")),
                0
            );
        }
        assert_eq!(
            required_tuple_classes(
                "semv.sequence.v2:match:_@indirect_tuple_reg0.item1.class8;encode:x@expr0"
            ),
            0
        );
        assert_eq!(
            required_tuple_classes("semv.sequence.v1:encode:x@indirect_tuple_reg0.item1.class8"),
            0
        );
    }

    #[test]
    fn downgraded_sequence_keeps_only_leading_typed_match_facts() {
        let matched = SemanticStage {
            program: None,
            fixup: false,
            inputs: vec![
                Projection::TupleRegister {
                    operand: 0,
                    item: 1,
                    class: 8,
                },
                Projection::TupleArity { operand: 0 },
                Projection::TupleValue {
                    operand: 0,
                    item: 0,
                },
            ],
        };
        let later = SemanticStage {
            program: Some(1),
            fixup: true,
            inputs: vec![Projection::TargetMember {
                operand: 1,
                qualifier: 2,
            }],
        };
        assert_eq!(
            necessary_sequence_match(&[matched.clone(), later]),
            (10, 0x0900)
        );
        let mut register_pair = matched.clone();
        register_pair
            .inputs
            .retain(|input| !matches!(input, Projection::TupleValue { .. }));
        assert_eq!(necessary_sequence_match(&[register_pair.clone()]), (10, 0));
        let scalar_fixup = SemanticStage {
            program: Some(1),
            fixup: true,
            inputs: vec![Projection::TupleValue {
                operand: 0,
                item: 0,
            }],
        };
        assert_eq!(
            necessary_sequence_match(&[register_pair, scalar_fixup]),
            (10, 0x0900)
        );
        let mut encode_only = matched.clone();
        encode_only.program = Some(1);
        assert_eq!(necessary_sequence_match(&[encode_only]), (0, 0));
        let mut outside = matched.clone();
        outside.inputs[0] = Projection::TupleRegister {
            operand: 2,
            item: 1,
            class: 8,
        };
        assert_eq!(necessary_sequence_match(&[outside]), (10, 0));
        let mut untransportable_class = matched;
        untransportable_class.inputs[0] = Projection::TupleRegister {
            operand: 0,
            item: 1,
            class: 255,
        };
        assert_eq!(necessary_sequence_match(&[untransportable_class]), (10, 0));
    }

    #[test]
    fn exact_tuple_arity_proof_uses_only_canonical_match_conjuncts() {
        for (predicate, expected) in [
            ("indirect_tuple_arity0.value2", 10),
            ("indirect_tuple_arity1.value3", 0xb0),
            ("indirect_tuple_arity2.value2", 0xa00),
            ("indirect_tuple_reg0.item1.class8,indirect_tuple_arity0.value3", 11),
            ("indirect_tuple_arity0.value2,indirect_tuple_arity1.value3", 0xba),
            ("indirect_tuple_arity0.value2,indirect_tuple_arity0.value2", 10),
            ("indirect_tuple_arity0.value2,indirect_tuple_arity0.value3", 0),
            ("indirect_tuple_reg0.item1.class8,indirect_tuple_arity0.value2,indirect_tuple_arity0.value3", 4),
            ("expr0,indirect_tuple_arity0.value2", 6),
        ] {
            assert_eq!(required_operand_forms(
                &format!("semv.sequence.v1:match:_@{predicate};encode:x@literal:0")
            ), expected, "{predicate}");
        }
        for predicate in [
            "indirect_tuple_arity0.value4",
            "indirect_tuple_arity0.valueX",
            "indirect_tuple_arity0.value+2",
            "indirect_tuple_arity+0.value2",
            "indirect_tuple_arity0.value2.future",
            "indirect_tuple_arity3.value2",
        ] {
            assert_eq!(
                required_operand_forms(&format!("semv.reject.v1:bad@{predicate}")),
                0,
                "{predicate}"
            );
        }
        for plan in [
            "semv.sequence.v1:encode:x@indirect_tuple_arity0.value2",
            "semv.sequence.v1:match:_@indirect_tuple_reg0.item1.class8;encode:x@indirect_tuple_arity0.value3",
            "semv.sequence.v1:match:_@indirect_tuple_reg0.item1.class8;encode:x@literal:0;fixup:y@indirect_tuple_arity0.value3",
        ] {
            assert_eq!(required_operand_forms(plan), if plan.contains("match:") { 4 } else { 0 }, "{plan}");
        }
    }

    #[test]
    fn downgraded_exact_tuple_arity_ignores_later_stages_and_conflicts() {
        let matched = SemanticStage {
            program: None,
            fixup: false,
            inputs: vec![Projection::TupleArityThree { operand: 0 }],
        };
        let later = SemanticStage {
            program: Some(1),
            fixup: false,
            inputs: vec![Projection::TupleArity { operand: 0 }],
        };
        assert_eq!(
            necessary_sequence_match(&[matched.clone(), later.clone()]),
            (11, 0)
        );
        assert_eq!(
            necessary_sequence_match(&[later.clone(), matched.clone()]),
            (0, 0)
        );
        let mut fixup = later.clone();
        fixup.fixup = true;
        assert_eq!(necessary_sequence_match(&[fixup]), (0, 0));
        let conflicting = SemanticStage {
            program: None,
            fixup: false,
            inputs: vec![Projection::TupleArity { operand: 0 }],
        };
        assert_eq!(
            necessary_sequence_match(&[matched.clone(), conflicting]),
            (0, 0)
        );
        assert_eq!(
            necessary_sequence_match(&[matched.clone(), matched]),
            (11, 0)
        );
    }

    #[test]
    fn unsupported_candidate_wire_carries_exact_match_arity() {
        let names = vec![
            "instruction".to_string(),
            "direct_register".to_string(),
            "semantic".to_string(),
            "semv.sequence.v1:match:_@indirect_tuple_arity0.value3;encode:future@expr0".to_string(),
        ];
        let candidate = NumericCandidate {
            state_guard: 0,
            mnemonic: 0,
            qualifier: None,
            shape: 1,
            mode: 2,
            owner_rank: 0,
            priority: 0,
            width_rank: 0,
            unstable_widen: false,
            member_excluded: 0,
            known_name_excluded: Vec::new(),
            roles: Vec::new(),
            value_diagnostics: None,
            structural_diagnostic: None,
            recipe: CandidateRecipe::Unsupported { plan: 3 },
        };
        let mut wire = vec![0; ROW];
        write_candidate(
            &mut wire,
            0,
            &candidate,
            &names,
            &Programs::default(),
            &mut ProjectionArrays::default(),
        )
        .unwrap();
        assert_eq!(wire[5], 6);
        assert_eq!(wire[19], 11);
        let mut downgraded = candidate;
        downgraded.recipe = CandidateRecipe::SemanticSequence {
            stages: vec![
                SemanticStage {
                    program: None,
                    fixup: false,
                    inputs: vec![
                        Projection::TupleRegister {
                            operand: 0,
                            item: 1,
                            class: 8,
                        },
                        Projection::TupleArityThree { operand: 0 },
                    ],
                },
                SemanticStage {
                    program: Some(99),
                    fixup: false,
                    inputs: vec![Projection::Constant(0)],
                },
                SemanticStage {
                    program: Some(99),
                    fixup: true,
                    inputs: vec![Projection::TupleValue {
                        operand: 0,
                        item: 0,
                    }],
                },
            ],
        };
        let mut wire = vec![0; ROW];
        write_candidate(
            &mut wire,
            0,
            &downgraded,
            &names,
            &Programs::default(),
            &mut ProjectionArrays::default(),
        )
        .unwrap();
        assert_eq!(wire[5], 6);
        assert_eq!(wire[19], 11);
        assert_eq!(&wire[22..24], &[9, 0]);
    }

    #[test]
    fn scalar_and_named_roots_preserve_unknown_or_malformed_metadata() {
        assert_eq!(
            required_operand_forms(
                "semv.sequence.v1:match:_@target:expr0;encode:x@expr0;fixup:y@expr0"
            ),
            6
        );
        assert_eq!(required_operand_forms("semv.reject.v1:bad@register_or_named_range0.classes5.prefixb.min0.max7,reg1.class0"), 7);
        assert_eq!(required_operand_forms("semv.inputs.v1:future@expr1"), 0x60);
        for predicate in [
            "target:expr",
            "target:expr3",
            "target:expr0.more",
            "expr0future",
            "register_or_named_range0.classes.prefixb.min0.max7",
            "register_or_named_range0.classes5.prefix.min0.max7",
            "register_or_named_range0.classes5.prefixb.min8.max7",
            "register_or_named_range0.classes5.prefixb.min0.max7.future",
        ] {
            assert_eq!(
                required_operand_forms(&format!("semv.reject.v1:bad@{predicate}")),
                0,
                "{predicate}"
            );
        }
    }

    #[test]
    fn necessary_path_forms_remain_partial_and_bounded() {
        for (path, expected) in [
            ("xp1:0/i/t0/mW", Some((0, 8))),
            ("xp1:1/i/t0/b/t2/qL.c0", Some((1, 9))),
            ("xp1:0/i/t0/b/r1", Some((0, 9))),
        ] {
            assert_eq!(necessary_path_form(path), expected);
        }
        for path in [
            "xp1:0/i/t0/m",
            "xp1:0/i/t0/b",
            "xp1:0/i/t0/b/future",
            "xp1:0/i/t0/b/t2/qL.c",
            "xp1:3/i/t0/mW",
            "xp1:0/i/t1/mW",
            "xp1:0/i/t0/r1",
            "xp1:0/i/t0/b/x/r1",
            "xp1:0/i/t0/b/b/b/b/b/b/r1",
        ] {
            assert_eq!(necessary_path_form(path), None, "{path}");
        }
        assert_eq!(
            required_operand_forms(
                "semv.sequence.v1:match:_@xp1:0/i/t1/r1,xp1:0/i/t0/mW,reg1.class0;encode:x@expr0"
            ),
            8
        );
    }

    #[test]
    fn unsupported_member_sequence_preserves_only_exact_necessary_wrapper() {
        assert_eq!(
            required_operand_forms(
                "semv.sequence.v1:match:_@expr0,member_shape1.W;encode:x@expr0;fixup:y@expr1"
            ),
            0x56
        );
        assert_eq!(
            required_operand_forms("semv.sequence.v1:match:_@member_shape0.L;encode:x@expr0"),
            5
        );
        for predicate in [
            "member_shape1.",
            "member_shape1.W.extra",
            "member_shape.W",
            "member_shape3.W",
            "member_shape1W",
            "member_shape_1.W",
            "member1.W",
        ] {
            assert_eq!(
                required_operand_forms(&format!(
                    "semv.sequence.v1:match:_@{predicate};encode:x@indirect_tuple_value0.item0,indirect_tuple_value1.item0"
                )),
                0,
                "{predicate}"
            );
        }
    }

    #[test]
    fn filtered_tuple_arity_requires_an_executed_covering_leaf() {
        assert!(!filtered_tuple_arities_covered(&[
            Projection::TupleArity { operand: 0 },
            Projection::Constant(1),
        ]));
        assert!(!filtered_tuple_arities_covered(&[
            Projection::TupleArity { operand: 0 },
            Projection::TupleRegister {
                operand: 1,
                item: 0,
                class: 1
            },
        ]));
        assert!(filtered_tuple_arities_covered(&[
            Projection::TupleArity { operand: 0 },
            Projection::TupleRegister {
                operand: 0,
                item: 0,
                class: 1
            },
            Projection::TupleRegister {
                operand: 0,
                item: 1,
                class: 0
            },
        ]));
        assert!(filtered_tuple_arities_covered(&[
            Projection::TupleArity { operand: 0 },
            Projection::RequiredValueProgram {
                program: 7,
                context: None,
                source: Box::new(Projection::TupleValue {
                    operand: 0,
                    item: 0
                })
            },
        ]));
        assert!(filtered_tuple_arities_covered(&[
            Projection::TupleArity { operand: 0 },
            Projection::TupleNamedRegister {
                operand: 0,
                name: 7
            },
        ]));
        assert!(!filtered_tuple_arities_covered(&[
            Projection::TupleArityThree { operand: 0 },
            Projection::TupleNamedRegister {
                operand: 0,
                name: 7
            },
        ]));
        assert!(!filtered_tuple_arities_covered(&[
            Projection::TupleArity { operand: 0 },
            Projection::TupleArityThree { operand: 0 },
            Projection::TupleRegister {
                operand: 0,
                item: 0,
                class: 1
            },
        ]));
    }

    #[test]
    fn third_operand_call_arguments_preserve_indirection_and_bounds() {
        let programs = Programs::default();
        for argument in 0..=1 {
            let mut wire = Vec::new();
            assert!(write_projection(
                &mut wire,
                &Projection::CallArgumentIndirectRegister {
                    operand: 2,
                    argument,
                    class: 1,
                },
                &programs
            )
            .unwrap());
            assert_eq!(wire, [27, 2, 0, 1, 0, 0, 0, 0, 255, 255, 0, argument]);
        }
        let mut wire = Vec::new();
        assert!(!write_projection(
            &mut wire,
            &Projection::CallArgumentIndirectRegister {
                operand: 3,
                argument: 0,
                class: 1,
            },
            &programs
        )
        .unwrap());
        assert!(wire.is_empty());
        assert_eq!(
            required_operand_forms("semv.reject.v1:bad@indirect_reg2.class1"),
            0x100
        );
        assert_eq!(
            required_tuple_classes(
                "semv.reject.v1:bad@indirect_tuple_reg2.item1.class1,indirect_tuple_value2.item0"
            ),
            0x02000000
        );
    }

    #[test]
    fn constrained_register_wire_preserves_bounds_and_call_identity() {
        let programs = Programs::default();
        let mut wire = Vec::new();
        let pair = |alignment, callee| Projection::CallRegisterIndex {
            operand: 1,
            class: 4,
            argument: 0,
            pair: Some((alignment, callee)),
            shift: 0,
            mask: u16::MAX,
        };
        let bounded = |min, max| Projection::BoundedRegister {
            operand: 2,
            class: 0,
            min,
            max,
        };
        for invalid in [pair(3, 10), pair(2, MISSING), bounded(7, 6)] {
            assert!(!write_projection(&mut wire, &invalid, &programs).unwrap());
            assert!(wire.is_empty());
        }
        assert!(write_projection(&mut wire, &pair(2, 0x1234), &programs).unwrap());
        assert_eq!(wire, [33, 1, 0, 4, 2, 0, 255, 255, 255, 255, 18, 52]);
        wire.clear();
        assert!(write_projection(&mut wire, &pair(u8::MAX, 0x1234), &programs).unwrap());
        assert_eq!(wire, [33, 1, 0, 4, 255, 0, 255, 255, 255, 255, 18, 52]);
        wire.clear();
        let choice = Projection::CallRegisterIndex {
            operand: 1,
            class: 4,
            argument: 0,
            pair: Some((CALL_INDEX_DISTINCT_CHOICE, 0x1234)),
            shift: 0,
            mask: 12,
        };
        assert!(write_projection(&mut wire, &choice, &programs).unwrap());
        assert_eq!(wire, [33, 1, 0, 4, 254, 0, 0, 12, 255, 255, 18, 52]);
        wire.clear();
        assert!(write_projection(&mut wire, &bounded(1, 3), &programs).unwrap());
        assert_eq!(wire, [34, 2, 0, 0, 0, 1, 0, 3, 255, 255, 0, 0]);
    }

    #[test]
    fn compact_call_and_single_class_mask_wire_preserve_numeric_fields() {
        let programs = Programs::default();
        let mut wire = Vec::new();
        assert!(write_projection(
            &mut wire,
            &Projection::CallArgumentRegister {
                operand: 1,
                argument: 1,
                class: 2,
            },
            &programs
        )
        .unwrap());
        assert_eq!(wire, [24, 1, 0, 2, 0, 0, 0, 0, 255, 255, 0, 1]);
        wire.clear();
        assert!(write_projection(
            &mut wire,
            &Projection::RegisterMask {
                operand: 0,
                first_class: 2,
                first_shift: 0,
                second_class: u16::MAX,
                second_shift: 0,
                reverse: false,
            },
            &programs
        )
        .unwrap());
        assert_eq!(wire, [18, 0, 0, 2, 255, 255, 0, 0, 255, 255, 0, 0]);
        wire.clear();
        assert!(!write_projection(
            &mut wire,
            &Projection::RegisterMask {
                operand: 0,
                first_class: 2,
                first_shift: 0,
                second_class: u16::MAX,
                second_shift: 1,
                reverse: false,
            },
            &programs
        )
        .unwrap());
        assert!(wire.is_empty());
    }

    #[test]
    fn tuple_member_wire_preserves_qualifier_and_bounds() {
        let programs = Programs::default();
        let arities = tuple_arities([&Projection::TupleArityThree { operand: 1 }].into_iter());
        let mut wire = Vec::new();
        assert!(write_bound_projection(
            &mut wire,
            &Projection::TupleMember {
                operand: 1,
                item: 0,
                qualifier: 0x1234,
            },
            &programs,
            &arities
        )
        .unwrap());
        assert_eq!(wire, [37, 1, 0x12, 0x34, 0, 0, 0, 0, 255, 255, 3, 0]);
        assert!(!write_bound_projection(
            &mut wire,
            &Projection::TupleMember {
                operand: 1,
                item: 3,
                qualifier: 0x1234,
            },
            &programs,
            &arities
        )
        .unwrap());
    }

    #[test]
    fn tuple_wire_binds_register_first_pairs_and_rejects_invalid_bounds() {
        let mut programs = Programs::default();
        programs.qualifiers.insert(9, 2);
        let arities = tuple_arities([&Projection::TupleArity { operand: 0 }].into_iter());
        let mut wire = Vec::new();
        for projection in [
            Projection::TupleRegister {
                operand: 0,
                item: 0,
                class: 1,
            },
            Projection::TupleQualifiedRegister {
                operand: 0,
                item: 1,
                class: 0,
                qualifier: 9,
            },
        ] {
            assert!(write_bound_projection(&mut wire, &projection, &programs, &arities).unwrap());
        }
        assert_eq!(wire[0], 11);
        assert_eq!(&wire[4..8], &65536i32.to_be_bytes());
        assert_eq!(&wire[10..12], &[2, 0]);
        assert_eq!(wire[12], 13);
        assert_eq!(&wire[16..20], &65538i32.to_be_bytes());
        assert_eq!(&wire[22..24], &[2, 1]);
        let original = wire.clone();
        for item in [2, 3, 255] {
            let projection = Projection::TupleRegister {
                operand: 0,
                item,
                class: 1,
            };
            assert!(!write_bound_projection(&mut wire, &projection, &programs, &arities).unwrap());
            assert_eq!(wire, original);
        }
        let conflicting = tuple_arities(
            [
                &Projection::TupleArity { operand: 0 },
                &Projection::TupleArityThree { operand: 0 },
            ]
            .into_iter(),
        );
        assert!(!write_bound_projection(
            &mut wire,
            &Projection::TupleValue {
                operand: 0,
                item: 0
            },
            &programs,
            &conflicting
        )
        .unwrap());
        assert_eq!(wire, original);
    }

    #[test]
    fn bounded_sequence_wire_preserves_predicates_and_exact_tuple_projections() {
        let mut programs = Programs::default();
        programs
            .add(SemanticProgramKind::Encoding as u16, &[0xff])
            .unwrap();
        programs.semantics.insert(7, 0);
        programs.qualifiers.insert(9, 2);
        let stages = [
            SemanticStage {
                program: None,
                fixup: false,
                inputs: vec![
                    Projection::TupleArityThree { operand: 0 },
                    Projection::TupleQualifiedRegister {
                        operand: 0,
                        item: 2,
                        class: 4,
                        qualifier: 9,
                    },
                ],
            },
            SemanticStage {
                program: Some(7),
                fixup: false,
                inputs: vec![
                    Projection::TupleRegister {
                        operand: 0,
                        item: 1,
                        class: 1,
                    },
                    Projection::TupleValue {
                        operand: 0,
                        item: 0,
                    },
                ],
            },
        ];
        let mut wire = vec![0; 80];
        assert_eq!(
            write_sequence(
                &mut wire,
                &stages,
                &programs,
                &mut ProjectionArrays::default()
            )
            .unwrap(),
            Some(80)
        );
        assert_eq!(&wire[80..84], &[0, 0, 255, 255]);
        assert_eq!(&wire[92..96], &[1, 0, 0, 0]);
        assert_eq!(&wire[88..92], &104u32.to_be_bytes());
        assert_eq!(&wire[100..104], &128u32.to_be_bytes());
        assert_eq!(&wire[104..108], &[14, 0, 0, 3]);
        assert_eq!(&wire[116..120], &[13, 0, 0, 4]);
        assert_eq!(&wire[120..124], &65538i32.to_be_bytes());
        assert_eq!(&wire[126..128], &[3, 2]);
        assert_eq!(wire[128], 11);
        assert_eq!(&wire[138..140], &[3, 1]);
        assert_eq!(wire[140], 12);
        assert_eq!(&wire[150..152], &[3, 0]);
        let original = wire.clone();
        programs.rows[0].kind = SemanticProgramKind::Fixup as u16;
        assert_eq!(
            write_sequence(
                &mut wire,
                &stages,
                &programs,
                &mut ProjectionArrays::default()
            )
            .unwrap(),
            None
        );
        assert_eq!(wire, original, "non-encoding stages must not serialize");
        programs.rows[0].kind = SemanticProgramKind::Encoding as u16;
        for unsupported in [
            vec![stages[0].clone()],
            vec![stages[1].clone(), stages[0].clone()],
            vec![SemanticStage {
                program: Some(7),
                fixup: false,
                inputs: Vec::new(),
            }],
        ] {
            assert_eq!(
                write_sequence(
                    &mut wire,
                    &unsupported,
                    &programs,
                    &mut ProjectionArrays::default()
                )
                .unwrap(),
                None
            );
            assert_eq!(wire, original, "unsupported sequence must roll back");
        }
        programs.semantics.clear();
        let original = wire.clone();
        assert_eq!(
            write_sequence(
                &mut wire,
                &stages,
                &programs,
                &mut ProjectionArrays::default()
            )
            .unwrap(),
            None
        );
        assert_eq!(
            wire, original,
            "unsupported stage must leave no partial wire body"
        );
    }

    #[test]
    fn identity_scale_wire_preserves_predicate_identity_and_tuple_bounds() {
        let mut programs = Programs::default();
        programs
            .add(SemanticProgramKind::Encoding as u16, &[0xff])
            .unwrap();
        programs.semantics.insert(7, 0);
        programs.qualifiers.insert(9, 2);
        let stages = [
            SemanticStage {
                program: None,
                fixup: false,
                inputs: vec![
                    Projection::TupleQualifiedRegister {
                        operand: 0,
                        item: 1,
                        class: 4,
                        qualifier: 9,
                    },
                    Projection::TupleIdentityScale {
                        operand: 0,
                        item: 1,
                    },
                    Projection::TupleArity { operand: 0 },
                ],
            },
            SemanticStage {
                program: Some(7),
                fixup: false,
                inputs: vec![Projection::TupleQualifiedRegister {
                    operand: 0,
                    item: 1,
                    class: 4,
                    qualifier: 9,
                }],
            },
        ];
        let mut wire = vec![0; 80];
        assert_eq!(
            write_sequence(
                &mut wire,
                &stages,
                &programs,
                &mut ProjectionArrays::default()
            )
            .unwrap(),
            Some(80)
        );
        assert_eq!(&wire[84..86], &3u16.to_be_bytes());
        assert_eq!(&wire[104..108], &[13, 0, 0, 4]);
        assert_eq!(&wire[108..112], &[0, 1, 0, 2]);
        assert_eq!(&wire[114..116], &[2, 1]);
        assert_eq!(&wire[116..128], &[23, 0, 0, 1, 0, 0, 0, 0, 255, 255, 2, 1]);
        assert_eq!(&wire[128..132], &[14, 0, 0, 2]);
        assert_eq!(&wire[140..144], &[13, 0, 0, 4]);
        assert_eq!(&wire[144..148], &[0, 1, 0, 2]);
        assert_eq!(&wire[150..152], &[2, 1]);
        assert!(filtered_tuple_arities_covered(&stages[0].inputs));
        let original = wire.clone();
        for item in [2, 3, 255] {
            let mut invalid = stages.clone();
            invalid[0].inputs[1] = Projection::TupleIdentityScale { operand: 0, item };
            assert_eq!(
                write_sequence(
                    &mut wire,
                    &invalid,
                    &programs,
                    &mut ProjectionArrays::default()
                )
                .unwrap(),
                None
            );
            assert_eq!(wire, original, "invalid identity item must roll back");
        }
        let conflicting = tuple_arities(
            [
                &Projection::TupleArity { operand: 0 },
                &Projection::TupleArityThree { operand: 0 },
            ]
            .into_iter(),
        );
        assert!(!write_bound_projection(
            &mut wire,
            &Projection::TupleIdentityScale {
                operand: 0,
                item: 1
            },
            &programs,
            &conflicting,
        )
        .unwrap());
        assert_eq!(wire, original);
    }
}

#[cfg(test)]
#[path = "tests/compact_package_inventory.rs"]
mod compact_package_inventory;

fn numeric_state_requirement(requirement: Option<(u8, u32)>) -> (u16, u32) {
    requirement.map_or((u16::MAX, 0), |(key, value)| (u16::from(key), value))
}

fn write_state_plan(plan: &vm::binary_source_package::NumericStatePlan) -> Result<Vec<u8>, String> {
    let mut out = vec![0; 24];
    set_word(&mut out, 0, word(plan.defaults.len())?);
    set_word(&mut out, 2, word(plan.directives.len())?);
    set_word(&mut out, 4, word(plan.guards.len())?);
    set_word(&mut out, 6, word(plan.actions.len())?);
    set_long(&mut out, 8, 24);
    for value in &plan.defaults {
        out.extend_from_slice(&value.to_be_bytes());
    }
    let directives = out.len();
    set_long(&mut out, 12, long(directives)?);
    reserve(&mut out, plan.directives.len(), 12)?;
    let guards = out.len();
    set_long(&mut out, 16, long(guards)?);
    reserve(&mut out, plan.guards.len(), 8)?;
    let actions = long(out.len())?;
    set_long(&mut out, 20, actions);
    for action in &plan.actions {
        push_word(&mut out, action.head);
        out.extend([action.opcode, action.length, action.offset, action.mask]);
        push_word(&mut out, action.key);
        out.extend_from_slice(&action.value.to_be_bytes());
        let (key, value) = numeric_state_requirement(action.require);
        push_word(&mut out, key);
        push_word(&mut out, 0);
        out.extend_from_slice(&value.to_be_bytes());
    }
    for (index, directive) in plan.directives.iter().enumerate() {
        let row = directives + index * 12;
        set_word(&mut out, row, directive.head);
        set_word(
            &mut out,
            row + 2,
            match directive.shape {
                package::StateDirectiveShape::Named => 0,
                package::StateDirectiveShape::NoOperands => 1,
                package::StateDirectiveShape::Positional => 2,
                package::StateDirectiveShape::Keyed => 3,
            },
        );
        set_word(&mut out, row + 4, word(directive.options.len())?);
        let options = out.len();
        set_long(&mut out, row + 8, long(options)?);
        reserve(&mut out, directive.options.len(), 16)?;
        for (index, option) in directive.options.iter().enumerate() {
            let row = options + index * 16;
            set_word(&mut out, row, word(option.names.len())?);
            set_word(&mut out, row + 2, word(option.rules.len())?);
            set_word(&mut out, row + 4, u16::from(option.scalar_atoms));
            let names = long(out.len())?;
            set_long(&mut out, row + 8, names);
            for &name in &option.names {
                push_word(&mut out, name);
            }
            let rules = out.len();
            set_long(&mut out, row + 12, long(rules)?);
            reserve(&mut out, option.rules.len(), 24)?;
            for (index, rule) in option.rules.iter().enumerate() {
                let row = rules + index * 24;
                set_word(&mut out, row, word(rule.names.len())?);
                let flags = u16::from(rule.allowed) | (u16::from(rule.scalar.is_some()) << 1);
                set_word(&mut out, row + 2, flags);
                let (required_key, required_value) = numeric_state_requirement(rule.require);
                set_word(&mut out, row + 4, required_key);
                set_word(&mut out, row + 6, word(rule.writes.len())?);
                let (min, max) = rule.scalar.unwrap_or_default();
                set_long(&mut out, row + 8, min);
                set_long(&mut out, row + 12, max);
                set_long(&mut out, row + 16, required_value);
                let payload = long(out.len())?;
                set_long(&mut out, row + 20, payload);
                for &name in &rule.names {
                    push_word(&mut out, name);
                }
                for &(key, value) in &rule.writes {
                    push_word(&mut out, u16::from(key));
                    let (source, value) = match value {
                        package::StateWriteValue::Constant(value) => (0, value),
                        package::StateWriteValue::Scalar => (1, 0),
                    };
                    push_word(&mut out, source);
                    out.extend_from_slice(&value.to_be_bytes());
                }
            }
        }
    }
    for (index, guard) in plan.guards.iter().enumerate() {
        let row = guards + index * 8;
        set_word(&mut out, row, word(guard.clauses.len())?);
        let offset = long(out.len())?;
        set_long(&mut out, row + 4, offset);
        let clauses = out.len();
        reserve(&mut out, guard.clauses.len(), 12)?;
        for (index, clause) in guard.clauses.iter().enumerate() {
            let row = clauses + index * 12;
            set_word(&mut out, row, clause.key);
            set_word(&mut out, row + 2, word(clause.values.len())?);
            set_word(&mut out, row + 4, u16::from(clause.reject));
            let offset = long(out.len())?;
            set_long(&mut out, row + 8, offset);
            for value in &clause.values {
                out.extend_from_slice(&value.to_be_bytes());
            }
        }
    }
    Ok(out)
}

#[cfg(test)]
mod state_wire_tests {
    use super::*;
    use vm::binary_source_package::{
        NumericStateAction, NumericStateClause, NumericStateDirective, NumericStateGuard,
        NumericStateOption, NumericStatePlan, NumericStateRule,
    };
    #[test]
    fn numeric_state_wire_offsets_are_plan_relative() {
        let mut plan = NumericStatePlan::default();
        plan.defaults = vec![4, 0];
        plan.actions.push(NumericStateAction {
            head: 19,
            opcode: 0xaa,
            length: 2,
            offset: 1,
            mask: 0x10,
            key: 0,
            value: 7,
            require: Some((1, 2)),
        });
        plan.directives.push(NumericStateDirective {
            head: 17,
            shape: package::StateDirectiveShape::Named,
            options: vec![NumericStateOption {
                names: vec![],
                scalar_atoms: false,
                rules: vec![NumericStateRule {
                    names: vec![18],
                    allowed: true,
                    scalar: None,
                    require: None,
                    writes: vec![(1, package::StateWriteValue::Constant(1))],
                }],
            }],
        });
        plan.guards.push(NumericStateGuard {
            clauses: vec![NumericStateClause {
                reject: true,
                key: 0,
                values: vec![1, 2],
            }],
        });
        let wire = write_state_plan(&plan).unwrap();
        let word = |offset| u16::from_be_bytes(wire[offset..offset + 2].try_into().unwrap());
        let long = |offset| u32::from_be_bytes(wire[offset..offset + 4].try_into().unwrap());
        assert_eq!((word(0), word(2), word(4), word(6)), (2, 1, 1, 1));
        assert_eq!((long(8), long(12), long(16), long(20)), (24, 32, 44, 52));
        assert_eq!((long(24), long(28)), (4, 0));
        assert_eq!(
            (word(32), word(34), word(36), word(38), long(40)),
            (17, 0, 1, 0, 72)
        );
        assert_eq!((word(44), word(46), long(48)), (1, 0, 122));
        assert_eq!(word(52), 19);
        assert_eq!(&wire[54..58], &[0xaa, 2, 1, 0x10]);
        assert_eq!((word(58), long(60)), (0, 7));
        assert_eq!((word(64), word(66), long(68)), (1, 0, 2));
        assert_eq!(
            (word(72), word(74), word(76), long(80), long(84)),
            (0, 1, 0, 88, 88)
        );
        assert_eq!(
            (word(88), word(90), word(92), word(94)),
            (1, 1, u16::MAX, 1)
        );
        assert_eq!((long(96), long(100), long(104), long(108)), (0, 0, 0, 112));
        assert_eq!((word(112), word(114), word(116), long(118)), (18, 1, 0, 1));
        assert_eq!(
            (word(122), word(124), word(126), word(128), long(130)),
            (0, 2, 1, 0, 134)
        );
        assert_eq!((long(134), long(138)), (1, 2));
        assert_eq!(wire.len(), 142);
    }
}
