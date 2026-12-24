// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Assembler CPU family, CPU, and dialect registry.

use std::any::Any;
use std::collections::HashMap;

use crate::cpu::{CpuFamily, CpuType};
use crate::family::{AssemblerContext, EncodeResult, FamilyEncodeResult, FamilyParseError};
use opcore::parser::Expr;
use package::{
    DiagnosticDescriptor, ModeSelectorDescriptor, OpcpuCodecError, OperandRecordProgramDescriptor,
    OperandSourceFormDescriptor, RegisterEncodingDescriptor, SelectorProgramDescriptor,
    SemanticProgramDescriptor, StateProgramDescriptor, ValueProgramDescriptor, VmProgramDescriptor,
};

pub trait FamilyOperandSet: Send + Sync {
    fn as_any(&self) -> &dyn Any;
    fn clone_box(&self) -> Box<dyn FamilyOperandSet>;
}

impl Clone for Box<dyn FamilyOperandSet> {
    fn clone(&self) -> Self {
        self.clone_box()
    }
}

pub trait OperandSet: Send + Sync {
    fn as_any(&self) -> &dyn Any;
    fn clone_box(&self) -> Box<dyn OperandSet>;
    fn vm_encode_candidates(&self) -> Vec<VmEncodeCandidate> {
        Vec::new()
    }
}

impl Clone for Box<dyn OperandSet> {
    fn clone(&self) -> Self {
        self.clone_box()
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct VmEncodeCandidate {
    pub mode_key: String,
    pub operand_bytes: Vec<Vec<u8>>,
}

pub trait FamilyHandlerDyn: Send + Sync {
    fn family_id(&self) -> CpuFamily;
    fn parse_operands(
        &self,
        mnemonic: &str,
        exprs: &[Expr],
    ) -> Result<Box<dyn FamilyOperandSet>, FamilyParseError>;
    fn encode_family_operands(
        &self,
        canonical_mnemonic: &str,
        display_mnemonic: &str,
        operands: &dyn FamilyOperandSet,
        ctx: &dyn AssemblerContext,
    ) -> FamilyEncodeResult<Vec<u8>> {
        let _ = (canonical_mnemonic, display_mnemonic, operands, ctx);
        FamilyEncodeResult::NotFound
    }
    fn encode_instruction(
        &self,
        mnemonic: &str,
        operands: &dyn OperandSet,
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>>;
    fn is_register(&self, name: &str) -> bool;
    fn is_condition(&self, name: &str) -> bool;
    fn supports_rst(&self) -> bool {
        false
    }
}

pub trait CpuHandlerDyn: Send + Sync {
    fn cpu_id(&self) -> CpuType;
    fn family_id(&self) -> CpuFamily;
    fn resolve_operands(
        &self,
        mnemonic: &str,
        family_operands: &dyn FamilyOperandSet,
        ctx: &dyn AssemblerContext,
    ) -> Result<Box<dyn OperandSet>, String>;
    fn encode_instruction(
        &self,
        mnemonic: &str,
        operands: &dyn OperandSet,
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>>;
    fn supports_mnemonic(&self, mnemonic: &str) -> bool;
    fn max_program_address(&self) -> u32 {
        0xFFFF
    }
    fn native_word_size_bytes(&self) -> u32 {
        2
    }
    fn is_little_endian(&self) -> bool {
        true
    }
    fn runtime_state_defaults(&self) -> HashMap<String, u32> {
        HashMap::new()
    }
    fn update_runtime_state_after_encode(
        &self,
        _mnemonic: &str,
        _operands: &dyn OperandSet,
        _state: &mut HashMap<String, u32>,
    ) {
    }
    fn apply_runtime_directive(
        &self,
        _directive: &str,
        _operands: &[Expr],
        _ctx: &dyn AssemblerContext,
        _state: &mut HashMap<String, u32>,
    ) -> Result<bool, String> {
        Ok(false)
    }
}

pub trait DialectModule: Send + Sync {
    fn operand_source_forms(&self) -> Result<Vec<OperandSourceFormDescriptor>, OpcpuCodecError> {
        Ok(Vec::new())
    }

    fn dialect_id(&self) -> &'static str;
    /// Source spellings of existing directives for editor discovery. These
    /// aliases have no instruction forms or encoders in the package.
    fn directive_aliases(&self) -> &'static [&'static str] {
        &[]
    }
    fn family_id(&self) -> CpuFamily;
    fn form_mnemonics(&self) -> Vec<String> {
        Vec::new()
    }
    fn register_encodings(&self) -> Vec<RegisterEncodingDescriptor> {
        Vec::new()
    }
    fn selector_programs(&self) -> Result<Vec<SelectorProgramDescriptor>, OpcpuCodecError> {
        Ok(Vec::new())
    }
    fn instruction_programs(&self) -> Result<Vec<VmProgramDescriptor>, OpcpuCodecError> {
        Ok(Vec::new())
    }
    fn mode_selectors(&self) -> Result<Vec<ModeSelectorDescriptor>, OpcpuCodecError> {
        Ok(Vec::new())
    }
    fn diagnostics(&self) -> Vec<DiagnosticDescriptor> {
        Vec::new()
    }
    fn map_mnemonic(
        &self,
        mnemonic: &str,
        operands: &dyn FamilyOperandSet,
    ) -> Option<(String, Box<dyn FamilyOperandSet>)>;
}

pub trait CpuValidator: Send + Sync {
    fn validate_instruction(
        &self,
        _mnemonic: &str,
        _operands: &dyn OperandSet,
        _ctx: &dyn AssemblerContext,
    ) -> Result<(), String> {
        Ok(())
    }
}

/// How an opted-in family spelling enters the existing assembler.
pub enum SourceHandling<'a> {
    /// Keep the source spelling for ordinary statement or CPU resolution.
    AsWritten,
    /// Parse the replacement through the normal directive path.
    Lower,
    /// Verify a caller-relative dependency before offering an editor rewrite.
    LocalFile(&'a str, &'static str),
}

/// A verified token edit in the original line. Byte offsets are UTF-8 boundaries.
pub struct SourceRewrite<'a> {
    pub token: std::ops::Range<usize>,
    pub replacement: &'static str,
    pub handling: SourceHandling<'a>,
}

impl<'a> SourceRewrite<'a> {
    pub fn local_include(&self) -> Option<(&'a str, &'static str)> {
        match self.handling {
            SourceHandling::LocalFile(path, reason) => Some((path, reason)),
            _ => None,
        }
    }

    /// Build a physical-line fix-it after verifying any local dependency.
    pub fn fixit(&self, file: Option<String>, line: u32) -> types::diagnostics::Fixit {
        types::diagnostics::Fixit {
            file,
            line,
            col_start: Some(self.token.start + 1),
            col_end: Some(self.token.end + 1),
            replacement: self.replacement.into(),
            applicability: "machine-applicable".into(),
        }
    }
}

/// Most scanner errors are final. Only a verified statement-only form can
/// wait for a matching definition. Neither case provides a migration edit.
#[derive(Clone, Copy, Debug)]
pub enum SourceIssue {
    Invalid(&'static str),
    RequiresStatement(&'static str),
}

impl SourceIssue {
    pub fn reason(self) -> &'static str {
        match self {
            Self::Invalid(reason) | Self::RequiresStatement(reason) => reason,
        }
    }
}

/// Reviewed, self-contained statement bodies that can be pasted at a call site.
/// A module name alone cannot establish that an imported body is safe.
#[derive(Clone, Copy)]
pub struct InlineLibrary {
    pub module: &'static str,
    pub source: &'static str,
    pub statements: &'static [&'static str],
}

/// Physical call information for an active family source adapter.
pub struct TranslationSite<'a> {
    pub file: Option<String>,
    pub skipping: bool,
    pub cpu: CpuType,
    pub optimizations: Option<&'a str>,
    pub visible: &'a dyn Fn(&str) -> bool,
    pub has_search_roots: bool,
    pub unexpanded: Option<&'a str>,
}

/// Fallback for non-UTF-8 sources only. The family verifies the physical header.
pub type SourceDecoder = fn(types::source_map::SourceSyntax, &[u8]) -> Option<String>;

/// Notation state for one module, source profile and active CPU family.
/// A translated span has exactly one row per original row for source mapping.
pub trait SourceTranslator {
    /// May a reviewed caller-relative binary fall back to explicit search roots?
    fn search_binary_roots(&self, _file: &Option<String>) -> bool {
        false
    }

    /// Query active declarations so far in this pass. A symbol with only a
    /// prior pass value does not count. The adapter decides when to ask.
    fn translate(
        &mut self,
        lines: &[String],
        site: TranslationSite<'_>,
        continuation: &dyn Fn(usize) -> bool,
        declared: &dyn Fn(&str) -> Result<bool, &'static str>,
    ) -> Result<Option<Vec<String>>, &'static str>;
}

/// A reviewed, opt-in spelling for a bundled statement. Only the owning
/// family, source grammar and library may see a selected binding.
#[derive(Clone, Copy)]
pub struct SyntaxAlias {
    pub syntax: types::source_map::SourceSyntax,
    pub module: &'static str,
    pub statement: &'static str,
    pub spelling: &'static str,
}

type AliasScope = (CpuFamily, types::source_map::SourceSyntax, &'static str);

/// Family-selected fallback for a single call, never a module-wide import.
/// The selector returns the exact source keyword, so explicitly visible
/// statements retain precedence and ordinary instructions keep their grammar.
#[derive(Clone, Copy)]
pub struct ImplicitLibrary {
    pub library: InlineLibrary,
    pub select: for<'a> fn(&'a str, &[SyntaxAlias]) -> Option<&'a str>,
}

/// Layout-dependent selection for an opt-in preset. The selected instruction
/// still traverses ordinary validation and package encoding.
pub type InstructionSelector = fn(
    &str,
    &[Expr],
    Option<usize>,
    &dyn AssemblerContext,
) -> Result<Option<(String, Vec<Expr>)>, String>;

#[derive(Clone, Copy)]
pub struct SourceAdapter {
    pub select_instruction: Option<InstructionSelector>,
    /// Private module variables whose :?= tests this pass's declarations.
    pub pass_local_variables: &'static [&'static str],
    pub implicit_libraries: &'static [ImplicitLibrary],
    pub translator: fn() -> Box<dyn SourceTranslator>,
    /// Physical code before a profile-specific trailing comment.
    pub editor_code: fn(&str) -> &str,
    pub include_target: fn(&str) -> Option<String>,
    pub inline_libraries: &'static [InlineLibrary],
    pub scan: fn(&str) -> Result<Option<SourceRewrite<'_>>, SourceIssue>,
    pub validator: opcore::macro_processor::StatementValidator,
}

pub trait FamilyModule: Send + Sync {
    /// Recognize a family-proven external displacement in the final encoding.
    /// Return the expression and byte offset of the signed big-endian field.
    fn external_displacement16<'a>(
        &self,
        _mnemonic: &str,
        _operands: &'a [Expr],
        _bytes: &[u8],
    ) -> Option<(&'a Expr, u32)> {
        None
    }

    fn source_decoder(&self) -> Option<SourceDecoder> {
        None
    }

    fn syntax_aliases(&self) -> &'static [SyntaxAlias] {
        &[]
    }

    /// Named groups of reviewed aliases. Resolving a group does not enable
    /// its source grammar or change the active CPU.
    fn syntax_optimization_aliases(&self, _name: &str) -> Option<&'static [SyntaxAlias]> {
        None
    }

    /// File notation is separate from the selected instruction dialect.
    fn source_adapter(&self, _syntax: types::source_map::SourceSyntax) -> Option<SourceAdapter> {
        None
    }
    fn family_id(&self) -> CpuFamily;
    fn family_cpu_id(&self) -> Option<CpuType> {
        None
    }
    fn family_cpu_name(&self) -> Option<&'static str> {
        None
    }
    fn cpu_names(&self, registry: &AsmRegistry) -> Vec<String> {
        registry.family_cpu_names(self.family_id())
    }
    fn canonical_dialect(&self) -> &'static str;
    fn register_ids(&self) -> &'static [&'static str] {
        &[]
    }
    fn register_encodings(&self) -> Vec<RegisterEncodingDescriptor> {
        Vec::new()
    }
    fn form_mnemonics(&self) -> Vec<String> {
        Vec::new()
    }
    fn value_programs(&self) -> Result<Vec<ValueProgramDescriptor>, OpcpuCodecError> {
        Ok(Vec::new())
    }
    fn semantic_programs(&self) -> Result<Vec<SemanticProgramDescriptor>, OpcpuCodecError> {
        Ok(Vec::new())
    }
    fn operand_source_forms(&self) -> Result<Vec<OperandSourceFormDescriptor>, OpcpuCodecError> {
        Ok(Vec::new())
    }
    fn operand_record_programs(
        &self,
    ) -> Result<Vec<OperandRecordProgramDescriptor>, OpcpuCodecError> {
        Ok(Vec::new())
    }
    fn selector_programs(&self) -> Result<Vec<SelectorProgramDescriptor>, OpcpuCodecError> {
        Ok(Vec::new())
    }
    fn state_programs(&self) -> Result<Vec<StateProgramDescriptor>, OpcpuCodecError> {
        Ok(Vec::new())
    }
    fn instruction_programs(&self) -> Result<Vec<VmProgramDescriptor>, OpcpuCodecError> {
        Ok(Vec::new())
    }
    fn mode_selectors(&self) -> Result<Vec<ModeSelectorDescriptor>, OpcpuCodecError> {
        Ok(Vec::new())
    }
    fn diagnostics(&self) -> Vec<DiagnosticDescriptor> {
        Vec::new()
    }
    fn dialects(&self) -> Vec<Box<dyn DialectModule>>;
    fn handler(&self) -> Box<dyn FamilyHandlerDyn>;
}

pub trait CpuModule: Send + Sync {
    fn cpu_id(&self) -> CpuType;
    fn family_id(&self) -> CpuFamily;
    fn cpu_name(&self) -> &'static str;
    fn cpu_aliases(&self) -> &'static [&'static str] {
        &[]
    }
    fn default_dialect(&self) -> &'static str;
    /// Whether this CPU has a portable implementation suitable for package export.
    fn supports_package_export(&self) -> bool {
        true
    }
    fn register_ids(&self) -> &'static [&'static str] {
        &[]
    }
    fn register_encodings(&self) -> Vec<RegisterEncodingDescriptor> {
        Vec::new()
    }
    fn form_mnemonics(&self) -> Vec<String> {
        Vec::new()
    }
    fn value_programs(&self) -> Result<Vec<ValueProgramDescriptor>, OpcpuCodecError> {
        Ok(Vec::new())
    }
    fn operand_source_forms(&self) -> Result<Vec<OperandSourceFormDescriptor>, OpcpuCodecError> {
        Ok(Vec::new())
    }
    fn operand_record_programs(
        &self,
    ) -> Result<Vec<OperandRecordProgramDescriptor>, OpcpuCodecError> {
        Ok(Vec::new())
    }
    fn selector_programs(&self) -> Result<Vec<SelectorProgramDescriptor>, OpcpuCodecError> {
        Ok(Vec::new())
    }
    fn state_programs(&self) -> Result<Vec<StateProgramDescriptor>, OpcpuCodecError> {
        Ok(Vec::new())
    }
    fn instruction_programs(&self) -> Result<Vec<VmProgramDescriptor>, OpcpuCodecError> {
        Ok(Vec::new())
    }
    fn mode_selectors(&self) -> Result<Vec<ModeSelectorDescriptor>, OpcpuCodecError> {
        Ok(Vec::new())
    }
    fn diagnostics(&self) -> Vec<DiagnosticDescriptor> {
        Vec::new()
    }
    fn runtime_directive_ids(&self) -> &'static [&'static str] {
        &[]
    }
    fn handler(&self) -> Box<dyn CpuHandlerDyn>;
    fn validator(&self) -> Option<Box<dyn CpuValidator>> {
        None
    }
}

#[derive(Debug, Clone)]
pub enum RegistryError {
    MissingFamily(CpuFamily),
    MissingCpu(CpuType),
    MissingDialect { family: CpuFamily, dialect: String },
}

impl std::fmt::Display for RegistryError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::MissingFamily(fam) => write!(f, "no handler registered for family {:?}", fam),
            Self::MissingCpu(cpu) => write!(f, "no handler registered for CPU {:?}", cpu),
            Self::MissingDialect { family, dialect } => {
                write!(
                    f,
                    "no dialect '{}' registered for family {:?}",
                    dialect, family
                )
            }
        }
    }
}

impl std::error::Error for RegistryError {}

pub struct ResolvedPipeline<'a> {
    pub family_id: CpuFamily,
    pub cpu_id: CpuType,
    pub dialect_id: String,
    pub family: Box<dyn FamilyHandlerDyn>,
    pub cpu: Box<dyn CpuHandlerDyn>,
    pub dialect: &'a dyn DialectModule,
    pub validator: Option<Box<dyn CpuValidator>>,
}

/// Identity of a fixed module set. A registry built from this definition can
/// use its precomputed package until a module is registered or replaced.
pub struct RegistryDefinition(pub fn(&mut AsmRegistry));

impl RegistryDefinition {
    pub fn instantiate(&'static self) -> AsmRegistry {
        let mut registry = AsmRegistry::new();
        (self.0)(&mut registry);
        registry.definition = Some(self);
        registry
    }

    pub fn matches(&'static self, registry: &AsmRegistry) -> bool {
        registry
            .definition
            .is_some_and(|source| std::ptr::eq(source, self))
    }
}

pub struct AsmRegistry {
    definition: Option<&'static RegistryDefinition>,
    families: HashMap<CpuFamily, Box<dyn FamilyModule>>,
    cpus: HashMap<CpuType, Box<dyn CpuModule>>,
    dialects: HashMap<(CpuFamily, String), Box<dyn DialectModule>>,
    cpu_names: HashMap<String, CpuType>,
    syntax_aliases: HashMap<AliasScope, Vec<SyntaxAlias>>,
    syntax_preset: Option<String>,
}

impl Default for AsmRegistry {
    fn default() -> Self {
        Self::new()
    }
}

impl AsmRegistry {
    pub fn new() -> Self {
        Self {
            definition: None,
            families: HashMap::new(),
            cpus: HashMap::new(),
            dialects: HashMap::new(),
            cpu_names: HashMap::new(),
            syntax_aliases: HashMap::new(),
            syntax_preset: None,
        }
    }

    pub fn register_family(&mut self, module: Box<dyn FamilyModule>) {
        self.definition = None;
        let family_id = module.family_id();
        for dialect in module.dialects() {
            let key = (family_id, normalize_dialect(dialect.dialect_id()));
            self.dialects.insert(key, dialect);
        }
        if let (Some(cpu_id), Some(cpu_name)) = (module.family_cpu_id(), module.family_cpu_name()) {
            self.cpu_names.insert(normalize_cpu_name(cpu_name), cpu_id);
        }
        self.families.insert(family_id, module);
    }

    pub fn register_cpu(&mut self, module: Box<dyn CpuModule>) {
        self.definition = None;
        let cpu_id = module.cpu_id();
        self.cpu_names
            .insert(normalize_cpu_name(module.cpu_name()), cpu_id);
        for alias in module.cpu_aliases() {
            self.cpu_names.insert(normalize_cpu_name(alias), cpu_id);
        }
        self.cpus.insert(cpu_id, module);
    }

    pub fn resolve_cpu_name(&self, name: &str) -> Option<CpuType> {
        self.cpu_names.get(&normalize_cpu_name(name)).copied()
    }

    pub fn cpu_display_name(&self, cpu: CpuType) -> Option<&'static str> {
        self.cpus.get(&cpu).map(|module| module.cpu_name())
    }

    pub fn family_cpu_names(&self, family: CpuFamily) -> Vec<String> {
        let mut names: Vec<String> = self
            .cpus
            .values()
            .filter(|module| module.family_id() == family)
            .map(|module| module.cpu_name().to_string())
            .collect();

        if let Some(module) = self.families.get(&family) {
            if let Some(cpu_name) = module.family_cpu_name() {
                names.push(cpu_name.to_string());
            }
        }

        names.sort();
        names.dedup();
        names
    }

    pub fn cpu_names_for_family(&self, family: CpuFamily) -> Vec<String> {
        self.family_cpu_names(family)
    }

    pub fn cpu_name_list(&self) -> Vec<String> {
        let mut names: Vec<String> = self.cpu_names.keys().cloned().collect();
        names.sort();
        names
    }

    pub fn family_ids(&self) -> Vec<CpuFamily> {
        let mut families: Vec<CpuFamily> = self.families.keys().copied().collect();
        families.sort_by_key(|family| family.as_str());
        families
    }

    pub fn supports_package_export(&self, cpu: CpuType) -> bool {
        self.cpus
            .get(&cpu)
            .is_some_and(|module| module.supports_package_export())
    }

    pub fn cpu_ids(&self) -> Vec<CpuType> {
        let mut cpus: Vec<CpuType> = self.cpus.keys().copied().collect();
        cpus.sort_by_key(|cpu| cpu.as_str());
        cpus
    }

    pub fn source_decoder(&self, cpu: CpuType) -> Option<SourceDecoder> {
        self.families
            .get(&self.cpu_family_id(cpu)?)?
            .source_decoder()
    }

    pub fn syntax_preset(&self) -> Option<&str> {
        self.syntax_preset.as_deref()
    }

    /// Keep a named preset distinct from its fixed bindings in cache keys.
    /// The family may also choose forms which depend on layout.
    pub fn syntax_preset_choice(&self, name: &str) -> Result<Vec<String>, String> {
        self.syntax_optimization_aliases(name)?;
        Ok(vec![format!("@{}", name.to_ascii_lowercase())])
    }

    /// Expand a family-owned preset before constructing the build request.
    /// The ordinary alias resolver still validates and scopes every binding.
    pub fn syntax_optimization_aliases(&self, name: &str) -> Result<Vec<String>, String> {
        let mut groups = self
            .families
            .values()
            .filter_map(|family| family.syntax_optimization_aliases(name));
        let Some(aliases) = groups.next() else {
            return Err(format!("Unsupported --syntax-optimizations '{name}'"));
        };
        if groups.next().is_some() {
            return Err(format!("Ambiguous --syntax-optimizations '{name}'"));
        }
        Ok(aliases
            .iter()
            .map(|alias| format!("{}={}", alias.statement, alias.spelling))
            .collect())
    }

    /// Resolve choices once per build, including for files which opt into a
    /// different grammar or CPU than the root. Never modify package dialects.
    pub fn set_syntax_aliases(&mut self, choices: &[String]) -> Result<(), String> {
        let preset = match choices {
            [choice] => choice.strip_prefix('@'),
            _ => None,
        };
        let expanded = preset
            .map(|name| self.syntax_optimization_aliases(name))
            .transpose()?;
        let choices = expanded.as_deref().unwrap_or(choices);
        let mut selected: HashMap<AliasScope, Vec<SyntaxAlias>> = HashMap::new();
        for choice in choices {
            let Some((statement, spelling)) = choice.split_once('=') else {
                return Err(format!(
                    "Expected --syntax-alias STATEMENT=KEYWORD, got '{choice}'"
                ));
            };
            let mut candidates = self.families.values().flat_map(|family| {
                family.syntax_aliases().iter().filter_map(move |alias| {
                    (alias.statement.eq_ignore_ascii_case(statement)
                        && alias.spelling.eq_ignore_ascii_case(spelling))
                    .then_some((family.family_id(), *alias))
                })
            });
            let Some((family, alias)) = candidates.next() else {
                return Err(format!("Unsupported --syntax-alias '{choice}'"));
            };
            if candidates.next().is_some() {
                return Err(format!("Ambiguous --syntax-alias '{choice}'"));
            }
            let bindings = selected
                .entry((family, alias.syntax, alias.module))
                .or_default();
            if bindings
                .iter()
                .any(|other| other.spelling.eq_ignore_ascii_case(spelling))
            {
                return Err(format!("Duplicate --syntax-alias for '{spelling}'"));
            }
            bindings.push(alias);
        }
        self.syntax_preset = preset.map(str::to_ascii_lowercase);
        self.syntax_aliases = selected;
        Ok(())
    }

    pub fn selected_syntax_aliases(
        &self,
        family: CpuFamily,
        syntax: types::source_map::SourceSyntax,
        module: &'static str,
    ) -> &[SyntaxAlias] {
        self.syntax_aliases
            .get(&(family, syntax, module))
            .map_or(&[], Vec::as_slice)
    }

    pub fn external_displacement16<'a>(
        &self,
        cpu: CpuType,
        mnemonic: &str,
        operands: &'a [Expr],
        bytes: &[u8],
    ) -> Option<(&'a Expr, u32)> {
        self.families
            .get(&self.cpu_family_id(cpu)?)?
            .external_displacement16(mnemonic, operands, bytes)
    }

    pub fn source_adapter(
        &self,
        cpu: CpuType,
        syntax: types::source_map::SourceSyntax,
    ) -> Option<SourceAdapter> {
        self.families
            .get(&self.cpu_family_id(cpu)?)?
            .source_adapter(syntax)
    }

    pub fn canonical_dialect_for_family(&self, family: CpuFamily) -> Option<&'static str> {
        self.families
            .get(&family)
            .map(|module| module.canonical_dialect())
    }

    pub fn family_value_programs(
        &self,
        family: CpuFamily,
    ) -> Result<Vec<ValueProgramDescriptor>, OpcpuCodecError> {
        self.families
            .get(&family)
            .map(|module| module.value_programs())
            .unwrap_or_else(|| Ok(Vec::new()))
    }

    pub fn family_semantic_programs(
        &self,
        family: CpuFamily,
    ) -> Result<Vec<SemanticProgramDescriptor>, OpcpuCodecError> {
        self.families
            .get(&family)
            .map(|module| module.semantic_programs())
            .unwrap_or_else(|| Ok(Vec::new()))
    }

    pub fn cpu_value_programs(
        &self,
        cpu: CpuType,
    ) -> Result<Vec<ValueProgramDescriptor>, OpcpuCodecError> {
        self.cpus
            .get(&cpu)
            .map(|module| module.value_programs())
            .unwrap_or_else(|| Ok(Vec::new()))
    }

    pub fn family_operand_source_forms(
        &self,
        family: CpuFamily,
    ) -> Result<Vec<OperandSourceFormDescriptor>, OpcpuCodecError> {
        self.families
            .get(&family)
            .map(|module| module.operand_source_forms())
            .unwrap_or_else(|| Ok(Vec::new()))
    }
    pub fn cpu_operand_source_forms(
        &self,
        cpu: CpuType,
    ) -> Result<Vec<OperandSourceFormDescriptor>, OpcpuCodecError> {
        self.cpus
            .get(&cpu)
            .map(|module| module.operand_source_forms())
            .unwrap_or_else(|| Ok(Vec::new()))
    }
    pub fn family_operand_record_programs(
        &self,
        family: CpuFamily,
    ) -> Result<Vec<OperandRecordProgramDescriptor>, OpcpuCodecError> {
        self.families
            .get(&family)
            .map(|module| module.operand_record_programs())
            .unwrap_or_else(|| Ok(Vec::new()))
    }

    pub fn cpu_operand_record_programs(
        &self,
        cpu: CpuType,
    ) -> Result<Vec<OperandRecordProgramDescriptor>, OpcpuCodecError> {
        self.cpus
            .get(&cpu)
            .map(|module| module.operand_record_programs())
            .unwrap_or_else(|| Ok(Vec::new()))
    }

    pub fn family_selector_programs(
        &self,
        family: CpuFamily,
    ) -> Result<Vec<SelectorProgramDescriptor>, OpcpuCodecError> {
        self.families
            .get(&family)
            .map(|module| module.selector_programs())
            .unwrap_or_else(|| Ok(Vec::new()))
    }

    pub fn cpu_selector_programs(
        &self,
        cpu: CpuType,
    ) -> Result<Vec<SelectorProgramDescriptor>, OpcpuCodecError> {
        self.cpus
            .get(&cpu)
            .map(|module| module.selector_programs())
            .unwrap_or_else(|| Ok(Vec::new()))
    }

    pub fn family_state_programs(
        &self,
        family: CpuFamily,
    ) -> Result<Vec<StateProgramDescriptor>, OpcpuCodecError> {
        self.families
            .get(&family)
            .map(|module| module.state_programs())
            .unwrap_or_else(|| Ok(Vec::new()))
    }

    pub fn cpu_state_programs(
        &self,
        cpu: CpuType,
    ) -> Result<Vec<StateProgramDescriptor>, OpcpuCodecError> {
        self.cpus
            .get(&cpu)
            .map(|module| module.state_programs())
            .unwrap_or_else(|| Ok(Vec::new()))
    }

    pub fn family_instruction_programs(
        &self,
        family: CpuFamily,
    ) -> Result<Vec<VmProgramDescriptor>, OpcpuCodecError> {
        self.families
            .get(&family)
            .map(|module| module.instruction_programs())
            .unwrap_or_else(|| Ok(Vec::new()))
    }

    pub fn cpu_instruction_programs(
        &self,
        cpu: CpuType,
    ) -> Result<Vec<VmProgramDescriptor>, OpcpuCodecError> {
        self.cpus
            .get(&cpu)
            .map(|module| module.instruction_programs())
            .unwrap_or_else(|| Ok(Vec::new()))
    }

    pub fn family_mode_selectors(
        &self,
        family: CpuFamily,
    ) -> Result<Vec<ModeSelectorDescriptor>, OpcpuCodecError> {
        self.families
            .get(&family)
            .map(|module| module.mode_selectors())
            .unwrap_or_else(|| Ok(Vec::new()))
    }

    pub fn cpu_mode_selectors(
        &self,
        cpu: CpuType,
    ) -> Result<Vec<ModeSelectorDescriptor>, OpcpuCodecError> {
        self.cpus
            .get(&cpu)
            .map(|module| module.mode_selectors())
            .unwrap_or_else(|| Ok(Vec::new()))
    }

    pub fn dialect_operand_source_forms(
        &self,
        family: CpuFamily,
        dialect: &str,
    ) -> Result<Vec<OperandSourceFormDescriptor>, OpcpuCodecError> {
        self.dialects
            .get(&(family, normalize_dialect(dialect)))
            .map(|module| module.operand_source_forms())
            .unwrap_or_else(|| Ok(Vec::new()))
    }

    pub fn dialect_selector_programs(
        &self,
        family: CpuFamily,
        dialect: &str,
    ) -> Result<Vec<SelectorProgramDescriptor>, OpcpuCodecError> {
        let key = (family, normalize_dialect(dialect));
        self.dialects
            .get(&key)
            .map(|module| module.selector_programs())
            .unwrap_or_else(|| Ok(Vec::new()))
    }

    pub fn dialect_instruction_programs(
        &self,
        family: CpuFamily,
        dialect: &str,
    ) -> Result<Vec<VmProgramDescriptor>, OpcpuCodecError> {
        let key = (family, normalize_dialect(dialect));
        self.dialects
            .get(&key)
            .map(|module| module.instruction_programs())
            .unwrap_or_else(|| Ok(Vec::new()))
    }

    pub fn dialect_mode_selectors(
        &self,
        family: CpuFamily,
        dialect: &str,
    ) -> Result<Vec<ModeSelectorDescriptor>, OpcpuCodecError> {
        let key = (family, normalize_dialect(dialect));
        self.dialects
            .get(&key)
            .map(|module| module.mode_selectors())
            .unwrap_or_else(|| Ok(Vec::new()))
    }

    pub fn package_diagnostics(
        &self,
        families: &[CpuFamily],
        cpus: &[CpuType],
    ) -> Vec<DiagnosticDescriptor> {
        let mut diagnostics = Vec::new();
        for family in families {
            if let Some(module) = self.families.get(family) {
                diagnostics.extend(module.diagnostics());
            }
        }
        for cpu in cpus {
            if let Some(module) = self.cpus.get(cpu) {
                diagnostics.extend(module.diagnostics());
            }
        }
        for ((family, _), module) in &self.dialects {
            if families.contains(family) {
                diagnostics.extend(module.diagnostics());
            }
        }
        diagnostics
    }

    pub fn dialect_ids_for_family(&self, family: CpuFamily) -> Vec<String> {
        let mut ids: Vec<String> = self
            .dialects
            .keys()
            .filter(|(fam, _)| *fam == family)
            .map(|(_, dialect)| dialect.clone())
            .collect();
        ids.sort();
        ids.dedup();
        ids
    }

    pub fn cpu_default_dialect(&self, cpu: CpuType) -> Option<&'static str> {
        self.cpus.get(&cpu).map(|module| module.default_dialect())
    }

    pub fn cpu_family_id(&self, cpu: CpuType) -> Option<CpuFamily> {
        self.cpus.get(&cpu).map(|module| module.family_id())
    }

    pub fn family_register_ids(&self, family: CpuFamily) -> Vec<String> {
        let Some(module) = self.families.get(&family) else {
            return Vec::new();
        };
        let mut ids: Vec<String> = module
            .register_ids()
            .iter()
            .map(|id| (*id).to_string())
            .collect();
        ids.sort_by_key(|id| id.to_ascii_lowercase());
        ids.dedup_by(|left, right| left.eq_ignore_ascii_case(right));
        ids
    }

    pub fn family_register_encodings(&self, family: CpuFamily) -> Vec<RegisterEncodingDescriptor> {
        self.families
            .get(&family)
            .map(|module| module.register_encodings())
            .unwrap_or_default()
    }

    pub fn cpu_register_ids(&self, cpu: CpuType) -> Vec<String> {
        let Some(module) = self.cpus.get(&cpu) else {
            return Vec::new();
        };
        let mut ids: Vec<String> = module
            .register_ids()
            .iter()
            .map(|id| (*id).to_string())
            .collect();
        ids.sort_by_key(|id| id.to_ascii_lowercase());
        ids.dedup_by(|left, right| left.eq_ignore_ascii_case(right));
        ids
    }

    pub fn cpu_register_encodings(&self, cpu: CpuType) -> Vec<RegisterEncodingDescriptor> {
        self.cpus
            .get(&cpu)
            .map(|module| module.register_encodings())
            .unwrap_or_default()
    }

    pub fn dialect_register_encodings(
        &self,
        family: CpuFamily,
        dialect: &str,
    ) -> Vec<RegisterEncodingDescriptor> {
        self.dialects
            .get(&(family, normalize_dialect(dialect)))
            .map(|module| module.register_encodings())
            .unwrap_or_default()
    }

    pub fn family_form_mnemonics(&self, family: CpuFamily) -> Vec<String> {
        let Some(module) = self.families.get(&family) else {
            return Vec::new();
        };
        let mut ids = module.form_mnemonics();
        ids.sort_by_key(|id| id.to_ascii_lowercase());
        ids.dedup_by(|left, right| left.eq_ignore_ascii_case(right));
        ids
    }

    pub fn cpu_form_mnemonics(&self, cpu: CpuType) -> Vec<String> {
        let Some(module) = self.cpus.get(&cpu) else {
            return Vec::new();
        };
        let mut ids = module.form_mnemonics();
        ids.sort_by_key(|id| id.to_ascii_lowercase());
        ids.dedup_by(|left, right| left.eq_ignore_ascii_case(right));
        ids
    }

    pub fn cpu_runtime_directive_ids(&self, cpu: CpuType) -> Vec<String> {
        let Some(module) = self.cpus.get(&cpu) else {
            return Vec::new();
        };
        let mut ids: Vec<String> = module
            .runtime_directive_ids()
            .iter()
            .map(|id| (*id).to_string())
            .collect();
        ids.sort_by_key(|id| id.to_ascii_lowercase());
        ids.dedup_by(|left, right| left.eq_ignore_ascii_case(right));
        ids
    }

    pub fn dialect_form_mnemonics(&self, family: CpuFamily, dialect: &str) -> Vec<String> {
        let key = (family, normalize_dialect(dialect));
        let Some(module) = self.dialects.get(&key) else {
            return Vec::new();
        };
        let mut ids = module.form_mnemonics();
        ids.sort_by_key(|id| id.to_ascii_lowercase());
        ids.dedup_by(|left, right| left.eq_ignore_ascii_case(right));
        ids
    }

    pub fn resolve_pipeline(
        &self,
        cpu: CpuType,
        dialect_override: Option<&str>,
    ) -> Result<ResolvedPipeline<'_>, RegistryError> {
        let cpu_module = self.cpus.get(&cpu).ok_or(RegistryError::MissingCpu(cpu))?;
        let family_id = cpu_module.family_id();
        let family_module = self
            .families
            .get(&family_id)
            .ok_or(RegistryError::MissingFamily(family_id))?;

        let selected = if let Some(override_id) = dialect_override {
            self.lookup_dialect(family_id, override_id).ok_or_else(|| {
                RegistryError::MissingDialect {
                    family: family_id,
                    dialect: override_id.to_string(),
                }
            })?
        } else if let Some(dialect) = self.lookup_dialect(family_id, cpu_module.default_dialect()) {
            dialect
        } else {
            self.lookup_dialect(family_id, family_module.canonical_dialect())
                .ok_or_else(|| RegistryError::MissingDialect {
                    family: family_id,
                    dialect: family_module.canonical_dialect().to_string(),
                })?
        };

        Ok(ResolvedPipeline {
            family_id,
            cpu_id: cpu,
            dialect_id: selected.dialect_id().to_string(),
            family: family_module.handler(),
            cpu: cpu_module.handler(),
            dialect: selected,
            validator: cpu_module.validator(),
        })
    }

    fn lookup_dialect(&self, family: CpuFamily, dialect: &str) -> Option<&dyn DialectModule> {
        let key = (family, normalize_dialect(dialect));
        self.dialects.get(&key).map(|dialect| dialect.as_ref())
    }
}

#[doc(hidden)]
pub type ModuleRegistry = AsmRegistry;

fn normalize_dialect(dialect: &str) -> String {
    dialect.to_ascii_lowercase()
}

fn normalize_cpu_name(name: &str) -> String {
    name.to_ascii_lowercase()
}

#[cfg(test)]
mod tests {
    use super::*;
    use types::symbol::SymbolTable;

    const TEST_FAMILY: CpuFamily = CpuFamily::new("test_family");
    const TEST_CPU: CpuType = CpuType::new("test_cpu");
    const OTHER_CPU: CpuType = CpuType::new("other_cpu");
    const TEST_RUNTIME_KEY: &str = "test.runtime";

    struct StubFamilyOperandSet;
    impl FamilyOperandSet for StubFamilyOperandSet {
        fn as_any(&self) -> &dyn Any {
            self
        }
        fn clone_box(&self) -> Box<dyn FamilyOperandSet> {
            Box::new(StubFamilyOperandSet)
        }
    }

    struct StubOperandSet;
    impl OperandSet for StubOperandSet {
        fn as_any(&self) -> &dyn Any {
            self
        }
        fn clone_box(&self) -> Box<dyn OperandSet> {
            Box::new(StubOperandSet)
        }
    }

    struct StubFamilyHandler;
    impl FamilyHandlerDyn for StubFamilyHandler {
        fn family_id(&self) -> CpuFamily {
            TEST_FAMILY
        }
        fn parse_operands(
            &self,
            _mnemonic: &str,
            _exprs: &[Expr],
        ) -> Result<Box<dyn FamilyOperandSet>, FamilyParseError> {
            Ok(Box::new(StubFamilyOperandSet))
        }
        fn encode_instruction(
            &self,
            _mnemonic: &str,
            _operands: &dyn OperandSet,
            _ctx: &dyn AssemblerContext,
        ) -> EncodeResult<Vec<u8>> {
            EncodeResult::NotFound
        }
        fn is_register(&self, _name: &str) -> bool {
            false
        }
        fn is_condition(&self, _name: &str) -> bool {
            false
        }
    }

    struct StubCpuHandler;
    impl CpuHandlerDyn for StubCpuHandler {
        fn cpu_id(&self) -> CpuType {
            TEST_CPU
        }
        fn family_id(&self) -> CpuFamily {
            TEST_FAMILY
        }
        fn resolve_operands(
            &self,
            _mnemonic: &str,
            _family_operands: &dyn FamilyOperandSet,
            _ctx: &dyn AssemblerContext,
        ) -> Result<Box<dyn OperandSet>, String> {
            Ok(Box::new(StubOperandSet))
        }
        fn encode_instruction(
            &self,
            _mnemonic: &str,
            _operands: &dyn OperandSet,
            _ctx: &dyn AssemblerContext,
        ) -> EncodeResult<Vec<u8>> {
            EncodeResult::NotFound
        }
        fn supports_mnemonic(&self, _mnemonic: &str) -> bool {
            false
        }
        fn native_word_size_bytes(&self) -> u32 {
            3
        }
        fn max_program_address(&self) -> u32 {
            0x01FF_FFFF
        }
        fn is_little_endian(&self) -> bool {
            false
        }
        fn runtime_state_defaults(&self) -> HashMap<String, u32> {
            let mut state = HashMap::new();
            state.insert(TEST_RUNTIME_KEY.to_string(), 7);
            state
        }
        fn update_runtime_state_after_encode(
            &self,
            mnemonic: &str,
            _operands: &dyn OperandSet,
            state: &mut HashMap<String, u32>,
        ) {
            if mnemonic.eq_ignore_ascii_case("PING") {
                state.insert(TEST_RUNTIME_KEY.to_string(), 9);
            }
        }
        fn apply_runtime_directive(
            &self,
            directive: &str,
            _operands: &[Expr],
            _ctx: &dyn AssemblerContext,
            state: &mut HashMap<String, u32>,
        ) -> Result<bool, String> {
            if directive.eq_ignore_ascii_case("STATE") {
                state.insert(TEST_RUNTIME_KEY.to_string(), 11);
                return Ok(true);
            }
            Ok(false)
        }
    }

    struct StubContext {
        symbols: SymbolTable,
    }

    impl StubContext {
        fn new() -> Self {
            Self {
                symbols: SymbolTable::new(),
            }
        }
    }

    impl AssemblerContext for StubContext {
        fn eval_expr(&self, _expr: &Expr) -> Result<i64, String> {
            Ok(0)
        }

        fn symbols(&self) -> &SymbolTable {
            &self.symbols
        }

        fn has_symbol(&self, _name: &str) -> bool {
            false
        }

        fn symbol_is_finalized(&self, _name: &str) -> Option<bool> {
            None
        }

        fn current_address(&self) -> u32 {
            0
        }

        fn pass(&self) -> u8 {
            1
        }
    }

    struct StubDialect;
    impl DialectModule for StubDialect {
        fn dialect_id(&self) -> &'static str {
            "test_dialect"
        }
        fn family_id(&self) -> CpuFamily {
            TEST_FAMILY
        }
        fn form_mnemonics(&self) -> Vec<String> {
            vec!["alt".to_string(), "ALT".to_string()]
        }
        fn map_mnemonic(
            &self,
            _mnemonic: &str,
            _operands: &dyn FamilyOperandSet,
        ) -> Option<(String, Box<dyn FamilyOperandSet>)> {
            None
        }
    }

    struct StubFamilyModule;
    impl FamilyModule for StubFamilyModule {
        fn family_id(&self) -> CpuFamily {
            TEST_FAMILY
        }
        fn canonical_dialect(&self) -> &'static str {
            "test_dialect"
        }
        fn register_ids(&self) -> &'static [&'static str] {
            &["B", "a", "A"]
        }
        fn form_mnemonics(&self) -> Vec<String> {
            vec!["mov".to_string(), "MOV".to_string(), "add".to_string()]
        }
        fn dialects(&self) -> Vec<Box<dyn DialectModule>> {
            vec![Box::new(StubDialect)]
        }
        fn handler(&self) -> Box<dyn FamilyHandlerDyn> {
            Box::new(StubFamilyHandler)
        }
    }

    struct StubCpuModule;
    impl CpuModule for StubCpuModule {
        fn cpu_id(&self) -> CpuType {
            TEST_CPU
        }
        fn family_id(&self) -> CpuFamily {
            TEST_FAMILY
        }
        fn cpu_name(&self) -> &'static str {
            "TestCpu"
        }
        fn cpu_aliases(&self) -> &'static [&'static str] {
            &["test_alias", "test16"]
        }
        fn default_dialect(&self) -> &'static str {
            "test_dialect"
        }
        fn register_ids(&self) -> &'static [&'static str] {
            &["Z", "ix", "IX"]
        }
        fn form_mnemonics(&self) -> Vec<String> {
            vec!["rim".to_string(), "RIM".to_string(), "sim".to_string()]
        }
        fn runtime_directive_ids(&self) -> &'static [&'static str] {
            &["assume", "ASSUME", "xl"]
        }
        fn handler(&self) -> Box<dyn CpuHandlerDyn> {
            Box::new(StubCpuHandler)
        }
    }

    #[test]
    fn register_and_resolve_cpu_name() {
        let mut reg = ModuleRegistry::new();
        reg.register_family(Box::new(StubFamilyModule));
        reg.register_cpu(Box::new(StubCpuModule));

        assert_eq!(reg.resolve_cpu_name("testcpu"), Some(TEST_CPU));
        assert!(reg.resolve_cpu_name("nonexistent").is_none());
    }

    #[test]
    fn resolve_cpu_name_is_case_insensitive() {
        let mut reg = ModuleRegistry::new();
        reg.register_family(Box::new(StubFamilyModule));
        reg.register_cpu(Box::new(StubCpuModule));

        assert_eq!(reg.resolve_cpu_name("TESTCPU"), Some(TEST_CPU));
        assert_eq!(reg.resolve_cpu_name("TestCpu"), Some(TEST_CPU));
        assert_eq!(reg.resolve_cpu_name("testcpu"), Some(TEST_CPU));
    }

    #[test]
    fn resolve_cpu_alias_name_maps_to_cpu() {
        let mut reg = ModuleRegistry::new();
        reg.register_family(Box::new(StubFamilyModule));
        reg.register_cpu(Box::new(StubCpuModule));

        assert_eq!(reg.resolve_cpu_name("test_alias"), Some(TEST_CPU));
        assert_eq!(reg.resolve_cpu_name("TEST16"), Some(TEST_CPU));
    }

    #[test]
    fn resolve_pipeline_succeeds() {
        let mut reg = ModuleRegistry::new();
        reg.register_family(Box::new(StubFamilyModule));
        reg.register_cpu(Box::new(StubCpuModule));

        let pipeline = reg.resolve_pipeline(TEST_CPU, None);
        assert!(pipeline.is_ok());
        let p = pipeline.expect("pipeline should resolve");
        assert_eq!(p.family_id, TEST_FAMILY);
        assert_eq!(p.cpu_id, TEST_CPU);
        assert_eq!(p.dialect_id, "test_dialect");
        assert_eq!(p.family.family_id(), TEST_FAMILY);
        assert_eq!(p.cpu.cpu_id(), TEST_CPU);
        assert_eq!(p.dialect.dialect_id(), "test_dialect");
    }

    #[test]
    fn pipeline_exposes_cpu_runtime_hooks() {
        let mut reg = ModuleRegistry::new();
        reg.register_family(Box::new(StubFamilyModule));
        reg.register_cpu(Box::new(StubCpuModule));

        let p = reg.resolve_pipeline(TEST_CPU, None).expect("pipeline");
        assert_eq!(p.cpu.max_program_address(), 0x01FF_FFFF);
        assert_eq!(p.cpu.native_word_size_bytes(), 3);
        assert!(!p.cpu.is_little_endian());
        let mut state = p.cpu.runtime_state_defaults();
        assert_eq!(state.get(TEST_RUNTIME_KEY).copied(), Some(7));
        p.cpu
            .update_runtime_state_after_encode("PING", &StubOperandSet, &mut state);
        assert_eq!(state.get(TEST_RUNTIME_KEY).copied(), Some(9));
        let ctx = StubContext::new();
        let handled = p
            .cpu
            .apply_runtime_directive("STATE", &[], &ctx, &mut state)
            .expect("runtime directive");
        assert!(handled);
        assert_eq!(state.get(TEST_RUNTIME_KEY).copied(), Some(11));
    }

    #[test]
    fn resolve_pipeline_missing_cpu_returns_error() {
        let reg = ModuleRegistry::new();
        let result = reg.resolve_pipeline(TEST_CPU, None);
        assert!(result.is_err());
    }

    #[test]
    fn resolve_pipeline_missing_dialect_returns_error() {
        let mut reg = ModuleRegistry::new();
        reg.register_family(Box::new(StubFamilyModule));
        reg.register_cpu(Box::new(StubCpuModule));

        let result = reg.resolve_pipeline(TEST_CPU, Some("nonexistent"));
        assert!(result.is_err());
    }

    #[test]
    fn cpu_name_list_returns_registered_names() {
        let mut reg = ModuleRegistry::new();
        reg.register_family(Box::new(StubFamilyModule));
        reg.register_cpu(Box::new(StubCpuModule));

        let names = reg.cpu_name_list();
        assert!(names.contains(&"testcpu".to_string()));
    }

    #[test]
    fn cpu_display_name_returns_correct_name() {
        let mut reg = ModuleRegistry::new();
        reg.register_cpu(Box::new(StubCpuModule));

        assert_eq!(reg.cpu_display_name(TEST_CPU), Some("TestCpu"));
        assert_eq!(reg.cpu_display_name(OTHER_CPU), None);
    }

    #[test]
    fn registry_metadata_accessors_return_expected_values() {
        let mut reg = ModuleRegistry::new();
        reg.register_family(Box::new(StubFamilyModule));
        reg.register_cpu(Box::new(StubCpuModule));

        assert_eq!(reg.family_ids(), vec![TEST_FAMILY]);
        assert_eq!(reg.cpu_ids(), vec![TEST_CPU]);
        assert_eq!(
            reg.canonical_dialect_for_family(TEST_FAMILY),
            Some("test_dialect")
        );
        assert_eq!(
            reg.dialect_ids_for_family(TEST_FAMILY),
            vec!["test_dialect".to_string()]
        );
        assert_eq!(reg.cpu_default_dialect(TEST_CPU), Some("test_dialect"));
        assert_eq!(reg.cpu_family_id(TEST_CPU), Some(TEST_FAMILY));
        assert_eq!(
            reg.family_register_ids(TEST_FAMILY),
            vec!["a".to_string(), "B".to_string()]
        );
        assert_eq!(
            reg.cpu_register_ids(TEST_CPU),
            vec!["ix".to_string(), "Z".to_string()]
        );
        assert_eq!(
            reg.family_form_mnemonics(TEST_FAMILY),
            vec!["add".to_string(), "mov".to_string()]
        );
        assert_eq!(
            reg.cpu_form_mnemonics(TEST_CPU),
            vec!["rim".to_string(), "sim".to_string()]
        );
        assert_eq!(
            reg.cpu_runtime_directive_ids(TEST_CPU),
            vec!["assume".to_string(), "xl".to_string()]
        );
        assert_eq!(
            reg.dialect_form_mnemonics(TEST_FAMILY, "TEST_DIALECT"),
            vec!["alt".to_string()]
        );

        assert!(reg
            .canonical_dialect_for_family(CpuFamily::new("none"))
            .is_none());
        assert!(reg
            .dialect_ids_for_family(CpuFamily::new("none"))
            .is_empty());
        assert!(reg.cpu_default_dialect(OTHER_CPU).is_none());
        assert!(reg.cpu_family_id(OTHER_CPU).is_none());
        assert!(reg.family_register_ids(CpuFamily::new("none")).is_empty());
        assert!(reg.cpu_register_ids(OTHER_CPU).is_empty());
        assert!(reg.family_form_mnemonics(CpuFamily::new("none")).is_empty());
        assert!(reg.cpu_form_mnemonics(OTHER_CPU).is_empty());
        assert!(reg.cpu_runtime_directive_ids(OTHER_CPU).is_empty());
        assert!(reg
            .dialect_form_mnemonics(CpuFamily::new("none"), "none")
            .is_empty());
    }

    #[test]
    fn registry_error_display() {
        let err = RegistryError::MissingCpu(TEST_CPU);
        assert!(err.to_string().contains("CPU"));
        let err = RegistryError::MissingFamily(TEST_FAMILY);
        assert!(err.to_string().contains("family"));
        let err = RegistryError::MissingDialect {
            family: TEST_FAMILY,
            dialect: "z80".to_string(),
        };
        assert!(err.to_string().contains("dialect"));
    }
}
