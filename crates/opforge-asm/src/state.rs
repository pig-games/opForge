// SPDX-License-Identifier: GPL-3.0-or-later

use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use opcore::scope::ScopeStack;
use registry::cpu::CpuType;
use registry::registry::ModuleRegistry;
use registry::syntax::{register_checker_none, RegisterChecker};
use types::asm_value::StructField;
use types::symbol::SymbolVisibility;

use crate::error::{AsmError, Diagnostic, Fixit};
use crate::output::{PlacementDirective, RegionState, RootMetadata, SectionState};
use opcore::parser::ParseError;

#[derive(Debug, Clone)]
pub struct EncodingScopeState {
    pub definition_name: String,
    pub previous_active_encoding: String,
}

#[derive(Debug, Default)]
pub struct AsmDiagnosticsState {
    pub line_warnings: Vec<Diagnostic>,
    pub last_error: Option<AsmError>,
    pub last_error_column: Option<usize>,
    pub last_error_help: Option<String>,
    pub last_error_fixits: Vec<Fixit>,
    pub last_parser_error: Option<ParseError>,
}

impl AsmDiagnosticsState {
    #[must_use]
    pub fn new() -> Self {
        Self::default()
    }

    pub(crate) fn begin_line(&mut self) {
        self.line_warnings.clear();
        self.last_error = None;
        self.last_error_column = None;
        self.last_error_help = None;
        self.last_error_fixits.clear();
        self.last_parser_error = None;
    }
}

/// Frozen relocation meaning of a scalar assignment at its source position.
pub(crate) use types::asm_value::ScalarProvenance as SymbolRelocation;

#[derive(Debug, Default)]
pub struct AsmLayoutState {
    pub sections: HashMap<String, SectionState>,
    // Completed prior-pass extents reserve contributions appearing after .place.
    pub placement_size_hints: HashMap<String, u32>,
    pub placed_sizes: HashMap<String, u32>,
    pub regions: HashMap<String, RegionState>,
    pub placement_directives: Vec<PlacementDirective>,
    pub section_symbol_sections: HashMap<String, String>,
    pub concrete_section_declarations: HashSet<String>,
    pub absolute_constant_symbols: HashSet<String>,
    pub(crate) symbol_relocations: HashMap<String, SymbolRelocation>,
    pub section_stack: Vec<Option<String>>,
    // Belongs to this opening, never to the named section on reopen.
    pub(crate) auto_close_section: bool,
    pub current_section: Option<String>,
}

#[derive(Debug, Clone)]
pub(crate) struct ReachableBlock {
    pub symbol: String,
    pub module: Option<String>,
    pub section: Option<String>,
    pub first_line: u32,
    pub last_line: u32,
}

#[derive(Debug, Clone, Default)]
pub(crate) struct ReachableBlockRelayout {
    pub skipped_lines: HashSet<u32>,
    pub virtual_origins: HashMap<String, u32>,
    pub mapped_sections: HashMap<String, String>,
    // Concrete bases from the previous sizing traversal, including sections
    // without a mapped source whose labels may move after an earlier target grows.
    pub placement_bases: HashMap<String, u32>,
}

impl ReachableBlockRelayout {
    // Retain symbol seeds, but recompute retained extents and region placement.
    // Previous high-water marks must not reserve bytes pruned by this replay.
    pub fn reset_mapped_placement(
        &self,
        sections: &mut HashMap<String, SectionState>,
        regions: &mut HashMap<String, RegionState>,
    ) {
        if self.mapped_sections.is_empty() {
            return;
        }
        for region in regions.values_mut() {
            region.cursor = region.start;
            region.placed.clear();
        }
        for (name, section) in sections {
            section.max_pc = 0;
            section.layout_placed = false;
            section.base_addr = None;
            if section.logical {
                if let Some(origin) = self.virtual_origins.get(name) {
                    section.start_pc = *origin;
                }
            }
        }
    }

    // Only changed geometry requests another bounded layout pass. Unchanged
    // mappings keep the existing one-pass path and its reachability budget.
    pub fn refresh_mapped_origins(&mut self, sections: &HashMap<String, SectionState>) -> bool {
        if self.mapped_sections.is_empty() {
            return false;
        }
        let mut changed = false;
        for (name, section) in sections {
            if let Some(base) = section.base_addr {
                changed |= self.placement_bases.insert(name.clone(), base) != Some(base);
            }
        }
        for (source, target) in &self.mapped_sections {
            if source.eq_ignore_ascii_case(target) {
                continue;
            }
            if let Some(section) = sections.get(target) {
                if let Some(origin) = section.base_addr.unwrap_or(0).checked_add(section.max_pc) {
                    changed |= self.virtual_origins.insert(source.clone(), origin) != Some(origin);
                }
            }
        }
        changed
    }
}

#[derive(Debug, Clone)]
pub(crate) struct PendingUnitReference {
    pub source: Option<String>,
    pub name: String,
    pub candidates: Vec<String>,
    pub module: Option<String>,
    pub section: Option<String>,
}

impl AsmLayoutState {
    #[must_use]
    pub fn new() -> Self {
        Self {
            sections: HashMap::new(),
            placement_size_hints: HashMap::new(),
            placed_sizes: HashMap::new(),
            regions: HashMap::new(),
            placement_directives: Vec::new(),
            section_symbol_sections: HashMap::new(),
            concrete_section_declarations: HashSet::new(),
            absolute_constant_symbols: HashSet::new(),
            symbol_relocations: HashMap::new(),
            section_stack: Vec::new(),
            auto_close_section: false,
            current_section: None,
        }
    }
}

#[derive(Default, Clone)]
pub struct AsmSymbolScopeState {
    pub scope_stack: ScopeStack,
    pub visibility_stack: Vec<SymbolVisibility>,
    pub module_active: Option<String>,
    pub module_scope_depth: usize,
    pub saw_explicit_module: bool,
    pub top_level_content_seen: bool,
}

impl AsmSymbolScopeState {
    #[must_use]
    pub fn new() -> Self {
        Self {
            scope_stack: ScopeStack::new(),
            visibility_stack: vec![SymbolVisibility::Private],
            module_active: None,
            module_scope_depth: 0,
            saw_explicit_module: false,
            top_level_content_seen: false,
        }
    }
}

pub struct AsmOutputState {
    pub root_metadata: RootMetadata,
    pub in_meta_block: bool,
    pub in_output_block: bool,
    pub output_cpu_block: Option<String>,
    pub hunk_imports_seen: bool,
    /// Inverse of the declaration map, consumed at label definition during emission.
    pub pending_exports: std::collections::BTreeMap<String, (String, u32)>,
}

impl AsmOutputState {
    #[must_use]
    pub fn new(root_metadata: RootMetadata) -> Self {
        Self {
            root_metadata,
            in_meta_block: false,
            in_output_block: false,
            output_cpu_block: None,
            hunk_imports_seen: false,
            pending_exports: Default::default(),
        }
    }
}

pub struct AsmCpuModeState {
    pub program_address_max: u32,
    pub word_size_bytes: u32,
    pub little_endian: bool,
    pub state_flags: HashMap<String, u32>,
}

impl AsmCpuModeState {
    #[must_use]
    pub fn new(registry: &ModuleRegistry, cpu: CpuType) -> Self {
        Self::new_with_model(registry, cpu, None)
    }

    #[must_use]
    pub fn new_with_model(
        registry: &ModuleRegistry,
        cpu: CpuType,
        model: Option<&vm::vm_opasm::HierarchyExecutionModel>,
    ) -> Self {
        let resolved = registry.resolve_pipeline(cpu, None).ok();
        let package_state = model.and_then(|model| {
            let resolved = model.resolve_pipeline(cpu.as_str(), None).ok()?;
            model
                .initial_unique_package_state(&resolved, cpu.as_str())
                .ok()
                .flatten()
        });
        let package_execution_properties = model
            .and_then(|model| model.cpu_execution_properties(cpu.as_str()).ok())
            .flatten();
        Self {
            program_address_max: resolved
                .as_ref()
                .map(|pipeline| pipeline.cpu.max_program_address())
                .unwrap_or(0xFFFF),
            word_size_bytes: resolved
                .as_ref()
                .map(|pipeline| pipeline.cpu.native_word_size_bytes().max(1))
                .unwrap_or(2),
            little_endian: package_execution_properties
                .map(|properties| properties.data_little_endian)
                .or_else(|| {
                    resolved
                        .as_ref()
                        .map(|pipeline| pipeline.cpu.is_little_endian())
                })
                .unwrap_or(true),
            state_flags: package_state.unwrap_or_else(|| {
                resolved
                    .as_ref()
                    .map(|pipeline| pipeline.cpu.runtime_state_defaults())
                    .unwrap_or_default()
            }),
        }
    }
}

#[must_use]
pub fn build_register_checker(registry: &ModuleRegistry, cpu: CpuType) -> RegisterChecker {
    match registry.resolve_pipeline(cpu, None) {
        Ok(pipeline) => {
            let family = pipeline.family;
            Arc::new(move |ident: &str| family.is_register(ident) || family.is_condition(ident))
        }
        Err(_) => register_checker_none(),
    }
}

#[must_use]
pub fn build_package_register_checker(
    model: &vm::vm_opasm::HierarchyExecutionModel,
    cpu: CpuType,
) -> Option<RegisterChecker> {
    model
        .resolve_pipeline(cpu.as_str(), None)
        .ok()
        .map(|resolved| model.register_checker_for_resolved(&resolved))
}

pub struct ActiveStructDefinition {
    pub name: String,
    pub open_line: u32,
    pub fields: Vec<StructField>,
    pub size: u32,
}

impl ActiveStructDefinition {
    #[must_use]
    pub fn new(name: String, open_line: u32) -> Self {
        Self {
            name,
            open_line,
            fields: Vec::new(),
            size: 0,
        }
    }
}
