// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

use crate as asm;
use crate::line::{
    repetition, AsmLine, AsmProfilePhase, CachedRuntimeParseResult, RuntimeLineRouter,
    RuntimeParseCache,
};
#[path = "repetition_trace.rs"]
pub(crate) mod repetition_trace;
use crate::phase_profile::{self, PhaseBucket};
use crate::prepared_line::{PreparedLine, PreparedSource};
use crate::repetition_driver::{
    execute_lines as execute_repetition_lines, RegularLineExecution, RepetitionPass,
    UnscopedRepeatKind,
};
use crate::state::{PendingUnitReference, ReachableBlock, ReachableBlockRelayout};
use asm::error::{AsmError, AsmErrorKind, Diagnostic, LineStatus, PassCounts, Severity};
use asm::listing::{ListingLine, ListingWriter};
use asm::output::{
    HunkListingSections, LinkerOutputDirective, Pass2Image, RegionState, RootMetadata, SectionKind,
    SectionState,
};
use families::{
    register_intel8080_family_stack, register_mos6502_family_stack,
    register_motorola68000_family_stack, register_motorola6800_family_stack,
};
use registry::cpu::CpuType;
use registry::registry::ModuleRegistry;
use repetition_trace::LoopReplayState;
use std::collections::{HashMap, HashSet};
use std::convert::Infallible;
use std::io::Write;
use std::rc::Rc;
use std::sync::OnceLock;
use std::time::{Duration, Instant};
use types::image::ImageStore;
use types::lockstep::LockstepReport;
use types::processing::LineProcessingTrace;
use types::symbol::{
    ImportedSymbolResolution, LogicalSectionContract, LogicalSectionKind, ModuleImport,
    ReachableUnit, SymbolProfileStatSnapshot, SymbolTable, SymbolVisibility,
};
use vm::output_components::BUILTIN_OUTPUTS;
use vm::output_model::{LinkerOutputFormat, IMPLICIT_HUNK_CODE_SECTION_NAME};
use vm::vm_opasm::HierarchyExecutionModel;

fn build_default_registry_for_tests() -> ModuleRegistry {
    let mut registry = ModuleRegistry::new();
    register_intel8080_family_stack(&mut registry);
    register_mos6502_family_stack(&mut registry);
    register_motorola6800_family_stack(&mut registry);
    register_motorola68000_family_stack(&mut registry);
    registry
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AcquiredModuleUse {
    pub owner: String,
    pub spec: opcore::modules::UseDirectiveSpec,
    pub params: HashMap<String, types::asm_value::AsmValue>,
    pub span: opcore::tokenizer::Span,
    pub origin: types::source_map::SourceOrigin,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AcquiredModuleSource {
    pub owner: Option<String>,
    pub lines: Vec<String>,
    pub origins: Vec<types::source_map::SourceOrigin>,
}

#[derive(Debug, Default, PartialEq, Eq)]
pub struct AcquiredModuleGraph {
    pub uses: Vec<AcquiredModuleUse>,
    pub sources: Vec<AcquiredModuleSource>,
    pub sites: Vec<types::source_map::AcquiredGraphSite>,
}

pub struct Assembler {
    pub symbols: SymbolTable,
    pub image: ImageStore,
    pub sections: HashMap<String, SectionState>,
    // Append lengths from the latest engine retry, indexed by declaration.
    measured_section_lengths: Vec<usize>,
    pub regions: HashMap<String, RegionState>,
    pub section_symbol_sections: HashMap<String, String>,
    pub concrete_section_declarations: HashSet<String>,
    pub absolute_constant_symbols: HashSet<String>,
    symbol_relocations: HashMap<String, crate::state::SymbolRelocation>,
    scalar_value_symbols: HashMap<String, i64>,
    // Certified typed constants and executed iteration records seed forward
    // references without carrying current-traversal owner certificates.
    typed_value_observations: HashMap<String, types::asm_value::AsmValue>,
    pub diagnostics: Vec<Diagnostic>,
    pub cpu: CpuType,
    initial_cpu: CpuType,
    pub registry: ModuleRegistry,
    pub root_metadata: RootMetadata,
    pub module_macro_names: HashMap<String, HashMap<String, SymbolVisibility>>,
    pub module_template_seeds: HashMap<String, opcore::macro_processor::MacroProcessor>,
    pub module_parameters: types::asm_value::ModuleParameters,
    pub loop_iteration_trace_pass1: Vec<(u32, u32)>,
    pub max_loop_iterations: u32,
    pub opasm_package_path: Option<std::path::PathBuf>,
    pub runtime_line_router: Option<Rc<dyn RuntimeLineRouter>>,
    runtime_execution_model: Option<HierarchyExecutionModel>,
    runtime_family_models: Option<Rc<crate::runtime_model::FamilyRuntimeModels>>,
    runtime_parse_cache: Rc<std::cell::RefCell<RuntimeParseCache>>,
    prepared_source: Option<PreparedSource>,
    binary_resources: Option<Rc<std::cell::RefCell<crate::binary_resources::BinaryResources>>>,
    acquired_graph_probe: Option<AcquiredModuleGraph>,
    collect_runtime_traces: bool,
    pub runtime_processing_traces: Vec<(u8, u32, LineProcessingTrace)>,
    pub runtime_lockstep_report: LockstepReport,
    implicit_hunk_output_requested: bool,
    constant_layout_changed: bool,
    instruction_choices: Vec<crate::line::InstructionChoice>,
    input_symbol_names: HashSet<String>,
    loop_replay: LoopReplayState,
    qualified_reachability_profile: QualifiedReachabilityProfile,
    module_timing_profile: ModuleTimingProfile,
    schema_replay_uses: Vec<crate::line::SchemaReplayUse>,
    pruned_schemas: Vec<crate::line::SchemaReplaySnapshot>,
    declaration_block_owners: HashMap<String, Option<String>>,
    reachable_blocks: Vec<ReachableBlock>,
    block_relayout: Option<Rc<ReachableBlockRelayout>>,
}

const MAX_LAYOUT_STABILIZATION_PASSES: usize = 8;

#[derive(Clone, Copy, PartialEq, Eq)]
enum SectionPayload {
    Keep,
    Measure,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum LayoutPass {
    Probe,
    Initial,
    Retry(SectionPayload),
}

#[derive(Debug, Clone, PartialEq, Eq)]
#[allow(clippy::type_complexity)]
struct LayoutStabilitySnapshot {
    instruction_choices: Vec<crate::line::InstructionChoice>,
    symbols: Vec<(String, u32, Option<i64>, bool, bool, Option<String>)>,
    sections: Vec<(
        String,
        u32,
        u32,
        u32,
        bool,
        u32,
        vm::output_model::SectionKind,
        Option<String>,
        Option<u32>,
    )>,
    regions: Vec<(String, u32, u32, u32, u32, Vec<String>)>,
}

#[derive(Debug, Default, Clone)]
struct QualifiedReachabilityIndexes {
    reachable_units: Vec<ReachableUnit>,
    reachable_units_by_import: HashMap<(String, String), Vec<usize>>,
}

#[derive(Debug, Default, Clone)]
struct QualifiedReachabilityProfile {
    pass1_total_time: Duration,
    pass2_total_time: Duration,
    index_build_time: Duration,
    index_build_count: usize,
    validation_time: Duration,
    validation_count: usize,
    apply_section_maps_time: Duration,
    apply_section_maps_count: usize,
}

#[derive(Debug, Default, Clone)]
struct ModuleTimingStat {
    duration: Duration,
    lines: usize,
}

#[derive(Debug, Default, Clone)]
struct ModuleTimingProfile {
    pass1: HashMap<String, ModuleTimingStat>,
    pass2: HashMap<String, ModuleTimingStat>,
}

struct ExecuteRegularLinePass1Context<'a, 'b> {
    asm_line: &'a mut AsmLine<'b>,
    src: &'a str,
    line_num: u32,
    addr: &'a mut u32,
    parsed_line: Option<CachedRuntimeParseResult>,
    prepared_line: Option<&'a PreparedLine>,
    counts: &'a mut PassCounts,
    diagnostics: &'a mut Vec<Diagnostic>,
    module_timing_profile: &'a mut ModuleTimingProfile,
    pass_num: u8,
}

impl QualifiedReachabilityIndexes {
    fn build(symbols: &SymbolTable, profile: &mut QualifiedReachabilityProfile) -> Self {
        let reachable_units = symbols.reachable_units_from_root_references();
        let index_build_started_at = Instant::now();
        let mut reachable_units_by_import: HashMap<(String, String), Vec<usize>> = HashMap::new();
        for (idx, unit) in reachable_units.iter().enumerate() {
            reachable_units_by_import
                .entry((
                    unit.importing_module.to_ascii_uppercase(),
                    unit.module_id.to_ascii_uppercase(),
                ))
                .or_default()
                .push(idx);
        }

        profile.index_build_time += index_build_started_at.elapsed();
        profile.index_build_count += 1;

        Self {
            reachable_units,
            reachable_units_by_import,
        }
    }

    fn reachable_unit_indices(&self, importing_module: &str, module_id: &str) -> &[usize] {
        const EMPTY: [usize; 0] = [];
        let key = (
            importing_module.to_ascii_uppercase(),
            module_id.to_ascii_uppercase(),
        );
        self.reachable_units_by_import
            .get(&key)
            .map(Vec::as_slice)
            .unwrap_or(&EMPTY)
    }
}

pub use crate::binary_resources::ArchiveBuildRequest;

fn qualified_prefixes(name: &str) -> impl Iterator<Item = &str> {
    name.match_indices('.').map(|(index, _)| &name[..index])
}

impl Assembler {
    fn module_timing_profile_enabled() -> bool {
        static ENABLED: OnceLock<bool> = OnceLock::new();
        *ENABLED.get_or_init(|| std::env::var_os("OPFORGE_PROFILE_MODULE_TIMING").is_some())
    }

    fn record_module_timing(
        profile: &mut HashMap<String, ModuleTimingStat>,
        module_name: Option<&str>,
        duration: Duration,
    ) {
        let key = module_name.unwrap_or("<top-level>").to_string();
        let entry = profile.entry(key).or_default();
        entry.duration += duration;
        entry.lines += 1;
    }

    fn emit_module_timing_profile(&self) {
        if !Self::module_timing_profile_enabled() {
            return;
        }
        fn print_ranked(label: &str, timings: &HashMap<String, ModuleTimingStat>) {
            let mut ranked: Vec<_> = timings.iter().collect();
            ranked.sort_by(|left, right| {
                right
                    .1
                    .duration
                    .cmp(&left.1.duration)
                    .then_with(|| left.0.cmp(right.0))
            });
            eprintln!("opforge module timing {label}:");
            for (module_name, stat) in ranked.into_iter().take(15) {
                eprintln!(
                    "  {module_name}: {:.3}ms across {} line(s)",
                    stat.duration.as_secs_f64() * 1000.0,
                    stat.lines
                );
            }
        }

        print_ranked("pass1", &self.module_timing_profile.pass1);
        print_ranked("pass2", &self.module_timing_profile.pass2);
    }

    fn qualified_reachability_profile_enabled() -> bool {
        static ENABLED: OnceLock<bool> = OnceLock::new();
        *ENABLED
            .get_or_init(|| std::env::var_os("OPFORGE_PROFILE_QUALIFIED_REACHABILITY").is_some())
    }

    fn rust_symbol_profile_enabled() -> bool {
        static ENABLED: OnceLock<bool> = OnceLock::new();
        *ENABLED.get_or_init(|| std::env::var_os("OPFORGE_PROFILE_RUST_SYMBOL_PATHS").is_some())
    }

    fn emit_qualified_reachability_profile(&self) {
        if !Self::qualified_reachability_profile_enabled() {
            return;
        }
        let reachable_units_time = self.symbols.reachable_units_compute_time();
        let reachable_units_count = self.symbols.reachable_units_compute_count();
        let qualified_total = reachable_units_time
            + self.qualified_reachability_profile.index_build_time
            + self.qualified_reachability_profile.validation_time
            + self.qualified_reachability_profile.apply_section_maps_time;
        let assembly_total = self.qualified_reachability_profile.pass1_total_time
            + self.qualified_reachability_profile.pass2_total_time;
        let qualified_share = if assembly_total.is_zero() {
            0.0
        } else {
            (qualified_total.as_secs_f64() / assembly_total.as_secs_f64()) * 100.0
        };
        eprintln!(
            "opforge qualified-reachability profile: \
reachable_units={:.3}ms ({} calls), \
index_build={:.3}ms ({} builds), \
validation={:.3}ms ({} passes), \
apply_maps={:.3}ms ({} passes), \
pass1_total={:.3}ms, \
pass2_total={:.3}ms, \
qualified_total={:.3}ms, \
assembly_total={:.3}ms, \
qualified_share={:.2}%",
            reachable_units_time.as_secs_f64() * 1000.0,
            reachable_units_count,
            self.qualified_reachability_profile
                .index_build_time
                .as_secs_f64()
                * 1000.0,
            self.qualified_reachability_profile.index_build_count,
            self.qualified_reachability_profile
                .validation_time
                .as_secs_f64()
                * 1000.0,
            self.qualified_reachability_profile.validation_count,
            self.qualified_reachability_profile
                .apply_section_maps_time
                .as_secs_f64()
                * 1000.0,
            self.qualified_reachability_profile.apply_section_maps_count,
            self.qualified_reachability_profile
                .pass1_total_time
                .as_secs_f64()
                * 1000.0,
            self.qualified_reachability_profile
                .pass2_total_time
                .as_secs_f64()
                * 1000.0,
            qualified_total.as_secs_f64() * 1000.0,
            assembly_total.as_secs_f64() * 1000.0,
            qualified_share,
        );
    }

    fn emit_rust_symbol_profile(&self) {
        if !Self::rust_symbol_profile_enabled() {
            return;
        }

        let snapshot = self.symbols.rust_profile_snapshot();
        let assembly_total = self.qualified_reachability_profile.pass1_total_time
            + self.qualified_reachability_profile.pass2_total_time;
        let mut stats = [
            ("resolve_imported_symbol", snapshot.resolve_imported_symbol),
            (
                "resolve_selective_import",
                snapshot.resolve_selective_import,
            ),
            (
                "module_symbol_for_full_name",
                snapshot.module_symbol_for_full_name,
            ),
            ("record_symbol_reference", snapshot.record_symbol_reference),
            ("validate_imports", snapshot.validate_imports),
            (
                "reachable_units_from_root_references",
                snapshot.reachable_units_from_root_references,
            ),
            ("resolve_import_alias", snapshot.resolve_import_alias),
        ];
        stats.sort_by(|left, right| {
            right
                .1
                .duration
                .cmp(&left.1.duration)
                .then_with(|| left.0.cmp(right.0))
        });

        eprintln!("opforge rust symbol profile:");
        for (label, stat) in stats {
            if stat.count == 0 {
                continue;
            }
            Self::emit_rust_symbol_profile_stat(label, stat, assembly_total);
        }
    }

    fn emit_rust_symbol_profile_stat(
        label: &str,
        stat: SymbolProfileStatSnapshot,
        assembly_total: Duration,
    ) {
        let share = if assembly_total.is_zero() {
            0.0
        } else {
            (stat.duration.as_secs_f64() / assembly_total.as_secs_f64()) * 100.0
        };
        eprintln!(
            "  {label}: {:.3}ms across {} call(s) ({share:.2}% of assembly)",
            stat.duration.as_secs_f64() * 1000.0,
            stat.count,
        );
    }

    #[cfg(test)]
    fn assert_partitioned_runtime_traces_present(
        lines: &[String],
        traces: &[(u8, u32, LineProcessingTrace)],
    ) {
        let has_non_empty_line = lines.iter().any(|line| !line.trim().is_empty());
        if !has_non_empty_line {
            return;
        }
        assert!(
            !traces.is_empty(),
            "expected partitioned runtime processing traces for non-empty assembly input"
        );
        for (_, _, trace) in traces {
            assert!(
                !trace.requests().is_empty(),
                "expected non-empty partitioned processing trace"
            );
        }
    }

    fn cpu_requires_layout_stabilization(&self) -> bool {
        matches!(
            self.cpu.as_str(),
            "68020" | "68030" | "68040" | "m68020" | "m68030" | "m68040"
        )
    }

    fn finalize_stabilization_symbols(&mut self) {
        let names = self
            .symbols
            .entries()
            .iter()
            .filter(|entry| !entry.rw && !entry.updated)
            .map(|entry| entry.name.clone())
            .collect::<Vec<_>>();
        for name in names {
            if let Some(entry) = self.symbols.entry_mut(&name) {
                if !entry.rw {
                    entry.updated = true;
                }
            }
        }
    }

    fn prepare_stabilization_symbols(&mut self) -> Vec<String> {
        let mut names = self
            .symbols
            .entries()
            .iter()
            .filter(|entry| !entry.rw)
            .map(|entry| entry.name.clone())
            .collect::<Vec<_>>();
        for name in &names {
            if let Some(entry) = self.symbols.entry_mut(name) {
                entry.updated = false;
            }
        }
        names.retain(|name| !self.input_symbol_names.contains(&name.to_ascii_uppercase()));
        names
    }

    fn capture_layout_snapshot(&self) -> LayoutStabilitySnapshot {
        let mut symbols = self
            .symbols
            .entries()
            .iter()
            .map(|entry| {
                (
                    entry.name.clone(),
                    entry.val,
                    self.scalar_value_symbols
                        .get(&entry.name.to_ascii_uppercase())
                        .copied(),
                    entry.rw,
                    entry.updated,
                    entry.module_id.clone(),
                )
            })
            .collect::<Vec<_>>();
        symbols.sort_by(|left, right| left.0.cmp(&right.0));

        let mut sections = self
            .sections
            .iter()
            .map(|(name, section)| {
                (
                    name.clone(),
                    section.start_pc,
                    section.pc,
                    section.max_pc,
                    section.layout_placed,
                    section.align,
                    section.kind,
                    section.default_region.clone(),
                    section.base_addr,
                )
            })
            .collect::<Vec<_>>();
        sections.sort_by(|left, right| left.0.cmp(&right.0));

        let mut regions = self
            .regions
            .iter()
            .map(|(name, region)| {
                (
                    name.clone(),
                    region.start,
                    region.end,
                    region.cursor,
                    region.align,
                    region
                        .placed
                        .iter()
                        .map(|section| section.name.clone())
                        .collect::<Vec<_>>(),
                )
            })
            .collect::<Vec<_>>();
        regions.sort_by(|left, right| left.0.cmp(&right.0));

        LayoutStabilitySnapshot {
            instruction_choices: self.instruction_choices.clone(),
            symbols,
            sections,
            regions,
        }
    }

    fn run_layout_pass(
        &mut self,
        lines: &[String],
        pass: LayoutPass,
        loop_trace: &mut Vec<(u32, u32)>,
    ) -> PassCounts {
        let pass_num = match pass {
            LayoutPass::Probe | LayoutPass::Initial => 1,
            LayoutPass::Retry(_) => 2,
        };
        let previous_source_symbols = if pass_num > 1 {
            self.prepare_stabilization_symbols()
        } else {
            Vec::new()
        };
        if self.prepared_source.is_none() {
            self.prepared_source = Some(PreparedSource::from_lines(lines));
        }
        let seeded_sections = if pass_num > 1 {
            Some(self.sections.clone())
        } else {
            None
        };
        let seeded_regions = if pass_num > 1 {
            Some(self.regions.clone())
        } else {
            None
        };
        let seeded_concrete_section_declarations = if pass_num > 1 {
            Some(self.concrete_section_declarations.clone())
        } else {
            None
        };
        let uses_implicit_hunk_code_section =
            Self::uses_implicit_hunk_code_section(lines, self.implicit_hunk_output_requested);
        // Reachability describes this executed layout, including forward guards.
        self.symbols.clear_reachability_references();
        self.sections.clear();
        self.measured_section_lengths.clear();
        self.regions.clear();
        self.concrete_section_declarations.clear();
        self.diagnostics.clear();
        let mut addr: u32 = 0;
        let line_num: u32 = u32::try_from(lines.len())
            .unwrap_or(u32::MAX.saturating_sub(1))
            .saturating_add(1);
        let mut counts = PassCounts::new();
        let pending_unit_references;
        self.prepare_runtime_execution_model();
        let diagnostics = &mut self.diagnostics;

        {
            let root_metadata = if pass_num == 1 {
                std::mem::take(&mut self.root_metadata)
            } else {
                RootMetadata {
                    root_module_id: self.root_metadata.root_module_id.clone(),
                    ..RootMetadata::default()
                }
            };
            let runtime_execution_model = self.runtime_execution_model.take();
            let mut asm_line = AsmLine::with_cpu_metadata_and_execution_model(
                &mut self.symbols,
                self.initial_cpu,
                &self.registry,
                root_metadata,
                runtime_execution_model,
            );
            if let Some(models) = &self.runtime_family_models {
                asm_line.set_runtime_family_models(models.clone());
            }
            asm_line.set_binary_resources(self.binary_resources.clone());
            asm_line.previous_instruction_choices = self.instruction_choices.clone();
            asm_line
                .active_sources
                .set_seeds(self.module_template_seeds.clone());
            asm_line.set_module_parameters(self.module_parameters.clone());
            asm_line.active_sources.graph_probe = self.acquired_graph_probe.take();
            asm_line.set_runtime_line_router(self.runtime_line_router.clone());
            asm_line.set_reachable_block_relayout(self.block_relayout.clone());
            asm_line.set_runtime_parse_cache(Some(self.runtime_parse_cache.clone()));
            asm_line.set_collect_runtime_traces(self.collect_runtime_traces);
            asm_line.set_profile_phase(if pass_num > 1 {
                AsmProfilePhase::LayoutStabilization
            } else {
                AsmProfilePhase::Pass1
            });
            asm_line.clear_conditionals();
            asm_line.clear_scopes();
            if pass_num > 1 {
                asm_line.output_state.hunk_imports_seen =
                    !self.root_metadata.hunk_libraries.is_empty()
                        || !self.root_metadata.object_imports.is_empty();
                asm_line.layout.section_symbol_sections = self.section_symbol_sections.clone();
                asm_line.layout.absolute_constant_symbols = self.absolute_constant_symbols.clone();
                asm_line.layout.symbol_relocations = self.symbol_relocations.clone();
                asm_line.scalar_value_symbols = self.scalar_value_symbols.clone();
                asm_line.seed_typed_value_observations(self.typed_value_observations.clone());
                asm_line.activated_guard_certificates = self.loop_replay.activated_guards.clone();
                asm_line.immutable_scalar_constants =
                    self.loop_replay.immutable_scalar_constants.clone();
            }
            if let Err(error) = asm_line.seed_schema_replay(&self.pruned_schemas) {
                diagnostics.push(Diagnostic::new(0, Severity::Error, error));
                let mut counts = PassCounts::new();
                counts.errors = 1;
                return counts;
            }
            if let Some(concrete_section_declarations) = seeded_concrete_section_declarations {
                asm_line.layout.concrete_section_declarations = concrete_section_declarations;
            }
            if let (Some(sections), Some(regions)) = (seeded_sections, seeded_regions) {
                asm_line.layout.placement_size_hints = sections
                    .iter()
                    .map(|(name, section)| (name.clone(), section.size_bytes()))
                    .collect();
                if pass == LayoutPass::Retry(SectionPayload::Measure) {
                    self.measured_section_lengths.resize(sections.len(), 0);
                    asm_line.section_lengths =
                        Some(std::mem::take(&mut self.measured_section_lengths));
                }
                asm_line.layout.sections = sections;
                asm_line.layout.regions = regions;
                // Prior bases seed forward references during this sizing pass,
                // but each section must measure its actual extent afresh. Placement
                // also reserves its prior completed extent: later source can
                // reopen the section after its .place directive. Hints refresh
                // every retry, allowing both growth and shrinkage to converge.
                for region in asm_line.layout.regions.values_mut() {
                    region.cursor = region.start;
                    region.placed.clear();
                }
                for section in asm_line.layout.sections.values_mut() {
                    section.max_pc = 0;
                    section.layout_placed = false;
                }
                if let Some(plan) = &self.block_relayout {
                    plan.reset_mapped_placement(
                        &mut asm_line.layout.sections,
                        &mut asm_line.layout.regions,
                    );
                }
                for section in asm_line.layout.sections.values_mut() {
                    section.pc = 0;
                    section.bytes.clear();
                    section.relocation_free_certified = true;
                    section.hunk_relocation_compatible = true;
                    section.hunk_fixup_error = None;
                    section.output_fixups.clear();
                    section.emitted = false;
                }
            }
            if uses_implicit_hunk_code_section {
                Self::seed_implicit_hunk_code_section(&mut asm_line);
            }

            Self::execute_pass1_lines(
                lines,
                0,
                lines.len(),
                &mut asm_line,
                &mut addr,
                &mut counts,
                diagnostics,
                loop_trace,
                &mut self.module_timing_profile,
                None,
                self.prepared_source.as_ref(),
                self.max_loop_iterations,
                pass_num,
            );

            if counts.errors == 0 {
                if let Some(diagnostic) = asm_line.missing_acquired_graph_site() {
                    diagnostics.push(diagnostic);
                    counts.errors += 1;
                }
            }

            self.acquired_graph_probe = asm_line.active_sources.graph_probe.take();

            if pass_num == 1 && counts.errors == 0 {
                self.loop_replay.executed_constant_names = asm_line.executed_constant_names();
                match asm_line.resolve_absolute_constants() {
                    Ok(changed) => self.constant_layout_changed = changed,
                    Err((line, error)) => {
                        diagnostics.push(Diagnostic::new(line, Severity::Error, error));
                        counts.errors += 1;
                    }
                }
            }

            self.constant_layout_changed |= asm_line.layout_retry_requested.get();
            self.instruction_choices = std::mem::take(&mut asm_line.instruction_choices);
            self.loop_replay.resolve_loop_observations(
                &mut asm_line,
                pass_num,
                self.max_loop_iterations,
                &mut self.constant_layout_changed,
                diagnostics,
                &mut counts,
            );

            if pass_num > 1 && counts.errors == 0 {
                // Validate newly executed loop owners before recertifying this
                // traversal's cache; a retry must not enroll itself implicitly.
                match asm_line.resolve_absolute_constants() {
                    Ok(changed) => self.constant_layout_changed |= changed,
                    Err((line, error)) => {
                        diagnostics.push(Diagnostic::new(line, Severity::Error, error));
                        counts.errors += 1;
                    }
                }
                self.loop_replay.immutable_scalar_constants =
                    asm_line.immutable_scalar_constants.clone();
            }

            if pass == LayoutPass::Initial {
                if self.collect_runtime_traces {
                    self.runtime_processing_traces.extend(
                        asm_line
                            .take_runtime_processing_traces()
                            .into_iter()
                            .map(|(line_num, trace)| (1, line_num, trace)),
                    );
                }
                self.runtime_lockstep_report
                    .extend(asm_line.take_runtime_lockstep_report());
                #[cfg(test)]
                if self.collect_runtime_traces {
                    Self::assert_partitioned_runtime_traces_present(
                        lines,
                        &self.runtime_processing_traces,
                    );
                }
            }

            if !asm_line.cond_is_empty() {
                let err = AsmError::new(
                    AsmErrorKind::Conditional,
                    "Found .if without .endif in pass 1",
                    None,
                );
                diagnostics.push(
                    Diagnostic::new(line_num, Severity::Error, err)
                        .with_help("add a matching .endif to close the open conditional block")
                        .with_fixit(asm::error::Fixit {
                            file: None,
                            line: line_num,
                            col_start: Some(1),
                            col_end: Some(1),
                            replacement: ".endif".to_string(),
                            applicability: "machine-applicable".to_string(),
                        }),
                );
                asm_line.clear_conditionals();
                counts.errors += 1;
            }

            if let Some(error) = asm_line.metadata_completion_error() {
                diagnostics.push(Diagnostic::new(line_num, Severity::Error, error));
                counts.errors += 1;
            }

            if let Some((open, close)) = asm_line.unclosed_lexical_scope() {
                let err = AsmError::new(
                    AsmErrorKind::Directive,
                    &format!("Found {open} without {close}"),
                    None,
                );
                diagnostics.push(Diagnostic::new(line_num, Severity::Error, err));
                counts.errors += 1;
            }

            if asm_line.in_module() {
                let err = AsmError::new(
                    AsmErrorKind::Directive,
                    "Found .module without .endmodule",
                    None,
                );
                diagnostics.push(
                    Diagnostic::new(line_num, Severity::Error, err)
                        .with_help("add a matching .endmodule to close the open module block")
                        .with_fixit(asm::error::Fixit {
                            file: None,
                            line: line_num,
                            col_start: Some(1),
                            col_end: Some(1),
                            replacement: ".endmodule".to_string(),
                            applicability: "machine-applicable".to_string(),
                        }),
                );
                counts.errors += 1;
            }

            asm_line.close_automatic_section();
            if asm_line.in_user_section() {
                let err = AsmError::new(
                    AsmErrorKind::Directive,
                    "Found .section without .endsection",
                    None,
                );
                diagnostics.push(
                    Diagnostic::new(line_num, Severity::Error, err)
                        .with_help("add a matching .endsection to close the open section block")
                        .with_fixit(asm::error::Fixit {
                            file: None,
                            line: line_num,
                            col_start: Some(1),
                            col_end: Some(1),
                            replacement: ".endsection".to_string(),
                            applicability: "machine-applicable".to_string(),
                        }),
                );
                counts.errors += 1;
            }

            if let Some(open_line) = asm_line.open_struct_line() {
                let err = AsmError::new(
                    AsmErrorKind::Directive,
                    &format!("unterminated .struct (opened at line {open_line})"),
                    None,
                );
                diagnostics.push(
                    Diagnostic::new(line_num, Severity::Error, err)
                        .with_help("add a matching .endstruct to close the open struct definition")
                        .with_fixit(asm::error::Fixit {
                            file: None,
                            line: line_num,
                            col_start: Some(1),
                            col_end: Some(1),
                            replacement: ".endstruct".to_string(),
                            applicability: "machine-applicable".to_string(),
                        }),
                );
                asm_line.clear_struct_definition();
                counts.errors += 1;
            }

            let placement_directives = asm_line.take_placement_directives();
            if !asm_line.in_section() {
                for directive in &placement_directives {
                    let status = asm_line.apply_placement_directive(directive);
                    if status == LineStatus::Error || status == LineStatus::Pass1Error {
                        if let Some(err) = asm_line.error() {
                            diagnostics.push(Self::diagnostic_from_asmline(
                                &asm_line,
                                directive.line(),
                                Severity::Error,
                                err.clone(),
                            ));
                        }
                        counts.errors += 1;
                    }
                }
            }

            if pass != LayoutPass::Probe {
                for err in asm_line.finalize_section_symbol_addresses() {
                    diagnostics.push(Diagnostic::new(line_num, Severity::Error, err));
                    counts.errors += 1;
                }
            }

            for (name, section) in &asm_line.layout.sections {
                if section.default_region.is_some()
                    && !section.layout_placed
                    && !Self::section_can_be_unplaced_for_hunk_output(
                        name,
                        &asm_line.output_state.root_metadata.linker_outputs,
                    )
                {
                    let err = AsmError::new(
                        AsmErrorKind::Directive,
                        "Section with region=... must be explicitly placed",
                        Some(name),
                    );
                    diagnostics.push(Diagnostic::new(line_num, Severity::Error, err));
                    counts.errors += 1;
                }
            }

            for output in &asm_line.output_state.root_metadata.linker_outputs {
                let Some(section_names) = output.option_text_list("sections") else {
                    continue;
                };
                let requires_explicit_placement = !BUILTIN_OUTPUTS.requirements(output).relocations;
                for section_name in section_names {
                    let is_placed = asm_line
                        .layout
                        .sections
                        .get(section_name)
                        .map(|section| section.layout_placed)
                        .unwrap_or(false);
                    if requires_explicit_placement && !is_placed {
                        let err = AsmError::new(
                            AsmErrorKind::Directive,
                            "Section referenced by .output must be explicitly placed",
                            Some(section_name),
                        );
                        diagnostics.push(Diagnostic::new(line_num, Severity::Error, err));
                        counts.errors += 1;
                    }
                }
            }

            self.constant_layout_changed |= asm_line.placement_sizes_changed();
            self.cpu = asm_line.cpu;
            self.section_symbol_sections = asm_line.layout.section_symbol_sections.clone();
            self.concrete_section_declarations =
                asm_line.layout.concrete_section_declarations.clone();
            self.absolute_constant_symbols = asm_line.layout.absolute_constant_symbols.clone();
            self.symbol_relocations = asm_line.layout.symbol_relocations.clone();
            self.typed_value_observations = asm_line.executed_typed_value_observations();
            self.scalar_value_symbols = std::mem::take(&mut asm_line.scalar_value_symbols);
            // Imported symbols seed later traversals. Never emit an object
            // against a different set of bindings than the sizing pass saw.
            if pass_num > 1
                && counts.errors == 0
                && self.root_metadata.object_imports
                    != asm_line.output_state.root_metadata.object_imports
            {
                let err = AsmError::new(
                    AsmErrorKind::Directive,
                    ".extern bindings changed between assembly passes",
                    None,
                );
                diagnostics.push(Diagnostic::new(line_num, Severity::Error, err));
                counts.errors += 1;
            }
            self.root_metadata = asm_line.take_root_metadata();
            self.measured_section_lengths = asm_line.section_lengths.take().unwrap_or_default();
            self.sections = asm_line.take_sections();
            self.regions = asm_line.take_regions();
            if let Some(plan) = &mut self.block_relayout {
                self.constant_layout_changed |=
                    Rc::make_mut(plan).refresh_mapped_origins(&self.sections);
            }
            self.schema_replay_uses = std::mem::take(&mut asm_line.schema_replay_uses);
            self.declaration_block_owners = std::mem::take(&mut asm_line.declaration_block_owners);
            self.reachable_blocks = std::mem::take(&mut asm_line.reachable_blocks);
            pending_unit_references = std::mem::take(&mut asm_line.pending_unit_references);
            self.runtime_execution_model = asm_line.opthread_execution_model.take();
        }

        let _ = diagnostics;
        // Old addresses may seed forward guards during sizing, but only this
        // traversal's executed definitions remain available after it completes.
        // Incoming configuration symbols and explicitly replayed schema metadata
        // retain their independent lifetimes.
        let inactive: HashSet<_> = previous_source_symbols
            .into_iter()
            .filter(|name| self.symbols.entry(name).is_some_and(|entry| !entry.updated))
            .map(|name| name.to_ascii_uppercase())
            .collect();
        if !inactive.is_empty() {
            self.symbols
                .retain_entries(|entry| !inactive.contains(&entry.name.to_ascii_uppercase()));
            self.scalar_value_symbols
                .retain(|name, _| !inactive.contains(name));
            self.typed_value_observations
                .retain(|name, _| !inactive.contains(name));
            self.section_symbol_sections
                .retain(|name, _| !inactive.contains(&name.to_ascii_uppercase()));
            self.absolute_constant_symbols
                .retain(|name| !inactive.contains(&name.to_ascii_uppercase()));
            self.symbol_relocations
                .retain(|name, _| !inactive.contains(&name.to_ascii_uppercase()));
        }
        for PendingUnitReference {
            source,
            name,
            candidates,
            module,
            section,
        } in pending_unit_references
        {
            let target = candidates
                .iter()
                .find_map(|candidate| {
                    self.symbols
                        .entry(candidate)
                        .map(|entry| entry.name.clone())
                })
                .or_else(|| {
                    let module = module.as_deref()?;
                    match self.symbols.resolve_imported_symbol(module, &name) {
                        ImportedSymbolResolution::Resolved { full_name, .. } => Some(full_name),
                        ImportedSymbolResolution::Unresolved
                        | ImportedSymbolResolution::Ambiguous => None,
                    }
                });
            if let Some(target) = target {
                if let Some(source) = source {
                    self.symbols.record_symbol_reference(&source, &target);
                } else if let Some(module) = module {
                    self.symbols.record_unowned_reference(
                        &module,
                        section.as_deref().unwrap_or(""),
                        &target,
                    );
                }
            }
        }
        let imported_modules = self.imported_module_keys();
        self.record_reachability_edges(&imported_modules);
        self.record_hunk_entry_references();
        self.record_hunk_library_roots();
        if let Some(root) = self.root_metadata.root_module_id.as_deref() {
            for (name, _) in self.root_metadata.object_exports.values() {
                self.symbols.record_output_root_reference(root, name);
            }
        }
        let qualified_reachability = QualifiedReachabilityIndexes::build(
            &self.symbols,
            &mut self.qualified_reachability_profile,
        );
        let validation_started_at = Instant::now();
        for module in self.symbols.modules() {
            let allow_same_name_default =
                !imported_modules.contains(&module.name.to_ascii_uppercase());
            for import in &module.imports {
                for &unit_idx in
                    qualified_reachability.reachable_unit_indices(&module.name, &import.module_id)
                {
                    let unit = &qualified_reachability.reachable_units[unit_idx];
                    let Some(section_name) = self.section_symbol_sections.get(&unit.full_name)
                    else {
                        continue;
                    };
                    let Some(_dep) = self.symbols.module(&import.module_id) else {
                        continue;
                    };
                    let Some(section) = self
                        .symbols
                        .logical_section(&import.module_id, section_name)
                    else {
                        continue;
                    };
                    if Self::resolved_import_section_target(
                        &self.sections,
                        &self.concrete_section_declarations,
                        &module.name,
                        import,
                        section,
                        allow_same_name_default,
                    )
                    .is_none()
                    {
                        let err = AsmError::new(
                            AsmErrorKind::Directive,
                            &format!(
                                "Reachable logical section '{}' from module '{}' requires an import section map or compatible same-name concrete section",
                                section.name, import.module_id
                            ),
                            Some(&section.name),
                        );
                        self.diagnostics.push(
                            Diagnostic::new(import.span.line, Severity::Error, err)
                                .with_column(Some(import.span.col_start)),
                        );
                        counts.errors += 1;
                    }
                }
                for map in &import.section_maps {
                    let Some(target) = self.sections.get(&map.concrete) else {
                        let err = AsmError::new(
                            AsmErrorKind::Directive,
                            &format!(
                                "Import section map target '{}' is not a declared concrete section",
                                map.concrete
                            ),
                            Some(&map.logical),
                        );
                        self.diagnostics.push(
                            Diagnostic::new(map.span.line, Severity::Error, err)
                                .with_column(Some(map.span.col_start)),
                        );
                        counts.errors += 1;
                        continue;
                    };
                    if target.logical {
                        let err = AsmError::new(
                            AsmErrorKind::Directive,
                            "Import section map target must be a concrete section",
                            Some(&map.concrete),
                        );
                        self.diagnostics.push(
                            Diagnostic::new(map.span.line, Severity::Error, err)
                                .with_column(Some(map.span.col_start)),
                        );
                        counts.errors += 1;
                    }
                    let source_kind = self
                        .symbols
                        .logical_section(&import.module_id, &map.logical)
                        .map(|section| section.kind);
                    if let Some(source_kind) = source_kind {
                        let compatible = matches!(
                            (source_kind, target.kind),
                            (types::symbol::LogicalSectionKind::Code, SectionKind::Code)
                                | (types::symbol::LogicalSectionKind::Data, SectionKind::Data)
                                | (types::symbol::LogicalSectionKind::Bss, SectionKind::Bss)
                        );
                        if !compatible {
                            let err = AsmError::new(
                                AsmErrorKind::Directive,
                                "Import section map kind is incompatible with target section kind",
                                Some(&map.logical),
                            );
                            self.diagnostics.push(
                                Diagnostic::new(map.span.line, Severity::Error, err)
                                    .with_column(Some(map.span.col_start)),
                            );
                            counts.errors += 1;
                        }
                    }
                }
            }
        }
        self.qualified_reachability_profile.validation_time += validation_started_at.elapsed();
        self.qualified_reachability_profile.validation_count += 1;

        // The first pass validates every imported declaration before reachability
        // removes unreferenced block bodies. Replay retains only emitted symbols.
        if self.block_relayout.is_none() {
            for issue in self.symbols.validate_imports(&self.module_macro_names) {
                let kind = match issue.kind {
                    types::symbol::ImportIssueKind::Directive => AsmErrorKind::Directive,
                    types::symbol::ImportIssueKind::Symbol => AsmErrorKind::Symbol,
                };
                let err = AsmError::new(kind, &issue.message, issue.param.as_deref());
                self.diagnostics.push(
                    Diagnostic::new(issue.line, Severity::Error, err).with_column(issue.column),
                );
                counts.errors += 1;
            }
        }

        counts.lines = u32::try_from(lines.len()).unwrap_or(u32::MAX);
        counts
    }

    pub fn new() -> Self {
        Self::with_registry(build_default_registry_for_tests())
    }

    pub fn with_registry(registry: ModuleRegistry) -> Self {
        Self::with_cpu_and_registry(CpuType::new("8085"), registry)
    }

    pub fn with_cpu(cpu: CpuType) -> Self {
        Self::with_cpu_and_registry(cpu, build_default_registry_for_tests())
    }

    pub fn with_cpu_and_registry(cpu: CpuType, registry: ModuleRegistry) -> Self {
        Self {
            symbols: SymbolTable::new(),
            image: ImageStore::new(),
            sections: HashMap::new(),
            measured_section_lengths: Vec::new(),
            regions: HashMap::new(),
            section_symbol_sections: HashMap::new(),
            concrete_section_declarations: HashSet::new(),
            absolute_constant_symbols: HashSet::new(),
            symbol_relocations: HashMap::new(),
            scalar_value_symbols: HashMap::new(),
            typed_value_observations: HashMap::new(),
            diagnostics: Vec::new(),
            cpu,
            initial_cpu: cpu,
            registry,
            root_metadata: RootMetadata::default(),
            module_macro_names: HashMap::new(),
            module_template_seeds: HashMap::new(),
            module_parameters: HashMap::new(),
            loop_iteration_trace_pass1: Vec::new(),
            max_loop_iterations: repetition::DEFAULT_MAX_LOOP_ITERATIONS,
            opasm_package_path: None,
            runtime_line_router: None,
            runtime_execution_model: None,
            runtime_family_models: None,
            runtime_parse_cache: Rc::new(std::cell::RefCell::new(RuntimeParseCache::default())),
            prepared_source: None,
            binary_resources: None,
            acquired_graph_probe: None,
            collect_runtime_traces: true,
            runtime_processing_traces: Vec::new(),
            runtime_lockstep_report: LockstepReport::default(),
            implicit_hunk_output_requested: false,
            constant_layout_changed: false,
            instruction_choices: Vec::new(),
            input_symbol_names: HashSet::new(),
            loop_replay: LoopReplayState::default(),
            qualified_reachability_profile: QualifiedReachabilityProfile::default(),
            module_timing_profile: ModuleTimingProfile::default(),
            schema_replay_uses: Vec::new(),
            pruned_schemas: Vec::new(),
            declaration_block_owners: HashMap::new(),
            reachable_blocks: Vec::new(),
            block_relayout: None,
        }
    }

    pub fn binary_resource_dependencies(&self) -> Vec<std::path::PathBuf> {
        self.binary_resources
            .as_ref()
            .map(|resources| resources.borrow().dependencies())
            .unwrap_or_default()
    }

    pub fn take_archive_build_request(&mut self) -> Option<ArchiveBuildRequest> {
        self.binary_resources
            .as_ref()
            .and_then(|resources| resources.borrow_mut().pending_archive.take())
    }

    pub fn acquired_source_map(&self) -> Option<types::source_map::SourceMap> {
        self.binary_resources
            .as_ref()
            .and_then(|resources| resources.borrow().acquired_source_map())
    }

    pub fn set_source_resources(&mut self, source_map: types::source_map::SourceMap) {
        // Prepared lines otherwise compare source text alone. A new profile can
        // change acquisition even when every physical line remains identical.
        if self
            .binary_resources
            .as_ref()
            .is_some_and(|old| !old.borrow().same_syntax(&source_map))
        {
            self.prepared_source = None;
            self.runtime_parse_cache.borrow_mut().clear();
        }
        self.binary_resources = Some(Rc::new(std::cell::RefCell::new(
            crate::binary_resources::BinaryResources::new(source_map),
        )));
    }

    /// Prepare the current request's package before timed assembly work.
    /// Normal passes still initialize lazily; repeated calls reuse the model.
    pub(crate) fn prepare_runtime_execution_model(&mut self) -> bool {
        self.prepare_family_runtime_models();
        if self.runtime_family_models.is_some() {
            return true;
        }
        if self.runtime_execution_model.is_none() {
            self.runtime_execution_model = crate::runtime_model::build_execution_model_for_request(
                &self.registry,
                self.initial_cpu,
                self.opasm_package_path.as_deref(),
            );
        }
        self.runtime_execution_model.is_some()
    }

    fn prepare_family_runtime_models(&mut self) {
        if self.runtime_family_models.is_none() && self.runtime_execution_model.is_none() {
            self.runtime_family_models = crate::runtime_model::FamilyRuntimeModels::for_request(
                &self.registry,
                self.opasm_package_path.as_deref(),
            )
            .map(Rc::new);
        }
    }

    /// An explicitly selected initial CPU must be available before source switches.
    pub fn validate_initial_family_package(&mut self) -> Result<(), String> {
        self.prepare_family_runtime_models();
        if let Some(models) = &self.runtime_family_models {
            models.model(self.initial_cpu)?;
        }
        Ok(())
    }

    pub fn cpu(&self) -> CpuType {
        self.cpu
    }

    pub fn symbols(&self) -> &SymbolTable {
        &self.symbols
    }

    pub fn image(&self) -> &ImageStore {
        &self.image
    }

    pub fn listing_output_entries(&self) -> std::io::Result<Vec<(u32, u8)>> {
        let mut entries = self.image.entries()?;
        let Some(hunk) = HunkListingSections::from_outputs(
            &self.root_metadata.linker_outputs,
            self.implicit_hunk_output_requested,
        ) else {
            return Ok(entries);
        };
        // The footer uses the same placed addresses as the flat image. Restore
        // the fields that were emitted as addends for the Hunk listing.
        for (name, section) in &self.sections {
            let Some(base) = section.base_addr else {
                continue;
            };
            for fixup in &section.output_fixups {
                if !hunk.keeps_addend(fixup, name) || fixup.placed_value(&self.sections).is_none() {
                    continue;
                }
                let Some(address) = base.checked_add(fixup.offset) else {
                    continue;
                };
                let Some(end) = address.checked_add(3) else {
                    continue;
                };
                entries.extend((address..=end).zip(fixup.encode_value(fixup.encoded_addend)));
            }
        }
        Ok(entries)
    }

    pub fn sections(&self) -> &HashMap<String, SectionState> {
        &self.sections
    }

    pub fn regions(&self) -> &HashMap<String, RegionState> {
        &self.regions
    }

    pub fn clear_diagnostics(&mut self) {
        self.diagnostics.clear();
    }

    pub fn take_diagnostics(&mut self) -> Vec<Diagnostic> {
        let mut diagnostics = std::mem::take(&mut self.diagnostics);
        Self::dedup_diagnostics_preserving_order(&mut diagnostics);
        diagnostics
    }

    pub fn set_runtime_line_router(
        &mut self,
        runtime_line_router: Option<Rc<dyn RuntimeLineRouter>>,
    ) {
        self.runtime_line_router = runtime_line_router;
    }

    pub fn set_collect_runtime_traces(&mut self, collect_runtime_traces: bool) {
        self.collect_runtime_traces = collect_runtime_traces;
    }

    pub fn set_implicit_hunk_output_requested(&mut self, requested: bool) {
        self.implicit_hunk_output_requested = requested;
    }

    pub fn runtime_processing_traces(&self) -> &[(u8, u32, LineProcessingTrace)] {
        &self.runtime_processing_traces
    }

    pub fn runtime_lockstep_report(&self) -> &LockstepReport {
        &self.runtime_lockstep_report
    }

    fn dedup_diagnostics_preserving_order(diagnostics: &mut Vec<Diagnostic>) {
        let mut unique = Vec::with_capacity(diagnostics.len());
        for diagnostic in diagnostics.drain(..) {
            if unique
                .iter()
                .any(|existing| Self::diagnostics_match(existing, &diagnostic))
            {
                continue;
            }
            unique.push(diagnostic);
        }
        *diagnostics = unique;
    }

    fn dedup_current_diagnostics(&mut self) {
        Self::dedup_diagnostics_preserving_order(&mut self.diagnostics);
    }

    fn diagnostics_match(left: &Diagnostic, right: &Diagnostic) -> bool {
        left.line == right.line
            && left.column == right.column
            && left.col_end == right.col_end
            && left.code == right.code
            && left.severity == right.severity
            && left.error.kind() == right.error.kind()
            && left.error.message() == right.error.message()
            && left.file == right.file
            && left.source == right.source
            && left.parser_error == right.parser_error
            && left.related_spans == right.related_spans
            && left.notes == right.notes
            && left.help == right.help
            && left.fixits == right.fixits
    }

    /// Execute one scratch layout and return active acquired module items.
    pub fn probe_acquired_module_graph(&mut self, lines: &[String]) -> AcquiredModuleGraph {
        self.initial_cpu = self.cpu;
        self.acquired_graph_probe = Some(AcquiredModuleGraph::default());
        self.run_layout_pass(lines, LayoutPass::Probe, &mut Vec::new());
        self.acquired_graph_probe.take().unwrap_or_default()
    }

    pub fn pass1(&mut self, lines: &[String]) -> PassCounts {
        self.run_first_pass(lines, false, SectionPayload::Keep)
            .expect("pre-discovered layout cannot request discovery")
    }

    /// Try the first layout with an empty module graph. An active generated
    /// import or module requires a fresh assembler and full graph discovery.
    /// Later sizing passes must still agree with the empty plan.
    pub fn pass1_if_graph_closed(&mut self, lines: &[String]) -> Option<PassCounts> {
        self.run_first_pass(lines, true, SectionPayload::Keep)
    }

    /// Engine preparation always runs pass2 before using section contents.
    /// Public pass1 callers can inspect bytes immediately after layout.
    #[doc(hidden)]
    pub fn layout_for_emission(&mut self, lines: &[String], discover: bool) -> Option<PassCounts> {
        self.run_first_pass(lines, discover, SectionPayload::Measure)
    }

    fn run_first_pass(
        &mut self,
        lines: &[String],
        discover: bool,
        payload: SectionPayload,
    ) -> Option<PassCounts> {
        self.initial_cpu = self.cpu;
        let pass1_started_at = Instant::now();
        self.qualified_reachability_profile = QualifiedReachabilityProfile::default();
        self.module_timing_profile = ModuleTimingProfile::default();
        self.runtime_parse_cache.borrow_mut().clear();
        if !self
            .prepared_source
            .as_ref()
            .is_some_and(|prepared| prepared.matches_lines(lines))
        {
            self.prepared_source = Some(PreparedSource::from_lines(lines));
        }
        self.constant_layout_changed = false;
        self.instruction_choices.clear();
        self.input_symbol_names = self
            .symbols
            .entries()
            .iter()
            .map(|entry| entry.name.to_ascii_uppercase())
            .collect();
        self.loop_replay.loop_observations.clear();
        self.loop_replay.immutable_count_replay = false;
        self.loop_replay.executed_constant_names.clear();
        self.loop_replay.immutable_scalar_constants.clear();
        self.loop_iteration_trace_pass1.clear();
        self.runtime_processing_traces.clear();
        self.runtime_lockstep_report = LockstepReport::default();
        let mut pass1_loop_trace = Vec::new();
        let initial_layout_started_at = Instant::now();
        if discover {
            self.acquired_graph_probe = Some(AcquiredModuleGraph::default());
        }
        let mut counts = self.run_layout_pass(lines, LayoutPass::Initial, &mut pass1_loop_trace);
        if discover
            && self
                .acquired_graph_probe
                .take()
                .is_some_and(|graph| !graph.sites.is_empty())
        {
            return None;
        }
        phase_profile::record_direct(
            PhaseBucket::Pass1InitialLayoutPass,
            initial_layout_started_at.elapsed(),
        );
        self.loop_iteration_trace_pass1 = pass1_loop_trace;
        if counts.errors > 0 {
            self.qualified_reachability_profile.pass1_total_time = pass1_started_at.elapsed();
            phase_profile::record_direct(
                PhaseBucket::Pass1Total,
                self.qualified_reachability_profile.pass1_total_time,
            );
            let dedup_started_at = Instant::now();
            self.dedup_current_diagnostics();
            phase_profile::record_direct(
                PhaseBucket::Pass1DiagnosticsDedup,
                dedup_started_at.elapsed(),
            );
            self.emit_qualified_reachability_profile();
            self.emit_rust_symbol_profile();
            return Some(self.finish_reachable_block_layout(lines, counts, payload));
        }
        if !self.cpu_requires_layout_stabilization() && !self.constant_layout_changed {
            self.qualified_reachability_profile.pass1_total_time = pass1_started_at.elapsed();
            phase_profile::record_direct(
                PhaseBucket::Pass1Total,
                self.qualified_reachability_profile.pass1_total_time,
            );
            let dedup_started_at = Instant::now();
            self.dedup_current_diagnostics();
            phase_profile::record_direct(
                PhaseBucket::Pass1DiagnosticsDedup,
                dedup_started_at.elapsed(),
            );
            return Some(self.finish_reachable_block_layout(lines, counts, payload));
        }

        self.finalize_stabilization_symbols();
        let mut previous_snapshot = self.capture_layout_snapshot();
        let mut stabilized = false;
        for i in 0..MAX_LAYOUT_STABILIZATION_PASSES {
            let mut loop_trace = Vec::new();
            let retry_started_at = Instant::now();
            counts = self.run_layout_pass(lines, LayoutPass::Retry(payload), &mut loop_trace);
            let retry_elapsed = retry_started_at.elapsed();
            phase_profile::record_direct(
                PhaseBucket::Pass1LayoutStabilizationRetries,
                retry_elapsed,
            );
            // record per-retry breakdown if execution-path profiling is enabled
            if crate::phase_profile::path_profile_is_enabled() {
                let label = format!("retry.{}", i);
                crate::phase_profile::record_execution_path(
                    Some(PhaseBucket::Pass1LayoutStabilizationRetries),
                    &label,
                    retry_elapsed,
                );
            }
            if counts.errors > 0 {
                self.qualified_reachability_profile.pass1_total_time = pass1_started_at.elapsed();
                phase_profile::record_direct(
                    PhaseBucket::Pass1Total,
                    self.qualified_reachability_profile.pass1_total_time,
                );
                let dedup_started_at = Instant::now();
                self.dedup_current_diagnostics();
                phase_profile::record_direct(
                    PhaseBucket::Pass1DiagnosticsDedup,
                    dedup_started_at.elapsed(),
                );
                self.emit_qualified_reachability_profile();
                self.emit_rust_symbol_profile();
                return Some(counts);
            }

            let next_snapshot = self.capture_layout_snapshot();
            let trace_stable = loop_trace == self.loop_iteration_trace_pass1;
            self.loop_iteration_trace_pass1 = loop_trace;
            self.loop_replay.immutable_count_replay = false;
            if next_snapshot == previous_snapshot && trace_stable {
                stabilized = true;
                break;
            }
            previous_snapshot = next_snapshot;
        }

        if !stabilized {
            self.diagnostics.push(Diagnostic::new(
                u32::try_from(lines.len())
                    .unwrap_or(u32::MAX.saturating_sub(1))
                    .saturating_add(1),
                Severity::Error,
                AsmError::new(
                    AsmErrorKind::Directive,
                    "layout did not stabilize after bounded sizing retries",
                    None,
                ),
            ));
            counts.errors += 1;
        }

        self.qualified_reachability_profile.pass1_total_time = pass1_started_at.elapsed();
        phase_profile::record_direct(
            PhaseBucket::Pass1Total,
            self.qualified_reachability_profile.pass1_total_time,
        );
        let dedup_started_at = Instant::now();
        self.dedup_current_diagnostics();
        phase_profile::record_direct(
            PhaseBucket::Pass1DiagnosticsDedup,
            dedup_started_at.elapsed(),
        );
        if counts.errors > 0 {
            self.emit_qualified_reachability_profile();
            self.emit_rust_symbol_profile();
            self.emit_module_timing_profile();
        }
        Some(self.finish_reachable_block_layout(lines, counts, payload))
    }

    fn record_hunk_entry_references(&mut self) {
        for output in &self.root_metadata.linker_outputs {
            if output.format() != Some(LinkerOutputFormat::Hunk) {
                continue;
            }
            let Some(entry_section) = output
                .option_text_list("sections")
                .and_then(|names| names.first())
            else {
                continue;
            };
            let Some(section) = self.sections.get(entry_section) else {
                continue;
            };
            if section.kind != SectionKind::Code {
                continue;
            }
            let Some(entry_address) = section.base_addr.unwrap_or(0).checked_add(section.start_pc)
            else {
                continue;
            };
            // AmigaDOS begins execution at the first byte of the first Hunk.
            // An owned block at that address is an output root even without a
            // source-level reference to its label.
            let entry = self.reachable_blocks.iter().find(|block| {
                self.section_symbol_sections
                    .get(&block.symbol)
                    .is_some_and(|name| name.eq_ignore_ascii_case(entry_section))
                    && self
                        .symbols
                        .entry(&block.symbol)
                        .is_some_and(|symbol| symbol.val == entry_address)
            });
            if let Some(entry) = entry {
                let importing_module = self
                    .root_metadata
                    .root_module_id
                    .as_deref()
                    .or_else(|| {
                        let entry_module = entry.module.as_deref()?;
                        self.symbols
                            .modules()
                            .iter()
                            .find(|module| {
                                module.imports.iter().any(|import| {
                                    import.module_id.eq_ignore_ascii_case(entry_module)
                                })
                            })
                            .map(|module| module.name.as_str())
                    })
                    .or(entry.module.as_deref())
                    .map(str::to_string);
                if let Some(importing_module) = importing_module {
                    self.symbols
                        .record_output_root_reference(&importing_module, &entry.symbol);
                }
            }
        }
    }

    fn record_reachability_edges(&mut self, imported_modules: &HashSet<String>) {
        let declared_edges: Vec<_> = self
            .declaration_block_owners
            .iter()
            .filter_map(|(name, owner)| {
                Some((
                    self.symbols.entry(name)?.name.clone(),
                    owner.as_ref()?.clone(),
                ))
            })
            .collect();
        for (name, owner) in declared_edges {
            self.symbols.record_symbol_reference(&name, &owner);
        }
        // A qualified reference to any symbol inside a block retains the block,
        // including its fall-through code and the block's outgoing dependencies.
        // A symbol can belong to several nested blocks. Index the blocks
        // once and probe only the complete dotted prefixes of each name.
        let mut blocks_by_name = HashMap::<_, Vec<_>>::new();
        for block in &self.reachable_blocks {
            blocks_by_name
                .entry(block.symbol.to_ascii_uppercase())
                .or_default()
                .push(&block.symbol);
        }
        let mut ownership_edges = Vec::new();
        if !blocks_by_name.is_empty() {
            for entry in self.symbols.entries() {
                let name = entry.name.to_ascii_uppercase();
                if self.declaration_block_owners.contains_key(&name) {
                    continue;
                }
                for prefix in qualified_prefixes(&name) {
                    if let Some(owners) = blocks_by_name.get(prefix) {
                        for &owner in owners {
                            ownership_edges.push((entry.name.clone(), owner));
                        }
                    }
                }
            }
        }
        for (inside, owner) in ownership_edges {
            self.symbols.record_symbol_reference(&inside, owner);
        }
        // A root module's unowned references are already roots of the
        // traversal. Copying them onto every label in the section creates
        // a quadratic number of redundant edges on each layout pass.
        // Imported sections still need edges from their reached symbols.
        if imported_modules.is_empty() {
            return;
        }
        let mut symbols_by_module_section: HashMap<(String, String), Vec<String>> = HashMap::new();
        for (symbol, section) in &self.section_symbol_sections {
            if let Some(module) = self
                .symbols
                .entry(symbol)
                .and_then(|entry| entry.module_id.as_deref())
            {
                let module = module.to_ascii_uppercase();
                if !imported_modules.contains(&module) {
                    continue;
                }
                symbols_by_module_section
                    .entry((module, section.to_ascii_uppercase()))
                    .or_default()
                    .push(symbol.clone());
            }
        }
        let mut section_references = Vec::new();
        for module in self.symbols.modules() {
            for (section, references) in &module.unowned_references {
                let key = (
                    module.name.to_ascii_uppercase(),
                    section.to_ascii_uppercase(),
                );
                if let Some(symbols) = symbols_by_module_section.get(&key) {
                    for symbol in symbols {
                        section_references.extend(
                            references
                                .iter()
                                .map(|target| (symbol.clone(), target.clone())),
                        );
                    }
                }
            }
        }
        for (source, target) in section_references {
            self.symbols.record_symbol_reference(&source, &target);
        }
    }

    fn record_hunk_library_roots(&mut self) {
        let selected: HashSet<&str> = self
            .root_metadata
            .linker_outputs
            .iter()
            .filter(|output| BUILTIN_OUTPUTS.requirements(output).export_roots)
            .filter_map(|output| output.option_text_list("sections"))
            .flatten()
            .map(String::as_str)
            .collect();
        if selected.is_empty() {
            return;
        }

        let mut roots = Vec::new();
        for symbol in self.symbols.entries() {
            if symbol.visibility != SymbolVisibility::Public {
                continue;
            }
            let (Some(owner), Some(section)) = (
                symbol.module_id.as_deref(),
                self.section_symbol_sections.get(&symbol.name),
            ) else {
                continue;
            };
            if let Some(logical) = self.symbols.logical_section(owner, section) {
                for module in self.symbols.modules() {
                    for import in &module.imports {
                        if import.module_id.eq_ignore_ascii_case(owner)
                            && Self::resolved_import_section_target(
                                &self.sections,
                                &self.concrete_section_declarations,
                                &module.name,
                                import,
                                logical,
                                true,
                            )
                            .is_some_and(|target| selected.contains(target.as_str()))
                        {
                            roots.push((module.name.clone(), symbol.name.clone()));
                        }
                    }
                }
            } else if selected.contains(section.as_str()) {
                let root = self
                    .root_metadata
                    .root_module_id
                    .as_deref()
                    .unwrap_or(owner);
                roots.push((root.to_string(), symbol.name.clone()));
            }
        }
        for (root, symbol) in roots {
            self.symbols.record_output_root_reference(&root, &symbol);
        }
    }

    fn finish_reachable_block_layout(
        &mut self,
        lines: &[String],
        mut counts: PassCounts,
        payload: SectionPayload,
    ) -> PassCounts {
        if counts.errors != 0 {
            return counts;
        }
        if self.block_relayout.is_some() {
            return counts;
        }

        let mut plan = ReachableBlockRelayout::default();
        let reachable_units = self.symbols.reachable_units_from_root_references();
        for module in self.symbols.modules() {
            for import in &module.imports {
                for unit in reachable_units.iter().filter(|unit| {
                    unit.importing_module.eq_ignore_ascii_case(&module.name)
                        && unit.module_id.eq_ignore_ascii_case(&import.module_id)
                }) {
                    let Some(source) = self.section_symbol_sections.get(&unit.full_name) else {
                        continue;
                    };
                    let Some(logical_section) =
                        self.symbols.logical_section(&import.module_id, source)
                    else {
                        continue;
                    };
                    let Some(target) = Self::resolved_import_section_target(
                        &self.sections,
                        &self.concrete_section_declarations,
                        &module.name,
                        import,
                        logical_section,
                        true,
                    ) else {
                        continue;
                    };
                    if let Some(previous) = plan.mapped_sections.get(source) {
                        if !previous.eq_ignore_ascii_case(&target) {
                            self.diagnostics.push(Diagnostic::new(
                                import.span.line,
                                Severity::Error,
                                AsmError::new(
                                    AsmErrorKind::Directive,
                                    "A reachable logical section cannot map to multiple concrete sections in one assembly",
                                    Some(source),
                                ),
                            ));
                            counts.errors += 1;
                            return counts;
                        }
                    }
                    plan.mapped_sections.insert(source.clone(), target);
                }
            }
        }
        // Expand only original reachable names. A declared owner takes
        // precedence over the fallback inferred from dotted spelling.
        let mut reachable = HashSet::new();
        for unit in reachable_units {
            let name = unit.full_name.to_ascii_uppercase();
            if !self.declaration_block_owners.contains_key(&name) {
                reachable.extend(qualified_prefixes(&name).map(str::to_owned));
            }
            reachable.insert(name);
        }
        let imported_modules: HashSet<_> = self
            .symbols
            .modules()
            .iter()
            .flat_map(|module| module.imports.iter())
            .map(|import| import.module_id.to_ascii_uppercase())
            .collect();
        for block in &self.reachable_blocks {
            let imported = block
                .module
                .as_ref()
                .is_some_and(|module| imported_modules.contains(&module.to_ascii_uppercase()));
            let mapped = block
                .section
                .as_ref()
                .is_some_and(|section| plan.mapped_sections.contains_key(section));
            if !imported && !mapped {
                continue;
            }
            let symbol = block.symbol.to_ascii_uppercase();
            if reachable.contains(&symbol) {
                continue;
            }
            plan.skipped_lines
                .extend(block.first_line..=block.last_line);
        }
        if plan.mapped_sections.is_empty() && plan.skipped_lines.is_empty() {
            return counts;
        }
        plan.placement_bases = self
            .sections
            .iter()
            .filter_map(|(name, section)| section.base_addr.map(|base| (name.clone(), base)))
            .collect();
        let mut source_by_target = HashMap::new();
        for (source, target) in &plan.mapped_sections {
            if source.eq_ignore_ascii_case(target) {
                continue;
            }
            if let Some(previous) = source_by_target.insert(target.to_ascii_uppercase(), source) {
                self.diagnostics.push(Diagnostic::new(
                    0,
                    Severity::Error,
                    AsmError::new(
                        AsmErrorKind::Directive,
                        &format!(
                            "Logical sections '{previous}' and '{source}' cannot yet share mapped target '{target}'"
                        ),
                        Some(target),
                    ),
                ));
                counts.errors += 1;
                return counts;
            }
            let Some(section) = self.sections.get(target) else {
                continue;
            };
            let Some(origin) = section.base_addr.unwrap_or(0).checked_add(section.max_pc) else {
                self.diagnostics.push(Diagnostic::new(
                    0,
                    Severity::Error,
                    AsmError::new(
                        AsmErrorKind::Directive,
                        "Mapped section origin exceeds address range",
                        Some(target),
                    ),
                ));
                counts.errors += 1;
                return counts;
            };
            plan.virtual_origins.insert(source.clone(), origin);
        }

        let registry = std::mem::replace(&mut self.registry, ModuleRegistry::new());
        let mut replay = Assembler::with_cpu_and_registry(self.initial_cpu, registry);
        replay.max_loop_iterations = self.max_loop_iterations;
        replay.opasm_package_path = self.opasm_package_path.clone();
        replay.runtime_family_models = self.runtime_family_models.clone();
        replay.runtime_line_router = self.runtime_line_router.clone();
        replay.collect_runtime_traces = self.collect_runtime_traces;
        replay.implicit_hunk_output_requested = self.implicit_hunk_output_requested;
        replay.prepared_source = self.prepared_source.take();
        replay.binary_resources = self.binary_resources.clone();
        // Replay rebuilds emitted state, but must retain graph-derived template
        // visibility and origins for active includes in macros and segments.
        replay.module_macro_names = self.module_macro_names.clone();
        replay.module_template_seeds = self.module_template_seeds.clone();
        replay.module_parameters = self.module_parameters.clone();
        let skipped_owners: HashSet<_> = self
            .reachable_blocks
            .iter()
            .filter(|block| plan.skipped_lines.contains(&block.first_line))
            .map(|block| block.symbol.to_ascii_uppercase())
            .collect();
        let mut retained: HashSet<_> = self
            .pruned_schemas
            .iter()
            .map(|snapshot| snapshot.definition.name.to_ascii_uppercase())
            .collect();
        replay.pruned_schemas = self.pruned_schemas.clone();
        for usage in &self.schema_replay_uses {
            if usage
                .owner
                .as_ref()
                .is_some_and(|owner| skipped_owners.contains(&owner.to_ascii_uppercase()))
            {
                continue;
            }
            let name = usage.snapshot.definition.name.to_ascii_uppercase();
            if self
                .declaration_block_owners
                .get(&name)
                .and_then(Option::as_ref)
                .is_some_and(|owner| skipped_owners.contains(&owner.to_ascii_uppercase()))
                && retained.insert(name)
            {
                replay.pruned_schemas.push(usage.snapshot.clone());
            }
        }
        replay.block_relayout = Some(Rc::new(plan));
        let result = replay
            .run_first_pass(lines, false, payload)
            .expect("pre-discovered layout cannot request discovery");
        *self = replay;
        result
    }

    pub fn pass2<W: Write>(
        &mut self,
        lines: &[String],
        listing: &mut ListingWriter<W>,
    ) -> std::io::Result<PassCounts> {
        let prepared_matches_lines = self
            .prepared_source
            .as_ref()
            .map(|prepared| prepared.matches_lines(lines))
            .unwrap_or(false);
        if !prepared_matches_lines {
            self.prepared_source = Some(PreparedSource::from_lines(lines));
        }
        let pass2_started_at = Instant::now();
        let pass1_loop_trace = self.loop_iteration_trace_pass1.clone();
        let uses_implicit_hunk_code_section =
            Self::uses_implicit_hunk_code_section(lines, self.implicit_hunk_output_requested);
        self.prepare_runtime_execution_model();
        let runtime_execution_model = self.runtime_execution_model.take();
        let mut asm_line = AsmLine::with_cpu_metadata_and_execution_model(
            &mut self.symbols,
            self.initial_cpu,
            &self.registry,
            RootMetadata {
                root_module_id: self.root_metadata.root_module_id.clone(),
                ..RootMetadata::default()
            },
            runtime_execution_model,
        );
        if let Some(models) = &self.runtime_family_models {
            asm_line.set_runtime_family_models(models.clone());
        }
        asm_line.set_binary_resources(self.binary_resources.clone());
        asm_line.previous_instruction_choices = self.instruction_choices.clone();
        asm_line
            .active_sources
            .set_seeds(self.module_template_seeds.clone());
        asm_line.set_module_parameters(self.module_parameters.clone());
        asm_line.set_runtime_line_router(self.runtime_line_router.clone());
        asm_line.set_reachable_block_relayout(self.block_relayout.clone());
        asm_line.set_runtime_parse_cache(Some(self.runtime_parse_cache.clone()));
        asm_line.set_collect_runtime_traces(self.collect_runtime_traces);
        asm_line.set_profile_phase(AsmProfilePhase::Pass2);
        if listing.is_enabled() {
            asm_line.hunk_listing_sections = HunkListingSections::from_outputs(
                &self.root_metadata.linker_outputs,
                self.implicit_hunk_output_requested,
            );
        }
        asm_line.clear_conditionals();
        asm_line.clear_scopes();
        // Bind before or after a declaration at the point where its section
        // offset is known, independently of placement and public visibility.
        asm_line.output_state.pending_exports = self
            .root_metadata
            .object_exports
            .iter()
            .map(|(external, (label, line))| (label.clone(), (external.clone(), *line)))
            .collect();
        asm_line.output_state.hunk_imports_seen = !self.root_metadata.hunk_libraries.is_empty()
            || !self.root_metadata.object_imports.is_empty();
        asm_line.layout.section_symbol_sections = self.section_symbol_sections.clone();
        asm_line.layout.concrete_section_declarations = self.concrete_section_declarations.clone();
        asm_line.layout.absolute_constant_symbols = self.absolute_constant_symbols.clone();
        asm_line.layout.symbol_relocations = self.symbol_relocations.clone();
        asm_line.scalar_value_symbols = self.scalar_value_symbols.clone();
        asm_line.seed_typed_value_observations(self.typed_value_observations.clone());
        if let Err(error) = asm_line.seed_schema_replay(&self.pruned_schemas) {
            self.diagnostics
                .push(Diagnostic::new(0, Severity::Error, error));
            let mut counts = PassCounts::new();
            counts.errors = 1;
            return Ok(counts);
        }
        // Seed pass2 with pass1 placement/layout state so section-local encoding
        // (especially relative branches) uses rebased absolute addresses even if
        // .place/.pack directives appear later in source order.
        asm_line.layout.sections = self.sections.clone();
        asm_line.layout.regions = self.regions.clone();
        for section in asm_line.layout.sections.values_mut() {
            section.pc = 0;
            section.bytes.clear();
            if let Some(&size) = self.measured_section_lengths.get(section.declaration_order) {
                // Capacity is only a hint. Keep ordinary incremental growth on
                // reservation failure and if the emitted bytes differ in size.
                let _ = section.bytes.try_reserve_exact(size);
            }
            section.relocation_free_certified = true;
            section.hunk_relocation_compatible = true;
            section.hunk_fixup_error = None;
            section.output_fixups.clear();
            section.hunk_debug = None;
            section.hunk_exports = None;
            section.object_exports = None;
            section.object_absolute_exports = None;
            section.emitted = false;
        }
        if uses_implicit_hunk_code_section {
            Self::seed_implicit_hunk_code_section(&mut asm_line);
        }
        Self::enable_hunk_metadata(
            &self.root_metadata.linker_outputs,
            self.block_relayout.as_deref(),
            &mut asm_line.layout.sections,
        );
        self.image = ImageStore::new();

        let mut addr: u32 = 0;
        let line_num: u32 = u32::try_from(lines.len())
            .unwrap_or(u32::MAX.saturating_sub(1))
            .saturating_add(1);
        let mut counts = PassCounts::new();
        let diagnostics = &mut self.diagnostics;
        let image = &mut self.image;
        let mut pass2_loop_trace_cursor = 0usize;

        if let Some(err) = image.init_error() {
            let message = format!("failed to initialize image store: {err}");
            let diag = Diagnostic::new(
                line_num,
                Severity::Error,
                AsmError::new(AsmErrorKind::Io, &message, None),
            );
            diagnostics.push(diag.clone());
            phase_profile::record_direct(
                PhaseBucket::Pass2DiagnosticsGeneration,
                Duration::default(),
            );
            listing.write_diagnostic_with_annotations(&diag, lines)?;
            counts.errors += 1;
            counts.lines = u32::try_from(lines.len()).unwrap_or(u32::MAX);
            self.qualified_reachability_profile.pass2_total_time = pass2_started_at.elapsed();
            phase_profile::record_direct(
                PhaseBucket::Pass2Total,
                self.qualified_reachability_profile.pass2_total_time,
            );
            self.emit_qualified_reachability_profile();
            self.emit_rust_symbol_profile();
            self.emit_module_timing_profile();
            return Ok(counts);
        }

        Self::execute_pass2_lines(
            lines,
            0,
            lines.len(),
            &mut asm_line,
            &mut addr,
            &mut counts,
            diagnostics,
            listing,
            image,
            &pass1_loop_trace,
            &mut pass2_loop_trace_cursor,
            &mut self.module_timing_profile,
            None,
            self.prepared_source.as_ref(),
            self.max_loop_iterations,
        )?;

        if counts.errors == 0 {
            if let Some(diagnostic) = asm_line.missing_acquired_graph_site() {
                listing.write_diagnostic_with_annotations(&diagnostic, lines)?;
                diagnostics.push(diagnostic);
                counts.errors += 1;
            }
        }

        if pass2_loop_trace_cursor != pass1_loop_trace.len() {
            let diagnostic = Diagnostic::new(
                u32::try_from(lines.len()).unwrap_or(u32::MAX),
                Severity::Error,
                AsmError::new(
                    AsmErrorKind::Directive,
                    "loop traversal changed between passes",
                    None,
                ),
            );
            listing.write_diagnostic_with_annotations(&diagnostic, lines)?;
            diagnostics.push(diagnostic);
            counts.errors += 1;
        }

        if self.collect_runtime_traces {
            self.runtime_processing_traces.extend(
                asm_line
                    .take_runtime_processing_traces()
                    .into_iter()
                    .map(|(line_num, trace)| (2, line_num, trace)),
            );
        }
        self.runtime_lockstep_report
            .extend(asm_line.take_runtime_lockstep_report());
        #[cfg(test)]
        if self.collect_runtime_traces {
            Self::assert_partitioned_runtime_traces_present(lines, &self.runtime_processing_traces);
        }

        if !asm_line.cond_is_empty() {
            let err = AsmError::new(AsmErrorKind::Conditional, "Found .if without .endif", None);
            let diag = Diagnostic::new(line_num, Severity::Error, err.clone())
                .with_help("add a matching .endif to close the open conditional block")
                .with_fixit(asm::error::Fixit {
                    file: None,
                    line: line_num,
                    col_start: Some(1),
                    col_end: Some(1),
                    replacement: ".endif".to_string(),
                    applicability: "machine-applicable".to_string(),
                });
            diagnostics.push(diag.clone());
            phase_profile::record_direct(
                PhaseBucket::Pass2DiagnosticsGeneration,
                Duration::default(),
            );
            listing.write_diagnostic_with_annotations(&diag, lines)?;
            asm_line.clear_conditionals();
            counts.errors += 1;
        }

        if let Some(error) = asm_line.metadata_completion_error() {
            let diag = Diagnostic::new(line_num, Severity::Error, error);
            diagnostics.push(diag.clone());
            phase_profile::record_direct(
                PhaseBucket::Pass2DiagnosticsGeneration,
                Duration::default(),
            );
            listing.write_diagnostic_with_annotations(&diag, lines)?;
            counts.errors += 1;
        }

        if let Some((open, close)) = asm_line.unclosed_lexical_scope() {
            let err = AsmError::new(
                AsmErrorKind::Directive,
                &format!("Found {open} without {close}"),
                None,
            );
            let diag = Diagnostic::new(line_num, Severity::Error, err);
            diagnostics.push(diag.clone());
            phase_profile::record_direct(
                PhaseBucket::Pass2DiagnosticsGeneration,
                Duration::default(),
            );
            listing.write_diagnostic_with_annotations(&diag, lines)?;
            counts.errors += 1;
        }

        if asm_line.in_module() {
            let err = AsmError::new(
                AsmErrorKind::Directive,
                "Found .module without .endmodule",
                None,
            );
            let diag = Diagnostic::new(line_num, Severity::Error, err.clone())
                .with_help("add a matching .endmodule to close the open module block")
                .with_fixit(asm::error::Fixit {
                    file: None,
                    line: line_num,
                    col_start: Some(1),
                    col_end: Some(1),
                    replacement: ".endmodule".to_string(),
                    applicability: "machine-applicable".to_string(),
                });
            diagnostics.push(diag.clone());
            phase_profile::record_direct(
                PhaseBucket::Pass2DiagnosticsGeneration,
                Duration::default(),
            );
            listing.write_diagnostic_with_annotations(&diag, lines)?;
            counts.errors += 1;
        }

        asm_line.close_automatic_section();
        if asm_line.in_user_section() {
            let err = AsmError::new(
                AsmErrorKind::Directive,
                "Found .section without .endsection",
                None,
            );
            let diag = Diagnostic::new(line_num, Severity::Error, err.clone())
                .with_help("add a matching .endsection to close the open section block")
                .with_fixit(asm::error::Fixit {
                    file: None,
                    line: line_num,
                    col_start: Some(1),
                    col_end: Some(1),
                    replacement: ".endsection".to_string(),
                    applicability: "machine-applicable".to_string(),
                });
            diagnostics.push(diag.clone());
            phase_profile::record_direct(
                PhaseBucket::Pass2DiagnosticsGeneration,
                Duration::default(),
            );
            listing.write_diagnostic_with_annotations(&diag, lines)?;
            counts.errors += 1;
        }

        if let Some(open_line) = asm_line.open_struct_line() {
            let err = AsmError::new(
                AsmErrorKind::Directive,
                &format!("unterminated .struct (opened at line {open_line})"),
                None,
            );
            let diag = Diagnostic::new(line_num, Severity::Error, err.clone())
                .with_help("add a matching .endstruct to close the open struct definition")
                .with_fixit(asm::error::Fixit {
                    file: None,
                    line: line_num,
                    col_start: Some(1),
                    col_end: Some(1),
                    replacement: ".endstruct".to_string(),
                    applicability: "machine-applicable".to_string(),
                });
            diagnostics.push(diag.clone());
            phase_profile::record_direct(
                PhaseBucket::Pass2DiagnosticsGeneration,
                Duration::default(),
            );
            listing.write_diagnostic_with_annotations(&diag, lines)?;
            asm_line.clear_struct_definition();
            counts.errors += 1;
        }

        for (name, line) in asm_line.output_state.pending_exports.values() {
            let error = AsmError::new(
                AsmErrorKind::Directive,
                ".export requires a defined section label with matching case",
                Some(name),
            );
            let diag = Diagnostic::new(*line, Severity::Error, error);
            listing.write_diagnostic_with_annotations(&diag, lines)?;
            diagnostics.push(diag);
            counts.errors += 1;
        }
        let sections = asm_line.take_sections();
        let mut deferred_sections: Vec<_> = sections
            .iter()
            .filter_map(|(name, section)| {
                if section.is_bss() || section.bytes.is_empty() || section.emitted {
                    return None;
                }
                section
                    .base_addr
                    .map(|base_addr| (base_addr, name, section))
            })
            .collect();
        deferred_sections.sort_by_key(|(base_addr, name, _)| (*base_addr, *name));
        for (base_addr, _, section) in deferred_sections {
            let output_image_started_at = Instant::now();
            image.store_slice(base_addr, &section.flat_bytes(&sections));
            phase_profile::record_direct(
                PhaseBucket::Pass2OutputImageEmission,
                output_image_started_at.elapsed(),
            );
        }

        if Self::cpu_warns_for_wide_output(asm_line.cpu) {
            if let Ok(Some((_min_addr, max_addr))) = image.output_range() {
                if max_addr > 0xFFFF {
                    let message = format!(
                        "assembled output exceeds 64 KB for CPU {} (max emitted address ${max_addr:08X})",
                        asm_line.cpu.as_str()
                    );
                    let diag = Diagnostic::new(
                        line_num.saturating_sub(1),
                        Severity::Warning,
                        AsmError::new(AsmErrorKind::Assembler, &message, None),
                    );
                    diagnostics.push(diag.clone());
                    phase_profile::record_direct(
                        PhaseBucket::Pass2DiagnosticsGeneration,
                        Duration::default(),
                    );
                    listing.write_diagnostic_with_annotations(&diag, lines)?;
                    counts.warnings += 1;
                }
            }
        }

        self.cpu = asm_line.cpu;
        self.runtime_execution_model = asm_line.opthread_execution_model.take();
        self.absolute_constant_symbols = asm_line.layout.absolute_constant_symbols.clone();
        self.symbol_relocations = asm_line.layout.symbol_relocations.clone();
        self.scalar_value_symbols = std::mem::take(&mut asm_line.scalar_value_symbols);
        self.concrete_section_declarations = asm_line.layout.concrete_section_declarations.clone();
        self.sections = sections;
        if counts.errors == 0 {
            if let Err(error) = self.apply_reachable_section_maps() {
                self.diagnostics
                    .push(Diagnostic::new(line_num, Severity::Error, error));
                counts.errors += 1;
            }
        }
        self.refresh_hunk_output_relocation_dispositions();
        counts.lines = u32::try_from(lines.len()).unwrap_or(u32::MAX);
        self.qualified_reachability_profile.pass2_total_time = pass2_started_at.elapsed();
        phase_profile::record_direct(
            PhaseBucket::Pass2Total,
            self.qualified_reachability_profile.pass2_total_time,
        );
        let dedup_started_at = Instant::now();
        self.dedup_current_diagnostics();
        phase_profile::record_direct(
            PhaseBucket::Pass2DiagnosticsDedup,
            dedup_started_at.elapsed(),
        );
        self.emit_qualified_reachability_profile();
        self.emit_rust_symbol_profile();
        self.emit_module_timing_profile();
        Ok(counts)
    }

    fn uses_implicit_hunk_code_section(
        lines: &[String],
        implicit_hunk_output_requested: bool,
    ) -> bool {
        let mut has_explicit_section = false;
        let mut has_hunk_output_without_sections = false;
        for line in lines {
            let source = line.split(';').next().unwrap_or("").to_ascii_lowercase();
            let trimmed = source.trim_start();
            let compact: String = source.chars().filter(|c| !c.is_whitespace()).collect();
            if trimmed.starts_with(".section") {
                has_explicit_section = true;
            }
            if trimmed.starts_with(".output")
                && (compact.contains("format=hunk")
                    || compact.contains("format=\"hunk\"")
                    || compact.contains("format=\"hunk-object\""))
                && !compact.contains("sections=")
            {
                has_hunk_output_without_sections = true;
            }
        }

        (implicit_hunk_output_requested || has_hunk_output_without_sections)
            && !has_explicit_section
    }

    fn seed_implicit_hunk_code_section(asm_line: &mut AsmLine<'_>) {
        asm_line
            .layout
            .sections
            .entry(IMPLICIT_HUNK_CODE_SECTION_NAME.to_string())
            .or_insert_with(|| SectionState {
                align: 1,
                kind: vm::output_model::SectionKind::Code,
                declaration_order: 0,
                ..Default::default()
            });
        asm_line.layout.current_section = Some(IMPLICIT_HUNK_CODE_SECTION_NAME.to_string());
    }

    fn refresh_hunk_output_relocation_dispositions(&mut self) {
        for output in &mut self.root_metadata.linker_outputs {
            if !BUILTIN_OUTPUTS.requirements(output).relocations {
                continue;
            }
            output.relocation_disposition =
                Self::hunk_output_relocation_disposition(output, &self.sections);
        }
    }

    pub(crate) fn concrete_section_declaration_key(
        module_name: &str,
        section_name: &str,
    ) -> String {
        format!(
            "{}\n{}",
            module_name.to_ascii_uppercase(),
            section_name.to_ascii_uppercase()
        )
    }

    fn has_concrete_section_declaration(
        concrete_section_declarations: &HashSet<String>,
        module_name: &str,
        section_name: &str,
    ) -> bool {
        concrete_section_declarations.contains(&Self::concrete_section_declaration_key(
            module_name,
            section_name,
        ))
    }

    fn section_kinds_are_compatible(
        source_kind: LogicalSectionKind,
        target_kind: SectionKind,
    ) -> bool {
        matches!(
            (source_kind, target_kind),
            (LogicalSectionKind::Code, SectionKind::Code)
                | (LogicalSectionKind::Data, SectionKind::Data)
                | (LogicalSectionKind::Bss, SectionKind::Bss)
        )
    }

    fn imported_module_keys(&self) -> HashSet<String> {
        self.symbols
            .modules()
            .iter()
            .flat_map(|module| module.imports.iter())
            .map(|import| import.module_id.to_ascii_uppercase())
            .collect()
    }

    fn resolved_import_section_target(
        sections: &HashMap<String, SectionState>,
        concrete_section_declarations: &HashSet<String>,
        importing_module: &str,
        import: &ModuleImport,
        logical_section: &LogicalSectionContract,
        allow_same_name_default: bool,
    ) -> Option<String> {
        if let Some(map) = import
            .section_maps
            .iter()
            .find(|map| map.logical.eq_ignore_ascii_case(&logical_section.name))
        {
            return Some(map.concrete.clone());
        }

        if !allow_same_name_default {
            return None;
        }

        if !Self::has_concrete_section_declaration(
            concrete_section_declarations,
            importing_module,
            &logical_section.name,
        ) {
            return None;
        }

        let target = sections.get(&logical_section.name)?;
        if Self::section_kinds_are_compatible(logical_section.kind, target.kind) {
            Some(logical_section.name.clone())
        } else {
            None
        }
    }

    fn apply_reachable_section_maps(&mut self) -> Result<(), AsmError> {
        let Some(plan) = &self.block_relayout else {
            return Ok(());
        };
        let started_at = Instant::now();
        // Placement reserves retained logical extents during layout replay.
        // Check final projected spans before mutating sections or the image.
        for region in self.regions.values() {
            for pair in region.placed.windows(2) {
                let Some(first) = self.sections.get(&pair[0].name) else {
                    continue;
                };
                let Some(next) = self.sections.get(&pair[1].name) else {
                    continue;
                };
                let (Some(first_base), Some(next_base)) = (first.base_addr, next.base_addr) else {
                    continue;
                };
                let mapped_growth = plan
                    .mapped_sections
                    .iter()
                    .find_map(|(source, target)| {
                        if source.eq_ignore_ascii_case(target)
                            || !target.eq_ignore_ascii_case(&pair[0].name)
                        {
                            None
                        } else {
                            self.sections.get(source).map(|section| section.max_pc)
                        }
                    })
                    .unwrap_or(0);
                if u64::from(first_base) + u64::from(first.max_pc) + u64::from(mapped_growth)
                    > u64::from(next_base)
                {
                    return Err(AsmError::new(
                        AsmErrorKind::Directive,
                        "Mapped section overlaps the next placed section",
                        Some(&pair[0].name),
                    ));
                }
            }
        }
        for (source, target) in &plan.mapped_sections {
            if source.eq_ignore_ascii_case(target) {
                continue;
            }
            let Some(source_section) = self.sections.get(source) else {
                continue;
            };
            let bytes = source_section.bytes.clone();
            let size = source_section.max_pc;
            let fixups = source_section.output_fixups.clone();
            let debug = source_section.hunk_debug.clone();
            let exports = source_section.hunk_exports.clone();
            let object_exports = source_section.object_exports.clone();
            let absolute_exports = source_section.object_absolute_exports.clone();
            let relocation_free = source_section.relocation_free_certified;
            let hunk_compatible = source_section.hunk_relocation_compatible;
            let hunk_error = source_section.hunk_fixup_error.clone();
            let Some(target_section) = self.sections.get_mut(target) else {
                continue;
            };
            let base_offset = target_section.max_pc;
            let new_size = base_offset.checked_add(size).ok_or_else(|| {
                AsmError::new(
                    AsmErrorKind::Directive,
                    "Mapped section size overflows address range",
                    Some(target),
                )
            })?;
            if let Some(base) = target_section.base_addr {
                let end = base
                    .checked_add(new_size.saturating_sub(1))
                    .ok_or_else(|| {
                        AsmError::new(
                            AsmErrorKind::Directive,
                            "Mapped section address overflows",
                            Some(target),
                        )
                    })?;
                if let Some(region) = self.regions.values().find(|region| {
                    region
                        .placed
                        .iter()
                        .any(|placed| placed.name.eq_ignore_ascii_case(target))
                }) {
                    if end > region.end {
                        return Err(AsmError::new(
                            AsmErrorKind::Directive,
                            "Mapped section exceeds its placed region",
                            Some(target),
                        ));
                    }
                }
            }
            if !target_section.is_bss() {
                let offset = usize::try_from(base_offset).map_err(|_| {
                    AsmError::new(
                        AsmErrorKind::Directive,
                        "Mapped section offset exceeds host range",
                        Some(target),
                    )
                })?;
                target_section.bytes.resize(offset, 0);
                target_section.bytes.extend_from_slice(&bytes);
            }
            for mut fixup in fixups {
                fixup.source_section = target.clone();
                fixup.offset = fixup.offset.checked_add(base_offset).ok_or_else(|| {
                    AsmError::new(
                        AsmErrorKind::Directive,
                        "Mapped relocation offset overflows",
                        Some(target),
                    )
                })?;
                target_section.output_fixups.push(fixup);
            }
            if let (Some(source), Some(target)) = (debug, &mut target_section.hunk_debug) {
                for (file, mut lines) in source.lines {
                    for line in &mut lines {
                        line.offset += base_offset;
                    }
                    target.lines.entry(file).or_default().append(&mut lines);
                }
                if let (Some(source), Some(target)) = (source.symbols, &mut target.symbols) {
                    target.extend(
                        source
                            .into_iter()
                            .map(|(name, offset)| (name, offset + base_offset)),
                    );
                }
            }
            if let (Some(source), Some(target)) = (exports, &mut target_section.hunk_exports) {
                target.extend(
                    source
                        .into_iter()
                        .map(|(name, offset)| (name, offset + base_offset)),
                );
            }
            if let Some(exports) = absolute_exports {
                target_section
                    .object_absolute_exports
                    .get_or_insert_with(Default::default)
                    .extend(*exports);
            }
            if let Some(exports) = object_exports {
                target_section
                    .object_exports
                    .get_or_insert_with(Default::default)
                    .extend(
                        exports
                            .into_iter()
                            .map(|(name, offset)| (name, offset + base_offset)),
                    );
            }
            target_section.relocation_free_certified &= relocation_free;
            target_section.hunk_relocation_compatible &= hunk_compatible;
            if target_section.hunk_fixup_error.is_none() {
                target_section.hunk_fixup_error = hunk_error;
            }
            target_section.max_pc = new_size;
            target_section.pc = new_size;
            if let Some(image_addr) = target_section
                .base_addr
                .and_then(|base| base.checked_add(base_offset))
            {
                let bytes = self.sections[source].flat_bytes(&self.sections);
                self.image.store_slice(image_addr, &bytes);
            }
        }
        self.qualified_reachability_profile.apply_section_maps_time += started_at.elapsed();
        self.qualified_reachability_profile.apply_section_maps_count += 1;
        Ok(())
    }

    fn enable_hunk_metadata(
        outputs: &[LinkerOutputDirective],
        relayout: Option<&ReachableBlockRelayout>,
        sections: &mut HashMap<String, SectionState>,
    ) {
        let implicit = vm::output_model::implicit_hunk_section_names(sections);
        for output in outputs {
            let requirements = BUILTIN_OUTPUTS.requirements(output);
            if !requirements.source_lines && !requirements.export_roots {
                continue;
            }
            let names = output.option_text_list("sections").unwrap_or(&implicit);
            for (name, section) in &mut *sections {
                let target = relayout
                    .and_then(|plan| plan.mapped_sections.get(name))
                    .unwrap_or(name);
                if !(names.contains(name) || names.contains(target)) {
                    continue;
                }
                if requirements.export_roots {
                    section.hunk_exports.get_or_insert_with(Default::default);
                }
                if requirements.source_lines {
                    let debug = section.hunk_debug.get_or_insert_with(Default::default);
                    if requirements.symbols {
                        debug.symbols.get_or_insert_with(Default::default);
                    }
                }
            }
        }
    }

    pub fn hunk_output_relocation_disposition_for(
        &self,
        output: &LinkerOutputDirective,
    ) -> vm::output_model::LinkerOutputRelocationDisposition {
        Self::hunk_output_relocation_disposition(output, &self.sections)
    }

    fn hunk_output_relocation_disposition(
        output: &LinkerOutputDirective,
        sections: &HashMap<String, SectionState>,
    ) -> vm::output_model::LinkerOutputRelocationDisposition {
        let implicit_section_names;
        let section_names = if let Some(section_names) = output.option_text_list("sections") {
            section_names
        } else if sections.contains_key(IMPLICIT_HUNK_CODE_SECTION_NAME) {
            implicit_section_names = vm::output_model::implicit_hunk_section_names(sections);
            &implicit_section_names
        } else {
            return vm::output_model::LinkerOutputRelocationDisposition::Unknown;
        };
        if section_names.is_empty() {
            return vm::output_model::LinkerOutputRelocationDisposition::Unknown;
        }
        if section_names.iter().all(|section_name| {
            sections
                .get(section_name)
                .is_some_and(|section| section.relocation_free_certified)
        }) {
            vm::output_model::LinkerOutputRelocationDisposition::ProvenRelocationFree
        } else if section_names.iter().all(|section_name| {
            sections.get(section_name).is_some_and(|section| {
                section.hunk_relocation_compatible
                    && (section.relocation_free_certified || !section.output_fixups.is_empty())
            })
        }) {
            vm::output_model::LinkerOutputRelocationDisposition::RelocationRecordsPresent
        } else {
            vm::output_model::LinkerOutputRelocationDisposition::Unknown
        }
    }

    fn section_can_be_unplaced_for_hunk_output(
        section_name: &str,
        outputs: &[LinkerOutputDirective],
    ) -> bool {
        let mut referenced_by_hunk = false;
        for output in outputs {
            let Some(section_names) = output.option_text_list("sections") else {
                continue;
            };
            if !section_names
                .iter()
                .any(|candidate| candidate.eq_ignore_ascii_case(section_name))
            {
                continue;
            }
            if BUILTIN_OUTPUTS.requirements(output).relocations {
                referenced_by_hunk = true;
            } else {
                return false;
            }
        }
        referenced_by_hunk
    }

    #[allow(clippy::too_many_arguments)]
    fn execute_pass1_lines(
        lines: &[String],
        start_idx: usize,
        end_idx_exclusive: usize,
        asm_line: &mut AsmLine<'_>,
        addr: &mut u32,
        counts: &mut PassCounts,
        diagnostics: &mut Vec<Diagnostic>,
        pass1_loop_trace: &mut Vec<(u32, u32)>,
        module_timing_profile: &mut ModuleTimingProfile,
        unscoped_repeat_kind: Option<UnscopedRepeatKind>,
        prepared_source: Option<&PreparedSource>,
        max_loop_iterations: u32,
        pass_num: u8,
    ) {
        let mut traversal = Pass1RepetitionTraversal {
            counts,
            diagnostics,
            pass1_loop_trace,
            module_timing_profile,
            pass_num,
        };
        let _repetition_scope = phase_profile::scope(asm_line.repetition_loop_bucket());
        match execute_repetition_lines(
            &mut traversal,
            lines,
            start_idx,
            end_idx_exclusive,
            asm_line,
            addr,
            unscoped_repeat_kind,
            prepared_source,
            max_loop_iterations,
        ) {
            Ok(()) => {}
            Err(err) => match err {},
        }
    }

    fn execute_regular_line_pass1(ctx: ExecuteRegularLinePass1Context<'_, '_>) {
        let ExecuteRegularLinePass1Context {
            asm_line,
            src,
            line_num,
            addr,
            parsed_line,
            prepared_line,
            counts,
            diagnostics,
            module_timing_profile,
            pass_num,
        } = ctx;
        let module_before = asm_line.active_module_name().map(str::to_string);
        let line_started_at = Instant::now();
        let line_addr = match asm_line.current_addr(*addr) {
            Ok(line_addr) => line_addr,
            Err(()) => {
                if let Some(err) = asm_line.error() {
                    diagnostics.push(Self::diagnostic_from_asmline(
                        asm_line,
                        line_num,
                        Severity::Error,
                        err.clone(),
                    ));
                }
                counts.errors += 1;
                *addr
            }
        };

        let status = if let Some(parsed_line) = parsed_line {
            asm_line.process_cached_runtime_parse(
                src,
                line_num,
                line_addr,
                pass_num,
                parsed_line,
                prepared_line,
            )
        } else {
            asm_line.process(src, line_num, line_addr, pass_num)
        };
        let status_failed = status == LineStatus::Pass1Error || status == LineStatus::Error;
        let update_failed = !status_failed && asm_line.update_addresses(addr, status).is_err();
        if status_failed || update_failed {
            if let Some(err) = asm_line.error() {
                diagnostics.push(Self::diagnostic_from_asmline(
                    asm_line,
                    line_num,
                    Severity::Error,
                    err.clone(),
                ));
            }
            counts.errors += 1;
        }
        let module_after = asm_line.active_module_name();
        let module_name = module_after.or(module_before.as_deref());
        Self::record_module_timing(
            &mut module_timing_profile.pass1,
            module_name,
            line_started_at.elapsed(),
        );
    }

    #[allow(clippy::too_many_arguments)]
    fn execute_pass2_lines<W: Write>(
        lines: &[String],
        start_idx: usize,
        end_idx_exclusive: usize,
        asm_line: &mut AsmLine<'_>,
        addr: &mut u32,
        counts: &mut PassCounts,
        diagnostics: &mut Vec<Diagnostic>,
        listing: &mut ListingWriter<W>,
        image: &mut ImageStore,
        pass1_loop_trace: &[(u32, u32)],
        pass2_loop_trace_cursor: &mut usize,
        module_timing_profile: &mut ModuleTimingProfile,
        unscoped_repeat_kind: Option<UnscopedRepeatKind>,
        prepared_source: Option<&PreparedSource>,
        max_loop_iterations: u32,
    ) -> std::io::Result<()> {
        let mut traversal = Pass2RepetitionTraversal {
            counts,
            diagnostics,
            listing,
            image: Pass2Image::new(image),
            pass1_loop_trace,
            pass2_loop_trace_cursor,
            module_timing_profile,
        };
        let _repetition_scope = phase_profile::scope(asm_line.repetition_loop_bucket());
        execute_repetition_lines(
            &mut traversal,
            lines,
            start_idx,
            end_idx_exclusive,
            asm_line,
            addr,
            unscoped_repeat_kind,
            prepared_source,
            max_loop_iterations,
        )
    }

    #[allow(clippy::too_many_arguments)]
    fn execute_regular_line_pass2<W: Write>(
        asm_line: &mut AsmLine<'_>,
        src: &str,
        line_num: u32,
        addr: &mut u32,
        parsed_line: Option<CachedRuntimeParseResult>,
        prepared_line: Option<&PreparedLine>,
        counts: &mut PassCounts,
        diagnostics: &mut Vec<Diagnostic>,
        listing: &mut ListingWriter<W>,
        image: &mut Pass2Image<'_>,
        module_timing_profile: &mut ModuleTimingProfile,
        all_lines: &[String],
    ) -> std::io::Result<()> {
        let module_before = asm_line.active_module_name().map(str::to_string);
        let line_started_at = Instant::now();
        let line_addr = match asm_line.current_addr(*addr) {
            Ok(line_addr) => line_addr,
            Err(()) => {
                if let Some(err) = asm_line.error() {
                    let diagnostic = Self::diagnostic_from_asmline(
                        asm_line,
                        line_num,
                        Severity::Error,
                        err.clone(),
                    );
                    listing.write_primary_diagnostic(&diagnostic, all_lines)?;
                    diagnostics.push(diagnostic);
                }
                counts.errors += 1;
                *addr
            }
        };
        let status = if let Some(parsed_line) = parsed_line {
            asm_line.process_cached_runtime_parse(
                src,
                line_num,
                line_addr,
                2,
                parsed_line,
                prepared_line,
            )
        } else {
            asm_line.process(src, line_num, line_addr, 2)
        };
        let line_addr = asm_line.start_addr();
        let bytes = asm_line.bytes();
        if !bytes.is_empty() && !asm_line.in_section() {
            let output_image_started_at = Instant::now();
            image.store_slice(line_addr, bytes);
            phase_profile::record_direct(
                PhaseBucket::Pass2OutputImageEmission,
                output_image_started_at.elapsed(),
            );
        }

        let listing_started_at = Instant::now();
        let origin = asm_line
            .source_resources()
            .and_then(|resources| resources.borrow().origin(line_num));
        if listing.is_enabled() && !origin.as_ref().is_some_and(|origin| origin.is_generated()) {
            let listing_bytes = asm_line.listing_bytes();
            listing.write_line(ListingLine {
                addr: line_addr,
                bytes: &listing_bytes,
                status,
                aux: asm_line.aux_value(),
                line_num: origin.as_ref().map_or(line_num, |origin| origin.line),
                source: src,
                section: asm_line.current_section_name(),
                cond: asm_line.cond_last(),
            })?;
        }
        phase_profile::record_direct(
            PhaseBucket::Pass2ListingGeneration,
            listing_started_at.elapsed(),
        );

        for warning in asm_line.line_warnings() {
            diagnostics.push(warning.clone());
            listing.write_diagnostic_with_annotations(warning, all_lines)?;
            counts.warnings += 1;
        }

        match status {
            LineStatus::Error | LineStatus::Pass1Error => {
                if let Some(err) = asm_line.error() {
                    let diagnostic = Self::diagnostic_from_asmline(
                        asm_line,
                        line_num,
                        Severity::Error,
                        err.clone(),
                    );
                    listing.write_primary_diagnostic(&diagnostic, all_lines)?;
                    diagnostics.push(diagnostic);
                }
                counts.errors += 1;
            }
            LineStatus::Warning if asm_line.line_warnings().is_empty() => {
                if let Some(err) = asm_line.error() {
                    let diagnostic = Self::diagnostic_from_asmline(
                        asm_line,
                        line_num,
                        Severity::Warning,
                        err.clone(),
                    );
                    listing.write_primary_diagnostic(&diagnostic, all_lines)?;
                    diagnostics.push(diagnostic);
                }
                counts.warnings += 1;
            }
            _ => {}
        }

        if asm_line.update_addresses(addr, status).is_err() {
            if let Some(err) = asm_line.error() {
                let diagnostic =
                    Self::diagnostic_from_asmline(asm_line, line_num, Severity::Error, err.clone());
                listing.write_primary_diagnostic(&diagnostic, all_lines)?;
                diagnostics.push(diagnostic);
            }
            counts.errors += 1;
        }
        let module_after = asm_line.active_module_name();
        let module_name = module_after.or(module_before.as_deref());
        Self::record_module_timing(
            &mut module_timing_profile.pass2,
            module_name,
            line_started_at.elapsed(),
        );
        Ok(())
    }

    fn cpu_warns_for_wide_output(cpu: CpuType) -> bool {
        // `8080` is retained as a defensive alias for direct helper calls/tests,
        // even though registry-backed Intel-family resolution currently canonicalizes
        // to concrete CPU ids (`8085`/`z80`).
        matches!(
            cpu.as_str(),
            "m6502" | "65c02" | "8080" | "8085" | "z80" | "m6809" | "hd6309"
        )
    }

    fn diagnostic_from_asmline(
        asm_line: &AsmLine<'_>,
        line_num: u32,
        severity: Severity,
        err: AsmError,
    ) -> Diagnostic {
        let _diagnostic_scope = phase_profile::scope(asm_line.diagnostics_generation_bucket());
        let mut diagnostic = Diagnostic::new(line_num, severity, err)
            .with_column(asm_line.error_column())
            .with_parser_error(
                asm_line
                    .parser_error()
                    .map(asm::error::parse_error_to_diagnostic),
            );

        if let Some(help) = asm_line.error_help() {
            diagnostic = diagnostic.with_help(help.to_string());
        }
        for fixit in asm_line.error_fixits() {
            diagnostic = diagnostic.with_fixit(fixit.clone());
        }
        if let Some(resources) = asm_line.source_resources() {
            let resources = resources.borrow();
            if resources.is_acquired_line(line_num) {
                diagnostic.source = asm_line.current_source_text().map(str::to_string);
                if let Some(origin) = resources.origin(line_num) {
                    diagnostic.file = origin.file;
                    diagnostic.line = origin.line;
                }
            }
        }
        diagnostic
    }
}

struct Pass1RepetitionTraversal<'a> {
    counts: &'a mut PassCounts,
    diagnostics: &'a mut Vec<Diagnostic>,
    pass1_loop_trace: &'a mut Vec<(u32, u32)>,
    module_timing_profile: &'a mut ModuleTimingProfile,
    pass_num: u8,
}

impl RepetitionPass for Pass1RepetitionTraversal<'_> {
    type Error = Infallible;

    fn before_label_restriction_error(&mut self, asm_line: &mut AsmLine<'_>, line_num: u32) {
        asm_line.record_default_processing_trace(line_num);
    }

    fn before_unmatched_end_error(&mut self, asm_line: &mut AsmLine<'_>, line_num: u32) {
        asm_line.record_default_processing_trace(line_num);
    }

    fn emit_error(
        &mut self,
        diagnostic: Diagnostic,
        _all_lines: &[String],
    ) -> Result<(), Self::Error> {
        self.diagnostics.push(diagnostic);
        self.counts.errors += 1;
        Ok(())
    }

    fn observe_loop_iterations(
        &mut self,
        line_num: u32,
        iterations: u32,
        _all_lines: &[String],
    ) -> Result<(), Self::Error> {
        self.pass1_loop_trace.push((line_num, iterations));
        Ok(())
    }

    fn execute_regular_line(
        &mut self,
        request: RegularLineExecution<'_, '_>,
    ) -> Result<(), Self::Error> {
        let ctx = ExecuteRegularLinePass1Context {
            asm_line: request.asm_line,
            src: request.src,
            line_num: request.line_num,
            addr: request.addr,
            parsed_line: request.parsed_line,
            prepared_line: request.prepared_line,
            counts: self.counts,
            diagnostics: self.diagnostics,
            module_timing_profile: self.module_timing_profile,
            pass_num: self.pass_num,
        };
        Assembler::execute_regular_line_pass1(ctx);
        Ok(())
    }
}

struct Pass2RepetitionTraversal<'a, W: Write> {
    counts: &'a mut PassCounts,
    diagnostics: &'a mut Vec<Diagnostic>,
    listing: &'a mut ListingWriter<W>,
    image: Pass2Image<'a>,
    pass1_loop_trace: &'a [(u32, u32)],
    pass2_loop_trace_cursor: &'a mut usize,
    module_timing_profile: &'a mut ModuleTimingProfile,
}

impl<W: Write> RepetitionPass for Pass2RepetitionTraversal<'_, W> {
    type Error = std::io::Error;

    fn emit_error(
        &mut self,
        diagnostic: Diagnostic,
        all_lines: &[String],
    ) -> Result<(), Self::Error> {
        self.diagnostics.push(diagnostic.clone());
        self.listing
            .write_diagnostic_with_annotations(&diagnostic, all_lines)?;
        self.counts.errors += 1;
        Ok(())
    }

    fn observe_loop_iterations(
        &mut self,
        line_num: u32,
        iterations: u32,
        all_lines: &[String],
    ) -> Result<(), Self::Error> {
        let previous = self
            .pass1_loop_trace
            .get(*self.pass2_loop_trace_cursor)
            .copied();
        *self.pass2_loop_trace_cursor = self.pass2_loop_trace_cursor.saturating_add(1);
        let Some((pass1_line, pass1_count)) = previous else {
            return self.emit_error(
                Diagnostic::new(
                    line_num,
                    Severity::Error,
                    AsmError::new(
                        AsmErrorKind::Directive,
                        "unexpected loop during emission",
                        None,
                    ),
                ),
                all_lines,
            );
        };
        if pass1_line != line_num || pass1_count != iterations {
            let message = format!(
                "loop iteration count changed between passes (pass1: {pass1_count}, pass2: {iterations})"
            );
            self.emit_error(
                Diagnostic::new(
                    line_num,
                    Severity::Error,
                    AsmError::new(AsmErrorKind::Directive, &message, None),
                ),
                all_lines,
            )?;
        }
        Ok(())
    }

    fn execute_regular_line(
        &mut self,
        request: RegularLineExecution<'_, '_>,
    ) -> Result<(), Self::Error> {
        Assembler::execute_regular_line_pass2(
            request.asm_line,
            request.src,
            request.line_num,
            request.addr,
            request.parsed_line,
            request.prepared_line,
            self.counts,
            self.diagnostics,
            self.listing,
            &mut self.image,
            self.module_timing_profile,
            request.all_lines,
        )
    }
}

impl Default for Assembler {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::Assembler;
    use crate::error::Severity;
    use crate::listing::ListingWriter;
    use registry::cpu::CpuType;

    fn run_wide_output_case(cpu: CpuType) -> (usize, Vec<String>, Vec<(u32, u8)>) {
        let mut assembler = Assembler::with_cpu(cpu);
        assembler.clear_diagnostics();

        let lines = vec![".org $10000".to_string(), ".byte $aa".to_string()];
        let pass1 = assembler.pass1(&lines);
        assert_eq!(
            pass1.errors,
            0,
            "pass1 should succeed for {:?}; diagnostics: {:?}",
            cpu,
            assembler
                .diagnostics
                .iter()
                .map(|diag| diag.error.message().to_string())
                .collect::<Vec<_>>()
        );

        let mut listing_out = Vec::new();
        let mut listing = ListingWriter::new(&mut listing_out, false);
        let pass2 = assembler
            .pass2(&lines, &mut listing)
            .expect("pass2 should run");
        assert_eq!(pass2.errors, 0, "pass2 should succeed for {:?}", cpu);

        let warning_messages: Vec<String> = assembler
            .diagnostics
            .iter()
            .filter(|diag| diag.severity() == Severity::Warning)
            .map(|diag| diag.error.message().to_string())
            .collect();
        let entries = assembler
            .image
            .entries()
            .expect("image entries should be readable");

        (pass2.warnings as usize, warning_messages, entries)
    }

    fn run_legacy_cross_boundary_case(cpu: CpuType) -> Vec<String> {
        let mut assembler = Assembler::with_cpu(cpu);
        assembler.clear_diagnostics();

        let lines = vec![".org $ffff".to_string(), ".byte $aa, $bb".to_string()];
        let _ = assembler.pass1(&lines);
        assembler
            .diagnostics
            .iter()
            .map(|diag| diag.error.message().to_string())
            .collect()
    }

    #[test]
    fn wide_output_warning_policy_matches_target_cpu() {
        assert!(Assembler::cpu_warns_for_wide_output(CpuType::new("m6502")));
        assert!(Assembler::cpu_warns_for_wide_output(CpuType::new("65c02")));
        assert!(Assembler::cpu_warns_for_wide_output(CpuType::new("8080")));
        assert!(Assembler::cpu_warns_for_wide_output(CpuType::new("8085")));
        assert!(Assembler::cpu_warns_for_wide_output(CpuType::new("z80")));
        assert!(Assembler::cpu_warns_for_wide_output(CpuType::new("m6809")));
        assert!(Assembler::cpu_warns_for_wide_output(CpuType::new("hd6309")));
        assert!(!Assembler::cpu_warns_for_wide_output(CpuType::new("65816")));
        assert!(!Assembler::cpu_warns_for_wide_output(CpuType::new(
            "45gs02"
        )));
    }

    #[test]
    fn wide_output_integration_suppresses_warning_for_65816() {
        let cpu = CpuType::new("65816");
        let (warnings, warning_messages, entries) = run_wide_output_case(cpu);
        assert!(
            entries
                .iter()
                .any(|(addr, val)| *addr == 0x010000 && *val == 0xaa),
            "wide-output byte should be emitted for {:?}",
            cpu
        );
        assert_eq!(warnings, 0, "unexpected wide-output warning for {:?}", cpu);
        assert!(
            !warning_messages
                .iter()
                .any(|message| message.contains("assembled output exceeds 64 KB")),
            "unexpected wide-output warning diagnostic for {:?}: {warning_messages:?}",
            cpu
        );
    }

    #[test]
    fn legacy_cross_boundary_output_is_rejected_before_warning_policy() {
        for cpu in [
            CpuType::new("m6502"),
            CpuType::new("65c02"),
            CpuType::new("8085"),
            CpuType::new("m6809"),
            CpuType::new("hd6309"),
        ] {
            let diagnostics = run_legacy_cross_boundary_case(cpu);
            assert!(
                diagnostics.iter().any(|message| {
                    message.contains("span")
                        && message.contains("exceeds max $FFFF")
                        && message.contains(cpu.as_str())
                }),
                "expected legacy span guard diagnostic for {:?}: {diagnostics:?}",
                cpu
            );
        }
    }

    #[test]
    fn pass2_flat_image_preserves_gaps_repetitions_and_overlaps() {
        let lines = [
            ".org $100",
            ".byte 1,2",
            ".for 2",
            ".byte 3",
            ".endfor",
            ".org $500",
            ".byte 4",
            ".org $101",
            ".byte 5",
            ".end",
        ]
        .map(String::from);
        let mut assembler = Assembler::new();
        assert_eq!(assembler.pass1(&lines).errors, 0);
        let mut out = Vec::new();
        let mut listing = ListingWriter::new(&mut out, true);
        assert_eq!(assembler.pass2(&lines, &mut listing).unwrap().errors, 0);
        assert_eq!(
            assembler.image.entries().unwrap(),
            [
                (0x100, 1),
                (0x101, 2),
                (0x102, 3),
                (0x103, 3),
                (0x500, 4),
                (0x101, 5)
            ]
        );
    }

    #[test]
    fn pass2_flat_image_keeps_the_current_line_when_listing_fails() {
        let lines = [".byte 1,2,3", ".byte 4"].map(String::from);
        let mut assembler = Assembler::new();
        assert_eq!(assembler.pass1(&lines).errors, 0);
        let mut full: &mut [u8] = &mut [];
        let mut listing = ListingWriter::new(&mut full, true);
        let error = assembler.pass2(&lines, &mut listing).unwrap_err();
        assert_eq!(error.kind(), std::io::ErrorKind::WriteZero);
        assert_eq!(assembler.image.entries().unwrap(), [(0, 1), (1, 2), (2, 3)]);
    }

    #[test]
    fn pass2_reports_image_store_init_failure_as_diagnostic() {
        types::image::run_with_forced_open_failure_for_tests(|| {
            let mut assembler = Assembler::new();
            let lines = vec![".byte $01".to_string()];
            let pass1 = assembler.pass1(&lines);
            assert_eq!(pass1.errors, 0, "pass1 should succeed");

            let mut listing_out = Vec::new();
            let mut listing = ListingWriter::new(&mut listing_out, false);
            let pass2 = assembler
                .pass2(&lines, &mut listing)
                .expect("pass2 should return counts");
            assert_eq!(pass2.errors, 1);
            assert!(assembler.diagnostics.iter().any(|diag| {
                diag.severity() == Severity::Error
                    && diag
                        .error
                        .message()
                        .contains("failed to initialize image store")
            }));
        });
    }
}
