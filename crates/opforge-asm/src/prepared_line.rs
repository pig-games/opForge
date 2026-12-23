// SPDX-License-Identifier: GPL-3.0-or-later

use crate::line::CachedRuntimeParseResult;
use std::cell::RefCell;

#[cfg(not(feature = "vm-runtime-only"))]
use {opcore::parser::Expr, registry::registry::FamilyOperandSet, std::cell::Ref};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum PreparedLoopKind {
    For,
    While,
}

#[derive(Debug)]
pub(crate) struct PreparedSource {
    lines: Vec<PreparedLine>,
}

impl PreparedSource {
    pub(crate) fn from_lines(lines: &[String]) -> Self {
        let lines = lines
            .iter()
            .enumerate()
            .map(|(idx, source)| {
                PreparedLine::new(
                    u32::try_from(idx)
                        .unwrap_or(u32::MAX.saturating_sub(1))
                        .saturating_add(1),
                    source,
                )
            })
            .collect();
        Self { lines }
    }

    pub(crate) fn matches_lines(&self, lines: &[String]) -> bool {
        self.lines.len() == lines.len()
            && self
                .lines
                .iter()
                .zip(lines)
                .all(|(prepared, source)| prepared.source_hash == source_hash(source))
    }

    pub(crate) fn get(&self, index: usize) -> Option<&PreparedLine> {
        self.lines.get(index)
    }
}

// Most lines only need their parse. Allocate the larger route and loop
// records when a family fallback or a loop opener actually needs one.
#[derive(Debug)]
pub(crate) struct PreparedLine {
    line_num: u32,
    source_hash: u64,
    runtime_parse: RefCell<Option<CachedRuntimeParseResult>>,
    #[cfg(not(feature = "vm-runtime-only"))]
    instruction_route: RefCell<Option<Box<PreparedInstructionRoute>>>,
    loop_matches: RefCell<Option<Box<PreparedLoopMatches>>>,
}

#[cfg(not(feature = "vm-runtime-only"))]
pub(crate) struct PreparedInstructionRoute {
    pub cpu_id: String,
    pub mnemonic: String,
    pub rewritten_operands: Option<Vec<Expr>>,
    pub family_operands: Box<dyn FamilyOperandSet>,
    pub mapped_mnemonic: String,
    pub mapped_operands: Box<dyn FamilyOperandSet>,
}

#[cfg(not(feature = "vm-runtime-only"))]
impl std::fmt::Debug for PreparedInstructionRoute {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("PreparedInstructionRoute")
            .field("cpu_id", &self.cpu_id)
            .field("mnemonic", &self.mnemonic)
            .field("mapped_mnemonic", &self.mapped_mnemonic)
            .finish_non_exhaustive()
    }
}

#[derive(Debug, Default)]
struct PreparedLoopMatches {
    for_end: Option<Option<usize>>,
    while_end: Option<Option<usize>>,
}

impl PreparedLine {
    fn new(line_num: u32, source: &str) -> Self {
        Self {
            line_num,
            source_hash: source_hash(source),
            runtime_parse: RefCell::new(None),
            #[cfg(not(feature = "vm-runtime-only"))]
            instruction_route: RefCell::new(None),
            loop_matches: RefCell::new(None),
        }
    }

    pub(crate) fn line_num(&self) -> u32 {
        self.line_num
    }

    pub(crate) fn cached_runtime_parse(&self) -> Option<CachedRuntimeParseResult> {
        self.runtime_parse.borrow().clone()
    }

    pub(crate) fn store_runtime_parse(&self, parsed: &CachedRuntimeParseResult) {
        *self.runtime_parse.borrow_mut() = Some(parsed.clone());
    }

    #[cfg(not(feature = "vm-runtime-only"))]
    pub(crate) fn instruction_route(&self) -> Option<Ref<'_, PreparedInstructionRoute>> {
        Ref::filter_map(self.instruction_route.borrow(), |route| route.as_deref()).ok()
    }

    #[cfg(not(feature = "vm-runtime-only"))]
    pub(crate) fn store_instruction_route(&self, route: PreparedInstructionRoute) {
        *self.instruction_route.borrow_mut() = Some(Box::new(route));
    }

    pub(crate) fn cached_loop_end(&self, kind: PreparedLoopKind) -> Option<Option<usize>> {
        let cached = self.loop_matches.borrow();
        let matches = cached.as_deref()?;
        match kind {
            PreparedLoopKind::For => matches.for_end,
            PreparedLoopKind::While => matches.while_end,
        }
    }

    pub(crate) fn store_loop_end(&self, kind: PreparedLoopKind, end_idx: Option<usize>) {
        let mut cached = self.loop_matches.borrow_mut();
        let matches = cached.get_or_insert_default();
        match kind {
            PreparedLoopKind::For => matches.for_end = Some(end_idx),
            PreparedLoopKind::While => matches.while_end = Some(end_idx),
        }
    }
}

fn source_hash(source: &str) -> u64 {
    let mut hash = 0xcbf29ce484222325u64;
    for byte in source.as_bytes() {
        hash ^= u64::from(*byte);
        hash = hash.wrapping_mul(0x100000001b3);
    }
    hash
}
