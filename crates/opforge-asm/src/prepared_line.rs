// SPDX-License-Identifier: GPL-3.0-or-later

use crate::line::{CachedRuntimeParseResult, RuntimeParseCache};
use std::cell::{Cell, OnceCell};

#[cfg(not(feature = "vm-runtime-only"))]
use {
    opcore::parser::Expr,
    registry::registry::FamilyOperandSet,
    std::cell::{Ref, RefCell},
};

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
            .map(|source| PreparedLine::new(source))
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

    pub(crate) fn for_line(&self, index: usize, line_num: u32) -> Option<&PreparedLine> {
        let line = self.get(index)?;
        // Prepared sources always use physical, one-based line numbers.
        debug_assert!(
            !RuntimeParseCache::enabled()
                || line_num == u32::try_from(index).unwrap_or(u32::MAX).saturating_add(1)
        );
        Some(line)
    }
}

// Most lines only need their parse. Allocate the larger route and loop
// records when a family fallback or a loop opener actually needs one.
#[derive(Debug)]
pub(crate) struct PreparedLine {
    source_hash: u64,
    runtime_parse: OnceCell<CachedRuntimeParseResult>,
    #[cfg(not(feature = "vm-runtime-only"))]
    instruction_route: OnceCell<Box<RefCell<PreparedInstructionRoute>>>,
    loop_matches: OnceCell<Box<PreparedLoopMatches>>,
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
    for_end: Cell<Option<Option<usize>>>,
    while_end: Cell<Option<Option<usize>>>,
}

impl PreparedLoopMatches {
    fn slot(&self, kind: PreparedLoopKind) -> &Cell<Option<Option<usize>>> {
        match kind {
            PreparedLoopKind::For => &self.for_end,
            PreparedLoopKind::While => &self.while_end,
        }
    }
}

impl PreparedLine {
    fn new(source: &str) -> Self {
        Self {
            source_hash: source_hash(source),
            runtime_parse: OnceCell::new(),
            #[cfg(not(feature = "vm-runtime-only"))]
            instruction_route: OnceCell::new(),
            loop_matches: OnceCell::new(),
        }
    }

    pub(crate) fn cached_runtime_parse(&self) -> Option<CachedRuntimeParseResult> {
        self.runtime_parse.get().cloned()
    }

    pub(crate) fn store_runtime_parse(&self, parsed: &CachedRuntimeParseResult) {
        self.runtime_parse.get_or_init(|| parsed.clone());
    }

    #[cfg(not(feature = "vm-runtime-only"))]
    pub(crate) fn instruction_route(&self) -> Option<Ref<'_, PreparedInstructionRoute>> {
        Some(self.instruction_route.get()?.borrow())
    }

    #[cfg(not(feature = "vm-runtime-only"))]
    pub(crate) fn store_instruction_route(&self, route: PreparedInstructionRoute) {
        if let Some(slot) = self.instruction_route.get() {
            slot.replace(route);
        } else {
            self.instruction_route
                .get_or_init(|| Box::new(RefCell::new(route)));
        }
    }

    pub(crate) fn cached_loop_end(&self, kind: PreparedLoopKind) -> Option<Option<usize>> {
        self.loop_matches.get()?.slot(kind).get()
    }

    pub(crate) fn store_loop_end(&self, kind: PreparedLoopKind, end_idx: Option<usize>) {
        self.loop_matches
            .get_or_init(Default::default)
            .slot(kind)
            .set(Some(end_idx));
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

#[test]
fn prepared_loop_cache_distinguishes_absent_and_unmatched_by_kind() {
    use PreparedLoopKind::{For, While};

    let source = PreparedSource::from_lines(&["loop".into(), "loop".into()]);
    let first = source.get(0).unwrap();
    let next = source.get(1).unwrap();
    assert_eq!(first.cached_loop_end(For), None);
    first.store_loop_end(For, None);
    first.store_loop_end(While, Some(11));
    assert_eq!(first.cached_loop_end(For), Some(None));
    first.store_loop_end(For, Some(13));
    assert_eq!(first.cached_loop_end(While), Some(Some(11)));
    assert_eq!(first.cached_loop_end(For), Some(Some(13)));
    assert_eq!(next.cached_loop_end(For), None);
    assert_eq!(next.cached_loop_end(While), None);
}
