// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Scope management for symbol namespacing.

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ScopeKind {
    Module,
    Block,
    Namespace,
    Repeat,
}

impl ScopeKind {
    pub fn opening_directive(self) -> &'static str {
        match self {
            ScopeKind::Module => ".module",
            ScopeKind::Block => ".block",
            ScopeKind::Namespace => ".namespace",
            ScopeKind::Repeat => ".bfor",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ScopePopError {
    Empty,
    KindMismatch {
        expected: ScopeKind,
        found: ScopeKind,
    },
}

#[derive(Clone)]
struct ScopeFrame {
    depth: usize,
    kind: ScopeKind,
}

/// Stack of scopes for qualified symbol names.
#[derive(Clone)]
pub struct ScopeStack {
    path: String,
    // Each end falls immediately after the segment, before the next dot.
    segment_ends: Vec<usize>,
    frames: Vec<ScopeFrame>,
    anon_counter: u32,
}

impl ScopeStack {
    pub fn new() -> Self {
        Self {
            path: String::new(),
            segment_ends: Vec::new(),
            frames: Vec::new(),
            anon_counter: 0,
        }
    }

    pub fn clear(&mut self) {
        self.path.clear();
        self.segment_ends.clear();
        self.frames.clear();
        self.anon_counter = 0;
    }

    pub fn depth(&self) -> usize {
        self.segment_ends.len()
    }

    /// Switching a lexical context must not reuse anonymous scope identities.
    pub fn preserve_anonymous_counter(&mut self, other: &Self) {
        self.anon_counter = self.anon_counter.max(other.anon_counter);
    }

    /// Current qualified spelling, without a trailing separator.
    pub fn path(&self) -> &str {
        &self.path
    }

    pub fn prefix(&self, depth: usize) -> String {
        self.prefix_str(depth).to_owned()
    }

    fn prefix_str(&self, depth: usize) -> &str {
        let end = self.segment_ends[..depth].last().copied().unwrap_or(0);
        &self.path[..end]
    }

    pub fn qualify(&self, name: &str) -> String {
        self.qualify_at(self.depth(), name)
    }

    /// Qualify at a segment boundary, including ancestors of a dotted scope.
    pub fn qualify_at(&self, depth: usize, name: &str) -> String {
        self.key_at(depth, name).spelling()
    }

    /// A borrowed candidate for a symbol lookup at this or an enclosing scope.
    pub fn key_at<'s>(&'s self, depth: usize, name: &'s str) -> types::symbol::SymbolKey<'s> {
        if depth == 0 {
            types::symbol::SymbolKey::Full(name)
        } else {
            types::symbol::SymbolKey::Scoped(self.prefix_str(depth), name)
        }
    }

    fn push_segment(&mut self, segment: &str) {
        if !self.path.is_empty() {
            self.path.push('.');
        }
        self.path.push_str(segment);
        self.segment_ends.push(self.path.len());
    }

    pub fn push_named_with_kind(
        &mut self,
        name: &str,
        kind: ScopeKind,
    ) -> Result<(), &'static str> {
        if name.is_empty() {
            return Err("Scope name cannot be empty");
        }
        if name.split('.').any(str::is_empty) {
            return Err("Scope name cannot contain empty segments");
        }
        for part in name.split('.') {
            self.push_segment(part);
        }
        self.frames.push(ScopeFrame {
            depth: self.depth(),
            kind,
        });
        Ok(())
    }

    pub fn push_named(&mut self, name: &str) -> Result<(), &'static str> {
        self.push_named_with_kind(name, ScopeKind::Block)
    }

    pub fn push_anonymous_with_kind(&mut self, kind: ScopeKind) {
        self.anon_counter = self.anon_counter.saturating_add(1);
        let name = format!("__scope{}", self.anon_counter);
        self.push_segment(&name);
        self.frames.push(ScopeFrame {
            depth: self.depth(),
            kind,
        });
    }

    pub fn push_anonymous(&mut self) {
        self.push_anonymous_with_kind(ScopeKind::Block);
    }

    pub fn top_kind(&self) -> Option<ScopeKind> {
        self.frames.last().map(|frame| frame.kind)
    }

    pub fn has_block_deeper_than(&self, depth: usize) -> bool {
        self.frames
            .iter()
            .any(|frame| frame.kind == ScopeKind::Block && frame.depth > depth)
    }

    pub fn pop(&mut self) -> bool {
        if self.frames.pop().is_none() {
            return false;
        }
        let depth = self.frames.last().map_or(0, |frame| frame.depth);
        self.segment_ends.truncate(depth);
        self.path
            .truncate(self.segment_ends.last().copied().unwrap_or(0));
        true
    }

    pub fn pop_expected(&mut self, expected: ScopeKind) -> Result<(), ScopePopError> {
        let Some(top) = self.top_kind() else {
            return Err(ScopePopError::Empty);
        };
        if top != expected {
            return Err(ScopePopError::KindMismatch {
                expected,
                found: top,
            });
        }
        let _ = self.pop();
        Ok(())
    }
}

impl Default for ScopeStack {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn dotted_frames_keep_ancestor_prefixes_across_errors_and_pops() {
        let mut stack = ScopeStack::new();
        stack
            .push_named_with_kind("a.β", ScopeKind::Module)
            .unwrap();
        stack.push_named("γ.Mixed").unwrap();
        assert_eq!(stack.depth(), 4);
        for bad in ["", ".", "x.", ".y", "x..y"] {
            assert!(stack.push_named(bad).is_err());
            assert_eq!(stack.depth(), 4);
            assert_eq!(stack.prefix(4), "a.β.γ.Mixed");
        }
        assert!(stack.pop_expected(ScopeKind::Module).is_err());
        assert_eq!(stack.prefix(0), "");
        assert_eq!(stack.prefix(3), "a.β.γ");
        assert!(stack.has_block_deeper_than(3));
        assert!(!stack.has_block_deeper_than(4));
        let mut saved = stack.clone();
        stack.pop_expected(ScopeKind::Block).unwrap();
        assert!(!stack.has_block_deeper_than(0));
        stack.push_anonymous();
        saved.preserve_anonymous_counter(&stack);
        saved.push_anonymous();
        assert_eq!(saved.qualify("z"), "a.β.γ.Mixed.__scope2.z");
        stack.clear();
        assert!(!stack.pop());
        stack.push_anonymous();
        assert_eq!(stack.qualify("x"), "__scope1.x");
    }

    #[test]
    fn qualify_at_uses_segment_depth_across_named_and_anonymous_frames() {
        let mut stack = ScopeStack::new();
        stack
            .push_named_with_kind("Mixed.Ärea", ScopeKind::Namespace)
            .unwrap();
        stack.push_anonymous();
        assert_eq!(stack.qualify_at(0, "x.y"), "x.y");
        assert_eq!(stack.qualify_at(1, "x.y"), "Mixed.x.y");
        assert_eq!(stack.qualify_at(2, "x.y"), "Mixed.Ärea.x.y");
        assert_eq!(stack.qualify("x.y"), "Mixed.Ärea.__scope1.x.y");
        stack.pop_expected(ScopeKind::Block).unwrap();
        assert_eq!(stack.qualify("x.y"), "Mixed.Ärea.x.y");
        stack.pop_expected(ScopeKind::Namespace).unwrap();
        assert_eq!(stack.qualify("x.y"), "x.y");
    }
}
