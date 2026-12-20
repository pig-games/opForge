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
    segment_count: usize,
    kind: ScopeKind,
}

/// Stack of scopes for qualified symbol names.
#[derive(Clone)]
pub struct ScopeStack {
    segments: Vec<String>,
    frames: Vec<ScopeFrame>,
    anon_counter: u32,
}

impl ScopeStack {
    pub fn new() -> Self {
        Self {
            segments: Vec::new(),
            frames: Vec::new(),
            anon_counter: 0,
        }
    }

    pub fn clear(&mut self) {
        self.segments.clear();
        self.frames.clear();
        self.anon_counter = 0;
    }

    pub fn depth(&self) -> usize {
        self.segments.len()
    }

    /// Switching a lexical context must not reuse anonymous scope identities.
    pub fn preserve_anonymous_counter(&mut self, other: &Self) {
        self.anon_counter = self.anon_counter.max(other.anon_counter);
    }

    pub fn prefix(&self, depth: usize) -> String {
        self.segments[..depth].join(".")
    }

    pub fn qualify(&self, name: &str) -> String {
        self.qualify_at(self.depth(), name)
    }

    /// Qualify at a segment boundary, including ancestors of a dotted scope.
    pub fn qualify_at(&self, depth: usize, name: &str) -> String {
        let segments = &self.segments[..depth];
        let prefix_len = segments.iter().map(|part| part.len() + 1).sum::<usize>();
        let mut qualified = String::with_capacity(prefix_len + name.len());
        for segment in segments {
            qualified.push_str(segment);
            qualified.push('.');
        }
        qualified.push_str(name);
        qualified
    }

    pub fn push_named_with_kind(
        &mut self,
        name: &str,
        kind: ScopeKind,
    ) -> Result<(), &'static str> {
        if name.is_empty() {
            return Err("Scope name cannot be empty");
        }
        let parts: Vec<&str> = name.split('.').collect();
        if parts.iter().any(|part| part.is_empty()) {
            return Err("Scope name cannot contain empty segments");
        }
        for part in &parts {
            self.segments.push((*part).to_string());
        }
        self.frames.push(ScopeFrame {
            segment_count: parts.len(),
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
        self.segments.push(name);
        self.frames.push(ScopeFrame {
            segment_count: 1,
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
        let mut frame_depth = 0usize;
        for frame in &self.frames {
            frame_depth = frame_depth.saturating_add(frame.segment_count);
            if frame.kind == ScopeKind::Block && frame_depth > depth {
                return true;
            }
        }
        false
    }

    pub fn pop(&mut self) -> bool {
        let Some(frame) = self.frames.pop() else {
            return false;
        };
        for _ in 0..frame.segment_count {
            self.segments.pop();
        }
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
