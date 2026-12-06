// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Conditional state management for language processing flows.

/// Kind of conditional block.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ConditionalBlockKind {
    If,
    Switch,
}

/// Conditional branch subtype for active block flow control.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ConditionalSubType {
    If,
    Else,
    ElseIf,
    Switch,
    Case,
    Default,
}

/// A value compared by a .match selector and its cases.
#[derive(Debug, Clone)]
pub enum MatchValue {
    Scalar(u32),
    String { bytes: Vec<u8>, scalar: Option<u32> },
}

impl MatchValue {
    pub fn matches(&self, case: &Self) -> bool {
        match (self, case) {
            (Self::Scalar(left), Self::Scalar(right)) => left == right,
            (Self::String { bytes: left, .. }, Self::String { bytes: right, .. }) => left == right,
            // Short strings were accepted in numeric cases before text matching.
            (Self::Scalar(value), Self::String { scalar, .. })
            | (Self::String { scalar, .. }, Self::Scalar(value)) => *scalar == Some(*value),
        }
    }
}

/// State of a conditional block.
#[derive(Debug, Clone)]
pub struct ConditionalContext {
    pub kind: ConditionalBlockKind,
    pub nest_level: u8,
    pub skip_level: u8,
    pub sub_type: ConditionalSubType,
    pub matched: bool,
    pub skipping: bool,
    pub switch_value: Option<MatchValue>,
    /// Source acquisition cannot use provisional forward-reference values.
    pub source_activity_resolved: bool,
}

impl ConditionalContext {
    pub fn new(prev: Option<&ConditionalContext>, kind: ConditionalBlockKind) -> Self {
        let nest_level = match prev {
            Some(previous) => previous.nest_level.saturating_add(1),
            None => 1,
        };
        let sub_type = match kind {
            ConditionalBlockKind::If => ConditionalSubType::If,
            ConditionalBlockKind::Switch => ConditionalSubType::Switch,
        };
        Self {
            kind,
            nest_level,
            skip_level: 0,
            sub_type,
            matched: false,
            skipping: false,
            switch_value: None,
            source_activity_resolved: prev.is_none_or(|previous| previous.source_activity_resolved),
        }
    }
}

/// Stack of conditional contexts.
pub struct ConditionalStack {
    stack: Vec<ConditionalContext>,
}

impl ConditionalStack {
    pub fn new() -> Self {
        Self { stack: Vec::new() }
    }

    pub fn clear(&mut self) {
        self.stack.clear();
    }

    pub fn is_empty(&self) -> bool {
        self.stack.is_empty()
    }

    pub fn last(&self) -> Option<&ConditionalContext> {
        self.stack.last()
    }

    pub fn last_mut(&mut self) -> Option<&mut ConditionalContext> {
        self.stack.last_mut()
    }

    pub fn push(&mut self, ctx: ConditionalContext) {
        self.stack.push(ctx);
    }

    pub fn pop(&mut self) -> Option<ConditionalContext> {
        self.stack.pop()
    }

    pub fn skipping(&self) -> bool {
        self.stack
            .last()
            .map(|context| context.skipping)
            .unwrap_or(false)
    }

    pub fn source_activity_resolved(&self) -> bool {
        self.stack
            .iter()
            .all(|context| context.source_activity_resolved)
    }
}

impl Default for ConditionalStack {
    fn default() -> Self {
        Self::new()
    }
}
