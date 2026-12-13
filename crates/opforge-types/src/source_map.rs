// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Source map support for mapping expanded assembler lines back to origin files.

/// Physical source grammar. Independent of instruction and package selection.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SourceSyntax {
    #[default]
    Opforge,
    Mot,
}

impl std::str::FromStr for SourceSyntax {
    type Err = &'static str;

    fn from_str(name: &str) -> Result<Self, Self::Err> {
        match name {
            "opforge" => Ok(Self::Opforge),
            "mot" => Ok(Self::Mot),
            _ => Err("expected mot or opforge"),
        }
    }
}

/// Internal source operations for structured macro expansion.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum StructuredScopeAction {
    Capture(String),
    Enter(String),
    Leave,
    ClearLocal(usize),
    SetLocal(usize, StructuredValueRef),
    BindLocal {
        slot: usize,
        value: StructuredValueRef,
        when_present: bool,
    },
    GuardPresent(StructuredValueRef),
    SpliceLocal(usize),
    InspectLine,
    IterateLocal {
        slot: usize,
        body: usize,
    },
}

/// A capture handle or an execution-time slot holding one.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum StructuredValueRef {
    Capture(String),
    Local(usize),
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct SourceOrigin {
    pub syntax: SourceSyntax,
    pub file: Option<String>,
    pub line: u32,
    /// Internal scope scaffolding executes but has no physical listing row.
    generated: bool,
    macro_scope: bool,
    caller_relative: bool,
    /// Checked source templates may search declared include roots after the caller.
    pub allow_include_fallback: bool,
    continuation: bool,
    structured_scope: Option<StructuredScopeAction>,
    /// Definition-site authority retained through include/macro expansion.
    pub binary_context: Option<crate::binary_resource::BinaryResourceContext>,
}

impl SourceOrigin {
    pub fn new(file: Option<String>, line: u32) -> Self {
        Self {
            syntax: SourceSyntax::default(),
            file,
            line,
            generated: false,
            macro_scope: false,
            caller_relative: false,
            allow_include_fallback: false,
            continuation: false,
            structured_scope: None,
            binary_context: None,
        }
    }

    pub fn generated(file: Option<String>, line: u32) -> Self {
        Self {
            generated: true,
            ..Self::new(file, line)
        }
    }

    pub fn is_generated(&self) -> bool {
        self.generated
    }

    /// Only the generated include takes the invocation's resource authority.
    /// The template's grammar and the caller's surrounding scope stay intact.
    pub fn use_caller_path(&mut self, caller: &Self) {
        self.binary_context = caller.binary_context.clone();
        self.file = caller.file.clone();
        self.line = caller.line;
        self.caller_relative = true;
    }

    /// A following fragment of the same physical line, including an adapter's generated checks.
    pub fn mark_continuation(&mut self) {
        self.continuation = true;
    }

    pub fn is_continuation(&self) -> bool {
        self.continuation
    }

    pub fn is_caller_relative(&self) -> bool {
        self.caller_relative
    }

    pub fn with_macro_scope(mut self) -> Self {
        self.macro_scope = true;
        self
    }

    pub fn is_macro_scope(&self) -> bool {
        self.macro_scope
    }

    pub fn with_structured_scope(mut self, action: StructuredScopeAction) -> Self {
        self.generated = true;
        self.structured_scope = Some(action);
        self
    }

    pub fn structured_scope(&self) -> Option<&StructuredScopeAction> {
        self.structured_scope.as_ref()
    }
}

/// An active graph statement or complete sibling block captured by discovery.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AcquiredGraphSite {
    pub owner: Option<String>,
    pub origin: SourceOrigin,
    pub lines: Vec<String>,
}

#[derive(Debug, Clone)]
pub struct SourceMap {
    origins: Vec<SourceOrigin>,
    /// Physical source snapshots used by reports and diagnostic context.
    pub source_files: std::sync::Arc<std::collections::HashMap<String, Vec<String>>>,
    pub root_file: Option<String>,
    /// Owned capability; diagnostic-map equality compares origins, not handles.
    pub binary_reader: Option<std::sync::Arc<dyn crate::binary_resource::BinaryResourceReader>>,
    pub preprocess_defines: Vec<String>,
    pub default_syntax: SourceSyntax,
    pub source_max_depth: usize,
    pub acquired_graph_sites: Option<std::sync::Arc<Vec<AcquiredGraphSite>>>,
}

impl PartialEq for SourceMap {
    fn eq(&self, other: &Self) -> bool {
        self.origins == other.origins
    }
}
impl Eq for SourceMap {}

impl Default for SourceMap {
    fn default() -> Self {
        Self::new(Vec::new())
    }
}

impl SourceMap {
    pub fn new(origins: Vec<SourceOrigin>) -> Self {
        Self {
            origins,
            source_files: Default::default(),
            root_file: None,
            binary_reader: None,
            preprocess_defines: Vec::new(),
            default_syntax: SourceSyntax::default(),
            source_max_depth: 64,
            acquired_graph_sites: Default::default(),
        }
    }

    pub fn origins(&self) -> &[SourceOrigin] {
        &self.origins
    }

    /// Allocate stable statement identities for sources acquired during execution.
    pub fn append_origins(&mut self, origins: &[SourceOrigin]) -> u32 {
        let first = self.origins.len() as u32 + 1;
        self.origins.extend_from_slice(origins);
        first
    }

    pub fn origin_for_line(&self, line: u32) -> Option<&SourceOrigin> {
        if line == 0 {
            return None;
        }
        self.origins.get(line as usize - 1)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn source_map_resolves_one_based_lines() {
        let map = SourceMap::new(vec![
            SourceOrigin::new(Some("a.asm".to_string()), 10),
            SourceOrigin::new(Some("b.asm".to_string()), 20),
        ]);

        assert_eq!(
            map.origin_for_line(1).and_then(|o| o.file.as_deref()),
            Some("a.asm")
        );
        assert_eq!(map.origin_for_line(2).map(|o| o.line), Some(20));
        assert!(map.origin_for_line(0).is_none());
        assert!(map.origin_for_line(3).is_none());
    }
}
