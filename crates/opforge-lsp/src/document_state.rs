// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

use std::path::PathBuf;

use libopforge::opcore::{
    editor_parse_line, expr_text, split_comment, split_macro_arguments, AssignOp, Expr, Label,
    LineAst, UseItem,
};
use libopforge::registry::{scan_cpu_transitions, AsmRegistry, CpuType};

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SymbolKind {
    Label,
    Assignment,
    Module,
    Namespace,
    Macro,
    Struct,
    Section,
    Statement,
    UseImport,
}

impl SymbolKind {
    pub fn as_str(&self) -> &'static str {
        match self {
            SymbolKind::Label => "label",
            SymbolKind::Assignment => "assignment",
            SymbolKind::Module => "module",
            SymbolKind::Namespace => "namespace",
            SymbolKind::Macro => "macro",
            SymbolKind::Struct => "struct",
            SymbolKind::Section => "section",
            SymbolKind::Statement => "statement",
            SymbolKind::UseImport => "import",
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SymbolVisibility {
    Public,
    Local,
}

impl SymbolVisibility {
    pub fn as_str(&self) -> &'static str {
        match self {
            SymbolVisibility::Public => "public",
            SymbolVisibility::Local => "local",
        }
    }
}

#[derive(Debug, Clone)]
pub struct SymbolDecl {
    pub name: String,
    pub kind: SymbolKind,
    pub line: u32,
    pub col_start: u32,
    pub col_end: u32,
    pub scope_path: String,
    pub owner_module: Option<String>,
    pub visibility: SymbolVisibility,
    pub detail: String,
    pub declaration: String,
    pub value_excerpt: Option<String>,
}

#[derive(Debug, Clone)]
pub struct UseImportItemDecl {
    pub source_name: String,
    pub local_name: String,
    pub explicitly_aliased: bool,
}

#[derive(Debug, Clone)]
pub struct UseImportDecl {
    pub module_id: String,
    pub alias: Option<String>,
    pub qualifier: Option<String>,
    pub wildcard: bool,
    pub items: Vec<UseImportItemDecl>,
    pub selected_roots: Vec<UseImportItemDecl>,
    pub line: u32,
    pub owner_module: Option<String>,
}

#[derive(Debug, Clone)]
pub struct StructFieldDecl {
    pub name: String,
    pub line: u32,
    pub col_start: u32,
    pub col_end: u32,
    pub declaration: String,
}

#[derive(Debug, Clone)]
pub struct StructTypeDecl {
    pub name: String,
    pub line: u32,
    pub col_start: u32,
    pub col_end: u32,
    pub scope_path: String,
    pub owner_module: Option<String>,
    pub declaration: String,
    pub fields: Vec<StructFieldDecl>,
}

#[derive(Debug, Clone)]
pub struct TypedSymbolDecl {
    pub name: String,
    pub type_name: String,
    pub line: u32,
    pub col_start: u32,
    pub col_end: u32,
    pub scope_path: String,
    pub owner_module: Option<String>,
    pub visibility: SymbolVisibility,
    pub declaration: String,
}

#[derive(Debug, Clone)]
pub struct RepetitionStructDecl {
    pub symbol_name: String,
    pub line: u32,
    pub col_start: u32,
    pub col_end: u32,
    pub scope_path: String,
    pub owner_module: Option<String>,
    pub declaration: String,
    pub fields: Vec<StructFieldDecl>,
}

// Object bindings are case-sensitive and separate from module imports.
// They must not participate in ordinary workspace renames.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Linkage {
    Export,
    External { allow_absolute: bool },
}

#[derive(Debug, Clone)]
pub struct ObjectBinding {
    pub name: String,
    pub module: Option<String>,
    pub kind: Linkage,
    pub line: u32,
    pub column: u32,
}

#[derive(Debug, Clone)]
pub struct DocumentState {
    pub uri: String,
    pub path: Option<PathBuf>,
    pub version: i64,
    pub text: String,
    pub lines: Vec<String>,
    pub cpu_transitions: Vec<(u32, CpuType)>,
    pub symbols: Vec<SymbolDecl>,
    /// Lexical scope for each source line, cached during semantic collection.
    pub line_scopes: Vec<String>,
    pub imports: Vec<UseImportDecl>,
    pub bindings: Vec<ObjectBinding>,
    pub struct_types: Vec<StructTypeDecl>,
    pub typed_symbols: Vec<TypedSymbolDecl>,
    pub repetition_structs: Vec<RepetitionStructDecl>,
}

struct CollectedSemantics {
    line_scopes: Vec<String>,
    symbols: Vec<SymbolDecl>,
    imports: Vec<UseImportDecl>,
    bindings: Vec<ObjectBinding>,
    struct_types: Vec<StructTypeDecl>,
    typed_symbols: Vec<TypedSymbolDecl>,
    repetition_structs: Vec<RepetitionStructDecl>,
}

impl DocumentState {
    pub fn new(uri: String, path: Option<PathBuf>, version: i64, text: String) -> Self {
        Self {
            uri,
            path,
            version,
            text,
            lines: Vec::new(),
            cpu_transitions: Vec::new(),
            symbols: Vec::new(),
            line_scopes: Vec::new(),
            imports: Vec::new(),
            bindings: Vec::new(),
            struct_types: Vec::new(),
            typed_symbols: Vec::new(),
            repetition_structs: Vec::new(),
        }
    }

    pub fn refresh_derived_state(&mut self, registry: &AsmRegistry) {
        self.lines = split_lines(&self.text);
        self.cpu_transitions = scan_cpu_transitions(&self.lines, registry);
        let semantics = collect_semantics(&self.lines);
        self.symbols = semantics.symbols;
        self.line_scopes = semantics.line_scopes;
        self.imports = semantics.imports;
        self.bindings = semantics.bindings;
        self.struct_types = semantics.struct_types;
        self.typed_symbols = semantics.typed_symbols;
        self.repetition_structs = semantics.repetition_structs;
    }
}

/// Scope at a source line, shared by navigation and hover.
pub fn scope_path_at_line(doc: &DocumentState, line: u32) -> String {
    doc.line_scopes
        .get(line.saturating_sub(1) as usize)
        .cloned()
        .unwrap_or_default()
}

fn normalize_name_columns(lines: &[String], line: u32, name: &str, start: &mut u32, end: &mut u32) {
    if let Some(text) = lines.get(line.saturating_sub(1) as usize) {
        if let Some(offset) = declaration_name_offset(text, name) {
            *start = text[..offset].encode_utf16().count() as u32 + 1;
            *end = *start + name.encode_utf16().count() as u32;
        }
    }
}

fn declaration_name_offset(line: &str, name: &str) -> Option<usize> {
    line.match_indices(name).find_map(|(start, _)| {
        let end = start + name.len();
        let leading = line.len() - line.trim_start().len();
        if start == leading + 1 && line.as_bytes().get(leading) == Some(&b'.') {
            return None;
        }
        let ident = |ch: char| ch.is_ascii_alphanumeric() || ch == '_';
        (!line[..start].chars().next_back().is_some_and(ident)
            && !line[end..].chars().next().is_some_and(ident))
        .then_some(start)
    })
}

pub(super) struct TemplateParameter {
    pub name: String,
    pub offset: usize,
    pub instruction_list: bool,
}

pub(super) fn template_header(line: &str) -> Option<(String, usize, Vec<TemplateParameter>)> {
    let text = split_comment(line).0.trim();
    let mut words = text.split_whitespace();
    let first = words.next()?;
    let (name, rest) = if first.eq_ignore_ascii_case(".macro")
        || first.eq_ignore_ascii_case(".segment")
    {
        let rest = text[first.len()..].trim_start();
        let len = rest
            .chars()
            .take_while(|ch| ch.is_ascii_alphanumeric() || *ch == '_')
            .count();
        if len == 0 {
            return None;
        }
        (&rest[..len], &rest[len..])
    } else {
        let directive = words.next()?;
        if !directive.eq_ignore_ascii_case(".macro") && !directive.eq_ignore_ascii_case(".segment")
        {
            return None;
        }
        (first.trim_end_matches(':'), text.split_once(directive)?.1)
    };
    let offset = name.as_ptr() as usize - line.as_ptr() as usize;
    let rest = rest.trim();
    let rest = rest
        .strip_prefix('(')
        .and_then(|inner| inner.strip_suffix(')'))
        .unwrap_or(rest);
    let mut parameter_offset = rest.as_ptr() as usize - line.as_ptr() as usize;
    let mut parameters = Vec::new();
    for item in split_macro_arguments(rest) {
        let lhs = item.split_once('=').map_or(item.as_str(), |(lhs, _)| lhs);
        let mut words = lhs.split_whitespace();
        let first = words.next().unwrap_or_default();
        let typed_name = words.next();
        let parameter = typed_name.unwrap_or(first);
        if !parameter.is_empty()
            && parameter
                .chars()
                .all(|ch| ch.is_ascii_alphanumeric() || ch == '_')
        {
            if let Some(relative) = lhs.rfind(parameter) {
                parameters.push(TemplateParameter {
                    name: parameter.to_owned(),
                    offset: parameter_offset + relative,
                    instruction_list: typed_name.is_some()
                        && first.eq_ignore_ascii_case("List<Instruction>"),
                });
            }
        }
        parameter_offset += item.len() + 1;
    }
    Some((name.to_string(), offset, parameters))
}

fn split_lines(text: &str) -> Vec<String> {
    let mut out: Vec<String> = text.split('\n').map(ToString::to_string).collect();
    if text.ends_with('\n') {
        out.push(String::new());
    }
    out
}

fn object_binding(
    mnemonic: Option<&str>,
    operands: &[Expr],
    scope: &ScopeState,
    line: u32,
) -> Option<ObjectBinding> {
    let kind = match (mnemonic, operands) {
        (Some(".export"), [_]) => Linkage::Export,
        (Some(".extern"), [_]) => Linkage::External {
            allow_absolute: false,
        },
        (Some(".extern"), [_, Expr::Identifier(option, _)])
            if option.eq_ignore_ascii_case("allow_absolute") =>
        {
            Linkage::External {
                allow_absolute: true,
            }
        }
        _ => return None,
    };
    if !scope.macros.is_empty() || !scope.blocks.is_empty() || !scope.namespaces.is_empty() {
        return None;
    }
    let Expr::Identifier(name, span) = operands.first()? else {
        return None;
    };
    Some(ObjectBinding {
        name: name.clone(),
        module: scope.current_module(),
        kind,
        line,
        column: span.col_start as u32 - 1,
    })
}

fn collect_semantics(lines: &[String]) -> CollectedSemantics {
    let mut symbols = Vec::new();
    let mut line_scopes = Vec::with_capacity(lines.len());
    let mut imports = Vec::new();
    let mut bindings = Vec::new();
    let mut struct_types = Vec::new();
    let mut typed_symbols = Vec::new();
    let mut repetition_structs = Vec::new();
    let mut active_struct: Option<ActiveStructDecl> = None;
    let mut active_repeats: Vec<ActiveRepeatDecl> = Vec::new();
    let mut scope = ScopeState::default();
    for (idx, line) in lines.iter().enumerate() {
        let line_num = (idx + 1) as u32;
        let directive = line
            .split_whitespace()
            .next()
            .unwrap_or_default()
            .to_ascii_lowercase();
        if !scope.macros.is_empty() {
            match directive.as_str() {
                ".endfor" | ".endif" | ".endguard" => {
                    scope.blocks.pop();
                }
                ".else" | ".elseif" => {
                    if let Some(block) = scope.blocks.last_mut() {
                        *block = line_num;
                    }
                }
                _ => {}
            }
        }
        line_scopes.push(scope.path());
        if let Some((name, offset, parameters)) = template_header(line) {
            let meta = SymbolBuildMeta {
                scope_path: scope.path(),
                owner_module: scope.current_module(),
                declaration: declaration_snippet(line),
                value_excerpt: None,
            };
            symbols.push(build_symbol(
                name.clone(),
                SymbolKind::Macro,
                line_num,
                offset as u32 + 1,
                meta,
            ));
            scope.macros.push(name);
            *line_scopes.last_mut().unwrap() = scope.path();
            for parameter in parameters {
                symbols.push(build_symbol(
                    parameter.name,
                    SymbolKind::Assignment,
                    line_num,
                    parameter.offset as u32 + 1,
                    SymbolBuildMeta {
                        scope_path: scope.path(),
                        owner_module: scope.current_module(),
                        declaration: declaration_snippet(line),
                        value_excerpt: None,
                    },
                ));
            }
            continue;
        }
        if !scope.macros.is_empty() {
            if matches!(directive.as_str(), ".for" | ".iflet" | ".if" | ".guard") {
                scope.blocks.push(line_num);
                *line_scopes.last_mut().unwrap() = scope.path();
            }
            let trimmed = line.trim_start();
            let directive = trimmed
                .split_whitespace()
                .next()
                .unwrap_or_default()
                .to_ascii_lowercase();
            if matches!(
                directive.as_str(),
                ".var" | ".let" | ".const" | ".assign" | ".for" | ".iflet" | ".guardlet"
            ) {
                let rest = trimmed[directive.len()..].trim_start();
                let name: String = rest
                    .chars()
                    .take_while(|ch| ch.is_ascii_alphanumeric() || *ch == '_')
                    .collect();
                if !name.is_empty() && directive != ".assign" {
                    let offset = line.len() - rest.len();
                    symbols.push(build_symbol(
                        name,
                        SymbolKind::Assignment,
                        line_num,
                        offset as u32 + 1,
                        SymbolBuildMeta {
                            scope_path: scope.path(),
                            owner_module: scope.current_module(),
                            declaration: declaration_snippet(line),
                            value_excerpt: None,
                        },
                    ));
                }
            }
        }
        if !scope.macros.is_empty() && directive == ".guardlet" {
            scope.blocks.push(line_num);
        }
        let Ok(ast) = editor_parse_line(line, line_num) else {
            continue;
        };
        let declaration = declaration_snippet(line);
        let scope_path = scope.path();
        let owner_module = scope.current_module();
        let base_meta = SymbolBuildMeta {
            scope_path,
            owner_module,
            declaration,
            value_excerpt: None,
        };
        match &ast {
            LineAst::Assignment(assignment) => {
                let kind = if matches!(
                    assignment.op,
                    AssignOp::Const | AssignOp::Var | AssignOp::VarIfUndef
                ) {
                    SymbolKind::Assignment
                } else {
                    SymbolKind::Statement
                };
                symbols.push(build_symbol(
                    assignment.label.name.clone(),
                    kind,
                    assignment.span.line,
                    assignment.label.span.col_start as u32,
                    SymbolBuildMeta {
                        value_excerpt: assignment_value_excerpt(line),
                        ..base_meta.clone()
                    },
                ));
                if let Some(type_name) =
                    typed_symbol_type_from_assignment(assignment.op, &assignment.expr)
                {
                    typed_symbols.push(build_typed_symbol_decl(
                        &assignment.label,
                        type_name,
                        assignment.span.line,
                        &base_meta,
                    ));
                }
            }
            LineAst::Use(use_ast) => {
                symbols.push(build_symbol(
                    use_ast.module_id.clone(),
                    SymbolKind::UseImport,
                    use_ast.span.line,
                    use_ast.span.col_start as u32,
                    SymbolBuildMeta {
                        value_excerpt: use_ast.alias.clone(),
                        ..base_meta.clone()
                    },
                ));
                imports.push(build_import_decl(
                    use_ast.module_id.clone(),
                    use_ast.alias.clone(),
                    &use_ast.items,
                    use_ast.span.line,
                    base_meta.owner_module.clone(),
                ));
            }
            LineAst::Statement(statement) => {
                let label = &statement.label;
                let mnemonic = &statement.mnemonic;
                let operands = &statement.operands;
                let mnemonic_lower = mnemonic.as_ref().map(|value| value.to_ascii_lowercase());
                if label.is_none() {
                    if let Some(binding) =
                        object_binding(mnemonic_lower.as_deref(), operands, &scope, line_num)
                    {
                        bindings.push(binding);
                    }
                }
                if let Some(label) = label {
                    let kind = match mnemonic_lower.as_deref() {
                        Some(".macro" | ".segment") => SymbolKind::Macro,
                        Some(".struct") => SymbolKind::Struct,
                        _ => SymbolKind::Label,
                    };
                    symbols.push(build_symbol(
                        label.name.clone(),
                        kind,
                        label.span.line,
                        label.span.col_start as u32,
                        base_meta.clone(),
                    ));
                    if let Some(active) = active_struct.as_mut() {
                        if !matches!(mnemonic_lower.as_deref(), Some(".struct" | ".endstruct")) {
                            active
                                .add_field(build_struct_field_decl(label, &base_meta.declaration));
                        }
                    }
                    if let Some(active) = active_repeats.last_mut() {
                        if !matches!(
                            mnemonic_lower.as_deref(),
                            Some(".for" | ".bfor" | ".endfor" | ".while" | ".bwhile" | ".endwhile")
                        ) {
                            active
                                .add_field(build_struct_field_decl(label, &base_meta.declaration));
                        }
                    }
                }
                if let (Some(label), Some(mnemonic)) = (label, mnemonic) {
                    if let Some(type_name) = typed_symbol_type_from_statement(mnemonic, operands) {
                        typed_symbols.push(build_typed_symbol_decl(
                            label, type_name, line_num, &base_meta,
                        ));
                    }
                }
                if let Some(mnemonic) = mnemonic {
                    if let Some(kind) = classify_directive_symbol_kind(mnemonic)
                        .filter(|kind| *kind != SymbolKind::Macro || label.is_none())
                    {
                        symbols.push(build_symbol(
                            directive_symbol_name(mnemonic, statement_operand_name(&ast)),
                            kind,
                            line_num,
                            1,
                            base_meta.clone(),
                        ));
                    }
                    match mnemonic_lower.as_deref() {
                        Some(".struct") => {
                            if let Some(label) = label {
                                active_struct = Some(ActiveStructDecl::new(label, &base_meta));
                            } else if let Some(
                                Expr::Identifier(name, span) | Expr::Register(name, span),
                            ) = operands.first()
                            {
                                symbols.push(build_symbol(
                                    name.clone(),
                                    SymbolKind::Struct,
                                    line_num,
                                    span.col_start as u32,
                                    base_meta.clone(),
                                ));
                                let pseudo_label = Label {
                                    name: name.clone(),
                                    span: *span,
                                };
                                active_struct =
                                    Some(ActiveStructDecl::new(&pseudo_label, &base_meta));
                            }
                        }
                        Some(".endstruct") => {
                            if let Some(active) = active_struct.take() {
                                struct_types.push(active.finish());
                            }
                        }
                        Some(".for") | Some(".bfor") | Some(".while") | Some(".bwhile") => {
                            active_repeats.push(ActiveRepeatDecl::new(
                                label.as_ref(),
                                line_num,
                                &base_meta,
                            ));
                        }
                        Some(".endfor") | Some(".endwhile") => {
                            if let Some(active) = active_repeats.pop() {
                                if let Some(decl) = active.finish() {
                                    repetition_structs.push(decl);
                                }
                            }
                        }
                        _ => {}
                    }
                }
            }
            LineAst::StatementDef(def) => {
                symbols.push(build_symbol(
                    def.keyword.clone(),
                    SymbolKind::Statement,
                    def.span.line,
                    def.span.col_start as u32,
                    base_meta.clone(),
                ));
            }
            _ => {}
        }
        apply_scope_transition(&ast, &mut scope);
    }
    if let Some(active) = active_struct.take() {
        struct_types.push(active.finish());
    }
    for active in active_repeats {
        if let Some(decl) = active.finish() {
            repetition_structs.push(decl);
        }
    }
    for symbol in &mut symbols {
        if let Some(line) = lines.get(symbol.line.saturating_sub(1) as usize) {
            let parser_start = symbol.col_start.saturating_sub(1) as usize;
            let start = line
                .get(parser_start..)
                .filter(|tail| tail.starts_with(&symbol.name))
                .map(|_| parser_start)
                .or_else(|| declaration_name_offset(line, &symbol.name));
            if let Some(start) = start {
                symbol.col_start = line[..start].encode_utf16().count() as u32 + 1;
                symbol.col_end = symbol.col_start + symbol.name.encode_utf16().count() as u32;
            }
        }
    }
    for decl in &mut struct_types {
        normalize_name_columns(
            lines,
            decl.line,
            &decl.name,
            &mut decl.col_start,
            &mut decl.col_end,
        );
        for field in &mut decl.fields {
            normalize_name_columns(
                lines,
                field.line,
                &field.name,
                &mut field.col_start,
                &mut field.col_end,
            );
        }
    }
    for decl in &mut typed_symbols {
        normalize_name_columns(
            lines,
            decl.line,
            &decl.name,
            &mut decl.col_start,
            &mut decl.col_end,
        );
    }
    CollectedSemantics {
        line_scopes,
        symbols,
        imports,
        bindings,
        struct_types,
        typed_symbols,
        repetition_structs,
    }
}

#[derive(Debug, Clone)]
struct ActiveStructDecl {
    decl: StructTypeDecl,
}

impl ActiveStructDecl {
    fn new(label: &Label, meta: &SymbolBuildMeta) -> Self {
        Self {
            decl: StructTypeDecl {
                name: label.name.clone(),
                line: label.span.line,
                col_start: label.span.col_start as u32,
                col_end: label.span.col_end as u32,
                scope_path: meta.scope_path.clone(),
                owner_module: meta.owner_module.clone(),
                declaration: meta.declaration.clone(),
                fields: Vec::new(),
            },
        }
    }

    fn add_field(&mut self, field: StructFieldDecl) {
        if self
            .decl
            .fields
            .iter()
            .any(|candidate| candidate.name.eq_ignore_ascii_case(&field.name))
        {
            return;
        }
        self.decl.fields.push(field);
    }

    fn finish(self) -> StructTypeDecl {
        self.decl
    }
}

#[derive(Debug, Clone)]
struct ActiveRepeatDecl {
    symbol_name: Option<String>,
    line: u32,
    col_start: u32,
    col_end: u32,
    scope_path: String,
    owner_module: Option<String>,
    declaration: String,
    fields: Vec<StructFieldDecl>,
}

impl ActiveRepeatDecl {
    fn new(label: Option<&Label>, line: u32, meta: &SymbolBuildMeta) -> Self {
        let (symbol_name, col_start, col_end) = match label {
            Some(label) => (
                Some(label.name.clone()),
                label.span.col_start as u32,
                label.span.col_end as u32,
            ),
            None => (None, 1, 1),
        };
        Self {
            symbol_name,
            line,
            col_start,
            col_end,
            scope_path: meta.scope_path.clone(),
            owner_module: meta.owner_module.clone(),
            declaration: meta.declaration.clone(),
            fields: Vec::new(),
        }
    }

    fn add_field(&mut self, field: StructFieldDecl) {
        if self
            .fields
            .iter()
            .any(|candidate| candidate.name.eq_ignore_ascii_case(&field.name))
        {
            return;
        }
        self.fields.push(field);
    }

    fn finish(self) -> Option<RepetitionStructDecl> {
        let symbol_name = self.symbol_name?;
        if self.fields.is_empty() {
            return None;
        }
        Some(RepetitionStructDecl {
            symbol_name,
            line: self.line,
            col_start: self.col_start,
            col_end: self.col_end,
            scope_path: self.scope_path,
            owner_module: self.owner_module,
            declaration: self.declaration,
            fields: self.fields,
        })
    }
}

fn build_struct_field_decl(label: &Label, declaration: &str) -> StructFieldDecl {
    StructFieldDecl {
        name: label.name.clone(),
        line: label.span.line,
        col_start: label.span.col_start as u32,
        col_end: label.span.col_end as u32,
        declaration: declaration.to_string(),
    }
}

fn build_typed_symbol_decl(
    label: &Label,
    type_name: String,
    line: u32,
    meta: &SymbolBuildMeta,
) -> TypedSymbolDecl {
    TypedSymbolDecl {
        name: label.name.clone(),
        type_name,
        line,
        col_start: label.span.col_start as u32,
        col_end: label.span.col_end as u32,
        scope_path: meta.scope_path.clone(),
        owner_module: meta.owner_module.clone(),
        visibility: classify_visibility(&label.name),
        declaration: meta.declaration.clone(),
    }
}

fn typed_symbol_type_from_statement(mnemonic: &str, operands: &[Expr]) -> Option<String> {
    match mnemonic.to_ascii_lowercase().as_str() {
        ".const" | ".var" | ".set" => {}
        _ => return None,
    }
    typed_symbol_type_from_expr(operands.first()?)
}

fn typed_symbol_type_from_assignment(op: AssignOp, expr: &Expr) -> Option<String> {
    match op {
        AssignOp::Const | AssignOp::Var | AssignOp::VarIfUndef => {}
        _ => return None,
    }
    typed_symbol_type_from_expr(expr)
}

fn typed_symbol_type_from_expr(expr: &Expr) -> Option<String> {
    match expr {
        Expr::StructLiteral { type_name, .. } => Some(type_name.clone()),
        Expr::Identifier(name, _) | Expr::Register(name, _) => Some(name.clone()),
        _ => None,
    }
}

fn build_symbol(
    name: String,
    kind: SymbolKind,
    line: u32,
    col_start: u32,
    meta: SymbolBuildMeta,
) -> SymbolDecl {
    let col_end = col_start.saturating_add(name.len() as u32);
    let visibility = classify_visibility(&name);
    let detail = format!(
        "{} in {} scope",
        kind.as_str(),
        if meta.scope_path.is_empty() {
            "global"
        } else {
            "nested"
        }
    );
    SymbolDecl {
        name,
        kind,
        line,
        col_start,
        col_end,
        scope_path: meta.scope_path,
        owner_module: meta.owner_module,
        visibility,
        detail,
        declaration: meta.declaration,
        value_excerpt: meta.value_excerpt,
    }
}

#[derive(Debug, Clone)]
struct SymbolBuildMeta {
    scope_path: String,
    owner_module: Option<String>,
    declaration: String,
    value_excerpt: Option<String>,
}

fn build_import_decl(
    module_id: String,
    alias: Option<String>,
    items: &[UseItem],
    line: u32,
    owner_module: Option<String>,
) -> UseImportDecl {
    let wildcard = items.len() == 1 && items[0].name == "*" && items[0].alias.is_none();
    let has_selection = !items.is_empty();
    let qualifier = alias.clone().or_else(|| {
        (!has_selection)
            .then(|| implicit_qualifier(&module_id))
            .flatten()
    });
    let selected_roots = items
        .iter()
        .filter(|item| item.name != "*" || item.alias.is_some())
        .map(|item| UseImportItemDecl {
            source_name: item.name.clone(),
            local_name: item.alias.clone().unwrap_or_else(|| item.name.clone()),
            explicitly_aliased: item.alias.is_some(),
        })
        .collect();
    let mapped_items = if wildcard || alias.is_some() {
        Vec::new()
    } else {
        items
            .iter()
            .map(|item| UseImportItemDecl {
                source_name: item.name.clone(),
                local_name: item.alias.clone().unwrap_or_else(|| item.name.clone()),
                explicitly_aliased: item.alias.is_some(),
            })
            .collect()
    };
    UseImportDecl {
        module_id,
        alias,
        qualifier,
        wildcard,
        items: mapped_items,
        selected_roots,
        line,
        owner_module,
    }
}

fn implicit_qualifier(module_id: &str) -> Option<String> {
    module_id
        .rsplit('.')
        .find(|segment| !segment.is_empty())
        .map(str::to_string)
}

fn classify_directive_symbol_kind(mnemonic: &str) -> Option<SymbolKind> {
    match mnemonic.to_ascii_lowercase().as_str() {
        ".module" => Some(SymbolKind::Module),
        ".namespace" => Some(SymbolKind::Namespace),
        ".macro" | ".segment" => Some(SymbolKind::Macro),
        ".section" => Some(SymbolKind::Section),
        _ => None,
    }
}

fn directive_symbol_name(mnemonic: &str, operand_name: Option<String>) -> String {
    if let Some(name) = operand_name {
        return name;
    }
    mnemonic.to_string()
}

#[derive(Debug, Default)]
struct ScopeState {
    modules: Vec<String>,
    namespaces: Vec<String>,
    macros: Vec<String>,
    sections: Vec<String>,
    blocks: Vec<u32>,
}

impl ScopeState {
    fn path(&self) -> String {
        let mut parts = Vec::new();
        if let Some(module) = self.modules.last() {
            parts.push(format!("module:{module}"));
        }
        for namespace in &self.namespaces {
            parts.push(format!("namespace:{namespace}"));
        }
        for section in &self.sections {
            parts.push(format!("section:{section}"));
        }
        for macro_name in &self.macros {
            parts.push(format!("macro:{macro_name}"));
        }
        for line in &self.blocks {
            parts.push(format!("block:{line}"));
        }
        parts.join(" / ")
    }

    fn current_module(&self) -> Option<String> {
        self.modules.last().cloned()
    }
}

fn apply_scope_transition(ast: &LineAst, scope: &mut ScopeState) {
    let LineAst::Statement(statement) = ast else {
        return;
    };
    let Some(mnemonic) = statement.mnemonic.as_deref() else {
        return;
    };
    match mnemonic.to_ascii_lowercase().as_str() {
        ".module" => {
            if let Some(name) = operand_name(&statement.operands) {
                scope.modules.push(name);
            }
        }
        ".endmodule" => {
            scope.modules.pop();
        }
        ".namespace" => {
            if let Some(name) = operand_name(&statement.operands) {
                scope.namespaces.push(name);
            }
        }
        ".endnamespace" => {
            scope.namespaces.pop();
        }
        ".macro" => {
            if let Some(name) = statement
                .label
                .as_ref()
                .map(|label| label.name.clone())
                .or_else(|| operand_name(&statement.operands))
            {
                scope.macros.push(name);
            }
        }
        ".endmacro" | ".endm" | ".ends" | ".endsegment" => {
            scope.macros.pop();
            scope.blocks.clear();
        }
        ".section" | ".segment" => {
            if let Some(name) = operand_name(&statement.operands) {
                scope.sections.push(name);
            }
        }
        ".endsection" => {
            scope.sections.pop();
        }
        _ => {}
    }
}

fn statement_operand_name(ast: &LineAst) -> Option<String> {
    let LineAst::Statement(statement) = ast else {
        return None;
    };
    operand_name(&statement.operands)
}

fn operand_name(operands: &[Expr]) -> Option<String> {
    let first = operands.first()?;
    match first {
        Expr::Identifier(name, _) | Expr::Register(name, _) | Expr::Number(name, _) => {
            Some(name.clone())
        }
        Expr::String(bytes, _) => Some(String::from_utf8_lossy(bytes).to_string()),
        _ => expr_text(first),
    }
}

fn classify_visibility(name: &str) -> SymbolVisibility {
    if name.starts_with('.') || name.starts_with('_') {
        SymbolVisibility::Local
    } else {
        SymbolVisibility::Public
    }
}

fn assignment_value_excerpt(line: &str) -> Option<String> {
    let (_, rhs) = line.split_once('=')?;
    let value = rhs.split(';').next().unwrap_or_default().trim();
    if value.is_empty() {
        None
    } else {
        Some(truncate_chars(value, 96))
    }
}

fn declaration_snippet(line: &str) -> String {
    let trimmed = line.trim();
    if trimmed.is_empty() {
        String::new()
    } else {
        truncate_chars(trimmed, 96)
    }
}

fn truncate_chars(input: &str, max_chars: usize) -> String {
    let mut out = String::new();
    for (count, ch) in input.chars().enumerate() {
        if count >= max_chars {
            out.push_str("...");
            return out;
        }
        out.push(ch);
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn indented_definitions_keep_source_columns() {
        let mut state = DocumentState::new(
            "file:///tmp/layout.asm".into(),
            None,
            1,
            ".cpu 6502\n    count:=3\n  mark: .byte count\n    value .const 2\n".into(),
        );
        state.refresh_derived_state(&crate::build_default_asm_registry());
        for (name, column) in [("count", 5), ("mark", 3), ("value", 5)] {
            assert!(
                state
                    .symbols
                    .iter()
                    .any(|s| s.name == name && s.col_start == column),
                "{name}"
            );
        }
    }

    #[test]
    fn document_state_collects_cpu_transitions_and_symbols() {
        let registry = crate::build_default_asm_registry();
        let mut state = DocumentState::new(
            "file:///tmp/test.asm".to_string(),
            None,
            1,
            ".cpu 6502\nstart: nop\nvalue = 1\n".to_string(),
        );
        state.refresh_derived_state(&registry);
        assert_eq!(state.cpu_transitions.len(), 1);
        assert!(state
            .symbols
            .iter()
            .any(|symbol| symbol.name.eq_ignore_ascii_case("start")));
        assert!(state
            .symbols
            .iter()
            .any(|symbol| symbol.name.eq_ignore_ascii_case("value")));
    }

    #[test]
    fn document_state_extracts_struct_types_and_typed_symbols() {
        let registry = crate::build_default_asm_registry();
        let mut state = DocumentState::new(
            "file:///tmp/test_structs.asm".to_string(),
            None,
            1,
            "Point .struct\nx .byte ?\ny .word ?\n.endstruct\npt .var Point\np0 := Point { x: 1, y: 2 }\n".to_string(),
        );
        state.refresh_derived_state(&registry);
        assert_eq!(state.struct_types.len(), 1);
        assert!(state.struct_types[0].name.eq_ignore_ascii_case("Point"));
        assert_eq!(state.struct_types[0].fields.len(), 2);
        assert!(state.struct_types[0].fields[0]
            .name
            .eq_ignore_ascii_case("x"));
        assert!(state.struct_types[0].fields[1]
            .name
            .eq_ignore_ascii_case("y"));
        assert!(state
            .typed_symbols
            .iter()
            .any(|symbol| symbol.name.eq_ignore_ascii_case("pt")
                && symbol.type_name.eq_ignore_ascii_case("Point")));
        assert!(state
            .typed_symbols
            .iter()
            .any(|symbol| symbol.name.eq_ignore_ascii_case("p0")
                && symbol.type_name.eq_ignore_ascii_case("Point")));
    }

    #[test]
    fn document_state_extracts_struct_type_from_directive_operand() {
        let registry = crate::build_default_asm_registry();
        let mut state = DocumentState::new(
            "file:///tmp/test_structs_directive.asm".to_string(),
            None,
            1,
            ".struct Point\nx .byte ?\ny .word ?\n.endstruct\n".to_string(),
        );
        state.refresh_derived_state(&registry);
        assert_eq!(state.struct_types.len(), 1);
        assert!(state.struct_types[0].name.eq_ignore_ascii_case("Point"));
        assert_eq!(state.struct_types[0].fields.len(), 2);
        assert!(state.struct_types[0].fields[0]
            .name
            .eq_ignore_ascii_case("x"));
        assert!(state.struct_types[0].fields[1]
            .name
            .eq_ignore_ascii_case("y"));
    }

    #[test]
    fn document_state_extracts_labeled_bfor_fields() {
        let registry = crate::build_default_asm_registry();
        let mut state = DocumentState::new(
            "file:///tmp/test_repeat.asm".to_string(),
            None,
            1,
            "points .bfor i in 0..=1\nx .byte i\ny .byte i + 1\n.endfor\n".to_string(),
        );
        state.refresh_derived_state(&registry);
        assert_eq!(state.repetition_structs.len(), 1);
        let repeat = &state.repetition_structs[0];
        assert!(repeat.symbol_name.eq_ignore_ascii_case("points"));
        assert_eq!(repeat.fields.len(), 2);
        assert!(repeat.fields[0].name.eq_ignore_ascii_case("x"));
        assert!(repeat.fields[1].name.eq_ignore_ascii_case("y"));
    }

    #[test]
    fn document_state_extracts_fields_from_for_and_while_blocks() {
        let registry = crate::build_default_asm_registry();
        let mut state = DocumentState::new(
            "file:///tmp/test_repeat_for_while.asm".to_string(),
            None,
            1,
            "points .for i in 0..=1\nx .byte i\ny .byte i + 1\n.endfor\nitems .while i < 2\nleft .byte i\nright .byte i + 1\n.endwhile\n".to_string(),
        );
        state.refresh_derived_state(&registry);
        assert_eq!(state.repetition_structs.len(), 2);
        let for_repeat = &state.repetition_structs[0];
        assert!(for_repeat.symbol_name.eq_ignore_ascii_case("points"));
        assert_eq!(for_repeat.fields.len(), 2);
        assert!(for_repeat.fields[0].name.eq_ignore_ascii_case("x"));
        assert!(for_repeat.fields[1].name.eq_ignore_ascii_case("y"));

        let while_repeat = &state.repetition_structs[1];
        assert!(while_repeat.symbol_name.eq_ignore_ascii_case("items"));
        assert_eq!(while_repeat.fields.len(), 2);
        assert!(while_repeat.fields[0].name.eq_ignore_ascii_case("left"));
        assert!(while_repeat.fields[1].name.eq_ignore_ascii_case("right"));
    }
}
