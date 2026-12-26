// SPDX-License-Identifier: GPL-3.0-or-later
//! Origin-free encoding of one instruction. No module, directives, I/O or layout.

use super::*;
use families::m68k::fragment::{validate, Rejection};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FragmentRequirement {
    None,
    UnresolvedSymbol,
    Layout,
    Fixup,
}

#[derive(Debug, Clone)]
pub struct FragmentError {
    pub requirement: FragmentRequirement,
    pub diagnostic: Box<Diagnostic>,
}

/// Encode a fixed, self-contained 68080 instruction. Success is the complete
/// unpadded byte sequence and guarantees no unresolved references or fixups.
pub fn encode_68080_instruction(source: &str) -> Result<Vec<u8>, FragmentError> {
    use FragmentRequirement as Need;
    if source.len() > MAX_INSTRUCTION_BYTES {
        return Err(fragment_error(
            "",
            Need::None,
            "instruction exceeds 256 bytes",
            None,
        ));
    }
    if source.is_empty()
        || !source
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b" \t.,()#+-$_".contains(&b))
    {
        return Err(fragment_error(
            source,
            Need::None,
            "expected one instruction (at most 256 ASCII bytes, no labels, comments or separators)",
            None,
        ));
    }
    // Cache only the bundled package, never symbols, mode or source state.
    // Taking it out also discards it on unwind. Do not look for cwd artifacts.
    thread_local! {
        static PACKAGE: Cell<Option<HierarchyExecutionModel>> = const { Cell::new(None) };
    }
    let registry = families::BUILTIN_REGISTRY.instantiate();
    let mut symbols = SymbolTable::new();
    let cpu = families::m68080::module::CPU_ID;
    let model = PACKAGE.take().or_else(|| {
        crate::runtime_model::build_execution_model_for_request_with_artifact_path(
            &registry, cpu, None, None,
        )
    });
    let mut line = AsmLine::with_cpu_metadata_and_execution_model(
        &mut symbols,
        cpu,
        &registry,
        RootMetadata::default(),
        model,
    );
    line.require_defined_symbols = true;
    line.collect_runtime_traces = false;
    let result = encode(&line, source);
    PACKAGE.set(line.opthread_execution_model.take());
    result
}

pub const MAX_INSTRUCTION_BYTES: usize = 256;

fn fragment_error(
    source: &str,
    requirement: FragmentRequirement,
    message: &str,
    span: Option<Span>,
) -> FragmentError {
    use FragmentRequirement as Need;
    let code = match requirement {
        Need::None => "asm.fragment.invalid",
        Need::UnresolvedSymbol => "asm.fragment.symbol",
        Need::Layout => "asm.fragment.layout",
        Need::Fixup => "asm.fragment.fixup",
    };
    let diagnostic = Diagnostic::new(
        1,
        Severity::Error,
        AsmError::new(AsmErrorKind::Instruction, message, None),
    )
    .with_code(code)
    .with_source(Some(source.to_owned()))
    .with_column(Some(
        span.map_or(1, |s| s.col_start.saturating_sub(1).max(1)),
    ))
    .with_col_end(span.map(|s| s.col_end.saturating_sub(1).max(1)));
    FragmentError {
        requirement,
        diagnostic: Box::new(diagnostic),
    }
}

fn encode(line: &AsmLine<'_>, source: &str) -> Result<Vec<u8>, FragmentError> {
    use FragmentRequirement as Need;
    let error =
        |requirement, message: &str, span| fragment_error(source, requirement, message, span);
    // The assembler reserves column one for labels. Rebase spans above.
    let parsed = line
        .parse_runtime_line(&format!(" {source}"), 1, None)
        .map_err(|e| error(Need::None, &e.message, Some(e.span)))?;
    let LineAst::Statement(stmt) = &parsed.ast else {
        return Err(error(Need::None, "expected one instruction", None));
    };
    let mnemonic = stmt
        .mnemonic
        .as_deref()
        .filter(|_| stmt.label.is_none())
        .ok_or_else(|| error(Need::None, "expected an instruction without a label", None))?;
    validate(mnemonic, &stmt.operands).map_err(|(reason, span)| match reason {
        Rejection::Symbol => error(
            Need::UnresolvedSymbol,
            "unresolved symbol in instruction fragment",
            span,
        ),
        Rejection::Layout => error(Need::Layout, "instruction requires section layout", span),
        Rejection::Unsupported => error(
            Need::None,
            "unsupported fixed instruction or operand form",
            span,
        ),
    })?;
    let model = line
        .current_runtime_model()
        .ok_or_else(|| error(Need::None, "instruction package unavailable", None))?;
    let (bytes, effects) = model
        .encode_source_instruction_from_exprs_with_effects(
            line.cpu.as_str(),
            None,
            mnemonic,
            &stmt.operands,
            line,
        )
        .map_err(|err| match err {
            vm::runtime_error::RuntimeBridgeError::InstructionDiagnostic(d) => {
                error(Need::None, &d.message, d.span)
            }
            _ => error(Need::None, &err.to_string(), None),
        })?
        .ok_or_else(|| error(Need::None, "invalid instruction operands", None))?;
    // The positive proof is the closed operand/operation set above.
    // relocation_free alone is not authoritative for register-only selectors.
    if effects.unrepresented_relocation || !effects.output_fixups.is_empty() {
        return Err(error(Need::Fixup, "instruction needs a relocation", None));
    }
    if bytes.is_empty() {
        return Err(error(Need::None, "empty instruction", None));
    }
    Ok(bytes)
}
