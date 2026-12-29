// SPDX-License-Identifier: GPL-3.0-or-later
//! Origin-free encoding of one instruction. No module, directives, I/O or layout.

use super::*;
use families::m68k::fragment::{
    external_operand, is_pc_word_template, pc_reference, validate, Rejection,
};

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
    encode_fragment(source, Mode::Fixed).map(|fragment| fragment.bytes)
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InstructionFragment {
    pub bytes: Vec<u8>,
    pub fixup: Option<FragmentFixup>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum FragmentFixup {
    /// Replace the four big-endian bytes at this instruction-relative byte
    /// offset with the absolute symbol address plus the two's-complement
    /// addend modulo 2^32. No PC bias.
    Absolute32Be {
        offset: u32,
        symbol: String,
        addend: u32,
    },
    /// A d16(PC) template. The host resolves symbol + addend relative to
    /// the address of the displacement word, checking range or widening
    /// the instruction before use. The template length is provisional.
    PcRelative16Be {
        offset: u32,
        symbol: String,
        addend: i32,
    },
}

/// Like encode_68080_instruction, but allow one symbolic absolute long
/// operand in MOVE.L, MOVEA.L or LEA.
/// A host must apply or record the returned fixup before using the bytes.
pub fn encode_68080_fragment(source: &str) -> Result<InstructionFragment, FragmentError> {
    encode_fragment(source, Mode::Absolute)
}

/// Also allow a symbolic PC-relative source in MOVE.L, MOVEA.L and LEA.
/// The host must provide layout and handle the PC-relative fixup.
pub fn encode_68080_relaxable_fragment(source: &str) -> Result<InstructionFragment, FragmentError> {
    encode_fragment(source, Mode::Relaxable)
}

#[derive(Clone, Copy, PartialEq)]
enum Mode {
    Fixed,
    Absolute,
    Relaxable,
}

fn encode_fragment(source: &str, mode: Mode) -> Result<InstructionFragment, FragmentError> {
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
        || source.trim_start().starts_with('.')
        || !source
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b" \t.,()#+-$_".contains(&b))
    {
        return Err(fragment_error(
            source,
            Need::None,
            "expected one instruction (at most 256 ASCII bytes, no directives, labels, comments or separators)",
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
    let result = encode(&mut line, source, mode);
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

fn encode(
    line: &mut AsmLine<'_>,
    source: &str,
    mode: Mode,
) -> Result<InstructionFragment, FragmentError> {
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
    let bad_addend = |span| {
        error(
            Need::None,
            "expected a signed 32-bit relocation addend",
            Some(span),
        )
    };
    let pc = if mode == Mode::Relaxable {
        pc_reference(mnemonic, &stmt.operands).map_err(bad_addend)?
    } else {
        None
    };
    let external = if mode != Mode::Fixed && pc.is_none() {
        external_operand(mnemonic, &stmt.operands).map_err(bad_addend)?
    } else {
        None
    };
    let mnemonic = if let Some(target) = &pc {
        target.mnemonic
    } else if let Some(operand) = external {
        // Use the same external binding as XREF, so the package and VM
        // supply the bytes, field location and symbol provenance together.
        line.bind_external_symbol(operand.name.to_owned(), operand.name, operand.span)
            .map_err(|_| {
                error(
                    Need::UnresolvedSymbol,
                    "cannot bind external symbol",
                    Some(operand.span),
                )
            })?;
        operand.mnemonic
    } else {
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
        mnemonic
    };
    let model = line
        .current_runtime_model()
        .ok_or_else(|| error(Need::None, "instruction package unavailable", None))?;
    let (mut bytes, effects) = model
        .encode_source_instruction_from_exprs_with_effects(
            line.cpu.as_str(),
            None,
            mnemonic,
            pc.as_ref()
                .map_or(stmt.operands.as_slice(), |p| &p.operands),
            line,
        )
        .map_err(|err| match err {
            vm::runtime_error::RuntimeBridgeError::InstructionDiagnostic(d) => {
                error(Need::None, &d.message, d.span)
            }
            _ => error(Need::None, &err.to_string(), None),
        })?
        .ok_or_else(|| error(Need::None, "invalid instruction operands", None))?;
    if bytes.is_empty() {
        return Err(error(Need::None, "empty instruction", None));
    }
    // Verify that the VM produced the expected field before publishing it.
    let unsupported = || {
        error(
            Need::Fixup,
            "missing or unsupported instruction fixup",
            None,
        )
    };
    if effects.unrepresented_relocation {
        return Err(unsupported());
    }
    if let Some(target) = pc {
        if !effects.output_fixups.is_empty() || !is_pc_word_template(&bytes) {
            return Err(unsupported());
        }
        return Ok(InstructionFragment {
            bytes,
            fixup: Some(FragmentFixup::PcRelative16Be {
                offset: 2,
                symbol: target.symbol,
                addend: target.addend,
            }),
        });
    }
    let fixup = match (external, effects.output_fixups.as_slice()) {
        (None, []) => None,
        (Some(operand), [field])
            if field.kind == vm::fixup_vm::PortableOutputFixupKind::Absolute
                && field.width == 4
                && field.endian == EncodingEndian::Big
                && field.offset == 2
                && field.encoded_addend == operand.addend as u32
                && vm::output_model::external_relocation_symbol(&field.target)
                    == Some(operand.name)
                && bytes.get(field.offset as usize..)
                    == Some(&field.encoded_addend.to_be_bytes()) =>
        {
            // The VM writes the addend in-place. The fragment contract carries
            // it separately so the host applies it exactly once.
            bytes[field.offset as usize..].fill(0);
            Some(FragmentFixup::Absolute32Be {
                offset: field.offset,
                symbol: operand.name.to_owned(),
                addend: field.encoded_addend,
            })
        }
        _ => return Err(unsupported()),
    };
    Ok(InstructionFragment { bytes, fixup })
}
