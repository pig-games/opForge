// SPDX-License-Identifier: GPL-3.0-or-later
//! Origin-free encoding of one instruction. No module, directives, I/O or layout.

use super::*;
use families::m68k::fragment::{
    analyze, is_extension_aligned, prepare, BranchField, Instruction, Mode, Reference, Rejection,
};
use vm::fixup_vm::{PortableOutputFixup, PortableOutputFixupKind};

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
    /// An automatically sized relative branch. The provisional big-endian
    /// word at offset is relative to that address. The host must select a
    /// legal branch form and check the final signed displacement.
    BranchBe {
        offset: u32,
        symbol: String,
        addend: i32,
    },
    /// A provisional word branch that may grow to a long displacement.
    WordLongBranchBe {
        offset: u32,
        symbol: String,
        addend: i32,
    },
    /// Fixed signed field from offset to end. PC is at offset, or 2 for a byte.
    /// A byte displacement cannot be zero or minus one.
    FixedBranchBe {
        offset: u32,
        symbol: String,
        addend: i32,
    },
    /// An aligned signed word at offset. The host may expand a distant loop.
    CounterBranchBe {
        offset: u32,
        symbol: String,
        addend: i32,
    },
    /// An aligned signed word at offset. Preserve bit zero as the counter width.
    FixedCounterBe {
        offset: u32,
        symbol: String,
        addend: i32,
    },
}

/// Like encode_68080_instruction, but allow one symbolic operand with a
/// package-proven absolute long field at an instruction-relative offset.
/// A host must apply or record the returned fixup before using the bytes.
pub fn encode_68080_fragment(source: &str) -> Result<InstructionFragment, FragmentError> {
    encode_fragment(source, Mode::Absolute)
}

/// Also allow one symbolic d16(PC) effective address or a symbolic
/// control transfer. The host owns layout, range checks and relaxation. Preserve
/// any fixed words around an effective address when widening it.
pub fn encode_68080_relaxable_fragment(source: &str) -> Result<InstructionFragment, FragmentError> {
    encode_fragment(source, Mode::Relaxable)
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
        || !source.bytes().all(|b| {
            b.is_ascii_alphanumeric()
                || b" \t.,()[]#+-$_:/".contains(&b)
                || (b == b'*' && source.contains('('))
        })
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
    let input = prepare(format!(" {source}"), mode);
    let parsed = line
        .parse_runtime_line(&input.line, 1, None)
        .map_err(|e| error(Need::None, &e.message, Some(e.span)))?;
    let LineAst::Statement(stmt) = &parsed.ast else {
        return Err(error(Need::None, "expected one instruction", None));
    };
    let mnemonic = stmt
        .mnemonic
        .as_deref()
        .filter(|_| stmt.label.is_none())
        .ok_or_else(|| error(Need::None, "expected an instruction without a label", None))?;
    let instruction =
        analyze(&input, mnemonic, &stmt.operands).map_err(|(reason, span)| match reason {
            Rejection::Symbol => error(
                Need::UnresolvedSymbol,
                "unresolved symbol in instruction fragment",
                span,
            ),
            Rejection::Layout => error(Need::Layout, "instruction requires section layout", span),
            Rejection::Addend => error(
                Need::None,
                "expected a signed 32-bit relocation addend",
                span,
            ),
            Rejection::Unsupported => {
                error(Need::None, "unsupported instruction or operand form", span)
            }
        })?;
    let plan = match instruction {
        Instruction::Package(plan) => plan,
        Instruction::Family(fixed) => {
            let model = line
                .current_runtime_model()
                .ok_or_else(|| error(Need::None, "instruction package unavailable", None))?;
            if !model
                .supports_mnemonic(line.cpu.as_str(), None, fixed.mnemonic())
                .map_err(|err| error(Need::None, &err.to_string(), None))?
            {
                return Err(error(Need::None, "unsupported instruction", None));
            }
            let bytes = fixed
                .encode(line)
                .map_err(|err| error(Need::None, &err.message, err.span))?
                .filter(|bytes| !bytes.is_empty())
                .ok_or_else(|| error(Need::None, "invalid instruction operands", None))?;
            return Ok(InstructionFragment { bytes, fixup: None });
        }
    };
    if let Reference::Branch(..) = plan.reference {
        // Only this validated single target may defer. Use the encoder's
        // first-pass placeholder without assuming a PC or evaluating an addend.
        line.require_defined_symbols = false;
    } else if let Reference::Absolute(operand) = plan.reference {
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
    }
    let model = line
        .current_runtime_model()
        .ok_or_else(|| error(Need::None, "instruction package unavailable", None))?;
    let typed = match plan.reference {
        Reference::Branch(_, branch) => branch.typed_template(&plan.mnemonic, &plan.operands, line),
        _ => None,
    };
    let (mut bytes, effects) = if let Some(result) = typed {
        let bytes = result
            .map_err(|err| error(Need::None, &err.message, err.span))?
            .ok_or_else(|| error(Need::None, "invalid branch operands", None))?;
        (bytes, Default::default())
    } else {
        model
            .encode_source_instruction_from_exprs_with_effects(
                line.cpu.as_str(),
                None,
                &plan.mnemonic,
                &plan.operands,
                line,
            )
            .map_err(|err| match err {
                vm::runtime_error::RuntimeBridgeError::InstructionDiagnostic(d) => {
                    error(Need::None, &d.message, d.span)
                }
                _ => error(Need::None, &err.to_string(), None),
            })?
            .ok_or_else(|| error(Need::None, "invalid instruction operands", None))?
    };
    if bytes.is_empty() {
        return Err(error(Need::None, "empty instruction", None));
    }
    // Verify that the encoder produced the expected field before publishing it.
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
    let fixup = match (plan.reference, effects.output_fixups.as_slice()) {
        (Reference::Fixed, []) => None,
        (Reference::Branch(target, branch), []) => {
            let (field, offset) = branch.field(&mut bytes).ok_or_else(unsupported)?;
            let symbol = target.name.to_owned();
            let addend = target.addend;
            Some(match field {
                BranchField::ByteWordLong => FragmentFixup::BranchBe {
                    offset,
                    symbol,
                    addend,
                },
                BranchField::WordLong => FragmentFixup::WordLongBranchBe {
                    offset,
                    symbol,
                    addend,
                },
                BranchField::Fixed => FragmentFixup::FixedBranchBe {
                    offset,
                    symbol,
                    addend,
                },
                BranchField::RelaxableCounter => FragmentFixup::CounterBranchBe {
                    offset,
                    symbol,
                    addend,
                },
                BranchField::FixedCounter => FragmentFixup::FixedCounterBe {
                    offset,
                    symbol,
                    addend,
                },
            })
        }
        (Reference::PcRelative(target, layout), []) => Some(FragmentFixup::PcRelative16Be {
            offset: layout.pc_word_offset(&bytes).ok_or_else(unsupported)?,
            symbol: target.name.to_owned(),
            addend: target.addend,
        }),
        (Reference::Absolute(operand), [field])
            if is_extension_aligned(field.offset, bytes.len()) =>
        {
            Some(
                absolute32_be(&mut bytes, field, operand.name, operand.addend)
                    .ok_or_else(unsupported)?,
            )
        }
        _ => return Err(unsupported()),
    };
    Ok(InstructionFragment { bytes, fixup })
}

/// Verify provenance and bounds before converting an in-place VM addend
/// into a separate host addend. Preserve all bytes outside the field.
fn absolute32_be(
    bytes: &mut [u8],
    field: &PortableOutputFixup,
    symbol: &str,
    addend: i32,
) -> Option<FragmentFixup> {
    if field.kind != PortableOutputFixupKind::Absolute
        || field.width != 4
        || field.endian != EncodingEndian::Big
        || field.encoded_addend != addend as u32
        || vm::output_model::external_relocation_symbol(&field.target) != Some(symbol)
    {
        return None;
    }
    let start = usize::try_from(field.offset).ok()?;
    let slot = bytes.get_mut(start..start.checked_add(4)?)?;
    if slot != addend.to_be_bytes() {
        return None;
    }
    slot.fill(0);
    Some(FragmentFixup::Absolute32Be {
        offset: field.offset,
        symbol: symbol.to_owned(),
        addend: field.encoded_addend,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn absolute_field_verification_is_bounded_and_preserves_surrounding_data() {
        let field = PortableOutputFixup {
            offset: 6,
            width: 4,
            kind: PortableOutputFixupKind::Absolute,
            endian: EncodingEndian::Big,
            target: vm::output_model::external_relocation_base("Data"),
            encoded_addend: (-4_i32) as u32,
        };
        let input = [1, 2, 3, 4, 5, 6, 0xff, 0xff, 0xff, 0xfc, 7, 8];
        let mut bytes = input;
        assert_eq!(
            absolute32_be(&mut bytes, &field, "Data", -4),
            Some(FragmentFixup::Absolute32Be {
                offset: 6,
                symbol: "Data".into(),
                addend: 0xffff_fffc,
            })
        );
        assert_eq!(bytes, [1, 2, 3, 4, 5, 6, 0, 0, 0, 0, 7, 8]);

        for invalid in [
            PortableOutputFixup {
                width: 2,
                ..field.clone()
            },
            PortableOutputFixup {
                endian: EncodingEndian::Little,
                ..field.clone()
            },
            PortableOutputFixup {
                target: "Data".into(),
                ..field.clone()
            },
            PortableOutputFixup {
                target: vm::output_model::external_relocation_base("data"),
                ..field.clone()
            },
            PortableOutputFixup {
                encoded_addend: 4,
                ..field.clone()
            },
            PortableOutputFixup {
                offset: 4,
                ..field.clone()
            },
            PortableOutputFixup {
                offset: 10,
                ..field.clone()
            },
            PortableOutputFixup {
                offset: u32::MAX,
                ..field
            },
        ] {
            let mut bytes = input;
            assert_eq!(absolute32_be(&mut bytes, &invalid, "Data", -4), None);
            assert_eq!(bytes, input);
        }
    }
}
