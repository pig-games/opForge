// SPDX-License-Identifier: GPL-3.0-or-later
//! Origin-free encoding of one instruction. No module, directives, I/O or layout.

use super::*;
use families::fragment::{analyze, prepare, Instruction, Rejection};
pub use families::fragment::{FragmentFixup, InstructionFragment, Mode as FragmentMode};
use vm::fixup_vm::{PortableOutputFixup, PortableOutputFixupKind};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FragmentRequirement {
    None,
    UnresolvedSymbol,
    Layout,
    Fixup,
    /// Host must stop. Never retry with another encoder.
    Internal,
    UnsupportedCpu,
}

#[derive(Debug, Clone)]
pub struct FragmentError {
    pub requirement: FragmentRequirement,
    pub diagnostic: Box<Diagnostic>,
}

/// Encode a single instruction for a registered fragment target. The caller
/// owns placement and must consume the returned field before using its bytes.
pub fn encode_fragment(
    cpu_name: &str,
    mode: FragmentMode,
    source: &str,
) -> Result<InstructionFragment, FragmentError> {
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
        static PACKAGE: Cell<Option<(CpuType, HierarchyExecutionModel)>> = const { Cell::new(None) };
    }
    let registry = families::BUILTIN_REGISTRY.instantiate();
    let mut symbols = SymbolTable::new();
    let cpu = registry
        .resolve_cpu_name(cpu_name)
        .filter(|cpu| families::fragment::supports(*cpu))
        .ok_or_else(|| {
            fragment_error(
                source,
                Need::UnsupportedCpu,
                "unsupported fragment CPU",
                None,
            )
        })?;
    let model = PACKAGE
        .take()
        .filter(|(id, _)| *id == cpu)
        .map(|(_, m)| m)
        .or_else(|| {
            crate::runtime_model::build_execution_model_for_request_with_artifact_path(
                &registry, cpu, None, None,
            )
        });
    let model = model.ok_or_else(|| {
        fragment_error(
            source,
            Need::Internal,
            "instruction package unavailable",
            None,
        )
    })?;
    let mut line = AsmLine::with_cpu_metadata_and_execution_model(
        &mut symbols,
        cpu,
        &registry,
        RootMetadata::default(),
        Some(model),
    );
    line.require_defined_symbols = true;
    line.collect_runtime_traces = false;
    let result = encode(&mut line, source, mode);
    PACKAGE.set(line.opthread_execution_model.take().map(|m| (cpu, m)));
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
        Need::Internal => "asm.fragment.internal",
        Need::UnsupportedCpu => "asm.fragment.cpu",
    };
    let kind = match requirement {
        Need::Internal | Need::UnsupportedCpu => AsmErrorKind::Assembler,
        _ => AsmErrorKind::Instruction,
    };
    let diagnostic = Diagnostic::new(1, Severity::Error, AsmError::new(kind, message, None))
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

fn runtime_error(source: &str, err: vm::runtime_error::RuntimeBridgeError) -> FragmentError {
    use vm::runtime_error::RuntimeBridgeError as Error;
    use FragmentRequirement as Need;
    match err {
        // Older selectors flatten both operand rejections and runtime
        // failures into Resolve. Preserve the diagnostic but fail closed.
        Error::Resolve(message) => {
            let mut error = fragment_error(source, Need::None, &message, None);
            error.diagnostic.error = AsmError::new(AsmErrorKind::Assembler, &message, None);
            error.diagnostic.code = "asm.fragment.resolution".into();
            error
        }
        Error::InstructionDiagnostic(d) => fragment_error(source, Need::None, &d.message, d.span),
        Error::ValueVm(vm::value_vm::ValueVmError::ConstraintViolation { .. }) => {
            fragment_error(source, Need::None, &err.to_string(), None)
        }
        _ => fragment_error(source, Need::Internal, &err.to_string(), None),
    }
}

fn encode(
    line: &mut AsmLine<'_>,
    source: &str,
    mode: FragmentMode,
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
            Rejection::Fixup => error(Need::Fixup, "unsupported instruction fixup", span),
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
                .ok_or_else(|| error(Need::Internal, "instruction package unavailable", None))?;
            if !model
                .supports_mnemonic(line.cpu.as_str(), None, fixed.mnemonic())
                .map_err(|err| error(Need::Internal, &err.to_string(), None))?
            {
                return Err(error(Need::None, "unsupported instruction", None));
            }
            let bytes = fixed
                .encode(line)
                .map_err(|err| error(Need::None, &err.message, err.span))?
                .filter(|bytes| !bytes.is_empty())
                .ok_or_else(|| error(Need::None, "invalid instruction operands", None))?;
            return Ok(InstructionFragment {
                bytes,
                fixup: None,
                widths: 0,
            });
        }
    };
    if plan.defers_target() {
        // Only this validated single target may defer. Use the encoder's
        // first-pass placeholder without assuming a PC or evaluating an addend.
        line.require_defined_symbols = false;
    } else if let Some(operand) = plan.external() {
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
        .ok_or_else(|| error(Need::Internal, "instruction package unavailable", None))?;
    let typed = plan.typed_template(line);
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
            .map_err(|err| runtime_error(source, err))?
            .ok_or_else(|| error(Need::None, "invalid instruction operands", None))?
    };
    if bytes.is_empty() {
        return Err(error(Need::Internal, "empty instruction", None));
    }
    // Verify that the encoder produced the expected field before publishing it.
    let unsupported = || error(Need::Fixup, "unsupported instruction fixup", None);
    if effects.unrepresented_relocation {
        return Err(unsupported());
    }
    let inconsistent = || error(Need::Internal, "inconsistent instruction fixup", None);
    let mut fixup = match (plan.external(), effects.output_fixups.as_slice()) {
        (None, []) => plan.template_fixup(&mut bytes).ok_or_else(inconsistent)?,
        (Some(operand), [field]) => {
            if field.width != 4 {
                return Err(unsupported());
            }
            Some(
                absolute32_be(&mut bytes, field, operand.name, operand.addend)
                    .ok_or_else(inconsistent)?,
            )
        }
        _ => return Err(inconsistent()),
    };
    let widths = plan
        .widths(&bytes, fixup.as_ref())
        .ok_or_else(inconsistent)?;
    if let Some(FragmentFixup::Absolute32Be { symbol, .. }) = &mut fixup {
        if let Some(name) = plan.host_symbol() {
            *symbol = name.to_owned();
        }
    }
    Ok(InstructionFragment {
        bytes,
        fixup,
        widths,
    })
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
    fn internal_failures_are_never_instruction_rejections() {
        use vm::runtime_error::RuntimeBridgeError as Error;
        for failure in [
            Error::ActiveCpuNotSet,
            Error::ValueVm(vm::value_vm::ValueVmError::InvalidProgram(
                "bad program".into(),
            )),
            Error::ValueVm(vm::value_vm::ValueVmError::MissingInput { index: 1 }),
        ] {
            let error = runtime_error("nop", failure);
            assert_eq!(error.requirement, FragmentRequirement::Internal);
            assert_eq!(error.diagnostic.error.kind(), AsmErrorKind::Assembler);
            assert_eq!(error.diagnostic.code, "asm.fragment.internal");
        }
    }

    #[test]
    fn opaque_resolver_errors_cannot_trigger_fallback() {
        let err = runtime_error(
            "nop",
            vm::runtime_error::RuntimeBridgeError::Resolve("selector error".into()),
        );
        assert_eq!(err.diagnostic.error.kind(), AsmErrorKind::Assembler);
    }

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
