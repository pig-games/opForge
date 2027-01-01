// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Motorola 68080 CPU module.

use std::collections::HashMap;

use crate::families::m68k::module::{
    M68KFamilyOperands, M68KOperands, DIALECT_MOTOROLA68K, FAMILY_ID as M68K_FAMILY_ID,
};
use crate::families::m68k::state;
use crate::families::m68k::Operand;
use opcore::parser::Expr;
use registry::cpu::{CpuFamily, CpuType};
use registry::family::{AssemblerContext, EncodeResult};
use registry::registry::{CpuHandlerDyn, CpuModule, FamilyOperandSet, OperandSet};

use super::M68080CpuHandler;

pub struct M68080CpuModule;

pub const CPU_ID: CpuType = CpuType::new("m68080");
const CPU_ALIASES: &[&str] = &["68080", "mc68080"];

fn address_register_number(register: &str) -> Option<u8> {
    if register.eq_ignore_ascii_case("SP") {
        return Some(7);
    }

    register
        .strip_prefix('A')
        .or_else(|| register.strip_prefix('a'))
        .and_then(|suffix| suffix.parse::<u8>().ok())
        .filter(|value| *value <= 7)
}

fn e_register_descriptor(register: &str) -> Option<(u16, u16)> {
    crate::m68080::extended_scalar_bank(register)
}

fn banked_data_register_descriptor(register: &str) -> Option<(u16, u16)> {
    if let Some(value) = register
        .strip_prefix('D')
        .or_else(|| register.strip_prefix('d'))
        .and_then(|suffix| suffix.parse::<u8>().ok())
        .filter(|value| *value <= 7)
    {
        return Some((0, u16::from(value)));
    }

    e_register_descriptor(register)
}

fn perm_register_descriptor(operand: &Operand) -> Option<(u16, u16)> {
    match operand {
        Operand::DataRegister { register, .. } => banked_data_register_descriptor(register),
        Operand::AddressRegister { register, .. } => {
            Some((0, 8 + u16::from(address_register_number(register)?)))
        }
        _ => None,
    }
}

fn emit_word(bytes: &mut Vec<u8>, value: u16) {
    bytes.extend_from_slice(&value.to_be_bytes());
}

fn try_encode_perm_zero_size_bits(
    mnemonic: &str,
    operands: &[Operand],
    ctx: &dyn AssemblerContext,
) -> Option<EncodeResult<Vec<u8>>> {
    if !mnemonic.eq_ignore_ascii_case("PERM") {
        return None;
    }

    let [selector, left, right] = operands else {
        return None;
    };

    let Operand::Immediate { expr, span } = selector else {
        return Some(EncodeResult::error_with_span(
            "PERM first operand must be an immediate selector",
            selector.span(),
        ));
    };

    let selector_value = match ctx.eval_expr(expr) {
        Ok(value) => value,
        Err(err) => return Some(EncodeResult::error_with_span(err, *span)),
    };
    if !(0..=0x0FFF).contains(&selector_value) {
        return Some(EncodeResult::error_with_span(
            format!("PERM selector {selector_value} out of range (0-4095)"),
            *span,
        ));
    }

    let Some((left_bank_bits, left_code)) = perm_register_descriptor(left) else {
        return Some(EncodeResult::error_with_span(
            "PERM left register must be D0-D7 or A0-A7",
            left.span(),
        ));
    };
    let Some((right_bank_bits, right_code)) = perm_register_descriptor(right) else {
        return Some(EncodeResult::error_with_span(
            "PERM right register must be D0-D7 or A0-A7",
            right.span(),
        ));
    };

    let mut bytes = Vec::with_capacity(if left_bank_bits == 0 && right_bank_bits == 0 {
        4
    } else {
        6
    });
    if left_bank_bits != 0 || right_bank_bits != 0 {
        emit_word(
            &mut bytes,
            0x7100 | ((left_bank_bits & 0x3) << 2) | (right_bank_bits & 0x3),
        );
    }
    emit_word(&mut bytes, 0x4CC0 | left_code);
    emit_word(
        &mut bytes,
        (right_code << 12) | (selector_value as u16 & 0x0FFF),
    );
    Some(EncodeResult::ok(bytes))
}

impl CpuModule for M68080CpuModule {
    fn cpu_id(&self) -> CpuType {
        CPU_ID
    }

    fn family_id(&self) -> CpuFamily {
        M68K_FAMILY_ID
    }

    fn cpu_name(&self) -> &'static str {
        CPU_ID.as_str()
    }

    fn cpu_aliases(&self) -> &'static [&'static str] {
        CPU_ALIASES
    }

    fn default_dialect(&self) -> &'static str {
        DIALECT_MOTOROLA68K
    }

    fn register_encodings(&self) -> Vec<package::RegisterEncodingDescriptor> {
        super::package_programs::register_encodings()
    }

    fn register_ids(&self) -> &'static [&'static str] {
        super::package_programs::M68080_REGISTER_IDS
    }

    fn runtime_directive_ids(&self) -> &'static [&'static str] {
        state::RUNTIME_DIRECTIVE_IDS
    }

    fn form_mnemonics(&self) -> Vec<String> {
        let mut forms =
            crate::families::m68k::package_programs::m68010_instruction_form_mnemonics();
        forms.extend(
            crate::families::m68k::package_programs::m68020_instruction_form_mnemonics(false),
        );
        forms.extend(super::package_programs::instruction_form_mnemonics());
        forms
    }

    fn value_programs(
        &self,
    ) -> Result<Vec<package::ValueProgramDescriptor>, package::OpcpuCodecError> {
        let mut programs =
            crate::families::m68k::package_programs::m68020_value_programs(CPU_ID.as_str())?;
        programs.extend(super::package_programs::value_programs()?);
        Ok(programs)
    }

    fn instruction_programs(
        &self,
    ) -> Result<Vec<package::VmProgramDescriptor>, package::OpcpuCodecError> {
        let mut programs =
            crate::families::m68k::package_programs::m68010_instruction_programs(CPU_ID.as_str());
        programs.extend(
            crate::families::m68k::package_programs::m68020_instruction_programs(
                CPU_ID.as_str(),
                false,
            ),
        );
        programs.extend(super::package_programs::instruction_programs());
        Ok(programs)
    }

    fn selector_programs(
        &self,
    ) -> Result<Vec<package::SelectorProgramDescriptor>, package::OpcpuCodecError> {
        let aliases = ["MAAC", "MSAC", "MAAAC", "MASAC", "MSSAC"]
            .into_iter()
            .map(|name| (format!("{name}.L"), name.to_string()))
            .collect::<Vec<_>>();
        Ok(vec![package::SelectorProgramDescriptor {
            owner: types::hierarchy::ScopedOwner::Cpu(CPU_ID.as_str().into()),
            id: "current-mac-long-spelling".into(),
            opcode_version: package::SELECTOR_VM_OPCODE_VERSION_V1,
            priority: 0,
            cpu_allow_list: None,
            program: package::compile_selector_map_program(&aliases)?,
        }])
    }

    fn operand_source_forms(
        &self,
    ) -> Result<Vec<package::OperandSourceFormDescriptor>, package::OpcpuCodecError> {
        let owner = types::hierarchy::ScopedOwner::Cpu(CPU_ID.as_str().into());
        let mut forms = vec![package::OperandSourceFormDescriptor {
            owner: owner.clone(),
            mnemonic: "unpack1632".into(),
            qualifier: package::OperandSourceQualifier::Any,
            operand: 1,
            form: package::OperandSourceForm::OuterSeparatedCall {
                separator: 5,
                callee: ".pair".into(),
            },
        }];
        forms.extend(
            ["MAAC", "MSAC", "MAAAC", "MASAC", "MSSAC"]
                .into_iter()
                .map(|mnemonic| package::OperandSourceFormDescriptor {
                    owner: owner.clone(),
                    mnemonic: mnemonic.into(),
                    qualifier: package::OperandSourceQualifier::Any,
                    operand: 1,
                    form: package::OperandSourceForm::PostfixDirectionCall {
                        callee: ".direction".into(),
                    },
                }),
        );
        forms.extend(["muls", "mulu"].into_iter().map(|mnemonic| {
            package::OperandSourceFormDescriptor {
                owner: owner.clone(),
                mnemonic: mnemonic.into(),
                qualifier: package::OperandSourceQualifier::Any,
                operand: 1,
                form: package::OperandSourceForm::OuterSeparatedCall {
                    separator: 5,
                    callee: ".pair".into(),
                },
            }
        }));
        Ok(forms)
    }

    fn mode_selectors(
        &self,
    ) -> Result<Vec<package::ModeSelectorDescriptor>, package::OpcpuCodecError> {
        let mut selectors =
            crate::families::m68k::package_programs::m68010_mode_selectors(CPU_ID.as_str());
        selectors.extend(
            crate::families::m68k::package_programs::m68020_mode_selectors(CPU_ID.as_str(), false),
        );
        // A replaced mnemonic must not silently fall back to an inherited F2
        // encoder. One CPU-owned shape rejection below covers each retired
        // form; do not retain a separate reject for every old EA spelling.
        selectors.retain(|selector| !super::superseded_fpu_form(&selector.mnemonic));
        // The classic FDBNE row accepts odd displacements. The 68080
        // counter plans check bit 0 for every predicate and both widths.
        selectors.retain(|selector| !matches!(selector.mnemonic.as_str(), "FSAVE" | "FDBNE"));
        // The current decoder owns all long arithmetic encodings. Never
        // fall back to a classic pair encoding for unconfirmed forms.
        selectors.retain(|selector| {
            !matches!(
                selector.mnemonic.as_str(),
                "MULU.L" | "MULS.L" | "DIVU.L" | "DIVS.L" | "DIVUL.L" | "DIVSL.L"
            )
        });

        selectors.push(package::ModeSelectorDescriptor {
            owner: types::hierarchy::ScopedOwner::Cpu(CPU_ID.as_str().into()),
            mnemonic: "FSAVE".into(),
            shape_key: "direct|register|immediate".into(),
            mode_key: "semantic".into(),
            operand_plan: format!(
                "{}{}{}literal:0",
                package::MODE_SELECTOR_PLAN_SEMANTIC_REJECT_PREFIX,
                super::package_programs::DIAG_RETIRED_FSAVE,
                package::MODE_SELECTOR_PLAN_INPUT_SEPARATOR
            ),
            priority: 0,
            unstable_widen: false,
            width_rank: 0,
        });
        selectors.extend(super::package_programs::mode_selectors());
        // The structural diagnostic lane runs only after a normal encoding
        // has failed. Thus valid FC forms retain their encoding, while old
        // F2 shapes fail without invoking a family/CPU fallback callback.
        let mut retired = std::collections::BTreeSet::new();
        for mnemonic in self.form_mnemonics() {
            if super::superseded_fpu_form(&mnemonic) {
                retired.insert(mnemonic);
            }
        }
        for base in [
            "FMOVE", "FMOVEM", "FLOADI", "FSTOREI", "FMOVERZ", "FMOVEURZ", "FADD", "FSUB", "FMUL",
            "FDIV", "FSQRT", "FNEG", "FABS", "FCMP", "FTST", "FINT", "FINTRZ",
        ] {
            for suffix in ["B", "W", "L", "S", "D", "X", "P"] {
                retired.insert(format!("{base}.{suffix}"));
            }
        }
        let reject =
            |mnemonic: String, shape: &str, inputs: &str| package::ModeSelectorDescriptor {
                owner: types::hierarchy::ScopedOwner::Cpu(CPU_ID.as_str().into()),
                mnemonic,
                shape_key: shape.into(),
                mode_key: "semantic".into(),
                operand_plan: format!(
                    "{}{}{}{}",
                    package::MODE_SELECTOR_PLAN_SEMANTIC_REJECT_PREFIX,
                    super::package_programs::DIAG_RETIRED_FPU,
                    package::MODE_SELECTOR_PLAN_INPUT_SEPARATOR,
                    inputs
                ),
                priority: 0,
                unstable_widen: false,
                width_rank: 0,
            };
        // Canonical package-only callers do not enter the source diagnostic
        // fallback. For wholly retired forms, reject their old operand shapes
        // directly, without interpreting a memory expression as a scalar.
        let two =
            "register_register|register_direct|direct_register|direct_direct|immediate_register";
        let three = "register_register_register|direct_register_register|immediate_register_register|direct_direct_direct";
        for mnemonic in retired {
            let (base, suffix) = mnemonic.split_once('.').unwrap_or((&mnemonic, ""));
            let arithmetic = super::DIRECT_FPU_OPCODES
                .iter()
                .any(|&(name, _)| name == base);
            let unary = super::CURRENT_FPU_UNARY_SUBOPS
                .iter()
                .any(|&(name, _)| name == base);
            let current_suffix = suffix.is_empty() || matches!(suffix, "L" | "S" | "D");
            let shape = if (arithmetic || unary) && current_suffix {
                if arithmetic {
                    Some(two.to_string())
                } else if base != "FTST" {
                    Some(format!("register|{three}"))
                } else {
                    None
                }
            } else {
                // No current form with this spelling: reject canonical
                // operand shapes without requiring the obsolete EA grammar.
                Some(format!("register|direct|immediate|{two}|{three}"))
            };
            if let Some(shape) = shape {
                selectors.push(reject(mnemonic.clone(), &shape, "literal:0"));
            }
            selectors.push(reject(
                mnemonic,
                package::MODE_SELECTOR_DIAGNOSTIC_SHAPE,
                "operands_not0",
            ));
        }
        for mnemonic in ["FSCALE", "FREM"] {
            selectors.push(reject(mnemonic.into(), three, "literal:0"));
            selectors.push(reject(
                mnemonic.into(),
                package::MODE_SELECTOR_DIAGNOSTIC_SHAPE,
                "operands3",
            ));
        }
        Ok(selectors)
    }

    fn diagnostics(&self) -> Vec<package::DiagnosticDescriptor> {
        super::package_programs::diagnostics()
    }

    fn operand_record_programs(
        &self,
    ) -> Result<Vec<package::OperandRecordProgramDescriptor>, package::OpcpuCodecError> {
        super::package_programs::operand_record_programs()
    }

    fn handler(&self) -> Box<dyn CpuHandlerDyn> {
        Box::new(M68080CpuHandler::new())
    }
}

impl CpuHandlerDyn for M68080CpuHandler {
    fn cpu_id(&self) -> CpuType {
        CPU_ID
    }

    fn family_id(&self) -> CpuFamily {
        M68K_FAMILY_ID
    }

    fn resolve_operands(
        &self,
        mnemonic: &str,
        family_operands: &dyn FamilyOperandSet,
        ctx: &dyn AssemblerContext,
    ) -> Result<Box<dyn OperandSet>, String> {
        let m68k_operands = family_operands
            .as_any()
            .downcast_ref::<M68KFamilyOperands>()
            .ok_or_else(|| "expected Motorola 68000 family operands".to_string())?;
        self.resolve_m68k_operands(mnemonic, &m68k_operands.0, ctx)
            .map(|ops| Box::new(M68KOperands(ops)) as Box<dyn OperandSet>)
    }

    fn encode_instruction(
        &self,
        mnemonic: &str,
        operands: &dyn OperandSet,
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        let m68k_operands = match operands.as_any().downcast_ref::<M68KOperands>() {
            Some(ops) => ops,
            None => return EncodeResult::error("expected Motorola 68000 operands"),
        };
        if super::retired_ammx_name(mnemonic) {
            return EncodeResult::error(
                "legacy 64-bit AMMX form is not supported on the current m68080 target",
            );
        }
        if let Some(result) = try_encode_perm_zero_size_bits(mnemonic, &m68k_operands.0, ctx) {
            return result;
        }
        M68080CpuHandler::encode_m68k_instruction(self, mnemonic, &m68k_operands.0, ctx)
    }

    fn supports_mnemonic(&self, mnemonic: &str) -> bool {
        self.supports_m68k_mnemonic(mnemonic)
    }

    fn max_program_address(&self) -> u32 {
        0xFFFF_FFFF
    }

    fn native_word_size_bytes(&self) -> u32 {
        2
    }

    fn is_little_endian(&self) -> bool {
        false
    }

    fn runtime_state_defaults(&self) -> HashMap<String, u32> {
        state::initial_runtime_state(CPU_ID)
    }

    fn apply_runtime_directive(
        &self,
        directive: &str,
        operands: &[Expr],
        ctx: &dyn AssemblerContext,
        state_flags: &mut HashMap<String, u32>,
    ) -> Result<bool, String> {
        state::apply_runtime_directive(directive, operands, CPU_ID, ctx, state_flags)
    }
}
