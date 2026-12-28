// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Motorola 68080 CPU handler implementation.

use crate::families::m68k::state;
use crate::families::m68k::{
    deferred_fpu_message_for_cpu, operand::ControlRegisterKind, parse_fpu_mnemonic,
    parse_m68010_mnemonic, parse_m68080_mnemonic, parse_mnemonic, validate_fpu_target_for_cpu,
    EffectiveAddressKind, M68010MnemonicKind, M68080MnemonicKind, M68KFamilyHandler, MnemonicKind,
    OperationSize,
};
use crate::m68020::M68020CpuHandler;
use crate::m68040::M68040CpuHandler;
use opcore::parser::{BinaryOp, Expr};
use opcore::tokenizer::Span;
use registry::family::{AssemblerContext, CpuHandler, EncodeResult};

use crate::families::m68k::Operand;

use super::{
    development_move16_form, DevelopmentMove16, DIRECT_FPU_OPCODES, DIRECT_FPU_SIZES,
    INDIRECT_EA_MODE, MOVE16_COUNT_SHIFT, MOVE2_EXTENSION_OPCODE, MOVE2_STORE_BIT,
    MOVEH_EXTENSION_OPCODE, TEXTURE_COORDINATE_WORD, TEXTURE_LOAD_OPCODE, TEXTURE_OPCODE_WORD,
    TEXTURE_STORE_OPCODE,
};

#[derive(Clone, Copy)]
struct ScalarTransferForm {
    mnemonic: &'static str,
    size: crate::families::m68k::OperationSize,
    selector: u16,
    memory_only: bool,
}

struct EncodedAmmxVea {
    a_bit: u16,
    ea_bits: u16,
    extension: Vec<u8>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum TexSourceKind {
    Nested,
    ExternalScale,
    ScaledInside,
    Flat,
}

#[derive(Clone, Copy, Debug)]
struct ParsedTexSource {
    base: u8,
    v: u8,
    u: u8,
    modifier: Option<u8>,
    kind: TexSourceKind,
    span: Span,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum TexVariant {
    Tex8x512,
    Tex16x256,
    Tex24x64,
    TexByte,
}

#[derive(Debug)]
pub struct M68080CpuHandler {
    base: M68040CpuHandler,
    fpu_core: M68020CpuHandler,
}

impl Default for M68080CpuHandler {
    fn default() -> Self {
        Self::new()
    }
}

type IntegerBankedPair = ((u16, u16), (u16, u16));

impl M68080CpuHandler {
    const APOLLO_AMMX_SELECTOR: u16 = 0b111;
    const LEGAL_FPU_TARGETS: [u32; 1] = [4];

    pub fn new() -> Self {
        Self {
            base: M68040CpuHandler::new(),
            fpu_core: M68020CpuHandler::new(),
        }
    }

    pub fn supports_m68k_mnemonic(&self, mnemonic: &str) -> bool {
        development_move16_form(mnemonic).is_some()
            || parse_m68080_mnemonic(mnemonic).is_some()
            || self.base.supports_mnemonic(mnemonic)
    }

    pub fn resolve_m68k_operands(
        &self,
        mnemonic: &str,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> Result<Vec<Operand>, String> {
        self.base.resolve_operands(mnemonic, operands, ctx)
    }

    pub fn encode_m68k_instruction(
        &self,
        mnemonic: &str,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        if super::unavailable_current_integer(mnemonic) {
            return EncodeResult::error("instruction is not part of the current m68080 decoder");
        }
        if super::retired_ammx_name(mnemonic) {
            return EncodeResult::error(
                "legacy 64-bit AMMX form is not supported on the current m68080 target",
            );
        }
        if let Some(form) = development_move16_form(mnemonic) {
            return Self::encode_development_move16(form, operands);
        }

        if let Some(parsed) = parse_fpu_mnemonic(mnemonic) {
            if parsed.has_unknown_size_suffix {
                return EncodeResult::error(format!(
                    "unsupported size suffix for {}",
                    parsed.display_name
                ));
            }

            let target_name = match self.validate_fpu_target(&parsed.display_name, ctx) {
                Ok(target_name) => target_name,
                Err(err) => return err,
            };

            return self.encode_68080_fpu_instruction(
                mnemonic,
                operands,
                ctx,
                &parsed.display_name,
                target_name,
            );
        }

        if let Some(parsed) = parse_m68080_mnemonic(mnemonic) {
            match parsed.kind {
                M68080MnemonicKind::CurrentVectorUnary => {
                    return self.encode_current_vector_unary(mnemonic, operands, ctx)
                }
                M68080MnemonicKind::CurrentVectorMemory => {
                    return self.encode_current_vector_memory(mnemonic, operands, ctx)
                }
                M68080MnemonicKind::CurrentVmove => {
                    let Some(form) = super::current_vmove_form(mnemonic) else {
                        return EncodeResult::error(
                            "VMOVE form is not supported on the current m68080 target",
                        );
                    };
                    return self.encode_current_vmove(form, operands, ctx);
                }
                M68080MnemonicKind::CurrentMultiple => {
                    return self.encode_current_multiple(mnemonic, operands, ctx);
                }
                M68080MnemonicKind::CurrentVectorThree => {
                    return self.encode_current_vector_three(mnemonic, operands, ctx)
                }
                M68080MnemonicKind::Addiw => {
                    if parsed.size != Some(crate::families::m68k::OperationSize::Long) {
                        return EncodeResult::error("ADDIW requires .L size on m68080");
                    }
                    return self.encode_addiw(operands, ctx);
                }
                M68080MnemonicKind::Cmpiw => {
                    if parsed.size != Some(crate::families::m68k::OperationSize::Long) {
                        return EncodeResult::error("CMPIW requires .L size on m68080");
                    }
                    return self.encode_cmpiw(operands, ctx);
                }
                M68080MnemonicKind::CurrentMac => {
                    return self.encode_current_mac(
                        &parsed.display_name,
                        parsed.size,
                        operands,
                        ctx,
                    );
                }
                M68080MnemonicKind::ClearBlock => {
                    return self.encode_clear_block(mnemonic, operands, ctx);
                }
                M68080MnemonicKind::Clrq
                | M68080MnemonicKind::Movz2
                | M68080MnemonicKind::Touch => {
                    return EncodeResult::error(
                        "instruction is not part of the current m68080 decoder",
                    );
                }
                M68080MnemonicKind::Move2 => {
                    return self.encode_move2(parsed.size, operands, ctx);
                }
                M68080MnemonicKind::Movex => {
                    return self.encode_movex(parsed.size, operands, ctx);
                }
                M68080MnemonicKind::Moveh => {
                    return self.encode_moveh(parsed.size, operands, ctx);
                }
                M68080MnemonicKind::Moviw => {
                    if parsed.size != Some(crate::families::m68k::OperationSize::Long) {
                        return EncodeResult::error("MOVIW requires .L size on m68080");
                    }
                    return self.encode_moviw(operands, ctx);
                }
                M68080MnemonicKind::Mov3q => {
                    if !self.apollo_mode_enabled(ctx) {
                        return EncodeResult::error(
                            "MOV3Q is Apollo-gated on m68080; enable .apollo on",
                        );
                    }
                    return self.encode_mov3q(operands, ctx);
                }
                M68080MnemonicKind::Movs => {
                    return self.encode_movs(false, parsed.size, operands, ctx);
                }
                M68080MnemonicKind::Movz => {
                    return self.encode_movs(true, parsed.size, operands, ctx);
                }
                M68080MnemonicKind::Extub => {
                    return self.encode_extu("EXTUB", 0x4BC0, parsed.size, operands);
                }
                M68080MnemonicKind::Extuw => {
                    return self.encode_extu("EXTUW", 0x4DC0, parsed.size, operands);
                }
                M68080MnemonicKind::Perm => {
                    return self.encode_perm(parsed.size, operands, ctx);
                }
                M68080MnemonicKind::Load
                | M68080MnemonicKind::Loadi
                | M68080MnemonicKind::Store
                | M68080MnemonicKind::Storei
                | M68080MnemonicKind::Storec
                | M68080MnemonicKind::Storeilm
                | M68080MnemonicKind::Padd
                | M68080MnemonicKind::Paddb
                | M68080MnemonicKind::Paddw
                | M68080MnemonicKind::Paddusb
                | M68080MnemonicKind::Paddusw
                | M68080MnemonicKind::Psub
                | M68080MnemonicKind::Psubb
                | M68080MnemonicKind::Psubw
                | M68080MnemonicKind::Psubusb
                | M68080MnemonicKind::Psubusw
                | M68080MnemonicKind::Pavgb
                | M68080MnemonicKind::Pmaxsb
                | M68080MnemonicKind::Pmaxub
                | M68080MnemonicKind::Pmaxsw
                | M68080MnemonicKind::Pmaxuw
                | M68080MnemonicKind::Pminsb
                | M68080MnemonicKind::Pminub
                | M68080MnemonicKind::Pminsw
                | M68080MnemonicKind::Pminuw
                | M68080MnemonicKind::Lslq
                | M68080MnemonicKind::Lsrq
                | M68080MnemonicKind::Bflyb
                | M68080MnemonicKind::Bflyw => {
                    return EncodeResult::error(
                        "legacy 64-bit AMMX form is not supported on the current m68080 target",
                    );
                }
                M68080MnemonicKind::C2p => {
                    if operands.len() == 3 {
                        return self.encode_current_vector_three(mnemonic, operands, ctx);
                    }
                    return EncodeResult::error("current C2P requires three vector operands");
                }
                M68080MnemonicKind::Minterm
                | M68080MnemonicKind::Transhi
                | M68080MnemonicKind::Translo
                | M68080MnemonicKind::Storem
                | M68080MnemonicKind::Storem3
                | M68080MnemonicKind::Storem3Raw => {
                    return EncodeResult::error(
                        "legacy 64-bit AMMX form is not supported on the current m68080 target",
                    );
                }
                M68080MnemonicKind::Tex if mnemonic.eq_ignore_ascii_case("TEX") => {
                    return Self::encode_variable_texture(operands, false);
                }
                M68080MnemonicKind::Tex => {
                    return self.encode_tex(mnemonic, parsed.size, operands, ctx);
                }
                M68080MnemonicKind::Rex => {
                    if !mnemonic.eq_ignore_ascii_case("REX") {
                        return EncodeResult::error("REX does not accept a size suffix on m68080");
                    }
                    return Self::encode_variable_texture(operands, true);
                }
                M68080MnemonicKind::Pmul88
                | M68080MnemonicKind::Pmulh
                | M68080MnemonicKind::Pmull
                | M68080MnemonicKind::Pmula
                | M68080MnemonicKind::Pand
                | M68080MnemonicKind::Pandn
                | M68080MnemonicKind::Por
                | M68080MnemonicKind::Peor => {
                    return EncodeResult::error(
                        "legacy 64-bit AMMX form is not supported on the current m68080 target",
                    );
                }
                M68080MnemonicKind::Bsel => {
                    if operands
                        .iter()
                        .any(|o| matches!(o, Operand::VectorRegister { .. }))
                    {
                        return self.encode_current_vector_three(mnemonic, operands, ctx);
                    }
                    return EncodeResult::error("current BSEL requires vector operands");
                }
                M68080MnemonicKind::Pcmpeqb
                | M68080MnemonicKind::Pcmphib
                | M68080MnemonicKind::Pcmpgeb
                | M68080MnemonicKind::Pcmpgtb
                | M68080MnemonicKind::Pcmpeqw
                | M68080MnemonicKind::Pcmphiw
                | M68080MnemonicKind::Pcmpgew
                | M68080MnemonicKind::Pcmpgtw
                | M68080MnemonicKind::Pack3216 => {
                    return EncodeResult::error(
                        "legacy 64-bit AMMX form is not supported on the current m68080 target",
                    );
                }
                M68080MnemonicKind::Packuswb => {
                    if operands
                        .iter()
                        .any(|o| matches!(o, Operand::VectorRegister { .. }))
                    {
                        return self.encode_current_vector_memory(mnemonic, operands, ctx);
                    }
                    return EncodeResult::error(
                        "current PACKUSWB requires vector registers and memory",
                    );
                }
                M68080MnemonicKind::Unpack1632 | M68080MnemonicKind::Vperm => {
                    return EncodeResult::error(
                        "legacy 64-bit AMMX form is not supported on the current m68080 target",
                    );
                }
            }
        }

        if let Some(result) = self.try_encode_extended_short_branch(mnemonic, operands, ctx) {
            return result;
        }

        if let Some(parsed) = parse_m68010_mnemonic(mnemonic) {
            if parsed.has_unknown_size_suffix {
                return EncodeResult::error(format!(
                    "unsupported size suffix for {}",
                    parsed.display_name
                ));
            }

            if matches!(parsed.kind, M68010MnemonicKind::Movec) {
                return self.encode_movec_68080(operands, parsed.size.is_some());
            }
        }

        self.base.encode_instruction(mnemonic, operands, ctx)
    }

    fn validate_fpu_target(
        &self,
        display_name: &str,
        ctx: &dyn AssemblerContext,
    ) -> Result<&'static str, EncodeResult<Vec<u8>>> {
        validate_fpu_target_for_cpu(
            display_name,
            ctx,
            "m68080",
            &Self::LEGAL_FPU_TARGETS,
            "68080",
        )
    }

    fn deferred_fpu_message(&self, display_name: &str, target_name: &str) -> EncodeResult<Vec<u8>> {
        deferred_fpu_message_for_cpu(display_name, target_name, "m68080")
    }

    fn current_fpu_register_code(operand: &Operand) -> Option<u16> {
        let Operand::FpuDataRegister { register, .. } = operand else {
            return None;
        };
        if !register.to_ascii_uppercase().starts_with("FP") {
            return None;
        }
        let code = register
            .to_ascii_uppercase()
            .strip_prefix("FP")?
            .parse::<u16>()
            .ok()?;
        (code < 32).then_some(code)
    }

    fn encode_current_fpu_ea(
        &self,
        operand: &Operand,
        size: u16,
        store: bool,
        ctx: &dyn AssemblerContext,
    ) -> Result<EncodedAmmxVea, EncodeResult<Vec<u8>>> {
        if store
            && matches!(
                operand,
                Operand::Immediate { .. }
                    | Operand::PcDisplacement { .. }
                    | Operand::PcIndexed { .. }
            )
        {
            return Err(EncodeResult::error(
                "FSTORE requires a writable effective address",
            ));
        }
        if let Operand::Immediate { expr, .. } = operand {
            let value = M68KFamilyHandler::eval_expr(expr, ctx)
                .map_err(|err| EncodeResult::error_with_span(err, operand.span()))?;
            let extension = match size {
                0 => u32::try_from(value)
                    .or_else(|_| i32::try_from(value).map(|v| v as u32))
                    .map_err(|_| EncodeResult::error("FPU long immediate out of 32-bit range"))?
                    .to_be_bytes()
                    .to_vec(),
                1 => (value as f32).to_be_bytes().to_vec(),
                2 => (value as f64).to_be_bytes().to_vec(),
                _ => unreachable!(),
            };
            return Ok(EncodedAmmxVea {
                a_bit: 0,
                ea_bits: 0x3c,
                extension,
            });
        }
        let vea = self.encode_ammx_vea(operand, "FPU effective address", ctx)?;
        if vea.a_bit != 0
            || (matches!(operand, Operand::DataRegister { .. }) && (size == 2 || vea.ea_bits > 7))
        {
            return Err(EncodeResult::error(
                "current FPU format requires ordinary address modes and D0-D7 for .L/.S",
            ));
        }
        Ok(vea)
    }

    fn encode_current_fpu_multiple(
        &self,
        mnemonic: &str,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> Option<EncodeResult<Vec<u8>>> {
        let upper = mnemonic.to_ascii_uppercase();
        let (base, suffix) = upper.rsplit_once('.').unwrap_or((&upper, ""));
        let store = match base {
            "FLOADM" => false,
            "FSTOREM" => true,
            _ => return None,
        };
        if suffix != "D" {
            return Some(EncodeResult::error("FLOADM/FSTOREM require .D"));
        }
        let [first, second, third] = operands else {
            return Some(EncodeResult::error(
                "FLOADM/FSTOREM require EA, FP start register and immediate repeat",
            ));
        };
        let (ea, fp, repeat) = if store {
            (third, first, second)
        } else {
            (first, second, third)
        };
        let Some(code) = Self::current_fpu_register_code(fp) else {
            return Some(EncodeResult::error("FLOADM/FSTOREM require FP0-FP31"));
        };
        let Operand::Immediate { expr, .. } = repeat else {
            return Some(EncodeResult::error(
                "FLOADM/FSTOREM require an immediate repeat field 0-31",
            ));
        };
        let count = match M68KFamilyHandler::eval_expr(expr, ctx) {
            Ok(value) if (0..=31).contains(&value) => value as u16,
            _ => {
                return Some(EncodeResult::error(
                    "FLOADM/FSTOREM repeat must be 0-31 (1-32 registers)",
                ))
            }
        };
        if !matches!(
            ea,
            Operand::AddressIndirect { .. }
                | Operand::AddressPostincrement { .. }
                | Operand::AddressPredecrement { .. }
        ) {
            return Some(EncodeResult::error(
                "FLOADM/FSTOREM currently require an ordinary indirect memory operand",
            ));
        }
        let vea = match self.encode_current_fpu_ea(ea, 2, store, ctx) {
            Ok(vea) => vea,
            Err(err) => return Some(err),
        };
        let mut bytes = Vec::new();
        let word = ((code & 15) << 12) | ((count & 15) << 8) | if store { 0x46 } else { 0x45 };
        Self::emit_apollo_two_word_instruction(
            &mut bytes,
            6,
            (0, code >> 4, count >> 4),
            vea.ea_bits,
            word,
            &vea.extension,
        );
        Some(EncodeResult::ok(bytes))
    }

    fn encode_current_fpu_unary(
        &self,
        mnemonic: &str,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> Option<EncodeResult<Vec<u8>>> {
        let upper = mnemonic.to_ascii_uppercase();
        let (base, suffix) = upper.rsplit_once('.').unwrap_or((&upper, ""));
        let &(_, subop) = super::CURRENT_FPU_UNARY_SUBOPS
            .iter()
            .find(|&&(name, _)| name == base)?;
        let (source, destination) = match operands {
            [source] if base == "FTST" => (source, 0),
            [source, dest] if base != "FTST" => {
                let Some(code) = Self::current_fpu_register_code(dest) else {
                    return Some(EncodeResult::error(
                        "current FPU operation requires FP0-FP31",
                    ));
                };
                (source, code)
            }
            // Transitional legacy shapes are retired separately.
            _ => return None,
        };
        let (format, vea) = if suffix.is_empty() {
            let Some(code) = Self::current_fpu_register_code(source) else {
                return Some(EncodeResult::error(
                    "unsized FPU operation requires an FP register source",
                ));
            };
            (
                0xe0,
                EncodedAmmxVea {
                    a_bit: code >> 4,
                    ea_bits: code & 15,
                    extension: Vec::new(),
                },
            )
        } else {
            let Some(&(_, size)) = DIRECT_FPU_SIZES.iter().find(|&&(name, _)| name == suffix)
            else {
                return Some(EncodeResult::error(
                    "current FPU effective address requires .L, .S, or .D",
                ));
            };
            let vea = match self.encode_current_fpu_ea(source, size, false, ctx) {
                Ok(vea) => vea,
                Err(err) => return Some(err),
            };
            (size << 5, vea)
        };
        let mut bytes = Vec::new();
        let word = (subop << 12) | ((destination & 15) << 8) | format | 0x0d;
        Self::emit_apollo_two_word_instruction(
            &mut bytes,
            6,
            (vea.a_bit, 0, destination >> 4),
            vea.ea_bits,
            word,
            &vea.extension,
        );
        Some(EncodeResult::ok(bytes))
    }

    fn encode_current_fpu_transfer(
        &self,
        mnemonic: &str,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> Option<EncodeResult<Vec<u8>>> {
        let upper = mnemonic.to_ascii_uppercase();
        let (base, suffix) = upper.rsplit_once('.').unwrap_or((&upper, ""));
        let store = match base {
            "FLOAD" => false,
            "FSTORE" => true,
            _ => return None,
        };
        let Some(&(_, size)) = DIRECT_FPU_SIZES.iter().find(|&&(name, _)| name == suffix) else {
            return Some(EncodeResult::error("FLOAD/FSTORE require .L, .S, or .D"));
        };
        let [first, second] = operands else {
            return Some(EncodeResult::error("FLOAD/FSTORE require two operands"));
        };
        let (ea, fp) = if store {
            (second, first)
        } else {
            (first, second)
        };
        let Some(code) = Self::current_fpu_register_code(fp) else {
            return Some(EncodeResult::error("FLOAD/FSTORE require FP0-FP31"));
        };
        let vea = match self.encode_current_fpu_ea(ea, size, store, ctx) {
            Ok(vea) => vea,
            Err(err) => return Some(err),
        };
        let mut bytes = Vec::new();
        let word = ((code & 15) << 12) | (size << 5) | if store { 2 } else { 1 };
        Self::emit_apollo_two_word_instruction(
            &mut bytes,
            6,
            (0, code >> 4, 0),
            vea.ea_bits,
            word,
            &vea.extension,
        );
        Some(EncodeResult::ok(bytes))
    }

    fn encode_direct_fpu_instruction(
        &self,
        mnemonic: &str,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> Option<EncodeResult<Vec<u8>>> {
        let upper = mnemonic.to_ascii_uppercase();
        let (base, suffix) = upper.rsplit_once('.').unwrap_or((&upper, ""));
        let &(_, operation) = DIRECT_FPU_OPCODES.iter().find(|&&(name, _)| name == base)?;
        let [source, middle, destination] = operands else {
            return None;
        };

        let Some(middle_code) = Self::current_fpu_register_code(middle) else {
            return Some(EncodeResult::error(
                "current FPU arithmetic requires FP0-FP31",
            ));
        };
        let Some(destination_code) = Self::current_fpu_register_code(destination) else {
            return Some(EncodeResult::error(
                "current FPU arithmetic requires FP0-FP31",
            ));
        };
        let (register_flag, size, vea) = if suffix.is_empty() {
            let Some(code) = Self::current_fpu_register_code(source) else {
                return Some(EncodeResult::error(
                    "unsized FPU arithmetic requires FP0-FP31",
                ));
            };
            (
                1,
                3,
                EncodedAmmxVea {
                    a_bit: code >> 4,
                    ea_bits: code & 15,
                    extension: Vec::new(),
                },
            )
        } else {
            let &(_, size) = DIRECT_FPU_SIZES.iter().find(|&&(name, _)| name == suffix)?;
            let vea = match self.encode_current_fpu_ea(source, size, false, ctx) {
                Ok(vea) => vea,
                Err(err) => return Some(err),
            };
            (0, size, vea)
        };
        let mut bytes = Vec::with_capacity(4 + vea.extension.len());
        let second = ((middle_code & 15) << 12)
            | ((destination_code & 15) << 8)
            | (register_flag << 7)
            | (size << 5)
            | operation;
        Self::emit_apollo_two_word_instruction(
            &mut bytes,
            6,
            (vea.a_bit, middle_code >> 4, destination_code >> 4),
            vea.ea_bits,
            second,
            &vea.extension,
        );
        Some(EncodeResult::ok(bytes))
    }

    fn encode_68080_fpu_instruction(
        &self,
        mnemonic: &str,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
        display_name: &str,
        target_name: &str,
    ) -> EncodeResult<Vec<u8>> {
        if display_name.eq_ignore_ascii_case("FSAVE") {
            return EncodeResult::error("FSAVE is not supported on the current m68080 target");
        }
        if let Some(result) = self.encode_current_fpu_unary(mnemonic, operands, ctx) {
            return result;
        }
        if let Some(result) = self.encode_current_fpu_multiple(mnemonic, operands, ctx) {
            return result;
        }
        if let Some(result) = self.encode_current_fpu_transfer(mnemonic, operands, ctx) {
            return result;
        }
        if let Some(result) = self.encode_direct_fpu_instruction(mnemonic, operands, ctx) {
            return result;
        }

        // The current FC format has no control-register transfer. The old
        // long form remains necessary for exception/task-switch save/restore,
        // but data-register and floating-point-register FMOVE stay retired.
        let control_move = mnemonic.eq_ignore_ascii_case("FMOVE.L")
            && operands.len() == 2
            && operands
                .iter()
                .filter(|operand| matches!(operand, Operand::FpuControlRegister { .. }))
                .count()
                == 1;
        if super::superseded_fpu_form(display_name) && !control_move {
            return EncodeResult::error(
                "superseded FPU form is not supported on the current m68080 target",
            );
        }
        if operands.iter().any(|operand| {
            matches!(operand, Operand::FpuDataRegister { register, .. }
            if M68KFamilyHandler::fpu_banked_data_register_number(register).is_some()
                || super::extended_fp_index(register).is_some())
        }) {
            return self.deferred_fpu_message(display_name, target_name);
        }

        match self
            .fpu_core
            .encode_supported_fpu_core_mnemonic(mnemonic, operands, ctx)
        {
            Some(EncodeResult::Ok(bytes)) => EncodeResult::ok(bytes),
            Some(EncodeResult::NotFound) => self.deferred_fpu_message(display_name, target_name),
            Some(EncodeResult::Error(message, span)) => EncodeResult::Error(
                Self::normalize_fpu_error_message(display_name, message),
                span,
            ),
            None => self.deferred_fpu_message(display_name, target_name),
        }
    }

    fn normalize_fpu_error_message(display_name: &str, message: String) -> String {
        if message == "68000 immediate operands require an explicit instruction size" {
            return format!(
                "{display_name} immediate literal source forms are not yet implemented on m68080"
            );
        }

        message.replace("m68020", "m68080")
    }

    fn encode_current_mac(
        &self,
        mnemonic: &str,
        size: Option<OperationSize>,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        if size.is_some_and(|s| s != OperationSize::Long) {
            return EncodeResult::error("current MAC supports only long operands");
        }
        let dual = matches!(mnemonic, "MAAAC" | "MASAC" | "MSSAC");
        let (source, multiplier, accu_a, accu_b) = match (dual, operands) {
            (false, [s, m, a]) => (s, m, a, a),
            (true, [s, m, a, b]) => (s, m, a, b),
            _ => {
                return EncodeResult::error(
                    "MAC requires source,Dn,ACCn and a second accumulator for dual forms",
                )
            }
        };
        let accumulator = |operand: &Operand| match operand {
            Operand::ControlRegister {
                register: ControlRegisterKind::Acc0,
                ..
            } => Some(0_u16),
            Operand::ControlRegister {
                register: ControlRegisterKind::Acc1,
                ..
            } => Some(1_u16),
            _ => None,
        };
        let (Some(a), Some(b)) = (accumulator(accu_a), accumulator(accu_b)) else {
            return EncodeResult::error("MAC destinations must be ACC0 or ACC1");
        };
        if mnemonic == "MASAC" && a == b {
            return EncodeResult::error("MASAC requires distinct accumulator destinations");
        }
        let (fields, direction) = match multiplier {
            Operand::DirectionalRegister {
                register,
                direction,
                ..
            } => (
                Self::banked_data_register_descriptor(register),
                match direction {
                    -1 => 3,
                    0 => 0,
                    1 => 1,
                    _ => return EncodeResult::error("invalid MAC shift direction"),
                },
            ),
            _ => (Self::current_scalar_fields(multiplier), 0),
        };
        let Some((bank, low)) = fields else {
            return EncodeResult::error("MAC multiplier must be D0-D31");
        };
        let (ea_bank, ea_bits, extension) =
            if let Some((bank, low)) = Self::current_scalar_fields(source) {
                (bank, low, Vec::new())
            } else {
                let ea = match self.base.family().encode_effective_address(
                    source,
                    Some(OperationSize::Long),
                    ctx,
                ) {
                    Ok(ea) => ea,
                    Err(err) => return err,
                };
                if !Self::integer_memory_source(ea.kind)
                    && !matches!(
                        ea.kind,
                        EffectiveAddressKind::Immediate | EffectiveAddressKind::AddressRegister
                    )
                {
                    return EncodeResult::error("invalid current MAC source effective address");
                }
                (0, ea.bits, ea.extension)
            };
        let op = match mnemonic {
            "MAAC" | "MAAAC" => 0,
            "MASAC" => 1,
            "MSAC" | "MSSAC" => 3,
            _ => unreachable!("MAC mnemonic"),
        };
        let mut bytes = Vec::new();
        Self::emit_word(&mut bytes, 0x4c00 | (ea_bits & 0x3f));
        Self::emit_word(
            &mut bytes,
            (low << 12)
                | (op << 10)
                | (ea_bank << 8)
                | (bank << 6)
                | 0x20
                | (b << 4)
                | (direction << 2)
                | a,
        );
        bytes.extend_from_slice(&extension);
        EncodeResult::ok(bytes)
    }

    fn encode_clear_block(
        &self,
        mnemonic: &str,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        let first = if mnemonic.eq_ignore_ascii_case("CLR8") {
            0x0e00
        } else if mnemonic.eq_ignore_ascii_case("CLR16") {
            0x0e40
        } else {
            return EncodeResult::error("instruction is not part of the current m68080 decoder");
        };
        let [destination] = operands else {
            return EncodeResult::error("CLR8/CLR16 require one memory destination");
        };
        let ea = match self
            .base
            .family()
            .encode_effective_address(destination, None, ctx)
        {
            Ok(ea) => ea,
            Err(err) => return err,
        };
        if !Self::integer_memory_destination(ea.kind) {
            return EncodeResult::error("CLR8/CLR16 require one memory destination");
        }
        let mut bytes = Vec::new();
        Self::emit_word(&mut bytes, first | (ea.bits & 0x3f));
        Self::emit_word(&mut bytes, 0x081e);
        bytes.extend_from_slice(&ea.extension);
        EncodeResult::ok(bytes)
    }

    fn encode_extu(
        &self,
        mnemonic: &str,
        opcode_base: u16,
        size: Option<crate::families::m68k::OperationSize>,
        operands: &[Operand],
    ) -> EncodeResult<Vec<u8>> {
        match size {
            Some(crate::families::m68k::OperationSize::Long) => {}
            Some(crate::families::m68k::OperationSize::Byte) => {
                return EncodeResult::error(format!("{mnemonic} does not support .B size"));
            }
            Some(crate::families::m68k::OperationSize::Word) => {
                return EncodeResult::error(format!("{mnemonic} does not support .W size"));
            }
            None => return EncodeResult::error(format!("{mnemonic} requires an explicit .L size")),
        }

        let [reg] = operands else {
            return EncodeResult::error(format!("{mnemonic} expects one data register operand"));
        };
        let reg_name = match reg {
            Operand::DataRegister { register, .. } => register,
            _ => {
                return EncodeResult::error_with_span(
                    format!("{mnemonic} operand must be a data register"),
                    reg.span(),
                );
            }
        };
        let Some((bank_bits, reg_bits)) = Self::banked_data_register_descriptor(reg_name) else {
            return EncodeResult::error_with_span(
                format!("invalid {mnemonic} register"),
                reg.span(),
            );
        };

        let mut body = Vec::new();
        M68KFamilyHandler::emit_word(&mut body, opcode_base | reg_bits);
        Self::with_bank_prefix(body, bank_bits, bank_bits, 0, 0)
    }

    fn encode_perm(
        &self,
        size: Option<crate::families::m68k::OperationSize>,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        if size.is_some() {
            return EncodeResult::error("PERM does not accept a size suffix on m68080");
        }

        let [selector, left, right] = operands else {
            return EncodeResult::error("PERM expects three operands: #imm,Ra,Rb");
        };

        let Operand::Immediate { expr, span } = selector else {
            return EncodeResult::error_with_span(
                "PERM first operand must be an immediate selector",
                selector.span(),
            );
        };
        let (selector_value, _) = match M68KFamilyHandler::eval_expr_or_placeholder(expr, ctx, 0) {
            Ok(result) => result,
            Err(err) => return EncodeResult::error_with_span(err, *span),
        };
        if !(0..=0x0FFF).contains(&selector_value) {
            return EncodeResult::error_with_span(
                format!("PERM selector {selector_value} out of range (0-4095)"),
                *span,
            );
        }

        let Some((left_bank_bits, left_code)) = Self::perm_register_descriptor(left) else {
            return EncodeResult::error_with_span(
                "PERM left register must be D0-D7 or A0-A7",
                left.span(),
            );
        };
        let Some((right_bank_bits, right_code)) = Self::perm_register_descriptor(right) else {
            return EncodeResult::error_with_span(
                "PERM right register must be D0-D7 or A0-A7",
                right.span(),
            );
        };

        let mut body = Vec::new();
        M68KFamilyHandler::emit_word(&mut body, 0x4CC0 | left_code);
        M68KFamilyHandler::emit_word(
            &mut body,
            (right_code << 12) | (selector_value as u16 & 0x0FFF),
        );
        Self::with_bank_prefix(body, left_bank_bits, right_bank_bits, 0, 0)
    }

    fn e_register_descriptor(name: &str) -> Option<(u16, u16)> {
        crate::m68080::extended_scalar_bank(name)
    }

    fn banked_data_register_descriptor(name: &str) -> Option<(u16, u16)> {
        if let Some(reg) = M68KFamilyHandler::data_register_number(name) {
            return Some((0, reg as u16));
        }
        Self::e_register_descriptor(name)
    }

    fn perm_register_descriptor(operand: &Operand) -> Option<(u16, u16)> {
        match operand {
            Operand::DataRegister { register, .. } => {
                Self::banked_data_register_descriptor(register)
            }
            Operand::AddressRegister { register, .. } => Some((
                0,
                8 + u16::from(M68KFamilyHandler::address_register_number(register)?),
            )),
            _ => None,
        }
    }

    fn bank_prefix_size_bits(body_len: usize) -> Option<u16> {
        match body_len {
            2 => Some(0),
            4 => Some(1),
            6 => Some(2),
            8 => Some(3),
            _ => None,
        }
    }

    fn with_bank_prefix(
        mut body: Vec<u8>,
        aa_bits: u16,
        bb_bits: u16,
        cc_bits: u16,
        ccc_bits: u16,
    ) -> EncodeResult<Vec<u8>> {
        if aa_bits == 0 && bb_bits == 0 && cc_bits == 0 && ccc_bits == 0 {
            return EncodeResult::ok(body);
        }

        let Some(size_bits) = Self::bank_prefix_size_bits(body.len()) else {
            return EncodeResult::error(
                "generated BANK prefix requires a 2, 4, 6, or 8 byte base instruction on m68080",
            );
        };

        let prefix_word = 0x7100
            | ((ccc_bits & 0x7) << 9)
            | ((size_bits & 0x3) << 6)
            | ((cc_bits & 0x3) << 4)
            | ((aa_bits & 0x3) << 2)
            | (bb_bits & 0x3);

        let mut bytes = Vec::with_capacity(body.len() + 2);
        M68KFamilyHandler::emit_word(&mut bytes, prefix_word);
        bytes.append(&mut body);
        EncodeResult::ok(bytes)
    }

    fn move_destination_bits(bits: u16) -> u16 {
        ((bits & 0x0007) << 9) | ((bits & 0x0038) << 3)
    }

    fn movec_control_register_code_68080(register: ControlRegisterKind) -> Option<u16> {
        match register {
            ControlRegisterKind::Sfc => Some(0x000),
            ControlRegisterKind::Dfc => Some(0x001),
            ControlRegisterKind::Vbr => Some(0x801),
            ControlRegisterKind::Cacr => Some(0x002),
            ControlRegisterKind::Msp => Some(0x803),
            ControlRegisterKind::Isp => Some(0x804),
            ControlRegisterKind::Tc => Some(0x003),
            ControlRegisterKind::Itt0 => Some(0x004),
            ControlRegisterKind::Itt1 => Some(0x005),
            ControlRegisterKind::Dtt0 => Some(0x006),
            ControlRegisterKind::Dtt1 => Some(0x007),
            ControlRegisterKind::Mmusr => Some(0x805),
            ControlRegisterKind::Urp => Some(0x806),
            ControlRegisterKind::Srp => Some(0x807),
            ControlRegisterKind::Pcr => Some(0x808),
            ControlRegisterKind::Ccc => Some(0x809),
            ControlRegisterKind::Iep1 => Some(0x80A),
            ControlRegisterKind::Iep2 => Some(0x80B),
            ControlRegisterKind::Bpc => Some(0x80C),
            ControlRegisterKind::Bpw => Some(0x80D),
            ControlRegisterKind::Dch => Some(0x80E),
            ControlRegisterKind::Dcm => Some(0x80F),
            ControlRegisterKind::Str => Some(0x00A),
            ControlRegisterKind::Stc => Some(0x00B),
            ControlRegisterKind::Iep3 => Some(0x00C),
            ControlRegisterKind::Stb => Some(0x00D),
            ControlRegisterKind::Mwr => Some(0x00E),
            ControlRegisterKind::Acc0 => Some(0x81C),
            ControlRegisterKind::Acc1 => Some(0x81D),
            ControlRegisterKind::Caar => None,
        }
    }

    fn encode_movec_68080(
        &self,
        operands: &[Operand],
        size_suffix_present: bool,
    ) -> EncodeResult<Vec<u8>> {
        if size_suffix_present {
            return EncodeResult::error("MOVEC does not support size suffixes");
        }

        let [src, dst] = operands else {
            return EncodeResult::error("MOVEC expects two operands");
        };

        let (dr_bit, general_operand, control_operand) = match (src, dst) {
            (Operand::ControlRegister { .. }, _) => (0_u16, dst, src),
            (_, Operand::ControlRegister { .. }) => (1_u16, src, dst),
            _ => {
                return EncodeResult::error(
                    "MOVEC expects one control register and one data/address register operand",
                );
            }
        };

        let Some((ad_bit, register_bits)) =
            M68KFamilyHandler::general_register_descriptor(general_operand)
        else {
            return EncodeResult::error_with_span(
                "MOVEC general register operand must be a data or address register",
                general_operand.span(),
            );
        };

        let Operand::ControlRegister { register, .. } = control_operand else {
            unreachable!("MOVEC control operand should be a control register");
        };
        if matches!(register, ControlRegisterKind::Caar) {
            return EncodeResult::error_with_span(
                "MOVEC CAAR is not supported on m68080",
                control_operand.span(),
            );
        }
        let Some(control_bits) = Self::movec_control_register_code_68080(*register) else {
            return EncodeResult::error_with_span(
                "unsupported MOVEC control register for m68080",
                control_operand.span(),
            );
        };

        let mut bytes = Vec::new();
        M68KFamilyHandler::emit_word(&mut bytes, 0x4E7A | dr_bit);
        M68KFamilyHandler::emit_word(
            &mut bytes,
            (ad_bit << 15) | (register_bits << 12) | control_bits,
        );
        EncodeResult::ok(bytes)
    }

    fn try_encode_extended_short_branch(
        &self,
        mnemonic: &str,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> Option<EncodeResult<Vec<u8>>> {
        let parsed = parse_mnemonic(mnemonic)?;
        if !parsed.has_unknown_size_suffix || !mnemonic.to_ascii_uppercase().ends_with(".S+") {
            return None;
        }

        let condition_bits = match parsed.kind {
            MnemonicKind::Bra => 0x0,
            MnemonicKind::Bsr => 0x1,
            MnemonicKind::Bcc(condition) => condition.opcode_bits(),
            _ => return None,
        };

        Some(self.encode_extended_short_branch(mnemonic, condition_bits, operands, ctx))
    }

    fn encode_extended_short_branch(
        &self,
        mnemonic: &str,
        condition_bits: u16,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        let [target] = operands else {
            return EncodeResult::error(format!("{mnemonic} expects one branch target"));
        };
        let Operand::BranchTarget { expr, .. } = target else {
            return EncodeResult::error_with_span(
                format!("{mnemonic} requires a branch target expression"),
                target.span(),
            );
        };

        let (offset, unresolved) = match M68KFamilyHandler::eval_expr_or_placeholder(expr, ctx, 0) {
            Ok(result) => result,
            Err(err) => return EncodeResult::error_with_span(err, target.span()),
        };

        if !unresolved && (offset & 1) != 0 {
            return EncodeResult::error_with_span(
                format!("{mnemonic} branch displacement must be even on m68080"),
                target.span(),
            );
        }

        let encoded_displacement = if unresolved {
            0x01_u8
        } else {
            match Self::encode_extended_short_displacement(offset) {
                Some(value) => value,
                None => {
                    return EncodeResult::error_with_span(
                        format!(
                            "{mnemonic} extended-short displacement out of range: offset {offset}"
                        ),
                        target.span(),
                    );
                }
            }
        };

        let mut bytes = Vec::new();
        M68KFamilyHandler::emit_word(
            &mut bytes,
            0x6000 | (condition_bits << 8) | encoded_displacement as u16,
        );
        EncodeResult::ok(bytes)
    }

    fn encode_extended_short_displacement(offset: i64) -> Option<u8> {
        if (offset & 1) != 0 {
            return None;
        }

        let encoded = if (128..=254).contains(&offset) {
            offset - 127
        } else if (-256..=-132).contains(&offset) {
            offset + 129
        } else {
            return None;
        };

        (-128..=127)
            .contains(&encoded)
            .then_some((encoded as i8) as u8)
    }

    fn encode_addiw(
        &self,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        let [src, dst] = operands else {
            return EncodeResult::error("ADDIW expects two operands: #<imm16>,<ea>");
        };
        let Operand::Immediate { expr, .. } = src else {
            return EncodeResult::error_with_span(
                "ADDIW source must be an immediate value",
                src.span(),
            );
        };
        let value = match M68KFamilyHandler::eval_expr(expr, ctx) {
            Ok(v) => v,
            Err(err) => return EncodeResult::error_with_span(err, src.span()),
        };
        let Some(imm16) = Self::encode_word_extended_immediate(value) else {
            return EncodeResult::error_with_span(
                format!(
                    "ADDIW immediate {value} out of range for 16-bit word pattern (-32768..65535)"
                ),
                src.span(),
            );
        };
        let dst_ea = match self.base.family().encode_effective_address(
            dst,
            Some(crate::families::m68k::OperationSize::Long),
            ctx,
        ) {
            Ok(ea) => ea,
            Err(err) => return err,
        };
        let mut bytes = Vec::new();
        // PRM: 0000 0110 11 <mode><reg>  (size field = 11 replaces CALLM)
        Self::emit_word(&mut bytes, 0x06C0 | (dst_ea.bits & 0x3F));
        Self::emit_word(&mut bytes, imm16);
        bytes.extend_from_slice(&dst_ea.extension);
        EncodeResult::ok(bytes)
    }

    fn encode_cmpiw(
        &self,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        let [src, dst] = operands else {
            return EncodeResult::error("CMPIW expects two operands: #<imm16>,<ea>");
        };
        let Operand::Immediate { expr, .. } = src else {
            return EncodeResult::error_with_span(
                "CMPIW source must be an immediate value",
                src.span(),
            );
        };
        let value = match M68KFamilyHandler::eval_expr(expr, ctx) {
            Ok(v) => v,
            Err(err) => return EncodeResult::error_with_span(err, src.span()),
        };
        let Some(imm16) = Self::encode_word_extended_immediate(value) else {
            return EncodeResult::error_with_span(
                format!(
                    "CMPIW immediate {value} out of range for 16-bit word pattern (-32768..65535)"
                ),
                src.span(),
            );
        };
        let dst_ea = match self.base.family().encode_effective_address(
            dst,
            Some(crate::families::m68k::OperationSize::Long),
            ctx,
        ) {
            Ok(ea) => ea,
            Err(err) => return err,
        };
        let mut bytes = Vec::new();
        // PRM: 0100 1110 00 <mode><reg>
        Self::emit_word(&mut bytes, 0x4E00 | (dst_ea.bits & 0x3F));
        Self::emit_word(&mut bytes, imm16);
        bytes.extend_from_slice(&dst_ea.extension);
        EncodeResult::ok(bytes)
    }

    fn encode_moviw(
        &self,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        let [src, dst] = operands else {
            return EncodeResult::error("MOVIW expects two operands: #<imm16>,<ea>");
        };
        let Operand::Immediate { expr, .. } = src else {
            return EncodeResult::error_with_span(
                "MOVIW source must be an immediate value",
                src.span(),
            );
        };
        let value = match M68KFamilyHandler::eval_expr(expr, ctx) {
            Ok(v) => v,
            Err(err) => return EncodeResult::error_with_span(err, src.span()),
        };
        let Some(imm16) = Self::encode_word_extended_immediate(value) else {
            return EncodeResult::error_with_span(
                format!(
                    "MOVIW immediate {value} out of range for 16-bit word pattern (-32768..65535)"
                ),
                src.span(),
            );
        };
        let dst_ea = match self.base.family().encode_effective_address(
            dst,
            Some(crate::families::m68k::OperationSize::Long),
            ctx,
        ) {
            Ok(ea) => ea,
            Err(err) => return err,
        };
        if !M68KFamilyHandler::move_allows_destination(dst_ea.kind) {
            return EncodeResult::error_with_span(
                "invalid destination effective address for MOVIW.L",
                dst.span(),
            );
        }
        let mut bytes = Vec::new();
        Self::emit_word(
            &mut bytes,
            0x3000 | Self::move_destination_bits(dst_ea.bits) | 0x003D,
        );
        Self::emit_word(&mut bytes, imm16);
        bytes.extend_from_slice(&dst_ea.extension);
        EncodeResult::ok(bytes)
    }

    fn encode_mov3q(
        &self,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        let [src, dst] = operands else {
            return EncodeResult::error("MOV3Q expects two operands: #<quick>,<ea>");
        };
        let Operand::Immediate { expr, .. } = src else {
            return EncodeResult::error_with_span(
                "MOV3Q source must be an immediate value",
                src.span(),
            );
        };
        let value = match M68KFamilyHandler::eval_expr(expr, ctx) {
            Ok(v) => v,
            Err(err) => return EncodeResult::error_with_span(err, src.span()),
        };
        // PRM: valid immediates are -1 and 1..7; data field encodes -1 as 0
        let data_field: u16 = match value {
            -1 => 0,
            1..=7 => value as u16,
            _ => {
                return EncodeResult::error_with_span(
                    format!("MOV3Q immediate {value} out of range; valid values are -1 and 1..7"),
                    src.span(),
                );
            }
        };
        let dst_ea = match self.base.family().encode_effective_address(
            dst,
            Some(crate::families::m68k::OperationSize::Long),
            ctx,
        ) {
            Ok(ea) => ea,
            Err(err) => return err,
        };
        let mut bytes = Vec::new();
        // PRM: 1010 <data:3> 001 <mode><reg>  (Line-A)
        Self::emit_word(
            &mut bytes,
            0xA040 | (data_field << 9) | (dst_ea.bits & 0x3F),
        );
        bytes.extend_from_slice(&dst_ea.extension);
        EncodeResult::ok(bytes)
    }

    fn encode_movs(
        &self,
        zero_extend: bool,
        size: Option<crate::families::m68k::OperationSize>,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        let mnemonic = if zero_extend { "MOVZ" } else { "MOVS" };
        let Some(size) = size else {
            return EncodeResult::error(format!(
                "{mnemonic} requires an explicit .B or .W size suffix"
            ));
        };
        use crate::families::m68k::OperationSize;
        if !matches!(size, OperationSize::Byte | OperationSize::Word) {
            return EncodeResult::error(format!("{mnemonic} requires .B or .W size on m68080"));
        }
        let [source, destination] = operands else {
            return EncodeResult::error(format!("{mnemonic} expects two operands: <ea>,Dn"));
        };
        let Some(fields) = Self::current_scalar_fields(destination) else {
            return EncodeResult::error(format!("{mnemonic} destination must be D0-D31"));
        };
        self.encode_current_scalar_transfer(
            ScalarTransferForm {
                mnemonic,
                size,
                selector: if zero_extend { 0x16 } else { 0x14 },
                memory_only: false,
            },
            source,
            fields,
            false,
            ctx,
        )
    }

    fn current_scalar_fields(operand: &Operand) -> Option<(u16, u16)> {
        let Operand::DataRegister { register, .. } = operand else {
            return None;
        };
        Self::banked_data_register_descriptor(register)
    }

    fn encode_movex(
        &self,
        size: Option<crate::families::m68k::OperationSize>,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        let (size, _) = match Self::movex_size_bits(size) {
            Ok(value) => value,
            Err(err) => return err,
        };
        let [left, right] = operands else {
            return EncodeResult::error("MOVEX expects two operands");
        };
        if let Some(fields) = Self::current_scalar_fields(right) {
            return self.encode_current_scalar_transfer(
                ScalarTransferForm {
                    mnemonic: "MOVEX",
                    size,
                    selector: 0x10,
                    memory_only: false,
                },
                left,
                fields,
                false,
                ctx,
            );
        }
        if let Some(fields) = Self::current_scalar_fields(left) {
            return self.encode_current_scalar_transfer(
                ScalarTransferForm {
                    mnemonic: "MOVEX",
                    size,
                    selector: 0x10,
                    memory_only: false,
                },
                right,
                fields,
                true,
                ctx,
            );
        }
        EncodeResult::error("MOVEX expects one D0-D31 register operand and one effective address")
    }

    fn encode_current_scalar_transfer(
        &self,
        form: ScalarTransferForm,
        ea_operand: &Operand,
        (bank, low): (u16, u16),
        store: bool,
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        let ScalarTransferForm {
            mnemonic,
            size,
            selector,
            memory_only,
        } = form;
        let (ea_bank, ea_bits, extension) = if let Some((bank, low)) =
            Self::current_scalar_fields(ea_operand)
        {
            if memory_only {
                return EncodeResult::error(format!(
                    "invalid {} effective address for {mnemonic}",
                    if store { "destination" } else { "source" }
                ));
            }
            (bank, low, Vec::new())
        } else {
            let ea = match self
                .base
                .family()
                .encode_effective_address(ea_operand, Some(size), ctx)
            {
                Ok(ea) => ea,
                Err(err) => return err,
            };
            let valid = if memory_only {
                if store {
                    Self::integer_memory_destination(ea.kind)
                } else {
                    Self::integer_memory_source(ea.kind)
                }
            } else if store {
                M68KFamilyHandler::move_allows_destination(ea.kind)
                    && ea.kind != EffectiveAddressKind::AddressRegister
            } else {
                M68KFamilyHandler::move_allows_source(ea.kind, size)
            };
            if !valid {
                return EncodeResult::error(format!(
                    "invalid {} effective address for {mnemonic}",
                    if store { "destination" } else { "source" }
                ));
            }
            (0, ea.bits, ea.extension)
        };
        let mut bytes = Vec::new();
        Self::emit_word(
            &mut bytes,
            0x0e00 | (M68KFamilyHandler::size_bits(size) << 6) | (ea_bits & 0x3f),
        );
        Self::emit_word(
            &mut bytes,
            (low << 12) | (u16::from(store) << 11) | (ea_bank << 8) | (bank << 6) | selector,
        );
        bytes.extend_from_slice(&extension);
        EncodeResult::ok(bytes)
    }

    fn encode_current_vmove(
        &self,
        form: &DevelopmentMove16,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        let (source, destination, count) = match (form.counted, operands) {
            (false, [source, destination]) => (source, destination, 0),
            (true, [source, destination, Operand::DataRegister { register, .. }]) => {
                let Some(count) = Self::ammx_data_register_name_code(register) else {
                    return EncodeResult::error("VMOVE16C count requires D0-D31");
                };
                (source, destination, u16::from(count))
            }
            _ => {
                return EncodeResult::error(
                    "VMOVE requires source,destination and, for counted forms, a data register",
                )
            }
        };
        let ea = |operand: &Operand,
                  destination: bool|
         -> Result<EncodedAmmxVea, EncodeResult<Vec<u8>>> {
            if let Operand::VectorRegister { register, .. } = operand {
                let Some(code) = register
                    .strip_prefix('V')
                    .and_then(|n| n.parse::<u16>().ok())
                    .filter(|n| *n < 32)
                else {
                    return Err(EncodeResult::error("VMOVE requires V0-V31"));
                };
                return Ok(EncodedAmmxVea {
                    a_bit: code >> 3,
                    ea_bits: code & 7,
                    extension: Vec::new(),
                });
            }
            if !destination {
                return self.current_memory_ea(operand, false, ctx);
            }
            if !matches!(operand,Operand::AddressIndirect{register,..}|Operand::AddressPostincrement{register,..}|Operand::AddressPredecrement{register,..} if M68KFamilyHandler::address_register_number(register).is_some())
            {
                return Err(EncodeResult::error(if destination {
                    "VMOVE destination currently requires Vn or ordinary indirect memory"
                } else {
                    "VMOVE source currently requires Vn or ordinary indirect memory"
                }));
            }
            self.encode_ammx_vea(operand, "VMOVE EA", ctx)
        };
        let src = match ea(source, false) {
            Ok(x) => x,
            Err(e) => return e,
        };
        let dst = match ea(destination, true) {
            Ok(x) => x,
            Err(e) => return e,
        };
        let mut bytes = Vec::new();
        Self::emit_word(&mut bytes, form.first_word | src.ea_bits);
        Self::emit_word(
            &mut bytes,
            form.second_word | (count << 11) | (src.a_bit << 8) | (dst.a_bit << 6) | dst.ea_bits,
        );
        bytes.extend(src.extension);
        EncodeResult::ok(bytes)
    }

    fn encode_development_move16(
        form: &DevelopmentMove16,
        operands: &[Operand],
    ) -> EncodeResult<Vec<u8>> {
        let (source, destination, count) = match (form.counted, operands) {
            (false, [source, destination]) => (source, destination, 0),
            (true, [source, destination, Operand::DataRegister { register, span }]) => {
                let Some(count) = M68KFamilyHandler::data_register_number(register) else {
                    return EncodeResult::error_with_span(
                        "MOV16COUNT count operand must be D0-D7",
                        *span,
                    );
                };
                (source, destination, u16::from(count))
            }
            _ => {
                let syntax = if form.counted {
                    "(An),(Am),Dn"
                } else {
                    "(An),(Am)"
                };
                return EncodeResult::error(format!("{} expects {syntax}", form.mnemonic));
            }
        };
        let address_register = |operand: &Operand| match operand {
            Operand::AddressIndirect { register, .. } => {
                M68KFamilyHandler::address_register_number(register).map(u16::from)
            }
            _ => None,
        };
        let (Some(source), Some(destination)) =
            (address_register(source), address_register(destination))
        else {
            return EncodeResult::error(format!(
                "{} requires two unbanked address-indirect operands",
                form.mnemonic
            ));
        };
        let mut bytes = Vec::with_capacity(4);
        Self::emit_word(&mut bytes, form.first_word | INDIRECT_EA_MODE | source);
        Self::emit_word(
            &mut bytes,
            form.second_word | (count << MOVE16_COUNT_SHIFT) | INDIRECT_EA_MODE | destination,
        );
        EncodeResult::ok(bytes)
    }

    fn encode_moveh(
        &self,
        size: Option<crate::families::m68k::OperationSize>,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        use crate::families::m68k::OperationSize;
        if size.is_some_and(|size| size != OperationSize::Word) {
            return EncodeResult::error("MOVEH requires .W size on m68080");
        }
        let [left, right] = operands else {
            return EncodeResult::error("MOVEH expects two operands");
        };
        if let Some(fields) = Self::current_scalar_fields(right) {
            return self.encode_current_scalar_transfer(
                ScalarTransferForm {
                    mnemonic: "MOVEH",
                    size: OperationSize::Word,
                    selector: MOVEH_EXTENSION_OPCODE,
                    memory_only: true,
                },
                left,
                fields,
                false,
                ctx,
            );
        }
        if let Some(fields) = Self::current_scalar_fields(left) {
            return self.encode_current_scalar_transfer(
                ScalarTransferForm {
                    mnemonic: "MOVEH",
                    size: OperationSize::Word,
                    selector: MOVEH_EXTENSION_OPCODE,
                    memory_only: true,
                },
                right,
                fields,
                true,
                ctx,
            );
        }
        EncodeResult::error(
            "MOVEH expects one D0-D31 register operand and one memory effective address",
        )
    }

    fn encode_move2(
        &self,
        size: Option<crate::families::m68k::OperationSize>,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        let (size, _) = match Self::move2_size_bits("MOVE2", size, true) {
            Ok(value) => value,
            Err(err) => return err,
        };
        let [left, right] = operands else {
            return EncodeResult::error("MOVE2 expects two operands");
        };

        match (left, right) {
            (ea, Operand::RegisterPair { .. }) => {
                self.encode_move2_direction("MOVE2", size, ea, right, false, ctx)
            }
            (Operand::RegisterPair { .. }, ea) => {
                self.encode_move2_direction("MOVE2", size, ea, left, true, ctx)
            }
            _ => EncodeResult::error(
                "MOVE2 expects one memory effective address operand and one register pair operand",
            ),
        }
    }

    fn encode_move2_direction(
        &self,
        mnemonic: &str,
        size: crate::families::m68k::OperationSize,
        ea_operand: &Operand,
        pair_operand: &Operand,
        pair_to_ea: bool,
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        let ea = match self
            .base
            .family()
            .encode_effective_address(ea_operand, Some(size), ctx)
        {
            Ok(ea) => ea,
            Err(err) => return err,
        };
        if pair_to_ea {
            if !Self::integer_memory_destination(ea.kind) {
                return EncodeResult::error_with_span(
                    format!(
                        "invalid destination effective address for {mnemonic}{}",
                        size.suffix()
                    ),
                    ea_operand.span(),
                );
            }
        } else if !Self::integer_memory_source(ea.kind) {
            return EncodeResult::error_with_span(
                format!(
                    "invalid source effective address for {mnemonic}{}",
                    size.suffix()
                ),
                ea_operand.span(),
            );
        }

        let ((left_bank, left_bits), (right_bank, right_bits)) =
            match Self::integer_register_pair_fields(pair_operand) {
                Ok(bits) => bits,
                Err(err) => return err,
            };

        let mut bytes = Vec::new();
        Self::emit_word(
            &mut bytes,
            0x0E00 | (M68KFamilyHandler::size_bits(size) << 6) | (ea.bits & 0x3F),
        );
        let second_word = (left_bits << 12)
            | (u16::from(pair_to_ea) * MOVE2_STORE_BIT)
            | (left_bank << 6)
            | (right_bank << 4)
            | right_bits
            | MOVE2_EXTENSION_OPCODE;
        Self::emit_word(&mut bytes, second_word);
        bytes.extend_from_slice(&ea.extension);
        EncodeResult::ok(bytes)
    }

    fn encode_variable_texture(operands: &[Operand], store: bool) -> EncodeResult<Vec<u8>> {
        let [left, right] = operands else {
            return EncodeResult::error(
                "Texture transfer expects a texture address and a data register",
            );
        };
        let (address, register, opcode) = if store {
            (right, left, TEXTURE_STORE_OPCODE)
        } else {
            (left, right, TEXTURE_LOAD_OPCODE)
        };
        let [base, x, y, stride] = match Self::variable_texture_address(address) {
            Ok(fields) => fields.map(u16::from),
            Err(err) => return err,
        };
        let Operand::DataRegister {
            register: data_name,
            ..
        } = register
        else {
            return EncodeResult::error("Texture transfer must use a D0-D31 data register");
        };
        let Some((data_bank, data_low)) = Self::banked_data_register_descriptor(data_name) else {
            return EncodeResult::error("Texture transfer must use a D0-D31 data register");
        };
        let data = data_bank * 8 + data_low;

        let mut bytes = Vec::new();
        Self::emit_word(
            &mut bytes,
            TEXTURE_OPCODE_WORD | ((stride >> 4) << 7) | ((data >> 4) << 6) | base,
        );
        Self::emit_word(
            &mut bytes,
            ((stride & 15) << 12) | ((data & 15) << 8) | opcode,
        );
        Self::emit_word(&mut bytes, TEXTURE_COORDINATE_WORD | (y << 12) | x);
        EncodeResult::ok(bytes)
    }

    fn variable_texture_address(operand: &Operand) -> Result<[u8; 4], EncodeResult<Vec<u8>>> {
        let invalid_shape = || {
            EncodeResult::error_with_span(
                "Variable-stride texture address must use (An,Ax,Ay*Dm) syntax",
                operand.span(),
            )
        };
        let Operand::TextureOperand {
            expr: Expr::Indirect(inner, _),
            span,
        } = operand
        else {
            return Err(invalid_shape());
        };
        let Expr::Tuple(items, _) = inner.as_ref() else {
            return Err(invalid_shape());
        };
        let [base, x, Expr::Binary {
            op: BinaryOp::Multiply,
            left: y,
            right: stride,
            ..
        }] = items.as_slice()
        else {
            return Err(invalid_shape());
        };
        Ok([
            Self::plain_address_register_number_expr(
                base,
                "Texture base must be A0-A7 or SP",
                *span,
            )?,
            Self::plain_address_register_number_expr(
                x,
                "Texture X coordinate must be A0-A7 or SP",
                *span,
            )?,
            Self::plain_address_register_number_expr(
                y,
                "Texture Y coordinate must be A0-A7 or SP",
                *span,
            )?,
            match stride.as_ref() {
                Expr::Register(name, _) | Expr::Identifier(name, _) => {
                    let Some((bank, low)) = Self::banked_data_register_descriptor(name) else {
                        return Err(invalid_shape());
                    };
                    (bank * 8 + low) as u8
                }
                _ => return Err(invalid_shape()),
            },
        ])
    }

    fn encode_tex(
        &self,
        mnemonic: &str,
        size: Option<crate::families::m68k::OperationSize>,
        operands: &[Operand],
        _ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        let [src_operand, dst_operand] = operands else {
            return EncodeResult::error(
                "TEX expects two operands: texture source and destination Dn",
            );
        };
        let variant = match Self::parse_tex_variant(mnemonic, size) {
            Ok(value) => value,
            Err(err) => return err,
        };
        let src = match self.parse_tex_source_operand(src_operand) {
            Ok(value) => value,
            Err(err) => return err,
        };
        let dst = match Self::plain_data_register_number(
            dst_operand,
            "TEX destination must be D0-D7 data register",
        ) {
            Ok(value) => value,
            Err(err) => return err,
        };

        let word2 = match variant {
            TexVariant::Tex8x512 => {
                if src.kind != TexSourceKind::Nested {
                    return EncodeResult::error_with_span(
                        "TEX8.512 source must use (An,(Av,Au)) syntax",
                        src.span,
                    );
                }
                Self::tex_standard_word2(src.v, 0, 0, 0, 0b110, 0, 0)
            }
            TexVariant::Tex16x256 => {
                if src.kind != TexSourceKind::Nested {
                    return EncodeResult::error_with_span(
                        "TEX16.256 source must use (An,(Av,Au)) syntax",
                        src.span,
                    );
                }
                Self::tex_standard_word2(src.v, 0, 1, 0, 0b101, 0, 1)
            }
            TexVariant::Tex24x64 => {
                if src.kind != TexSourceKind::ExternalScale || src.modifier != Some(0) {
                    return EncodeResult::error_with_span(
                        "TEX24.64 source must use (An,(Av,Au))*D0 syntax",
                        src.span,
                    );
                }
                Self::tex_standard_word2(src.v, 1, 1, 1, 0b000, 1, 0)
            }
            TexVariant::TexByte => {
                if src.kind != TexSourceKind::ScaledInside
                    && src.kind != TexSourceKind::ExternalScale
                {
                    return EncodeResult::error_with_span(
                        "TEX.B source must use (An,Av*Dm,Au) syntax",
                        src.span,
                    );
                }
                let Some(modifier) = src.modifier else {
                    return EncodeResult::error_with_span(
                        "TEX.B source must use D0-D7 as the texture step register",
                        src.span,
                    );
                };
                0x8000 | (u16::from(src.v) << 12) | (u16::from(modifier) << 4)
            }
        };

        let mut bytes = Vec::new();
        Self::emit_word(&mut bytes, 0xFE30 | u16::from(src.base));
        Self::emit_word(
            &mut bytes,
            (u16::from(src.u) << 12) | (u16::from(dst) << 8) | 0x003E,
        );
        Self::emit_word(&mut bytes, word2);
        EncodeResult::ok(bytes)
    }

    fn ammx_data_register_code(&self, operand: &Operand) -> Result<u8, EncodeResult<Vec<u8>>> {
        let Operand::DataRegister { register, .. } = operand else {
            return Err(EncodeResult::error_with_span(
                "AMMX operands must be D0-D7 or E0-E23 data registers",
                operand.span(),
            ));
        };

        Self::ammx_data_register_name_code(register).ok_or_else(|| {
            EncodeResult::error_with_span(
                if register
                    .strip_prefix('E')
                    .or_else(|| register.strip_prefix('e'))
                    .and_then(|suffix| suffix.parse::<u8>().ok())
                    .is_some()
                {
                    "AMMX register must be in range E0-E23"
                } else {
                    "AMMX operands must be D0-D7 or E0-E23 data registers"
                },
                operand.span(),
            )
        })
    }

    fn ammx_data_register_name_code(register: &str) -> Option<u8> {
        if let Some(value) = register
            .strip_prefix('D')
            .or_else(|| register.strip_prefix('d'))
            .and_then(|suffix| suffix.parse::<u8>().ok())
        {
            if value < 32 {
                return Some(value);
            }
        }

        let value = register
            .strip_prefix('E')
            .or_else(|| register.strip_prefix('e'))
            .and_then(|suffix| suffix.parse::<u8>().ok())?;

        if value > 23 {
            return None;
        }

        Some(8 + value)
    }

    fn parse_tex_variant(
        mnemonic: &str,
        size: Option<crate::families::m68k::OperationSize>,
    ) -> Result<TexVariant, EncodeResult<Vec<u8>>> {
        let upper = mnemonic.to_ascii_uppercase();
        match upper.as_str() {
            "TEX8.512" => Ok(TexVariant::Tex8x512),
            "TEX16.256" => Ok(TexVariant::Tex16x256),
            "TEX24.64" => Ok(TexVariant::Tex24x64),
            _ if upper == "TEX.B"
                || (upper == "TEX" && size == Some(crate::families::m68k::OperationSize::Byte)) =>
            {
                Ok(TexVariant::TexByte)
            }
            _ => Err(EncodeResult::error(format!(
                "unsupported TEX form `{mnemonic}` on m68080"
            ))),
        }
    }

    fn parse_tex_source_operand(
        &self,
        operand: &Operand,
    ) -> Result<ParsedTexSource, EncodeResult<Vec<u8>>> {
        let Operand::TextureOperand { expr, span } = operand else {
            return Err(EncodeResult::error_with_span(
                "TEX source must use a texture addressing form",
                operand.span(),
            ));
        };

        match expr {
            Expr::Indirect(inner, _) => self.parse_tex_nested_inner(inner, *span),
            Expr::Binary {
                op: BinaryOp::Multiply,
                left,
                right,
                ..
            } => {
                let mut parsed = match left.as_ref() {
                    Expr::Indirect(inner, _) => {
                        let (base, v, u) = self.parse_tex_external_tuple(inner, *span)?;
                        ParsedTexSource {
                            base,
                            v,
                            u,
                            modifier: None,
                            kind: TexSourceKind::Nested,
                            span: *span,
                        }
                    }
                    _ => {
                        return Err(EncodeResult::error_with_span(
                            "TEX source must use (An,(Av,Au))*D0 syntax when scaled externally",
                            *span,
                        ))
                    }
                };
                parsed.modifier = Some(Self::plain_data_register_number_expr(
                    right,
                    "TEX external scale register must be D0-D7",
                    *span,
                )?);
                parsed.kind = TexSourceKind::ExternalScale;
                Ok(parsed)
            }
            _ => Err(EncodeResult::error_with_span(
                "TEX source must use (An,(Av,Au)), (An,(Av,Au))*D0, or (An,Av*Dm,Au) syntax",
                *span,
            )),
        }
    }

    fn parse_tex_nested_inner(
        &self,
        inner: &Expr,
        span: Span,
    ) -> Result<ParsedTexSource, EncodeResult<Vec<u8>>> {
        let Expr::Tuple(elements, _) = inner else {
            return Err(EncodeResult::error_with_span(
                "TEX source must use a parenthesized texture tuple",
                span,
            ));
        };

        match elements.as_slice() {
            [base, nested] => {
                let base_reg = Self::plain_address_register_number_expr(
                    base,
                    "TEX base register must be A0-A7 or SP",
                    span,
                )?;
                let Expr::Indirect(coords, _) = nested else {
                    return Err(EncodeResult::error_with_span(
                        "TEX source must use nested (Av,Au) coordinate syntax",
                        span,
                    ));
                };
                let Expr::Tuple(coord_items, _) = coords.as_ref() else {
                    return Err(EncodeResult::error_with_span(
                        "TEX source must use nested (Av,Au) coordinate syntax",
                        span,
                    ));
                };
                let [v, u] = coord_items.as_slice() else {
                    return Err(EncodeResult::error_with_span(
                        "TEX coordinate tuple must contain Av and Au",
                        span,
                    ));
                };
                Ok(ParsedTexSource {
                    base: base_reg,
                    v: Self::plain_address_register_number_expr(
                        v,
                        "TEX V coordinate must be A0-A7 or SP",
                        span,
                    )?,
                    u: Self::plain_address_register_number_expr(
                        u,
                        "TEX U coordinate must be A0-A7 or SP",
                        span,
                    )?,
                    modifier: None,
                    kind: TexSourceKind::Nested,
                    span,
                })
            }
            [base, scaled_v, u] => {
                let base_reg = Self::plain_address_register_number_expr(
                    base,
                    "TEX base register must be A0-A7 or SP",
                    span,
                )?;
                let (left, right) = match scaled_v {
                    Expr::Binary {
                        op: BinaryOp::Multiply,
                        left,
                        right,
                        ..
                    }
                    | Expr::Index {
                        base: left,
                        index: right,
                        ..
                    } => (left, right),
                    _ => {
                        if let (Ok(v), Ok(u_reg)) = (
                            Self::plain_address_register_number_expr(
                                scaled_v,
                                "TEX V coordinate must be A0-A7 or SP",
                                span,
                            ),
                            Self::plain_address_register_number_expr(
                                u,
                                "TEX U coordinate must be A0-A7 or SP",
                                span,
                            ),
                        ) {
                            return Ok(ParsedTexSource {
                                base: base_reg,
                                v,
                                u: u_reg,
                                modifier: None,
                                kind: TexSourceKind::Flat,
                                span,
                            });
                        }
                        return Err(EncodeResult::error_with_span(
                            "TEX source has an unsupported tuple shape",
                            span,
                        ));
                    }
                };
                Ok(ParsedTexSource {
                    base: base_reg,
                    v: Self::plain_address_register_number_expr(
                        left,
                        "TEX V coordinate must be A0-A7 or SP",
                        span,
                    )?,
                    u: Self::plain_address_register_number_expr(
                        u,
                        "TEX U coordinate must be A0-A7 or SP",
                        span,
                    )?,
                    modifier: Some(Self::plain_data_register_number_expr(
                        right,
                        "TEX.B texture step register must be D0-D7",
                        span,
                    )?),
                    kind: TexSourceKind::ScaledInside,
                    span,
                })
            }
            [base, v, dm, u] => Ok(ParsedTexSource {
                base: Self::plain_address_register_number_expr(
                    base,
                    "TEX base register must be A0-A7 or SP",
                    span,
                )?,
                v: Self::plain_address_register_number_expr(
                    v,
                    "TEX V coordinate must be A0-A7 or SP",
                    span,
                )?,
                u: Self::plain_address_register_number_expr(
                    u,
                    "TEX U coordinate must be A0-A7 or SP",
                    span,
                )?,
                modifier: Some(Self::plain_data_register_number_expr(
                    dm,
                    "TEX.B texture step register must be D0-D7",
                    span,
                )?),
                kind: TexSourceKind::ScaledInside,
                span,
            }),
            _ => Err(EncodeResult::error_with_span(
                "TEX source has an unsupported tuple shape",
                span,
            )),
        }
    }

    fn parse_tex_external_tuple(
        &self,
        inner: &Expr,
        span: Span,
    ) -> Result<(u8, u8, u8), EncodeResult<Vec<u8>>> {
        let Expr::Tuple(elements, _) = inner else {
            return Err(EncodeResult::error_with_span(
                "TEX source must use a parenthesized texture tuple",
                span,
            ));
        };

        match elements.as_slice() {
            [base, nested] => {
                let base_reg = Self::plain_address_register_number_expr(
                    base,
                    "TEX base register must be A0-A7 or SP",
                    span,
                )?;
                let Expr::Indirect(coords, _) = nested else {
                    return Err(EncodeResult::error_with_span(
                        "TEX source must use nested (Av,Au) coordinate syntax",
                        span,
                    ));
                };
                let Expr::Tuple(coord_items, _) = coords.as_ref() else {
                    return Err(EncodeResult::error_with_span(
                        "TEX source must use nested (Av,Au) coordinate syntax",
                        span,
                    ));
                };
                let [v, u] = coord_items.as_slice() else {
                    return Err(EncodeResult::error_with_span(
                        "TEX coordinate tuple must contain Av and Au",
                        span,
                    ));
                };
                Ok((
                    base_reg,
                    Self::plain_address_register_number_expr(
                        v,
                        "TEX V coordinate must be A0-A7 or SP",
                        span,
                    )?,
                    Self::plain_address_register_number_expr(
                        u,
                        "TEX U coordinate must be A0-A7 or SP",
                        span,
                    )?,
                ))
            }
            [base, v, u] => Ok((
                Self::plain_address_register_number_expr(
                    base,
                    "TEX base register must be A0-A7 or SP",
                    span,
                )?,
                Self::plain_address_register_number_expr(
                    v,
                    "TEX V coordinate must be A0-A7 or SP",
                    span,
                )?,
                Self::plain_address_register_number_expr(
                    u,
                    "TEX U coordinate must be A0-A7 or SP",
                    span,
                )?,
            )),
            _ => Err(EncodeResult::error_with_span(
                "TEX source has an unsupported tuple shape",
                span,
            )),
        }
    }

    fn plain_data_register_number(
        operand: &Operand,
        message: &str,
    ) -> Result<u8, EncodeResult<Vec<u8>>> {
        let Operand::DataRegister { register, .. } = operand else {
            return Err(EncodeResult::error_with_span(message, operand.span()));
        };
        let upper = register.to_ascii_uppercase();
        M68KFamilyHandler::data_register_number(&upper)
            .ok_or_else(|| EncodeResult::error_with_span(message, operand.span()))
    }

    fn plain_data_register_number_expr(
        expr: &Expr,
        message: &str,
        span: Span,
    ) -> Result<u8, EncodeResult<Vec<u8>>> {
        match expr {
            Expr::Register(name, _) | Expr::Identifier(name, _) => {
                let upper = name.to_ascii_uppercase();
                M68KFamilyHandler::data_register_number(&upper)
                    .ok_or_else(|| EncodeResult::error_with_span(message, span))
            }
            _ => Err(EncodeResult::error_with_span(message, span)),
        }
    }

    fn plain_address_register_number_expr(
        expr: &Expr,
        message: &str,
        span: Span,
    ) -> Result<u8, EncodeResult<Vec<u8>>> {
        match expr {
            Expr::Register(name, _) | Expr::Identifier(name, _) => {
                let upper = name.to_ascii_uppercase();
                M68KFamilyHandler::address_register_number(&upper)
                    .ok_or_else(|| EncodeResult::error_with_span(message, span))
            }
            _ => Err(EncodeResult::error_with_span(message, span)),
        }
    }

    fn tex_standard_word2(
        v: u8,
        size_10: u16,
        size_9: u16,
        size_7: u16,
        texture: u16,
        size_1: u16,
        size_0: u16,
    ) -> u16 {
        0x8800
            | (u16::from(v) << 12)
            | ((size_10 & 0x1) << 10)
            | ((size_9 & 0x1) << 9)
            | ((size_7 & 0x1) << 7)
            | ((texture & 0x7) << 4)
            | ((size_1 & 0x1) << 1)
            | (size_0 & 0x1)
    }

    fn movex_size_bits(
        size: Option<crate::families::m68k::OperationSize>,
    ) -> Result<(crate::families::m68k::OperationSize, u16), EncodeResult<Vec<u8>>> {
        let Some(size) = size else {
            return Err(EncodeResult::error(
                "MOVEX requires an explicit .W or .L size suffix",
            ));
        };
        let bits = match size {
            crate::families::m68k::OperationSize::Word => 0b01,
            crate::families::m68k::OperationSize::Long => 0b10,
            crate::families::m68k::OperationSize::Byte => {
                return Err(EncodeResult::error(
                    "MOVEX requires .W or .L size on m68080",
                ));
            }
        };
        Ok((size, bits))
    }

    fn move2_size_bits(
        mnemonic: &str,
        size: Option<crate::families::m68k::OperationSize>,
        allow_long: bool,
    ) -> Result<(crate::families::m68k::OperationSize, u16), EncodeResult<Vec<u8>>> {
        let Some(size) = size else {
            return Err(EncodeResult::error(format!(
                "{mnemonic} requires an explicit {} size suffix",
                if allow_long {
                    ".B, .W, or .L"
                } else {
                    ".B or .W"
                }
            )));
        };
        let bits = match size {
            crate::families::m68k::OperationSize::Byte => 0b00,
            crate::families::m68k::OperationSize::Word => 0b01,
            crate::families::m68k::OperationSize::Long if allow_long => 0b10,
            crate::families::m68k::OperationSize::Long => {
                return Err(EncodeResult::error(format!(
                    "{mnemonic} requires .B or .W size on m68080"
                )));
            }
        };
        Ok((size, bits))
    }

    fn integer_register_pair_fields(
        operand: &Operand,
    ) -> Result<IntegerBankedPair, EncodeResult<Vec<u8>>> {
        let Operand::RegisterPair { left, right, span } = operand else {
            return Err(EncodeResult::error_with_span(
                "68080 register-pair operand must use .pair(Rn,Rn) syntax",
                operand.span(),
            ));
        };
        let parse = |name| {
            if let Some(low) = Self::integer_register_name_field(name) {
                return Ok((0, low));
            }
            if let Some(fields) = Self::banked_data_register_descriptor(name) {
                return Ok(fields);
            }
            Err(EncodeResult::error_with_span(
                "68080 register pair requires supported data or address registers",
                *span,
            ))
        };
        Ok((parse(left.as_str())?, parse(right.as_str())?))
    }

    fn integer_register_name_field(register: &str) -> Option<u16> {
        M68KFamilyHandler::data_register_number(register)
            .map(u16::from)
            .or_else(|| {
                M68KFamilyHandler::address_register_number(register)
                    .map(|value| 8 + u16::from(value))
            })
    }

    fn integer_memory_source(kind: EffectiveAddressKind) -> bool {
        matches!(
            kind,
            EffectiveAddressKind::AddressIndirect
                | EffectiveAddressKind::AddressPostincrement
                | EffectiveAddressKind::AddressPredecrement
                | EffectiveAddressKind::AddressDisplacement
                | EffectiveAddressKind::AddressIndexed
                | EffectiveAddressKind::PcDisplacement
                | EffectiveAddressKind::PcIndexed
                | EffectiveAddressKind::Absolute
        )
    }

    fn integer_memory_destination(kind: EffectiveAddressKind) -> bool {
        matches!(
            kind,
            EffectiveAddressKind::AddressIndirect
                | EffectiveAddressKind::AddressPostincrement
                | EffectiveAddressKind::AddressPredecrement
                | EffectiveAddressKind::AddressDisplacement
                | EffectiveAddressKind::AddressIndexed
                | EffectiveAddressKind::Absolute
        )
    }

    fn encode_word_extended_immediate(value: i64) -> Option<u16> {
        ((i16::MIN as i64)..=(u16::MAX as i64))
            .contains(&value)
            .then_some(value as u16)
    }

    fn ammx_register_fields(code: u8) -> (u16, u16) {
        (u16::from((code >> 4) & 0x1), u16::from(code & 0x0F))
    }

    fn encode_current_multiple(
        &self,
        mnemonic: &str,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        let Some(&(_, opcode, vector, store)) = super::CURRENT_MULTIPLE_OPCODES
            .iter()
            .find(|(name, _, _, _)| name.eq_ignore_ascii_case(mnemonic))
        else {
            return EncodeResult::error("multiple transfer accepts no size suffix");
        };
        let [first, second, third] = operands else {
            return EncodeResult::error(
                "multiple transfer requires memory EA, register and immediate repeat",
            );
        };
        let (ea, register, count) = if store {
            (third, first, second)
        } else {
            (first, second, third)
        };
        let code = if vector {
            match register {
                Operand::VectorRegister { register, .. } => register
                    .strip_prefix('V')
                    .and_then(|n| n.parse::<u8>().ok())
                    .filter(|n| *n < 32),
                _ => None,
            }
        } else {
            match register {
                Operand::DataRegister { register, .. } => {
                    Self::ammx_data_register_name_code(register)
                }
                _ => None,
            }
        };
        let Some(code) = code else {
            return EncodeResult::error("multiple transfer has wrong register file");
        };
        let Operand::Immediate { expr, .. } = count else {
            return EncodeResult::error("multiple transfer requires immediate repeat 0–31");
        };
        let count = match M68KFamilyHandler::eval_expr(expr, ctx) {
            Ok(value) if (0..=31).contains(&value) => value as u16,
            _ => return EncodeResult::error("repeat field must be 0–31 (1–32 registers)"),
        };
        let vea = match self.current_memory_ea(ea, store, ctx) {
            Ok(vea) => vea,
            Err(err) => return err,
        };
        let mut bytes = Vec::new();
        Self::emit_apollo_two_word_instruction(
            &mut bytes,
            Self::APOLLO_AMMX_SELECTOR,
            (vea.a_bit, u16::from(code >> 4), count >> 4),
            vea.ea_bits,
            (u16::from(code & 15) << 12) | ((count & 15) << 8) | opcode,
            &vea.extension,
        );
        EncodeResult::ok(bytes)
    }

    fn current_vector_code(operand: &Operand) -> Option<u8> {
        match operand {
            Operand::VectorRegister { register, .. } => register
                .strip_prefix('V')?
                .parse::<u8>()
                .ok()
                .filter(|n| *n < 32),
            _ => None,
        }
    }

    fn current_memory_ea(
        &self,
        operand: &Operand,
        store: bool,
        ctx: &dyn AssemblerContext,
    ) -> Result<EncodedAmmxVea, EncodeResult<Vec<u8>>> {
        let allowed = match operand {
            Operand::AddressIndirect { register, .. }
            | Operand::AddressPostincrement { register, .. }
            | Operand::AddressPredecrement { register, .. } => {
                M68KFamilyHandler::address_register_number(register).is_some()
            }
            Operand::AddressDisplacement { base, .. } | Operand::AddressIndexed { base, .. } => {
                M68KFamilyHandler::address_register_number(base).is_some()
            }
            Operand::PcDisplacement { .. } | Operand::PcIndexed { .. } => !store,
            Operand::Absolute { .. } => true,
            _ => false,
        };
        if !allowed {
            return Err(EncodeResult::error(
                "current instruction requires a supported memory effective address",
            ));
        }
        self.encode_ammx_vea(operand, "current memory", ctx)
    }

    fn current_vector_source(
        &self,
        source: &Operand,
        scalar: bool,
        ctx: &dyn AssemblerContext,
    ) -> Result<EncodedAmmxVea, EncodeResult<Vec<u8>>> {
        if !scalar {
            if let Some(code) = Self::current_vector_code(source) {
                let (a_bit, ea_bits) = Self::ammx_register_fields(code);
                return Ok(EncodedAmmxVea {
                    a_bit,
                    ea_bits,
                    extension: Vec::new(),
                });
            }
        } else if matches!(source, Operand::DataRegister { .. }) {
            return self.encode_ammx_vea(source, "scalar source", ctx);
        }
        self.current_memory_ea(source, false, ctx)
    }

    fn encode_current_vector_unary(
        &self,
        mnemonic: &str,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        let Some(&(_, opcode, subop, scalar)) = super::CURRENT_VECTOR_UNARY_OPCODES
            .iter()
            .find(|(name, _, _, _)| name.eq_ignore_ascii_case(mnemonic))
        else {
            return EncodeResult::error("unsupported current vector unary mnemonic");
        };
        let [source, dest] = operands else {
            return EncodeResult::error("current vector unary requires source,Vn");
        };
        let Some(d) = Self::current_vector_code(dest) else {
            return EncodeResult::error("destination requires V0-V31");
        };
        let vea = if scalar && matches!(source, Operand::Immediate { .. }) {
            use crate::families::m68k::OperationSize;
            let size = match subop {
                4 => OperationSize::Byte,
                12 => OperationSize::Word,
                8 => OperationSize::Long,
                _ => unreachable!(),
            };
            let ea = match self
                .base
                .family()
                .encode_effective_address(source, Some(size), ctx)
            {
                Ok(ea) => ea,
                Err(err) => return err,
            };
            EncodedAmmxVea {
                a_bit: 0,
                ea_bits: ea.bits,
                extension: ea.extension,
            }
        } else {
            match self.current_vector_source(source, scalar, ctx) {
                Ok(vea) => vea,
                Err(err) => return err,
            }
        };
        let (d_high, d_low) = Self::ammx_register_fields(d);
        let mut bytes = Vec::new();
        Self::emit_apollo_two_word_instruction(
            &mut bytes,
            Self::APOLLO_AMMX_SELECTOR,
            (vea.a_bit, 0, d_high),
            vea.ea_bits,
            (subop << 12) | (d_low << 8) | opcode,
            &vea.extension,
        );
        EncodeResult::ok(bytes)
    }

    fn encode_current_vector_memory(
        &self,
        mnemonic: &str,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        let Some(&(_, opcode, data_mask)) = super::CURRENT_VECTOR_MEMORY_OPCODES
            .iter()
            .find(|(name, _, _)| name.eq_ignore_ascii_case(mnemonic))
        else {
            return EncodeResult::error("unsupported current vector memory mnemonic");
        };
        let [first, second, dest] = operands else {
            return EncodeResult::error("current vector store requires Vn, register, memory EA");
        };
        let Some(b) = Self::current_vector_code(first) else {
            return EncodeResult::error("first operand requires V0-V31");
        };
        let d = if data_mask {
            match second {
                Operand::DataRegister { register, .. } => {
                    Self::ammx_data_register_name_code(register)
                }
                _ => None,
            }
        } else {
            Self::current_vector_code(second)
        };
        let Some(d) = d else {
            return EncodeResult::error("wrong register file for store operand");
        };
        let vea = match self.current_memory_ea(dest, true, ctx) {
            Ok(vea) => vea,
            Err(err) => return err,
        };
        let (bh, bl) = Self::ammx_register_fields(b);
        let (dh, dl) = Self::ammx_register_fields(d);
        let mut bytes = Vec::new();
        Self::emit_apollo_two_word_instruction(
            &mut bytes,
            Self::APOLLO_AMMX_SELECTOR,
            (vea.a_bit, bh, dh),
            vea.ea_bits,
            (bl << 12) | (dl << 8) | opcode,
            &vea.extension,
        );
        EncodeResult::ok(bytes)
    }

    fn encode_current_vector_three(
        &self,
        mnemonic: &str,
        operands: &[Operand],
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        let Some(&(_, opcode)) = super::CURRENT_VECTOR_THREE_OPCODES
            .iter()
            .find(|(name, _)| name.eq_ignore_ascii_case(mnemonic))
        else {
            return EncodeResult::error(format!("unsupported size suffix for {mnemonic}"));
        };
        let [source, middle, destination] = operands else {
            return EncodeResult::error("expected three operands: Vn or memory, Vn, Vn");
        };
        let (Some(b), Some(d)) = (
            Self::current_vector_code(middle),
            Self::current_vector_code(destination),
        ) else {
            return EncodeResult::error(
                "middle and destination operands require V0-V31 vector registers",
            );
        };
        if super::current_pair_opcode(opcode) && d % 2 != 0 {
            return EncodeResult::error("vector register pair must start with an even register");
        }
        let vea = match self.current_vector_source(source, false, ctx) {
            Ok(vea) => vea,
            Err(err) => return err,
        };
        let (b_high, b_low) = Self::ammx_register_fields(b);
        let (d_high, d_low) = Self::ammx_register_fields(d);
        let mut bytes = Vec::new();
        Self::emit_apollo_two_word_instruction(
            &mut bytes,
            Self::APOLLO_AMMX_SELECTOR,
            (vea.a_bit, b_high, d_high),
            vea.ea_bits,
            (b_low << 12) | (d_low << 8) | opcode,
            &vea.extension,
        );
        EncodeResult::ok(bytes)
    }

    fn encode_ammx_vea(
        &self,
        operand: &Operand,
        context: &str,
        ctx: &dyn AssemblerContext,
    ) -> Result<EncodedAmmxVea, EncodeResult<Vec<u8>>> {
        match operand {
            Operand::DataRegister { .. } => {
                let code = self.ammx_data_register_code(operand)?;
                let (a_bit, ea_bits) = match code {
                    0..=7 => (0, u16::from(code)),
                    8..=15 => (0, 0x08 | u16::from(code - 8)),
                    16..=23 => (1, u16::from(code - 16)),
                    24..=31 => (1, 0x08 | u16::from(code - 24)),
                    _ => unreachable!("AMMX data register codes are 5-bit"),
                };
                Ok(EncodedAmmxVea {
                    a_bit,
                    ea_bits,
                    extension: Vec::new(),
                })
            }
            Operand::AddressIndirect { register, .. } => {
                let Some((a_bit, reg)) = Self::ammx_address_register_number(register) else {
                    return Err(EncodeResult::error_with_span(
                        "AMMX memory operands require A0-A7, B0-B7, or SP",
                        operand.span(),
                    ));
                };
                Ok(EncodedAmmxVea {
                    a_bit,
                    ea_bits: (0b010_u16 << 3) | u16::from(reg),
                    extension: Vec::new(),
                })
            }
            Operand::AddressPostincrement { register, .. } => {
                let Some((a_bit, reg)) = Self::ammx_address_register_number(register) else {
                    return Err(EncodeResult::error_with_span(
                        "AMMX memory operands require A0-A7, B0-B7, or SP",
                        operand.span(),
                    ));
                };
                Ok(EncodedAmmxVea {
                    a_bit,
                    ea_bits: (0b011_u16 << 3) | u16::from(reg),
                    extension: Vec::new(),
                })
            }
            Operand::AddressPredecrement { register, .. } => {
                let Some((a_bit, reg)) = Self::ammx_address_register_number(register) else {
                    return Err(EncodeResult::error_with_span(
                        "AMMX memory operands require A0-A7, B0-B7, or SP",
                        operand.span(),
                    ));
                };
                Ok(EncodedAmmxVea {
                    a_bit,
                    ea_bits: (0b100_u16 << 3) | u16::from(reg),
                    extension: Vec::new(),
                })
            }
            Operand::AddressDisplacement { base, .. } | Operand::AddressIndexed { base, .. } => {
                let Some((a_bit, _)) = Self::ammx_address_register_number(base) else {
                    return Err(EncodeResult::error_with_span(
                        "AMMX memory operands require A0-A7, B0-B7, or SP",
                        operand.span(),
                    ));
                };

                let canonical_operand = if a_bit == 0 {
                    operand.clone()
                } else {
                    Self::ammx_rewrite_banked_vea_operand(operand)?
                };

                self.encode_ammx_m68k_vea_operand(&canonical_operand, a_bit, context, ctx)
            }
            Operand::PcDisplacement { .. }
            | Operand::PcIndexed { .. }
            | Operand::Absolute { .. } => {
                self.encode_ammx_m68k_vea_operand(operand, 0, context, ctx)
            }
            _ => Err(EncodeResult::error_with_span(
                format!(
                    "AMMX {context} must be a vector effective address (D0-D7, E0-E23, (An)/(Bn), (An)/(Bn)+, -(An)/(Bn), d16(An)/(Bn), d8(An)/(Bn,Xn), d16(PC), d8(PC,Xn), Abs.W, or Abs.L)"
                ),
                operand.span(),
            )),
        }
    }

    fn encode_ammx_m68k_vea_operand(
        &self,
        operand: &Operand,
        a_bit: u16,
        context: &str,
        ctx: &dyn AssemblerContext,
    ) -> Result<EncodedAmmxVea, EncodeResult<Vec<u8>>> {
        let encoded = self
            .base
            .family()
            .encode_effective_address(operand, None, ctx)?;
        if !matches!(
            encoded.kind,
            EffectiveAddressKind::AddressDisplacement
                | EffectiveAddressKind::AddressIndexed
                | EffectiveAddressKind::PcDisplacement
                | EffectiveAddressKind::PcIndexed
                | EffectiveAddressKind::Absolute
        ) {
            return Err(EncodeResult::error_with_span(
                format!(
                    "AMMX {context} must be a vector effective address (D0-D7, E0-E23, (An)/(Bn), (An)/(Bn)+, -(An)/(Bn), d16(An)/(Bn), d8(An)/(Bn,Xn), d16(PC), d8(PC,Xn), Abs.W, or Abs.L)"
                ),
                operand.span(),
            ));
        }

        Ok(EncodedAmmxVea {
            a_bit,
            ea_bits: encoded.bits,
            extension: encoded.extension,
        })
    }

    fn ammx_rewrite_banked_vea_operand(
        operand: &Operand,
    ) -> Result<Operand, EncodeResult<Vec<u8>>> {
        match operand {
            Operand::AddressDisplacement {
                displacement,
                base,
                span,
            } => {
                let Some(reg) = Self::ammx_banked_address_register_number(base) else {
                    return Err(EncodeResult::error_with_span(
                        "AMMX memory operands require A0-A7, B0-B7, or SP",
                        *span,
                    ));
                };
                Ok(Operand::AddressDisplacement {
                    displacement: displacement.clone(),
                    base: format!("A{reg}"),
                    span: *span,
                })
            }
            Operand::AddressIndexed {
                displacement,
                base,
                index,
                index_size,
                span,
            } => {
                let Some(reg) = Self::ammx_banked_address_register_number(base) else {
                    return Err(EncodeResult::error_with_span(
                        "AMMX memory operands require A0-A7, B0-B7, or SP",
                        *span,
                    ));
                };
                Ok(Operand::AddressIndexed {
                    displacement: displacement.clone(),
                    base: format!("A{reg}"),
                    index: index.clone(),
                    index_size: *index_size,
                    span: *span,
                })
            }
            _ => Err(EncodeResult::error_with_span(
                "AMMX memory operands require A0-A7, B0-B7, or SP",
                operand.span(),
            )),
        }
    }
    fn emit_apollo_two_word_instruction(
        bytes: &mut Vec<u8>,
        selector: u16,
        (a_bit, b_bit, d_bit): (u16, u16, u16),
        ea_bits: u16,
        second_word: u16,
        extension: &[u8],
    ) {
        let first_word = 0xF000
            | ((selector & 0x7) << 9)
            | ((a_bit & 0x1) << 8)
            | ((b_bit & 0x1) << 7)
            | ((d_bit & 0x1) << 6)
            | (ea_bits & 0x3F);
        Self::emit_word(bytes, first_word);
        Self::emit_word(bytes, second_word);
        bytes.extend_from_slice(extension);
    }

    fn ammx_address_register_number(register: &str) -> Option<(u16, u8)> {
        if register.eq_ignore_ascii_case("SP") {
            return Some((0, 7));
        }
        if let Some(suffix) = register
            .strip_prefix('A')
            .or_else(|| register.strip_prefix('a'))
        {
            let value = suffix.parse::<u8>().ok()?;
            return (value <= 7).then_some((0, value));
        }
        let suffix = register
            .strip_prefix('B')
            .or_else(|| register.strip_prefix('b'))?;
        let value = suffix.parse::<u8>().ok()?;
        (value <= 7).then_some((1, value))
    }

    fn ammx_banked_address_register_number(register: &str) -> Option<u8> {
        let suffix = register
            .strip_prefix('B')
            .or_else(|| register.strip_prefix('b'))?;
        let value = suffix.parse::<u8>().ok()?;
        (value <= 7).then_some(value)
    }

    fn emit_word(bytes: &mut Vec<u8>, value: u16) {
        bytes.extend_from_slice(&value.to_be_bytes());
    }

    fn apollo_mode_enabled(&self, ctx: &dyn AssemblerContext) -> bool {
        ctx.cpu_state_flag(state::APOLLO_MODE_KEY).unwrap_or(0) != 0
    }
}
