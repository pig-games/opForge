// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Package selectors for 65816 address state and explicit operand overrides.

use crate::mos6502::package_programs::{absolute_long_plan, address_projection, AddressProjection};
use crate::mos6502::{table, AddressMode};
use package::{
    compile_value_program, ModeSelectorDescriptor, OpcpuCodecError, ValueConstraint,
    ValueInputField, ValueProgramDescriptor, ValueProgramSource,
    MODE_SELECTOR_PLAN_STATE_REQUIRE_PREFIX, VALUE_VM_OPCODE_VERSION_V1,
};
use types::hierarchy::ScopedOwner;

use super::instructions::CPU_INSTRUCTION_TABLE;
use super::module::CPU_ID;
use super::state::{
    DATA_BANK_EXPLICIT_KEY, DATA_BANK_KEY, DATA_BANK_KNOWN_KEY, DIRECT_PAGE_KEY,
    DIRECT_PAGE_KNOWN_KEY, PROGRAM_BANK_EXPLICIT_KEY, PROGRAM_BANK_KEY, PROGRAM_BANK_KNOWN_KEY,
};

const EXPLICIT_BANK: &str = "scalar.fold-state-bank";
const AUTOMATIC_BANK: &str = "scalar.fold-position-bank";
const DIRECT_PAGE: &str = "scalar.offset-direct-page";
const LITERAL: &str = "scalar.literal-address";
const PROVISIONAL: &str = "scalar.provisional-address";
const SYMBOL: &str = "scalar.symbol-address";
const BANK_ZERO: &str = "scalar.zero-position-bank";

pub(super) fn address_value_programs() -> Result<Vec<ValueProgramDescriptor>, OpcpuCodecError> {
    use ValueConstraint::{InclusiveRange, SubtractInputField, UnsignedBits};
    let high = InclusiveRange {
        min: 0x1_0000,
        max: 0xff_ffff,
    };
    let field = |source_lsb, field_width, destination_lsb, wrap_width| {
        SubtractInputField(ValueInputField {
            input: 1,
            source_lsb,
            field_width,
            destination_lsb,
            wrap_width,
        })
    };
    let range = |min, max| InclusiveRange { min, max };
    [
        (LITERAL, 1, vec![range(0, 0)]),
        (PROVISIONAL, 1, vec![range(0, 1)]),
        (SYMBOL, 1, vec![range(1, 2)]),
        (BANK_ZERO, 1, vec![UnsignedBits(16)]),
        (
            EXPLICIT_BANK,
            0,
            vec![high, field(0, 8, 16, 24), UnsignedBits(16)],
        ),
        (
            AUTOMATIC_BANK,
            0,
            vec![high, field(16, 8, 16, 24), UnsignedBits(16)],
        ),
        (
            DIRECT_PAGE,
            0,
            vec![
                InclusiveRange {
                    min: 0x100,
                    max: 0xffff,
                },
                field(0, 16, 0, 16),
                UnsignedBits(8),
            ],
        ),
    ]
    .into_iter()
    .map(|(id, input, constraints)| {
        Ok(ValueProgramDescriptor {
            owner: ScopedOwner::Cpu(CPU_ID.as_str().to_owned()),
            id: id.to_owned(),
            opcode_version: VALUE_VM_OPCODE_VERSION_V1,
            program: compile_value_program(ValueProgramSource::Input(input), &constraints)?,
        })
    })
    .collect()
}

#[derive(Clone, Copy)]
struct Bank {
    known: &'static str,
    explicit: &'static str,
    value: &'static str,
    force: &'static str,
}

const DATA_BANK: Bank = Bank {
    known: DATA_BANK_KNOWN_KEY,
    explicit: DATA_BANK_EXPLICIT_KEY,
    value: DATA_BANK_KEY,
    force: ",named_register1=B",
};
const PROGRAM_BANK: Bank = Bank {
    known: PROGRAM_BANK_KNOWN_KEY,
    explicit: PROGRAM_BANK_EXPLICIT_KEY,
    value: PROGRAM_BANK_KEY,
    force: ",named_register1=K",
};

fn guard(key: &str, value: u32) -> String {
    format!("{MODE_SELECTOR_PLAN_STATE_REQUIRE_PREFIX}{key}={value};")
}

fn select(
    rows: &mut Vec<ModeSelectorDescriptor>,
    mnemonic: &str,
    mode: AddressMode,
    shape: &str,
    plan: String,
    priority: u16,
) {
    use AddressMode::{ZeroPage, ZeroPageX, ZeroPageY};
    rows.push(ModeSelectorDescriptor {
        owner: ScopedOwner::Cpu(CPU_ID.as_str().to_owned()),
        mnemonic: mnemonic.to_owned(),
        shape_key: shape.to_owned(),
        mode_key: format!("{mode:?}"),
        operand_plan: plan,
        priority,
        unstable_widen: shape != "direct_direct"
            && matches!(mode, ZeroPage | ZeroPageX | ZeroPageY),
        width_rank: mode.operand_size(),
    });
}

fn long_mode(mnemonic: &str, mode: AddressMode) -> Option<AddressMode> {
    let mode = match mode {
        AddressMode::ZeroPage | AddressMode::Absolute => AddressMode::AbsoluteLong,
        AddressMode::ZeroPageX | AddressMode::AbsoluteX => AddressMode::AbsoluteLongX,
        _ => return None,
    };
    super::instructions::lookup_instruction(mnemonic, mode).map(|_| mode)
}

fn low_selectors(
    rows: &mut Vec<ModeSelectorDescriptor>,
    mnemonic: &str,
    mode: AddressMode,
    projection: AddressProjection,
    input: &str,
    bank: Option<Bank>,
    priority: u16,
) {
    let plain = format!(
        "semv.inputs.v1:{}@{input}{}",
        projection.encoding, projection.predicates
    );
    let Some(bank) = bank else {
        select(rows, mnemonic, mode, projection.shape, plain, priority);
        return;
    };
    // A low symbol belongs to bank zero. A low literal is an operand offset.
    // A short-only form can keep an unsettled symbol as a sizing placeholder.
    let known = guard(bank.known, 1);
    let condition = known.clone() + &guard(bank.explicit, 1) + &guard(bank.value, 0);
    select(
        rows,
        mnemonic,
        mode,
        projection.shape,
        condition + &plain,
        priority,
    );

    let source = projection.source;
    let predicates = projection.predicates;
    let encoder = projection.encoding;
    let literal = if long_mode(mnemonic, mode).is_some() {
        LITERAL
    } else {
        PROVISIONAL
    };
    let plan = format!(
        "semv.sequence.v1:match:_@value_program:{literal}:{source}~symbol{predicates};encode:{encoder}@{input}"
    );
    select(rows, mnemonic, mode, projection.shape, plan, priority + 1);

    let automatic = known + &guard(bank.explicit, 0);
    let plan = format!(
        "{automatic}semv.sequence.v1:match:_@value_program:{SYMBOL}:{source}~symbol,value_program:{BANK_ZERO}:{source}~pc{predicates};encode:{encoder}@{input}"
    );
    select(rows, mnemonic, mode, projection.shape, plan, priority + 2);
}

fn bank_selectors(
    rows: &mut Vec<ModeSelectorDescriptor>,
    mnemonic: &str,
    mode: AddressMode,
    projection: AddressProjection,
    bank: Bank,
    force: bool,
) {
    let (shape, suffix) = if force {
        ("direct_direct", bank.force)
    } else {
        (projection.shape, "")
    };
    let low = format!("required_value_program:{}", projection.value);
    if force {
        let plan = projection.plan(&low, "");
        select(rows, mnemonic, mode, shape, format!("{plan}{suffix}"), 6);
    } else {
        low_selectors(
            rows,
            mnemonic,
            mode,
            projection,
            &format!("{low}:{}", projection.source),
            Some(bank),
            6,
        );
    }

    for (explicit, program, context) in [
        (true, EXPLICIT_BANK, format!("~state={}", bank.value)),
        (false, AUTOMATIC_BANK, "~pc".to_owned()),
    ] {
        let condition = guard(bank.known, 1) + &guard(bank.explicit, u32::from(explicit));
        let plan = projection.plan(&format!("value_program:{program}"), &context);
        select(
            rows,
            mnemonic,
            mode,
            shape,
            format!("{condition}{plan}{suffix}"),
            9,
        );
    }
    if !force && long_mode(mnemonic, mode).is_none() {
        let plan = format!(
            "semv.reject.v1:encoding.65816.address-bank@{}{}",
            projection.source, projection.predicates,
        );
        select(rows, mnemonic, mode, shape, plan, 11);
    }
}

fn direct_page_selectors(
    rows: &mut Vec<ModeSelectorDescriptor>,
    mnemonic: &str,
    mode: AddressMode,
    projection: AddressProjection,
    bank: Option<Bank>,
    force: bool,
) {
    let known = guard(DIRECT_PAGE_KNOWN_KEY, 1);
    let source = projection.source;
    let offset = format!("value_program:{DIRECT_PAGE}");
    let context = format!("~state={DIRECT_PAGE_KEY}");
    let ordinary = format!("required_value_program:{}", projection.value);
    if force {
        let transformed = projection.plan(&offset, &context);
        let plain = projection.plan(&ordinary, "");
        select(
            rows,
            mnemonic,
            mode,
            "direct_direct",
            format!("{known}{transformed},named_register1=D"),
            0,
        );
        select(
            rows,
            mnemonic,
            mode,
            "direct_direct",
            format!("{plain},named_register1=D"),
            3,
        );
        return;
    }

    let first = rows.len();
    let input = format!("{offset}:{source}{context}");
    low_selectors(rows, mnemonic, mode, projection, &input, bank, 0);
    for selector in &mut rows[first..] {
        selector.operand_plan.insert_str(0, &known);
    }
    let ordinary = format!("{ordinary}:{source}");
    low_selectors(rows, mnemonic, mode, projection, &ordinary, bank, 3);
}

pub(super) fn address_selectors() -> Vec<ModeSelectorDescriptor> {
    use AddressMode::*;
    let mut rows = Vec::new();
    let baseline = table::FAMILY_INSTRUCTION_TABLE
        .iter()
        .map(|row| (row.mnemonic, row.mode));
    let extensions = CPU_INSTRUCTION_TABLE
        .iter()
        .map(|row| (row.mnemonic, row.mode));
    let inherited = crate::m65c02::instructions::CPU_INSTRUCTION_TABLE
        .iter()
        .filter(|row| {
            matches!(row.mode, ZeroPageIndirect | AbsoluteIndexedIndirect)
                || matches!(row.mnemonic, "STZ" | "TRB" | "TSB" | "BIT")
        })
        .map(|row| (row.mnemonic, row.mode));
    for (mnemonic, mode) in baseline.chain(extensions).chain(inherited) {
        let Some(projection) = address_projection(mode) else {
            continue;
        };
        match mode {
            IndirectLong => {
                // Bracketed pointers retain their independent word range.
                select(
                    &mut rows,
                    mnemonic,
                    mode,
                    projection.shape,
                    projection.plain_plan(),
                    0,
                );
            }
            Absolute | AbsoluteX | AbsoluteY | Indirect | AbsoluteIndexedIndirect
                if mnemonic != "PEA" =>
            {
                let jump = matches!(mnemonic, "JMP" | "JSR");
                let bank = if jump { PROGRAM_BANK } else { DATA_BANK };
                bank_selectors(&mut rows, mnemonic, mode, projection, bank, false);
                if matches!(mode, Absolute | Indirect | AbsoluteIndexedIndirect) {
                    bank_selectors(&mut rows, mnemonic, mode, projection, bank, true);
                }
            }
            ZeroPage
            | ZeroPageX
            | ZeroPageY
            | ZeroPageIndirect
            | IndexedIndirectX
            | IndirectIndexedY
            | DirectPageIndirectLong
            | DirectPageIndirectLongY => {
                let short = match mode {
                    ZeroPage => Some(Absolute),
                    ZeroPageX => Some(AbsoluteX),
                    ZeroPageY => Some(AbsoluteY),
                    _ => None,
                };
                let bank = short
                    .filter(|short| super::handler::M65816CpuHandler::has_mode(mnemonic, *short))
                    .map(|_| DATA_BANK);
                direct_page_selectors(&mut rows, mnemonic, mode, projection, bank, false);
                if matches!(mode, ZeroPage | ZeroPageIndirect | IndexedIndirectX) {
                    direct_page_selectors(&mut rows, mnemonic, mode, projection, None, true);
                }
            }
            _ => {}
        }
    }

    for entry in CPU_INSTRUCTION_TABLE {
        let short = match entry.mode {
            AbsoluteLong => Absolute,
            AbsoluteLongX => AbsoluteX,
            _ => continue,
        };
        if table::lookup_instruction(entry.mnemonic, short).is_none() {
            continue;
        }
        let projection = address_projection(short).expect("short scalar address mode");
        let plan = format!("{}{}", absolute_long_plan(), projection.predicates);
        select(
            &mut rows,
            entry.mnemonic,
            entry.mode,
            projection.shape,
            plan,
            10,
        );
        if entry.mode == AbsoluteLong {
            select(
                &mut rows,
                entry.mnemonic,
                entry.mode,
                "direct_direct",
                format!("{},named_register1=L", absolute_long_plan()),
                0,
            );
        }
    }
    rows
}
