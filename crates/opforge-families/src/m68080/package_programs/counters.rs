// SPDX-License-Identifier: GPL-3.0-or-later
//! INT 228–231 and the FDBcc exception share a displacement marker.
//! Validate alignment even for word counters so an odd target cannot select .L.
use super::*;

const FIXUP_WORD_COUNTER: &str = "fix.m68080.word-counter";
const FIXUP_WORD_COUNTER_AT_4: &str = "fix.m68080.word-counter-at-4";
const FIXUP_LONG_COUNTER: &str = "fix.m68080.long-counter";
const FIXUP_LONG_COUNTER_AT_4: &str = "fix.m68080.long-counter-at-4";

pub(super) fn programs(
    owner: &ScopedOwner,
) -> Result<Vec<SemanticProgramDescriptor>, OpcpuCodecError> {
    // Use the displacement word as PC. BANK adds a prefix to DBcc,
    // and FDBcc has an extra condition word. Both move the PC to +4.
    let mut programs = Vec::new();
    for (id, adjustment, marker) in [
        (FIXUP_WORD_COUNTER, 2, 0),
        (FIXUP_WORD_COUNTER_AT_4, 4, 0),
        (FIXUP_LONG_COUNTER, 2, 1),
        (FIXUP_LONG_COUNTER_AT_4, 4, 1),
    ] {
        programs.push(SemanticProgramDescriptor {
            owner: owner.clone(),
            id: id.to_string(),
            kind: SemanticProgramKind::Fixup,
            program: compile_fixup_program(&[FixupEncodingStep {
                input: 0,
                width: 2,
                endian: EncodingEndian::Big,
                base: FixupBase::Position {
                    adjustment,
                    target_references_only: true,
                },
                range: FixupRange::Signed,
                unresolved: UnresolvedValuePolicy::Placeholder(marker),
                relocation: PortableRelocationKind::None,
                transform: Some(FixupTransform::AlignedBitOr {
                    alignment: 2,
                    mask: marker as u32,
                }),
            }])?,
        });
    }
    Ok(programs)
}

#[derive(Clone, Copy)]
pub(super) struct Counter {
    base2: &'static str,
    base4: &'static str,
    diagnostic: &'static str,
}

const WORD: Counter = Counter {
    base2: FIXUP_WORD_COUNTER,
    base4: FIXUP_WORD_COUNTER_AT_4,
    diagnostic: DIAG_WORD_COUNTER_DISPLACEMENT,
};
const LONG: Counter = Counter {
    base2: FIXUP_LONG_COUNTER,
    base4: FIXUP_LONG_COUNTER_AT_4,
    diagnostic: DIAG_LONG_COUNTER_DISPLACEMENT,
};

impl Counter {
    pub(super) fn fixup(self, extra_word: bool) -> String {
        let id = if extra_word { self.base4 } else { self.base2 };
        format!("fixup:{id}{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}target:expr1{MODE_SELECTOR_PLAN_DIAGNOSTIC_SEPARATOR}{}", self.diagnostic)
    }
}

fn widths(name: &str, opcode: u32) -> impl Iterator<Item = (String, u32, Counter)> + '_ {
    [("", WORD), (".W", WORD), (".L", LONG)]
        .into_iter()
        .map(move |(suffix, width)| (format!("{name}{suffix}"), opcode, width))
}

pub(super) fn integer() -> impl Iterator<Item = (String, u32, Counter)> {
    DBCC_OPCODE_BASES
        .iter()
        .flat_map(|&(name, opcode)| widths(name, opcode))
}

fn floating() -> impl Iterator<Item = (String, u32, Counter)> {
    FPU_CONDITIONS
        .iter()
        .copied()
        .chain([("RA", 0)])
        .flat_map(|(cc, code)| {
            widths(cc, code).map(|(suffix, code, width)| (format!("FDB{suffix}"), code, width))
        })
}

pub(super) fn forms() -> impl Iterator<Item = String> {
    integer().chain(floating()).map(|(name, _, _)| name)
}

pub(super) fn selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let sep = MODE_SELECTOR_PLAN_INPUT_SEPARATOR;
    let lit = MODE_SELECTOR_PLAN_LITERAL_PREFIX;
    let seq = MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX;
    let row = |mnemonic, operand_plan| ModeSelectorDescriptor {
        owner: owner.clone(),
        mnemonic,
        shape_key: "register_direct".into(),
        mode_key: "semantic".into(),
        operand_plan,
        priority: 0,
        unstable_widen: false,
        width_rank: 1,
    };
    let registers = integer().map(|(name, base, width)| {
        row(
            name,
            format!(
                "{seq}encode:{PARAM_FIELD_0}{sep}{lit}{base},reg0.class0;{}",
                width.fixup(false)
            ),
        )
    });
    let fpu = floating().map(|(name, condition, width)| {
        let gate = MODE_SELECTOR_PLAN_STATE_REQUIRE_PREFIX;
        let opcode = 0xf248;
        row(name, format!("{gate}m68k.fpu_target=4?encoding.fpu-disabled.m68080;{seq}encode:{PARAM_FIELD_0}{sep}{lit}{opcode},reg0.class0;encode:{PARAM_SCALAR_WORD}{sep}{lit}{condition};{}", width.fixup(true)))
    });
    registers.chain(fpu).collect()
}
