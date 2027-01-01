// SPDX-License-Identifier: GPL-3.0-or-later
//! Portable encoders for current 128-bit vector operations.
use super::*;
use crate::families::m68k::package_programs::{
    FIXUP_ABSOLUTE_LONG, FIXUP_PC_WORD_BASE4, VALUE_ABSOLUTE_WORD,
};
use crate::m68080::{CURRENT_VECTOR_CLASS, CURRENT_VECTOR_THREE_OPCODES};
pub(super) const SPLAT_BYTE_VALUE: &str = "value.m68080.splat-byte";
pub(super) fn splat_byte_value(
    owner: &ScopedOwner,
) -> Result<ValueProgramDescriptor, OpcpuCodecError> {
    Ok(ValueProgramDescriptor {
        owner: owner.clone(),
        id: SPLAT_BYTE_VALUE.into(),
        opcode_version: VALUE_VM_OPCODE_VERSION_V1,
        program: compile_value_program(
            ValueProgramSource::Input(0),
            &[
                ValueConstraint::NormalizeTwosComplement(32),
                ValueConstraint::InclusiveRange {
                    min: -128,
                    max: 255,
                },
                ValueConstraint::TruncateLowBits(8),
            ],
        )?,
    })
}
pub(super) const VALUE_ADDRESS_LOW: &str = "value.m68080.address-index-low";
pub(super) const VALUE_ADDRESS_BANK: &str = "value.m68080.address-index-bank";
pub(super) fn address_bank_value(
    owner: &ScopedOwner,
) -> Result<ValueProgramDescriptor, OpcpuCodecError> {
    Ok(ValueProgramDescriptor {
        owner: owner.clone(),
        id: VALUE_ADDRESS_BANK.into(),
        opcode_version: VALUE_VM_OPCODE_VERSION_V1,
        program: compile_value_program(
            ValueProgramSource::Input(0),
            &[ValueConstraint::ExtractBits { lsb: 3, bits: 1 }],
        )?,
    })
}

pub(super) fn address_low_value(
    owner: &ScopedOwner,
) -> Result<ValueProgramDescriptor, OpcpuCodecError> {
    Ok(ValueProgramDescriptor {
        owner: owner.clone(),
        id: VALUE_ADDRESS_LOW.into(),
        opcode_version: VALUE_VM_OPCODE_VERSION_V1,
        program: compile_value_program(
            ValueProgramSource::Input(0),
            &[ValueConstraint::ExtractBits { lsb: 0, bits: 3 }],
        )?,
    })
}

const REGISTER_WORDS: &str = "enc.m68080.current-vector-register-words";
const REGISTER_PAIR_WORDS: &str = "enc.m68080.current-vector-register-pair-words";
const MEMORY_WORDS: &str = "enc.m68080.current-vector-memory-words";
const MEMORY_PAIR_WORDS: &str = "enc.m68080.current-vector-memory-pair-words";
const HIGH_MEMORY_WORDS: &str = "enc.m68080.current-vector-high-memory-words";
const HIGH_MEMORY_PAIR_WORDS: &str = "enc.m68080.current-vector-high-memory-pair-words";

fn memory_word_program(banked: bool, pair: bool) -> &'static str {
    match (banked, pair) {
        (false, false) => MEMORY_WORDS,
        (false, true) => MEMORY_PAIR_WORDS,
        (true, false) => HIGH_MEMORY_WORDS,
        (true, true) => HIGH_MEMORY_PAIR_WORDS,
    }
}

const COPROCESSOR_PC_BYTE: &str = "fix.m68080.coprocessor-pc8";
const COPROCESSOR_PC_LONG: &str = "fix.m68080.coprocessor-pc32";
const FULL_EXTENSION: &str = "enc.m68080.full-extension";
const FIXUP_FULL_WORD: &str = "fix.m68080.full-word";
const FIXUP_FULL_LONG: &str = "fix.m68080.full-long";
const FIXUP_FULL_PC_WORD: &str = "fix.m68080.full-pc-word";
const FIXUP_FULL_PC_LONG: &str = "fix.m68080.full-pc-long";

pub(super) fn full_extension_programs(
    owner: &ScopedOwner,
) -> Result<Vec<SemanticProgramDescriptor>, OpcpuCodecError> {
    let field = |input, shift, bits| EncodingFieldSpec {
        input,
        shift,
        bits,
        min: 0,
        max: (1 << bits) - 1,
    };
    let mut result = vec![SemanticProgramDescriptor {
        owner: owner.clone(),
        id: FULL_EXTENSION.into(),
        kind: SemanticProgramKind::Encoding,
        program: compile_encoding_program(&[EncodingStep::InputFields {
            base_input: 0,
            width: 2,
            endian: EncodingEndian::Big,
            fields: vec![field(1, 12, 3), field(2, 9, 2)],
        }])?,
    }];
    for (id, width, pc_adjustment) in [
        (FIXUP_FULL_WORD, 2, None),
        (FIXUP_FULL_LONG, 4, None),
        (FIXUP_FULL_PC_WORD, 2, Some(2)),
        (FIXUP_FULL_PC_LONG, 4, Some(2)),
        (COPROCESSOR_PC_BYTE, 1, Some(4)),
        (COPROCESSOR_PC_LONG, 4, Some(4)),
    ] {
        result.push(SemanticProgramDescriptor {
            owner: owner.clone(),
            id: id.into(),
            kind: SemanticProgramKind::Fixup,
            program: compile_fixup_program(&[FixupEncodingStep {
                input: 0,
                width,
                endian: EncodingEndian::Big,
                base: if let Some(adjustment) = pc_adjustment {
                    FixupBase::Position {
                        adjustment,
                        target_references_only: true,
                    }
                } else {
                    FixupBase::Value
                },
                range: FixupRange::Signed,
                unresolved: UnresolvedValuePolicy::Placeholder(0),
                relocation: PortableRelocationKind::None,
                transform: None,
            }])?,
        });
    }
    Ok(result)
}

pub(super) fn vector_word_programs(
    owner: &ScopedOwner,
) -> Result<Vec<SemanticProgramDescriptor>, OpcpuCodecError> {
    let field = |input, shift, bits| EncodingFieldSpec {
        input,
        shift,
        bits,
        min: 0,
        max: (1 << bits) - 1,
    };
    [
        (REGISTER_WORDS, false, false, false),
        (REGISTER_PAIR_WORDS, false, true, false),
        (MEMORY_WORDS, true, false, false),
        (MEMORY_PAIR_WORDS, true, true, false),
        (HIGH_MEMORY_WORDS, true, false, true),
        (HIGH_MEMORY_PAIR_WORDS, true, true, true),
    ]
    .into_iter()
    .map(|(id, memory, pair, banked)| {
        let first = if memory {
            vec![
                field(0, 7, 1),
                field(1, 6, 1),
                field(2, 3, 3),
                field(3, 0, 3),
            ]
        } else {
            vec![
                field(0, 8, 1),
                field(1, 7, 1),
                field(2, 6, 1),
                field(3, 0, 4),
            ]
        };
        let mut second = vec![field(5, 12, 4), field(6, 8, 4)];
        if pair {
            // A projected low bit can only be 0 or 1. Reject 1 using the
            // reserved-zero field, preserving the original pair constraint.
            second.push(EncodingFieldSpec {
                input: 7,
                shift: 7,
                bits: 1,
                min: -1,
                max: 0,
            });
        }
        Ok(SemanticProgramDescriptor {
            owner: owner.clone(),
            id: id.into(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[
                EncodingStep::Fields {
                    base: if banked { 0xff00 } else { 0xfe00 },
                    width: 2,
                    endian: EncodingEndian::Big,
                    fields: first,
                },
                EncodingStep::InputFields {
                    base_input: 4,
                    width: 2,
                    endian: EncodingEndian::Big,
                    fields: second,
                },
            ])?,
        })
    })
    .collect()
}

/// Shared ordinary-memory EA plans: the opcode's second word always
/// precedes the source/destination extension. A store does not accept PC.
pub(super) struct MemoryForm {
    pub(super) matches: String,
    pub(super) mode: u16,
    pub(super) banked: bool,
    pub(super) low: String,
    pub(super) extension: String,
}
impl MemoryForm {
    pub(super) fn prefix(&self) -> String {
        encoding_prefix(&self.matches, &self.extension)
    }
}

/// Register-only projections include their own type checks, even when
/// extracting low bits from a banked register. Keep the structural match
/// for extensions, where tuple shape and relocation identity matter.
pub(super) fn encoding_prefix(matches: &str, extension: &str) -> String {
    if extension.is_empty() {
        MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX.into()
    } else {
        format!("{MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX}match:_{MODE_SELECTOR_PLAN_INPUT_SEPARATOR}{matches};encode:")
    }
}

pub(super) fn memory_forms(ea: u8, store: bool) -> Vec<MemoryForm> {
    let mut forms = ordinary_memory_forms(
        ea,
        store,
        crate::families::m68k::package_programs::FIXUP_PC_BYTE,
        FIXUP_PC_WORD,
    );
    forms.extend(full_memory_forms(
        ea,
        store,
        FIXUP_FULL_PC_WORD,
        FIXUP_FULL_PC_LONG,
    ));
    forms
}

// FC/FD FPU and FE/FF AMMX take PC from the EA word after both opcode words.
// Select explicit widths first so unresolved labels cannot shrink to brief.
pub(super) fn coprocessor_memory_forms(ea: u8, store: bool) -> impl Iterator<Item = MemoryForm> {
    full_memory_forms(ea, store, FIXUP_PC_WORD_BASE4, COPROCESSOR_PC_LONG)
        .into_iter()
        .chain(ordinary_memory_forms(
            ea,
            store,
            COPROCESSOR_PC_BYTE,
            FIXUP_PC_WORD_BASE4,
        ))
        .chain(banked_memory_forms(ea))
}

fn ordinary_memory_forms(ea: u8, store: bool, pc_byte: &str, pc_word: &str) -> Vec<MemoryForm> {
    let literal = MODE_SELECTOR_PLAN_LITERAL_PREFIX;
    let sep = MODE_SELECTOR_PLAN_INPUT_SEPARATOR;
    let item = MODE_SELECTOR_PLAN_TUPLE_ITEM_SEPARATOR;
    let mut forms = Vec::new();
    for (mode, prefix) in [
        (0x10, MODE_SELECTOR_PLAN_INDIRECT_REGISTER_PREFIX),
        (0x18, MODE_SELECTOR_PLAN_UNARY_PLUS_INDIRECT_REGISTER_PREFIX),
        (
            0x20,
            MODE_SELECTOR_PLAN_UNARY_MINUS_INDIRECT_REGISTER_PREFIX,
        ),
    ] {
        let reg = format!("{prefix}{ea}.class1");
        forms.push(MemoryForm {
            matches: reg.clone(),
            mode,
            banked: false,
            low: reg,
            extension: String::new(),
        });
    }
    for (width, mode) in [("W", 0x38), ("L", 0x39)] {
        let binding=format!("{MODE_SELECTOR_PLAN_MEMBER_SHAPE_PREFIX}{ea}{MODE_SELECTOR_PLAN_MEMBER_FIELD_SEPARATOR}{width}");
        let value=format!("{MODE_SELECTOR_PLAN_MEMBER_PREFIX}{ea}{MODE_SELECTOR_PLAN_MEMBER_FIELD_SEPARATOR}{width}");
        // A symbolic absolute long is an address. Preserve its section for
        // HUNK_RELOC32 even when the offset is already known at assembly.
        let extension = if width == "L" {
            format!(";fixup:{FIXUP_ABSOLUTE_LONG}{sep}target:{value}")
        } else {
            // A section-relative address cannot be packed as an absolute
            // short in a relocatable Hunk. Keep the relocation proof for
            // labels, but normalize 32-bit literal patterns before narrowing.
            forms.push(MemoryForm {
                matches: format!("{binding},target:expr{ea}"),
                mode: 0x38,
                banked: false,
                low: format!("{literal}0"),
                extension: format!(";fixup:{FIXUP_FULL_WORD}{sep}target:{value}"),
            });
            format!(";encode:{PARAM_SCALAR_WORD}{sep}{MODE_SELECTOR_PLAN_REQUIRED_VALUE_PROGRAM_PREFIX}{VALUE_ABSOLUTE_WORD}:{value}")
        };
        forms.push(MemoryForm {
            matches: binding,
            mode: mode & !7,
            banked: false,
            low: format!("{literal}{}", mode & 7),
            extension,
        });
    }
    let displacement = format!("{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_VALUE_PREFIX}{ea}{item}0");
    for class in [1, 8] {
        let pc = class == 8;
        if store && pc {
            continue;
        }
        let base =
            format!("{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_REGISTER_PREFIX}{ea}{item}1.class{class}");
        let matches = format!(
            "{base},{displacement},{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_ARITY_PREFIX}{ea}.value2"
        );
        let (mode, low, fixup) = if pc {
            (0x38, format!("{literal}2"), pc_word)
        } else {
            (
                0x28,
                base.clone(),
                super::direct_fpu::FIXUP_DIRECT_FPU_DISPLACEMENT,
            )
        };
        forms.push(MemoryForm {
            matches,
            mode,
            banked: false,
            low,
            extension: format!(";fixup:{fixup}{sep}{displacement}"),
        });
        for (index_class, long, qualifier) in [(0, 0, "W"), (0, 1, "L"), (1, 0, "W"), (1, 1, "L")] {
            forms.extend(brief_index_forms(
                ea,
                class,
                index_class,
                long,
                qualifier,
                pc_byte,
            ));
        }
    }
    forms
}

/// The current A-bit selects the upper address bank for simple memory EAs.
/// Keep these separate so consumers which have not implemented banked EA bits
/// cannot silently encode an A8-A15 operand as the lower bank.
fn banked_memory_forms(ea: u8) -> Vec<MemoryForm> {
    let item = MODE_SELECTOR_PLAN_TUPLE_ITEM_SEPARATOR;
    let sep = MODE_SELECTOR_PLAN_INPUT_SEPARATOR;
    let class = crate::m68080::CURRENT_ADDRESS_BANK_CLASS;
    let mut forms = Vec::new();
    for (mode, prefix) in [
        (0x10, MODE_SELECTOR_PLAN_INDIRECT_REGISTER_PREFIX),
        (0x18, MODE_SELECTOR_PLAN_UNARY_PLUS_INDIRECT_REGISTER_PREFIX),
        (
            0x20,
            MODE_SELECTOR_PLAN_UNARY_MINUS_INDIRECT_REGISTER_PREFIX,
        ),
    ] {
        let reg = format!("{prefix}{ea}.class{class}");
        forms.push(MemoryForm {
            matches: reg.clone(),
            mode,
            banked: true,
            low: format!("{MODE_SELECTOR_PLAN_VALUE_PROGRAM_PREFIX}{VALUE_ADDRESS_LOW}:{reg}"),
            extension: String::new(),
        });
    }
    let displacement = format!("{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_VALUE_PREFIX}{ea}{item}0");
    let base =
        format!("{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_REGISTER_PREFIX}{ea}{item}1.class{class}");
    forms.push(MemoryForm {
        matches: format!(
            "{base},{displacement},{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_ARITY_PREFIX}{ea}.value2"
        ),
        mode: 0x28,
        banked: true,
        low: format!("{MODE_SELECTOR_PLAN_VALUE_PROGRAM_PREFIX}{VALUE_ADDRESS_LOW}:{base}"),
        extension: format!(
            ";fixup:{}{sep}{displacement}",
            super::direct_fpu::FIXUP_DIRECT_FPU_DISPLACEMENT
        ),
    });
    forms
}

pub(super) fn vector_memory_forms(ea: u8, store: bool) -> impl Iterator<Item = MemoryForm> {
    memory_forms(ea, store)
        .into_iter()
        .chain(banked_memory_forms(ea))
}

/// A brief indexed EA admits an implicit scale of one or an explicit 1/2/4/8.
/// Keeping both in one recipe prevents multiplying the per-mnemonic rows.
fn brief_index_forms(
    ea: u8,
    class: u16,
    index_class: u16,
    long: u16,
    qualifier: &str,
    pc_byte: &str,
) -> [MemoryForm; 2] {
    let literal = MODE_SELECTOR_PLAN_LITERAL_PREFIX;
    let sep = MODE_SELECTOR_PLAN_INPUT_SEPARATOR;
    let item = MODE_SELECTOR_PLAN_TUPLE_ITEM_SEPARATOR;
    [true, false].map(|has_displacement| {
        let base_item = usize::from(has_displacement);
        let index_item = base_item + 1;
        let base = format!("{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_REGISTER_PREFIX}{ea}{item}{base_item}.class{class}");
        let displacement = if has_displacement {
            format!("{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_VALUE_PREFIX}{ea}{item}0")
        } else {
            format!("{literal}0")
        };
        let index = format!("{MODE_SELECTOR_PLAN_EXPR_PATH_PREFIX}{ea}/i/t{index_item}/q{qualifier}.c{index_class}");
        let scale = format!("{MODE_SELECTOR_PLAN_EXPR_PATH_PREFIX}{ea}/i/t{index_item}/si");
        let matches = format!("{base},{displacement},{index},{scale},{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_ARITY_PREFIX}{ea}.value{}", index_item+1);
        let bits = long * 0x800 + index_class * 0x8000;
        let (mode, low, extension) = if class == 8 && has_displacement {
            (0x38,format!("{literal}3"),format!(";encode:{}{sep}{index},{literal}{index_class},{literal}{long},{scale};fixup:{}{sep}{displacement}",super::direct_fpu::PARAM_DIRECT_FPU_PC_INDEX,pc_byte))
        } else {
            (
                if class == 8 { 0x38 } else { 0x30 },
                if class == 8 { format!("{literal}3") } else { base.clone() },
                format!(";encode:{}.{}{sep}{index},{scale},{displacement}", super::brief_index::EXTENSION, bits),
            )
        };
        MemoryForm { matches, mode, banked: false, low, extension }
    })
}

/// A full extension uses a three-item tuple with explicit W/L displacement
/// or a placeholder. Base and index suppression are independent; both may
/// not be suppressed together. No memory-indirect selector is emitted.
fn full_memory_forms(ea: u8, store: bool, pc_word: &str, pc_long: &str) -> Vec<MemoryForm> {
    let literal = MODE_SELECTOR_PLAN_LITERAL_PREFIX;
    let sep = MODE_SELECTOR_PLAN_INPUT_SEPARATOR;
    let item = MODE_SELECTOR_PLAN_TUPLE_ITEM_SEPARATOR;
    let path = MODE_SELECTOR_PLAN_EXPR_PATH_PREFIX;
    let mut forms = Vec::new();
    for class in [Some(1u16), Some(8), None] {
        if store && class == Some(8) {
            continue;
        }
        let base = class.map_or_else(
            || format!("{path}{ea}/i/t1/p"),
            |class| {
                format!(
                    "{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_REGISTER_PREFIX}{ea}{item}1.class{class}"
                )
            },
        );
        let (mode, low) = match class {
            Some(8) => (0x38, format!("{literal}3")),
            Some(_) => (0x30, base.clone()),
            None => (0x30, format!("{literal}0")),
        };
        for index_spec in [
            Some((0u16, 0u16, "W")),
            Some((0, 1, "L")),
            Some((1, 0, "W")),
            Some((1, 1, "L")),
            None,
        ] {
            if class.is_none() && index_spec.is_none() {
                continue;
            }
            let (index_match, index_value, scale, index_bits) = match index_spec {
                Some((index_class, long, qualifier)) => {
                    let index = format!("{path}{ea}/i/t2/q{qualifier}.c{index_class}");
                    let scale = format!("{path}{ea}/i/t2/si");
                    (
                        format!("{index},{scale}"),
                        index,
                        scale,
                        (long * 0x800) | (index_class * 0x8000),
                    )
                }
                None => (
                    format!("{path}{ea}/i/t2/p"),
                    format!("{literal}0"),
                    format!("{literal}0"),
                    0x40,
                ),
            };
            for (width, displacement_bits, fixup) in [
                (None, 0x10, None),
                (
                    Some("W"),
                    0x20,
                    Some(if class == Some(8) {
                        pc_word
                    } else {
                        FIXUP_FULL_WORD
                    }),
                ),
                (
                    Some("L"),
                    0x30,
                    Some(if class == Some(8) {
                        pc_long
                    } else {
                        FIXUP_FULL_LONG
                    }),
                ),
            ] {
                let displacement = width.map_or_else(
                    || format!("{path}{ea}/i/t0/p"),
                    |width| format!("indirect_tuple_member{ea}.item0.field{width}"),
                );
                let matches = format!("{base},{displacement},{index_match},{MODE_SELECTOR_PLAN_INDIRECT_TUPLE_ARITY_PREFIX}{ea}.value3");
                let bits =
                    0x100 | displacement_bits | index_bits | if class.is_none() { 0x80 } else { 0 };
                let mut extension =
                    format!(";encode:{FULL_EXTENSION}{sep}{literal}{bits},{index_value},{scale}");
                if let Some(fixup) = fixup {
                    extension.push_str(&format!(";fixup:{fixup}{sep}{displacement}"));
                }
                forms.push(MemoryForm {
                    matches,
                    mode,
                    banked: false,
                    low: low.clone(),
                    extension,
                });
            }
        }
    }
    forms
}

pub(super) fn selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let literal = MODE_SELECTOR_PLAN_LITERAL_PREFIX;
    let sep = MODE_SELECTOR_PLAN_INPUT_SEPARATOR;
    let shift = MODE_SELECTOR_PLAN_REGISTER_INDEX_SHIFT_SUFFIX;
    let mask = MODE_SELECTOR_PLAN_REGISTER_INDEX_MASK_SUFFIX;
    let a = format!("reg0.class{CURRENT_VECTOR_CLASS}");
    let b = format!("reg1.class{CURRENT_VECTOR_CLASS}");
    let d = format!("reg2.class{CURRENT_VECTOR_CLASS}");
    let b_high = format!("{b}{shift}4");
    let d_high = format!("{d}{shift}4");
    let b_low = format!("{b}{mask}15");
    let d_low = format!("{d}{mask}15");
    let mut selectors = Vec::new();
    for &(mnemonic, opcode) in CURRENT_VECTOR_THREE_OPCODES {
        let pair = crate::m68080::current_pair_opcode(opcode);
        let register_program = if pair {
            REGISTER_PAIR_WORDS
        } else {
            REGISTER_WORDS
        };
        let second = format!(
            ",{literal}{opcode},{b_low},{d_low}{}",
            if pair {
                format!(",{d}{mask}1")
            } else {
                String::new()
            }
        );
        selectors.push(ModeSelectorDescriptor {
            owner: owner.clone(), mnemonic: mnemonic.into(), shape_key: "register_register_register".into(), mode_key: "semantic".into(),
            operand_plan: format!("{MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX}{register_program}{sep}{a}{shift}4,{b_high},{d_high},{a}{mask}15{second}"),
            priority: 0, unstable_widen: false, width_rank: 0,
        });
        for ea in coprocessor_memory_forms(0, false) {
            let memory_program = memory_word_program(ea.banked, pair);
            selectors.push(ModeSelectorDescriptor {
                owner: owner.clone(),
                mnemonic: mnemonic.into(),
                shape_key: "direct_register_register".into(),
                mode_key: "semantic".into(),
                operand_plan: format!(
                    "{}{memory_program}{sep}{b_high},{d_high},{literal}{},{}{second}{}",
                    ea.prefix(),
                    ea.mode >> 3,
                    ea.low,
                    ea.extension
                ),
                priority: 0,
                unstable_widen: false,
                width_rank: 0,
            });
        }
    }
    selectors
}

pub(super) fn multiple_selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let literal = MODE_SELECTOR_PLAN_LITERAL_PREFIX;
    let sep = MODE_SELECTOR_PLAN_INPUT_SEPARATOR;
    let shift = MODE_SELECTOR_PLAN_REGISTER_INDEX_SHIFT_SUFFIX;
    let mask = MODE_SELECTOR_PLAN_REGISTER_INDEX_MASK_SUFFIX;
    let value = package::MODE_SELECTOR_PLAN_REQUIRED_VALUE_PROGRAM_PREFIX;
    let mut selectors = Vec::new();
    use crate::m68080::MultipleFile;
    for &(mnemonic, opcode, file, store) in crate::m68080::CURRENT_MULTIPLE_OPCODES {
        let (ea, reg, count, shape) = if store {
            (2, 0, 1, "register_immediate_direct")
        } else {
            (0, 1, 2, "direct_register_immediate")
        };
        let register = match file {
            MultipleFile::Vector => format!("reg{reg}.class{CURRENT_VECTOR_CLASS}"),
            MultipleFile::Data => format!("reg{reg}.classes0+12"),
            MultipleFile::Address => format!("reg{reg}.classes1+11"),
        };
        let high_count = format!("{value}{}:expr{count}", super::direct_fpu::REPEAT_HIGH);
        let low_count = format!("{value}{}:expr{count}", super::direct_fpu::REPEAT_LOW);
        {
            let reg_high = format!("{register}{shift}4");
            let reg_low = format!("{register}{mask}15");
            for address in coprocessor_memory_forms(ea, store) {
                let memory_program = memory_word_program(address.banked, false);
                selectors.push(ModeSelectorDescriptor {
                    owner:owner.clone(),mnemonic:mnemonic.into(),shape_key:shape.into(),mode_key:"semantic".into(),
                    // Prove the complete three-operand envelope before evaluation:
                    // the memory shape, independent register class and immediate repeat field.
                    operand_plan:format!("{MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX}match:_{sep}{},{register},{high_count};encode:{memory_program}{sep}{reg_high},{high_count},{literal}{},{},{literal}{opcode},{reg_low},{low_count}{}",address.matches,address.mode>>3,address.low,address.extension),
                    priority:0,unstable_widen:false,width_rank:0,
                });
            }
        }
    }
    selectors
}

pub(super) fn unary_selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let literal = MODE_SELECTOR_PLAN_LITERAL_PREFIX;
    let sep = MODE_SELECTOR_PLAN_INPUT_SEPARATOR;
    let seq = MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX;
    let shift = MODE_SELECTOR_PLAN_REGISTER_INDEX_SHIFT_SUFFIX;
    let mask = MODE_SELECTOR_PLAN_REGISTER_INDEX_MASK_SUFFIX;
    let d = format!("reg1.class{CURRENT_VECTOR_CLASS}");
    let mut selectors = Vec::new();
    for &(mnemonic, opcode, subop, scalar) in crate::m68080::CURRENT_VECTOR_UNARY_OPCODES {
        let second = format!(",{literal}{opcode},{literal}{subop},{d}{mask}15");
        {
            let a = if scalar {
                "reg0.classes0+12".into()
            } else {
                format!("reg0.class{CURRENT_VECTOR_CLASS}")
            };
            selectors.push(ModeSelectorDescriptor {
                owner:owner.clone(),mnemonic:mnemonic.into(),shape_key:"register_register".into(),mode_key:"semantic".into(),
                operand_plan:format!("{MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX}{REGISTER_WORDS}{sep}{a}{shift}4,{literal}0,{d}{shift}4,{a}{mask}15{second}"),priority:0,unstable_widen:false,width_rank:0,
            });
        }
        for a in coprocessor_memory_forms(0, false) {
            let memory_program = memory_word_program(a.banked, false);
            selectors.push(ModeSelectorDescriptor {
                owner: owner.clone(),
                mnemonic: mnemonic.into(),
                shape_key: "direct_register".into(),
                mode_key: "semantic".into(),
                operand_plan: format!(
                    "{}{memory_program}{sep}{literal}0,{d}{shift}4,{literal}{},{}{second}{}",
                    a.prefix(),
                    a.mode >> 3,
                    a.low,
                    a.extension
                ),
                priority: 0,
                unstable_widen: false,
                width_rank: 0,
            });
        }
        if scalar {
            let input=match mnemonic {
                "SPLATB"=>format!("{MODE_SELECTOR_PLAN_REQUIRED_VALUE_PROGRAM_PREFIX}{}:expr0",SPLAT_BYTE_VALUE),
                "SPLATW"=>format!("{MODE_SELECTOR_PLAN_REQUIRED_VALUE_PROGRAM_PREFIX}{VALUE_IMMEDIATE_WORD}:expr0"),
                _=>"expr0".to_string(),
            };
            let payload = if mnemonic == "SPLATL" {
                PARAM_SCALAR_LONG
            } else {
                PARAM_SCALAR_WORD
            };
            selectors.push(ModeSelectorDescriptor{
                owner:owner.clone(),mnemonic:mnemonic.into(),shape_key:"immediate_register".into(),mode_key:"semantic".into(),
                operand_plan:format!("{seq}match:_{sep}expr0,{d};encode:{MEMORY_WORDS}{sep}{literal}0,{d}{shift}4,{literal}7,{literal}4{second};encode:{payload}{sep}{input}"),
                priority:0,unstable_widen:false,width_rank:0,
            });
        }
    }
    selectors
}
pub(super) fn memory_selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let literal = MODE_SELECTOR_PLAN_LITERAL_PREFIX;
    let sep = MODE_SELECTOR_PLAN_INPUT_SEPARATOR;
    let shift = MODE_SELECTOR_PLAN_REGISTER_INDEX_SHIFT_SUFFIX;
    let mask = MODE_SELECTOR_PLAN_REGISTER_INDEX_MASK_SUFFIX;
    let b = format!("reg0.class{CURRENT_VECTOR_CLASS}");
    let mut selectors = Vec::new();
    for &(mnemonic, opcode, scalar) in crate::m68080::CURRENT_VECTOR_MEMORY_OPCODES {
        {
            let d = if scalar {
                "reg1.classes0+12".into()
            } else {
                format!("reg1.class{CURRENT_VECTOR_CLASS}")
            };
            for a in coprocessor_memory_forms(2, true) {
                let memory_program = memory_word_program(a.banked, false);
                selectors.push(ModeSelectorDescriptor{
                    owner:owner.clone(),mnemonic:mnemonic.into(),shape_key:"register_register_direct".into(),mode_key:"semantic".into(),
                    operand_plan:format!("{}{memory_program}{sep}{b}{shift}4,{d}{shift}4,{literal}{},{},{literal}{opcode},{b}{mask}15,{d}{mask}15{}",a.prefix(),a.mode>>3,a.low,a.extension),priority:0,unstable_widen:false,width_rank:0,
                });
            }
        }
    }
    selectors
}
