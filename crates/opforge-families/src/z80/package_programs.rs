// SPDX-License-Identifier: GPL-3.0-or-later

//! Native-ready Z80 recipes derived from the existing instruction and dialect tables.

use std::collections::BTreeSet;
use std::sync::LazyLock;

use opcore::tokenizer::Span;
use package::{
    compile_encoding_program, compile_value_program, EncodingEndian, EncodingFieldSpec,
    EncodingStep, ModeSelectorDescriptor, OpcpuCodecError, RegisterEncodingDescriptor,
    SemanticProgramDescriptor, SemanticProgramKind, ValueConstraint, ValueProgramDescriptor,
    ValueProgramSource, VALUE_VM_OPCODE_VERSION_V1,
};
use registry::registry::{CpuModule, FamilyModule};
use types::hierarchy::ScopedOwner;

use super::{
    extensions::{
        AbsoluteLoadForm, ABSOLUTE_LOAD_FORMS, CB_FORMS, CB_MEMORY_LANE, CB_PREFIX, IM_OPCODES,
    },
    module::{Z80CpuModule, CPU_ID},
    Z80CpuHandler, Z80_EXTENSION_TABLE,
};
use crate::intel8080::dialect::{
    classify_operand, find_mapping, map_register, map_zilog_to_canonical, OperandClass,
};
use crate::intel8080::module::{Intel8080FamilyModule, DIALECT_ZILOG, FAMILY_ID};
use crate::intel8080::package_programs::{
    byte_alu_register_base, byte_immediate_selector, byte_load_register_code, encoding_selector,
    BYTE_REGISTER_CLASS, ENCODING_BYTE_ALU_REGISTER, ENCODING_BYTE_LOAD, ENCODING_BYTE_MOVE,
    ENCODING_TRUNCATED_WORD, MEMORY_PSEUDO_CLASS,
};
use crate::intel8080::{
    is_index_register, lookup_instruction, ArgType, FamilyOperand, InstructionEntry,
    FAMILY_INSTRUCTION_TABLE,
};

const LOAD_PAIR_IMMEDIATE: &str = "enc.z80.lxi";
const ABSOLUTE_PAIR_OPCODE: &str = "enc.z80.absolute.pair";
const BYTE_OPCODE: &str = "enc.z80.load.opcode8";
const PREFIXED_OPCODE: &str = "enc.z80.load.opcode16";
const INDEX_DISPLACEMENT: &str = "enc.z80.indexed.displacement";
const INDEX_JUMP_ZERO: &str = "z80.indexed-jump.zero";
const INDEX_PREFIX: &str = "enc.z80.indexed.prefix";
const INDEX_AND_BYTE: &str = "enc.z80.indexed.displacement-byte";
const CB_BIT_OPCODE: &str = "enc.z80.cb-bit";
const CB_LOW_BYTE: &str = "scalar.z80.low-byte";
const OTHER_REGISTER_CLASS: u16 = 2;
const INDEX_REGISTER_CLASS: u16 = 3;
const MAPPED_PAIR_REGISTER_CLASS: u16 = 4;
const AF_REGISTER_CLASS: u16 = 5;
const HALF_INDEX_CLASSES: [(u8, u16); 2] = [(0xdd, 6), (0xfd, 7)];

fn owner() -> ScopedOwner {
    ScopedOwner::Cpu(CPU_ID.as_str().into())
}

fn shared_word_load_entries() -> impl Iterator<Item = (&'static InstructionEntry, &'static str)> {
    FAMILY_INSTRUCTION_TABLE
        .iter()
        .filter(|entry| entry.mnemonic == "LXI")
        .map(|entry| {
            let source = Intel8080FamilyModule
                .register_ids()
                .iter()
                .copied()
                .find(|name| {
                    classify_operand(name) == OperandClass::Reg16
                        && map_register(name) == Some(entry.reg1)
                })
                .expect("canonical LXI register needs a Zilog pair spelling");
            (entry, source)
        })
}

fn pair_immediate_base() -> u8 {
    let shift = ABSOLUTE_PAIR_FIELD.shift;
    let mask = 3 << shift;
    let mut entries = shared_word_load_entries().peekable();
    let base = entries.peek().expect("canonical LXI table").0.opcode & !mask;
    let mut lanes = BTreeSet::new();
    for (entry, source) in entries {
        assert!(entry.prefix.bytes().is_empty());
        assert_eq!(entry.arg_type, ArgType::Word);
        let lane = absolute_pair_lane(source) as u8;
        assert_eq!(entry.opcode, base | (lane << shift));
        assert!(lanes.insert(lane));
    }
    assert_eq!(lanes.len(), 4);
    base
}

fn cpu_load_entries() -> impl Iterator<Item = &'static InstructionEntry> {
    Z80_EXTENSION_TABLE
        .iter()
        .filter(|entry| entry.mnemonic == "LD")
}

fn index_load_entries() -> impl Iterator<Item = &'static InstructionEntry> {
    cpu_load_entries()
        .filter(|entry| entry.arg_type == ArgType::Word && is_index_register(entry.reg1))
}

fn index_prefix(entry: &InstructionEntry) -> u8 {
    match entry.prefix.bytes() {
        [prefix] => *prefix,
        _ => unreachable!("indexed LD uses a single index prefix"),
    }
}

static INDEX_PREFIX_FIELD: LazyLock<(u8, u8)> = LazyLock::new(|| {
    let mut entries = index_load_entries();
    let ix = entries.next().expect("first index word load");
    let iy = entries.next().expect("second index word load");
    assert!(entries.next().is_none() && ix.reg1 != iy.reg1);
    let first = index_prefix(ix);
    let changed = first ^ index_prefix(iy);
    assert!(
        changed.is_power_of_two(),
        "index prefixes must differ in one bit"
    );
    (first & !changed, changed.trailing_zeros() as u8)
});

fn index_register_code(name: &str) -> u16 {
    let entry = index_load_entries()
        .find(|entry| entry.reg1 == name)
        .expect("registered index has a canonical word load");
    u16::from((index_prefix(entry) >> INDEX_PREFIX_FIELD.1) & 1)
}

fn absolute_form(register: &str) -> &'static AbsoluteLoadForm {
    ABSOLUTE_LOAD_FORMS
        .iter()
        .find(|form| form.register == register)
        .expect("canonical absolute LD form")
}

struct AbsolutePairField {
    load: u16,
    store: u16,
    shift: u8,
    hl_lane: u8,
}

static ABSOLUTE_PAIR_FIELD: LazyLock<AbsolutePairField> = LazyLock::new(|| {
    let bc = absolute_form("BC");
    let de = absolute_form("DE");
    let prefix = bc.prefix.expect("canonical prefixed pair LD");
    let bit = bc.load ^ de.load;
    assert!(bit.is_power_of_two());
    assert_eq!(bit, bc.store ^ de.store);
    let shift = bit.trailing_zeros() as u8;
    let mask = 3 << shift;
    let load = bc.load & !mask;
    let store = bc.store & !mask;
    let mut lanes = BTreeSet::new();
    for form in ABSOLUTE_LOAD_FORMS
        .iter()
        .filter(|form| form.prefix == Some(prefix))
    {
        assert_eq!(form.load & !mask, load);
        assert_eq!(form.store & !mask, store);
        let lane = (form.load & mask) >> shift;
        assert_eq!((form.store & mask) >> shift, lane);
        assert!(lanes.insert(lane));
    }
    assert_eq!(lanes.len(), 3);
    let hl_lane = (0..4).find(|lane| !lanes.contains(lane)).unwrap();
    AbsolutePairField {
        load: u16::from_be_bytes([prefix, load]),
        store: u16::from_be_bytes([prefix, store]),
        shift,
        hl_lane,
    }
});

fn absolute_pair_lane(register: &str) -> u16 {
    let field = &*ABSOLUTE_PAIR_FIELD;
    let form = absolute_form(register);
    if form.prefix.is_none() {
        assert_eq!(register, "HL");
        return u16::from(field.hl_lane);
    }
    u16::from((form.load >> field.shift) & 3)
}

pub(super) fn register_encodings() -> Vec<RegisterEncodingDescriptor> {
    FAMILY_INSTRUCTION_TABLE
        .iter()
        .filter(|entry| entry.mnemonic == "MVI")
        .map(|entry| entry.reg1)
        .chain(shared_word_load_entries().map(|(_, source)| source))
        .chain(cpu_load_entries().flat_map(|entry| [entry.reg1, entry.reg2]))
        .filter(|name| !name.is_empty())
        .collect::<BTreeSet<_>>()
        .into_iter()
        .enumerate()
        .filter(|(_, name)| byte_load_register_code(name).is_none())
        .map(|(ordinal, name)| {
            let (class, index) = if is_index_register(name) {
                (INDEX_REGISTER_CLASS, index_register_code(name))
            } else if map_register(name).is_some() {
                (MAPPED_PAIR_REGISTER_CLASS, absolute_pair_lane(name))
            } else {
                (OTHER_REGISTER_CLASS, ordinal as u16)
            };
            RegisterEncodingDescriptor {
                owner: owner(),
                id: name.into(),
                class,
                index,
            }
        })
        .chain(["AF", "AF'"].into_iter().enumerate().map(|(index, id)| {
            RegisterEncodingDescriptor {
                owner: owner(),
                id: id.into(),
                class: AF_REGISTER_CLASS,
                index: index as u16,
            }
        }))
        .chain(Z80CpuModule.register_ids().iter().filter_map(|&id| {
            let (prefix, lane) = Z80CpuHandler::half_index_parts(id)?;
            let class = HALF_INDEX_CLASSES
                .iter()
                .find(|(value, _)| *value == prefix)
                .expect("registered half-index prefix")
                .1;
            Some(RegisterEncodingDescriptor {
                owner: owner(),
                id: id.into(),
                class,
                index: u16::from(lane),
            })
        }))
        .collect()
}

pub(super) fn mode_selectors() -> Vec<ModeSelectorDescriptor> {
    let owner = owner();
    let mut selectors = load_selectors(
        cpu_load_entries().map(|entry| (entry, entry.reg1)),
        owner.clone(),
    );
    selectors.extend(half_index_selectors(&owner));
    selectors.extend(zero_index_loads(&owner));
    selectors.extend(additive_index_loads(&owner));
    selectors.extend(indexed_memory_alu_selectors(&owner));
    selectors.extend(cb_selectors(&owner));
    selectors.extend(interrupt_mode_selectors(&owner));
    selectors.extend(absolute_load_selectors(&owner));
    selectors.extend(index_stack_selectors(&owner));
    selectors.extend(table_register_arithmetic_selectors(&owner));
    selectors.extend(exchange_selectors(&owner));
    selectors.extend(register_port_selectors(&owner));
    selectors.extend(
        crate::intel8080::package_programs::wrapped_immediate_output_selectors(
            &owner,
            register_encodings(),
        ),
    );
    selectors.extend(relative_branch_selectors(&owner));
    selectors.extend(index_jump_selectors(&owner));
    selectors.extend(
        crate::intel8080::package_programs::no_operand_mode_selectors(owner, Z80_EXTENSION_TABLE),
    );
    selectors
}

fn half_index_selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let mut selectors = Vec::new();
    for (prefix, class) in HALF_INDEX_CLASSES {
        let destination = format!("reg0.class{class}");
        let source = format!("reg1.class{class}");
        let prefix_plan = format!("encode:{BYTE_OPCODE}@literal:{prefix}");
        let move_row = |form: &str, predicates: &str, operands: &str| {
            byte_load_selector(
                owner,
                "register_register",
                format!("half-index.{class}.{form}"),
                format!("semv.sequence.v1:match:_@{predicates};{prefix_plan};encode:{ENCODING_BYTE_MOVE}@{operands}"),
            )
        };
        let same_index = format!("{destination},{source}");
        selectors.push(move_row("pair", &same_index, &same_index));
        // Ordinary H/L spellings are illegal with half-index registers.
        // Match each ordinary partner admitted by the CPU handler.
        for &name in Intel8080FamilyModule.register_ids() {
            let Some(lane) = Z80CpuHandler::half_index_reg_code(prefix, name) else {
                continue;
            };
            selectors.extend([
                move_row(
                    &format!("to-{name}"),
                    &format!("named_register0={name},{source}"),
                    &format!("literal:{lane},{source}"),
                ),
                move_row(
                    &format!("from-{name}"),
                    &format!("{destination},named_register1={name}"),
                    &format!("{destination},literal:{lane}"),
                ),
            ]);
        }
        selectors.push(byte_load_selector(
            owner,
            "register_direct",
            format!("half-index.{class}.immediate"),
            format!("semv.sequence.v1:{prefix_plan};encode:{ENCODING_BYTE_LOAD}@{destination},scalar_expr1"),
        ));

        for &name in Z80CpuModule.register_ids() {
            let Some((reg_prefix, lane)) = Z80CpuHandler::half_index_parts(name) else {
                continue;
            };
            if reg_prefix != prefix {
                continue;
            }
            let alias = ["H", "L"]
                .into_iter()
                .find(|alias| byte_load_register_code(alias) == Some(u16::from(lane)))
                .expect("half-index register replaces an H/L lane");
            for (mnemonic, canonical) in [("INC", "INR"), ("DEC", "DCR")] {
                let entry = lookup_instruction(canonical, Some(alias), None)
                    .expect("canonical byte increment or decrement");
                let opcode = u16::from_be_bytes([prefix, entry.opcode]);
                selectors.push(encoding_selector(
                    owner,
                    mnemonic,
                    "register",
                    &format!("half-index.{name}"),
                    Some(&format!("named_register0={name}")),
                    PREFIXED_OPCODE,
                    &format!("literal:{opcode}"),
                ));
            }
        }

        for (mnemonic, mapping_arity, allows_bare) in [
            ("ADD", 2, false),
            ("ADC", 2, false),
            ("SUB", 2, true),
            ("SBC", 2, false),
            ("AND", 1, true),
            ("XOR", 1, true),
            ("OR", 1, true),
            ("CP", 1, true),
        ] {
            let mapping = find_mapping(mnemonic, mapping_arity, false)
                .expect("canonical accumulator byte-register mapping");
            let base = byte_alu_register_base(mapping.canonical);
            let alu_row = |shape: &str, form: &str, operands: &str, accumulator: &str| {
                ModeSelectorDescriptor {
                    owner: owner.clone(),
                    mnemonic: mnemonic.into(),
                    shape_key: shape.into(),
                    mode_key: format!("half-index.{class}.{form}"),
                    operand_plan: format!(
                        "semv.sequence.v1:{accumulator}{prefix_plan};encode:{ENCODING_BYTE_ALU_REGISTER}@literal:{base},{operands}"
                    ),
                    priority: 0,
                    unstable_widen: false,
                    width_rank: 0,
                }
            };
            selectors.push(alu_row(
                "register_register",
                "accumulator",
                &source,
                "match:_@named_register0=A;",
            ));
            if allows_bare {
                selectors.push(alu_row("register", "bare", &destination, ""));
            }
        }
    }
    selectors
}

fn index_stack_selectors(owner: &ScopedOwner) -> impl Iterator<Item = ModeSelectorDescriptor> + '_ {
    Z80_EXTENSION_TABLE
        .iter()
        .filter(|entry| matches!(entry.mnemonic, "PUSH" | "POP") && is_index_register(entry.reg1))
        .map(move |entry| {
            assert_eq!(
                (entry.num_regs, entry.reg2, entry.arg_type),
                (1, "", ArgType::None)
            );
            assert_eq!(entry.prefix.bytes().len(), 1);
            let register = entry.reg1;
            table_opcode_selector(
                owner,
                entry,
                "register",
                format!("stack.{}.{}", entry.mnemonic, register),
                &format!("named_register0={register}"),
                "",
            )
        })
}

fn table_register_arithmetic_selectors(
    owner: &ScopedOwner,
) -> impl Iterator<Item = ModeSelectorDescriptor> + '_ {
    Z80_EXTENSION_TABLE.iter().filter_map(move |entry| {
        let (shape, predicates) = match (entry.mnemonic, entry.reg1, entry.num_regs) {
            ("INC" | "DEC", index, 1) if is_index_register(index) => {
                assert!(entry.reg2.is_empty());
                ("register", format!("named_register0={index}"))
            }
            ("ADD", index, 2) if is_index_register(index) => (
                "register_register",
                format!("named_register0={index},named_register1={}", entry.reg2),
            ),
            ("ADC" | "SBC", "HL", 2) => (
                "register_register",
                format!("named_register0=HL,named_register1={}", entry.reg2),
            ),
            _ => return None,
        };
        assert_eq!(entry.arg_type, ArgType::None);
        Some(table_opcode_selector(
            owner,
            entry,
            shape,
            format!(
                "arithmetic.{}.{}.{}",
                entry.mnemonic, entry.reg1, entry.reg2
            ),
            &predicates,
            "",
        ))
    })
}

fn exchange_selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let mut selectors = Vec::new();
    for entry in Z80_EXTENSION_TABLE
        .iter()
        .filter(|entry| entry.mnemonic == "EX")
    {
        assert_eq!((entry.num_regs, entry.arg_type), (2, ArgType::None));
        match (entry.reg1, entry.reg2) {
            ("AF", "AF") => {
                // The Z80 handler normalizes the prime on either register.
                for left in ["AF", "AF'"] {
                    for right in ["AF", "AF'"] {
                        selectors.push(table_opcode_selector(
                            owner,
                            entry,
                            "register_register",
                            format!("exchange.{left}.{right}"),
                            &format!("named_register0={left},named_register1={right}"),
                            "",
                        ));
                    }
                }
            }
            ("SP", index) if is_index_register(index) => {
                // These two source shapes resolve to the same SP table key.
                for (shape, sp) in [
                    ("register_register", "named_register0=SP"),
                    ("direct_register", "xp1:0/i/nSP"),
                ] {
                    selectors.push(table_opcode_selector(
                        owner,
                        entry,
                        shape,
                        format!("exchange.sp.{index}.{shape}"),
                        &format!("{sp},named_register1={index}"),
                        "",
                    ));
                }
            }
            _ => unreachable!("unclassified Z80 exchange table entry"),
        }
    }
    selectors
}

// C and M already have numeric byte/memory register bindings. Exact named
// predicates can bind the other condition spellings without making them
// registers, leaving those spellings available in scalar expressions.
fn conditional_branch_shape(condition: &str) -> &'static str {
    if byte_load_register_code(condition).is_some() {
        "register_direct"
    } else {
        "direct_direct"
    }
}

fn relative_branch_selectors(
    owner: &ScopedOwner,
) -> impl Iterator<Item = ModeSelectorDescriptor> + '_ {
    use crate::intel8080::package_programs::FIXUP_Z80_RELATIVE_BYTE;

    Z80_EXTENSION_TABLE
        .iter()
        .filter(|entry| entry.arg_type == ArgType::Relative)
        .map(move |entry| {
            assert!(entry.prefix.bytes().is_empty() && entry.reg2.is_empty());
            let slot = entry.num_regs;
            let (shape, predicates) = match slot {
                0 => {
                    assert!(entry.reg1.is_empty());
                    ("direct", "scalar_expr0".to_owned())
                }
                1 => (
                    conditional_branch_shape(entry.reg1),
                    format!("named_register0={},scalar_expr1", entry.reg1),
                ),
                _ => unreachable!("Z80 relative branch takes at most one condition"),
            };
            table_opcode_selector(
                owner,
                entry,
                shape,
                format!("relative.{}.{}", entry.mnemonic, entry.reg1),
                &predicates,
                &format!(";fixup:{FIXUP_Z80_RELATIVE_BYTE}@expr{slot}"),
            )
        })
}

fn index_jump_selectors(owner: &ScopedOwner) -> impl Iterator<Item = ModeSelectorDescriptor> + '_ {
    let mut entries = Z80_EXTENSION_TABLE
        .iter()
        .filter(|entry| entry.mnemonic == "JP" && is_index_register(entry.reg1));
    let ix = entries.next().expect("indexed JP table must include IX");
    let iy = entries.next().expect("indexed JP table must include IY");
    assert!(entries.next().is_none() && ix.reg1 != iy.reg1);
    assert_eq!(ix.opcode, iy.opcode);
    let opcode = ix.opcode;
    let exact = [ix, iy].into_iter().flat_map(move |entry| {
        assert_eq!(
            (entry.num_regs, entry.reg2, entry.arg_type),
            (1, "", ArgType::None)
        );
        let index = entry.reg1;
        [
            ("direct", format!("xp1:0/i/n{index}")),
            ("register", format!("named_register0={index}")),
        ]
        .map(|(shape, predicate)| {
            table_opcode_selector(
                owner,
                entry,
                shape,
                format!("jump.{index}.{shape}"),
                &predicate,
                "",
            )
        })
    });
    exact.chain(
        [("add", IndexOperandForm::Add), ("sub", IndexOperandForm::Subtract)]
            .map(move |(name, form)| {
                let IndexOperand { base, displacement } = form.project(0);
                ModeSelectorDescriptor {
                    owner: owner.clone(),
                    mnemonic: "JP".into(),
                    shape_key: "direct".into(),
                    mode_key: format!("jump.indexed.{name}"),
                    operand_plan: format!(
                        "semv.sequence.v1:match:_@{base},value_program:{INDEX_JUMP_ZERO}:{displacement};encode:{INDEX_PREFIX}@{base};encode:{BYTE_OPCODE}@literal:{opcode}"
                    ),
                    priority: 0,
                    unstable_widen: false,
                    width_rank: 0,
                }
            }),
    )
}

fn register_port_selectors(
    owner: &ScopedOwner,
) -> impl Iterator<Item = ModeSelectorDescriptor> + '_ {
    Z80_EXTENSION_TABLE
        .iter()
        .filter_map(|entry| {
            let (shape, port_slot, register, register_slot) =
                match (entry.mnemonic, entry.reg1, entry.reg2) {
                    ("IN", register, "C") => ("register_direct", 1, register, 0),
                    ("OUT", "C", register) => ("direct_register", 0, register, 1),
                    _ => return None,
                };
            assert_eq!((entry.num_regs, entry.arg_type), (2, ArgType::None));
            Some((entry, shape, port_slot, register, register_slot))
        })
        .flat_map(move |(entry, shape, port_slot, register, register_slot)| {
            // The CPU table accepts the wrapped register and its bare alias.
            [
                (shape, format!("xp1:{port_slot}/i/nC")),
                ("register_register", format!("named_register{port_slot}=C")),
            ]
            .map(|(shape, port)| {
                table_opcode_selector(
                    owner,
                    entry,
                    shape,
                    format!("port.c.{register}.{shape}"),
                    &format!("{port},named_register{register_slot}={register}"),
                    "",
                )
            })
        })
}

fn table_opcode_selector(
    owner: &ScopedOwner,
    entry: &InstructionEntry,
    shape: &str,
    mode_key: String,
    predicates: &str,
    trailing_plan: &str,
) -> ModeSelectorDescriptor {
    let (program, opcode) = match entry.prefix.bytes() {
        [] => (BYTE_OPCODE, u16::from(entry.opcode)),
        [prefix] => (PREFIXED_OPCODE, u16::from_be_bytes([*prefix, entry.opcode])),
        _ => unreachable!("literal Z80 table entry has at most one prefix"),
    };
    ModeSelectorDescriptor {
        owner: owner.clone(),
        mnemonic: entry.mnemonic.into(),
        shape_key: shape.into(),
        mode_key,
        operand_plan: format!(
            "semv.sequence.v1:match:_@{predicates};encode:{program}@literal:{opcode}{trailing_plan}"
        ),
        priority: 0,
        unstable_widen: false,
        width_rank: 0,
    }
}

fn absolute_load_selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let pair = &*ABSOLUTE_PAIR_FIELD;
    let hl = absolute_form("HL");
    let ix = absolute_form("IX");
    let iy = absolute_form("IY");
    assert_eq!((ix.load, ix.store), (iy.load, iy.store));
    for form in [ix, iy] {
        let (base, shift) = *INDEX_PREFIX_FIELD;
        assert_eq!(
            form.prefix,
            Some(base | (index_register_code(form.register) as u8) << shift)
        );
    }
    [("register_direct", 0, 1, pair.load, hl.load, ix.load),
     ("direct_register", 1, 0, pair.store, hl.store, ix.store)]
        .into_iter().flat_map(|(shape, register, address, pair, hl, index)| {
            let indirect = format!("absolute_value{address}.index_class{INDEX_REGISTER_CLASS}");
            let mut pair_row = byte_load_selector(
                owner, shape, format!("absolute.p{register}"),
                format!("semv.inputs.v1:{ABSOLUTE_PAIR_OPCODE}@literal:{pair},reg{register}.class{MAPPED_PAIR_REGISTER_CLASS},{indirect}"),
            );
            // The short HL encoding has precedence over the prefixed pair lane.
            pair_row.priority = 1;
            [
                byte_load_selector(
                    owner, shape, format!("absolute.h{register}"),
                    format!("semv.sequence.v1:match:_@named_register{register}=HL;encode:{BYTE_OPCODE}@literal:{hl};encode:{ENCODING_TRUNCATED_WORD}@{indirect}"),
                ),
                pair_row,
                byte_load_selector(
                    owner, shape, format!("absolute.i{register}"),
                    format!("semv.sequence.v1:encode:{INDEX_PREFIX}@reg{register}.class{INDEX_REGISTER_CLASS};encode:{BYTE_OPCODE}@literal:{index};encode:{ENCODING_TRUNCATED_WORD}@{indirect}"),
                ),
            ]
        }).collect()
}

pub(crate) fn zilog_mode_selectors() -> Vec<ModeSelectorDescriptor> {
    let owner = ScopedOwner::Dialect(DIALECT_ZILOG.into());
    let pairs = MAPPED_PAIR_REGISTER_CLASS;
    let mut selectors = vec![byte_load_selector(
        &owner,
        "register_direct",
        "load.word".into(),
        format!("semv.inputs.v1:{LOAD_PAIR_IMMEDIATE}@reg0.class{pairs},scalar_expr1"),
    )];
    // The canonical MOV table excludes the memory-to-memory pair.
    let byte = BYTE_REGISTER_CLASS;
    let mem = MEMORY_PSEUDO_CLASS;
    selectors.extend([(byte, byte), (byte, mem), (mem, byte)].map(|(dst, src)| {
        byte_load_selector(
            &owner,
            "register_register",
            format!("load.byte-move.{dst}.{src}"),
            format!("semv.inputs.v1:{ENCODING_BYTE_MOVE}@reg0.class{dst},reg1.class{src}"),
        )
    }));
    selectors.extend([byte, mem].map(|dst| {
        byte_load_selector(
            &owner,
            "register_direct",
            format!("load.byte-immediate.{dst}"),
            format!("semv.inputs.v1:{ENCODING_BYTE_LOAD}@reg0.class{dst},scalar_expr1"),
        )
    }));
    selectors.extend(wrapped_hl_loads(&owner));
    selectors.extend(zilog_add_selectors(&owner));
    selectors.extend(zilog_bare_register_selectors(&owner));
    selectors.extend(zilog_bare_immediate_selectors(&owner));
    selectors.extend(zilog_explicit_immediate_selectors(&owner));
    selectors.extend(zilog_inc_dec_selectors(&owner));
    selectors.push(zilog_immediate_input_selector(&owner));
    selectors.extend(zilog_control_selectors(&owner));
    selectors.extend(zilog_register_control_selectors(&owner));
    selectors
}

fn zilog_control_selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    use crate::intel8080::dialect::map_condition;

    // The same spelling is a sign-conditioned jump in the Intel dialect.
    let mapping = find_mapping("JP", 0, true).expect("bare Zilog jump mapping");
    let jump = lookup_instruction(mapping.canonical, None, None)
        .expect("canonical bare Zilog jump opcode");
    let mut bare = table_opcode_selector(
        owner,
        jump,
        "direct",
        "zilog.bare-jump".into(),
        "scalar_expr0",
        &format!(";encode:{ENCODING_TRUNCATED_WORD}@scalar_expr0"),
    );
    bare.mnemonic = mapping.from.into();
    let mut selectors = vec![bare];
    for (mnemonic, has_target) in [("JP", true), ("CALL", true), ("RET", false)] {
        let mapping = find_mapping(mnemonic, 1, has_target).expect("Zilog condition mapping");
        for entry in FAMILY_INSTRUCTION_TABLE {
            let Some(condition) = entry
                .mnemonic
                .strip_prefix(mapping.canonical)
                .and_then(map_condition)
            else {
                continue;
            };
            let span = Span::default();
            let mut source = vec![FamilyOperand::Condition(condition.into(), span)];
            let condition_predicate = format!("named_register0={condition}");
            let (shape, predicates, target, arg_type) = if has_target {
                source.push(FamilyOperand::Immediate(opcore::parser::Expr::Number(
                    "0".into(),
                    span,
                )));
                (
                    conditional_branch_shape(condition),
                    format!("{condition_predicate},scalar_expr1"),
                    format!(";encode:{ENCODING_TRUNCATED_WORD}@scalar_expr1"),
                    ArgType::Word,
                )
            } else {
                (
                    if byte_load_register_code(condition).is_some() {
                        "register"
                    } else {
                        "direct"
                    },
                    condition_predicate,
                    String::new(),
                    ArgType::None,
                )
            };
            let (canonical, operands) = map_zilog_to_canonical(mnemonic, &source)
                .expect("Zilog conditional control mapping");
            assert_eq!(canonical, entry.mnemonic);
            assert_eq!(operands.len(), usize::from(has_target));
            assert_eq!((entry.num_regs, entry.arg_type), (0, arg_type));
            let mut selector = table_opcode_selector(
                owner,
                entry,
                shape,
                format!("zilog.{}.{}", mnemonic.to_ascii_lowercase(), condition),
                &predicates,
                &target,
            );
            selector.mnemonic = mnemonic.into();
            selectors.push(selector);
        }
    }
    selectors
}

fn zilog_register_control_selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    [
        ("JP", "hl.indirect", &["(HL)"][..], "direct", "xp1:0/i/nHL"),
        (
            "JP",
            "hl.bare",
            &["HL"][..],
            "register",
            "named_register0=HL",
        ),
        (
            "EX",
            "sp-hl",
            &["(SP)", "HL"][..],
            "direct_register",
            "xp1:0/i/nSP,named_register1=HL",
        ),
        (
            "EX",
            "hl-sp",
            &["HL", "(SP)"][..],
            "register_direct",
            "named_register0=HL,xp1:1/i/nSP",
        ),
        (
            "EX",
            "de-hl",
            &["DE", "HL"][..],
            "register_register",
            "named_register0=DE,named_register1=HL",
        ),
        (
            "EX",
            "hl-de",
            &["HL", "DE"][..],
            "register_register",
            "named_register0=HL,named_register1=DE",
        ),
    ]
    .into_iter()
    .map(|(mnemonic, form, operands, shape, predicates)| {
        let span = Span::default();
        let source = operands
            .iter()
            .map(|name| {
                if let Some(name) = name
                    .strip_prefix('(')
                    .and_then(|name| name.strip_suffix(')'))
                {
                    FamilyOperand::Indirect(name.into(), span)
                } else {
                    FamilyOperand::Register((*name).into(), span)
                }
            })
            .collect::<Vec<_>>();
        let (canonical, operands) =
            map_zilog_to_canonical(mnemonic, &source).expect("Zilog register control mapping");
        assert!(operands.is_empty());
        let entry = lookup_instruction(&canonical, None, None).expect("Intel control table entry");
        assert_eq!((entry.num_regs, entry.arg_type), (0, ArgType::None));
        let mut selector = table_opcode_selector(
            owner,
            entry,
            shape,
            format!("zilog.control.{form}"),
            predicates,
            "",
        );
        selector.mnemonic = mnemonic.into();
        selector
    })
    .collect()
}

fn zilog_immediate_input_selector(owner: &ScopedOwner) -> ModeSelectorDescriptor {
    byte_immediate_selector(
        owner,
        "IN",
        "register_direct",
        "port.wrapped-immediate",
        Some("named_register0=A"),
        "IN",
        "indirect_value1",
    )
}

fn zilog_inc_dec_selectors(
    owner: &ScopedOwner,
) -> impl Iterator<Item = ModeSelectorDescriptor> + '_ {
    ["INC", "DEC"].into_iter().flat_map(move |mnemonic| {
        Intel8080FamilyModule
            .register_ids()
            .iter()
            .copied()
            .chain(["(HL)"])
            .filter_map(move |name| {
                let span = Span::default();
                let (operand, shape, form, predicate) = if name == "(HL)" {
                    (
                        FamilyOperand::Indirect("HL".into(), span),
                        "direct",
                        "wrapped-hl",
                        "xp1:0/i/nHL".to_owned(),
                    )
                } else {
                    (
                        FamilyOperand::Register(name.into(), span),
                        "register",
                        name,
                        format!("named_register0={name}"),
                    )
                };
                let (canonical, operands) = map_zilog_to_canonical(mnemonic, &[operand])?;
                let [FamilyOperand::Register(register, _)] = operands.as_slice() else {
                    unreachable!("Zilog INC/DEC maps to a single Intel register");
                };
                let entry = lookup_instruction(&canonical, Some(register), None)?;
                assert_eq!((entry.num_regs, entry.arg_type), (1, ArgType::None));
                assert!(entry.prefix.bytes().is_empty());
                Some(encoding_selector(
                    owner,
                    mnemonic,
                    shape,
                    &format!("inc-dec.{form}"),
                    Some(&predicate),
                    BYTE_OPCODE,
                    &format!("literal:{}", entry.opcode),
                ))
            })
    })
}

fn zilog_bare_register_selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    use crate::intel8080::dialect::OperandTransform;

    let mut selectors = Vec::new();
    for mnemonic in ["AND", "OR", "XOR", "CP"] {
        let mapping = find_mapping(mnemonic, 1, false).expect("Zilog bare byte-register mapping");
        assert_eq!(
            (
                mapping.transform,
                mapping.canonical_regs,
                mapping.canonical_has_imm
            ),
            (OperandTransform::Identity, 1, false),
        );
        let base = byte_alu_register_base(mapping.canonical);
        for (wrapped, shape) in [(false, "register"), (true, "direct")] {
            let form = if wrapped { "wrapped" } else { "bare" };
            let mut add_selector = |role: &str, predicate: Option<&str>, operand: &str| {
                selectors.push(encoding_selector(
                    owner,
                    mnemonic,
                    shape,
                    &format!("alu.{form}.{role}"),
                    predicate,
                    ENCODING_BYTE_ALU_REGISTER,
                    &format!("literal:{base},{operand}"),
                ));
            };
            for class in [BYTE_REGISTER_CLASS, MEMORY_PSEUDO_CLASS] {
                let operand = if wrapped {
                    format!("xp1:0/i/r{class}")
                } else {
                    format!("reg0.class{class}")
                };
                add_selector(&format!("class{class}"), None, &operand);
            }
            // Pair spellings can map to byte lanes. These are exact because the
            // pair register's encoding index is for word instructions.
            for &name in Intel8080FamilyModule.register_ids() {
                if byte_load_register_code(name).is_some() {
                    continue;
                }
                let span = Span::default();
                let (source, predicate) = if wrapped {
                    (
                        FamilyOperand::Indirect(name.into(), span),
                        format!("xp1:0/i/n{name}"),
                    )
                } else {
                    (
                        FamilyOperand::Register(name.into(), span),
                        format!("named_register0={name}"),
                    )
                };
                let Some((_, operands)) = map_zilog_to_canonical(mnemonic, &[source]) else {
                    continue;
                };
                let [FamilyOperand::Register(register, _)] = operands.as_slice() else {
                    unreachable!("Zilog accumulator ALU maps to a single Intel register");
                };
                if let Some(lane) = byte_load_register_code(register) {
                    add_selector(name, Some(&predicate), &format!("literal:{lane}"));
                }
            }
        }
    }
    selectors
}

fn zilog_bare_immediate_selectors(owner: &ScopedOwner) -> [ModeSelectorDescriptor; 5] {
    use crate::intel8080::dialect::OperandTransform;

    [
        ("SUB", "SUI"),
        ("AND", "ANI"),
        ("OR", "ORI"),
        ("XOR", "XRI"),
        ("CP", "CPI"),
    ]
    .map(|(mnemonic, canonical)| {
        let mapping = find_mapping(mnemonic, 0, true).expect("Zilog bare byte-immediate mapping");
        assert_eq!(
            (mapping.canonical, mapping.transform),
            (canonical, OperandTransform::Identity)
        );
        byte_immediate_selector(
            owner,
            mapping.from,
            "direct",
            &format!("{}.immediate", mapping.from.to_ascii_lowercase()),
            None,
            mapping.canonical,
            "scalar_expr0",
        )
    })
}

fn zilog_explicit_immediate_selectors(
    owner: &ScopedOwner,
) -> impl Iterator<Item = ModeSelectorDescriptor> + '_ {
    use crate::intel8080::dialect::OperandTransform;

    [("SUB", "SUI"), ("ADC", "ACI"), ("SBC", "SBI")]
        .into_iter()
        .flat_map(move |(mnemonic, canonical)| {
            let mapping =
                find_mapping(mnemonic, 1, true).expect("Zilog explicit byte-immediate mapping");
            assert_eq!(
                (mapping.canonical, mapping.transform),
                (canonical, OperandTransform::DropFirst)
            );
            let form = mapping.from.to_ascii_lowercase();
            [
                BYTE_REGISTER_CLASS,
                MEMORY_PSEUDO_CLASS,
                MAPPED_PAIR_REGISTER_CLASS,
            ]
            .map(|class| {
                byte_immediate_selector(
                    owner,
                    mapping.from,
                    "register_direct",
                    &format!("{form}.mapped.{class}.immediate"),
                    Some(&format!("reg0.class{class}")),
                    mapping.canonical,
                    "scalar_expr1",
                )
            })
        })
}

fn zilog_add_selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    use crate::intel8080::dialect::OperandTransform;

    let register = find_mapping("ADD", 2, false).expect("Zilog ADD register mapping");
    let immediate = find_mapping("ADD", 1, true).expect("Zilog ADD immediate mapping");
    assert_eq!(
        (register.canonical, register.transform),
        ("ADD", OperandTransform::DropFirst)
    );
    assert_eq!(
        (immediate.canonical, immediate.transform),
        ("ADI", OperandTransform::DropFirst)
    );
    let memory = map_register("(HL)")
        .and_then(byte_load_register_code)
        .expect("canonical ADD memory code");
    let base = byte_alu_register_base(register.canonical);
    let memory = format!("literal:{base},literal:{memory}");
    let mut selectors = vec![encoding_selector(
        owner,
        register.from,
        "direct",
        "add.wrapped",
        Some("xp1:0/i/nHL"),
        ENCODING_BYTE_ALU_REGISTER,
        &memory,
    )];
    for class in [
        BYTE_REGISTER_CLASS,
        MEMORY_PSEUDO_CLASS,
        MAPPED_PAIR_REGISTER_CLASS,
    ] {
        let destination = format!("reg0.class{class}");
        // Only byte sources are admitted here. The pair-to-pair HL form
        // follows the dialect's earlier DAD mapping.
        for source_class in [BYTE_REGISTER_CLASS, MEMORY_PSEUDO_CLASS] {
            selectors.push(encoding_selector(
                owner,
                register.from,
                "register_register",
                &format!("add.mapped.{class}.{source_class}"),
                Some(&destination),
                ENCODING_BYTE_ALU_REGISTER,
                &format!("literal:{base},reg1.class{source_class}"),
            ));
        }
        selectors.push(encoding_selector(
            owner,
            register.from,
            "register_direct",
            &format!("add.mapped.{class}.wrapped"),
            Some(&format!("{destination},xp1:1/i/nHL")),
            ENCODING_BYTE_ALU_REGISTER,
            &memory,
        ));
        selectors.push(byte_immediate_selector(
            owner,
            immediate.from,
            "register_direct",
            &format!("add.mapped.{class}.immediate"),
            Some(&destination),
            immediate.canonical,
            "scalar_expr1",
        ));
    }
    selectors
}

#[derive(Clone, Copy)]
enum IndexOperandForm {
    Zero,
    Add,
    Subtract,
}

struct IndexOperand {
    base: String,
    displacement: String,
}

impl IndexOperandForm {
    fn project(self, ordinal: u8) -> IndexOperand {
        let index = INDEX_REGISTER_CLASS;
        let (base, displacement) = match self {
            Self::Zero => (format!("xp1:{ordinal}/i/r{index}"), "literal:0".into()),
            Self::Add => (
                format!("xp1:{ordinal}/i/al/r{index}"),
                format!("xp1:{ordinal}/i/ar/w8"),
            ),
            Self::Subtract => (
                format!("xp1:{ordinal}/i/sl/r{index}"),
                format!("xp1:{ordinal}/i/sr/v8"),
            ),
        };
        IndexOperand { base, displacement }
    }

    fn displacement_program(self) -> &'static str {
        match self {
            Self::Zero => BYTE_OPCODE,
            Self::Add | Self::Subtract => INDEX_DISPLACEMENT,
        }
    }
}

fn indexed_memory_alu_selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    // The indexed selector accepts the bare operand or an explicit A.
    // Increment and decrement take only one operand.
    let operations: [(&str, &str, &[u8]); 10] = [
        ("INC", "INR", &[0]),
        ("DEC", "DCR", &[0]),
        ("ADD", "ADD", &[0, 1]),
        ("ADC", "ADC", &[0, 1]),
        ("SUB", "SUB", &[0, 1]),
        ("SBC", "SBB", &[0, 1]),
        ("AND", "ANA", &[0, 1]),
        ("XOR", "XRA", &[0, 1]),
        ("OR", "ORA", &[0, 1]),
        ("CP", "CMP", &[0, 1]),
    ];
    let memory = map_register("(HL)").expect("Zilog memory alias");
    let mut selectors = Vec::new();
    for (mnemonic, canonical, ordinals) in operations {
        let entry = lookup_instruction(canonical, Some(memory), None)
            .expect("canonical indexed memory ALU opcode");
        assert_eq!(
            (entry.num_regs, entry.reg2, entry.arg_type),
            (1, "", ArgType::None)
        );
        assert!(entry.prefix.bytes().is_empty());
        for &ordinal in ordinals {
            let (shape, accumulator) = if ordinal == 0 {
                ("direct", "")
            } else {
                ("register_direct", "named_register0=A,")
            };
            for (name, form) in [
                ("zero", IndexOperandForm::Zero),
                ("add", IndexOperandForm::Add),
                ("sub", IndexOperandForm::Subtract),
            ] {
                let IndexOperand { base, displacement } = form.project(ordinal);
                let displacement_program = form.displacement_program();
                let opcode = entry.opcode;
                selectors.push(ModeSelectorDescriptor {
                    owner: owner.clone(),
                    mnemonic: mnemonic.into(),
                    shape_key: shape.into(),
                    mode_key: format!("alu.indexed.{ordinal}.{name}"),
                    operand_plan: format!(
                        "semv.sequence.v1:match:_@{accumulator}{base};encode:{INDEX_PREFIX}@{base};encode:{BYTE_OPCODE}@literal:{opcode};encode:{displacement_program}@{displacement}"
                    ),
                    priority: 0,
                    unstable_widen: false,
                    width_rank: 0,
                });
            }
        }
    }
    selectors
}

fn cb_selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let mut selectors = Vec::new();
    let prefix = format!("encode:{BYTE_OPCODE}@literal:{CB_PREFIX}");
    let memory = format!("literal:{CB_MEMORY_LANE}");
    for (mnemonic, opcode, has_bit) in CB_FORMS {
        let target = u8::from(has_bit);
        let (register_shape, indirect_shape) = if has_bit {
            ("direct_register", "direct_direct")
        } else {
            ("register", "direct")
        };
        let mut row = |form: &str, shape: &str, preceding: &str, lane: &str| {
            let opcode_plan = if has_bit {
                format!(
                    "encode:{CB_BIT_OPCODE}@literal:{opcode},required_value_program:{CB_LOW_BYTE}:scalar_expr0,{lane}"
                )
            } else {
                format!("encode:{ENCODING_BYTE_ALU_REGISTER}@literal:{opcode},{lane}")
            };
            selectors.push(ModeSelectorDescriptor {
                owner: owner.clone(),
                mnemonic: mnemonic.into(),
                shape_key: shape.into(),
                mode_key: format!("cb.{form}"),
                operand_plan: format!("semv.sequence.v1:{preceding};{opcode_plan}"),
                priority: 0,
                unstable_widen: false,
                width_rank: 0,
            });
        };
        for (name, class) in [
            ("register", BYTE_REGISTER_CLASS),
            ("memory", MEMORY_PSEUDO_CLASS),
        ] {
            row(
                name,
                register_shape,
                &prefix,
                &format!("reg{target}.class{class}"),
            );
        }
        row(
            "wrapped-hl",
            indirect_shape,
            &format!("match:_@xp1:{target}/i/nHL;{prefix}"),
            &memory,
        );
        for (name, form) in [
            ("ixy", IndexOperandForm::Zero),
            ("ixy-add", IndexOperandForm::Add),
            ("ixy-sub", IndexOperandForm::Subtract),
        ] {
            let IndexOperand { base, displacement } = form.project(target);
            let displacement_program = form.displacement_program();
            row(
                name,
                indirect_shape,
                &format!("match:_@{base};encode:{INDEX_PREFIX}@{base};{prefix};encode:{displacement_program}@{displacement}"),
                &memory,
            );
        }
    }
    selectors
}

fn interrupt_mode_selectors(
    owner: &ScopedOwner,
) -> impl Iterator<Item = ModeSelectorDescriptor> + '_ {
    let entry = Z80_EXTENSION_TABLE
        .iter()
        .find(|entry| entry.mnemonic == "IM")
        .expect("Z80 interrupt mode prefix");
    let [prefix] = entry.prefix.bytes() else {
        unreachable!("IM has a single prefix");
    };
    let prefix = *prefix;
    IM_OPCODES.into_iter().enumerate().map(move |(mode, opcode)| {
        let opcode = u16::from_be_bytes([prefix, opcode]);
        let value = interrupt_mode_program_id(mode);
        ModeSelectorDescriptor {
            owner: owner.clone(),
            mnemonic: "IM".into(),
            shape_key: "direct".into(),
            mode_key: format!("interrupt-mode.{mode}"),
            operand_plan: format!(
                "semv.sequence.v1:match:_@value_program:{value}:scalar_expr0;encode:{PREFIXED_OPCODE}@literal:{opcode}"
            ),
            priority: 0,
            unstable_widen: false,
            width_rank: 0,
        }
    })
}

fn interrupt_mode_program_id(mode: usize) -> String {
    format!("scalar.z80.interrupt-mode.{mode}")
}

fn zero_index_loads(owner: &ScopedOwner) -> [ModeSelectorDescriptor; 3] {
    let byte = BYTE_REGISTER_CLASS;
    let form = IndexOperandForm::Zero;
    let IndexOperand {
        base: dest,
        displacement: dest_offset,
    } = form.project(0);
    let IndexOperand {
        base: source,
        displacement: source_offset,
    } = form.project(1);
    let displacement_program = form.displacement_program();
    // A zero-displacement index wrapper uses the same opcode fields as (HL).
    let alias = map_register("(HL)").expect("Zilog memory alias");
    let memory = byte_load_register_code(alias).expect("canonical memory field");
    let immediate = lookup_instruction("MVI", Some(alias), None).expect("canonical memory load");
    [
        byte_load_selector(
            owner,
            "direct_register",
            "load.zero-index.destination".into(),
            format!("semv.sequence.v1:match:_@{dest},reg1.class{byte};encode:{INDEX_PREFIX}@{dest};encode:{ENCODING_BYTE_MOVE}@literal:{memory},reg1.class{byte};encode:{displacement_program}@{dest_offset}"),
        ),
        byte_load_selector(
            owner,
            "register_direct",
            "load.zero-index.source".into(),
            format!("semv.sequence.v1:match:_@reg0.class{byte},{source};encode:{INDEX_PREFIX}@{source};encode:{ENCODING_BYTE_MOVE}@reg0.class{byte},literal:{memory};encode:{displacement_program}@{source_offset}"),
        ),
        byte_load_selector(
            owner,
            "direct_direct",
            "load.zero-index.immediate".into(),
            format!("semv.sequence.v1:match:_@{dest},scalar_expr1;encode:{INDEX_PREFIX}@{dest};encode:{BYTE_OPCODE}@literal:{};encode:{INDEX_AND_BYTE}@{dest_offset},scalar_expr1", immediate.opcode),
        ),
    ]
}

fn additive_index_loads(owner: &ScopedOwner) -> impl Iterator<Item = ModeSelectorDescriptor> + '_ {
    let byte = BYTE_REGISTER_CLASS;
    let alias = map_register("(HL)").expect("Zilog memory alias");
    let memory = byte_load_register_code(alias).expect("canonical memory field");
    let immediate = lookup_instruction("MVI", Some(alias), None).expect("canonical memory load");
    [("al", IndexOperandForm::Add), ("sl", IndexOperandForm::Subtract)]
        .into_iter()
        .flat_map(move |(base, form)| {
            let IndexOperand { base: dest, displacement: dest_offset } = form.project(0);
            let IndexOperand { base: source, displacement: source_offset } = form.project(1);
            let displacement_program = form.displacement_program();
            [
                byte_load_selector(
                    owner,
                    "register_direct",
                    format!("load.indexed.{base}.source"),
                    format!("semv.sequence.v1:match:_@reg0.class{byte},{source};encode:{INDEX_PREFIX}@{source};encode:{ENCODING_BYTE_MOVE}@reg0.class{byte},literal:{memory};encode:{displacement_program}@{source_offset}"),
                ),
                byte_load_selector(
                    owner,
                    "direct_register",
                    format!("load.indexed.{base}.destination"),
                    format!("semv.sequence.v1:match:_@{dest},reg1.class{byte};encode:{INDEX_PREFIX}@{dest};encode:{ENCODING_BYTE_MOVE}@literal:{memory},reg1.class{byte};encode:{displacement_program}@{dest_offset}"),
                ),
                byte_load_selector(
                    owner,
                    "direct_direct",
                    format!("load.indexed.{base}.immediate"),
                    format!("semv.sequence.v1:match:_@{dest},scalar_expr1;encode:{INDEX_PREFIX}@{dest};encode:{BYTE_OPCODE}@literal:{};encode:{INDEX_AND_BYTE}@{dest_offset},scalar_expr1", immediate.opcode),
                ),
            ]
        })
}

fn wrapped_hl_loads(owner: &ScopedOwner) -> [ModeSelectorDescriptor; 3] {
    let byte = BYTE_REGISTER_CLASS;
    let memory = map_register("(HL)")
        .and_then(byte_load_register_code)
        .expect("Zilog (HL) memory alias");
    // An exact indirect projection authorizes the existing M field value.
    // Match only the genuine byte-register class on the other MOV operand.
    [
        byte_load_selector(
            owner,
            "direct_register",
            "load.wrapped-hl-destination".into(),
            format!("semv.sequence.v1:match:_@xp1:0/i/nHL,reg1.class{byte};encode:{ENCODING_BYTE_MOVE}@literal:{memory},reg1.class{byte}"),
        ),
        byte_load_selector(
            owner,
            "register_direct",
            "load.wrapped-hl-source".into(),
            format!("semv.sequence.v1:match:_@reg0.class{byte},xp1:1/i/nHL;encode:{ENCODING_BYTE_MOVE}@reg0.class{byte},literal:{memory}"),
        ),
        byte_load_selector(
            owner,
            "direct_direct",
            "load.wrapped-hl-immediate".into(),
            format!("semv.sequence.v1:match:_@xp1:0/i/nHL,scalar_expr1;encode:{ENCODING_BYTE_LOAD}@literal:{memory},scalar_expr1"),
        ),
    ]
}

fn byte_load_selector(
    owner: &ScopedOwner,
    shape: &str,
    mode_key: String,
    operand_plan: String,
) -> ModeSelectorDescriptor {
    ModeSelectorDescriptor {
        owner: owner.clone(),
        mnemonic: "LD".into(),
        shape_key: shape.into(),
        mode_key,
        operand_plan,
        priority: 0,
        unstable_widen: false,
        width_rank: 0,
    }
}

fn load_selectors(
    entries: impl Iterator<Item = (&'static InstructionEntry, &'static str)>,
    owner: ScopedOwner,
) -> Vec<ModeSelectorDescriptor> {
    entries
        .map(|(entry, source)| {
            let (shape, predicates, immediate) = match entry.arg_type {
                ArgType::None => (
                    "register_register",
                    format!(
                        "named_register0={},named_register1={}",
                        entry.reg1, entry.reg2
                    ),
                    String::new(),
                ),
                ArgType::Word => (
                    "register_direct",
                    format!("named_register0={source},scalar_expr1"),
                    format!(";encode:{ENCODING_TRUNCATED_WORD}@scalar_expr1"),
                ),
                _ => unreachable!("load table has no relative or interrupt operand"),
            };
            table_opcode_selector(
                &owner,
                entry,
                shape,
                format!("load.{}.{}.{}", entry.mnemonic, entry.reg1, entry.reg2),
                &predicates,
                &immediate,
            )
        })
        .collect()
}

pub(super) fn value_programs() -> Result<Vec<ValueProgramDescriptor>, OpcpuCodecError> {
    let low_byte = ValueConstraint::TruncateLowBits(8);
    let build = |id: String, constraints: &[ValueConstraint]| -> Result<_, OpcpuCodecError> {
        Ok(ValueProgramDescriptor {
            owner: owner(),
            id,
            opcode_version: VALUE_VM_OPCODE_VERSION_V1,
            program: compile_value_program(ValueProgramSource::Input(0), constraints)?,
        })
    };
    let mut programs = vec![
        build(CB_LOW_BYTE.into(), &[low_byte])?,
        build(
            INDEX_JUMP_ZERO.into(),
            &[ValueConstraint::InclusiveRange { min: 0, max: 0 }],
        )?,
    ];
    for mode in 0..IM_OPCODES.len() {
        let exact_mode = mode as i64;
        programs.push(build(
            interrupt_mode_program_id(mode),
            &[
                low_byte,
                ValueConstraint::InclusiveRange {
                    min: exact_mode,
                    max: exact_mode,
                },
            ],
        )?);
    }
    Ok(programs)
}

pub(crate) fn semantic_programs() -> Result<Vec<SemanticProgramDescriptor>, OpcpuCodecError> {
    let encoding = |id: &str, step| -> Result<_, OpcpuCodecError> {
        Ok(SemanticProgramDescriptor {
            owner: ScopedOwner::Family(FAMILY_ID.as_str().into()),
            id: id.into(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[step])?,
        })
    };
    let opcode = |width: u8| EncodingStep::Fields {
        base: 0,
        width,
        endian: EncodingEndian::Big,
        fields: vec![EncodingFieldSpec {
            input: 0,
            shift: 0,
            bits: 8 * width,
            min: 0,
            max: (1 << (8 * width)) - 1,
        }],
    };
    Ok(vec![
        encoding(BYTE_OPCODE, opcode(1))?,
        SemanticProgramDescriptor {
            owner: owner(),
            id: CB_BIT_OPCODE.into(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[EncodingStep::InputFields {
                base_input: 0,
                width: 1,
                endian: EncodingEndian::Big,
                fields: [(1, 3), (2, 0)]
                    .into_iter()
                    .map(|(input, shift)| EncodingFieldSpec {
                        input,
                        shift,
                        bits: 3,
                        min: 0,
                        max: 7,
                    })
                    .collect(),
            }])?,
        },
        SemanticProgramDescriptor {
            owner: ScopedOwner::Family(FAMILY_ID.as_str().into()),
            id: LOAD_PAIR_IMMEDIATE.into(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[
                EncodingStep::Fields {
                    base: u32::from(pair_immediate_base()),
                    width: 1,
                    endian: EncodingEndian::Big,
                    fields: vec![EncodingFieldSpec {
                        input: 0,
                        shift: ABSOLUTE_PAIR_FIELD.shift,
                        bits: 2,
                        min: 0,
                        max: 3,
                    }],
                },
                EncodingStep::TruncatedScalar {
                    input: 1,
                    width: 2,
                    endian: EncodingEndian::Little,
                },
            ])?,
        },
        SemanticProgramDescriptor {
            owner: owner(),
            id: ABSOLUTE_PAIR_OPCODE.into(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[
                EncodingStep::InputFields {
                    base_input: 0,
                    width: 2,
                    endian: EncodingEndian::Big,
                    fields: vec![EncodingFieldSpec {
                        input: 1,
                        shift: ABSOLUTE_PAIR_FIELD.shift,
                        bits: 2,
                        min: 0,
                        max: 3,
                    }],
                },
                EncodingStep::TruncatedScalar {
                    input: 2,
                    width: 2,
                    endian: EncodingEndian::Little,
                },
            ])?,
        },
        encoding(PREFIXED_OPCODE, opcode(2))?,
        encoding(
            INDEX_DISPLACEMENT,
            EncodingStep::TruncatedScalar {
                input: 0,
                width: 1,
                endian: EncodingEndian::Little,
            },
        )?,
        SemanticProgramDescriptor {
            owner: owner(),
            id: INDEX_PREFIX.into(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[EncodingStep::Fields {
                base: u32::from(INDEX_PREFIX_FIELD.0),
                width: 1,
                endian: EncodingEndian::Big,
                fields: vec![EncodingFieldSpec {
                    input: 0,
                    shift: INDEX_PREFIX_FIELD.1,
                    bits: 1,
                    min: 0,
                    max: 1,
                }],
            }])?,
        },
        SemanticProgramDescriptor {
            owner: owner(),
            id: INDEX_AND_BYTE.into(),
            kind: SemanticProgramKind::Encoding,
            program: compile_encoding_program(&[
                EncodingStep::TruncatedScalar {
                    input: 0,
                    width: 1,
                    endian: EncodingEndian::Little,
                },
                EncodingStep::TruncatedScalar {
                    input: 1,
                    width: 1,
                    endian: EncodingEndian::Little,
                },
            ])?,
        },
    ])
}
