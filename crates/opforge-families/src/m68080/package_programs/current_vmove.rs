// SPDX-License-Identifier: GPL-3.0-or-later
//! Current two-EA VMOVE encoders; fixed and counted upper fields are disjoint.
use super::*;
use crate::m68080::{CURRENT_VECTOR_CLASS, CURRENT_VMOVE_FORMS};

const FIXED: &str = "enc.m68080.current-vmove-words";
const COUNTED: &str = "enc.m68080.current-vmove-counted-words";

pub(super) fn semantic_programs(
    owner: &ScopedOwner,
) -> Result<Vec<SemanticProgramDescriptor>, OpcpuCodecError> {
    let field = |input, shift, bits| EncodingFieldSpec {
        input,
        shift,
        bits,
        min: 0,
        max: (1 << bits) - 1,
    };
    [false, true]
        .into_iter()
        .map(|counted| {
            let mut fields = vec![field(3, 8, 2), field(4, 6, 2), field(5, 0, 3)];
            if counted {
                // Silicon uses the PRM split: low four bits in W2[15:12], high bit in W2[11].
                fields.extend([field(6, 12, 4), field(7, 11, 1)]);
            }
            Ok(SemanticProgramDescriptor {
                owner: owner.clone(),
                id: if counted { COUNTED } else { FIXED }.into(),
                kind: SemanticProgramKind::Encoding,
                program: compile_encoding_program(&[
                    EncodingStep::InputFields {
                        base_input: 0,
                        width: 2,
                        endian: EncodingEndian::Big,
                        fields: vec![field(1, 0, 3)],
                    },
                    EncodingStep::InputFields {
                        base_input: 2,
                        width: 2,
                        endian: EncodingEndian::Big,
                        fields,
                    },
                ])?,
            })
        })
        .collect()
}

pub(super) fn selectors(owner: &ScopedOwner) -> Vec<ModeSelectorDescriptor> {
    let literal = MODE_SELECTOR_PLAN_LITERAL_PREFIX;
    let sep = MODE_SELECTOR_PLAN_INPUT_SEPARATOR;
    let seq = MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX;
    let shift = MODE_SELECTOR_PLAN_REGISTER_INDEX_SHIFT_SUFFIX;
    let mask = MODE_SELECTOR_PLAN_REGISTER_INDEX_MASK_SUFFIX;
    let mut selectors = Vec::new();
    let modes = [
        ("register", 0, ""),
        ("direct", 0x10, MODE_SELECTOR_PLAN_INDIRECT_REGISTER_PREFIX),
        (
            "direct",
            0x18,
            MODE_SELECTOR_PLAN_UNARY_PLUS_INDIRECT_REGISTER_PREFIX,
        ),
        (
            "direct",
            0x20,
            MODE_SELECTOR_PLAN_UNARY_MINUS_INDIRECT_REGISTER_PREFIX,
        ),
    ];
    let operand = |slot, kind, mode, prefix| {
        if kind == "register" {
            let r = format!("reg{slot}.class{CURRENT_VECTOR_CLASS}");
            (
                r.clone(),
                format!("{r}{shift}3"),
                format!("{r}{mask}7"),
                mode,
            )
        } else {
            let r = format!("{prefix}{slot}.classes1+11");
            let low = format!(
                "{MODE_SELECTOR_PLAN_VALUE_PROGRAM_PREFIX}{}:{r}",
                super::current_vector::VALUE_ADDRESS_LOW
            );
            let bank = format!(
                "{MODE_SELECTOR_PLAN_VALUE_PROGRAM_PREFIX}{}:{r}",
                super::current_vector::VALUE_ADDRESS_BANK
            );
            (r, bank, low, mode)
        }
    };
    let mut sources = vec![{
        let (matches, bank, low, mode) = operand(0, "register", 0, "");
        ("register", matches, bank, low, mode, String::new())
    }];
    // The simple memory source forms differ only by address-bank bit.
    // Share their selector rows just like destination memory operands.
    for (shape, mode, prefix) in modes.into_iter().skip(1) {
        let (matches, bank, low, mode) = operand(0, shape, mode, prefix);
        sources.push((shape, matches, bank, low, mode, String::new()));
    }
    for memory in super::current_vector::vector_memory_forms(0, false)
        .filter(|form| !matches!(form.mode, 0x10 | 0x18 | 0x20))
    {
        sources.push((
            "direct",
            memory.matches,
            format!("{literal}{}", u16::from(memory.banked)),
            memory.low,
            memory.mode,
            memory.extension,
        ));
    }
    // Mode 111 stores the absolute/PC submode in the low three bits.
    // Only 111 001 denotes an absolute long address.
    let absolute_long = format!("{literal}1");
    for form in CURRENT_VMOVE_FORMS {
        for (src_shape, src, src_bank, src_low, src_mode, extension) in &sources {
            let ea = if *src_mode == 0x38 && *src_low == absolute_long {
                0x39
            } else {
                *src_mode
            };
            if !form.accepts_source_ea(ea) {
                continue;
            }
            for (dst_shape, dst_mode, dst_prefix) in modes {
                let (dst_match, dst_bank, dst_low, dst_mode) =
                    operand(1, dst_shape, dst_mode, dst_prefix);
                {
                    let count = if form.counted {
                        ",reg2.classes0+12".to_string()
                    } else {
                        String::new()
                    };
                    let count_fields = if form.counted {
                        let count = "reg2.classes0+12";
                        format!(",{count}{mask}15,{count}{shift}4")
                    } else {
                        String::new()
                    };
                    let shape = format!(
                        "{src_shape}_{dst_shape}{}",
                        if form.counted { "_register" } else { "" }
                    );
                    let second = if form.counted { COUNTED } else { FIXED };
                    let prefix = if dst_shape == "direct" || src.contains(".classes1+11") {
                        format!("{seq}match:_{sep}{src},{dst_match}{count};encode:")
                    } else if extension.is_empty() {
                        MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX.to_string()
                    } else {
                        format!("{seq}match:_{sep}{src};encode:")
                    };
                    selectors.push(ModeSelectorDescriptor{
                        owner:owner.clone(),mnemonic:form.mnemonic.to_string(),shape_key:shape,mode_key:"semantic".into(),
                        operand_plan:format!("{prefix}{second}{sep}{literal}{},{src_low},{literal}{},{src_bank},{dst_bank},{dst_low}{count_fields}{extension}",form.first_word|src_mode,form.second_word|dst_mode),
                        priority:0,unstable_widen:false,width_rank:0,
                    });
                }
            }
        }
        if !form.counted {
            selectors.push(reject_operands(
                owner, form.mnemonic,
                "register_register|direct_register|register_direct|direct_direct|immediate_register|immediate_direct",
                DIAG_FIXED_VMOVE,
            ));
        }
    }
    selectors
}
