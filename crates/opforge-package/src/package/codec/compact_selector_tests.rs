// SPDX-License-Identifier: GPL-3.0-or-later

use super::*;
use proptest::prelude::*;

// A complete CMSE chunk with a string table and no selectors. Version 2+
// strings use a zero-length prefix here, so arbitrary wire orders remain valid.
fn string_table(version: u16, strings: &[&str]) -> Vec<u8> {
    let mut bytes = Vec::new();
    bytes.extend_from_slice(&version.to_le_bytes());
    bytes.extend_from_slice(&0u16.to_le_bytes()); // owners
    bytes.extend_from_slice(&(strings.len() as u16).to_le_bytes());
    for string in strings {
        if version >= 2 {
            bytes.extend_from_slice(&0u16.to_le_bytes());
        }
        bytes.extend_from_slice(&(string.len() as u32).to_le_bytes());
        bytes.extend_from_slice(string.as_bytes());
    }
    bytes.extend_from_slice(&0u32.to_le_bytes()); // selectors
    bytes
}

fn is_duplicate(result: Result<Vec<ModeSelectorDescriptor>, OpcpuCodecError>) -> bool {
    matches!(result, Err(OpcpuCodecError::InvalidChunkFormat { chunk, detail })
        if chunk == "CMSE" && detail == "duplicate string table entry")
}

#[test]
fn repeated_plans_preserve_per_row_metadata_and_chunk_local_indexes() {
    let plans = [
        "state.require.v1:wide=1;semv.inputs.v1:move@expr0,reg1.class3",
        "semv.sequence.v1:match:test@expr0;encode:run@expr0",
        "raw.É",
        "raw.é",
    ];
    let mut rows: Vec<_> = (0..64)
        .map(|i| ModeSelectorDescriptor {
            owner: ScopedOwner::Cpu(format!("cpu{}", i % 3)),
            mnemonic: format!("mnemonic{i}"),
            shape_key: format!("shape{}", i % 5),
            mode_key: if i % 3 == 0 {
                "semantic".into()
            } else {
                format!("mode{i}")
            },
            operand_plan: plans[i % plans.len()].into(),
            priority: (250 + i) as u16,
            unstable_widen: i % 3 == 0,
            width_rank: i as u8,
        })
        .collect();
    for _ in 0..2 {
        let bytes = encode_compact_msel_chunk(&rows).unwrap();
        assert_eq!(decode_compact_msel_chunk(&bytes).unwrap(), rows);
        rows.reverse();
        rows[0].mnemonic = "A".into();
    }
}

#[test]
fn pooled_inputs_reduce_repeated_stages_without_changing_rows() {
    let rows: Vec<_> = (0..128).map(|i| ModeSelectorDescriptor {
        owner: ScopedOwner::Cpu("test".into()),
        mnemonic: format!("instruction{i}"),
        shape_key: "direct_register".into(),
        mode_key: "semantic".into(),
        operand_plan: format!("semv.sequence.v1:match:_@indirect_tuple_register0.item1.class1,indirect_tuple_value0.item0,indirect_tuple_arity0.value2;encode:word@literal:{i},reg1.class0;fixup:word@indirect_tuple_value0.item0"),
        priority: i,
        unstable_widen: i % 2 == 0,
        width_rank: i as u8,
    }).collect();
    let pooled = vec![false; rows.len()];
    let old = compact_msel_with_plan(&rows, &pooled, false).unwrap();
    let new = compact_msel_with_plan(&rows, &pooled, true).unwrap();
    assert!(new.len() < old.len());
    assert_eq!(
        u16::from_le_bytes(new[..2].try_into().unwrap()),
        COMPACT_MODE_SELECTOR_CHUNK_VERSION_V8
    );
    assert_eq!(decode_compact_msel_chunk(&old).unwrap(), rows);
    assert_eq!(decode_compact_msel_chunk(&new).unwrap(), rows);
    let selected = encode_compact_msel_chunk(&rows).unwrap();
    assert!(selected.len() <= new.len());
    assert_eq!(decode_compact_msel_chunk(&selected).unwrap(), rows);
    assert!(decode_compact_msel_chunk(&new[..new.len() - 1]).is_err());
}

#[test]
fn compressed_selector_chunk_roundtrips_and_rejects_bad_streams() {
    let rows = (0..15_000)
        .map(|i| ModeSelectorDescriptor {
            owner: ScopedOwner::Cpu("large".into()),
            mnemonic: format!("operation{i:05}"),
            shape_key: "direct_register".into(),
            mode_key: "semantic".into(),
            operand_plan: "semv.inputs.v1:encode@reg1.class0,indirect_tuple_value0.item0".into(),
            priority: (i % 5) as u16,
            unstable_widen: i % 2 == 0,
            width_rank: (i % 7) as u8,
        })
        .collect::<Vec<_>>();
    let raw = compact_msel_with_plan(&rows, &vec![false; rows.len()], true).unwrap();
    let encoded = encode_compact_msel_chunk(&rows).unwrap();
    assert_eq!(
        u16::from_le_bytes(encoded[..2].try_into().unwrap()),
        COMPACT_MODE_SELECTOR_CHUNK_VERSION_V9
    );
    assert!(encoded.len() < raw.len());
    assert_eq!(decode_compact_msel_chunk(&encoded).unwrap(), rows);
    assert_eq!(encode_compact_msel_chunk(&rows).unwrap(), encoded);
    let size = u32::from_le_bytes(encoded[2..6].try_into().unwrap());
    for wrong in [0, size - 1, size + 1, u32::MAX] {
        let mut malformed = encoded.clone();
        malformed[2..6].copy_from_slice(&wrong.to_le_bytes());
        assert!(decode_compact_msel_chunk(&malformed).is_err());
    }
    let mut trailing = encoded.clone();
    trailing.push(0);
    assert!(decode_compact_msel_chunk(&trailing).is_err());
    let mut corrupted = encoded.clone();
    *corrupted.last_mut().unwrap() ^= 1;
    assert!(decode_compact_msel_chunk(&corrupted).is_err());
    assert!(decode_compact_msel_chunk(&encoded[..encoded.len() - 1]).is_err());
    assert!(decode_compact_msel_chunk(&encoded[..5]).is_err());
}

#[test]
fn pooled_input_reference_is_bounded_and_nonempty() {
    let mut plan = String::new();
    let strings = vec!["".to_string(), "a,b".to_string(), "a,,b".to_string()];
    for index in [0_u16, 2, 3] {
        let [lo, hi] = index.to_le_bytes();
        let bytes = [0, lo, hi];
        assert!(append_compact_selector_inputs(
            &mut Decoder::new(&bytes, "CMSE"),
            &strings,
            COMPACT_MODE_SELECTOR_CHUNK_VERSION_V8,
            &mut plan
        )
        .is_err());
    }
    plan.clear();
    assert!(append_compact_selector_inputs(
        &mut Decoder::new(&[0, 1, 0], "CMSE"),
        &strings,
        COMPACT_MODE_SELECTOR_CHUNK_VERSION_V8,
        &mut plan
    )
    .is_ok());
    assert_eq!(plan, "@a,b");
    assert!(append_compact_selector_inputs(
        &mut Decoder::new(&[0, 1, 0], "CMSE"),
        &strings,
        COMPACT_MODE_SELECTOR_CHUNK_VERSION_V7,
        &mut plan
    )
    .is_err());
}

#[test]
fn diagnostic_index_errors_distinguish_direct_and_nested_plans() {
    for (prefix, expected) in [
        ("", "diagnostic string index 1234 is out of range"),
        ("state.require.v1:k=1;", "string index 1234 is out of range"),
    ] {
        let row = ModeSelectorDescriptor {
            owner: ScopedOwner::Cpu("test".into()),
            mnemonic: "one".into(),
            shape_key: "direct".into(),
            mode_key: "semantic".into(),
            operand_plan: format!("{prefix}semv.scalar.v1:op"),
            priority: 1,
            unstable_widen: false,
            width_rank: 0,
        };
        let mut bytes = encode_compact_msel_chunk(std::slice::from_ref(&row)).unwrap();
        assert_eq!(decode_compact_msel_chunk(&bytes).unwrap(), [row]);
        // The optional diagnostic precedes priority, flags and width rank.
        let index = bytes.len() - 5;
        assert_eq!(&bytes[index..], &[255, 255, 1, 0, 0]);
        bytes[index..index + 2].copy_from_slice(&1234u16.to_le_bytes());
        assert!(matches!(decode_compact_msel_chunk(&bytes),
            Err(OpcpuCodecError::InvalidChunkFormat { chunk, detail })
            if chunk == "CMSE" && detail == expected));
    }
}

#[test]
fn uniqueness_is_exact_and_independent_of_wire_order() {
    for version in 1..=8 {
        for strings in [vec!["z", "a", "A", "é", "É", ""], vec!["", "a", "z"]] {
            assert!(decode_compact_msel_chunk(&string_table(version, &strings)).is_ok());
        }
        assert!(is_duplicate(decode_compact_msel_chunk(&string_table(
            version,
            &["z", "a", "z"]
        ))));
    }
}

#[test]
fn duplicate_error_precedes_later_truncated_string() {
    let mut bytes = string_table(2, &["same", "same"]);
    bytes[4..6].copy_from_slice(&3u16.to_le_bytes());
    bytes.truncate(bytes.len() - 4);
    assert!(is_duplicate(decode_compact_msel_chunk(&bytes)));
}

#[test]
fn reconstructed_prefix_strings_are_checked_for_duplicates() {
    let mut bytes = string_table(2, &["abc", ""]);
    // Second entry reproduces all of the previous string with no suffix.
    bytes[15..17].copy_from_slice(&3u16.to_le_bytes());
    assert!(is_duplicate(decode_compact_msel_chunk(&bytes)));
}

proptest! {
    #![proptest_config(ProptestConfig { cases: 128, .. ProptestConfig::default() })]

    #[test]
    fn decoded_table_matches_original_linear_uniqueness_rule(
        version in 1u16..=8,
        strings in prop::collection::vec("[a-zA-ZéÉ]{0,8}", 0..80),
    ) {
        let has_duplicate = strings.iter().enumerate()
            .any(|(index, value)| strings[..index].contains(value));
        let refs: Vec<_> = strings.iter().map(String::as_str).collect();
        let result = decode_compact_msel_chunk(&string_table(version, &refs));
        if has_duplicate {
            prop_assert!(is_duplicate(result));
        } else {
            prop_assert!(result.is_ok());
        }
    }
}
