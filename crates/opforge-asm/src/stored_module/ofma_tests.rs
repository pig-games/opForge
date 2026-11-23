//! Literal flat wire fixture: no generator or generated offsets build it.
use super::{interface::Interface, ofma::*};

// Header92, one dependency row, one import row, "a.ofm", seven pad bytes.
// Empty typed tables all begin at108; empty value/data arenas begin at120.
const GOLDEN: &[u8] = &[
    79, 70, 77, 65, 0, 0, 0, 120, 0, 0, 0, 1, 0, 0, 0, 92, 0, 0, 0, 1, 0, 0, 0, 100, 0, 0, 0, 0, 0,
    0, 0, 108, 0, 0, 0, 0, 0, 0, 0, 108, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 108, 0, 0, 0, 0, 0, 0, 0,
    108, 0, 0, 0, 0, 0, 0, 0, 108, 0, 0, 0, 108, 0, 0, 0, 5, 0, 0, 0, 120, 0, 0, 0, 0, 0, 0, 0,
    120, 0, 0, 0, 0, 0, 0, 0, 108, 0, 0, 0, 5, 0, 0, 0, 0, 0, 0, 0, 7, 97, 46, 111, 102, 109, 0, 0,
    0, 0, 0, 0, 0,
];

#[test]
fn literal_flat_wire_views_preserve_offset_and_identity_domains() {
    assert_eq!((HEADER_BYTES, DEPENDENCY_BYTES, IMPORT_BYTES), (92, 8, 8));
    assert_eq!(
        (EXPORT_BYTES, MEMBER_BYTES, BINDING_BYTES, TEMPLATE_BYTES),
        (28, 12, 44, 28)
    );
    assert_eq!(MAGIC, 0x4f464d41);
    assert_eq!(GOLDEN.len(), 120);
    let view = Interface::read(GOLDEN).unwrap();
    let header = view.header();
    assert_eq!((header.dependency_count(), header.import_count()), (1, 1));
    assert_eq!(header.names_region().unwrap(), b"a.ofm");
    assert_eq!(header.dependency_name(0).unwrap(), b"a.ofm");
    assert_eq!(header.dependency(0).unwrap().name_offset(), 108);
    assert_eq!(header.dependency(0).unwrap().name_bytes(), 5);
    assert_eq!(header.import(0).unwrap().dependency(), 0);
    assert_eq!(header.import(0).unwrap().entity(), 7);
    assert!(header.arena_region().unwrap().is_empty());
    assert!(header.data_region().unwrap().is_empty());
    assert_eq!(
        (view.values().export_count(), view.templates().count()),
        (0, 0)
    );
}

#[test]
fn truncated_fixed_views_reject_before_field_access() {
    for length in 0..92 {
        assert!(Header::read(&GOLDEN[..length]).is_err());
    }
    for length in 0..8 {
        assert!(Dependency::read(&GOLDEN[..length]).is_err());
        assert!(Import::read(&GOLDEN[..length]).is_err());
    }
    for length in 0..28 {
        assert!(Export::read(&GOLDEN[..length]).is_err());
        assert!(Template::read(&GOLDEN[..length]).is_err());
    }
    for length in 0..12 {
        assert!(Member::read(&GOLDEN[..length]).is_err());
    }
    for length in 0..28 {
        assert!(Symbol::read(&GOLDEN[..length]).is_err());
    }
    for length in 0..44 {
        assert!(Binding::read(&GOLDEN[..length]).is_err());
    }
}

#[test]
fn requested_regions_check_native_overflow_and_containing_bytes() {
    for (offset, table) in [(8, 0), (16, 1), (24, 2), (32, 3), (44, 4), (52, 5), (60, 6)] {
        let mut bytes = GOLDEN.to_vec();
        bytes[offset..offset + 4].copy_from_slice(&u32::MAX.to_be_bytes());
        let h = Header::read(&bytes).unwrap();
        let result = match table {
            0 => h.dependencies_region(),
            1 => h.imports_region(),
            2 => h.exports_region(),
            3 => h.members_region(),
            4 => h.bindings_region(),
            5 => h.templates_region(),
            6 => h.symbols_region(),
            _ => unreachable!(),
        };
        assert!(result.is_err(), "table {table} accepted overflowing count");
    }
    for offset in [68, 72, 76, 80, 84, 88] {
        let mut bytes = GOLDEN.to_vec();
        bytes[offset..offset + 4].copy_from_slice(&u32::MAX.to_be_bytes());
        let h = Header::read(&bytes).unwrap();
        let result = match offset {
            68 | 72 => h.names_region(),
            76 | 80 => h.arena_region(),
            _ => h.data_region(),
        };
        assert!(
            result.is_err(),
            "arena field {offset} accepted overflow/truncation"
        );
    }
}

#[test]
fn row_indices_and_dependency_names_stay_in_their_regions() {
    let h = Header::read(GOLDEN).unwrap();
    assert!(h.dependency(1).is_err());
    assert!(h.import(1).is_err());
    assert!(h.dependency(u32::MAX).is_err());
    assert!(h.export(0).is_err());
    assert!(h.member(0).is_err());
    assert!(h.binding(0).is_err());
    assert!(h.template(0).is_err());
    assert!(h.symbol(0).is_err());
    assert!(h.symbol_name(0).is_err());
    for offset in [107u32, 109, u32::MAX] {
        let mut bytes = GOLDEN.to_vec();
        bytes[92..96].copy_from_slice(&offset.to_be_bytes());
        assert!(Header::read(&bytes).unwrap().dependency_name(0).is_err());
    }
}

#[test]
fn reading_a_fixed_header_does_not_claim_semantic_validity() {
    let mut bytes = GOLDEN.to_vec();
    bytes[..4].fill(0);
    let h = Header::read(&bytes).unwrap();
    assert_ne!(h.magic(), MAGIC);
    assert_eq!(h.dependency_name(0).unwrap(), b"a.ofm");
    assert!(Interface::read(&bytes).is_err());
}

// Independent current wire fixture: two ordinal output rows, no semantic exports.
fn symbols() -> Vec<u8> {
    let mut bytes: Vec<u8> = [
        0x4f464d41u32,
        176,
        0,
        92,
        0,
        92,
        0,
        92,
        0,
        92,
        0,
        0,
        92,
        0,
        92,
        2,
        92,
        148,
        23,
        176,
        0,
        176,
        0,
        148,
        12,
        0,
        9,
        0,
        u32::MAX,
        0,
        160,
        11,
        1,
        7,
        1,
        u32::MAX,
        3,
    ]
    .into_iter()
    .flat_map(u32::to_be_bytes)
    .collect();
    bytes.extend(b"main.privatemain.public");
    bytes.resize(176, 0);
    bytes
}

#[test]
fn output_symbols_preserve_private_names_and_independent_owner_domains() {
    let bytes = symbols();
    let h = Interface::read(&bytes).unwrap().header();
    assert_eq!(h.symbol_count(), 2);
    assert_eq!(h.symbol_name(0).unwrap(), b"main.private");
    assert_eq!(h.symbol_name(1).unwrap(), b"main.public");
    let private = h.symbol(0).unwrap();
    assert_eq!(
        (
            private.visibility(),
            private.owner(),
            private.kind(),
            private.value(),
            private.fragment()
        ),
        (0, 9, 0, u32::MAX, 0)
    );
    let public = h.symbol(1).unwrap();
    assert_eq!(
        (
            public.visibility(),
            public.owner(),
            public.kind(),
            public.value(),
            public.fragment()
        ),
        (1, 7, 1, u32::MAX, 3)
    );
    assert_eq!(
        h.export_count(),
        0,
        "output names do not become semantic exports"
    );
    assert_eq!(
        h.binding_count(),
        0,
        "output names do not become template bindings"
    );
}

#[test]
fn output_symbol_rows_reject_invalid_fields_and_spelling_bounds() {
    for (offset, value) in [
        (60, u32::MAX), // count multiplication/containing extent
        (64, 0),        // noncanonical symbol directory
        (100, 2),       // visibility
        (108, 2),       // projection kind
        (116, 1),       // absolute value cannot carry a fragment
        (144, 0),       // relative value requires a fragment
        (92, 147),      // spelling before the name arena
        (96, 0),
        (96, 256),
        (120, u32::MAX), // second spelling wraps or lies outside the arena
    ] {
        let mut bytes = symbols();
        bytes[offset..offset + 4].copy_from_slice(&value.to_be_bytes());
        assert!(Interface::read(&bytes).is_err(), "field {offset}={value}");
    }
    let mut bytes = symbols();
    bytes[148] = 0;
    assert!(Interface::read(&bytes).is_err());
    for length in 0..SYMBOL_BYTES {
        assert!(Symbol::read(&[0; SYMBOL_BYTES][..length]).is_err());
    }
}

#[test]
fn object_symbol_fragment_checks_allow_cross_owner_and_raw_addends() {
    let interface = symbols();
    let mut bytes: Vec<u8> = [
        0x4f464d49u32,
        264,
        1,
        48,
        0,
        80,
        80,
        88,
        176,
        48,
        0,
        0,
        3,
        80,
        4,
        99,
        0,
        1,
        1,
        4,
    ]
    .into_iter()
    .flat_map(u32::to_be_bytes)
    .collect();
    bytes.resize(88, 0);
    bytes.extend(&interface);
    // Declaration owner7 intentionally differs from target fragment owner99;
    // Value=MAX is a raw display addend, not a dereference into its four bytes.
    assert!(super::image::Image::read(&bytes).is_ok());
    for value in [0, 4, u32::MAX] {
        let mut changed = bytes.clone();
        changed[88 + 140..88 + 144].copy_from_slice(&value.to_be_bytes());
        assert!(super::image::Image::read(&changed).is_ok());
    }
    bytes[88 + 144..88 + 148].copy_from_slice(&4u32.to_be_bytes());
    assert!(super::image::Image::read(&bytes).is_err());
}

#[test]
fn output_symbol_occurrences_use_ordinals_without_a_semantic_identity_domain() {
    let mut bytes = symbols();
    // Two dynamic occurrences may share spelling and declaration ownership.
    // Their directory ordinals and final projections remain independent.
    bytes[120..124].copy_from_slice(&148u32.to_be_bytes());
    bytes[124..128].copy_from_slice(&12u32.to_be_bytes());
    bytes[132..136].copy_from_slice(&9u32.to_be_bytes());
    let h = Interface::read(&bytes).unwrap().header();
    assert_eq!(h.symbol_name(0).unwrap(), h.symbol_name(1).unwrap());
    assert_eq!(h.symbol(0).unwrap().owner(), h.symbol(1).unwrap().owner());
    assert_eq!(h.symbol(0).unwrap().kind(), SYMBOL_ABSOLUTE);
    assert_eq!(h.symbol(1).unwrap().kind(), SYMBOL_FRAGMENT_RELATIVE);
    assert!(h.symbol(2).is_err());
    assert!(h.symbol_name(2).is_err());
}

#[test]
fn source_numbered_symbols_have_no_stored_directory() {
    let mut bytes = GOLDEN.to_vec();
    bytes[64..68].copy_from_slice(&0u32.to_be_bytes());
    let h = Interface::read(&bytes).unwrap().header();
    assert_eq!(h.symbol_count(), 0);
    assert_eq!(h.symbols(), 0);
    assert!(h.symbol(0).is_err());

    bytes[60..64].copy_from_slice(&1u32.to_be_bytes());
    assert!(Interface::read(&bytes).is_err());
}

#[test]
fn output_symbol_count_is_bounded_by_bytes_and_memory() {
    for count in [65535u32, 65536, u32::MAX] {
        let mut bytes = symbols();
        bytes[60..64].copy_from_slice(&count.to_be_bytes());
        assert!(Interface::read(&bytes).is_err());
        assert!(Header::read(&bytes).unwrap().symbols_region().is_err());
    }
    let mut bytes = symbols();
    bytes.resize(1_048_577, 0);
    let extent = u32::try_from(bytes.len()).unwrap();
    bytes[4..8].copy_from_slice(&extent.to_be_bytes());
    assert!(Interface::read(&bytes).is_err());
}
