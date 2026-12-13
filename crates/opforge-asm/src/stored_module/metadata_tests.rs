//! Handwritten flat transport fixture; no generated offsets build these bytes.
//! Tests cover metadata boundaries, not native VM/value parity.
use super::{image::SECTION_LIMIT, interface::Interface};

fn words(values: &[u32]) -> Vec<u8> {
    values.iter().flat_map(|word| word.to_be_bytes()).collect()
}
fn set(bytes: &mut [u8], offset: usize, value: u32) {
    bytes[offset..offset + 4].copy_from_slice(&value.to_be_bytes());
}
fn set_word(bytes: &mut [u8], offset: usize, value: u16) {
    bytes[offset..offset + 2].copy_from_slice(&value.to_be_bytes());
}

// One dependency/import, scalar ID0, fragment address ID1, typed list ID2,
// member ID5, binding ID1 and public empty macro ID7. Names276..286,
// value arena288..312, data312..560. OFMC header+definition is248 bytes;
// its body/default/text/plan/root regions are empty at capsule offset248.
fn fixture() -> Vec<u8> {
    let mut bytes = words(&[
        0x4f464d41,
        560,
        1,
        92,
        1,
        100,
        3,
        108,
        1,
        192,
        1,
        1,
        204,
        1,
        248,
        0,
        276,
        276,
        10,
        288,
        24,
        312,
        248,
        276,
        5,
        0,
        7,
        0,
        281,
        1,
        0,
        7,
        0,
        0,
        1,
        282,
        1,
        0x100,
        32,
        3,
        0,
        2,
        283,
        1,
        3,
        0,
        0,
        0,
        5,
        284,
        1,
        1,
        0,
        285,
        1,
        0,
        0,
        u32::MAX,
        7,
        6,
        0,
        0,
        0,
        248,
        1,
        0,
        0,
        7,
        1,
    ]);
    bytes.extend(b"a.ofmSALMT\0\0");
    bytes.extend(words(&[3, 1, 9, 0, 0, 0]));
    bytes.extend(words(&[
        0x4f464d43, 248, 52, 248, 0, 248, 0, 248, 0, 248, 0, 248, 0,
    ]));
    let mut definition = vec![0; 196];
    set_word(&mut definition, 0, 1);
    set_word(&mut definition, 172, 1);
    bytes.extend(definition);
    assert_eq!(bytes.len(), 560);
    bytes
}

// OFMK header28, row36, opaque plan16, keyword1, pad1. No PRVM validity claimed.
fn statement_fixture() -> Vec<u8> {
    let mut bytes = fixture();
    set(&mut bytes, 4, 642);
    set(&mut bytes, 88, 330);
    set(&mut bytes, 260, 248);
    set(&mut bytes, 264, 82);
    set_word(&mut bytes, 536, 2);
    let mut statement = words(&[0x4f464d4b, 82, 28, 64, 16, 80, 1]);
    let mut row = vec![0; 36];
    set_word(&mut row, 4, 1);
    set(&mut row, 16, 1);
    set(&mut row, 24, 16);
    statement.extend(row);
    statement.extend(words(&[16, 0, 0, 0]));
    statement.extend(b"K\0");
    bytes.extend(statement);
    assert_eq!(bytes.len(), 642);
    bytes
}

fn reject_fields(fields: &[(usize, u32)]) {
    for &(offset, value) in fields {
        let mut bytes = fixture();
        set(&mut bytes, offset, value);
        assert!(
            Interface::read(&bytes).is_err(),
            "accepted field {offset}={value}"
        );
    }
}

#[test]
fn one_flat_directory_preserves_value_template_and_namespace_domains() {
    let bytes = fixture();
    let view = Interface::read(&bytes).unwrap();
    let values = view.values();
    assert_eq!((values.export_count(), values.member_count()), (3, 1));
    assert_eq!(values.export(0).unwrap().name, b"S");
    let address = values.export(1).unwrap();
    assert_eq!((address.low, address.high), (32, 3));
    assert_eq!(values.export(2).unwrap().descriptor, Some(&bytes[288..312]));
    assert_eq!(values.members().next().unwrap().name, b"M");
    assert!(values.export(99).is_none());
    let templates = view.templates();
    assert_eq!(
        (
            templates.base(),
            templates.binding_count(),
            templates.count()
        ),
        (1, 1, 1)
    );
    let binding = templates.bindings().next().unwrap();
    assert_eq!(
        (
            binding.name,
            binding.name_offset,
            binding.template_entity,
            binding.facets
        ),
        (b"T".as_slice(), 285, 7, 6)
    );
    let template = templates.rows().next().unwrap();
    assert_eq!(
        (template.name, template.entity, template.visibility),
        (1, 7, 1)
    );
    assert_eq!(template.capsule, &bytes[312..560]);
    assert!(template.statement.is_none());
    // Public template/value origins share the same dependency directory.
    let mut forwarded = bytes.clone();
    set(&mut forwarded, 120, 0x101);
    set(&mut forwarded, 124, 0);
    set(&mut forwarded, 128, 7);
    set(&mut forwarded, 244, 1);
    assert_eq!(
        Interface::read(&forwarded)
            .unwrap()
            .values()
            .export(0)
            .unwrap()
            .high,
        7
    );
    // Namespace rows carry identities but no value/template facets.
    let mut namespace = bytes.clone();
    set(&mut namespace, 208, 1);
    set(&mut namespace, 232, u32::MAX);
    set(&mut namespace, 236, 0);
    set(&mut namespace, 228, u32::MAX);
    assert_eq!(
        Interface::read(&namespace)
            .unwrap()
            .templates()
            .bindings()
            .next()
            .unwrap()
            .namespace,
        1
    );
    let mut unaligned = vec![0];
    unaligned.extend(bytes);
    assert!(Interface::read(&unaligned[1..]).is_ok());
}

#[test]
fn flat_truncation_directory_geometry_and_padding_reject() {
    let bytes = fixture();
    for end in 0..bytes.len() {
        assert!(
            Interface::read(&bytes[..end]).is_err(),
            "accepted truncation {end}"
        );
    }
    reject_fields(&[
        (8, u32::MAX),
        (16, u32::MAX),
        (24, u32::MAX),
        (32, u32::MAX),
        (40, 65536),
        (44, 65536),
        (52, u32::MAX),
        (12, 0),
        (20, 0),
        (28, 0),
        (36, 0),
        (48, 0),
        (56, 0),
        (68, 277),
        (72, u32::MAX),
        (76, 287),
        (80, u32::MAX),
        (84, 311),
        (88, 239),
    ]);
    for offset in [286, 287] {
        let mut bytes = fixture();
        bytes[offset] = 1;
        assert!(Interface::read(&bytes).is_err());
    }
}

#[test]
fn names_ids_scalar_tags_and_forwarded_origins_reject() {
    reject_fields(&[
        (92, 275),
        (96, 31),
        (100, 1),
        (104, 65536),
        (136, 0),
        (164, 65536),
        (192, 65536),
        (112, 275),
        (116, 0),
        (168, u32::MAX),
        (172, 256),
        (184, 1),
        (188, 1),
        (156, 0),
        (160, 1),
        (120, 0x101),                    // low7 is not a dependency ordinal
        (132, SECTION_LIMIT as u32 + 1), // scalar provenance is bounded
    ]);
    for (offset, value) in [(276, b'/'), (281, 0), (284, b'.')] {
        let mut bytes = fixture();
        bytes[offset] = value;
        assert!(Interface::read(&bytes).is_err());
    }
    let mut maximum = fixture();
    set(&mut maximum, 132, SECTION_LIMIT as u32);
    assert_eq!(
        Interface::read(&maximum)
            .unwrap()
            .values()
            .export(0)
            .unwrap()
            .provenance,
        SECTION_LIMIT as u32
    );
    let mut private = fixture();
    set(&mut private, 112, 0);
    set(&mut private, 116, 0);
    assert!(Interface::read(&private)
        .unwrap()
        .values()
        .export(0)
        .unwrap()
        .name
        .is_empty());
}

#[test]
fn descriptor_transport_bounds_preserve_opaque_native_cell_semantics() {
    reject_fields(&[(180, 4), (180, 24), (288, 1), (292, 2), (292, u32::MAX)]);
    let mut bytes = fixture();
    set(&mut bytes, 304, u32::MAX);
    set(&mut bytes, 308, 9);
    assert_eq!(Interface::read(&bytes).unwrap().values().arena().len(), 24);
}

#[test]
fn binding_names_identity_facets_and_dependency_origins_reject() {
    reject_fields(&[
        (204, 2),
        (208, 2),
        (212, 286),
        (220, 1),
        (224, 1),
        (228, 0),
        (232, 65536),
        (236, 4),
        (240, 1),
        (244, 2),
    ]);
    let mut bytes = fixture();
    bytes[285] = 0;
    assert!(Interface::read(&bytes).is_err());
    let mut bytes = fixture();
    set(&mut bytes, 224, 0x00010000);
    assert!(Interface::read(&bytes).is_ok());
}

#[test]
fn template_rows_and_closed_capsule_envelopes_reject() {
    reject_fields(&[
        (248, 1),
        (252, 247),
        (256, 2),
        (260, 1),
        (268, 65536),
        (272, 2),
        (312, 0),
        (320, 0),
        (324, 247),
        (328, 1),
        (360, u32::MAX),
        (548, 1),
        (552, 1),
        (556, 1),
    ]);
    let mut bytes = fixture();
    set_word(&mut bytes, 538, 10);
    assert!(Interface::read(&bytes).is_err());
}

#[test]
fn optional_statement_region_is_bounded_without_executing_its_plan() {
    let bytes = statement_fixture();
    assert_eq!(
        Interface::read(&bytes)
            .unwrap()
            .templates()
            .rows()
            .next()
            .unwrap()
            .statement
            .unwrap()
            .len(),
        82
    );
    for (offset, value) in [(560, 0), (576, u32::MAX), (584, u32::MAX), (608, 1)] {
        let mut bytes = statement_fixture();
        set(&mut bytes, offset, value);
        assert!(
            Interface::read(&bytes).is_err(),
            "accepted statement field {offset}={value}"
        );
    }
    let mut bytes = statement_fixture();
    bytes[641] = 1;
    assert!(Interface::read(&bytes).is_err());
}

#[test]
fn old_nested_container_prefixes_are_not_decoded() {
    for magic in [0x4f464d53, 0x4f46544d] {
        let mut bytes = fixture();
        set(&mut bytes, 0, magic);
        assert!(Interface::read(&bytes).is_err());
    }
    let mut old_capsule = fixture();
    set(&mut old_capsule, 312, 0x4f464d54);
    assert!(Interface::read(&old_capsule).is_err());

    let old = words(&[
        0x4f464d41, 88, 48, 40, 0, 0, 0, 48, 0, 48, 48, 0, 0x4f464d53, 40, 0, 40, 0, 40, 40, 0, 40,
        0,
    ]);
    assert!(Interface::read(&old).is_err());
}

#[test]
fn template_list_metadata_requires_a_final_parameter_and_one_kind() {
    let mut bytes = fixture();
    set_word(&mut bytes, 538, 2);
    set(&mut bytes, 552, 2);
    assert!(Interface::read(&bytes).is_ok());
    set(&mut bytes, 552, 1);
    assert!(Interface::read(&bytes).is_err());
    set(&mut bytes, 556, 1);
    set(&mut bytes, 552, 2);
    assert!(Interface::read(&bytes).is_err());
    set(&mut bytes, 552, 0);
    assert!(Interface::read(&bytes).is_ok());
    set(&mut bytes, 556, 5);
    assert!(Interface::read(&bytes).is_err());

    let mut bytes = statement_fixture();
    set_word(&mut bytes, 588 + 34, 4);
    assert!(Interface::read(&bytes).is_err());
    set_word(&mut bytes, 588 + 6, 1);
    assert!(Interface::read(&bytes).is_ok());
    set_word(&mut bytes, 588 + 34, 5);
    assert!(Interface::read(&bytes).is_err());
}
