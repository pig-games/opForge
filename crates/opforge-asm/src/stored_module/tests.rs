use super::{image::*, link::*, *};
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};

const REAL: &[u8] = include_bytes!("fixtures/declaration.ofm");

// Handwritten OFMI fixture constructor, independent of the generated OFMA table.
// One four-byte fragment and one patch; no optional semantic interface.
fn object(program: u32, span: u32, addend: u32, arguments: u32) -> Vec<u8> {
    const BLOCK: usize = HEADER_BYTES;
    const RELOC: usize = BLOCK + BLOCK_BYTES;
    const PAYLOAD: usize = RELOC + RELOC_BYTES;
    let mut bytes = vec![0; PAYLOAD + 4];
    for (offset, value) in [
        (0, 0x4f464d49),
        (4, (PAYLOAD + 4) as u32),
        (8, 1),
        (12, BLOCK as u32),
        (16, 1),
        (20, RELOC as u32),
        (24, PAYLOAD as u32),
        (36, HEADER_BYTES as u32),
        (BLOCK, 1),
        (BLOCK + 4, PAYLOAD as u32),
        (BLOCK + 8, 4),
        (BLOCK + 12, 1),
        (BLOCK + 20, 1),
        (BLOCK + 24, 1),
        (BLOCK + 28, 4),
        (RELOC, 1),
        (RELOC + 8, 1),
        (RELOC + 12, addend),
        (RELOC + 16, span),
        (RELOC + 20, program),
        (RELOC + 24, arguments),
    ] {
        set(&mut bytes, offset, value);
    }
    bytes
}
fn address(value: u32) -> Address {
    Address { value, section: 7 }
}
fn set(bytes: &mut [u8], offset: usize, word: u32) {
    bytes[offset..offset + 4].copy_from_slice(&word.to_be_bytes());
}

#[test]
fn alignment_is_a_constraint_on_the_placed_fragment() {
    let mut bytes = object(ABSOLUTE, 4, 0, 0);
    set(&mut bytes, HEADER_BYTES + 24, 8);
    set(&mut bytes, HEADER_BYTES + 16, 2);
    for fill in [0, 0xa5, 255] {
        set(&mut bytes, HEADER_BYTES + 20, 0x0100_0001 | (fill << 16));
        let image = Image::read(&bytes).unwrap();
        let block = image.block(BlockId(1)).unwrap();
        assert_eq!(block.alignment_fill, Some(fill as u8));
        assert_eq!(block.alignment_offset, 2);
        let link = |base| {
            fragment(
                &image,
                block.id,
                address(base),
                |_| Ok(address(base)),
                unsupported_patch,
            )
        };
        assert!(link(8).is_err());
        assert_eq!(link(10).unwrap(), 10_u32.to_be_bytes());
    }
    set(&mut bytes, HEADER_BYTES + 16, 8);
    assert!(Image::read(&bytes).is_err());
    set(&mut bytes, HEADER_BYTES + 16, 2);
    set(&mut bytes, HEADER_BYTES + 20, 1);
    assert!(Image::read(&bytes).is_err());
}

#[test]
fn library_relocation_requires_a_bounded_declaration() {
    const RELOC: usize = HEADER_BYTES + BLOCK_BYTES;
    const PAYLOAD: usize = RELOC + RELOC_BYTES;
    let mut bytes = object(ABSOLUTE, 4, 2, 0);
    set(&mut bytes, RELOC + 8, 0x8001_0000);
    assert!(Image::read(&bytes).is_err());
    // One declaration with path "a.lib" and one external binding, "f".
    let record = [
        16, 16, 0, 0, 31, 6, 1, b'a', b'.', b'l', b'i', b'b', 0, 0, 1, 1, b'f',
    ];
    bytes.splice(PAYLOAD..PAYLOAD, record);
    let bytes_len = bytes.len() as u32;
    set(&mut bytes, 4, bytes_len);
    set(&mut bytes, 24, (PAYLOAD + record.len()) as u32);
    set(
        &mut bytes,
        HEADER_BYTES + 4,
        (PAYLOAD + record.len()) as u32,
    );
    let image = Image::read(&bytes).unwrap();
    assert_eq!(
        image.relocations().next().unwrap().target,
        Target::Library(LibraryOrdinal(0))
    );
    set(&mut bytes, RELOC + 8, 0x8001_0001);
    assert!(Image::read(&bytes).is_err());
    set(&mut bytes, RELOC + 8, 0x8001_0000);
    bytes[PAYLOAD + 12] = b'x'; // Reject an unterminated path.
    assert!(Image::read(&bytes).is_err());
}

#[test]
fn native_object_decodes_and_relocates_twice_without_retaining_placement() {
    let image = Image::read(REAL).unwrap();
    assert_eq!(image.blocks().len(), 1);
    assert_eq!(image.reset(), 0);
    assert_eq!(
        image.sections().collect::<Vec<_>>(),
        [Section {
            name: b"code",
            alignment: 1,
            kind: 1
        }]
    );
    let interface = image.interface().unwrap();
    assert_eq!(
        interface.header().dependency_name(0).unwrap(),
        b"macro_runtime.opforge-0031.ofm"
    );
    let import = interface.header().import(0).unwrap();
    assert_eq!((import.dependency(), import.entity()), (0, 2762));
    let semantic = interface.values();
    assert_eq!(semantic.export_count(), 14);
    let nominal = semantic.export(2714).unwrap();
    assert_eq!(
        (nominal.kind, nominal.low, nominal.high, nominal.provenance),
        (5, 0, 0, 0)
    );
    let descriptor = nominal.descriptor.unwrap();
    assert_eq!(descriptor.len(), 40);
    assert_eq!(read_u32(descriptor, 8).unwrap(), nominal.id);
    let routine = semantic.export(2735).unwrap();
    assert_eq!((routine.kind, routine.low, routine.high), (0x100, 0, 1));
    assert_eq!(image.block(BlockId(1)).unwrap().owner, 1);
    assert_eq!(
        semantic
            .members()
            .map(|row| (row.id, row.name))
            .collect::<Vec<_>>(),
        [(2721, b"request".as_slice()), (2726, b"result".as_slice())]
    );
    let original = REAL.to_vec();
    for (base, imported) in [(0x1000, 0x23456u32), (0x8000, 0x98765)] {
        let output = fragment(
            &image,
            BlockId(1),
            address(base),
            |target| match target {
                Target::Local(BlockId(1)) => Ok(address(base)),
                Target::Import(ImportOrdinal(0)) => Ok(address(imported)),
                _ => Err(invalid("unexpected target")),
            },
            unsupported_patch,
        )
        .unwrap();
        let mut expected = image.payload(BlockId(1)).unwrap().to_vec();
        expected[22..24].copy_from_slice(&(-4i16).to_be_bytes());
        expected[122..126].copy_from_slice(&imported.to_be_bytes());
        assert_eq!(output, expected);
        // Reuse the same immutable image with new placement/target identities.
        assert_eq!(original, REAL);
    }
}

#[test]
fn truncations_bad_tables_and_overlapping_patches_reject() {
    for end in 0..REAL.len() {
        assert!(Image::read(&REAL[..end]).is_err(), "accepted {end}");
    }
    let block = read_u32(REAL, 12).unwrap() as usize;
    let reloc = read_u32(REAL, 20).unwrap() as usize;
    for (offset, value) in [
        (12, HEADER_BYTES as u32 + 1),
        (20, u32::MAX),
        (36, HEADER_BYTES as u32 + 1),
        (40, SECTION_LIMIT as u32 + 1),
        (44, 2),
        (block + 8, u32::MAX),
        (block + 16, 1),           // nonzero offset without explicit fill
        (block + 20, 0x101),       // fragment refers past the one declared section
        (block + 20, 0x0200_0001), // invalid fill tag
        (block + 20, 0x00ff_0001), // untagged fill byte
        (block + 20, 2),           // data fragment in a code section
        (block + 24, 3),
        (reloc + 8, 0xffff_ffff),
    ] {
        let mut bytes = REAL.to_vec();
        set(&mut bytes, offset, value);
        assert!(Image::read(&bytes).is_err(), "accepted field {offset}");
    }
    let mut bytes = REAL.to_vec();
    set(&mut bytes, reloc + RELOC_BYTES + 4, 22); // second patch offset overlaps first
    assert!(Image::read(&bytes).is_err());
    // Views borrow bytes and work from unaligned host addresses.
    let mut unaligned = vec![0];
    unaligned.extend(REAL);
    assert!(Image::read(&unaligned[1..]).is_ok());
}

#[test]
fn section_metadata_and_truncated_directory_reject() {
    let section = HEADER_BYTES;
    for (offset, value) in [
        (section + SECTION_NAME_CAPACITY, 0),
        (
            section + SECTION_NAME_CAPACITY,
            SECTION_NAME_CAPACITY as u32,
        ),
        (section + SECTION_NAME_CAPACITY + 4, 0),
        (section + SECTION_NAME_CAPACITY + 4, 3),
        (section + SECTION_NAME_CAPACITY + 8, 0),
        (section + SECTION_NAME_CAPACITY + 8, 4),
    ] {
        let mut bytes = REAL.to_vec();
        set(&mut bytes, offset, value);
        assert!(
            Image::read(&bytes).is_err(),
            "accepted section field {offset}={value}"
        );
    }
    for offset in [section + 1, section + 4] {
        let mut bytes = REAL.to_vec();
        bytes[offset] = if offset == section + 1 { 0 } else { b'x' };
        assert!(Image::read(&bytes).is_err());
    }
    // Correct the exact extent so truncation reaches directory bounds validation.
    for end in HEADER_BYTES..HEADER_BYTES + SECTION_BYTES {
        let mut bytes = REAL[..end].to_vec();
        set(&mut bytes, 4, end as u32);
        assert!(
            Image::read(&bytes).is_err(),
            "accepted section truncation at {end}"
        );
    }
}

#[test]
fn empty_declared_sections_retain_names_without_fragments() {
    const END: usize = HEADER_BYTES + 2 * SECTION_BYTES;
    let mut bytes = vec![0; END];
    for (offset, value) in [
        (0, 0x4f464d49),
        (4, END as u32),
        (12, END as u32),
        (20, END as u32),
        (24, END as u32),
        (36, HEADER_BYTES as u32),
        (40, 2),
        (44, 1),
    ] {
        set(&mut bytes, offset, value);
    }
    for (index, (name, alignment, kind)) in
        [(b"code".as_slice(), 2, 1), (b"empty".as_slice(), 16, 3)]
            .into_iter()
            .enumerate()
    {
        let row = HEADER_BYTES + index * SECTION_BYTES;
        bytes[row..row + name.len()].copy_from_slice(name);
        set(&mut bytes, row + SECTION_NAME_CAPACITY, name.len() as u32);
        set(&mut bytes, row + SECTION_NAME_CAPACITY + 4, alignment);
        set(&mut bytes, row + SECTION_NAME_CAPACITY + 8, kind);
    }
    let image = Image::read(&bytes).unwrap();
    assert_eq!(image.reset(), 1);
    assert_eq!(image.blocks().len(), 0);
    assert_eq!(image.relocations().len(), 0);
    assert_eq!(
        image
            .sections()
            .map(|section| (section.name, section.alignment, section.kind))
            .collect::<Vec<_>>(),
        [(b"code".as_slice(), 2, 1), (b"empty".as_slice(), 16, 3)]
    );
    // Unused inline name capacity is not serialized string data.
    bytes[HEADER_BYTES + 100] = 0xff;
    assert!(Image::read(&bytes).is_ok());
}

#[test]
fn delta_math_endianness_and_signed_fit() {
    for (program, expected) in [(DATA_DELTA_BE, [0xff, 0xfe]), (DATA_DELTA_LE, [0xfe, 0xff])] {
        let bytes = object(program, 2, 0, 1);
        let image = Image::read(&bytes).unwrap();
        let output = fragment(
            &image,
            BlockId(1),
            address(0x1000),
            |_| Ok(address(0xffd)),
            unsupported_patch,
        )
        .unwrap();
        assert_eq!(output[..2], expected);
        assert!(fragment(
            &image,
            BlockId(1),
            address(0x1000),
            |_| Ok(Address {
                value: 0xffd,
                section: 8
            }),
            unsupported_patch
        )
        .is_err());
    }
    let bytes = object(SIGNED_DELTA_BE, 1, 0, 0);
    let image = Image::read(&bytes).unwrap();
    for delta in [-128i32, -1, 0, 127] {
        let output = fragment(
            &image,
            BlockId(1),
            address(0x1000),
            |_| Ok(address((0x1000 + delta) as u32)),
            unsupported_patch,
        )
        .unwrap();
        assert_eq!(output[0], delta as u8);
    }
    for delta in [-129i32, 128] {
        assert!(fragment(
            &image,
            BlockId(1),
            address(0x1000),
            |_| Ok(address((0x1000 + delta) as u32)),
            unsupported_patch
        )
        .is_err());
    }
    let bytes = object(ABSOLUTE, 4, 1, 0);
    let image = Image::read(&bytes).unwrap();
    assert!(fragment(
        &image,
        BlockId(1),
        address(0),
        |_| Ok(address(u32::MAX)),
        unsupported_patch
    )
    .is_err());
}

#[test]
fn opaque_programs_require_explicit_package_executor_and_exact_span() {
    let bytes = object(123, 2, 5, 678);
    let image = Image::read(&bytes).unwrap();
    assert!(fragment(
        &image,
        BlockId(1),
        address(16),
        |_| Ok(address(24)),
        unsupported_patch
    )
    .is_err());
    assert!(fragment(
        &image,
        BlockId(1),
        address(16),
        |_| Ok(address(24)),
        |_| Ok(vec![1])
    )
    .is_err());
    assert!(fragment(
        &image,
        BlockId(1),
        address(16),
        |_| Ok(Address {
            value: 24,
            section: 8
        }),
        |_| panic!("cross-section package patch must not run")
    )
    .is_err());
    let linked = fragment(
        &image,
        BlockId(1),
        address(16),
        |_| Ok(address(24)),
        |request| {
            assert_eq!(
                (request.program, request.arguments, request.span),
                (123, 678, 2)
            );
            assert_eq!((request.field_address, request.target_address), (16, 29));
            Ok(vec![0xab, 0xcd])
        },
    )
    .unwrap();
    assert_eq!(linked, [0xab, 0xcd, 0, 0]);
    assert_eq!(image.payload(BlockId(1)).unwrap(), [0; 4]);
}

#[test]
fn shared_relocations_match_live_rust_source_assembly() {
    let dir = std::env::temp_dir().join(format!(
        "opforge-stored-source-oracle-{}",
        std::process::id()
    ));
    std::fs::create_dir_all(&dir).unwrap();
    let input = dir.join("input.asm");
    let output = dir.join("output.bin");
    for base in [0x1000, 0x8000] {
        let source = format!(".module oracle\n.cpu 68020\n.org {base}\n.word ({base}-4)-$\n.long $23456\n.endmodule\n");
        std::fs::write(&input, source).unwrap();
        let cli = Cli::parse_from([
            "opforge".to_string(),
            input.display().to_string(),
            "--bin".into(),
            output.display().to_string(),
        ]);
        let config = validate_cli(&cli).unwrap();
        run_with_validated_cli_with_context(&cli, &config).unwrap();
        let expected = std::fs::read(&output).unwrap();
        let delta = object(DATA_DELTA_BE, 2, 0, 0);
        let absolute = object(ABSOLUTE, 4, 0, 0);
        let mut linked = fragment(
            &Image::read(&delta).unwrap(),
            BlockId(1),
            address(base),
            |_| Ok(address(base - 4)),
            unsupported_patch,
        )
        .unwrap()[..2]
            .to_vec();
        linked.extend(
            fragment(
                &Image::read(&absolute).unwrap(),
                BlockId(1),
                address(base + 2),
                |_| Ok(address(0x23456)),
                unsupported_patch,
            )
            .unwrap(),
        );
        assert_eq!(linked, expected);
    }
    std::fs::remove_dir_all(dir).unwrap();
}
