//! Every emitted field needs relocation or position-independence coverage.
use super::*;

#[test]
fn mixed_fixup_v1_symbolic_absolute_fields_reject_hunk_in_both_orders() {
    use package::{
        compile_fixup_program, EncodingEndian, FixupBase, FixupEncodingStep, FixupRange,
        FixupTransform, PortableRelocationKind, UnresolvedValuePolicy,
    };
    let registry = default_registry();
    let original = build_hierarchy_chunks_from_registry(&registry).unwrap();
    let relative = FixupEncodingStep {
        input: 0,
        width: 2,
        endian: EncodingEndian::Big,
        base: FixupBase::Position {
            adjustment: 2,
            target_references_only: true,
        },
        range: FixupRange::Signed,
        unresolved: UnresolvedValuePolicy::Placeholder(0),
        relocation: PortableRelocationKind::None,
        transform: None,
    };
    for absolute_first in [false, true] {
        for absolute_constant in [false, true] {
            let absolute = FixupEncodingStep {
                input: u8::from(absolute_constant),
                base: FixupBase::Value,
                transform: Some(FixupTransform::Identity),
                ..relative.clone()
            };
            let steps = if absolute_first {
                [absolute, relative.clone()]
            } else {
                [relative.clone(), absolute]
            };
            let mut chunks = original.clone();
            chunks
                .semantic_programs
                .iter_mut()
                .find(|program| program.id == "fix.pc16")
                .unwrap()
                .program = compile_fixup_program(&steps).unwrap();
            if absolute_constant {
                for selector in &mut chunks.selectors {
                    selector.operand_plan = selector.operand_plan.replace(
                        "fixup:fix.pc16@target:expr1",
                        "fixup:fix.pc16@target:expr1,literal:7",
                    );
                }
            }
            let dir = create_temp_dir("mixed-fixup-v1-hunk");
            let package_path = dir.join("mixed.opcpu");
            fs::write(
                &package_path,
                encode_hierarchy_chunks_from_chunks(&chunks).unwrap(),
            )
            .unwrap();
            let mut assembler = Assembler::new();
            assembler.opasm_package_path = Some(package_path);
            let lines: Vec<String> = [
                ".module main",
                ".cpu 68000",
                ".section code,kind=code",
                "start: DBF D0,target",
                "target: RTS",
                ".endsection",
                ".output \"out.hunk\",format=hunk,sections=code",
                ".endmodule",
            ]
            .into_iter()
            .map(str::to_string)
            .collect();
            let pass1 = assembler.pass1(&lines);
            assert_eq!(pass1.errors, 0, "{:?}", assembler.diagnostics);
            let mut output = Vec::new();
            let mut listing = ListingWriter::new(&mut output, false);
            let pass2 = assembler.pass2(&lines, &mut listing).unwrap();
            assert_eq!(pass2.errors, 0, "{:?}", assembler.diagnostics);
            let section = &assembler.sections()["code"];
            let absolute_value = if absolute_constant { 7 } else { 6 };
            let fields = if absolute_first {
                [0, absolute_value, 0, 4]
            } else {
                [0, 4, 0, absolute_value]
            };
            assert_eq!(&section.bytes[..2], &[0x51, 0xc8]);
            assert_eq!(&section.bytes[2..6], &fields);
            assert_eq!(&section.bytes[6..], &[0x4e, 0x75]);
            assert!(section.output_fixups.is_empty());
            assert_eq!(section.relocation_free_certified, absolute_constant);
            let output = assembler.root_metadata.linker_outputs.first().unwrap();
            let hunk = build_linker_output_payload(output, assembler.sections());
            if absolute_constant {
                hunk.expect("relative field and literal are relocation-free");
            } else {
                assert!(
                    hunk.is_err(),
                    "raw symbolic field needs its own relocation proof"
                );
                assert!(section
                    .hunk_fixup_error
                    .as_ref()
                    .unwrap()
                    .contains("lacks a valid package relocation proof"));
            }
            fs::remove_dir_all(dir).unwrap();
        }
    }
}
