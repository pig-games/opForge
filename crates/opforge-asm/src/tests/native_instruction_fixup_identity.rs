//! Borrowed instruction results retain actual package fixup source identities.
//! The native probe also checks source-not-requested transport and synchronized,
//! bounded normalization without replacing the live instruction byte oracle.
use super::native_iterable_loops::{oracle, scratch};
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};
use package::{compile_branch_program, BranchCandidateSpec, BranchProgramSpec, EncodingEndian};
use vm::binary_source_package::BinarySourcePackage;
use vm::runtime_model_core::RuntimeModelCore;

const SOURCE: &str = r#" .module probe
 .cpu 68020
 .org $1000
first .block
 .byte 0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0
 .bend
second .block
 .byte 0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0
 .bend
 move.l first,first
 move.l first,second
 move.l #first+4,d0
 move.l #7,d0
 bsr.w second
 bsr second
 .endmodule
"#;

fn prepare(dir: &Path) -> Vec<u8> {
    let core = RuntimeModelCore::from_registry(&engine::build_default_asm_registry()).unwrap();
    let resolved = core.resolve_pipeline("m68020", None).unwrap();
    let numeric = BinarySourcePackage::prepare(&core, &resolved).unwrap();
    let package =
        crate::native_runtime_package::prepare_package_with_names(&core, &resolved).unwrap();
    let name = |text: &str| {
        package
            .names
            .iter()
            .position(|entry| entry.eq_ignore_ascii_case(text))
            .unwrap() as u16
    };
    let first = package.names.len() as u16;
    let second = first + 1;
    let qualified_first = second + 1;
    let qualified_second = second + 2;
    let projected = second + 3;
    let unknown = projected + 1;
    let qualifier = numeric
        .qualifiers
        .iter()
        .position(|entry| entry.eq_ignore_ascii_case("l"))
        .unwrap()
        + 1;
    let word_qualifier = numeric
        .qualifiers
        .iter()
        .position(|entry| entry.eq_ignore_ascii_case("w"))
        .unwrap()
        + 1;
    let byte_qualifier = numeric
        .qualifiers
        .iter()
        .position(|entry| entry.eq_ignore_ascii_case("b"))
        .unwrap()
        + 1;
    let symbol = |id: u16| vec![0x81, 4, 0x12, id as u8, (id >> 8) as u8, 0];
    let register = |id: u16| vec![0, (id >> 8) as u8, id as u8, 0];
    let mut repeated = symbol(first);
    repeated.push(4);
    repeated.extend(symbol(first));
    let mut distinct = symbol(first);
    distinct.push(4);
    distinct.extend(symbol(second));
    let mut addend = vec![
        8,
        0x81,
        7,
        0x12,
        first as u8,
        (first >> 8) as u8,
        0x13,
        4,
        0x31,
        0,
    ];
    addend.push(4);
    addend.extend(register(name("d0")));
    let mut absolute = vec![8, 0x81, 3, 0x13, 7, 0, 4];
    absolute.extend(register(name("d0")));
    let mut fixture = format!(
        "NAME_COUNT={}\nSYMBOL_COUNT={}\nFIRST_ID={}\nSECOND_ID={}\nMOVE_ID={}\nLONG_QUALIFIER={}\nBSR_ID={}\nWORD_QUALIFIER={}\nQUALIFIED_FIRST_ID={}\nQUALIFIED_SECOND_ID={}\nPROJECTED_ID={}\nMEMBER_ID={}\nFPU_ID={}\nNONE_ID={}\nENCODE_ID={}\nMOVEQ_ID={}\n",
        first, unknown + 1, first, second, name("move"), qualifier, name("bsr"), word_qualifier,
        qualified_first, qualified_second, projected, name("d0"), name("fpu"), name("none"), name("encode"), name("moveq")
    );
    let postincrement = oracle(dir, " .cpu 68020\n move.b (a0)+,(a1)+\n")
        .expect("live Rust constant postincrement instruction");
    assert_eq!(postincrement.len(), 2);
    fixture.push_str(&format!(
        "BYTE_QUALIFIER={byte_qualifier}\nPOSTINCREMENT_WORD={}\n",
        u16::from_be_bytes([postincrement[0], postincrement[1]])
    ));
    let fallback = oracle(dir, " .cpu 68020\n move.w #$1000,d0\n")
        .expect("live Rust ordinary MOVE after rejected CCR/SR candidates");
    let fallback: [u8; 4] = fallback.try_into().expect("word immediate MOVE encoding");
    fixture.push_str(&format!(
        "FALLBACK_MOVE_WORD={}\n",
        u32::from_be_bytes(fallback)
    ));
    let mut postincrement_operand = vec![14];
    postincrement_operand.extend(register(name("a0")));
    postincrement_operand.extend([15, 18, 4, 14]);
    postincrement_operand.extend(register(name("a1")));
    postincrement_operand.extend([15, 18]);
    let mut no_reset_instruction = vec![0, 1, 0, 0];
    no_reset_instruction.extend(register(name("move")));
    no_reset_instruction.extend(&postincrement_operand);
    no_reset_instruction[0] = (no_reset_instruction.len() - 1) as u8;
    let difference = |left: u16, right: u16| {
        vec![
            0x81,
            8,
            0x12,
            left as u8,
            (left >> 8) as u8,
            0x12,
            right as u8,
            (right >> 8) as u8,
            0x32,
            0,
        ]
    };
    for (label, bytes) in [
        ("NoResetInstruction", no_reset_instruction),
        ("PostincrementOperand", postincrement_operand),
        ("BlockDifference", difference(second, first)),
        (
            "TypedDifference",
            difference(qualified_second, qualified_first),
        ),
        ("UnknownExpression", symbol(unknown)),
        ("CurrentExpression", vec![0x81, 2, 0x11, 0]),
    ] {
        fixture.push_str(&format!(
            "{label} .byte {}\n{label}End\n",
            bytes
                .iter()
                .map(u8::to_string)
                .collect::<Vec<_>>()
                .join(",")
        ));
    }
    // A real path's scale terminal must retain scalar observations even when
    // its allowed-value predicate rejects the evaluated result.
    let product = |scalar: Vec<u8>| {
        let left = register(name("d0"));
        let mut bytes = vec![
            0x82,
            (2 + left.len() + scalar.len()) as u8,
            20,
            left.len() as u8,
        ];
        bytes.extend(left);
        bytes.extend(scalar);
        bytes
    };
    for (label, bytes) in [
        ("PathPlainRegister", register(name("d0"))),
        ("PathSectionProduct", product(symbol(first))),
        ("PathThreeProduct", product(vec![0x81, 3, 0x13, 3, 0])),
        ("PathTwoProduct", product(vec![0x81, 3, 0x13, 2, 0])),
    ] {
        fixture.push_str(&format!(
            "{label} .byte {}\n{label}End\n",
            bytes
                .iter()
                .map(u8::to_string)
                .collect::<Vec<_>>()
                .join(",")
        ));
    }
    let nested_move = oracle(dir, " .cpu 68020\n MOVE.W (4.W,A0,D1.L*4),D0\n")
        .expect("live Rust full-extension MOVE oracle");
    assert_eq!(nested_move, [0x30, 0x30, 0x1d, 0x20, 0, 4]);
    fixture.push_str(&format!(
        "NESTED_MOVE_PREFIX={}\nNESTED_MOVE_DISPLACEMENT={}\n",
        u32::from_be_bytes(nested_move[..4].try_into().unwrap()),
        u16::from_be_bytes(nested_move[4..].try_into().unwrap())
    ));
    // Canonical prepared operand contract, also checked through actual frontend
    // preparation by the nested-member component test.
    let four = [0x81, 3, 0x13, 4, 0];
    let mut operands = vec![14, 14];
    operands.extend(four);
    operands.extend([15, 7]);
    operands.extend(register(name("w")));
    operands.push(4);
    operands.extend(register(name("a0")));
    operands.extend([4, 0x82, 11, 20, 4]);
    let mut index = register(name("d1"));
    index[3] = qualifier as u8;
    operands.extend(index);
    operands.extend(four);
    operands.extend([15, 4]);
    operands.extend(register(name("d0")));
    fixture.push_str(&format!(
        "NestedMoveOperands .byte {}\nNestedMoveOperandsEnd\n",
        operands
            .iter()
            .map(u8::to_string)
            .collect::<Vec<_>>()
            .join(",")
    ));
    let candidate =
        |id, automatic_classes, displacement_width, position_adjustment, reserved_values| {
            BranchCandidateSpec {
                id,
                automatic_classes,
                opcode_override: None,
                suffix: Vec::new(),
                displacement_width,
                endian: EncodingEndian::Big,
                position_adjustment,
                unresolved_placeholder: 1,
                reserved_values,
            }
        };
    for (label, unresolved_candidate, candidates) in [
        (
            "IntervalHoleProgram",
            7,
            vec![
                candidate(3, 0, 2, 0, vec![]),
                candidate(7, 1, 1, 0, vec![0]),
            ],
        ),
        (
            "IntervalLaterProgram",
            6,
            vec![candidate(6, 1, 1, 0, vec![]), candidate(7, 1, 2, 0, vec![])],
        ),
        (
            "IntervalOverflowProgram",
            9,
            vec![candidate(9, 1, 4, 1, vec![])],
        ),
    ] {
        let bytes = compile_branch_program(&BranchProgramSpec {
            opcode_input: 0,
            target_input: 0,
            unresolved_candidate,
            project_provisional_target: false,
            candidates,
        })
        .expect("current generic branch interval program");
        fixture.push_str(&format!(
            "{label} .byte {}\n{label}End\n",
            bytes
                .iter()
                .map(u8::to_string)
                .collect::<Vec<_>>()
                .join(",")
        ));
    }
    for (index, operands) in [repeated, distinct, addend, absolute].iter().enumerate() {
        fixture.push_str(&format!(
            "Operands{index} .byte {}\nOperands{index}End\n",
            operands
                .iter()
                .map(u8::to_string)
                .collect::<Vec<_>>()
                .join(",")
        ));
    }
    fixture.push_str(&format!(
        "BranchOperand .byte {}\nBranchOperandEnd\n",
        symbol(second)
            .iter()
            .map(u8::to_string)
            .collect::<Vec<_>>()
            .join(",")
    ));
    let mut range_operand = vec![8];
    range_operand.extend(symbol(first));
    range_operand.push(4);
    range_operand.extend(register(name("d0")));
    fixture.push_str(&format!(
        "RangeOperand .byte {}\nRangeOperandEnd\n",
        range_operand
            .iter()
            .map(u8::to_string)
            .collect::<Vec<_>>()
            .join(",")
    ));
    for (label, mut expression) in [
        ("QualifiedFirst", symbol(qualified_first)),
        ("QualifiedSecond", symbol(qualified_second)),
        ("QualifiedAddend", symbol(qualified_first)),
    ] {
        if label == "QualifiedAddend" {
            expression.pop();
            expression[1] += 3;
            expression.extend([0x13, 3, 0x31, 0]);
        }
        fixture.push_str(&format!(
            "{label} .byte {}\n{label}End\n",
            expression
                .iter()
                .map(u8::to_string)
                .collect::<Vec<_>>()
                .join(",")
        ));
    }
    fs::write(dir.join("instruction_fixup_identity_fixture.i"), fixture).unwrap();
    fs::write(
        dir.join("instruction_fixup_identity_package.bin"),
        package.bytes,
    )
    .unwrap();

    let bytes = oracle(dir, SOURCE).expect("live Rust MOVE instruction oracle");
    assert_eq!(bytes.len(), 72);
    let mut expected = Vec::new();
    let mut cursor = 32;
    for (length, fields) in [
        (10, vec![(2, first, 0x1000), (6, first, 0x1000)]),
        (10, vec![(2, first, 0x1000), (6, second, 0x1010)]),
        (6, vec![(2, first, 0x1004)]),
        (6, vec![]),
    ] {
        expected.extend_from_slice(&(length as u32).to_be_bytes());
        expected.extend_from_slice(&(fields.len() as u32).to_be_bytes());
        expected.extend_from_slice(&bytes[cursor..cursor + length]);
        cursor += length;
        for (offset, identity, value) in fields {
            for word in [offset, 4, 1, value, identity as u32] {
                expected.extend_from_slice(&word.to_be_bytes());
            }
        }
    }
    for (length, request) in [(4, 1_i32), (4, -1_i32)] {
        expected.extend_from_slice(&(length as u32).to_be_bytes());
        expected.extend_from_slice(&bytes[cursor..cursor + length]);
        cursor += length;
        expected.extend_from_slice(&request.to_be_bytes());
    }
    expected
}

fn build_probe(root: &Path, dir: &Path) -> Vec<u8> {
    build_probe_image(
        root,
        dir,
        "fixup_identity_probe.asm",
        "instruction-fixup-identity.hunk",
    )
}

fn build_probe_image(root: &Path, dir: &Path, source: &str, artifact: &str) -> Vec<u8> {
    let input = dir.join(source);
    let native = root.join("native/motorola68000/amigaos");
    fs::copy(native.join("tests/assembler").join(source), &input).unwrap();
    let cli = Cli::parse_from([
        "opforge".to_owned(),
        input.to_string_lossy().into_owned(),
        "-M".to_owned(),
        native.to_string_lossy().into_owned(),
        "-I".to_owned(),
        native.to_string_lossy().into_owned(),
        "-I".into(),
        native.join("debug").to_string_lossy().into_owned(),
    ]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.to_path_buf());
    if let Err(error) = run_with_validated_cli_with_context(&cli, &config) {
        match error {
            cli_core::CliRunError::Assembler { error, .. } => {
                panic!(
                    "native probe {source}: {}\n{:?}",
                    error.summary(),
                    error.diagnostics()
                );
            }
            error => panic!("native probe {source}: {error:?}"),
        }
    }
    fs::read(dir.join(artifact)).unwrap()
}

#[test]
fn native_instruction_fixup_identity_host_assembles() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    assert!(!prepare(&dir.0).is_empty());
    assert!(!build_probe(&root, &dir.0).is_empty());
}

#[test]
#[ignore = "requires FS-UAE; borrowed instruction results, fixup identities and checked normalization"]
fn native_instruction_fixup_identity_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let expected = prepare(&dir.0);
    let image = build_probe(&root, &dir.0);
    let case = OpforgeNativeCliParityCase {
        name: "instruction-fixup-source-identities",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(SOURCE.as_bytes()),
        command_template: Some(""),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &[],
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/output.bin",
            rust_oracle: &expected,
        },
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh package encoding identity execution");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required")
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].protocol_completed && runs[0].success);
    assert_eq!(runs[0].exit_code, Some(0));
    assert_eq!(
        runs[0].verified_output.as_deref(),
        Some(expected.as_slice())
    );
}

#[test]
#[ignore = "requires FS-UAE; native encoding VM integer-to-IEEE operation"]
fn native_encoding_ieee_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let source = "encoding_ieee_probe.asm";
    let image = build_probe_image(&root, &dir.0, source, "encoding-ieee.hunk");
    let source_bytes = fs::read(dir.0.join(source)).unwrap();
    let case = OpforgeNativeCliParityCase {
        name: "encoding-ieee-scalar",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(&source_bytes),
        command_template: Some(""),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &[],
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/output.bin",
            rust_oracle: b"IEEE754",
        },
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh native scalar conversion execution");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required")
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].protocol_completed && runs[0].success);
    assert_eq!(runs[0].exit_code, Some(0));
    assert_eq!(
        runs[0].verified_output.as_deref(),
        Some(b"IEEE754".as_slice())
    );
}

const MIXED_FIXUP_HUNK_SOURCE: &str = r#".module main
.cpu 68020
.section code,kind=code
start DBF D0,target
target RTS
.endsection
.output "out.hunk",format=hunk,sections=code
.endmodule
"#;

// Every field needs an independent relocation-free proof, including constants.
#[derive(Clone, Copy)]
enum MixedFixupProjection {
    Relative,
    TransformedRelative,
    SymbolicAbsolute,
    Constant(i16, bool),
}

impl MixedFixupProjection {
    fn relocation_free(self) -> bool {
        !matches!(self, Self::SymbolicAbsolute)
    }
}
fn mixed_fixup_hunk_case(
    dir: &Path,
    original: &package::HierarchyChunks,
    transformed_first: bool,
    projection: MixedFixupProjection,
) -> (Vec<u8>, Result<Vec<u8>, String>) {
    use package::{
        compile_fixup_program, FixupBase, FixupEncodingStep, FixupRange, FixupTransform,
        PortableRelocationKind, UnresolvedValuePolicy,
    };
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
    let position_projected = matches!(
        projection,
        MixedFixupProjection::Relative | MixedFixupProjection::TransformedRelative
    );
    let transformed = FixupEncodingStep {
        input: u8::from(matches!(projection, MixedFixupProjection::Constant(..))),
        base: if position_projected {
            relative.base
        } else {
            FixupBase::Value
        },
        transform: if matches!(
            projection,
            MixedFixupProjection::Relative | MixedFixupProjection::Constant(_, false)
        ) {
            None
        } else {
            Some(FixupTransform::Identity)
        },
        ..relative.clone()
    };
    let steps = if transformed_first {
        [transformed, relative]
    } else {
        [relative, transformed]
    };
    let mut chunks = original.clone();
    chunks
        .semantic_programs
        .iter_mut()
        .find(|p| p.id == "fix.pc16")
        .unwrap()
        .program = compile_fixup_program(&steps).unwrap();
    let constant_input = match projection {
        MixedFixupProjection::Constant(value, _) => Some(format!("literal:{value}")),
        _ => None,
    };
    if let Some(constant_input) = constant_input {
        let mut replaced = 0;
        for selector in &mut chunks.selectors {
            if selector
                .operand_plan
                .contains("fixup:fix.pc16@target:expr1")
            {
                selector.operand_plan = selector.operand_plan.replace(
                    "fixup:fix.pc16@target:expr1",
                    &format!("fixup:fix.pc16@target:expr1,{constant_input}"),
                );
                replaced += 1;
            }
        }
        assert!(
            replaced > 0,
            "constant must be a package-declared fixup input"
        );
    }
    let opc = package::encode_hierarchy_chunks_from_chunks(&chunks).unwrap();
    let core = RuntimeModelCore::from_package_bytes(&opc).unwrap();
    let resolved = core.resolve_pipeline("m68020", None).unwrap();
    let native = crate::native_runtime_package::prepare_package(&core, &resolved).unwrap();
    let package_path = dir.join("mixed.opcpu");
    fs::write(&package_path, opc).unwrap();
    let mut assembler = crate::engine::Assembler::new();
    assembler.opasm_package_path = Some(package_path);
    let lines: Vec<_> = MIXED_FIXUP_HUNK_SOURCE
        .lines()
        .map(str::to_string)
        .collect();
    assert_eq!(
        assembler.pass1(&lines).errors,
        0,
        "{:?}",
        assembler.diagnostics
    );
    let mut listing_bytes = Vec::new();
    let mut listing = crate::listing::ListingWriter::new(&mut listing_bytes, false);
    assert_eq!(
        assembler.pass2(&lines, &mut listing).unwrap().errors,
        0,
        "{:?}",
        assembler.diagnostics
    );
    let section = &assembler.sections()["code"];
    let transformed_value = match projection {
        MixedFixupProjection::Constant(value, _) => value.to_be_bytes(),
        _ if position_projected => [0, 4],
        _ => [0, 6],
    };
    let (first, second) = if transformed_first {
        (transformed_value, [0, 4])
    } else {
        ([0, 4], transformed_value)
    };
    assert_eq!(
        section.bytes,
        [0x51, 0xc8, first[0], first[1], second[0], second[1], 0x4e, 0x75]
    );
    assert!(section.output_fixups.is_empty());
    assert_eq!(
        section.relocation_free_certified,
        projection.relocation_free()
    );
    let output = assembler.root_metadata.linker_outputs.first().unwrap();
    let hunk = crate::output::build_linker_output_payload(output, assembler.sections())
        .map_err(|error| error.to_string());
    assert_eq!(hunk.is_ok(), projection.relocation_free());
    if !projection.relocation_free() {
        assert!(section
            .hunk_fixup_error
            .as_ref()
            .unwrap()
            .contains("lacks a valid package relocation proof"));
    }
    (native, hunk)
}

fn mixed_fixup_projections() -> Vec<(&'static str, MixedFixupProjection)> {
    use MixedFixupProjection::*;
    vec![
        ("relative", Relative),
        ("transformed-relative", TransformedRelative),
        ("symbolic-absolute", SymbolicAbsolute),
        ("constant-zero", Constant(0, false)),
        ("transformed-constant-negative", Constant(-1, true)),
        ("constant-negative", Constant(-1, false)),
        ("constant-min", Constant(i16::MIN, false)),
        ("constant-max", Constant(i16::MAX, false)),
        ("transformed-constant-min", Constant(i16::MIN, true)),
        ("transformed-constant-max", Constant(i16::MAX, true)),
    ]
}

#[test]
fn native_mixed_fixup_v1_hunk_rust_controls() {
    let dir = scratch();
    let original =
        vm::builder::build_hierarchy_chunks_from_registry(&engine::build_default_asm_registry())
            .unwrap();
    for transformed_first in [false, true] {
        for (_, projection) in mixed_fixup_projections() {
            let _ = mixed_fixup_hunk_case(&dir.0, &original, transformed_first, projection);
        }
    }
}

#[test]
#[ignore = "requires fresh FS-UAE CLI Hunk proof and current OPFORGE_CORPUS_IMAGE"]
fn native_mixed_fixup_v1_hunk_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let image =
        fs::read(std::env::var_os("OPFORGE_CORPUS_IMAGE").expect("current compact CLI image"))
            .expect("read current compact CLI image");
    let original =
        vm::builder::build_hierarchy_chunks_from_registry(&engine::build_default_asm_registry())
            .unwrap();
    let mut controls = Vec::new();
    for transformed_first in [false, true] {
        for (projection_name, projection) in mixed_fixup_projections() {
            let name = format!("{projection_name}-first-{transformed_first}");
            let (native, rust) =
                mixed_fixup_hunk_case(&dir.0, &original, transformed_first, projection);
            controls.push((name, native, rust));
        }
    }
    assert_eq!(controls.len(), 20);
    let files = [OpforgeNativeCliGuestFile {
        relative_path: "entry.asm",
        bytes: MIXED_FIXUP_HUNK_SOURCE.as_bytes(),
    }];
    let cases: Vec<_> = controls
        .iter()
        .map(|(name, native, rust)| OpforgeNativeCliParityCase {
            name,
            cpu_override: "68020",
            extra_assembly_defines: &[],
            source_override: Some(native),
            command_template: Some(
                "--no-env --runtime-package Work:input.bin Work:entry.asm --hunk Work:out.hunk",
            ),
            package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
            extra_guest_files: &files,
            proof: match rust {
                Ok(bytes) => OpforgeNativeCliProof::ExactArtifact {
                    relative_path: "Work/out.hunk",
                    rust_oracle: bytes,
                },
                Err(_) => OpforgeNativeCliProof::ExpectedFailureContaining(
                    "binary source: unsupported or invalid input [file 00000001, line 00000004]",
                ),
            },
        })
        .collect();
    let results = run_prebuilt_compact_cli_breadth_from_env(&root, &cases, &image, 32)
        .expect("fresh mixed-fixup native breadth execution");
    assert_eq!(results.len(), 20, "all mixed-fixup cases must be attempted");
    let mut failures = Vec::new();
    for (result, (name, _, rust)) in results.iter().zip(&controls) {
        let Some(run) = result.run.as_ref() else {
            failures.push(format!(
                "{name}: missing fresh guest run: {:?}",
                result.error
            ));
            continue;
        };
        if !run.protocol_completed
            || run.exit_code != Some(if rust.is_ok() { 0 } else { 20 })
            || run.success != rust.is_ok()
            || result.error.is_some()
        {
            failures.push(format!(
                "{name}: completed={} exit={:?} success={} proof={:?}\n{}\n{}",
                run.protocol_completed,
                run.exit_code,
                run.success,
                result.error,
                run.stdout,
                run.stderr
            ));
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}
