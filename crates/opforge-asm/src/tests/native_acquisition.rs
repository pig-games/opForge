//! Physical acquisition owns readers/captures; declaration/configuration state is borrowed.
use super::native_iterable_loops::scratch;
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};
use vm::runtime_model_core::RuntimeModelCore;

const SOURCE: &[u8] = b".module ignored\n.this_must_not_be_tokenized \"unterminated\n.endmodule\n.module sample\n.include \"child.inc\"\n.ifdef NEVER\n.include \"missing.inc\"\n.endif\n.endmodule\n.module other\n.include \"not-selected.inc\"\n.endmodule\n";
// More than one ordinary child row distinguishes complete retention from the
// preparation projection's single witness for an ordinary run.
const CHILD: &[u8] = b".byte $2a\n.byte $2b\n.byte $2c\n";

fn build_probe(root: &Path, dir: &Path) -> Vec<u8> {
    let core = RuntimeModelCore::from_registry(&engine::build_default_asm_registry()).unwrap();
    let pipeline = core.resolve_pipeline("m68020", None).unwrap();
    let package = crate::native_runtime_package::prepare_package(&core, &pipeline).unwrap();
    fs::write(dir.join("acquisition_package.bin"), package).unwrap();
    fs::write(
        dir.join("acquisition_fixture.i"),
        format!(
            "FIXTURE_ROOT_BYTES = {}\nFIXTURE_SOURCE_BYTES = {}\n",
            SOURCE.len(),
            SOURCE.len() + CHILD.len()
        ),
    )
    .unwrap();
    let input = dir.join("acquisition_probe.asm");
    fs::copy(
        root.join("native/motorola68000/amigaos/tests/assembler/acquisition_probe.asm"),
        &input,
    )
    .unwrap();
    let native = root.join("native/motorola68000/amigaos");
    let cli = Cli::parse_from([
        "opforge".to_owned(),
        input.to_string_lossy().into_owned(),
        "-M".to_owned(),
        native.to_string_lossy().into_owned(),
        "-I".to_owned(),
        native.to_string_lossy().into_owned(),
        "-I".to_owned(),
        native.join("debug").to_string_lossy().into_owned(),
    ]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.to_path_buf());
    run_with_validated_cli_with_context(&cli, &config).unwrap();
    fs::read(dir.join("acquisition-probe.hunk")).unwrap()
}

#[test]
fn native_acquisition_host_assembles() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    assert!(!build_probe(&root, &dir.0).is_empty());
}

#[test]
#[ignore = "requires FS-UAE; actual indexed acquisition/static includes/declaration isolation"]
fn native_acquisition_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let image = build_probe(&root, &dir.0);
    let expected = [b'A', b'C', b'Q', b'1', 0, 0, 0, 0];
    let case = OpforgeNativeCliParityCase {
        name: "native-acquisition-component",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(SOURCE),
        command_template: Some(""),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &[
            OpforgeNativeCliGuestFile {
                relative_path: "source.asm",
                bytes: SOURCE,
            },
            OpforgeNativeCliGuestFile {
                relative_path: "parts/child.inc",
                bytes: CHILD,
            },
        ],
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/output.bin",
            rust_oracle: &expected,
        },
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh physical acquisition owner probe");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required");
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].protocol_completed && runs[0].success);
    assert_eq!(runs[0].exit_code, Some(0));
    assert_eq!(
        runs[0].verified_output.as_deref(),
        Some(expected.as_slice())
    );
}

// Literal boundary recognition is deliberately weaker than source syntax. In
// particular NUL/LF are raw name bytes here; physical acquisition owns lines.
fn literal_scan_cases() -> Vec<(Vec<u8>, usize, u32, usize, usize)> {
    let mut cases = vec![
        (b".module hidden".to_vec(), 0, 0, 0, 0),
        (b".".to_vec(), 1, 1, 0, 0),
        (b" ".to_vec(), 1, 0, 0, 0),
        (b" \t".to_vec(), 2, 0, 0, 0),
        (b";comment".to_vec(), 8, 1, 0, 0),
    ];
    for bytes in [
        b".module".as_slice(),
        b".module ",
        b".module\t;tail",
        b".module \r",
        b".endmodule\0",
        b".endmodule\n",
        b".module\rname",
        b".modules x",
        b".endmodules",
        b".endmoduleX",
        b"\0",
        b"\n",
    ] {
        cases.push((bytes.to_vec(), bytes.len(), 1, 0, 0));
    }
    for bytes in [
        b".endmodule".as_slice(),
        b" \t.EnDmOdUlE",
        b".endmodule arbitrary invalid tail",
        b".endmodule\txyz",
        b".endmodule\rxyz",
        b".endmodule;xyz",
    ] {
        cases.push((bytes.to_vec(), bytes.len(), 3, 0, 0));
    }
    for (bytes, offset, len) in [
        (b".module A".as_slice(), 8, 1),
        (b" \t.MoDuLe\t Name;tail", 11, 4),
        (b".module Name rest", 8, 4),
        (b".module Name\tmore", 8, 4),
        (b".module Name\rmore", 8, 4),
        (b".module a\0b", 8, 3),
        (b".module a\nb", 8, 3),
    ] {
        cases.push((bytes.to_vec(), bytes.len(), 2, offset, len));
    }
    for bound in 1..=8 {
        cases.push((b".module A".to_vec(), bound, 1, 0, 0));
    }
    for bound in 1..10 {
        cases.push((b".endmodule".to_vec(), bound, 1, 0, 0));
    }
    // Bounds are independent of bytes following the view, including a complete
    // keyword or a longer name. Scanner length has no index-storage limit.
    cases.push((b".module Ahidden".to_vec(), 9, 2, 8, 1));
    cases.push((b".endmoduleX".to_vec(), 10, 3, 0, 0));
    for len in [255, 256, 300] {
        let mut bytes = b".module ".to_vec();
        bytes.extend(std::iter::repeat_n(b'X', len));
        cases.push((bytes.clone(), bytes.len(), 2, 8, len));
    }
    cases
}

fn build_literal_scan_probe(root: &Path, dir: &Path) -> (Vec<u8>, Vec<u8>) {
    let cases = literal_scan_cases();
    let mut source = String::from(".module tests.literal_scan\n.cpu 68020\n.use opforge.assembler.source.declarations as declarations\n.use opforge.platform.library_vectors as vectors\n.use opforge.tests.support.result_io as resultIo\n.section entry,kind=code\nstart .block\n movem.l d1-d7/a0-a6,-(sp)\n movea.l 4.w,a6\n lea DosName,a1\n moveq #0,d0\n jsr vectors.EXEC_OPEN_LIBRARY(a6)\n move.l d0,DosBase\n beq.w done\n");
    let mut expected = Vec::new();
    for (index, (_, bound, role, offset, len)) in cases.iter().enumerate() {
        // Poison every preserved register and CCR. Save results immediately so
        // later checks cannot accidentally repair the scanner's return flags.
        source.push_str(&format!(" lea Line{index},a0\n move.l #{bound},d0\n moveq #-1,d1\n moveq #22,d2\n moveq #33,d3\n moveq #44,d4\n moveq #55,d5\n moveq #66,d6\n moveq #77,d7\n movea.l d2,a2\n movea.l d3,a3\n movea.l d4,a4\n movea.l d5,a5\n movea.l d6,a6\n move.w #$1f,ccr\n jsr declarations.scan\n move.w ccr,Flags\n move.l d0,Results+{index}*16\n move.l d1,Results+{index}*16+4\n"));
        if *role == 2 {
            source.push_str(&format!(" suba.l #Line{index},a1\n"));
        }
        source.push_str(&format!(
            " move.l a1,Results+{index}*16+8\n cmpa.l #Line{index},a0\n bne.w failed\n"
        ));
        for (register, value) in [
            ("d2", 22),
            ("d3", 33),
            ("d4", 44),
            ("d5", 55),
            ("d6", 66),
            ("d7", 77),
        ] {
            source.push_str(&format!(" cmpi.l #{value},{register}\n bne.w failed\n"));
        }
        for (register, value) in [("a2", 22), ("a3", 33), ("a4", 44), ("a5", 55), ("a6", 66)] {
            source.push_str(&format!(" cmpa.l #{value},{register}\n bne.w failed\n"));
        }
        source.push_str(&format!(" move.w Flags,d0\n andi.w #15,d0\n cmpi.w #{},d0\n bne.w failed\n move.l #1,Results+{index}*16+12\n", if *role == 0 {4} else {0}));
        expected.extend(role.to_be_bytes());
        expected.extend((*len as u32).to_be_bytes());
        expected.extend((*offset as u32).to_be_bytes());
        expected.extend(1u32.to_be_bytes());
    }
    source.push_str(&format!(" movea.l DosBase,a6\n move.l #OutputName,d1\n move.l #Results,d2\n move.l #{},d3\n jsr resultIo.writeExact\n move.l d0,ReturnCode\n bra.w close\nfailed\n move.l #20,ReturnCode\nclose\n movea.l DosBase,a1\n movea.l 4.w,a6\n jsr vectors.EXEC_CLOSE_LIBRARY(a6)\ndone\n movem.l (sp)+,d1-d7/a0-a6\n move.l ReturnCode,d0\n rts\n .bend ; start\n.endsection\n.section data,kind=data\nDosName .byte \"dos.library\",0\nOutputName .byte \"output.bin\",0\n.align 4\nDosBase .long 0\nReturnCode .long 20\nFlags .word 0\n", expected.len()));
    for (index, (bytes, ..)) in cases.iter().enumerate() {
        source.push_str(&format!("Line{index}\n"));
        // Keep generated statements within the tokenizer's per-line budget;
        // chunks remain contiguous so the scanner still sees one raw span.
        for chunk in bytes.chunks(32) {
            source.push_str(&format!(
                " .byte {}\n",
                chunk
                    .iter()
                    .map(u8::to_string)
                    .collect::<Vec<_>>()
                    .join(",")
            ));
        }
    }
    source.push_str(&format!(".endsection\n.section bss,kind=bss\n.align 4\nResults .res byte,{}\n.endsection\n.output \"literal-scan.hunk\",format=hunk,sections=entry,code,data,bss\n.endmodule\n", expected.len()));
    let input = dir.join("literal-scan.asm");
    fs::write(&input, source).unwrap();
    let native = root.join("native/motorola68000/amigaos");
    let cli = Cli::parse_from([
        "opforge".to_owned(),
        input.to_string_lossy().into_owned(),
        "-M".into(),
        native.to_string_lossy().into_owned(),
    ]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.to_path_buf());
    run_with_validated_cli_with_context(&cli, &config).unwrap();
    (fs::read(dir.join("literal-scan.hunk")).unwrap(), expected)
}

#[test]
fn native_literal_module_scan_host_assembles() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    assert!(!build_literal_scan_probe(&root, &dir.0).0.is_empty());
}

#[test]
#[ignore = "requires FS-UAE; bounded literal scanner role/span/register/CCR contract"]
fn native_literal_module_scan_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let (image, expected) = build_literal_scan_probe(&root, &dir.0);
    let case = OpforgeNativeCliParityCase {
        name: "native-literal-module-scan",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(b"; standalone literal scanner probe\n"),
        command_template: Some(""),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &[],
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/output.bin",
            rust_oracle: &expected,
        },
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh literal scanner probe");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required");
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].protocol_completed && runs[0].success);
    assert_eq!(runs[0].exit_code, Some(0));
    assert_eq!(
        runs[0].verified_output.as_deref(),
        Some(expected.as_slice())
    );
}
