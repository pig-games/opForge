// Exercise canonical ordering through the public owner, including its collector.
fn candidate_order_probe(root: &Path, dir: &Path) -> (Vec<u8>, Vec<u8>) {
    let permutations: &[&[&str]] = &[
        &["zz-entry.asm", "b.asm", "a.asm", "a.asm", "Z.asm"],
        &["zz-entry.asm", "Z.asm", "a.asm", "b.asm", "a.asm"],
        &["zz-entry.asm", "a.asm", "b.asm", "Z.asm", "a.asm"],
    ];
    let mut source = String::from(
        r#".module tests.amigaos.candidate_order
.cpu 68020
.use opforge.assembler.source.program as program
.use opforge.platform.memory as memory
.use opforge.platform.library_vectors as vectors
.use opforge.tests.support.result_io as resultIo
PATH_BYTES=program.PATH_BYTES
PATH_COUNT=5
COLLECTED_COUNT=4
PERMUTATION_COUNT=3
RESULT_BYTES=PATH_BYTES*PATH_COUNT*PERMUTATION_COUNT
EXEC_BASE=4
DOS_MIN_VERSION=36
.section entry,kind=code
.pub
start .block
 movem.l d1-d7/a0-a6,-(sp)
 lea DosName,a1
 moveq #DOS_MIN_VERSION,d0
 movea.l EXEC_BASE.w,a6
 jsr vectors.EXEC_OPEN_LIBRARY(a6)
 move.l d0,DosBase
 beq.w cleanup
"#,
    );
    for (index, permutation) in permutations.iter().enumerate() {
        // Adoption preserves the original sort's duplicate rows and its exact oracle.
        source.push_str(&format!(
            " lea InputRows,a0\n move.l #PATH_COUNT*PATH_BYTES,d0\n jsr memory.reserveExact\n bne.w cleanup\n move.l #PATH_COUNT*PATH_BYTES,memory.Block.Used(a0)\n movea.l memory.Block.Pointer(a0),a1\n lea Rows{index},a0\n move.l #PATH_COUNT*PATH_BYTES,d0\n bsr.w copyRows\n lea Owner,a0\n lea InputRows,a1\n moveq #PATH_COUNT,d1\n moveq #program.DISCOVERY,d2\n jsr program.adoptPaths\n bne.w cleanup\n tst.l InputRows+memory.Block.Pointer\n bne.w cleanup\n jsr program.sealPaths\n bne.w cleanup\n jsr program.candidates\n cmpi.l #PATH_COUNT,d1\n bne.w cleanup\n movea.l memory.Block.Pointer(a1),a0\n lea ResultRows+{index}*PATH_COUNT*PATH_BYTES,a1\n move.l #PATH_COUNT*PATH_BYTES,d0\n bsr.w copyRows\n lea Owner,a0\n jsr program.finish\n bne.w cleanup\n"
        ));
        // The discovery collector additionally removes repeated physical paths.
        for row in 0..permutation.len() {
            source.push_str(&format!(
                " lea Owner,a0\n lea Rows{index}+{row}*PATH_BYTES,a1\n jsr program.addEntry\n bne.w cleanup\n"
            ));
        }
        source.push_str(
            " jsr program.sealPaths\n bne.w cleanup\n jsr program.candidates\n cmpi.l #COLLECTED_COUNT,d1\n bne.w cleanup\n bsr.w verifyCollected\n bne.w cleanup\n lea Owner,a0\n jsr program.finish\n bne.w cleanup\n",
        );
    }
    source.push_str(
        r#" movea.l DosBase,a6
 move.l #OutputName,d1
 move.l #ResultRows,d2
 move.l #RESULT_BYTES,d3
 jsr resultIo.writeExact
 bne.w cleanup
 clr.l ReturnCode
cleanup
 lea Owner,a0
 jsr program.finish
 lea InputRows,a0
 jsr memory.release
 move.l DosBase,d0
 beq.w done
 movea.l d0,a1
 movea.l EXEC_BASE.w,a6
 jsr vectors.EXEC_CLOSE_LIBRARY(a6)
done
 movem.l (sp)+,d1-d7/a0-a6
 move.l ReturnCode,d0
 rts
 .bend ; start

; D0 bytes A0->A1. Rows are independent owned input/output allocations.
copyRows .block
 tst.l d0
 beq.w done
next
 move.b (a0)+,(a1)+
 subq.l #1,d0
 bne.w next
done
 rts
 .bend ; copyRows

; A1=borrowed candidates Block,D1=count. Compare names, never unspecified padding.
; D0/CCR=status; all other registers preserved.
verifyCollected .block
 movem.l d1-d3/a0-a4,-(sp)
 movea.l memory.Block.Pointer(a1),a0
 lea CollectedOracle,a2
 move.l d1,d2
row
 tst.l d2
 beq.w good
 movea.l a0,a3
 movea.l a2,a4
name
 move.b (a3)+,d0
 cmp.b (a4)+,d0
 bne.w bad
 tst.b d0
 bne.w name
 adda.w #PATH_BYTES,a0
 adda.w #PATH_BYTES,a2
 subq.l #1,d2
 bra.w row
good
 moveq #0,d0
 bra.w done
bad
 moveq #1,d0
done
 movem.l (sp)+,d1-d3/a0-a4
 tst.l d0
 rts
 .bend ; verifyCollected
.endsection
.section data,kind=data
ReturnCode .long 20
DosName .byte "dos.library",0
OutputName .byte "Work:output.bin",0
.align 4
"#,
    );
    let mut oracle = Vec::new();
    for (index, permutation) in permutations.iter().enumerate() {
        source.push_str(&format!("Rows{index}\n"));
        for name in *permutation {
            source.push_str(&format!(
                " .byte \"{name}\",0\n .fill byte, {}, 0\n",
                255 - name.len()
            ));
        }
        let mut sorted = permutation[1..].to_vec();
        sorted.sort();
        for name in std::iter::once(permutation[0]).chain(sorted) {
            oracle.extend_from_slice(name.as_bytes());
            oracle.resize(oracle.len() + 256 - name.len(), 0);
        }
    }
    source.push_str("CollectedOracle\n");
    let mut unique = permutations[0][1..].to_vec();
    unique.sort();
    unique.dedup();
    for name in std::iter::once(permutations[0][0]).chain(unique) {
        source.push_str(&format!(
            " .byte \"{name}\",0\n .fill byte, {}, 0\n",
            255 - name.len()
        ));
    }
    source.push_str(
        r#".endsection
.section bss,kind=bss
.align 4
DosBase .res long,1
Owner .res byte,program.STATE_BYTES
InputRows .res byte,memory.Block.Used+4
ResultRows .res byte,RESULT_BYTES
.endsection
.output "candidate-order.hunk",format=hunk,sections=entry,code,data,bss
.endmodule
"#,
    );
    let path = dir.join("candidate_program.asm");
    fs::write(&path, source).unwrap();
    let native = root.join("native/motorola68000/amigaos");
    let cli = Cli::parse_from([
        "opforge".to_owned(),
        path.to_string_lossy().into_owned(),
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
    (fs::read(dir.join("candidate-order.hunk")).unwrap(), oracle)
}

#[test]
fn native_candidate_order_host_assembles() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    let (image, oracle) = candidate_order_probe(&root, &dir);
    assert!(!image.is_empty());
    assert_eq!(oracle.len(), 3 * 5 * 256);
}

#[test]
#[ignore = "requires configured FS-UAE; public candidate ownership, ordering, deduplication and permutations"]
fn native_candidate_order_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let _cleanup = EphemeralArtifactDir(dir.clone());
    let (image, oracle) = candidate_order_probe(&root, &dir);
    let case = OpforgeNativeCliParityCase {
        name: "native-candidate-order",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(b""),
        command_template: Some(""),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &[],
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/output.bin",
            rust_oracle: &oracle,
        },
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image).unwrap();
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required")
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].protocol_completed && runs[0].success);
    assert_eq!(runs[0].exit_code, Some(0));
    assert_eq!(runs[0].verified_output.as_deref(), Some(oracle.as_slice()));
}
