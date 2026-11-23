//! Actual native call preparation, isolated from source binding and row selection.
use super::*;
use std::path::{Path, PathBuf};
use vm::binary_source_package::BinarySourcePackage;

struct Scratch(PathBuf);
impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

fn fixture() -> (Vec<u8>, Vec<u8>) {
    let core = RuntimeModelCore::from_registry(&default_registry()).unwrap();
    let resolved = core.resolve_pipeline("m68030", None).unwrap();
    let numeric = BinarySourcePackage::prepare(&core, &resolved).unwrap();
    let package = prepare_package(&core, &resolved).unwrap();
    let exported_names = u16::from_be_bytes(package[62..64].try_into().unwrap());
    let id = |name: &str| {
        u16::try_from(
            numeric
                .names
                .iter()
                .position(|entry| entry.eq_ignore_ascii_case(name))
                .unwrap_or_else(|| panic!("missing package name {name}")),
        )
        .unwrap()
    };
    let mut record = vec![0, 1, 0, 3];
    let name = |kind: u8, register: &str, qualifier: u8| {
        let id = id(register);
        [kind, (id >> 8) as u8, id as u8, qualifier]
    };
    let width = u8::try_from(
        numeric
            .qualifiers
            .iter()
            .position(|entry| entry.eq_ignore_ascii_case("w"))
            .unwrap()
            + 1,
    )
    .unwrap();
    record.extend(name(0, "cas2", width));
    for (index, (left, right)) in [("d0", "d1"), ("d2", "d3"), ("a0", "a1")]
        .into_iter()
        .enumerate()
    {
        if index != 0 {
            record.push(4);
        }
        // Begin binds ASCII and PETSCII source encodings; the source then
        // binds its module and CPU names before this unqualified call name.
        // Keep that allocation model explicit in the complete record oracle.
        const SOURCE_ENCODING_NAMES: u16 = 2;
        const MODULE_AND_CPU_NAMES: u16 = 2;
        record.push(7);
        let callee = exported_names
            .checked_add(SOURCE_ENCODING_NAMES + MODULE_AND_CPU_NAMES)
            .unwrap();
        record.extend([0, (callee >> 8) as u8, callee as u8, 0]);
        record.push(14);
        for (argument, register) in [left, right].into_iter().enumerate() {
            if argument != 0 {
                record.push(4);
            }
            if index == 2 {
                record.push(14);
            }
            record.extend(name(0, register, 0));
            if index == 2 {
                record.push(15);
            }
        }
        record.push(15);
    }
    record[0] = u8::try_from(record.len() - 1).unwrap();
    (package, record)
}

fn source(output_bytes: usize) -> String {
    format!(
        r#".module prepare_probe
.cpu 68020
.use opforge.assembler.prepare.prepare as prepare
.use opforge.packages.validation as validation
EXEC_OPEN_LIBRARY = -552
EXEC_CLOSE_LIBRARY = -414
DOS_OPEN = -30
DOS_CLOSE = -36
DOS_WRITE = -48
MODE_NEWFILE = 1006
.section entry,kind=code
.pub
start .block
 movem.l d2-d7/a2-a6,-(sp)
 lea Payload,a0
 move.l #PayloadEnd-Payload,d0
 suba.l a1,a1
 jsr validation.validate
 beq.w admitted
 moveq #20,d0
 bra.w done
admitted
 lea Record,a0
 lea Output+4,a1
 lea Payload,a2
 jsr prepare.line
 move.l d0,Output
 lea DosName,a1
 moveq #36,d0
 movea.l 4.w,a6
 jsr EXEC_OPEN_LIBRARY(a6)
 tst.l d0
 beq.w unavailable
 movea.l d0,a5
 movea.l a5,a6
 move.l #OutputName,d1
 move.l #MODE_NEWFILE,d2
 jsr DOS_OPEN(a6)
 tst.l d0
 beq.w failed
 move.l d0,d4
 move.l d4,d1
 move.l #Output,d2
 move.l #{output_bytes},d3
 jsr DOS_WRITE(a6)
 move.l d0,d5
 move.l d4,d1
 jsr DOS_CLOSE(a6)
 tst.l d0
 beq.w failed
 cmpi.l #{output_bytes},d5
 bne.w failed
 moveq #0,d7
 bra.w closeLibrary
failed
 moveq #20,d7
closeLibrary
 movea.l a5,a1
 movea.l 4.w,a6
 jsr EXEC_CLOSE_LIBRARY(a6)
 move.l d7,d0
 bra.w done
unavailable
 moveq #20,d0
done
 movem.l (sp)+,d2-d7/a2-a6
 tst.l d0
 rts
.bend ; start
.endsection
.section data,kind=data
DosName .byte "dos.library",0
OutputName .byte "Work:prepared.bin",0
.align 2
Payload .incbin "package.bin"
PayloadEnd
Record .incbin "record.bin"
.endsection
.section bss,kind=bss
Output .res byte,260
.endsection
.output "prepare-probe.hunk",format=hunk,sections=entry,code,data,bss
.endmodule
.end
"#
    )
}

fn assemble(root: &Path, scratch: &Path, package: &[u8], record: &[u8]) -> Vec<u8> {
    assemble_source(root, scratch, package, record, &source(4 + record.len()))
}

fn assemble_source(
    root: &Path,
    scratch: &Path,
    package: &[u8],
    record: &[u8],
    source: &str,
) -> Vec<u8> {
    use clap::Parser;
    use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};
    std::fs::write(scratch.join("package.bin"), package).unwrap();
    std::fs::write(scratch.join("record.bin"), record).unwrap();
    let input = scratch.join("entry.asm");
    std::fs::write(&input, source).unwrap();
    // Test-only comparison selects native source ownership; fixtures and live
    // exact-artifact oracle remain identical for reference and current builds.
    let native_root = std::env::var_os("OPFORGE_COMPARE_NATIVE_ROOT")
        .map(PathBuf::from)
        .unwrap_or_else(|| root.to_path_buf());
    let argv = vec![
        "opForge".to_owned(),
        input.to_string_lossy().into_owned(),
        "--cpu".into(),
        "68020".into(),
        "-M".into(),
        native_root
            .join("native/motorola68000")
            .to_string_lossy()
            .into_owned(),
        "-I".into(),
        native_root
            .join("native/motorola68000/amigaos")
            .to_string_lossy()
            .into_owned(),
        "-I".into(),
        native_root
            .join("native/motorola68000/amigaos/debug")
            .to_string_lossy()
            .into_owned(),
    ];
    let cli = Cli::parse_from(argv);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(scratch.to_path_buf());
    run_with_validated_cli_with_context(&cli, &config).unwrap_or_else(|error| match error {
        cli_core::CliRunError::Assembler { error, .. } => {
            panic!("assemble native call component: {:?}", error.diagnostics())
        }
        cli_core::CliRunError::Workflow { error, .. } => {
            panic!("assemble native call component: {error}")
        }
        _ => panic!("assemble native call component: warnings treated as errors"),
    });
    std::fs::read(scratch.join("prepare-probe.hunk")).unwrap()
}

fn frontend_source(package: &[u8], output_bytes: usize) -> String {
    let dictionary = u32::from_be_bytes(package[12..16].try_into().unwrap());
    let setup = r#" lea Payload,a0
 move.l #PayloadEnd-Payload,d0
 suba.l a1,a1
 jsr validation.validate
 lea Frame,a0
 bne.w frontendDone
 move.l #Payload,frontend.Frame.Package(a0)
 move.l #FrontendScratch,frontend.Frame.Scratch(a0)
 lea Output+4,a1
 move.l a1,frontend.Frame.Output(a0)
 move.l #256,frontend.Frame.Capacity(a0)
 jsr frontend.begin
 tst.l d0
 bne.w frontendDone
 move.l #ModuleLine,frontend.Frame.Source(a0)
 move.l #ModuleLineEnd-ModuleLine,frontend.Frame.SourceBytes(a0)
 jsr frontend.line
 tst.l d0
 bne.w frontendDone
 move.l #CpuLine,frontend.Frame.Source(a0)
 move.l #CpuLineEnd-CpuLine,frontend.Frame.SourceBytes(a0)
 jsr frontend.line
 tst.l d0
 bne.w frontendDone
 move.l #CallLine,frontend.Frame.Source(a0)
 move.l #CallLineEnd-CallLine,frontend.Frame.SourceBytes(a0)
 jsr frontend.line
frontendDone
 move.l d0,Output
 jsr frontend.finish
"#;
    source(output_bytes)
        .replace(
            ".use opforge.assembler.prepare.prepare as prepare",
            ".use opforge.assembler.prepare.frontend as frontend",
        )
        .replace(
            " lea Record,a0\n lea Output+4,a1\n lea Payload,a2\n jsr prepare.line\n move.l d0,Output\n",
            setup,
        )
        .replace("Work:prepared.bin", "Work:frontend-status.bin")
        .replace(
            "Record .incbin \"record.bin\"",
            "Record .incbin \"record.bin\"\nModuleLine .byte \".module component\"\nModuleLineEnd\nCpuLine .byte \".cpu m68030\"\nCpuLineEnd\nCallLine .byte \" cas2.w .pair(d0,d1),.pair(d2,d3),.pair((a0),(a1))\"\nCallLineEnd",
        )
        .replace(
            "Output .res byte,260",
            &format!("Output .res byte,260\n.align 4\nFrame .res byte,frontend.FRAME_BYTES\n.align 4\nFrontendScratch .res byte,frontend.SCRATCH_BYTES+{dictionary}*8"),
        )
}

// Exercise the optional template probe on a shared builtin directive. An absent
// template may fall back to .byte, but a stored-provider failure must remain fatal.
fn dependency_failure_source(package: &[u8]) -> String {
    frontend_source(package, 16)
        .replace(
            ".use opforge.assembler.prepare.frontend as frontend",
            ".use opforge.assembler.prepare.frontend as frontend\n.use opforge.assembler.symbols.scope_layout as scope",
        )
        .replace(
            " move.l #CallLine,frontend.Frame.Source(a0)",
            r#" move.l #UseLine,frontend.Frame.Source(a0)
 move.l #UseLineEnd-UseLine,frontend.Frame.SourceBytes(a0)
 jsr frontend.line
 tst.l d0
 bne.w frontendDone
 movea.l frontend.Frame.Scratch(a0),a1
 lea frontend.SCOPE_STATE(a1),a1
 move.l #dependencyFailure,scope.State.DependencyResolve(a1)
 clr.l CallbackCount
 move.l #CallLine,frontend.Frame.Source(a0)"#,
        )
        .replace(
            "frontendDone\n move.l d0,Output\n jsr frontend.finish",
            r#"frontendDone
 move.l d0,Output
 move.l frontend.Frame.Used(a0),Output+4
 move.l CallbackCount,d1
 beq.w callbackRecorded
 moveq #1,d1
callbackRecorded
 move.l d1,Output+8
 movea.l frontend.Frame.Scratch(a0),a1
 moveq #0,d1
 move.w frontend.SCOPE_STATE+scope.State.DependencyFailed(a1),d1
 move.l d1,Output+12
 jsr frontend.finish"#,
        )
        .replace(
            ".bend ; start",
            r#".bend ; start
; Match the resolver's absent result while recording a sticky I/O/integrity
; failure, as real stored-interface providers do. Preserve the resolver ABI.
dependencyFailure .block
 addq.l #1,CallbackCount
 move.w #1,scope.State.DependencyFailed(a1)
 moveq #2,d0
 tst.l d0
 rts
.bend ; dependencyFailure"#,
        )
        .replace(
            "CallLine .byte \" cas2.w .pair(d0,d1),.pair(d2,d3),.pair((a0),(a1))\"",
            "UseLine .byte \".use dep (*)\"\nUseLineEnd\nCallLine .byte \" .byte 7\"",
        )
        .replace("Output .res byte,260", "CallbackCount .res long,1\nOutput .res byte,260")
}

#[test]
fn compact_frontend_dependency_failure_host_assembly() {
    let (package, record) = fixture();
    let scratch = scratch();
    let source = dependency_failure_source(&package);
    assert!(!assemble_source(&workspace_root(), &scratch.0, &package, &record, &source).is_empty());
}

#[test]
#[ignore = "requires configured FS-UAE; sticky provider failure rejects builtin fallback without publication"]
fn compact_frontend_dependency_failure_fs_uae() {
    use crate::fs_uae_smoke::{
        run_prebuilt_compact_cli_case_from_env, OpforgeNativeCliPackageMode,
        OpforgeNativeCliParityCase, OpforgeNativeCliProof,
    };
    let root = workspace_root();
    let scratch = scratch();
    let (package, record) = fixture();
    let source = dependency_failure_source(&package);
    let image = assemble_source(&root, &scratch.0, &package, &record, &source);
    // Rejected, no published record, callback reached, sticky failure retained.
    let expected: Vec<u8> = [1u32, 0, 1, 1]
        .into_iter()
        .flat_map(u32::to_be_bytes)
        .collect();
    let case = OpforgeNativeCliParityCase {
        name: "actual-frontend-dependency-failure",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(source.as_bytes()),
        command_template: Some(""),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &[],
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/frontend-status.bin",
            rust_oracle: &expected,
        },
    };
    let result = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh actual native frontend dependency failure completion");
    let FsUaeSmokeOutcome::Completed { runs } = result else {
        panic!("native execution required")
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].protocol_completed);
    assert_eq!(runs[0].exit_code, Some(0));
    assert!(runs[0].success);
}

#[test]
fn compact_call_frontend_component_host_assembly() {
    let (package, record) = fixture();
    let scratch = scratch();
    let source = frontend_source(&package, 4 + record.len());
    assert!(!assemble_source(&workspace_root(), &scratch.0, &package, &record, &source).is_empty());
}

#[test]
#[ignore = "requires configured FS-UAE; dotted first operand survives frontend label normalization"]
fn compact_call_frontend_component_fs_uae() {
    use crate::fs_uae_smoke::{
        run_prebuilt_compact_cli_case_from_env, OpforgeNativeCliPackageMode,
        OpforgeNativeCliParityCase, OpforgeNativeCliProof,
    };
    let root = workspace_root();
    let scratch = scratch();
    let (package, record) = fixture();
    let source = frontend_source(&package, 4 + record.len());
    let image = assemble_source(&root, &scratch.0, &package, &record, &source);
    let mut expected = vec![0; 4];
    expected.extend_from_slice(&record);
    let case = OpforgeNativeCliParityCase {
        name: "actual-call-frontend-component",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(source.as_bytes()),
        command_template: Some(""),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &[],
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/frontend-status.bin",
            rust_oracle: &expected,
        },
    };
    let result = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh actual native call frontend component completion");
    let FsUaeSmokeOutcome::Completed { runs } = result else {
        panic!("native execution required")
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].protocol_completed);
    assert_eq!(runs[0].exit_code, Some(0));
    assert!(runs[0].success);
}

fn scratch() -> Scratch {
    let path = std::env::temp_dir().join(format!(
        "opforge-call-component-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    std::fs::create_dir(&path).unwrap();
    Scratch(path)
}

#[test]
fn compact_call_preparation_component_host_assembly() {
    let (package, record) = fixture();
    let scratch = scratch();
    assert!(!assemble(&workspace_root(), &scratch.0, &package, &record).is_empty());
}

#[test]
#[ignore = "requires configured FS-UAE; numeric call preparation component, not frontend or full CLI parity"]
fn compact_call_preparation_component_fs_uae() {
    use crate::fs_uae_smoke::{
        run_prebuilt_compact_cli_case_from_env, OpforgeNativeCliPackageMode,
        OpforgeNativeCliParityCase, OpforgeNativeCliProof,
    };
    let root = workspace_root();
    let scratch = scratch();
    let (package, record) = fixture();
    let image = assemble(&root, &scratch.0, &package, &record);
    let mut expected = vec![0; 4];
    expected.extend_from_slice(&record);
    let case = OpforgeNativeCliParityCase {
        name: "actual-call-preparation-component",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(&record),
        command_template: Some(""),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &[],
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/prepared.bin",
            rust_oracle: &expected,
        },
    };
    let result = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh actual native call preparation component completion");
    let FsUaeSmokeOutcome::Completed { runs } = result else {
        panic!("native execution required")
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].protocol_completed);
    assert_eq!(runs[0].exit_code, Some(0));
    assert!(runs[0].success);
}

// Diagnostic representation check: frontend.line includes nested preparation.
// Compare its complete record with the current canonical operand contract; this
// is not instruction semantic parity or an oracle derived from native output.
fn nested_member_frontend_fixture(postfix: bool) -> (Vec<u8>, Vec<u8>, String) {
    let (package, _) = fixture();
    let core = RuntimeModelCore::from_registry(&default_registry()).unwrap();
    let resolved = core.resolve_pipeline("m68030", None).unwrap();
    let numeric = BinarySourcePackage::prepare(&core, &resolved).unwrap();
    let name = |text: &str, qualifier| {
        let id = numeric
            .names
            .iter()
            .position(|name| name.eq_ignore_ascii_case(text))
            .unwrap() as u16;
        [0, (id >> 8) as u8, id as u8, qualifier]
    };
    let qualifier = |text: &str| {
        (numeric
            .qualifiers
            .iter()
            .position(|name| name.eq_ignore_ascii_case(text))
            .unwrap()
            + 1) as u8
    };
    let mut record = vec![0, 1, 0, 3];
    record.extend(name("move", qualifier("w")));
    // Current compact scalar capsule: tag, payload size, PUSH_LITERAL 4, END.
    // This is the literal fixture contract reused by native identity/path probes.
    let four = [0x81, 3, 0x13, 4, 0];
    record.extend([14, 14]);
    record.extend(four);
    record.extend([15, 7]);
    // The package member field persists with no acquisition-only qualifier.
    record.extend(name("w", 0));
    record.push(4);
    record.extend(name("a0", 0));
    record.push(4);
    // Prepared multiplication node: tag, payload bytes, operator, left size.
    let index = name("d1", qualifier("l"));
    record.extend([
        0x82,
        (2 + index.len() + four.len()) as u8,
        20,
        index.len() as u8,
    ]);
    record.extend(index);
    record.extend(four);
    record.extend([15, 4]);
    record.extend(name("d0", 0));
    record[0] = (record.len() - 1) as u8;
    let source = frontend_source(&package, 4 + record.len()).replace(
        " cas2.w .pair(d0,d1),.pair(d2,d3),.pair((a0),(a1))",
        if postfix {
            " MOVE.W 4.W(A0,D1.L*4),D0"
        } else {
            " MOVE.W (4.W,A0,D1.L*4),D0"
        },
    );
    (package, record, source)
}

#[test]
fn compact_nested_member_frontend_component_host_assembly() {
    for postfix in [false, true] {
        let (package, record, source) = nested_member_frontend_fixture(postfix);
        let scratch = scratch();
        assert!(
            !assemble_source(&workspace_root(), &scratch.0, &package, &record, &source).is_empty()
        );
    }
}

#[test]
#[ignore = "requires configured FS-UAE; diagnostic exact prepared nested 4.W frontend record"]
fn compact_nested_member_frontend_component_fs_uae() {
    run_nested_member_frontend_component(false);
}

#[test]
#[ignore = "requires configured FS-UAE; postfix member retains canonical prepared field identity"]
fn compact_postfix_member_frontend_component_fs_uae() {
    run_nested_member_frontend_component(true);
}

fn run_nested_member_frontend_component(postfix: bool) {
    use crate::fs_uae_smoke::{
        run_prebuilt_compact_cli_case_from_env, OpforgeNativeCliPackageMode,
        OpforgeNativeCliParityCase, OpforgeNativeCliProof,
    };
    let root = workspace_root();
    let scratch = scratch();
    let (package, record, source) = nested_member_frontend_fixture(postfix);
    let image = assemble_source(&root, &scratch.0, &package, &record, &source);
    let mut expected = vec![0; 4];
    expected.extend_from_slice(&record);
    let case = OpforgeNativeCliParityCase {
        name: if postfix {
            "actual-postfix-member-frontend-component"
        } else {
            "actual-nested-member-frontend-component"
        },
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(source.as_bytes()),
        command_template: Some(""),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &[],
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/frontend-status.bin",
            rust_oracle: &expected,
        },
    };
    let result = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh actual nested member frontend completion");
    let FsUaeSmokeOutcome::Completed { runs } = result else {
        panic!("native execution required")
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].protocol_completed);
    assert_eq!(runs[0].exit_code, Some(0));
    assert!(runs[0].success);
}
