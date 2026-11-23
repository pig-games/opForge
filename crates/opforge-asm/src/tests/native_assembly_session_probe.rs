//! Fresh native proof for the experimental assembly session lifecycle probe.
use super::native_iterable_loops::{build_image, scratch};
use super::native_source_cases::{self, Case};
use super::*;
use std::path::Path;

fn copy_tree(from: &Path, to: &Path) {
    fs::create_dir_all(to).unwrap();
    for entry in fs::read_dir(from).unwrap() {
        let entry = entry.unwrap();
        let target = to.join(entry.file_name());
        if entry.file_type().unwrap().is_dir() {
            copy_tree(&entry.path(), &target);
        } else {
            fs::copy(entry.path(), target).unwrap();
        }
    }
}

fn probe_snapshot(root: &Path, dir: &Path) -> PathBuf {
    // Package generation reads native inputs from this disposable copy. Only
    // its compact CLI source is changed; production sources stay untouched.
    let snapshot = dir.join("native-snapshot");
    copy_tree(&root.join("native"), &snapshot.join("native"));
    let app = snapshot.join("native/motorola68000/amigaos/assembler/driver.asm");
    let source = fs::read_to_string(&app).unwrap();
    let import = "\t.use opforge.assembler.layout.assembly as assembly\n";
    assert_eq!(source.matches(import).count(), 1);
    let source = source.replace(
        import,
        &format!("{import}\t.use opforge.tests.assembler.assembly_session_probe as probe\n"),
    );
    assert_eq!(source.matches("\tjsr assembly.assemble\n").count(), 1);
    fs::write(
        &app,
        source.replace("\tjsr assembly.assemble\n", "\tjsr probe.run\n"),
    )
    .unwrap();
    snapshot
}

#[test]
fn native_assembly_session_probe_host_assembles() {
    use clap::Parser;
    use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let input = dir.0.join("entry.asm");
    fs::write(&input, ".module main\n.cpu 68020\n.use opforge.tests.assembler.assembly_session_probe as probe\n.section entry,kind=code\nstart\n jsr probe.run\n rts\n.endsection\n.output \"session-probe.hunk\",format=hunk,sections=entry,code,data,bss\n.endmodule\n").unwrap();
    let native = root.join("native/motorola68000/amigaos");
    let cli = Cli::parse_from([
        "opforge".to_owned(),
        input.to_string_lossy().into_owned(),
        "-M".into(),
        native.to_string_lossy().into_owned(),
        "-I".into(),
        native.to_string_lossy().into_owned(),
        "-I".into(),
        native.join("debug").to_string_lossy().into_owned(),
    ]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.0.clone());
    run_with_validated_cli_with_context(&cli, &config).unwrap_or_else(|error| match error {
        cli_core::CliRunError::Assembler { error, .. } => {
            panic!("session probe: {error}; {:?}", error.diagnostics())
        }
        other => panic!("session probe: {other:?}"),
    });
    assert!(!fs::read(dir.0.join("session-probe.hunk"))
        .unwrap()
        .is_empty());
}

#[test]
#[ignore = "requires configured FS-UAE; fresh assembly session cleanup and output proof"]
fn native_assembly_session_probe_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let snapshot = probe_snapshot(&root, &dir.0);
    let image = build_image(&snapshot, &dir.0);
    let cases = cases();
    native_source_cases::run(&root, &image, &cases);
}

fn cases() -> [Case; 5] {
    [
        Case {
            name: "session-probe-text-map-escapes-modules".into(),
            cpu: "68020".into(),
            files: vec![(
                "entry.asm",
                r#".module first
.cpu 68020
.encode custom
.cdef "A","B",7
.edef "{cr}",13
.endencode
.enc custom
tracked: .byte "A{cr}"
.endmodule
.module second
.cpu 68020
.enc petscii
.byte "Az"
.endmodule
"#
                .into(),
            )],
            expected: Some(vec![7, 13, 0xc1, 0x5a]),
        },
        Case {
            name: "session-probe-text-module-reset".into(),
            cpu: "68020".into(),
            files: vec![(
                "entry.asm",
                r#".module first
.cpu 68020
.encode custom
.tdef "xy",9
.endencode
.enc custom
tracked: .byte "xy"
.endmodule
.module second
.cpu 68020
.byte "xy"
.endmodule
"#
                .into(),
            )],
            expected: Some(vec![9, 10, b'x', b'y']),
        },
        // The probe advances one complete record at a time, including control
        // records. Nested iteration and branch state must survive suspension,
        // then be rebuilt correctly for convergence and strict emission.
        Case {
            name: "session-probe-suspended-control-state".into(),
            cpu: "68020".into(),
            files: vec![(
                "entry.asm",
                r#".module entry
.cpu 68020
tracked:
item=19
.for item in {1,2}
.if item==1
.for 2
.byte item+10
.endfor
.else
.byte item+20
.endif
.endfor
.byte item
.endmodule
"#
                .into(),
            )],
            expected: Some(vec![11, 11, 22, 19]),
        },
        // PC-dependent while state must survive budget-one advances and be
        // reset for final emission. Inactive bodies must remain unevaluated.
        Case {
            name: "session-probe-suspended-while-state".into(),
            cpu: "68020".into(),
            files: vec![(
                "entry.asm",
                ".cpu 68020\ntracked:\n.while $<3\n.byte 7\n.endwhile\n.while 0\n.byte missing\n.endwhile\n.byte 8\n".into(),
            )],
            expected: Some(vec![7, 7, 7, 7, 8]),
        },
        Case {
            name: "session-probe-growing-6502-package".into(),
            cpu: "6502".into(),
            files: vec![("entry.asm", ".cpu 6502\ntracked: .byte 7\n".into())],
            expected: Some(vec![7]),
        },
    ]
}

#[test]
fn native_assembly_session_probe_rust_controls() {
    for case in cases() {
        let dir = scratch();
        let actual = super::native_active_includes::live_oracle(&dir.0, &case.files);
        assert_eq!(Some(actual), case.expected, "{}", case.name);
    }
}
