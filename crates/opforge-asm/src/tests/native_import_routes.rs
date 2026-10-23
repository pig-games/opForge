//! Native import routing repeats must preserve alias precedence and invalidation.
use super::native_iterable_loops::scratch;
use super::*;

const PROBE: &str = r#"
    .pub
probeRun .block
    movem.l d1-d7/a0-a6, -(sp)
    moveq #88, d7
    lea RouteScope, a6
    lea layout.IMPORT_STATE(a6), a4
    movea.l a4, a0
    bsr.w begin
    bne.w finish
    lea HEADS(a4), a0
    moveq #4, d0
    jsr memory.reserveExact
    bne.w finish
    moveq #2, d0
    movea.l a4, a0
    bsr.w reserveItems
    bne.w finish
    ; Four immutable spellings, including opaque name handle zero.
    lea ProviderName, a1
    moveq #8, d2
    moveq #0, d3
    bsr.w appendNameEntry
    bne.w finish
    lea AliasName, a1
    moveq #5, d2
    moveq #1, d3
    bsr.w appendNameEntry
    bne.w finish
    lea AliasQuery, a1
    moveq #11, d2
    moveq #2, d3
    bsr.w appendNameEntry
    bne.w finish
    lea FullQuery, a1
    moveq #14, d2
    moveq #3, d3
    bsr.w appendNameEntry
    bne.w finish
    lea OtherQuery, a1
    moveq #11, d2
    moveq #4, d3
    bsr.w appendNameEntry
    bne.w finish
    movea.l HEADS_POINTER(a4), a0
    move.w #1, (a0)
    clr.w 2(a0)
    movea.l ITEMS_POINTER(a4), a0
    clr.w Item.Target(a0)
    move.w #1, Item.Qualifier(a0)
    clr.w Item.Next(a0)
    move.w #1, COUNT(a4)
    move.w #100, layout.State.Base(a6)
    move.w #5, layout.State.Count(a6)
    lea ProbeProxy, a3
    move.w #1, records.Entry.Owner(a3)
    move.w #records.TEMPLATE_PROXY, records.Entry.Flags(a3)
    lea routeBinder, a5
    ; Repeat the alias, then a full path: both must reach the same spelling.
    move.l #2, records.Entry.Name(a3)
    move.w #11, records.Entry.Length(a3)
    .for repetition in {0, 1, 2}
    bsr.w resolve
    bne.w finish
    cmpi.l #103, d1
    bne.w finish
    .endfor
    move.l #3, records.Entry.Name(a3)
    move.w #14, records.Entry.Length(a3)
    .for repetition in {0, 1, 2}
    bsr.w resolve
    bne.w finish
    cmpi.l #103, d1
    bne.w finish
    .endfor
    ; An appended matching full path makes the prior cached route ambiguous.
    movea.l ITEMS_POINTER(a4), a0
    lea ITEM_BYTES(a0), a1
    clr.w Item.Target(a1)
    move.w #1, Item.Qualifier(a1)
    move.w #1, Item.Next(a1)
    movea.l HEADS_POINTER(a4), a0
    move.w #2, (a0)
    move.w #2, COUNT(a4)
    bsr.w resolve
    beq.w finish
    ; Restoring the old graph generation permits the alias again. Owner and
    ; original name are independent keys; neither may inherit that alias.
    movea.l HEADS_POINTER(a4), a0
    move.w #1, (a0)
    move.w #1, COUNT(a4)
    move.l #2, records.Entry.Name(a3)
    move.w #11, records.Entry.Length(a3)
    bsr.w resolve
    bne.w finish
    move.w #2, records.Entry.Owner(a3)
    bsr.w resolve
    beq.w finish
    move.w #1, records.Entry.Owner(a3)
    move.l #4, records.Entry.Name(a3)
    bsr.w resolve
    beq.w finish
    ; Release/begin must invalidate even though the item generation restarts.
    movea.l a4, a0
    bsr.w release
    movea.l a4, a0
    bsr.w begin
    bne.w finish
    lea ROUTES+RouteRow.Owner(a4), a0
    move.w #ROUTE_ROWS-1, d0
checkReleased
    tst.w (a0)
    bne.w finish
    adda.w #ROUTE_ROW_BYTES, a0
    dbra d0, checkReleased
    moveq #0, d7
finish
    movea.l a4, a0
    bsr.w release
    lea layout.LEXICAL_STATE(a6), a0
    jsr lexical.release
    move.l d7, d0
    movem.l (sp)+, d1-d7/a0-a6
    tst.l d0
    rts
    .bend ; probeRun
appendNameEntry .block
    movem.l d1-d3/a0-a1, -(sp)
    lea layout.LEXICAL_STATE(a6), a0
    move.l d2, d0
    move.l d3, d1
    jsr lexical.appendName
    bne.w done
    lea ProbeEntry, a1
    move.l d1, records.Entry.Name(a1)
    move.w d2, records.Entry.Length(a1)
    move.w #1, records.Entry.TemplateFlags(a1)
    move.l d3, d0
    jsr lexical.appendEntry
done
    movem.l (sp)+, d1-d3/a0-a1
    tst.l d0
    rts
    .bend ; appendNameEntry
; Reject wrong canonical spellings, so stale owner/name routes are observable.
routeBinder .block
    movem.l d2/a0-a1, -(sp)
    cmpi.l #14, d0
    bne.w bad
    lea FullQuery, a1
    moveq #13, d2
compare
    cmpm.b (a0)+, (a1)+
    bne.w bad
    dbra d2, compare
    moveq #103, d1
    moveq #0, d0
    bra.w done
bad
    moveq #1, d0
done
    movem.l (sp)+, d2/a0-a1
    tst.l d0
    rts
    .bend ; routeBinder
"#;

fn source(root: &Path, dir: &Path) -> String {
    let symbols = root.join("native/motorola68000/amigaos/assembler/symbols");
    let original = fs::read_to_string(symbols.join("imports.asm")).unwrap();
    let mut overlay = String::new();
    for line in original.lines() {
        if let Some(include) = line.trim().strip_prefix(".include \"") {
            let relative = include.strip_suffix('"').unwrap();
            overlay.push_str(&format!(
                "    .include \"{}\"\n",
                symbols.join(relative).display()
            ));
        } else {
            overlay.push_str(line);
            overlay.push('\n');
        }
    }
    overlay = overlay.replace(
        ".module opforge.assembler.symbols.imports",
        ".module route_probe",
    );
    overlay = overlay.replacen("\t.endsection", &format!("{PROBE}\n\t.endsection"), 1);
    overlay = overlay.replace(
        "\t.endmodule",
        r#"
    .section data, kind=data
ProviderName .byte "provider"
AliasName .byte "alias"
AliasQuery .byte "alias.value"
FullQuery .byte "provider.value"
OtherQuery .byte "other.value"
    .endsection
    .section bss, kind=bss
RouteScope .res byte, layout.IMPORT_STATE+SCRATCH_BYTES
ProbeEntry .res byte, records.ENTRY_BYTES
ProbeProxy .res byte, records.ENTRY_BYTES
    .endsection
    .endmodule
"#,
    );
    fs::write(dir.join("route_probe.asm"), overlay).unwrap();
    let harness = fs::read_to_string(
        root.join("native/motorola68000/amigaos/tests/assembler/name_store_harness.asm"),
    )
    .unwrap();
    harness
        .replace(
            "opforge.tests.assembler.name_store_harness",
            "opforge.tests.assembler.import_route_harness",
        )
        .replace(
            ".use opforge.tests.assembler.name_store_probe as probe",
            ".use route_probe as probe",
        )
        .replace("jsr probe.run", "jsr probe.probeRun")
        .replace("name-store-probe", "import-route-probe")
}

fn image(root: &Path, dir: &Path, source: &str, reference: bool) -> Vec<u8> {
    use clap::Parser;
    use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};
    let entry = dir.join("entry.asm");
    fs::write(&entry, source).unwrap();
    let native = root.join("native/motorola68000/amigaos");
    let mut args = vec![
        "opForge".into(),
        entry.to_string_lossy().into_owned(),
        "--cpu".into(),
        "68020".into(),
        "-M".into(),
        native.to_string_lossy().into_owned(),
        "-I".into(),
        native.to_string_lossy().into_owned(),
        "-M".into(),
        dir.to_string_lossy().into_owned(),
    ];
    if reference {
        args.extend(["-D".into(), "OPFORGE_REFERENCE_LOOKUP=1".into()]);
    }
    let cli = Cli::parse_from(args);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.into());
    run_with_validated_cli_with_context(&cli, &config).unwrap_or_else(|error| match error {
        cli_core::CliRunError::Assembler { error, .. } => panic!(
            "import route probe: {error}; diagnostics: {:?}",
            error.diagnostics()
        ),
        other => panic!("import route probe: {other:?}"),
    });
    fs::read(dir.join("import-route-probe.hunk")).unwrap()
}

fn root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap()
}

#[test]
fn native_import_routes_host_assembles() {
    let root = root();
    let dir = scratch();
    for reference in [false, true] {
        let generated = source(&root, &dir.0);
        let image = image(&root, &dir.0, &generated, reference);
        assert!(!image.is_empty());
    }
}

#[test]
#[ignore = "requires configured FS-UAE; import routing cache and reference parity"]
fn native_import_routes_fs_uae() {
    let root = root();
    let dir = scratch();
    let source = source(&root, &dir.0);
    for reference in [false, true] {
        let image = image(&root, &dir.0, &source, reference);
        let case = OpforgeNativeCliParityCase {
            name: "import-route-probe",
            cpu_override: "68020",
            extra_assembly_defines: &[],
            source_override: Some(source.as_bytes()),
            command_template: Some(""),
            package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
            extra_guest_files: &[],
            proof: OpforgeNativeCliProof::ExactArtifact {
                relative_path: "Work/import-route-probe.bin",
                rust_oracle: &[0x5a],
            },
        };
        let _guard = fs_uae_native_cli_smoke_lock().lock().unwrap();
        let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
            .unwrap_or_else(|error| panic!("fresh import route proof: {error}"));
        let FsUaeSmokeOutcome::Completed { runs } = outcome else {
            panic!("native execution required")
        };
        assert_eq!(runs.len(), 1);
        assert!(runs[0].success && runs[0].protocol_completed && runs[0].exit_code == Some(0));
    }
}
