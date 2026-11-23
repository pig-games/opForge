//! Pure map text over completed views; no source collector or artifact wiring.
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};
use std::collections::HashMap;
use types::symbol::{SymbolTable, SymbolVisibility};
use vm::output_model::{
    MapFileDirective, MapSymbolsMode, PlacedSectionInfo, RegionState, SectionKind, SectionState,
};

type Row = (String, [u32; 13]);
fn fixture() -> (Vec<Vec<Row>>, Vec<u8>) {
    let long_region = "r".repeat(255);
    let long_section = "s".repeat(255);
    let region_rows = vec![
        RegionState {
            name: "ram".into(),
            start: 0,
            end: u32::MAX,
            cursor: 0,
            align: 1,
            placed: vec![],
        },
        RegionState {
            name: "RAM".into(),
            start: 0,
            end: u32::MAX,
            cursor: u32::MAX,
            align: u32::MAX,
            placed: vec![PlacedSectionInfo {
                name: "asection".into(),
            }],
        },
        RegionState {
            name: long_region.clone(),
            start: 0x1000000,
            end: 0x1000010,
            cursor: 0x1000002,
            align: 4,
            placed: vec![PlacedSectionInfo {
                name: long_section.clone(),
            }],
        },
    ];
    let section_rows = vec![
        (
            long_section,
            SectionState {
                base_addr: Some(u32::MAX),
                max_pc: 1,
                kind: SectionKind::Data,
                ..Default::default()
            },
            2,
        ),
        (
            "asection".into(),
            SectionState {
                kind: SectionKind::Code,
                ..Default::default()
            },
            1,
        ),
        (
            "ASection".into(),
            SectionState {
                base_addr: Some(0x10000),
                max_pc: 0x123456,
                kind: SectionKind::Bss,
                ..Default::default()
            },
            u32::MAX,
        ),
    ];
    let regions: HashMap<_, _> = region_rows
        .iter()
        .map(|r| (r.name.clone(), r.clone()))
        .collect();
    let sections: HashMap<_, _> = section_rows
        .iter()
        .map(|(name, s, _)| (name.clone(), s.clone()))
        .collect();
    let mut symbols = SymbolTable::new();
    let values = [0, 0xffff, 0x10000, 0xffffff, 0x1000000, u32::MAX];
    for i in (0..37).rev() {
        assert_eq!(
            symbols.add(
                &format!("main.sym{i:02}"),
                values[i % values.len()],
                false,
                if i % 3 == 0 {
                    SymbolVisibility::Public
                } else {
                    SymbolVisibility::Private
                },
                None,
            ),
            types::symbol::SymbolTableResult::Ok
        );
    }
    assert_eq!(
        symbols.add("main.FoldTie", 1, false, SymbolVisibility::Public, None),
        types::symbol::SymbolTableResult::Ok
    );
    assert_eq!(
        symbols.add(
            "temporary-unique-key",
            2,
            false,
            SymbolVisibility::Public,
            None,
        ),
        types::symbol::SymbolTableResult::Ok
    );
    // The formatter's input is a completed row sequence. Model equal folded
    // display keys directly, without asserting duplicate lookup declarations.
    symbols.entry_mut("temporary-unique-key").unwrap().name = "main.fOLDtIE".into();
    let mut expected = Vec::new();
    for mode in [
        MapSymbolsMode::All,
        MapSymbolsMode::Public,
        MapSymbolsMode::None,
    ] {
        let text = vm::output_artifacts::build_mapfile_text(
            &MapFileDirective {
                path: String::new(),
                symbols: mode,
            },
            &regions,
            &sections,
            &symbols,
        );
        assert!(text.contains("ram 0000 FFFFFFFF 0 4294967296 1\n"));
        assert!(text.find("RAM ").unwrap() < text.find("ram ").unwrap());
        if mode != MapSymbolsMode::None {
            assert!(text.find("main.FoldTie ").unwrap() < text.find("main.fOLDtIE ").unwrap());
        }
        expected.extend(text.bytes());
    }
    expected.extend(
        vm::output_artifacts::build_mapfile_text(
            &MapFileDirective {
                path: String::new(),
                symbols: MapSymbolsMode::All,
            },
            &HashMap::new(),
            &HashMap::new(),
            &SymbolTable::new(),
        )
        .bytes(),
    );
    let mut rows = vec![Vec::new(), Vec::new(), Vec::new()];
    for r in region_rows {
        let capacity = u64::from(r.end) - u64::from(r.start) + 1;
        let used = u64::from(r.cursor)
            .saturating_sub(u64::from(r.start))
            .min(capacity);
        let free = capacity - used;
        let fields = [
            r.name.len() as u32,
            r.start,
            r.end,
            (used >> 32) as u32,
            used as u32,
            (free >> 32) as u32,
            free as u32,
            r.align,
            0,
            0,
            0,
            0,
            0,
        ];
        rows[0].push((r.name, fields));
    }
    for (name, section, region) in section_rows {
        let fields = [
            name.len() as u32,
            section.base_addr.unwrap_or(0),
            0,
            0,
            0,
            0,
            0,
            0,
            section.size_bytes(),
            u32::from(section.base_addr.is_some()),
            match section.kind {
                SectionKind::Code => 1,
                SectionKind::Data => 2,
                SectionKind::Bss => 3,
            },
            region,
            0,
        ];
        rows[1].push((name, fields));
    }
    for s in symbols.entries() {
        let mut fields = [0; 13];
        fields[0] = s.name.len() as u32;
        fields[1] = s.val;
        fields[12] = u32::from(s.visibility == SymbolVisibility::Public);
        rows[2].push((s.name.clone(), fields));
    }
    (rows, expected)
}

fn views(rows: &[Vec<Row>]) -> String {
    let mut out = format!("REGION_COUNT = {}\nSECTION_COUNT = {}\nSYMBOL_COUNT = {}\nTables .long Rows0,Rows1,Rows2\n", rows[0].len(), rows[1].len(), rows[2].len());
    for (group, entries) in rows.iter().enumerate() {
        out.push_str(&format!(".align 4\nRows{group}\n"));
        for (i, (_, fields)) in entries.iter().enumerate() {
            out.push_str(&format!(
                ".long Name{group}_{i}\n.long {}\n",
                fields
                    .iter()
                    .map(|v| format!("${v:x}"))
                    .collect::<Vec<_>>()
                    .join(",")
            ));
        }
    }
    for (group, entries) in rows.iter().enumerate() {
        for (i, (name, _)) in entries.iter().enumerate() {
            out.push_str(&format!("Name{group}_{i}\n"));
            for chunk in name.as_bytes().chunks(32) {
                out.push_str(&format!(
                    ".byte {}\n",
                    chunk
                        .iter()
                        .map(u8::to_string)
                        .collect::<Vec<_>>()
                        .join(",")
                ));
            }
        }
    }
    out
}

fn assemble(telemetry: u8) -> (super::native_iterable_loops::Scratch, Vec<u8>, String) {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let native = root.join("native/motorola68000/amigaos");
    let dir = super::native_iterable_loops::scratch();
    let source = fs::read_to_string(native.join("tests/assembler/map_text_harness.asm")).unwrap();
    fs::write(dir.0.join("entry.asm"), &source).unwrap();
    fs::write(dir.0.join("map_text_views.i"), views(&fixture().0)).unwrap();
    let mut args = vec![
        "opforge".to_owned(),
        dir.0.join("entry.asm").to_string_lossy().into_owned(),
        "--cpu".into(),
        "68020".into(),
        "-M".into(),
        native.to_string_lossy().into_owned(),
        "-I".into(),
        native.to_string_lossy().into_owned(),
        "-I".into(),
        native.join("debug").to_string_lossy().into_owned(),
        "-I".into(),
        dir.0.to_string_lossy().into_owned(),
    ];
    if telemetry > 0 {
        args.extend(["--define".into(), "OPFORGE_DEBUG_CONTRACTS".into()]);
    }
    if telemetry > 1 {
        args.extend(["--define".into(), "OPFORGE_MEMORY_TELEMETRY".into()]);
    }
    let cli = Cli::parse_from(args);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.0.clone());
    run_with_validated_cli_with_context(&cli, &config).unwrap_or_else(|e| match e {
        cli_core::CliRunError::Assembler { error, .. } => {
            panic!("map text host assembly: {error}; {:?}", error.diagnostics())
        }
        other => panic!("map text host assembly: {other:?}"),
    });
    let image = fs::read(dir.0.join("map-text.hunk")).unwrap();
    (dir, image, source)
}

#[test]
fn native_map_text_host_assembles() {
    let (rows, expected) = fixture();
    assert_eq!(rows[2].len(), 39);
    assert!(!expected.is_empty());
    let (_, plain, _) = assemble(0);
    let (_, debug, _) = assemble(1);
    assert_eq!(plain, debug, "disabled instrumentation emits zero bytes");
    assert!(!assemble(2).1.is_empty());
}

#[test]
#[ignore = "requires FS-UAE; pure map text, leases, ordinal sorting and numeric ABI"]
fn native_map_text_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let expected = fixture().1;
    for telemetry in [0, 2] {
        let (_dir, image, source) = assemble(telemetry);
        let case = OpforgeNativeCliParityCase {
            name: "map-text-views",
            cpu_override: "68020",
            extra_assembly_defines: &[],
            source_override: Some(source.as_bytes()),
            command_template: Some(""),
            package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
            extra_guest_files: &[],
            proof: OpforgeNativeCliProof::ExactArtifact {
                relative_path: "Work/map-text.bin",
                rust_oracle: &expected,
            },
        };
        let result = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
            .expect("fresh map formatter completion");
        let FsUaeSmokeOutcome::Completed { runs } = result else {
            panic!("native execution required")
        };
        assert_eq!(runs.len(), 1);
        assert!(runs[0].success && runs[0].protocol_completed && runs[0].exit_code == Some(0));
    }
}
