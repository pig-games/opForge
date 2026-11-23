// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

use super::*;

const SYMBOL_ORDER: [u8; 36] = [
    17, 0, 35, 2, 33, 4, 31, 6, 29, 8, 27, 10, 25, 12, 23, 14, 21, 16, 19, 18, 1, 20, 3, 22, 5, 24,
    7, 26, 9, 28, 11, 30, 13, 32, 15, 34,
];
const PUBLIC_POSITIONS: [usize; 2] = [1, 33];

#[test]
fn native_map_symbols_live_rust_complete_order_and_visibility() {
    // Level A: live Rust fixes canonical names, stable lexical order, values,
    // and public filtering for labels below and above native index 32.
    let oracle = build_map_symbols_oracle();
    assert_eq!(oracle.all, expected_map(false));
    assert_eq!(oracle.public, expected_map(true));
    assert_eq!(oracle.none, expected_map_without_symbols());
    assert_eq!(oracle.bin, (0_u8..36).collect::<Vec<_>>());
}

struct MapSymbolsOracle {
    bin: Vec<u8>,
    all: Vec<u8>,
    public: Vec<u8>,
    none: Vec<u8>,
}

fn map_symbols_source() -> String {
    let mut source = String::from(".module main\n.cpu 6502\n.org $8000\n");
    for (position, symbol) in SYMBOL_ORDER.iter().enumerate() {
        if PUBLIC_POSITIONS.contains(&position) {
            source.push_str(".pub\n");
        }
        source.push_str(&format!("sym{symbol:02}: .byte ${position:02x}\n"));
        if PUBLIC_POSITIONS.contains(&position) {
            source.push_str(".priv\n");
        }
    }
    source.push_str(".mapfile \"build/symbols-all.map\", symbols=all\n");
    source.push_str(".mapfile \"build/symbols-public.map\", symbols=public\n");
    source.push_str(".mapfile \"build/symbols-none.map\"\n");
    source.push_str(".endmodule\n");
    source
}

fn expected_map(public_only: bool) -> Vec<u8> {
    let mut text = String::from(
        "Regions\nname start end used free align\n\nSections\nname base size kind region\n",
    );
    text.push_str("\nSymbols\nname value visibility\n");
    for symbol in 0_u8..36 {
        let position = SYMBOL_ORDER
            .iter()
            .position(|candidate| *candidate == symbol)
            .expect("symbol permutation is complete");
        let is_public = PUBLIC_POSITIONS.contains(&position);
        if !public_only || is_public {
            let visibility = if is_public { "public" } else { "private" };
            text.push_str(&format!(
                "main.sym{symbol:02} {:04X} {visibility}\n",
                0x8000 + position
            ));
        }
    }
    text.into_bytes()
}

fn build_map_symbols_oracle() -> MapSymbolsOracle {
    let source = map_symbols_source();
    build_map_symbols_oracle_from_source(source.as_bytes())
}

fn build_map_symbols_oracle_from_source(source: &[u8]) -> MapSymbolsOracle {
    let oracle_dir = create_temp_dir("native-map-symbols-oracle");
    struct OracleDir(std::path::PathBuf);
    impl Drop for OracleDir {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }
    let _oracle_guard = OracleDir(oracle_dir.clone());
    fs::create_dir_all(oracle_dir.join("build")).expect("create map-symbol oracle directory");
    let input_path = oracle_dir.join("input.asm");
    fs::write(&input_path, source).expect("write map-symbol oracle source");
    let bin_path = oracle_dir.join("build/symbols.bin");
    let cli = Cli::parse_from([
        "opForge".to_string(),
        input_path.to_string_lossy().into_owned(),
        "--bin".to_string(),
        bin_path.to_string_lossy().into_owned(),
        "--cpu".to_string(),
        "m6502".to_string(),
    ]);
    let mut config = validate_cli(&cli).expect("validate map-symbol Rust CLI");
    config.out_dir = Some(oracle_dir.clone());
    run_with_validated_cli_with_context(&cli, &config).expect("run map-symbol live Rust CLI");
    MapSymbolsOracle {
        bin: fs::read(bin_path).expect("read map-symbol Rust BIN"),
        all: fs::read(oracle_dir.join("build/symbols-all.map")).expect("read all-symbol Rust map"),
        public: fs::read(oracle_dir.join("build/symbols-public.map"))
            .expect("read public-symbol Rust map"),
        none: fs::read(oracle_dir.join("build/symbols-none.map")).expect("read no-symbol Rust map"),
    }
}

fn map_membership_source(providers: &str, body: &str) -> String {
    format!(".module main\n.cpu 6502\n.org $1000\n{body}.mapfile \"build/symbols-all.map\", symbols=all\n.mapfile \"build/symbols-public.map\", symbols=public\n.mapfile \"build/symbols-none.map\"\n.endmodule\n{providers}")
}

fn map_membership_cases() -> [(&'static str, &'static str, &'static str); 5] {
    [
        ("declaration-case", "", ".word latelabel\n.pub\nLateLabel: .byte 1\n.priv\nMiXeD .const 7\nchanging .var 1\nCHANGING .set 9\n.byte changing\n"),
        ("macro-block-repeat-scopes", "", "emit .macro\nlocal .const 9\n.byte local\n.endmacro\n.emit\nNamed .emit\n.block\nAnon: .byte 2\n.bend\nNamedBlock .block\nChild: .byte 3\n.bend\n.bfor 2\nInside: .byte 4\n.endfor\n"),
        ("named-iteration-scopes", "", "points .bfor i in 0..=1\nx .byte i\ny .byte i+10\n.endfor\n.word points[1].x\n"),
        ("struct-compound-shadow", "", "Point .struct\nx .byte ?\ny .byte ?\n.endstruct\nitems={8,9}\n.for items in {2}\n.byte items\n.endfor\n.byte items[0]\n"),
        ("private-provider-no-alias", ".module provider\n.cpu 6502\nPrivateValue .const 5\n.pub\nExported .const PrivateValue+2\n.priv\nHidden .const 3\n.endmodule\n", ".use provider as alias\n.byte alias.Exported\n"),
    ]
}

#[test]
fn native_map_symbols_rust_membership_and_spelling() {
    let cases = map_membership_cases();
    for (name, providers, body) in cases {
        let oracle =
            build_map_symbols_oracle_from_source(map_membership_source(providers, body).as_bytes());
        assert_map_membership_oracle(name, &oracle);
    }
}

fn assert_map_membership_oracle(name: &str, oracle: &MapSymbolsOracle) {
    let (all, public, bin): (&str, &str, &[u8]) = match name {
        "declaration-case" => (
            "main.changing 0009 private\nmain.LateLabel 1002 public\nmain.MiXeD 0007 private\n",
            "main.LateLabel 1002 public\n", &[2, 16, 1, 9]),
        "macro-block-repeat-scopes" => (
            "main.__scope1.local 0009 private\nmain.__scope2.Anon 1002 private\nmain.__scope3.Inside 1004 private\nmain.__scope4.Inside 1005 private\nmain.Named 1001 private\nmain.Named.local 0009 private\nmain.NamedBlock 1003 private\nmain.NamedBlock.Child 1003 private\n",
            "", &[9, 9, 2, 3, 4, 4]),
        "named-iteration-scopes" => (
            "main.__scope1.x 1000 private\nmain.__scope1.y 1001 private\nmain.__scope2.x 1002 private\nmain.__scope2.y 1003 private\n",
            "", &[0, 10, 1, 11, 2, 16]),
        "struct-compound-shadow" => (
            "main.items 0000 private\nmain.Point 0002 private\nmain.Point.x 0000 private\nmain.Point.y 0001 private\n",
            "", &[2, 8]),
        "private-provider-no-alias" => (
            "provider.Exported 0007 public\nprovider.Hidden 0003 private\nprovider.PrivateValue 0005 private\n",
            "provider.Exported 0007 public\n", &[7]),
        _ => unreachable!(),
    };
    assert_eq!(
        oracle.all,
        expected_membership_map(all),
        "{name}: all symbols"
    );
    assert_eq!(
        oracle.public,
        expected_membership_map(public),
        "{name}: public symbols"
    );
    assert_eq!(oracle.bin, bin, "{name}: emitted values");
    assert_eq!(
        oracle.none,
        expected_map_without_symbols(),
        "{name}: no symbols"
    );
}

fn expected_membership_map(rows: &str) -> Vec<u8> {
    format!("Regions\nname start end used free align\n\nSections\nname base size kind region\n\nSymbols\nname value visibility\n{rows}").into_bytes()
}

fn map_scope_counter_source() -> String {
    let body = "emit .macro\nlocal .const 9\n.byte local\n.endmacro\n.block\nHead: .byte 1\n.bend\n lda Forward\n.bfor 2\n.emit\n.endfor\nForward: .byte 3\n";
    map_membership_source("", body).replace(".org $1000", ".org 0")
}

#[test]
fn native_map_symbols_rust_scope_counter_with_forward_reference() {
    let source = map_scope_counter_source();
    let oracle = build_map_symbols_oracle_from_source(source.as_bytes());
    assert_map_scope_counter_oracle(&oracle);
}

fn assert_map_scope_counter_oracle(oracle: &MapSymbolsOracle) {
    // Forward LDA retains the absolute form; the final label is at byte six.
    assert_eq!(oracle.bin, [1, 0xad, 6, 0, 9, 9, 3]);
    assert_eq!(oracle.all, expected_membership_map(
        "main.__scope1.Head 0000 private\nmain.__scope2.__scope3.local 0009 private\nmain.__scope4.__scope5.local 0009 private\nmain.Forward 0006 private\n"));
    assert_eq!(oracle.public, expected_membership_map(""));
    assert_eq!(oracle.none, expected_map_without_symbols());
}

fn expected_map_without_symbols() -> Vec<u8> {
    b"Regions\nname start end used free align\n\nSections\nname base size kind region\n".to_vec()
}

fn map_multiartifact_controls() -> Vec<(String, String, MapSymbolsOracle)> {
    let source = map_symbols_source();
    let oracle = build_map_symbols_oracle_from_source(source.as_bytes());
    assert_eq!(oracle.all, expected_map(false));
    assert_eq!(oracle.public, expected_map(true));
    assert_eq!(oracle.none, expected_map_without_symbols());
    assert_eq!(oracle.bin, (0_u8..36).collect::<Vec<_>>());
    let mut controls = vec![("complete-order-and-visibility".into(), source, oracle)];
    for (name, providers, body) in map_membership_cases() {
        let source = map_membership_source(providers, body);
        let oracle = build_map_symbols_oracle_from_source(source.as_bytes());
        assert_map_membership_oracle(name, &oracle);
        controls.push((name.into(), source, oracle));
    }
    let placed = ".module main\n.cpu 6502\n.use provider (Entry) as d\n.region ROM,$1000,$10ff\n.section Image\n.word d.Entry\n.endsection\n.place Image in ROM\n.mapfile \"build/symbols-all.map\", symbols=all\n.mapfile \"build/symbols-public.map\", symbols=public\n.mapfile \"build/symbols-none.map\"\n.endmodule\n.module provider\n.cpu 6502\n.pub\n.section Image\nEntry .block\n.priv\nLocal: .byte 1\n.bend\nUnused .block\nGhost: .byte 2\n.bend\n.endsection\n.endmodule\n";
    let oracle = build_map_symbols_oracle_from_source(placed.as_bytes());
    let geometry = "Regions\nname start end used free align\nROM 1000 10FF 3 253 1\n\nSections\nname base size kind region\nImage 1000 3 code ROM\n";
    let public =
        format!("{geometry}\nSymbols\nname value visibility\nprovider.Entry 1000 public\n");
    assert_eq!(oracle.bin, [1, 0, 0x10]);
    assert_eq!(oracle.none, geometry.as_bytes());
    assert_eq!(oracle.public, public.as_bytes());
    assert_eq!(
        oracle.all,
        format!("{public}provider.Entry.Local 1000 private\n").as_bytes()
    );
    controls.push(("placed-provider-selection".into(), placed.into(), oracle));
    let source = map_scope_counter_source();
    let oracle = build_map_symbols_oracle_from_source(source.as_bytes());
    assert_map_scope_counter_oracle(&oracle);
    controls.push(("nested-scopes-forward-reference".into(), source, oracle));
    controls
}

#[test]
fn native_map_symbols_multiartifact_rust_oracles() {
    assert_eq!(map_multiartifact_controls().len(), 8);
}

fn map_occurrence_edge_controls() -> Vec<(String, String, MapSymbolsOracle)> {
    let cases = [
        (
            "enclosing-mutable-update",
            "",
            ".pub\nMiXeD .var 1\n.priv\n.namespace outer\n.namespace inner\nMIXED += 4\n.byte mixed\n.endnamespace\n.endnamespace\n.byte MiXeD\n",
            "main.MiXeD 0005 public\n",
            "main.MiXeD 0005 public\n",
            &[5, 5][..],
        ),
        (
            "selected-declaration-case",
            "",
            ".word CHOSEN\n.pub\n.if 0\nChOsEn .const 1\n.else\ncHoSeN .const 7\n.endif\n.byte chosen\n",
            "main.cHoSeN 0007 public\n",
            "main.cHoSeN 0007 public\n",
            &[7, 0, 7][..],
        ),
        (
            "macro-substituted-declaration-name",
            "",
            "MAKE .macro name=DeFaUlT\n@1 .const 7\n.byte @1\n.endmacro\n.MAKE ArGuMeNt\n.MAKE\n",
            "main.__scope1.ArGuMeNt 0007 private\nmain.__scope2.DeFaUlT 0007 private\n",
            "",
            &[7, 7][..],
        ),
        (
            "stored-template-declaration-spelling",
            ".module provider\n.cpu 6502\n.pub\nemit .macro name=DeFaUlT\n@1 .const 7\n.byte @1\n.endmacro\n.endmodule\n",
            ".use provider as p\n.p.emit ArGuMeNt\n.p.emit\n",
            "main.__scope1.ArGuMeNt 0007 private\nmain.__scope2.DeFaUlT 0007 private\n",
            "",
            &[7, 7][..],
        ),
    ];
    cases
        .into_iter()
        .map(|(name, provider, body, all, public, bin)| {
            let source = map_membership_source(provider, body);
            let oracle = build_map_symbols_oracle_from_source(source.as_bytes());
            assert_eq!(oracle.bin, bin, "{name}: binary");
            assert_eq!(
                oracle.all,
                expected_membership_map(all),
                "{name}: all symbols"
            );
            assert_eq!(
                oracle.public,
                expected_membership_map(public),
                "{name}: public symbols"
            );
            assert_eq!(
                oracle.none,
                expected_map_without_symbols(),
                "{name}: no symbols"
            );
            (name.into(), source, oracle)
        })
        .collect()
}

#[test]
fn native_map_symbols_occurrence_edges_rust_oracles() {
    assert_eq!(map_occurrence_edge_controls().len(), 4);
}

#[test]
#[ignore = "requires OPFORGE_MAP_IMAGE; occurrence edge binaries without map requests"]
fn native_map_symbols_occurrence_edges_binary_fs_uae() {
    run_map_binary_controls(map_occurrence_edge_controls());
}

#[test]
#[ignore = "requires OPFORGE_MAP_IMAGE; occurrence edge BIN and all/public/none maps"]
fn native_map_symbols_occurrence_edges_multiartifact_fs_uae() {
    run_map_multiartifact_controls(map_occurrence_edge_controls());
}

#[test]
#[ignore = "requires OPFORGE_MAP_IMAGE; unchanged binary controls without map requests"]
fn native_map_symbols_binary_controls_fs_uae() {
    run_map_binary_controls(map_multiartifact_controls());
}

fn run_map_binary_controls(controls: Vec<(String, String, MapSymbolsOracle)>) {
    let root = workspace_root();
    let image = fs::read(
        std::env::var_os("OPFORGE_MAP_IMAGE")
            .expect("set OPFORGE_MAP_IMAGE to the frozen compact CLI"),
    )
    .unwrap();
    let cases: Vec<_> = controls
        .into_iter()
        .map(
            |(name, source, oracle)| crate::fs_uae_smoke::native_source_cases::Case {
                name: format!("map-binary-control-{name}"),
                cpu: "6502".into(),
                files: vec![(
                    "entry.asm",
                    source
                        .lines()
                        .filter(|line| !line.starts_with(".mapfile "))
                        .map(|line| format!("{line}\n"))
                        .collect(),
                )],
                expected: Some(oracle.bin),
            },
        )
        .collect();
    crate::fs_uae_smoke::native_source_cases::run(&root, &image, &cases);
}

#[test]
#[ignore = "requires OPFORGE_MAP_IMAGE; exact BIN and all/public/none map artifacts"]
fn native_map_symbols_multiartifact_fs_uae() {
    let controls = map_multiartifact_controls();
    assert_eq!(controls.len(), 8);
    run_map_multiartifact_controls(controls);
}

fn run_map_multiartifact_controls(controls: Vec<(String, String, MapSymbolsOracle)>) {
    use crate::fs_uae_smoke::{
        run_prebuilt_compact_cli_breadth_from_env, OpforgeNativeCliExpectedArtifact,
        OpforgeNativeCliGuestFile, OpforgeNativeCliPackageMode, OpforgeNativeCliParityCase,
        OpforgeNativeCliProof,
    };
    let root = workspace_root();
    let image = fs::read(
        std::env::var_os("OPFORGE_MAP_IMAGE")
            .expect("set OPFORGE_MAP_IMAGE to the frozen compact CLI"),
    )
    .unwrap();
    let (package_path, package) = crate::native_package_build::test_cpu_package("mos6502", "m6502");
    let (common_path, common) = crate::native_package_build::test_common_package("mos6502");
    let artifacts: Vec<_> = controls
        .iter()
        .map(|(_, _, oracle)| {
            vec![
                OpforgeNativeCliExpectedArtifact {
                    relative_path: "Work/build/symbols.bin",
                    rust_oracle: &oracle.bin,
                },
                OpforgeNativeCliExpectedArtifact {
                    relative_path: "Work/build/symbols-all.map",
                    rust_oracle: &oracle.all,
                },
                OpforgeNativeCliExpectedArtifact {
                    relative_path: "Work/build/symbols-public.map",
                    rust_oracle: &oracle.public,
                },
                OpforgeNativeCliExpectedArtifact {
                    relative_path: "Work/build/symbols-none.map",
                    rust_oracle: &oracle.none,
                },
            ]
        })
        .collect();
    let files: Vec<_> = controls
        .iter()
        .map(|(_, source, _)| {
            vec![
                OpforgeNativeCliGuestFile {
                    relative_path: "entry.asm",
                    bytes: source.as_bytes(),
                },
                OpforgeNativeCliGuestFile {
                    relative_path: "build/.keep",
                    bytes: &[],
                },
                OpforgeNativeCliGuestFile {
                    relative_path: &package_path,
                    bytes: &package,
                },
                OpforgeNativeCliGuestFile {
                    relative_path: &common_path,
                    bytes: &common,
                },
            ]
        })
        .collect();
    let cases: Vec<_> = controls
        .iter()
        .zip(&artifacts)
        .zip(&files)
        .map(
            |(((name, source, _), artifacts), files)| OpforgeNativeCliParityCase {
                name,
                cpu_override: "68020",
                extra_assembly_defines: &[],
                source_override: Some(source.as_bytes()),
                command_template: Some(
                    "Work:entry.asm --bin Work:build/symbols.bin -P Work:cpu-support",
                ),
                package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
                extra_guest_files: files,
                proof: OpforgeNativeCliProof::ExactArtifacts(artifacts),
            },
        )
        .collect();
    let results = run_prebuilt_compact_cli_breadth_from_env(&root, &cases, &image, 8)
        .expect("fresh multiartifact map-symbol baseline");
    assert_eq!(results.len(), controls.len());
    let mut failures = Vec::new();
    for (((name, _, _), expected), result) in controls.iter().zip(&artifacts).zip(&results) {
        let Some(run) = result.run.as_ref() else {
            failures.push(format!("{name}: no fresh completion: {:?}", result.error));
            continue;
        };
        let passed = result.error.is_none()
            && run.protocol_completed
            && run.exit_code == Some(0)
            && run.success;
        eprintln!("MAP_SYMBOLS_CASE name={name} protocol={} exit={:?} artifacts={} timing=None (correctness-only)",
            run.protocol_completed, run.exit_code, if passed { "exact" } else { "failed" });
        if !passed {
            failures.push(format!(
                "{name}: {:?}; exit={:?}, stdout={:?}, stderr={:?}",
                result.error, run.exit_code, run.stdout, run.stderr
            ));
            for artifact in expected {
                let actual = run
                    .captured_artifacts
                    .get(Path::new(artifact.relative_path));
                eprintln!("MAP_SYMBOLS_ARTIFACT name={name} path={} exact={} expected_bytes={} actual_bytes={:?}",
                    artifact.relative_path, actual.map(Vec::as_slice) == Some(artifact.rust_oracle),
                    artifact.rust_oracle.len(), actual.map(Vec::len));
                if artifact.relative_path.ends_with(".map") {
                    if let Some(actual) =
                        actual.filter(|actual| actual.as_slice() != artifact.rust_oracle)
                    {
                        eprintln!(
                            "MAP_SYMBOLS_ACTUAL name={name} path={}\n{}",
                            artifact.relative_path,
                            String::from_utf8_lossy(actual)
                        );
                    }
                }
            }
        }
    }
    assert!(
        failures.is_empty(),
        "multiartifact map-symbol gaps:\n{}",
        failures.join("\n")
    );
}

// Section/region identities are separate from casefolded source symbols.
fn map_layout_case_controls() -> Vec<(String, String, MapSymbolsOracle)> {
    map_layout_case_controls_with_origin(false)
}

fn map_layout_case_controls_with_origin(
    ambient_origin: bool,
) -> Vec<(String, String, MapSymbolsOracle)> {
    [
        ("section-case", "code", "Code", "ram", "ram"),
        ("section-renamed", "code", "data", "ram", "ram"),
        ("region-case", "code", "data", "ram", "Ram"),
        ("region-renamed", "code", "data", "ram", "rom"),
    ]
    .into_iter()
    .map(|(name, first, second, region, other_region)| {
        let extra_region = if region == other_region { String::new() } else {
            format!(".region {other_region},$1002,$1003\n")
        };
        // Reopen the exact first spelling; its first declaration owns display
        // case while the differently cased section remains an independent key.
        let end = if region == other_region { "$1003" } else { "$1001" };
        let body = format!(".region {region},$1000,{end}\n{extra_region}.section {first}\n.byte $11\n.endsection\n.section {second}\n.byte $22,$33\n.endsection\n.section {first}\n.byte $44\n.endsection\n.place {first} in {region}\n.place {second} in {other_region}\n");
        // Placement supplies every address. An ambient .org before placed
        // sections is a separate native baseline gap, including renamed keys.
        let source = map_membership_source("", &body);
        let source = if ambient_origin { source } else { source.replace(".org $1000\n", "") };
        let source = source.replace(
            ".mapfile \"build/symbols-none.map\"\n",
            ".mapfile \"build/symbols-none.map\", symbols=none\n",
        );
        let oracle = build_map_symbols_oracle_from_source(source.as_bytes());
        (name.into(), source, oracle)
    }).collect()
}

#[test]
fn native_map_layout_case_rust_oracles() {
    for (name, _, oracle) in map_layout_case_controls().into_iter().chain(
        map_layout_case_controls_with_origin(true)
            .into_iter()
            .filter(|(name, _, _)| name.ends_with("renamed")),
    ) {
        assert_eq!(oracle.bin, [0x11, 0x44, 0x22, 0x33], "{name}");
        let (regions, sections) = match name.as_str() {
            "section-case" => (
                "ram 1000 1003 4 0 1\n",
                "Code 1002 2 code ram\ncode 1000 2 code ram\n",
            ),
            "section-renamed" => (
                "ram 1000 1003 4 0 1\n",
                "code 1000 2 code ram\ndata 1002 2 code ram\n",
            ),
            "region-case" => (
                "Ram 1002 1003 2 0 1\nram 1000 1001 2 0 1\n",
                "code 1000 2 code ram\ndata 1002 2 code Ram\n",
            ),
            "region-renamed" => (
                "ram 1000 1001 2 0 1\nrom 1002 1003 2 0 1\n",
                "code 1000 2 code ram\ndata 1002 2 code rom\n",
            ),
            _ => unreachable!(),
        };
        assert_eq!(oracle.none, format!("Regions\nname start end used free align\n{regions}\nSections\nname base size kind region\n{sections}").as_bytes(), "{name}");
    }
}

#[test]
#[ignore = "requires OPFORGE_MAP_IMAGE; case-sensitive layout BIN controls without maps"]
fn native_map_layout_case_binary_fs_uae() {
    run_map_binary_controls(map_layout_case_controls());
}

#[test]
#[ignore = "requires OPFORGE_MAP_IMAGE; case-sensitive layout BIN and complete maps"]
fn native_map_layout_case_multiartifact_fs_uae() {
    run_map_multiartifact_controls(map_layout_case_controls());
}

fn map_layout_origin_controls() -> Vec<(String, String, MapSymbolsOracle)> {
    let mut controls: Vec<_> = map_layout_case_controls_with_origin(true)
        .into_iter()
        .filter(|(name, _, _)| name.ends_with("renamed"))
        .collect();
    let body = ".org $2000\nbefore\n.section code\n.word before,between,after\n.endsection\n.org $3000\nbetween\n.section code\n.byte $55\n.endsection\n.org $4000\nafter\n.region ram,$1000,$1006\n.place code in ram\n";
    let source = map_membership_source("", body);
    let oracle = build_map_symbols_oracle_from_source(source.as_bytes());
    assert_eq!(oracle.bin, [0, 0x20, 0, 0x30, 0, 0x40, 0x55]);
    controls.push(("ambient-origin-scope-restoration".into(), source, oracle));
    controls
}

#[test]
fn native_map_layout_ambient_origin_rust_oracles() {
    assert_eq!(map_layout_origin_controls().len(), 3);
}

#[test]
#[ignore = "requires OPFORGE_MAP_IMAGE; ambient origin before placed-section BIN controls"]
fn native_map_layout_ambient_origin_binary_fs_uae() {
    run_map_binary_controls(map_layout_origin_controls());
}

#[test]
fn native_mapfile_admission_rust_scope_and_options() {
    let source = ".module main\n.cpu 6502\n.org $1000\nLabel: .mapfile \"build/symbols-none.map\"\n.mapfile \"build/symbols-all.map\", symbols=ALL\n.mapfile \"build/symbols-public.map\", SYMBOLS=Public\n.endmodule\n";
    let oracle = build_map_symbols_oracle_from_source(source.as_bytes());
    assert!(oracle.bin.is_empty());
    assert_eq!(oracle.none, expected_map_without_symbols());
    assert_eq!(oracle.all, b"Regions\nname start end used free align\n\nSections\nname base size kind region\n\nSymbols\nname value visibility\nmain.Label 1000 private\n");
    assert_eq!(oracle.public, b"Regions\nname start end used free align\n\nSections\nname base size kind region\n\nSymbols\nname value visibility\n");

    for (body, expected) in [
        (
            ".mapfile \"x.map\", extra=none",
            "Unknown .mapfile option key",
        ),
        (
            ".mapfile \"x.map\", symbols=none, SYMBOLS=all",
            "Duplicate symbols option",
        ),
        (
            ".mapfile \"x.map\", symbols=private",
            "Mapfile symbols must be",
        ),
        (
            ".namespace inner\n.mapfile \"x.map\"\n.endnamespace",
            "must appear at module scope",
        ),
        (
            ".endmodule\n.module provider\n.mapfile \"x.map\"",
            "only allowed in the root module",
        ),
    ] {
        let mut assembler = Assembler::new();
        assembler.root_metadata.root_module_id = Some("main".into());
        let source = format!(".module main\n{body}\n.endmodule\n");
        let lines: Vec<String> = source.lines().map(str::to_owned).collect();
        let _ = assembler.pass1(&lines);
        assert!(
            assembler
                .diagnostics
                .iter()
                .any(|diagnostic| diagnostic.error.message().contains(expected)),
            "{body}: {:?}",
            assembler.diagnostics
        );
        assert!(assembler.root_metadata.mapfiles.is_empty(), "{body}");
    }
}
