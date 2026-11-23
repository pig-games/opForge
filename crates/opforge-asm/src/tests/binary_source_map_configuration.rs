//! Configuration maps survive dependency replay without borrowing scope identities.
use super::*;

const MAIN: &str = ".module main\n.cpu m6502\nBASE=$20\n.region rom,$1000,$10ff\n.use dep (entry) as d with (VALUE=BASE+1) map { code -> app_code }\n.section app_code\n.byte BASE\n.word d.entry\n.endsection\n.place app_code in rom\n.endmodule\n.end\n";
const DEP: &str = ".module dep\n.cpu m6502\n.pub\n.section code,logical\n.byte $b0\nentry .block\n.byte VALUE\n.bend\n.byte $b1\n.endsection\n.endmodule\n.end\n";

fn files(main: &str) -> [(&'static str, &str); 2] {
    [("main.asm", main), ("library/dep.asm", DEP)]
}

fn inactive_maps() -> String {
    MAIN.replace(".region rom", ".if 0\n.use absent_a map { missing_a -> unused_a }\n.use absent_b map { missing_b -> unused_b }\n.endif\n.region rom")
}

fn late_map() -> String {
    let import = ".use dep (entry) as d with (VALUE=BASE+1) map { code -> app_code }\n";
    MAIN.replace(import, "")
        .replace(".place app_code", &format!("{import}.place app_code"))
}

fn late_second_map() -> String {
    let import = ".use dep_b (entry) as right map { code_b -> app_b }\n";
    TWO_MAPPED_REGIONS[0]
        .1
        .replace(import, "")
        .replace(".section app_b", &format!("{import}.section app_b"))
}

fn two_map_files(main: &str) -> [(&'static str, &str); 3] {
    [
        ("main.asm", main),
        TWO_MAPPED_REGIONS[1],
        TWO_MAPPED_REGIONS[2],
    ]
}

#[test]
fn map_configuration_rust_oracles() {
    for main in [MAIN.to_string(), inactive_maps(), late_map()] {
        assert_eq!(
            oracle_with_roots(&files(&main), &["library"]).unwrap(),
            [0x20, 0x04, 0x10, 0xb0, 0x21, 0xb1]
        );
    }
    assert_eq!(
        oracle_address_ordered_with_roots(&two_map_files(&late_second_map()), &["library"])
            .unwrap(),
        [0xa0, 0x04, 0x10, 0xb0, 0x10, 0xa1, 0x09, 0x10, 0xc0, 0x20]
    );
}

#[test]
#[ignore = "fresh native transfer of maps and scalar import parameters"]
fn compact_map_configuration_parameters_fs_uae() {
    let expected = oracle_with_roots(&files(MAIN), &["library"]).unwrap();
    compact_cli(&files(MAIN), &["library"], &[], Some(&expected), false);
}

#[test]
#[ignore = "fresh native inactive imports must not consume transferred map slots"]
fn compact_map_configuration_inactive_fs_uae() {
    let main = inactive_maps();
    let expected = oracle_with_roots(&files(&main), &["library"]).unwrap();
    compact_cli(&files(&main), &["library"], &[], Some(&expected), false);
}

#[test]
#[ignore = "fresh native exact late section-map output"]
fn compact_map_configuration_late_fs_uae() {
    let main = late_map();
    let expected = oracle_with_roots(&files(&main), &["library"]).unwrap();
    compact_cli(&files(&main), &["library"], &[], Some(&expected), false);
}

#[test]
#[ignore = "fresh native exact late second section-map output"]
fn compact_map_configuration_late_second_fs_uae() {
    let main = late_second_map();
    let expected = oracle_address_ordered_with_roots(&two_map_files(&main), &["library"]).unwrap();
    compact_cli(
        &two_map_files(&main),
        &["library"],
        &[],
        Some(&expected),
        false,
    );
}

fn three_map_main() -> String {
    TWO_MAPPED_REGIONS[0].1
        .replace(".region rom_b, $1005, $10ff", ".region rom_b, $1005, $1009\n.region rom_c, $100a, $10ff")
        .replace(".section app_a", ".use dep_c (entry) as third map { code_c -> app_c }\n.section app_a")
        .replace(".place app_a", ".section app_c\n.byte $a2\n.word third.entry\n.endsection\n.place app_c in rom_c\n.place app_a")
}

fn three_map_files(main: &str) -> [(&'static str, &str); 4] {
    [
        ("main.asm", main),
        TWO_MAPPED_REGIONS[1],
        TWO_MAPPED_REGIONS[2],
        ("library/dep_c.asm", ".module dep_c\n.cpu m6502\n.pub\n.section code_c,logical\n.byte $d0\nentry .block\n.byte $30\n.bend\n.endsection\n.endmodule\n.end\n"),
    ]
}

#[test]
fn map_configuration_three_maps_rust_oracle() {
    let main = three_map_main();
    assert_eq!(
        oracle_address_ordered_with_roots(&three_map_files(&main), &["library"]).unwrap(),
        [
            0xa0, 0x04, 0x10, 0xb0, 0x10, 0xa1, 0x09, 0x10, 0xc0, 0x20, 0xa2, 0x0e, 0x10, 0xd0,
            0x30
        ]
    );
}

fn three_map_overflow() -> String {
    three_map_main().replace(".region rom_c, $100a, $10ff", ".region rom_c, $100a, $100d")
}

#[test]
fn map_configuration_three_maps_overflow_rust_oracle() {
    let main = three_map_overflow();
    assert!(
        oracle_address_ordered_with_roots(&three_map_files(&main), &["library"])
            .unwrap_err()
            .contains("overflows region")
    );
}

// Each pair consumes one logical and one concrete source-section slot.
fn mapped_pairs(count: usize) -> Vec<(&'static str, String)> {
    const PATHS: [&str; 16] = [
        "library/p0.asm",
        "library/p1.asm",
        "library/p2.asm",
        "library/p3.asm",
        "library/p4.asm",
        "library/p5.asm",
        "library/p6.asm",
        "library/p7.asm",
        "library/p8.asm",
        "library/p9.asm",
        "library/p10.asm",
        "library/p11.asm",
        "library/p12.asm",
        "library/p13.asm",
        "library/p14.asm",
        "library/p15.asm",
    ];
    assert!(count <= PATHS.len());
    let mut main = String::from(".module main\n.cpu m6502\n.region rom,$1000,$10ff\n");
    for i in 0..count {
        main.push_str(&format!(
            ".use p{i} (entry) as d{i} map {{ logical_{i} -> app_{i} }}\n"
        ));
    }
    for i in 0..count {
        main.push_str(&format!(
            ".section app_{i}\n.byte ${:x}\n.word d{i}.entry\n.endsection\n.place app_{i} in rom\n",
            0xa0 + i
        ));
    }
    main.push_str(".endmodule\n.end\n");
    let mut files = vec![("main.asm", main)];
    for (i, path) in PATHS.iter().enumerate().take(count) {
        files.push((*path, format!(".module p{i}\n.cpu m6502\n.pub\n.section logical_{i},logical\nentry .block\n.byte ${:x}\n.bend\n.endsection\n.endmodule\n.end\n", 0xd0+i)));
    }
    files
}

#[test]
fn map_configuration_four_maps_rust_oracle() {
    let files = mapped_pairs(4);
    let borrowed = files
        .iter()
        .map(|(path, source)| (*path, source.as_str()))
        .collect::<Vec<_>>();
    assert_eq!(
        oracle_address_ordered_with_roots(&borrowed, &["library"]).unwrap(),
        [0xa0, 3, 0x10, 0xd0, 0xa1, 7, 0x10, 0xd1, 0xa2, 11, 0x10, 0xd2, 0xa3, 15, 0x10, 0xd3]
    );
}

fn packed_sections(count: usize) -> String {
    let mut source = String::from(".module main\n.cpu m6502\n.region rom,$1000,$10ff\n");
    for id in 1..=count {
        source.push_str(&format!(".section part{id}\n.byte {id}\n.endsection\n"));
    }
    let names = (1..=count)
        .rev()
        .map(|id| format!("part{id}"))
        .collect::<Vec<_>>()
        .join(", ");
    source.push_str(&format!(".pack in rom : {names}\n.endmodule\n"));
    source
}

#[test]
#[ignore = "requires OPFORGE_MAP_IMAGE; frozen native map breadth and live Rust oracles"]
fn compact_map_configuration_breadth_fs_uae() {
    use crate::fs_uae_smoke::native_source_cases::{
        run_discovery_batch_command_with_packages, Case,
    };
    use crate::fs_uae_smoke::OpforgeNativeCliGuestFile;

    fn case(cpu: &str, name: &str, files: &[(&'static str, &str)], rejected: bool) -> Case {
        let sources = files
            .iter()
            .map(|(path, source)| (*path, source.replace("m6502", cpu)))
            .collect::<Vec<_>>();
        let borrowed = sources
            .iter()
            .map(|(path, source)| (*path, source.as_str()))
            .collect::<Vec<_>>();
        let oracle = oracle_address_ordered_with_roots(&borrowed, &["library"]);
        let expected = if rejected {
            assert!(oracle.is_err(), "{name}: Rust must reject the control");
            None
        } else {
            Some(oracle.unwrap_or_else(|error| panic!("{name}: {error}")))
        };
        Case {
            name: format!("map-configuration/{cpu}/{name}"),
            cpu: cpu.into(),
            files: sources
                .iter()
                .map(|(path, source)| {
                    (
                        if *path == "main.asm" {
                            "entry.asm"
                        } else {
                            *path
                        },
                        source.clone(),
                    )
                })
                .collect(),
            expected,
        }
    }

    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let image_path = std::env::var_os("OPFORGE_MAP_IMAGE")
        .expect("OPFORGE_MAP_IMAGE must name the prebuilt compact CLI image");
    let image = fs::read(image_path).unwrap();
    let inactive = inactive_maps();
    let late = late_map();
    let late_second = late_second_map();
    let three = three_map_main();
    let overflow = three_map_overflow();
    let four_files = mapped_pairs(4);
    let four = four_files
        .iter()
        .map(|(path, source)| (*path, source.as_str()))
        .collect::<Vec<_>>();
    let five_files = mapped_pairs(5);
    let five = five_files
        .iter()
        .map(|(path, source)| (*path, source.as_str()))
        .collect::<Vec<_>>();
    let eight_files = mapped_pairs(8);
    let eight = eight_files
        .iter()
        .map(|(path, source)| (*path, source.as_str()))
        .collect::<Vec<_>>();
    let nine_files = mapped_pairs(9);
    let nine = nine_files
        .iter()
        .map(|(path, source)| (*path, source.as_str()))
        .collect::<Vec<_>>();
    let sixteen_files = mapped_pairs(16);
    let sixteen = sixteen_files
        .iter()
        .map(|(path, source)| (*path, source.as_str()))
        .collect::<Vec<_>>();
    let eight_packed = packed_sections(8);
    let nine_packed = packed_sections(9);
    let sixteen_packed = packed_sections(16);
    let mut cases = Vec::new();
    for cpu in ["6502", "68020"] {
        cases.extend([
            case(cpu, "parameters", &files(MAIN), false),
            case(cpu, "inactive", &files(&inactive), false),
            case(cpu, "late", &files(&late), false),
            case(cpu, "late-second", &two_map_files(&late_second), false),
            case(cpu, "two-maps", TWO_MAPPED_REGIONS, false),
            case(cpu, "three-maps", &three_map_files(&three), false),
            case(cpu, "four-maps", &four, false),
            case(cpu, "five-maps", &five, false),
            case(cpu, "eight-maps", &eight, false),
            case(cpu, "nine-maps", &nine, false),
            case(cpu, "sixteen-maps", &sixteen, false),
            case(cpu, "eight-packed-sections", &files(&eight_packed), false),
            case(cpu, "nine-packed-sections", &files(&nine_packed), false),
            case(
                cpu,
                "sixteen-packed-sections",
                &files(&sixteen_packed),
                false,
            ),
            case(
                cpu,
                "three-maps-overflow",
                &three_map_files(&overflow),
                true,
            ),
        ]);
    }
    let packages = crate::native_package_build::test_family_packages(&["mos6502", "motorola68000"]);
    let package_files = packages
        .iter()
        .map(|(name, bytes)| OpforgeNativeCliGuestFile {
            relative_path: name,
            bytes,
        })
        .collect::<Vec<_>>();
    run_discovery_batch_command_with_packages(
        &root,
        &image,
        &cases,
        8,
        "Work:entry.asm --bin Work:out.bin -M Work:library -P Work:cpu-support",
        &package_files,
    );
}
