//! Closed template origins must retain their source-path identity across runs.
use super::*;

const ROOT_ORIGINS: &str = ".module main\n.cpu 68020\n.use provider (LOAD,PUT)\n.section code,kind=code\n.LOAD\n PUT 4\n.endsection\n.section data,kind=data\n.byte 0\n.endsection\n.region ram,0,$ffff\n.place code in ram\n.place data in ram\n.output \"build/module.bin\",format=bin,sections=code,data\n.output \"build/module.hunk\",format=hunk,sections=code,data\n.endmodule\n";
const PROVIDER: &str = ".module provider\n.cpu 68020\n.include \"templates.i\"\n.endmodule\n";
const TEMPLATES: &str = ".pub\nLOAD .macro\n.include \"parts/payload.i\"\n.include .callerpath(\"parts/payload.i\")\n.endmacro\n.statement PUT byte:v\n.include \"parts/payload.i\"\n.include .callerpath(\"parts/payload.i\")\n.byte .v\n.endstatement\n";
const TREE: &[(&str, &str)] = &[
    ("library/provider.asm", PROVIDER),
    ("library/templates.i", TEMPLATES),
    ("library/parts/payload.i", ".byte 7\n"),
    ("parts/payload.i", ".byte 99\n"),
    (
        "empty.i",
        "; no emitted bytes; changes the source-origin inventory\n",
    ),
];

fn changed_root() -> String {
    ROOT_ORIGINS.replacen(".use provider", ".include \"empty.i\"\n.use provider", 1)
}

fn origin_oracle(root: &str) -> Vec<u8> {
    let dir = scratch();
    for (relative, contents) in TREE {
        let path = dir.0.join(relative);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, contents).unwrap();
    }
    oracle_with_module_roots(&dir.0, root, &["library"]).expect("live template-origin Rust oracle")
}

#[test]
fn incremental_template_origins_live_rust_oracles() {
    let original = origin_oracle(ROOT_ORIGINS);
    assert_eq!(original, [7, 99, 7, 99, 4, 0]);
    assert_eq!(origin_oracle(&changed_root()), original);
}

#[test]
#[ignore = "requires fresh FS-UAE compact CLI template-origin cache invalidation"]
fn native_incremental_template_origin_ids() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_INCREMENTAL_IMAGE")
        .map(|path| fs::read(path).expect("current incremental compact CLI image"))
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let expected = origin_oracle(ROOT_ORIGINS);
    let changed = changed_root();
    assert_eq!(expected, [7, 99, 7, 99, 4, 0]);
    assert_eq!(origin_oracle(&changed), expected);
    let files: Vec<_> = TREE
        .iter()
        .map(|(path, contents)| OpforgeNativeCliGuestFile {
            relative_path: path,
            bytes: contents.as_bytes(),
        })
        .chain([
            OpforgeNativeCliGuestFile {
                relative_path: "entry.asm",
                bytes: ROOT_ORIGINS.as_bytes(),
            },
            // Keep alternate source out of discovery's .asm inputs.
            OpforgeNativeCliGuestFile {
                relative_path: "changed.txt",
                bytes: changed.as_bytes(),
            },
        ])
        .collect();
    let command = "Work:entry.asm -M Work:library --incremental-dir Work:cache --rebuild >Work:cold.txt\nEcho $RC >Work:cold.rc\nC:Copy Work:build/module.bin Work:cold.bin\nC:MakeDir Work:cold-cache\nC:Copy Work:cache Work:cold-cache ALL QUIET\nEcho $RC >Work:snapshot.rc\nWork:build/opforge Work:entry.asm -M Work:library --incremental-dir Work:cache >Work:warm.txt\nEcho $RC >Work:warm.rc\nC:Copy Work:build/module.bin Work:warm.bin\nC:Copy Work:changed.txt Work:entry.asm\nEcho $RC >Work:change.rc\nWork:build/opforge Work:entry.asm -M Work:library --incremental-dir Work:cache >Work:changed.txt\nEcho $RC >Work:changed.rc\nC:Copy Work:build/module.bin Work:changed.bin\nWork:build/opforge Work:entry.asm -M Work:library --incremental-dir Work:cache";
    let artifacts = [
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/changed.rc",
            rust_oracle: b"0\n",
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/changed.bin",
            rust_oracle: &expected,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/snapshot.rc",
            rust_oracle: b"0\n",
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/cold.bin",
            rust_oracle: &expected,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/warm.bin",
            rust_oracle: &expected,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/build/module.bin",
            rust_oracle: &expected,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/cold.rc",
            rust_oracle: b"0\n",
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/warm.rc",
            rust_oracle: b"0\n",
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/change.rc",
            rust_oracle: b"0\n",
        },
    ];
    let case = OpforgeNativeCliParityCase {
        name: "incremental-template-origin-ids",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(ROOT_ORIGINS.as_bytes()),
        command_template: Some(command),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifacts(&artifacts),
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh template-origin CLI completion");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required")
    };
    assert_eq!(runs.len(), 1);
    let run = &runs[0];
    assert!(run.protocol_completed);
    assert!(run.success);
    assert_eq!(run.exit_code, Some(0));
    let cold = Path::new("Work/cold-cache");
    let (name, bytes) = run
        .captured_artifacts
        .iter()
        .find_map(|(path, bytes)| {
            (path.parent() == Some(cold) && path.extension().is_some_and(|ext| ext == "ofm"))
                .then_some((path, bytes))
        })
        .expect("cold provider image");
    assert_origin_guards(bytes, &run.captured_artifacts[&name.with_extension("ofi")]);
    let read_counts = |path: &str| {
        let bytes = run
            .captured_artifacts
            .get(&PathBuf::from(path))
            .unwrap_or_else(|| panic!("missing {path}"));
        counters(std::str::from_utf8(bytes).unwrap())
    };
    assert_eq!(read_counts("Work/cold.txt"), (0, 1));
    assert_eq!(read_counts("Work/warm.txt"), (1, 0));
    assert_eq!(
        read_counts("Work/changed.txt"),
        (0, 1),
        "changed origin IDs must invalidate the unchanged provider"
    );
    assert_eq!(
        counters(&run.stdout),
        (1, 0),
        "new guards must support the next unchanged reuse"
    );
}

#[test]
#[ignore = "requires fresh FS-UAE compact CLI template export metadata proof"]
fn native_incremental_unused_template_collision() {
    const SEED: &str = r#".module main
.cpu 68020
.use provider as hidden
.namespace hidden
other .macro
.byte 9
.endmacro
.endnamespace
.section code,kind=code
.byte 13
.endsection
.region ram,0,$ffff
.place code in ram
.output "build/module.bin",format=bin,sections=code
.endmodule
"#;
    const IMPORTED: &str = r#".module provider
.cpu 68020
.pub
put .macro
.include "never-open.inc"
.endmacro
.endmodule
"#;
    let route = std::env::var("OPFORGE_TEMPLATE_CACHE_ROUTE").unwrap_or_default();
    let (import, qualified, leaf) = match route.as_str() {
        "" | "whole" => ("provider as hidden", true, "put"),
        "selected" => ("provider (put)", false, "put"),
        "selected-renamed" => ("provider (put as picked)", false, "picked"),
        "selected-under-alias" => ("provider (put) as hidden", true, "put"),
        "wildcard" => ("provider (*)", false, "put"),
        _ => panic!("unknown cached template route {route}"),
    };
    let mut seed = SEED.replace(".use provider as hidden", &format!(".use {import}"));
    if !qualified {
        seed = seed
            .replace(".namespace hidden\n", "")
            .replace(".endnamespace\n", "");
    }
    let collision = seed.replacen("other .macro", &format!("{leaf} .macro"), 1);
    let live = scratch();
    fs::create_dir_all(live.0.join("library")).unwrap();
    fs::write(live.0.join("library/provider.asm"), IMPORTED).unwrap();
    let expected =
        oracle_with_module_roots(&live.0, &seed, &["library"]).expect("live Rust warm-seed oracle");
    assert_eq!(expected, [13]);
    assert!(oracle_with_module_roots(&live.0, &collision, &["library"]).is_err());

    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let image = fs::read(
        std::env::var_os("OPFORGE_INCREMENTAL_IMAGE").expect("supply the compact CLI image"),
    )
    .unwrap();
    let (cpu_path, cpu_package) =
        crate::native_package_build::test_cpu_package("motorola68000", "m68020");
    let (common_path, common_package) =
        crate::native_package_build::test_common_package("motorola68000");
    let files = [
        OpforgeNativeCliGuestFile {
            relative_path: &cpu_path,
            bytes: &cpu_package,
        },
        OpforgeNativeCliGuestFile {
            relative_path: &common_path,
            bytes: &common_package,
        },
        OpforgeNativeCliGuestFile {
            relative_path: "entry.asm",
            bytes: seed.as_bytes(),
        },
        OpforgeNativeCliGuestFile {
            relative_path: "seed.txt",
            bytes: seed.as_bytes(),
        },
        OpforgeNativeCliGuestFile {
            relative_path: "collision.txt",
            bytes: collision.as_bytes(),
        },
        OpforgeNativeCliGuestFile {
            relative_path: "library/provider.asm",
            bytes: IMPORTED.as_bytes(),
        },
    ];
    let command = r#"Work:entry.asm -M Work:library -P Work:cpu-support --incremental-dir Work:cache --rebuild >Work:cold.txt
Echo $RC >Work:cold.rc
C:Copy Work:build/module.bin Work:cold.bin
Work:build/opforge Work:entry.asm -M Work:library -P Work:cpu-support --incremental-dir Work:cache >Work:warm.txt
Echo $RC >Work:warm.rc
C:Copy Work:build/module.bin Work:warm.bin
C:Copy Work:collision.txt Work:entry.asm
C:Delete Work:build/module.bin QUIET
FailAt 21
Work:build/opforge Work:entry.asm -M Work:library -P Work:cpu-support --incremental-dir Work:cache >Work:rejected.txt
Echo $RC >Work:rejected.rc
FailAt 10
If EXISTS Work:build/module.bin
Echo present >Work:rejected-output.txt
Else
Echo absent >Work:rejected-output.txt
EndIf
C:Copy Work:seed.txt Work:entry.asm
Work:build/opforge Work:entry.asm -M Work:library -P Work:cpu-support --incremental-dir Work:cache"#;
    let artifacts = [
        ("Work/cold.rc", &b"0\n"[..]),
        ("Work/warm.rc", &b"0\n"[..]),
        ("Work/rejected.rc", &b"20\n"[..]),
        ("Work/rejected-output.txt", &b"absent\n"[..]),
        ("Work/cold.bin", expected.as_slice()),
        ("Work/warm.bin", expected.as_slice()),
        ("Work/build/module.bin", expected.as_slice()),
    ]
    .map(
        |(relative_path, rust_oracle)| OpforgeNativeCliExpectedArtifact {
            relative_path,
            rust_oracle,
        },
    );
    let case = OpforgeNativeCliParityCase {
        name: "incremental-unused-template-collision",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(seed.as_bytes()),
        command_template: Some(command),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifacts(&artifacts),
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh incremental template collision proof");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required")
    };
    assert_eq!(runs.len(), 1);
    let run = &runs[0];
    assert!(run.protocol_completed && run.success && run.exit_code == Some(0));
    for (path, expected_counts) in [
        ("Work/cold.txt", (0, 1)),
        ("Work/warm.txt", (1, 0)),
        ("Work/rejected.txt", (1, 0)),
    ] {
        let bytes = run
            .captured_artifacts
            .get(&PathBuf::from(path))
            .expect(path);
        assert_eq!(
            counters(std::str::from_utf8(bytes).unwrap()),
            expected_counts
        );
    }
    assert_eq!(counters(&run.stdout), (1, 0));
}

// Read the exact native metadata and independently enumerate OFMI carriers.
// A guard list with only one carrier kind is incomplete even if its paths agree.
fn assert_origin_guards(image: &[u8], metadata: &[u8]) {
    let read = |bytes: &[u8], offset: usize| {
        u32::from_be_bytes(bytes[offset..offset + 4].try_into().unwrap())
    };
    assert_eq!(&metadata[..4], b"OIC3");
    assert_eq!(read(metadata, 4) as usize, metadata.len());
    let guard_bytes = read(metadata, 44) as usize;
    let mut guards = &metadata[metadata.len() - guard_bytes..];
    let mut observed = Vec::new();
    while !guards.is_empty() {
        let slot = read(guards, 0);
        let length = read(guards, 4) as usize;
        assert!(slot > 0 && length > 0 && length < 256);
        let path = &guards[8..8 + length];
        assert!(!path.contains(&0));
        observed.push((slot, path));
        guards = &guards[8 + length..];
    }
    let image = crate::stored_module::image::Image::read(image).expect("validated native OFMI");
    let templates = image.interface().unwrap().templates();
    let mut expected = Vec::new();
    let mut statements = 0;
    for row in templates.rows() {
        let definition = read(row.capsule, 8) as usize;
        let origin = read(row.capsule, definition + 180);
        if origin != 0 {
            expected.push(origin);
        }
        if let Some(statement) = row.statement {
            statements += 1;
            let row = read(statement, 8) as usize;
            let origin = read(statement, row + 28);
            if origin != 0 {
                expected.push(origin);
            }
        }
    }
    assert!(
        statements > 0,
        "the fixture must exercise an OFMK row carrier"
    );
    assert!(
        expected.len() > statements,
        "the fixture must also exercise definition carriers"
    );
    assert_eq!(
        observed.iter().map(|(slot, _)| *slot).collect::<Vec<_>>(),
        expected,
        "the sparse guard list must cover every nonzero definition and statement origin in order"
    );
    assert!(
        observed
            .iter()
            .all(|(_, path)| *path == b"Work:library/templates.i"),
        "guard paths must preserve the defining include, not a call-site shadow"
    );
}
