// SPDX-License-Identifier: GPL-3.0-or-later
//! One dependency, two root selections. The alignment initially needs zero bytes.
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};

const PROVIDER: &str = ".module leaf
.cpu 68020
.pub
.section code,kind=code
 .word $abcd
first .block
 .word $1122,$3344,$5566,$7788,$99aa,$bbcc
.bend
entry .block
 .align 8,$a5,6
here
 .long here
 .byte $5a
 .align 8,0
.bend
.endsection
.endmodule
";

const BOTH: &str = r#".module main
.cpu 68020
.use leaf
.section code,kind=code
.long leaf.entry,leaf.first
.endsection
.region ram,0,$ffff
.place code in ram
.output "build/module.bin",format=bin,sections=code
.output "build/module.hunk",format=hunk,sections=code
.endmodule
"#;

fn oracle(root: &str) -> (Vec<u8>, Vec<u8>) {
    let dir = scratch();
    let library = dir.0.join("library");
    fs::create_dir_all(&library).unwrap();
    fs::write(library.join("leaf.asm"), PROVIDER).unwrap();
    let entry = dir.0.join("entry.asm");
    fs::write(&entry, root).unwrap();
    let cli = Cli::parse_from([
        "opforge",
        entry.to_str().unwrap(),
        "-M",
        library.to_str().unwrap(),
    ]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.0.clone());
    run_with_validated_cli_with_context(&cli, &config).unwrap();
    let read = |file| fs::read(dir.0.join(file)).unwrap();
    (read("build/module.bin"), read("build/module.hunk"))
}

#[test]
fn moved_alignment_desktop() {
    // first disappears. entry moves from 14 to 2, here from 14 to 6.
    assert_eq!(
        oracle(BOTH).0,
        [
            0xab, 0xcd, 0x11, 0x22, 0x33, 0x44, 0x55, 0x66, 0x77, 0x88, 0x99, 0xaa, 0xbb, 0xcc, 0,
            0, 0, 14, 0x5a, 0, 0, 0, 0, 0, 0, 0, 0, 14, 0, 0, 0, 2,
        ]
    );
    assert_eq!(
        oracle(&BOTH.replace("leaf.first", "0")).0,
        [
            0xab, 0xcd, 0xa5, 0xa5, 0xa5, 0xa5, 0, 0, 0, 6, 0x5a, 0, 0, 0, 0, 0, 0, 0, 0, 2, 0, 0,
            0, 0,
        ]
    );
}

#[test]
#[ignore = "requires fresh FS-UAE incremental alignment replay"]
fn native_incremental_moved_alignment() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_INCREMENTAL_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let moved = BOTH.replace("leaf.first", "0");
    let cold = oracle(BOTH);
    let warm = oracle(&moved);
    let files = [
        ("entry.asm", BOTH),
        ("library/leaf.asm", PROVIDER),
        ("moved.txt", &moved),
        ("scratch/.keep", ""),
    ]
    .map(|(relative_path, text)| OpforgeNativeCliGuestFile {
        relative_path,
        bytes: text.as_bytes(),
    });
    let mut command = String::new();
    let mut expected = Vec::new();
    for (phase, options, output) in [
        ("cold", "--rebuild", &cold),
        ("warm", "", &warm),
        ("replay", "--reference-modules", &warm),
    ] {
        if phase == "warm" {
            command += "C:Copy Work:moved.txt Work:entry.asm\n";
        }
        if phase != "cold" {
            command +=
                "C:Delete Work:build/module.bin Work:build/module.hunk QUIET\nWork:build/opforge ";
        }
        command += &format!("Work:entry.asm -M Work:library --incremental-dir Work:cache --capture-dir Work:scratch {options} >Work:{phase}.txt *>Work:{phase}.progress\nEcho $RC >Work:{phase}.rc\n");
        expected.push((format!("Work/{phase}.rc"), b"0\n".as_slice()));
        for (ext, bytes) in [("bin", &output.0), ("hunk", &output.1)] {
            command += &format!("C:Copy Work:build/module.{ext} Work:{phase}.{ext}\n");
            expected.push((format!("Work/{phase}.{ext}"), bytes.as_slice()));
        }
    }
    command += "C:Type Work:warm.txt";
    let artifacts: Vec<_> = expected
        .iter()
        .map(
            |(relative_path, rust_oracle)| OpforgeNativeCliExpectedArtifact {
                relative_path,
                rust_oracle,
            },
        )
        .collect();
    let case = OpforgeNativeCliParityCase {
        name: "incremental-filled-alignment",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(BOTH.as_bytes()),
        command_template: Some(&command),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifacts(&artifacts),
    };
    let FsUaeSmokeOutcome::Completed { runs } =
        run_prebuilt_compact_cli_case_from_env(&root, &case, &image).unwrap()
    else {
        panic!("fresh guest run required")
    };
    let [run] = runs.as_slice() else {
        panic!("one guest required")
    };
    assert!(
        run.protocol_completed && run.success && run.exit_code == Some(0),
        "{:?} {}",
        run.stdout,
        run.stderr
    );
    for (phase, counts) in [("cold", (0, 1)), ("warm", (1, 0))] {
        let log = &run.captured_artifacts[Path::new(&format!("Work/{phase}.txt"))];
        assert_eq!(
            counters(std::str::from_utf8(log).unwrap()),
            counts,
            "{phase}"
        );
    }
    let (_, bytes) = run
        .captured_artifacts
        .iter()
        .find(|(path, _)| {
            path.parent() == Some(Path::new("Work/cache"))
                && path.extension().is_some_and(|s| s == "ofm")
        })
        .unwrap();
    let stored = crate::stored_module::image::Image::read(bytes).unwrap();
    let constraints: Vec<_> = stored
        .blocks()
        .filter_map(|b| Some((b.alignment, b.alignment_offset, b.alignment_fill?)))
        .collect();
    assert_eq!(constraints, [(8, 6, 0xa5), (8, 0, 0)]);
}
