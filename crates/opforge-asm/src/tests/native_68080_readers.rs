//! Direct reader observations and same-store profile selection.
use super::super::native_iterable_loops::scratch;
use super::*;

const NATIVE: &str = "native/motorola68000/amigaos";
const PROBE: &str = "tests/exprvm/reader_probe.asm";

fn assemble(input: &Path, modules: &Path, define: Option<&str>, product: &str) -> Vec<u8> {
    let dir = scratch();
    let cli = Cli::parse_from([
        "opforge",
        input.to_str().unwrap(),
        "-M",
        modules.to_str().unwrap(),
        "-I",
        modules.to_str().unwrap(),
    ]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.0.clone());
    if let Some(name) = define {
        config.defines.push(name.to_string());
    }
    run_with_validated_cli_with_context(&cli, &config).expect("live Rust reader oracle");
    fs::read(dir.0.join(product)).unwrap()
}

fn probe(define: Option<&str>) -> Vec<u8> {
    let modules = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .join(NATIVE);
    assemble(&modules.join(PROBE), &modules, define, "build/readers")
}

// Independent model of the original sequential byte/word/long reads.
// A failed second high byte leaves the third byte, not the low 24 bits.
fn observations() -> Vec<u8> {
    let mut bytes = Vec::new();
    for first in 0..=u8::MAX {
        let data = [0, 1, 2, 3].map(|i| first.wrapping_add(i));
        for remaining in -1_i32..=5 {
            for x in [0_u32, 16] {
                for width in [1, 2, 4] {
                    let taken = remaining.clamp(0, width);
                    let status = u32::from(taken < width);
                    let value = match taken {
                        0 => 0x9876_ba01,
                        1 => u32::from(data[0]),
                        2 => u32::from(u16::from_le_bytes([data[0], data[1]])),
                        3 => u32::from(data[2]),
                        4 => u32::from_le_bytes(data),
                        _ => unreachable!(),
                    };
                    let flags = (if taken < 2 { x } else { 0 }) | (if status == 0 { 4 } else { 0 });
                    for word in [
                        status,
                        value,
                        0x3456_789a,
                        flags,
                        taken as u32,
                        remaining as u32,
                    ] {
                        bytes.extend(word.to_be_bytes());
                    }
                }
            }
        }
    }
    bytes
}

#[test]
fn native_reader_host_selections() {
    let generic = probe(None);
    let apollo = probe(Some(PROFILE));
    let zero = format!("{PROFILE}=0");
    assert_eq!(apollo, probe(Some(&zero)));
    // INT transfers to D1, (A4)+. Byte-exact form checks do not prove execution.
    for words in [
        [0x0e, 0x1c, 0x10, 0x16],
        [0x0e, 0x5c, 0x10, 0x10],
        [0x0e, 0x9c, 0x10, 0x10],
    ] {
        assert!(!generic.windows(4).any(|w| w == words));
        assert_eq!(apollo.windows(4).filter(|w| *w == words).count(), 1);
    }
    assert_eq!(observations().len(), 10_752 * 24);
}

#[test]
#[ignore = "requires a fresh 68020 guest and a complete reader trace"]
fn native_reader_observations_fs_uae() {
    let workspace = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let source = fs::read(workspace.join(NATIVE).join(PROBE)).unwrap();
    let expected = observations();
    let case = OpforgeNativeCliParityCase {
        name: "bounded-exprvm-readers",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(&source),
        command_template: Some(""),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &[],
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/output.bin",
            rust_oracle: &expected,
        },
    };
    let run = profile_run(&workspace, &case, &probe(None));
    assert!(run.success && run.exit_code == Some(0));
    assert_eq!(run.verified_output.as_deref(), Some(expected.as_slice()));
}

const CALLER: &str = r#".module main
.cpu 68020
.use client as consumer
.section code, kind=code
    jsr consumer.read
    rts
.endsection
.output "build/selected", format=hunk, sections=code
.endmodule
"#;

const CLIENT: &str = r#".module client
.cpu 68020
.include "reader_use.i"
.pub
STATUS_OK = reader.STATUS_OK
STATUS_MALFORMED = reader.STATUS_MALFORMED
.section code, kind=code
read .block
    jsr reader.byte
    jsr reader.wordLe
    jsr reader.longLe
    rts
.bend
.endsection
.endmodule
"#;

const SEQUENCE: [(&str, bool, bool); 6] = [
    ("cold", false, false),
    ("warm", false, true),
    ("apollo", true, false),
    ("repeat", true, true),
    ("back", false, false),
    ("again", false, true),
];

fn selection_inputs() -> Vec<(&'static str, Vec<u8>)> {
    let source = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .join(NATIVE)
        .join("vm/exprvm");
    let mut files = vec![
        ("main.asm", CALLER.as_bytes().to_vec()),
        ("client.asm", CLIENT.as_bytes().to_vec()),
    ];
    for leaf in [
        "readers.asm",
        "readers_68080.asm",
        "reader_use.i",
        "readers.i",
    ] {
        files.push((leaf, fs::read(source.join(leaf)).unwrap()));
    }
    files
}

fn selections(files: &[(&str, Vec<u8>)]) -> [Vec<u8>; 2] {
    let dir = scratch();
    for (name, data) in files {
        fs::write(dir.0.join(name), data).unwrap();
    }
    let build = |define| assemble(&dir.0.join("main.asm"), &dir.0, define, "build/selected");
    let images = [build(None), build(Some(PROFILE))];
    assert_ne!(images[0], images[1]);
    images
}

#[test]
fn native_reader_graph_oracles() {
    let files = selection_inputs();
    let images = selections(&files);
    // Inactive provider discovery must not even require its source to exist.
    for (inactive, define, expected) in [
        ("readers_68080.asm", None, &images[0]),
        ("readers.asm", Some(PROFILE), &images[1]),
    ] {
        let dir = scratch();
        for (name, data) in &files {
            if *name != inactive {
                fs::write(dir.0.join(name), data).unwrap();
            }
        }
        assert_eq!(
            &assemble(&dir.0.join("main.asm"), &dir.0, define, "build/selected"),
            expected
        );
    }
}

#[test]
#[ignore = "requires a fresh 68020 guest and a native 68020/68080 bootstrap"]
fn native_reader_incremental_profiles_fs_uae() {
    use super::super::{native_incremental::counters, native_source_cases::guest_image_for};
    let (root, bootstrap) = guest_image_for(&["68020", "68080"]);
    let sources = selection_inputs();
    let images = selections(&sources);
    let files: Vec<_> = sources
        .iter()
        .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
            relative_path,
            bytes,
        })
        .collect();
    let mut command = String::new();
    let mut checks = Vec::new();
    for (name, apollo, _) in SEQUENCE {
        let define = if apollo {
            " -D OPFORGE_NATIVE_68080"
        } else {
            ""
        };
        if !command.is_empty() {
            command.push_str("Work:build/opforge ");
        }
        // Rename every result out of the way. A stale executable must not satisfy a later phase.
        command.push_str(&format!(
            "Work:main.asm -M Work: --no-env --incremental-dir Work:cache{define} >Work:{name}.txt\n\
             Echo $RC >Work:{name}.rc\n\
             C:Rename Work:build/selected Work:{name}.hunk\n"
        ));
        checks.push((format!("Work/{name}.rc"), b"0\n".as_slice()));
        checks.push((
            format!("Work/{name}.hunk"),
            images[usize::from(apollo)].as_slice(),
        ));
    }
    command.push_str("C:Type Work:repeat.txt");
    let expected: Vec<_> = checks
        .iter()
        .map(
            |(relative_path, rust_oracle)| OpforgeNativeCliExpectedArtifact {
                relative_path,
                rust_oracle,
            },
        )
        .collect();
    let case = OpforgeNativeCliParityCase {
        name: "bounded-reader-profile-cache",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(b""),
        command_template: Some(&command),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifacts(&expected),
    };
    let run = profile_run(&root, &case, &bootstrap);
    assert!(run.success && run.exit_code == Some(0));
    for (name, apollo, warm) in SEQUENCE {
        let log = &run.captured_artifacts[&PathBuf::from(format!("Work/{name}.txt"))];
        let text = std::str::from_utf8(log).unwrap();
        assert_eq!(
            counters(text),
            if warm { (2, 0) } else { (0, 2) },
            "{name}: {text}"
        );
        let used: Vec<_> = text
            .lines()
            .filter_map(|line| line.trim().strip_prefix("Processing "))
            .collect();
        let provider = if apollo {
            "opforge.vm.exprvm.readers_68080"
        } else {
            "opforge.vm.exprvm.readers"
        };
        assert_eq!(used, [provider, "client"], "{name}: {text}");
    }
}
