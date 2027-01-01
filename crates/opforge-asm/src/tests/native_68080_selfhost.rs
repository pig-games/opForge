//! Build both host profiles with one ordinary bootstrap, source tree and object store.
//! Use the candidate self-host case produced by run_fs_uae_selfhost_comparison.py.
use super::super::{
    native_68080_profile::profile_run, native_incremental::counters, native_iterable_loops::scratch,
};
use super::*;

// A defined zero still selects the Apollo arm. The spelling of the define
// changes cache identity even though these two builds have the same output.
const APOLLO: &str = "OPFORGE_NATIVE_68080";
const DEFINED_ZERO: &str = "OPFORGE_NATIVE_68080=0";
const PROFILES: [(&str, [&str; 2]); 4] = [
    ("", ["cold", "warm"]),
    (APOLLO, ["apollo", "repeat"]),
    (DEFINED_ZERO, ["zero", "zero_warm"]),
    ("", ["back", "again"]),
];

fn live_image(source: &Path, define: &str) -> Vec<u8> {
    let dir = scratch();
    let mut args = vec!["opforge", "--no-env", source.to_str().unwrap()];
    if !define.is_empty() {
        args.extend(["-D", define]);
    }
    let cli = Cli::parse_from(args);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.0.clone());
    run_with_validated_cli_with_context(&cli, &config).expect("live Rust self-host profile");
    fs::read(dir.0.join("build/opforge")).unwrap()
}

// Stage exactly the same bytes for the live Rust oracle and the guest.
fn stage_sources<'a>(base: &Path, rows: &'a [Value], root: &Path) -> Vec<(&'a str, Vec<u8>)> {
    let mut sources = Vec::new();
    for row in rows {
        let path = row["guest_path"].as_str().unwrap();
        assert!(path.starts_with("src/") || matches!(path, SELF_HOST_ARCHIVE | SELF_HOST_COMMON));
        assert!(Path::new(path)
            .components()
            .all(|c| matches!(c, std::path::Component::Normal(_))));
        let bytes = checked_file(base, row);
        let file = root.join(path);
        fs::create_dir_all(file.parent().unwrap()).unwrap();
        assert!(!file.exists());
        fs::write(file, &bytes).unwrap();
        sources.push((path, bytes));
    }
    sources
}

fn profile_script(token: &str, generic: &[u8], apollo: &[u8]) -> (String, Vec<(String, Vec<u8>)>) {
    let mut command =
        String::from("--version\nCopy Work:build/opforge Work:incremental_bootstrap\n");
    let mut proof = Vec::new();
    for (define, phases) in PROFILES {
        let mut args = String::from("--no-env src");
        let output = if define.is_empty() {
            generic
        } else {
            args.push_str(" -D ");
            args.push_str(define);
            apollo
        };
        for phase in phases {
            command.push_str(&incremental_phase_script(phase, &args, token, false));
            proof.push((format!("Work/{phase}.hunk"), output.to_vec()));
            proof.push((format!("Work/{phase}.rc"), b"0\n".to_vec()));
            for marker in ["START", "DONE"] {
                proof.push((
                    format!("Work/{}", phase_marker_name(phase, marker)),
                    format!("{token}-{phase}-{marker}\n").into_bytes(),
                ));
            }
        }
    }
    (command, proof)
}

#[test]
fn profile_switches_preserve_the_cache_and_require_fresh_outputs() {
    let (script, proof) = profile_script("challenge", b"ordinary", b"apollo");
    // A forced rebuild after the first command would hide a stale cache hit.
    assert_eq!(script.matches("--rebuild").count(), 1);
    assert_eq!(script.matches("Delete Work:build/opforge QUIET").count(), 8);
    assert_eq!(script.matches(" -D OPFORGE_NATIVE_68080=0 ").count(), 2);
    assert_eq!(script.matches(" -D OPFORGE_NATIVE_68080 ").count(), 2);
    let mut paths = std::collections::BTreeSet::new();
    for (path, _) in proof {
        assert!(paths.insert(path.to_ascii_lowercase()));
    }
    assert_eq!(paths.len(), 8 * 4);
}

#[test]
#[ignore = "requires a release self-host case and fresh 68020 FS-UAE"]
fn native_full_profile_selfhost_fs_uae() {
    let spec = PathBuf::from(std::env::var_os("OPFORGE_FULL_COMPARISON_CASE").expect("case JSON"));
    let base = spec.parent().unwrap();
    let input: Value = serde_json::from_slice(&fs::read(&spec).unwrap()).unwrap();
    assert_eq!(input["schema"], 1);
    assert_eq!(
        input["metadata"]["result_kind"],
        "candidate_source_selfhost"
    );
    assert_eq!(input["input_command"], "src");
    assert_eq!(input["native_output_file"], "build/opforge");
    assert_eq!(input["bootstrap_defines"], json!([]));
    let image = checked_file(base, &input["image"]);
    let tree = scratch();
    let sources = stage_sources(base, input["files"].as_array().unwrap(), &tree.0);
    let files = sources
        .iter()
        .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
            relative_path,
            bytes,
        })
        .collect::<Vec<_>>();
    let src = tree.0.join("src");
    let generic = live_image(&src, "");
    assert!(generic == image && generic == checked_file(base, &input["oracle"]));
    let apollo = live_image(&src, APOLLO);
    assert!(generic != apollo && apollo == live_image(&src, DEFINED_ZERO));

    let (command, proof) = profile_script(&fresh_phase_token(&image), &generic, &apollo);
    let expected = proof
        .iter()
        .map(
            |(relative_path, rust_oracle)| OpforgeNativeCliExpectedArtifact {
                relative_path,
                rust_oracle,
            },
        )
        .collect::<Vec<_>>();
    let case = OpforgeNativeCliParityCase {
        name: "full-host-profile-cache",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(b""),
        command_template: Some(complete_guest_command(&command)),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifacts(&expected),
    };
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let run = profile_run(&root, &case, &image);
    assert!(run.success && run.exit_code == Some(0));
    assert!(capture_scratch_files(&run).is_empty());
    for (_, phases) in PROFILES {
        for (index, phase) in phases.into_iter().enumerate() {
            let text = std::str::from_utf8(
                &run.captured_artifacts[&PathBuf::from(format!("Work/{phase}.stdout"))],
            )
            .unwrap();
            let counts = counters(text);
            let processed = text
                .lines()
                .filter(|line| line.trim_start().starts_with("Processing "))
                .count();
            let modules = u32::try_from(processed).unwrap();
            assert!(modules > 0);
            let expected = if index == 0 {
                (0, modules)
            } else {
                (modules, 0)
            };
            assert_eq!(counts, expected, "{phase}");
            eprintln!(
                "{phase} exact Hunk, reused={} rebuilt={}",
                counts.0, counts.1
            );
        }
    }
}
