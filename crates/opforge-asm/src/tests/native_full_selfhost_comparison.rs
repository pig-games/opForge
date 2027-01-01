//! Full frozen-input comparisons using exported images and a freshly assembled Rust oracle.
//! Case JSON optionally sets capture_mode to disk or resident (the default).
use super::compact_self_host_export::{
    checked_self_host_capsule, SELF_HOST_ARCHIVE, SELF_HOST_COMMON,
};
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};
use serde_json::{json, Value};

#[path = "native_68080_selfhost.rs"]
mod profiles;

// Optional case `capture_mode` and preparation environment use the same explicit
// values. Unset preserves the resident reference path.
pub(super) fn capture_mode(value: Option<&str>) -> &'static str {
    match value {
        None | Some("resident") => "resident",
        Some("disk") => "disk",
        Some(other) => panic!("capture mode must be resident or disk, got {other:?}"),
    }
}

pub(super) fn capture_command(command: &str, mode: &str) -> String {
    if mode == "disk" {
        format!("{command} --capture-dir Work:")
    } else {
        command.to_owned()
    }
}

// One execution policy selects the preserved reference, without rebuilding or
// modifying the source workload. Older frozen cases keep their original command.
fn module_command(command: &str, mode: Option<&str>) -> String {
    match mode {
        None | Some("private") => command.to_owned(),
        Some("reference") => format!("{command} --reference-modules"),
        Some(other) => panic!("module mode must be private or reference, got {other:?}"),
    }
}

// Frozen cases retain their recorded explicit roots. Current self-host cases
// exercise the public directory/file shorthand, with no hidden -M/-I arguments.
fn input_command(value: Option<&str>) -> &str {
    match value {
        None => "-i src/main.asm -M src -I src/debug",
        Some("src") => "src",
        Some("src/main.asm") => "src/main.asm",
        Some(other) => panic!("unsupported full self-host input command: {other:?}"),
    }
}

// New exports exercise the CLI's bounded default without overriding it. Older
// frozen images retain their explicitly selected capture policy.
fn selfhost_capture_command(command: &str, mode: &str, default_capture: bool) -> String {
    if default_capture {
        assert_eq!(mode, "disk");
        assert_eq!(command, "src");
        command.to_owned()
    } else {
        capture_command(command, mode).replace("--capture-dir Work:", "--capture-dir scratch")
    }
}

#[test]
fn selfhost_input_defaults_are_explicit() {
    assert_eq!(input_command(Some("src")), "src");
    assert_eq!(input_command(Some("src/main.asm")), "src/main.asm");
    assert!(input_command(None).contains("-M src"));
    assert!(std::panic::catch_unwind(|| input_command(Some("src -I other"))).is_err());
    assert_eq!(selfhost_capture_command("src", "disk", true), "src");
    assert_eq!(
        selfhost_capture_command("src", "disk", false),
        "src --capture-dir scratch"
    );
    assert!(
        std::panic::catch_unwind(|| selfhost_capture_command("src", "resident", true)).is_err()
    );
}

#[test]
fn module_comparison_policy_is_explicit() {
    assert_eq!(module_command("-i source.asm", None), "-i source.asm");
    assert_eq!(
        module_command("-i source.asm", Some("private")),
        "-i source.asm"
    );
    assert_eq!(
        module_command("-i source.asm", Some("reference")),
        "-i source.asm --reference-modules"
    );
    assert!(std::panic::catch_unwind(|| module_command("", Some("typo"))).is_err());
}

// The existing runner captures files, not empty directories. This checks leaked
// scratch payloads; the component probe separately checks private dir removal.
fn is_capture_scratch_path(path: &Path) -> bool {
    path.strip_prefix("Work")
        .ok()
        .and_then(Path::parent)
        .is_some_and(|parent| {
            parent.components().any(|component| {
                component.as_os_str().to_str().is_some_and(|name| {
                    name.strip_prefix("opfg").is_some_and(|suffix| {
                        suffix.len() == 16 && suffix.bytes().all(|byte| byte.is_ascii_hexdigit())
                    })
                })
            })
        })
}

pub(super) fn capture_scratch_files(run: &FsUaeSmokeRun) -> Vec<String> {
    run.captured_artifacts
        .keys()
        .filter(|path| is_capture_scratch_path(path))
        .map(|path| path.to_string_lossy().into_owned())
        .collect()
}

#[test]
fn capture_cleanup_checks_nested_scratch_directories() {
    for path in [
        "Work/opfg0123456789abcdef/capture",
        "Work/scratch/opfg0123456789abcdef/capture",
    ] {
        assert!(is_capture_scratch_path(Path::new(path)), "{path}");
    }
    for path in [
        "Other/opfg0123456789abcdef/capture",
        "Work/scratch/opfg0123456789abcdef.uaem",
        "Work/scratch/opfg0123456789abcdef",
        "Work/scratch/opfg0123/capture",
        "Work/build/ofm/module.ofm",
    ] {
        assert!(!is_capture_scratch_path(Path::new(path)), "{path}");
    }
}

#[test]
fn native_capture_configuration_is_explicit_and_defaults_to_resident() {
    assert_eq!(capture_mode(None), "resident");
    assert_eq!(capture_mode(Some("resident")), "resident");
    assert_eq!(capture_mode(Some("disk")), "disk");
    assert_eq!(
        capture_command("-i source.asm", "resident"),
        "-i source.asm"
    );
    assert_eq!(
        capture_command("-i source.asm", "disk"),
        "-i source.asm --capture-dir Work:"
    );
    assert!(std::panic::catch_unwind(|| capture_mode(Some("typo"))).is_err());
}

// AmigaDOS Date emits a whole-second HH:MM:SS field alongside its date.
// Each measured phase must finish within one day; midnight wraps naturally.
fn guest_seconds(bytes: &[u8]) -> u32 {
    std::str::from_utf8(bytes)
        .expect("guest Date output is text")
        .split_whitespace()
        .find_map(|field| {
            let parts = field.split(':').collect::<Vec<_>>();
            if parts.len() != 3 || parts.iter().any(|part| part.len() != 2) {
                return None;
            }
            let hour = parts[0].parse::<u32>().ok()?;
            let minute = parts[1].parse::<u32>().ok()?;
            let second = parts[2].parse::<u32>().ok()?;
            (hour < 24 && minute < 60 && second < 60).then_some(hour * 3600 + minute * 60 + second)
        })
        .expect("guest Date must contain HH:MM:SS")
}

#[test]
fn guest_phase_clock_parses_date_and_midnight() {
    assert_eq!(guest_seconds(b"Thursday 22-Oct-26 12:34:56\n"), 45296);
    let start = guest_seconds(b"23:59:59\n");
    let end = guest_seconds(b"00:00:02\n");
    assert_eq!((end + 86400 - start) % 86400, 3);
}

fn checked_file(case: &Path, row: &Value) -> Vec<u8> {
    let path = row["path"].as_str().expect("case file path");
    let relative = Path::new(path);
    assert!(
        !relative.is_absolute()
            && relative
                .components()
                .all(|part| matches!(part, std::path::Component::Normal(_))),
        "relative case file"
    );
    let bytes = fs::read(case.join(relative)).expect("read case file");
    assert_eq!(
        opforge_self_host_package_digest(&bytes),
        row["digest"].as_str().unwrap(),
        "case file changed: {path}"
    );
    bytes
}

// A changed-source case carries the exact edit, rather than selecting a stored oracle.
fn changed_source_bytes(original: &[u8], mutation: &Value) -> Vec<u8> {
    let before = mutation["before"]
        .as_str()
        .expect("mutation before bytes")
        .as_bytes();
    let after = mutation["after"]
        .as_str()
        .expect("mutation after bytes")
        .as_bytes();
    assert!(
        !before.is_empty() && before != after,
        "nonempty output-changing edit"
    );
    let matches = original
        .windows(before.len())
        .enumerate()
        .filter_map(|(index, bytes)| (bytes == before).then_some(index))
        .collect::<Vec<_>>();
    assert_eq!(
        matches.len(),
        1,
        "mutation must identify exactly one source span"
    );
    let offset = matches[0];
    [
        &original[..offset],
        after,
        &original[offset + before.len()..],
    ]
    .concat()
}

fn fresh_phase_token(image: &[u8]) -> String {
    format!(
        "{}-{}",
        opforge_self_host_package_digest(image),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    )
}

fn phase_marker_name(phase: &str, marker: &str) -> String {
    format!("{phase}.phase-{}", marker.to_ascii_lowercase())
}

fn incremental_phase_script(phase: &str, command: &str, token: &str, instrumented: bool) -> String {
    let start_marker = phase_marker_name(phase, "START");
    let done_marker = phase_marker_name(phase, "DONE");
    let rebuild = if phase == "cold" { " --rebuild" } else { "" };
    let mut script = String::new();
    // Require fresh telemetry independently for every instrumented phase.
    if instrumented {
        script.push_str("Delete Work:memory.bin QUIET\n");
    }
    script.push_str(&format!(
        "Delete Work:build/opforge QUIET\n\
         Echo {token}-{phase}-START >Work:{start_marker}\n\
         C:Date >Work:{phase}.start\n\
         Work:incremental_bootstrap {command}{rebuild} >Work:{phase}.stdout\n\
         Echo $RC >Work:{phase}.rc\nC:Date >Work:{phase}.end\n\
         Echo {token}-{phase}-DONE >Work:{done_marker}\n\
         Copy Work:build/opforge Work:{phase}.hunk\n"
    ));
    if instrumented {
        script.push_str(&format!("Copy Work:memory.bin Work:{phase}.memory.bin\n"));
    }
    script.push_str(&format!("C:Type Work:{phase}.stdout\n"));
    script
}

// The runner appends shell redirections directly to this final command line.
fn complete_guest_command(script: &str) -> &str {
    script.trim_end()
}

#[test]
fn incremental_runner_redirect_stays_on_final_command_line() {
    for instrumented in [false, true] {
        let script = ["cold", "changed", "warm"]
            .iter()
            .map(|phase| incremental_phase_script(phase, "project", "nonce", instrumented))
            .collect::<String>();
        let command = complete_guest_command(&script);
        // Match the existing runner's command prefix and appended stdout/stderr syntax.
        let composed = format!("Work:build/opforge {command} >Work:stdout *>Work:stderr\n");
        assert_eq!(
            composed.lines().last(),
            Some("C:Type Work:warm.stdout >Work:stdout *>Work:stderr")
        );
        assert!(!composed
            .lines()
            .any(|line| line.trim_start().starts_with('>')));
    }
}

#[test]
fn incremental_phase_outputs_are_distinct_on_amiga_filesystems() {
    let mut outputs = std::collections::BTreeSet::new();
    for phase in ["cold", "changed", "warm"] {
        let script = incremental_phase_script(phase, "project", "nonce", true);
        for line in script.lines() {
            let destination = if let Some((_, path)) = line.split_once(">Work:") {
                Some(path)
            } else if line.starts_with("Copy ") {
                line.split_whitespace()
                    .last()
                    .and_then(|path| path.strip_prefix("Work:"))
            } else {
                None
            };
            if let Some(path) = destination {
                assert!(
                    outputs.insert(path.to_ascii_lowercase()),
                    "colliding phase output: {path}"
                );
            }
        }
        // These are the same marker names used by exact-artifact proof below.
        for marker in ["START", "DONE"] {
            let name = phase_marker_name(phase, marker);
            assert!(outputs.contains(&name.to_ascii_lowercase()));
            assert!(script.contains(&format!("nonce-{phase}-{marker} >Work:{name}\n")));
        }
    }
    assert_eq!(outputs.len(), 24);
}

// The entry is assembled directly on every invocation. Only imported modules
// contribute to private object counters, even when the entry Hunk changes.
fn changed_cache_matches(path: &str, cold: u64, reused: u64, rebuilt: u64) -> bool {
    reused.checked_add(rebuilt) == Some(cold)
        && if path == "src/main.asm" {
            rebuilt == 0
        } else {
            rebuilt > 0
        }
}

#[test]
fn direct_entry_and_private_edits_have_distinct_cache_proofs() {
    let root = "src/main.asm";
    let private = "src/cli/progress.asm";
    assert!(changed_cache_matches(root, 3, 3, 0));
    assert!(!changed_cache_matches(root, 3, 2, 1));
    assert!(!changed_cache_matches(root, 3, 2, 0));
    assert!(changed_cache_matches(private, 3, 1, 2));
    assert!(!changed_cache_matches(private, 3, 3, 0));
    assert!(!changed_cache_matches(private, 3, 1, 1));
}

#[test]
fn changed_source_edit_requires_exact_unique_bytes() {
    let edit = json!({"before": "    rts", "after": "    nop\n    rts"});
    assert_eq!(
        changed_source_bytes(b"routine:\n    rts\n", &edit),
        b"routine:\n    nop\n    rts\n"
    );
    assert!(std::panic::catch_unwind(|| changed_source_bytes(b"rts", &edit)).is_err());
    assert!(std::panic::catch_unwind(|| changed_source_bytes(b"    rts\n    rts", &edit)).is_err());
}

#[test]
#[ignore = "requires prepared full comparison case and configured FS-UAE"]
fn native_full_selfhost_comparison_fs_uae() {
    full_selfhost_comparison(false);
}

// Retain existing memory/progress receipts for a known failed constrained run.
// A passing diagnostic test is NEVER an assembly success or a fit qualification.
#[test]
#[ignore = "requires a known failing full case and the 8 MiB FS-UAE profile"]
fn native_full_selfhost_budget_failure_fs_uae() {
    assert_eq!(
        std::env::var("OPFORGE_FS_UAE_MEMORY_PROFILE").as_deref(),
        Ok("68020-8m")
    );
    full_selfhost_comparison(true);
}

fn full_selfhost_comparison(budget_failure_diagnostic: bool) {
    let specification =
        PathBuf::from(std::env::var_os("OPFORGE_FULL_COMPARISON_CASE").expect("case JSON path"));
    let directory = specification.parent().unwrap();
    let input: Value = serde_json::from_slice(&fs::read(&specification).unwrap()).unwrap();
    assert_eq!(input["schema"], 1);
    assert!(input["capture_mode"].is_null() || input["capture_mode"].is_string());
    assert!(input["module_mode"].is_null() || input["module_mode"].is_string());
    let capture_mode = capture_mode(input["capture_mode"].as_str());
    assert!(input["default_capture"].is_null() || input["default_capture"].is_boolean());
    let default_capture = input["default_capture"].as_bool().unwrap_or(false);
    assert!(input["incremental"].is_null() || input["incremental"].is_boolean());
    let incremental = input["incremental"].as_bool().unwrap_or(false);
    assert!(
        !incremental || !budget_failure_diagnostic,
        "incremental comparison requires two successful phases"
    );
    assert!(
        !incremental || input["module_mode"].as_str() != Some("reference"),
        "incremental comparison requires private modules"
    );
    let output = directory.join("result");
    fs::create_dir(&output).expect("fresh result directory required");
    let image = checked_file(directory, &input["image"]);
    let exported_oracle = checked_file(directory, &input["oracle"]);
    let engine_archive = input
        .get("engine_archive")
        .filter(|row| !row.is_null())
        .map(|row| checked_file(directory, row));
    let prebuilt_archive = input["engine_archive_prebuilt"].as_bool().unwrap_or(false);
    assert!(!prebuilt_archive || engine_archive.is_some());
    let engine_library = input
        .get("engine_library")
        .filter(|row| !row.is_null())
        .map(|row| checked_file(directory, row));
    let link_flat_archive = input["link_flat_archive"].as_bool().unwrap_or(false);
    assert!(engine_archive.is_none() || engine_library.is_none());
    let engine_defines: &[&str] = if engine_archive.is_some() {
        &["OPFORGE_LINK_LIBOPFORGE", "OPFORGE_BUILD_LIBOPFORGE"]
    } else if engine_library.is_some() {
        &["OPFORGE_LINK_OPFORGE_LIBRARY"]
    } else {
        &[]
    };
    if !engine_defines.is_empty() {
        assert_eq!(input["input_command"], "src");
        assert!(input["changed_source"].is_null());
        assert!(!budget_failure_diagnostic);
    }
    if engine_library.is_some() {
        assert!(
            incremental,
            "runtime library comparison uses the incremental pair"
        );
    }
    if link_flat_archive {
        assert_eq!(input["input_command"], "src");
        assert!(incremental && !budget_failure_diagnostic && engine_defines.is_empty());
    }
    let rows = input["files"].as_array().unwrap();
    let mut owned = rows
        .iter()
        .map(|row| {
            let name = row["guest_path"].as_str().unwrap().to_owned();
            assert!(
                name.starts_with("src/")
                    || [SELF_HOST_ARCHIVE, SELF_HOST_COMMON].contains(&name.as_str()),
                "only source workload and runtime package files expected"
            );
            let bytes = checked_file(directory, row);
            (name, bytes)
        })
        .collect::<Vec<_>>();
    let external_asset = |path| {
        owned
            .iter()
            .find(|(name, _)| name == path)
            .map(|(_, bytes)| bytes)
    };
    let flat_archive = link_flat_archive.then(|| {
        external_asset("src/opforge-flat.lib")
            .expect("stage flat archive beside the Native source root")
            .clone()
    });
    match (
        external_asset(SELF_HOST_COMMON),
        external_asset(SELF_HOST_ARCHIVE),
    ) {
        (Some(common), Some(archive)) => {
            checked_self_host_capsule(common, archive);
        }
        (None, None) => {}
        _ => panic!("CPU archive and common dictionary must be staged together"),
    }
    let workspace = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let source = directory.join("inputs/src");
    // Keep the source's explicit sections on .output, as the exporter does.
    // A CLI Hunk override creates another request without those sections.
    let live_path = output.join("build/opforge");
    let command = input_command(input["input_command"].as_str());
    let mut args = vec!["opForge".to_owned()];
    if input["input_command"].is_null() {
        args.extend([
            "-i".into(),
            source.join("main.asm").to_string_lossy().into_owned(),
            "--cpu".into(),
            "68020".into(),
            "-M".into(),
            source.to_string_lossy().into_owned(),
            "-I".into(),
            source.join("debug").to_string_lossy().into_owned(),
        ]);
    } else {
        args.push(
            if command == "src" {
                source.clone()
            } else {
                source.join("main.asm")
            }
            .to_string_lossy()
            .into_owned(),
        );
    }
    let cli = Cli::parse_from(args);
    let mut config = validate_cli(&cli).expect("validate live full workload oracle");
    config.out_dir = Some(output.clone());
    assert!(config.defines.is_empty(), "release live oracle");
    let archive_path = output.join("build/libopforge.lib");
    if !engine_defines.is_empty() {
        config
            .defines
            .extend(engine_defines.iter().map(|define| (*define).to_owned()));
        config.include_paths.push(output.join("build"));
    }
    if let Some(archive) = engine_archive.as_ref().filter(|_| prebuilt_archive) {
        fs::create_dir(archive_path.parent().unwrap()).unwrap();
        fs::write(&archive_path, archive).unwrap();
    }
    if link_flat_archive {
        config.defines.push("OPFORGE_LINK_FLAT_OUTPUT".into());
    }
    run_with_validated_cli_with_context(&cli, &config).unwrap_or_else(|error| {
        let message = match error {
            cli_core::CliRunError::Assembler { error, .. } => {
                let details = error
                    .diagnostics()
                    .iter()
                    .take(8)
                    .map(|diagnostic| {
                        format!(
                            "{}:{}: {}",
                            diagnostic.file.as_deref().unwrap_or("<unknown>"),
                            diagnostic.line,
                            diagnostic
                                .error
                                .message()
                                .chars()
                                .take(240)
                                .collect::<String>()
                        )
                    })
                    .collect::<Vec<_>>()
                    .join(" | ");
                format!(
                    "{}; {details}",
                    error.summary().chars().take(500).collect::<String>()
                )
            }
            cli_core::CliRunError::Workflow { error, .. } => {
                error.to_string().chars().take(500).collect()
            }
            _ => "assembly terminated with warnings".into(),
        };
        fs::write(output.join("failure.txt"), &message).unwrap();
        panic!("live full Rust oracle assembly failed: {message}");
    });
    let oracle = fs::read(&live_path).expect("fresh live Rust Hunk");
    assert!(
        oracle == exported_oracle,
        "validated export must match entire live Rust Hunk: live={} ({} bytes), exported={} ({} bytes)",
        opforge_self_host_package_digest(&oracle), oracle.len(),
        opforge_self_host_package_digest(&exported_oracle), exported_oracle.len()
    );
    if let Some(expected) = &engine_archive {
        assert_eq!(
            &fs::read(&archive_path).expect("live Rust engine archive"),
            expected
        );
        fs::remove_file(archive_path).unwrap();
    }
    if let Some(archive) = engine_archive.as_ref().filter(|_| prebuilt_archive) {
        owned.push(("build/libopforge.lib".into(), archive.clone()));
    }
    if let Some(library) = &engine_library {
        owned.push(("libs/opforge.library".into(), library.clone()));
    }
    let mutation = input.get("changed_source").filter(|value| !value.is_null());
    assert!(
        mutation.is_none() || incremental,
        "changed_source requires incremental phases"
    );
    let changed_oracle = mutation.map(|mutation| {
        let guest_path = mutation["guest_path"]
            .as_str()
            .expect("mutation guest_path");
        let original = owned
            .iter()
            .find(|(path, _)| path == guest_path)
            .expect("mutation path must identify a manifest source file")
            .1
            .clone();
        assert!(guest_path
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b"/_-.".contains(&b)));
        assert!(
            Path::new(guest_path)
                .components()
                .all(|part| matches!(part, std::path::Component::Normal(_))),
            "bounded mutation source path"
        );
        let relative = guest_path
            .strip_prefix("src/")
            .expect("mutation must be source");
        let changed = changed_source_bytes(&original, mutation);
        let path = source.join(relative);
        assert_eq!(
            fs::read(&path).unwrap(),
            original,
            "live source matches manifest bytes"
        );
        fs::write(&path, &changed).unwrap();
        // Restore frozen inputs even if the live assembler rejects the edit.
        let result = run_with_validated_cli_with_context(&cli, &config);
        fs::write(&path, &original).unwrap();
        assert!(
            result.is_ok(),
            "changed source live Rust oracle must assemble"
        );
        let oracle = fs::read(&live_path).expect("fresh changed-source Rust Hunk");
        assert_ne!(
            oracle, exported_oracle,
            "changed source must alter the emitted Hunk"
        );
        owned.push(("changed-source.asm".into(), changed));
        oracle
    });
    let final_oracle = changed_oracle.as_deref().unwrap_or(&oracle);
    let phase_token = fresh_phase_token(&image);
    let files = owned
        .iter()
        .map(|(path, bytes)| OpforgeNativeCliGuestFile {
            relative_path: path,
            bytes,
        })
        .collect::<Vec<_>>();
    let define_strings = input["bootstrap_defines"]
        .as_array()
        .unwrap()
        .iter()
        .map(|value| value.as_str().unwrap())
        .collect::<Vec<_>>();
    let mut command = module_command(
        &selfhost_capture_command(command, capture_mode, default_capture),
        input["module_mode"].as_str(),
    );
    if !engine_defines.is_empty() {
        command.push_str(" -I build");
        for define in engine_defines {
            command.push_str(" -D ");
            command.push_str(define);
        }
    }
    if link_flat_archive {
        command.push_str(" -D OPFORGE_LINK_FLAT_OUTPUT");
    }
    let assembly_command = command.clone();
    let instrumented = define_strings.contains(&"OPFORGE_MEMORY_TELEMETRY");
    let scratch_setup = if default_capture {
        ""
    } else {
        "MakeDir Work:scratch\n"
    };
    let command = if incremental {
        let mut script = format!(
            "--version\n{scratch_setup}Copy Work:build/opforge Work:incremental_bootstrap\n"
        );
        if engine_library.is_some() {
            script.push_str("C:Assign LIBS: Work:libs ADD\nEcho $RC >Work:library-assign.rc\n");
        }
        for phase in ["cold", "changed", "warm"] {
            if phase == "changed" {
                let Some(mutation) = mutation else { continue };
                let path = mutation["guest_path"].as_str().unwrap();
                // Paths already match a checked manifest source; keep shell arguments bounded.
                assert!(path
                    .bytes()
                    .all(|b| b.is_ascii_alphanumeric() || b"/_-.".contains(&b)));
                script.push_str(&format!("Copy Work:changed-source.asm Work:{path}\n"));
            }
            script.push_str(&incremental_phase_script(
                phase,
                &command,
                &phase_token,
                instrumented,
            ));
            if engine_archive.is_some() && !prebuilt_archive && phase == "cold" {
                script.push_str("Copy Work:build/libopforge.lib Work:cold.lib\n");
            }
        }
        script
    } else {
        // The source output shares the launcher's path. Remove it only after
        // copying the bootstrap, so stale input bytes can never satisfy proof.
        format!(
            "--version\n{scratch_setup}\
             Copy Work:build/opforge Work:selfhost_bootstrap\n\
             Delete Work:build/opforge QUIET\n\
             Work:selfhost_bootstrap {command}"
        )
    };
    let command = complete_guest_command(&command);
    let mut proof_bytes = vec![("Work/build/opforge".to_owned(), final_oracle.to_vec())];
    if let Some(expected) = &engine_archive {
        proof_bytes.push(("Work/build/libopforge.lib".to_owned(), expected.clone()));
        if incremental && !prebuilt_archive {
            proof_bytes.push(("Work/cold.lib".to_owned(), expected.clone()));
        }
    }
    if let Some(library) = &engine_library {
        proof_bytes.push(("Work/libs/opforge.library".into(), library.clone()));
        proof_bytes.push(("Work/library-assign.rc".into(), b"0\n".to_vec()));
    }
    if let Some(archive) = &flat_archive {
        proof_bytes.push(("Work/src/opforge-flat.lib".into(), archive.clone()));
    }
    for phase in ["cold", "changed", "warm"] {
        if phase == "changed" && mutation.is_none() {
            continue;
        }
        proof_bytes.push((format!("Work/{phase}.rc"), b"0\n".to_vec()));
        proof_bytes.push((
            format!("Work/{phase}.hunk"),
            if phase == "cold" {
                oracle.clone()
            } else {
                final_oracle.to_vec()
            },
        ));
        for marker in ["START", "DONE"] {
            proof_bytes.push((
                format!("Work/{}", phase_marker_name(phase, marker)),
                format!("{phase_token}-{phase}-{marker}\n").into_bytes(),
            ));
        }
    }
    let artifact_proof = proof_bytes
        .iter()
        .map(|(path, bytes)| OpforgeNativeCliExpectedArtifact {
            relative_path: path,
            rust_oracle: bytes,
        })
        .collect::<Vec<_>>();
    let case = OpforgeNativeCliParityCase {
        name: "full-exported-selfhost-comparison",
        cpu_override: "68020",
        extra_assembly_defines: &define_strings,
        source_override: Some(b""),
        command_template: Some(command),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: if budget_failure_diagnostic {
            OpforgeNativeCliProof::ExpectedFailureWithDiagnostic
        } else if incremental {
            OpforgeNativeCliProof::ExactArtifacts(&artifact_proof)
        } else if engine_archive.is_some() {
            OpforgeNativeCliProof::ExactArtifacts(&artifact_proof[..2])
        } else {
            OpforgeNativeCliProof::ExactArtifact {
                relative_path: "Work/build/opforge",
                rust_oracle: &oracle,
            }
        },
    };
    let outcome = match run_prebuilt_compact_cli_case_from_env(&workspace, &case, &image) {
        Ok(outcome) => outcome,
        Err(error) => {
            fs::write(output.join("failure.txt"), &error).unwrap();
            panic!("fresh full comparison failed: {error}");
        }
    };
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("actual native execution required")
    };
    assert_eq!(runs.len(), 1);
    let run = &runs[0];
    fs::write(output.join("assembly.stdout"), &run.stdout).unwrap();
    fs::write(output.join("assembly.stderr"), &run.stderr).unwrap();
    for (path, bytes) in &run.captured_artifacts {
        let relative = path.strip_prefix("Work").expect("captured Work artifact");
        assert!(relative
            .components()
            .all(|part| matches!(part, std::path::Component::Normal(_))));
        let destination = output.join(relative);
        fs::create_dir_all(destination.parent().unwrap()).unwrap();
        fs::write(destination, bytes).unwrap();
    }
    // Source-directed self-host output also overwrites build/opforge.
    // The recorded bootstrap identity must remain the actual input executable.
    let bootstrap_digest = opforge_self_host_package_digest(&image);
    assert_eq!(
        run.native_image_digest.as_deref(),
        Some(bootstrap_digest.as_str())
    );
    let static_bytes = native_package_loading_performance::linked_static_bytes(&image);
    let scratch_files = capture_scratch_files(run);
    let memory = run
        .captured_artifacts
        .get(&PathBuf::from("Work/memory.bin"))
        .map(|bytes| native_package_loading_performance::memory(bytes));
    if !budget_failure_diagnostic {
        assert_eq!(memory.is_some(), instrumented, "measurement build identity");
    }
    let phase_artifact = |name: &str| {
        run.captured_artifacts
            .get(&PathBuf::from(format!("Work/{name}")))
            .unwrap_or_else(|| panic!("missing incremental phase artifact {name}"))
    };
    let phase_seconds = |phase: &str| {
        let start = guest_seconds(phase_artifact(&format!("{phase}.start")));
        let end = guest_seconds(phase_artifact(&format!("{phase}.end")));
        (end + 86400 - start) % 86400
    };
    let phase_exit_code = |phase: &str| {
        std::str::from_utf8(phase_artifact(&format!("{phase}.rc")))
            .expect("guest phase exit code is text")
            .trim()
            .parse::<i32>()
            .expect("explicit integer guest phase exit code")
    };
    let cold_exit_code = incremental.then(|| phase_exit_code("cold"));
    let changed_exit_code = mutation.map(|_| phase_exit_code("changed"));
    let warm_exit_code = incremental.then(|| phase_exit_code("warm"));
    let cold_seconds = incremental.then(|| phase_seconds("cold"));
    let changed_seconds = mutation.map(|_| phase_seconds("changed"));
    let warm_seconds = incremental.then(|| phase_seconds("warm"));
    let cold_memory = (incremental && instrumented)
        .then(|| native_package_loading_performance::memory(phase_artifact("cold.memory.bin")));
    let changed_memory = (mutation.is_some() && instrumented)
        .then(|| native_package_loading_performance::memory(phase_artifact("changed.memory.bin")));
    let warm_memory = (incremental && instrumented)
        .then(|| native_package_loading_performance::memory(phase_artifact("warm.memory.bin")));
    let cache_counts = incremental.then(|| {
        let cold = super::native_incremental::counters(std::str::from_utf8(phase_artifact("cold.stdout")).unwrap());
        let changed = mutation.map(|_| super::native_incremental::counters(std::str::from_utf8(phase_artifact("changed.stdout")).unwrap()));
        let warm = super::native_incremental::counters(std::str::from_utf8(phase_artifact("warm.stdout")).unwrap());
        json!({"cold_reused": cold.0, "cold_rebuilt": cold.1, "warm_reused": warm.0, "warm_rebuilt": warm.1, "changed_reused": changed.map(|v| v.0), "changed_rebuilt": changed.map(|v| v.1)})
    });
    let cache_reuse_verified = cache_counts.as_ref().is_none_or(|counts| {
        counts["cold_reused"] == 0
            && counts["cold_rebuilt"].as_u64().unwrap() > 0
            && counts["warm_reused"] == counts["cold_rebuilt"]
            && counts["warm_rebuilt"] == 0
            && mutation.is_none_or(|edit| {
                changed_cache_matches(
                    edit["guest_path"].as_str().unwrap(),
                    counts["cold_rebuilt"].as_u64().unwrap(),
                    counts["changed_reused"].as_u64().unwrap(),
                    counts["changed_rebuilt"].as_u64().unwrap(),
                )
            })
    });
    if incremental {
        assert_eq!(cold_exit_code, Some(0));
        assert_eq!(warm_exit_code, Some(0));
        if mutation.is_some() {
            assert_eq!(changed_exit_code, Some(0));
        }
    }
    // Inventory deliverables already captured by the runner; no guest observer
    // or additional file reads are added to the measured execution interval.
    let (producer_objects, objects): (Vec<_>, Vec<_>) = run
        .captured_artifacts
        .iter()
        .filter_map(|(path, bytes)| {
            let relative = path.strip_prefix("Work").ok()?;
            let directory = relative.parent()?.file_name()?.to_str()?;
            ((relative.parent() == Some(Path::new("build/ofm"))
                || directory == "objects"
                || directory.strip_prefix("objects-").is_some_and(|suffix| {
                    !suffix.is_empty() && suffix.bytes().all(|b| b.is_ascii_digit())
                }))
                && relative
                    .extension()
                    .is_some_and(|extension| extension == "ofm"))
            .then_some((relative, bytes.len()))
        })
        .partition(|(path, _)| {
            engine_archive.is_some()
                && !prebuilt_archive
                && default_capture
                && path.parent() == Some(Path::new("build/scratch/objects"))
        });
    let object_sizes = objects.iter().map(|(_, bytes)| *bytes).collect::<Vec<_>>();
    // Retain single-run comparisons of older frozen executables. Incremental
    // comparisons additionally qualify the current shared-store contract.
    let legacy_objects = objects
        .iter()
        .filter(|(path, _)| path.parent() != Some(Path::new("build/ofm")))
        .count();
    let shared_markers = run
        .captured_artifacts
        .keys()
        .filter(|path| {
            path.parent() == Some(Path::new("Work/build/ofm"))
                && path.extension().is_some_and(|extension| extension == "ofi")
        })
        .count();
    if incremental {
        assert_eq!(legacy_objects, 0, "incremental builds use only build/ofm");
        let count = cache_counts.as_ref().unwrap()["warm_reused"]
            .as_u64()
            .unwrap() as usize;
        assert_eq!(
            object_sizes.len(),
            count,
            "cold and warm builds share one object set"
        );
        assert_eq!(
            shared_markers, count,
            "one validity marker per shared cached image"
        );
    }
    let private_modules = native_cli_frozen_comparison::private_module_count(&run.stdout);
    let store_io = native_cli_frozen_comparison::module_store_io(&run.stdout);
    // Heap-only images keep allocation accounting but omit progress diagnostics.
    // The progress profile additionally qualifies exact module I/O counters.
    if instrumented
        && define_strings.contains(&"OPFORGE_PREPARATION_PROGRESS")
        && !budget_failure_diagnostic
        && !input["module_mode"].is_null()
    {
        let count = private_modules.expect("module publication receipt");
        if input["module_mode"] == "reference" {
            assert_eq!(count, 0);
        }
        if capture_mode == "disk" {
            let io = store_io.expect("persisted module I/O receipt");
            if legacy_objects != 0 {
                assert_eq!(io[1], count, "legacy registry saves each admitted image");
                assert_eq!(
                    legacy_objects,
                    count as usize * if incremental { 2 } else { 1 }
                );
            } else {
                assert_eq!(
                    io[1] as usize + shared_markers,
                    count as usize,
                    "cached images are adopted; only uncached images need a registry write"
                );
                assert_eq!(
                    object_sizes.len(),
                    count as usize,
                    "one persistent object per admitted module"
                );
            }
            assert!(
                io[0] <= count,
                "each stored module is read at most once at final emission"
            );
        }
    }
    let mut result = json!({
        "assembly_command": assembly_command, "default_capture": default_capture,
        "capture_mode": capture_mode, "capture_scratch_files_remaining": scratch_files,
        "module_mode": input["module_mode"],
        "incremental": incremental, "cache_counts": cache_counts,
        "cache_reuse_verified": cache_reuse_verified,
        "cold_guest_seconds": cold_seconds, "warm_guest_seconds": warm_seconds,
        "guest_clock_resolution_seconds": if incremental { Some(1) } else { None },
        "cold_memory": cold_memory, "warm_memory": warm_memory,
        "cold_assembler_exit_code": cold_exit_code,
        "warm_assembler_exit_code": warm_exit_code,
        "exit_code_scope": if incremental { "whole guest wrapper; phase return codes proved separately" } else { "assembler" },
        "host_time_scope": if incremental { "setup and all assembly phases" } else { "single assembly" },
        "budget_failure_diagnostic": budget_failure_diagnostic,
        "success": run.success && run.protocol_completed && run.exit_code == Some(0) && scratch_files.is_empty() && cache_reuse_verified,
        "guest_protocol_completed": run.protocol_completed, "assembler_exit_code": run.exit_code,
        "exact_rust_match": run.verified_output.as_deref() == Some(final_oracle),
        "exact_engine_archive_match": engine_archive.as_ref().map(|expected| {
            run.captured_artifacts.get(Path::new("Work/build/libopforge.lib")) == Some(expected)
        }),
        "self_host": !budget_failure_diagnostic && define_strings.is_empty()
            && mutation.is_none() && image == oracle && run.success && run.protocol_completed
            && run.exit_code == Some(0)
            && run.verified_output.as_deref() == Some(image.as_slice()),
        "start_to_done_host_seconds": run.start_to_done_host_seconds,
        "instrumented": instrumented,
        "release_start_to_done_host_seconds": if instrumented { None } else { run.start_to_done_host_seconds },
        "memory": memory, "private_modules": private_modules,
        "module_store_reads_writes_hits": store_io,
        "module_object_files": object_sizes.len(),
        "engine_producer_object_files": engine_archive.as_ref().map(|_| producer_objects.len()),
        "module_object_bytes": object_sizes.iter().sum::<usize>(),
        "native_image_digest": run.native_image_digest, "image_bytes": image.len(),
        "linked_static_reserved_bytes": static_bytes, "live_rust_oracle_digest": opforge_self_host_package_digest(final_oracle),
        "output_bytes": run.verified_output.as_ref().map(Vec::len), "oracle_bytes": final_oracle.len(),
        "case_sha256": input["case_sha256"], "metadata": input["metadata"],
    });
    result.as_object_mut().unwrap().extend(
        json!({
            "changed_guest_seconds": changed_seconds,
            "changed_memory": changed_memory,
            "changed_assembler_exit_code": changed_exit_code,
            "engine_archive_prebuilt": engine_archive.as_ref().map(|_| prebuilt_archive),
            "engine_library_digest": engine_library.as_deref().map(opforge_self_host_package_digest),
            "flat_archive_digest": flat_archive.as_deref().map(opforge_self_host_package_digest),
            "changed_source": mutation,
            "changed_live_rust_oracle_digest": changed_oracle.as_ref()
                .map(|bytes| opforge_self_host_package_digest(bytes)),
        })
        .as_object()
        .unwrap()
        .clone(),
    );
    fs::write(
        output.join("native-result.json"),
        serde_json::to_vec_pretty(&result).unwrap(),
    )
    .unwrap();
    eprintln!("FULL_COMPARISON_RESULT {result}");
    // Preserve completed timings/outputs even if a cache policy check fails.
    assert!(
        cache_reuse_verified,
        "full warm build must prove real module reuse and forced cold build must rebuild"
    );
    assert!(
        scratch_files.is_empty(),
        "capture scratch files survived cleanup: {scratch_files:?}"
    );
    if budget_failure_diagnostic {
        assert!(run.protocol_completed && !run.success && run.exit_code == Some(20));
        assert!(run.verified_output.is_none());
    } else {
        assert!(run.protocol_completed && run.success && run.exit_code == Some(0));
        assert_eq!(run.verified_output.as_deref(), Some(final_oracle));
    }
}

// This is a separate execution proof for the newly emitted image, outside the
// self-host timing interval. The actual image bytes bind the runner challenge.
const DOWNSTREAM_FILES: &[(&str, &[u8])] = &[
    (
        "project/main.asm",
        b".module main\n.cpu 68020\n.use dep with (PARAM=7)\n.section code,kind=code\n.long dep.routine\n.endsection\n.region ram,0,$ffff\n.place code in ram\n.output \"build/downstream.bin\",format=bin,sections=code\n.output \"build/downstream.hunk\",format=hunk,sections=code\n.endmodule\n",
    ),
    (
        "project/dep.asm",
        b".module dep\n.cpu 68020\n.pub\n.section code,kind=code\nroutine .block\n.include \"parts/body.i\"\n.bend ; routine\n.endsection\n.endmodule\n",
    ),
    ("project/parts/body.i", b" moveq #PARAM,d0\n rts\n"),
];

fn downstream_oracle() -> (Vec<u8>, Vec<u8>) {
    let scratch = super::native_iterable_loops::scratch();
    for (name, bytes) in DOWNSTREAM_FILES {
        let path = scratch.0.join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, bytes).unwrap();
    }
    let cli = Cli::parse_from([
        "opForge".to_owned(),
        scratch.0.join("project").to_string_lossy().into_owned(),
    ]);
    let mut config = validate_cli(&cli).expect("validate downstream directory oracle");
    config.out_dir = Some(scratch.0.clone());
    run_with_validated_cli_with_context(&cli, &config)
        .expect("live Rust downstream module/include oracle");
    (
        fs::read(scratch.0.join("build/downstream.bin")).expect("fresh downstream Rust binary"),
        fs::read(scratch.0.join("build/downstream.hunk")).expect("fresh downstream Rust Hunk"),
    )
}

#[test]
fn coordinator_downstream_live_oracle() {
    let (binary, hunk) = downstream_oracle();
    assert_eq!(binary, [0x70, 7, 0x4e, 0x75, 0, 0, 0, 0]);
    assert!(!hunk.is_empty());
}

#[test]
#[ignore = "requires captured changed image and configured FS-UAE; separate downstream execution proof"]
fn native_coordinator_downstream_fs_uae() {
    let image_path = PathBuf::from(
        std::env::var_os("OPFORGE_COORDINATOR_DOWNSTREAM_IMAGE")
            .expect("actual captured changed.hunk image path"),
    );
    let image = fs::read(&image_path).expect("read actual changed native image");
    let (oracle, hunk_oracle) = downstream_oracle();
    let workspace = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let scratch =
        EphemeralArtifactDir(create_artifact_dir(&workspace, "downstream-family-package").unwrap());
    let build = crate::native_package_build::build_native_packages(
        &engine::build_default_asm_registry(),
        &scratch.0.join("catalog"),
        &workspace.join("native/motorola68000/amigaos/main.asm"),
        &crate::native_package_build::EmbedSelection::ExternalOnly,
    )
    .unwrap();
    let archive = fs::read(build.output_dir.join(SELF_HOST_ARCHIVE)).unwrap();
    let common = fs::read(build.output_dir.join(SELF_HOST_COMMON)).unwrap();
    let package = checked_self_host_capsule(&common, &archive);
    let mut files = DOWNSTREAM_FILES
        .iter()
        .map(|(path, bytes)| OpforgeNativeCliGuestFile {
            relative_path: path,
            bytes,
        })
        .collect::<Vec<_>>();
    files.push(OpforgeNativeCliGuestFile {
        relative_path: SELF_HOST_ARCHIVE,
        bytes: &archive,
    });
    files.push(OpforgeNativeCliGuestFile {
        relative_path: SELF_HOST_COMMON,
        bytes: &common,
    });
    let artifacts = [
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/build/downstream.bin",
            rust_oracle: &oracle,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/build/downstream.hunk",
            rust_oracle: &hunk_oracle,
        },
    ];
    let case = OpforgeNativeCliParityCase {
        name: "coordinator-changed-image-downstream-module-include",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(b""),
        // The runner places the image in build/, while this case stages its
        // external package at Work:cpu-support. Keep that location explicit.
        command_template: Some("project --package-path Work:cpu-support"),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifacts(&artifacts),
    };
    let workspace = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let outcome = run_prebuilt_compact_cli_case_from_env(&workspace, &case, &image)
        .expect("fresh downstream changed-image execution");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("actual native execution required")
    };
    assert_eq!(runs.len(), 1);
    let run = &runs[0];
    assert!(run.protocol_completed && run.success);
    assert_eq!(run.exit_code, Some(0));
    assert_eq!(run.verified_output.as_deref(), Some(oracle.as_slice()));
    let digest = opforge_self_host_package_digest(&image);
    assert_eq!(run.native_image_digest.as_deref(), Some(digest.as_str()));
    eprintln!(
        "COORDINATOR_DOWNSTREAM_RESULT {}",
        json!({
            "scope": "captured changed image; directory discovery, parameterized module, reachable routine, nested include, exact live Rust binary and Hunk",
            "image_path": image_path,
            "image_digest": digest,
            "package_digest": opforge_self_host_package_digest(&package),
            "oracle_digest": opforge_self_host_package_digest(&oracle),
            "guest_protocol_completed": run.protocol_completed,
            "assembler_exit_code": run.exit_code,
            "exact_rust_match": true,
        })
    );
}
