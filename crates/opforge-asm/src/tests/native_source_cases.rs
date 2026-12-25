//! Correctness-only batches for source trees executed by the frozen compact CLI.
use super::native_active_includes::live_oracle;
use super::native_iterable_loops::{oracle, oracle_with_module_roots, scratch};
use super::*;

pub(crate) struct Case {
    pub(crate) name: String,
    pub(crate) cpu: String,
    pub(crate) files: Vec<(&'static str, String)>,
    /// `None` means Rust and native must both reject the staged source tree.
    pub(crate) expected: Option<Vec<u8>>,
}

pub(super) fn profile_guest_image() -> (PathBuf, Vec<u8>) {
    guest_image_for(&["68020", "68080", "6502"])
}

pub(super) fn guest_image_for(targets: &[&str]) -> (PathBuf, Vec<u8>) {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_MACRO_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| super::native_iterable_loops::build_targets(&root, &dir.0, targets));
    (root, image)
}

fn write_tree(dir: &Path, files: &[(&str, String)]) {
    for (relative, contents) in files {
        let path = dir.join(relative);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, contents).unwrap();
    }
}

type ObjectOracle = fn(&Case) -> Option<Vec<u8>>;

struct SourceInputs<'a> {
    batch_size: usize,
    packages: &'a [OpforgeNativeCliGuestFile<'a>],
    command: &'a str,
    case_args: &'a [&'a [&'a str]],
    module_roots: &'a [&'a str],
    source_rejections: bool,
    object: Option<ObjectOracle>,
    diagnostics: &'a [Option<(u32, &'a str)>],
    artifact_export: Option<(&'a str, &'a Path)>,
}

impl<'a> SourceInputs<'a> {
    fn plain(batch_size: usize) -> Self {
        Self {
            batch_size,
            packages: &[],
            command: "Work:entry.asm --bin Work:out.bin",
            module_roots: &[],
            case_args: &[],
            source_rejections: false,
            object: None,
            diagnostics: &[],
            artifact_export: None,
        }
    }
}

pub(crate) fn run(root: &Path, image: &[u8], cases: &[Case]) {
    run_with_inputs(root, image, cases, SourceInputs::plain(8));
}

pub(super) fn run_with_capture(root: &Path, image: &[u8], cases: &[Case]) {
    run_with_inputs(
        root,
        image,
        cases,
        SourceInputs {
            command: "Work:entry.asm --bin Work:out.bin --capture-dir Work:scratch",
            ..SourceInputs::plain(8)
        },
    );
}

/// Stage current producer packages under `cpu-support/` for targets absent from
/// the frozen executable's embedded catalog. Each source still selects its CPU.
pub(super) fn run_with_packages(
    root: &Path,
    image: &[u8],
    cases: &[Case],
    packages: &[OpforgeNativeCliGuestFile<'_>],
) {
    assert!(packages
        .iter()
        .all(|file| file.relative_path.starts_with("cpu-support/") && !file.bytes.is_empty()));
    run_with_inputs(
        root,
        image,
        cases,
        SourceInputs {
            packages,
            command: "Work:entry.asm --bin Work:out.bin -P Work:cpu-support",
            ..SourceInputs::plain(8)
        },
    );
}

/// Use the caller's bounded batch size while retaining each live source oracle.
pub(super) fn run_batch(root: &Path, image: &[u8], cases: &[Case], batch_size: usize) {
    run_with_inputs(root, image, cases, SourceInputs::plain(batch_size));
}

/// Source-language rejection must reach preparation and exit 20 with a diagnostic,
/// rather than fail package startup.
pub(super) fn run_source_language_batch(
    root: &Path,
    image: &[u8],
    cases: &[Case],
    batch_size: usize,
) {
    run_source_language_batch_with_packages(root, image, cases, batch_size, &[]);
}

/// Keep source-rejection checks when a prebuilt executable loads packages from disk.
pub(super) fn run_source_language_batch_with_packages(
    root: &Path,
    image: &[u8],
    cases: &[Case],
    batch_size: usize,
    packages: &[OpforgeNativeCliGuestFile<'_>],
) {
    run_diagnostic_batch_with_packages(root, image, cases, batch_size, packages, &[]);
}

pub(super) fn run_diagnostic_batch_with_packages(
    root: &Path,
    image: &[u8],
    cases: &[Case],
    batch_size: usize,
    packages: &[OpforgeNativeCliGuestFile<'_>],
    diagnostics: &[Option<(u32, &str)>],
) {
    run_diagnostic_batch_with_export(root, image, cases, batch_size, packages, diagnostics, None);
}

/// Export only a selected, fully verified fresh guest artifact after the batch passes.
pub(super) fn run_diagnostic_batch_with_export(
    root: &Path,
    image: &[u8],
    cases: &[Case],
    batch_size: usize,
    packages: &[OpforgeNativeCliGuestFile<'_>],
    diagnostics: &[Option<(u32, &str)>],
    artifact_export: Option<(&str, &Path)>,
) {
    assert!(diagnostics.is_empty() || diagnostics.len() == cases.len());
    run_with_inputs(
        root,
        image,
        cases,
        SourceInputs {
            packages,
            command: if packages.is_empty() {
                "Work:entry.asm --bin Work:out.bin"
            } else {
                "Work:entry.asm --bin Work:out.bin -P Work:cpu-support"
            },
            source_rejections: true,
            diagnostics,
            artifact_export,
            ..SourceInputs::plain(batch_size)
        },
    );
}

pub(crate) fn run_discovery_batch(root: &Path, image: &[u8], cases: &[Case], batch_size: usize) {
    run_discovery_batch_command(
        root,
        image,
        cases,
        batch_size,
        "Work:entry.asm --bin Work:out.bin -M Work:library",
    );
}

pub(super) fn run_discovery_batch_command(
    root: &Path,
    image: &[u8],
    cases: &[Case],
    batch_size: usize,
    command: &str,
) {
    run_discovery_batch_command_with_packages(root, image, cases, batch_size, command, &[]);
}

pub(crate) fn run_discovery_batch_command_with_packages(
    root: &Path,
    image: &[u8],
    cases: &[Case],
    batch_size: usize,
    command: &str,
    packages: &[OpforgeNativeCliGuestFile<'_>],
) {
    run_with_inputs(
        root,
        image,
        cases,
        SourceInputs {
            packages,
            command,
            module_roots: &["library"],
            source_rejections: true,
            ..SourceInputs::plain(batch_size)
        },
    );
}

/// Run the same simple, whitespace-free command arguments on both platforms.
pub(super) fn run_with_args(
    root: &Path,
    image: &[u8],
    cases: &[Case],
    case_args: &[&[&str]],
    diagnostics: &[Option<(u32, &str)>],
) {
    assert_eq!(cases.len(), case_args.len());
    assert_eq!(cases.len(), diagnostics.len());
    assert!(case_args
        .iter()
        .flat_map(|args| args.iter())
        .all(|arg| !arg.contains(char::is_whitespace)));
    run_with_inputs(
        root,
        image,
        cases,
        SourceInputs {
            case_args,
            diagnostics,
            source_rejections: true,
            ..SourceInputs::plain(48)
        },
    );
}

pub(super) fn checked_oracle_with_args(case: &Case, args: &[&str]) -> Option<Vec<u8>> {
    let dir = scratch();
    write_tree(&dir.0, &case.files);
    // Work: is the freshly staged case directory. Translate only include roots,
    // leaving profile flags and every other argument identical to the guest.
    let mut host_args = args.iter().map(|arg| arg.to_string()).collect::<Vec<_>>();
    for (index, pair) in args.windows(2).enumerate() {
        if pair[0] == "-I" {
            if let Some(root) = pair[1].strip_prefix("Work:") {
                host_args[index + 1] = dir.0.join(root).to_string_lossy().into_owned();
            }
        }
    }
    let host_args = host_args.iter().map(String::as_str).collect::<Vec<_>>();
    let result =
        super::native_iterable_loops::oracle_with_args(&dir.0, &case.files[0].1, &[], &host_args);
    assert_eq!(
        result.as_ref().ok(),
        case.expected.as_ref(),
        "live Rust oracle for {}: {result:?}",
        case.name
    );
    result.ok()
}

pub(super) fn object_oracle(case: &Case) -> Option<Vec<u8>> {
    check_object(case, Some("--hunk-object"))
}

pub(super) fn declared_oracle(case: &Case) -> Option<Vec<u8>> {
    check_object(case, None)
}

pub(super) fn run_declared(root: &Path, image: &[u8], cases: &[Case]) {
    run_with_inputs(
        root,
        image,
        cases,
        SourceInputs {
            command: "--no-env Work:entry.asm",
            object: Some(declared_oracle),
            source_rejections: true,
            ..SourceInputs::plain(32)
        },
    );
}

fn check_object(case: &Case, flag: Option<&str>) -> Option<Vec<u8>> {
    check_artifact(case, flag, &[])
}

fn check_artifact(case: &Case, flag: Option<&str>, args: &[&str]) -> Option<Vec<u8>> {
    let dir = scratch();
    write_tree(&dir.0, &case.files);
    let result =
        super::native_iterable_loops::artifact_oracle(&dir.0, &case.files[0].1, &[], args, flag);
    assert_eq!(
        result.as_ref().ok(),
        case.expected.as_ref(),
        "{}: {result:?}",
        case.name
    );
    result.ok()
}

pub(super) fn hunk_oracle(case: &Case) -> Option<Vec<u8>> {
    check_object(case, Some("--hunk"))
}

pub(super) fn speed_hunk_oracle(case: &Case) -> Option<Vec<u8>> {
    check_artifact(
        case,
        Some("--hunk"),
        &["--cpu", "68080", "--syntax-optimizations", "vasm-speed"],
    )
}

pub(super) fn run_speed_hunks(root: &Path, image: &[u8], cases: &[Case]) {
    run_with_inputs(root, image, cases, SourceInputs {
        command: "Work:entry.asm --hunk Work:out.bin --capture-dir Work:scratch --cpu 68080 --syntax-optimizations vasm-speed",
        object: Some(speed_hunk_oracle),
        ..SourceInputs::plain(32)
    });
}

pub(super) fn run_hunks(root: &Path, image: &[u8], cases: &[Case]) {
    run_with_inputs(
        root,
        image,
        cases,
        SourceInputs {
            command: "Work:entry.asm --hunk Work:out.bin --capture-dir Work:scratch",
            object: Some(hunk_oracle),
            source_rejections: true,
            ..SourceInputs::plain(32)
        },
    );
}

pub(super) fn run_objects(root: &Path, image: &[u8], cases: &[Case]) {
    run_with_inputs(
        root,
        image,
        cases,
        SourceInputs {
            command: "Work:entry.asm --hunk-object Work:out.bin",
            object: Some(object_oracle),
            source_rejections: true,
            ..SourceInputs::plain(32)
        },
    );
}

fn run_with_inputs(root: &Path, image: &[u8], cases: &[Case], inputs: SourceInputs<'_>) {
    let SourceInputs {
        batch_size,
        packages,
        command,
        case_args,
        module_roots,
        source_rejections,
        object,
        diagnostics,
        artifact_export,
    } = inputs;
    let mut package_paths = std::collections::HashSet::new();
    for package in packages {
        assert!(
            package_paths.insert(package.relative_path.to_ascii_lowercase()),
            "duplicate guest package path: {}",
            package.relative_path
        );
    }
    assert!(
        (1..=64).contains(&batch_size),
        "batch size must be in 1..=64"
    );
    assert!(!cases.is_empty(), "source-tree batch must contain cases");
    for case in cases {
        assert!(!case.files.is_empty(), "{} has no entry source", case.name);
        assert_eq!(case.files[0].0, "entry.asm", "{} entry path", case.name);
        assert!(
            case.files
                .iter()
                .all(|(path, _)| !package_paths.contains(&path.to_ascii_lowercase())),
            "{} source path collides with a staged package",
            case.name
        );
    }

    let mut oracles = Vec::with_capacity(cases.len());
    let commands = case_args
        .iter()
        .map(|args| format!("{command} {}", args.join(" ")))
        .collect::<Vec<_>>();
    for (index, case) in cases.iter().enumerate() {
        if let Some(oracle) = object {
            oracles.push(oracle(case));
            continue;
        }
        if let Some(args) = case_args.get(index) {
            oracles.push(checked_oracle_with_args(case, args));
            continue;
        }
        let dir = scratch();
        let live = match &case.expected {
            Some(expected) => {
                let actual = if module_roots.is_empty() {
                    live_oracle(&dir.0, &case.files)
                } else {
                    write_tree(&dir.0, &case.files);
                    oracle_with_module_roots(&dir.0, &case.files[0].1, module_roots)
                        .expect("live Rust module-search oracle")
                };
                assert_eq!(
                    &actual, expected,
                    "Rust oracle changed for {} cpu={}",
                    case.name, case.cpu
                );
                Some(actual)
            }
            None => {
                write_tree(&dir.0, &case.files);
                let source = &case.files[0].1;
                assert!(
                    if module_roots.is_empty() {
                        oracle(&dir.0, source)
                    } else {
                        oracle_with_module_roots(&dir.0, source, module_roots)
                    }
                    .is_err(),
                    "Rust accepted expected rejection {} cpu={}",
                    case.name,
                    case.cpu
                );
                None
            }
        };
        oracles.push(live);
    }

    let guest_files = cases
        .iter()
        .map(|case| {
            case.files
                .iter()
                .map(|(path, contents)| OpforgeNativeCliGuestFile {
                    relative_path: path,
                    bytes: contents.as_bytes(),
                })
                .chain(packages.iter().copied())
                .collect::<Vec<_>>()
        })
        .collect::<Vec<_>>();
    let parity_cases = cases
        .iter()
        .zip(&oracles)
        .zip(&guest_files)
        .enumerate()
        .map(
            |(index, ((case, oracle), files))| OpforgeNativeCliParityCase {
                name: &case.name,
                // The guest executable runs on 68020; source `.cpu` selects target.
                cpu_override: "68020",
                extra_assembly_defines: &[],
                source_override: Some(case.files[0].1.as_bytes()),
                command_template: Some(commands.get(index).map_or(command, String::as_str)),
                package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
                extra_guest_files: files,
                proof: match oracle {
                    Some(rust_oracle) => OpforgeNativeCliProof::ExactArtifact {
                        relative_path: "Work/out.bin",
                        rust_oracle,
                    },
                    None => OpforgeNativeCliProof::ExpectedFailureWithDiagnostic,
                },
            },
        )
        .collect::<Vec<_>>();

    let results = run_prebuilt_compact_cli_breadth_from_env(root, &parity_cases, image, batch_size)
        .expect("fresh source-tree correctness batch");
    let mut failures = Vec::new();
    if results.len() != cases.len() {
        failures.push(format!(
            "runner returned {} results for {} cases",
            results.len(),
            cases.len()
        ));
    }
    for (index, case) in cases.iter().enumerate() {
        let Some(result) = results.get(index) else {
            failures.push(format!("{} cpu={}: result missing", case.name, case.cpu));
            eprintln!(
                "SOURCE_TREE_CASE index={index} name={} cpu={} protocol=false exit=None artifact=missing timing=None (correctness-only)",
                case.name, case.cpu
            );
            continue;
        };
        let label = format!("{} cpu={}", case.name, case.cpu);
        let Some(run) = &result.run else {
            failures.push(format!(
                "{label}: {}",
                result
                    .error
                    .as_deref()
                    .unwrap_or("guest run missing without runner error")
            ));
            eprintln!(
                "SOURCE_TREE_CASE index={index} name={} cpu={} protocol=false exit=None artifact=failed timing=None (correctness-only)",
                case.name, case.cpu
            );
            continue;
        };
        // Captured-path inventories are not diagnostics; retain the proof
        // failure and decoded guest stdout/stderr without duplicating them.
        let proof_error = result.error.as_deref().map(|error| {
            error
                .split("; fresh captured paths:")
                .next()
                .unwrap_or(error)
        });
        if !run.protocol_completed {
            failures.push(format!("{label}: fresh guest protocol did not complete"));
        }
        if let Some((line, message)) = diagnostics.get(index).copied().flatten() {
            let origin = format!("[file 00000001, line {line:08X}]");
            if !run.stdout.lines().any(|line| line == message) || !run.stdout.contains(&origin) {
                failures.push(format!(
                    "{label}: expected {origin} and {message:?}; stdout={:?}, stderr={:?}",
                    run.stdout, run.stderr
                ));
            }
        }
        let rejection_exit_matches = if source_rejections {
            run.exit_code == Some(20)
        } else {
            run.exit_code.is_some_and(|code| code != 0)
        };
        match &case.expected {
            Some(_) => {
                if run.exit_code != Some(0) || !run.success || result.error.is_some() {
                    failures.push(format!(
                        "{label}: expected exact artifact and exit 0; exit={:?}, success={}, error={:?}, stdout={:?}, stderr={:?}",
                        run.exit_code, run.success, proof_error, run.stdout, run.stderr
                    ));
                }
            }
            None => {
                if source_rejections
                    && [&run.stdout, &run.stderr].iter().any(|output| {
                        output.contains("package: missing, invalid or incompatible runtime package")
                    })
                {
                    failures.push(format!(
                        "{label}: package startup failure did not exercise source rejection"
                    ));
                }
                if !rejection_exit_matches
                    || run.success
                    || (run.stdout.trim().is_empty() && run.stderr.trim().is_empty())
                    || result.error.is_some()
                {
                    failures.push(format!(
                        "{label}: expected fresh rejection with diagnostic{}; exit={:?}, success={}, error={:?}, stdout={:?}, stderr={:?}",
                        if source_rejections { " and exit 20" } else { "" },
                        run.exit_code, run.success, proof_error, run.stdout, run.stderr
                    ));
                }
            }
        }
        if run.start_to_done_host_seconds.is_some() {
            failures.push(format!(
                "{label}: correctness-only batch recorded unexpected timing"
            ));
        }
        let artifact = match &case.expected {
            Some(_) if result.error.is_none() && run.exit_code == Some(0) => "exact-match",
            Some(_) => "failed",
            None if result.error.is_none() && rejection_exit_matches => "expected-rejection",
            None => "failed",
        };
        eprintln!(
            "SOURCE_TREE_CASE index={index} name={} cpu={} protocol={} exit={:?} artifact={} timing=None (correctness-only)",
            case.name, case.cpu, run.protocol_completed, run.exit_code, artifact
        );
    }
    assert!(
        failures.is_empty(),
        "source-tree batch failures: {failures:?}"
    );
    if let Some((name, destination)) = artifact_export {
        let index = cases
            .iter()
            .position(|case| case.name == name)
            .expect("export case must belong to this fresh batch");
        assert!(
            cases[index].expected.is_some(),
            "export requires a successful case"
        );
        let run = results[index].run.as_ref().expect("verified guest run");
        let bytes = run
            .captured_artifacts
            .get(Path::new("Work/out.bin"))
            .expect("verified guest binary captured in memory");
        fs::write(destination, bytes).expect("export verified guest binary");
    }
}

// Native capacity checks may deliberately reject valid Rust input. Callers must
// check their live Rust expectation separately; this is not a parity assertion.
pub(super) fn run_rejection(root: &Path, image: &[u8], cpu: &str, name: &str, source: &str) {
    let started = std::time::Instant::now();
    let proof_name = format!("{cpu}/{name}");
    let files = [OpforgeNativeCliGuestFile {
        relative_path: "entry.asm",
        bytes: source.as_bytes(),
    }];
    let case = OpforgeNativeCliParityCase {
        name: &proof_name,
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(source.as_bytes()),
        command_template: Some("Work:entry.asm --bin Work:out.bin"),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExpectedFailureWithDiagnostic,
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(root, &case, image)
        .expect("fresh native capability completion");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required")
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].protocol_completed);
    assert!(!runs[0].success);
    assert_eq!(runs[0].exit_code, Some(20));
    eprintln!(
        "SOURCE_TREE_CAPABILITY {cpu}/{name} rejected fresh {:.6}s",
        started.elapsed().as_secs_f64()
    );
}

#[test]
#[ignore = "build a fresh reusable CLI for multiple serial guest groups"]
fn native_profile_host_assembles() {
    assert!(std::env::var_os("OPFORGE_MACRO_IMAGE").is_none());
    let (_, image) = profile_guest_image();
    assert!(!image.is_empty());
    fs::write(
        std::env::var_os("OPFORGE_ITERABLE_SAVE_IMAGE").unwrap(),
        image,
    )
    .unwrap();
}

fn filled_alignment_cases() -> Vec<Case> {
    let mut cases = Vec::new();
    for cpu in ["6502", "68020"] {
        for (name, body, expected) in [
            (
                "offset",
                concat!(
                    ".byte 1\n.align 4,$a0+5,2\n.byte 2\n.align 4,$bb,2\n",
                    "after: .byte after\n.align 4,$ff\n.align 4,0",
                ),
                Some(vec![1, 0xa5, 2, 0xbb, 0xbb, 0xbb, 6, 0xff]),
            ),
            (
                "leading",
                ".align 8, $ff, 2\n.byte 3\n.align 4, 0",
                Some(vec![255, 255, 3, 0]),
            ),
            (
                "large",
                ".byte 1\n.align 256, $ff",
                Some([vec![1], vec![255; 255]].concat()),
            ),
            ("fill", ".align 4, 256", None),
            ("negative", ".align 4, -1", None),
            ("offset-range", ".align 4, 0, 4", None),
            ("negative-offset", ".align 4, 0, -1", None),
            ("extra", ".align 4, 0, 0, 0", None),
            (
                "bss",
                ".section storage,kind=bss\n.align 4,0\n.endsection",
                None,
            ),
        ] {
            cases.push(Case {
                name: format!("align-{cpu}-{name}"),
                cpu: cpu.into(),
                files: vec![(
                    "entry.asm",
                    format!(".module app\n.cpu {cpu}\n{body}\n.endmodule\n"),
                )],
                expected,
            });
        }
    }
    cases
}

#[test]
fn filled_alignment_desktop() {
    for case in filled_alignment_cases() {
        let output = super::native_active_includes::oracle_result(&scratch().0, &case.files);
        assert_eq!(
            output.as_ref().ok(),
            case.expected.as_ref(),
            "{}: {output:?}",
            case.name
        );
    }
}

#[test]
#[ignore = "requires FS-UAE"]
fn filled_alignment_fs_uae() {
    let (root, image) = profile_guest_image();
    run_source_language_batch(&root, &image, &filled_alignment_cases(), 24);
}
