//! Fresh cold/warm/rebuild proof with live Rust source-tree oracles.
use super::native_iterable_loops::{build_image, oracle_with_module_roots, scratch};
use super::*;

// Same section/relocation shape as the maintained private-module control.
const ROOT: &str = ".module main\n.cpu 68020\n.use independent\n.use middle\n.section code,kind=code\n.long middle.entry\n.endsection\n.section data,kind=data\n.byte middle.VALUE,independent.VALUE\n.endsection\n.region ram,0,$ffff\n.place code in ram\n.place data in ram\n.output \"build/module.bin\",format=bin,sections=code,data\n.output \"build/module.hunk\",format=hunk,sections=code,data\n.endmodule\n";
const INDEPENDENT: &str = ".module independent\n.cpu 68020\n.pub\nVALUE .const 3\n.endmodule\n";
const MIDDLE: &str = ".module middle\n.cpu 68020\n.use leaf\n.pub\nVALUE .const leaf.FLAG+1\n.section code,kind=code\nentry .block\n lea leaf.payload.l,a0\n.long leaf.payload\n.word leaf.FLAG\n rts\n.bend\n.endsection\n.endmodule\n";
const LEAF: &str = ".module leaf\n.cpu 68020\n.pub\nFLAG .const 6\n.section data,kind=data\npayload .block\n.long $12345678\n.bend\n.endsection\n.endmodule\n";
// A different extent guarantees a different file stamp even on a coarse clock.
const CHANGED: &str = ".module leaf\n.cpu 68020\n.pub\nFLAG .const 9\n.section data,kind=data\npayload .block\n.long $12345678,$90abcdef\n.bend\n.endsection\n.endmodule\n";

fn dotted_section_sources() -> [String; 4] {
    [ROOT, MIDDLE, LEAF, CHANGED].map(|source| {
        source
            .replace(".section code,", ".section text.code,")
            .replace(".section data,", ".section storage.data,")
            .replace(".place code in", ".place text.code in")
            .replace(".place data in", ".place storage.data in")
            .replace("sections=code,data", "sections=text.code,storage.data")
    })
}

fn oracle(leaf: &str) -> Vec<u8> {
    source_oracle(ROOT, MIDDLE, leaf)
}

fn source_oracle(root: &str, middle: &str, leaf: &str) -> Vec<u8> {
    let dir = scratch();
    fs::create_dir_all(dir.0.join("library")).unwrap();
    fs::write(dir.0.join("library/middle.asm"), middle).unwrap();
    fs::write(dir.0.join("library/leaf.asm"), leaf).unwrap();
    fs::write(dir.0.join("library/independent.asm"), INDEPENDENT).unwrap();
    oracle_with_module_roots(&dir.0, root, &["library"]).expect("live incremental Rust oracle")
}

pub(super) fn counters(text: &str) -> (u32, u32) {
    let line = text
        .lines()
        .find(|line| line.starts_with("incremental: reused=0x"))
        .unwrap_or_else(|| panic!("missing incremental counters in {text:?}"));
    let (reused, rebuilt) = line
        .trim()
        .strip_prefix("incremental: reused=0x")
        .unwrap()
        .split_once(" rebuilt=0x")
        .expect("incremental counter grammar");
    (
        u32::from_str_radix(reused, 16).unwrap(),
        u32::from_str_radix(rebuilt, 16).unwrap(),
    )
}

#[test]
fn incremental_fixture_live_rust_oracles() {
    let original = oracle(LEAF);
    let changed = oracle(CHANGED);
    assert!(!original.is_empty());
    assert_ne!(original, changed);
}

#[test]
fn incremental_dotted_sections_live_rust_oracles() {
    let [root, middle, leaf, changed] = dotted_section_sources();
    assert_eq!(source_oracle(&root, &middle, &leaf), oracle(LEAF));
    assert_eq!(source_oracle(&root, &middle, &changed), oracle(CHANGED));
}

#[test]
#[ignore = "requires fresh FS-UAE dotted-section cold/warm/dependency-change completion"]
fn native_incremental_dotted_sections_changed_dependency() {
    let sources = dotted_section_sources();
    run_with_sources(
        Action::Change,
        sources.each_ref().map(String::as_str),
        Some("incremental-dotted-sections-changed-dependency"),
    );
}

#[test]
#[ignore = "requires fresh FS-UAE compact CLI cold/warm/rebuild completion"]
fn native_incremental_cold_warm_rebuild() {
    run(Action::Rebuild);
}

#[test]
#[ignore = "requires fresh FS-UAE compact CLI dependency timestamp invalidation"]
fn native_incremental_changed_dependency() {
    run(Action::Change);
}

#[test]
#[ignore = "requires fresh FS-UAE root replay and imported object reuse"]
fn native_incremental_live_root_with_constant_imports() {
    let root = ROOT
        .replace(".use middle", ".use leaf\n.use middle")
        .replace("middle.entry", "leaf.FLAG");
    let middle = ".module middle\n.cpu 68020\n.pub\nVALUE .const 5\n.endmodule\n";
    let leaf = ".module leaf\n.cpu 68020\n.pub\nFLAG .const 6\n.endmodule\n";
    run_with_sources(
        Action::Rebuild,
        [&root, middle, leaf, leaf],
        Some("incremental-live-root-with-constant-imports"),
    );
}

#[test]
#[ignore = "requires fresh FS-UAE compact CLI timestamp-only invalidation"]
fn native_incremental_timestamp_only_dependency() {
    run(Action::Touch);
}

#[test]
#[ignore = "requires fresh FS-UAE shared object replacement failure and recovery"]
fn native_incremental_failed_object_replacement() {
    run(Action::FailedReplacement);
}

// The disk registry shares the incremental directory with the final linker. It
// must fail if it cannot persist the new object. Discover the actual filename
// while it is still a file; keep its validity marker until the build itself
// invalidates it. The guest directory obstructs both DOS replacement attempts.
const BLOCK_REPLACEMENT: &str = r#"C:List Work:cache/leaf-#?.ofm FILES LFORMAT "C:MakeDir Work:cache/%N" >Work:block-leaf
C:Delete Work:cache/leaf-#?.ofm QUIET
C:Execute Work:block-leaf
Echo $RC >Work:block-leaf.rc
C:List Work:cache/#?.ofm DIRS LFORMAT "%N" >Work:blocked-names.txt
C:List Work:cache/#?.ofi FILES LFORMAT "%N" >Work:before-markers.txt
C:Copy Work:changed.txt Work:library/leaf.asm
C:Delete Work:build/module.bin Work:build/module.hunk QUIET
Work:build/opforge Work:entry.asm -M Work:library --incremental-dir Work:cache --capture-dir Work:scratch >Work:failed.txt *>Work:failed.progress
Echo $RC >Work:failed.rc
C:List Work:cache/#?.ofi FILES LFORMAT "%N" >Work:after-markers.txt
If EXISTS Work:build/module.bin
Echo present >Work:failed-output.txt
Else
Echo absent >Work:failed-output.txt
EndIf
C:Delete Work:cache/leaf-#?.ofm QUIET
Echo $RC >Work:unblock.rc
"#;

const WARM_AFTER_REPAIR: &str = r#"C:Copy Work:build/module.bin Work:repaired.bin
C:Delete Work:build/module.bin Work:build/module.hunk QUIET
Work:build/opforge Work:entry.asm -M Work:library --incremental-dir Work:cache --capture-dir Work:scratch >Work:rewarm.txt
Echo $RC >Work:rewarm.rc
"#;

#[derive(Clone, Copy)]
enum Action {
    FailedReplacement,
    Rebuild,
    Change,
    Touch,
}

fn run(action: Action) {
    run_with_sources(action, [ROOT, MIDDLE, LEAF, CHANGED], None);
}

fn run_with_sources(action: Action, sources: [&str; 4], name: Option<&str>) {
    let [source, middle, leaf, changed] = sources;
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_INCREMENTAL_IMAGE")
        .map(|path| fs::read(path).expect("current incremental compact CLI image"))
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let original = source_oracle(source, middle, leaf);
    let content_changed = matches!(action, Action::Change | Action::FailedReplacement);
    let final_bytes = if content_changed {
        source_oracle(source, middle, changed)
    } else {
        original.clone()
    };
    let final_action = match action {
        Action::FailedReplacement => "Work:build/opforge Work:entry.asm -M Work:library --incremental-dir Work:cache --capture-dir Work:scratch",
        Action::Change => "C:Copy Work:changed.txt Work:library/leaf.asm\nWork:build/opforge Work:entry.asm -M Work:library --incremental-dir Work:cache --capture-dir Work:scratch",
        Action::Rebuild => "Work:build/opforge Work:entry.asm -M Work:library --incremental-dir Work:cache --capture-dir Work:scratch --rebuild",
        // Change only the timestamp; the bytes and extent remain identical.
        Action::Touch => "C:SetDate Work:library/leaf.asm 1-Jan-2000 00:00:01\nEcho $RC >Work:touch.rc\nWork:build/opforge Work:entry.asm -M Work:library --incremental-dir Work:cache --capture-dir Work:scratch",
    };
    // The runner wraps this entire sequence with its fresh start/done challenge.
    // Capture earlier exit codes explicitly so a later success cannot hide them.
    let clear_outputs = "C:Delete Work:build/module.bin Work:build/module.hunk QUIET\n";
    let quiet = if matches!(action, Action::Rebuild) {
        "C:Delete Work:build/module.bin Work:build/module.hunk QUIET\nWork:build/opforge Work:entry.asm -M Work:library --incremental-dir Work:cache --capture-dir Work:scratch --quiet >Work:quiet.txt *>Work:quiet.err\nEcho $RC >Work:quiet.rc\nC:Copy Work:build/module.bin Work:quiet.bin\nC:Delete Work:build/module.bin Work:build/module.hunk QUIET\nWork:build/opforge Work:entry.asm -M Work:library --incremental-dir Work:cache --capture-dir Work:scratch -q >Work:short-quiet.txt *>Work:short-quiet.err\nEcho $RC >Work:short-quiet.rc\nWork:build/opforge --quiet=1 >Work:quiet-invalid.txt\nEcho $RC >Work:quiet-invalid.rc\nC:Delete Work:build/module.bin Work:build/module.hunk QUIET\nWork:build/opforge Work:entry.asm -M Work:library --reference-modules --capture-dir Work:scratch >Work:reference.txt *>Work:reference.progress\nEcho $RC >Work:reference.rc\nC:Copy Work:build/module.bin Work:reference.bin\n"
    } else {
        ""
    };
    // Keep the snapshots outside the live store. List records the guest dates;
    // a two-second gap makes an accidental rewrite observable on coarse clocks.
    let snapshot = |phase: &str| {
        format!(
            "C:MakeDir Work:{phase}-cache\nC:Copy Work:cache Work:{phase}-cache ALL QUIET\nEcho $RC >Work:{phase}-copy.rc\nC:List Work:cache/#?.ofm LFORMAT \"%N|%D|%T\" >Work:{phase}-stamps.txt\nEcho $RC >Work:{phase}-stamps.rc\n"
        )
    };
    // A truncated project plan must fall back before publication. The module
    // images remain valid and the ordinary planner can write a replacement.
    let torn_plan = if matches!(action, Action::Change) {
        "Echo torn >Work:cache/schedule.ofs\nC:Delete Work:build/module.bin Work:build/module.hunk QUIET\nWork:build/opforge Work:entry.asm -M Work:library --incremental-dir Work:cache --capture-dir Work:scratch >Work:plan-recovery.txt\nEcho $RC >Work:plan-recovery.rc\nC:Copy Work:build/module.bin Work:plan-recovery.bin\n"
    } else {
        ""
    };
    let cold_snapshot = snapshot("cold");
    let warm_snapshot = snapshot("warm");
    let final_snapshot = snapshot("final");
    let (block, rewarm) = if matches!(action, Action::FailedReplacement) {
        (BLOCK_REPLACEMENT, WARM_AFTER_REPAIR)
    } else {
        ("", "")
    };
    let command = format!(
        "Work:entry.asm -M Work:library --incremental-dir Work:cache --capture-dir Work:scratch --rebuild >Work:cold.txt *>Work:cold.progress\nEcho $RC >Work:cold.rc\nC:Copy Work:build/module.bin Work:cold.bin\n{cold_snapshot}C:Wait 2 SECS\nEcho $RC >Work:cold-wait.rc\n{clear_outputs}Work:build/opforge Work:entry.asm -M Work:library --incremental-dir Work:cache --capture-dir Work:scratch >Work:warm.txt *>Work:warm.progress\nEcho $RC >Work:warm.rc\nC:Copy Work:build/module.bin Work:warm.bin\n{warm_snapshot}{torn_plan}{quiet}C:Wait 2 SECS\nEcho $RC >Work:warm-wait.rc\n{block}{clear_outputs}{final_action} >Work:final.txt\nEcho $RC >Work:final.rc\n{final_snapshot}{rewarm}C:Type Work:final.txt"
    );
    let files = [
        OpforgeNativeCliGuestFile {
            relative_path: "scratch/.keep",
            bytes: b"",
        },
        OpforgeNativeCliGuestFile {
            relative_path: "entry.asm",
            bytes: source.as_bytes(),
        },
        OpforgeNativeCliGuestFile {
            relative_path: "library/middle.asm",
            bytes: middle.as_bytes(),
        },
        OpforgeNativeCliGuestFile {
            relative_path: "library/leaf.asm",
            bytes: leaf.as_bytes(),
        },
        OpforgeNativeCliGuestFile {
            relative_path: "library/independent.asm",
            bytes: INDEPENDENT.as_bytes(),
        },
        OpforgeNativeCliGuestFile {
            relative_path: "changed.txt",
            bytes: changed.as_bytes(),
        },
    ];
    let mut artifacts = vec![
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/cold.bin",
            rust_oracle: &original,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/warm.bin",
            rust_oracle: &original,
        },
        OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/build/module.bin",
            rust_oracle: &final_bytes,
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
            relative_path: "Work/final.rc",
            rust_oracle: b"0\n",
        },
    ];
    for relative_path in [
        "Work/cold-wait.rc",
        "Work/warm-wait.rc",
        "Work/cold-copy.rc",
        "Work/warm-copy.rc",
        "Work/final-copy.rc",
        "Work/cold-stamps.rc",
        "Work/warm-stamps.rc",
        "Work/final-stamps.rc",
    ] {
        artifacts.push(OpforgeNativeCliExpectedArtifact {
            relative_path,
            rust_oracle: b"0\n",
        });
    }
    if matches!(action, Action::Change) {
        for (relative_path, rust_oracle) in [
            ("Work/plan-recovery.bin", original.as_slice()),
            ("Work/plan-recovery.rc", &b"0\n"[..]),
        ] {
            artifacts.push(OpforgeNativeCliExpectedArtifact {
                relative_path,
                rust_oracle,
            });
        }
    }
    if matches!(action, Action::FailedReplacement) {
        for (relative_path, rust_oracle) in [
            ("Work/block-leaf.rc", &b"0\n"[..]),
            ("Work/failed.rc", b"20\n"),
            ("Work/failed-output.txt", b"absent\n"),
            ("Work/unblock.rc", b"0\n"),
            ("Work/repaired.bin", final_bytes.as_slice()),
            ("Work/rewarm.rc", b"0\n"),
        ] {
            artifacts.push(OpforgeNativeCliExpectedArtifact {
                relative_path,
                rust_oracle,
            });
        }
    }
    if matches!(action, Action::Touch) {
        artifacts.push(OpforgeNativeCliExpectedArtifact {
            relative_path: "Work/touch.rc",
            rust_oracle: b"0\n",
        });
    }
    if matches!(action, Action::Rebuild) {
        artifacts.extend([
            OpforgeNativeCliExpectedArtifact {
                relative_path: "Work/quiet.bin",
                rust_oracle: &original,
            },
            OpforgeNativeCliExpectedArtifact {
                relative_path: "Work/quiet.rc",
                rust_oracle: b"0\n",
            },
            OpforgeNativeCliExpectedArtifact {
                relative_path: "Work/short-quiet.rc",
                rust_oracle: b"0\n",
            },
            OpforgeNativeCliExpectedArtifact {
                relative_path: "Work/reference.bin",
                rust_oracle: &original,
            },
            OpforgeNativeCliExpectedArtifact {
                relative_path: "Work/reference.rc",
                rust_oracle: b"0\n",
            },
            OpforgeNativeCliExpectedArtifact {
                relative_path: "Work/quiet-invalid.rc",
                rust_oracle: b"20\n",
            },
            OpforgeNativeCliExpectedArtifact {
                relative_path: "Work/quiet.txt",
                rust_oracle: b"",
            },
            OpforgeNativeCliExpectedArtifact {
                relative_path: "Work/quiet.err",
                rust_oracle: b"",
            },
            OpforgeNativeCliExpectedArtifact {
                relative_path: "Work/short-quiet.txt",
                rust_oracle: b"",
            },
            OpforgeNativeCliExpectedArtifact {
                relative_path: "Work/short-quiet.err",
                rust_oracle: b"",
            },
        ]);
    }
    let case = OpforgeNativeCliParityCase {
        name: name.unwrap_or(match action {
            Action::FailedReplacement => "incremental-failed-object-replacement",
            Action::Change => "incremental-changed-dependency",
            Action::Rebuild => "incremental-cold-warm-rebuild",
            Action::Touch => "incremental-timestamp-only-dependency",
        }),
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(source.as_bytes()),
        command_template: Some(&command),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifacts(&artifacts),
    };
    let outcome = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh incremental CLI completion");
    let FsUaeSmokeOutcome::Completed { runs } = outcome else {
        panic!("real native execution required")
    };
    assert_eq!(runs.len(), 1);
    let run = &runs[0];
    assert!(run.protocol_completed);
    assert!(run.success);
    assert_eq!(run.exit_code, Some(0));
    let log = |path: &str| {
        String::from_utf8(
            run.captured_artifacts
                .get(&PathBuf::from(path))
                .unwrap_or_else(|| panic!("missing {path}"))
                .clone(),
        )
        .unwrap()
    };
    if matches!(action, Action::Change) {
        let saved = |phase| {
            &run.captured_artifacts[&PathBuf::from(format!("Work/{phase}-cache/schedule.ofs"))]
        };
        assert!(saved("cold").starts_with(b"OFS1"));
        assert_eq!(saved("cold"), saved("warm"));
        assert_ne!(saved("cold"), saved("final"));
        assert_eq!(counters(&log("Work/plan-recovery.txt")), (3, 0));
    }
    let cache_files = |directory: &str| {
        let prefix = PathBuf::from(format!("Work/{directory}"));
        run.captured_artifacts
            .iter()
            .filter_map(|(path, bytes)| {
                let name = path.strip_prefix(&prefix).ok()?;
                (name.components().count() == 1
                    && name
                        .extension()
                        .is_some_and(|extension| extension == "ofm" || extension == "ofi"))
                .then_some((name.to_path_buf(), bytes))
            })
            .collect::<std::collections::BTreeMap<_, _>>()
    };
    let cold_files = cache_files("cold-cache");
    if matches!(action, Action::FailedReplacement) {
        let leaf = cold_files
            .keys()
            .find(|name| {
                name.extension().is_some_and(|ext| ext == "ofm")
                    && name.to_string_lossy().starts_with("leaf-")
            })
            .expect("cold leaf object");
        assert_eq!(log("Work/blocked-names.txt").trim(), leaf.to_str().unwrap());
        let marker = leaf.with_extension("ofi");
        let before = log("Work/before-markers.txt");
        let after = log("Work/after-markers.txt");
        assert!(before
            .lines()
            .any(|name| name.trim() == marker.to_str().unwrap()));
        assert!(!after
            .lines()
            .any(|name| name.trim() == marker.to_str().unwrap()));
        assert!(after
            .lines()
            .any(|name| name.trim().starts_with("independent-")));
        assert_eq!(counters(&log("Work/rewarm.txt")), (3, 0));
    }
    let warm_files = cache_files("warm-cache");
    let final_files = cache_files("final-cache");
    for files in [&cold_files, &warm_files, &final_files] {
        let stems = |extension| {
            files
                .keys()
                .filter(|name| name.extension().is_some_and(|value| value == extension))
                .map(|name| name.file_stem().unwrap().to_os_string())
                .collect::<std::collections::BTreeSet<_>>()
        };
        assert_eq!(files.len(), 6, "one image and marker per cached module");
        assert_eq!(stems("ofm"), stems("ofi"));
    }
    assert_eq!(
        cold_files, warm_files,
        "warm reuse must preserve image and marker bytes"
    );
    assert_eq!(
        final_files,
        cache_files("cache"),
        "snapshots describe the live shared store"
    );
    assert_eq!(
        cold_files.keys().collect::<Vec<_>>(),
        final_files.keys().collect::<Vec<_>>()
    );
    assert!(
        run.captured_artifacts.keys().all(|path| {
            path.extension().is_none_or(|extension| extension != "tmp")
                && path.extension().is_none_or(|extension| {
                    (extension != "ofm" && extension != "ofi")
                        || [
                            "Work/cache",
                            "Work/cold-cache",
                            "Work/warm-cache",
                            "Work/final-cache",
                        ]
                        .iter()
                        .any(|directory| path.parent() == Some(Path::new(directory)))
                })
                && !path.components().any(|component| {
                    component
                        .as_os_str()
                        .to_str()
                        .is_some_and(|name| name == "objects" || name.starts_with("objects-"))
                })
        }),
        "assembly must use the shared cache without numbered object directories or temporary files"
    );
    let stamps = |phase: &str| {
        log(&format!("Work/{phase}-stamps.txt"))
            .lines()
            .filter(|line| !line.trim().is_empty())
            .map(|line| {
                let (name, date) = line
                    .trim()
                    .split_once('|')
                    .expect("List filename/date format");
                assert!(name.ends_with(".ofm") && date.contains('|'), "{line}");
                (name.to_owned(), date.to_owned())
            })
            .collect::<std::collections::BTreeMap<_, _>>()
    };
    let cold_stamps = stamps("cold");
    let warm_stamps = stamps("warm");
    let final_stamps = stamps("final");
    assert_eq!(cold_stamps.len(), 3);
    assert_eq!(
        cold_stamps, warm_stamps,
        "warm reuse must leave file dates untouched"
    );
    assert_eq!(
        cold_stamps.keys().collect::<Vec<_>>(),
        final_stamps.keys().collect::<Vec<_>>()
    );
    for (name, bytes) in &warm_files {
        if name.to_string_lossy().starts_with("independent-") && !matches!(action, Action::Rebuild)
        {
            assert_eq!(
                *bytes, final_files[name],
                "independent module must remain untouched"
            );
        }
        if content_changed
            && name.extension().is_some_and(|extension| extension == "ofm")
            && !name.to_string_lossy().starts_with("independent-")
        {
            assert_ne!(
                *bytes, final_files[name],
                "changed dependency closure must replace its image"
            );
        }
    }
    for (name, stamp) in &warm_stamps {
        if name.starts_with("independent-") && !matches!(action, Action::Rebuild) {
            assert_eq!(
                stamp, &final_stamps[name],
                "independent image date must remain untouched"
            );
        } else {
            assert_ne!(
                stamp, &final_stamps[name],
                "rebuilt image must replace the stale object"
            );
        }
    }
    if matches!(action, Action::Rebuild) {
        let reference = log("Work/reference.progress");
        assert!(
            reference
                .lines()
                .any(|row| row.trim().starts_with("Prepared ") && row.contains("leaf.asm [")),
            "shared replay must report dependency preparation: {reference}"
        );
        assert!(reference
            .lines()
            .any(|row| row.trim().starts_with("Linked Work:entry.asm [")));
        assert!(
            !reference.contains("Assembled "),
            "replay must not claim private assembly"
        );
        assert!(
            log("Work/quiet-invalid.txt").contains("invalid or unsupported arguments"),
            "quiet must not hide errors or accept an attached value"
        );
    }
    let cold_progress = log("Work/cold.progress");
    let warm_progress = log("Work/warm.progress");
    for (text, action) in [(&cold_progress, "Assembled"), (&warm_progress, "Reused")] {
        let rows: Vec<_> = text.lines().map(str::trim).collect();
        assert!(
            !rows.contains(&"Processing main"),
            "the selected root must bypass private compilation: {text}"
        );
        let leaf = rows
            .iter()
            .position(|row| row.starts_with(&format!("{action} leaf [")))
            .unwrap_or_else(|| panic!("missing {action} leaf in {text:?}"));
        let middle = rows
            .iter()
            .position(|row| row.starts_with(&format!("{action} middle [")))
            .unwrap_or_else(|| panic!("missing {action} middle in {text:?}"));
        assert!(leaf < middle, "dependency must finish before its consumer");
        assert!(rows
            .iter()
            .any(|row| row.starts_with("Linked Work:entry.asm [")));
        assert!(rows
            .last()
            .unwrap()
            .starts_with("Finished Work:entry.asm ["));
        for row in rows.iter().filter(|row| row.contains(" [")) {
            let time = row.split_once(" [").unwrap().1.strip_suffix("s]").unwrap();
            let (seconds, fraction) = time.split_once('.').unwrap();
            seconds.parse::<u32>().unwrap();
            assert_eq!(fraction.len(), 2);
            let fraction = fraction.parse::<u32>().unwrap();
            assert!(
                fraction < 100 && fraction.is_multiple_of(2),
                "50 Hz time: {row}"
            );
        }
    }
    eprintln!("MODULE_PROGRESS cold:\n{cold_progress}warm:\n{warm_progress}");
    let cold = counters(&log("Work/cold.txt"));
    let warm = counters(&log("Work/warm.txt"));
    let final_counts = counters(&run.stdout);
    eprintln!("INCREMENTAL_CACHE cold={cold:?} warm={warm:?} final={final_counts:?}");
    assert_eq!(cold.0, 0, "forced cold run must not reuse modules");
    assert!(cold.1 > 0, "cold run must compile cacheable modules");
    assert_eq!(
        warm,
        (3, 0),
        "warm run must reuse all modules without rebuilding"
    );
    assert_eq!(
        final_counts,
        if matches!(action, Action::Rebuild) {
            (0, 3)
        } else {
            (1, 2)
        },
        "dependency changes rebuild only their closure; --rebuild recompiles all modules"
    );
    if matches!(action, Action::Rebuild) {
        assert_eq!(final_counts.0, 0, "--rebuild must bypass all cache hits");
    }
}

#[test]
#[ignore = "requires fresh FS-UAE three-phase static archive reuse proof"]
fn native_linklib_incremental_reuses_callers_after_archive_change() {
    use crate::fs_uae_smoke::{
        run_prebuilt_compact_cli_case_from_env, FsUaeSmokeOutcome,
        OpforgeNativeCliExpectedArtifact, OpforgeNativeCliGuestFile, OpforgeNativeCliPackageMode,
        OpforgeNativeCliParityCase, OpforgeNativeCliProof,
    };
    use crate::stored_module::image::{Image, Target};
    use clap::Parser;
    use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};

    const BRIDGE: &str = concat!(
        ".module bridge
.cpu 68020
.linklib \"arith.lib\", answer=arith.answer
",
        ".section code,kind=code
.pub
run .block
 jsr answer
 rts
.bend
.endsection
",
        ".section data,kind=data
.pub
ptr .block
 .long answer+2
.bend
.endsection
.endmodule
",
    );
    const CLIENT: &str = concat!(
        ".module client
.cpu 68020
.use bridge
.section code,kind=code
",
        ".pub
entry .block
 jsr bridge.run
 move.l bridge.ptr,d0
 rts
.bend
.endsection
.endmodule
",
    );
    const MAIN: &str = concat!(
        ".module main
.cpu 68020
.use client
.section entry,kind=code
 jsr client.entry
",
        " rts
.endsection
.output \"app.hunk\",format=hunk,sections=entry,code,data
.endmodule
",
    );
    const PRODUCER: &str = include_str!("../../tests/fixtures/hunk_split_library.asm");

    let image =
        fs::read(std::env::var_os("OPFORGE_HUNK_IMAGE").expect("current native executable"))
            .unwrap();
    let temp = scratch();
    let root = &temp.0;
    let assemble = |input: &[&str]| {
        let cli = Cli::parse_from(std::iter::once("opforge").chain(input.iter().copied()));
        let mut config = validate_cli(&cli).unwrap();
        config.out_dir = Some(root.clone());
        run_with_validated_cli_with_context(&cli, &config).unwrap();
    };
    let producer = root.join("arith.asm");
    let modules = root.join("modules");
    fs::create_dir(&modules).unwrap();
    fs::write(modules.join("bridge.asm"), BRIDGE).unwrap();
    fs::write(modules.join("client.asm"), CLIENT).unwrap();
    fs::write(root.join("main.asm"), MAIN).unwrap();
    let build = |text: &str| {
        fs::write(&producer, text).unwrap();
        assemble(&[producer.to_str().unwrap()]);
        let archive = fs::read(root.join("arith.lib")).unwrap();
        fs::write(modules.join("arith.lib"), &archive).unwrap();
        assemble(&[
            root.join("main.asm").to_str().unwrap(),
            "-M",
            modules.to_str().unwrap(),
        ]);
        (archive, fs::read(root.join("app.hunk")).unwrap())
    };
    let (archive, original) = build(PRODUCER);
    let (changed_archive, changed) = build(&PRODUCER.replace(".long 42", ".long 43, 44"));
    assert_ne!(original, changed);
    assert_ne!(archive.len(), changed_archive.len());

    let mut files = [
        ("main.asm", MAIN.as_bytes()),
        ("modules/bridge.asm", BRIDGE.as_bytes()),
        ("modules/client.asm", CLIENT.as_bytes()),
        ("modules/arith.lib", archive.as_slice()),
        ("replacement.lib", changed_archive.as_slice()),
    ]
    .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
        relative_path,
        bytes,
    })
    .to_vec();
    let packages = crate::native_package_build::test_family_packages(&["motorola68000"]);
    files.extend(
        packages
            .iter()
            .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
                relative_path,
                bytes,
            }),
    );
    let args = "Work:main.asm -M Work:modules -P Work:cpu-support --incremental-dir Work:cache";
    let mut command = String::new();
    for phase in ["cold", "warm", "changed"] {
        if phase != "cold" {
            command.push_str("C:Delete Work:app.hunk QUIET\n");
        }
        if phase == "changed" {
            command.push_str("C:Copy Work:replacement.lib Work:modules/arith.lib\nEcho $RC >Work:replacement.rc\n");
        }
        let executable = if phase == "cold" {
            ""
        } else {
            "Work:build/opforge "
        };
        command.push_str(&format!(
            "{executable}{args} >Work:{phase}.txt *>Work:{phase}.progress\n             Echo $RC >Work:{phase}.rc\n             C:Copy Work:app.hunk Work:{phase}.hunk\n             C:List Work:cache/#?.ofm FILES LFORMAT \"%N|%D|%T\" >Work:{phase}.stamps\n"
        ));
        if phase != "changed" {
            command.push_str("C:Wait 2 SECS\n");
        }
    }
    command.push_str("C:Type Work:changed.txt");
    let expected = [
        ("Work/cold.rc", b"0\n".as_slice()),
        ("Work/warm.rc", b"0\n".as_slice()),
        ("Work/replacement.rc", b"0\n".as_slice()),
        ("Work/changed.rc", b"0\n".as_slice()),
        ("Work/cold.hunk", &original),
        ("Work/warm.hunk", &original),
        ("Work/changed.hunk", &changed),
    ]
    .map(
        |(relative_path, rust_oracle)| OpforgeNativeCliExpectedArtifact {
            relative_path,
            rust_oracle,
        },
    );
    let case = OpforgeNativeCliParityCase {
        name: "static-archive-caller-ofm-reuse",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(MAIN.as_bytes()),
        command_template: Some(&command),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifacts(&expected),
    };
    let FsUaeSmokeOutcome::Completed { runs } = run_prebuilt_compact_cli_case_from_env(
        &Path::new(env!("CARGO_MANIFEST_DIR")).join("../.."),
        &case,
        &image,
    )
    .unwrap() else {
        panic!("fresh native execution required");
    };
    let [run] = runs.as_slice() else {
        panic!("expected one fresh guest run");
    };
    assert!(run.success && run.protocol_completed);
    let capture = |path: &str| &run.captured_artifacts[Path::new(path)];
    for (phase, expected) in [("cold", (0, 2)), ("warm", (2, 0)), ("changed", (2, 0))] {
        let text = std::str::from_utf8(capture(&format!("Work/{phase}.txt"))).unwrap();
        assert_eq!(
            counters(text),
            expected,
            "{phase}: {text}\n{}",
            String::from_utf8_lossy(capture(&format!("Work/{phase}.progress")))
        );
    }
    assert_eq!(capture("Work/cold.stamps"), capture("Work/warm.stamps"));
    assert_eq!(capture("Work/cold.stamps"), capture("Work/changed.stamps"));
    let bytes = run
        .captured_artifacts
        .iter()
        .find_map(|(path, bytes)| {
            let name = path.file_name()?.to_str()?;
            (path.parent() == Some(Path::new("Work/cache"))
                && name.starts_with("bridge-")
                && name.ends_with(".ofm"))
            .then_some(bytes)
        })
        .expect("cached bridge .ofm");
    assert_eq!(
        Image::read(bytes)
            .unwrap()
            .relocations()
            .filter(|reloc| matches!(reloc.target, Target::Library(_)))
            .count(),
        2
    );
}

#[path = "native_incremental_origins.rs"]
mod origins;

#[path = "native_incremental_alignment.rs"]
mod alignment;

#[path = "native_incremental_inputs.rs"]
mod inputs;

#[path = "native_incremental_context.rs"]
mod context;
