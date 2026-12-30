//! Exercise both build profiles with one incremental store.
use super::super::native_iterable_loops::scratch;
use super::*;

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
    run_with_validated_cli_with_context(&cli, &config).expect("live Rust profile oracle");
    fs::read(dir.0.join(product)).unwrap()
}

const CALLER: &str = r#".module main
.cpu 68020
.use stamp
.use redirect as consumer
.section code, kind=code
    jsr consumer.copy
    rts
    .word stamp.VALUE
.endsection
.output "build/selected", format=hunk, sections=code
.endmodule
"#;

// Ordinary private dependencies prove configuration invalidation and warm
// object reuse even when a foreign CPU provider requires shared replay.
const TAG: &str = r#".module tag
.cpu 68020
.pub
.ifdef OPFORGE_NATIVE_68080
VALUE .const $80
.else
VALUE .const $20
.endif
.endmodule
"#;

const STAMP: &str = r#".module stamp
.cpu 68020
.use tag
.pub
VALUE .const tag.VALUE+1
.endmodule
"#;

// Two ordinary modules change configuration on both switches. The foreign
// provider and its consumer replay together and publish no private objects.
// Their earlier generic objects remain eligible on the switch back.
const SEQUENCE: [(&str, bool, &str, &str); 6] = [
    ("cold", false, "Assembled", "Assembled"),
    ("warm", false, "Reused", "Reused"),
    ("apollo", true, "Assembled", "Deferred"),
    ("repeat", true, "Reused", "Deferred"),
    ("back", false, "Assembled", "Reused"),
    ("again", false, "Reused", "Reused"),
];

fn selection_inputs() -> Vec<(&'static str, Vec<u8>)> {
    vec![
        ("main.asm", CALLER.as_bytes().to_vec()),
        ("redirect.asm", REDIRECT.as_bytes().to_vec()),
        ("tag.asm", TAG.as_bytes().to_vec()),
        ("stamp.asm", STAMP.as_bytes().to_vec()),
        ("scalar.asm", SCALAR.as_bytes().to_vec()),
        ("copy_68080.asm", APOLLO.as_bytes().to_vec()),
    ]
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
fn native_profile_graph_oracles() {
    let files = selection_inputs();
    let images = selections(&files);
    // Inactive provider discovery must not even require its source to exist.
    for (inactive, define, expected) in [
        ("copy_68080.asm", None, &images[0]),
        ("scalar.asm", Some(PROFILE), &images[1]),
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
fn native_incremental_profiles_fs_uae() {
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
    for (name, apollo, _, _) in SEQUENCE {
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
        name: "host-profile-cache",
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
    for (name, apollo, common, module_action) in SEQUENCE {
        let log = &run.captured_artifacts[&PathBuf::from(format!("Work/{name}.txt"))];
        let text = std::str::from_utf8(log).unwrap();
        let used: Vec<_> = text
            .lines()
            .filter_map(|line| line.trim().strip_prefix("Processing "))
            .collect();
        let provider = if apollo {
            "opforge.platform.copy_68080"
        } else {
            "scalar"
        };
        assert_eq!(
            used,
            ["tag", "stamp", provider, "redirect"],
            "{name}: {text}"
        );
        let activity: Vec<_> = text
            .lines()
            .filter_map(|line| {
                let mut fields = line.split_whitespace();
                let action = fields.next()?;
                matches!(action, "Assembled" | "Reused" | "Deferred")
                    .then_some((action, fields.next()?))
            })
            .collect();
        let expected = [
            (common, "tag"),
            (common, "stamp"),
            (module_action, provider),
            (module_action, "redirect"),
        ];
        assert_eq!(activity, expected, "{name}: {text}");
        let count = |action| expected.iter().filter(|(a, _)| *a == action).count() as u32;
        assert_eq!(
            counters(text),
            (count("Reused"), count("Assembled")),
            "{name}: {text}"
        );
    }
}
