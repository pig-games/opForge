//! Build both import selections on a 68020, then check the 68080 startup guard.
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};

#[path = "native_68080_incremental.rs"]
mod incremental;

const PROFILE: &str = "OPFORGE_NATIVE_68080";
const COMMON: &str = "cpu-support/motorola68000/common.opn";
const CPU_020: &str = "cpu-support/motorola68000/m68020.opn";
const CPU_080: &str = "cpu-support/motorola68000/m68080.opn";

const ENTRY: &str = r#"
.module main
.cpu 68020
.use redirect as selected
.section code, kind=code
    jsr selected.copy
    rts
.endsection
.output "build/selected.hunk", format=hunk, sections=code
.endmodule
"#;

const REDIRECT: &str = r#"
.module redirect
.cpu 68020
.ifdef OPFORGE_NATIVE_68080
    .use opforge.platform.copy_68080 as bulk
.else
    .use scalar as bulk
.endif
.section code, kind=code
.pub
copy .block
    jmp bulk.disjoint
    .bend
.endsection
.endmodule
"#;

const SCALAR: &str = r#"
.module scalar
.cpu 68020
.section code, kind=code
.pub
disjoint .block
    rts
    .bend
.endsection
.endmodule
"#;

// Keep the host selector exercise independent of the shared production
// copy loop. Only the selected provider uses a 68080 instruction.
const APOLLO: &str = r#"
.module opforge.platform.copy_68080
.cpu 68080
.section code, kind=code
.pub
disjoint .block
    tst.l d2
    beq.w done
    subq.l #1,d2
next
    move.b (a0)+,(a1)+
    dbra.l d2,next
done
    rts
    .bend
.endsection
.endmodule
"#;

#[test]
#[ignore = "requires standard generic and 68080 package builds and fresh 68020 FS-UAE"]
fn native_68080_profile_selection_fs_uae() {
    let workspace = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let build_dir = |variable: &str| PathBuf::from(std::env::var_os(variable).expect(variable));
    let generic = build_dir("OPFORGE_GENERIC_BUILD");
    let optimized = build_dir("OPFORGE_68080_BUILD");
    let bootstrap = fs::read(generic.join("opforge")).unwrap();
    let optimized_image = fs::read(optimized.join("opforge")).unwrap();
    let common = fs::read(generic.join(COMMON)).unwrap();
    let cpu_020 = fs::read(generic.join(CPU_020)).unwrap();
    let cpu_080 = fs::read(generic.join(CPU_080)).unwrap();
    let mut previous = None;
    for (name, provider_path, provider, defines, command) in [
        (
            "generic-copy-import",
            "scalar.asm",
            SCALAR.as_bytes(),
            &[][..],
            "main.asm --package-path Work:cpu-support",
        ),
        (
            "68080-copy-import",
            "copy_68080.asm",
            APOLLO.as_bytes(),
            &[PROFILE][..],
            "main.asm -D OPFORGE_NATIVE_68080 --package-path Work:cpu-support",
        ),
    ] {
        // Supply only the selected provider in each case. A discovered inactive
        // import would be missing at both Rust and Native assembly time.
        let scratch = EphemeralArtifactDir(create_artifact_dir(&workspace, name).unwrap());
        fs::write(scratch.0.join("main.asm"), ENTRY).unwrap();
        fs::write(scratch.0.join("redirect.asm"), REDIRECT).unwrap();
        fs::write(scratch.0.join(provider_path), provider).unwrap();
        let mut args = vec![
            "opForge".into(),
            scratch.0.join("main.asm").display().to_string(),
        ];
        args.extend(defines.iter().map(|define| format!("--define={define}")));
        let cli = Cli::parse_from(args);
        let mut config = validate_cli(&cli).unwrap();
        config.out_dir = Some(scratch.0.clone());
        run_with_validated_cli_with_context(&cli, &config).expect("fresh Rust profile oracle");
        let oracle = fs::read(scratch.0.join("build/selected.hunk")).unwrap();
        assert_ne!(previous.as_deref(), Some(oracle.as_slice()));

        let guest_files = [
            ("main.asm", ENTRY.as_bytes()),
            ("redirect.asm", REDIRECT.as_bytes()),
            (provider_path, provider),
            (COMMON, &common),
            (CPU_020, &cpu_020),
            (CPU_080, &cpu_080),
        ]
        .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
            relative_path,
            bytes,
        });
        let case = OpforgeNativeCliParityCase {
            name,
            cpu_override: "68020",
            extra_assembly_defines: defines,
            source_override: Some(b""),
            command_template: Some(command),
            package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
            extra_guest_files: &guest_files,
            proof: OpforgeNativeCliProof::ExactArtifact {
                relative_path: "Work/build/selected.hunk",
                rust_oracle: &oracle,
            },
        };
        let run = profile_run(&workspace, &case, &bootstrap);
        assert_eq!(run.exit_code, Some(0));
        assert_eq!(run.verified_output.as_deref(), Some(oracle.as_slice()));
        previous = Some(oracle);
    }

    let guard = OpforgeNativeCliParityCase {
        name: "68080-rejects-68020",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(b""),
        command_template: Some("--version"),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &[],
        proof: OpforgeNativeCliProof::ExpectedFailureContaining(
            "This opForge build requires a 68080.",
        ),
    };
    let run = profile_run(&workspace, &guard, &optimized_image);
    assert_eq!(run.exit_code, Some(20));
}

pub(super) fn profile_run(
    workspace: &Path,
    case: &OpforgeNativeCliParityCase<'_>,
    bootstrap: &[u8],
) -> FsUaeSmokeRun {
    let outcome = run_prebuilt_compact_cli_case_from_env(workspace, case, bootstrap)
        .unwrap_or_else(|error| panic!("{}: {error}", case.name));
    let FsUaeSmokeOutcome::Completed { mut runs } = outcome else {
        panic!("{} requires actual native execution", case.name);
    };
    assert_eq!(runs.len(), 1);
    let run = runs.pop().unwrap();
    assert!(
        run.protocol_completed,
        "{}: missing fresh completion",
        case.name
    );
    run
}
