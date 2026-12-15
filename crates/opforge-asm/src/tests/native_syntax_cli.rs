// SPDX-License-Identifier: GPL-3.0-or-later
//! Physical-file defaults and template definition sites under explicit CLI syntax.
use super::native_source_cases::{self, Case};
use super::*;

const MOT: &str = include_str!("../../../../support/compat/mot.i");

struct Probe {
    case: Case,
    args: [&'static str; 2],
    diagnostic: Option<(u32, &'static str)>,
}

fn probe(
    name: &str,
    profile: &'static str,
    entry: &str,
    child: &str,
    expected: Option<&[u8]>,
) -> Probe {
    Probe {
        case: Case {
            name: format!("syntax-{name}"),
            cpu: "68020".into(),
            files: vec![
                ("entry.asm", entry.into()),
                ("child.i", child.into()),
                ("leaf.i", " .byte $23\n".into()),
                ("mot.i", MOT.into()),
            ],
            expected: expected.map(Vec::from),
        },
        args: ["--syntax", profile],
        diagnostic: None,
    }
}

fn probes() -> Vec<Probe> {
    let marked = "; header\r\n\r\n .SYNTAX opforge ; local\r\n.module app\n.cpu 68020\n .include \"child.i\"\n .byte 7\n.endmodule\n";
    let legacy = ".syntax mot\n.module app\n.cpu 68020\n INCLUDE \"child.i\"\n INCLUDE \"leaf.i\"\n.endmodule\n";
    let unmarked = " INCLUDE \"leaf.i\"\n";
    let caller = ".module app\n.cpu 68020\n .include \"child.i\"\n .EMIT\n.endmodule\n";
    let mut cases = vec![
        probe(
            "mot",
            "mot",
            ".cpu 68020\n* banner\n DCB.B 3,$42\n EVEN\n",
            "",
            Some(&[66, 66, 66, 0]),
        ),
        probe(
            "opforge",
            "opforge",
            ".cpu 68020\n .byte 42\n",
            "",
            Some(&[42]),
        ),
        probe("unmarked-mot", "mot", marked, unmarked, Some(&[0x23, 7])),
        probe("unmarked-opforge", "opforge", legacy, unmarked, None),
        probe(
            "restore-mot",
            "opforge",
            legacy,
            ".syntax opforge\n .byte 4\n",
            Some(&[4, 0x23]),
        ),
        probe(
            "restore-opforge",
            "mot",
            &marked.replace(" .byte 7", unmarked),
            unmarked,
            None,
        ),
        probe(
            "macro-mot",
            "opforge",
            caller,
            ".syntax mot\nEMIT .macro\n INCLUDE \"leaf.i\"\n.endmacro\n",
            Some(&[0x23]),
        ),
        probe(
            "macro-opforge",
            "mot",
            caller,
            ".syntax opforge\nEMIT .macro\n INCLUDE \"leaf.i\"\n.endmacro\n",
            None,
        ),
    ];
    for (name, header, message) in [
        (
            "invalid",
            "; header\n.syntax other",
            "invalid .syntax declaration, expected mot or opforge",
        ),
        (
            "duplicate",
            ".syntax opforge\n.syntax opforge",
            "duplicate .syntax declaration",
        ),
        (
            "late",
            ".cpu 68020\n.syntax opforge",
            "late .syntax declaration, expected file header",
        ),
    ] {
        let mut bad = probe(
            name,
            "mot",
            &format!("{header}\n.cpu 68020\n .byte 42\n"),
            "",
            None,
        );
        bad.diagnostic = Some((2, message));
        cases.push(bad);
    }
    cases
}

fn guest(probes: Vec<Probe>) {
    let (root, image) = native_source_cases::profile_guest_image();
    let diagnostics = probes.iter().map(|p| p.diagnostic).collect::<Vec<_>>();
    let (cases, args): (Vec<_>, Vec<_>) = probes.into_iter().map(|p| (p.case, p.args)).unzip();
    let refs = args.iter().map(|arg| arg.as_slice()).collect::<Vec<_>>();
    native_source_cases::run_with_args(&root, &image, &cases, &refs, &diagnostics);
}

#[test]
fn syntax_cli_desktop() {
    warm_oracle();
    for probe in probes() {
        native_source_cases::checked_oracle_with_args(&probe.case, &probe.args);
    }
}

#[test]
#[ignore = "requires FS-UAE"]
fn syntax_cli_fs_uae() {
    guest(probes());
}

// Only the imported object has profile-sensitive input. The root, module graph,
// source bytes, output, target and cache directory stay fixed across all runs.
const ENTRY: &str = ".module main\n.cpu 68020\n.use row\n .byte row.VALUE\n.endmodule\n";
const ROW: &str = ".module row\n.cpu 68020\n* banner\n.pub\nVALUE .const $42\n.endmodule\n";

fn warm_oracle() -> Vec<u8> {
    let mut case = Case {
        name: "warm-syntax".into(),
        cpu: "68020".into(),
        files: vec![("entry.asm", ENTRY.into()), ("row.asm", ROW.into())],
        expected: Some(vec![0x42]),
    };
    let bytes = native_source_cases::checked_oracle_with_args(&case, &["--syntax", "mot"]).unwrap();
    native_source_cases::checked_oracle_with_args(
        &case,
        &["--syntax", "mot", "--syntax-alias", "SHORT_BEQ=BEQ"],
    );
    native_source_cases::checked_oracle_with_args(
        &case,
        &["--syntax", "mot", "--syntax-optimizations", "vasm-speed"],
    );
    case.expected = None;
    native_source_cases::checked_oracle_with_args(&case, &["--syntax", "opforge"]);
    bytes
}

#[test]
#[ignore = "requires FS-UAE"]
fn syntax_cli_warm_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    let bytes = warm_oracle();
    let files = [
        ("entry.asm", ENTRY.as_bytes()),
        ("row.asm", ROW.as_bytes()),
        ("scratch/.keep", b""),
    ]
    .map(|(relative_path, bytes)| OpforgeNativeCliGuestFile {
        relative_path,
        bytes,
    });
    let args = "Work:entry.asm --bin Work:out.bin --incremental-dir Work:cache --capture-dir Work:scratch --syntax";
    let command = format!(
        r#"{args} mot >Work:cold.txt
Echo $RC >Work:cold.rc
C:Copy Work:out.bin Work:cold.bin
C:Delete Work:out.bin QUIET
Work:build/opforge {args} mot >Work:warm.txt
Echo $RC >Work:warm.rc
C:Copy Work:out.bin Work:warm.bin
C:Delete Work:out.bin QUIET
Work:build/opforge {args} mot --syntax-alias SHORT_BEQ=BEQ >Work:alias.txt
Echo $RC >Work:alias.rc
C:Copy Work:out.bin Work:alias.bin
C:Delete Work:out.bin QUIET
Work:build/opforge {args} mot --syntax-optimizations vasm-speed >Work:preset.txt
Echo $RC >Work:preset.rc
C:Copy Work:out.bin Work:preset.bin
C:Delete Work:out.bin QUIET
Work:build/opforge {args} mot --syntax-alias SHORT_BEQ=BEQ --syntax-alias SHORT_BCS=BCS --syntax-alias RESTORE_A=MOVEM.L --syntax-alias WORD_FMUL=FMUL.S >Work:equivalent.txt
Echo $RC >Work:equivalent.rc
C:Copy Work:out.bin Work:equivalent.bin
C:Delete Work:out.bin QUIET
Work:build/opforge {args} mot >Work:restored.txt
Echo $RC >Work:restored.rc
C:Copy Work:out.bin Work:restored.bin
C:Delete Work:out.bin QUIET
Work:build/opforge {args} mot --syntax-alias SHORT_BEQ=BEQ --syntax-optimizations vasm-speed >Work:mix.txt
Echo $RC >Work:mix.rc
Work:build/opforge {args} mot --syntax-optimizations vasm-speed --syntax-alias SHORT_BEQ=BEQ >Work:reverse.txt
Echo $RC >Work:reverse.rc
Work:build/opforge {args} mot --syntax-optimizations vasm-speed --syntax-optimizations vasm-speed >Work:duplicate.txt
Echo $RC >Work:duplicate.rc
Work:build/opforge {args} opforge >Work:changed.txt
Echo $RC >Work:changed.rc
If EXISTS Work:out.bin
Echo present >Work:changed-output.txt
Else
Echo absent >Work:changed-output.txt
EndIf
C:Type Work:changed.txt"#
    );
    let expected = [
        ("Work/cold.rc", b"0\n".as_slice()),
        ("Work/warm.rc", b"0\n"),
        ("Work/changed.rc", b"20\n"),
        ("Work/cold.bin", &bytes),
        ("Work/warm.bin", &bytes),
        ("Work/alias.rc", b"0\n"),
        ("Work/alias.bin", &bytes),
        ("Work/preset.rc", b"0\n"),
        ("Work/preset.bin", &bytes),
        ("Work/equivalent.rc", b"0\n"),
        ("Work/equivalent.bin", &bytes),
        ("Work/mix.rc", b"20\n"),
        ("Work/reverse.rc", b"20\n"),
        ("Work/duplicate.rc", b"20\n"),
        ("Work/restored.rc", b"0\n"),
        ("Work/restored.bin", &bytes),
        ("Work/changed-output.txt", b"absent\n"),
    ]
    .map(
        |(relative_path, rust_oracle)| OpforgeNativeCliExpectedArtifact {
            relative_path,
            rust_oracle,
        },
    );
    let case = OpforgeNativeCliParityCase {
        name: "warm-syntax",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(ENTRY.as_bytes()),
        command_template: Some(&command),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifacts(&expected),
    };
    let FsUaeSmokeOutcome::Completed { runs } =
        run_prebuilt_compact_cli_case_from_env(&root, &case, &image).unwrap()
    else {
        panic!("fresh guest required");
    };
    let [run] = runs.as_slice() else {
        panic!("expected one fresh guest run");
    };
    assert!(run.success && run.protocol_completed);
    let counters = |path: &str| {
        super::native_incremental::counters(
            std::str::from_utf8(&run.captured_artifacts[Path::new(path)]).unwrap(),
        )
    };
    assert_eq!(counters("Work/cold.txt"), (0, 1));
    assert_eq!(counters("Work/warm.txt"), (1, 0));
    assert_eq!(counters("Work/alias.txt"), (0, 1));
    assert_eq!(counters("Work/preset.txt"), (0, 1));
    assert_eq!(counters("Work/equivalent.txt"), (1, 0));
    assert_eq!(counters("Work/restored.txt"), (0, 1));
    assert_eq!(counters("Work/changed.txt").0, 0);
    assert!(run.stdout.contains("row.asm"), "{}", run.stdout);
    assert!(!run
        .captured_artifacts
        .contains_key(Path::new("Work/out.bin")));
}
