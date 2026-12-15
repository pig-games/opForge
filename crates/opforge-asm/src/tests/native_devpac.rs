// SPDX-License-Identifier: GPL-3.0-or-later
use super::native_source_cases::{self, Case};

fn cases() -> Vec<Case> {
    let probe = |name: &str, body: &str, include: &str, bytes: Option<&[u8]>| Case {
        name: format!("devpac-{name}"),
        cpu: "68020".into(),
        files: vec![
            (
                "entry.asm",
                format!(".syntax mot\n.module app\n.cpu 68020\n{body}\n.endmodule\n"),
            ),
            ("child.i", format!(".syntax mot\n{include}\n")),
            (
                "mot.i",
                include_str!("../../../../support/compat/mot.i").into(),
            ),
        ],
        expected: bytes.map(Vec::from),
    };
    let mut cases = vec![
        probe("child-lower", " INCLUDE \"child.i\"\n demo 7", "demo MACRO\n DC.B \\1\n ENDM", Some(&[7])),
        probe("upper-label", "DEMO MACRO\n\\1 EQU 42\n ENDM\n DEMO Field\n DC.B Field", "", Some(&[42])),
        probe("zero", "demo macro\n .byte 9\n endm\n demo", "", Some(&[9])),
        probe("scalar", "demo macro\n .byte \\1\n endm\n demo 7", "", Some(&[7])),
        probe("upper", "SHOW MACRO\n DC.B \\1\n ENDM\n SHOW 7", "", Some(&[7])),
        probe("text-label", "INTName dc.b 'intuition.library',0", "", Some(b"intuition.library\0")),
        probe("mixed-helper-case", " INCLUDE \"child.i\"\nSOFFSET SET 5\n aptr Field\n DC.B Field,SOFFSET", "APTR MACRO\n\\1 EQU 42\n ENDM", None),
        probe("plain", "emit macro\n dc.b \\1,\\2\n endm\n emit 7,8\n macro once\nmark:\n dc.b 9\n endm\n once\n .byte mark", "", Some(&[7,8,9,2])),
        probe("included", " INCLUDE \"child.i\"\nINTNAME dc.b 7\n INTNAME", "INTNAME MACRO\n dc.b 99\n ENDM", Some(&[7,99])),
        probe("caller", "emit MACRO\n DC.B \\1\n ENDM\n INCLUDE \"child.i\"", " emit 42\n emit 7", Some(&[42,7])),
        probe("guarded", " INCLUDE \"child.i\"\n INCLUDE \"child.i\"\nSOFFSET SET 5\n APTR Field\n DC.B Field,SOFFSET", " IFND MACROS_I\nMACROS_I SET 1\nAPTR MACRO\n\\1 EQU 42\n ENDM\n ENDC", Some(&[42,5])),
        probe("nested", " INCLUDE \"child.i\"\n UMASK X,FLAG,3\n UMASK Y,EVENT,5\n DC.B XB_FLAG,XF_FLAG,YB_EVENT,YF_EVENT", "UMASK MACRO\n PIECE \\1,\\2,B_,\\3\n\\@Temp SET 1<<\\3\n PIECE \\1,\\2,F_,\\@Temp\n ENDM\nPIECE MACRO\n\\1\\3\\2 EQU \\4\n ENDM", Some(&[3,8,5,32])),
    ];
    for (name, body) in [
        ("reserved-label", "EVEN dc.b 1"),
        ("paren", "demo MACRO\n DC.B 7\n ENDM\n demo (2)"),
        ("named-argument", "demo MACRO\n DC.B 7\n ENDM\n demo x=1"),
        ("named", "emit macro named\n endm"),
        ("wrong-case", "emit macro\n dc.b 7\n endm\n EMIT"),
        ("nested-definition", "emit macro\n more macro\n endm\n endm"),
        ("bad-unique", "emit macro\n dc.b \\@\n endm"),
        ("sigil", "emit macro\n dc.b \".1\"\n endm"),
        ("unclosed", "emit macro\n dc.b 1"),
        ("unmatched", " endm"),
        ("instruction", "move macro\n dc.b 1\n endm"),
    ] {
        cases.push(probe(name, body, "", None));
    }
    cases
}

#[test]
fn devpac_desktop() {
    for case in cases() {
        native_source_cases::checked_oracle_with_args(&case, &[]);
    }
}

#[test]
#[ignore = "requires FS-UAE"]
fn native_devpac_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    native_source_cases::run_source_language_batch(&root, &image, &cases(), 48);
}

#[test]
#[ignore = "use tools/check_apollodemo.py --fs-uae with the external sources, SDK and patched vasm"]
fn native_apollodemo_fs_uae() {
    let dir = std::path::PathBuf::from(std::env::var_os("OPFORGE_APOLLO_PROBES").unwrap());
    let read = |file: &str| std::fs::read_to_string(dir.join(file)).unwrap();
    let mut cases = Vec::new();
    let mut args = Vec::new();
    for (name, length) in [
        ("WaitVBL", 20),
        ("CPUDelay", 26),
        ("EndianSwap8", 54),
        ("TakeOver", 64),
        ("Fields", 30),
        ("Spellings", 312),
    ] {
        let expected = std::fs::read(dir.join(format!("{name}.bin"))).unwrap();
        assert_eq!(expected.len(), length);
        let mut files = vec![
            ("entry.asm", read(&format!("{name}.s"))),
            (
                "mot.i",
                include_str!("../../../../support/compat/mot.i").to_owned(),
            ),
        ];
        let mut flags = vec![
            "--cpu".to_owned(),
            "68080".into(),
            "--syntax".into(),
            "mot".into(),
        ];
        let alias = read(&format!("{name}.alias"));
        if !alias.is_empty() {
            flags.extend(["--syntax-alias".into(), alias]);
        }
        if name == "TakeOver" {
            files.push(("sdk/lvo/exec_lib.i", read("exec_lib.i")));
            files.push(("sdk/lvo/intuition_lib.i", read("intuition_lib.i")));
            flags.extend(["-I".into(), "Work:sdk".into()]);
        }
        args.push(flags);
        cases.push(Case {
            name: format!("apollo-{name}"),
            cpu: "68080".into(),
            files,
            expected: Some(expected),
        });
    }
    let flags: Vec<Vec<_>> = args
        .iter()
        .map(|row| row.iter().map(String::as_str).collect())
        .collect();
    let borrowed: Vec<_> = flags.iter().map(Vec::as_slice).collect();
    let (root, image) = native_source_cases::profile_guest_image();
    native_source_cases::run_with_args(&root, &image, &cases, &borrowed, &vec![None; cases.len()]);
    std::fs::write(dir.join("guest-complete"), b"ok\n").unwrap();
}

#[test]
#[ignore = "use tools/check_apollodemo.py --fs-uae with the external sources"]
fn apollo_object_fs_uae() {
    for name in ["WaitVBL", "CPUDelay", "EndianSwap8"] {
        check_guest_object(name, false);
    }
}

#[test]
#[ignore = "use tools/check_apollodemo.py --fs-uae with the external SDK"]
fn takeover_object_fs_uae() {
    check_guest_object("TakeOver", true);
}

#[test]
#[ignore = "use tools/check_apollodemo.py --fs-uae with the external SDK"]
fn sdk_equates_object_fs_uae() {
    check_guest_object("Equates", true);
}

fn check_guest_object(name: &str, with_headers: bool) {
    use super::*;
    let (root, image) = native_source_cases::profile_guest_image();
    let dir = std::path::PathBuf::from(std::env::var_os("OPFORGE_APOLLO_PROBES").unwrap());
    let asm = format!("Apollo{name}.s");
    let object = format!("Apollo{name}.o");
    let path = format!("Work/{object}");
    // Flat probes above exercise the individual aliases. Assemble the
    // unmodified project objects with the project-wide preset.
    let option = if name == "Equates" {
        ""
    } else {
        " --syntax-optimizations vasm-speed"
    };
    let mut headers = Vec::new();
    let search = if with_headers {
        for path in std::fs::read_to_string(dir.join("headers.txt"))
            .unwrap()
            .lines()
        {
            let bytes = std::fs::read(dir.join("sdk").join(path)).unwrap();
            headers.push((format!("sdk/{path}"), bytes));
        }
        " -I Work:sdk"
    } else {
        ""
    };
    let cmd =
        format!("Work:{asm} --cpu 68080 --syntax mot{option}{search} --hunk-object Work:{object}");
    let source = std::fs::read(dir.join(&asm)).unwrap();
    let expected = std::fs::read(dir.join(&object)).unwrap();
    let mut files = vec![
        OpforgeNativeCliGuestFile {
            relative_path: "mot.i",
            bytes: include_bytes!("../../../../support/compat/mot.i"),
        },
        OpforgeNativeCliGuestFile {
            relative_path: &asm,
            bytes: &source,
        },
    ];
    files.extend(
        headers
            .iter()
            .map(|(path, bytes)| OpforgeNativeCliGuestFile {
                relative_path: path,
                bytes,
            }),
    );
    let artifacts = [OpforgeNativeCliExpectedArtifact {
        relative_path: &path,
        rust_oracle: &expected,
    }];
    let case = OpforgeNativeCliParityCase {
        name,
        // The guest CLI runs on a 68020 and assembles for the 68080.
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(&source),
        command_template: Some(&cmd),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifacts(&artifacts),
    };
    let FsUaeSmokeOutcome::Completed { runs } =
        run_prebuilt_compact_cli_case_from_env(&root, &case, &image).unwrap()
    else {
        panic!("fresh guest required");
    };
    let [run] = runs.as_slice() else {
        panic!("one guest required");
    };
    assert!(
        run.success && run.protocol_completed,
        "{:?} {} {}",
        run.exit_code,
        run.stdout,
        run.stderr
    );
    let bytes = &run.captured_artifacts[std::path::Path::new(&path)];
    assert_eq!(bytes, &expected);
    std::fs::write(dir.join(format!("guest-{name}.o")), bytes).unwrap();
    eprintln!("Verified native {object} ({} bytes)", bytes.len());
}
