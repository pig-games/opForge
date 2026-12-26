// SPDX-License-Identifier: GPL-3.0-or-later
//! Real, separately compiled consumers of the release-ffi shared library.
#[path = "common/release_ffi_support.rs"]
mod release_ffi_support;

use release_ffi_support::{build_release_ffi_cdylib, release_ffi_library_path, workspace_root};
use std::{
    env, fs,
    path::{Path, PathBuf},
    process::Command,
};

#[path = "common/client.rs"]
mod client;
use client::{compile, run};

#[test]
fn real_desktop_c_clients_match_cli_and_rust_facade() {
    build_release_ffi_cdylib(false);
    let library = release_ffi_library_path().canonicalize().unwrap();
    let crate_root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let root = env::temp_dir().join(format!(
        "opforge-desktop-clients-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    fs::create_dir_all(&root).unwrap();
    // Keep failed workspaces for diagnosis; successful runs remove their artifacts.
    let suffix = if cfg!(windows) { ".exe" } else { "" };
    if cfg!(windows) {
        fs::copy(&library, root.join("opforge.dll")).unwrap();
    }
    let client = root.join(format!("desktop-client{suffix}"));
    compile(
        &crate_root.join("tests/desktop_client.c"),
        &client,
        false,
        &library,
    );
    // Compile and execute the same consumer as C++ to exercise extern-C linkage.
    let cpp_source = root.join("header.cpp");
    fs::copy(crate_root.join("tests/desktop_client.c"), &cpp_source).unwrap();
    let cpp = root.join(format!("header-client{suffix}"));
    compile(&cpp_source, &cpp, true, &library);
    let cli = env::var_os("OPFORGE_DESKTOP_CLI_PATH")
        .map(PathBuf::from)
        .unwrap_or_else(|| {
            run(Command::new("cargo").current_dir(workspace_root()).args([
                "build",
                "-p",
                "cli",
                "--bin",
                "opforge",
                "--release",
                "--locked",
            ]));
            workspace_root()
                .join("target/release")
                .join(format!("opforge{suffix}"))
        });
    for (fixture, mode) in [
        ("absolute.s", "absolute"),
        ("absolute.s", "executable"),
        ("callable.s", "object"),
    ] {
        let object = mode == "object";
        let executable = mode == "executable";
        let source = root.join(fixture);
        fs::copy(
            crate_root.join("tests/fixtures/desktop").join(fixture),
            &source,
        )
        .unwrap();
        let c_out = root.join(format!("{fixture}-{mode}-c"));
        let cpp_out = root.join(format!("{fixture}-{mode}-cpp"));
        let cli_out = root.join(format!("{fixture}-{mode}-cli"));
        let rust_out = root.join(format!("{fixture}-{mode}-rust"));
        for dir in [&c_out, &cpp_out, &cli_out, &rust_out] {
            fs::create_dir_all(dir).unwrap();
        }
        for (exe, dir) in [(&client, &c_out), (&cpp, &cpp_out)] {
            run(Command::new(exe).args([
                source.as_os_str(),
                dir.as_os_str(),
                std::ffi::OsStr::new(mode),
            ]));
        }
        let mut command = Command::new(&cli);
        command
            .current_dir(&cli_out)
            .args(["--no-env", "--cpu", "68080", "--syntax", "mot"])
            .arg(&source)
            .arg("-o")
            .arg(cli_out.join(source.file_stem().unwrap()));
        if !object {
            command.args(["--syntax-alias", "SHORT_BEQ=BEQ"]);
        }
        if object {
            command.args(["--hunk-object", "out.o"]);
        } else if executable {
            command.args(["--hunk", "out.hunk"]);
        } else {
            command.args(["-b", "out.bin", "--srec", "out.srec"]);
        }
        run(&mut command);
        let aliases = vec!["SHORT_BEQ=BEQ".to_owned()];
        let bins = vec![api::asm::BinOutputSpec {
            name: Some("out.bin".into()),
            range: None,
        }];
        let mut options = api::AssembleOptions::default();
        options.cpu_override = Some("68080");
        options.syntax = api::SourceSyntax::Mot;
        options.out_dir = Some(&rust_out);
        if object {
            options.default_outputs = false;
            options.hunk_object_name_override = Some("out.o");
        } else if executable {
            options.syntax_aliases = &aliases;
            options.hunk_name_override = Some("out.hunk");
        } else {
            options.syntax_aliases = &aliases;
            options.bin_specs = &bins;
            options.srec_name_override = Some("out.srec");
        }
        api::assemble(&source, options).expect("Rust facade assembly");
        let names = if object {
            vec!["out.o"]
        } else if executable {
            vec!["out.hunk"]
        } else {
            vec!["out.bin", "out.srec"]
        };
        for name in names {
            let expected = fs::read(c_out.join(name)).unwrap();
            for dir in [&cpp_out, &cli_out, &rust_out] {
                assert_eq!(
                    expected,
                    fs::read(dir.join(name)).unwrap(),
                    "{fixture}: {name} differs in {}",
                    dir.display()
                );
            }
        }
        if !object && !executable {
            assert_eq!(
                fs::read(c_out.join("out.bin")).unwrap(),
                [0x67, 0xfe, 0x70, 42, 0x4e, 0x75]
            );
        } else if executable {
            let bytes = fs::read(c_out.join("out.hunk")).unwrap();
            assert!(bytes.starts_with(&1011u32.to_be_bytes()));
            assert!(bytes
                .windows(6)
                .any(|p| p == [0x67, 0xfe, 0x70, 42, 0x4e, 0x75]));
        } else if object {
            let bytes = fs::read(c_out.join("out.o")).unwrap();
            assert!(bytes.starts_with(&999u32.to_be_bytes()));
            for name in [b"_Answer".as_slice(), b"_External".as_slice()] {
                assert!(bytes.windows(name.len()).any(|part| part == name));
            }
            // Two internal absolute relocations (LEA local at offset 8 and
            // DC.L _Answer at 14), one external REF32 at offset 2, and an
            // exact case-sensitive DEF for the Apollo C symbol _Answer.
            let records: [u32; 19] = [
                1004, 2, 0, 8, 14, 0, 1007, 0x81000003, 0x5f457874, 0x65726e61, 0x6c000000, 1, 2,
                0x01000002, 0x5f416e73, 0x77657200, 0, 0, 1010,
            ];
            let expected_records: Vec<u8> =
                records.into_iter().flat_map(u32::to_be_bytes).collect();
            assert!(bytes.ends_with(&expected_records));
            let gcc = env::var_os("OPFORGE_APOLLO_GCC")
                .map(PathBuf::from)
                .or_else(|| {
                    env::var_os("HOME")
                        .map(PathBuf::from)
                        .map(|p| {
                            p.join("ApolloCrossDev/Compilers/GCC-6.50-Dev/bin/m68k-amigaos-gcc")
                        })
                        .filter(|p| p.is_file())
                });
            if let Some(gcc) = gcc {
                run(Command::new(&gcc)
                    .args(["-nostdlib", "-nostartfiles", "-Wl,-e,_main"])
                    .arg(crate_root.join("tests/fixtures/desktop/caller.c"))
                    .arg(c_out.join("out.o"))
                    .arg("-o")
                    .arg(root.join("apollo-caller")));
                assert!(fs::read(root.join("apollo-caller"))
                    .unwrap()
                    .starts_with(&1011u32.to_be_bytes()));
                eprintln!("Verified freestanding 68k link with {}", gcc.display());
            } else {
                eprintln!("Apollo GCC unavailable: optional Amiga link skipped");
            }
        }
    }
    for (name, source) in [
        ("host-io", "tests/host_io.c"),
        ("embed", "examples/embed.c"),
    ] {
        let executable = root.join(format!("{name}{suffix}"));
        compile(&crate_root.join(source), &executable, false, &library);
        run(Command::new(executable).current_dir(&root));
    }
    fs::remove_dir_all(&root).unwrap();
}
