// SPDX-License-Identifier: GPL-3.0-or-later
use std::{env, path::Path, process::Command};

pub fn run(command: &mut Command) {
    let output = command.output().expect("launch client/toolchain");
    assert!(
        output.status.success(),
        "{command:?}\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
}

pub fn compile(source: &Path, output: &Path, cpp: bool, library: &Path) {
    let target = env::var("TARGET").unwrap_or_else(|_| {
        let output = Command::new("rustc").arg("-vV").output().unwrap();
        String::from_utf8(output.stdout)
            .unwrap()
            .lines()
            .find_map(|line| line.strip_prefix("host: ").map(str::to_owned))
            .unwrap()
    });
    let compiler = cc::Build::new()
        .cargo_metadata(false)
        .target(&target)
        .host(&target)
        .opt_level(0)
        .debug(false)
        .cpp(cpp)
        .get_compiler();
    let mut command = compiler.to_command();
    let include = Path::new(env!("CARGO_MANIFEST_DIR"));
    if compiler.is_like_msvc() {
        command
            .arg("/nologo")
            .arg(if cpp { "/std:c++14" } else { "/std:c11" })
            .arg("/W4")
            .arg("/WX")
            .arg(format!("/I{}", include.display()))
            .arg(source)
            .arg(if library.with_extension("dll.lib").exists() {
                library.with_extension("dll.lib")
            } else {
                library.with_extension("lib")
            })
            .arg(format!("/Fe{}", output.display()));
    } else {
        command
            .args(["-Wall", "-Wextra", "-Werror"])
            .arg(if cpp { "-std=c++11" } else { "-std=c11" })
            .arg("-I")
            .arg(include)
            .arg(source)
            .arg(library)
            .arg(format!(
                "-Wl,-rpath,{}",
                library.parent().unwrap().display()
            ))
            .arg("-o")
            .arg(output);
    }
    command.current_dir(output.parent().unwrap());
    run(&mut command);
}
