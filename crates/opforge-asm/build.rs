// SPDX-License-Identifier: GPL-3.0-or-later

use std::{env, fs, path::PathBuf};

fn main() {
    println!("cargo:rerun-if-changed=build.rs");
    if env::var_os("CARGO_FEATURE_VM_RUNTIME_OPASM_UNBUNDLED").is_some() {
        return;
    }
    let registry = families::BUILTIN_REGISTRY.instantiate();
    // Bundled assemblies include all registered targets, including those
    // excluded from the separately distributed export package.
    let bytes = vm::builder::build_hierarchy_package_from_registry(&registry)
        .expect("build bundled runtime package");
    let out = PathBuf::from(env::var_os("OUT_DIR").expect("Cargo output directory"));
    fs::write(out.join("builtin.opasm"), bytes).expect("write bundled runtime package");
}
