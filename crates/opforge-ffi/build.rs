// SPDX-License-Identifier: GPL-3.0-or-later

fn main() {
    println!("cargo:rerun-if-changed=build.rs");
    if std::env::var("CARGO_CFG_TARGET_OS").as_deref() == Ok("macos") {
        // A consumer must be able to move the library outside Cargo's build tree.
        println!("cargo:rustc-cdylib-link-arg=-Wl,-install_name,@rpath/libopforge.dylib");
    }
}
