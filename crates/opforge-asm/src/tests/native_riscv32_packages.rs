// SPDX-License-Identifier: GPL-3.0-or-later

use super::native_iterable_loops::{oracle, scratch};
use super::native_source_cases::{run_diagnostic_batch_with_packages, Case};
use super::OpforgeNativeCliGuestFile;
use crate::native_package_build::test_family_packages;
use std::{fs, path::Path};

#[test]
#[ignore = "requires OPFORGE_RV32_NATIVE_IMAGE and fresh FS-UAE completion"]
fn native_rv32im_package_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let image = fs::read(
        std::env::var_os("OPFORGE_RV32_NATIVE_IMAGE")
            .expect("set OPFORGE_RV32_NATIVE_IMAGE to the current native executable"),
    )
    .unwrap();
    let packages = test_family_packages(&["riscv32"]);
    let files = packages
        .iter()
        .map(|(name, bytes)| OpforgeNativeCliGuestFile {
            relative_path: name,
            bytes,
        })
        .collect::<Vec<_>>();
    let mut cases = Vec::new();
    let mut diagnostics = Vec::new();
    for (name, valid) in [
        ("rv32i_integer", true),
        ("rv32i_memory_control", true),
        ("rv32i_register_names", true),
        ("rv32m_integer", true),
        ("rv32i_negative", false),
        ("rv32m_negative", false),
    ] {
        let source =
            fs::read_to_string(root.join("examples/riscv32").join(format!("{name}.asm"))).unwrap();
        cases.push(case(name, source, valid));
        diagnostics.push(match name {
            "rv32i_negative" => Some((4, "expected offset(base-register) memory operand for lw")),
            "rv32m_negative" => Some((4, "unsupported RV32I mnemonic amoadd.w")),
            _ => None,
        });
    }
    cases.push(case(
        "signed-and-split-fields",
        ".cpu riscv32\n .org 0\n lui fp,-524288\n addi sp,sp,-2048\n addi sp,sp,2047\n srai a0,a1,31\n lw a0,(-2048,sp)\n lw a1,(sp)\n sw x31,(2047,sp)\n sw x31,(sp)\n beq fp,s0,-4096\n bgeu a1,a2,4094\n jal ra,-1048576\n jal zero,1048574\n jalr zero,(ra)\n beq a0,a1,later-4\nlater: ecall\n fence 0,15\n".into(),
        true,
    ));
    diagnostics.push(None);
    for (name, instruction, message) in [
        (
            "branch-odd",
            "beq a0,a1,3",
            Some("beq displacement 3 must be 2-byte aligned"),
        ),
        (
            "branch-too-far",
            "beq a0,a1,4096",
            Some("beq displacement 4096 out of range (-4096..4094)"),
        ),
        (
            "jump-odd",
            "jal ra,-3",
            Some("jal displacement -3 must be 2-byte aligned"),
        ),
        (
            "jump-too-far",
            "jal ra,1048576",
            Some("jal displacement 1048576 out of range (-1048576..1048574)"),
        ),
        (
            "invalid-offset",
            "sw a0,(-2049,sp)",
            Some("sw immediate -2049 out of range (-2048..2047)"),
        ),
        (
            "unsigned-immediate",
            "addi a0,a1,$ffffffff",
            Some("addi immediate 4294967295 out of range (-2048..2047)"),
        ),
        (
            "unsigned-offset",
            "sw a0,($fffffffc,sp)",
            Some("sw immediate 4294967292 out of range (-2048..2047)"),
        ),
        (
            "unsigned-branch",
            "beq a0,a1,$fffffffc",
            Some("beq displacement 4294967292 out of range (-4096..4094)"),
        ),
        (
            "unsigned-jump",
            "jal ra,$fffffffc",
            Some("jal displacement 4294967292 out of range (-1048576..1048574)"),
        ),
        (
            "wide-immediate",
            "addi a0,a1,$100000000",
            Some("addi immediate 4294967296 out of range (-2048..2047)"),
        ),
        (
            "signed-i32-boundary",
            "addi a0,a1,-2147483648",
            Some("addi immediate -2147483648 out of range (-2048..2047)"),
        ),
        (
            "scaled-memory-base",
            "lw a0,(4,sp*1)",
            Some("expected RV32I register for lw"),
        ),
        (
            "invalid-shift",
            "srai a0,a1,32",
            Some("srai shift amount 32 out of range (0..31)"),
        ),
        (
            "invalid-fence",
            "fence 16,0",
            Some("fence fence set 16 out of range (0..15)"),
        ),
        (
            "invalid-register",
            "mul x32,a0,a1",
            Some("invalid RV32I register x32 for mul"),
        ),
        (
            "invalid-register-precedence",
            "mul 1,x32,a0",
            Some("expected RV32I register for mul"),
        ),
        (
            "non-instruction-package-name",
            "len a0",
            Some("unsupported RV32I mnemonic len"),
        ),
        (
            "invalid-system-operand",
            "ecall 1",
            Some("ecall does not accept operands"),
        ),
        (
            "short-operand-list",
            "mul a0,a1",
            Some("mul requires 3 operands"),
        ),
    ] {
        cases.push(case(name, format!(".cpu rv32i\n {instruction}\n"), false));
        diagnostics.push(message.map(|message| (2, message)));
    }
    run_diagnostic_batch_with_packages(&root, &image, &cases, cases.len(), &files, &diagnostics);
}

fn case(name: &str, source: String, valid: bool) -> Case {
    let expected = valid.then(|| {
        let dir = scratch();
        oracle(&dir.0, &source).unwrap_or_else(|error| panic!("{name}: {error}"))
    });
    Case {
        name: name.into(),
        cpu: "rv32i".into(),
        files: vec![("entry.asm", source)],
        expected,
    }
}
