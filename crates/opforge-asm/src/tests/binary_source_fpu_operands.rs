//! Package-owned call arguments and single-class masks use numeric operands.
use super::*;
use crate::fs_uae_smoke::native_source_cases::{self, Case};

const BODY: &str = " fsincos fp0,.pair(fp6,fp7)\n fmovem fp0/fp2,(a0)\n fmovem fp4/fp6,-(a1)\n fmovem (a0)+,fp1/fp3\n fmovem (a1)+,fp5/fp7\n fmovem fp0-fp7,(a2)\n fsincos fp0,.pair(fp6,fp7,42,fp0)\n fmovem.l fpcr/fpsr,(a3)\n fmovem.l (a4),fpcr/fpiar\n";

fn input(cpu: &str, body: &str) -> String {
    source(&format!(
        ".cpu {cpu}\n.fpu {}\n{body}",
        if cpu == "m68040" { "68040" } else { "68881" }
    ))
}

#[test]
fn compact_fpu_operand_rust_oracles() {
    let text = input("m68020", BODY);
    let bytes = oracle(&[("main.asm", &text)]).unwrap();
    assert_eq!(&bytes[..4], [0xf2, 0, 3, 0xb6]);
    assert_eq!(bytes.len(), 36);
    for body in [
        " fsincos fp0,.pair(fp6,d7)\n",
        " fsincos fp0,.pair(fp6)\n",
        " fmovem fp0/d2,(a0)\n",
        " fmovem fp7-fp0,(a0)\n",
    ] {
        assert!(
            oracle(&[("main.asm", &input("m68020", body))]).is_err(),
            "{body}"
        );
    }
}

// Canonical selection ignores unused call arguments while retaining their syntax.
#[test]
fn compact_fpu_unused_argument_rust_contract() {
    for extra in ["\"long\"", ".pair(fp1,fp2)", "missing"] {
        let text = input("m68020", &format!(" fsincos fp0,.pair(fp6,fp7,{extra})\n"));
        assert_eq!(oracle(&[("main.asm", &text)]).unwrap(), [0xf2, 0, 3, 0xb6]);
    }
}

fn call_projection_cases() -> Vec<Case> {
    let mut cases = vec![Case {
        name: "call-ordinary-fpu-controls".into(),
        cpu: "68020".into(),
        files: vec![("entry.asm", input("m68020", BODY))],
        expected: Some(oracle(&[("main.asm", &input("m68020", BODY))]).unwrap()),
    }];
    for (name, extra) in [
        ("string", "\"long\""),
        ("nested-call", ".pair(fp1,fp2)"),
        ("unresolved", "missing"),
        ("mixed", "42,fp0,\"long\",.pair(fp1,fp2),missing"),
        ("string-delimiters", "\"(,)[)]\""),
    ] {
        cases.push(Case {
            name: format!("call-unused-{name}"),
            cpu: "68020".into(),
            files: vec![(
                "entry.asm",
                input("m68020", &format!(" fsincos fp0,.pair(fp6,fp7,{extra})\n")),
            )],
            expected: Some(vec![0xf2, 0, 3, 0xb6]),
        });
    }
    for (name, body, expected) in [
        (
            "labeled-unused",
            "entry fsincos fp0,.pair(fp6,fp7,missing)\n",
            Some(vec![0xf2, 0, 3, 0xb6]),
        ),
        (
            "defined-unused",
            "unused .const 7\n fsincos fp0,.pair(fp6,fp7,unused)\n",
            Some(vec![0xf2, 0, 3, 0xb6]),
        ),
        (
            "ordinary-required",
            " fsincos fp0,.pair(fp6,fp7,missing)\n.long missing\n",
            None,
        ),
    ] {
        cases.push(Case {
            name: format!("call-{name}"),
            cpu: "68020".into(),
            files: vec![("entry.asm", input("m68020", body))],
            expected,
        });
    }
    cases.push(Case {
        name: "call-qualified-unused".into(),
        cpu: "68020".into(),
        files: vec![
            (
                "entry.asm",
                input(
                    "m68020",
                    ".use dep\n fsincos fp0,.pair(fp6,fp7,dep.missing)\n",
                ),
            ),
            (
                "dep.asm",
                ".module dep\n.pub\nvalue .const 7\n.endmodule\n".into(),
            ),
        ],
        expected: Some(vec![0xf2, 0, 3, 0xb6]),
    });
    for (name, body) in [
        ("wrong-class", "fsincos fp0,.pair(fp6,d7,missing)"),
        ("missing-selected", "fsincos fp0,.pair(fp6)"),
        ("selected-string", "fsincos fp0,.pair(\"long\",fp7)"),
        ("selected-call", "fsincos fp0,.pair(.pair(fp1,fp2),fp7)"),
        ("selected-unresolved", "fsincos fp0,.pair(missing,fp7)"),
        ("empty-extra", "fsincos fp0,.pair(fp6,fp7,,42)"),
        ("trailing-comma", "fsincos fp0,.pair(fp6,fp7,)"),
        ("incomplete-extra", "fsincos fp0,.pair(fp6,fp7,1+)"),
        (
            "mismatched-extra",
            "fsincos fp0,.pair(fp6,fp7,.pair(fp1,fp2])",
        ),
        ("mixed-mask", "fmovem fp0/d2,(a0)"),
        ("reversed-mask", "fmovem fp7-fp0,(a0)"),
    ] {
        cases.push(Case {
            name: format!("call-reject-{name}"),
            cpu: "68020".into(),
            files: vec![("entry.asm", input("m68020", &format!(" {body}\n")))],
            expected: None,
        });
    }
    cases
}

#[test]
fn compact_fpu_call_projection_rust_contract() {
    for case in call_projection_cases() {
        let files = case
            .files
            .iter()
            .map(|(name, text)| (*name, text.as_str()))
            .collect::<Vec<_>>();
        let actual = oracle(&files);
        match case.expected {
            Some(expected) => assert_eq!(actual.unwrap(), expected, "{}", case.name),
            None => assert!(actual.is_err(), "Rust accepted {}", case.name),
        }
    }
}

#[test]
#[ignore = "requires configured FS-UAE; unused call arguments and selected register constraints"]
fn compact_fpu_call_projection_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let image_path = std::env::var_os("OPFORGE_CALL_IMAGE")
        .expect("OPFORGE_CALL_IMAGE must name the prebuilt native CLI");
    let image = fs::read(image_path).unwrap();
    native_source_cases::run(&root, &image, &call_projection_cases());
}

#[test]
#[ignore = "requires configured FS-UAE; numeric FPU call and mask projections"]
fn compact_fpu_operands_fs_uae() {
    let text = input("m68020", BODY);
    let expected = oracle(&[("main.asm", &text)]).unwrap();
    compact_cli_cpu(
        &[("main.asm", &text)],
        &[],
        &[],
        Some(&expected),
        false,
        "m68020",
    );
}

#[test]
#[ignore = "requires configured FS-UAE; integrated FPU single-class masks"]
fn compact_fpu_integrated_masks_fs_uae() {
    let text = input("m68040", " fmovem fp0/fp2,(a0)\n fmovem (a0)+,fp1/fp3\n");
    let expected = oracle(&[("main.asm", &text)]).unwrap();
    compact_cli_cpu(
        &[("main.asm", &text)],
        &[],
        &[],
        Some(&expected),
        false,
        "m68040",
    );
}

#[test]
#[ignore = "requires configured FS-UAE; invalid call and register-mask forms"]
fn compact_fpu_operand_rejections_fs_uae() {
    for body in [
        " fsincos fp0,.pair(fp6,d7)\n",
        " fsincos fp0,.pair(fp6)\n",
        " fmovem fp0/d2,(a0)\n",
        " fmovem fp7-fp0,(a0)\n",
    ] {
        let text = input("m68020", body);
        assert!(oracle(&[("main.asm", &text)]).is_err(), "{body}");
        compact_cli_cpu(&[("main.asm", &text)], &[], &[], None, false, "m68020");
    }
}
