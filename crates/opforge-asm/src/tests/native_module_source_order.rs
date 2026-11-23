//! Configured publication order and actual-import reachability are distinct.
use super::native_iterable_loops::{oracle_with_module_roots, scratch};
use super::native_source_cases::{run_discovery_batch_command, Case};
use super::*;

fn entry_case(name: &str, body: &str, helper: &str, expected: Vec<u8>) -> Case {
    Case {
        name: format!("module-source-order-{name}"),
        cpu: "68020".into(),
        files: vec![
            (
                "entry.asm",
                format!(
                    ".module main\n.cpu 68020\n{body}.endmodule\n.module helper\n.cpu 68020\n{helper}.endmodule\n"
                ),
            ),
            ("library/.keep", String::new()),
        ],
        expected: Some(expected),
    }
}

fn cases() -> Vec<Case> {
    let late_enable = "enabled .var 0\nENABLE .macro\nmain.enabled .set 1\n.endmacro\n.ENABLE\n.if enabled\n.use helper\n.endif\n";
    vec![
        entry_case(
            "unconditional",
            ".use helper\n.byte $22\n",
            ".byte $11\n",
            vec![0x11, 0x22],
        ),
        entry_case(
            "direct-conditional",
            "enabled .var 0\nenabled .set 1\n.if enabled\n.use helper\n.endif\n.byte $22\n",
            ".byte $11\n",
            vec![0x11, 0x22],
        ),
        entry_case(
            "macro-conditional",
            &format!("{late_enable}.byte $22\n"),
            ".byte $11\n",
            vec![0x22, 0x11],
        ),
        // The late import suppresses unused whole blocks, while its live
        // reference retains kept and resolves its address in publication order.
        entry_case(
            "late-import-whole-blocks",
            &format!("{late_enable}.byte $22,helper.kept\n"),
            ".byte $11\n.pub\nunused .block\n.byte $33\n.bend\nkept .block\n.byte $44\n.bend\n",
            vec![0x22, 3, 0x11, 0x44],
        ),
        entry_case(
            "repeated-aliases",
            ".use helper as first\n.use helper as second\n.byte $22,first.VALUE,second.VALUE\n",
            ".pub\nVALUE .const 7\n.byte $11\n",
            vec![0x11, 0x22, 7, 7],
        ),
        // The empty module and helper share an emission start, while a real
        // imported block reference must still resolve through that boundary.
        Case {
            name: "module-source-order-empty-entry-boundary".into(),
            cpu: "68020".into(),
            files: vec![
                (
                    "entry.asm",
                    ".module main\n.cpu 68020\n.use empty\n.use helper\n.byte $22,helper.kept\n.endmodule\n.module empty\n.endmodule\n.module helper\n.cpu 68020\n.pub\nkept .block\n.byte $11\n.bend\n.endmodule\n".into(),
                ),
                ("library/.keep", String::new()),
            ],
            expected: Some(vec![0x11, 0x22, 0]),
        },
    ]
}

// The file-derived provider follows an empty explicit module and has two
// import aliases. Its graph binding must use the scope's source index.
fn implicit_dependency_input_case() -> Case {
    Case {
        name: "module-source-order-empty-and-file-derived".into(),
        cpu: "68020".into(),
        files: vec![
            (
                "entry.asm",
                ".cpu 68020\n.use empty\n.use dep as first\n.use dep as second\n.byte $22,first.VALUE,second.VALUE\n.end\n".into(),
            ),
            ("library/empty.asm", ".module empty\n.endmodule\n".into()),
            (
                "library/dep.asm",
                ".cpu 68020\n.pub\nVALUE .const 7\n.byte $11\n.end\n".into(),
            ),
        ],
        expected: Some(vec![0x11, 0x22, 7, 7]),
    }
}

fn implicit_dependency_input_controls() -> Vec<Case> {
    let exact = implicit_dependency_input_case();
    let entry = &exact.files[0].1;
    let empty = &exact.files[1].1;
    let dep = &exact.files[2].1;
    let dep_at_eof = dep.strip_suffix(".end\n").unwrap();
    let entry_at_eof = entry.strip_suffix(".end\n").unwrap();
    let variant = |name: &str, entry: &str, empty: &str, dep: &str| Case {
        name: format!("implicit-dependency-input-{name}"),
        cpu: exact.cpu.clone(),
        files: vec![
            ("entry.asm", entry.into()),
            ("library/empty.asm", empty.into()),
            ("library/dep.asm", dep.into()),
        ],
        expected: exact.expected.clone(),
    };
    let cases = vec![
        variant("dependency-eof", entry, empty, dep_at_eof),
        variant(
            "skip-empty-import",
            &entry.replace(".use empty\n", ""),
            empty,
            dep,
        ),
        variant(
            "single-alias",
            &entry
                .replace(".use dep as second\n", "")
                .replace("second.VALUE", "first.VALUE"),
            empty,
            dep,
        ),
        variant(
            "explicit-dependency",
            entry,
            empty,
            &format!(".module dep\n{dep_at_eof}.endmodule\n"),
        ),
        variant(
            "explicit-entry",
            &format!(".module entry\n{entry_at_eof}.endmodule\n"),
            empty,
            dep,
        ),
        variant("physical-empty", entry, "", dep),
    ];
    std::iter::once(exact).chain(cases).collect()
}

#[test]
#[ignore = "requires prebuilt compact CLI; file-derived source discovery in both module modes"]
fn native_implicit_dependency_input_fs_uae() {
    native_run(false, implicit_dependency_input_controls());
}

#[test]
fn module_source_order_live_rust_oracles() {
    for case in cases()
        .into_iter()
        .chain(implicit_dependency_input_controls())
    {
        let dir = scratch();
        for (relative, contents) in &case.files {
            let path = dir.0.join(relative);
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, contents).unwrap();
        }
        let actual = oracle_with_module_roots(&dir.0, &case.files[0].1, &["library"])
            .unwrap_or_else(|error| panic!("{}: {error}", case.name));
        assert_eq!(Some(actual), case.expected, "{}", case.name);
    }
}

#[test]
#[ignore = "requires prebuilt compact CLI; fresh default-capture private/reference ordering proof"]
fn native_module_source_order_default_capture_fs_uae() {
    native_run(false, cases());
}

#[test]
#[ignore = "requires prebuilt compact CLI; fresh explicit-disk private/reference ordering proof"]
fn native_module_source_order_explicit_disk_fs_uae() {
    native_run(true, cases());
}

fn native_run(explicit_disk: bool, cases: Vec<Case>) {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let image = fs::read(
        std::env::var_os("OPFORGE_MODULE_PIPELINE_IMAGE")
            .expect("set OPFORGE_MODULE_PIPELINE_IMAGE to the current compact CLI"),
    )
    .unwrap();
    let mut failures = Vec::new();
    for reference in [false, true] {
        let command = format!(
            "Work:entry.asm --bin Work:out.bin -M Work:library{}{}",
            if explicit_disk {
                " --capture-dir Work:"
            } else {
                ""
            },
            if reference {
                " --reference-modules"
            } else {
                ""
            },
        );
        // Omitting --capture-dir uses the CLI's build/scratch disk default;
        // neither command exercises the driver's null-directory resident path.
        eprintln!("MODULE_SOURCE_ORDER explicit_disk={explicit_disk} reference={reference}");
        if std::panic::catch_unwind(|| {
            run_discovery_batch_command(&root, &image, &cases, 3, &command);
        })
        .is_err()
        {
            failures.push(format!(
                "explicit_disk={explicit_disk} reference={reference}"
            ));
        }
    }
    assert!(
        failures.is_empty(),
        "source-order failures: {failures:?}; both execution policies were attempted"
    );
}
