//! Synthetic package policy regressions; both executors receive the same selector edits.
use super::*;
use crate::native_runtime_package::inspect;
use opcore::{parser::Expr, tokenizer::Span};
use registry::family::AssemblerContext;
use types::symbol::SymbolTable;
use vm::{
    binary_source_package::{BinarySourcePackage, CandidateRecipe},
    execution_model::HierarchyExecutionModel,
};

struct GuardContext {
    symbols: SymbolTable,
    state: std::collections::HashMap<String, u32>,
    position: u32,
}
impl AssemblerContext for GuardContext {
    fn eval_expr(&self, expr: &Expr) -> Result<i64, String> {
        match expr {
            Expr::Number(value, _) => value
                .parse()
                .map_err(|_| "invalid numeric test operand".into()),
            Expr::Immediate(inner, _) => self.eval_expr(inner),
            _ => Err("unexpected test operand".into()),
        }
    }
    fn symbols(&self) -> &SymbolTable {
        &self.symbols
    }
    fn has_symbol(&self, _: &str) -> bool {
        false
    }
    fn symbol_is_finalized(&self, _: &str) -> Option<bool> {
        None
    }
    fn current_address(&self) -> u32 {
        self.position
    }
    fn pass(&self) -> u8 {
        2
    }
    fn cpu_state_flag(&self, key: &str) -> Option<u32> {
        self.state.get(key).copied()
    }
}

fn fixture(hard: bool, fallback: bool) -> (RuntimeModelCore, HierarchyExecutionModel) {
    let mut chunks =
        vm::builder::build_hierarchy_chunks_from_registry(&default_registry()).unwrap();
    let mut candidate = chunks
        .selectors
        .iter()
        .find(|row| {
            row.mnemonic.eq_ignore_ascii_case("MOVEQ")
                && row.shape_key == "immediate_register"
                && row.operand_plan.starts_with("semv.inputs.v1:")
        })
        .unwrap()
        .clone();
    chunks
        .selectors
        .retain(|row| !row.mnemonic.eq_ignore_ascii_case("MOVEQ"));
    let state = package::decode_state_program(
        chunks.state_programs[0].opcode_version,
        &chunks.state_programs[0].program,
    )
    .unwrap();
    let key = &state.keys[0].id;
    let mut guarded = candidate.clone();
    guarded.priority = 0;
    guarded.operand_plan = format!("state.require.v1:{key}=4294967295{};semv.reject.v1:encoding.moveq.immediate.range@reg0.class999",if hard { "?encoding.moveq.immediate.range" } else { "" });
    chunks.selectors.push(guarded);
    if fallback {
        candidate.priority = 1;
        chunks.selectors.push(candidate);
    }
    (
        RuntimeModelCore::from_chunks(chunks.clone()).unwrap(),
        HierarchyExecutionModel::from_chunks(chunks).unwrap(),
    )
}

fn reference(
    core: &RuntimeModelCore,
    model: &HierarchyExecutionModel,
) -> Result<Option<Vec<u8>>, String> {
    let resolved = core.resolve_pipeline("m68020", None).unwrap();
    let state = core
        .initial_unique_package_state(&resolved, "m68020")
        .unwrap()
        .unwrap();
    let context = GuardContext {
        symbols: SymbolTable::new(),
        state,
        position: 0,
    };
    let span = Span::default();
    model
        .encode_instruction_from_exprs(
            "m68020",
            None,
            "MOVEQ",
            &[
                Expr::Immediate(Box::new(Expr::Number("1".into(), span)), span),
                Expr::Register("D0".into(), span),
            ],
            &context,
        )
        .map_err(|e| e.to_string())
}

#[test]
fn compact_state_false_guard_policy_host_contract() {
    for (hard, fallback) in [(false, true), (true, true), (true, false)] {
        let (core, model) = fixture(hard, fallback);
        let resolved = core.resolve_pipeline("m68020", None).unwrap();
        let numeric = BinarySourcePackage::prepare(&core, &resolved).unwrap();
        let guarded = numeric
            .candidates
            .iter()
            .find(|row| numeric.names[row.mnemonic as usize] == "moveq" && row.state_guard != 0)
            .unwrap();
        assert!(matches!(
            guarded.recipe,
            CandidateRecipe::Unsupported { .. }
        ));
        let clause = &numeric.state.guards[guarded.state_guard as usize - 1].clauses[0];
        assert_eq!(clause.reject, hard);
        assert!(!clause
            .values
            .contains(&numeric.state.defaults[clause.key as usize]));
        let wire = prepare_package(&core, &resolved).unwrap();
        assert_eq!(&wire[..4], b"BS55");
        let long =
            |offset| u32::from_be_bytes(wire[offset..offset + 4].try_into().unwrap()) as usize;
        let word = |offset| u16::from_be_bytes(wire[offset..offset + 2].try_into().unwrap());
        let rows = (0..long(20))
            .map(|index| long(16) + index * crate::native_runtime_package::ROW)
            .filter(|row| word(*row) == guarded.mnemonic)
            .collect::<Vec<_>>();
        assert_eq!(rows.len(), if fallback { 2 } else { 1 });
        assert_eq!(
            word(inspect::detail(&wire, rows[0]).unwrap() + 20),
            guarded.state_guard,
            "guarded row must execute before fallback"
        );
        assert_eq!(
            wire[rows[0] + 5],
            6,
            "guarded unsupported recipe remains an explicit barrier"
        );
        if fallback {
            assert_eq!(word(inspect::detail(&wire, rows[1]).unwrap() + 20), 0);
            assert_ne!(
                wire[rows[1] + 5],
                6,
                "later fallback must remain executable"
            );
        }

        let outcome = reference(&core, &model);
        if fallback {
            assert_eq!(outcome.unwrap(), Some(vec![0x70, 1]));
        } else {
            assert!(
                outcome.is_err(),
                "diagnostic guard must reject before nested register mismatch"
            );
        }
    }
}

#[test]
fn compact_contextual_value_projection_host_contract() {
    use crate::native_runtime_package::{
        PROGRAM_BYTES, PROGRAM_LENGTH, PROGRAM_OFFSET, PROGRAM_VALUE,
    };

    for (state_context, expected) in [(false, 9), (true, 7)] {
        let mut chunks =
            vm::builder::build_hierarchy_chunks_from_registry(&default_registry()).unwrap();
        let state = package::decode_state_program(
            chunks.state_programs[0].opcode_version,
            &chunks.state_programs[0].program,
        )
        .unwrap();
        let key = &state.keys[0].id;
        let suffix = if state_context {
            format!("state={key}")
        } else {
            "pc".to_string()
        };
        let candidate = chunks
            .selectors
            .iter_mut()
            .find(|row| {
                row.mnemonic.eq_ignore_ascii_case("MOVEQ")
                    && row.shape_key == "immediate_register"
                    && row.operand_plan.starts_with("semv.inputs.v1:")
            })
            .unwrap();
        candidate.operand_plan =
            format!("semv.inputs.v1:enc.moveq@required_value_program:synthetic.context:expr0~{suffix},reg1.class0");
        chunks.value_programs.push(package::ValueProgramDescriptor {
            owner: candidate.owner.clone(),
            id: "synthetic.context".into(),
            opcode_version: package::VALUE_VM_OPCODE_VERSION_V1,
            program: package::compile_value_program(package::ValueProgramSource::Input(1), &[])
                .unwrap(),
        });

        let core = RuntimeModelCore::from_chunks(chunks.clone()).unwrap();
        let model = HierarchyExecutionModel::from_chunks(chunks).unwrap();
        let resolved = core.resolve_pipeline("m68020", None).unwrap();
        let context = GuardContext {
            symbols: SymbolTable::new(),
            state: [(key.clone(), 7)].into(),
            position: 9,
        };
        let span = Span::default();
        let encoded = model
            .encode_instruction_from_exprs(
                "m68020",
                None,
                "MOVEQ",
                &[
                    Expr::Immediate(Box::new(Expr::Number("1".into(), span)), span),
                    Expr::Register("D0".into(), span),
                ],
                &context,
            )
            .unwrap();
        assert_eq!(encoded, Some(vec![0x70, expected]));

        let wire = prepare_package(&core, &resolved).unwrap();
        let long =
            |offset| u32::from_be_bytes(wire[offset..offset + 4].try_into().unwrap()) as usize;
        let word = |offset| u16::from_be_bytes(wire[offset..offset + 2].try_into().unwrap());
        let rows = (0..long(36)).map(|index| long(32) + index * PROGRAM_BYTES);
        let program = rows
            .clone()
            .find(|&row| {
                word(row) == PROGRAM_VALUE && word(row + 2) == if state_context { 2 } else { 1 }
            })
            .unwrap();
        let payload = long(program + PROGRAM_OFFSET);
        let length = long(program + PROGRAM_LENGTH);
        assert_eq!(
            &wire[payload..payload + length],
            &[package::VALUE_VM_OP_PUSH_INPUT, 1, package::VALUE_VM_OP_END]
        );
        assert!(rows.into_iter().any(|row| word(row) == PROGRAM_VALUE
            && word(row + 2) == 0
            && long(row + PROGRAM_OFFSET) == payload
            && long(row + PROGRAM_LENGTH) == length));
    }
}

#[test]
#[ignore = "requires configured FS-UAE; synthetic same-package guard ordering and fallback policy"]
fn compact_state_false_guard_policy_fs_uae() {
    let mut failures = Vec::new();
    for (hard, fallback) in [(false, true), (true, true), (true, false)] {
        let result = std::panic::catch_unwind(|| {
            let (core, model) = fixture(hard, fallback);
            let expected = reference(&core, &model).ok().flatten();
            assert_eq!(expected.is_some(), fallback);
            let resolved = core.resolve_pipeline("m68020", None).unwrap();
            let package = prepare_package(&core, &resolved).unwrap();
            let result = crate::fs_uae_smoke::run_compact_cli_files_from_env(
                &workspace_root(),
                &package,
                &[(
                    "main.asm",
                    b".module app\n.cpu m68020\n moveq #1,d0\n.endmodule\n.end\n".as_slice(),
                )],
                &[],
                &[],
                expected.as_deref(),
                false,
            )
            .expect("fresh synthetic guard completion");
            let FsUaeSmokeOutcome::Completed { runs } = result else {
                panic!("native execution required")
            };
            assert_eq!(runs.len(), 1);
            assert!(runs[0].protocol_completed);
            assert_eq!(runs[0].success, fallback);
            assert_eq!(runs[0].exit_code, Some(if fallback { 0 } else { 20 }));
        });
        if result.is_err() {
            failures.push((hard, fallback));
        }
    }
    assert!(
        failures.is_empty(),
        "synthetic state guard cases failed: {failures:?}"
    );
}

fn actual_state_binding_source(root: &Path) -> String {
    let mut source = String::from(".module state_probe\n.cpu 68020\n.use opforge.assembler.layout.state as state\n.use opforge.packages.format as package\n.section code,kind=code\nentry .block\n");
    for function in [
        "validate",
        "reset",
        "find",
        "apply",
        "check",
        "read",
        "mayChange",
        "commitInstruction",
    ] {
        source.push_str(&format!(" bsr.w state.{function}\n"));
    }
    for (record, fields) in [
        (
            "Header",
            "Keys Directives Guards Actions Defaults DirectiveRows GuardRows ActionRows",
        ),
        ("Directive", "Head Shape Options Reserved Rows"),
        (
            "Option",
            "Names Rules ScalarAtoms Reserved NameRows RuleRows",
        ),
        (
            "Rule",
            "Names Flags RequiredKey Writes Minimum Maximum RequiredValue Payload",
        ),
        ("Write", "Key Source Value"),
        ("Guard", "Clauses Reserved Rows"),
        ("Clause", "Key Values Failure Reserved Rows"),
        (
            "Action",
            "Head Opcode Length Offset Mask Key Value RequiredKey Reserved RequiredValue",
        ),
    ] {
        for field in fields.split_ascii_whitespace() {
            source.push_str(&format!(" move.w state.{record}.{field}(a0),d0\n"));
        }
    }
    source.push_str(" move.l #package.Header.StatePlan,d0\n move.l #package.Header.StatePlanBytes,d0\n rts\n.bend\n.endsection\n.output \"state-binding.hunk\",format=hunk,sections=code,bss\n.endmodule\n");
    // Resolve each module's includes in its own directory before copying the
    // complete source to the Rust and AmigaOS single-file consumers.
    let native = root.join("native/motorola68000/amigaos");
    for name in [
        "packages/format.asm",
        "vm/prvm/abi.asm",
        "assembler/layout/state.asm",
    ] {
        let lines =
            expand_source_file(&native.join(name), &[], &[], 64).expect("expand state dependency");
        source.push_str(&lines.join("\n"));
        source.push('\n');
    }
    source.push_str(".end\n");
    source
}

struct BindingDir(PathBuf);

impl Drop for BindingDir {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn actual_state_binding_oracle(dir: &Path, source: &str) -> Vec<u8> {
    let input = dir.join("entry.asm");
    fs::write(&input, source).unwrap();
    let cli = Cli::parse_from(["opForge", input.to_str().unwrap(), "--cpu", "68020"]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.to_path_buf());
    run_with_validated_cli_with_context(&cli, &config)
        .expect("fresh Rust oracle for actual state/package modules");
    let oracle = fs::read(dir.join("state-binding.hunk")).unwrap();
    let allocation = hunk::allocation(&oracle).expect("valid state/package Hunk");
    assert_eq!(allocation.segments, 2);
    assert!(allocation.code > 0 && allocation.bss > 0);
    oracle
}

#[test]
fn compact_actual_state_package_binding_rust_oracle() {
    let dir = BindingDir(create_temp_dir("state-binding-oracle"));
    actual_state_binding_oracle(&dir.0, &actual_state_binding_source(&workspace_root()));
}

#[test]
#[ignore = "requires configured FS-UAE; actual BS55 state/package modules imported by a small Hunk consumer"]
fn compact_actual_state_package_binding_probe_fs_uae() {
    use crate::fs_uae_smoke::{
        opforge_self_host_package_digest, run_prebuilt_compact_cli_case_from_env,
        OpforgeNativeCliGuestFile, OpforgeNativeCliPackageMode, OpforgeNativeCliParityCase,
        OpforgeNativeCliProof,
    };
    let root = workspace_root();
    let dir = BindingDir(create_temp_dir("state-binding-probe"));
    let source = actual_state_binding_source(&root);
    let oracle = actual_state_binding_oracle(&dir.0, &source);
    let registry = engine::build_default_asm_registry();
    let build = crate::native_package_build::build_native_packages(
        &registry,
        &dir.0.join("native"),
        &root.join("native/motorola68000/amigaos/main.asm"),
        &crate::native_package_build::EmbedSelection::Targets(vec!["68020".into()]),
    )
    .unwrap();
    let image = crate::fs_uae_smoke::compact_cli_input::assemble_cli(&root, &build);
    let files = [OpforgeNativeCliGuestFile {
        relative_path: "entry.asm",
        bytes: source.as_bytes(),
    }];
    let case = OpforgeNativeCliParityCase {
        name: "actual-state-package-bindings",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(source.as_bytes()),
        command_template: Some("--cpu 68020 Work:entry.asm"),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &files,
        proof: OpforgeNativeCliProof::ExactArtifact {
            relative_path: "Work/state-binding.hunk",
            rust_oracle: &oracle,
        },
    };
    let result = run_prebuilt_compact_cli_case_from_env(&root, &case, &image)
        .expect("fresh actual state/package binding probe completion");
    let FsUaeSmokeOutcome::Completed { runs } = result else {
        panic!("native execution required")
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].protocol_completed);
    assert_eq!(runs[0].exit_code, Some(0));
    assert!(runs[0].success);
    eprintln!(
        "ACTUAL_STATE_PACKAGE_BINDING_PROBE source_bytes={} oracle_bytes={} native_seconds={:?} source_digest={} oracle_digest={}",
        source.len(),
        oracle.len(),
        runs[0].start_to_done_host_seconds,
        opforge_self_host_package_digest(source.as_bytes()),
        opforge_self_host_package_digest(&oracle)
    );
}
