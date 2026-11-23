<!-- workflow-provenance: skill=opforge-plan-authoring; entrypoint=run_plan_workflow.sh -->
# opForge RISC-V 32-bit Family and VM Package Plan v0.2

## Metadata

- Source: User request on 2026-08-01 to add 32-bit RISC-V support following previous CPU/family implementations, first as a complete hardcoded Rust module and then as generated VM bytecode packages, without leaking RISC-V behavior into generic platform code; amended on 2026-08-01 to complete the RV32M profile before package-generation work.
- Mode: implementation
- Owner: implementation agent
- AGENTS binding: The active worktree `AGENTS.md` rules remain binding during execution.

## Goal

Add a complete, usable RV32IM assembler family to opForge in two ordered phases:

1. establish a complete hardcoded Rust implementation that is the executable compatibility authority; then
2. generate and execute equivalent VM bytecode packages from family-owned RISC-V descriptors.

The initial supported profile is the unprivileged RV32I base ISA plus the standard RV32M integer multiply/divide extension. It includes base integer, control-transfer, load/store, `FENCE`, `ECALL`, `EBREAK`, `MUL`, `MULH`, `MULHSU`, `MULHU`, `DIV`, `DIVU`, `REM`, and `REMU` instructions. The scope is deliberately limited to 32-bit instruction words and RV32IM encodings. It excludes extension sets (`A`, `F`, `D`, `C`, `V`, `B`, `Zicsr`, `Zifencei`, and vendor extensions), privileged instructions, relocations/object formats, link relaxation, compressed instruction decoding, and assembler pseudo-instructions until separately planned.

"Complete hardcoded Rust implementation" means the family accepts the declared RV32IM source grammar, validates registers and operand forms, evaluates expressions through existing assembler facilities, diagnoses invalid input, and emits the correct little-endian four-byte instruction for every in-scope instruction. It is not acceptable to claim this phase complete from a partial instruction table or package-only behavior.

"Generated VM package support" means the runtime package built from the live registry contains RISC-V family/CPU/dialect metadata, tokenizer/parser contracts, forms/registers, selector descriptors, and executable VM programs that produce the same bytes and diagnostics as the hardcoded authority for the declared RV32IM corpus. The generated package must be produced from the same family-owned descriptors as the hardcoded implementation; no hand-maintained RISC-V package artifact is an authority.

## Constraints

- Keep all RISC-V-specific knowledge out of generic platform code. This includes mnemonics, aliases, register names/numbers, operand grammar, immediate ranges/alignment, field positions, opcode/funct values, byte order, extension names, and diagnostics tied to RISC-V source syntax.
- Put RISC-V-specific code and data under `crates/opforge-families/src/riscv32/` (or an equivalent family-local directory). The family module owns its tables, parser, selector data, hardcoded encoder, and package contribution.
- Any necessary changes to `registry`, `opforge-vm`, `opforge-package`, `opforge-engine`, `opforge-asm`, or `opforge-cli` must be ISA-neutral: generic registration, descriptor transport, field-layout execution, package serialization, or test harness capability only. Such code must not branch on `riscv32`, or import RISC-V tables/types.
- Do not add a RISC-V `match` arm, RISC-V table import, or RISC-V operand parsing branch to `crates/opforge-vm/src/builder.rs`, VM runtime code, engine routing, CLI routing, or package codec code. The family contribution interface must carry all family-specific descriptors into the existing generic package pipeline.
- Use one canonical family identifier, one canonical CPU identifier, and one canonical dialect identifier chosen in Item 1. CPU-name aliases and standard ABI register aliases are family-owned data and must be tested as aliases, not duplicated generic parser rules.
- The hardcoded implementation remains the authority until Item 10 passes. A missing, malformed, or incomplete RISC-V VM package must fail with an ordinary VM/package diagnostic; it must not silently fall back to the hardcoded RISC-V encoder in VM execution mode.
- Preserve existing CPU/family behavior. Do not refactor unrelated families to adopt the new contribution interface unless a minimal, behavior-preserving compatibility adapter is required to keep the existing generic package builder working.
- Each work item is one commit-sized vertical slice. Complete its focused tests, full Rust quality gate, plan-compliance review, checkbox update, and one focused commit before starting the next item.

## Current Baseline

The repository currently registers CPU families through `crates/opforge-families/src/lib.rs` and builds the default registry in `crates/opforge-engine/src/lib.rs`. `opforge-vm` builds hierarchy packages from that registry, and `opforge-cli` exposes the default artifact build through `build_vm_package`. Existing Intel 8080/Z80 and MOS 6502 implementations show the family/module/table/handler pattern, while the completed MOS 6502 VM-backed migration establishes the intended boundary: package/model data and generic VM machinery, not target-specific behavior in generic runtime paths.

The current `opforge-vm/src/builder.rs` includes family-specific construction logic for pre-existing families. This plan does not extend that pattern for RISC-V. The RISC-V work must first establish a family-owned contribution and then make generic package construction consume contributions without knowing which ISA supplied them.

## Package port status

The registered family contributes RV32IM selectors, register encodings, and
instruction programs through the existing registry interfaces. The Rust
encoder and package generator share the instruction table's fixed fields.
The generic Value VM provides bit extraction and alignment checks for the
split immediate fields. Both the portable `.opasm` and native `.opn` builders
export RISC-V as `riscv32/rv32i` with the family common file.

The VM-only CLI covers the public byte references and uses family-owned
diagnostic templates for invalid operand forms, registers, mnemonic spellings,
immediate ranges, and displacement alignment. The compact native package
retains those templates with its runtime data. Preparation saves an original
token only when a diagnostic needs its spelling, and the native driver looks
it up at the failing prepared record. The native package corpus checks exact
instruction messages, source lines, and exit 20 for rejected inputs, alongside
the live Rust byte oracle for accepted inputs.

## Version Impact

- Affected component(s): `opforge-families` RISC-V family, registry/engine registration, generic package-contribution transport if needed, package generation, VM execution, CLI package build, examples, and focused tests.
- Impact class: minor
- Owned contract: RV32IM assembly is available through the normal CPU selection and emits the canonical little-endian RV32IM instruction bytes; generated VM packages reproduce the same in-scope behavior without RISC-V-specific generic platform code.
- Rationale: RISC-V support must include the standard integer multiply/divide profile before it is made package-driven, and its implementation must preserve opForge's package architecture for future CPU families.

## Work Items

- [x] Item 1: establish the family boundary and register the hardcoded RV32I module
  - Source requirement or finding IDs: User request; existing family-stack patterns in `crates/opforge-families/src/lib.rs`; default registry assembly in `crates/opforge-engine/src/lib.rs`.
  - Expected files: `crates/opforge-families/src/lib.rs`, `crates/opforge-families/src/riscv32/mod.rs`, `crates/opforge-families/src/riscv32/module.rs`, `crates/opforge-engine/src/lib.rs`, and focused family/engine registration tests.
  - Full quality gates: focused family registration and CPU-alias tests; `scripts/workflow/run_rust_quality_gate.sh`.
  - Plan-compliance review evidence: `plan-compliance-reviewer` returns `PASS` for a slice limited to RISC-V-family registration and empty-but-explicit implementation boundaries; no generic RISC-V encoding logic is added.
  - Commit outcome: the default registry resolves the documented RV32I CPU name and aliases, exposes exactly one RISC-V family/canonical dialect, and records the family-local ownership structure.
  - Definition of done: all names and alias decisions are family-local constants/data; the registration test proves existing family stacks remain available; generic crates contain no RISC-V mnemonic, register, encoding, or operand-form data.

- [x] Item 2: define the RV32I register and operand grammar
  - Source requirement or finding IDs: User request that the first phase is a hardcoded Rust module; RV32I scope defined in this plan.
  - Expected files: `crates/opforge-families/src/riscv32/table.rs`, `crates/opforge-families/src/riscv32/operand.rs`, and `crates/opforge-families/src/riscv32/tests.rs`.
  - Full quality gates: focused register-alias and operand-parser tests; `scripts/workflow/run_rust_quality_gate.sh`.
  - Plan-compliance review evidence: `plan-compliance-reviewer` returns `PASS` for an RV32I-family-only grammar slice with no encoder or VM-package behavior.
  - Commit outcome: family-local data defines canonical and ABI register spellings, operand shapes, and an exhaustive RV32I instruction descriptor table.
  - Definition of done: register names/numbers, source forms, and instruction metadata exist only in the RISC-V family directory; tests reject unknown register spellings and malformed operand shapes.

- [x] Item 3: encode hardcoded RV32I arithmetic, logical, and upper-immediate instructions
  - Source requirement or finding IDs: Item 2 instruction descriptors; user requirement for a complete hardcoded Rust authority before VM work.
  - Expected files: `crates/opforge-families/src/riscv32/handler.rs`, `crates/opforge-families/src/riscv32/table.rs`, and `crates/opforge-families/src/riscv32/tests.rs`.
  - Full quality gates: focused byte-exact tests for U-type, register-immediate, and register-register instruction forms including shift-immediate boundaries; `scripts/workflow/run_rust_quality_gate.sh`.
  - Plan-compliance review evidence: `plan-compliance-reviewer` returns `PASS` for a family-local integer encoding slice with no load/store/control-transfer behavior.
  - Commit outcome: the hardcoded handler emits little-endian RV32I bytes for the declared arithmetic, logical, and upper-immediate instruction forms.
  - Definition of done: field locations, signedness, and immediate validation remain family-local; failed range checks report family-owned diagnostics through existing generic diagnostic transport.

- [x] Item 4: complete hardcoded RV32I memory, control-transfer, fence, and system encoding
  - Source requirement or finding IDs: Items 2 and 3; remaining RV32I scope in this plan.
  - Expected files: `crates/opforge-families/src/riscv32/handler.rs`, `crates/opforge-families/src/riscv32/table.rs`, and `crates/opforge-families/src/riscv32/tests.rs`.
  - Full quality gates: focused byte-exact load/store, branch, jump, fence, `ECALL`, and `EBREAK` tests including signed range and alignment boundaries; focused negative tests for unsupported extension mnemonics; `scripts/workflow/run_rust_quality_gate.sh`.
  - Plan-compliance review evidence: `plan-compliance-reviewer` returns `PASS` for the remaining hardcoded RV32I encoding slice with no package generation changes.
  - Commit outcome: the complete in-scope hardcoded RV32I authority is available through the registered family handler.
  - Definition of done: all RV32I base instruction classes declared in the Goal are encoded; branch/jump displacement alignment and bounds are rejected before bytes are emitted; no RISC-V behavior appears outside the family-local directory.

- [x] Item 5: add reviewed RV32I examples and reference outputs for hardcoded coverage
  - Source requirement or finding IDs: User request to include example and reference coverage; Items 2 through 4 hardcoded authority; repository fixture/reference regeneration policy.
  - Expected files: `examples/riscv32/rv32i_integer.asm`, `examples/riscv32/rv32i_memory_control.asm`, `examples/riscv32/rv32i_negative.asm`, `examples/reference/riscv32/rv32i_integer.hex`, `examples/reference/riscv32/rv32i_memory_control.hex`, `examples/reference/riscv32/rv32i_negative.err`, and `crates/opforge-asm/src/tests.rs`.
  - Full quality gates: focused `examples_match_reference_outputs` selection for `riscv32`; focused public assembler test for each new example and its error case; `scripts/workflow/run_rust_quality_gate.sh`.
  - Plan-compliance review evidence: `plan-compliance-reviewer` returns `PASS` for a corpus-only slice with no encoder, registry, or VM package changes.
  - Commit outcome: checked-in examples and reviewed references cover the public hardcoded RV32I assembler path.
  - Definition of done: `rv32i_integer.asm` covers U-type, register-immediate, and register-register forms; `rv32i_memory_control.asm` covers loads, stores, branches, jumps, `FENCE`, `ECALL`, and `EBREAK`; `rv32i_negative.asm` produces deterministic diagnostics for malformed operands, invalid immediate/alignment, and excluded extension mnemonics; references are inspected expected artifacts, never updates made merely to accept a failing result.

- [x] Item 6: complete hardcoded RV32M multiply/divide encoding and references
  - Source requirement or finding IDs: User amendment requiring the M profile before package-generation work; RV32I hardcoded authority from Items 1 through 5.
  - Expected files: `crates/opforge-families/src/riscv32/table.rs`, `crates/opforge-families/src/riscv32/handler.rs`, `crates/opforge-families/src/riscv32/tests.rs`, `examples/riscv32/rv32m_integer.asm`, `examples/riscv32/rv32m_negative.asm`, `examples/reference/riscv32/rv32m_integer.hex`, `examples/reference/riscv32/rv32m_integer.lst`, `examples/reference/riscv32/rv32m_negative.err`, and `crates/opforge-asm/src/tests.rs`.
  - Full quality gates: focused byte-exact `MUL`, high-half multiply, divide, and remainder tests; divide-by-zero and signed-overflow encoding coverage; focused negative tests for malformed M-extension operands; focused public example/reference tests; `scripts/workflow/run_rust_quality_gate.sh`.
  - Plan-compliance review evidence: `plan-compliance-reviewer` returns `PASS` for a family-local RV32M hardcoded and corpus slice with no package-generation changes.
  - Commit outcome: the complete hardcoded RV32IM authority and reviewed public reference corpus are available before any package contribution is introduced.
  - Definition of done: all eight standard RV32M register-register instructions are declared in the family table, parsed by the family grammar, and emitted as correct little-endian words; the public examples cover every M mnemonic and both canonical register names and ABI aliases; the negative reference proves excluded extensions remain unavailable; no RISC-V behavior appears outside family/example/reference locations.

- [x] Item 7: add an ISA-neutral family package-contribution contract
  - Source requirement or finding IDs: User requirement that RISC-V specifics must not leak into generic code; current package builder contains pre-existing family-specific construction paths.
  - Expected files: `crates/opforge-registry/src/registry.rs`, `crates/opforge-vm/src/builder.rs`, `crates/opforge-package/src/package.rs`, and `crates/opforge-vm/src/runtime_tests.rs`.
  - Full quality gates: focused generic contribution ordering, validation, and malformed contribution tests; existing-family package-build regression tests; `scripts/workflow/run_rust_quality_gate.sh`.
  - Plan-compliance review evidence: `plan-compliance-reviewer` returns `PASS` for a generic interface slice that contains no RISC-V identifier, mnemonic, register, operand, field, opcode, or diagnostic text.
  - Commit outcome: the package builder can consume validated VM-program/selector contributions from a registered family through an ISA-neutral interface.
  - Definition of done: generic code transports descriptors and validates generic invariants only; the builder has no `riscv32` branch or import; existing family package bytes/behavior remain unchanged unless a reviewed codec versioning decision explicitly requires otherwise; malformed contributions fail deterministically before a package is emitted.

- [x] Item 8: generate RV32IM VM bytecode descriptors from family-owned instruction data
  - Source requirement or finding IDs: User request to extend package generation after the hardcoded module; Item 7 contribution interface; Item 6 RV32IM encoding authority.
  - Expected files: `crates/opforge-families/src/riscv32/package.rs`, `crates/opforge-families/src/riscv32/table.rs`, `crates/opforge-families/src/riscv32/module.rs`, and `crates/opforge-families/src/riscv32/tests.rs`.
  - Full quality gates: focused tests that build the default package and inspect the RISC-V family/CPU/dialect/register/form and VM-program descriptors; focused tests that prove descriptor generation covers every declared RV32IM instruction class; `scripts/workflow/run_rust_quality_gate.sh`.
  - Plan-compliance review evidence: `plan-compliance-reviewer` returns `PASS` for a family-owned descriptor generation slice with no RISC-V-specific VM-builder branch.
  - Commit outcome: RISC-V family data generates the package contribution used by the generic builder; generated bytecode has no separately maintained opcode table.
  - Definition of done: package descriptors are derived from, or mechanically checked against, the hardcoded RV32IM instruction and operand definitions; all RISC-V field-layout and immediate transformation choices are supplied as family-owned descriptor data/programs; `cargo run -p opforge-cli --bin build_vm_package -- <artifact>` produces an artifact containing RISC-V support through normal registry discovery.

- [x] Item 9: emit and load a generated RV32IM VM package through the public package path
  - Source requirement or finding IDs: Items 7 and 8; user requirement for generated VM bytecode packages after the hardcoded authority.
  - Expected files: `crates/opforge-cli/src/bin/build_vm_package.rs`, `crates/opforge-vm/src/runtime_tests.rs`, and `crates/opforge-families/src/riscv32/tests.rs`.
  - Full quality gates: focused default-package emission test that verifies RV32IM descriptors are present after a build/load round trip; `cargo run -p opforge-cli --bin build_vm_package -- target/vm/riscv32.opasm`; `scripts/workflow/run_rust_quality_gate.sh`.
  - Plan-compliance review evidence: `plan-compliance-reviewer` returns `PASS` for a generated-artifact slice with no RISC-V-specific CLI or VM-builder branches.
  - Commit outcome: the normal package-build command emits an artifact containing the family-owned RV32IM VM contribution, and the generic loader accepts it.
  - Definition of done: no hand-maintained RISC-V package artifact is added to the repository; package bytes are built from the live default registry only.

- [ ] Item 10: establish hardcoded-to-generated-VM RV32IM byte and diagnostic parity
  - Source requirement or finding IDs: User request; Items 2 through 6; existing package/runtime parity tests in `opforge-vm` and `opforge-asm`.
  - Expected files: `crates/opforge-vm/src/runtime_tests.rs`, `crates/opforge-asm/src/tests.rs`, and `crates/opforge-families/src/riscv32/tests.rs`.
  - Full quality gates: focused generated-package load and execution test; focused hardcoded-versus-VM byte and diagnostic parity corpus test; focused failure test proving a missing RISC-V selector/program reports a VM diagnostic rather than using the hardcoded encoder; `scripts/workflow/run_rust_quality_gate.sh`.
  - Plan-compliance review evidence: `plan-compliance-reviewer` returns `PASS` for a parity slice limited to RV32IM generated-package execution and fallback sealing.
  - Commit outcome: normal VM execution selects generated RISC-V package programs and matches the hardcoded authority for the declared corpus.
  - Definition of done: byte parity runs the checked-in examples from Items 5 and 6 plus representative immediate boundaries through both hardcoded and generated-package paths; diagnostic parity covers the negative cases from Items 2 and 6 where both paths are expected to reject source; VM execution cannot use a RISC-V hardcoded encoder as a hidden fallback; generic runtime files remain free of RISC-V-specific source or encoding behavior.

- [ ] Item 11: enforce the RISC-V architecture boundary and document the supported contract
  - Source requirement or finding IDs: User request that no RISC-V specifics leak into generic platform code; Items 1 through 10 completion evidence.
  - Expected files: `scripts/workflow/cpu_specific_terms.txt`, `scripts/workflow/tests/test_check_cpu_specific_arch_boundary.py`, `documentation/riscv32.md`, and this plan.
  - Full quality gates: `python3 scripts/workflow/check_cpu_specific_arch_boundary.py`; focused `test_check_cpu_specific_arch_boundary.py` cases proving `riscv32` and the selected canonical CPU identifier fail in enforced generic paths while the family/example/reference locations remain allowed; focused RV32IM hardcoded and VM parity suites; `scripts/workflow/run_rust_quality_gate.sh`; `python3 scripts/workflow/check_plan_checkboxes.py documentation/plans/opforge-riscv32-family-and-vm-package-plan-v0_1.md`; `python3 scripts/workflow/check_workflow_artifact_bundle.py plan documentation/plans/opforge-riscv32-family-and-vm-package-plan-v0_1.md`.
  - Plan-compliance review evidence: `plan-compliance-reviewer` returns `PASS` for the final boundary/documentation slice and confirms that all completed implementation commits stayed within the plan.
  - Commit outcome: a final focused guardrail/documentation commit makes the RV32IM family boundary and generated-package contract durable for later family work.
  - Definition of done: `cpu_specific_terms.txt` covers the canonical RISC-V family/CPU terms so the existing deterministic checker rejects them in protected generic code; the documented supported set, including RV32M, and exclusions match the executable corpus; future extensions must be added as RISC-V-family-local data/code and package contributions, not generic branches; this plan is ready for completion archival only after every checkbox, quality gate, and review evidence is recorded.

## Milestones

- [x] Milestone 1: RV32IM has a registered, complete family-local hardcoded Rust module.
- [x] Milestone 2: Checked-in RV32I examples and reviewed reference outputs prove the public hardcoded assembler path.
- [x] Milestone 3: Checked-in RV32M examples and reviewed reference outputs prove the complete public hardcoded RV32IM assembler path.
- [ ] Milestone 4: Generic package generation accepts family contributions without RISC-V-specific knowledge.
- [ ] Milestone 5: The generated package executes RV32IM with hardcoded-authority parity, checked-in corpus coverage, and no fallback.
- [ ] Milestone 6: The deterministic architecture-boundary guard and documentation are closed.

## Blocking Rules

- the active worktree `AGENTS.md` rules remain binding throughout execution
- do not begin Item 5 before Item 4 establishes and validates the complete hardcoded RV32I authority
- do not begin Item 7 before Item 6 establishes and validates the complete hardcoded RV32IM authority and reviewed reference corpus
- do not begin Item 8 before Items 1 through 7 establish the hardcoded authority, reviewed reference corpus, and generic package-contribution contract
- do not begin Item 9 before Item 8 generates family-owned RISC-V descriptors
- do not begin Item 10 before Item 9 proves the public package build/load path
- no commit before all applicable focused tests and `scripts/workflow/run_rust_quality_gate.sh` pass
- `plan-compliance-reviewer` must return `PASS` before each commit
- each work item or phase must end in exactly one new commit before the next item starts
- no advancing to the next item on failed validation
- checkbox updates are mandatory bookkeeping
- no reference or fixture regeneration may be used to hide a failed hardcoded or VM parity assertion
- archive the completed plan with `scripts/workflow/archive_completed_plan.sh` only after all items are closed
