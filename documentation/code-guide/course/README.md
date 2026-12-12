# A guided course through the code

This course is for Erik to reconnect with the implementation: **Rust first,
then native counterparts**, in **15–20 minute lessons**. It teaches how to find
responsibilities, follow state and challenge an architectural explanation against
code. It is not an assembler-syntax course or a new development plan.

You need basic Rust/68000 reading ability and an editor with search. Keep
[reading tools and vocabulary](../reading-tools.md) nearby. There is no requirement
to change production code, run an emulator or perform a full self-build.

## How to take a lesson

1. Recall the previous sketch for about 3 minutes.
2. Read only the named source windows for about 6 minutes. Stop at the specified
   boundary even if the file is enormous. Search symbol names when lines move.
3. Trace the scenario or make the small drawing/table for about 6 minutes.
4. Answer the checks before opening their answers; correct your deliverable in
   the last 3 minutes. Keep an unresolved question instead of filling a gap by guessing.

The timebox covers reading and reasoning, **not initial compilation or native
test execution**. Every lesson has an optional chapter after its core exercise.
Allow about ten extra minutes for that chapter, or skip it without losing
the thread of the next lesson. Use the reference pages for lookup as needed.

For interactive study, say “Start lesson 1” or name your current lesson. Work
through its exercise, then ask the agent to challenge your explanation against
the code before showing the answer. A useful checkpoint is being able to name a
caller's input, its returned result, and the owner that keeps that result alive.

## Keep one trace across the course

Start a page with the source in lesson 2. Leave space under each instruction
for its operand shape, value, target bytes and address. Add a column for the
owner of each decision. In lessons 13–17 add the corresponding native owner
and mark when a borrowed result expires. In lesson 18 use the same page to
separate predictions from observations.

The 8085 dispatch test, the mapped worker and the 68000 relocation example
are separate cases. Each exposes a decision the six-byte example cannot show
on its own. Write the CPU and input at the top of each sketch so you can tell
which conclusions transfer.

## Route and checkpoints

| Lesson | Topic | What you keep |
|---|---|---|
| [1](01-map.md) | Repository/crate map | Three entry/state boxes |
| [2](02-rust-entry.md) | Public Rust API | Prepare/assemble/check table |
| [3](03-engine-dispatch.md) | Request dispatch | Statement/expression handoff trace |
| [4](04-source-composition.md) | Modules, includes and source graph | Dependency/context sketch |
| [5](05-shared-language.md) | Shared directives and dot-name routing | Dispatch decision tree |
| [6](06-values-and-symbols.md) | Values, addresses and symbols | Value/provenance table |
| [7](07-layout-and-reachability.md) | Selection, placement and rebasing | Three-byte memory drawing |
| [8](08-packages.md) | Target packages | Definition-to-runtime diagram |
| [9](09-tokenizer-and-parser.md) | TKVM/PRVM boundary | Source/token/AST sketch |
| [10](10-expression-vms.md) | Grammar versus value execution | Expression stack trace |
| [11](11-instruction-execution.md) | Instruction bytes and effects | Result/fixup handoff |
| [12](12-rust-outputs.md) | Output selection and formats | End-to-end Rust flow |
| [13](13-native-entry.md) | Native entry and composition | CLI/driver call sketch |
| [14](14-native-preparation.md) | Native source representations | Capture/record/object owners |
| [15](15-native-modules.md) | Interfaces and incremental reuse | Cold/reuse timelines |
| [16](16-native-execution.md) | Native execution and output | Native result handoff |
| [17](17-native-memory.md) | Stores, buffers and lifetimes | Allocation/lifetime ledger |
| [18](18-evidence-and-capstone.md) | Evidence and cross-language capstone | One-page explanation and case card |

After lesson 6, explain how a source reference becomes meaningful. After lesson
12, explain the Rust assembly route without confusing parsing, evaluation and
encoding. After lesson 18, explain its native counterpart and the evidence needed
to claim that a particular case works there.

At one lesson per session this is eighteen sessions. At three per sitting it is
six longer sessions, with breaks. The core route is roughly 5–6 hours overall.

## Optional local execution

Run commands from the repository root. Read the commands before executing them;
tests use Cargo **package** names, which differ from directory names.

```sh
cargo build -p cli --bin opforge
mkdir -p /tmp/opforge-course
```

Save lesson 2's source as `/tmp/opforge-course/main.asm`. Lesson 12 shows the
assembly command and exact expected bytes. These files are yours to inspect;
keep generated examples outside the repository. Editing `COUNT` to `1+3` should
change only the immediate byte from `03` to `04`; predict that before running it.

Focused optional checks used by the lessons:

```sh
cargo test -p libopforge --lib public_api_prepares_and_runs_with_in_memory_io
cargo test -p engine --lib live_assembly_path_records_asm_fallback_and_expr_handoff_for_instruction
cargo test -p asm --lib mapped_worker_after_root_header_emits_final_address_and_bytes
cargo test -p asm --lib external_cpu_support_restores_raw_capsules
cargo test -p vm --lib production_parser_uses_plan_for_pairs_and_preserves_wrapped_children
cargo test -p opcore --lib expr_vm_shape_preserving_programs_evaluate_structural_values
cargo test -p asm --lib linker_output_hunk_live_path_emits_reloc32_for_move_immediate_long_symbol
cargo run -p asm --example inspect_native_module -- crates/opforge-asm/src/stored_module/fixtures/declaration.ofm
```

Check that each test filter actually runs a test. The four filters after the
mapped worker correspond to lessons 8–11. The last filter also selects an
extra-extension variant. The last command inspects a documented stored fixture; it does not qualify a
fresh native build. The [native guide](../../../native/README.md) and
[proof contract](../../../agents/rules/native-rust-parity-porting.md) govern
optional real-native work. Keep that outside the short lesson timebox.

Keep Cargo cache only while your build/test study batch is active. At the end,
preserve any outputs/diagnostics you need outside `target`, ensure no shared build
or native run is using it, and run `make clean`. Leave the empty `target` directory
in place; the next executable lesson will require rebuilding.

[Start lesson 1](01-map.md) · [Reference guide](../README.md)
