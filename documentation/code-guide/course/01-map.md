# 1. Map the repository without reading it all

[Course](README.md) · [Previous: course overview](README.md) · [Next: Rust entry](02-rust-entry.md)

**Outcome:** distinguish the command, public API and mutable assembler, and locate
all fourteen workspace members. Allow **18 minutes**: 3 recap, 6 reading,
6 tracing, 3 checking. Keep a notebook with one small result per lesson.

## Recap — 3 minutes

Write your present answer to “Where does an assembly request begin?”
Keep three names separate: directory name, Cargo package name, and Rust import.
The directory `opforge-core` contains package/crate `opcore`.
The CLI calls package `libopforge` through its dependency alias `api`.

## Read — 6 minutes

Use these bounded stops; do not open every member's source.

1. [Workspace manifest](../../../Cargo.toml): `[workspace]`, approximately lines
   17–34. Count fourteen members; note that membership does not show call order.
2. [CLI executable](../../../crates/opforge-cli/src/bin/opforge.rs): `main`, the
   entire five-line file. Record its single substantive call, `cli::run_main`.
3. [Public facade](../../../crates/opforge-lib/src/lib.rs):
   `Assembler::assemble`, `prepare`, `check`, approximately lines 3240–3303.
   Notice that the public object delegates; it does not itself walk instructions.

Here is the full vocabulary, for lookup rather than fourteen reading assignments.

| Directory suffix after `opforge-` | Cargo package | Role |
|---|---|---|
| `types` | `types` | Values and shared contracts |
| `core` | `opcore` | Shared language services |
| `package` | `package` | Package codec and validation |
| `registry` | `registry` | CPU/family/dialect providers |
| `families` | `families` | Concrete instruction semantics |
| `vm` | `vm` | Package construction and executors |
| `asm` | `asm` | Mutable assembly and passes |
| `engine` | `engine` | Preparation and orchestration |
| `formatter` | `formatter` | Source formatting |
| `lib` | `libopforge` | Public embedding interface |
| `cli-core` | `cli-core` | Option validation and run adapter |
| `cli` | `cli` | Command and reporting |
| `lsp` | `lsp` | Editor protocol and services |
| `ffi` | `ffi` | C interface; library crate named `opforge` |

## Trace — 6 minutes

Draw three boxes: `opforge` executable (`main` → `cli::run_main`) → public
`libopforge::Assembler` → internal
`asm::engine::Assembler`. Between the first two, leave space for CLI-core's
configuration adapter; between the last two, leave space for `engine`.
These are selected landmarks, not an assertion that intervening code disappears.

Imagine the input is `.module lesson.main`, `.cpu 6502`, then `lda #3`.
Mark where you expect command-line errors, assembly diagnostics and CPU opcode
knowledge to live. Verify the last answer against the role table.

## Check — 3 minutes

1. Would `cargo test -p opforge-core` select the core package?
2. Are the public and internal `Assembler` the same type?
3. Which crate owns 6502 instruction meaning?

<details><summary>Check your reasoning</summary>

1. No. The package is `opcore`; directory names do not select Cargo packages.
2. No. The public facade configures workflows; `asm::engine::Assembler` owns
   mutable pass state. `engine` connects preparation and execution.
3. `families`, through concrete definitions/handlers and generated package data.
   Shared orchestration must not acquire mnemonic-specific cases.

</details>

**Deliverable:** your three-box map, with the two intervening adapters annotated.
For dependency details, use [the Rust reference](../rust.md), not another full read.
