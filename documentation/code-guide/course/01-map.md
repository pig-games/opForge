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

Use these bounded stops. Do not open every member's source.

1. [Workspace manifest](../../../Cargo.toml): the complete `[workspace]` member
   list. Count fourteen members. Membership alone does not show call order.
2. [CLI executable](../../../crates/opforge-cli/src/bin/opforge.rs): `main`, the
   entire five-line file. Record its single substantive call, `cli::run_main`.
3. [Public facade](../../../crates/opforge-lib/src/lib.rs):
   the `impl Assembler` block from `assemble` through `check`.
   Notice that the public object delegates. It does not itself walk instructions.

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
| `ffi` | `ffi` | C interface. Library crate named `opforge` |

## Trace — 6 minutes

Draw three boxes: `opforge` executable (`main` → `cli::run_main`) → public
`libopforge::Assembler` → internal
`asm::engine::Assembler`. Between the first two, leave space for CLI-core's
configuration adapter. Between the last two, leave space for `engine`.
Annotate the adapters with their functions: CLI-core’s
`run_with_validated_cli_with_context` builds the public request, and engine preparation/execution drives the internal
assembler. Verify `Assembler::builder` in
[CLI-core’s run adapter](../../../crates/opforge-cli-core/src/run.rs).

Imagine the input is `.module lesson.main`, `.cpu 6502`, then `lda #3`.
Mark where you expect command-line errors, assembly diagnostics and CPU opcode
knowledge to live. Verify the last answer against the role table.

## Check — 3 minutes

1. Would `cargo test -p opforge-core` select the core package?
2. Are the public and internal `Assembler` the same type?
3. Which crate owns 6502 instruction meaning?

<details><summary>Check your reasoning</summary>

1. No. The package is `opcore`. Directory names do not select Cargo packages.
2. No. The public facade configures workflows. `asm::engine::Assembler` owns
   mutable pass state. `engine` connects preparation and execution.
3. `families`, through concrete definitions/handlers and generated package data.
   Shared orchestration must not acquire mnemonic-specific cases.

</details>

**Deliverable:** your three-box map, with the two intervening adapters annotated.
For dependency details, use [the Rust reference](../rust.md), not another full read.

## Optional chapter — Dependencies are not the execution stack

Allow **about 10 optional minutes**, outside the 18-minute core lesson.

A workspace groups packages for development. A dependency grants one package
access to another package's interface. Neither describes the chronological order
of an assembly. A request can cross a dependency boundary repeatedly, and a
package can serve several clients. This is why drawing arrows directly from the
workspace member list produces a misleading execution diagram.

Inspect the CLI manifest's `api` dependency alongside
[`main`](../../../crates/opforge-cli/src/bin/opforge.rs). The manifest names the
package `libopforge` but makes it available to Rust source as `api`. The executable
instead enters through `cli::run_main`. These names answer different questions:
which package Cargo resolves, which identifier source imports, and which function
begins execution. A dependency is permission to call, not evidence that a call
happened for a particular input.

Now revisit the public
[`Assembler::assemble`](../../../crates/opforge-lib/src/lib.rs). Its small body
delegates rather than exposing internal pass state. This boundary lets command,
editor and embedding clients ask for assembly through a stable vocabulary while
the engine and mutable assembler retain their own responsibilities. The cost is
an extra layer to trace: finding a public method is the start of an investigation,
not the location of every behavior promised by that method.

For further exploration, imagine adding a second executable that assembles
in-memory source. Must it reproduce the CLI's entire call path?

<details><summary>Hinted answer</summary>

No. It can use the public API and suitable providers. It needs the assembly
contract, but command-line parsing and terminal reporting are client concerns.
A package dependency diagram helps identify available interfaces. A call trace
shows which interfaces this client actually uses.

</details>
