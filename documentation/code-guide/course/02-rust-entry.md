# 2. Enter through the Rust API

[Course](README.md) · [Previous: map](01-map.md) · [Next: dispatch](03-engine-dispatch.md)

**Outcome:** predict what `prepare`, `assemble` and `check` promise, and choose
borrowed versus owned configuration. **18 minutes:** 3 recap, 6 reading,
6 tracing, 3 checking.

## Recap — 3 minutes

Recover the public/internal `Assembler` distinction from your map.
For this course, keep the following source in your notebook:

```asm
.module lesson.main
.cpu 6502
.org $0800
COUNT = 1+2
entry
    lda #COUNT
    sta $0400
    rts
.endmodule
```

The intended six output bytes are `A9 03 8D 00 04 60`, starting at `$0800`.
Preparation alone does not demonstrate those bytes.

## Read — 6 minutes

1. [Public facade](../../../crates/opforge-lib/src/lib.rs),
   the `impl Assembler` block from `assemble` through `check`.
   Compare the data `prepare` retains with the normalization in `check`.
2. In the same file, `public_api_prepares_and_runs_with_in_memory_io`,
   from its source-provider setup through its HEX assertion. This existing test uses `.byte $00` as its tiny source. Read the `.prepare().assemble()` chain and
   the assertions on listing/HEX, then stop before the next test.
3. [Engine prepared state](../../../crates/opforge-engine/src/lib.rs),
   `PreparedAssemblySession` and `PreparedAssemblyExecutionRequest`, stopping at
   the end of the request struct.
   Separate retained lines/maps/parameters from execution and output options.

## Trace — 6 minutes

Use columns `retained prepared value`, `semantic assembly` and `requested output`.
Write three rows for the course source: `prepare`, `assemble`, `check`.
For each, predict whether it resolves source/module metadata, performs assembly,
and emits requested artifacts. Compare your predictions with the facade methods.

The public borrowed `Assembler<'a>` retains references to configuration and
providers. Those objects must outlive its use. `AssemblerSession` is the owned
alternative. Do not confuse either public session with the engine's internal
prepared-session record: identical vocabulary does not imply identical types.

Keep the two preparation calls separate: free `prepare` supplies the inspected
metadata, then the owned builder prepares again and assembles. The test does not
execute the first prepared value. In the existing test, preparation yields root module `main` and default CPU
`8085`. The explicit execution mode is `Vm`. Rust is the host implementation
language here. A package execution model remains part of that host workflow.

## Check — 3 minutes

1. Does a prepared result guarantee that machine-code output already exists?
2. Does `check()` only tokenize source?
3. Why can the test inspect output without physical source/output files?

<details><summary>Check your reasoning</summary>

1. No. It retains prepared source and metadata. Execution still performs assembly.
2. No. It uses the assembly workflow with output options normalized to suppress
   artifacts. Semantic diagnostics still matter.
3. It supplies `MemorySourceProvider` and `MemoryOutputSink`, then asserts on
   captured artifacts. These replace I/O boundaries, not instruction semantics.

</details>

**Deliverable:** the three-row prediction table, corrected against the methods.
Optional later check: `cargo test -p libopforge public_api_prepares_and_runs_with_in_memory_io`.
Use the course overview's build/cleanup instructions before running tests.
See [Rust state and lifetime reference](../rust.md#recognize-the-state-crossing-each-boundary).

## Optional chapter — Prepared state fixes some decisions, not all effects

Allow **about 10 optional minutes**, outside the 18-minute core lesson.

Preparation is useful because it gives a name and lifetime to work already done.
The engine's
[`PreparedAssemblySession`](../../../crates/opforge-engine/src/lib.rs) retains
expanded lines, source origins, dependencies and module metadata together with
resolved session configuration. Keeping these together prevents a later execution
from accidentally combining one expansion with another expansion's source map.
It also makes metadata inspection possible before artifact generation.

This is a state boundary, rather than a claim that the entire outside world has
been captured. The adjacent `PreparedAssemblyExecutionRequest` still contains
execution mode, output choices and an output sink. Binary resources and other
execution-time effects need their own handling. “prepared” alone does not certify
that every future read or write is finished. When reasoning about reuse, ask which
inputs were retained and which services will still be consulted.

The public
[`Assembler::prepare`](../../../crates/opforge-lib/src/lib.rs) also resolves a
default output base and retains it in the prepared value. This small detail avoids
re-deriving a path differently when prepared execution eventually runs. Meanwhile,
`check` clones configuration and suppresses output choices before assembling.
That is a different operation: it requests semantic work without requested
artifacts, rather than returning the intermediate prepared state.

The tradeoff is explicit state and configuration plumbing in exchange for a
clearer distinction between source preparation and execution effects. Follow the
retained fields when deciding what a reuse guarantee actually covers.

For further exploration, would inspecting a prepared root module prove that the
course's six machine-code bytes are correct?

<details><summary>Hinted answer</summary>

No. Root identity is preparation metadata. Opcode selection, expression resolution
and final emission still require assembly. Inspect execution results to establish
the byte sequence.

</details>
