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
   `Assembler::assemble`, `prepare`, `check`, approximately 3240–3303.
   Compare the data `prepare` retains with the normalization in `check`.
2. In the same file, `public_api_prepares_and_runs_with_in_memory_io`,
   approximately 3886–3926. This existing test uses its own tiny source rather
   than the course's 6502 source. Read the `.prepare().assemble()` chain and
   the assertions on listing/HEX, not surrounding tests.
3. [Engine prepared state](../../../crates/opforge-engine/src/lib.rs),
   `PreparedAssemblySession` and `PreparedAssemblyExecutionRequest`, 866–913.
   Separate retained lines/maps/parameters from execution and output options.

## Trace — 6 minutes

Write three rows for the course source: `prepare`, `assemble`, `check`.
For each, predict whether it resolves source/module metadata, performs assembly,
and emits requested artifacts. Compare your predictions with the facade methods.

The public borrowed `Assembler<'a>` retains references to configuration and
providers; those objects must outlive its use. `AssemblerSession` is the owned
alternative. Do not confuse either public session with the engine's internal
prepared-session record: identical vocabulary does not imply identical types.

In the existing test, preparation yields root module `main` and default CPU
`8085`. The explicit execution mode is `Vm`; Rust is the host implementation
language here. A package execution model remains part of that host workflow.

## Check — 3 minutes

1. Does a prepared result guarantee that machine-code output already exists?
2. Does `check()` only tokenize source?
3. Why can the test inspect output without physical source/output files?

<details><summary>Check your reasoning</summary>

1. No. It retains prepared source and metadata; execution still performs assembly.
2. No. It uses the assembly workflow with output options normalized to suppress
   artifacts. Semantic diagnostics still matter.
3. It supplies `MemorySourceProvider` and `MemoryOutputSink`, then asserts on
   captured artifacts. These replace I/O boundaries, not instruction semantics.

</details>

**Deliverable:** the three-row prediction table, corrected against the methods.
Optional later check: `cargo test -p libopforge public_api_prepares_and_runs_with_in_memory_io`.
Use the course overview's build/cleanup instructions before running tests.
See [Rust state and lifetime reference](../rust.md#recognize-the-state-crossing-each-boundary).
