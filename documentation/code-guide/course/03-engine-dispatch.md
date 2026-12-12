# 3. Trace a request that re-enters core processing

[Course](README.md) · [Previous: API](02-rust-entry.md) · [Next: composition](04-source-composition.md)

**Outcome:** explain statement fallback and expression re-entry using an actual
recorded trace. **18 minutes:** 3 recap, 6 reading, 6 tracing, 3 checking.

## Recap — 3 minutes

Recall that Rust hosts the program while `ExecutionMode` selects processing
behavior. Rust mode, VM mode and lockstep are not three different binaries.
A diagram saying only “core → assembly → CPU” hides calls back into core.

This lesson deliberately uses the existing **8085** test input `MVI A,1+2`.
Do not substitute this mnemonic into the course's 6502 source.

## Read — 6 minutes

1. [Engine processing](../../../crates/opforge-engine/src/processing.rs),
   `process_opcore_expression_request` and
   `process_opcore_expression_request_with_mode`, stopping after its mode match.
   Read the three mode branches. Identify which returns a lockstep report.
2. [Engine runtime router](../../../crates/opforge-engine/src/lib.rs),
   `EngineRuntimeLineRouter::parse_line`, stopping at the returned tuple. Locate
   tokenization and `editor_route_statement_with_model_in_mode_with_trace`.
3. In the same file, test
   `live_assembly_path_records_asm_fallback_and_expr_handoff_for_instruction`,
   from its assembler setup through the four-request assertion. Read its input and complete expected request list.

## Trace — 6 minutes

Copy the test's four requests into your notebook, preserving order:

```text
Opcore Statement
Processor("asm", "statement")
Opcore Expr
Opcore Expr
```

Number these requests 1–4. Request 1 handles shared statement syntax. Its
continuation leads to request 2, the assembly statement processor. The instruction's assembly
statement path then requests shared expression processing twice. The evidence
is the test’s asserted request list. Do not infer “two expressions” by counting arithmetic
operators in `1+2`. The source has operands `A` and `1+2`.

Draw a return arrow from assembly statement processing to core expression
processing. Label the trace as **one instruction line during pass 1, VM mode**.
This scope matters: the test does not assert the complete request history of an
entire source file, nor does it run the native 68000 executable.

Now revisit `process_opcore_expression_request_with_mode`. Mark where a Rust
implementation, a VM implementation, or both for comparison would be chosen.
The routing structure is shared. Selecting Rust processing does not imply that
all runtime model/tokenization machinery has disappeared.

## Check — 3 minutes

1. Does the observed trace contain one expression request for `1+2`?
2. What evidence fixes the mode and pass for this trace?
3. Does this test prove native parity?

<details><summary>Check your reasoning</summary>

1. It contains two `Opcore Expr` requests. Preserve the measured request boundary.
   arithmetic syntax alone does not determine request count.
2. The test installs `make_runtime_line_router(ExecutionMode::Vm)` and selects
   the trace whose recorded pass and line number are both 1.
3. No. It exercises the Rust-hosted assembler and asserts routing order for one
   8085 statement. Native completion needs separate native evidence.

</details>

**Deliverable:** a four-request sequence with the return arrow and scope label.
Optional later command: `cargo test -p engine live_assembly_path_records_asm_fallback_and_expr_handoff_for_instruction`.
See [Rust processing reference](../rust.md#separate-core-services-from-package-execution).

## Optional chapter — A handoff is a typed result

Allow **about 10 optional minutes**, outside the 18-minute core lesson.

A processor router needs more information than success or failure. A handler may
finish, reject malformed syntax, decline a request, or ask another processor to
continue. Keeping these outcomes separate allows shared language processing and
instruction processing to cooperate without treating every unfamiliar construct
as an error. It also means that a router must decide which continuations make
sense at its particular boundary.

Read
[`finish_module_item_route`](../../../crates/opforge-engine/src/processing.rs).
It maps `Done` to a returned AST, `Unknown` to no module item, and parser errors
to core errors. A requested continuation is recorded in the trace and becomes
an unsupported-request error here. The instruction trace in the core lesson
uses a router that supports expression handoffs. The existence of a
request type does not authorize every router to execute every possible request.

The expression entry point,
[`process_opcore_expression_request_with_mode`](../../../crates/opforge-engine/src/processing.rs),
adds another independent choice: which implementation handles an eligible
expression request. Its Rust and VM branches both return a processing outcome
plus an empty default lockstep report. The lockstep branch delegates comparison
work. Thus dispatch policy and implementation selection are related but distinct.
Changing mode does not change an unsupported module-item continuation into a
supported one.

This explicit protocol costs more variants and matching code than a boolean
handler interface. In return, declines, errors and transfers remain observable,
so a trace can explain why execution crossed a boundary.

For further exploration, does a trace entry prove that the requested work
completed successfully?

<details><summary>Hinted answer</summary>

No. This router records an unsupported continuation before returning an error.
Read both the request history and the final outcome. A request records intent or
routing, not successful completion.

</details>
