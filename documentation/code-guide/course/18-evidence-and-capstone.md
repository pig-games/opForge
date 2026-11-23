# 18. Build a cross-language explanation with scoped evidence

You will produce a one-page Rust/native flow and identify exactly what evidence
would support its behavior. This reading lesson requires no emulator or self-host run.

Spend 18 minutes: recap 3, bounded reading 6, trace 6, check 3.
Choose either the small 6502 example or the entry/worker/unused module scenario.

## Read three stops

1. [Native parity contract](../../../agents/rules/native-rust-parity-porting.md),
   the evidence-level table and “Native result validity” (about 40 lines).
2. [Stored fixture notes](../../../crates/opforge-asm/src/stored_module/fixtures/README.md),
   its complete short provenance note (about 30 lines).
3. [acquisition_probe.asm](../../../native/motorola68000/amigaos/tests/assembler/acquisition_probe.asm),
   its opening module/imports and `entry` setup (read at most 50 lines).

The purpose of the third stop is to identify a test boundary, not to learn every
assertion or run its emulator harness.

## Classify evidence before making a claim

| Evidence | What it can establish |
|---|---|
| Rust semantic oracle | Expected behavior for the particular source/case |
| Rust package/harness tests | Host-side contracts and request construction |
| Host simulator | A simulated native request shape |
| Fresh real native run | The case actually executed under the native proof contract |
| Debug/localization probe | A narrowed observation useful for finding a fault |

These are evidence categories, not mandatory stages or a universal ranking.
A focused negative test can pass by receiving the required native rejection;
that does not mean assembly succeeded. A migrated fixture can validate a reader
or linker without proving that today's executable freshly produced it.

For a positive artifact comparison, the same run must identify actual CPU,
source, command and package bytes; carry that case's live Rust oracle; obtain
fresh identity-bound guest START/DONE responses; report explicit zero exit; and
compare the required output byte-for-byte. A prior file, launcher success or
historical green result cannot supply a missing part.

If a source-root scenario discovers includes/modules, put the root directory,
selected source and search paths on your case card. A display name or output path
must never select an expected answer. Debug flags and probes also qualify the
scope: instrumented reduced input is not automatically a full product run.

## Make the capstone

On one page, place the Rust path beside the native path. Draw these common
responsibilities: request/input, source acquisition, recognition, bound meaning,
expression/encoding, layout/selection and output. Under the native path add
captures, prepared records, private module interfaces and cache admission where
applicable. Keep actual symbols from your lessons next to the arrows.

Use one solid arrow for an observed source call and a dashed arrow for a conceptual
counterpart. Add owner/borrow annotations at publication and encoding boundaries.
End with two columns: “supported by reading/tests” and “would require fresh native
execution.” Write your specific expected bytes or selected blocks, not “parity.”

## Check your reasoning

- Does the migrated `declaration.ofm` fixture qualify today's native product?
- Is a timeout after guest START a completed negative test?
- Can a host VM/lockstep result substitute for fresh native execution?

<details><summary>Check your reasoning</summary>

No: it is a persisted wire fixture with documented historical/migration scope.
No: a negative case still needs fresh completion, explicit nonzero exit and its
required diagnostic. No: host execution can support host contracts, while real
native claims require the native run evidence specified for the exact case.

</details>

Deliverable: your one-page cross-language flow plus one evidence card identifying
input, expected result, what you checked and what remains unproved.

Return to the [reference map](../README.md) when you need a new reading route.

[Previous: Memory](17-native-memory.md) · [Course index](README.md)
