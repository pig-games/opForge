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
A focused negative test can pass by receiving the required native rejection. That does not mean assembly succeeded. A migrated fixture can validate a reader
or linker without proving that today's executable freshly produced it.

For a positive artifact comparison, the same run must identify actual CPU,
source, command and package bytes. Carry that case's live Rust oracle. Obtain
fresh identity-bound guest START/DONE responses. Report explicit zero exit. And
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
At the native request boundary include `api.Request → driver.assemble` and
`api.Result`, then label the chosen source-linked, static-archive or shared-library
composition. A successful test of one composition supplies evidence for that
composition and case. Engine identity belongs on the evidence card alongside the
catalog/package identity.

End with two columns: “supported by reading/tests” and “would require fresh native
execution.” For the 6502 example, predict `A9 03 8D 00 04` for flat output.
For the module scenario, name which dependency and fragments are selected. Add a
second-run row distinguishing a schedule hit, early configuration hit and admitted
object. Identify the observation needed for each claim before marking it supported.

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

## Optional chapter — An oracle and an execution witness prove different facts

Allow about 10 extra minutes, outside the 18-minute core lesson.

Consider [`opcore_module_basics_rust_oracle_covers_module_local_symbols`](../../../crates/opforge-asm/src/tests/native_fs_uae_parity.rs).
The symbol's name describes a Rust oracle even though the enclosing file concerns
native parity. Test location is not evidence that an emulator executed a case.
An oracle supplies an independently computed expectation. The execution witness
must establish what the native product actually did for the corresponding input.
Neither fact can be inferred merely from the other's presence.

This distinction explains the proof contract's insistence on fresh identity-bound
START and DONE responses. START establishes that the guest began the intended
case. DONE and explicit exit status establish completion. A matching output file
without that chain could be a leftover from a previous invocation. Conversely,
a completed invocation without the required comparison establishes execution but
leaves the expected artifact claim unsupported. The evidence becomes useful by
joining the case identity, completion and observation, rather than collecting
several individually reassuring files.

Apply this reasoning to a negative case. The expected observation is rejection
with the required diagnostic and explicit nonzero exit, not the absence of an
output file. A crash can also produce no output, so absence alone cannot distinguish
correct rejection from failure to reach the relevant behavior. For your capstone,
write one precise claim first, then name the observation that could falsify it.
This keeps a narrow probe useful without accidentally promoting it into proof of
an entire source-root build or current product qualification.

Further exploration: if the Rust oracle passes and the guest times out after
START, which part of the claim remains supported?

<details><summary>Hinted answer</summary>

The host expectation remains supported for its case. Native completion and the
native result remain unproved. The timeout is not a completed negative result.

</details>

[Previous: Memory](17-native-memory.md) · [Course index](README.md)
