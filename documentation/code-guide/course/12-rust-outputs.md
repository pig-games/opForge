# 12. Separate assembled state from output artifacts

[Course](README.md) · [Previous: encoding](11-instruction-execution.md) · [Next: native entry](13-native-entry.md)

**Outcome:** trace output selection independently of instruction encoding, then
close the Rust half with a runnable example.
**18 minutes:** 3 recap, 6 reading, 6 tracing, 3 checking; initial compilation is extra.

## Recap — 3 minutes

Copy the six bytes from lesson 2. Mark the first byte of each instruction,
then predict the address of `sta` if the first instruction grows by one byte.

## Read — 6 minutes

1. [Engine](../../../crates/opforge-engine/src/lib.rs), `OutputPlanningRequest`
   and `ResolvedOutputPlan` (about 30 lines). Separate CLI overrides, source
   metadata, pass errors and suppression.
2. Same file: the first 58 lines of `resolve_output_plan`, through listing-path
   resolution. Find the suppression early return and default-output calculation.
3. [Artifact helpers](../../../crates/opforge-vm/src/output_artifacts.rs),
   `build_linker_output_payload` and `build_export_sections_payloads` (about
   26 lines). These are selected builders, not every output format's serializer.

## Trace — 6 minutes

Use lesson 2's source. Before executing anything, predict the difference between
a raw binary, a listing, Intel HEX and labels. The binary contains machine bytes;
the other files describe source/address or symbol information in their formats.

If you built the CLI using the course overview, run this from the repository root
after saving that source as `/tmp/opforge-course/main.asm`:

```sh
target/debug/opforge /tmp/opforge-course/main.asm \
  --bin /tmp/opforge-course/lesson.bin \
  --list /tmp/opforge-course/lesson.lst \
  --hex /tmp/opforge-course/lesson.hex \
  --labels /tmp/opforge-course/lesson.labels
od -An -tx1 /tmp/opforge-course/lesson.bin
```

Expect `a9 03 8d 00 04 60`. Inspect the listing and HEX to locate `$0800`, and
the labels for `lesson.main.entry`. Keep outputs outside the source tree.
Reading an output isn't native validation; this command runs the host CLI.

Change only the LDA operand in your scratch copy. Reassemble after each change
or use the table as a paper exercise. Cover the last two columns first.

| First instruction | Raw bytes for the whole example | Address of STA |
|---|---|---|
| `lda #COUNT` | `A9 03 8D 00 04 60` | `$0802` |
| `lda COUNT` | `A5 03 8D 00 04 60` | `$0802` |
| `lda $0400` | `AD 00 04 8D 00 04 60` | `$0803` |

The first edit changes the addressing mode while preserving width. The second
also changes width. Find the shifted STA in the listing and the extra byte in
the binary. Restore the original line for the native comparison.

## Check — 3 minutes

1. Why does `check()` need the suppression flag even if source metadata requests output?
2. Are raw binary and Hunk merely different filename extensions for identical bytes?
3. Does choosing `Vm` execution mode make this an Amiga self-host run?

<details><summary>Check your reasoning</summary>

1. Checking must suppress metadata-directed artifacts too; the planner's early
   return clears every output path/spec.
2. No. Hunk carries format structure and applicable relocation information;
   raw binary is an emitted byte image. Writers consume different obligations.
3. No. It selects host processing behavior. Native proof requires executing the
   native binary and validating fresh guest completion/output.

</details>

**Deliverable:** a source → assembled sections/image → four-artifact sketch.
Before lesson 13, explain the Rust route aloud in two minutes using that sketch.

## Optional chapter — Replace I/O without replacing assembly semantics

Allow about 10 extra minutes; this is outside the core lesson.

A command-line tool usually reads and writes filesystem paths, but its assembly
logic need not depend directly on a physical disk. Editors, tests and embedding
applications can supply virtual files and collect artifacts in memory. The
important boundary is where bytes enter and leave the workflow, not a special
assembler implementation selected for each client.

Read `SourceProvider` and `OutputSink` in
[engine I/O](../../../crates/opforge-engine/src/io.rs), followed by the short
`FsOutputSink` implementation. The sink exposes both complete writes and
`create_file`, which returns a writer. This permits a caller to stream output
without requiring every artifact to exist as one complete byte vector first.
It does not promise that every format currently streams or that every operation
is free of buffering.

The input side has a less obvious lifetime issue: an active `.incbin` may be
read after preparation has finished. `owned_binary_reader` returns an owned
capability that preserves the provider's namespace and authority after the
provider itself is dropped. A provider without that capability cannot silently
fall back to the filesystem; its active binary request fails explicitly. Otherwise
virtual-source behavior could accidentally depend on unrelated host files.

**Explore:** why is keeping an owned binary-reader capability different from
opening every possible binary asset during preparation?

<details><summary>Reasoning hint</summary>

The capability preserves later access without performing the read now. Inactive
statements need not load their assets; execution can acquire only the active
resource while retaining the correct provider's access rules.

</details>
