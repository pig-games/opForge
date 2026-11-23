# 12. Separate assembled state from output artifacts

[Course](README.md) · [Previous: encoding](11-instruction-execution.md) · [Next: native entry](13-native-entry.md)

**Outcome:** trace output selection independently of instruction encoding, then
close the Rust half with a runnable example.
**18 minutes:** 3 recap, 6 reading, 6 tracing, 3 checking; initial compilation is extra.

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

If you prefer no execution, annotate the planner's fields with the four requested
files instead. Output requests and output suppression are distinct from whether
semantic assembly work occurs.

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
