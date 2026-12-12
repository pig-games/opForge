# 7. Place a referenced block and rebase its address

[Course](README.md) · [Previous: values](06-values-and-symbols.md) · [Next: packages](08-packages.md)

**Outcome:** explain why symbol resolution, selection and placement interact.
**18 minutes:** 3 recap, 6 reading, 6 tracing, 3 checking.

## Recap — 3 minutes

A scalar constant and a section-relative address carry different meaning.
Now the root emits a word referencing an imported block, whose logical section
is mapped into a concrete section following that word.

## Read — 6 minutes

1. [Relayout tests](../../../crates/opforge-asm/src/tests/reachable_block_relayout.rs),
   only `mapped_worker_after_root_header_emits_final_address_and_bytes`
   (about 43 lines). Read its input and every byte/label assertion.
2. [Internal engine](../../../crates/opforge-asm/src/engine.rs), the first
   35 lines of `finish_reachable_block_layout`: stop before the conflicting-map
   diagnostic. Find where reachable units and logical section mappings meet.
3. In the same file, the opening 47 lines of `apply_reachable_section_maps`,
   through the overlap check. Notice that placement safety precedes mutation.

These are three windows into a larger layout process, not its entire algorithm.

## Trace — 6 minutes

Use the test's source. Draw a two-byte header at `$0900`, followed by the worker's
one-byte `rts`. Annotate the reference `worker.entry` before and after placement.
Predict the final image and the two asserted label values before uncovering the
assertions. Add a note explaining why selecting a block and selecting a section
are related but different decisions.

Now imagine adding an internal label immediately before the worker's `rts`, with
no direct reference to that label. Keep the code: entering the block can fall
through it. Reachability is about whole declared units, not independently deleting
the instructions behind each unreferenced label.

## Check — 3 minutes

1. What bytes and addresses should this test produce?
2. Why would encoding the worker's early logical offset as zero be wrong?
3. Does this code prove that all layout work runs exactly once?

<details><summary>Check your reasoning</summary>

1. At `$0900`: `02 09 60`. The header label is `$0900`, and the worker entry
   is `$0902`; the target's word order puts `02` before `09`.
2. The root references the final placed address, not the dependency section's
   initial logical offset. Mapping/relayout must preserve and rebase that meaning.
3. No. The assembler has stabilization/replay and relayout guards. These reading
   windows explain responsibilities; they do not establish a universal pass count.

</details>

**Deliverable:** a three-byte memory drawing and one sentence about block ownership.
Optional executable check:
`cargo test -p asm --lib mapped_worker_after_root_header_emits_final_address_and_bytes`.
The [architecture map](../architecture.md) places this stage in the full flow.

## Optional chapter — Why sizing can need another pass

Allow about 10 extra minutes; this is outside the core lesson.

A forward reference makes instruction sizing interesting. Suppose an instruction
can use a short or long encoding depending on its target's distance. Choosing
its size changes the address of following code; those addresses can in turn
change another instruction's size. Resolving a name once does not necessarily
settle the layout. This is a feedback problem involving values and geometry,
not simply a failure to look up a string efficiently.

In [the internal engine](../../../crates/opforge-asm/src/engine.rs), follow the
stabilization portion of `pass1`, from `finalize_stabilization_symbols` through
`if !stabilized`. The code captures a layout snapshot, runs another layout pass,
and compares the next snapshot. It also compares the loop-iteration trace.
Matching section addresses alone would not establish that the executed source
structure stayed the same. Notice the fast exit before this loop when the CPU
and current constants do not require stabilization: retries are conditional.

The retry count is bounded by `MAX_LAYOUT_STABILIZATION_PASSES`. Exhaustion
produces a diagnostic rather than silently treating the last geometry as correct.
Reachable-block relayout is another responsibility, entered through
`finish_reachable_block_layout`; do not merge its purpose with sizing retries
just because both can revisit layout.

**Explore:** imagine section addresses match the previous snapshot but the loop
trace differs. Would the shown stabilization check accept that iteration?

<details><summary>Reasoning hint</summary>

No. Acceptance requires both snapshot equality and `trace_stable`. Changing the
executed loop structure can invalidate an apparently unchanged address picture.
This is a conceptual case, not a claim that the small 6502 example needs retries.

</details>
