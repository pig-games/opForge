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
