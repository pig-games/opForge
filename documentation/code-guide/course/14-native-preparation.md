# 14. Track native preparation representations

You will identify what a captured line retains and what a prepared record means,
without treating either as the final module object.

Spend 18 minutes: recap 3, bounded reading 6, trace 6, check 3.
Recall the Rust distinction between syntax, bound meaning and assembly results.

## Read three stops

1. [source/capture.asm](../../../native/motorola68000/amigaos/assembler/source/capture.asm),
   file opening through `Frame` (about 55 lines).
2. [source/records.asm](../../../native/motorola68000/amigaos/assembler/source/records.asm),
   `RECORD_LIMIT`, record flags and `RecordHeader` (about 55 lines).
3. [source/program.asm](../../../native/motorola68000/amigaos/assembler/source/program.asm),
   `Request`, `Work` and `View` declarations (about 40 lines).

Keep the total near 150 source lines. Look up unfamiliar names after the trace.

## Trace one line

Return to `COUNT = 1 + 2`, then `entry lda #COUNT`. Make four boxes:

| Box | What you put in your trace |
|---|---|
| Physical source | File bytes, path, physical origin and a temporary line |
| Unbound capture | Owned TKVM tokens, spelling/recipes and relative offsets |
| Prepared records | Bound numeric identities, flags and typed plan information |
| Module object | Relocatable fragments and a published semantic interface |

The acquisition owner handles physical readers and capture storage. Captures
support replay in a semantic context; they are not final symbol bindings.
Prepared records support downstream assembly without asking it to parse source
text again. That does not imply that every spelling or capture has already died:
configuration, templates and replay impose separate lifetime requirements.

The last box may be produced for a private module; do not assume every root line
immediately becomes its own object. `program.Request.Publish` is a synchronous
callback, and `View` describes borrowed work rather than an ownership transfer.

Configuration uses a frontend distinct from the root frontend. It discovers
active declarations and dependencies before scheduled publication. An inactive
conditional dependency must not be imagined as an unconditional graph edge.
For this straight-line example, identify which representation must carry the bound
identity of `COUNT`: prepared records. These reading stops do not expose the exact
frontend binding routine; leave that implementation step for a later trace.
Do not pretend a raw spelling offset is already its evaluated value.

## Check your reasoning

- Is a capture equivalent to a prepared numeric record?
- Can you retain `program.View` indefinitely after publication returns?
- Does a text-free assembly interface prove all source storage is already freed?

<details><summary>Check your reasoning</summary>

No: captures preserve unbound material for replay; prepared records contain bound
numeric meaning. Publication borrows last only through the synchronous callback.
No: source and template owners may still serve configuration or replay consumers.
An interface property is not a whole-program lifetime proof.

</details>

Deliverable: annotate the four boxes with one retained value and one owner each.
Mark the publication view as a borrow and show where your trace stops being text.

Optional: read `run`'s ABI comment in `source/program.asm`, then the publication
callback discussion in the [native reference](../native.md).

[Previous: Native entry](13-native-entry.md) · [Course index](README.md) ·
[Next: Native modules](15-native-modules.md)
