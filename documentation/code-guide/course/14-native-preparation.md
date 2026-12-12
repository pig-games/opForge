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
support replay in a semantic context. They are not final symbol bindings.
Prepared records support downstream assembly without asking it to parse source
text again. That does not imply that every spelling or capture has already died:
configuration, templates and replay impose separate lifetime requirements.

The last box may be produced for a private module. Do not assume every root line
immediately becomes its own object. `program.Request.Publish` is a synchronous
callback, and `View` describes borrowed work rather than an ownership transfer.

Configuration uses a frontend distinct from the root frontend. It discovers
active declarations and dependencies before scheduled publication. An inactive
conditional dependency must not be imagined as an unconditional graph edge.
For this straight-line example, identify which representation must carry the bound
identity of `COUNT`: prepared records. These reading stops do not expose the exact
frontend binding routine. Leave that implementation step for a later trace.
Use `COUNT = 1 + 2` to test the arrows: capture retains the tokens/spelling needed
to replay the declaration, binding creates the identity/value relationship, and
`lda #COUNT` reaches assembly with numeric operand records. Write `3` beside the
value and a separate `COUNT ID` beside the binding. A different constant with value
3 needs its own identity even when both instructions emit the same immediate byte.
The declaration and reference can also have different physical line origins.
These are three observations to preserve independently: identity, value and origin.

## Check your reasoning

- Is a capture equivalent to a prepared numeric record?
- Can you retain `program.View` indefinitely after publication returns?
- Does a text-free assembly interface prove all source storage is already freed?

<details><summary>Check your reasoning</summary>

No: captures preserve unbound material for replay. Prepared records contain bound
numeric meaning. Publication borrows last only through the synchronous callback.
No: source and template owners may still serve configuration or replay consumers.
An interface property is not a whole-program lifetime proof.

</details>

Deliverable: annotate the four boxes with one retained value and one owner each.
Mark the publication view as a borrow and show where your trace stops being text.

Optional: read `run`'s ABI comment in `source/program.asm`, then the publication
callback discussion in the [native reference](../native.md).

## Optional chapter — Publication as a lifetime boundary

Allow about 10 extra minutes, outside the 18-minute core lesson.

Read the private [`publish`](../../../native/motorola68000/amigaos/assembler/source/program.asm)
routine near the end of the source-program owner. It assembles a `View` from
current row, names, rows and seed-scope addresses, then invokes `Request.Publish`
indirectly. This is a compact way to expose several related observations without
transferring the allocations that hold them. The callback can inspect a coherent
scheduled unit while the source-program owner retains control of its storage.

The routine clears the View after the callback returns while preserving the
callback's status. Clearing is a useful expression of the boundary: the descriptor
is no longer a published view. It is not a memory-safety mechanism for a consumer
that secretly copied one of the addresses. Such a copy could still point at
storage that is later reused or retired. Correctness therefore depends on consumers
finishing their borrowed work before returning, or making an appropriate owned
representation for later use.

The comment also ties publication failure to scheduling: failure must not
acknowledge the graph or retire captures. A callback invocation is an attempted
handoff, and acceptance is a separate outcome. Otherwise a failed consumer could
leave the scheduler believing that work was completed while its replay material
had already been discarded. This ordering trades the simplicity of immediate
retirement for a recoverable failure boundary. It also explains why “prepared”
and “safe to discard all source-related storage” are different milestones.

Further exploration: can a callback queue the View pointer for later processing?

<details><summary>Hinted answer</summary>

The callback contract is synchronous. Queue an independently owned result if later
processing is needed. Copying only the descriptor preserves its borrowed pointers.

</details>

[Previous: Native entry](13-native-entry.md) · [Course index](README.md) ·
[Next: Native modules](15-native-modules.md)
