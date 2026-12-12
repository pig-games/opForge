# 17. Separate identity, storage and leases

You will calculate the bridge/semantic row sizes and explain why retiring names
can preserve canonical IDs while invalidating access to their spelling bytes.

Spend 18 minutes: recap 3, bounded reading 6, trace 6, check 3.
Recall Rust ownership and borrowed slices. Assembly expresses these contracts explicitly.

## Read three stops

1. [symbols/lexical_store.asm](../../../native/motorola68000/amigaos/assembler/symbols/lexical_store.asm),
   `Bridge`, `State`, and the name budget constants, then
   `retireNames` and `release` (about 30 lines).
2. [symbols/binding_records.asm](../../../native/motorola68000/amigaos/assembler/symbols/binding_records.asm),
   `Entry` through `ENTRY_BYTES` (about 25 lines).
3. [platform/paged_store.asm](../../../native/motorola68000/amigaos/platform/paged_store.asm),
   opening ownership comments only. Save the row layout for the optional chapter.

Do the arithmetic before reading consumers. A `.long` is four bytes. A `.word` is two.

## Trace one canonical name

Use `COUNT` from the running example. Draw a canonical lexical ID pointing to:

| Storage | Content and policy |
|---|---|
| Resident bridge | Path ID long + exact spelling ID long = 8 bytes |
| Name pager | Interned components, shared paths and exact spellings, with a scratch-backed text pager |
| Entry pager | 36-byte semantic row. RAM chunks survive until owner release |

Follow the bridge into
[name_paths.asm](../../../native/motorola68000/amigaos/assembler/symbols/name_paths.asm):
`State` and `Node` are a short additional stop. A path combines interned components
under parent paths, while a spelling preserves exact source bytes. The lexical
`Index` maps paths to entry ordinals. Semantic `Entry.Next` belongs to binding
chains. These IDs and links each have their own domain.

For `COUNT` and `count`, predict a shared folded path and distinct exact spellings.
Check `resolveRetained` and `remember` comments before treating that prediction as
observed execution. The text budget starts at 65,536 bytes for the normal owner
and eight pager pages for configuration. Adaptive configuration can retain extra
Fast RAM pages. Nodes, buckets, lexical index and semantic rows have separate
storage costs.

Now draw a `retireNames` boundary. The name-path owner and lexical
index are released and `NamesRetired` is set. Canonical lexical IDs, bridge rows
and semantic entries survive. The bridge's retained Path/Spelling numbers no
longer provide name access. After full `release`, both
pagers and bridge are released and State is zeroed. Do not use a surviving numeric
ID as evidence that its spelling remains accessible.

A `memory.Block` owns Pointer/Capacity/Used. Growth may relocate its allocation.
A pager view is a lease into chunk storage: chunks stay stationary while pinned,
but directory rows may move on append. Retain numeric handles rather than row
pointers. Consume/release acquired views according to their ABI.
`readEntry` copies a row into caller storage, which avoids exporting a semantic
row pointer whose lifetime the caller might accidentally extend.

## Check your reasoning

- Why can two bridge IDs fit in eight bytes while the semantic row needs 36?
- Does `retireNames` erase canonical IDs and all semantic rows?
- Can a directory row pointer safely stand in for a numeric page handle?

<details><summary>Check your reasoning</summary>

They hold different data: lookup metadata versus semantic binding facets.
No. Retirement releases name paths, text and the index. Full release also ends
the bridge and entry owners.
No: appending can move the directory. A leased payload pointer has a separate,
bounded lifetime and requires balanced view handling.

</details>

Deliverable: draw `COUNT`'s bridge, name-path and semantic storage. Add the
separate path-to-entry index. Write 8 and 36 beside the fixed rows, cross out the
name-path owner and index at retirement, and add one text lease boundary.

Optional: [memory.asm](../../../native/motorola68000/amigaos/platform/memory.asm),
`Block` and `reserve`'s ABI comment. [record_view.asm](../../../native/motorola68000/amigaos/assembler/source/record_view.asm),
`Frame`, shows a prepared-record consumer carrying this discipline.

## Optional chapter — Pinning and copying buy different lifetimes

Allow about 10 extra minutes, outside the 18-minute core lesson.

[`paged_store.acquire`](../../../native/motorola68000/amigaos/platform/paged_store.asm)
returns a byte address, remaining extent and lease. The address is useful only
within the acquired lease's contract. Pinning keeps the payload resident while
the consumer works, but it does not make a directory-row address permanent.
The logical offset identifies data across those implementation movements. The
pointer provides temporary access to its present storage.

Compare `copy` in the same file. It pins a live extent, checks that the requested
positive count fits, copies to a disjoint caller-owned destination, then releases
the lease. The destination's capacity remains the caller's responsibility. This
operation trades copying cost for a simpler downstream lifetime: the consumer
can retain its own bytes without keeping the pager pinned. The range check occurs
before copying, so an oversized request does not leave an intentionally partial
snapshot masquerading as a complete row.

For a writable acquired view, `commitView` marks the page dirty and `releaseView`
drops a pin. Marking dirty is not a write to backing storage, and dropping a pin
is documented as having no I/O. These separate actions let residency policy decide
when backing writes happen, while making the consumer's modification intent
explicit. A consumer that changes bytes but omits the dirty indication risks losing
that change when backing storage becomes authoritative. Conversely, retaining
leases unnecessarily restricts what the pager can reclaim. Choose a short lease
for immediate access and an owned copy when the consumer needs a longer-lived
snapshot.

Further exploration: is release a substitute for commit after modifying a view?

<details><summary>Hinted answer</summary>

No. Dirty tracking and pin counts are distinct state. Check both ABI comments and
balance each acquired lease, including error paths.

</details>

[Previous: Execution](16-native-execution.md) · [Course index](README.md) ·
[Next: Evidence and capstone](18-evidence-and-capstone.md)
