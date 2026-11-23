# 17. Separate identity, storage and leases

You will calculate the lookup/semantic row sizes and explain why retiring names
can preserve canonical IDs while invalidating access to their spelling bytes.

Spend 18 minutes: recap 3, bounded reading 6, trace 6, check 3.
Recall Rust ownership and borrowed slices; assembly expresses these contracts explicitly.

## Read three stops

1. [symbols/lexical_store.asm](../../../native/motorola68000/amigaos/assembler/symbols/lexical_store.asm),
   `Bridge`, `State`, constants and `configure` (about 45 lines), then
   `retireNames` and `release` (about 30 lines).
2. [symbols/binding_records.asm](../../../native/motorola68000/amigaos/assembler/symbols/binding_records.asm),
   `Entry` through `ENTRY_BYTES` (about 25 lines).
3. [platform/paged_store.asm](../../../native/motorola68000/amigaos/platform/paged_store.asm),
   opening ownership comments and `State`/`Row` (about 40 lines).

Do the arithmetic before reading consumers. A `.long` is four bytes; a `.word` two.

## Trace one canonical name

Use `COUNT` from the running example. Draw a canonical lexical ID pointing to:

| Storage | Content and policy |
|---|---|
| Resident bridge | Hash word + bucket-link word + name-offset long = 8 bytes |
| Name pager | Spelling payload; scratch-backed with a 65,536-byte payload budget |
| Entry pager | 36-byte semantic row; RAM chunks survive until owner release |

The bridge's `Next` is a spelling lookup chain. Semantic `Entry.Next` serves other
proxy chains. An ID is neither of those links and is not a raw spelling pointer.
The name budget does not include all entry rows or total process memory.

Now draw a `retireNames` boundary. The name pager is cleaned and `NamesRetired`
is set; canonical IDs and semantic entries survive. After full `release`, both
pagers and bridge are released and State is zeroed. Do not use a surviving numeric
ID as evidence that its spelling remains accessible.

A `memory.Block` owns Pointer/Capacity/Used. Growth may relocate its allocation.
A pager view is a lease into chunk storage: chunks stay stationary while pinned,
but directory rows may move on append. Retain numeric handles rather than row
pointers; consume/release acquired views according to their ABI.
`readEntry` copies a row into caller storage, which avoids exporting a semantic
row pointer whose lifetime the caller might accidentally extend.

## Check your reasoning

- Why is the bridge eight bytes while the semantic row is 36?
- Does `retireNames` erase canonical IDs and all semantic rows?
- Can a directory row pointer safely stand in for a numeric page handle?

<details><summary>Check your reasoning</summary>

They hold different data: lookup metadata versus semantic binding facets.
No: retirement releases only spelling payloads; full release ends the other owners.
No: appending can move the directory. A leased payload pointer has a separate,
bounded lifetime and requires balanced view handling.

</details>

Deliverable: draw `COUNT`'s three storage locations with byte sizes, then cross
out only the location invalidated by name retirement. Add one lease boundary.

Optional: [memory.asm](../../../native/motorola68000/amigaos/platform/memory.asm),
`Block` and `reserve`'s ABI comment; [record_view.asm](../../../native/motorola68000/amigaos/assembler/source/record_view.asm),
`Frame`, shows a prepared-record consumer carrying this discipline.

[Previous: Execution](16-native-execution.md) · [Course index](README.md) ·
[Next: Evidence and capstone](18-evidence-and-capstone.md)
