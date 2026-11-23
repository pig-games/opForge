# 15. Follow native module publication and reuse

You will separate early configuration reuse, final object admission and active
consumer bindings over a stored interface.

Spend 18 minutes: recap 3, bounded reading 6, trace 6, check 3.
Recall dependency ordering and symbol visibility from the Rust lessons.

## Read three stops

1. [modules/producer.asm](../../../native/motorola68000/amigaos/assembler/modules/producer.asm),
   ownership comments and `Request`/`Session`/`Attempt` (about 70 selected lines).
2. [modules/incremental.asm](../../../native/motorola68000/amigaos/assembler/modules/incremental.asm),
   `earlyConfiguration` and `releaseConfiguration` with ABI comments (about 30 lines).
3. [modules/interfaces.asm](../../../native/motorola68000/amigaos/assembler/modules/interfaces.asm),
   opening imports and `Session`/`Attempt` (about 35 lines).

These stops describe contracts. They do not require reading the complete compiler.

## Trace a dependency

Imagine an entry module using `worker`, where `worker` exports a constant and a
callable block. A separate `unused` module is never imported. Sketch two runs:
first compilation, then another build with unchanged current inputs.

On a miss, the producer owns a private attempt while borrowing the root/interface
session and dependency names. Compilation builds an immutable image; accepted
publication installs the result. The root frontend remains its own stationary
owner. An independently owned attempt does not mean concurrent private compilers.

Private assembly gives shared layout a relocatable object target. Layout uses
first declaration order for section slots. A source-authored output request still
belongs to project assembly.

An object's OFMA symbol directory carries stable output spellings. A module
with anonymous traversal scopes leaves this directory absent. For a binary or
geometry-only map, ordinary object reuse proceeds. If the project requests a
symbol map, preparation repeats with those modules replayed in source order.
Providers with stable symbol directories can still come from the cache.

For reuse, distinguish these artifacts:

| Artifact | Role in your second-run trace |
|---|---|
| `.ofi` | Timestamps/publication metadata and optional configuration program |
| `.ofm` | Completed object used for final linking and incremental reuse |

An early configuration view borrows cache entry storage until
`releaseConfiguration`. It helps establish current configuration; it is not
final object admission. Current inputs and dependencies still matter.
The interface session binds stored exports/templates to consumers through its
root/private providers. Direct stored interface tables are not a source reparse.

Do not infer that Rust's normal assembly path uses the native incremental cache.
Rust also has readers for native objects, which can inspect their representation.

## Check your reasoning

- Does an early `.ofi` configuration hit alone prove the `.ofm` is admissible?
- Which owner keeps dependency interface storage alive for consumers?
- Is finding an object file equivalent to selecting every block in it?

<details><summary>Check your reasoning</summary>

No: early configuration and final admission are separate decisions.
The interface session borrows the registry, which must outlive its consumers and
dependency names. Object existence and fragment selection are distinct; your
`unused` module also needs no invented dependency edge from the entry module.

</details>

Deliverable: two short timelines, marking each cache view's borrow interval and
where final object admission occurs. Label unknown details rather than guessing.

Optional inspection: [inspect_native_module.rs](../../../crates/opforge-asm/examples/inspect_native_module.rs)
reads `.ofm` structure, not `.ofi` and not execution. Its known input is
[declaration.ofm](../../../crates/opforge-asm/src/stored_module/fixtures/declaration.ofm);
read the adjacent [fixture notes](../../../crates/opforge-asm/src/stored_module/fixtures/README.md)
first. This migrated historical fixture is not fresh native proof.

[Previous: Preparation](14-native-preparation.md) · [Course index](README.md) ·
[Next: Native execution](16-native-execution.md)
