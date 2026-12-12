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
session and dependency names. Compilation builds an immutable image. Accepted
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
| `.ofi` | Source stamps, dependency generations, integrity digest and optional configuration program |
| `.ofm` | Completed object used for final linking and incremental reuse |

An early configuration view borrows cache entry storage until
`releaseConfiguration`. It helps establish current configuration. It is not
final object admission. Current inputs and dependencies still matter.

Make your second run concrete. In
[incremental_read.i](../../../native/motorola68000/amigaos/assembler/modules/incremental_read.i),
read `_try` from its `_checkContentDigest` call through `_checkDependencies`
(about 20 lines), then the comments above `_checkContentDigest`. Mark three
separate rejection reasons on your timeline: corrupted stored
payload, changed invocation/package identity, and rebuilt dependency. The key
includes executable-byte and package digests, search roots and definitions.
`Generation.Changed` propagates a dependency rebuild even within one clock tick.
An unchanged entry-file timestamp alone leaves these decisions unresolved.

For disk discovery, `schedule.ofs` can restore a sealed publication schedule.
That requires validated invocation, candidates, origins and source/include access,
plus reconciliation of the live entry. An invalid plan returns to discovery.
Each restored row still passes ordinary object admission. Draw schedule reuse as
an earlier branch on your timeline, with a separate final-object decision.
The interface session binds stored exports/templates to consumers through its
root/private providers. Direct stored interface tables are not a source reparse.

Do not infer that Rust's normal assembly path uses the native incremental cache.
Rust also has readers for native objects, which can inspect their representation.

## Check your reasoning

- Does an early `.ofi` configuration hit alone prove the `.ofm` is admissible?
- Which owner keeps dependency interface storage alive for consumers?
- Is finding an object file equivalent to selecting every block in it?

<details><summary>Check your reasoning</summary>

No. Early configuration and final admission are separate decisions.
The interface session borrows the registry, which must outlive its consumers and
dependency names. Object existence and fragment selection are distinct. Your
`unused` module also needs no invented dependency edge from the entry module.

</details>

Deliverable: two short timelines, marking each cache view's borrow interval and
where final object admission occurs. Label unknown details rather than guessing.

Optional inspection: [inspect_native_module.rs](../../../crates/opforge-asm/examples/inspect_native_module.rs)
reads `.ofm` structure, not `.ofi` and not execution. Its known input is
[declaration.ofm](../../../crates/opforge-asm/src/stored_module/fixtures/declaration.ofm). Read the adjacent [fixture notes](../../../crates/opforge-asm/src/stored_module/fixtures/README.md)
first. This migrated historical fixture is not fresh native proof.

## Optional chapter — Cache discovery and cache admission answer different questions

Allow about 10 extra minutes, outside the 18-minute core lesson.

The ABI of [`earlyConfiguration`](../../../native/motorola68000/amigaos/assembler/modules/incremental.asm)
returns both status and a hit indication. A successful call can therefore mean
that the optional lookup completed without finding usable configuration. Keeping
those outcomes separate lets normal compilation continue when an optimization
has nothing to contribute. It avoids turning every cache miss into an assembly
failure.

Configuration reuse has an earlier job than final object reuse. The assembler
needs current declarations and dependencies to determine what work exists. A
stored configuration program can help discover that structure, but discovering
structure does not establish that an old completed object matches all current
inputs. If an imported module changes, an unchanged root file alone cannot justify
reusing its final object. The eventual admission decision needs the relevant
current source and dependency evidence, not merely an available metadata file.

The early view also borrows an entry until `releaseConfiguration` in the same
source file. Its release comment identifies a source-stamp mismatch during
registration as fatal. This is a useful distinction from an ordinary miss: an
optional optimization may be unavailable, but an inconsistency detected while
using its borrowed material cannot silently count as trustworthy configuration.
The caller must balance the borrow even though it has not yet admitted a final
object. Cache storage thus participates in two contracts: correctness of the
information being reused and lifetime of the view exposing it. Treating the cache
as a single Boolean hit hides both distinctions.

Further exploration: does a successful early lookup imply the next build links
without compiling any private module?

<details><summary>Hinted answer</summary>

No. Separate successful lookup, available configuration and admissible final
objects. Current dependency evidence can still require compilation.

</details>

[Previous: Preparation](14-native-preparation.md) · [Course index](README.md) ·
[Next: Native execution](16-native-execution.md)
