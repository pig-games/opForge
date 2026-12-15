# Per-module `.ofm` objects and numeric-interface contracts

## `.ofm` lifecycle

Eligible dependency modules compile to inspectable `.ofm` link objects that
serve both current linking and validated incremental reuse. Successful publication
persists semantic values, closed templates and statements in one flat `OFMA`
interface; consumers remap numeric identities and demand only the
needed entities. Interface-only producers create zero-payload-block objects,
without synthetic PCs or sections. Producer-local semantic and facet owners are
retired after publication. In the reference/fallback path, owned capsules and
shared semantic installation retain their existing behavior. The stored directory
connects value and template facets to object-local dependency identities.
`--reference-modules` remains available; see the
[stored interface architecture](native-module-interfaces.md).

The resident layout directory contains Header, BlockRows, and RelocRows metadata
only. `add` retains the pending full image and copies the linker prefix; pending
state supplies carrier extraction. Store writes one named `.ofm` per eligible
module and retires pending ownership. `acquireEmit` reads payload only during
final Hunk emission and caches one current module. Unlinked/BSS-only objects may
need zero payload reads; selected payloads are read at most once. The fragment
linker returns the relocation range it used to patch the payload. Hunk fixup
emission borrows that same range from the cached image until the current
fragment is emitted. Successful cleanup preserves `.ofm` deliverables and
retires ephemeral capture owners.

Normal CLI builds use one persistent `build/ofm` directory, overridden by
`--incremental-dir`. The linker adopts validated cache hits and persisted rebuilds
without copying them to a second object set. Unchanged objects are untouched;
stale modules replace their existing objects. Component requests without persistent
caching reuse a stable `objects` child under their capture parent. Numbered
`objects-N` directories are not created. One writer per directory is required.

Names use a 21-byte leaf-first stem plus bounded parent qualification, a unique
four-hex-digit registry ID and `.ofm`, within the classic 30-byte filename limit.
Sanitization, truncation and case-folding collisions are separated by that ID;
full identity/configuration checks govern reuse. The matching `.ofi` records
freshness and publication metadata; it is not linker payload.

Replacement writes and closes a complete temporary object before publication.
The old `.ofi` is invalidated before mutation and the new marker is published
last. Rollback releases unpublished owners without deleting adopted persistent
objects. Serialized data contains offsets and values, never process pointers.
The [interface/cache reference](native-module-interfaces.md#incremental-storage-and-invalidation)
owns invalidation, naming and failure details.

## Numeric-interface proofs

Scalar-pair proofs accept only the two reached scalar leaves in the same exact
fragment. The anchor owner must be zero or the source owner. Duplicate inputs are
deduplicated. No wire row is added.

An immutable declaration in mandatory module content can publish the difference
of two labels in the same mandatory fragment. For `$-label`, final emission
also checks that the preceding local label belongs to the current fragment and
that its end PC matches the declaration PC. An intervening alignment can change
the distance when the linker places the module, even if that alignment originally
emitted zero bytes. Such a declaration uses source replay. Symbol-map collection
uses the same proof to publish the count as an absolute value.

Word/long data deltas require canonical local target/base IDs. Base and delta
fields must share the same exact fragment, and target must remain in the same
section. Values truncate to the output width. The existing Reloc row is reused
with a dedicated shared-program sentinel and endian; final link recomputes low
bits. The representation uses neither raw-value identity nor CPU-specific logic.

A fixed signed PC-relative field can be replayed when it is the sole
untransformed, resolved, canonical-target field and its fixup VM supplies
offset, width, endian and PC bias. The field must have signed range semantics
and a clear `GeometryState`. Both anchors must stay in the same section.

The private compiler proves the displacement range before publishing a module.
For each intervening alignment of size `A`, check the original gap against the
alignment and offset. If the gap was `p` bytes, the span can shrink by `p` or
grow by `A - 1 - p`. Add the removable extents of prunable owners to the
possible shrinkage. Reverse the effects for backward references. Both extremes
must fit the signed field after applying its PC bias. Final placement recomputes
the displacement and checks the actual range using the existing relocation.
Unexplained gaps, overflow and unproved ranges require shared replay. Automatic
branch selection still requires a separate width proof and cannot use this
alignment rule.

Dependency publication preserves original source order, including repeated
targets under aliases, for resident and disk storage. Each declared edge is
retained for ordering; the stored-interface path resolves entities on demand
instead of snapshotting every dependency into a duplicate shared semantic table.
The reference/fallback path keeps its established semantic snapshot behavior.

## Ownership boundaries

Keep package and VM ownership of CPU and encoding semantics, exact symbol
identity, relocations, layout/alignment, code/data/BSS, and whole-block
reachability. Unsupported effects require complete owned metadata or reference
handling; publication must not replay effects against partial state. For current
qualification results and limitations, see
[native runtime and memory diagnosis](native-performance-diagnosis.md); capture
and retirement contracts live in
[preparation ownership and capture storage](native-lazy-preparation.md).
