# Stored module assembly interfaces

This implementation retains the 84-byte directory and bounded-reader contract
below. Lexical-journal removal and complete cold/warm self-hosting are qualified
on the maintained 8 MiB Workbench configuration.
The earlier owner-aware binding prototype remains separately checkpointed and
unqualified: see its [disposition](native-module-binding.md). Its different
100-byte directory is not used by this branch or the generated
[layout table](../architecture/native-ofma-layout.md).

## Current architecture

Ordinary native CLI assembly uses the bounded module pipeline. `opforge src`
selects `src/main.asm`, with `src` as the default module/include root, temporary
capture in working-directory `build/scratch`, and persistent objects in
working-directory `build/ofm`. Missing storage directories are created. Additional
include paths neither replace the default root nor select another cache. Includes
resolve relative to their containing files. Library callers leaving
`Frame.CaptureDirectory` null retain the resident reference route.

The current native implementation publishes one `.ofm` per admitted private
module. It carries linker data and a pointer-free assembly interface. Values and
templates close before publication; consumers resolve numeric bindings through
the shared provider and registry on demand. One object occurrence is stored at
the same publication position as its source occurrence. The existing selection
queue carries source and object whole-owner nodes; owner zero is unconditional
for each active object occurrence. Relocation edges are followed directly from
OFMI/OFMA data, without a carrier, synthetic wrapper, import-root map or OFIP
sidecar. The final linker owns fragments, placement, relocations and Hunk
output. The root remains in the shared final driver. The private compiler/image
fallback and `--reference-modules` replay policy remain distinct mechanisms;
reference policy disables incremental reuse. The full current-source cold/warm self-host passes on the maintained 8 MiB
Workbench setup; exact scope and remaining gaps are in the
[structural simplification status](native-structural-evolution.md).

`source.program` is the sole authority for configured module order before root
macro execution. Records arrive in publication
order. `SELECTED`/`ENTRY_FILE` retains root eligibility and `ModuleStarts` retains
execution boundaries; no second ordering or mapped-view stage reorders records. The record sink retains compact
origin-run provenance and does not carry configured file spans.

Current-source qualification identities and the separate identical-input
runtime/heap comparison are maintained in the
[structural status](native-structural-evolution.md) and
[runtime and memory status](native-performance-diagnosis.md).

The [journal removal](native-structural-evolution.md#lexical-journal-removal) retains
consumer hydration, foreign definition installation and the reference object
layouts. It does not adopt the larger binding prototype's owner-aware VM or dense
directory. The following contract describes the qualified implementation.

### Serialized layouts and identities

All fields below are 32-bit quantities. Offsets are object-relative or relative
to the containing region, never runtime pointers. Integrity tags and bounds checks
validate containers; they do not select VM versions or legacy executors.

| Region | Header | Contents |
| --- | ---: | --- |
| `OFMI` | 48 bytes | Total size; block/relocation and payload offsets; OFMA offset/size; declared-section offset/count; exact package CPU reset |
| `OFMA` | 92 bytes | One finalized directory for dependencies, imports, exports, members, template bindings, templates and output Symbols; shared spellings, compact values and closed template data |

`OFMA` dependency rows are 8 bytes: filename offset and length. Import rows are
8 bytes: zero-based external dependency ordinal and provider-local entity ID.
Template closure origins reserve zero for self and use external ordinal plus one.
Export rows are 28 bytes (ID, name/length, kind, low/high payload and
provenance); member rows are 12 bytes (ID and name/length). Symbols rows are
28 bytes (full name/length, visibility, declaration selection owner, projection
kind, u32 value/addend and target fragment), enumerated by ordinal. Runtime
declaration IDs do not identify dynamic output occurrences. Symbols do not widen
Exports/Bindings eligibility. Module compilation publishes rows from successful
declarations, and map output resolves included rows against final placement.
The closed template envelope uses the OFMC discriminator and carries bounded
name spans in the existing plans. Template rows are
28 bytes: closed capsule offset/size, capsule-local name ID, optional statement
metadata offset/size, provider-local template entity and public/private visibility.
The authoritative OFMA field table is
[generate_ofma_layout.py](../../scripts/generate_ofma_layout.py), which generates
[native declarations](../../native/motorola68000/amigaos/assembler/modules/assembly_interface_layout.i),
bounded Rust accessors and a [field reference](../architecture/native-ofma-layout.md).
The builder ABI stays in `assembly_interface.asm`; value and template validation
remain with their specialized owners. There are no nested value/template headers
or legacy readers. Directory and spelling offsets use the interface base;
compound descriptors use the value arena base and capsules use the template data
base. The writer finalizes rows before writing the one interface tail directly
into OFMI.

The active OFMI section directory starts at header offset 36, with its count at
40 and reset field at 44. Each declared-section row is 268 bytes: a 256-byte
name followed by byte-size, alignment and kind. There are no reserved rows;
the declared count controls the directory, and empty declared sections remain
present.

Provider-local numeric IDs preserve nominal schema/member identity through
compound cells and template closure. Alias spellings are consumer-local bindings;
equal contents or name hashes do not establish identity. Exact spelling comparison
resolves hash collisions. Public value and template facets remain independent.
Provider declaration binding is separate from caller arguments and template
hygiene; signatures, defaults and declaration context survive publication.

A template may shadow a directive where the definition is lexically visible
or available through the caller's imports. The role probe queries resident
declarations through the same import routing used by call expansion. Actual
calls can still acquire stored definitions through existing dependency
admission. In both module modes, the consumer can invoke its provider's
`.byte` macro and the root can emit data with its own `.byte` directive.

After declarations are available, wildcard value proxies check their
original lexical binding and enclosing scopes before looking up imported
exports. A later local declaration takes precedence. The proxy retains
its origin and carries the chosen target into the existing remap and
module export steps. The same consumer publishes its private object and
produces the same binary and Hunk in reference mode.

The [Rust inspection and fragment-linking boundary](../architecture/native-stored-module-rust.md)
reads these stored contracts directly while keeping source assembly independent.
It validates structural transport, not complete value/template VM semantics.

## Bounded consumer access

The registry can retain a module's complete `OFMA` interface beside its linker
metadata. On publication or warm admission, the registry already has a validated
object image. It copies eligible interfaces from that image and holds them by
module ID until registry release. The first 64 KiB of retained interface bytes
can use ordinary RAM. Retention above that budget requires spare Fast RAM and
is capped at 3 MiB per registry. Allocation failure leaves the ordinary disk
path available.

Readers borrow the retained block directly. A reader without a retained block
owns one 64 KiB fallback window. Owned value descriptors and template capsules
are independently capped at 64 KiB each. An active consumer's module table has
8-byte rows and its binding table has 24-byte rows, each capped at 64 KiB.

| Per-consumer record | Fields | Bytes |
| --- | --- | ---: |
| Module | Local lexical module ID, stored object ID | 8 |
| Binding | Provider, entity, consumer ID, kind, wrapper, ready state | 24 |

Bindings materialize only on value/member/template demand; provider interfaces
remain immutable. Module preparation publishes a packed directory of four-byte
registry IDs in `OFMA` dependency order. Fresh preparation already has the IDs
from constructing the dependency rows. Warm admission binds each dependency
filename once and uses that directory to validate the cached imports. Forwarded
exports, closed templates and fragment linking use the installed directory and
the stored entity IDs. Fragment placement remains a separate linker operation.
The on-disk format still carries the filenames needed to bind the directory in
a new build.

Lexical scratch has independent name and entry owners over
[`platform.paged_store`](../../native/motorola68000/amigaos/platform/paged_store.asm),
with independent lifetimes. The bounded name budgets are 64 KiB for ordinary
scopes and 256 KiB for configuration. On systems with spare Fast RAM, both
kinds of scope can retain up to 1 MiB and defer spilling.
See [adaptive lexical storage](native-lazy-preparation.md) for the memory policy.
Semantic entries remain in the existing 32 KiB RAM chunks until scope release.
Whole 36-byte entries give 910 entries per chunk;
the logical 65,535-entry limit permits at most 2,392,064 B of entry payload per
owner, plus directory metadata. Simultaneous scopes contribute separately to peak
memory. Capture and prepared records use the same page engine with their own
budgets; lexical storage has no active/retained tiers or prepared-store dependency.
RAM lexical owners need no DOS context. Attaching text backing preserves
earlier path IDs and spelling spans. The semantic entry owner remains resident.

Lexical readers copy rows and spellings into caller-owned buffers; edits commit
through `writeEntry`. `Entry.Name` remains a canonical lexical identity, including
aliases to another row's spelling. Configuration-to-semantic transfer preserves
`Entry.Leaf` when creating a canonical identity: it distinguishes an implicit
module prefix from an explicitly dotted source spelling. Existing destination
identities retain their own boundary. Rebinding the full canonical name alone
would turn bare `Data` into apparent source spelling `main.Data`, breaking
literal section-keyword matching after a typed `.use`.

Each eight-byte lexical bridge row holds a path ID and a spelling ID. The spelling
ID refers to one contiguous copy of its original bytes. Identical source spellings
share that span within a lexical session. Interned path nodes link a parent path
with a case-insensitive component ID. A component can refer directly to bytes
within a retained spelling. A speculative lookup retains only a missing
component's bytes. The scanner folds ASCII letters for the hash and compares
the original component spans directly on a potential match. Full source
spellings remain byte-exact. Empty components preserve leading, repeated
and trailing dots. The final path indexes one 16-bit lexical ordinal per
namespace. An unqualified name starts from its owner's resolved path.
Ancestor checks for ordinary leaf references reuse the component ID.
The prepared records keep numeric binding IDs, and stored module imports
keep dependency ordinals and provider-local entity IDs.

Ordinary qualified import routing compares the first component with each alias
leaf ID and checks registered module prefixes against ancestor path IDs. Route
cache probes use the immutable lexical identity and import generation. Rejected
candidates and unclaimed admission probes use those IDs throughout. Existing
global identities and struct-member candidates use the numeric binding index.
Alias substitution and lexical ancestor search can look up a suffix under a
different parent by reusing its component IDs. The provider registers module
path IDs and walks the query's proper prefixes, longest first. It reads a
spelling when it reaches the stored interface's export directory. New identity
publication and completed-template claim checking use their existing byte inputs.

Text consumers, including the stored-module writer, copy original bytes directly
from the retained span. Fixed-size semantic rows use the checked identity times
entry size as their logical pager offset. Storage failures remain sticky.
Name retirement releases the lookup
directory, paths and text pages. Entry copies and the separate block index
remain available for numeric consumers.

The header reader serves covered object-header ranges from retained link metadata
and validates the assembly directory before borrowing a retained block or range
window. Its stored-interface lease is separate from lexical pager ownership.

`interface_store.acquireValue` resolves a provider-local entity in the selected
immutable stored module. It returns a caller-owned export snapshot and a bounded
borrow of the complete descriptor; scalars and fragment addresses return no
descriptor. `OK`, `NOT_FOUND` and `INVALID` distinguish successful acquisition,
an absent entity and malformed data/storage failure. Failed acquisition clears
its valid caller-provided output storage. Forwarded entities must be routed to
their owning provider before acquisition.

Every reader operation, selection or release may invalidate a borrowed descriptor.
Active binding hydration copies only that descriptor before prebinding can visit
another provider; it no longer manufactures an OFMS header or copies the source
spelling. Assembly seeding consumes the same acquisition boundary and copies into
its value owner before remapping. `scope.demand` accepts the checked row and owned
descriptor directly; `remap.copyValue` copies only the demanded descriptor. The retired whole-image
copy/remap API is removed; complete-container validation remains at the reader
boundary. Template capsules still require their owned
copy across closure visits; declaration identities are not consumer binding IDs.

These are consumer bounds, not a streaming-writer guarantee. The private producer
now has an explicit numeric seal after layout and row finalization:

- Retire records, indexes, parameters, symbols, working typed values, metadata and
  temporary layout geometry/proof tables. Clear their borrowed views.
- Retain output payloads, immutable layout inputs/relocations and fragment count,
  canonical export/member rows, compact reachable values and closed templates
  for serialization.
- Measure the interface, allocate OFMI, then write directly into its tail. No
  separately serialized value, template or whole-interface image overlaps OFMI.
- Transfer the completed image only on success;
  repeated cleanup remains safe after a rejected callback or serializer failure.

`compiler.Context.CaptureTemplates` requests public-template capture into the
stored interface. The compiler returns one finalized image; its header identifies
the validated interface tail. A consumer borrows that region while the image is
live, or reads the same stored directory through existing bounded readers.
There is no optional standalone result, extra interface allocation or implicit
capture request. Component probes inspect the actual tail and retain serialization
failure, cleanup and repeated-reuse checks. The compiler context is 52 bytes;
its callbacks and raw-text/replay input contracts are unchanged.
A failing lexical-detach callback does not prevent frontend cleanup, and its
original failure remains the reported status.

This makes retirement explicit without claiming a global peak reduction: the
measured self-host peak occurs before this seal. See the
[capacity result](native-performance-diagnosis.md#numeric-sealing-capacity-s2).
Interface construction remains transactional; validation failure leaves the
destination empty and required input owners remain valid until their copy succeeds.

Actual root-expression address bindings remain in the registry, and template
aliases retain their lexical owner. Private address relocations resolve directly
through provider/entity identity and require fragment certification by the
immutable export; they do not manufacture an intermediate address binding.
Fragment placement and emission helpers live in `layout/object_link.i`, alongside
selection support in `layout/object_selection.i`. Shared immutable-template
format validation is isolated in `modules/template_format`; frontend capture
remains a separate operation.

## Supported semantic boundary

The interface preserves supported public values, nominal members, closed templates
and their declaration dependencies. `.use` selection controls visibility rather
than block liveness: unreferenced `.block` units are omitted regardless of import
selection. A reference to the preceding block label or a qualified symbol inside
it retains the complete block, including internal labels and fall-through.
Supported address/member forms survive stored compound values; compound
symbolic-address cells remain unsupported and fail closed. Unsupported private
admission uses the existing fallback rather than inventing interface semantics.
No CPU, family, encoding, placement or relaxation meaning belongs in this layer.

Object payload, cleanup and numeric fixup contracts are in
[per-module objects](native-fragment-preparation.md); capture and retirement rules
are in [preparation ownership](native-lazy-preparation.md).

## Incremental storage and invalidation

`--incremental-dir DIR` selects another persistent cache; `--rebuild` forces fresh
module assembly. An `.ofi` companion records acquisition dates/sizes, dependency
build generations, explicit configuration inputs, origin guards and image
information. Validity depends on package, source, configuration, dependency
generation and image information. No publication inventory is persisted; current
`Request.Rows` reconstructs the dependency graph, preserving aliases, order and
duplicates. Image replacement remains atomic, and `--rebuild`, cold and warm
semantics are unchanged.

Freshness requires exact source timestamps and sizes, not hashes or content
comparison; backdated edits invalidate too. The acquired input set must still
match, so insertion of an earlier include-search candidate cannot reuse the old
selection. A rebuilt dependency invalidates consumers even within one timestamp
tick. Tool/package compatibility uses binary identities: an identical rebuilt
assembler does not miss merely because its file date changed.

The key records the actual private seed inputs: typed parameter rows/arena,
section state, canonical parameter/owner/nominal/member/map names and leaf
boundaries, and configured provider names in request order. Raw IDs alone do not
prove their name meanings. The ambient lexical table is neither persisted nor
observed. Discovery canonicalization, explicit search-root order and publication
order remain unchanged.

A hit skips private module compilation, rebinds provider-local imports to fresh
linker IDs and enters the ordinary registry. Discovery and configuration execute
before per-module reuse. Final linking always executes; modules outside private admission,
including the shared root driver, execute normally.

Disk-backed builds use a single persistent `build/ofm` object set for reuse and
final linking. Cache hits and persisted rebuilds transfer the existing image to
the linker registry without another write; unchanged object timestamps remain
untouched. Resident builds retain optional cache writes. Component requests without
persistent caching use a stable `objects` directory under their capture parent.

Replacement uses the shared complete-temporary-file transport. The `.ofi` marker
is invalidated before image mutation and published last. Missing, stale or
structurally invalid data rebuilds; optional metadata failure leaves a module
uncached. Startup cache unavailability permits ordinary resident or scratch-backed
assembly. Once the disk-backed registry adopts the shared directory, invalidation
or object-write failure fails the build, rather than pairing stale metadata with
changed bytes. Registry release preserves completed module objects.
Reuse becoming unavailable after disk configuration still invalidates the matching
marker before replacement. **One writer per directory is required.** Deleting
`build/ofm` resets the cache.

Names fit classic 30-byte filename limits: a 21-byte leaf-first stem, bounded
parent qualification, a four-hex-digit unique registry ID and `.ofm` suffix.
Long leaves retain their final 21 bytes. Unique IDs disambiguate sanitization,
case folding and truncation; full module/configuration identities in the key
validate reuse. Discovery-order changes can cause safe misses. `.ofi` replaces
the final suffix byte. The implementation is
[object_store.asm](../../native/motorola68000/amigaos/assembler/modules/object_store.asm)
and [incremental.asm](../../native/motorola68000/amigaos/assembler/modules/incremental.asm).

### Explicit inputs and sparse source-origin guards

The current `.ofi` is OIC2 with a 48-byte header. It stores key bytes, timestamp
source rows, dependency rows and a bounded guard tail; `GuardBytes` is the final
header field. There is no context journal or dirty-bit inventory. Old metadata
safely misses and is replaced; the `.ofm` format remains unchanged.

Closed templates and optional statement metadata retain physical source slots.
At save, the cache enumerates every positive `Def.Origin` and OFMK `Row.Origin`,
recording its slot and exact declaration path. Zero sentinels are unchanged.
On hit, the same object traversal requires a complete matching guard sequence,
then compares each slot/path with the live map before semantic hydration. Extra,
missing, truncated or mismatched guards safely miss. This preserves
source-relative includes and diagnostics without copying all source origins into
every key. Repeated guards need no dictionary or resident index.

Cache-only failures retain ordinary compilation and disable unavailable reuse.
Missing/torn markers invalidate only their candidate; no global context-reset
protocol remains. Timestamp freshness, dependency generation and image validation
remain mandatory. Source/asset contents are not hashed for freshness.

### One incremental execution path

The optional closed-cohort warm-start pipeline is removed. Source discovery and
configuration use the ordinary SourceProgram path; unchanged modules still reuse
validated `.ofm` objects. There is no separate completion stream, persisted root
capture, request-attempt journal or schedule hydration protocol. The
[simplification plan](native-structural-evolution.md#warm-start-optimization-retained-as-a-design-reference)
records the former optimization and measured benefit for possible future work.

### Incremental qualification

Focused native checks cover forced rebuild, dependency edits, timestamp-only
edits, template declaration origins after include insertion, and discovery
candidate permutations/duplicates with entry priority retained. Input-invalidation
tests cover observable include/asset changes, ordered search roots, newly shadowing
files, added candidates, removed assets/dependencies and missing per-module markers. Explicit-input tests additionally cover mutable typed
configuration, equal-ID nominal name changes and missing, torn, old or replaced
metadata. Direct native guard tests cover omitted/truncated/extra records and
both physical-origin carriers, with subsequent unchanged reuse. Typed import configuration keeps ordinary
preparation.
Full-source cold
and warm output parity and current measurements live in
[runtime and memory status](native-performance-diagnosis.md); this reference does
not duplicate older bundle-specific timing or heap tables.

### 8 MiB Workbench qualification

The current external-package CLI completes full cold and warm self-hosting under
8 MiB with installed Workbench, the plain backdrop and a 64 KiB stack. Both
complete outputs match live Rust and the bootstrap; warm reuses all module objects.
Separate matched-input heap accounting returns tracked ownership to zero. See
[current qualification and limits](native-performance-diagnosis.md). The budget
remains 6.5 MiB process plus 1.5 MiB OS; this is not a 2 MiB claim or a guarantee
for arbitrary desktop workloads.

## Storage scheduling decision

Object publication remains synchronous. Background payload writing and a public
name-index trial showed no demonstrated full-build benefit and their machinery
was removed. The flat interface retains the ordinary bounded export scan. Revisit
these choices only with reproducible benefit sufficient to justify added ownership
and format complexity. Current remaining limits are producer overlap, acquisition
work before reuse, conservative configuration invalidation and the semantic forms
that still require fallback; further work should target those measured boundaries.
