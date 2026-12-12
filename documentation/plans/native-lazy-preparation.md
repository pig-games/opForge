# Preparation ownership and capture storage

This note records maintained capture and ownership contracts for module
compilation. Current qualification, budget and measurement status live in
[native runtime and memory diagnosis](native-performance-diagnosis.md).

## Storage policies

| Mechanism | Contract |
|---|---|
| CLI disk capture | Defaults to `build/scratch` in the working directory. `--capture-dir DIR` overrides the parent shared by physical captures, prepared records and lexical names. |
| Resident capture | Reference/library route when `Frame.CaptureDirectory` is null; captures may retire after owned publication. |
| Complete-graph replay | Disk inputs retain the same semantic engine and closed schedule. |
| Raw capture | Complete records remain contiguous within shared pages or dedicated large extents; handles are dense logical offsets. |
| Prepared backing | Checked module-bounded views over the shared pager, with a 128 KiB resident payload budget through finalization/reachability. |
| Lexical backing | Retained spelling spans and component text use a 64 KiB bounded budget during assembly and 256 KiB during configuration. Available Fast RAM can raise either budget to 1 MiB. Path nodes stay resident until name retirement. Semantic entries stay in independent RAM chunks through scope release. |
| `.ofm` objects | Persistent `build/ofm` (or `--incremental-dir`) serves incremental reuse and final linking. Temporary captures have separate cleanup ownership. |
| Stored interfaces | Published `.ofm` objects persist one flat `OFMA` value/template/statement interface. The registry can retain validated whole interfaces and otherwise reads bounded ranges on demand. |

Capture, prepared records and lexical payloads use the same
[`platform.paged_store`](../../native/motorola68000/amigaos/platform/paged_store.asm)
page engine. It owns dense offsets, 32 KiB pages, dedicated large records, pins,
dirty writeback and buffer reuse. Each owner has its own directory, budget and
lifetime; sharing the implementation does not share payload ownership.
[`platform.scratch_file`](../../native/motorola68000/amigaos/platform/scratch_file.asm)
owns the private DOS transport. RAM owners need no DOS context and retain their
live pages. Attaching backing preserves the existing live prefix before eviction.

Lexical text storage can defer writes until eviction when Exec reports
at least one extra page of free Fast RAM above 8 MiB of headroom. Extra pages
are allocated only as needed, up to 1 MiB per text store. Each extra
allocation checks Fast RAM again. A miss uses the existing unpinned-page
eviction path. The bounded policy writes on sealing. Adaptive sealing closes
the writer and leaves dirty pages resident until eviction. Scratch file offsets
are independent of logical record offsets, so retiring an unwritten page leaves
no hole in the file.

## Configuration and suspended source execution

Configuration and semantic frontends own separate scratch and graph state.
Switching frontends restores shared VM control at a stable frontend address;
borrowed source lines do not cross the switch. Immutable configuration snapshots
transfer by spelling, and repeated imports must agree on every key and value.
Consumed section maps keep their state.

An active include suspends the parent source cursor and preserves origin,
expansion context, and definition-relative path. Inactive branches and unexpanded
templates do not open files. Active file effects run once; template bodies and
defaults retain explicit ownership before capture retires.

## Preparation values and import policy

Each stationary scope embeds one `symbols.preparation_values` state ahead of its
import-routing state. The value owner manages known cells/availability, typed
snapshot storage, durable parameters and normalized numeric evaluation. Imports
retain lexical normalization, alias/visibility rules and parameter-set claims;
assembly cells keep their later independent lifetime. Moving those fields does
not add a second base/count authority or duplicate arena.

Callers provide the scope's published base/count to checked operations. Identity
reservation completes before scope count publication; a failed reservation may
grow capacity without making new cells visible. Snapshot reset clears known
availability while retaining durable parameters, binding plans and schema/replay
seeds. Parameter-transfer failure aborts the preparation attempt; temporary arena
bytes may remain owned until release, so that failure is not a rollback promise.

Read-only identity-array views expire on growth/reset/release. Compound offsets
survive append and scalar-cell writes, and expire on reset/rewind. Specialized
binding/schema/remap services can borrow the existing typed owner for the call;
consumers do not reconstruct its arena offsets. Parameter table and arena views
are separate length-delimited cache inputs; assembly export concatenates the
same pointer-free records and payload as before.

## Capture acquisition and retirement

Page directories may move, but logical offsets and numeric lease identities do
not. Creating a later dense row closes the prior writer. Eager backing persists
the writer at that boundary. Explicit sealing also closes the writer. A direct
resident read leaves the writer open. Under pressure, eviction prefers other
unpinned buffers and may persist an unpinned writer as a last resort. Appending
while that writer is pinned fails; pins on older frozen rows remain valid across
later directory growth.

Replay resolves and validates each record under its page pin before checking
the enclosing source span. The frontend receives that same validated record
for the synchronous replay call. The caller releases the pin after replay
and any listing work that uses the record.

Disk capture has a 512 KiB base payload budget, including writer and reader
buffers. Optional capture growth leaves the existing 8 MiB reserve plus
room for the three 1 MiB lexical spelling stores in configuration, root
and private-module preparation. Those stores allocate pages on demand.
Each optional capture allocation checks available Fast RAM and falls back
to eviction on a miss. The adaptive store writes live chunks when it evicts
them and drops fully retired chunks without writing them.
Prepared records have a separate 128 KiB budget. Lexical names use the bounded
or adaptive budgets above. These limits count resident capacity, excluding
directories, executable, stack and OS storage. Semantic entries remain resident:
whole 36-byte rows pack 910 per 32 KiB chunk, with at most 2,392,064 payload bytes
per owner at the 65,535-entry logical limit. Their directory metadata and overlapping
scopes also contribute to peak. Name retirement is independent of entry lifetime.
The [current qualification](native-performance-diagnosis.md) measures this policy
under 8 MiB; it does not promise arbitrary maximum scopes or 2 MiB fit.

Eviction skips pins. Checked reload may move payload; I/O failures, oversized
records, and pin exhaustion fail explicitly. `T:` may be RAM and does not
demonstrate disk memory savings. Retirement validates disjoint ranges and pins
before mutation. Fully retired chunks release payload and become checked
tombstones; partially shared chunks stay until every live byte retires. Views
cannot cross retirement or reload retired data. Normal cleanup removes owned
scratch files; a crash may leave private scratch for recovery.

## Publication ownership

Successful module publication writes finalized semantic values and closed
template/statement facets directly into one flat interface in the `.ofm` object,
then retires producer-local canonical rows, values and template pools. Consumers resolve stored identities on demand; they do not build a
second shared copy of every dependency. The reference/fallback path retains its
owned capsules and shared semantic installation. Dependency edges preserve
source order and aliases under both resident and disk storage. See the
numeric-interface and `.ofm` contracts in
[per-module object contracts](native-fragment-preparation.md).

The stored-interface reader and capture store are separate owners. Current
stored-interface contracts are in
[stored module interfaces](native-module-interfaces.md).

Lexical `readEntry` and `copyName` fill caller-owned buffers through
`paged_store.copy`. The pager owns pinning, span validation, copying and release;
no borrowed view escapes the copied API. Its inputs are State, offset, disjoint
caller-owned destination and positive byte count. One contiguous live extent must
cover the full request before any destination write; zero/short requests fail
atomically. Existing residency/writeback/retirement rules apply. Generic longword
copying retains nine longword transfers for an entry and permits odd addresses
on this 68020 implementation. Borrowed/mutable consumers keep leases.

`writeEntry` commits its edited copy before releasing the mutable lease. Pager
failure reasons describe the operation; lexical failure remains independently
sticky until release. `Entry.Name` is a
canonical lexical identity, which the bridge maps to a name-pager offset. An
alias can therefore reference another lexical row's spelling. No tier tags or
process pointers enter stored lexical payloads. Incremental reuse uses explicit-input
keys and sparse source-origin guards; lexical mutation has no cache-notification subscriber.

Dirty writeback precedes transfer of an unpinned page buffer. A failed flush
retains dirty resident bytes; a failed reload releases only its new target
buffer. Lexical storage failures remain sticky until owner release. At the
post-binding frontier, retiring the independent name owner frees all spelling
payloads and its scratch backing; entries remain available to later numeric
consumers. The numeric block index has its own ordinary Block.

The remaining shared schedule is materialized into an ordered `Records` stream
before assembly; the prepared store and index can then retire. That `Records`
allocation remains resident during its assembly session. The private compiler's
contiguous record route also remains distinct from paged preparation. This does
not retain all published private modules as shared source records. The module image
reader is a separate owner; `beginSizing` remains a no-growth boundary. Growing-source
sessions require the separate [source-execution design](native-source-execution.md).

## Bounds and failure ownership

Payload cache limits are not total-process memory limits. Chunk directories,
provider tables, link metadata, transient producer overlap, executable/package,
stack and OS storage remain separate costs. `build/scratch` and `build/ofm`
are relative to the working directory and are created as needed. Scratch should
be on a real disk volume for memory-fit comparisons; `T:` can be RAM-backed.

Several identities remain word-bounded: package names consume part of the global
numeric ID space, graph nodes are capped at 512, and dynamically grown import
rows retain their 16-bit index limit. Block markers admit 65,535 entries, while
the binding-owner ambiguity sentinel reserves the last owner value. Growable
byte arenas still validate extents, carry, aliasing and publication bounds.
Allocation/IO failures must preserve prior owners or abort explicitly; raising
a shared cap is not a substitute for respecting each owner's contract.
