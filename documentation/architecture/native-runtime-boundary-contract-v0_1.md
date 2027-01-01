# Native runtime ownership contract

## Scope

This contract describes the promoted `opforge.*` native implementation. The
[workflow](../workflow/README.md) governs work and validation; the
[source inventory](native-runtime-boundary-inventory-v0_1.md) records selected
reviewed source surfaces. Neither document claims complete language parity or
native runtime qualification.

CPU/family/dialect semantics belong to package definitions and their specialized
owners. Generic directives remain shared core processing. Dot-prefixed statements
must resolve through directive/template handling, never fall through to CPU
instruction selection.

## Current owners

| Owner | Responsibility | Boundary |
| --- | --- | --- |
| `main` | Compose the executable entry and embedded/external package catalog. | Delegate Shell behavior to `opforge.cli.entry`. |
| `opforge.cli.*` | Parse arguments, apply Shell defaults in `opforge.cli.environment`, resolve input and target, present progress and construct the driver request. | Target preamble selection uses shared TKVM/PRVM programs. CLI code does not implement instruction grammar or encoding. |
| `opforge.assembler.driver` and its literal helpers | Construct requests, coordinate publication/admission and sequence root assembly/output phases. Qualification scope is recorded in the review status. | Borrow actual source/module/output owners without substituting their states or frontend frames. Driver facets remain coordinator adapters. |
| `opforge.assembler.prepare.*`, `source.*`, `language.*` | Token/record binding, source suspension, declarations, templates and execution of shared controls. | Shared EXVM/PRVM/TKVM own grammar; source/session glue supplies bounded requests and declaration context. `source.program` is the sole owner of configured module order before root macro execution; the frontend retains binding/preparation responsibilities. |
| `opforge.assembler.symbols.*`, `values.*`, `modules.*` | Symbol/value ownership, scope/configuration, demanded exports, identity remapping, pointer-free module objects and stored interfaces. | Consumers borrow bounded views. Producer storage retires only after successful publication; persistent validity metadata is invalidated before object replacement. |
| `opforge.assembler.layout.*` | Availability, reachability, sizing, sections, address provenance and emission/fixups. | Generic directives dispatch before package-defined instruction candidates/encoding. No mnemonic or register semantics in generic layout. |
| `opforge.assembler.output.*` | Validate finalized geometry and serialize bytes, records and relocations. | No source acquisition, module discovery or instruction selection. |
| `opforge.packages.*` | Catalog/name/format contracts, external acquisition or borrowed embedded bytes, structural validation. | Loader delegates validation. Retained validation coupling is listed below. |
| `opforge.vm.*` | Execute bounded numeric package programs and construct generic results/requests. | No CLI or assembly orchestration. Retained assembler dependencies are explicit below. |
| `opforge.platform.*`, `debug.*` | OS/storage services and optional passive instrumentation. | Instrumentation preserves the approved registers/CCR/stack and release-time gating contracts. |

The working dependency direction is:

```text
main -> CLI -> assembler driver -> source / prepare / language / modules
                                 -> layout -> output
source / prepare / language / layout -> package data + VM execution
package loader -> catalog / format / validation + platform storage
VM execution -> VM peers + caller-supplied requests/services
```

This is a responsibility model, not an assertion that all imports form a strict
layered DAG. The current retained reverse dependencies are below.

## Admitted runtime program and register tables

`packages.validation.validate` owns program/register table geometry: bounded
counts, aligned offsets, complete descriptors and program spans inside
`Header.RuntimeBytes`. Callers pass the actual readable full-capsule length.
The CPU capsule has its own 2 MiB bound, including the compact archive's
eight-byte shared-dictionary prefix. The generator and loader enforce the
same limit before validating the internal extents. Ordinary assembler
work buffers retain their 1 MiB allocation limit. Package acquisition and
runtime retention reserve only the requested extent rounded to eight bytes,
not the maximum capsule size; smaller CPU packages therefore retain their
existing allocation geometry.

Successful admission permits readers to use those immutable offsets directly;
they do not repeat table-size, addition-overflow or package-end checks.

Preparation borrows the full admitted capsule. After all preparation readers
retire, the driver copies exactly the admitted runtime prefix into owned memory.
It changes `Header.Bytes` and clears preparation dictionary/tokenizer fields;
program/register counts, offsets and bytes remain unchanged. Those runtime
geometry guarantees survive the copy without a new flag, mode or validator.

Readers still check requested IDs and program kinds, token/operand shape,
interpreter limits and output/request bounds. Projection, sequence, exclusion
and mask semantics retain their own checks because structural admission does
not establish them. Standalone reader probes also establish admission first;
fixture edits end a borrow and require fresh admission before further reads.
Malformed table/program geometry is tested at the admission boundary.

## Package spelling lookup

`assembler/prepare/frontend_dictionary.i` owns the frontend's private index.
The package cursor supplies entries in dictionary order for both inline and
shared spellings. Rebuilding the index on each package switch prepends them
in reverse order, keeping the first applicable entry first. Entry offsets
are relative to the capsule and chain links are relative to scratch.

The read-only callbacks and the writer share bucket selection and exact-length,
ASCII case-insensitive comparison. A spelling can have several roles. Each
caller can reject a match and continue from its successor without restarting
the search. CPU, state, operand and source-name selection stay with the
respective callers. The index borrows the admitted package only during
preparation and never enters a packed record.

The physical reader lends the source adapter a package and an instruction
query for one line. The query consults the active frontend dictionary in
package order. It skips entries with roles and requires an instruction row
for the matching name. A shared directive spelling alone cannot establish
a mnemonic. The reader keeps ownership of the scratch space and refreshes
the view on each line. The source adapter keeps no index pointer.

## Source records and captured templates

The frontend checks for an active captured body once for the two local
passes around conditional selection. Selection and branch expiry preserve
the handle in D3 and cannot change the active template frame. They still
run for ordinary records. Authored declaration queries keep their writer
map. Generated operands require a live lexical map before inspection.

For active records outside private lexical blocks, the frontend obtains
the directive head and qualifier from the shared scope parser. A selected
source error takes precedence when its condition and loop are settled.
The scope classifier identifies splices. The frontend passes the original
dot token in A3 to `templates.spliceBody`, which checks the position,
argument and current body owner. This borrow ends before replay resumes.

Source-profile calls can use the template index before a name is bound.
Bound identifiers and unbound spellings share the folded hash of their final
component. The index supplies candidates in definition order. The frontend
still checks the template kind and the exact leaf spelling, including case,
before turning operands into a call. No lookup interns a rejected spelling.

## Tokenizer byte classification

`vm.tkvm.char_predicates` owns the native single-line byte flags used by
the predicate helpers, identifier and number scanners and `JumpIfClass`.
The runtime maps only the five supported class operands to flags. EOF and
unknown IDs never match. A number body can include letters and underscores
before normalization. That flag is private to scanning. Case policy and
handling of prefixes and a trailing prime remain in the scanner.

The tokenizer charges each attempted step before checking the bytecode
cursor. A3 holds the program end through opcode dispatch and scanner calls.
Number normalization and composed names receive that same end in A1. Taken
branches use the saved program base, length and validated target offset.
Identifier and number scanners classify and copy the same source byte.
Until a token commits, its scratch offset stays local to the scan. Overflow
reports the token start and preserves the previously committed extent.

Every jump checks for a complete operand before evaluating its predicate.
Only a taken jump reads and validates the target. A target equal to the end
of the program still reaches the next VM step and its budget check.

## Packed control and text records

During layout the [branch owner](../../native/motorola68000/amigaos/assembler/language/branches.asm)
asks PRVM to classify the current record. When a control has a label in an
active parent, the owner returns its extent without changing branch state.
Layout publishes the label at the current position and resumes the control
with the same record. That guard can read the label even if the guard selects
a different arm. All other records need one classification for this step.

Each [packed text request](../../native/motorola68000/amigaos/vm/prvm/packed_text.asm)
validates its complete directive program. Within that check, a register tracks
the low five bits of each ID. If a bit is already set, the VM compares
the complete ID with all earlier rows. Only the prefix length, nesting depth
and operand count start at zero. The VM writes each delimiter and operand
span before making it available and clears the published result separately.

## Assembly execution controller

`assembler.layout.assembly` remains the single, non-reentrant owner of a frozen
assembly session. Its public `beginSizing`, `advance`, `finishSizing`, `emit` and
`release` entries retain their existing register, CCR and buffer contracts.
Rejected API calls preserve the active owner; execution failure retires semantic
borrows and clears output usage. Release follows the captured context even if a
caller has mutated the rejected frame.

Private routines separate pinned-identity validation, initial semantic setup,
pass setup, traversal setup, record traversal, scope closure, pass convergence and
retirement. The dispatcher alone commits lifecycle phases and suspension state.
Traversal returns at complete records/controls with explicit completion or
suspension results. Its cursor and pass remain register-resident while
running; no call is added inside the record loop and no heap state is added.
Traversal closure validates text/control scopes. Bounded layout and
branch/value replays finish before allocation; final emission remains strict.

These are routines inside the existing owner, not independently callable services
or a reentrancy change. The no-growth baseline records this reviewed partition
without labeling semantic routines as facades. It does not authorize new
responsibilities in the controller.

The optional [sizing table](../../native/motorola68000/amigaos/assembler/layout/sizing_widths.i)
belongs to a frozen stream and one immutable package. It keys the complete
operand view by stream offset and length. Every attempted row must pass the
independence checks, including rows that lose. Tuple shape, literal leaves,
plain register names and register masks can qualify. A product that might
evaluate a scale or an identity still rules out reuse. Symbol reads, position
dependence, unresolved values, fixups and mutable state also require live work.
Each hit supplies only an extent. Section checks and position updates still run.
The table is released before final emission or a package change.

## Section traversal

`assembler.layout.sections` owns one indexed geometry for concrete and logical
sections, mapped fragments and compiled objects. Controls identify section and
region slots directly; there are no first/second-section encodings or filtered
mapped sweeps. Assembly traverses selected records in source order and converges
mapping and placement before final emission. Each fresh sizing replay recomputes
allocation extents so provisional larger branches cannot reserve stale space.
Raw unsectioned assembly retains its absolute PC path.

Ordinary placed flat sections retain scalar labels and require explicit placement.
Whole-image Bin uses the existing initialized-emission spans and flat stream to
order bytes by placed address and fill holes, independently of payload order.
Explicit BIN/PRG selections retain their resolved payload ranges and use fixed-range
transport. Mapped/BSS/object layouts and actual Hunk output retain section
provenance. Geometry does not select Hunk serialization: the output request owns
relocation policy. The assembly session retains suspension, source positions,
diagnostics and cleanup.

## Instruction candidate selection

The [candidate index](../../native/motorola68000/amigaos/packages/candidate_ranges.asm)
checks that owner numbers never decrease and that each owner's rows
are ordered by numeric mnemonic and qualifier. It records an exclusive
end for each owner. Missing or unordered indexes preserve the full scan.

During preparation each frontend owns its own 514-byte index in scratch.
Configuration rebuilds it on every package assignment. The
[operand binder](../../native/motorola68000/amigaos/assembler/prepare/operand_binding.asm)
keeps the next owner in its own call frame. It visits all matching ranges
in package order, including every shape and diagnostic row. A different
shape can still establish that a mnemonic exists. The unindexed entry
points keep the same results by scanning the checked table.

Within the indexed entry, the existing token pass also identifies
operands without an opening parenthesis or bracket, a register
candidate, or a request for member policy. These inputs still pass
through split, shape and table validation. For a known mnemonic, the
binder can omit trial copies when no owner supplies a diagnostic and no
applicable role needs a path, wrapped scalar, name uniqueness check or
projection beyond the reviewed set. Such a trial cannot change a
register name, publish a call mask or add syntax facts. Invalid role
counts or spans restart ordinary evaluation, which retains the order of
failures. A path can fail its metadata bounds check even on a bare
register. Review the guard alongside changes to projection behavior.

Whole-operand reference coverage uses one bit per operand in a trial
and one bit per operand in the successful union. The split step has
already checked each span. A call projection can consume just one
argument. Its first partial span initializes the trial byte mask.
Only a complete row contributes either mask to the union. Publication
expands the whole spans into the byte mask if a successful row needs
call coverage. An opaque proof still preserves conservative reference
handling. Each frame owns both masks and all offsets.

Layout owns a separate index and cursor for one immutable package lease.
Each of its 128 slots records the
starting owner, numeric mnemonic, qualifier and operand shape. A hit returns
the first possible row, the remaining span and the next owner. Shapes can be
interleaved. The search stops skipping rows as soon as it sees the requested
shape or a diagnostic row. The encoder still checks every applicable row in
order, including its live predicates, priority and width.

A separate 256-byte table uses the low byte of a register name ID to rule out
absent names or locate one possible row. The caller checks the full name and
class. A shared bucket or a table with more than 254 rows uses ordered search.
Binding a package clears the previous lease even if the package address is
unchanged. Unordered instruction tables retain the full scan.

For value triples with a package-proven immediate position, the exporter
uses shape 13 for a trailing `#` and shape 11 for a leading or middle
`#`. This matches the split made by both preparation and encoding.
The sequence still checks each operand role and the immediate range.

The [tuple reader](../../native/motorola68000/amigaos/assembler/prepare/tuples.asm)
selects an item only after validating the complete numeric operand.
A leading scalar counts as the first item. Parentheses around a single
scalar expose the inner capsule. A field-qualified scalar keeps its complete
member span for package selection. Omitted slots are single tokens and
require three items. Name and product spans keep their original bounds.
A failed selection restores the input bounds and clears the arity.
The reader checks framing only. Register meaning and expression evaluation
stay with the package and expression owners.

An opening parenthesis after an operator belongs to the scalar expression.
The nested reader uses the preceding token kind, skipping its payload.
For example, the product in `(A0,D1.W*(1+0))` retains its entire scale.

In flat output, a tuple fixup uses the same translation proof for
`label+constant` as a width-selecting scalar. A single address keeps
its identity even for a fixed-width instruction. A numeric sum has no
target. The selected package program owns any PC adjustment and field
range check. Hunk fixups continue to use section provenance.

## Selected instruction result

`assembler.layout.encoding.encode` returns one borrowed `Result` in A0, with
the existing byte pointer/count in A1/D1. Its first 52 bytes are the actual
numeric result suffix of the encoding VM Context. Private request fields precede
that suffix; fixup arrays, source summary, recipe identity and the existing
4,096-byte payload follow it in the same allocation. No shadow result, getter
layer, per-instruction allocation or saved result history remains.

Assembly supplies the original non-evaluating source-reference status/count in
D2 at the same existing scan boundary. Skipped analysis is explicitly
`SOURCE_NOT_REQUESTED`, not proof of absoluteness. Source cancellation and
reference multiplicity remain distinct from executed VM evidence. Candidate
proof resets stay separate from cumulative failed-candidate geometry.

The borrow lasts through selected Hunk admission, normalization, synchronous
callbacks and immediate emission. `patchOutputFixup` checks the current result
address and full-width index before mutating both payload and retained addend.
The optional Instruction callback receives the normalized result in A4; private
layout copies accepted numeric facts into its own PendingRow. The next encoding
attempt invalidates the borrow, and failure publishes a null result. The encoder
remains non-reentrant; callbacks must not start another selected encoding.

Branch replay, signed-field and whole-cancellation eligibility retain their
different predicates. DATA/object relocation callbacks, the exact-pair
pre-evaluation exception, non-evaluating analysis and the independent recipe
replay context remain separate. The transient Context/result layout changes no
package bytecode version or persistent source/object format. The
[handoff specification](../plans/native-instruction-result.md) owns its field and
mutation contracts.

## Hunk output

`output.hunk_image.validate` owns checked section/fixup geometry and exact byte
measurement over a borrowed descriptor. That descriptor contains only section
pointer, count and measured size; it owns no destination buffer or capacity.
`output.hunk_stream` is the sole native Hunk serializer. Its `begin` validates
before file transport opens or truncates output, and `next` borrows payloads
while using bounded metadata storage. Source parts and fixups stay stable until
END. There is no full-buffer serializer or second output mode.

Artifact selection retains its source-slot to emitted-part mapping and grouped
relocation view. Those adapt assembly geometry to the file format; they do not
serialize another image. Failure cleanup still belongs to the artifact owner.
Native stream tests use independently assembled live Rust expected bytes.

## Direct compiled objects

A private module contributes one bounded numeric occurrence to the prepared
stream. The registry owns its immutable OFMI fragment/relocation directory,
declared sections and placement rows. The existing whole-block queue adds
`(module, local owner)` nodes to source-span nodes; live relocation targets supply
edges directly. Owner zero is unconditional within an active occurrence. The
`source.program` owns configured module ordering before root macro execution.
Records arrive in publication order. `SELECTED`/`ENTRY_FILE` retain root
eligibility and `ModuleStarts` retains execution boundaries; no second ordering
or mapped-view stage reorders packed records.

Private imports retain provider-local entity IDs in OFMA. The shared bounded
interface reader certifies address kinds, forwarding and fragment/offset bounds
without manufacturing root source symbols. Only actual root expressions demand
root address bindings. Template/proxy alias propagation remains part of source
ownership. Hunk relocation publication needs final section and patch offsets,
not a second global-source-identity map.

The compiler finalizes export addresses, nominal forwarding and template closure
in owned rows before serializing the interface. The one flat OFMA directory and
its arenas are written directly into the final OFMI tail; no nested semantic or
template image is serialized and rewritten. Numeric workspace retires before
the output allocation. Ordinary compilation owns no separate interface image;
an explicit standalone Facets request copies that same complete tail before
publishing either result. Stored consumers retain one directory and the bounded
64 KiB reader window, with distinct value and template origins.

The interface reader checks a positive length, a nonwrapping end and the
selected extent before granting any lease. Retained blocks and cached ranges
need no allocation or register spill. On a miss, the reader invalidates the
window before reserving space. It publishes only a complete read. A request
that straddles the aligned page starts its own window at the requested offset.
Export and member searches share one ordered scan with their declared strides.
Value and template reads check their own arena bounds before translation to
the containing interface. Any reader operation can invalidate a prior lease.

The driver's stored and resident root completion use identical shared frontend
phases. At each object occurrence a private adapter supplies its section history
through bounded synchronous requests to the existing layout-completion facet.
That preserves declaration/placement order and validation without retaining a
second record stream or a declaration-mask shortcut.

Assembly's private object facet places and links selected fragments using its
existing Frame and section state. It acquires payload only for emission and frees
its reusable buffer/reader through `assembly.retire`. No separate runtime session,
fragment callback facade, synthetic owner/reference stream or OFIP sidecar remains.
Immutable template-format validation is separate from frontend capture, avoiding
a reverse dependency from object readers into active preparation.

## Extracted driver services

The driver breakup has an integrated qualified checkpoint. These are real module
owners; driver facets now adapt explicit requests and sequence their outcomes.
This section describes implemented ownership interfaces. The
[review status](../plans/native-code-review.md) records the current checkpoint and
its separate preserved `8611c5ab` reference; it does not claim complete parity.

- `output.artifacts` owns format selection, writer/generator frames, adapted
  Hunk relocations and transport scratch. Its request borrows completed assembly
  geometry, output/spans/relocations/records and metadata. Configure before use,
  then finish on success or failure. It does not acquire or assemble source.
- `modules.interfaces.Session` owns root/private provider readers. Its `Attempt`
  owns dependency/provider/import rows. Compiler callbacks receive that actual
  attempt; private address resolution checks immutable provider exports directly.
  Root expressions retain ordinary lazy bindings; private compilation and cache
  adoption do not create duplicate root identities for every import.
- [`modules.incremental.Session`](../../native/motorola68000/amigaos/assembler/modules/incremental.asm)
  owns explicit input keys, sparse declaration-origin guards, timestamp sources,
  generation rows, candidate images, counters and replacement transactions.
  Candidate validation precedes semantic hydration. Once hydration begins,
  failure is fatal. Validity markers are invalidated before replacing images;
  metadata is published last. `retireRequest` clears copied semantic/request
  and commit borrows after their final consumer; cache-owned storage and reports
  remain live. `inspect` copies transaction status, without exposing mutable
  generation-table loans or redundant invariant/source snapshots.
- [`modules.producer.Attempt`](../../native/motorola68000/amigaos/assembler/modules/producer.asm)
  owns private compilation, replay, declared-section capture and cache hydration.
  Publication binds the object and appends one occurrence; configured dependency
  rows come from the current source-program request on both cold and cached paths. Its compiler context is first for
  lifecycle identity. It borrows root services through Session, preserves the
  pre-admission fallback boundary, and treats failure after admission as fatal.
  Compiler status and root-reactivation failure remain distinct. `release`
  frees owned allocations and clears compact compiler/request/frontend borrows;
  dependency input is always a bounded row/name view, independent of seed scope.
  Inline name/span identity survives retirement. Driver operands retain the
  actual attempt base plus numeric field offsets for relocation; no address-valued
  equates or shadow identity storage are needed. Request construction uses a
  temporary stack packet, copied by `begin`. Compilation/provider use
  remains sequential per shared session.
  Compiler/interface publication is one fixed typed protocol: compiler borrows
  `interfaces.Attempt` and directly seeds/closes/seals it. Only initialization,
  binary replay and inventory retain actual producer lifecycle callbacks. There
  is no optional service table or opaque adapter state. Public templates hydrate
  on demand; the unused eager whole-module template/name installer is removed.
- [`source.acquisition.State`](../../native/motorola68000/amigaos/assembler/source/acquisition.asm)
  owns readers, include suspension, bounded I/O, capture storage, origin paths
  and path resolution. `readSelected` borrows an actual frontend; module selection
  lasts one logical read across static children. `CONFIGURE_RECORDS` indexes
  captures through the borrowed configuration frame; `BODY` captures for semantic
  replay. If physical tokenization fails, the acquisition result carries the
  TKVM status and zero-based byte offset with the source location. The driver
  can report the one-based column after the configuration frontend retires.
  Package FilePlan execution retains shared file-action validation.
  Its immutable author-path buffer remains the input to relative path resolution;
  no acquisition observer packet is retained. After bounded origin-path
  publication, source notifications borrow the current reader's path; binary
  notifications borrow the selected path after handle transfer and before
  streaming, including streams that later fail. Both paths provide a readable
  `PATH_BYTES` row. The callback receives journal context in A0, path in A1 and
  emitting owner in D1; every register and CCR is preserved around it, and its
  advisory result is ignored. `modules.incremental.recordSource` directly copies
  the path into its own storage and acquires its stamp synchronously; it never
  retains or mutates the borrow. Numeric origins and rebinding remain with
  acquisition's origin map and are independent of notifications.
  Replay/producer borrow stable origin/capture descriptors; no owner state is
  swapped. `endConfiguration`
  detaches frontend/configuration borrows before that role retires.
  `retireCaptures` rejects live readers/handles or pinned views, then empties raw
  capture storage before frontend completion. `retireReaders` releases I/O and
  roots separately; origin filenames remain available until `finish` for final
  diagnostics. `lineView` exposes existing raw bytes only for a matching physical
  origin/line and live buffer; unavailable text is neither retained nor reread.
- [`source.program.State`](../../native/motorola68000/amigaos/assembler/source/program.asm)
  owns candidate planning/traversal, declaration indexing, the stationary
  configuration frontend/graph, configured module order before root macro
  execution, and one residual work schedule. Records are appended in that
  order; `SELECTED`/`ENTRY_FILE` retains root eligibility and `ModuleStarts`
  retains execution boundaries. No later pass reorders packed source records. `run` directly
  coordinates acquisition, configuration, publication and retirement. Planning
  does not expose a separate input-plan/discovery owner or file/ready events.
  Each 32-byte `Work` row stores a capture extent, physical file/line, module-name
  offset and dependency-row extent; spellings and dependency names use offsets
  in owned pools. A synchronous `View` supplies the work row, pool bases and the
  correct seed scope. Streaming uses live configuration; residual publication
  uses the seeded root after configuration retirement. The callback copies its
  immutable request into `producer.Attempt` and must retire all semantic/cache
  borrows before return. Success precedes graph acknowledgement and permitted
  capture retirement; callback failure retains unacknowledged work. Residual
  rows/pools and root configuration are materialized before configuration is
  detached and freed. Root/private frontends remain stationary. `finish` refuses
  to free configuration while acquisition still holds a live lease and retains
  precise physical diagnostics after cleanup. Publication consumes the
  producer request's original line, independently of controller diagnostics.
- `source.paths` owns bounded normalization/authorization scratch. Request path
  buffers and root tables are explicit borrows; the service performs no I/O.
- `source.captures` owns capture storage, regions, numeric extents and the
  temporary line arena. A region view expires on append; pinned data leases are
  released using their original offset while preserving consumer status/CCR.
  `retireAll` checks the capture store's physical pins before clearing payload,
  regions and temporary storage; refusal preserves the live borrow and latches
  the lease violation. The borrower may release and clean up, but must not keep
  processing through that failed store.
- `source.record_sink` appends through a resident or paged destination and tracks
  compact origin runs only. It borrows the destination and its backing store; it
  does not own configured file spans or free either destination.
- `source.replay` owns a semantic cursor, location, pending requests, suspension
  and control state for one actual frontend. Root and private replay use distinct
  states and record destinations. `frontend.Frame.SourceContext` identifies this
  live owner; `SourceControlContext` identifies its lazy loop-slot owner. Finish
  before releasing the borrowed frontend. Private replay rejects unsupported
  file actions before queueing or I/O.

The emitting file, active captured callsite, authorizing definition origin and
physical reader position are distinct identities. Child acquisition and asset
stamps use the emitting file. Path authorization uses the definition origin.
Source provenance uses the active captured callsite. Nested child execution
preserves the parent cursor and live loop state, and failure retains the child's
location for diagnostics.

These changes remove private replay's frontend/record/provenance swaps and its
17-scalar snapshot, plus the former configuration/semantic frontend and graph
swaps. The remaining driver controller owns root assembly phases and borrows
completed views for output; it does not impersonate those service lifetimes.

## Driver incremental reuse

Source acquisition/configuration always runs through `source.program`. There is
one ordinary publication path and per-module incremental lookup; no separate
closed-cohort schedule, root-capture hydration or origin-table adoption survives.
Module cache hits still skip private compilation and transfer the validated
stored object into the existing registry.

`modules.incremental` checks the actual source/dependency timestamps, exact
input key, complete persisted-origin guards and image bounds before
`modules.producer` validates imported entities and binds declared sections. The
key describes the actual package/tool/root settings, incoming parameter rows
and arena, section/map state, configuration spellings consumed by seeding and
ordered configured provider names. Raw lexical IDs alone do not identify those
spellings, nominal types, struct members or map leaf boundaries. Provider rows
and their name pool remain borrowed with explicit byte bounds.

The current configured dependency rows are not copied into a second sidecar.
A miss can fall back before semantic mutation; failure after admitted hydration
is fatal. Publication validity is cleared before replacing the shared OFMI object
and published last. Old OIC1, missing, torn or invalid OFI metadata causes an
ordinary per-module miss. The current OIC2 header retains container integrity
and exact bounds, with a guard-byte extent for its final sparse tail.

The sparse guards cover every nonzero stored template `Def.Origin` and optional
statement `Row.Origin`, in the actual OFMI carrier order. Each guard contains
its numeric slot and exact current path bytes; the zero no-origin sentinel has
no guard. Reuse walks the validated object before hydration and requires the
complete guard sequence. Missing, extra, truncated, shifted or changed guards
reject reuse. No complete source-origin table is placed in the key.

The shared lexical journal, revision references, reset/rebase protocol, lexical
and origin dirty tracking, and source-path change notices are removed.
`symbols.lexical_store` retains copied lexical entry/name access and its existing
semantic storage-failure behavior. Acquisition still supplies successful
source/asset stamps to the cache session and owns current origin paths.
`amigaos.dos.Fib` remains the shared public OS directory-entry layout used
by source enumeration and file stamp checks.

## Capacity of native memory blocks

A caller can ask [the block allocator](../../native/motorola68000/amigaos/platform/memory.asm)
for ordinary, bounded or exact growth. An ordinary request can reuse a
block that previously grew past the default limit. A bounded request tests
its own limit first. An exact request enforces the default limit first.
The latter two can therefore reject a request even when the bytes fit.

The common successful return changes only D0 and the condition codes.
On a miss, ordinary growth uses the bounded policy with the default limit.
Exact growth still rounds to eight bytes. Growth preserves the old block
until allocation succeeds and copies only the used prefix.

## Shared byte paging

`platform.paged_store` owns dense byte offsets, stable numeric leases, optional
scratch backing, dirty writeback, buffer reuse and checked retirement. It has no
assembler or target semantics. `platform.scratch_file` owns its DOS transport.
Capture, prepared records, lexical names and lexical entries use independent
states, budgets and lifetimes over that same implementation. Payload pointers
remain within leases; directory rows may move on growth.

Acquisition and release by offset share one lookup for the containing row.
Acquisition also checks residency and limits the span to live bytes before
the next retired interval or row end. A copied read keeps its pin from
acquisition through the last byte. The copy loop makes no calls, so its
directory row stays valid for release even when a short read is rejected.
Leases returned to callers use numeric handles and are checked again on
commit and release.

Logical lookup absence returns through D0/CCR; storage and lease failures also
record a reason. Consumers must check status, not infer success from a zero
reason field. Record views own bounds/EOF policy and lexical storage owns its
sticky semantic failure boundary.

`symbols.lexical_store` owns copied lexical APIs, the canonical identity bridge
and sticky failure status. Each resident eight-byte bridge row holds a path ID
and a spelling ID. Checked identity multiplication locates fixed-size semantic
rows. The bounded text budget is 64 KiB for ordinary scopes and 256 KiB for
configuration. Adaptive retention can use up to 1 MiB of spare Fast RAM.
Entries stay in the shared pager's RAM chunks until lexical release, even after
name retirement. Each 32 KiB chunk holds 910 whole 36-byte entries. The logical
limit of 65,535 entries permits up to 2,392,064 payload bytes per owner, plus
directory metadata. Simultaneous scopes share the process budget.
`scope_layout.INDEX` owns its numeric block index independently. RAM-only
compiler and library owners retain their existing route, and the final ordered
execution stream remains contiguous.

Import resolution can reuse a checked canonical path and the entry's own
length. Each lexical session has 64 eight-byte slots indexed by entry ordinal.
Reads check the full index and confirm that names remain live. A write evicts
its slot before requesting a mutable view, even when that request fails.
Aliases follow the stored spelling ID. These slots contain no page addresses,
binding results or declaration flags.

## ASCII spelling comparison

The source frontend, output metadata, module readers and producer, lexical
paths, iterator lookup, statement heads, section preparation and source entry
selection use `assembler/ascii_equal.i` inside private routines. It compares
equal-length byte spans and folds only ASCII letters.
Both pointers advance through the last compared byte, so the frontend can
check exact case backwards on a match. Callers own register preservation,
length checks and visibility.

Section preparation reads each spelling into its own buffer. A grammar word
and a previously copied name use the same comparison against the next source
spelling. Qualifiers are still checked before admitting grammar words. Literal
section and region identities in layout keep their case-sensitive rules.

The stored reader validates and reads the full name before comparing. A bare
query can match a longer name only at a dot boundary. Since the query contains
no dot, a matching suffix must be the final component. All rows still
participate in ambiguity detection.

`symbols.name_paths` hashes each component as it scans the original span.
On a potential match it compares that span with the leased text. Full source
spellings use exact byte equality. The node key distinguishes these two
operations and both use plain pager offsets. A miss supplies the key and hash
for insertion. Insertion checks the current bucket after any growth. A short
lease fails the request, and every acquired lease is released even on a
collision or a short read.

## Lexical session source organization

`assembler/symbols/scopes.asm` owns one lexical session and its public ABI. Its
literal facets share that module's state, private routines and code section;
they are source navigation boundaries, not independently callable modules.

| Facet in `assembler/symbols/` | Responsibility |
| --- | --- |
| `scope_session.i` | Session/file lifetime, identity allocation and common name binding. |
| `scope_bindings.i` | Occurrence plans, member proxies and name availability. |
| `scope_operand_identities.i` | Package-provided register identities and temporary iterators. |
| `scope_configuration.i` | Configuration statements and typed snapshot transfer/remapping. |
| `scope_records.i` | Ordinary record lowering, earlier references and updates. |
| `scope_completion.i` | Staged finalization, forward binding and nominal identities. |
| `scope_declarations.i` | Module authorization, labels, repetition and scope declarations. |
| `scope_lookup.i` | Name composition, lexical hash lookup and keyword lookup. |
| `scope_templates.i` | Directive classification and declaration-context template binding. |

The owner retains imports, layouts, the directive table, statement-role handling
and conditional debug metadata. Preserve facet order: public/private visibility
and emitted instruction/table order cross these boundaries. A nested `VIEW`
frame owns its entry copies; publish updates before rereading, and never retain
backing-store pointers across growth. Configuration and templates reuse the same
name binder rather than implementing separate lookup rules. Independent module
extraction would require an explicit state/ABI design; literal inclusion does
not provide that isolation.

The last usable source identity depends on both the word-sized count and the
package base. At either limit the binder looks up existing paths without
inserting new components or edges. It passes the same parent path in both
modes. This keeps a failed child lookup from consuming spelling storage or
resolving a same-named root binding. Table reservation checks both limits
again before any new identity can be published.

Directive classification checks the configured end directive first. For IDs
below the source base, the scope can reuse the last package ID and its shared
keyword role, including a successful dictionary lookup with no matching role.
These two words belong to preparation scratch. A new session, release or
package attachment invalidates the pair even when a capsule address is reused.
Failed reads and source-bound names stay outside this lookup. The maximum word
ID can be a source identity and never identifies a package entry below the base.

A dotted namespace opener binds each component through `bindCanonicalOrigin`.
The scope view holds a copy of the original spelling while the store grows.
The first component uses `KIND_NAMESPACE`. The remaining components use
`KIND_NAMESPACE_PART` so one `.endnamespace` restores the enclosing scope
and its visibility. Both early and deferred lookup follow the same lexical
parents as they would for nested declarations.

Name composition distinguishes an oversized owner-qualified candidate from an
invalid source spelling or storage failure. For source binding, the existing
identity allocator can retain an unindexed bare occurrence with its original
lexical owner and a zero leaf offset. It uses the existing `ScopeKind` field's
`KIND_LOOKUP_ORIGIN` marker; no entry/state layout changes. Canonical binders remain
strict. These origins cannot claim value, template or scope declarations, and the
marker predicate excludes import/binding proxies whose `ScopeKind` has a different
meaning. Earlier lookup and member-prefix lookup skip oversized candidates through
their existing parent walks; ordinary completion still owns final targets. Shared
directive classification reads the same bound leaf without a frontend special case.

Actual import admission returns the canonical identity for an alias or a unique
full imported path, including an undeclared complete member spelling. Scope
occurrence capture uses that identity before checking local declarations. Its
imported plans retain the canonical spelling and a global lexical origin, so
ordinary prefix lookup and later whole-name finalization cannot recapture an
alias-local declaration. If the complete imported target is absent and no
canonical prefix supplies a plan, capture can project fields from a bare
lexical value whose name matches the first component. Only that base uses
the original lexical scope. The proxy retains the canonical whole name,
including for forward completion and visibility checks. A local dotted
declaration cannot replace a missing export. Without a member plan, the
original source ID still passes through ordinary import resolution and
visibility diagnostics. Failed
routing leaves the original reference deferred without selecting a local fallback;
inactive occurrences are not rejected prematurely. Sticky provider failures remain
fatal. Forward completion delegates to this same capture path rather than
repeating a lexical shortcut. The capture frame adds eight stack bytes; persistent
state is unchanged.

The scope binder returns the interned query path in A0 alongside the selected
identity in D1. A remapped target can have a different path. Unindexed lookup
origins return zero. Global import binding clears the owner for the call and
passes the query path in D0 to the provider, with the original spelling in
A0/D2. An indexed origin can instead supply a null A0 and let the provider read
its spelling after prefix selection. Both paths check current declarations,
visibility and provider state. No borrowed text pointer survives the call.

Lookup-only `imports.qualifiedTarget` remains shared by ordinary qualification
and prefix probes without a configured dependency provider. Shortened probes
bypass the full-name route cache. A full non-alias hit for ordinary lookup
can proceed directly to the indexed path. Publication already checked that
the first dot lies within the immutable name after a nonempty prefix. Alias hits
still split the path. Admission rescans a zero-alias hit because the cache
does not distinguish a unique imported full path from an unclaimed local name.
The existing four-byte resolver local holds mode bits. Cache keys and rows
are unchanged. Import routing, visibility, provider admission and numeric
plan construction retain their existing owners.

Stored template admission reuses the existing scope/import resolver. Preparation
includes leading-dot heads in its guarded source-head admission probe, so an
ordinary qualified macro call need not depend on a selected import having loaded
its definition. Capture, skip and inactive condition guards precede admission.
Import visibility and provider hydration stay with their existing owners; no new
resolver, state or CPU-specific dispatch is introduced.

Cold imported macro calls enter the same resolver from the template owner's
selected active-call boundary. If no local candidate or installed alias exists,
a configured dependency provider may admit the selected facet. This boundary
runs after emission has returned, with no live definition/body pointer. The
private synchronous resolver wrapper parks invocation depth, retains numeric
frames and cursors, and restores depth on success or failure. The existing
closed-template installer still requires an idle session; appended pools and
counts remain current when execution resumes. Admission can relocate the plan
arena, so the owner reloads the active call plan from its existing stable token
handle before argument binding. Capture, skip and inactive guards remain ahead
of resolution. No public suspension API, new session state or alternate provider
path is introduced.

Captured composed call heads reuse the template owner's deferred-call role and
ordinary captured argument plans. Preparation shares its bounded logical-token
projection with head-policy selection, collapses only the call prefix, and maps
descriptor ordinals back to the original rows. A grammar-only placeholder gives
the shared descriptor VM an ordinary name without binding the unresolved spelling;
argument rows and opaque spelling stay intact. Template emission copies the dot
separately, then uses the existing composite expansion and scope binder. Generated
argument parsing and call-plan reconstruction retain their existing owners.
The adapter adds four session scratch bytes and a bounded 1,410-byte temporary
call view; no VM contract, persistent format or CPU semantics change.

Unscoped repetition uses one normalized-record label/declaration check in
`language.declaration.requireUnlabeled`. Runtime repetition and selected source
repetition retain their own loop stacks and invoke that same check only for
active ordinary records under an unscoped owner. Preparation runs its existing
source-control callback after declaration normalization and conditional selection,
before metadata and scope publication; macro hygiene markers bypass it. Source
control compares its selected depth with the lexical loop depth and defers to
runtime when an inner retained loop owns the record. No new loop state, callback
or source scan is introduced. Nested scoped loops, skipped branches and zero
iterations retain their existing ownership and activity semantics.

## Reviewed assembler dependencies from VM/package owners

The import guard rejects `opforge.cli.*` and `opforge.assembler.*` dependencies
from VM/package source by default, with these **six exact source/import pairs**:

| Consumer | Permitted assembler import | Actual use |
| --- | --- | --- |
| `vm/exvm/runtime.asm` | `opforge.assembler.source.records` | Numeric token/wire sizes, offsets, kinds and qualifiers; no source-owner calls. |
| `vm/exprvm/values_runtime.asm` | `opforge.assembler.values.values` | Typed owner arena, work storage and scalar/compound services, including mutation/rollback. |
| `vm/exprvm/values_runtime.asm` | `opforge.assembler.values.records` | Typed record validation and projection. |
| `vm/exprvm/values_runtime.asm` | `opforge.assembler.values.structs` | Nominal structs and assembler literal policy. |
| `vm/exprvm/values_runtime.asm` | `opforge.assembler.symbols.bindings` | Typed symbol cells, binding lookup and declaration state. |
| `packages/validation.asm` | `opforge.assembler.layout.state` | Calls `state.validate` to validate package STVM tables. |

Paths in this table are relative to `native/motorola68000/amigaos/`. The five
semantic edges are existing boundary debt, not wire-only dependencies or
permission to add further assembler services. Relocating those services requires
separate design and caller migration. The wire exception likewise requires review
if its use changes from constants to executable services.

Exceptions attach to the defining source file, not its entire include closure.
A helper added to an exempt consumer cannot inherit that exemption. An exception
whose source/import disappears fails the check until reviewed and removed.

Two owners retain exact **possible import sets**, independent of order:

- `cli/entry.asm`: driver, CLI arguments, input and target owners.
- `packages/loader.asm`: catalog, format, validation, platform memory and the gated
  debug memory-profile import from `memory_telemetry.i`.

Unexpected, missing or duplicate imports fail. This preserves the narrow Shell
entry and acquisition boundaries while accounting for conditional instrumentation.

## Requests, callbacks and storage

VM requests carry bounded program/token/output spans, numeric identities and
explicit service/context pointers. EXVM compiles package-controlled grammar
directly to caller-owned ExprVM postfix output. Its bounded scratch holds fragment
starts/deferred identifiers and accepted field-classification events, without an
expression tree or separate lowering stage. Scalar compilation retains compact
operand IDs and folding; compound expressions use canonical typed output. The
same executor's classification policy supplies postorder field events to source
binding without imposing evaluator restrictions on grammar-only classification.
No source pointers or scratch borrows escape compilation.

The 68020 EXVM executor keeps the program cursor in A2 between the
validated start in A3 and exclusive end in A4. It checks each operand
before reading it, including both bytes of a conditional target even
when the branch is untaken. Targets and return offsets are unsigned
16-bit offsets from the program start. Nested expressions restore the
outer cursor and share the remaining step count in D7. Public register
preservation, capacity errors and the order of budget checks are unchanged.

PRVM emits requests/continuations rather than invoking assembly orchestration.
Statement invocation queries canonical closed definitions through existing source
exposures instead of constructing caller-wide scope/name/plan arrays. The source
owner selects the longest keyword and latest imported exposure, deduplicates
aliases and offers local overloads in declaration order. Shared PRVM owns head
grammar, prefix comparison, matching, scoring, ambiguity and numeric fallback.
Normal selection completes before fallback is derived; ambiguity is terminal.
One execution arena retains the head and bounded complete-key scratch across
facet reuse. Selection returns stable handles and ends plan borrows before
argument processing can change producer storage. Public VM operations validate
mutable/readonly separation before writing state or charging the shared budget;
internal source packets rely on their sole execution owner's disjoint pools.

ExprVM's string-provider configuration and PRVM expression handoff are
explicit service ABIs. Their callers own provider validity, register/status
contracts and storage lifetimes. An indirect callback does not create permission
to hide orchestration inside a generic interpreter.

Borrowed views must not outlive their backing owner, a view transition or producer
retirement. Stored module payloads/interfaces use offsets and local identities;
process pointers remain transient. ExprVM's string provider remains session state;
removing scalar execution globals does not establish global reentrancy. The typed
evaluator's arena coupling is the retained semantic dependency above, not an
isolated stateless evaluator.

`vm.exprvm.values_runtime` owns the single expression execution loop. Scalar
entries borrow 172 bytes of caller scratch, accept no value owner and allocate no
heap; typed entries retain their owner-backed workspace and descriptor arena.
Both scalar formats use the current full-width Low/High symbol cells. Scalar
depth eight, provisional numeric values and detailed errors remain distinct from
typed depth 128 and unavailable values. Compact storage and caller-side type
classification remain. Canonical scalar input must end at its supplied bound,
as production folding already required. No superseded raw interpreter or
last-result singleton survives; results return through the request and registers.

Scalar unary/binary arithmetic has one implementation in ExprVM runtime. The
shared expression loop and assignment evaluator call those same operators;
assignment calls do not construct and execute synthetic scalar programs.
Direct operators do not touch expression scratch. Source line
acquisition/replay belongs to the assembler; obsolete standalone PRVM line-routing
and line-iteration facades are removed without changing the core executor or its
expression request/resume contract.

The module provider owns a per-consumer directory for matching registered module
names. Bucket heads and links contain offsets into the append-only registration
table. The scope still owns all spellings. Lookup tries prefixes ending at a dot,
longest first, and verifies each hash collision against the lexical entry using
the normal ASCII case folding. Equal names retain their registration order.
Adding a registration invalidates the directory. Sealing or releasing a
consumer frees it. The directory requests 1,024 bytes plus four bytes per
registration, rounded by the bounded allocator.

If that allocation fails, the provider uses the scan and its optional 64-entry
route memo for that generation. Both paths restore the same module selection
before resolving the entity or template. The prefix directory is always attempted;
there is no compile-time reference selector. The provider's possible `hotspot_profile`
import comes from conditional instrumentation.
The interface reader's conditional hotspot import instruments export-name row
scanning and follows the same observational-only boundary.

Each VM's intended endpoint remains one consolidated current v1 contract, with
native execution assuming that contract and retaining container/bounds checks.
PRVM has been consolidated. Other retained version checks/dispatch are listed in
[current parity gaps](../plans/native-runtime-reset.md#structural-and-language-boundaries).

## What the checks prove

`check_native_runtime_boundary_contract.py` discovers all `.asm` and `.i` files
under `vm/`, `packages/` and `platform/`, checks their literal include closures (including
helpers outside those directories), and checks the two retained owners. It scans
possible `.use` edges in conditional and macro bodies, matching namespace
boundaries rather than loose name prefixes. Module owners must be imported rather
than textually included. Missing sources, cycles and unsupported include forms
fail closed. New files do not need registration in a frozen source list.

This is static import enforcement. It does not prove callback behavior, alias
use, direct fully-qualified symbol access, absence of mutable-table writes or
runtime semantics. Source review remains necessary. The inventory pins reviewed
source/include contents; the [ownership guard](native-runtime-no-growth-guard-v0_1.md)
checks selected routine growth and module provenance; the CPU boundary checker
remains the CPU-vocabulary authority.

Run `python3 scripts/workflow/run_native_porting_quality_gate.py` for the combined
native checks and format check. `--staged` is passed to change-oriented checks;
import boundaries and the inventory always inspect their complete current scope.
The gate does not launch FS-UAE or make a fresh native-completion claim.
