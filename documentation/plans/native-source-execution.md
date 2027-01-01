# Resumable native source execution

Status: named preparation-known acquisition and the private frozen-input assembly
lifecycle have focused native proof. Growing-source execution remains a design
target.
The [completion plan](native-runtime-reset.md) records current evidence and completion order.
The active [structural simplification plan](native-structural-evolution.md) maps
current coordination and its proposed replacement; it preserves the execution and
lifetime requirements here and does not enable growing-source execution.
The [module object contract](native-fragment-preparation.md) and
[capture/retirement reference](native-lazy-preparation.md) describe maintained
storage and publication. That storage is distinct from growing-source execution;
it does not relax the requirements below. Measurement and corpus paragraphs
here identify earlier source snapshots; current product fit and parity status
are owned by the completion plan.

The 2026-10-12 frozen static-acquisition image completed all 86 unchanged opcore
roots: 32 positive roots matched every requested Rust artifact exactly, 36
expected negatives rejected with diagnostics (without exact diagnostic parity),
and 18 positive roots exited 20. Four roots improve over the prior combined
binding audit and none regress. Static includes now contribute module declarations
and `.use` edges before graph ordering. That image rejected runtime and expanded
includes that changed the module graph.
`syntax.asm` reaches sparse `.org` emission on line 196. The 174.33-second test
includes host preparation and harness overhead and is not performance evidence.
This corpus result does not qualify growing-source
acquisition, live-PC/placement controls or dynamic binding ownership; those remain
separate focused proof requirements.

## Responsibility boundary

Active acquisition must use real assembly state when its guards depend on the
program counter, selected instruction sizes or section placement. Preparation's
known-value evaluator must not become another assembler. Keep the existing
shared expression compiler, statement dispatcher, data emission, encoders,
repetition snapshots and section/mapping owners authoritative.

`binary_source_cursor.i::drainPrepared` already provides a useful boundary:
publish a complete numeric record, execute it, then resume source acquisition.
Retained numeric captures supply replay; original text remains tokenizer and
diagnostic input. Selected acquired imports and complete sibling declarations
feed the existing module scheduler in a fresh preparation. Scope binding and
semantic replay confirm the selections before output is published.

## Sequential pipeline activation

The native package builder lowers every target in a catalog with one ordered
name seed. BS55 records its domain identity and a shared dictionary capacity.
Each package supplies its own grammar, qualifiers and candidate rows. A CPU
argument has a dedicated dictionary role, so accepting catalog aliases does
not change ordinary statement and value binding.

Preparation activates a package after it recognizes a selected `.cpu` record.
The existing loader validates the destination and compares its domain and TKVM
bytes before publication. Matching tokenizer bytes preserve captured lexical
rows. The frontend refreshes package views in its stationary scratch and keeps
the live symbols, scopes, stream position and template frames. Template
expansion uses the existing optional lexical recipe after a switch so a body
can bind under the invocation package.

The prepared `.cpu` record carries the canonical numeric CPU name. Every
complete layout sweep starts with the initial package and applies the selected
records in order. A different CPU renews the candidate-range lease and every
executed directive resets the runtime profile. The driver retains one acquired
package per reached CPU and retires the lexical portions with the frontend.
Private compilation still defers a foreign CPU directive to shared replay.

The sequential FS-UAE matrix has 17 exact Rust artifact matches and three
expected rejections. It checks a 65C02 round trip, shared symbols and instruction
eligibility, macro bodies, defaults and nested calls, and a switch inside an
include. The unchanged `expr_syntax` root matches Rust HEX after the 65C02
zero-page indirect and absolute indexed indirect modes gained the MOS
family's existing byte and word projections. The last package remains active
when a macro or include returns.

The source cursor uses the frontend's packed `.cpu` parser to recognize a
possible target change in a branch or loop. It reuses the live branch callbacks
and existing loop selection. The frontend acquires the package only when replay
reaches the directive, then binds subsequent statements under the new target.
Sizing and emission use the prepared CPU records and verify decisions taken
with the live PC. A same-target directive leaves ordinary branch and loop
replay available.

When a flat `.match` selector lacks a preparation binding and the envelope has
only CPU effects, preparation retains its numeric branch records. The frontend
keeps the current grammar for those statements. Layout selects the arm through
its existing forward-value replay. If sizing reaches a switch whose package
is absent, the lookup returns a request to the driver. The driver lets the
sizing session retire, admits the package through the ordinary loader, and
restarts layout on the same prepared records. An unavailable guard cannot
authorize a target-changing directive in a provisionally visited arm.
The driver retains the initial capsule's dictionary for this path. File
actions still require selection during preparation, and switches require
matching tokenizer programs.

Region preparation checks the literal bounds against the package active at
the `.region` directive. The prepared record carries the existing numeric
bounds. The placement scan checks range order, overlap and alignment from that
record. At the end of a complete traversal, final placement checks both the base
and inclusive extent against the reached package, then the assembler restores
the initial package for the next pass.

## Source output option execution

Selected `.output` directives borrow the frontend's existing lexical rows only
through their scope dispatch. The shared descriptor service supplies complete
operand ranges; EXVM constructor observations distinguish text, expressions and
root equality options. Original numeric spelling remains available for textual
boolean/numeric policy. The text projection reuses existing wrapper framing to
retain complete expression RHS groups; it does not change AST categories or
introduce another expression parser. Authorization still belongs to the existing
scope owner, including inactive-source handling and macro-scope rejection.

`prepare.output_metadata` produces an owned semantic draft. The section owner
reuses its slot and Hunk selection rules, staging both descriptor and section
state before publication. Existing flat records carry static options; expression
records retain bounded ordinary compiled capsules. A labeled output wraps an
ordinary label declaration and its descriptor. Shared payload validators and
existing ID-remapping paths own their framing.

`output.control` resolves capsules against the actual assembly context at each
selected directive, using the shared scalar evaluator. Each complete sweep
rebuilds the output owner's descriptor block; suspended advances retain it.
Successful final execution leaves canonical descriptors for the existing artifact
writer, so later mutable updates cannot change earlier option snapshots. Assembly
pins the borrowed block identity; output retains and releases its allocation.
Ordinary labels between sections use the restored ambient PC with absolute
provenance, through the shared label path.

Flat artifacts reuse the existing bounded span adaptation and streaming generator
for contiguous/concatenated data, explicit image ranges, fill and PRG load address.
This output-specific execution path does not implement growing-source acquisition,
listing or the remaining metadata directives. Qualification is
recorded in the [completion inventory](native-runtime-reset.md).

## Output occurrence provenance

The prepared-record sink retains fixed 16-byte declaration and scope rows with
their exact TKVM spelling bytes. Each row uses the final record offset. Equal
offsets preserve the producer's event order. The sink reserves both side
tables before appending either resident or paged records. The driver retires
both tables before assembly when no map requests symbols.

Template plans retain prospective declaration spellings through the same
capture, clone and closed capsule paths as their bodies. A leading name outside
a call recipe's argument span is stored in a separate bounded span of the same
plan. Expansion substitutes explicit and default argument text through the
existing binder. Required lexical recipes supply their existing selected source
view. Declaration classification confirms each occurrence before publication.

The final assembly traversal observes successful declarations and scope
boundaries. It uses one association from each active numeric ID to its
occurrence. Updates keep the declaration's spelling and visibility. Scoped
iterations restore their associations while keeping collected rows. The
traversal-wide display counter assigns the anonymous scopes required by Rust.
The collector borrows completed scalar and compound projections from their
value owners. Map sorting and visibility filtering remain in the formatter.

Private module compilation uses the same sink and collector. Its output rows
carry distinct declaration-owner and fragment-relative facts into OFMA. The
linker applies fragment placement and block selection before publishing the
rows to the root map. Modules with caller-dependent anonymous numbering or
unproven relocatable aliases use the existing source replay path.

Exact geometry names now live in the section owner's bounded bank, separately
from folded source-symbol identities. Original names come from the selected TKVM
source spans; decoded string leaves retain their existing projection. Physical
and captured lines borrow their owned spelling. Reconstructed lines use the shared
fragment tokenizer's caller-buffer entry, so no private stack pointer escapes and
materialization happens once. This adds 1,048 bytes of frontend scratch per session;
there is no new heap owner or retained raw-line archive. Incremental concrete-map
keys use the same exact names; logical keys retain folded identity. Configuration
capture uses the same binder with a synchronous original-spelling view. Its owner
clears that view on advance, publication and every exit; the pure acquisition
binder remains available without a syntax borrow.

Import-map suffixes reuse the shared balanced token scanner, skipping complete
parameter/selection groups. The section owner stages its existing state prefix and
publishes only a complete list; seeded maps retain one-use replay matching. The
576-byte work frame holds the staged prefix and at most eight logical keys. No new
heap owner is introduced. Duplicate logical keys reject during parsing; reached
target conflicts belong to selection, not declaration admission. Each import
retains its own mask of map rows, including imports with no mappings.

#### Reached logical sections

The source block index keeps storage inclusion in `Span.Live`. A reached address
claims its exact section. A reference to a scalar or an inner label also reaches
the enclosing block entry, which can occupy a different section. Unowned bytes
stay in their section. An unreferenced address creates no mapping claim.

For source graphs with logical sections, the driver captures numeric identity
and import facts before retiring the frontend. One discovery sizing session
executes the complete stream with unmapped destinations. Each sweep records
successful labels through the existing assembly declaration path. At the sizing
frontier the block index resolves deferred full IDs through the same executed
candidate selection used for expression evaluation. This distinguishes a
conditional address from a shorter compound-value candidate in the same block.
The driver releases the discovery session, applies the selected destinations and
block omissions, and starts final assembly with the original seeds and parameters.
Both sessions use the existing bounded sizing and replay checks.

The selector ranks names before lexical retirement and scans numeric operand
records when it visits a unit. Root references run in descending name order and
children in ascending depth-first order. The importer follows references within
a provider and changes at cross-module edges. Each matching import participates
in coverage and target checks, including unused aliases. The prepared record
boundaries retain their publishing module so unowned operands have an origin.
Stored objects keep their existing ownership traversal.

An exact same-name default can share storage with a compatible concrete
declaration in the root importer. An explicit map to an exact slot with a
logical declaration is invalid. When source and target differ only by case,
Rust skips mapped appending and each exact slot retains its own extent. Final
layout receives these routing decisions after the claim owner checks conflicts.
Hunk selection checks unresolved logical slots against the selected output order.

The selector retains numeric facts per identity and rescans the packed records
for reached units. The focused cases exercise traversal order and output. Peak
memory and runtime on large logical graphs still require measurement.

### Successful flat and placed listings

The compact CLI accepts an optional listing name independently of its
record or binary output kind. Source listing metadata goes through the
same counted PRVM program and selected-target settings as HEX metadata.
The output metadata resolver shares extension and relative-path handling
between both text formats.

A CLI listing enables exact source retention on the first preparation.
When effective metadata first requests a listing, the driver releases
the discovery attempt before using its existing entry point for one
recording attempt. Only the recording attempt supplies records and
metadata for output. It uses reference replay so stored objects and
configuration programs cannot substitute for authored source. Ordinary
assembly keeps the existing capture and incremental paths.

The recording attempt stores whole spelling in the existing capture record
view. Replay copies selected spelling into a listing-only pager while the
capture lease is valid. A display row associates source text with a
half-open prepared record range. Comments, blanks and metadata can have
empty ranges. When the template owner consumes a definition line, replay
omits its display row and publishes the same empty prepared record.

For a macro call, the template cursor supplies display text and line numbers
for the existing scope opener, body records and scope closer. The fragment
binder uses the captured spelling and the same argument bindings as execution.
Ordinary numeric body records keep their existing preparation path. Replay
copies the generated spelling into the same listing pager before publishing
the corresponding prepared range. Scope markers use the call's physical
line. Expanded body rows keep the line numbers of their definition.

Segments and statements use the same template cursor and body spelling.
A labeled call passes the label and the first substituted body line through
the ordinary tokenizer as one line. An empty labeled call publishes its
label at the call origin. Display substitution uses the same statement
capture bindings as execution, including repeated capture names.

The final traversal attaches initialized data, scalar values
and reservation extents through existing emission and statement owners.
The listing uses the same completed symbol observations as the map and
shares ordinal sorting. It uses the record writer's validated sparse
image iterator for the generated bytes at the end of the listing.

For retained unscoped `.for` and `.while` loops, the final traversal passes
its existing loop transitions to the listing owner. The owner copies the rows
visited before each transition in execution order and clears the per-visit
observations before a revisit. Those rows share the recorded source text and
retain its line numbers. The loop controls do not appear as rows. The footer
counts source lines before iteration.

When preparation resolves a branch as inactive, source control observes the
loop roles before conditional lowering discards the record contents. Replay
omits the loop range from the listing and keeps its lines in the footer count.
When layout resolves the branch, the final traversal uses the same skipped-loop
tracking and listing cursor transition. Each visit follows the selected branch.
Ordinary inactive statements still have display rows in either path.

The artifact owner borrows those completed views through the existing
file generator ABI. It keeps one formatted row and the symbol ordinals
for transport. For placed sources, final traversal records the section
transition on its existing display row. Rendering carries the resulting
source slot through later rows, including comments and blanks, and reads
the section's exact spelling from the completed geometry snapshot. The
opening row carries the new section name. The closing row clears it.

Fresh native comparisons match BIN and listing artifacts against live Rust
for flat and placed sources, reopened sections, and loops in placed
sections. The reopened case covers mixed-case
dotted section names and placement in an order different from their source
declarations. The flat listing cases cover nested counted loops, a skipped
zero-count body, and a finite `.while`. Macro controls cover empty, nested and
qualified calls, composed call heads, substituted comments and an unscoped
repeat inside a placed macro call. Deferred controls cover alternating
`.if` arms across repeated visits and loops inside a deferred `.match`.
The runtime cursor also observes `.bfor` and `.bwhile` visits, including
iteration-local scalar declarations and a named collection in a placed
section. Hunk listings read retained section payload for source rows and reuse
placed image spans for the generated-output summary. The declared Hunk
selection still determines serialized payload and relocations. Macro,
segment and statement includes resume the existing template cursor after
acquiring the child. The child rows display their own positions and the
footer counts the template directive. Physical include captures carry
listing provenance for deferred include sites and their child rows.
Configuration discovery keeps its existing file-selection policy.
Physical loop materialization counts the authored extent once, including
a zero-iteration body. Replay displays each executed visit and the
acquired child rows in order. Private iterator initializers and scope
markers occupy searchable ranges without printed rows. The same hidden
publication path counts and displays initially expanded macro, segment
and statement loops with direct includes. Semantic replay observes the
deferred include cutoff per authored module. Later physical calls and
definition rows count as input once, and a nested invocation replaces its
body's input count with its call line. A scanned direct include can mark
the cutoff even when its loop runs zero times. A labeled section boundary
publishes the ordinary label record before the section control in the
same listing interval. The label observes the incoming address and the
row shows the resulting section. The placement preview recognizes an
argument-free labeled close. Calls in materialized loops before the
cutoff and diagnostic rows need additional observations.

### Section export output

Root `.exportsections` uses the existing source output records, plan cursor
and artifact writer. The driver transfers the same exact-name snapshot used
for map geometry. The writer creates the requested directory and uses the
flat output planner's payload view for file bounds. Concrete targets include
mapped appends. Logical sections retain their own payloads and BSS exports
have zero data bytes.

For a Hunk selection with an export request, layout extends the storage
order with the other canonical section slots. Hunk output and relocation
metadata keep the original Hunk selection. Live compiled provider fragments
use the same retention decision as source emission.

### Map formatting and geometry output

The source `.mapfile` directive uses the same lexical projection, record envelope
and output cursor as `.output`. After a map request is prepared, the driver
transfers the section owner's exact-name arena and slot rows to the artifact
owner before retiring the frontend. After final layout, the map geometry reader
supplies each seen section's size and placement, including unplaced logical
sections. The existing layout merge supplies each concrete target's final size.
The map writer uses disjoint parts of the shared stream buffer for the read
context, formatter and text. Symbol requests borrow that completed occurrence directory through the same
formatter callback.

`assembler/output/map_text.asm` formats completed region, section and output-symbol
views through the existing output generator ABI. Its borrowed callback copies
fixed scalar facts and bounded display names into caller scratch; OFMA adapters
must copy row fields before requesting a name lease. The formatter retains only
u32 producer ordinals, sorts symbols by ASCII-folded names with ordinal tie order,
and sorts region/section names case-sensitively. Public filtering consumes the
completed visibility fact. Geometry-only maps skip symbol enumeration.

`assembler/output/numbers.asm` supplies bounded uppercase 4/6/8 address text and
unsigned 64-bit decimal text. Existing output-name suffixes use thin wrappers over
the same primitives. Region used/free facts are supplied by the completed view;
the formatter does not recompute placement or infer fragment identity. In
particular, the full 32-bit region capacity/free value 4294967296 remains decimal.

The focused `native_map_text_host_assembles` check passes plain, debug-only and
telemetry-enabled component assemblies. Plain and debug-only images are equal,
proving disabled instrumentation adds no bytes. The fixture compares all/public/
none and empty output against live Rust `build_mapfile_text`, including 39 symbols,
stable folded ties, expiring lease simulation, 255-byte names, wide numbers and
unplaced sections. Runtime self-checks cover generator/begin ABI, bounds,
failed readers and cleanup. Fresh native execution via `native_map_text_fs_uae`
passes both plain and telemetry-enabled components against their live Rust
oracles. The component tests use supplied symbol rows. The connected map tests supply
rows from actual source and live Rust oracles.

## Assembly session and stable publication

Extract the existing assembly lifecycle into `beginSizing`, `advance`,
`finishSizing`, `emit` and `release`. `advance` suspends only between complete
records at the published frontier. An unfinished control envelope means more
source is required, not successful end of assembly. Finish with the existing
bounded convergence and strict emission checks; remove the superseded traversal
after callers migrate.

Store cursors, loop headers/bodies and inventory references as offsets. Sessions
borrow allocation owners and refresh interior views after growth. Never leave
an expression VM or encoder suspended across record relocation.

The first lifecycle checkpoint pins the full record allocation and assembly
context, including count, value/defined/section buffers, typed owner and member
keys. It stores the traversal cursor as an offset and permits record-budget
yield/resume only against the complete frozen frontier. It rejects a changed
base, partial frontier or relocated context before using borrowed views. This
checkpoint does not support incremental publication or relocation; the existing
branch, repetition and inventory views must migrate before either is allowed.

The sole `assemble` driver now uses these lifecycle APIs; the temporary reference
entry and mode are removed. Twelve fresh collection cases exercise one-record
yield/resume, failed initialization cleanup, premature sealing, invalid
base/frontier, rejection without stealing an active owner and repeated release.
Twelve composed-binding positives and two malformed-name rejections also pass
on 68020 and 6502. The isolated unchanged release control adds 0.76% on one
sample and 952 bytes of linked static storage; peak heap and a current full
self-host are unmeasured. These checks do not qualify actual-state acquisition.

`binary_symbol_storage` now owns Values, Defined, SectionIds and canonical
member keys independently. Growth stages only required replacement blocks,
including an allocated typed-kinds table. It stages allocations and copies before
committing views and Count; failure releases staged blocks and preserves the
published context. Existing cells survive and only appended bytes are cleared.
Kinds remain lazy when absent. Preparation-exported keys and kinds can precede
the first scalar allocation. Count remains bounded at 65,536. A caller-provided
reserve callback follows the normal block allocation ABI and permits component
failure injection; production uses bounded geometric block growth.

The CLI uses this owner, but frozen sessions still reject changed Count or views.
Growing source publication is not enabled. The callable component probe covers
small initial allocations, each of five allocation failures with unchanged
published cells/pointers/counts, prepared keys/kinds, lazy kinds, unchanged and
shrinking counts, successful maximum-count growth and repeated release. Fresh
component and production matrices each pass twelve exact positive cases and two
expected malformed-input rejections. The unchanged release control takes
27.064863 seconds before and 26.944213 after (-0.45%, one sample); linked static
reservation grows by 568 bytes. Peak heap and current full self-host are
unmeasured. Preparation retention and incremental inventory/binding publication
remain necessary before actual-state acquisition can use these growing buffers.

Retained repetition headers and bodies now use offsets, including the pending
header. The PRVM operand was already header-relative. Guard declarations are
reacquired through the stable inventory owner; transient dependency frames are
reconstructed per call. Resume refreshes borrowed views after the existing
frozen-frame checks. Active header spans and body/frontier limits are checked
before publication. The isolated BS35 probe passes twelve fresh collection cases
on both packages, including nested rebasing, truncated headers, overflow/null
bases, unchanged views after rejected refresh and one-record lifecycle traversal.
The production candidate host-assembles at 663,456 image bytes and 688,164
linked static bytes (504 more than the matching storage checkpoint). Its separate
native matrix passes twelve exact positives and two expected rejections on both
packages. The unchanged release control takes 26.848584 seconds before and
27.116166 after (+1.00%, one sample). Peak heap remains unmeasured. No incremental
inventory or source acquisition is enabled, and the public session still rejects
a changed record allocation.

The opt-in growing sizing lifecycle starts with an empty stream and fixed
symbol storage. At a drained frontier, the caller can publish a complete flat
suffix and relocate the immutable prefix. The existing inventory scan validates
only the new bytes. Layout controls, immutable declarations and controls that
require new repetition owners or while snapshots are outside this checkpoint.
The frontier guard query uses the same expression evaluator and previous
statement start address as runtime while. It restores the emission PC and
requires finalized values. Five fresh FS-UAE probe cases on 68020 and 6502
match live Rust artifacts. The probe verifies relocation, rejection before the
frontier is drained, guard evaluation before and after a second publication,
and final emission through the same session.

Root module replay now publishes complete flat suffixes on demand before an
unscoped, file-acquiring `.while` decision. The shared numeric remapper checks
package identities and already-declared, self-targeting labels in the active
module. The live context requires finalized values and instruction selection.
Final binding completion checks the consumed prefix for identity changes.
The normal sizing and emission passes verify the recorded guards at their
prepared offsets, including repeated offsets and the end of the stream.
Later passes use the selected include contents from the prepared stream.

Deferred flat `.if` guards with file actions use the same source publication
and decision transcript. Source control checks the captured branch envelope
through its existing numeric preview and file-action interfaces. Conditional
preparation shares its ordinary arm selection with the acquired result. The
transcript records the guard kind so branch decisions read the current PC and
while decisions read the previous regular statement's start address. Ordinary
deferred branches without file actions retain their runtime envelope.

File-bearing flat `.match` envelopes reuse the branch file probe and the
same live sizing session. Conditional preparation records the selector
once, then evaluates each reached case operand at its current PC. The
existing slot applies low-32-bit equality, first match and default
selection. Subsequent passes verify those scalar observations at their
prepared offsets. Matches without file actions retain their runtime
envelope.

Frozen layout can defer an unavailable retained match operand until the sweep
has recorded later label addresses. The existing scalar observations carry
eligible label values and provenance across the layout reset. Replay verifies
the match decisions and repetition traversal before strict emission. Growing
include sizing and preparation provenance checks use their existing policies.

The same probe recognizes a source include in an already-defined macro
through the existing authored-call preview. The preview borrows the captured
call and removes a validated call-plan trailer from its scratch record before
file classification. Once sizing selects the arm, ordinary macro replay
performs the include acquisition.

The winning `.case` checks its remaining operands for typed value
availability at the same frontier. Replay records successful availability
checks and discards temporary value descriptors. An unavailable operand
leaves the arm selected and marks the enclosing match unresolved. Source
control rejects an authored `.include` encountered before the match closes,
including an include in an inactive arm, before any file is opened.

Fresh FS-UAE runs match all ten flat 68020/6502 controls, including the local
label guard, and both disk-backed controls with a prefix crossing a 32 KiB
prepared-store page. The lifecycle probe verifies decisions at shared offsets
and at the final frontier. It rejects changed and unvisited decisions and
retains the original guard location.

The growing session currently pins its symbol extent and runs within the first
module publication. In a standalone concrete section it executes admitted
fixed-width data at the section-relative cursor available before placement.
The preparation owner normalizes a copy of the prefix and the existing section
and placement scans admit its geometry. The live value cells retain their
section identities. The affine expression proof accepts guards such as
`$-start<2` when the PC and label share a section and its base cancels. The
normal placement owner still computes final origins and extents. The transcript
then checks the same guard at the placed addresses. Both original placed cases
now match Rust in fresh FS-UAE runs. The additional controls verify final
placed data bytes and a false guard with an absent child on both packages.

For a standalone concrete section with an unconditional physical root tail,
replay previews the matching `.endsection` and `.place` from captured source.
Preparation lowers the placement with its exact-spelling name binder and
read-only lookup over the published geometry names. Native layout can freeze
the one placement before sizing its body because its origin depends on the
selected region and alignments. Before acquiring a file, the live session
checks the guard at placed addresses and again at unplaced offsets. The
expression VM uses the existing finalized-value and section checks to
subtract the origin from each direct label as it reads the label. This
leaves the sizing session's published values available at their placed
addresses. Ordinary completion validates the same placement recipe. Its
normal unplaced and placed sweeps both check the acquisition transcript.

The provisional placement checks the 32-bit address domain and the selected
region before replay reaches any `.cpu` controls. The live traversal then
applies those controls in source order and checks each emitted span with its
active package. Complete placement checks the extent against the package
reached at the end of the pass.

The shared alignment handler can advance a growing placed section when the
boundary reads neither the PC nor a symbol and the frozen origin is a multiple
of that boundary. Placed and unplaced addresses then require the same padding.
A placement that would change the padding fails admission before the guard can
acquire a file.

The growing section uses the shared encoder for operand-free instructions
and for a direct or immediate position-independent scalar with an optional
following package register. The operand splitter identifies the shape.
The literal capsule check is the fast path, and the existing expression
proof handles a finalized absolute constant. The growing traversal admits
ordinary self-targeting immutable bindings owned by the active module.
The constant executor publishes literal declarations through the same
finalized value cells and marks their values absolute.

A target-only match can refuse an exact numeric literal. The same
operand-geometry check used by
fixup projection proves other projection refusals when the original operands
are absolute and the candidate has yet to run an encoding stage. This admits
68020 `move.l #$12345678,d0` and `move.l $12345678,d0` even with
higher-priority target or wrapper rules. The growing traversal also checks
the projected values for any selected fixup. It can use an absolute field
resolved from a named literal when the encoder observes neither the PC nor
a relocation. A failed encoding stage keeps the width unproven. Ordinary
sizing and emission check the recorded acquisition decisions.

Fresh FS-UAE runs match all 48 actual-state controls, including flat and
placed direct operands and named constants on both packages. The seven placement and width
disagreements still reject. The earlier immediate-literal slice also
matched eight Hunk PC and target controls against Rust. Its full
338-file self-build on 8 MiB installed Workbench rebuilt 219 objects in
240.60 s, then reused all 219 in 7.82 s. Both builds completed and matched
the live 390,788-byte Rust Hunk and their release bootstrap.

Growing section sizing also evaluates scalar constants whose operands are
finalized at the declaration. The existing affine proof retains a single
base from the active section or proves that the result is absolute, as
with a difference of two addresses in that section. The file guard
consumes that published value through its existing placement checks.

Other operand shapes before a guard, additional section owners, forward
bindings, nonaffine address expressions and new symbol extents need more
publication and sizing support. Sizing that changes the acquisition
decision continues to reject.
`OPFORGE_ACTUAL_INCLUDE_LAYOUT=flat` retains a focused flat subset of the
actual-state FS-UAE regression.

Separate incremental binding publication from final source sealing. Already
consumed references must not be redirected by later import/ancestor rewriting.
Use stable occurrence/proxy identities and existing numeric binding plans;
publish deltas rather than copying entire tables per statement. Final sealing
checks unresolved references. Source controls compile through the shared grammar
and evaluate against the actual assembly Context, without mirroring values into
the preparation evaluator or inventing a provisional PC.

Inventories need begin/append/seal operations. Newly acquired declarations belong
to the current lexical owner. Repetition frames must enroll a newly published
declaration and save its enclosing value once; avoid repeatedly reallocating a
rectangular table for all existing iterations.

## Named acquired collections

Named `.bfor` and `.bwhile` results are typed collections of iteration address
records, including empty collections. Materialized records must preserve that
meaning, not replace a named collection with an ordinary label.

Use private numeric collection/iteration boundary records owned by the prepared
source layout. Centralize their named fields, actions and bounds validation.
Inventory and repetition/snapshot owners consume them; source control schedules
them without implementing another collection system. Publish each bounded record
batch once. Already expanded bodies must not be repeated again during assembly.
Preparation-known acquisition now uses these boundaries. Twelve fresh exact
controls cover counted/list/while/empty/nested collections, macro/segment includes
and colonless/explicit-colon labels on both 68020 and 6502 packages. Inventory and
runtime independently validate nesting, labels, iteration indices and balanced
boundaries. Initializers compile into full scratch storage before a bounded batch
copy. Actual assembly-dependent guards still require the session above.

The initial reproduction matrix in
[`native_active_includes.rs`](../../crates/opforge-asm/src/tests/native_active_includes.rs)
pinned five successful Rust cases on 68020 and 6502. It covers a PC-bounded
while loop, a false guard with an absent child, alignment, differing
instruction widths and a nonzero section placement. All ten cases completed
fresh FS-UAE runs against the section-export image and rejected during
preparation. The strict acquisition evaluator encounters the current-address
token before it can use the actual layout cursor. Existing runtime PC-loop
controls exercise that cursor independently of acquisition.

## PC and replay semantics

Keep emission PC separate from the previous ordinary statement's start. Reuse
existing repetition observation and `.org` behavior. Acquisition callbacks and
private markers must not overwrite that observation. Current Rust rejects `*`
as the loop PC expression; pin `$` behavior with live oracles rather than adding
syntax.

Retain a compact numeric acquisition transcript containing source identity,
invocation/iteration path, compiled guard, selected outcome and materialized span.
Later sizing/emission must agree with it. Changed traversal is an instability
error. Capture selected file contents once per acquisition occurrence; replay
must not reread mutable host files. Preserve strict unavailable-value rejection
and short-circuiting of unevaluated operands.

## Mapped and placed sections

Establish flat source-order execution first. Source order is the graph-ordered
module schedule, not file discovery order. Then replace filtered semantic sweeps
with one source-order traversal per sizing round and section-owned cursors.
Output routing chooses storage, not whether language effects execute.

Reuse mapping freeze/check/merge, placement, section bounds and relocation owners.
Preserve section provenance through values and repetition records. A provisional
numeric address is not automatically absolute. Mapping changes require another
bounded complete sizing round, never prefix reassembly after each statement.
The focused mapped-loop capability rejections are removed after positive fresh
native proof; the mapped-flat repair results follow.

The focused mapped-flat output repair now passes all ten former mapped owner
cases freshly and exactly on 6502 and 68020. Seven mapped Hunk controls are also
exact, covering reversed output selection, dependency-first assembly and two
logical destinations; Hunk BSS instruction relocation matches exactly. The
implementation resolves slots from actual geometry, orders concrete first
declarations, tracks logical alias destinations, selects contiguous flat output,
and keeps BSS `initializedLimit` separate from `size`. Map v2/v3 are byte-identical;
the v3 image is 678,120 bytes and linked reservation 711,228 bytes (+260 versus
activity v7), with no state memory growth. This focused result does not establish
a fresh full self-host or 2 MiB fit.

The separate 24-case `.ds` matrix passes with 12 exact artifacts and 12 expected
rejections across both CPUs. The latest unchanged `syntax.asm` reaches sparse
`.org` line 196; it still rejects. This is not a full language qualification.

## Implementation and evidence

1. Preserve the focused composed-binding and named-acquisition checkpoints;
   dynamic physical binding ownership remains a source-session gap.
2. Extract lifecycle and offset traversal with unchanged frozen-input behavior.
   Qualify budgeted yield/resume, invalid base/frontier, premature sealing and
   failure cleanup, then compare the complete CLI with the preserved reference.
3. Publish actual assembly context while retaining frontend/captures until seal.
   Force small allocation capacities to exercise growth with live nested controls.
   Qualify flat strict acquisition with the established PC, missing-file,
   alignment and package-width controls before qualifying the placed control.
   The live Rust oracle for `.org 0`, `.while $<2`, and the included `.byte 7`
   emits three bytes using the previous statement's start address.
4. Cover named acquired snapshots, nested macros/includes and forced relocation;
   validate unavailable or changed activity diagnostics.
5. Migrate mapped/placed controls to section-owned source-order traversal.
6. Requalify shared corpus, engineering guards and full current-source self-host
   before claiming opcore completion and moving through the CPU families.

Keep explicit existing limits: nesting 16, iterations 65,536, record storage
3 MiB and ordinary owned blocks 1 MiB. The prepared-stream ceiling was raised
from 2 MiB after the current embedded self-build exceeded it; this is an
allocation bound, not a claim of fitting the product memory budget. Check overflow
before allocation. Measure release time separately from telemetry. Instrument published records, cursor
resumes, sizing rounds, captures and peak owned bytes through existing macros.
Retained captures and live context overlap until sealing, so heap growth needs
actual measurement; image reservation alone cannot establish peak memory.

### Text integration checkpoint

The [BS55 header](../architecture/native-package-candidates.md) stores TextPlan/TextPlanBytes at
bytes 212/216, followed by the DS directive ID and shared statement compiler,
matcher and head programs. Generated macro calls reuse the ordinary call program:
one TKVM pass feeds both packing and VM-selected argument descriptors. The
redundant packed-inventory and spelling-only programs and their header fields
are removed. PRVM entries and continuations have no VM revision fields.
Preparation supplies global ASCII/PETSCII source-origin
IDs, and encoding names are normalized once into global numeric IDs. Assembly
handles literal, macro and parameterized text directives, plus string operands in
`.emit` byte/word forms. Definitions rebuild on complete replay, selection resets
at module entry, and the string provider grows its output buffer lazily and releases
it during cleanup. Macro preprocessing preserves UTF-8 characters; the Rust
controls include Unicode whitespace around encoding names.

Fresh native checks complete 52 controls across 68020 and 6502: 24 positive
artifacts match their live Rust oracles exactly; 28 invalid inputs reject with
fresh completion and a diagnostic (not exact diagnostic parity). They cover
registry replay, forward definition values, nested definitions and module closure,
scalar/aggregate emission, escapes, active branches, normalized names and macro
substitution. Separate component checks cover decoded-string offsets and bounds,
the shared text grammar, and assembly-session suspend/release/restart cleanup.

For this text integration alone, the unchanged 11,592-byte imported-macro control
on FS-UAE `68020-10m` takes 27.420387375 s before and 33.112640750 s after
(+20.8%, one release pair without telemetry). Linked storage grows from 690,024
to 703,488 bytes (+13,464, +2.0%); executable size is 670,280 bytes. Separate
instrumented before/after runs both peak at 1,282,280 owned bytes and finish at
zero live bytes, with all allocations freed. This peak excludes linked storage;
it does not establish the 2 MiB product target. The text dispatch cost remains
visible for later optimization. These focused results do not establish complete
opcore parity or a new full current-source self-host.

### Conditional binding ownership

The Rust conditional ownership repair is committed as `aaca8086`; 98 focused tests
pass. Each Rust layout pass rebuilds executed owners, references, reachability and
schema uses. Unresolved longer `.const` candidates may defer initial evaluation;
they grant no executed visibility or immutable certificate. Native adds recursive
shared-EXVM certification and evaluation for an
immutable scalar closure held in private arrays. It does not publish those values
to global symbols. Lazy records retain 18 bytes per source ID plus boundaries.
Four focused fresh positives match exactly across both CPUs, including transitive
references and sign handling. The v3 feature control assembles
384 source bytes into 268 packed bytes in 1.801896042 s of release execution.
Separate MEMD telemetry reports a 641,792-byte peak, 1,031,784 bytes allocated and
freed, and zero live bytes after cleanup.

The current execution-activity repair separates immutable declaration ownership
from value availability. Ordinary-loop candidates stay out of eager dependency
indexing. Each completed traversal records executed owners; only a proven inactive
longer owner permits shorter member fallback. Unknown owners defer, and active
scalar or unavailable owners retain ownership. Lazy numeric scalar observations
survive sizing resets independently of compound descriptor arenas. Final emission
remains strict; no compound pointer or immutable certificate is restored from an
observation.

The activity checkpoint's 112-case matrix completed across 68020 and 6502: 62
exact positive artifacts, 40 expected diagnostic rejections and ten mapped
section failures. The counts are historical; that matrix was not rerun after the
mapped-flat repair. Expected rejections do not qualify exact diagnostic text.
The 523.12-second batch duration is correctness-only.
Rust commit `7073f2de` also removes readonly source symbols that become inactive
following sizing convergence while retaining incoming configuration and schema
metadata. This corrects a target-dependent stale-label result.

The unchanged release control takes 33.291479875 s versus the BS37 baseline's
32.955889917 s (+1.02%, one sample per state). The release image is 677,860 bytes,
linked reservation 710,968 bytes (+3,092 and +2,960). Telemetry macros add no bytes
to that release image. Separate telemetry reports an unchanged-control peak of
1,282,360 bytes (+16), with zero live bytes after cleanup. The 356-byte activity
control exercises the lazy maps and scalar rows, peaks at 690,392 bytes and frees
all 1,079,392 allocated bytes. Its counters report two passes with observations,
zero changed rows and one restored row. See the
[separate measurements](../performance/vm-efficiency.md#executed-declaration-activity-and-scalar-observations).
These `68020-10m` checks do not qualify the 2 MiB product budget or a new full
current-source self-host.

Schema replay metadata remains independent of pruned block code: only eligible
established schema seeds can be demand-copied. Retained metadata cannot publish
an inactive declaration. Cross-physical-block conditional selection and forward
variable-width repetition/reservation layout still require further qualification.

The earlier schema-replay-only checkpoint measured 32.804228 s against 33.112641 s
(-0.9%, one comparison), with 564 more linked bytes; it predates this conditional
repair and is not its performance result. Full opcore parity remains pending.
The full current-source self-host is qualified; see the [current qualification](compact-frontend-vm-boundary.md#full-current-source-self-host-qualification).

Rust forward named iteration records now retain observations from executed
immutable owners independently of dependency-graph certification. Ordinary
contextual typed aliases still require their existing immutable certificate;
inactive or replaced owners cannot retain a stale record. Forward module import
qualifiers defer incomplete scalar-prefix lookup during collection, with strict
final resolution. Rust also defers unavailable grouped member bases during sizing,
with strict final type and member checks. Native preparation acquires numeric
member plans after all declarations are known, preserving importing lexical/module
owners. Final frontend name counts refresh before values, plans and member keys
are exported. No text fallback or additional typed-record cache is needed.

The combined native forward/member matrix passes 16 fresh cases on 68020 and
6502: ten exact positives and six expected rejections. It covers four forward
scenarios, a composed nine-scenario positive set, and missing-member,
scalar-prefix and longest-owner negatives. Forward numeric member plans
are acquired in `imports.finish`; ordinary contextual aliases in Rust
continue to rely on their existing certificate. The combined frozen current image
is 678,952 bytes with 712,060 bytes linked. See the
[current measurements](../performance/vm-efficiency.md#control-labels-and-forward-member-preparation):
the unchanged release control rises separately by 0.73% for labels/output policy
and 0.20% for forward preparation (one sample each). Owned-memory peak grows by
16 bytes, then stays unchanged; all allocations are freed. No full-opcore or 2 MiB
claim follows. The full current-source self-host qualification is documented
[here](compact-frontend-vm-boundary.md#full-current-source-self-host-qualification).

The frozen source-policy v5 matrix passed eight Hunk policy cases: two exact
long-relocation outputs and six expected rejections across both CPUs. Narrow
source Hunk references reject, and CLI-only Hunk selection without source policy
rejects even when geometry is mapped. Flat geometry is now independent of output
relocation policy; source `.output ...,format=hunk,sections=...` sets `Context.Relocatable`,
while mapping validation remains in force.

The combined `68020-10m` labeled-control/address matrix passes 24 cases: 22 exact
positives and two expected diagnostic rejections. It includes canonical and
colon labels on `.if`, `.elseif`, `.else` and `.endif`, parent-active label
publication, named iteration records and logical mapped sections. Two additional placed-word controls encode imported
routine addresses at $0902 in the target byte order. These focused
controls do not qualify complete opcore parity or a fresh full current-source
self-host.

### Shared reservation checkpoint

BS37 adds numeric `.ds` binding to shared expression preparation and the assembly
output owner. Flat internal gaps are deferred until the next initialized emission;
leading/trailing reservations create no payload or record spans. BSS sections reuse
the existing independent fragment placement and reservation lifecycle, including
two sections in one region. Artifact policy distinguishes explicit Hunk descriptors
from this layout machinery, so flat outputs retain initialized payload and addresses.
The 24-case native matrix passes on 68020/6502 (12 exact positives, 12 expected
rejections); six final Bin/Hex/S-record controls and the prior Hunk BSS regression
match live Rust. The complete original syntax root remains incomplete at its
labeled conditional on line 280. [Separate timing and memory measurements](../performance/vm-efficiency.md#shared-byte-reservations-bs37)
show no material unchanged-path regression. The expanded ownership matrix and full current-source self-host
qualification have separate coverage; no full opcore claim is made.

### Instruction width and execution finalization

The bounded forward-width baseline found a shared selection gap: native retained
forward values could select a narrow row after sizing had selected a wide row.
Plain low-address LDA/STA rejected at the forward label; indexed LDA completed
with incorrect short bytes. The Rust controls retain absolute addressing for
forward address labels, but allow eager absolute constants and their aliases to
use narrow addressing. Transient iterator bindings use the wide form.

The implementation adds optional execution facts to the existing values owner:
two bits per numeric ID (local declaration membership and finalized state), at
most 16 KiB plus a 20-byte owner header for 65536 IDs. Existing Context and Frame
layouts are unchanged. Dependency indexing discovers local declarations through
canonical records and the shared carried-output/materialized envelope helpers.
Each source sweep seeds incoming nonlocals and eager absolute dependency proofs,
then execution finalizes source declarations. Scoped cells and iterator snapshots
retain the finalized bit without increasing their strides. Entering a retained
iteration clears its direct declaration facts before evaluating the body.
Transient iterator bindings remain unfinalized while active.

ExprVM observes these facts at the existing symbol-read boundary; selection
consumes availability/finalization separately from values and reference identity.
The package row's existing unstable-widen policy applies to raw, semantic and
sequence recipes. Sequence stages retain first-operand observations and apply
the policy after restoring the original outer row; temporary stage rows do not
own its width policy. Path projections observe only scalar leaves actually
reached after structural matching, through the same evaluator execution.

Availability and finalization are intentionally independent: an incoming binding
proxy is finalized even when its own Defined byte is zero, because binding
resolution owns its actual availability. A transient iterator binding has an
available numeric value but remains unfinalized while active, matching Rust's
symbol-existence distinction. Eager absolute dependency proofs, including
forward constant aliases, remain stable before their later source declaration.
Standalone evaluators without an assembly epoch treat available values as
stable. The standalone `values.growSymbols` API grows its optional fact map and
seeds added IDs as incoming nonlocals during an active epoch. The transactional
`symbols.storage.grow` API runs before assembly initializes the fact map; it
still owns its existing five-array transaction and does not promise live epoch
growth. Frozen assembly sessions reject changed symbol counts/views before
resuming. Supporting transactional growth inside a live epoch would require
staging this sixth allocation with the existing transaction before publication.

Fresh native qualification passes all 15 focused width controls against live
Rust bytes: forward/backward low/high LDA, STA, indexed forward addressing,
forward/backward absolute constants, a forward alias, source-position mutable
updates, scoped repetition, iterator binding, an imported constant alias and a
fixed-width 68020 immediate control. Every case completed the fresh protocol,
exited zero and matched its binary artifact. The final candidate is
`/private/tmp/opforge-call-parity-20261117/output-width-final-opforge`, 734008 bytes,
SHA-256 `cd5bffff244e7f66be611ee42bcb1dc8c1067b57f64538c83351bacac7515316`.
The exact run log is `sequence-width-final-native.log` in that directory.

Fresh component runs also pass owner lifecycle/register/CCR and allocation-failure
controls (`forward-stability-owner-native.log`), expression presence/finalization
and record-default observations (`forward-stability-expression-native.log`), and
path observation/structural-mismatch controls (`path-observation-component-native.log`).
These logs share the candidate directory. Host checks additionally pass the
15 Rust width oracles and both focused component assemblies. This qualifies the
bounded cases and observation boundaries, not a complete CPU family or a fresh
full current-source self-host. Output grouping remains pending separately.
