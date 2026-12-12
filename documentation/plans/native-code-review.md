# Native code review disposition

The 3 November 2026 review was reconciled with its adversarial correction before
implementation. The driver now has explicit state owners and a qualified
integrated checkpoint.
The seven bounded items in the current
[deferred-work assessment](native-structural-evolution.md#deferred-adversarial-decisions)
are resolved: six implemented changes and one reviewed decision to retain the
existing binding context. Broader frontend ownership and language/parity gaps remain open.
Decisions below reflect the maintained boundaries; dated qualification sections
retain their exact historical scope and are not current-source totals.

## Decisions

| Item | Disposition |
| --- | --- |
| D2 contracts | Each VM has its own current v1; canonical OPCP revision 2 validates semantic kind/revision and native BS41 retains kinds without VM revisions. TKVM owns its lexical kinds, statuses, bytecode opcodes and character classes. Packed-source tags have their own ABI. Consumers use the appropriate owner, including conversions where values collide. Common PRVM validators retain entry-specific call modes and error results. |
| D1 primitives | Seven identical byte/long copy bodies share source includes inside existing local blocks. Cursor advancement, zero-count behavior, registers and flags remain unchanged. I/O, folding and hashing retain their distinct policies and owners. |
| A1 driver ownership | **Implemented and qualified.** Driver coordinates permanent root semantics and phase sequencing. `output.artifacts`, `modules.interfaces`, `modules.incremental`, `modules.producer`, `source.acquisition`, `source.program`, `source.replay`, `source.captures`, `source.record_sink` and `source.control` own their respective state and lifetimes. Stationary configuration/root/private frontends replace descriptor swaps. |
| R1 state machines | **Partially addressed.** One indexed section geometry replaces the legacy mapped sweep selector. The assembly execution controller now separates API/session lifecycle, record traversal, sweep closure and bounded convergence into private routines, retaining one session owner. Source-program coordination now uses direct acquisition/publication and one work representation, removing the file/ready event protocol and parallel residual requests. The shared ExprVM execution loop now has private initialization/publication/rewind phases, and template traversal separates frame selection from record expansion and completion. These complete the bounded controller readability cuts, not R1 as a whole. |
| A2 layering | The existing ownership contract remains authoritative. The boundary check now also scans platform modules for forbidden reverse dependencies. Directory cycles and legitimate callback inversion do not establish defects. |
| A3 provenance | Provenance guards moved from platform into `assembler.symbols.provenance`; both actual consumers use that owner. |
| A4 mixed responsibilities | **Partially addressed.** Driver ownership is separated; scope-owned preparation values are independent of import policy, copied-read lifetimes belong to the pager, and frontend preview policy belongs to the scope. Broader acquisition, binding and preparation responsibilities still need an explicit ownership review. File splits alone do not satisfy this item. |
| A5 errors | Preparation retains the tokenizer status and physical offset. The CLI reports the original status and one-based column alongside existing source context. Generic graph/selection failures retain the last physical location; new order runs clear old diagnostics. Precise captured failures keep their original location. |
| A6 token policy | Current BS41 tokenizer capsules carry the package's lower/preserve/upper policy. Native scanning and generic token emission apply it. Unknown policies are rejected. The legitimate default state-table fallback remains. |
| D3 epilogues | Retained explicit register/CCR contracts. Removed 18 proved redundant tests. Remaining report-only candidates require individual proof; textual epilogue similarity does not justify common tails. |
| D4 harnesses | Two module probes share exact result-file transport. Each probe retains its own expected bytes, statuses and fresh-run protocol. |
| R2 conventions | Corrected the TKVM state-table setter's CCR documentation. New public boundaries document inputs, outputs, ownership and flags. No routine-length or branch-sizing ratchet was introduced. |
| R3 symbolic layouts | Reviewed semantic fields, token kinds, opcodes and 44 OS/library vectors now use named owners. Arithmetic and byte-order operations retain meaningful literals. This is not a claim that every native offset has been audited. |
| R4 names | `ProxyOriginScope` and `CaptureReserved` describe the actual fields and preserve offsets. No compatibility aliases remain. |
| R5 telemetry | The alleged jumps into caller code were refuted. Useful gated instrumentation stays with its actual owner. Only unreferenced telemetry modules were removed after caller searches. |
| M1 unused code | Removed 26 uncalled routines and dormant modules after alias/include/test/script searches. Retained live scope-map services, generated consumers and deliberately exercised test services. Source deletion does not imply linked-image savings. |
| T1 coverage | Added native import-map retry/bounds/cleanup, sweep transition, tokenizer policy/capacity and failed cache-replacement checks. Generated Rust probes count as executable coverage only where they actually execute in the guest. |
| A7 state | The evaluator's documented non-reentrant contract remains. New map state is explicit; no unsupported claim of global reentrancy is made. |
| A8 references | Obsolete lookup/provider/candidate compile-time selectors are retired. Frozen references remain outside production. `--reference-modules` remains a supported shared-preparation policy; genuine allocation/admission fallbacks remain. |
| D5 aliases | Local aliases remain unambiguous within their consumers. A global vocabulary across unrelated modules was rejected. |

The active [source-processing simplification plan](native-structural-evolution.md)
revisits these boundaries after the measured source-size increase. Its source-program
coordinator replacement is implemented and qualified, with 553 fewer production
lines overall; its controlled runtime and memory are effectively neutral. These
boundaries do not require preserving every
compilation unit.

## Full-process simplification review — 10 November 2026

The broader source review covers CLI/acquisition/preparation, root and private
compilation, symbols/values, object publication/cache, layout/encoding/linking,
output and package/VM boundaries. An architectural proposer/adversary pair and a
bounded package/result-ABI review checked the concrete callers. No implementation,
build or new native measurement belongs to this review. The current baseline is
`05e6ba56`: 115,547 native production physical lines, 194 modules and a 329,208 B
external-package executable. The largest groups are modules (18,744 lines),
language (17,816), symbols (13,453), preparation (12,104) and layout (11,357).
These counts describe size, not proof of unnecessary responsibilities.

**No major net deletion is demonstrated by this round.** The following bounded
changes are real opportunities, but are not substitutes for the requested larger
structural improvement. Estimates include replacement production code/callers;
test migration is stated separately. They are not measured patches.

| Candidate | Expected net native production reduction | Quality/resource implications |
| --- | ---: | --- |
| Retire contiguous Hunk emission | Implemented: 118 native production lines removed | Stream-only output and independent expected-byte proof replace the second serializer; see the disposition below. |
| Rely on admitted program/register geometry | Implemented: 133 native production lines removed | One structural-admission responsibility, inherited by immutable full-capsule readers and the exact runtime-prefix copy. Dynamic request/VM/projection checks remain; see the disposition below. |
| Publish one borrowed selected-encoding metadata view | 50–90 lines; roughly 10–60 repository lines after probe migration | Fewer getters/copies; cancellation eligibility can be checked once. Retain distinct proof predicates and failed-candidate history. The view can change during fixup normalization; it is not an immutable snapshot. No heap saving established; possibly 24 B less caller scratch. |

These are separate scopes, not a combined runtime forecast. The implementation
dispositions below supersede all three original deletion estimates.

### Larger hypotheses and why the apparent deletions do not survive

- **Root/private compiler merger:** both already share frontend completion and
  assembly. The root's assembly adapter is only 76 lines. Private compilation
  additionally proves fragment movement, closes exports/templates, seals storage
  and emits objects. Supported root placement/runtime controls exceed private
  admission. Removing those roles needs a replacement object/execution model;
  deleting the whole private compiler is not a valid saving.
- **One ExprVM wire encoding:** feasible without enlarging current compact scalar
  programs, but dynamic scalar/typed classification still selects different
  forward-value, availability, depth, coercion and error behavior. One wire format
  cannot remove that classifier. A 50–150-line native reduction is plausible,
  with a broad Rust/package/native/cache migration; no major gain is established.
- **One evaluation/relocation result:** an attractive ownership direction, but
  the initial 120–200-line removal estimate is withdrawn. `hunk_references.tokenScan`
  needs non-evaluating affine analysis before instruction selection: same-section
  `a-b` can be absolute without a fixup. Evaluating unused operands changes errors
  and observations; final affine identity alone also loses the conservative
  source-reference-count rule for expressions such as `a-b+c`. Deleting the
  analyzer needs a complete selected-input proof contract, not another result
  field. The exact-pair pre-evaluation/same-fragment exception remains distinct.
- **Merge object/interface caches:** the linker borrows object rows across resolver
  callbacks that switch providers through the interface reader. A shared window
  would invalidate those borrows. Removing copied Hunk relocation rows also risks
  increasing scans from O(S×R) to O(S²×R); source grouping is not yet proved.
- **Persist numerical records instead of object bytes:** moves compilation,
  context switching, sizing and ownership into final linking. It does not prove
  lower implementation cost and risks warm runtime/memory regressions.

The [complete instruction-result handoff](native-instruction-result.md) is now
implemented and qualified. It retains source analysis and its timing, shares the
actual VM result storage, removes ten query routines and threads one borrow
through normalization/capture/emission. The combined native production tree is
**157 physical lines smaller** (115,547→115,390), with a **1,032-byte smaller**
release executable. Declared static storage falls 44 B and callback stack 24 B;
measured owned-heap peaks are unchanged. Matched release times of 188→187 s cold
and 50→49 s warm do not establish a speedup. Full current-source cold/warm
self-hosting passes with exact Rust output under 8 MiB; the
[measurement report](native-performance-diagnosis.md#qualified-simplification-comparisons)
keeps that own-source proof separate from fixed-input comparisons. The earlier
getter-only estimate is superseded, not additional savings. The separate Hunk
implementation follows below; admitted-table cleanup is recorded separately. The
affine-analyzer retirement, compiler merger and shared-window objections hold.

## Admission-owned program/register geometry

The central package validator is the sole owner of program/register table
geometry. Four program readers and six register readers now use the admitted
offsets directly; consumers no longer recalculate table extents, guard arithmetic
already proved safe or check program spans against the package end. This removes
**133 native production physical lines** (115,240→115,107), including 28 caller
lines handling metadata status 2 that admitted register lookup cannot return.
It adds no owner, view, validation flag, compatibility path or allocation.

The admission proof survives the driver's exact runtime-prefix copy after
preparation retirement. Dynamic program IDs, required kinds, public ID width,
VM length limits, token/operand bounds and output mutation checks remain.
Projection, mask, sequence and exclusion semantics are unchanged and retain their
checks; structural admission does not prove them.

Two standalone reader probes now explicitly admit real full capsules. The fixup
probe admits its complete path-step trailer once and re-admits between policy
changes, rather than mutating a live package-length claim. Sixteen isolated
malformed geometry cases exercise the central admission boundary. Direct branch
reader probes retain invalid-ID and wrong-kind rejection; existing geometry
controls cover valid replay and the VM retains its capacity/length guards.
Tests grow by 134 physical lines, so the 133-line production reduction is not a
claim of fewer total repository lines.

Fresh native checks pass the 101-case admission matrix, preparation/frontend and
dependency-failure components, fixup/branch-reader proof and module geometry/shared
replay. Full current-source self-hosting passes under the maintained 8 MiB desktop
at **181 s cold / 48 s warm**, with exact Rust/bootstrap bytes and 194
modules rebuilt then reused. The
[measurement report](native-performance-diagnosis.md#qualified-simplification-comparisons)
separates identical-input release timing and heap accounting from own-source proof.
The release image falls **327,852→327,336 B**, entirely code; data/BSS are unchanged.
The reference remains frozen outside production.

## Retired compile-time reference controls

`OPFORGE_REFERENCE_LOOKUP`, `OPFORGE_REFERENCE_PROVIDER_PREFIX` and
`OPFORGE_REFERENCE_CANDIDATE_SCAN` are removed from production and test builds.
Default import-route memoization, provider prefix lookup and candidate ranges
are now expressed directly, with no alternative compile-time execution mode.
This removes **32 native production physical lines** (115,272→115,240).

The provider's allocation-failure scan, candidate-range fallback and ambiguity
checks remain genuine runtime behavior. `--reference-modules` also remains:
it explicitly forces supported shared preparation/replay, and current source,
module, geometry, incremental and capture tests exercise that policy. Removing
these algorithms would remove current functionality rather than obsolete proof
scaffolding. Import/provider probes retain all normal assertions and their exact
numeric result; duplicate disabled-optimization builds and test wrappers are gone.

The default selected source text matches the reference exactly in all four
production files. The **327,852-byte release executable is byte-identical** to
`c2fbcb35` (SHA-256 `005f3d429d4549562169b347642d2e37e003ef023d715efaa7ee14a28a3a0667`). Four fresh native controls pass for
import routes, provider resolution, candidate ranges and candidate ordering.
Full current-source self-hosting also passes with 8 MiB installed Workbench:
**190 s cold / 49 s warm**, exact Rust/bootstrap outputs,
194 cold rebuilds then 194 warm reuses, and no new module fallback. Engineering
guards, formatting, strict assembler Clippy and the reviewed inventory pass.
No new identical-input runtime or heap comparison is claimed for an unchanged
executable. Frozen source/export, selected-source identity proof, receipts and
summaries remain outside the repository at
`/private/tmp/opforge-reference-controls-4akei24f`.

## Stream-only Hunk output

`output.hunk_stream` is now the sole serializer. The contiguous emitter and its
Output/Capacity contract are removed; `hunk_image.validate` retains checked
geometry and exact byte measurement. Selection builds the borrowed part view;
stream initialization owns preflight before transport creates or opens output.
The source-slot map and grouped relocation view retain their format-adaptation
role and bounded traversal cost.

The complete native production tree falls **115,390→115,272 physical lines**:
**118 removed**, including callers. The release executable falls
**328,176→327,852 B**; its allocation table shows 320 B less code and 8 B less
BSS. The eight-byte descriptor saving is a singleton static saving, not a
per-module or heap reduction. Stream payload borrowing and metadata capacity
are unchanged; no new production switch, fallback or serialized format is added.

The native harness now embeds a fresh independently assembled Rust Hunk fixture
instead of constructing its reference with a second native serializer. It checks
exact length/bytes, malformed geometry, failure latching, 64/65-byte buffer
capacities, split relocation groups, borrowing, canaries and repeated END.
All other controls retain their expectations. The broader artifact suite has
15 passing controls and one unchanged diagnostic mismatch: unplaced binary output
is rejected with exit 20 and `opforge: output failed`, while the test expects the
source-input diagnostic. A fresh isolated frozen-source execution reproduces the
same mismatch; its strict expectation is preserved. The test-only assembly-root
override makes that reference replay possible without changing working sources.

Full current-source cold/warm self-hosting passes under the maintained 8 MiB
Workbench profile: **184 / 49 s**, both outputs exact Rust/bootstrap bytes,
194 rebuilt then reused modules. The
[measurement report](native-performance-diagnosis.md#qualified-simplification-comparisons)
separates identical-input release runtime, instrumented memory and own-source
proof. The reference remains frozen outside production.

## Shared literal module scanner

Discovery indexing and selected-module acquisition now call `source.declarations.scan`
for bounded, case-insensitive literal `.module` / `.endmodule` recognition. It
returns a role and a borrowed raw name span; it allocates and retains nothing.
This tolerant structural scan does not tokenize, validate or execute sibling
source. The normal frontend remains authoritative for selected statements.

Discovery still owns its 255-byte indexed-name limit, file-derived fallback and
ambiguity rules. Acquisition still owns selection state, duplicate rejection and
whether to lower a line. Space/tab-only active lines remain absent from capture;
NUL/LF are not newly treated as raw-name delimiters. No owner, mode or persistent
representation was added. The duplicate selection keyword matcher and literals
are removed: **35 fewer native production lines overall**, 115,582→115,547.

The bounded native probe checks 52 views, including truncated keywords, spelling,
delimiters, 255/256/300-byte names and the register/CCR contract. Selected-module
controls cover invalid unused siblings, mixed-case boundaries and duplicate
rejection. The older combined negative control still fails because native accepts
a missing include inside an unused sibling while Rust rejects it. The same
failure is reproduced on the frozen pre-cleanup source; its expectation remains
unchanged. References are frozen outside production, with no new fallback switch.

Fresh full current-source release self-hosting passes with exact live Rust output
in the 8 MiB installed-Workbench/plain-background configuration: **193 s cold,
51 s warm**, 194 rebuilt then 194 reused modules. Both phase exits are zero and
the fresh completion/cache proofs pass. The executable is **329,208 B**, down
116 B; package bytes are unchanged. These are current-source timings, not an
identical-input speedup comparison. Peak heap was not remeasured; the scanner
adds no heap allocation or persistent state. Focused host/native controls,
Clippy, formatting, native engineering guards and inventory tests pass, subject
to the unchanged negative-control gap above.

## Shared package validation and tokenizer setup

Package acquisition owns the complete structural validation of the current full
BS41 capsule. Frontend, source-program, private compiler and statement services
borrow that validated immutable capsule through their session lifetime. They do
not revalidate its tables, carry a validation flag or call a second validator on
every module initialization. Standalone probes establish the same precondition.
The driver still retires all frontend owners before copying/truncating the
runtime-only prefix; execution engines retain their independent request bounds.

The shared validator now also checks tokenizer state offsets and positive step
budget, bounded/distinct For/Endfor IDs, and the complete metadata-program policy.
The frontend's `validateMacroPrograms`, `validateMemberBindings` and interspersed
configuration checks are deleted. Existing `tokenizer_capsule.activate` owns one
installation of case policy, budget, state table, start state and program view;
frontend and statement consumers share it. `activateControl` is removed. Safe
scratch arithmetic, dictionary indexing/first-match ordering, expression setup,
context restoration and finish-time control resets remain.

Production native `.asm`/`.i` source, including private facets and excluding
tests/debug, falls **115,831→115,582: 249 physical lines removed**. Frontend falls
4,299→4,056; tokenizer activation 86→52; the central validator grows 565→593.
There are no new production files, owners, modes or package-wire fields. Release
executable size falls **330,160→329,324 B**, with unchanged package bytes.

Fresh native qualification covers the shared validator's malformed capsules,
interleaved expression/tokenizer controls and helper return ABI, acquisition,
ordinary/sealed module order, relocated replay, private compilation, producer
cleanup, statement templates and dependency-failure propagation. Loop-ID probes
change the header and matching program together, so range/distinctness rejection
cannot come from an unrelated identity mismatch. The session test caught and
corrected success flags after storing the returned program view. Its oracle was
not weakened. A stale component name-ID fixture omitted two source-encoding
names; the exact same failure was reproduced on the frozen reference before its
allocation model was corrected. The complete corrected record passes on both.

The 54-case macro comparison retains exactly the same outcomes: 48 live Rust
matches and six existing mismatches. That matrix is not reported as fully passing.
Focused host assembly, strict assembler all-target Clippy, Rust/native formatting,
the native engineering gate, 13 inventory tests and 211 performance-script tests
pass. The [resource comparison](native-performance-diagnosis.md#qualified-simplification-comparisons)
records separate timing, memory and current-source self-host results.

References for this simplification are frozen sources/executables outside the
repository. The later compile-time control cleanup below retires the obsolete
lookup/provider/candidate selectors. `--reference-modules` remains a supported
shared-preparation policy, with automatic admission/allocation fallbacks intact.

## Raw recipe capture

Acquisition retains package-selected PRVM fragments in whole-source coordinates
alongside opaque spelling. The BCP3 capture header is 48 bytes and includes the
authored head extent. Each fragment occupies eight bytes. Kind and packed end
use one byte each. Spelling end and the first two auxiliary values use one word
each. A fragment starts where the previous fragment ended, starting at zero.
Flags, packed start and the last auxiliary value are zero in the fragment VM.
The VM bounds the source to 1,024 bytes and stages up to 64 rows in 512 bytes.
It publishes compact rows directly for acquisition and expands the same
staging area for public VM requests. Both routes check capacity before
publication. Capture construction and reload check kind, full coverage,
strictly increasing ends and named-reference bounds.

Body acquisition needs a complete recipe on every nonempty token row. It skips
the ordinary token candidate and numeric overlap tests there. Listing capture
also preserves blank lines. Ordinary acquisition still selects candidates, and
invalid fragment plans keep their deferred disposition. Replay reconstructs the
32-byte VM rows only for a consumer, using the existing frontend recipe scratch.
Neither the VM result contract nor the final macro plan format changes. No
fragment rescan or additional tokenization occurs. A cached configuration
containing older capture rows must be regenerated.

### Historical removal of the intermediate capture plan

The first raw-row implementation removed the acquisition plan arena, identity
map, captured plan handle and wrapper, stack recipe copy and captured-to-source
coordinate conversion. Its measurements below predate BCP3.

Across all production native `.asm`/`.i` files, including private facets and
excluding tests/debug, physical lines fall **115,990→115,831: 159 removed**.
Frontend falls 4,376→4,299; macro plans 686→564; capture grows 331→371 for explicit
raw-layout/view and status/span validation. This is below the proposed 200–280
reduction, rather than a claim that all moved or final-plan code disappeared.
There are no added production files or modules. The external-package release
executable falls **330,636→330,160 B**, with identical package bytes.

The [matched resource comparison](native-performance-diagnosis.md#qualified-simplification-comparisons)
records release runtime separately from instrumented heap measurements. Both
actors assemble identical frozen inputs to exact live Rust bytes. Final own-source
cold/warm proof and resource limits are recorded there, separately from this
reference-input comparison. The reference sources and executable remain outside
the tree; no legacy executor is carried in production.

Fresh native checks pass for poisoned capture storage and its complete wire/ABI
contract, relocated captures after source destruction, raw recipe rejection,
final-plan cloning/overflow, statement templates, 42 descriptor cases in release
and instrumented execution, and shared fragment transport. The constructor probe
also executes the existing passive lifetime observer's layout/accounting checks.
Its old fixture was stale; it now covers 39 READY/ABSENT/INVALID layouts, comment
boundaries, padding and failed-publication preservation. The broad host run had
1,943 passes and this one fixture failure; the repaired fixture passes separately.
Strict all-target assembler Clippy, Rust/native formatting, the native gate,
13 inventory tests and 211 performance-script tests pass.

The 54-case macro matrix has exactly the same reference/candidate outcomes:
48 match live Rust and six pre-existing mismatches remain, including public
qualified macros, unscoped-loop declarations and composed generated heads on
both CPUs. Its expectations remain strict; the entire matrix is not reported
as passing. No language-parity expansion is claimed.

## Driver ownership

The driver retains root semantic lifetime, sequential phase coordination and
adapters between typed services. Private `.i` facets inside each service share
that service's owner; they are implementation organization rather than independent
modules. The important cut is state ownership through `.use` interfaces:

- `output.artifacts` owns writer frames, paths and serialization buffers, borrowing
  completed assembly geometry and effective options.
- `modules.interfaces` owns root/private provider readers and publication maps.
  Each compiler attempt has its own incoming/dependency/import identities.
- `modules.incremental` owns cache context, candidate validation, hydration and
  replacement transactions. Validity is removed before replacement and published
  last. Pre-admission rejection is a cache miss; failed admitted hydration is fatal.
- The optional cohort/warm-start bypass is removed. Ordinary acquisition and
  one SourceProgram schedule serve both fresh and incremental module builds.
  Configuration borrows retire before private compilation.
- `source.acquisition` owns physical readers, suspended includes, resolution,
  origins, capture storage and writer buffers. `source.program` owns candidate
  indexing, dependency scheduling and the stationary configuration frontend/graph.
  Direct synchronous publication replaces file/ready events and duplicate residual
  requests. Accepted publication precedes acknowledgement and capture retirement.
- `source.replay` receives the actual frontend, capture reader and record sink.
  Root/private sessions do not swap frontend descriptors or save and restore a
  bag of acquisition globals. Definition origin, emitter and active call site
  remain distinct identities.
- `modules.producer` owns the private compiler attempt, admission and publication
  state. Root interface services are borrowed explicitly. Fresh compilation and
  cache hydration transfer the same owned result to the registry before carrier
  publication; every failure retires its own attempt.

At `494915c5`, the driver's literal `.include` closure had 24 files and 4,417
non-debug source lines, compared with 44 files and 12,404 lines at `8611c5ab`.
Its root file fell from 2,215 to 1,401 lines. These historical counts exclude the
independent `.use` modules
that now contain the extracted implementation. They measure a smaller textual
driver boundary, not deletion of roughly 8,000 lines or a smaller complete
implementation.

Across all production native `.asm`/`.i` files under `amigaos`, excluding `tests`
and `debug`, physical source lines grow from **124,593 to 129,166** between
`8611c5ab` and `494915c5`: **4,573 additional lines (3.7%)**. Excluding blank and
comment-only lines, the corresponding counts are 115,422 and 119,668. This was
an ownership refactor with a real source-size cost, not a net code reduction.
Independent owner/lifetime contracts and execution checks establish its
structural value; the reduced include count alone does not. No production
experiment switch selects the new owners.

Focused probes exercise interleaved owner instances, moved/poisoned captures,
include suspension, real streaming/sealed configuration, producer stack/CCR
preservation, cache reopen and origin-change notifications. The integrated CLI
cold/warm/rebuild, quiet and reference-module control passes. Qualification
also compares complete cold/warm self-hosts and frozen-input release runtime and
tracked memory. The allowance remains 6.5 MiB process / 1.5 MiB OS.

## Preparation and frontend boundaries

`dbdb09e9` gives source-position known values, durable parameters and normalized
evaluation one scope-owned lifetime in `symbols.preparation_values`. Imports keep
aliases, selections, dependency visibility and lexical normalization. Eleven
production consumers no longer address the old import-owned value layout.
Published identity bounds, snapshot reset versus durable parameter reset, typed
closure and serialization framing remain explicit. Full 8 MiB cold/warm checks
pass; the identical-input pair is 190/53→189/53 s with unchanged peak heap.
See the [resource status](native-performance-diagnosis.md) for exact scope.

The bounded frontend cut now uses the existing scope preview flag and removes
duplicate policy and the reverse session pointer. Pager-owned copied reads retire
their own leases; the compiler publishes only its finalized image; declaration,
template and provider contracts use names at their actual owners. ExprVM/template
controller phases stay inside their existing owners with one execution loop.
The binding-context review retains `prefixFind`: it already returns useful lookup
context, and another ABI would not remove a responsibility.

These decisions complete the seven-item quality review, not the broader frontend
ownership redesign. Acquisition, binding and preparation still share substantial
frontend responsibilities. Template grammar, macro behavior and complete parity
remain bounded by the [current product gaps](native-runtime-reset.md). Full
qualification and resource claims belong to their identified runs below.

## Qualification

The shared validation/setup replacement completes full current-source self-hosting
in **189/50 s cold/warm**, with exact live Rust and executing-bootstrap output on
the 8 MiB installed Workbench profile. Separate identical-reference-input heap
peaks are **3,115,528/2,972,064 B**, with zero tracked cleanup ownership. This is
self-host proof, not complete language parity: six known macro-matrix mismatches
remain. The [resource status](native-performance-diagnosis.md#qualified-simplification-comparisons)
records per-change measurements and limits. Earlier checkpoints below retain
their own historical inputs and are not current measurements.

Ownership checkpoint `05dbd6c1` uses source manifest `fnv1a64:6f932732088b586c`:
324 files / 3,145,213 source bytes, external BS39 68020 package
`fnv1a64:36f646a6adf42ff2`, and a 367,888-byte release executable. At that checkpoint, the
candidate completed the full cold and warm self-host of that source, producing
exactly the live Rust oracle and its own bootstrap in both phases. Cold rebuilds
208 modules; warm reuses all 208 and rebuilds none. Fresh START/DONE, separate
phase exit codes, cache counts and scratch cleanup all pass.

For an unchanged-input comparison, preserved `8611c5ab` and the candidate compile
that same current 324-file source. Both use a 68020, 8 MiB total RAM, the same
ordinary Workbench setup and a 64 KiB stack. These are fresh release runs, separate
from the allocation-accounting runs:

| Metric | Reference | Ownership checkpoint |
| --- | ---: | ---: |
| Cold release time | 166 s | 166 s |
| Warm release time | 9 s | 10 s |
| Cold tracked heap peak | 4,151,576 B | 4,100,432 B |
| Warm tracked heap peak | 2,236,696 B | 2,230,472 B |
| Cold cumulative allocated/freed | 221,075,160 B | 216,370,968 B |
| Warm cumulative allocated/freed | 13,374,896 B | 13,781,520 B |
| Instrumented static reservation | 413,916 B | 424,608 B |
| Terminal tracked ownership | 0 B | 0 B |

This single pair shows unchanged cold runtime; the one-second warm difference is
within guest clock resolution and run noise. Cold heap falls 51,144 B (1.23%).
Including instrumented static reservation and stack, accounted cold storage is
4,590,576 B (4.38 MiB), 40,452 B below the reference. That leaves 2,225,168 B
within the 6.5 MiB process allowance, before loader/OS overhead and untracked
allocations. The complete exact run demonstrates fit in the selected 8 MiB
Workbench environment; it does not establish 2 MiB fit or physical Amiga timing.
All accounting runs have zero profiling errors and balanced allocation/free
counts. Instrumented timings are excluded from release claims.

Host qualification covers 3,720 passing tests across the broad assembler run,
its repaired stale ordering fixture and the remaining workspace suites. The
initial broad run's only failure referenced the removed private sorting include;
its replacement exercises the public module-order APIs and passes host and native
checks. Strict workspace/all-target Clippy, formatting, workflow checks, boundary
inventory tests and the full native deterministic gate pass.

Fresh native controls cover owner isolation, stack/CCR preservation, poisoned and
relocated capture storage, acquisition notifications and retirement, streaming
and sealed configuration, publication source lines, cache invalidation and torn
publication recovery. Active includes pass all 22 controls across 68020 and 6502.
Six output controls cover Hunk relocation/BSS, multiple files, mapped binary,
nested output paths, PRG and output-free validation. The passive origin-notice
wrapper preserves CCR. A pinned-retirement negative case uses a separate owner:
lease failure is deliberately latched, and positive processing never continues
through that failed store.

The retained reference, current exports, exact inputs, results and diagnostic
receipts are outside the build cache at
`/private/tmp/opforge-driver-decomposition-92f0rvrg`. The four comparative cases are
`terminal-current-ref-time`, `terminal-current-new-time`,
`terminal-current-ref-mem` and `terminal-current-new-mem`. Their `.result.json`
files record source, package, case and executable identities. The candidate
release case is a complete self-host of the stated source, rather than a prefix
or component proxy.

The pre-existing imported-template file-action publication gap remains explicit
in `native_replay_identity.rs`; its preserved reference-module path passes. This
ownership work does not claim complete language parity. The bounded frontend
preview-policy separation is implemented; broader frontend ownership in A4
remains open. Preparation-value ownership is qualified as described above.

## Final diagnostic follow-up

Fresh order construction clears the previous run's diagnostic. A failed `next`
uses the last physical acquisition location only when no precise captured failure
is already recorded. Successful file/record processing gains no new observation
or copy. The native probe actually reads a module with a missing `.use` target,
checks its path/origin/physical EOF line, then reuses the same owner and proves
that the old diagnostic is gone. Streaming and sealed success/provenance cases
continue to pass.

The final source manifest is `fnv1a64:1cf1bd6873b29408`: 324 files /
3,145,643 source bytes. Fresh full cold/warm self-hosts pass on the same 8 MiB
Workbench setup in **166 s / 9 s**, producing **367,932 B** exactly matching Rust
and the release bootstrap. Cold rebuilds all 208 modules; warm reuses all 208.
Exit codes, START/DONE and scratch cleanup pass. The release is 44 B above the
ownership checkpoint; no heap-owner fields or allocation policy changed. The
comparative heap figures above belong specifically to `05dbd6c1`; they are not
an additional heap measurement of this follow-up.

Both native diagnostic probe variants, strict Clippy, formatting, boundary tests
and the native deterministic gate pass after the repair. Its export, full case
and result are `release-diagnostics-final`, `diagnostics-own` and
`diagnostics-own-native.result.json` under the retained artifact directory above.

## Token-native macro descriptor design — 9 November 2026

**Rust contract proof and native implementation qualified.** Erik approved
TKVM-authoritative lexical boundaries and a
reference-preserving implementation on 9 November 2026. The concrete contract
below replaces the previous broad scanner-removal proposal. Package bytecode
programs and Rust production macro routing remain unchanged. The source-based
native reference is frozen outside the working tree for direct comparisons.

### The policy decision behind the simplification

Exact preservation of the current descriptor character parser is not token-only.
TKVM recognizes a trailing prime as part of an identifier; the character parser
can interpret it as a quote and inspect a tail that TKVM discarded as a comment.
Adding that second interpretation to acquisition would relocate the scanner.

The agreed direction for this proof is **TKVM-authoritative lexical boundaries for
macro descriptors**: comments, strings, token boundaries and skipped trivia come
from the selected lexical producer. Envelope, argument, formal and delimiter rules
remain package-selected PRVM grammar. Exact argument/default spelling survives
only as opaque bytes for copying, never as source to parse again. This is a
deliberate lexical-policy change, not incidental compatibility repair. Native
callers now use it; the Rust production MacroProcessor remains the reference.

| Input / domain | Reference distinction | Token-native policy |
| --- | --- | --- |
| `.m AF', b` | TKVM emits a primed identifier; descriptor quote tracking can produce one argument. | Two arguments; the prime belongs to the identifier. |
| `.m AF' ;x', b` | Descriptor can inspect the discarded comment tail and require an unmappable argument. | The actual TKVM comment ends the descriptor input. |
| `.macro m p==1` | Core MacroProcessor accepts textual default `=1`; descriptor with actual TKVM rows rejects the partial `==` token span. | Require a standalone `=` separator; reject this spelling. `p= =1` retains an explicit separator and a separate default token. |
| `.m ), b` | Independent delimiter depths saturate, intentionally accepting an unmatched closer. | Retain the current two-argument result; do not impose strict balancing. |
| `.m  a, b  ` | Whole-list `.@` observes trailing whitespace and original spelling. | Preserve exact copied bytes; do not rebuild them from normalized tokens. |
| `.m( a, "x,y" )` | Quote choice and escapes affect exact substitution text. | Treat a string token as opaque grammar input and copy its original spelling. |
| Unicode whitespace / direct service tests | Descriptor trim accepts Unicode; ordinary native TKVM currently recognizes space/tab. | Follow the selected tokenizer's skipped trivia; direct-service tests do not prove ordinary tokenizer acceptance. |
| Unterminated strings / native input | TKVM can fail before descriptor acquisition. | Preserve the existing lexical failure boundary; do not infer native acceptance from raw descriptor/core tests. |

Macro/formal names can retain their existing restricted identifier grammar via a
small predicate over lexical name payloads. That predicate is retained work, not
part of the scanner deletion. Body-fragment substitution remains a separate
lexical service; this change does not rewrite all macro semantics.

### Persistent input: reuse token rows, retain one opaque extent

Current TKVM numeric normalization and composed-name processing retain physical
rows, source spans and token count. They append metadata/change annotations;
there is no need for a second pre-composition token representation. Consume only
the declared lexeme bytes, excluding appended numeric/recipe metadata.

`CallStatus`, `CallHandle`, `CallRecipeStatus`, `HeaderStatus` and `HeaderHandle`
are removed from the private capture record (20 bytes), replaced with:

| Relative offset | Field | Meaning |
| ---: | --- | --- |
| 0 | `CopyStart:u32` | Original zero-based byte offset of the opaque extent. |
| 4 | `CopyBytes:u32` | Bytes retained for copying. |
| 8 | `CopyOffset:u32` | Offset from the owned capture record to those bytes. |

All fields are big-endian. Derive `CodeEnd = checked(CopyStart + CopyBytes)`.
For an empty extent use `CopyBytes=0`, `CopyOffset=0`, `CopyStart=CodeEnd`.
Existing `SourceBytes` still bounds the complete original physical input.
The fixed capture header shrinks **56→48 bytes**. Token rows remain 20 bytes;
existing lexemes and whole-line fragment plans remain. Opaque spelling follows
those plans inside the existing owned plan region; `PlanBytes` includes both.
No head cache, new flags, process pointers or legacy capture reader is added.
TKVM keeps its existing one-based, half-open source columns; the descriptor
boundary converts them once to zero-based byte offsets with checked subtraction.

For a possible dot call/header, the existing package-selected head service finds
the complete physical head frontier; never assume `HeadToken+1`. Retain from the
first following token through CodeEnd. This preserves parentheses/interior space
and trailing trivia. `.macro m` conservatively retains `m`; `.m` with only trailing
trivia needs no copy. Unknown dot/composed heads stay eligible regardless of
current binding. If speculative head selection fails, conservatively copy
`[0,CodeEnd)` and let replay reselect; do not create an eager diagnostic or a
successful ineligible classification. Ordinary dot directives may retain unused
spelling, a real cost to include in measurements.

Capture creation validates numeric addition, CodeEnd ≤ SourceBytes and the owned
copy extent. Descriptor input validates ordered token spans, lexeme bounds and
all selected copy spans. Tokens before CopyStart remain valid. UTF-8 source
boundary validation belongs to the lexical producer; replay validates numeric
bounds without inspecting opaque text. Existing fragment-recipe failures retain
their selection policy. Selected call arguments use the existing fragment lexical
service over their exact spelling view, producing argument-relative recipes.
Whole-line recipe binding remains in `macro_plans.bind`.

### TKVM result and PRVM request

Native returns **D4=CodeEnd** on successful `tkvmRun68000`, zero on failure; it preserves
D0–D3 meanings and the remaining documented preserved registers. Record the
boundary in the actual tokenizer comment action before its cursor advances to
input end. One invocation-local long grows 36→40 bytes; removing D4 from the saved
register set keeps the total interpreter stack footprint unchanged. There is no
global last-result field or extra output token. Direct callers and harnesses were
reviewed; frontend save/restore paths capture the result before restoring D4.
Package-controlled lexical paths must expose their actual comment boundary;
frontend must not rediscover a semicolon or assume skipped bytes are ASCII spaces.

The macro-descriptor service uses a **112-byte** request:

| Offset | Field |
| ---: | --- |
| 0–105 | Existing common PRVM request prefix. |
| 106 | `SelectedRole:u16`: CALL=1, MACRO=2, SEGMENT=3. |
| 108 | `SpellingStart:u32`. |

The existing source pointer/length fields mean opaque spelling pointer/length for
this entry. CodeEnd is their checked original-offset extent. The service checks
available/declared size before reading the extension. Copy via
`pointer + (start - SpellingStart)`; never fabricate a pointer before the buffer.
Other services retain their 106-byte request. The aligned request allocation is
112 bytes either way; placing the new long at 108 avoids an unaligned extension
and grows the request reservation by **4 bytes** over its old 108-byte reservation.
The CodeEnd slot and macro-plan spelling-base input add another four bytes each
to the derived frontend scratch layout.

`initialPlan` forwards its role from ordinary numeric/package selection;
generated calls supply CALL. It no longer rediscovers the strings
`MACRO`/`SEGMENT`. The executor validates the role enum and compatibility with the program's
call/header mode; retain name, label, envelope, bounds and atomic-failure checks.
This defines the service as parsing a **preclassified** envelope. It cannot
independently reject a forged `.segment m` request marked MACRO. Source heads obtain
roles through the existing classifier; direct harnesses supply explicit roles. This
is an explicit service-precondition change, not equivalent standalone recognition.

Direct-line and generated-call entry points produce the same transient lexical
view. Generated calls keep their existing single TKVM pass and synthetic-head
mapping. Migrate the single current VM contract and affected producers together;
retain no runtime version dispatch or old-format executor.

### Execution and ownership

```text
lexical acquisition: TKVM rows + actual code end + opaque spelling + line recipes
    -> retire original source
    -> ordinary contextual binding selects a call/header role
    -> PRVM parses tokens, returns token-index spans
    -> translate once through the final packed map
    -> create the existing owned final plan and copy selected opaque spans
```

No descriptor grammar runs for an unselected role. Strings are opaque; comma
splitting uses the existing three independently saturated delimiter depths.
Header/name-first parentheses remain distinct. Formals use token boundaries and
a standalone assignment separator; defaults and `.@` use exact opaque copy spans.
Failed requests publish nothing. Token-based step charging is an explicit VM
contract change requiring bounds/budget tests, not an unmentioned free speedup.

Retain final plans in the existing macro/template owner; no result cache is added.
For M non-inactive acquired lines, G generated-call descriptor executions and D
selected physical call/header plan creations, reference descriptor invocations are
approximately `2M+G`, versus replacement `D+G`. D includes body-definition planning;
repeated replay can increase D. Lexical fragment work remains separate. This
identifies avoided work, not measured seconds or a universal speedup.

### Rust production must participate

[`macro_descriptor_vm.rs`](../../crates/opforge-vm/src/macro_descriptor_vm.rs)
is currently chiefly an oracle for its tests and native comparison. Production
[`MacroProcessor`](../../crates/opforge-core/src/macro_processor.rs) still uses
raw envelope/argument/default parsing. Migrating only the oracle is insufficient.
VM already depends on core; core cannot simply call back into VM.

A viable boundary is one token-native macro grammar implementation in the existing
core layer. The PRVM executor validates/executes its package program and uses
those operations; MacroProcessor uses the same operations and validated grammar
policy. Existing core Tokenizer supplies standalone lexical input; active
assembler callers must supply package TKVM lexical results through a narrow
provider boundary. These are lexical providers for one grammar, not a retained
text-parser fallback. Policy defaults need one owner; do not hardcode divergent
core/package policies. Context changes, body activation/error timing and roughly
51 construction/default references need a real migration inventory. No new crate,
universal token framework or general plugin architecture is proposed.
The existing core Tokenizer already returns an End token whose span starts at
the actual semicolon boundary or input end; that provider needs no comment
rescan. The portable VM result now exposes explicit CodeEnd metadata from actual
scanning; its existing token-vector APIs retain their results and error behavior.

### Measured native source cost

| Native family | Physical-line change |
| --- | ---: |
| Descriptor executor and ABI, including name predicate and request validation | −295 |
| Frontend/capture/plan/statement integration, including copy ownership and all constructors | +113 |
| TKVM CodeEnd result and shared local frame | +13 |
| Native production subtotal | **−169** |

Native production falls **116,159→115,990 physical lines**, including the new
private include and all replacement callers; tests/debug are excluded. The release
image falls **330,984→330,636 bytes**. No moved-code or test deletion is credited.
The primary simplification is one lexical interpretation and no speculative
call/header descriptor representation.

For A4(x)=four-byte alignment, N token rows, L lexeme bytes, old C/H/W plan bytes,
new retained line-plan bytes W' and additional opaque bytes S:

```text
old = A4(A4(56 + 20N + L) + C + H + W)
new = A4(A4(48 + 20N + L) + W' + S)
```

The header saving alone does not establish lower heap peak: resident page budgets
stay bounded, and ordinary dot lines can gain spelling. The comparative results
below distinguish cumulative retained capture data from resident heap.

### Rust contract proof result

[`macro_lexical.rs`](../../crates/opforge-core/src/macro_lexical.rs) owns the
candidate grammar and the shared descriptor/error encoding. It receives lexical
rows, numeric spelling bounds, a trusted selected role and grammar policy. It has
no source-string or opaque-byte-buffer parameter. The experimental
`macro_descriptor_vm::execute_tokens` bridge validates the existing package's
program before applying that policy. The source-based executor is retained
unchanged as the reference; neither executor has become the production
MacroProcessor parser. This is temporary experimental duplication, not a second
supported VM version.

The TKVM result reports the comment boundary when its comment action runs, before
the cursor skips to line end. Core-scan programs use the actual End span. Skipping
input alone does not imply a comment. No frontend comment rescan is added.

Eleven VM contract tests use actual m6502, m68000 and Z80 TKVM rows rather than
character-per-span stand-ins. They compare generic/fast tokens and CodeEnd, ordinary
descriptor encodings against the reference, and selected substitutions against
the live MacroProcessor. They cover generated call text from ordinary substitution,
physical placeholder rows, exact case/quotes/escapes/trailing whitespace, typed and
empty defaults, name-first headers, nested and saturated delimiters, suffix-only
owned spelling with original offsets, the explicit prime/default-policy differences,
configured comments, malformed programs, role/mode mismatches, bounds, capacity
and step limits. Parsing succeeds after the acquisition source is discarded.
Three core grammar tests and two scanner-boundary tests supplement that proof.

The selected role remains a **trusted caller precondition**. Tests use a narrow
lexical test namespace; they do not qualify production head classification. The
service deliberately cannot detect a forged MACRO classification for a SEGMENT
head. Full program validation precedes grammar parsing, and token visits replace
source-byte budget charging; error precedence and budget thresholds are not
claimed identical to the reference.

Rust production integration still needs actual head-classifier wiring,
context-sensitive lexical-provider selection and activation/error-timing coverage.
A regression explicitly preserves the current
acceptance of an unused macro containing a malformed string, while eager TKVM
acquisition of that body fails: the proof must not be installed eagerly into
production. Native now implements the request/capture layouts above. Its results
must distinguish component proof, intended lexical changes, existing macro
mismatches, and full cold/warm 8 MiB self-host proof.

Validation: affected core/VM suites, strict affected all-target Clippy, assembler
library compilation, formatting and workflow/architecture guards. No native run,
runtime measurement, heap measurement or code-reduction claim belongs to this
Rust checkpoint. Native qualification is recorded separately below.

### Native implementation and qualification

The descriptor executor no longer traverses source bytes. Acquisition retains
only whole-line fragment candidates and opaque spelling; replay's existing
`templates.role` selects descriptor execution. Generated calls keep their single
TKVM pass and synthetic head. Macro plans validate and subtract `SpellingStart`
before copying from the owned view. All constructors, including statement-defined
templates and direct fixtures, initialize that new input. No result cache or
runtime compatibility branch is added.

Fresh native component checks pass: 42 exact descriptor cases in release and
instrumented builds, shared fragment transport, macro-plan clone/rebase and
overflow, and statement-template execution. The expanded 54-case macro matrix
has identical native outcomes on reference and replacement: **48 match Rust and
six remain mismatches**. Exact mixed case, defaults, quotes/escapes and complete
supplied-list whitespace pass on both 68020 and 6502. Four mismatches are the
previous public-qualified/unscoped-loop behaviors; the two new cases expose a
pre-existing composed template-head failure on both targets. Those expectations
remain strict; the broad test is not reported as passing.

The frozen reference, candidate exports, inputs and native receipts are retained
at `/private/tmp/opforge-native-token-descriptors-xqejag6j`. The first four
`final-comparison` cases use identical frozen inputs: 293 source files /
2,849,878 bytes, identical package bytes, command `opforge src`, disk captures and
one shared `build/ofm` directory. Both releases run with host compilation idle;
memory uses separate five-define MEMD+CAPTURE bootstraps.

| Frozen-input measurement | Reference | Token-native |
| --- | ---: | ---: |
| Release cold assembly | 188 s | 190 s |
| Release warm assembly | 53 s | 49 s |
| Cold tracked owned-heap peak | 3,113,920 B | 3,116,352 B |
| Warm tracked owned-heap peak | 2,972,048 B | 2,972,064 B |
| Cumulative retained capture data | 25,032,580 B | 21,963,612 B |

Cold runtime and resident heap are effectively unchanged. The warm difference is
one release pair, with a one-second guest clock; it does not establish a repeatable
speedup. Capture data falls **3,068,968 B / 12.26%**, including 1,135,168 fewer
header bytes and 1,949,647 fewer plan/spelling bytes, partly offset by alignment.
That is less retained data and storage traffic, not 3 MiB of peak-RAM savings.
The existing preparation-materialization copy bucket also observes new suffix
staging; its individual before/after totals are not used as a comparable saving.

All four comparisons complete fresh cold/warm protocols, exact live Rust output,
cold rebuild of 194 modules and unchanged warm reuse of all 194. Separate memory
runs finish with zero owned allocations and balanced allocation/free accounting.
The observed candidate instrumented process envelope is **3,575,320 B**: tracked
cold peak plus 393,432 B linked reservation and the 65,536 B stack budget. This
leaves 3,240,424 B within the agreed 6.5 MiB process budget; allocator/OS overhead
is not silently included. Both actors complete on the same **8 MiB 68020** profile
with installed Workbench/utilities, a plain backdrop, and no extra RAM/RTG memory.

The final current-source self-host passes **184 s cold / 49 s warm** under that
same 8 MiB desktop and stack configuration. It assembles all **294 source files /
2,850,307 bytes**, rebuilding all 194 modules cold and reusing all 194 warm. Both
phases exit zero with fresh completion and produce the same **330,636-byte** Hunk
as live Rust and the bootstrap itself. Scratch files are gone after completion.
Its receipt is `final-comparison/5-candidate_selfhost/result/native-result.json`.
This own-source proof is separate from the fixed-input comparison above, which
assembles the reference's source and therefore is not the candidate assembling
itself. Heap figures above belong to that explicitly frozen workload, not an
additional own-source memory measurement.

The preceding broader frontend review also rejected root/configuration scope
sharing (overlapping semantic lifetimes), specialized configuration frontends
(replacement growth), removing grammar activation (workspace switching survives),
raw-line adapters (31–62 production lines) and borrowed-token views (scratch still
needed by generated input). Those removals are not part of this proposal.

## One frontend preview policy

Frontend binding now reads the canonical `Scope.PreviewBinding` policy. The duplicate
frontend word, reverse `SESSION_FRAME` pointer and duplicate private saves/restores
are removed. Existing nested scope restoration, writer scratch borrows and
activation of template callback/package context remain. The 90-byte raw Frame
keeps a 92-byte aligned allocation; scratch loses four bytes and private preview
frames lose two bytes. Frame longword fields are grouped before word fields,
keeping each longword four-byte aligned within that allocation. Production loses
16 lines including the alignment follow-up; no new session/transport is added.

The expanded lifecycle probe passes fresh native execution: an already-active
preview survives success and rejection without reference publication; ordinary
binding of the same owned record then publishes normally. Existing two-session
grammar/activation/finish checks remain. No moved-descriptor proof is claimed.
Formatting, strict Clippy and the complete native gate pass. Full current-source
cold/warm and separate allocation qualification pass;
[resource status](native-performance-diagnosis.md) records the matched comparison.

## Pager-owned copied reads

`paged_store.copy` shares the existing pin/residency path, validates the full live
span before writing and balances acquired pins on success and short reads.
Lexical copied readers no longer manage the lease protocol. Mutable writers still
commit before release. Generic 32-byte groups and longword/byte tails retain
longword entry copies; no cache, callback, persistent state or allocation is added.
The two lexical caller save frames fall 56→16 and 56→20 bytes.

Production grows 34 lines. Existing probes now exercise tails/odd addresses,
canaries, register/stack/CCR preservation, retired spans, dirty writers and backed
reload pressure/retry. The original append-allocation fault remains the only
injection; no reload-OOM/I/O-fault coverage is implied. Formatting and host probe
assembly, fresh native component checks and matched full cold/warm qualification
pass. The heap peak is unchanged; no CPU-saving claim is made.

## Single compiler result

The compiler now returns only the finalized image. Its validated semantic tail is
read or borrowed in place; `CaptureTemplates` is the explicit capture intent.
The optional second result and its alias/empty-owner/copy paths are removed.
The in-process context shrinks 56→52 bytes; all consumers use named offsets or
fill the unchanged three-field prefix to the published extent. The stored OFMA
layout, public template closure, raw-text/replay entry and callbacks are unchanged.

Production loses 43 lines. The lifecycle probe still rejects initialization and
serialization failures, checks empty failed output, then validates both real
interface tails and compares two distinct successful images after reuse.
Independent source review, host/native lifecycle probes and matched full cold/warm
qualification pass. Normal CLI compilation already requested only the image;
heap peak stays unchanged and no runtime gain is established.

## Named declaration, template and provider contracts

Declaration capture now uses the packed-source declaration fields, including its
own marker rather than an unrelated branch-record qualifier at the same offset.
Template invocation phases, provider readiness and physical facet bit indexes
have names at their actual owners. Mask values and byte-bit indexes stay distinct;
value and template publication policies remain separate. Preparation-value state
fields are private, with direct internal struct fields replacing redundant aliases.
The real cell-allocation fault probe retains the same injection boundary. Stale
acquisition, lexical notification and expression-payload comments are corrected.

The bounded tranche adds eight production lines. Host export proves exact identity
of the 331,112-byte release executable, its Rust output and the 344,482-byte package
against the controller checkpoint. The gate, formatting, boundary tests and owner
probe assembly pass. The combined current-source native qualification also
passes; no new resource gain or complete native-offset audit is claimed.

## ExprVM and template controller phases

The current controller checkpoint keeps the one shared ExprVM opcode loop and
separates initialization, result publication and failure rewind into private
routines. `evaluateMode` falls from 966 to 868 lines; no per-opcode call is added.
Template traversal keeps frame selection/floor/exhaustion in `next` (837→162
lines), with private record expansion, lexical recipe, open/close envelope and
captured-plan completion routines. The token loop remains intact. Helpers own
their scope/session stack pair rather than reading the parent's saved-register
frame. No persistent state, dispatcher, owner or heap allocation is added.

The combined owner/caller code grows **142 production physical lines** after
formatting. Release images grow 52 B for the ExprVM phases and a further 144 B
for templates. Maximum extra transient stack is 4 B and 16 B respectively.
These are readability costs, not code-reduction claims. Full identical-input
reference/Expr-only/complete timing and allocation qualification passes, with a
release repeat for all three. Timings vary; no speed gain is established.
Eleven affected native groups pass; the macro matrix has four mismatches from
two preexisting behaviors, reproduced by the old engine through both transports
and recorded in [product gaps](native-runtime-reset.md). No expectation was
weakened. Strict Clippy, formatting, complete native gate and boundary tests pass.

## R1 assembly execution controller

The former 824-line `execute` routine is now a 143-line lifecycle dispatcher.
Eight private routines separate frozen-identity validation, semantic initialization,
pass/sweep setup, record traversal, sweep closure, convergence and retirement.
The longest extracted routine is the 262-line traversal. These remain inside the
existing assembly owner: no new includes, public ABI, heap fields, allocation
policy, call inside the record loop or production selection switch was added.
The register frontier and session pinning contract are unchanged.

The dispatcher commits phase and suspension state. Traversal returns explicit
complete/frontier/terminated/budget results only at complete controls or records.
Scope closure precedes sweep transitions, sizing retries remain bounded, allocation
follows stable geometry, and final emission remains strict. API rejection preserves
the active session; execution failure and release retire its captured semantic
owner. The reviewed no-growth baseline names this partition explicitly rather than
mislabeling semantic routines as facades.

The purpose is inspectable control flow with neutral resource cost, not a speedup.
The unchanged `494915c5` controller is retained outside the tree. Both versions
assemble identical current source/package bytes for release timing and, separately,
tracked-heap accounting. The candidate's release comparison is also its full
self-host, including a cold rebuild and unchanged warm reuse.

The frozen workload is `fnv1a64:8172662d7aef4c62`: 324 files / 3,148,215
source bytes, with the same external BS39 68020 package as the reference. Fresh
release cold/warm runs finish in **170/9 s** for `494915c5` and **171/10 s** for
the refactor. This single pair provides no evidence of a runtime change: the
one-second differences are within guest clock resolution and run noise. Both
compile exactly the same input to the same 368,060-byte Rust oracle. The candidate
also equals its bootstrap, so its result is a complete current-source self-host.
Cold rebuilds all 208 modules; warm reuses all 208 and rebuilds none. Each phase
returns zero, with fresh START/DONE and no surviving capture scratch files. The
release executable grows 128 bytes relative to the reference implementation.

All four lifecycle controls pass natively, including budget-one nested loop/branch
suspension and PC-dependent while execution. Fourteen Hunk/mapped loop-layout
controls pass against live Rust on both the reference and candidate across 68020
and 6502. Their previous mapped-loop rejection expectation was stale: the default
private-module path materializes those controls before the raw layout boundary.
They now require exact successful artifacts, using the existing correctness-only
batch transport for flat outputs. This changes no production behavior and adds no
observer framework.

Separate allocation-accounting runs on those identical inputs report:

| Metric | `494915c5` reference | R1 controller |
| --- | ---: | ---: |
| Cold tracked heap peak | 4,100,912 B | 4,100,912 B |
| Warm tracked heap peak | 2,230,952 B | 2,230,952 B |
| Cold allocated/freed | 216,512,160 B | 216,512,160 B |
| Warm allocated/freed | 13,790,080 B | 13,790,080 B |
| Instrumented static reservation | 424,648 B | 424,788 B |
| Release static reservation | 419,680 B | 419,816 B |
| Terminal tracked ownership | 0 B | 0 B |

Heap usage and allocation work are identical. The instrumented static increase is
140 B; release static reservation grows 136 B. Heap plus instrumented static
reservation and the 65,536-byte stack totals 4,591,236 B (4.38 MiB), leaving
2,224,508 B within the 6.5 MiB process allowance before loader overhead and
untracked allocation. Both configurations complete under the same 8 MiB profile
with installed Workbench/startup utilities and a plain backdrop. This establishes
fit in that environment, not 2 MiB fit or physical Amiga runtime. Accounting-run
timings are excluded from the release comparison.

The assembler host suite passes 1,944 tests (731 ignored), with focused native
execution of the lifecycle and loop-layout controls above. Strict assembler
all-target Clippy, Rust/native formatting, the native deterministic gate and
47 boundary-check tests pass. Independent source review found no semantic-order,
ABI/CCR, cleanup or proof weakening in the combined change.

The preserved reference, exact source/package inputs, release/accounting exports
and complete results are outside `target` at
`/private/tmp/opforge-assembly-r1-l9ey8naa`. `comparison-summary.json` checks all
four cases have identical source/package/oracle rows, fresh successful cold/warm
completion, correct 208-module cache counts, exact Rust outputs and clean scratch.
The candidate release case additionally proves bootstrap equality. Case names are
`final-reference-time`, `final-candidate-time`, `final-reference-memory-case` and
`final-candidate-memory-case`; `environment.json` and `workbench-boot.json` record
the selected emulator and desktop.
