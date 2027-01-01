# Native structural simplification

## Current state — 2026-11-09

Five structural cuts, the remaining VM contract consolidation and the seven-item
quality pass are complete. Six quality items changed code; the binding-context
review retained the existing boundary. Final aligned-source qualification passes.
The latest migration separates program kind from revision and retains one current
v1 per VM, with no native revision awareness. It also repairs shared Rust/native
Hunk field coverage. Fresh full cold/warm release and separate allocation checks
pass on the maintained 8 MiB desktop; prior cuts and DOS alignment repair remain
qualified. Frozen references and
`--reference-modules` remain available. No production selector, observer framework
or compatibility executor was added.

| Cut | Removed responsibility | Net native production lines | Implementation |
| --- | --- | ---: | --- |
| Indexed section geometry | Two-slot/ordinal executor and mapped sweep selection | −1,103 | `b300a09b` |
| Direct EXVM postfix | Temporary AST arena and separate lowering traversal | −435 | `bfddef7a` |
| Statement-definition queries | Caller-wide scope, name and plan arrays | −584 | `3b4db00b` |
| Shared ExprVM execution loop | Separate scalar decoder/executor and last-result state | −370 | `8f2b7f5d` |
| Generated macro-call parse | Packed inventory, second lexer and ordinal plan merger | −777 | `5ad16de8` |
| ValueVM v1 | v2 builder and native version argument/checks | −11 | `e59928e9` |
| Acquisition notification | Unused packet, old-path comparison and forwarding adapter | −51 | `e725815a` |
| DOS buffer alignment repair | Platform-owned alignment independent of caller stack | +14 | `0c09631a` |
| Remaining VM contracts | Revision-selected builders/executors and native revision fields/checks | +1 | `e685fb1d` |
| Preparation-value ownership | Import-owned value layout exposed to eleven consumers | +372 | `dbdb09e9` |
| Quality follow-up | Controllers, named contracts, single compiler result, copied reads and canonical preview policy | +125 | `5311b5d3` through final alignment |
| Total | Replacement code, callers and repairs included | **−2,819** | |

Native production falls **118,978→116,159 physical lines** and **110,301→107,575
code lines**; files fall **285→280**. Release image falls **340,000→330,984 bytes**.
Counts exclude tests/debug; moved code and test repairs are not credited as
production deletion.

The latest contract migration falls short of its 100–180-line estimate. Changed
Rust production paths lose **29 physical lines**, excluding test-only items/files;
native production grows **one physical line** and loses three code lines after
proof safety and named constants. Its combined physical reduction is **28 lines**;
native probes grow 81 lines. This is contract clarification and a correctness
repair, not another substantial architectural cut. Its 52-byte executable and
1,588-byte package reductions are separate from source-line accounting.

## Cumulative simplification totals

The adversarial simplification campaign baseline is `f024486e`, after the
coordinator replacement. The current native implementation includes the completed
quality pass; package array sharing is `079e1f5d`. Counts below come from all Git-tracked native `.asm`/`.i` files, including replacement modules
and callers. Production excludes `tests` and `debug` directories.

| Measure | Campaign start | Current | Net change |
| --- | ---: | ---: | ---: |
| Production physical lines | 128,736 | 116,159 | −12,577 (−9.8%) |
| Production nonblank, noncomment lines | 119,315 | 107,575 | −11,740 (−9.8%) |
| Production files / module declarations | 305 / 209 | 280 / 194 | −25 / −15 |
| All native lines, including tests/debug | 160,774 | 148,432 | −12,342 (−7.7%) |
| External-package release executable | 366,332 B | 330,984 B | −35,348 B (−9.6%) |

The earlier ownership refactor grew production from 124,593 lines at `8611c5ab`
to 129,166 at `494915c5`. Against that pre-refactor starting point the current
net reduction is **8,434 lines (6.8%)**; the larger campaign reduction must not
hide the intervening growth.

Runtime has not improved proportionally. The campaign baseline's own-source
self-host took **170 s cold / 10 s warm**, versus **190 / 52 s** on the current
source. Source/package/module counts changed (206→194 modules), and the separate
warm-start pipeline was deliberately removed. These historical own-source times
are not identical-input measurements or an isolated cost of smaller code.
The [resource status](native-performance-diagnosis.md) keeps separate per-change
comparisons, including observed controller variability and the final alignment
pair; no cumulative speedup is claimed.

Tracked heap was 4,049,800 B cold / 2,226,728 B warm at the coordinator baseline,
versus **3,113,920 / 2,972,048 B** now. Different inputs/lifetimes prevent
attributing those changes to one optimization. The final accounted process floor
is **3,561,124 B**, including instrumented linked reservation and stack, excluding
untracked allocator/OS/loader costs. Current cold/warm release and accounting runs
complete on unrestricted 68020 FS-UAE with the installed 8 MiB Workbench/plain
backdrop and a 64 KiB stack. This demonstrates fit in that profile, not 2 MiB fit
or physical A6000 timing. The budget remains 6.5 MiB process / 1.5 MiB OS.

## Responsibilities after the cuts

Section layout owns one indexed `SectionSlot[8]` geometry. Raw unsectioned mode and distinct
scalar-flat/section-provenance policies remain. Sizing replay resets allocation
high-water bounds, preventing provisional larger branches from leaving stale
addresses or reservations. Flat BIN still cannot reorder physically stored
payloads; Hunk ordering remains separate.

The package-controlled EXVM grammar emits compact scalar or typed canonical
postfix directly. Bounded fragment starts and accepted field events replace AST
nodes. Typed retry, folding, grammar-only field classification, field ownership,
callback order, output limits, and syntax/depth/step error precedence remain
explicit. Compiler workspace is **3,436 bytes**, down from 5,720; no native
handwritten grammar was added.

Statement invocation reads canonical source exposures directly. Longest exposed
key, imported replacement, local overload order and same-definition deduplication
stay source-owned. Shared PRVM retains matching, scoring, ambiguity and
normal-before-fallback policy. A bounded invocation arena preserves the head/key
across facet reuse; plan borrows end before argument processing. Public operations
reject aliasing before mutation. Rust and native callers use the current contract
together.

`vm.exprvm.values_runtime` now owns one expression execution loop. Scalar entry uses **172 bytes of
caller scratch**, accepts no value owner and allocates no per-call heap; typed
entry retains the **4,652-byte owner-backed workspace** and descriptor arena.
Compact prescan remains. Scalar depth eight, provisional numeric values and
detailed errors stay distinct from typed depth 128 and unavailable values. Both
scalar formats use full-width Low/High symbol cells. Canonical scalar input must
end at its supplied bound. Direct failure labels preserve the native errors
without per-opcode status storage. The obsolete raw interpreter test ABI and
last-result singleton are removed; raw carriers remain test-only where required.
Scalar arithmetic has one implementation in ExprVM; assignment calls it directly
rather than creating synthetic programs. Source acquisition/replay stays with the
assembler.

Generated macro calls now tokenize expanded arguments once, with a temporary
`.x ` grammar head. The retained TKVM rows drive both operand packing and the
ordinary package-owned macro descriptor program. The actual numeric head and
optional label remain bound; map translation includes the terminal boundary and
shared starts for composite recipes. The synthetic name never reaches binding or
execution. Manufactured statement formals use ordinary plan creation with an
empty token map. Fragment recipes and declaration context remain supported.

The packed inventory executor, spelling-only lexer and ordinal plan merger are
gone, together with their Rust VMs/program generators and package fields. The
BS41 header used 246 bytes at that checkpoint. The
[current layout](../architecture/native-package-candidates.md) adds a candidate
directory. Surviving PRVM services retain their identities and v1 contract.
No older-container compatibility reader is retained.
Existing frontend fragment staging remains; workspace shrinks **7,468 B per
session**, rather than crediting all old spelling scratch as removable.

## Qualification status

The earlier generated-macro cut passes nine fresh native groups: generated
envelopes and inherited labels, cached/default/full-list substitutions, nested
strings, segment forwarding,
empty generated calls, core-body substitution, plan cloning, statement templates
and 38 macro-descriptor cases. The separate PRVM frame/dispatch smoke also passes.
The nested-parentheses regression now emits `01 02` like Rust instead of rejecting.
Focused clone tests retain malformed input, recipe rebasing, source retirement and
nonidentity map coverage. A read-only independent review found no actionable
caller, map, lifetime or capacity defect.

The latest package and VM suites pass **106 + 577** tests. The broad Rust
assembler suite passes **1,942 tests**, with one stale tokenizer-offset assertion
then corrected and passing its focused rerun (742 ignored). Strict all-target
Clippy for those three crates, workspace all-target checking, formatting, the
complete native gate, 33 boundary tests and 61 A6000-runner tests pass. Ignored
native tests outside the named groups are not qualified by the host suite.

Fresh native migration controls cover thirteen fixup field/proof cases,
75 package-validator cases and four full CLI Hunk controls: two exact Rust
artifacts and two rejections at the intended instruction line. Both field orders,
same-input siblings and consecutive VM executions retain their independent
coverage. A missed literal tokenizer revision check and a malformed new test
record were corrected before qualification; early setup failures are not Hunk
rejection proof. The later Constant-projection and multiple-relative-field
repair is recorded in the [parity inventory](native-runtime-reset.md).

Earlier follow-up controls cover eleven native ValueVM count cases, direct
acquisition callback/origin tests, both stack residues at DOS metadata calls and
the ten-step include/asset/search/shadowing/interrupted-publication incremental
control. All pass. The DOS alignment repair is included in the net code counts.

Current qualified source contains **293 files / 2,849,878 B / 194 modules**,
manifest `fnv1a64:3733af93721a2232`. Full cold/warm release self-hosting completes
in **190/52 s**, exactly matching fresh live Rust and its executing
**330,984-byte** bootstrap. All 194 modules rebuild cold and reuse warm.
Separate accounting runs pass with peak heap **3,113,920 B cold /
2,972,048 B warm**, total allocations equal frees and zero cleanup ownership.
The final alignment comparison keeps both engines on that same complete source.
Earlier per-change source manifests and observations remain distinct in the
[runtime and memory status](native-performance-diagnosis.md).

The broad Rust assembler suite passes **1,944 tests**, zero failures, 743 ignored.
Affected native owner/compiler/pager/preview/replay controls, strict assembler
Clippy, formatting, complete native gate and 33 boundary tests pass. The 50-case
macro matrix retains four preexisting mismatches (two behaviors on two CPUs);
these remain open strict tests. Ten template and twenty dual-artifact source
controls pass. Neither those controls nor self-hosting establish full parity.
Final evidence is outside `target` at
`/private/tmp/opforge-quality-items-7261r7yp/7-aligned-frame`.

The earlier generated-macro cut's matched pair was **191/53→190/51 s**, with
14,976 B less peak heap, 1,464,544 B less cold allocation and a 2,248 B smaller
executable. It did not establish a runtime gain. Its unchanged source/BS39/BS40
references remain at `/private/tmp/opforge-macro-single-rp2tlfw8`; these older
measurements are not added to the current comparison.

Previous four-cut qualification remains in Git at `087c9cbd`. Broader alternatives
were reviewed and not selected: template-wide fragment expansion repeats lexical
work; replacing shared template execution with capsules adds builders and lifetime
handling; repetition inventory and final block placement retain separate source
and layout obligations. No supported additional cut above 1,000 lines was found
in the latest investigation.

## Operand projection design review

The [completed paper contract and coverage matrix](native-operand-projection.md)
map all 27 current numeric projection variants. One package-owned program can
share structural navigation across conservative refutation, syntax-only register
binding and prepared evaluation. Those modes retain different effects: no value
evaluation or failed-row publication during binding, no positive match claim from
partial refutation, and sticky placement observations from failed evaluation.
Keep compact operands, exact spelling ownership and the shared expression VM;
no new AST, sidecar or source rereading is proposed.

Detailed replacement accounting narrows the largest reviewed scope to about
1,441 old native lines versus 1,010–1,580 replacement/caller lines: **139 lines
growth through 431 reduction**. Most syntax, scalar, product/tuple, identity and
relocation helpers survive. Rust's OPRD reconstructs already-projected records;
its small interpreter cannot replace input extraction. The broader contract is
**not selected for implementation under the substantial code-reduction goal**.

The cheaper exact-array sharing alternative is implemented as `079e1f5d` and
qualified separately. That frozen BS40 comparison shrank the 68020 package **478,010→346,070 B**:
6,665 physical projection arrays totaling 211,860 B become 2,224 arrays totaling
79,920 B, preserving every logical reference and descriptor. Native code and
schema are unchanged; package generation publishes only finalized append-only
offsets. All 16 generated target/dialect packages retain identical logical contents.

Fresh full cold/warm self-host on the same 8 MiB desktop emits the exact live Rust
and bootstrap **330,088-byte** Hunk: reference **189 / 54 s**, shared arrays
**192 / 51 s**. This single pair establishes no consistent speed change. Separate
matched-gate peak heap falls **131,944 B** cold and warm, with zero live ownership
at cleanup. The extra four bytes beyond the package saving are eight-byte
allocation rounding. See [current measurements](native-performance-diagnosis.md)
and the frozen batch at `/private/tmp/opforge-projection-sharing-smduclqi`.

The other rejected large inventories retain real responsibilities: post-stream
immutable dependency proofs differ from source-position known values; whole-block
reachability still needs a graph; binary-only capture needs spelling, contextual
plans and rebasing; pager retirement and page-batched mutation remain even without
external leases. Fixed-width expression literals threaten the 255-byte record
bound. These obligations must enter any future replacement budget.

The broader projection VM remains a paper design. The qualified fixed-descriptor
executor and its frozen reference remain; only exact-array storage sharing was
selected and implemented.

## Maintained ownership

SourceProgram is the sole configured publication-order authority. Acquisition,
configuration, binding, assembly and output retain their real source-order effects
and diagnostics. Compiled dependencies contribute one occurrence at their source
position. The existing whole-block queue links `(module, local owner)` nodes using
immutable relocation targets; actual root expressions still acquire root addresses.
There is no second graph, synthetic section/block/reference stream, copied edge
inventory or OFIP transport.

Compiled objects retain payload/extent/alignment, local owners, section identities,
relocations and actual exported values/templates. Empty section declarations still
matter. Typed value, nominal/member, template/provider, origin and package-state
semantics remain explicit. Generic infrastructure does not acquire CPU semantics.
Source/module forms outside current admission use the established supported path;
this work does not broaden nested or block-local `.use`.

Exports, address recipes and nominal forwarding finalize before one flat interface
write. Numeric preparation workspace retires at that boundary; closed values and
templates survive until serialization finishes. The finalized image is the sole
owned compiler result; callers validate or borrow its interface tail in place.
The root/private compilers share frontend and assembly
engines; removing their remaining lifetime/relocation/export roles without a
replacement object model was not shown to reduce total implementation.

One shared byte pager serves independent capture, prepared-record, lexical-name
and lexical-entry lifetimes. The earlier lexical tiers and repurposed name index
are gone. Capture/prepared/backed-name budgets remain 1 MiB/128 KiB/64 KiB;
semantic entries now stay in RAM chunks through scope release. The current
[resource status](native-performance-diagnosis.md) qualifies the scaling tradeoff.
Output streams from existing sections rather than allocating a second full Hunk.
The [ownership contract](../architecture/native-runtime-boundary-contract-v0_1.md)
and [module interface contract](native-module-interfaces.md) own detailed ABIs.

## Deferred qualified-name storage

Keep the native 255-byte qualified declaration-name limit for now. The future
design should intern individual path components and store their IDs in the
lexical name buffer. Represent each qualified path with its parent path ID and
final component ID so declarations in the same scope share their prefix. This
can reduce repeated spelling storage and support substantially longer paths.

Reuse the scope owner's lookup order for relative and explicit names, including
ancestor fallback and imported aliases. Keep declaration spelling and numeric
binding identity available to their existing owners. Reconstruct qualified text
at the listing, map and stored-interface boundaries that consume it. Before
adopting the representation, measure total peak memory, including the component
and path indexes, and check scope lookup, output spelling and stored-module reuse.

## Lexical journal removal

Private initialization creates a fresh scope, seeds actual configuration by name
and installs configured providers. Ordinary `.ofi` keys cover build/package/tool
identity, typed parameters, section state, meanings read by seeding and ordered
provider names. Stamps/dependency generations and atomic replacement remain.
Sparse exact physical-source guards cover template `Def.Origin` and optional
statement `Row.Origin`; missing/extra/truncated/mismatched guards safely miss before
hydration. Zero-origin behavior remains. No whole-scope snapshots, dirty
subscriptions, parent/delta chain, `context.ofx` or compatibility reader survives.

That qualified predecessor removed 1,400 native production lines. Its old matched
metadata total fell 353,768→280,253 B, including only 1,225 B of sparse guards.
Those are older-input storage measurements, not current heap savings. The larger
[owner-aware binding prototype](native-module-binding.md) remains separately
checkpointed and unqualified; it added 2,227 production lines and is not this base.

## Warm-start optimization retained as a design reference

Erik explicitly accepted slower warm builds to remove a second warm-start pipeline.
Ordinary per-module `.ofm` reuse remains. The retired cohort validated source and
asset stamps, search roots, package/configuration and context, then hydrated a
saved publication schedule with root capture/origin state. Admission failure fell
back before root mutation; post-admission failure was fatal.

Its historical 280-file same-input pair measured 56.28 s ordinary versus 8.06 s
bypass warm (227.00/228.24 s cold). The retired family alone occupied 2,657 lines,
plus adapters. These are not current-source timings. If warm latency warrants
future work, recover the avoided acquisition within the single source/object path;
preserve include/assets, search precedence/shadowing, configuration, torn state
and failed-publication tests rather than restoring a second scheduler.

## Remaining scope and release note

### Deferred adversarial decisions

Assessment updated 9 November 2026 after source review and an adversarial pair.
This assesses the deferred native alternatives, still-open code-review findings
and related workflow lessons. The language/CPU parity backlog remains separately
owned by [product status](native-runtime-reset.md). Erik authorized the ranked
quality work in order. All seven items now have
implementations or a current-source disposition, with final identical-input
cold/warm release and separate allocation qualification completed. Component
proofs pass, and the two preexisting macro behaviors remain strict failing tests.
This status does not claim that the
remaining language/CPU backlog or every A4/R1 concern is closed.

The earlier large-line-reduction filter was too restrictive for this assessment.
Code size remains a cost, but a smaller change can be valuable if it removes an
ownership mode, duplicated semantic knowledge, hidden lifetime or awkward caller
contract. Conversely, similar-looking loops are not necessarily duplicate policy.
A shared implementation is useful when it reduces the concepts callers must know;
mode switches, cross-owner reach-through and new transport layers count against it.
Keep the reference path and count replacement/test work as well as deletions.

#### Ordered quality work and current decisions

| Work | Implemented change or decision | Cost and limits |
| --- | --- | --- |
| Preparation values versus imports (A4) | `dbdb09e9`: one scope-owned value/parameter/evaluation lifetime; imports retain aliases, selections and visibility. Removes 23 external layout references across eleven consumers. | +372 production lines / +988 B release. Its matched pair preserves heap peak and establishes no material speed change. Different snapshot/parameter reset rules and fatal parameter-transfer failure remain explicit. |
| Expression/template controllers (R1) | `5311b5d3`: lifecycle/result/failure phases and template record/envelope helpers under existing owners; one opcode/token loop. Main routines fall 966→868 and 837→162 lines. | +142 production lines / +196 B release; no new heap/state or per-opcode/token calls. Repeated timings are variable; no speed gain is claimed. This is readability work, not completion of all R1 work. |
| Named layouts and truthful contracts (R3/D2) | `cfdc0b40`: declaration-owned offsets, private phase/readiness names, correct facet bit indexes, private preparation fields and accurate ownership comments. | +8 production lines. Release executable, Rust output and package are byte-identical. This is a bounded owner/consumer audit, not a complete native-offset review. |
| Optional compiler result | `5ebe30dc`: one finalized image result; the real interface tail replaces a second owned copy. Capture intent, serializer failure and repeated-reuse proof remain. | −43 production lines; context 56→52 B. Normal CLI already requested only the image, so substantial resource savings were not predicted. Raw-text input remains. |
| Known binding context | `fa1597a2`: retain the existing boundary. `prefixFind` already carries provider/prefix/local-module context; later registration scans have distinct value/template fallback policy. | No new ABI, state or wrapper. The historical 200–350-line and 195-line estimates are superseded, not current deletions or speed predictions. |
| Pager-owned copied reads | `99cfcf73`: one bounded copied-read API owns pin/validate/copy/release through existing residency. Lexical copied readers lose their lease protocol; mutable consumers retain it. | +34 production lines; no new cache/state/allocation. Caller save frames 56→16/20 B. Dirty/reload/retirement/atomic rejection/ABI probes pass. The matched pair leaves heap unchanged; release observations are 192/52→197/55 s, without a CPU-saving claim. |
| Frontend preview lifetime (A4) | `cde9b9b9`: existing scope policy replaces duplicate frontend policy and reverse session pointer; no facade/session owner added. | −16 production lines including the aligned Frame follow-up; allocation remains 92 B, scratch −4 B, preview locals −2 B. Nested restoration/reference-publication proof passes. Template descriptor activation and other frontend responsibilities remain. |
| Compiler raw-text input | Retain for now: direct-source probes cover explicit output and no-owning-module semantics beyond production replay. | Outside the authorized seven-item implementation. Removing it needs equivalent coverage without a replacement mode/framework; no CLI gain is established. |

Before the ownership change, the source inventory found **23 direct value-layout
references in 11 production files** outside the import owner: `imports.KNOWN_*`,
`imports.PARAM_OWNER` and `imports.EXPRESSION_SCRATCH`, excluding comments,
tests and debug files. This counts duplicated layout knowledge, not runtime work;
ordinary calls to import-owned evaluation add further coupling beyond that count.
Those references are now removed. Frontend export/parameter copying and
scope/configuration/cache consumers use the explicit preparation-value boundary.

Preparation state has initialization, reserve-before-publication, snapshot reset,
durable parameter export and release operations. Consumers request values or
borrow the existing typed-owner ABI rather than reconstructing the preparation
layout. No provider registry, duplicate value table, foreign-value representation
or compatibility facade was added. Value-at-use ordering, mutable invalidation,
nominal closure and macro declaration context remain explicit.

Quality is judged by removed cross-owner knowledge, cleanup modes and hidden
lifetimes, counting replacement/caller/test code as well as deletions. This phase
grows production by 497 physical lines; it does not claim another large code cut.
Static coupling, smaller frames and byte identity are distinct from measured
runtime or heap savings. Full current-source qualification is complete for the
combined implementation;
the resource status states its exact scope and measured costs.

#### Distinctions to retain

| Deferred removal/unification | Why retaining it currently improves quality |
| --- | --- |
| Sealed schedule | It ends configuration lifetime before private compilation. Removing it retains graph, index, paths, frontend and lexical owners across that boundary; ordering and publication acknowledgement still survive. The 100–300-line estimated reduction does not establish simpler ownership. Keep the boundary. |
| Shared projection VM | Refutation, syntax-only register-role binding and prepared evaluation have different effects and success meanings. Evaluation retains failed-attempt placement observations; binding must not publish partial proof. A common opcode language adds modes while scalar/product/tuple/identity services remain. Keep specialized execution and share only operations proven identical. Exact-array sharing already captures the measured package saving. |
| Provider/publication/export identities | Provider-local entity, consumer lexical name, source anchor, nominal identity and finalized fragment address answer different questions at different stages. Export compaction closes public nominal/member/template dependencies and prunes private names. A universal identity would conceal validation and retirement boundaries. Improve names/helpers where useful; retain the meanings. |
| Preparation hydration versus assembly seeding | They populate different destinations on opposite sides of frontend retirement. The reference already reuses positive demanded bindings. Removing a copy by extending foreign ownership through values, VMs and templates spreads lifetime coupling. |
| Repetition inventory versus activation/value snapshots | Inventory determines declaration ownership, alternatives and nested scopes before execution. Activation and per-iteration restoration consume that information. Zero/skipped iterations still require correct ownership. Keep these roles; clarify private traversal phases rather than inventing a generic walker. |
| Tolerant discovery, selected configuration and ordinary preparation | Discovery must avoid tokenization/diagnostics/effects in unused siblings; configuration waits for dependency values; preparation binds bodies. Their scans have different selection and diagnostic contracts. Combining them solely for DRY changes semantics. |
| Admission, normalized inventory and final image layout | Admission/private selection precede frontend completion. Inventory later needs lexical spellings, normalized geometry and empty declarations. Serialization already writes the final interface directly into the image tail. These are not three copies of the same state. |
| Binary macro substitution versus exact-text/composite recipes | Defaults retain declaration-context identities; embedded string/identifier substitutions have lexical meaning. All-text expansion repeats lexical work. Replacing execution with capsules adds builders and lifetime edges. Preserve representations and improve traversal clarity within the existing owner. |
| Pager pins, leases, retirement and page-batched mutation | Copied-read callers can be simpler without removing the protection needed by borrowed readers, mutable pages, eviction and retired ranges. Direct pointers everywhere would make ownership less safe. |
| Reference/fallback execution | Supported forms outside private-module admission still use ordinary replay. Keep `--reference-modules` and frozen qualified images. Removing real supported behavior is not DRY cleanup. |
| Common epilogues, cache shapes or names across unrelated services | Register/CCR/error contracts, alias-routing generations and stored-provider generations differ. Retain local conventions and distinct invalidation policies; textual similarity alone does not justify a framework. |

Sealed-schedule capacities illustrate the lifetime tradeoff, not a measured peak:
Work is bounded by `512 × 32 = 16,384 B`, excluding names/dependency pools.
Potentially retained owners include 14,368 B graph scratch, 21,508 B declaration
index, discovery paths up to 131,072 B, backed names up to 65,536 B per owner,
resident entry chunks up to 2,392,064 B per owner and an identity bridge bounded
by 524,280 B, plus frontend/configuration storage. Do not add these as a simultaneously observed live total. Their owners
are `modules.graph`, `source.declarations`, `source.program`/`paths` and
`symbols.lexical_store`; the live-owner alternative still lacks a peak-fit proof.

#### Performance and representation proposals

| Work | Broader assessment |
| --- | --- |
| Entry paging residency | **Resolved by `46b11dcd`:** existing RAM chunks replace Entry disk attachment after measuring 2.10 GB reads per incremental build. Names retain independent 64 KiB backing. Matched release 204/41/29→180/30/23 s; incremental tracked peak +384 KiB, with full 8 MiB proof. The old 128 KiB trial is superseded, not queued; see current resource status. |
| Recover fast warm builds | The retired bypass had a real historical 56.28→8.06 s warm benefit, but recreated a second schedule/journal/admission pipeline. Keep it retired. Future work should avoid acquisition inside the existing object path; no concrete equivalent replacement is selected. |
| Larger owner-aware binding prototype | Do not adopt the checkpoint in its present form. Its +2,227 lines are only one symptom: foreign ownership spreads through VM execution, compound cells and deferred macro contexts. No full cold/warm, peak-memory or 8 MiB proof exists. The current narrow-context review found no additional responsibility to remove. |
| Further binding indexes, pending-only/result caches and generic route cache | Small historical scan ceilings do not justify more invalidation/closure machinery. Import and stored-provider routing already have distinct bounded caches and measured historical benefits. Retain them; do not introduce a generic cache or semantic-result cache without a new demonstrated problem. |
| Binary-only capture / fixed-width literals / removing folding | Current proposals drop needed spelling/context/provenance or enlarge records beyond the 255-byte envelope; removing folding changes work and error timing. Reject those formulations. A future format needs a complete semantic/size budget, not an extra representation beside the current one. |
| Async object writing, public-name index and upstream interner trials | Do not restore their machinery on a DRY/clarity argument. Retained results were neutral, slower or more memory-hungry; ownership and invalidation remain real costs. New hardware evidence could motivate a separately bounded experiment. |
| More macro-only deferral observers/audits | Remain closed. Prior neutral experiments and the course correction do not justify another observer framework. Work should remove real work or clarify an existing boundary. |

Runtime and memory values above are retained scoped evidence or explicit estimates;
the seven authorized quality decisions now have their separately scoped proofs. The
[resource diagnosis](native-performance-diagnosis.md) owns exact inputs and limits.

#### Correctness, workflow and documentation follow-ups

The paused [language/CPU/CLI parity backlog](native-runtime-reset.md) remains work,
including source-state acquisition,
package phases, conditional/member ownership and broader macro/output qualification.
Those items deserve priority for correctness and product completeness when parity
resumes; a small code delta is not a reason to demote them. Repair Rust defects
before qualifying native behavior against them. This assessment does not silently
reopen parity or claim that historical failures still reproduce unchanged.

Related quality lessons in the [workflow notebook](../workflow/NOTES.md) also have
merit independently of code deletion:

- Prefer named owner layouts and accurate comments to unexplained packed offsets.
  The copied-read tranche also corrects the stale notification comment and removes
  overwritten notification-argument setup in `lexical_store.writeEntry`.
- Improve the explicit-path staging helper's failure report so partial staging is
  visible. Preserve its protection against unrelated staged changes.
- Replace brittle source hashes or documentation phrases only when equivalent
  responsibility/proof checks exist; deleting assertions is not better validation.
- Consider package-specified instruction-alignment and semantic code/storage
  shadowing diagnostics. Both address real failure modes; broad regex warnings
  would create a different maintenance problem. These are compiler-quality work.
- Diagnose host test-start delays with bounded evidence; use existing guest batching
  and shared qualification coordination rather than introducing another harness.
  Fresh ABI proof, failed-case isolation and independent phase exits remain required.
- Workspace approval friction needs correct workspace permissions, not an assembler
  redesign or an approval bypass. Prefer the current configurable model routing and
  deterministic scripts; no new workflow protocol is proposed.

VM-contract consolidation, the lexical journal and second warm/order pipelines
are already completed removals, not pending work. Keep the current contracts and
historical qualification scope explicit when reconciling older documents. The
[code-review disposition](native-code-review.md) still owns A4/R1/R3 findings; the
[operand projection reference](native-operand-projection.md) and
[binding disposition](native-module-binding.md) retain their detailed alternatives.

Proposed next-release entry: native placed alignment and shrinking mapped
reservations now share one section geometry; expression compilation removes its
temporary tree, expression execution shares one loop and statement invocation
removes caller-wide tables. Generated macro calls share one parse and now accept
the same nested parenthesized argument envelope as Rust. Runtime packages share
identical projections and ordered ID arrays. Each VM keeps its own v1
contract and distinct semantic kind. Regenerate native BS55 packages with
their consumers. The portable OPCP container remains at revision 2.
Native VM revision arguments, fields and checks are gone. Hunk field accounting rejects symbolic values that lack relocation or
position-independence coverage, even beside a valid relative field. Native DOS
metadata buffers are aligned independently of caller stack layout. Intended
source syntax is unchanged. Tagged release notes remain untouched; no upcoming
release version has been selected. Internal compiler/invocation callers migrate
to the current contract together; no legacy executor is retained before 1.0.
