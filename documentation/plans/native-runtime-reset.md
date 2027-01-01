# Native assembler status and completion

## Current product state

The maintained AmigaOS assembler starts at
[`main.asm`](../../native/motorola68000/amigaos/main.asm), selects `.cpu 68020`
and declares `build/opforge` as its Hunk output. It is the promoted product;
complete Rust language, CPU-family and output parity remain unqualified.

Deploy `opforge` beside `cpu-support/`. Each `cpu-support/<family>/` directory
contains `common.opn` and one `<cpu>.opn` per CPU. The CLI CPU and reached source
`.cpu` directives select packages automatically. Use `--package-path` to choose
another root. Builds can also embed selected CPU packages. The Rust host
generates the packages through the shared hierarchy model and
[`native_runtime_package.rs`](../../crates/opforge-asm/src/native_runtime_package.rs).
To migrate a `.bin` CPU support installation, regenerate the loader and
`.opn` package tree together. Fresh A6000 release and self-host bundles ship
all supported native families. Self-hosting uses the prebuilt 68020 package
to rebuild the assembler executable on Amiga.

`opforge src` reads `src/main.asm`, honoring source `.cpu` and `.output`
declarations. The root file's directory supplies default module/include roots;
additional `-M`/`-I` paths extend them. Ordinary CLI builds create bounded scratch
in working-directory `build/scratch` and reuse one persistent `build/ofm` object
set. `--capture-dir`, `--incremental-dir` and `--rebuild` override the corresponding
storage/rebuild choices. Product debug includes resolve relative to their files.
See the [native guide](../../native/README.md) for build and hardware commands.

Runtime and macro-selected includes can contribute module-scope imports and
complete sibling modules. Native preparation records the selected source and
uses the ordinary configuration and dependency order on retry. The caller
resumes after each sibling block. Focused comparisons with Rust cover external
template imports, sibling acquisition from counted and live-PC loops, and
inactive controls on 6502 and 68020.
Acquired imports capture their typed parameter sets at the executed `.use`
and rebind those sets through ordinary module configuration on retry. Semantic
replay checks the values again against the provider's configured parameters.
The corresponding 8 MiB native self-build produced the same 423,204-byte
Hunk as live Rust in both phases. The cold build rebuilt 221 modules in
279 seconds. The warm build reused all 221 in 9 seconds.

Flat PC-dependent `.if` and `.elseif` file actions use the live sizing
session and record decisions at the current PC. Both targets rejected taken
and untaken runtime include fixtures before the repair. Sixteen fresh
6502 and 68020 cases match Rust, including inactive missing files,
`.elseif`, `.else`, `.incbin`, and the existing flat and placed `.while`
controls. The 8 MiB release self-build matches the 423,700-byte Rust Hunk
in both phases. Cold rebuilt all 221 modules in 279 seconds, and warm reused
all 221 in 9 seconds.

Flat PC-dependent `.match` blocks with direct includes use the same sizing
session. Replay checks the selector and the case operands used for selection.
The selected `.case`, selected `.default`, and no-arm fixtures reproduced the
failure on 6502 and 68020, with passing `.if` controls. All 18 focused cases now
match Rust. The 8 MiB self-build matches the 424,328-byte Rust Hunk in both
phases. Cold rebuilt 221 modules in 280 seconds, and warm reused 221 in 9 seconds.

An already-defined macro can supply the source include to a flat PC-dependent
`.match`. The authored preview verifies and removes the transient call-plan
trailer before ordinary file classification. Selected and inactive macro calls
reproduced the failure on 6502 and 68020. The corrected executable passes all
20 focused cases, including the direct-include, byte-only macro and forward
selector controls. Both 8 MiB self-build phases match Rust's 424,848-byte Hunk.
Cold rebuilt 221 modules in 277 seconds, and warm reused all 221 in 10 seconds.

A flat branch or loop can now select a target-changing `.cpu` when preparation
can resolve its control. The previous executable rejected 18 cases across
6502-to-65C02 and 68000-to-68020 switches, including inactive arms and loops with
zero iterations. All 42 cases now pass in FS-UAE, with 39 exact Rust artifacts
and three expected rejections. The matrix includes constant and PC-dependent
branches, counted loops, live-PC `.while`, and forward matches that keep the
same target. Both 8 MiB self-build phases match Rust's 424,952-byte Hunk. Cold
rebuilt all 221 modules in 283 seconds, and warm reused all 221 in 9 seconds.

A flat `.match` can also select a target-changing `.cpu` from a forward scalar
constant. The earlier executable rejected both the active and inactive cases
in each switch direction between 6502 and 68020. The CPU matrix now matches
45 Rust artifacts and three expected rejections. An inactive forward `.default`
also matches Rust with the target package absent. Both phases of the 8 MiB
self-build match Rust's 425,324-byte Hunk. Cold rebuilt 221 modules in 284
seconds, and warm reused all 221 in 9 seconds.

Frozen layout now resolves a flat `.match` selector that depends on the
difference between a later label and an earlier one. The earlier executable
rejected the forward selector during layout on 6502 and 68020. Four focused
cases match Rust, including both early-label controls, and both assemblers
still reject the cases where the forward selector changes loop traversal.
Both phases of the 8 MiB self-build match Rust's 425,356-byte Hunk in the
minimal Shell and plain-background Workbench boots. Cold rebuilt 221 modules
in 266 and 269 seconds respectively, and warm reused all 221 in 8 and 9 seconds.
Attempts using the saved startup template timed out without guest completion.

On both targets, native previously accepted a winning `.case` with an
unresolved trailing operand before a selected or inactive `.include`. Rust
rejected both forms. Native now checks trailing value availability using the
live sizing frontier, and source control checks it before consuming an authored
include. All 30 focused cases pass, with 22 exact artifacts and eight expected
rejections. The controls include resolved compound values, binary includes, and
unresolved operands after the last source include. Both 8 MiB self-build phases
match Rust's 424,708-byte Hunk. Cold rebuilt 221 modules in 278 seconds, and warm
reused 221 in 9 seconds.

Literal `.region` bounds use the CPU active at declaration. The 6502-to-68020
switch now emits `$AA` at `$120000`, matching the all-68020 control and Rust's
Intel HEX. Declaring the same region before the switch still rejects. Final
placement uses the CPU reached at the end of the pass and checks both the base
and the inclusive extent. Nine fresh native cases match Rust's outcomes,
including two final 6502 range rejections, forward placement and `.pack`.
Both 8 MiB self-build phases match Rust's 424,712-byte Hunk. Cold rebuilt 221
modules in 281 seconds, and warm reused 221 in 10 seconds.

The provisional placement used by live include sizing checks region geometry
before the prepared `.cpu` controls execute. A 6502-to-68020 switch now reaches a
placed section at `$120040` with either a byte or a 68020 instruction before the
`.while`. Both includes emit the high address byte, matching Rust. Seventeen
fresh native controls pass, including the low-address and all-68020 cases and
rejection when the active CPU cannot emit at the placed address. Both 8 MiB
self-build phases match Rust's 424,716-byte Hunk. Cold rebuilt 221 modules in
282 seconds, and warm reused 221 in 9 seconds.

Placed-section live sizing preserves finalized address aliases and
same-section address differences in scalar constants. Eight fresh 6502 and
68020 cases match Rust, including the direct-label and flat conditional
controls. Both 8 MiB self-build phases produce the 423,844-byte Rust
Hunk. Cold rebuilds 221 modules in 277 seconds, and warm reuses all 221 in
9 seconds.

Native geometry uses the full 16-bit section and import-map masks.
The shared bounds cover preparation, placement, output selection and stored
module geometry. Nine packed sections and five disjoint map pairs reproduced
the previous restriction on 6502 and 68020. The new 26-case matrix matches
Rust through 16 packed sections and eight disjoint map pairs, and includes
two expected overflows. That revision rejected nine disjoint pairs, which
require 18 section slots. Hunk output retained the relocation to the
sixteenth segment in both stored-module and reference modes. The standalone
Hunk writer retains its own segment bound and matches the streamed Rust
artifact. The 8 MiB self-build matches Rust's 423,880-byte Hunk.
Cold rebuilds all 221 modules in 274 seconds, and warm reuses all 221 in
10 seconds.

Native now shares 32 source slots across concrete and logical sections. The
existing placement rules still apply, with separate limits of 16 map rows,
16 regions, 16 placements and 16 emitted Hunk segments. The old eight-pair
control matched Rust on 6502 and 68020, and the nine-pair case failed in
preparation on both. The widened map matrix passes 28 exact comparisons and
two expected overflow rejections, including nine and sixteen disjoint pairs
on both CPUs. A relocation to source slot 31 matches Rust in a 16-segment
Hunk in both stored-module and reference modes. Both 8 MiB self-build phases
on plain-background Workbench match Rust's 425,388-byte Hunk. Cold rebuilt
221 modules in 283 seconds, and warm reused all 221 in 9 seconds.

The current contract keeps each VM's own v1 and canonical OPCP revision 2
separating kind/revision. Native BS47 carries kinds
and bounded offsets without VM revision fields or dispatch. Rust/package/native
migrate together; regenerate prepared packages. The earlier separately qualified
release used a **344,482-byte** external m68020 package and **333,796-byte**
executable; those identities do not qualify the subsequent package changes.

The completed seven-item quality pass separates preparation-value ownership,
controller phases and copied-read lifetimes, names actual owner contracts, removes
the optional compiler result and duplicate preview policy, and retains the already
useful binding context. This improves ownership/readability; it is not a code-size
or speedup claim. See the [current decisions](native-structural-evolution.md).

The qualified source at `46b11dcd` is **297 files / 2,885,225 B / 195 stored modules**,
manifest `fnv1a64:6414dc7f0c707e29`. Full current-source 8 MiB self-hosting passes
cold/edited/warm in **176 / 29 / 22 s**, with every phase exact against live Rust.
Cold output also equals the executing **333,796-byte** native bootstrap. The edit
rebuilds three/reuses 192; unchanged reuse accepts all 195.

Early admission loads sparse unbound configuration from `.ofi`, then uses the
ordinary evaluator and later object admission. The duplicate physical `.bcp`
cache is removed; fresh source acquisition supplies the fallback. No second
schedule or ambient-state snapshot is restored. CFP records omit unused whole-line
recipes/copied source spelling; body misses still read complete source. Matched
runtime and separate heap results, code/cache costs and accounting limitations
are maintained in [performance status](native-performance-diagnosis.md#lean-configuration-captures),
with the [contract](native-incremental-preparation.md) as the behavior owner.
This remains far from the historical eight-second warm target.

Capture, prepared records and independent lexical names/entries share one concrete
pager. The ordinary bounded name budget is 64 KiB, and spare Fast RAM enables
[adaptive lexical storage](native-lazy-preparation.md). Entries remain in RAM
chunks, and the resident bridge owns hash/link metadata. An earlier unchanged-input
release pair improved cold/edited/warm **204/41/29→180/30/23 s**, with tracked
heap **3.09→3.24 MiB cold / 2.83→3.20 MiB incremental**. The workload fits the
maintained 8 MiB desktop, with cleanup reaching zero. These are separate release
and accounting runs, not complete-process peak or physical hardware timings.
Detailed identities, resource scaling and limits are in
[runtime and memory status](native-performance-diagnosis.md).

Current configuration replay and per-module reuse remain the warm path;
configuration input may come from its validated module transaction. The previous
optional warm-start bypass was removed to simplify ownership;
its historical eight-second warm result is not current behavior. Its benefit and
requirements remain a [design reference](native-structural-evolution.md#warm-start-optimization-retained-as-a-design-reference).

The maintained macro-heavy benchmark remains unqualified after earlier
reference and candidate failures. The
[prepared-page controls](../performance/apollo-68080-page-copies.md#prepared-page-controls)
now distinguish ordinary eviction from private include publication. Both
passed on the 8 MiB guest in ordinary and reference-module modes. These
checks cover their exact fixtures only. Self-hosting does not establish
complete CPU or language parity.

Completion proves fit in this 8 MiB setup at unrestricted emulator CPU speed.
The engineering budget remains **6.5 MiB process / 1.5 MiB OS**; physical 68020
timing and 2 MiB fit remain unqualified. The latest storage changes have no
physical A6000 qualification. Different inputs and machines are not an isolated speed comparison.

The last recorded broad Rust assembler batch passed **1,944 tests**, zero failures,
743 ignored. Strict assembler all-target Clippy, formatting, the native gate and
33 boundary tests pass. This does not qualify every ignored native test or the
full workspace quality gate. Existing native redundant-test findings need review.
The [audited-source inventory](../architecture/native-runtime-boundary-inventory-v0_1.md)
now covers relative and nested literal helper includes alongside the reviewed
module sources. Its checker and workflow tests pass; this structural review does
not resolve the broader qualification gaps above.

Preparation retains a failed tokenizer's status and physical source offset.
The CLI reports `tokenizer: status $XXXXXXXX, column $XXXXXXXX` alongside
the source path and line. Columns are one-based. Package-selected identifier
case rules are retained in native packages and applied by both identifier scans
and generic token emission. Lowercase remains the default policy.

## Implemented responsibilities and covered subsets

These are implemented boundaries with focused proof, not whole-area parity claims.

| Area | Current responsibility and covered behavior |
| --- | --- |
| Source representation | TKVM tokenizes physical input; retained numeric captures and packed records drive replay. Original text is not re-tokenized on assembler passes. VM-selected lexical recipes preserve macro/statement substitutions and diagnostic provenance. |
| Expressions and values | Shared EXVM owns grammar. Numeric preparation and ExprVM handle supported scalar/typed values, lists/ranges, structs, nominal members and certified immutable forward dependencies. Layout aliases retain relocation provenance. |
| Controls | Shared PRVM plans drive conditionals, match arms and counted/iterable/while controls. Executed declaration ownership, iteration snapshots and named acquired collections have focused two-package controls. Preparation-known acquisition is distinct from assembly-state-dependent acquisition. |
| Templates and statements | Shared signature compilation, typed matching, head selection and existing packed template cursors support direct, imported and expanded invocations, caller labels, lexical substitutions and declaration-relative provenance. |
| Modules | Discovery/order, aliases, selected names, typed `with` snapshots and stored interfaces have focused coverage. Values evaluate at the importing site and must be known there. Selection controls visibility; whole referenced `.block` units retain internal labels and fall-through. |
| Includes and assets | Inactive/unexpanded statements do not open files. Active includes preserve parent cursors, declaration origins and definition-relative paths. Static child streams can contribute modules and `.use` edges before graph ordering. |
| Text encoding | The shared text registry, directive/emitter path and ExprVM string provider have connected proof: 24 exact positive artifacts and 28 diagnostic rejections across 6502/68020. This supersedes the earlier component-only integration gap; wider text/language parity remains unqualified. |
| Data and layout | Generic data/reservation directives remain shared core behavior. Numeric spans support sparse forward/backward `.org`, later-write overwrite, initialized payloads and independent BSS geometry. Placed/mapped sections preserve address provenance. |
| Metadata and output | Dotted fields, metadata blocks and target overlays share numeric plans and output owners. BIN/FILL vectors are preflighted before opening output files. Bin, Hex, S-record and streamed Hunk paths have focused exact controls. |
| Module storage | Eligible dependency modules publish pointer-free `.ofm` code/data, relocations and assembly interfaces; consumers demand stored entities. Producer storage retires after publication. The root stays in the shared final driver. |
| Incremental reuse | Timestamp/size freshness, tool/package/configuration identity and dependency generations guard reuse. Cold and warm linking use the same persistent objects; unchanged hits do not rewrite them. |
| VM contracts | Each VM has one current v1. Semantic kinds select distinct executors; canonical OPCP revision 2 validates kind/revision and native packages omit VM revision fields. Producers, codecs and executors migrate together, retaining container identity and bounds checks. |

Mapped configuration allows imports after concrete section declarations.
The initial eight-slot native run matched 16 cases across 6502 and 68020,
including late imports, parameter transfer, inactive imports, two to four
map pairs and region overflow. In that run, five disjoint pairs exceeded
the native slot capacity. The change removed obsolete ordering scans and
added 48 bytes per scope's preparation scratch state.

Ordered `.pack in region : section, ...` now lowers to one bounded numeric group
and reuses the same placement-entry validation and allocator as `.place`.
Preparation stages the record and its name slots before publication; placement
preflights the complete group. The first proof used eight section and region
slots. Region cursors, section alignment and source provenance remain in force. Twenty fresh
pack/place controls pass: 12 exact outputs and eight expected rejections, covering
reversed order, dotted names, alignment, duplicates within/across groups, overflow,
inactive names and forward declarations. Existing ordinary Hunk/BSS and forward
placement controls also pass. This does not implement map files, listing output,
extended output options or exported-section files.

The former mapped `.while`/mutable-order backlog is stale. The frozen pre-map
image passes all 22 loop/layout controls, including eight new runtime/literal
comparisons covering PC-dependent loops, subsequent mutable updates, readonly
snapshots and reopened/cross-section state. Existing source-order traversal owns
these behaviors; no new layout execution path was added.

CPU/family/dialect semantics remain package-owned. Generic directives must not
fall through to instruction encoding. Full-family support requires the registered
pipeline and unchanged-source corpus, not a few representative encodings.

Typed configuration now preserves the source leaf boundary when it creates a
canonical name in the semantic scope. A root struct `Data` passed through `.use`
therefore no longer makes `kind=data` compare against `main.Data`. Existing
identities retain their boundaries. Section preparation now normalizes literal
names separately as described below. The focused 68020/6502 matrix covers 20 exact
positive artifacts and four expected rejections, including inline/external
imports, ordinary symbols, reopening, conflicting kinds and qualified-kind
rejection. The incremental regression now uses `Info`→`Data`; all six
cold/warm, value-change and nominal-rename phases complete with zero exits, exact
Rust artifacts and the expected rebuild/reuse counts. Each phase removes prior
outputs before assembling. The two-package embedded test image grows **152 B**,
from 717,852 to 718,004 B, with no new heap allocation. This is focused correctness evidence,
not a new full-self-host, memory-fit or performance qualification.

Dotted section names now retain their complete literal spelling across section
slots, placement, explicit import maps, compiled module publication and output
selection. Bare names select their final source component independently of the
first lexical entry's leaf metadata; `data` and `main.data` remain distinct in
both declaration orders. A scope-owned binder preserves the writer's lexical
environment. Each pending opening carries its declaring module, so dotted names
and declarations inside namespaces retain map ownership. This adds four bytes
to preparation section state and two bytes per concrete/logical opening; stored
module-image layout is unchanged. Incremental keys exclude the binder address.

`native_dotted_section_names_fs_uae` proves 20 exact flat artifacts, four expected
rejections and two exact Hunk artifacts on 68020/6502. Coverage includes repeated
suffixes, reopening, namespaces, imported aliases, both lexical acquisition
orders, mapped imports and two distinct map owners. The 24 ordinary section-name
controls remain green. Dotted cold/warm/dependency-change proof retains exact
Rust outputs, unchanged warm object bytes/timestamps and rebuild/reuse counts
`(0,3)`, `(3,0)`, `(1,2)`. The two-package test image grows **80 B**, from 718,004
to 718,084 B. These figures are correctness evidence, not a performance comparison.

At the dotted-name checkpoint `bb676b9d`, the 297-file export also completed
full cold/warm self-hosting on the maintained 68020 8 MiB FS-UAE profile with
installed Workbench. Both phases exited zero and matched the live Rust
334,028-byte executable exactly. Cold rebuilt all 195 modules; warm reused all
195 with zero rebuilds, and capture scratch was empty after completion. The prior six-phase typed-configuration regression, 1,953
assembler tests, Clippy, formatting and native/workflow engineering guards pass.

Ordinary flat placement order now follows placed addresses for native `--bin`
output, independently of declaration order. The fix reuses the existing final-pass
emission callback, address-sorted span owner and sparse Bin stream. Placement
continues to own origins, bounds and stabilization; section payload ordering and
Hunk/explicit-selection geometry remain with their existing owners. The existing
fixed-range transport is extracted into `writeFixed` so BIN/PRG descriptors use
their resolved selection directly. The old layout contiguity guard is removed.
Harness-auto output retains its existing selection and does not allocate unused
section spans.

`native_section_flat_placement_order_fs_uae` now proves 16 exact positive artifacts
and eight expected rejections across 68020/6502: bare/dotted reversed placement,
three-section permutations, reopening, placed labels and `$`, empty sections,
sparse regions with default/configured fill, duplicate placement, unknown regions,
capacity overflow and region overlap. The image decreases **48 B**, from 718,084 to 718,036 B, with no
new layout state, record format, sorter or serializer. Ordinary sectioned Bin now
uses the existing span/transport allocations already used by raw-PC Bin output.
This qualification does not extend nondefault flat-placement alignment, remove
the ordinary path's explicit-placement requirement, or change mapped/selected
output contracts.

Validation includes 1,953 assembler tests, the existing ordinary/dotted section
controls, seven native raw-PC/section/alignment/BSS/Hunk controls, and six final
CLI cases for selected BIN/PRG, mapped output, Hunk relocations and output-free
validation. The final output owner assembles in both release and telemetry
compositions. Clippy, formatting and native/workflow engineering guards pass.
Full self-host evidence remains the separately identified dotted-name checkpoint
above; this output-focused change does not renew that qualification.

The retained overlapping-module-prefix import case was reproduced against
`a202f115` before editing: fresh native completion reported exit 20 at preparation
step 2, while Rust produced `11,29,29,43,43`. Splitting the references isolated
`d.SAVED.value`; the ancestor, descendant and scalar alias routes already worked.
Import admission made `catalog.deep.SAVED` available, but occurrence capture
looked for the original alias prefix only as a lexical name. It now reuses the
lookup-only import resolver for missing prefixes and feeds the canonical ID into
the existing scope visibility and member-plan machinery. Qualifier precedence,
full-path ambiguity rejection and provider admission remain with their existing
owners. Shortened probes bypass full-name route caching without allocating
provisional identities or enlarging persistent state. The embedded two-package
image grows **236 B**, from 718,036 to 718,272 B; the resolver adds four stack bytes.

The focused 68020/6502 matrix covers 32 exact positive artifacts and ten expected
rejections: all import-order permutations, full and aliased references, implicit
leaf qualifiers, case folding, nested namespace members, repeated references and
constant snapshots, plus genuine ambiguity, duplicate aliases, missing fields
and private bases. The same fix also closes the retained 68020 aliased block-member
case (`r.routine.saved.value`), with exact bytes and no additional production code.
The three ordinary numeric namespace controls and eight forward/mutable owner
controls remain green. The local dotted-declaration/alias collision found during
that work is addressed below.
Validation includes 1,954 assembler tests, the native porting/workflow guards,
Clippy and formatting, plus release and telemetry-enabled host assembly. This is
focused correctness coverage, not renewed full-self-host, memory-fit or
performance qualification.

Local declaration/alias collisions were reproduced against `8e6331b6` before
editing: the retained namespace case completed with exit 20 at preparation step
2 instead of Rust's `43,43`. A local compound-base collision completed with exit
zero but emitted `7` instead of `43`. Import admission now returns its existing
canonical identity before scope capture checks local declarations. Imported
member plans use that absolute identity, and completion shares the same capture
path. No second name router, provider, plan builder or persistent state was added.
Cached aliases remain reusable; admission rescans no-alias hits to distinguish
unique full imported paths from local names. The capture frame grows eight stack
bytes. The embedded two-package image grows **288 B**, from 718,272 to 718,560 B.

The collision regression retains ordinary lexical controls, scalar and compound
collisions, forward references, implicit qualifiers, snapshots, relative canonical
namespace collisions and overlapping imports. Missing/private exports, missing
fields and ambiguous full paths remain rejection cases. Inactive ambiguous and
missing references remain deferred, without selecting local fallback plans. The
40-case real-native matrix across 68020 and 6502 sources passes with 28 exact byte
matches and 12 expected rejections. One interrupted compound-base execution
required the maintained harness's fresh isolated recovery; that run completed with
exact output. The previous 42 import-prefix cases, eight binding-owner controls,
three namespace controls and aliased block-member case also pass. The 1,955-test
assembler suite, native porting gate, workflow guards, Clippy and formatting pass.
The instrumented capture control completes with exact bytes on both baseline and
candidate, but both fail the existing capture boundary-mask assertion (6 instead
of 7); subsequent hotspot accounting assertions are not reached. Full self-host,
memory-fit and performance qualification are not renewed by this change.

Near-limit namespace lookup was reproduced against `afe21bcb` before editing.
The retained bare and dotted cases both completed with exit 20, at lines 12 and
13 respectively, instead of Rust's `7,9` and `7`. The dotted reference itself
already worked: replacing the following `.endnamespace` with `.endn` isolated
failure to the long closing directive's speculative qualified name. Bare binding
failed before ancestor lookup could begin.

The scope owner now distinguishes candidate overflow and reuses its allocator for
an unindexed bare occurrence retaining the original lexical owner. Existing earlier,
member-prefix and completion paths resolve ancestors. Declaration boundaries reject
these lookup-only origins; actual names and canonical keys retain their 255-byte
bound. There is no second resolver, frontend directive exception or new persistent
state field. The two-package release image grows **156 B**, from 718,560 to
718,716 B. The 40-case real-native matrix across 68020 and 6502 sources passes
with 34 exact byte matches and six expected rejections. It includes near-boundary
closing directives, maximum-length namespaces, forward scalar/member references,
multiple skipped ancestors, nearest/local shadowing, snapshots, mutable reads,
independent lexical owners, imports and inactive/missing values. Six separate
capacity controls remain Rust-accepted and native-rejected for actual overlong
constant, block, namespace, template, struct and anonymous-loop declarations; these
are capacity checks. A fresh 6502 and 68020 comparison matches Rust for all
12 controls at 255 bytes and reproduces native rejection for all 12 cases at
256 bytes. Keep the documented cap until the
[deferred component-ID design](native-structural-evolution.md#deferred-qualified-name-storage)
is implemented. The native identity component also
verifies distinct owners, canonical-index isolation and invalid input bounds.
The previous 40 collision cases, 42 import-prefix cases, eight binding-owner
controls, three namespace controls and aliased block-member case also pass. The
1,956-test assembler suite, native porting/workflow guards, Clippy and formatting
pass; release and telemetry-enabled executables assemble. This does not renew full
self-host, memory-fit or performance qualification.

Register-named `.for` iterators were reproduced against `3e59f705`: literal-list
headers using `d0` on 68020 or `a` on 6502 completed with exit 20 at line 3, while
ordinary-name controls matched Rust's `1,2`. Repeated ordinary header binding
succeeded in the session component; preview alone failed. The shared source-name
binder returned success in D0 but left condition codes from the active preview
policy when skipping reference publication. Register/value candidate selection
consumed those flags as failure.

The fix moves the existing status test to the shared return label. It adds no
instruction, state, parser or register-specific handling; binding, preview policy
and package-owned register facets keep their existing responsibilities. The
embedded two-package image remains **719,368 B**. Eight fresh 68020/6502 CLI cases
match live Rust: register/ordinary literal iterators, register-named collection
shadowing with instruction register use and restoration, and nested ordinary-name
input/restoration controls. The session component also compares complete ordinary
and preview records, repeats binding and verifies binding after preview. The
176-case macro matrix, 20 source-control binary/Hunk comparisons and 1,956-test
assembler suite pass, as do strict assembler Clippy and native/workflow guards.
Workspace formatting retains pre-existing namespace-test and component-harness
differences; added code is formatter-clean.
This does not renew full self-host, memory-fit or performance qualification.

Imported anonymous-macro block selection was reproduced against `5b8408ad` on
68020 and 6502: Rust emits `07 08 09`, while native completes successfully but
omits the inner named block and emits `08 09`. Identical labeled-call controls
already match. Scope lowering kept the anonymous wrapper lexical-only but
independently marked its real nested block for removal.

Scope lowering now reuses the mutable-update binder's extracted lexical ancestor
search. Only blocks without an enclosing block emit independent open/close markers;
namespace scopes are traversed, and inner labels keep their declared address
facets. Both paths use the same parent chain, with closing validation and visibility
restoration still owned by `closeScope`. Existing block indexing, reachability and
module/output selection are unchanged. There is no new state, record format,
parser or CPU rule. The embedded two-package image grows **76 B**, from 719,368 to
719,444 B.

The 28-case real-native matrix matches live Rust across both packages, covering
anonymous/labeled calls, unused/referenced outer blocks, namespace and macro
nesting, repeated calls, nested named blocks, member references, sibling scopes,
entry-module controls and segment expansion. All 204 macro cases and 22
binary/Hunk source controls pass, including relocated data inside the macro's
named block on both packages. Six mutable-update controls preserve scoped-loop
updates and block/macro restrictions; the retained register/value macro control
also matches. The 1,956-test assembler suite, strict assembler Clippy,
native/workflow guards and changed-source formatting pass. This does not
renew full self-host, memory-fit or performance qualification.

## Remaining parity and qualification gaps

### Whole-corpus evidence

The 22 November corpus run after the source-control `.cpu` fix used split
native packages and compared unchanged example sources with live Rust.
All 136 cases in the four family corpora completed the guest protocol,
with 111 matching outputs and 25 expected rejections.

| Family | Rust references matched | Native cases matched |
| --- | ---: | ---: |
| MOS 6502 | 39/39 | 39/39 |
| Motorola 68000 | 44/44 | 44/44 |
| Intel 8080, including Z80 | 48/48 | 48/48 |
| Motorola 680x | 5/5 | 5/5 |

The shared opcore corpus completed all 86 native cases, with 50 matching
outputs and 36 expected rejections. The aggregate audit still flags five
negative fixtures with no comparable Rust partial outputs. The same five
cases produced the expected native rejection on the preceding executable.
The RV32IM package matrix adds five matching outputs and 21 expected
rejections with its required diagnostics.

The first Intel-family audit missed `z80_simple.asm` and `z80_allmodes.asm`.
Both unchanged examples now match live Rust and their stored HEX references.
The refreshed family audit matched 30 positive artifacts and 18 expected
rejections.
The Zilog package derives
unprefixed `INC` and `DEC` selectors from the existing dialect mapper and Intel
opcode table. Fresh focused proof matches Rust for all byte registers,
`M` and `(HL)`, and the BC/DE/HL/SP pairs. The bare Zilog `AND` mapping uses
the Intel `ANI` table row. The eight canonical immediate ALU forms share one
byte-immediate encoding program. The Zilog package also selects bare `OR`,
`XOR`, and `CP` and explicit register-plus-immediate `ADC` and `SBC` through
the registered mappings. Focused proof covers forward masks, low-byte
truncation, operand-shape rejections, and the Intel conditional-call meaning
of `CP`. The family register ALU forms share one encoder and derive their byte
lanes from the Intel table. Separate Zilog rows apply the existing bare and
wrapped register mappings. The Z80 CPU table supplies the exchange forms,
implied instructions, and exact index and HL register arithmetic. Indexed
memory ALU shares the zero and signed displacement paths used by `LD`.
Half-index `LD`, increment/decrement and ALU share the byte encoders and the
CPU handler's register rules. Focused checks cover both index prefixes and
displacement limits. Zilog absolute jumps reuse the canonical Intel jump
table. Z80 relative branches reuse the signed PC fixup, with focused checks
for both displacement limits and out-of-range labels. Port I/O derives the
register forms from the Z80 table and shares the Intel byte-immediate encoder
for numeric ports. The wrapped output forms retain the package register role
alongside the port value. CB rotate, shift and bit operations share the Rust
opcode definitions and the existing indexed displacement projections. CB bit
numbers and `IM` modes use the same scalar operation to keep the low byte
before checking the accepted range. The Zilog package uses the canonical Intel
entries for conditional calls and returns, HL jumps, and the DE/HL and SP/HL
exchanges. Zero-displacement IX/IY jumps reuse the ordinary index projection
and package-selected prefix.
A standalone `.end` control matches Rust.
The initial 680x audit stopped at `LDA ,X+` in `6809_indexed_modes.asm`.
The 6809 and 6309 packages share the Rust postbyte calculation for bare
register updates. Preparation preserves an exact update operand when the
offset is omitted or written as a literal zero. Thirty-four focused cases
cover both CPUs, including spaced operators, macros, retained loops and
rejection of expression-derived zero. Accumulator, signed PC and bracketed
offsets reuse the Rust postbytes and existing indexed opcode table. The
bracketed selectors check exact tuple arity and use the signed scalar domain
before encoding. The unchanged indexed example now matches alongside all
four other 680x roots.
The 68000 results cover the top-level instruction examples, including the
68080 branch and LEA fixtures. The native self-build separately assembles
the AmigaOS source tree.

The portable VM-only CLI now resolves authored Zilog forms through the
existing dialect mapper and selects the package table by the mapped mnemonic.
Split and explicitly combined packages produce the reference HEX for both
unchanged Z80 examples. Focused checks cover immediate subtraction, byte and
pair addition, numeric ports, and the existing Z80 extension fallback.

The fresh **17 November 2026, 86-root opcore audit** against the operand-contract
executable (`4f574282`, SHA-256
`5a1d5265037721c157eeac5052589002964ef518b944dacac893259b008d19bd`)
records **44 positive roots with exact live Rust/reference artifacts**,
**36 expected diagnostic rejections** and **six positive failures**.
All cases completed the fresh native protocol. Rejection proof does not establish
exact diagnostic text parity. The report and logs are retained in
`/private/tmp/opforge-call-parity-20261117/surface-opcore-audit.json`.

The unchanged-source fixture failures at that snapshot were:

- `expr_syntax`.
- `linker_regions_full`, `linker_regions_minimal`, `linker_regions_no_dsection`
  and `linker_regions_pack_no_dsection`.
- `module_metadata_outputs`.

The previously reported `cli_json_outputs`, singular/block module metadata and
statement fixtures now pass this audit. That does not establish complete CLI
JSON/listing or family parity. The compact CLI at that snapshot rejected
`--list` and accepted one output kind. `macro_syntax` passes after the family
word-operand repair.
The linker roots first reject `.pack` or `.mapfile`, and the metadata-output root
first rejects `.list`; later output options/exported sections remain separately
unsupported. These are missing preparation/output capabilities, not evidence of
a shared placement-engine defect. `expr_syntax` also changes CPU packages within
one source, which remains a separate phase-ownership gap.

### Structural and language boundaries

- **Scoped scalar arithmetic, 17 November 2026:** the named-divisor failure was
  reproduced before repair. During pass one, a named block deliberately defers
  outer unqualified bindings so later local declarations can shadow them; scalar
  instruction projection previously evaluated arithmetic with the unavailable
  divisor's provisional zero. Five shared numeric encoding-input projections now
  reuse the existing instability policy to defer the whole expression before
  arithmetic. Required selection inputs retain their separate unavailable-result
  contract, and final evaluation remains strict. Named, literal and qualified
  divisors emit identical `0ca8000010000000`; a later local divisor shadows the
  parent correctly. Literal, parent and local zero divisors and missing names
  still reject. All 593 VM tests and 27 focused scoped assembler tests pass
  (14 native tests ignored). This repairs the Rust reference without changing
  native contracts, lexical lookup or CPU-specific behavior.

- **Actual-state source acquisition:** guards depending on PC, instruction sizes
  or placement still need growing-source publication and a resumable assembly
  context. Frozen sessions reject changed record/context views. Preparation must
  not invent provisional assembly values. At that checkpoint, runtime and
  expanded acquisition could only execute within the current module. Retained
  `.match` arms publish macros and segments through template preparation
  while layout still selects ordinary branch records. Two-CPU controls
  cover unselected and forward arms, duplicate declarations, and
  definition-relative includes. Ordinary `.if` guards also share the template
  declaration phase. Template registration uses preprocessor arm activity,
  while invocation and file acquisition follow assembler branch activity.
  Twenty-four cases across 6502 and 68020 cover inactive and forward guards,
  duplicate headers, nested substitutions and hidden preprocessor arms.
  Unlabelled named namespace delimiters in known inactive assembler arms
  use the ordinary lexical scope owner when the preprocessor exposes them.
  Existing declaration occurrences carry those scope changes to the listing
  symbol table. Eighteen exact artifacts, ten diagnostic rejections and
  four exact listings across 6502 and 68020 cover reopening, duplicate
  declarations, shadowing, mixed branch activity and qualified values.
  In a known inactive arm, a labeled namespace opener uses the label for
  lexical identity. An explicit name takes precedence and the inactive
  address declaration stays suppressed. Eight outcomes and two exact
  listings verify those rules across 6502 and 68020. Retained operand-named
  delimiters also contribute their lexical occurrence when layout skips
  the assembler arm. Eight outcomes and four exact listings cover both
  CPUs, including mixed branch activity. Deferred label-prefixed openers
  require separate address-publication proof.
  Explicit dotted macro and segment calls use the shared template resolver.
  It preserves authorized imports and composes local candidates under the
  active module with the existing lexical name owner. Sixteen exact artifacts
  and four expected rejections cover relative, ancestor, incomplete and
  module-qualified spellings on both CPUs. Import completion now checks unused
  local template claims against public exports of whole qualified imports.
  The existing routes and provider directory supply lookup-only metadata.
  Six direct native outcomes and a warm unchanged-provider run match Rust,
  including a rejected declaration and successful reuse after recovery.
- **Package phases:** Native catalog packages share numeric name identities.
  Preparation and layout activate the reached package and retain their existing
  scope and value owners. Deferred runtime switches still need qualification.
  Initial target bootstrap skips includes and conditional bodies when scanning
  the root preamble.
- **Conditional/member ownership:** the fresh 17 November map-repair executable
  passes all 112 maintained owner-state cases across 68020 and 6502: 72 exact
  outputs and 40 expected rejections. This covers forward compound aliases,
  different-owner prefixes, conditional activation, transitive guards, mutable
  and contextual dependencies, later count expansion and mapped inactive loops.
  The earlier blanket gap report is stale for these cases. Existing provenance,
  declaration-owner selection and runtime typed-member resolution need no repair
  for this matrix; strict unavailable values, inactive alternatives and nominal
  schema identity remain enforced. Broader actual-state acquisition is separate.
- **Templates:** source-authored string bodies already select required raw-line
  fragment recipes, substitute through the existing binder and then decode with
  TKVM. Escaped marker/argument controls pass before and after cleanup on both
  CPUs. The redundant `templates.rewriteCallText`/`expandStringToken` fallback is
  removed; a raw side-less string body now returns the existing malformed-template
  status when expanded. Capture and closed-image admission remain structural, so
  unused bodies stay inert. The direct component retains four valid external-call
  controls and two malformed-string expansion rejections. All 208 fresh macro
  cases pass (162 exact outputs and 46 expected rejections), including cold/imported
  and composed calls. No new recipe format, scanner, state or admission dependency
  is added. The 30 connected statement-call cases and 22 shared binary/Hunk
  source artifacts also pass, including textual substitution and imported bodies.
  Acquisition operand/head collisions are addressed by the shared-head-policy
  checkpoint below. Named blocks in anonymous macro scopes have the focused
  ownership repair above; broader loop/macro behavior remains unqualified.
  The migrated `imported-template-boundary`
  control now completes with exact live Rust binary and Hunk output through both
  ordinary and breadth runners at a 64 KiB guest stack. Its timeout was a harness
  configuration defect: breadth silently ignored the requested stack and inherited
  4 KiB. Both runners now share stack validation and setup, including retries.
  This focused proof is separate from the full self-host pair above.
- **Qualified macro admission, 16 November 2026:** direct public qualified
  calls now use the existing guarded stored-template admission path, including
  ordinary aliases, full module paths and nested scopes. The frozen pre-fix
  executable rejects these cases on both 68020 and 6502; selected preloading
  already worked. The fix adds two instructions in preparation, with no new
  resolver, state or visibility policy. Private imports still reject; inactive
  and unused captured missing calls do not force admission.
  That checkpoint exposed the cold captured-call lifecycle gap addressed below:
  selected preloading worked, but active expansion could not install a previously
  unloaded imported template. Its strict live Rust expectation was retained.
  This bounded proof does not replace whole-corpus or self-host qualification.
- **Unscoped macro declarations, 16 November 2026:** the frozen executable at
  `f3417497` incorrectly accepts both the iterable `.for` and preparation-known
  finite `.while` fixtures on 68020 and 6502, while Rust rejects them. Loops
  containing calls are selected before runtime replay, so their declarations
  previously bypassed the runtime repetition guard. Both owners now reuse its
  extracted normalized-record predicate in `language.declaration`. The existing
  source-control callback runs after declaration normalization and conditional
  selection. Its existing loop depth and scoped flag select policy; a lexical
  depth mismatch leaves retained nested-loop validation to runtime. No new loop
  state or scanner is added. Controls cover scoped loops, mixed source/runtime
  nesting, inactive and zero bodies, indentation, assignments and labels.
  Fresh real-native execution passes all 42 focused loop-declaration controls
  across 68020 and 6502. The expanded macro matrix now has 114/118 matches;
  the host assembler suite passes all 1,956 tests and the native engineering
  guards pass. This does not qualify the whole corpus or full self-host.
  That run retained strict expectations for composed call heads and cold
  imported calls; the composed-head checkpoint below supersedes its result.
- **Composed macro-call heads, 16 November 2026:** the frozen executable at
  `03bab889` rejects `.EMIT@1 .value` inside an invoked macro on both 68020
  and 6502, while the otherwise identical literal `.EMIT1 .value` emits `42`.
  Both reference cases were reproduced before production edits. Capture now
  reuses the deferred-call role, head-policy logical-token projection and ordinary
  argument descriptor plan. Template emission copies the dot before invoking its
  existing composite expander; scope binding and generated argument parsing are
  unchanged. Four additional session scratch bytes hold a grammar-only name,
  and a bounded 1,410-byte temporary view maps descriptors back to physical rows.
  Fresh real-native execution passes all 28 focused controls: literal/composed
  calls, zero/default arguments, case folding, nested wrappers, multiple name
  fragments, ancestor/shadow lookup, captured labels, preloaded imports and
  active/inactive rejection cases. That full macro run had 142/144 matches,
  retaining strict expectations for the cold imported-call gap addressed below.
  All 1,956 host assembler tests and the native engineering guards passed.
  This proof does not qualify the whole corpus or full self-host.
- **Cold imported macro calls, 16 November 2026:** the frozen `0abae25a`
  executable rejects a qualified imported call inside a local wrapper on both
  68020 and 6502; the otherwise identical preloaded control emits `13`. These
  cases were reproduced before production edits. The selected active-call path
  now admits a missing stored facet through the existing resolver. A private
  template-owner wrapper parks and restores invocation depth around synchronous
  admission, preserving numeric frames and the installer's idle-session guard.
  Existing pools/counts survive admission; the active call plan is reacquired
  from its stable handle after possible arena growth. No frontend parser,
  public suspension API, new state or alternate installation path is added.
  All 44 focused native cases pass, covering cold/preloaded calls, nested parent
  continuation, multiple targets, labels, defaults and opaque arguments, composed
  heads, namespace qualification, arena growth, local statements, visibility and
  inactive/unused bodies. The full native macro matrix now passes all 160
  cases on both packages. All 1,956 host assembler tests, imported-template
  compatibility controls and native engineering guards pass. This does not
  qualify the whole corpus or full self-host.
- **Acquisition operand/head parity, 17 November 2026:** the frozen `c7d7d63d`
  executable accepts the earlier inactive `block`/renamed control pair but rejects
  inactive `macro`, `endmacro`, `segment` and `endsegment` operands on both CPUs.
  Configuration now consumes the existing package PRVM head-policy result through
  a read-only capture adapter; template preparation honors packed indentation.
  Assignment and directive-role ownership remain in their established paths;
  no mnemonic exceptions or second label parser are added. Active `block`/renamed
  controls also check instruction output. Rust's rejection of active
  `lea .macro,a0` as a nested definition remains a separate limitation.
  All 176 native macro cases pass (130 exact artifacts and 46 expected rejections),
  along with 20 shared source binary/Hunk controls, 1,956 host assembler tests
  and the native engineering guards. This is focused qualification, not a full corpus or self-host proof.
- **Shared source controls:** all 20 controls now complete at a 64 KiB stack with
  exact live Rust binary/Hunk output. The former common preparation rejection was
  native binding-state pollution: a stored-export probe rebound an internally
  composed name as explicitly qualified source, preventing ordinary parent-scope
  lookup. Internal canonical binders now preserve source qualification and writer
  first-name metadata, retaining target-versus-origin identity semantics. A native
  component regression also checks that real source qualification still marks
  explicit names. This qualifies these controls, not all remaining opcore gaps.
- **Expressions and addresses:** supported one-base-plus-absolute-addend fixups do
  not cover multi-base/non-affine algebra or compound symbolic-address cells.
  Unsupported relocation forms must reject without losing provenance. Preparation
  expression-range/operand-wrapper policy and Rust's spelling-based expression
  path need a shared grammar/metadata audit.
  Canonical Constant fixup inputs now pass through the existing sequence builder
  and shared native literal projection. Twenty fresh CLI Hunk controls cover
  constants, signed limits, fixup transforms and plain relative siblings in both
  field orders: 18 exact artifacts and two expected symbolic-absolute rejections.
  Multiple same-target relative fields retain instruction coverage independently
  of the stricter single-field module replay proof. This does not extend native
  signed-32 transport or admit value-program-wrapped literals.
  The 21 direct native field/proof controls, 22 shared binary/Hunk source
  controls, 1,958 host assembler tests, strict Clippy and native engineering
  guards pass. These are focused results, not whole-corpus or self-host proof.
- **Unused call arguments, 17 November 2026:** the frozen pre-fix executable
  accepts unused strings but rejects nested calls and unresolved names. Preparation
  now validates complete call syntax through the existing ExprVM grammar and keeps
  numeric argument tokens for package projections. Operand binding publishes a
  temporary consumption mask after complete row proof; scope reference handling
  borrows it for that occurrence only. Ordinary references and opaque candidate
  plans remain conservative. No symbol flag, target-specific parser or VM opcode
  is added. All 21 fresh call controls pass, including selected-class checks,
  malformed syntax, label normalization, qualified ignored names and an ordinary
  required use of the same name. The final executable is 720,072 bytes (668 more
  than the map repair), with SHA-256
  `acbaa250d13c0b874e1e3d69bb0f22e7957eaf092ce121d3458c4f78939ea7c9`.
  All 22 shared binary/Hunk source controls and existing transformed call-operand
  controls pass with this image. The combined host suite passes 1,965 tests
  (760 ignored), strict assembler/VM Clippy and native engineering guards.
  This is bounded parity, not a complete family or self-host qualification.
- **CLI, metadata and outputs:** Broader listings, JSON parity, dynamic metadata
  values and source-context-dependent execution remain open. The
  connected origin repair reuses the evaluator's existing high-word check instead
  of rejecting unsigned low words with bit 31 set. Twelve fresh native cases pass:
  eight exact outputs and four expected rejections, including `$80000000`,
  `$fffffffe`, high labels, backward spans, negative/oversized origins and terminal
  PC overflow. This does not expand the address space or qualify the remaining
  linker/output-policy fixture group and metadata-selected geometry.
- **Instruction-family cases, 17 November 2026:** original CAS2.W/L colon
  spellings now use package-owned operand source forms through shared PRVM v1.
  The host parser route and native preparation adapter consume one numeric plan;
  existing child parsers, register binding and encoding retain their responsibilities.
  BS42 appends the bounded plan, and its reader validates the complete identity
  domain. Exact qualifiers reuse the acquisition dictionary, with unreachable
  alias domains rejected by the producer. The former family-only colon callback
  is removed. See the [maintained contract](../architecture/operand-source-forms.md).
  All 18 unchanged CPU cases pass, including the original CAS2 positives.
  Six additional CAS2 controls and seven operand-source rejections also pass.
  The later source-name collector closes all five divide-pair positives, in both
  colon and explicit-call forms. It reuses source-form traversal, EXVM syntax
  observations and the shared predicate reducer before operand rewriting; no
  instruction-specific rule enters the generic frontend. All 30 fresh operand-source
  controls pass, including duplicate-name rejections, fixed and substituted macro
  operands, inactive statements and per-call fact reset. All 50 direct collector
  comparisons pass. Combined qualification remains pending. The frozen executable is
  737,512 bytes, SHA-256
  `681e7f5e5819566128741431141ca628999a529f4f24d2dcf6dc530be227ac83`.

  Nested full-extension `4.W` paths now retain four-byte alignment independently
  of package header growth. Postfix displacement binding reuses the existing
  package-member validator before ordinary call-name binding. All 13 tuple/postfix
  scale and rejection cases pass, as do the unchanged full addressing example
  and nested variation matrix. No expression grammar or CPU special case was added
  to generic native processing.

  The original default-target `macro_syntax` failure was missing executable
  package rows for Intel word operands. All 22 zero-register word forms now use
  their family table opcode and the shared EncodingVM v1 truncating scalar operation
  (`0x06`). Existing checked scalar semantics remain unchanged. Eleven fresh native
  cases pass: eight exact outputs (including the unchanged example) and three
  expected rejections. Fourteen direct native scalar controls cover bounds,
  endianness, low-bit truncation and checked-scalar preservation. Native signed-32
  input transport is unchanged; this does not qualify every Intel operand form.

  The bounded extra call-projection gap is repaired above. The current maintained
  native absolute-memory-to-memory matrix passes byte/word/long MOVE, distinct
  source relocations, numeric destinations and wrapper controls with the map-repair
  executable; its older byte/word gap report is stale. A new 18-case unchanged CPU
  matrix passes all ten 8085/8080 NOP/HLT/RET/RIM/SIM positives, two Z80
  RIM/SIM rejections, the CMP.W control and three invalid CAS2 controls.
  The two positive CAS2.W/L cases now pass as described above. The 8080 name retains its
  established 8085 alias semantics. All 18 live Rust oracles pass.
  These checks remove the old 8085 no-operand gap; they do not qualify complete
  FPU/MMU/AMMX/Apollo support or every family instruction.

  The combined candidate is **722,508 bytes**, SHA-256
  `5a1d5265037721c157eeac5052589002964ef518b944dacac893259b008d19bd`.
  Fresh PRVM boundary execution and all 115 package-validation controls pass.
  The 21 call controls, 22 shared BIN/Hunk artifacts, 12 address-boundary cases
  and 11 Intel word cases pass again with this candidate. The broad assembler
  suite passes 1,973 tests (765 ignored); affected contract libraries, strict
  Clippy, native engineering guards and 134 workflow tests pass. The service's
  standard telemetry is verified absent from release output, with balanced
  enabled wrappers. This is focused parity evidence, not full self-host or
  process-memory qualification. Logs and frozen images are retained in
  `/private/tmp/opforge-call-parity-20261117/`.

The subsequent pack/template checkpoint passes 1,978 host assembler tests
(767 ignored), strict assembler Clippy and native/workflow engineering guards.
Its final release candidate is **722,128 bytes**, SHA-256
`6f13933b2ce62d08aec08d981f3fc591a6138092374343e8123527f05a5c7e3f`.
Focused native results above do not qualify full self-hosting or process-memory
fit for this candidate.

Plain anonymous `.block` scopes now reuse the existing anonymous identity
allocator and common scope-entry/visibility path. Their lookup-only open/close
boundaries do not create selectable address units; named blocks keep their
existing handling. Thirteen focused cases pass with fresh native completion
(eleven exact positives and two expected rejections), and the complete 208-case
macro matrix passes on both configured packages. The frozen candidate is
724,316 bytes, SHA-256
`1224bcbb88f568aeac092ee7e7dc315cda7098ba44f1b16be343f6e26c573708`.
At that snapshot, six of seven map-source binary controls passed; the remaining
control reduced to ordinary forward `LDA` sizing. The subsequent repair below
qualifies instruction-width selection separately from map rendering.

Forward instruction selection now observes finalized declarations through the
existing value owner and evaluator. Each sweep resets local finalization; reached
expression reads carry instability into the existing wider-row selection rule,
including complete sequence candidates. No second expression walk or CPU-specific
selection rule is introduced. All fifteen fresh native width controls pass,
covering forward/backward labels and constants, indexed operands, aliases, mutable
source order, scoped repeats, iterators and an imported constant. The qualified
width image is 734,008 bytes, SHA-256
`cd5bffff244e7f66be611ee42bcb1dc8c1067b57f64538c83351bacac7515316`.

Source `.output` now shares directive operand descriptors, EXVM syntax observation,
core numeric normalization and existing output plan/artifact owners. Options retain
source-time expression evaluation; canonical records preserve labels, section
selection and template remapping. All 58 fresh native output cases pass: 39 exact
successes and 19 expected rejections. Coverage includes BIN/PRG geometry and load
addresses, Hunk relocations, BSS, mapped output, grouped options and expressions,
mutable option snapshots, exact record limits, inactive statements, scope errors
and write failure. Direct native projection, literal, normalization and streaming
components also pass. The final output image is 734,240 bytes, SHA-256
`3bcb369b0c488ce148a20ec58e1c4403ab9d47ac649b917d3c50f6cb1f9bccd9`.
These frozen snapshots do not qualify all current source changes or full
self-hosting. Map rendering, listing/LIST metadata and broader output policy remain
open. Recursive name-predicate source integration is qualified separately above.
Combined broad host checks and engineering guards remain to be renewed. The first
broad run passed 1,996 tests and found two fixture failures: a temporary-directory
collision and a missing copied EXVM include. Both are repaired using existing
scratch ownership and the actual include; their focused oracle checks pass.

Substituted macro declaration heads now select the existing required whole-line
recipe before the ordinary call-argument plan is allocated. The shared fragment
binder owns formal-name matching for both that prospective query and substitution.
Explicit, default and supplied-list argument emission all reuse the existing
invocation-scope argument rebinder. Declaration names retain their existing
binding policy; argument values consult active iterator overlays first. Composed
heads retain the existing generated-call reconstruction path. All 234 fresh native
macro cases pass across 68020 and 6502, including the 26 substituted-head controls,
ancestor lookup, qualified references, local shadowing and iterator priority. The
58 output regressions also pass against this frozen 738,392-byte image, SHA-256
`c294537e8c3a990e30b368c180825801c10246dd3748310c2c6411c2a23ca28f`.
No separate name parser, extra retained candidate recipe or record format is
introduced. These results do not qualify the subsequent geometry-name changes.

Map integration has also exposed two bounded layout prerequisites. Fresh native
controls reject distinct case-sensitive section names (`code`/`Code`) and region
names (`ram`/`Ram`), while renamed controls emit the exact Rust bytes `11 44 22 33`.
The previous native geometry name table folded case; Rust keeps those names
separate. The repair belongs to the section/region name owner, independently of
ordinary symbol case rules. An ambient `.org $1000` before the same placed
sections previously rejected too, including the renamed controls. The shared
origin guard now checks active section state rather than the presence of sections,
reusing the section owner's existing ambient-PC save/restore. All three fresh
native controls pass, including absolute labels before, between and after section
blocks. All 12 address-boundary, 60 origin/output and 58 output regression cases
also pass against the ambient-origin candidate. Case-sensitive geometry names
are being moved to the existing section owner with a bounded exact-name bank;
the bank/lifecycle component passes fresh native execution. Exact names now use
original TKVM spans; ordinary normalized-name lookup is unchanged. Reconstructed
macro lines use the same fragment materializer with caller-owned bounded storage.
All four case/renamed layout controls and six output/macro/quoted-name controls
pass, as do all 58 output regressions and all 234 macro cases. Nineteen tokenizer
fragment cases pass with additional exact-source, bounds and overlap self-checks.
The frozen image is 740,092 bytes, SHA-256
`93ef0530cd9e84185eccc344aa04a790eec3003e8b3b9d120d52bd3315b3ae33`.
Configuration capture now supplies the same bounded original-spelling view to
its synchronous directive dispatch. This reuses the existing capture binder and
lexical projection; the configuration owner clears the borrow at advance,
publication and return. The previously failing single `code -> App` import and
its lowercase control both pass fresh native comparison, alongside all 58 output
regressions and the acquisition probe. This image is 740,228 bytes, SHA-256
`9b335fc564678bf6b1325c159c91c905fb7cdd6ed891293ebe51e0a725957b40`.
Import-map lists now use the existing section owner and shared bounded token
scanner. Both separator forms, nested typed parameters, and lists of two, three
and four pairs match live Rust artifacts in fresh native execution. Empty lists,
incomplete syntax and duplicate keys reject. The existing eight-map/eight-section
capacities remain unchanged; the incremental key builder now uses the same map
capacity instead of its older two-row check. The focused geometry run passes all
15 positives and seven syntax/key rejections. Two semantic negatives now reach
past parsing and expose remaining validation gaps: incomplete maps split between
imports are accepted, and two reached logical sources can target names differing
only by case. Reachable logical-section selection/collisions remained open at
that checkpoint. The frozen list-parser image is 740,612 bytes, SHA-256
`62c94882a2291d047dc959e14250d15972d709c651d719f2111edbee14c3c191`;
all 58 existing output regressions pass. Native deterministic guards, workflow
checks and strict assembler Clippy pass. This is not whole-map integration readiness.

Logical sections now reopen through their existing section slot and may remain
unmapped when no selected artifact requires placement. Runtime kind/alignment
consistency checks still apply. Placement scanning validates supplied geometry;
the output owner checks coverage for selected source artifacts. CLI BIN, HEX and
S-record output reuse addressed spans and exclude unplaced section payload,
while ambient-PC emissions remain addressed. No duplicate payload buffer or
section identity was added.

The output-projection checkpoint image is 740,696 bytes, SHA-256
`f244f09d6fc7e5be92d9ba44328a4648dc690d36e84b953daa844f27db8bc175`.
Fresh native output comparison passed 94 of 99 cases. The five failures at this stage
are lower-only, upper-only and unreached-unowned logical selection, incomplete
split import maps, and folded target collisions. Reopening, standalone logical
sections, conflict rejections, empty CLI BIN and source-selected placement controls
pass. The preceding candidate passed all 28 existing record-output cases and all
three ambient-PC controls; the final empty-directory correction passes both new
unplaced HEX/S-record cases. Full live Rust output/record oracles, deterministic
native guards, strict assembler Clippy and workflow checks pass. These scoped
results do not qualify the pending reached-symbol selector.

The reached-section selector closes those five failures. Preparation retains numeric
module, import and section facts before retiring lexical storage. Discovery uses
the existing sizing session and executed binding candidate selector. Final assembly
starts from its original seeds and uses the selected block and section destinations.
Exact same-slot reopening and case-only target routing have separate controls.

The selector image is 749,516 bytes with SHA-256
`90c6c452a31ba56c882d54ef5693d163828c026b4d625337e1f10bde17cdd081`.
All 117 source-output cases produced fresh native completion, with 79 successful
assemblies and 38 expected rejections. The reversed-importer case completed on
the runner's isolated retry. All four assembly-session probes also passed.
Rejection coverage includes exit status and the diagnostic requirements of each
case. Exact Rust diagnostic wording, peak memory, full self-host and the wider
source corpus still require separate qualification.

Geometry-only `.mapfile` requests now share the source-output descriptor and
streaming transport. The artifact writer borrows the completed placement layout
and the exact-name arena moved from preparation. Source scheduling passes root
metadata authority independently of dependency replay order. The frozen image is
753,364 bytes with SHA-256
`405b036a1114e2769361c99fd8bc439d2c679415e426b95e37698bb2ee61f095`.
All 130 source-output cases passed fresh execution, including 13 map controls.
Four additional scope controls passed on the same image, covering entry-stem
preference and providers in separate files. The map controls also cover empty
maps, placed sections, a full 32-bit region, unplaced BSS, mapped logical rows,
labels and branch selection.
Full and public symbol maps now collect successful declaration occurrences in
the final traversal. Source records retain their declaration spelling through
template expansion. Private objects publish their bounded OFMA symbol rows.
The updated 759,724-byte image has SHA-256
`52334f2b7cdc2d2f991e00430d8a42ed10cdd3efdbec0e2a725e2a3c0d7be741`.
Sixteen fresh cases match the live Rust BIN and all/public/none maps, including
fixed and substituted macro names, cold stored templates, repeated scopes,
mutable updates, compounds, private provider values, relocated provider labels
and case-sensitive geometry. A separate file-derived-module case matches the
implicit display prefix and exact label spelling. All 134 source-output cases,
all 234 macro cases, 25 host stored-module tests and the native engineering
guards passed. This image is qualified for these cases. Its map collection memory
and a fresh full self-host remain unmeasured.

The focused current-source corpus run covered 16 roots. Twelve had exact positive
artifacts or the required negative result. The two unchanged no-dsection linker
roots now match Rust. Full and minimal linker roots reach `.exportsections` and
reject there. The other positive failures are the mixed-CPU `expr_syntax` root
and the `.list` request in `module_metadata_outputs`.

Root `.exportsections` now shares source output planning, exact section names
and the bounded flat payload view. A Hunk selection retains additional live
section payloads for exports while preserving the selected Hunk order and
relocations. The final 760,760-byte image has SHA-256
`3d794ec8c2398a6ccac74067b946c4ccc53fc4cddbbf93bd43a7373c13586384`.
All 148 source-output cases passed fresh FS-UAE execution. The export controls
cover six exact-artifact cases and seven expected rejections, including
mapped extents, empty BSS exports, path creation and a compiled provider
section omitted from Hunk output. All four unchanged linker roots match live
Rust across their outputs on the final image. The full 86-root audit completed
with 48 exact positive results, 36 expected rejections and two positive failures.
Both failures completed with exit 20: `.list` in `module_metadata_outputs` and
mixed CPU activation in `expr_syntax`. Strict assembler Clippy and the native
and workflow engineering guards passed.

The next output slice adds successful flat listings from `--list` and root
metadata. CLI requests capture the first preparation. Metadata-only requests
use one fresh preparation after the discovery attempt releases its state.
Listing rows reuse the completed symbol and addressed-image views, and the
same streaming artifact transport. Six positive listing cases match live Rust
byte-for-byte below the build banner. The inactive listing control and the
full 79-case metadata suite pass, including the previously failing source-HEX
`--go` control. All 148 source-output cases pass. The 771,460-byte image has
SHA-256 `85dd9990dccb9c1273b6f2a45140e1fc8ea9965af1ff831e9ba1a186185ea99e`
and 821,524 bytes of Hunk load reservation. The subsequent 86-root audit
has 49 matching positive roots, 36 expected rejections and one positive
failure. `module_metadata_outputs` now matches across its listing, BIN and
HEX files. At that snapshot, `expr_syntax` still failed at mixed CPU
activation. Peak heap and full self-host were unmeasured. That snapshot still
lacked section annotations, expanded occurrences and diagnostic rows. The final
771,340-byte image has
SHA-256 `86330c1071c3250584553f8541a6bfb2c0364f10bd75bd2f5f69bdbee41b3909`
and 821,404 bytes of Hunk load reservation. Its 11 focused metadata cases,
three export and map controls, both unchanged linker and metadata roots,
and the component producer borrow probe pass fresh execution. The producer
retires its replay sink borrow when compilation returns. Strict Clippy and
both engineering guards pass.

On BS43, the unchanged `expr_syntax` root matches its live Rust HEX output.
The existing 65C02 byte and word projections cover the two remaining indirect
forms after package activation. Twenty focused native CPU cases pass, including
three expected rejections. The package validator passes 120 fresh cases.
This confirms the previously failing root on the new image.

Successful placed BIN listings now carry the finalized source section across
ordinary rows, comments and blanks. The current FS-UAE controls match the
flat listing and two placed listings, including a reopened mixed-case dotted
section and placement order different from declaration order. All three BIN
outputs match live Rust.
Labeled section boundaries publish the label before the geometry record.
Placed and Hunk controls preserve ambient opening addresses, section-relative
closing references and the section annotation on each boundary row.

Native listings for retained unscoped `.for` and `.while` now preserve each
executed row, including repeated comments and blanks. Fresh flat and placed
controls match Rust for nested loops, a zero-count body, and a finite
`.while`. Macro call listings now preserve substituted spelling and body
definition line numbers, with scope markers at each call site. Loops in
inactive branches are omitted from display while remaining in the source
line count. This also covers deferred branches whose selection changes between
iterations. Scoped loops reuse the same execution observations for their
rows and local symbols. Expanded segment and statement listings use the
existing body spelling path and preserve labels on first and empty rows.
Hunk listings reuse placed image spans and the section export storage order.
Source rows retain BSS reservation sizes and bytes from omitted sections.
Macro, segment and statement includes display acquired rows and preserve
the template's authored input count. Physical includes reached through
assembler conditionals preserve that count even if configuration discovery
splices the child. Physical counted, iterable and scoped loops that
acquire source reuse their existing body scan, scope observers and
replay. Direct includes in initially expanded template loops use the
same observations. The listing footer follows Rust's cutoff for later
physical and nested template calls after a deferred include. Before the
cutoff, loops retained from physical source use the existing template traversal
to count authored expansion once, even when the loop executes zero times.
Ten fresh cases across 6502 and 68020 match Rust listings and output bytes,
including nested calls and the post-cutoff control. Generated loops also reuse
template traversal to count substituted call heads and arguments before an
include stops authored expansion. Eight fresh cases across the two CPUs
match Rust listings and bytes, including zero visits, a forwarded include
path, no arguments, and calls beyond the cutoff. Runtime warning contexts
require separate proof.

The 22 November refresh of the 86-root opcore audit completed every native
case. All 50 successful roots matched live Rust, and all 36 expected rejections
completed with diagnostics. This includes `expr_syntax` and the unchanged linker
and metadata roots. Five error fixtures have no comparable Rust partial
artifacts. The canonical suite permits that omission. The strict audit reports
missing reference evidence for those five roots.

The MOS family audit on that image completed 39 unchanged roots. All Rust
references matched. Native matched 25 roots and exposed 14 gaps, including
`.fill` in the base 6502 artifact fixture and the 65C02 bit-branch recipe.
The other gaps are in the 65816 and 45GS02 examples. These results qualify
the matching roots and identify where family work resumes.

The base 6502 artifact fixture now matches the unmodified live Rust HEX and
PRG outputs. Shared packed-data preparation and layout use the same unit writer
for `.emit` and `.fill`. Explicit root-context delegation in the package keeps
the data directive available while metadata output blocks retain their fill
setting. Hunk selection uses the authored unit and value proof from EXVM before
folding. The count remains part of sizing, including forward constants.

The unchanged 65C02 all-modes and simple examples also match live Rust
output. The bit-branch package pairs the existing unsigned zero-page byte
encoding with a signed displacement from PC plus three. Focused proof covers a
forward target, a backward target, both signed limits, both displacement
overflows and the zero-page bound. The existing resolved-operand API remains
covered by its Rust table test.

The unchanged 65816 wide-reservation fixture reaches output with exact
live Rust HEX. Shared `.res` sizes its validated unsigned count with the same
checked 32-bit multiply used for `.fill`. The 68020 Hunk controls verify
both a small count and a wide word count, including the reported BSS extent
and the distance between labels.

The MOS packages now distinguish bracketed and parenthesized scalar operands
through the shared packed wrapper contract. The unchanged 45GS02 simple and
prefix-alias examples match the live Rust HEX, including the Q and flat-memory
prefix order. Focused 65816 comparisons cover bracketed JMP and JML,
direct-page loads and stores, Y indexing, and a parenthesized JMP control.
The broader 65816 examples are covered by the following stack and instruction
checks.

The 45GS02 package uses the shared unsigned little-endian word plan for
immediate PHW. The unchanged PHW example matches live Rust HEX. Focused
controls cover zero and maximum, a forward value, the ordinary byte
immediate, and rejection outside the word range and on 6502.

The MOS stack modes reuse named operand predicates and the existing
unsigned displacement encoding. The 45GS02 stack example now matches live
Rust HEX, including focused Q-prefix controls. Both CPUs preserve `S` as a
source value where the selected operand role does not consume it. Prepared
records retain lexical identities for named package operands without a
register row. The broader 65816 examples proceed to instruction layout,
where the stack checkpoint exposed fixed relative and indirect instruction gaps.

The 65816 BRL and PER and the 45GS02 BSR use the existing relative fixup
with a signed little-endian word and a PC+3 base. Focused comparisons prove
forward and backward targets, both range limits, and rejection beyond them.
The Rust selector retains its sizing placeholder and final-pass diagnostic.
The unchanged 65816 all-modes example then reaches its long JML, while the
simple example reaches PEI.

The 65816 PEI selector reuses the shared unsigned indirect-byte plan.
Focused comparisons cover both bounds, a forward symbol, ordinary indirect
loads and stores, and the invalid forms. The unchanged 65C02 all-modes
example still matches live Rust, and the 65816 simple example now reaches
its long JSL.

Fixed 65816 JML and JSL use unsigned three-byte little-endian units in the
shared scalar encoder. The unchanged simple example matches live Rust HEX.
Focused comparisons cover both address bounds, a forward target in a higher
bank and bracketed JML. The all-modes example now reaches its first
accumulator-width-sensitive immediate. The wide-image example still reaches
its separate bank-dependent long memory selector.

Rust 45GS02 branches with unresolved forward targets request the shared
bounded sizing retry before final emission. The unchanged short-branch
example now matches native HEX. Its adjacent targets require zero
displacements. The mixed near/far example also now skips one byte in its
short BRA.

The native 45GS02 package supplies both widths and opcodes to BranchVM.
During sizing it projects the initial target estimate and reuses bounded
scalar replay as forward labels settle. Final emission uses resolved values.
All three unchanged 45GS02 relative-branch examples match live Rust HEX.
Focused cases cover both signed ranges, an origin-dependent forward distance,
a forward expression and a branch that reaches the signed limit after an
earlier instruction shrinks.

Native preparation reuses its balanced token scanner to distinguish a complete
parenthesized operand from a group followed by an operator. On 6502 and 45GS02,
grouped and nested expression branches and indexed scalar operands match live
Rust. Ordinary indirect address forms and rejected parenthesized branch operands
also agree.

The placed-section and scoped-label branch controls match the live binary
oracle. The refreshed corpus completed all 125 guest cases. All 86 opcore
roots met the canonical native checks, with five error fixtures missing
comparable Rust partial artifacts. Thirty-six of the 39 MOS roots match.
At that checkpoint, the unchanged MOS failures began at the first
width-sensitive immediate in 65816 all-modes, the multi-key state
directive in the assumption example, and the bank-dependent long memory
operand in the wide-image fixture.

The 65816 package now selects byte and word immediates through shared
scalar encoders and state guards. Accepted REP and SEP encodings update
the package-described M/X keys. The first sizing pass checks which
mask values are available in authored order, while later sizing uses
the existing replay to settle forward values and following labels.
Fourteen focused native cases cover both widths, repeated CPU selection,
a CPU switch, and deferred masks and aliases. The unchanged all-modes
example progressed to its first block move in the earlier width probe.

The 65816 block-move package rows use the same two-scalar semantic sequence
and byte encoders as other package-owned operand projections. MVN and MVP
match the live Rust binary for literal and forward bank values, with the
existing indirect-byte control and operand rejections also passing. The
unchanged all-modes example now reaches its first long memory operand.
The 65816 simple and 65C02 all-modes controls match in the same audit.

File-derived module discovery reloads the active scope after binding the
basename. The dependency graph receives the local source index instead of
the absolute token identity. The original case with an empty dependency and
two aliases now matches live Rust, as do six variants covering explicit
modules, end-of-file closure, single aliases and a zero-byte dependency.
Each variant passed with both native module execution policies.

When the 65816 data bank is known and explicitly zero, the package selects
direct-page, absolute and long memory forms with the existing scalar projections
and state guards. Eight focused native cases cover both operand shapes, bank
boundaries, a high origin and forward values. The unchanged 65816 all-modes
and wide-image examples now match Rust. The refreshed 125-root audit passes
all 86 opcore cases and 38 of the 39 MOS examples. Five opcore rejection
fixtures still lack comparable Rust partial artifacts.

The BS44 state plan describes fixed, named, scalar and keyed directives with
ordered writes and state requirements. The native frontend uses the shared
expression grammar and binding path, then the live layout session applies
package rules in source order. Twenty-four focused 65816 cases cover
`.assume`, width directives, forward expressions, template and loop visits,
and rejection cases. A further 14 width and 21 FPU controls pass with BS44.

The 65816 package matches the explicit `,l` suffix for scalar operands of
instructions with both short and long forms. It uses the existing unsigned
24-bit value and encoding programs. Ten fresh native controls cover exact
literal and forward-reference bytes, unchanged unforced forms, and rejected
out-of-range, unsupported and base-6502 uses.

The BS45 package selects 65816 direct-page, short-bank and long operands from
the active address state. The selector uses shared operand projections,
including the existing wrapped and indexed forms. Thirty-three fresh native
cases match the expected result for bank boundaries, literal and symbolic
addresses, state invalidation, explicit overrides and bank-independent
bracketed pointers. Eight existing default-bank controls still pass.
All 39 MOS examples and 50 successful opcore roots match the live Rust
artifacts. All 36 opcore rejection cases report diagnostics. The aggregate
audit still flags the five missing Rust partial artifacts noted above.

The compact selector codec can reference complete plans through its existing
string table and selects that encoding only when the actual package is smaller.
At that checkpoint the all-family package occupied 387,888 bytes against the
393,216-byte test budget.
Both encodings use the current CMSE version and decode to identical plans.

Authored warning listings retain source context and operand columns through
the existing listing and expression owners. Each executed visit records its
own byte-truncation warnings. Six native cases match Rust, including grouped
expressions, tabs, hidden rows, revisited rows, static includes and early
macro expansion. Authored warning context also retains the physical lines
of zero-visit loops, including skipped includes and nested loops. Replay
reads the captured extent without executing its contents and reuses the
same context when an enclosing loop revisits it. Eight fresh cases
on 6502 and 68020 match Rust listings and binaries. Physical includes
acquired during replay retain their spelling in the listing pager. A
range follows the selected source occurrence and reuses its captured
physical line numbers across seeks. Sixteen fresh cases on both CPUs
match Rust, including nested acquisition, skipped lines, repeat visits
and end-of-file context. Runtime macro calls reserve the immediate expansion
in the same listing pager. Replay tracks invocation sites and compares
the retained spelling on revisits. Nested calls get their own ranges
when execution reaches them. Byte warnings in numeric macro body records
use the existing token writer to recover their operand columns when
needed. Twelve runtime and six authored or quiet controls match Rust
across 6502 and 68020. The same immediate visitor retains runtime segment
and typed statement bodies with their own definition identities. Segment
calls reuse the existing label join. Sixteen fresh cases match Rust on both
CPUs, including repeated calls, inactive body rows and a labeled segment.
Empty labeled segments and labeled statements use the existing label-only
and first-substantive-row spelling. Eight fresh cases match Rust across
both CPUs, including leading trivia and a label address check. For an
include acquired partway through an authored expansion, the listing pager
retains the parent invocation site without consuming runtime line numbers.
The existing child and nested-call lookup can then recover the warning
context. Eight fresh cases match Rust across both CPUs, including warnings
on both sides of an include, repeated nested calls and quiet controls.
A zero-visit generated loop after that cutoff retains its authored range
through the same spelling visitor and pager. Fourteen fresh tests on
6502 and 68020 compare listings and binaries, including warnings before
and after the skip, ordinary comments and unavailable inactive includes.

The BS46 native package adds a bounded register-index projection for
transforms already used in Rust plans. The projection reuses numeric
register-class checks and applies the existing XOR, shift and mask rules.
Nine fresh 68080 cases match Rust for banked AMMX addressing and mixed
FPU registers. BS46 required regenerated external native packages.

BS47 adds binary operands to the existing expression-path programs and
shares the bounded product view for wrapped tuple factors. Six 68080 TEX
artifacts and four rejections match live Rust, including both TEX.B
product orientations and the exact TEX24 register modifier. Regenerate
external native packages for BS47.

For 68000 absolute operands, candidate selection reuses the complete
member-root shape check to skip selectors that require a bare named
register. Three forced-long `MOVE` forms and four existing controls
match live Rust in fresh native runs. The controls include parenthesized
word, bare long, immediate long and qualified `JMP` operands.

The Motorola family selector checks the existing MOVEP displacement and
register projections before encoding. Four MOVEP artifacts and the nearby
MOVE control match live Rust. Byte-sized and displacement-free MOVEP
forms still reject in fresh native runs.

The numeric package producer admits the existing scalar fixup for a
three-item indirect tuple when the same operand has a bounded arity
and a separate checked register item. All eight 68000 PC-indexed and
nearby controls match live Rust, including the forward label case.

The 68080 immediate-word selectors try the established guarded encoding
plans before the range diagnostic candidate. Seven accepted forms
match Rust, including both bounds and the ordinary ADDI control. Both
out-of-range inputs reject.

The native package producer admits the existing three-operand value shape
for 68080 PERM and immediate STOREM3 after checking the complete leading
match and retaining the immediate wrapper. Thirteen fresh controls match
Rust, including banked and ordinary registers, missing hashes, out-of-range
values and the unchanged source prefixes.

Z80 byte loads now use the Intel MOV and MVI field programs with
package-owned register classes. Fresh controls also distinguish Zilog
JP from the Intel spelling, including the different opcode bytes.

Zilog word loads derive BC, DE, HL and SP from the retained dialect
mapping. Exact (HL) loads reuse the existing indirect path and byte
programs for source, destination and immediate operands.

Z80 (IX) and (IY) load operands reuse the existing named-register
path with a package-supplied zero displacement. Native focused proofs
cover both registered dialects, byte truncation and invalid memory pairs.

BS48 carries the signed IX and IY displacement at its selected operand
ordinal. The package reuses the existing expression and signed field
encoders. Regenerate external native packages for BS48.

BS49 admits a bounded fourth register operand for the existing 68080 VPERM
variants. The package selector checks all four register roles before the
shared encoding projection. Regenerate external native packages for BS49.

BS50 preserves the existing stack register-mask operand for 6809 and 6309
PSH/PUL forms. The package binds the comma-separated register tail through
the established table and encoder. Regenerate external native packages for
BS50.

Intel-family ADD uses the family table and shared field encoders, including
Zilog immediate and register spellings. The selected rows preserve the
registered argument routing and rejection behavior.

BS51 checks the raw operand constructor before folding Z80 absolute word LD
expressions. The package retains the existing distinctions among bare names,
grouped names and index arithmetic while reusing scalar evaluation.
Ordinary wrapped registers use the package's exact operand roles while
absolute expressions can resolve lexical declarations with register spellings.
Regenerate external native packages for BS51.

The focused BS51 Z80 audit has 36 exact outputs and nine expected rejections
across the two dialect packages. Subsequent package rows encode Z80 `SUB`
and 8085 `SUI` using the existing immediate encoder. The `PUSH` and `POP`
rows for IX and IY use the shared prefixed-opcode encoder. The two Z80
examples still had open cases at that point.

Portable export applies the 384 KiB budget to each standalone family
`.opasm` export. The installed layout for unbundled Rust and native builds
is `cpu-support/<family>/`, with one common file and one file per CPU.
Both load reached CPUs automatically. The portable installation uses
`.opasm`. At this stage the native installation used `.bin` package filenames,
which the current deployment has replaced with `.opn`. The combined portable
package remains available as an explicit input.

BS52 gives the 6809 and 6309 indexed selectors the signed expression domain
and the omitted zero argument. The family reuses the existing field encoder
and the established indexed base codes. The signed path rejects large
positive values before narrowing. Regenerate external native packages for
BS52.

Native template collision checks follow selected and wildcard import routes.
A local declaration probes the existing import identity and template metadata
before loading a body. Unused imported names trigger the same collision as Rust,
including renamed selections and previously cached providers.

Deferred label-prefixed namespaces carry their address observation into
layout and listings. The lexical scope can still expose its members, and
an existing or forward immutable scalar keeps its expression value.

The renewed broad host run passed 2,003 tests and found one fixture failure: its
placement table assumed the real text-name module had three routines. The fixture
now derives counts, bases, extents and reorder tables from current source. Its
focused host checks, nine rejection oracles and fresh native proofs pass for both
the actual five-routine module and the three-routine synthetic control. Native
deterministic guards and strict assembler Clippy pass for the raw-spelling slice;
these results do not replace a later full qualification boundary.

The detailed [source-session design](native-source-execution.md),
[frontend boundary reference](compact-frontend-vm-boundary.md) and
[VM consolidation specification](native-vm-consolidation.md) describe these
boundaries. Older fixture/measurement paragraphs in those references retain their
own snapshot scope; this page owns the completion inventory.

## Completion order and next steps

The 17 November 2026 assignment resumes the remaining parity list. Older gap
reports are rechecked against current code and fresh native execution before
implementation. This document records scope and evidence; it does not authorize
future work independently of the user's assignment.

1. Retain existing ownership and reusable implementation paths while closing
   source/session, template, expression, output and VM-contract gaps. Keep broader
   frontend refactoring separate from bounded parity repairs.
2. Refresh host/corpus evidence, triage Rust failures first, and remove stale gap
   claims when current unchanged-source controls pass. Native generic paths must
   not acquire grammar or target semantics owned by packages and their VMs.
3. Qualify shared opcore, then CPU families in the agreed order: **6502; 68000
   including FPU, MMU, AMMX, 68080/Apollo extensions; i8080; RISC-V; 6809**.
4. Qualify representative multi-module and macro-heavy projects, diagnostics,
   the supported CLI/output matrix and the intended AmigaOS/hardware floor.
   Keep resource-fit qualification separate from language/family completeness.

Hardware verification remains a follow-up; current release and separate
peak-memory evidence are recorded in the performance status. Optimization
candidates require measured work and unchanged-input comparisons; retained decisions and rejected approaches are in
[the performance reference](native-performance-diagnosis.md#enduring-earlier-decisions).

## Complete and qualify a slice

Use live Rust oracles, fresh case-bound completion, explicit exit status and exact
complete outputs, following the
[native parity contract](../../agents/rules/native-rust-parity-porting.md).
Timeouts, crashes, partial captures and launcher success are not completion.
Expected rejection is distinct from exact diagnostic parity. Component proof and
historical corpus counts do not establish whole-language or family parity.

Record reproducible release timing, executable/static storage and separate
instrumented heap evidence when qualifying behavior or performance changes.
Static reservation is not peak RAM. Keep benchmarks representative beyond
self-hosting, including small multi-module and macro-heavy workloads. Run focused
checks during development and broad host/corpus/full-self-host checks at relevant
completion boundaries. Preserve reference paths while evaluating replacements;
remove superseded experiments after decisions. Keep `target` only for active
batches, preserve needed deliverables outside it and clean after active work ends.

Claim complete opcore only after acquisition, templates/statements, expressions,
data/layout, modules/parameters, CLI/output, diagnostics and VM-contract gaps are
qualified against current Rust. Require full unchanged corpus and fresh complete
current-source self-host at that boundary. The 8 MiB desktop proof and original
2 MiB goal are separate; current peak accounting must not be inferred from older
snapshots. Commits are recovery points; remote pushes require explicit authority.

## Maintained documentation owners

- This page: current product status, parity evidence/limits and completion order.
- [Runtime and memory](native-performance-diagnosis.md): identified measurements,
  resource limits and retained performance decisions.
- [Module interfaces](native-module-interfaces.md): numeric assembly interfaces,
  incremental invalidation, bounded consumers and publication.
- [Per-module objects](native-fragment-preparation.md): linker payload lifecycle,
  relocation proofs, naming and rollback ownership.
- [Capture and preparation](native-lazy-preparation.md): storage policies,
  configuration/source suspension and owner retirement.
- [Source execution](native-source-execution.md),
  [frontend boundaries](compact-frontend-vm-boundary.md),
  [VM consolidation](native-vm-consolidation.md) and
  [package/shared-directive boundaries](package-execution-boundaries.md): their
  specialized contracts and open designs.
- [Native guide](../../native/README.md) and
  [reference manual](../opForge-reference-manual.md): invocation and user behavior.
- [Performance procedure](../performance/vm-efficiency.md) and
  [FS-UAE setup](../../agents/rules/fs-uae.md): measurement and execution safeguards.

Git history retains superseded experiment chronology; no archive tree is maintained.

Motorola 6809 and 6309 packages generate inherent and immediate instruction
programs from the existing family and CPU tables. Immediate byte and word
selectors retain the family’s unsigned bounds.

Motorola 6809 and 6309 short and long branches use the family table and the
shared signed relative encoders. Each encoder measures the displacement from
the end of the instruction.

Motorola 6809 and 6309 transfer and exchange derive register codes and width
checks from the same family table used by Rust. The existing field encoder
packs equal-width register pairs into the postbyte.
