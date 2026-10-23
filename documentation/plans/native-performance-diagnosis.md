# Native runtime and memory status

## Current measured baseline

The 2026-10-23 external-package release completes its own full cold and unchanged
incremental self-hosts in **226.62/56.82 s** (CLI elapsed totals) on the established
8 MiB installed-Workbench/plain-background FS-UAE setup, with a 64 KiB stack and
unrestricted CPU speed. Commands are `opforge src --rebuild` and `opforge src`.
Both have fresh completed proof, zero exits and exact entire-output equality with
live Rust and the bootstrap. Cold rebuilds all 190 dependency modules; warm reuses
all 190. The default working-directory stores are `build/scratch` and `build/ofm`.

| Identity | Current release |
| --- | --- |
| Source inputs | 280 files / 2,926,069 B |
| Source manifest | `fnv1a64:253bfe0e68779258` |
| Hunk executable | 349,144 B; `fnv1a64:14fefeab5402740f` |
| Linked release static reservation | 390,284 B |
| Separate m68020 package | 478,042 B; `fnv1a64:390f6f44df85279b` |
| Full cold/warm proof identity | `49a7aa599c04e18160a54e8f0168e959c07ff9645c7a3f60460d33154cb6ee72` |

This proves completion for that 8 MiB desktop/workload. Hardware timing and
2 MiB fit remain unqualified. The current bundle awaits physical A6000 testing;
the preceding 348,752-byte external-package snapshot passed there in
1,066/90 s with unrestricted/unmeasured RAM. Different machines and inputs do
not establish an isolated speed comparison. See the [native assembler
status](native-runtime-reset.md#current-product-state) for product boundaries.

## Import-routing optimization

The identical-input comparison freezes **279 files / 2,922,480 B**, manifest
`fnv1a64:dc9063d5fc9dc0ec`, the same external package above and a complete
**348,864-byte** live Rust oracle (`fnv1a64:cadb30b9e9771231`). The reference is
`5bc7ecf8` plus the long-reach cleanup call needed by the diagnostic image.
The candidate assembles that unchanged older source; the separate self-host
above establishes the changed source's correctness.

| Uninstrumented CLI elapsed | Reference | Cached routes | Difference |
| --- | ---: | ---: | ---: |
| Full cold build | 278.36 s | 230.02 s | **−48.34 s / −17.4%** |
| Unchanged incremental build | 56.34 s | 57.50 s | +1.16 s; within observed ~2 s noise |

Both phases complete fresh, exit zero and match the entire oracle. Cold rebuilds
190 modules; warm reuses all 190. These are one cold/warm pair per implementation,
under the same constrained desktop. They qualify this comparison, not a physical
68020 clock-speed claim. Release case identities are
`4fae7f1e1df77bf22db653bc91bb889334d9bf185624349fef1f8b337ea526dc`
(reference) and `6a735631032fd7859b1250353b0efad5aa56721c248d333836ff12b109f8f20a`
(candidate).

Separate four-gate memory runs use contracts, memory accounting, preparation
progress and local export, without hotspot counters or release-time claims:

| Tracked memory, bytes | Reference | Cached routes | Difference |
| --- | ---: | ---: | ---: |
| Cold peak heap | 4,492,120 | 4,498,264 | +6,144 / +0.14% |
| Warm peak heap | 3,976,648 | 3,982,792 | +6,144 |
| Cold cumulative allocation/free | 297,759,656 | 298,352,552 | +592,896 |
| Warm cumulative allocation/free | 144,848,928 | 144,858,144 | +9,216 |
| Instrumented static reservation | 404,940 | 405,216 | +276 |
| Terminal tracked ownership | 0 | 0 | unchanged |

Both memory pairs complete with exact full output and zero profiling errors.
Their case identities are
`af631817c76bc1e18a9c94201d46368b0c8aec6075f43a162d8f2fedc5f7cc9b`
and `9f869383a4e3f11ca2ae2c74c2fd4a0821eeaba1b2ef3cbdacc02c425b7238cd`.
The cache adds 3,072 bytes per active import-state instance; the observed peak
contains two such increments. Release Hunk size rises 280 B. The two extra
existing-framework work counters add eight bytes only to hotspot-enabled state.

### Why this change

The cold diagnostic recorded 688,425 ordinary lookups and 752,746 chain probes:
**1.09 probes/lookup**. There were 507,446 name comparisons and 502,639 hits;
only 4,807 comparison starts exceeded successful lookups. Failed-candidate hash
filtering alone therefore offers limited headroom. Ordinary chain work was about
14 s in the sampled profile. A large resident lookup directory was not justified
by that budget.

Qualified import routing was larger: 263,680 resolutions, with sampled inclusive
estimates around 87 s. A separate placement of the existing timer around the
provider callback estimated about 40 s there. These estimates overlap and fixed
sampling can be biased; they are diagnostic attribution, not release durations.

The bounded route cache avoids repeated alias and full-module-path scans. It
records original name handle, owning lexical module and append-only import count,
plus a matched item ordinal or a completed no-alias route. An appended import
invalidates earlier results; begin/release invalidate the cache across lifetimes.
All binding, provider demand, declaration, member and template checks still run.
No target values, process pointers or dependency availability are cached.
`OPFORGE_REFERENCE_LOOKUP` retains the original scan algorithm at compile time;
that reference build retains the same scratch reservation.

The candidate records **237,929 hits / 25,751 misses (90.2% hits)**. All 16 existing
work counters are exactly unchanged, including record counts and ordinary symbol
lookup work. Sampled import-resolution estimates fall from about 87 to 48 s;
the separate release comparison above establishes the actual overall saving.
Focused native cache/reference regressions and all 20 unchanged shared-language
controls pass. The telemetry stress probe checks all 117 terminal rows and passive
ABI behavior; release-disabled telemetry checks remain in place.

## Memory budget and measured limits

The budget remains **6.5 MiB process / 1.5 MiB AmigaOS** on an 8 MiB machine.
Accounted heap plus static reservation plus stack is a floor, not a total process
peak: loader and untracked allocations remain outside it. For the candidate's
frozen-input accounting run this floor is **4,969,016 B (4.74 MiB)**:
4,498,264 B heap + 405,216 B instrumented static + 65,536 B stack. This leaves
1,846,728 B below the process budget before untracked costs. It is not an exact
heap measurement of the slightly changed 280-file self-host source above.

Constrained completion independently proves fit for the established desktop;
it does not qualify arbitrary Workbench applications, resident capture or 2 MiB.
The setup uses 2 MiB chip plus 6 MiB fast RAM, Workbench 47.2 and a plain background.
Its pre-run `Avail` reports 6,716,384 B free, with a 4,595,848 B largest fast block.
Current ownership and completion boundaries remain in the
[interface qualification](native-module-interfaces.md#8-mib-workbench-qualification).

## Retained architecture and performance decisions

Stored dependency interfaces, disk-backed payloads and default incremental reuse
are maintained. The root remains in the shared final driver; consumer windows
must not become complete resident semantic tables. The disk-backed reference and
`--reference-modules` serve distinct reference purposes and remain useful for
correctness comparisons. See [module interfaces](native-module-interfaces.md) and
[`.ofm` numeric contracts](native-fragment-preparation.md) for ownership, format
and capacity limits.

Buffered Hunk output borrows section payloads and streams metadata through the
shared 4 KiB transport buffer, avoiding a second full-size Hunk allocation that
prevented constrained completion. The serializer remains a differential-validation
reference. The streaming emitter's caller-owned 44-byte frame borrows stable
parts, fixups and payloads until synchronous completion; it allocates no heap.
No isolated runtime gain is attributed to
this allocation change.

### Retained header-read repair

Covered object-header ranges come from retained link metadata; the existing
reader window serves the assembly directory. A cold interface selection that
fits the window needs one disk range read instead of three. This adds no heap
capacity or resident semantic table.

The identical-input release comparison assembled 265 files / 3,354,956 B,
manifest `e245b6a27e560e09`, package `390f6f44df85279b`, and an 816,564-byte Rust
output. It measured **299.902 s reference versus 275.574 s repaired**, saving
24.329 s / 8.1%; another repaired observation was 274.660 s. Separate four-gate
MEMD runs both peaked at 4,604,064 B, allocated/freed 219,973,288 B and ended
with zero ownership. Linked reservations rose 16 B, from 870,312 to 870,328 B.
Source work counts matched. These expanded-memory emulator observations establish
a gain on that frozen input, not a speedup or heap value for the current build.

## Enduring earlier decisions

The following comparisons explain retained tradeoffs and rejected approaches.
They are historical evidence, not a timing series for the current executable.
Unless otherwise stated, they used expanded-memory A4000/68040 FS-UAE and a
65,536-byte stack; release timing and four-gate memory runs were separate.

### Earlier structural comparison

Stored interfaces reduced peak tracked heap **32.4%**, from 6,814,688 to
4,604,064 B, and cumulative allocation **30.1%**, from 314,495,120 to 219,973,288 B.
They cost runtime: median full-build release time rose from **202.576 to
299.425 s (+47.8%)**. Reference samples were 200.991/202.576/203.039 s;
stored-interface samples were 299.425/298.491/304.256 s.

Both engines assembled the same 265 files / 3,354,956 B, manifest
`e245b6a27e560e09`, package `390f6f44df85279b`, output digest `cb9f3fc2929747e0`.
The command used source-defined Hunk output, `-M src -I src/debug` and
`--capture-dir Work:`, without a duplicate CLI Hunk request. Both produced the
same full output. Instrumented linked reservations rose from 858,396 to
870,312 B; heap plus reservations plus stack fell from 7,738,620 to 5,539,912 B.
These unrestricted runs did not themselves prove 8 MiB fit.

Work counts matched: 146,757 tokenizations, 293,561 binding/record calls,
151,872 expression preparations and 189 discoveries. Instrumented binding/raw
record time rose from 52.39 to 149.53 s while source I/O and other preparation
fell from 115.22 to 100.19 s. This localizes the cost to binding without
identifying individual lookup costs. Header reuse recovered part of it.

### Public-name indexing decision

Two sorted public-export ordinal arrays preserved matching and numeric identity
but added format and lookup machinery. On 186 frozen objects / 10,518 public
names, storage grew 85,632 B (5.2%). A synthetic 19,562-query sweep predicted
93.05% fewer key comparisons but 27.1% more character comparisons; that model
was not an observed native call distribution.

The identical-input disk-backed release pair was **277.572 s reference versus
284.816 s indexed**. Both used repaired source manifest `13b909ce22ee5f6e`,
package `390f6f44df85279b`, explicit CLI Hunk output in addition to source output,
`--capture-dir Work:`, all 186 stored dependencies and an 816,576-byte Rust
oracle. Work counts and exact outputs matched. Separate tracked heap rose
384 B (4,604,064 to 4,604,448 B); accounted process cost rose 1,356 B.
One pair establishes no gain, not a stable regression percentage. The trial was
removed; checkpoint `017ecf0b` preserves it. Numeric entity/member binary search
was also runtime-neutral and removed. Further indexing needs actual call/refill
cost evidence; the synthetic sweep is insufficient.

### Background-payload trial decision

The trial overlapped at most one existing image allocation of at most 64 KiB
using asynchronous DOS payload packets; open, close and rename stayed synchronous.
A synchronous-retention control isolated overlap from reads served by retained
image bytes. On the same repaired frozen input, package, command and 816,576-byte
oracle used by the name-index comparison, release observations were **280.360 s
synchronous versus 279.953 s background**: 0.407 s / 0.15%, insufficient evidence
of useful gain. All 186 objects (1,647,692 B) were byte-identical; work counts
matched and terminal ownership was zero. The accounted process increase was
3,074 B. The code/tests were retired; checkpoint `bdc65e13` preserves the trial.
Do not expand it into a worker process without a demonstrated hardware opportunity.
The delivered A6000 overlap trial used different S-control input manifest
`82f136413f41ee5c`; no completed paired hardware result is recorded here.

### A6000 hardware result

The older 265-file, 816,564-byte stored-interface build completed on A6000 in
**945 s release / 971 s instrumented**, with exact Rust output, fresh completed
protocol and exit zero. Case SHA-256 identities were
`fb9ddbce22b5b1a76be7f8e1f98cf687ca6d35cdd6019ac7581289652f43b4c7`
(release) and `af83221f7f5427b40a88d191501b3d3c9853da07f2ff4298424f216638a0379b`
(memory). Hardware tracked peak heap and allocation/free totals matched the
4,604,064 B and 219,973,288 B emulator measurements. Binding/raw records consumed
571.69 s of the instrumented run; interface reads are included in callers.
There was no matching old-implementation hardware baseline or constrained RAM;
these results establish neither speedup nor 8 MiB hardware fit. Remote captures
were not independently re-read for this record. The 26 s observed instrumentation
difference is one pair, not a stable overhead estimate.

## Remaining boundaries

Current priorities suggested by the evidence are measuring current peak heap,
qualifying the bare CLI on A6000, and locating actual binding lookup/refill costs
before another indexing or overlap experiment. These are opportunities, not
activated implementation tasks. The 2 MiB target and full language/CPU/output
parity remain open; current source contracts and
[qualification status](native-runtime-reset.md#current-product-state) govern
specific gaps rather than an older experiment's parity inventory.

Do not compare different source snapshots, capture modes, output requests or
machines as an isolated optimization. Fresh complete output, DONE protocol and
explicit exit status remain required; timeout, crash or partial capture is not
completion. No full workspace-suite claim follows from these measurements.
The [native parity contract](../../agents/rules/native-rust-parity-porting.md),
[FS-UAE guide](../../agents/rules/fs-uae.md) and
[performance reference](../performance/vm-efficiency.md) define the proof and
timing safeguards. Git history retains superseded experiment detail.
