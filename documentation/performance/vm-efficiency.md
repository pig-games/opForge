# Focused package-VM efficiency measurements

Run from the repository root on a POSIX host:

```sh
python3 scripts/performance/vm_efficiency.py selection --blocks 8,32,128
python3 -m unittest discover -s scripts/performance/tests -p test_vm_efficiency.py
```

The runner builds the release CLI and package generator once with
`vm-runtime-only`, generates a canonical package and supplies it explicitly to
every invocation. Build/setup has a separate ten-minute build cap and is reported
separately; it is not a measurement sample. Measurements have a 60-second
invocation cap and one five-minute batch deadline across all families. Timeout
terminates the owned process group, fails the run and leaves an incomplete summary.
It never launches native self-hosting or an emulator, extends a deadline, or
automatically retries a timeout. Smaller block counts can be selected explicitly.

Each workload runs in two tokenizer modes using the same executable, canonical
package and source: automatic specialization and forced-generic execution. The
runner sets `OPFORGE_TOKENIZER_FORCE_GENERIC=1` only for the latter, and removes
ambient opForge overrides. This switch disables the default-dispatch tokenizer
specialization; it does not disable every Rust helper or specialization elsewhere.
Attribution must demonstrate the fast path in automatic mode and real tokenizer
bytecode dispatch with no fast-path calls in generic mode. Every output is checked
against the independent byte contract; the two modes must also have identical
source/output hashes, negative diagnostics and successful tokenizer step totals
(fast logical budget steps versus generic dispatch). All eighteen positive cases
and six negative companions share one five-minute deadline. `tokenizer_comparisons`
in the summary records each pair; timing differences remain descriptive.


Default output goes to a new ignored `build/vm-efficiency-*` directory. Use
`--output <new-directory>` to choose another location; existing directories are
rejected. Each case retains `input.asm`, independently calculated `expected.bin`
and the actual `output.bin`. Every size also retains `profile.txt`; negative
cases retain their diagnostics. `summary.json` includes build features/profile,
binary/package/source hashes, source revision and tracked-diff identity, compiler,
build environment, raw timing samples, profile rows, VM work aggregates and limitations. Results are
local inspection artifacts, not a committed historical ledger.

## What the workload proves

Three variants exercise shared selection, operand, expression and pass mechanisms:
MOS 6502, Z80 and Motorola 68000. Each block mixes immediate loads, a memory store,
a local forward branch, data and a symbol-derived address. Distances stay bounded
as block count increases. Seven emitting statements and a separate block label
produce 13 bytes per block for 6502/Z80 and 18 for 68000. Instruction bytes and
address fields are calculated from the fixture's ISA contract independently of
opForge. This is a focused contract, not an external-oracle claim for entire ISAs.

The current VM-only package rejects Zilog `LD r,n`; the Z80 case explicitly uses
supported Intel-compatible `MVI r,n`, while retaining Z80 branch and memory forms.
That uncovered dialect gap is not fixed or hidden as a benchmark optimization.
Each family also checks an undefined-symbol diagnostic and nonzero exit; a signal
is not an acceptable negative result.

The build's `vm-runtime-only` feature removes the host instruction-encoder fallback
in `AsmLine::process_instruction_ast`. Profile validation additionally requires
positive `vm.parse` and `vm.encode` counts and rejects host parse/encode labels.
This proves the measured parser/encoder route, not that every directive or other
assembly operation is implemented by bytecode. Profiling counters include failed
encoding attempts. `vm.model.bootstrap` measures the assembler runtime-model
bootstrap wrapper while profiling is active; it is not a count of every model
construction elsewhere in the process.

## Target-callback boundary probe

```sh
python3 scripts/performance/package_boundaries.py --blocks 8,32,128
python3 -m unittest discover -s scripts/performance/tests -p test_package_boundaries.py
```

This companion runner uses the same build, canonical package, inputs and deadlines.
It compares baseline with `OPFORGE_TARGET_CALLBACKS=report`, then runs `refuse` on
identical inputs. Report mode preserves execution; refuse mode rejects an attempted
call before invoking it. The engine accepts the environment switch only with a
`vm-runtime-only` build and VM execution; invalid values or other routes fail.
Library probes can install a scoped `types::target_callbacks` session explicitly.

The four instrumented boundaries are registered family candidate resolvers,
registered family parsers for compound instruction operands, the inline family indexed-postfix parser,
and the family operand-plan fallback. These are conservative boundaries: even a
helper that declines the input or internally uses package data counts as an attempt.
They do not inventory every target-specific rule or every Rust helper in the code.
No reported callbacks is therefore not proof of wholly package-controlled execution.

`[opforge target callbacks]` emits one JSON report per assembly, including boundary,
family, CPU, operation detail, attempt count and first refusal. Refusal stays fatal
through candidate/parser recovery and is checked before binary publication. A
pass-two-only refusal may leave diagnostic listing output, but cannot produce a
successful assembly. Reports cap distinct keys at 256 and mark overflow incomplete;
these diagnostic allocations are not a target-memory estimate. Existing VM-work
reports separately count callback attempts/refusals by phase, descriptor work,
bytecode dispatch and tokenizer specialization. Callback counts are not VM steps
or successful-handling counts, and do not measure time inside helpers.

The runner checks 18 successful baseline/report assemblies against independent
bytes, nine strict attempts, and 18 negative companions for identical undefined-symbol
diagnostics. A strict attempt must either exit 1 without a binary after encountering
a callback, or complete callback-free with the independently expected bytes. A
callback-free NOP control must still succeed in refuse mode; it selects its CPU
through the CLI to isolate instruction emission. Profiles
are excluded from diagnostic comparison; actual diagnostics remain compared.
Artifacts and `summary.json` go to a fresh ignored `build/package-boundaries-*`
directory. Interrupted/failed batches remain incomplete. The fixed run order and
instrumentation make this a boundary classification, not a speed qualification.

## Comparing operand routing changes

Preserve the baseline executable and its canonical package in ignored build output
before rebuilding. Capture its results, then compare the candidate on the same
source cases. Supply explicit paths so an old summary cannot silently use a newer
executable for timing:

```sh
python3 scripts/performance/operand_routing.py \
  --reference-binary build/b2-reference/opforge \
  --reference-package build/b2-reference/runtime.opasm \
  --output build/operand-reference
python3 scripts/performance/operand_routing.py \
  --reference-binary build/b2-reference/opforge \
  --reference-package build/b2-reference/runtime.opasm \
  --reference-summary build/operand-reference/summary.json \
  --candidate-binary target/release/opforge \
  --candidate-package build/b2-candidate-build/runtime.opasm
```

The supplied binaries must be VM-only builds; normal report-mode invocation
rejects an unsupported build or execution mode. The runner compares nine scaling
cases and twelve focused directive, expression and addressing cases. It keeps
output bytes, errors/spans and callback attempts separate. A diagnostic difference
returns a nonzero result and is recorded even when both runs reject invalid input;
review any intentional change explicitly. No fixture-specific waivers are applied.
A timeout preserves an incomplete summary. Each stage uses the same 60-second
invocation and five-minute batch limits; building the binaries is separate setup.

Three paired, unprofiled samples per side on the 32-block cases include process
startup and model preparation; warmups are excluded. These short samples describe
the observed cost and do not qualify a speedup. The B2 change removes family
consultation for directive grammar and shared instruction atoms. Its 68000
32-block callback count is 32, down from 226; 6502/Z80 candidate-resolver counts
remain 320. VM dispatch totals are unchanged. Complex addressing hooks remain.
Temporary executable/package oracles and result directories are not committed.

## VM work and repetition

Attribution enables `OPFORGE_PROFILE_VM_WORK=1`. The existing assembly-profile
lifetime owns a thread-local collector, also usable independently of timing
profiling. Ordinary timing runs disable collection; dormant hooks remain compiled
in. The profiler has no native implementation and its own memory is not a native
footprint estimate.

`summary.json` contains `vm_work` for each case: exact program bytes, engine and
version; per-phase invocation counts; executed-position/opcode histograms; and
aggregate ratios and the ten programs doing the most work. IDs are local to a
report; use engine, version and bytecode identity for comparisons across reports.
Exact bytes distinguish programs internally; the SHA-256 in the ranking is a
convenient external identifier. Identical bytecode with different bindings shares
an identity, so this does not prove equal semantic inputs.

- `bytecode_steps` counts dispatched operations in the statement parser, expression
  parser/evaluator, interpreted tokenizer, value, basic emission, selector and
  operand-record executors. Operand bytes are not instructions. An operation that
  subsequently fails still counts. Terminators count when actually dispatched;
  terminators consumed solely by validation/decoding do not.
- `decoded_steps` counts executed encoding, structured-encoding, fixup and branch
  operations. Engines ending in `.steps` use decoded-step ordinals rather than
  byte offsets. `dispatch_steps` is the sum of both categories, not equivalent
  hardware instructions or uniform-cost units.
- `repeated_within_call` counts subsequent visits to an executed position/opcode
  during the same invocation. `repeated_between_calls` counts repeated visits
  across invocations after subtracting within-call repeats and first visits.
  Neither implies unnecessary work: operands, bindings and state are not compared.
- Separate events cover descriptor-selector attempts/results, basic emission's
  operand bytes copied, expression instability scans and the tokenizer fast path.
  Fast tokenizer logical budget steps are **not executed bytecode** and never enter
  dispatch totals. Input bytes describe the supplied input, not all memory reads.
  Descriptor-selector events cover that specific route, not every target's
  candidate mechanism; their absence is not evidence of zero selection cost.

Direct fast/generic equivalence tests compare full tokens (including spans) and
exact error strings across three families, explicit edge cases and deterministic
fuzz inputs. Reduced step/token/lexeme budgets exercise failure correspondence.
These tests qualify current coverage; they are not a proof for all possible
inputs or policy combinations. The fast path remains hand maintained and is
eligible only for its recognized program structure/bytes. Any native feasibility
argument must distinguish this specialization from forced-generic execution.

Ratios divide complete-case execution by five assembled instructions per block,
all source lines, or source bytes. The workload also contains two data statements
per block and labels, so the instruction ratio includes more than instruction
encoding. Counters exclude package validation/decoding, declarative state-table
operations and other Rust helper internals; a coarse opcode may hide substantial
work. No claim of complete machine work, cache behavior, native throughput or
identical-input redundancy follows from these numbers.

Aggregate collection retains no event trace. It caps distinct program bytes at
4 MiB, programs at 4,096 and histogram positions across rows at 200,000. Overflow
marks the report incomplete and fails the comparison. Tests check count
conservation, repeated invocations versus loops, session isolation and actual
emitter dispatch through success and failure. All workload sizes retain the same
60-second invocation and common five-minute batch limits.

## Interpreting the result

Each size/family gets one warmup and three uninstrumented timing runs; each family
gets one separate attribution run at every size. Profiling percentages and nested
rows overlap: do not sum them indiscriminately or compare their timings directly
with uninstrumented samples. Timing is fresh-process, fixed-order and subject to
host activity. Small sample ranges are descriptive, not confidence intervals.
Repeated agreement is supplemented by independent byte checks on every run.

Model/package setup can dominate these small complete assemblies. Compare size
slopes and per-family results before treating a repeated operation as a worthwhile
optimization. Compare future candidates on identical inputs/settings. No result
here predicts full-self-host duration or proves a native speedup.

Memory reporting is deliberately limited: file sizes are measured; process peak
memory and native working memory are not. The summary includes a labelled
sensitivity calculation for 8/16/32-byte per-statement records alongside source,
output and canonical-package storage. It excludes code, symbols, decoded tables,
scratch and the OS, so it is neither a peak estimate nor proof of fitting 2 MB.
The next representation experiment must account for those missing terms.

The current work and brief decision are tracked in the
[completion plan](../plans/native-runtime-reset.md), not in this tool guide.

## Current composed-binding control measurements

The release controls at `fd6e848f` use identical 11,592-byte source with 1,200
macro invocations, both embedded packages and FS-UAE 68020/10 MiB. Every sample
checks the entire output against live Rust. Instrumentation is excluded.

| State | START-to-DONE seconds | Image bytes | Linked reservation bytes |
|---|---:|---:|---:|
| Preview-isolated baseline | 26.894099 | 646,244 | 670,620 |
| Capture ordering | 26.860895 | 646,860 | 671,212 |
| Inactive generated-record isolation | 26.907188 | 646,920 | 671,272 |

One sample per state supports no meaningful timing difference. The overall image
grows 676 bytes and linked static reservation grows 652 bytes. Static reservation
excludes runtime heap; peak allocation and 2 MiB fit were not measured. A sample
that overlapped a host build was discarded and repeated. Focused behavior and
the subsequently repaired active-member behavior belong in the
[frontend boundary](../plans/compact-frontend-vm-boundary.md#current-opcore-breadth-and-acquisition-boundary).

The first numeric proxy-owner repair uses the same unchanged control and
profile. A fresh baseline takes 26.936725 seconds; the repaired image takes
26.910136 seconds. One sample per state supports no meaningful timing difference.
The repair adds 500 image bytes and 480 linked reservation bytes, reaching
647,420 and 671,752 respectively; it reuses the existing owner-index allocation.
The repaired image SHA-256 is
`7137c1c147b58b85c06826a5542811388f55eefe08f5e3174e0018783e0b8df6`.
Twelve positive member-binding controls and two malformed-name rejection controls
pass freshly. These are focused correctness results, not a full self-host or
general compound-ownership qualification. Runtime heap peak remains unmeasured.

The conservative owner policy adds forward-field and mutable-kind controls. A
fresh uncontended pair on the same unchanged release control takes 26.873247
seconds before and 26.896839 seconds after (+0.088%, within single-sample noise).
The current image is 657,484 bytes with 681,816 bytes linked static reservation,
SHA-256 `8bdcba82d219e3d392d6968eb05ec0e138267f8cad6527968a99e6cd7b6c09c0`.
Of the 10,064-byte increase, 128 bytes are code and 9,936 bytes are regenerated
package data, including the separate 6502 force-suffix diagnostic repair. BSS is
unchanged; the owner policy adds no heap allocation. Eighteen positive controls
and two malformed-name rejection controls pass freshly across 68020 and 6502.
Different possible physical owners remain an explicit reachable-use rejection
until selection can run against the actual assembly state. These focused results
are not a current-source full self-host or peak-memory qualification.

The following acquired-collection checkpoint uses the same 11,592-byte release
control (1,200 macro calls), FS-UAE 68020/10 MiB and telemetry disabled. With host
builds paused, a fresh paired control takes 26.817550 seconds before and
26.851802 seconds after (+0.13%, within single-sample noise); both complete and
match the entire live Rust output. This measures unchanged-path overhead, not
speedup of a formerly rejected collection case. The final image is 659,608 bytes,
linked static reservation 684,524 bytes, SHA-256
`831e4c1c8700d5ca3ac22a326cc49251285c58ea32d1f4248574303f7b0e2cdc`.
Against the conservative-owner checkpoint this adds 1,984 code bytes and 724 BSS
bytes, with unchanged package data. Twelve fresh exact collection controls pass
across both packages. Peak runtime heap and a new full self-host remain unmeasured.

The frozen-input assembly lifecycle uses the same unchanged release control and
memory profile. A fresh pair with host builds paused takes 26.651326 seconds
before and 26.853994 seconds after (+0.76%, one sample); both match the complete
live Rust output. The attribution build excludes the concurrent packed-text PRVM
dispatch, using a separate source snapshot with the checkpoint dispatcher.
Its image is 660,760 bytes and linked static reservation is 685,476 bytes,
SHA-256 `9d1206f0d9fbdb120c482bc29188f9e6bfb5c424559a36d17ebe317fab34fedc`.
Relative to the collection checkpoint, this adds 888 code bytes and 64 BSS bytes,
with unchanged package data. This measures lifecycle overhead on frozen input;
it does not measure growing-source acquisition, peak heap or full self-hosting.

The independent symbol-storage checkpoint uses the same 11,592-byte control,
1,200 macro calls, FS-UAE 68020/10 MiB and disabled telemetry. Host builds were
paused for the fresh pair: 27.064863 seconds before and 26.944213 after (-0.45%,
one sample), with complete live Rust equality in both runs. This attribution
baseline already includes the packed-text PRVM dispatch; package data is
identical. The new image is 662,904 bytes, linked static reservation 687,660,
SHA-256 `344bd882beac24844abe1353102d9f5ceea85499c2066d5428837d4eeb9ff55a`.
Compared with that 662,380-byte combined baseline, this adds 536 code bytes and
32 BSS bytes (568 linked bytes). Twelve positive and two malformed negative
cases pass freshly for both the production image and the allocation-failure
probe. This measures unchanged-path storage overhead, not growing-source
acquisition, peak heap or a new full self-host run.

## Shared byte reservations (BS37)

The shared `.ds`/BSS slice uses the unchanged 11,592-byte source with 1,200 macro
calls, both embedded packages and FS-UAE `68020-10m`. Both release samples complete
freshly and match the entire live Rust output; telemetry is disabled. The baseline
is the final conditional-owner image, before this reservation change.

| State | START-to-DONE seconds | Image bytes | Linked reservation bytes |
|---|---:|---:|---:|
| Conditional-owner baseline | 33.094098333 | 674,344 | 707,612 |
| Shared reservations | 32.955889917 | 674,768 | 708,008 |

The difference is -0.42% from one sample per state, supporting no material timing
change. The executable grows 424 bytes and linked storage grows 396 bytes. The
final release SHA-256 is
`12e51f1f0eb0b2a506cb03c4c4f4fa9f6363a434056de1651a3c0f8f315ea72a`.
This measures unchanged-path overhead, not a speedup of previously rejected BSS.

A separate instrumented run of the same source matches the full Rust artifact.
Owned-memory peak rises from 1,282,328 to 1,282,344 bytes (+16); allocated and freed
totals both rise from 3,182,104 to 3,182,120. Terminal live bytes remain zero. Packed
source stays 27,022 bytes; runtime prefix changes from 425,504 to 425,506. The
instrumented 34.231945625-second result is not release timing. These measurements
do not qualify physical A6000 speed, full current-source self-hosting or 2 MiB fit.

## Executed declaration activity and scalar observations

This repair separates executed immutable owners from value availability and
retains private numeric layout observations across bounded sizing retries.
Measurements use the same 11,592-byte/1,200-call control, both embedded packages,
FS-UAE `68020-10m`, and disabled telemetry. Host builds were paused for the final
release sample. Each timed run completes freshly and matches the live Rust output.

| State | START-to-DONE seconds | Image bytes | Linked reservation bytes |
|---|---:|---:|---:|
| BS37 reservation baseline | 32.955889917 | 674,768 | 708,008 |
| Execution activity, before scalar observations | 33.160440833 | 676,792 | 709,968 |
| Execution activity plus scalar observations | 33.291479875 | 677,860 | 710,968 |

Activity alone adds 0.62%; the subsequent scalar-observation change adds 0.40%
relative to that intermediate state. The combined difference is +1.02% over
BS37. One sample per state supports no material regression, not a precise speed
claim. Final executable and linked storage grow 3,092 and 2,960 bytes over BS37.
Release SHA-256:
`a4323bcf85b64ce761d10c8b928a74b10c75175c4fc1d16d80f4205118c355ca`.
The new gated work counters leave this release image byte-identical.
The optional labeled-conditional PRVM classifier change was excluded from this
frozen source build; its consumer integration and costs remain a separate slice.

Separate instrumented unchanged-control proof reports peak owned memory 1,282,360
bytes (+16 over BS37), allocated/freed 3,182,136 bytes and zero live bytes. Packed
source remains 27,022 bytes; runtime prefix remains 425,506 bytes. Its
34.597685583-second result is instrumented timing, not release performance.

A separate 356-byte feature source produces 278 packed bytes and exercises the
lazy activity maps and scalar rows. It peaks at 690,392 owned bytes, allocates and
frees 1,079,392 bytes, and leaves zero live bytes. Compared with the intermediate
activity-only feature run, peak increases 27,928 bytes (+4.22%). Aggregate phase
313 reports two passes with observation rows, zero changed rows and one restored
row. The instrumented 2.042653542-second result is not release performance; the
old baseline rejected this feature, so no feature speedup comparison is claimed.
Instrumented image SHA-256:
`f648d3d690526866d86e032c9fc11290e6ef4116db13f9882a9e3452b58f0e5d`.
No physical A6000 speed, full current-source self-host or 2 MiB fit is claimed.

## Mapped-flat repair

The mapped-flat v3 release-control image is 678,120 bytes with 711,228 linked
reservation bytes, 260 bytes above activity v7. Map v2 and v3 artifacts are
byte-identical. All ten former mapped owner cases pass freshly and exactly on
6502 and 68020. Seven mapped Hunk cases match exactly, including reversed output
selection, dependency-first assembly and two logical destinations; the Hunk BSS
instruction-relocation case also matches. The focused repair covers actual-geometry
slot lookup, concrete first-declaration ordering, logical alias destinations,
contiguous-flat selection and separate BSS `initializedLimit`/`size`. It adds no
state memory growth.

The unchanged release control takes 33.330524583 s versus 33.291479875 s for
activity (+0.12%, one pair). Separate MEMD unchanged-control telemetry is
unchanged: 1,282,360-byte peak, 3,182,136 bytes allocated and freed, zero live
bytes, 27,022 packed bytes and 425,506-byte runtime prefix. The 34.441206458 s
instrumented run is not release timing. The existing 112-case activity matrix
was not rerun; these focused results do not qualify a fresh full self-host or
2 MiB fit. Logs: `/tmp/opforge-mapped-flat-v3-release-control.log`,
`/tmp/opforge-mapped-flat-v3-memory-control.log`,
`/tmp/opforge-mapped-flat-v3-ds-native.log`,
`/tmp/opforge-mapped-flat-v3-hunk-bss.log`,
`/tmp/opforge-mapped-flat-v3-hunk-mapped-native.log`; prior ten-case proof:
`/tmp/opforge-mapped-flat-v2-mapped-native.log`.

## Control labels and forward member preparation

The unchanged 11,592-byte imported-macro control was run serially on
FS-UAE `68020-10m`, with no concurrent builds and telemetry disabled. Each state
used a frozen executable and matched the same live Rust output exactly. Source
SHA-256: `389d599e990455313064e23ab3d7cbf57ced5ecf45601f04421533eb393f12bd`.

| State | Release seconds | Change from preceding state | Image bytes | Linked bytes |
|---|---:|---:|---:|---:|
| Mapped-flat baseline, fresh repeat | 33.154801958 | — | 678,120 | 711,228 |
| Control labels and output policy | 33.395505458 | +0.73% | 678,624 | 711,740 |
| Forward member acquisition/count publication | 33.462413125 | +0.20% | 678,952 | 712,060 |

These are single samples, not statistically established slowdowns. The repeated
baseline differs from its earlier 33.330524583 s result, illustrating run variation.
Label publication uses shared packed PRVM classification and enclosing activity;
section geometry alone no longer enables Hunk relocation restrictions. Forward
acquisition creates numeric member plans after declarations and refreshes the
exported identity count. It adds no text fallback or typed observation cache.

Separate instrumented controls both peak at 1,282,376 owned bytes: +16 bytes for
labels/output policy versus the earlier mapped baseline, then no additional peak
growth for forward acquisition. Both allocate/free 3,182,152 bytes and finish at
zero live bytes. Packed source remains 27,022 bytes and runtime prefix 425,506
bytes. Their 34.670518959 s and 34.769237875 s times include instrumentation and
are not release measurements. Linked reservation is separate from owned heap;
these controls do not qualify the 2 MiB budget or a new full current-source
self-host.

The combined image passes 24 labeled-control/address cases (22 exact artifacts, two
expected diagnostic rejections) and 16 forward/member cases (ten exact artifacts,
six expected rejections) across 6502 and 68020. The prior frozen output-policy
image separately passes eight Hunk cases (two exact long-relocation artifacts,
six expected rejections). Rejection results do not establish exact diagnostic
text parity. Two additional placed-word controls were qualified in a separate fresh batch;
the main label matrix contains 22 cases. Full opcore coverage remains pending.

Frozen inputs, images, logs and the five-run measurement summary are retained at
`/tmp/opforge-shared-bindings-combined-20261011`; the output-policy image and Hunk
log are at `/tmp/opforge-labeled-controls-20261011`. The measurement helper runs
release states first and telemetry states separately; all five runs require fresh
completion and exact Rust output before recording a time.

## Match controls and packed expression framing

The unchanged imported-macro control above was run serially on FS-UAE
`68020-10m`, with telemetry disabled and builds held. Every frozen state
completed freshly and matched its live Rust artifact exactly. The source and
settings are unchanged; the results isolate each measured change.

| State | Release seconds | Change from preceding state | Image bytes | Linked bytes |
|---|---:|---:|---:|---:|
| Current forward/member baseline | 33.496751000 | — | 678,952 | 712,060 |
| Initial scalar-capsule extent repair | 33.321528125 | -0.52% | 678,984 | 712,092 |
| Sorted disjoint output spans | 33.527695042 | +0.62% | 679,148 | 712,252 |
| Central opaque capsule framing | 33.563650125 | +0.11% | 679,340 | 712,396 |
| Shared match controls | 33.742193500 | +0.53% | 680,696 | 714,308 |

These are single samples; differences under 0.7% do not establish a speed
change. They measure unchanged-path cost, not the speed of new match syntax.
The match image predates the configuration classification-collision repair.
The table also excludes later grouped-tuple transport and inserted-span
coalescing changes. Its exact results remain valid for this control, but do not
qualify those subsequent changes or complete opcore parity. Heap impact requires
separate instrumented runs. These measurements establish neither a new self-host nor 2 MiB fit;
[current self-host proof](../plans/compact-frontend-vm-boundary.md#full-current-source-self-host-qualification) is separate.

The frozen images, hashes and linked reservations are recorded in
`/tmp/opforge-opcore-controls-20261011.json`; per-state logs are
`/tmp/opforge-opcore-<state>-20261011.log`. The run helper is
`/tmp/opforge-measure-opcore-controls-20261011.py`.

### Separate follow-up costs

On 2026-10-12, the same 11,592-byte control (1,200 output bytes) was run
serially with the same `68020-10m` configuration. Builds were held throughout.
All ten runs completed freshly with exact live Rust output. Seven release
images were timed without telemetry; three separately instrumented images
provided allocation measurements. Compare the identified pair for each change,
rather than attributing a combined delta to the latest edit:

| Change | Before seconds | After seconds | Separate delta | Image growth | Linked growth |
|---|---:|---:|---:|---:|---:|
| Coalesce inserted output spans | 33.650178833 | 33.408906250 | -0.72% | 64 bytes | 64 bytes |
| Group opaque expression capsules | 33.721100791 | 33.353201833 | -1.09% | 180 bytes | 168 bytes |
| Classify outer operand tuples | 33.811678917 | 33.567695750 | -0.72% | 32 bytes | 32 bytes |
| Static include graph acquisition and CPU bootstrap | 33.567695750 | 34.875348041 | +3.90% | 1,520 bytes | 1,748 bytes |

Each timing is one sample. Small negative deltas do not establish speed gains;
these are unchanged-path cost checks, not timings of every new language form.
Static acquisition adds a modest measured cost while extending graph coverage.
The final release image is 682,492 bytes with 716,320 linked reserved bytes.

| Instrumented state | Peak owned bytes | Allocated/freed bytes | Live bytes |
|---|---:|---:|---:|
| Match/configuration baseline | 1,282,824 | 3,182,600 | 0 |
| Outer tuple classification | 1,282,824 | 3,182,600 | 0 |
| Static acquisition | 1,282,840 | 3,182,616 | 0 |

Packed source (27,022 bytes) and runtime prefix (425,522 bytes) are unchanged.
The static acquisition heap delta is 16 bytes. Owned allocation accounting
excludes executable/static reservations and OS costs; this is not proof of 2 MiB
fit. Instrumented stage times locate the additional work mostly in binding/raw
records (12.78 to 13.60 seconds) and module discovery (0.91 to 1.09 seconds).
Those stage times include telemetry and must not replace release timings.

The maintained helper is `scripts/performance/measure_compact_control.py`.
With the usual FS-UAE environment configured, supply frozen Hunk images and a
compiled test executable containing `native_active_include_control_fs_uae`:

```sh
python3 scripts/performance/measure_compact_control.py \
  --test-binary /tmp/current-asm-tests \
  --release-image before=/tmp/before-cli \
  --release-image after=/tmp/after-cli \
  --memory-image after-memory=/tmp/after-memory-cli \
  --report /tmp/compact-control.json
```

It records image/test hashes, configuration, completed exact timings, decoded
memory receipts and per-state logs. It refuses existing report/log output and
stops on failure while retaining the partial report. The present identified
images and receipts are in `/tmp/opforge-separate-controls-20261012.json`, with
logs in `/tmp/opforge-separate-controls-20261012-logs`. These controls do not
establish full opcore parity or a new self-host result.
The helper executes images serially and passes `--test-threads=1` to the saved
test executable. The `cargo test --no-run` command above only builds that
executable; it launches no emulator. Keep the normal runner's single-instance
configuration for each real-native measurement.

### Shared statement preparation foundation (BS38)

The 2026-10-12 foundation adds shared PRVM signature/head/matcher services,
validated preparation programs and numeric template interfaces. The unchanged
11,592-byte two-module control expands 1,200 macro invocations into 1,200 bytes;
it does not exercise statement invocation. CLI integration followed separately.
Both release runs have fresh exact output and zero guest exit on FS-UAE
68020/10 MiB, with instrumentation disabled.

| Measure | Before (BS37) | After (BS38 foundation) | Separate delta |
|---|---:|---:|---:|
| Release START-to-DONE seconds | 34.697495584 | 34.898929042 | +0.201433458 (+0.58%) |
| Release Hunk bytes | 682,492 | 685,364 | +2,872 |
| Linked reserved bytes | 716,320 | 719,152 | +2,832 |
| Peak owned bytes, separate instrumented run | 1,282,840 | 1,282,872 | +32 |
| Total allocated / freed bytes | 3,182,616 / 3,182,616 | 3,182,648 / 3,182,648 | +32 / +32 |
| Live owned bytes after cleanup | 0 | 0 | 0 |
| Runtime prefix bytes | 425,522 | 425,546 | +24 |
| Packed source bytes | 27,022 | 27,022 | 0 |

These are single samples; the small timing change does not establish a stable
regression. Linked reservations and peak owned storage are different measures;
OS costs are excluded, so this is not 2 MiB qualification. Instrumented timings
(35.924272334 and 35.905929458 seconds) are not release performance results.
Image/test hashes, environment and decoded memory receipts are retained in
`/tmp/opforge-statement-foundation-costs-20261012.json`, with per-run logs beside
it. Statement-execution timing, complete opcore and current full self-host remain
pending.

### Connected statement preparation and invocation (BS38)

The following 2026-10-12 comparison isolates source/template integration from
the preceding shared-service checkpoint `151ba938`. Both native images use
identical current CPU packages, generated by the same Rust test implementation;
the baseline native files come from a separate Git source snapshot. The unchanged
two-module control above has fresh exact output, completed protocol and zero
guest exit in each run on FS-UAE 68020/10 MiB.

| Measure | Before integration | After integration | Separate delta |
|---|---:|---:|---:|
| Release START-to-DONE seconds | 34.904874125 | 36.037844917 | +1.132970792 (+3.25%) |
| Release Hunk bytes | 685,512 | 707,136 | +21,624 |
| Linked reserved bytes | 719,288 | 740,092 | +20,804 |
| Peak owned bytes, separate instrumented run | 1,282,872 | 1,285,752 | +2,880 (+0.22%) |
| Total allocated / freed bytes | 3,182,648 / 3,182,648 | 3,185,528 / 3,185,528 | +2,880 / +2,880 |
| Live owned bytes after cleanup | 0 | 0 | 0 |
| Runtime prefix bytes | 425,546 | 425,546 | 0 |
| Packed source bytes | 27,022 | 27,022 | 0 |

Release timing is one sample per image; the separate instrumented runs take
36.113362 and 37.391815 seconds and are not release performance results.
This control measures cost added to existing macro work, not statement throughput.
Ten focused connected statement cases and five positive module-graph cases
separately match live Rust output; three negative graph cases reject freshly.
Calls inside expanded bodies and complete opcore coverage remain pending; no current
full-self-host, hardware or 2 MiB claim follows from this comparison.

Receipts with image/test hashes and environment are retained outside the build
cache in `/tmp/opforge-statements-connected-cost-20261012.json` and
`/tmp/opforge-statements-connected-before-memory-20261012.json`; the helper keeps
per-image logs beside each report. Reproduce with
`native_iterable_loops_host_assembles`, `OPFORGE_ITERABLE_BUILD_ROOT` for the
baseline native snapshot, `OPFORGE_ITERABLE_SAVE_IMAGE` for both images, and
`scripts/performance/measure_compact_control.py` as described above. Use a separate
`OPFORGE_ITERABLE_MEMORY=1` build for memory collection.

### Expanded-body statement invocation (BS38)

This subsequent 2026-10-12 slice adds optional owned body recipes and explicit
lexical-freshness/inherited-label metadata. The template owner keeps packed
execution when no statement definitions need those facets. Ten focused native
expanded-body cases match live Rust, and a plain macro control proves that packed
fallback. The unchanged 11,592-byte release control is measured separately against
the connected-call checkpoint `818ca2af`, on FS-UAE 68020/10 MiB.

| Measure | Before expanded-body support | After | Separate delta |
|---|---:|---:|---:|
| Release START-to-DONE seconds | 36.030338375 | 36.227721417 | +0.197383042 (+0.55%) |
| Release Hunk bytes | 707,136 | 707,856 | +720 |
| Linked reserved bytes | 740,092 | 740,812 | +720 |
| Peak owned bytes, separate instrumented run | 1,285,752 | 1,285,768 | +16 |
| Total allocated / freed bytes | 3,185,528 / 3,185,528 | 3,185,544 / 3,185,544 | +16 / +16 |
| Live owned bytes after cleanup | 0 | 0 | 0 |
| Runtime prefix / packed source bytes | 425,546 / 27,022 | 425,546 / 27,022 | 0 / 0 |

These are single release samples; the instrumented after run takes 37.500862458
seconds and supplies memory evidence only. The baseline memory row comes from
the preceding integration measurement. This small macro control does not measure
optional-recipe storage for a large project with many template bodies, statement
throughput, full self-host or hardware/2 MiB qualification. Receipts and per-image
logs are outside the build cache at
`/tmp/opforge-statements-expanded-cost-20261012.json`; reproduce with the same
image-build and control-measurement commands above.

The subsequent empty-token body guard is measured separately against `a7b15d6e`
on that same unchanged release control: 36.251036417 to 36.245907375 seconds
(-0.005129042 seconds, effectively unchanged single samples). Hunk size is
707,856 to 707,864 bytes; linked reservation is 740,812 to 740,820 bytes.
The guard adds no allocations or layout fields; heap use was not remeasured.
Fresh native comparison covers the original `statement_boundary_span` example
and a focused blank/comment-only body, including a comment without whitespace
after its semicolon. Receipt:
`/tmp/opforge-statement-empty-cost-20261012.json`.

### Numeric flat origins and output image

This subsequent slice permits forward/backward `.org` changes and normalizes
later initialized writes over earlier spans. The raw Bin writer streams that
same numeric image through the reused 4 KiB transport buffer, filling origin
holes without allocating their address extent. Placed-section/Hunk geometry
keeps its existing owner; existing reservation materialization is unchanged.
Sixty fresh connected cases match live Rust: ten origin scenarios, each on
6502 and 68020, with Bin/Hex/S-record artifacts. Nineteen separate native span
controls compare interval overlays with an independent byte-address model.

The unchanged 11,592-byte control is measured separately against `3614955e`,
with identically regenerated package inputs and FS-UAE 68020/10 MiB:

| Measure | Before origin support | After | Separate delta |
|---|---:|---:|---:|
| Release START-to-DONE seconds | 36.213061584 | 36.237453667 | +0.024392083 (+0.067%) |
| Release Hunk bytes | 707,864 | 709,392 | +1,528 |
| Linked reserved bytes | 740,820 | 742,324 | +1,504 |
| Peak owned bytes, separate instrumented runs | 1,285,768 | 1,285,768 | 0 |
| Total allocated / freed bytes | 3,185,544 / 3,185,544 | 3,189,896 / 3,189,896 | +4,352 / +4,352 |
| Live owned bytes after cleanup | 0 | 0 | 0 |

Single release samples establish no measurable large regression, not a speed
improvement. The separate instrumented runs take 37.420851 and 37.518597917
seconds and supply memory evidence only. This control does not quantify a large
overwrite-heavy image, full self-host, hardware or the 2 MiB target. Reproduce
with the preceding image-build/control commands, selecting this checkpoint and
its predecessor; receipt and per-image logs are outside the build cache at
`/tmp/opforge-origins-cost-20261012.json`.

The separate Motorola package repair (`abd177df`) regenerates the embedded
selectors on the same native origin/output implementation. Its unchanged control
measures 36.395603667 to 36.254972459 release seconds (single samples), with
Hunk and linked reservation both increasing 7,080 bytes. Separate instrumented
runs retain the same 1,285,768-byte peak, 3,189,896-byte total allocation/free
and zero live ownership. This cost belongs to the package repair, not the origin
slice. Receipt: `/tmp/opforge-motorola-package-cost-20261012.json`.

### Dotted binary output metadata

Shared PRVM now decodes BIN ranges and FILL bytes; separate preparation, path
policy and streaming owners consume numeric results. Thirty-two fresh positive
cases compare every requested artifact and inventory with live Rust; fifteen
negative cases complete with fresh rejections (not exact diagnostic-text parity).
The renderer has 29 independent native controls. Four instrumented metadata cases
verify owned spec vectors are released. Metadata blocks, target overrides, listings,
CLI range/fill options and section-metadata geometry remain unqualified.

On the unchanged 11,592-byte 68020/10 MiB control, initial metadata integration
measures 36.296708584 to 36.408205709 release seconds (+0.31%, single samples).
Image grows 716,472 to 718,144 bytes (+1,672); linked reservation grows 749,404
to 751,520 (+2,116). Separate instrumentation retains a 1,285,768-byte peak,
3,189,896 total allocated/freed bytes and zero live ownership. Receipt:
`/tmp/opforge-metadata-bin-cost-20261012.json`.

Final BIN-vector filename preflight is measured independently: 36.263818042 to
36.482956750 release seconds (+0.60%, single samples), on the same control.
It adds 52 image bytes and 40 linked bytes; no additional allocation is introduced.
These small timing differences do not establish a significant regression or gain.
Receipt: `/tmp/opforge-metadata-preflight-cost-20261012.json`. Full current-source
self-host time and the product memory floor require separate qualification.

### Package member preparation and current full self-host

The 2026-10-13 package-member repair has its own unchanged 11,592-byte
`68020-10m` control: 41.933110667 seconds release before, 41.867839750 after
(-0.16%, one pair; no measurable speed change). Executable size grows 660 bytes
and linked reservation 652 bytes. Separate instrumented peak grows 16 bytes,
1,240,696 to 1,240,712; allocated/freed totals both grow 16 bytes and live
ownership remains zero. Receipt: `/tmp/opforge-member-syntax-cost-20261013.json`.

The earlier unembedded self-host of `eed674a3` completes with exact live Rust
251,704-byte Hunk equality on FS-UAE 68020/74 MiB. It covers 193 files and
2,122,797 source bytes, with phase/memory instrumentation enabled. Fresh
START-to-DONE takes 3,568.574592333 seconds (59m28.57s). Guest measurements:

| Responsibility | Instrumented seconds |
|---|---:|
| Preparation overall | 2,329.72 |
| Binding and raw records | 1,158.65 |
| Module discovery | 371.93 |
| Runtime finalization | 224.83 |
| Expression preparation | 219.10 |
| Tokenization | 210.33 |
| Source I/O and other | 144.60 |
| Package setup | 0.28 |
| Assembly overall | 1,241.58 |

Substages are within preparation; do not add them to the overall preparation row.
Guest phase/EClock figures and host START/DONE observations are distinct clocks.
Tracked peak is 47,319,416 bytes. All 108,612,240 allocated bytes are freed, with
zero live ownership and no allocation failures. Source manifest is
`fnv1a64:befc1361cc9722cd`. The earlier incomplete runs and BS35 release run use
different inputs or measurement modes; these full-run times do not isolate this
repair or establish release speed, hardware timing or 2 MiB feasibility.
Receipt/output: `/tmp/opforge-selfhost-member-capture-20261013/`.

The subsequent complete embedded release self-build of `7a903cf8` matches the
entire live Rust 706,888-byte Hunk on FS-UAE 68020/74 MiB, with fresh exit zero.
All 194 mapped inputs total 2,580,296 bytes including the unchanged 454,890-byte
m68020 package. Bootstrap and output both embed that package. Release START/DONE
is 3,512.267856959 seconds (58m32.27s), with instrumentation disabled. This is
not a timing comparison against the earlier unembedded/instrumented case, and
does not establish hardware timing or a new full-workload memory measurement.
Capture: `/tmp/opforge-binary-assets-full-capture-20261013/`.

The same release bundle passes a fresh physical A6000 run in 118 guest seconds
(one-second resolution); host command time is 118.3560407909099 seconds including
connection. Instrumentation defines are empty. All 194 mapped inputs and the
complete 706,888-byte output identify the same case; its hardware output SHA-256
matches the complete emulator and Rust outputs. Receipt:
`/var/folders/98/663my3_95hqdv6wyjc99vkrw0000gn/T/opforge-a6000-result-ewffglzb/result.json`.
This is a historical physical baseline for that source and executable; it is not
hardware qualification of the [current implementation](../plans/native-performance-diagnosis.md).

The same full workload's separate instrumented A6000 run succeeds with exact
complete output in 191 seconds. Preparation/assembly phase clocks are 155.38 /
35.14 seconds. Tracked peak is 46,880,904 bytes, versus 2,895,104 live at assembly
entry; all 109,772,320 allocated bytes are freed with no failure or profiling
errors. The approximately 62% instrumented elapsed overhead must not be treated
as a release regression or applied uniformly to stage times. Binding/raw records
account for 100.79 instrumented seconds, about 65% of preparation. Those stage/ownership counts describe that historical instrumented case. The
resource diagnosis above owns current measurements and retained decisions.
Receipt: `/var/folders/98/663my3_95hqdv6wyjc99vkrw0000gn/T/opforge-a6000-result-4i2o6ro3/result.json`.

The focused capture observer's current 195-input full A6000 run completes in
134 instrumented seconds with fresh exit zero and exact 706,888-byte Rust output.
It omits nested timing probes; the difference from 191 seconds is measurement
overhead/mode, not an optimization. Capture usage/reservation is 23,138,704 /
31,944,704 bytes; 8,806,000 bytes are slack. Whole tracked peak is 47,077,256 bytes.
Explicit record clearing is 23,195,144 bytes; disjoint accounted copy categories
total 100,452,613 bytes. All ownership is released and telemetry errors are zero.
The [resource diagnosis](../plans/native-performance-diagnosis.md#enduring-earlier-decisions)
selected removal of overwritten record clearing first, with separate fixed-input
release timing and no expected heap reduction.
Receipt: `/var/folders/98/663my3_95hqdv6wyjc99vkrw0000gn/T/opforge-a6000-result-5c03wy1h/result.json`.

The clear-elision implementation at `120e495b` clears only the reserved word
and both alignment gaps. The unchanged 11,592-byte release control takes
41.808061396 seconds before and 41.444949854 after (two samples each), a 0.87%
mean reduction on FS-UAE 68020/10 MiB. The separate full A6000 release comparison
uses identical frozen source/package/command/oracle and takes **117 seconds
both before and after**: no measurable gain at one-second guest resolution.
Host command intervals include connection overhead; their 0.4733-second
difference is not an isolated assembly-speed measurement. Current-source full
self-host also completes in 117 seconds, with fresh exit zero and exact complete
706,916-byte Rust output. The executable and linked reservation grow 28 bytes;
allocation policy/record extents are unchanged and no heap saving is claimed.
Full-workload instrumented heap/work for this candidate remain unmeasured.
The [comparison record](../plans/native-performance-diagnosis.md#enduring-earlier-decisions)
summarizes the retained timing conclusion; the receipts above identify the runs.

The opaque-asset repair's separate no-asset 11,592-byte control remains unchanged:
41.802194583 seconds before and 41.802430625 after, release mode on 68020/10 MiB.
Image and linked reservation grow 292 and 268 bytes respectively. Separate
instrumented controls retain the same 1,240,712-byte tracked peak and free all
3,145,864 allocated bytes. This measures overhead outside the asset path, not
asset processing gains. Receipt: `/tmp/opforge-binary-assets-cost-20261013.json`.

The separate asset-path comparison uses identical 454,890-byte printable ASCII
input, the same package, complete source and live Rust Hunk oracle, with release
images on FS-UAE 68020/10 MiB. Both revisions complete with fresh exit zero and
exact 454,948-byte Hunk equality. Reverse-order samples are:

| Image | START-to-DONE samples (seconds) | Mean |
|---|---|---:|
| Before opaque bytes | 16.974033250, 17.255742500 | 17.114887875 |
| After opaque bytes | 12.413317375, 12.182063958 | 12.297690667 |

These samples show 28.15% less elapsed time (1.39x throughput) for this valid
asset workload. They do not predict full self-host speed or cover arbitrary
binary input on the old executable, which rejects the actual package asset.
Asset SHA-256: `6a25b2a260d42e5437ae041b30d749f3a661c913a87b0f6470d28e05f6759960`.
Receipt with image/package/source/oracle identities:
`/tmp/opforge-ascii-asset-cost-20261013.json`. Reproduce with the ignored
`ascii_asset_timing_fs_uae` test and `OPFORGE_ASSET_TIMING_IMAGE` set to each
release executable, using the same configured FS-UAE environment.

Earlier approximately 40-minute self-host captures ended in exit 20 (for example,
2,380.911178041 seconds in `/tmp/opforge-selfhost-index-full-20261013.log`). Their
time to failure is not the duration of a complete assembly and cannot establish
a 40-to-60-minute full-build regression.

### Native statement render policy reuse

On AmigaOS, sizing the statement workspace and preparing token views both
need the package's render policy. Previously each step validated the same
program on every line that reached statement preparation, including ordinary
instructions when imported statements were in scope.

The [statement session](../../native/motorola68000/amigaos/assembler/language/statement_session.asm)
now shares a successful validation across both steps and subsequent lines.
The frontend stores a package-relative row offset, maximum punctuation width
and validation cost in 12 bytes alongside its statement names. Every package
configuration invalidates the offset, including a reload at the same address.
The [token adapter](../../native/motorola68000/amigaos/assembler/language/statement_facets.asm)
still checks each request and charges the same VM work. A short budget goes
through normal validation so exhaustion occurs at the same step. No operand,
overload selection or family-specific decision is cached.

The 96-case `native_statement_facets_fs_uae` test checks cached and uncached
status and remaining work against one another, compares published results
with Rust and checks invalidation on reconfiguration. In a release build
the change adds 100 bytes to the executable. It requires no new allocation.

A paired FS-UAE run on 2026-12-16 used a 68020 guest with 520 MiB, the
release assembler with 68020, 68080 and 6502 embedded, and ApolloInvaders
at `81d8bd0e` with 330 assets. Each command used a separate empty scratch
directory in the same boot. Times in seconds include assembly and output.
Each of the eight 147,704,096-byte Hunks matched the Rust reference by
SHA-256. These are single guest-clock samples per condition.

| Source, target 68080 | Before (`8cc7dbf4`) | With reuse |
|---|---:|---:|
| Converted, opForge syntax | 17.22 | 16.98 |
| Converted, unused import of `EQU` | 23.26 | 20.16 |
| Converted, 29 unused imports from `compat.mot` | 27.20 | 24.22 |
| Original, `--syntax mot --syntax-optimizations vasm-speed` | 57.22 | 53.78 |

For the original, preparation fell from 39.00 to 35.58 seconds while linking
took 12.52 and 12.54 seconds. The paired controls isolate a saving when
statements are visible. They do not establish a general speedup for plain
source or a hardware result.

Separate FS-UAE checks compared both game forms against live Rust, including
the disk-backed 8 MiB path. Original game times fell from 55.56 to 52.78 s
at 520 MiB and from 57.62 to 54.04 s at 8 MiB. The latter pair ran in reverse
order. Each full native self-build rebuilt all 240 objects and then reused
all 240 on a warm run. Cold and warm images matched each revision's Rust
output byte for byte. Cold times were 197.14 to 194.48 s at 520 MiB and
224.24 to 222.98 s at 8 MiB. An earlier 8 MiB baseline took 215.80 s, so
the self-build differences are within observed run-to-run variation.

To repeat, use the [ApolloInvaders field check](../motorola-source-migration.md#apolloinvaders-field-check)
with the two ignored `native_invaders_project` tests. Set
`OPFORGE_INVADERS_PROJECT` to the project root and
`OPFORGE_INVADERS_CONVERTED` to its converted release entry. Run each
revision's `native_full_selfhost_comparison_fs_uae` with its own compact
self-host export. Keep the emulator runs serial.

### Native statement lookup and instruction table searches

Three changes follow the render policy measurement. They keep the statement
bodies in [mot.i](../../support/compat/mot.i) and do not depend on the target
CPU, source profile or program under test.

1. [Statement lookup](../../native/motorola68000/amigaos/assembler/language/statement_call_index.i)
   reuses the longest visible prefix, import order and capture requirements
   for matching heads up to 12 bytes. A hit requires identical head bytes,
   invocation policy, definition and import counts, active module, private
   template owner and scope base. The stores only append within a session.
   A collision or insufficient work budget falls back to the full scan.
   Every call extracts its own label and checks its tokens.
2. [Overload selection](../../native/motorola68000/amigaos/assembler/language/statement_call_scope.i)
   remembers up to three eligible definition handles in exposure order.
   It records traversal work before each offer and at the end of a complete
   walk. The matcher still reads each plan from the live store and evaluates
   the current arguments, including decimal fallback and ambiguity checks.
   Larger groups keep the full walk. The 64 statement slots grow by 40 bytes
   each across these two changes, plus one four-byte session pointer.
3. [Instruction candidate ranges](../../native/motorola68000/amigaos/packages/candidate_ranges.asm)
   remember row ordinals and counts for the numeric mnemonic, qualifier and
   starting owner. The 64 entries occupy 768 bytes. Binding a package clears
   the entries even when the new table has the same address. Unordered tables
   retain the linear path. Layout still repeats until stable and evaluates
   operand predicates, priorities, widths and relocation constraints afresh.

The same serial FS-UAE checks as above produced these **seconds** for each
revision on 2026-12-16. The baseline uses the preceding live Rust comparison
series. All columns use the assembler's internal completion time. Each game
build started with an empty scratch directory. The self-build columns cover
all 240 objects, first rebuilding every object and then reusing every object.

| Revision | MiB | Original | Converted | Cold self-build | Warm self-build |
|---|---:|---:|---:|---:|---:|
| Baseline `a35fa0b9` | 520 | 52.78 | 16.56 | 194.48 | 7.74 |
| Statement lookup `57b8f1a7` | 520 | 47.80 | 16.82 | 197.16 | 7.98 |
| Overload lists `41296880` | 520 | 41.02 | 16.90 | 199.08 | 8.02 |
| Candidate ranges `31944b25` | 520 | 39.92 | 16.56 | 193.34 | 7.82 |
| Baseline `a35fa0b9` | 8 | 54.04 | 17.78 | 222.98 | 11.18 |
| Statement lookup `57b8f1a7` | 8 | 50.34 | 18.08 | 229.38 | 11.30 |
| Overload lists `41296880` | 8 | 42.34 | 17.94 | 227.64 | 11.40 |
| Candidate ranges `31944b25` | 8 | 42.16 | 17.86 | 228.86 | 11.38 |

All game outputs matched the Rust Hunk. Both game forms used disk-backed
capture at 8 MiB. Every cold and warm self-build matched its revision's
Rust image byte for byte. Original game preparation at 520 MiB took 35.24,
30.10, 23.28 and 22.78 seconds in order. The first two changes account for
most of the improvement. The converted source showed little change.

A second 520 MiB boot ran clean original game builds in reverse revision
order. A guest clock around each command measured 40.40, 40.48, 46.78 and
51.98 seconds. Converted builds took 16.36 s at baseline and 16.26 s at
the end. Every Hunk matched the same Rust hash. Candidate range reuse
reduced linking by 0.34 s in this check and 0.50 s in the first 520 MiB
series. Its overall effect is small compared with timing variation.

The 8 MiB cold self-build was 5.88 s slower than the first baseline.
A fresh export of the baseline reproduced its source, bootstrap and Rust
reference exactly. On that same source, the baseline and final assemblers
took 222.54 and 223.70 s cold, then 10.94 and 10.92 s warm. Both matched
the original Rust reference. The 0.5% difference with inputs held fixed
does not explain the full change. These single samples establish neither
a consistent self-build speedup nor the cause of the slower run. They
measure FS-UAE only.

### Borrowing native statement arguments

When statements are in scope, ordinary instruction lines can also reach
statement lookup. Previously the native assembler looked up definition
markers for each argument token and copied the validated token views and
literal bytes into a second buffer. The caller only needed those views
and literals while matching and expanding the invocation.

The [session](../../native/motorola68000/amigaos/assembler/language/statement_session.asm)
now borrows both spans from its own workspace until the next line, prepare
or finish operation. Suffix preparation has a separate session. Definition
capture still resolves marker identities and retains its own copies.
The [adapter](../../native/motorola68000/amigaos/assembler/language/statement_facets.asm)
checks the same buffer bounds, token contents and VM budget before publishing
either span. Workspace reservations and the 8 MiB disk fallback are unchanged.

The `native_statement_facets_fs_uae` test compares borrowed and copied
results across 102 cases. It resets the workspace and counts between calls,
checks status and remaining budget even on failure, and compares successful
views and literal bytes against the copied result checked by Rust.

Using the ApolloInvaders field check above, the following clean builds
compared `c10b191b` with borrowed arguments. Times are guest seconds
through output completion, excluding separate hardware verification.

| Guest | Motorola before → after | Converted before → after |
|---|---:|---:|
| A6000, AmigaOS 3.2.3 | 79.80 → 78.28 | 52.22 → 52.06 |
| FS-UAE, 8 MiB | 38.48 → 36.64 | 16.38 → 15.96 |
| FS-UAE, 520 MiB | 34.88 → 34.48 | 14.70 → 14.62 |

On the A6000 the baseline ran Motorola first and the candidate ran converted
first. Motorola preparation took 39.16 and 38.64 seconds. Linking accounted
for another 0.98 seconds of the difference, so the total overstates the
observed preparation gain. At 520 MiB, preparation took 19.52 and 19.28
seconds. Repeating in reverse revision order gave 19.66 and 19.38 seconds
respectively, with totals of 35.10 and 34.66. Every Hunk matched Rust.

Each revision's full FS-UAE self-build matched its Rust image. Cold runs
rebuilt all 240 objects and took 228 → 222 seconds at 8 MiB and 194 → 191
at 520 MiB. Warm runs reused all 240 in 11 and 8 seconds respectively on
both revisions. These single pairs do not establish a self-build speedup.

### Native statement validation and fixed-source self-builds

Two changes reduce the cost of checking statement inputs. The
[request validator](../../native/motorola68000/amigaos/vm/prvm/statement_request.asm)
keeps writable ranges together. Reads check only those ranges, while
writes still check every previous range. Empty ranges take no slots.
The 12 bounds now occupy 96 bytes of stack instead of 144. The
[text validator](../../native/motorola68000/amigaos/vm/prvm/statement_text.asm)
charges the work budget directly in the loop, before reading each
Unicode scalar. Exhaustion still takes priority over a malformed next byte.

The [native harness](../../native/motorola68000/amigaos/tests/assembler/prvm_statement_harness.asm)
exercises interleaved reads and writes, aliasing with the frame and budget,
empty and adjacent spans, exact and short budgets, and invalid UTF-8.
The two changes together reduced the measured assembler image by 28 bytes.

The table reports clean ApolloInvaders and full self-build times in guest
seconds. A6000 timings use the assembler's `Finished` line and exclude the
separate game hash check. AmigaCtl build 8's `self-current` job uses the
installed assembler with `--no-env --rebuild src` against a fixed copy of
the 240-module source and package tree. The existing `self` job uses its
bundled assembler. FS-UAE builds each revision's own compact export, with
cold and warm times shown together.

| Revision | A6000 Motorola | A6000 converted | A6000 self | FS-UAE self 8 MiB | FS-UAE self 520 MiB |
|---|---:|---:|---:|---:|---:|
| Baseline `e7c49980` | 78.66 | 53.94 | 289.68 | 229 / 16 | 194 / 7 |
| Range checks `10218c48` | 78.58 | 53.78 | 284.78 | 223 / 11 | 192 / 8 |
| Scalar loop `ff6bba51` | 78.44 | 51.40 | 286.54 | 223 / 11 | 193 / 8 |

Each game output matched the same 147,704,096-byte Rust reference. Each
cold self-build rebuilt all 240 objects and matched its Rust reference.
Warm emulator runs reused all 240. The A6000 ran the Motorola game first,
then converted, reversing that order for the middle revision.

To check timing variation, run the earlier and later assemblers in order
A, B, B, A inside one 520 MiB emulator boot, each with a fresh work area.
Mean Motorola completion times were 36.15 → 36.07 seconds for the range
change and 35.77 → 35.64 for the loop. The latter reduced emulator
preparation from 19.80 to 19.68 seconds, while A6000 preparation stayed
at 38.72 seconds. The hardware measurements are single samples. They do
not establish a repeatable speedup for either change.

### Reusing validation during native overload selection

The [selector](../../native/motorola68000/amigaos/vm/prvm/statement_select.asm)
validates the match policy and prepared arguments once at the beginning
of a selection. It remembers the invocation policy pointer and the work
consumed, adding eight bytes to the temporary selector state. This relies
on the existing contract that all input spans remain immutable until
selection ends. Nothing is reused across calls.

The [matcher](../../native/motorola68000/amigaos/vm/prvm/statement_match.asm)
and [decimal fallback](../../native/motorola68000/amigaos/vm/prvm/statement_fallback.asm)
have internal entries for that trusted selector state. Standalone callers
must use the fully validating entries. Each candidate still checks its
request, memory ranges, plan and available work. Charging the saved count
uses up any short budget before returning the same exhaustion error.
Fallback copies can reuse the count. If a split creates new token rows,
the first derived offer validates them and measures their cost again.

The native budget harness compares both matcher paths with one step short,
exact validation work and ample work. The invocation harness repeats
fallback with full validation using exactly the work spent by selection.

Clean builds compared `41983498` with `058adcf8` using the field check and
self-build procedure above. Times are guest seconds. The A6000 candidate
ran converted first, then repeated in baseline order. FS-UAE self-build
times show cold / warm.

| Run | Motorola | Converted | Self-build |
|---|---:|---:|---:|
| A6000 baseline | 79.64 | 52.54 | 286.68 |
| A6000 reuse | 78.80 | 56.36 | 288.14 |
| A6000 reuse repeat | 78.84 | 53.92 | — |
| FS-UAE 8 MiB baseline | 37.70 | 15.82 | 221 / 10 |
| FS-UAE 8 MiB reuse | 36.34 | 16.18 | 222 / 11 |
| FS-UAE 520 MiB baseline | 34.68 | 14.48 | 189 / 7 |
| FS-UAE 520 MiB reuse | 34.46 | 14.56 | 192 / 8 |

Every game output matched the Rust reference. All cold self-builds rebuilt
240 objects, all warm builds reused 240, and the images matched Rust.
The assembler grew by 120 bytes. In a separate A, B, B, A comparison
inside one 520 MiB boot, mean Motorola totals were 34.87 → 34.91 seconds.
The game measurements do not show a consistent speedup across platforms.

To isolate selection, assemble 2,048 calls to `PICK option0,i,17,33,65`
with `i` cycling through 0–255. The first overload matches the literal
`"option0"` and four comma-separated byte captures, then emits those
four bytes. Add seven overloads differing in the literal (`"option1"`
through `"option7"`) that emit a single byte each. In the same A, B, B, A
order at 520 MiB, mean completion fell from 4.72 to 4.70 seconds for one
overload and from 5.95 to 5.59 for eight. All outputs matched the expected
8,192 bytes. This isolates the benefit when many signatures share a name.

### Named imports and optional template records on AmigaOS

The native assembler filters unqualified names against each immutable
selection list before walking the list. Each of the 16 slots now has
one byte for each of the 32 possible low five bits of an initial. A
bit in that byte records a possible length modulo eight. This adds
448 bytes to import scratch. ASCII case cannot hide a match. A set bit
still requires the full comparison, including the alias spelling and
duplicate checks. A colliding list invalidates its slot before filling it.

An ordinary scalar macro or segment may already own a packed numeric
record as well as an optional recipe for reconstructing its spelling.
When statement lookup is the sole reason to request spelling, a fixed
package dot head cannot start a statement invocation. Reuse that record
with normal numeric substitution. Keep recipes for possible formal
heads, external statement bodies, typed lists, labels, listings,
package changes, captured bodies and mandatory lexical substitutions.
A trial that also bypassed statement bodies failed the data-list loop
regression. Only the corrected version reached the board.

Separate instrumented FS-UAE runs on the original game counted 223,300
individual named-import leaf comparisons before the filter and 98,273
after it. Packed replay reduced line reconstructions from 5,257 to 3,321
and full invocation preparations from 18,600 to 17,607. The same 1,556
statement calls were queued. No Motorola rules moved out of `mot.i`.

The following release checks used the clean field and self-build methods
above. All times are guest seconds. Hardware uses the assembler's
`Finished` line and the fixed self-build sources. Each FS-UAE revision
assembles its own source tree, with cold / warm self-build times.
`008b2055` has the same installed native binary as the earlier
`058adcf8` run. Both baseline readings are included to show variation.

| Machine and build | Motorola | Converted | Self-build |
|---|---:|---:|---:|
| A6000 earlier baseline | 78.80 | 56.36 | 288.14 |
| A6000 fresh baseline | 78.42 | 52.88 | 291.42 |
| A6000 import filter `c368cddd` | 78.00 | 52.98 | 288.52 |
| A6000 filter and packed replay `363bc45b` | 78.08 | 53.36 | 292.76 |
| FS-UAE 8 MiB baseline | 37.86 | 16.60 | 224 / 11 |
| FS-UAE 8 MiB filter | 36.02 | 16.10 | 227 / 12 |
| FS-UAE 8 MiB both | 36.12 | 16.48 | 228 / 12 |
| FS-UAE 520 MiB baseline | 36.00 | 15.22 | 198 / 8 |
| FS-UAE 520 MiB filter | 34.32 | 14.80 | 196 / 8 |
| FS-UAE 520 MiB both | 33.96 | 14.88 | 196 / 8 |

Every game Hunk matched the 147,704,096-byte Rust reference. Cold
self-builds rebuilt 240 objects and matched their respective Rust images.
Warm emulator runs reused 240 objects. A repeat on the A6000 took 78.44 seconds for
the original game. Preparation fell from 38.36 to 37.06 and 37.36 seconds
in the two final runs. Linking rose from 32.94 to 33.76 seconds in both.
In forward and reverse order within separate FS-UAE boots, Motorola
preparation fell by 1.44 and 1.48 seconds at 520 MiB. Linking varied
from 10.68 to 14.94 seconds for the same final executable. The evidence
supports less preparation work. Overall game and self-build times remain
within the variation seen across runs.

Two other changes were withdrawn. A second head probe avoided 7,775
invocation preparations but moved hardware preparation time from 38.36
to 38.38 seconds. A register index required 512 bytes and took 79.06
seconds for the Motorola game and 290.40 for the hardware self-build.
Neither justified its extra work. Sizing still runs the complete
convergence and validation passes.

## Native name binding and sizing replay, 17 December 2026

The AmigaOS assembler retains the owner prefix optimization. The hardware
timings remain within the spread of previous runs. The candidate span
experiment was withdrawn in `02c3eb39`.

* `6dd2e997` remembers one owner ordinal, prefix length and interned path
  per lexical session (eight bytes). Name retirement invalidates the slot.
  Only unqualified, ordinary names under a non-root owner use it. The
  length check, live suffix lookup and occurrence binding still run.
* The trial `d724f85f` kept the start and size of the active candidate span (eight
  bytes of encoder scratch). A width check searched the entire span,
  including earlier rows, without moving the selection cursor. The range
  index groups all matching mnemonics and qualifiers within an owner.
  Unindexed packages supply the full table. Both paths check the full key,
  owner, width rank and recipe.

Guest seconds for clean release builds follow. Hardware used the same
AmigaCtl project and self-build inputs for each installed assembler.
FS-UAE rebuilt the corresponding revision with its own Rust oracle.
The emulator self column gives cold and warm times. Cold runs rebuilt
240 objects, warm runs reused 240, and the games matched the same
147,704,096-byte Rust Hunk. Hardware times exclude post-build hashing.

| System | Revision | Motorola | Converted | Self |
|---|---|---:|---:|---:|
| A6000 | Baseline `7c03a639` | 78.64 | 53.24 | 295.30 |
| A6000 | Prefix | 78.02 | 53.22 | 291.76 |
| A6000 | Prefix and span | 79.04 | 53.50 | 294.98 |
| FS-UAE 8 MiB | Baseline | 36.62 | 16.30 | 232 / 11 |
| FS-UAE 8 MiB | Prefix | 35.86 | 16.22 | 226 / 11 |
| FS-UAE 8 MiB | Prefix and span | 35.52 | 16.04 | 223 / 11 |
| FS-UAE 520 MiB | Baseline | 34.88 | 14.82 | 208 / 8 |
| FS-UAE 520 MiB | Prefix | 33.88 | 14.94 | 193 / 8 |
| FS-UAE 520 MiB | Prefix and span | 33.22 | 14.68 | 192 / 8 |

In separate forward and reverse FS-UAE comparisons, the prefix change
reduced Motorola preparation by 0.38 and 0.16 seconds. Separate gated
counters measured four owner reads for 19,908 qualifying game lookups,
and 11,950 for 183,667 in the cold prefix self-build. Limiting the 1,506
self-build width checks to their candidate spans reduced row visits
from 5,240,880 to 1,506. The game made just 12 such checks before the
span change, across 51,378 encoder calls. Remembering the span added
work on every instruction. The A6000 Motorola runs in order were
78.02 (prefix), 79.04 and 79.36 (prefix and span), then 78.92 seconds
(prefix). Linking alone varied from 33.58 to 34.88 seconds. These
measurements do not establish a hardware gain for saving the span.
A future width query could retrieve the range on demand.

The original game traversed 15,766 records and encoded 8,563 instructions
per pass. The initial sizing pass requested position checks at 3,062
sites. Four sizing replays changed 1,564, 1,501, 500 and zero scalar
observations respectively, followed by strict emission. Conditional
branch and repetition activity reported no changes. The converted source
needed two passes. Changing just one short branch to automatic width in
a disposable copy added a complete third pass. Applying short-only policy
at 963 sites also added one pass. Both outputs matched. Forcing all 963
to automatic width failed at the PC-relative load on line 971, as in the
previous experiment. That synthetic case contributes no timing.

A future experiment could count projections that reject candidates solely
from immutable operand shape. Any reuse must still account for package and
state changes, mutable values, position proofs and final emission. Equal
attempt counts alone cannot prove that the selected encodings are stable.

The [separate scope exhaustion probe](../plans/native-performance-diagnosis.md)
still returned 20 at both 8 and 520 MiB on the baseline and prefix builds.
Its full 16-bit ID boundary remains unresolved. The canonical binding
probe passed with repeated and switched owners, an exact 255-byte name
and overlong qualifications.

## Native instruction widths across sizing passes, 17 December 2026

ApolloInvaders in Motorola syntax required four additional sizing passes,
each visiting 8,563 instructions. The converted source needed none.
Two experiments tested whether repeating the entire instruction selection
was necessary at every visit.

* `3eb868b8` reused 1,059 widths out of 34,252 replay visits (3.1%).
  It accepted only structural operands in fixed table and sequence rows.
* `45ad98dd` also admitted a checked, single numeric leaf and ordinary
  encoding programs restricted to their projected inputs. The same trace
  recorded 2,289 stores and 6,243 hits (18.2% of replay visits, or 12.2%
  of the 51,378 visits across all six passes). A store can replace a
  previous slot. The count does not measure distinct source lines.

The proof covers each attempted candidate, including failures. A symbol,
state guard, contextual program, branch, fixup or unproved projection
disqualifies the selection. Only a width can be reused. Normal section
and PC checks still run, and final emission always encodes from scratch.
The regression in `native_mot_operands.rs` repeats a single branch at two
addresses where the displacements require different widths.

Both prototypes used a 256 KiB direct-mapped table on the first replay
of a frozen stream. The key compares the full offset and bounded operand
length within that stream. The table cannot outlive a package switch,
the last sizing pass or the session. Growing streams, acquisition and
packages with instruction state actions are excluded. The optional Fast
RAM allocator preserves its 8 MiB reserve. On the 8 MiB shell profile
the broader diagnostic build had 5,025,136 bytes free at entry and
2,605,248 bytes of peak tracked allocations, a difference of 2,419,888
bytes before untracked costs. Both diagnostic builds recorded zero
table queries, stores or hits at 8 MiB.

Game times are assembler seconds excluding verification. Each clean run
matched the 147,704,096-byte Rust Hunk. The A6000 used the fixed AmigaCtl
self-current bundle. FS-UAE used each revision's own source and reports
cold / warm guest seconds. All cold runs rebuilt 240 objects and matched
their Rust image. All emulator warm runs reused 240.

| System | Revision | Motorola | Converted | Self-build |
|---|---|---:|---:|---:|
| A6000 | Baseline `e194900c` | 78.42 | 54.10 | 290.88 |
| FS-UAE 8 MiB | Baseline `e194900c` | 35.46 | 15.96 | 228 / 11 |
| FS-UAE 520 MiB | Baseline `e194900c` | 34.66 | 15.08 | 196 / 8 |
| A6000 | Structural | 78.24 | 54.18 | 293.04 |
| FS-UAE 8 MiB | Structural | 34.28 | 15.68 | 219 / 11 |
| FS-UAE 520 MiB | Structural | 32.72 | 14.32 | 190 / 7 |
| A6000 | Numeric inputs | 77.74 | 53.96 | 291.48 |
| FS-UAE 8 MiB | Numeric inputs | 34.52 | 15.48 | 219 / 11 |
| FS-UAE 520 MiB | Numeric inputs | 31.80 | 13.98 | 190 / 8 |

The driver's `Linked` interval includes assembly, sizing and output
writing. The `Prepared` interval excludes sizing. In two further 520 MiB
FS-UAE comparisons, the baseline and numeric-input builds finished in
33.20 and 33.16 seconds, then 32.74 and 32.58 seconds with the order
reversed. The corresponding `Linked` intervals fell by 0.14 and 0.28
seconds. The larger differences in the table include variation in work
outside the changed code. The converted source and 8 MiB builds never
used the table.

In the reverse hardware comparison the numeric-input build finished
in 77.98 seconds and the original in 79.46 seconds. Together with the
first pair, the A6000 means were 77.86 and 78.94 seconds respectively,
a 1.08-second improvement (1.4%). The two baseline times themselves
differed by 1.04 seconds. Both orders favored the broader proof, but
two pairs cannot establish the exact size of the gain. The A6000
self-build and converted game showed no clear improvement.

The broader proof remains enabled when eligible. Extending it to
instructions with mutable operands would require proving the outcome
of every rejected candidate again. Measuring which observations cause
an additional sizing round is a better next step than retaining more
encodings.

## Sizing forward branches in a consistent layout, 17 December 2026

A two-byte change to one branch cost ApolloInvaders an entire extra
sweep. When earlier instructions changed size, the assembler subtracted
the branch's new address from a forward label's old address. That made
some short branches appear out of range until the next sweep.

In `55e80fe1`, both editions retain the origin of each eligible automatic
branch alongside its previous width. During sizing they can measure a
forward label from the same layout as the label, then account for the
candidate's own width. This is a hint for an unresolved layout, never
a final displacement. Emission uses the live address. Both editions
still require convergence. The retry bound and jump substitutions
are unchanged.

The gated AmigaOS counters show how the game converged. The pass that
first discovers labels and the final emission pass are separate from
the retries in the table.

| Observation | Baseline `91d8f110` | `55e80fe1` |
|---|---:|---:|
| Checked branch bytes after discovery | 2,016 | 2,016 |
| Checked branch bytes after each retry | 1,972 → 1,964 → 1,962 → 1,962 | 1,972 → 1,962 → 1,962 |
| Scalar changes on each retry | 1,564 → 1,501 → 500 → 0 | 1,564 → 1,501 → 0 |
| Game record visits including emission | 94,596 | 78,830 |

Both memory profiles avoided one sweep of 15,766 records. At 520 MiB
that saved 6,482 instruction encodings. At 8 MiB the optional width
cache stayed off and the saving was 8,563. Retaining the origin costs
four bytes per tracked branch. Peak tracked allocation for this game
at 8 MiB stayed at 2,605,248 bytes with no live allocations at exit.
The converted game used only discovery and emission.

The new regressions in `native_mot_operands.rs` check eight successive
branches and two crossing branches at the extended short limit. Both
editions must emit `67 7f` for every branch in those examples.

These are clean release measurements in seconds. Each game used 330
assets and matched the full 147,704,096-byte Rust Hunk. AmigaCtl timed
the A6000 against its fixed self-current bundle. FS-UAE used the sources
of each revision and reports cold / warm guest seconds. Every cold run
rebuilt 240 objects and matched its Rust executable. All warm runs
reused 240 objects.

| System | Revision | Motorola | Converted | Self-build |
|---|---|---:|---:|---:|
| A6000 | `91d8f110` | 78.56 | 55.06 | 293.62 |
| FS-UAE 8 MiB | `91d8f110` | 35.00 | 16.06 | 222 / 11 |
| FS-UAE 520 MiB | `91d8f110` | 33.86 | 14.98 | 195 / 8 |
| A6000 | `55e80fe1` | 76.56 | 53.60 | 288.14 |
| FS-UAE 8 MiB | `55e80fe1` | 32.94 | 15.58 | 220 / 11 |
| FS-UAE 520 MiB | `55e80fe1` | 31.06 | 14.74 | 187 / 8 |

Repeating just the Motorola game in reverse order gave 76.94 seconds
for the candidate and 78.78 for the baseline. Across both orders the
A6000 mean fell from 78.67 to 76.75 seconds, a 1.92-second gain (2.4%).
The mean `Linked` interval, which includes sizing and output, fell from
34.42 to 32.34 seconds. Preparation increased from 36.88 to 37.04
seconds. Two pairs give limited precision. The converted source and
the self-build are controls. Their single-run differences do not
establish a gain from this change.

The remaining retries still carry real dependencies. A separate probe
kept the ordered rows aligned when two jump substitutions became
eligible. Widths settled earlier, but the next sweep still changed
1,501 scalar observations. Before attempting to remove another sweep,
trace which consumers actually need those changed values. A stable
branch width alone is insufficient to skip verification.

## Selective scalar reevaluation, 17 December 2026

At `7d9edde5` the Motorola game needed five sweeps over 15,766 records.
The three sizing retries changed 1,564, 1,501 and finally zero scalar
observations. In a separate diagnostic build we marked direct symbol
reads by ID in ExprVM and their order relative to a declaration refresh.
Both memory profiles gave the same distribution on the middle retry.

| Observation | Distinct changed IDs |
|---|---:|
| Section-bearing value already available on entry | 1,501 |
| Direct ExprVM read | 1,313 |
| Read before refresh | 1,088 |
| Read after refresh | 236 |
| Read on both sides | 11 |
| No direct read observed | 188 |

Of the 1,313 observed IDs, 1,303 were read during instruction encoding
and 525 were checked branch targets. Only 225 IDs were read exclusively
after refresh. The 188 unobserved IDs may still affect bindings, geometry
or other consumers. Reading an old value also doesn't prove that a new
value changes the instruction width. A worklist would need to track the
actual decision, all its inputs and their source order. The simpler
experiment kept the convergence checks and all five sweeps.

We measured two independent changes. `76ee492b` completed exact
single-symbol expressions directly after the VM's live-cell checks.
`6bd69eb7` instead reused the last resolved numeric read within a
single instruction selection. Each invocation started empty, including
a loop iteration using the same prepared instruction. The regression
reads two different immediate values from the same iterator.

Times in seconds. A6000 self-builds used the same fixed source bundle
for every assembler. FS-UAE rebuilt each revision's own source and
checked against its live Desktop output. All cold builds rebuilt 240
objects. The second emulator figure is a separate 240-object reuse
check. Each game run started without reused objects, read 330 assets and
matched the 147,704,096-byte reference. A6000 times end at the assembler's
`Finished` marker, before independent output verification.

| System | Revision | Motorola | Converted | Self-build |
|---|---|---:|---:|---:|
| A6000 | Baseline | 76.52 | 53.96 | 288.00 |
| FS-UAE 8 MiB | Baseline | 33.74 | 16.02 | 231 / 11 |
| FS-UAE 520 MiB | Baseline | 32.24 | 14.88 | 197 / 8 |
| A6000 | ExprVM | 76.56 | 54.06 | 289.50 |
| FS-UAE 8 MiB | ExprVM | 33.38 | 15.84 | 221 / 11 |
| FS-UAE 520 MiB | ExprVM | 35.18 | 14.38 | 192 / 8 |
| A6000 | Selection | 76.66 | 54.14 | 291.00 |
| FS-UAE 8 MiB | Selection | 33.96 | 15.90 | 221 / 11 |
| FS-UAE 520 MiB | Selection | 31.72 | 15.04 | 191 / 8 |

On the A6000 we also repeated the Motorola build in reverse order.
Each row uses the two baseline measurements surrounding that trial.
The middle baseline (76.34 seconds) belongs to both comparisons.

| Trial | Baseline runs | Trial runs | Mean saving |
|---|---|---|---:|
| ExprVM | 76.52, 76.34 | 76.56, 76.20 | 0.05 s |
| Selection | 76.34, 76.80 | 76.66, 75.58 | 0.45 s |

The selection slot served 30,512 of 65,716 eligible requests in Motorola
mode and 1,215 of 13,344 on converted source. Both Motorola memory
profiles had the same counts. With 8 MiB the separate width cache stayed
off. Peak tracked allocation was 2,605,248 bytes with zero live at exit.
The slot itself cost 16 static bytes. The mean A6000 `Linked` interval
fell from 32.49 to 31.62 seconds, while preparation rose from 36.70 to
37.03 seconds. Across both orders the 520 MiB Motorola runs averaged
31.83 seconds for both baseline and selection.

Neither trial won both full hardware game comparisons. The small mean
differences and the single slower hardware self-builds do not establish
a general benefit. We removed both shortcuts and kept the tests.
For the next layout experiment, count changes to the chosen encoding,
fixup or branch decision at the 1,088 early reads. That would give a
better bound on useful work than counting changed symbol values alone.

## Ordinary 68020 host instructions, 17 December 2026

We tested three cumulative changes in the [shared AmigaOS host code](../plans/native-68080-optimizations.md#tested-on-both-hosts).
The host profile was left at its 68020 default throughout. The growth
copy in `5c263e7a` puts two longword moves together, adding 20 bytes to
the release executable. Scheduling the scalar index earlier in
`d81c48cc` and using word DBRA for bounded symbol initialization in
`45060d12` changed no further sizes. The growth group count stays 32
bits. The new probe in `94394b38` includes a copy of 524,297 bytes.

The first sweep used `538c109a` as its baseline. All times are seconds.
Game runs reused no objects and matched the 147,704,096-byte Desktop
reference with all 330 assets. Each clean self-build rebuilt 240 objects.
The A6000 assembled a fixed bundle with each installed executable. FS-UAE
assembled each revision's own sources against a fresh Rust reference.
The second emulator time checks reuse of all 240 objects. Hardware
times end at the assembler's `Finished` marker, before output verification.

| System | Revision | Motorola | Converted | Self-build |
|---|---|---:|---:|---:|
| A6000 | Baseline | 76.36 | 53.48 | 288.20 |
| FS-UAE 8 MiB | Baseline | 33.28 | 15.62 | 220 / 11 |
| FS-UAE 520 MiB | Baseline | 32.66 | 15.02 | 196 / 8 |
| A6000 | Paired copy | 76.90 | 54.18 | 287.82 |
| FS-UAE 8 MiB | Paired copy | 32.80 | 15.52 | 224 / 11 |
| FS-UAE 520 MiB | Paired copy | 32.66 | 14.92 | 190 / 8 |
| A6000 | + Index scheduling | 77.32 | 54.24 | 287.72 |
| FS-UAE 8 MiB | + Index scheduling | 33.98 | 16.00 | 227 / 11 |
| FS-UAE 520 MiB | + Index scheduling | 32.04 | 14.76 | 193 / 8 |
| A6000 | + DBRA | 77.04 | 54.40 | 287.86 |
| FS-UAE 8 MiB | + DBRA | 32.94 | 15.50 | 213 / 11 |
| FS-UAE 520 MiB | + DBRA | 30.94 | 14.30 | 188 / 8 |

The first 8 MiB DBRA self-build failed with guest exit 20 before an
object was completed. Host sleep and wake overlapped the run. The cause
remains unknown. Two fresh runs on unchanged inputs passed at 214 / 11
and 213 / 11 seconds. The table shows the second confirmation.

We repeated the two endpoints in reverse order on the A6000. Positive
differences mean longer builds.

| Workload | Baseline | All three changes | Baseline mean | Changed mean | Difference | Relative |
|---|---|---|---:|---:|---:|---:|
| Motorola | 76.36, 76.94 | 77.04, 76.64 | 76.65 | 76.84 | +0.19 | +0.25% |
| Converted | 53.48, 54.42 | 54.40, 54.28 | 53.95 | 54.34 | +0.39 | +0.72% |
| Full self-build | 288.20, 288.14 | 287.86, 290.88 | 288.17 | 289.37 | +1.20 | +0.42% |

Each comparison changed direction. The two samples per endpoint show
no repeatable hardware gain. The shared loop removes a duplicate
provider. The schedule and bounded loop are separate commits so they
can be evaluated independently. Before changing more copy sites, measure
the bytes and time spent copying separately from allocation and free.

## Cost of growing native blocks, 18 December 2026

The [growth profiler](../architecture/native-instrumentation-framework.md#timing-native-block-growth)
in `f4ca8cf0` timed each allocation with clearing, each nonempty copy
and the release of each previously allocated block inside `memory.grow`.
These figures exclude other copies, asset reads, Hunk writes and independent
cleanup frees. The E-clock reported 709,379 Hz on the A6000. The table
shows **raw / adjusted milliseconds**. The adjustment subtracts the mean
cost of one empty timing window per call.

| A6000 workload | Allocation | Copy | Old release | Copy calls | Bytes copied |
|---|---:|---:|---:|---:|---:|
| ApolloInvaders Motorola | 89.00 / 48.45 | 20.27 / 9.04 | 18.14 / 6.21 | 663 | 2,388,302 |
| ApolloInvaders converted | 49.10 / 34.06 | 5.57 / 3.63 | 3.43 / 1.29 | 115 | 974,691 |
| Self-build | 1,559.57 / 890.78 | 490.90 / 154.04 | 583.55 / 228.73 | 19,571 | 42,448,746 |

For example, the Motorola run took 28,764 ticks for 2,394 empty windows.
The 663 copies took 14,378 ticks, including about 7,966 ticks of estimated
observer cost. Such small differences have limited precision. Even the
raw copy intervals total less than 0.03% of a clean Motorola build.
These measurements give little reason to specialize this loop for AMMX.

Each cell below shows the first clean build, the measured build and a
second clean build in seconds. Both release images matched their respective
`d0888496` baselines byte for byte. The A6000 used the same fixed input
bundle for each self-build. FS-UAE used the original export first and
the updated sources for the measured and final builds. Host activity
can affect emulator timing. Changes between the clean runs represent
variation and, for emulator self-builds, changes in source inputs.

| Host | Motorola | Converted | Self-build |
|---|---:|---:|---:|
| A6000 | 77.08 / 79.78 / 76.46 | 54.30 / 56.28 / 54.40 | 289.14 / 317.04 / 288.22 |
| FS-UAE 8 MiB | 32.76 / 32.92 / 33.14 | 15.58 / 15.66 / 15.88 | 222 / 223 / 215 |
| FS-UAE 520 MiB | 30.84 / 30.84 / 30.18 | 14.16 / 14.36 / 13.94 | 194 / 188 / 189 |

The instrumented A6000 self-build took 28.36 seconds longer than the
mean clean time. This includes the wider memory telemetry and code layout
effects. The empty control only estimates overhead inside each window.

Each game run used all 330 assets and matched the 147,704,096-byte
reference. All self-builds rebuilt 240 objects and matched Rust. Every
emulator warm check reused 240. The measured self-build copied 42,583,693
bytes on both emulator profiles. Adjusted copy time was 193 ms with
8 MiB and 192 ms with 520 MiB. Cumulative allocation requests were
262,949,304 and 199,203,584 bytes respectively. These totals count
repeated allocations over the build lifetime.

## Prepared records, capture and instruction replay, 18 December 2026

At `d4f17e57`, processing a captured line was substantially more expensive
than copying its bytes. The clean A6000 gap between Motorola and converted
ApolloInvaders was 22.66 seconds. The assembler reported 36.82 versus
23.26 seconds for preparation and 32.96 versus 27.40 seconds for linking.
Those phases do not cover the entire build.

Clean guest seconds, one run per cell, excluding hardware result hashing
and transfer, were as follows.

| Host | Motorola | Converted | Cold self-build | Warm reuse |
|---|---:|---:|---:|---:|
| A6000 | 77.14 | 54.48 | 290.62 | — |
| FS-UAE 8 MiB | 34.00 | 15.92 | 218 | 10 |
| FS-UAE 520 MiB | 30.44 | 14.02 | 191 | 10 |

A temporary diagnostic build used the bounded hotspot observer at every
call. The table shows raw inclusive E-clock seconds on the A6000. Windows
overlap. For example, replay includes restoring tokens and lowering the
line. Name binding can occur inside packed writing. The observer adds
work to parent intervals, so individual times cannot be added or treated
as achievable savings.

| Measured interval | Motorola | Converted | Self-build |
|---|---:|---:|---:|
| Empty control | 0.313 | 0.253 | 3.233 |
| Prepared line and boundary copy | 0.310 | 0.251 | 3.192 |
| Token and lexeme restoration | 0.291 | 0.287 | 3.494 |
| All paged-store copies, including assets | 2.006 | 1.911 | 9.783 |
| Initial line capture | 4.389 | 4.043 | 49.550 |
| Captured line replay | 37.124 | 27.376 | 218.607 |
| Record processing | 26.960 | 22.071 | 95.472 |
| Writer name binding | 5.188 | 1.369 | 76.679 |
| First instruction encoding | 1.315 | 1.185 | 16.750 |
| Additional sizing encodes | 3.772 | 0 | 0 |
| Final instruction encoding | 1.383 | 1.227 | 16.885 |
| Diagnostic build elapsed | 92.22 | 66.38 | 428.82 |

The Motorola publication loop copied 273,128 bytes in 18,344 calls,
about 15 bytes per call. Every column came in slightly below its matched
empty control. That is a measurement limit. The paged-store observer
covered 150,922,089 bytes in the Motorola build and includes unrelated
payloads. It cannot attribute that time to prepared records alone.

The first and final passes each encoded 8,563 instructions for either
game. The A6000 and 520 MiB Motorola runs had 25,689 additional sizing
visits. The first retry encoded all 8,563 instructions and the next two
encoded 6,482 each. The width table avoided 4,162 calls. The 8 MiB
fallback made zero table queries and encoded all 25,689 visits. The
converted game and full self-build had no sizing retries. These timings
cover encoding and exclude the rest of traversal and convergence.

A second, emulator-only trace split replay into individual calls.
At 520 MiB, `statementInvoke` took 2.616 seconds for 15,322 calls in
Motorola mode and 0.030 seconds for 15,316 converted calls. At 8 MiB
the times were 2.601 and 0.033 seconds. The Motorola path also entered
`expandRecord` 1,556 times. At 520 MiB its 4.882 inclusive seconds fell
to 0.610 after excluding measured children. Optimizing the outer loop
alone would miss most of that work.

The next useful split is the writer's `bind` callback, which ran 455,794
times in the hardware self-build. Measure template identity checks,
package lookup and scoped resolution separately. For Motorola sources,
separate ordinary statement misses from matching and expansion before
moving any work ahead of `statementRequest`. The current early return
only covers an empty definition set. Keep the module's validation and
overload rules intact.

All game builds matched the 147,704,096-byte Desktop reference with 330
assets. Each cold self-build rebuilt 240 objects and matched Rust for
its source bundle. Hardware used the fixed AmigaCtl job, while the
emulator used the same compact source export across images and memory
profiles. All four emulator warm checks reused 240 objects. Assembling
the diagnostic sources with observation disabled reproduced the ordinary
embedded executable byte for byte. No probe or production change shipped.

## Native name binding and first sizing retry, 18 December 2026

The A6000 rebuilt all 240 objects in 279.78 and 279.34 seconds with
the binding change, down from 290.34 seconds in the same session.
The two runs averaged 10.78 seconds less (3.7%). The effect was smaller
on ApolloInvaders. Motorola preparation took 36.86 seconds before the
change and 35.78 and 36.16 afterward. Linking took 32.96, 32.98 and
33.10 seconds respectively.

The native writer still binds the head and admits any stored provider.
It skips template classification when admission discards the result.
A dotted head matching a package entry still has to check whether a
template shadows it. For ordinary values the binder has already found
whether the source spelling is qualified. Only qualified values need
the second scan for a captured prefix. This adds no cache or allocation.

### Clean A6000 runs

Times are guest seconds from the assembler's Finished records, excluding
result hashing and transfer. The hardware ran the same AmigaCtl build 8
game and self-current jobs throughout.

| Trial in execution order | Motorola | Converted | Cold self-build |
|---|---:|---:|---:|
| Control, `f945dd54` | 77.14 | 54.66 | 290.34 |
| Binding, `50146e22` | 76.16 | 54.30 | 279.78 |
| Binding + validation reuse, `d4255413` | 76.36 | 54.56 | 283.32 |
| Both + early width recording, `59af64aa` | 76.58 | 54.76 | 279.60 |
| Binding + early width recording, `b33de7b0` | 76.26 | 54.38 | 279.56 |
| Binding repeated, identical executable | 76.64 | 54.58 | 279.34 |

The validation trial carried the cost of checking an immutable statement
snapshot into routing to avoid traversing it twice. It added bookkeeping
and showed no consistent gain. The width trial populated the existing
optional table after discovery first requested a sizing retry. An
instrumented 520 MiB FS-UAE run with both experiments recorded 6,242 hits
in 25,689 Motorola sizing visits, versus 4,162 hits in the preceding
profile. Discovery still had to encode every instruction and now also
paid for storing eligible widths. Neither hardware comparison showed
a net saving. Both experiments were removed. The extra regression
in `native_mot_operands.rs` checks that the two immediate values in a
loop survive sizing a forward branch.

### FS-UAE checks

Each row reports Motorola / converted / cold self-build / warm reuse
in guest seconds. Use these runs for parity and low-memory evidence.
The control timings varied substantially from the preceding profile
of the same binary, especially at 8 MiB.

| Same trial order | 520 MiB | 8 MiB |
|---|---|---|
| Control | 32.78 / 15.32 / 337 / 17 | 66.88 / 35.30 / 231 / 11 |
| Binding | 30.84 / 14.54 / 180 / 8 | 32.18 / 15.42 / 213 / 11 |
| Binding + validation reuse | 30.68 / 14.46 / 197 / 7 | 32.44 / 15.78 / 209 / 11 |
| Both + early width recording | 29.92 / 14.38 / 178 / 8 | 32.12 / 15.78 / 207 / 11 |
| Binding + early width recording | 30.16 / 14.40 / 183 / 8 | 32.32 / 15.30 / 211 / 11 |
| Binding repeated | 30.36 / 14.38 / 183 / 7 | 32.52 / 15.60 / 211 / 10 |

Both game sources matched the Desktop reference with all 330 assets
and 147,704,096 output bytes. The counter build made zero width-table
queries at 8 MiB. For each revision the emulator assembled that revision's
compact source bundle at both memory sizes. Each cold run rebuilt all
240 objects, each warm run reused all 240, and both outputs matched the
corresponding Rust image. Hardware used a fixed source bundle and its
own Rust reference, so only compare self-builds within a host.

## Statement matching and expansion, 18 December 2026

At `554eda9c`, most statement matching work in ApolloInvaders happened
before overload selection. The converted game and both full self-build
source bundles skipped full invocation preparation altogether.

| Clean release, guest seconds | Motorola | Converted | Cold self-build | Warm reuse |
|---|---:|---:|---:|---:|
| A6000 | 76.54 | 54.60 | 279.24 | — |
| FS-UAE 520 MiB | 32.00 | 14.70 | 192 | 8 |
| FS-UAE 8 MiB | 34.36 | 16.30 | 218 | 11 |

AmigaCtl build 8 ran the fixed self-current job on the A6000. FS-UAE
used a compact export of the current revision. Each cold run rebuilt all
240 objects, each warm check reused all 240, and each executable matched
its own Rust reference. Both game sources matched the 147,704,096-byte
reference with 330 assets. Clean times exclude verification and transfer.

### Finding a statement

A private build used the bounded hotspot observer at period one. These
are inclusive E-clock windows on the A6000 for the Motorola game.
Rows overlap and include timing overhead. With instrumentation the game
took 93.40 seconds, the converted build 58.98 and self-build 344.70.
Use the windows to locate work, not to predict seconds saved.

| Operation | Calls | Seconds |
|---|---:|---:|
| Prepare token views | 17,607 | 2.568 |
| Prepare and route calls | 17,607 | 7.729 |
| Look up a possible head | 10,206 | 5.389 |
| Scan definitions on an uncached route | 535 | 5.141 |
| Enumerate visible names across routing and selection | 66,811 | 2.389 |
| Select an overload | 1,904 | 0.864 |
| Pack arguments | 1,556 | 0.349 |
| Queue a statement body | 1,556 | 0.262 |

All game call counts agreed across hardware and both emulator profiles.
A second emulator pass counted outcomes at the same boundaries. Of
17,607 preparations, 7,401 yielded no syntactically eligible head. The
[route cache](../../native/motorola68000/amigaos/assembler/language/statement_call_index.i)
served 9,671 of the remaining 10,206 lookups (94.8%), including 7,804
negative hits. There were 478 insertions, 352 of them replacements, and
57 uncached bypasses. Only 37 of the 535 scans led to overload selection
(1,904 selections minus 1,867 positive hits). The other 498 found no
visible prefix. A replacement alone does not prove a later miss.

The [visibility iterator](../../native/motorola68000/amigaos/assembler/language/template_exposure.i)
published 35,248 names and returned exhaustion 31,563 times. An exhaustion
can also mean a definition has no visible spelling. It is unsafe to
treat every such return as a redundant call.

### Following generated instructions

In the second pass at 520 MiB, processing the 4,366 generated records
took 6.969 of the 8.605 seconds inside `expandRecord`. At 8 MiB the
corresponding times were 6.773 of 8.382 seconds. These windows include
ordinary templates as well as statement bodies. The 3,321 lexical
reconstructions took 1.034 seconds at 520 MiB, including 0.363 in
tokenization and 0.572 in writing the resulting record. Treat those
as separate windows. Generated records can trigger further expansion.

A third emulator pass separated the two entry paths into the shared
record processor. At 520 MiB the Motorola source entered it 14,312 times
directly and 4,366 times through expansion. The converted source entered
it 15,316 times directly. Across both paths, instruction binding took
2.949 seconds for Motorola and 1.841 for converted. Those times include
scope processing at 1.984 and 0.923 seconds respectively. Operand binding
alone differed little, at 0.489 and 0.475 seconds.

On the A6000 the self-build checked 182,304 lines for statement
definitions. The emulator checked 182,944 in the newer source bundle.
Neither entered argument preparation or selection. The converted game
also made zero full preparations. Optimizing selection alone therefore
has little reach outside the Motorola game in this set of measurements.

### Directive and statement trials, 18 December 2026

Each row adds one change to the preceding build. Times are seconds.
The A6000 columns use the assembler's own completion time, excluding
verification and transfer. The self-build used AmigaCtl build 8's
fixed source bundle and rebuilt 240 distinct objects each time.

| Build | Motorola preparation | Motorola total | Converted total | A6000 self-build |
|---|---:|---:|---:|---:|
| Control `20ee642e` | 36.18 | 76.72 | 54.60 | 279.42 |
| Reuse directive role `b3b55f84` | 35.88 | 76.44 | 54.64 | 279.04 |
| Second-chance replacement `8556c3af` | 35.82 | 76.38 | 54.66 | 278.44 |
| Skip routing after validation `9d7d6eb0` | 35.58 | 76.10 | 54.34 | 277.82 |
| Skip empty requests `ae947bcf` | 35.40 | 75.92 | 54.42 | 278.18 |

The Motorola game saved 0.80 seconds in this comparison. Preparation
accounted for 0.78 seconds. Linking moved from 33.12 to 33.10 seconds.
These are single runs in a fixed order. The converted game and self-build
did not enter full statement matching in the preceding profile. Small
changes in those timings cannot establish an effect from cache replacement
or routing. The final self-build was 0.36 seconds slower than the previous
row.

#### What changed

- [Occurrence handling](../../native/motorola68000/amigaos/assembler/prepare/frontend_occurrences.i)
  returns the classified role to the
  [frontend](../../native/motorola68000/amigaos/assembler/prepare/frontend.asm).
  Output configuration can reuse it while the record and scope are unchanged.
  Zero means ordinary. A missing classification still requires a lookup.
  Placement preview already knows the role. Metadata authority and lexical
  borrowing still run at the original boundary.
- The [route table](../../native/motorola68000/amigaos/assembler/language/statement_call_index.i)
  still has 32 sets of four entries. One byte of the existing counter word
  holds use bits and the other advances the cursor. A complete key hit
  with sufficient budget marks its way. Replacement clears and skips
  each marked way once. An insertion alone earns no protection.
- [Statement execution](../../native/motorola68000/amigaos/assembler/language/statement_execution.asm)
  checks the complete prepared line before skipping routing when the first
  token is neither a name nor a register. The validated package pays one
  step per type row during routing. A token count plus the packed literal
  byte count bounds the remaining validation cost. If the bound cannot
  exclude exhaustion, execution takes the full path.
- [Invocation setup](../../native/motorola68000/amigaos/assembler/language/statement_frontend.i)
  returns immediately for a writer line with zero tokens. It leaves
  definition and body capture to their existing handlers. Label rules
  remain with the package policy.

Separate FS-UAE counter runs at both memory sizes gave identical counts
for the Motorola game. Second chances raised positive hits from 1,867
to 1,871 and negative hits from 7,804 to 7,834. The full visibility key
still includes the definition and import counts, module, owner, base,
policy and exact head. Replacements dropped from 352 to 318, full scans
from 535 to 501 and exposure calls from 66,811 to 62,478. The 57 bypasses
remained. This is a work reduction at fixed capacity. The 0.06-second
hardware difference alone is inconclusive.

Of 7,401 calls without a usable head, 3,981 had no tokens and 2,203
started with a non-name token. The remaining 1,217 involved labels.
The final build prepared 13,626 lines and routed 11,423, down from
17,607 each. All trials reached the same 10,206 head lookups and 1,904
selections. The converted game made zero full preparations throughout.

#### Emulator checks

Each cell gives the Motorola game, converted game, cold self-build and
warm self-build in seconds. Some runs overlapped host compilation.
Use these results primarily to check correctness and memory limits.

| Build | FS-UAE 520 MiB | FS-UAE 8 MiB |
|---|---|---|
| Control | 32.30 / 15.04 / 197 / 8 | 34.42 / 16.22 / 223 / 11 |
| Reuse directive role | 30.34 / 14.64 / 185 / 8 | 32.48 / 15.84 / 215 / 11 |
| Second-chance replacement | 30.10 / 14.50 / 184 / 8 | 32.56 / 15.70 / 216 / 11 |
| Skip routing after validation | 30.36 / 14.32 / 183 / 7 | 31.88 / 15.58 / 215 / 11 |
| Skip empty requests | 30.02 / 14.72 / 184 / 7 | 32.04 / 15.62 / 214 / 11 |

All game builds used 330 assets and matched the 147,704,096-byte
Desktop reference by BLAKE2s on hardware and byte comparison in FS-UAE.
Each emulator revision assembled its own compact sources at both memory
sizes. Cold runs rebuilt all 240 objects and warm runs reused all 240.
Both results matched the corresponding Rust executable exactly. Tests
in [native_statement_calls.rs](../../crates/opforge-asm/src/tests/native_statement_calls.rs)
exercise collisions after all ways have been reused, labels after
directives and a failing directive following a valid call.

## ApolloInvaders Hunk output, 18 December 2026

The A6000 reported 33.08 seconds for `Linked` on a clean Motorola game
build at `b514a5ff`. The [driver](../../native/motorola68000/amigaos/assembler/driver.asm)
starts this interval before assembly and ends it after artifact output.
The game does not call the archive linker. The first detailed diagnostic
increased this interval to 40.42 seconds. We repeated it with the
inner-loop observers removed, retaining the existing gated E-clock
observer around phase boundaries and DOS calls. With instrumentation
disabled the diagnostic sources reproduced the baseline binary.

### A6000 time breakdown

Seconds from the lighter baseline diagnostic. The first three rows
partition the measured interval, within rounding. The last three
rows identify work inside assembly or before the interval.

| Operation | Motorola | Converted |
|---|---:|---:|
| Assembly including sizing and emission | 9.951 | 4.497 |
| DOS writes | 22.778 | 22.568 |
| Remaining artifact output including generation and copying | 1.028 | 1.013 |
| **Reported Linked** | **33.76** | **28.08** |
| Within assembly, finishing layout | 4.945 | 0.012 |
| Within assembly, final emission | 3.285 | 2.943 |
| Earlier DOS reads of binary inputs | 12.710 | 12.667 |

The remaining output row subtracts time in DOS writes from artifact
output. An empty observer pair repeated once per write took 0.072 seconds.
Nested assembly counters also include a small compatibility module in
the Motorola case. The detailed diagnostic counted 4,508 writes of
147,704,096 bytes in total, 0.004 seconds collecting relocations and
0.001 seconds closing the output. The same probe measured just 0.070
seconds for the 37 writes of the final A6000 self-build executable.

### Larger writes with spare Fast RAM

[The output owner](../../native/motorola68000/amigaos/assembler/output/artifact_backing.i)
tries 128 KiB for consecutive output plus 4 KiB scratch after allowing
for the payload and 8 MiB reserve. Only the write batch grows. The
storage pages stay at 32 KiB. Smaller allocations and the 4 KiB disk
path remain available. FS-UAE counters showed 4,508 to 1,127 DOS writes
at 520 MiB and 36,322 both times at 8 MiB. The
[boundary tests](../../crates/opforge-asm/src/tests/native_hunk_unit.rs)
cover a full final batch and a final longword after nine batches.

Clean release measurements in seconds, one sample per cell. The A6000
time excludes subsequent hashing. The board used the same fixed 240-object
self-build sources. FS-UAE assembled each revision's own source. Cold
builds rebuilt all objects and emulator warm builds reused all 240.
The games used 330 assets and matched Rust by BLAKE2s on hardware
and direct comparison in FS-UAE. Self-builds matched their respective
Rust executables byte for byte.

| Machine | Build | Motorola | Converted | Cold self | Warm self |
|---|---|---:|---:|---:|---:|
| A6000 | Baseline | 75.84 | 54.66 | 278.08 | — |
| A6000 | `a065422b` | 74.92 | 53.84 | 278.50 | — |
| FS-UAE 520 MiB | Baseline | 30.96 | 14.44 | 191 | 8 |
| FS-UAE 520 MiB | `a065422b` | 31.02 | 14.76 | 186 | 8 |
| FS-UAE 8 MiB | Baseline | 33.60 | 16.14 | 206 | 11 |
| FS-UAE 8 MiB | `a065422b` | 33.26 | 16.10 | 217 | 11 |

On hardware `Linked` went from 33.08 to 32.36 seconds in Motorola
mode and from 27.74 to 27.04 after conversion. The two samples agree
on a modest saving. Self-build output is too small to expect the
same benefit. Emulator timings depend on host load. In reverse
order at 8 MiB the candidate took 217 seconds cold and the baseline
216 seconds. Both warm builds took 11 seconds. The initial 11-second
cold difference did not repeat.

The largest remaining CPU difference is layout convergence. A useful
next measurement would count which changed symbol values actually affect
a width, a conditional or section geometry on each retry. Retain the
existing convergence checks until all dependencies are accounted for.
The common output path has about one second outside DOS writes. Any
larger gain there would need faster I/O or overlap with assembly.

## Which value changes affect layout, 18 December 2026

We measured the release at `bc501269` with clean inputs. Numbers are
seconds inside opForge. The hardware ran the fixed AmigaCtl self-build
sources, and FS-UAE built the current compact sources. Each cold build
rebuilt all 240 objects and matched its Rust executable. Warm emulator
builds reused all 240. Both game forms matched the same 147,704,096-byte
Rust Hunk, by BLAKE2s on hardware and byte comparison in the emulator.

| System | Motorola | Converted | Cold self | Warm self |
|---|---:|---:|---:|---:|
| A6000 | 75.34 | 53.86 | 278.68 | — |
| FS-UAE 520 MiB | 30.76 | 14.16 | 194 | 8 |
| FS-UAE 8 MiB | 33.54 | 16.12 | 223 | 11 |

### Comparing decisions across passes

A separate gated diagnostic compared instruction widths by ordered
occurrence and prepared record offset, including hits in the width cache.
Disabling it reproduced the release executable. The A6000 and both
FS-UAE memory profiles agreed on the counts below for the Motorola game.
Each pass visited 15,766 records including 8,563 instructions. The
compatibility module ran separately. The table excludes data and
padding bytes. Discovery has no previous observations to compare.

| Pass | Changed instruction widths | Total instruction bytes | Changed scalar IDs |
|---|---:|---:|---:|
| 1. Discovery | — | 34,946 | — |
| 2. First retry | 371 | 35,570 | 1,564 |
| 3. Second retry | 18 | 35,578 | 1,501 |
| 4. Verification | 0 | 35,578 | 0 |
| 5. Strict emission | 0 | 35,578 | 0 |

All 18 width changes on pass 3 involved forward reads of 16 distinct
labels that had changed on pass 2. The detailed operand values came
from an additional FS-UAE diagnostic at both memory sizes.

- Nine branches referenced eight labels. Two grew from two to four
  bytes and seven shrank from four to two. The comparison accounted
  for the previous origin used by the forward-branch sizing rule.
- Nine other instructions referenced eight labels. Each grew from four
  to six bytes. The target values increased by 624 bytes while the
  instruction addresses moved by zero to 16 bytes. All nine signed
  PC-relative displacements crossed 32,767. For example, the first
  grew from 32,596 to 33,220.

These two effects moved the instruction total by just eight bytes.
A total can hide offsetting changes. Checking only branch widths
would also have missed half the changes.

The 1,501 IDs that changed **at the end of pass 3** were consequences
of the new layout. Of those, 1,313 had direct expression reads, 1,088
before the corresponding declaration was refreshed. Ten of those early
reads supplied fixed-width longwords. Their contents still needed the
final addresses. Pass 4 read the updated values and found no further
width changes, scalar changes or conditional and repeat changes.
This says nothing about the safety of ignoring unobserved dependencies.

The A6000 and 520 MiB runs reused 2,081 instruction widths on each of
passes 3 and 4. The 8 MiB run used no width cache. All three reached
the same decisions. The converted game and the full self-build had no
extra sizing passes, so reducing retries cannot speed up those controls.

### Why the verification pass remains

The [overlapping forward spans regression](../../crates/opforge-asm/src/tests/native_mot_operands.rs)
at `06b83c1d` needs a fourth sizing pass. Three branches shorten in
reverse order as each brings its predecessor into range. Instruction
bytes total 16, 14, 12, 10 and 10 before strict emission. Both emulator
profiles reproduced that sequence and the hand-derived 518-byte output.

The next experiment should count how many decisions can be rechecked
cheaply at the end of sizing. Start with exact same-section references.
Use the completed target and origin, the candidate's own width adjustment,
range limits, reserved displacements and every higher-priority alternative.
Keep these rules in the existing package and encoding machinery. Any
unproven selection, control change, placement change or unsupported
dependency still needs the full replay. Preserve strict final emission.

## Desktop Rust assembly on Apple silicon

These 23 December 2026 measurements compare `bcd8318be4546fe4ab6bb5a0ba2b09cf78e62ac3`
with `9bf4f2af289b25e4123310dab29c42d22680a49f` on an Apple M4 Max using
Rust 1.100.1, the locked workspace release profile and fresh CLI processes.
Both revisions ran with `--no-env`. Fixture creation, conversion, compilation
and result checks were outside the timed interval. Assembly includes source
loading, preprocessing and file output. Each workload had one
excluded warmup per executable. Serial order rotated and reversed for
8 measured rounds, with 5 for the self-build.

Elapsed time is median ± median absolute deviation. The reduction is the
median of the paired fractional reductions, with wins in parentheses.
CPU is median child user plus system time. Memory is median peak process
RSS in MiB on macOS. These figures describe this machine and input set.

### Desktop with the bundled package

| Input | Before ms | After ms | Paired reduction | Before CPU ms | After CPU ms | Before MiB | After MiB | vasm CPU ms |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| One NOP | 105.30 ± 0.74 | 69.04 ± 1.67 | +35.3% (8/8) | 93.30 | 54.07 | 41.09 | 36.11 | 1.74 |
| 8,192 instructions | 297.88 ± 0.86 | 201.32 ± 0.80 | +32.6% (8/8) | 285.40 | 189.00 | 67.21 | 49.55 | 13.14 |
| 65,536 lines | 1012.98 ± 4.44 | 668.88 ± 2.52 | +34.0% (8/8) | 998.92 | 655.61 | 333.20 | 151.18 | 40.38 |
| Motorola | 1949.83 ± 8.93 | 1452.15 ± 1.61 | +25.4% (8/8) | 1938.98 | 1440.54 | 852.12 | 653.30 | 63.09 |
| Converted | 582.69 ± 2.36 | 428.79 ± 0.68 | +26.5% (8/8) | 570.30 | 416.54 | 674.91 | 497.89 | 62.53 |
| Self-build | 20956.45 ± 16.59 | 13702.12 ± 4.80 | +34.7% (5/5) | 20944.18 | 13690.91 | 804.38 | 544.12 | — |
| 32 MiB raw binary | 517.79 ± 5.06 | 193.62 ± 5.16 | +63.2% (8/8) | 494.14 | 148.64 | 632.62 | 76.43 | 6.49 |
| 64 MiB Hunk includes | 796.45 ± 1.26 | 269.70 ± 4.29 | +66.3% (8/8) | 775.70 | 203.73 | 1273.70 | 172.00 | — |

Both game rows compare against vasm assembling the original Motorola input.
The converted row excludes conversion. opForge produced the same
147,704,096-byte file in both forms. The vasm comparison checks all 26
loadable hunks and 1,732 relocations because the containers differ.
The self-build assembles 421 native input files with the Rust assembler.
It measures host assembly time only.

### VM-only with the combined external package

| Input | Before ms | After ms | Paired reduction | Before CPU ms | After CPU ms | Before MiB | After MiB |
| --- | --- | --- | --- | --- | --- | --- | --- |
| 8,192 instructions | 224.21 ± 1.11 | 160.40 ± 0.75 | +28.4% (8/8) | 212.52 | 147.96 | 60.45 | 37.60 |
| 65,536 lines | 925.38 ± 2.00 | 617.67 ± 3.31 | +33.3% (8/8) | 911.87 | 603.88 | 317.27 | 140.62 |
| Converted | 511.35 ± 0.84 | 385.92 ± 1.20 | +24.5% (8/8) | 499.84 | 370.98 | 667.48 | 493.13 |
| Self-build | 20807.25 ± 83.84 | 13394.53 ± 12.38 | +35.7% (5/5) | 20795.44 | 13386.34 | 878.02 | 530.62 |
| 32 MiB raw binary | 458.86 ± 12.92 | 152.44 ± 4.75 | +67.3% (8/8) | 430.91 | 111.65 | 614.88 | 60.52 |
| 64 MiB Hunk includes | 728.89 ± 2.01 | 245.08 ± 7.32 | +66.8% (8/8) | 708.47 | 168.06 | 1256.08 | 156.81 |

Both revisions consumed the same 533,724-byte package. This build already
rejects the original Motorola game source at line 59 with `asm402`.
The failure check compares the exit status and diagnostics separately.

### What changed

The [Desktop VM path guide](../opforge-assembler-vm-path-guide-v0_1.md)
traces the relevant responsibilities. Package construction uses borrowed
keys and one compact selector decoder. Expression settings are resolved
once per operation. The relocation proof can avoid a whole-expression
classification when no target is possible. Selector projections still
evaluate operands in order, even when a later operand rejects a candidate.

Immutable parse results, statement definitions and source locations can
be shared. Line-local traces, loop values, address and pass state remain
specific to the current execution. The flat image groups consecutive writes
and scans records in blocks. Raw output applies them directly to its fill
buffer. The Hunk emitter borrows initialized sections while the linker owns
modified bytes. The public `HunkSegmentInput` and `HunkOutputInput` names
are concrete aliases for the owned forms with the same fields.

The package format, CPU rules, native 68020 sources and layout convergence
checks are unchanged. These results make no performance claim for AmigaOS.

## Desktop Rust package preparation and assembly costs

This second series starts at `92e50dc2` and ends at `8aeb19e5`.
The previous section ends with the implementation used for this baseline.
The baseline was measured again alongside the new builds on Apple M4 Max
with rustc 1.100.1 (20ddd0171 2026-11-25). Compare the paired runs here when
estimating the effect of this series.

The measurements use fresh processes and locked release builds with
one warmup, eight measured rounds per input and five for the self-build.
The order rotates between rounds. Each cell gives the median and median
absolute deviation. Elapsed and CPU times are in milliseconds. CPU sums
child user and system time. Memory is the process peak resident size in
MiB. Paired elapsed reductions are medians of the fractional change for
each round. Parentheses show how often the new build was faster.

### Bundled Desktop

| Input | Elapsed before | Elapsed after | Reduction | CPU before | CPU after | MiB before | MiB after | vasm elapsed | vasm CPU |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| One NOP | 65.64 ± 0.83 | 26.38 ± 0.53 | +59.5% (8/8) | 51.77 ± 0.49 | 12.94 ± 0.09 | 35.88 ± 0.48 | 20.44 ± 0.03 | 2.85 ± 0.02 | 1.63 ± 0.04 |
| 6502 | 73.01 ± 0.26 | 30.33 ± 0.49 | +58.4% (8/8) | 61.58 ± 0.21 | 19.71 ± 0.11 | 36.48 ± 0.31 | 21.64 ± 0.05 | — | — |
| Z80 | 74.94 ± 0.23 | 32.44 ± 0.54 | +56.6% (8/8) | 63.50 ± 0.29 | 21.51 ± 0.07 | 36.82 ± 0.12 | 22.27 ± 0.04 | — | — |
| 68000 | 74.83 ± 0.34 | 32.26 ± 0.16 | +56.9% (8/8) | 63.66 ± 0.33 | 20.72 ± 0.05 | 36.63 ± 0.09 | 21.72 ± 0.02 | 3.74 ± 0.06 | 2.54 ± 0.04 |
| 65,536 lines | 661.14 ± 3.59 | 446.57 ± 2.71 | +32.6% (8/8) | 647.93 ± 4.16 | 433.46 ± 2.45 | 150.55 ± 0.91 | 86.31 ± 0.04 | 40.70 ± 0.15 | 39.19 ± 0.17 |
| 8,192 instructions | 198.37 ± 0.88 | 118.18 ± 1.20 | +40.1% (8/8) | 185.91 ± 1.21 | 106.69 ± 0.44 | 49.70 ± 0.20 | 29.45 ± 0.10 | 13.92 ± 0.11 | 12.68 ± 0.16 |
| Scoped symbols | 133.17 ± 0.75 | 71.34 ± 0.17 | +46.5% (8/8) | 121.75 ± 0.66 | 60.23 ± 0.16 | 41.63 ± 0.12 | 25.41 ± 0.02 | — | — |
| Imported operands | 228.29 ± 1.82 | 115.77 ± 1.00 | +49.5% (8/8) | 221.06 ± 1.44 | 109.01 ± 0.66 | 40.15 ± 0.20 | 24.30 ± 0.03 | — | — |
| Statement expansion | 76.66 ± 0.13 | 34.08 ± 0.45 | +55.7% (8/8) | 65.22 ± 0.16 | 22.63 ± 0.14 | 36.65 ± 0.07 | 21.45 ± 0.02 | — | — |
| Converted | 425.95 ± 1.73 | 299.23 ± 1.41 | +29.8% (8/8) | 413.97 ± 1.49 | 286.44 ± 1.34 | 497.52 ± 0.45 | 384.41 ± 0.05 | 67.55 ± 0.45 | 61.84 ± 0.44 |
| Motorola | 1426.59 ± 4.36 | 1062.02 ± 2.21 | +25.5% (8/8) | 1413.79 ± 2.51 | 1049.51 ± 2.87 | 653.04 ± 5.30 | 386.14 ± 0.38 | 68.96 ± 0.87 | 63.34 ± 0.99 |
| Self-build | 13384.73 ± 40.41 | 9193.83 ± 10.21 | +31.3% (5/5) | 13374.42 ± 41.85 | 9185.35 ± 7.67 | 546.70 ± 0.56 | 434.84 ± 5.20 | — | — |
| 32 MiB raw binary | 186.87 ± 1.50 | 48.58 ± 0.36 | +74.2% (8/8) | 144.71 ± 0.58 | 26.46 ± 0.15 | 75.91 ± 0.07 | 60.57 ± 0.06 | 8.68 ± 0.05 | 6.40 ± 0.08 |
| 64 MiB Hunk includes | 277.63 ± 5.01 | 72.33 ± 2.31 | +75.1% (8/8) | 201.36 ± 1.08 | 41.02 ± 0.25 | 172.25 ± 0.28 | 156.81 ± 0.02 | — | — |
| 2,561 relocations | 137.38 ± 0.45 | 74.45 ± 0.77 | +45.5% (8/8) | 129.77 ± 0.28 | 67.82 ± 0.44 | 38.55 ± 0.11 | 23.35 ± 0.12 | — | — |
| HEX and S-record | 78.26 ± 1.67 | 36.41 ± 0.91 | +53.1% (8/8) | 56.71 ± 0.63 | 16.59 ± 0.12 | 36.43 ± 0.03 | 21.66 ± 0.05 | 28.01 ± 0.61 | 25.20 ± 0.61 |

### VM-only with a combined package file

| Input | Elapsed before | Elapsed after | Reduction | CPU before | CPU after | MiB before | MiB after |
| --- | --- | --- | --- | --- | --- | --- | --- |
| One NOP | 30.34 ± 0.56 | 25.81 ± 1.39 | +16.3% (8/8) | 16.99 ± 0.19 | 12.86 ± 0.49 | 20.48 ± 0.02 | 20.43 ± 0.12 |
| 6502 | 36.47 ± 0.60 | 30.42 ± 0.48 | +16.7% (8/8) | 25.92 ± 0.14 | 19.23 ± 0.08 | 22.25 ± 0.07 | 21.87 ± 0.06 |
| Z80 | 38.28 ± 0.07 | 31.30 ± 0.53 | +17.4% (8/8) | 26.91 ± 0.11 | 20.40 ± 0.10 | 22.33 ± 0.04 | 22.04 ± 0.04 |
| 65,536 lines | 603.54 ± 1.05 | 434.79 ± 1.95 | +28.0% (8/8) | 590.01 ± 1.29 | 422.19 ± 2.04 | 140.36 ± 0.20 | 86.34 ± 0.27 |
| 8,192 instructions | 156.89 ± 0.36 | 118.00 ± 1.18 | +24.8% (8/8) | 145.20 ± 0.74 | 105.58 ± 0.43 | 37.62 ± 0.05 | 29.58 ± 0.36 |
| Scoped symbols | 96.83 ± 0.52 | 71.19 ± 0.15 | +26.6% (8/8) | 85.42 ± 0.31 | 60.25 ± 0.09 | 27.41 ± 0.09 | 25.03 ± 0.07 |
| Imported operands | 189.64 ± 1.00 | 112.35 ± 0.64 | +40.6% (8/8) | 182.75 ± 1.26 | 105.42 ± 0.74 | 26.23 ± 0.10 | 24.35 ± 0.08 |
| Converted | 385.03 ± 1.14 | 299.45 ± 1.78 | +22.3% (8/8) | 370.59 ± 1.88 | 285.63 ± 1.25 | 492.75 ± 0.61 | 384.10 ± 0.23 |
| Self-build | 13149.35 ± 19.58 | 9080.79 ± 5.27 | +31.0% (5/5) | 13139.07 ± 19.99 | 9069.77 ± 4.19 | 531.20 ± 3.23 | 421.31 ± 6.55 |
| 32 MiB raw binary | 150.65 ± 3.61 | 49.03 ± 1.10 | +67.8% (8/8) | 108.00 ± 0.58 | 26.66 ± 0.12 | 60.47 ± 0.03 | 60.58 ± 0.08 |
| 64 MiB Hunk includes | 236.72 ± 4.15 | 70.51 ± 2.81 | +70.1% (8/8) | 165.92 ± 1.62 | 41.20 ± 0.30 | 156.73 ± 0.07 | 156.79 ± 0.07 |

The original and converted ApolloInvaders builds emit the same
147,704,096-byte opForge file. Both vasm comparisons use the original.
The comparison covers 26 loadable hunks and 1,732 relocations. Conversion
time is excluded. The paired HEX and S-record comparison sums two vasm
processes. A dash means that the input lacks a comparable vasm run.
VM-only still reports `asm402` at line 59 on the original. This failure
is a separate diagnostic check. The earlier figure near 370 ms measured
**CPU time** on the converted source using VM-only with the external file.

### What the measurements cover

[Desktop execution](../opforge-assembler-vm-path-guide-v0_1.md) uses the
same package definitions and VM execution contracts. The normal Desktop
build prepares its full bundled package ahead of time. Custom registries
and external packages keep their own selection and validation rules.
The AmigaOS binary source package contains a narrower representation of
the rules. Desktop still needs the complete portable descriptions.

The original game requests five layout retries. The last two size changes
each shorten a single instruction by two bytes. Each moves thousands of
following addresses. The final unchanged pass still verifies convergence.
The engine counts section lengths during discarded layouts and reserves
the corresponding storage for emission. Large image writes use one index
entry and a contiguous byte range in the temporary file.

The self-build measures Rust assembling the 421 AmigaOS source files.
The host checks compare the source tree, 20 generated support files and
the assembled outputs. No AmigaOS execution times are inferred from them.
The independent opt-in vasm fixture tests retain the baseline discrepancies
in 11 of 65 fixtures across three suites.

### First two Desktop optimization passes

A separate comparison reran all three bundled releases in rotation,
with five measured rounds per input and four for the self-build. These
are elapsed milliseconds. The reduction compares the last release to
the first. The last column gives the share of the original time gap to
vasm closed by the two passes, calculated per round. It divides the
opForge time saved by the difference between the original opForge
time and vasm time. As above, the table shows medians and median
absolute deviations.

| Input | `bcd8318b` | `92e50dc2` | `8aeb19e5` | Reduction | vasm | Gap closed |
| --- | --- | --- | --- | --- | --- | --- |
| Converted | 579.27 ± 3.29 | 428.17 ± 1.33 | 301.52 ± 0.42 | +47.9% (5/5) | 69.81 ± 0.09 | 54.50 ± 0.41% |
| Motorola | 1917.41 ± 7.83 | 1427.28 ± 5.15 | 1058.94 ± 1.36 | +44.4% (5/5) | 69.69 ± 0.43 | 46.13 ± 0.19% |
| Self-build | 20441.45 ± 83.48 | 13290.18 ± 39.25 | 9075.14 ± 51.59 | +55.7% (4/4) | — | — |
| 8,192 instructions | 302.86 ± 2.49 | 199.92 ± 0.66 | 121.62 ± 0.63 | +59.6% (5/5) | 14.53 ± 0.18 | 62.71 ± 0.38% |
| 32 MiB raw binary | 525.67 ± 2.70 | 193.90 ± 2.87 | 52.17 ± 2.38 | +90.3% (5/5) | 9.14 ± 0.13 | 91.82 ± 0.37% |
| 64 MiB Hunk includes | 812.51 ± 0.96 | 281.13 ± 10.82 | 78.30 ± 4.43 | +90.4% (5/5) | — | — |

From the middle revision to the last, the bundled executables grew by
about 516 KiB for Desktop and 532 KiB for VM-only. In the longer second
series the median peak resident size fell in all 27 Desktop workloads.
In VM-only, six of 26 successful workloads used between 0.02 and 0.16 MiB
more resident memory. Both games and the self-build used less memory
in every configuration that assembled them successfully.

## Desktop Rust selector and symbol lookup costs

This measurement series starts at `521e44c4` and ends at `de40b306`.
The starting executable in the same checkout matches the preceding
series byte for byte. All runs used the Apple M4 Max and rustc 1.100.1.
The [execution guide](../opforge-assembler-vm-path-guide-v0_1.md)
describes the scope of the lookup table and the lifetime of a selector
plan. Each attempted row can retain its decoded, immutable fields.
Bindings, value programs, instruction encoders and fixups still consult
the current assembly.

All releases used the same locked dependencies, package and inputs.
Three builds rotated through one warmup and eight measured rounds per
input, with five for the self-build. The tables compare the starting
and final builds. The third build contained only the lookup changes.
Each timed assembly had to match its expected exit status, output files
and diagnostic streams. Elapsed and CPU time are in ms.
CPU is user plus system time. Memory is the peak resident size in MiB.
Cells show the median ± median absolute deviation. The reduction is
the median of the relative elapsed reductions within each round.
Parentheses count rounds in which the new build was faster.

### Desktop using the bundled package

| Input | Start ms | End ms | Reduction | CPU ms | Peak MiB | vasm ms |
| --- | --- | --- | --- | --- | --- | --- |
| One NOP | 27.49 ± 0.33 | 28.12 ± 0.12 | -2.5% (2/8) | 13.72 ± 0.05 → 14.04 ± 0.15 | 20.45 ± 0.05 → 20.98 ± 0.07 | 3.15 ± 0.08 |
| 6502 | 32.19 ± 0.09 | 32.16 ± 0.10 | -0.1% (2/8) | 22.45 ± 0.09 → 22.29 ± 0.13 | 21.74 ± 0.02 → 22.34 ± 0.06 | — |
| Z80 | 34.34 ± 0.28 | 38.55 ± 3.40 | -12.8% (0/8) | 24.68 ± 0.11 → 24.78 ± 0.20 | 22.24 ± 0.04 → 22.77 ± 0.10 | — |
| 68000 | 34.35 ± 0.81 | 33.46 ± 0.80 | +1.1% (4/8) | 23.44 ± 0.17 → 23.22 ± 0.24 | 21.88 ± 0.05 → 22.45 ± 0.01 | 4.23 ± 0.10 |
| 8,192 lines | 77.89 ± 0.94 | 79.10 ± 1.18 | -1.2% (2/8) | 66.39 ± 0.81 → 66.57 ± 1.05 | 30.51 ± 0.09 → 30.55 ± 0.03 | 8.00 ± 0.06 |
| 8,192 instructions | 122.12 ± 0.65 | 115.44 ± 0.58 | +5.5% (8/8) | 109.23 ± 0.13 → 103.04 ± 0.33 | 29.71 ± 0.07 → 29.84 ± 0.09 | 14.53 ± 0.09 |
| Scoped symbols | 75.24 ± 0.10 | 70.33 ± 0.60 | +6.9% (7/8) | 64.63 ± 0.22 → 59.51 ± 0.60 | 25.53 ± 0.05 → 25.41 ± 0.05 | — |
| Imported operands | 116.75 ± 1.17 | 92.98 ± 0.22 | +20.5% (8/8) | 109.71 ± 0.96 → 85.52 ± 0.28 | 24.62 ± 0.03 → 24.29 ± 0.06 | — |
| 2,561 relocations | 79.30 ± 0.04 | 69.28 ± 0.36 | +12.6% (8/8) | 72.68 ± 0.24 → 63.02 ± 0.41 | 23.45 ± 0.09 → 23.82 ± 0.02 | — |
| Converted | 308.87 ± 3.33 | 279.37 ± 3.39 | +9.3% (8/8) | 288.43 ± 2.89 → 260.18 ± 2.52 | 385.29 ± 0.20 → 386.86 ± 0.37 | 72.15 ± 1.12 |
| Motorola | 1067.81 ± 5.65 | 959.09 ± 2.11 | +10.2% (8/8) | 1048.46 ± 3.81 → 941.22 ± 3.74 | 384.80 ± 0.11 → 388.57 ± 0.44 | 70.24 ± 0.21 |
| Self-build | 9432.35 ± 7.48 | 7388.99 ± 37.61 | +21.6% (5/5) | 9422.95 ± 4.44 → 7384.76 ± 42.23 | 431.02 ± 3.23 → 433.97 ± 8.55 | — |

### VM-only using the combined package

| Input | Start ms | End ms | Reduction | CPU ms | Peak MiB | vasm ms |
| --- | --- | --- | --- | --- | --- | --- |
| One NOP | 28.03 ± 0.10 | 28.12 ± 0.74 | -2.6% (2/8) | 13.88 ± 0.16 → 13.84 ± 0.12 | 20.36 ± 0.02 → 20.35 ± 0.05 | 3.15 ± 0.08 |
| 6502 | 32.15 ± 0.87 | 31.89 ± 0.72 | -1.6% (3/8) | 21.78 ± 0.06 → 21.72 ± 0.19 | 21.73 ± 0.05 → 21.89 ± 0.03 | — |
| Z80 | 33.28 ± 0.35 | 33.01 ± 0.23 | +1.8% (6/8) | 23.43 ± 0.20 → 23.32 ± 0.28 | 21.89 ± 0.03 → 21.96 ± 0.07 | — |
| 68000 | 34.24 ± 0.96 | 33.70 ± 0.54 | +2.1% (5/8) | 23.58 ± 0.08 → 23.03 ± 0.31 | 21.81 ± 0.05 → 21.89 ± 0.02 | 4.23 ± 0.10 |
| 8,192 lines | 78.69 ± 1.56 | 76.66 ± 0.74 | +1.9% (7/8) | 65.92 ± 1.08 → 65.41 ± 0.61 | 29.30 ± 0.09 → 29.79 ± 0.09 | 8.00 ± 0.06 |
| 8,192 instructions | 121.02 ± 0.19 | 114.03 ± 0.35 | +5.7% (8/8) | 108.31 ± 0.15 → 101.60 ± 0.51 | 29.16 ± 0.03 → 29.00 ± 0.11 | 14.53 ± 0.09 |
| Scoped symbols | 75.68 ± 0.80 | 70.38 ± 0.51 | +6.6% (7/8) | 64.91 ± 0.32 → 59.39 ± 0.32 | 25.06 ± 0.12 → 24.82 ± 0.03 | — |
| Imported operands | 115.49 ± 1.17 | 92.24 ± 0.54 | +20.3% (8/8) | 108.11 ± 1.26 → 84.76 ± 0.04 | 24.39 ± 0.07 → 24.03 ± 0.06 | — |
| 2,561 relocations | 78.65 ± 0.71 | 69.35 ± 0.91 | +12.0% (8/8) | 72.48 ± 0.42 → 62.64 ± 0.48 | 23.44 ± 0.04 → 23.05 ± 0.11 | — |
| Converted | 306.46 ± 3.99 | 278.49 ± 4.05 | +9.3% (8/8) | 287.51 ± 4.33 → 257.80 ± 2.96 | 384.69 ± 0.09 → 385.74 ± 0.31 | 72.15 ± 1.12 |
| Self-build | 9297.52 ± 32.65 | 7297.60 ± 31.14 | +21.9% (5/5) | 9290.12 ± 30.64 → 7288.43 ± 31.24 | 433.61 ± 2.56 → 445.81 ± 4.25 | — |

For both ApolloInvaders inputs, vasm assembled the original Motorola
source. Source conversion took place before timing. The opForge Hunk
files match the baseline exactly. The comparison with vasm covers 26
loadable hunks and 1,732 relocations. VM-only still rejects
the original source at line 59 with `asm402`. Its diagnostic streams and
exit status match the starting build in both package configurations.

Both executables grew by about 16.2 KiB. All 742 CLI comparisons
matched. Instrumented builds verified 65,681,423 symbol and module
positions against the ordinary indexes. All 1,122,232 lines of layout
traces and all 15 VM work snapshots matched. Host exports matched for
all 421 source files, 20 support packages and the two executables.
These measurements cover Rust assembling the AmigaOS sources. No
emulator or physical A6000 timings are included.

### Short inputs and memory

A follow-up reversed the rotation for 18 additional rounds. On Desktop
the median paired Z80 difference changed from 4.38 ms slower to 0.08 ms
faster. Across all 26 rounds Z80 took 0.41 ms more elapsed time and
0.04 ms less CPU time. One NOP took 0.27 ms more elapsed time, 0.32 ms
more CPU time and 0.57 MiB more peak resident memory. Converted
ApolloInvaders finished faster in all 26 pairs.

A separate allocation probe on the self-build recorded 4.36 million
fewer allocations and 207 MiB less cumulative memory requested on
Desktop. Peak live heap rose from 279.19 to 280.82 MiB. The symbol
table allocates a 5 KiB block for recent keys on first use on this host.
Prepared plans remain available for the lifetime of the execution model.
Peak resident memory also varies with allocation and page residency.
In the four-build comparison below the Desktop self-build peak fell
from 444.6 to 435.8 MiB between the last two revisions, while it rose
from 431.0 to 434.0 MiB in the comparison above.

### Cumulative change across three passes

This separate run interleaved the four release builds on the same inputs.
The figures use elapsed ms over five measured rounds after warmup, with
four for the self-build. The last column divides the opForge time saved
by the original difference between opForge and vasm in each round.
A dash indicates no comparable vasm measurement.

| Input | `bcd8318b` | `92e50dc2` | `521e44c4` | `de40b306` | Reduction | vasm | Gap closed |
| --- | --- | --- | --- | --- | --- | --- | --- |
| Converted | 602.64 ± 1.41 | 440.39 ± 4.49 | 310.76 ± 1.21 | 283.05 ± 0.09 | +53.1% (5/5) | 71.77 ± 0.38 | 60.3 ± 0.1% |
| Motorola | 1978.89 ± 2.08 | 1476.29 ± 0.43 | 1115.61 ± 1.76 | 997.10 ± 4.30 | +49.6% (5/5) | 72.35 ± 1.22 | 51.4 ± 0.3% |
| Self-build | 20983.14 ± 34.66 | 13666.78 ± 16.90 | 9363.54 ± 23.56 | 7354.91 ± 24.20 | +65.0% (4/4) | — | — |
| Imported operands | 336.76 ± 3.68 | 232.13 ± 1.18 | 118.35 ± 0.16 | 93.50 ± 0.22 | +72.4% (5/5) | — | — |
| 8,192 instructions | 303.08 ± 1.57 | 203.88 ± 0.73 | 122.89 ± 0.30 | 116.87 ± 0.59 | +61.5% (5/5) | 14.93 ± 0.08 | 64.6 ± 0.3% |
| 32 MiB raw binary | 536.75 ± 1.21 | 186.87 ± 3.03 | 50.50 ± 0.55 | 49.28 ± 2.19 | +90.9% (5/5) | 10.18 ± 0.18 | 92.6 ± 0.4% |
| 64 MiB Hunk includes | 829.08 ± 2.07 | 279.60 ± 3.79 | 72.58 ± 0.38 | 72.55 ± 2.40 | +91.5% (5/5) | — | — |

## Desktop Rust Motorola source handling and repeated layout

This series runs from `a3f470b3` to `f6da1103`. The starting release
matches the previous series byte for byte. The [execution guide](../opforge-assembler-vm-path-guide-v0_1.md)
describes the lifetimes of the borrowed input, symbol and selector data.
Motorola translation and macro expansion through `5d1f40e5` preceded
a fresh profile. Subsequent changes reduce work on each visit to a line.
The assembler still runs every required layout pass.

The Apple M4 Max ran separate processes built with rustc 1.100.1, the
locked dependencies and the same package. Each input rotated through
the starting build, the parent of the last implementation change and
the final build, plus vasm where comparable. The tables show the start
and end. After a warmup, each build ran eight times and the self-build
ran five times. Each process had to match its expected files, exit code
and diagnostic streams. Elapsed time, CPU time (user plus system) and
peak resident size show median ± median absolute deviation. The reduction
uses the median of the relative changes within rounds. Parentheses count
the rounds won by the final build.

### Desktop with the bundled package

| Input | Start ms | End ms | Reduction | CPU ms | Peak MiB | vasm ms |
| --- | --- | --- | --- | --- | --- | --- |
| Motorola | 991.07 ± 1.59 | 735.65 ± 0.95 | +25.8% (8/8) | 973.79 ± 1.64 → 716.84 ± 0.87 | 388.52 ± 0.77 → 387.05 ± 0.20 | 72.20 ± 0.29 |
| Converted | 282.94 ± 1.06 | 260.60 ± 1.70 | +7.4% (8/8) | 263.67 ± 1.97 → 241.82 ± 1.87 | 386.82 ± 0.36 → 386.34 ± 0.10 | 72.75 ± 0.76 |
| Self-build | 7422.31 ± 36.25 | 6023.66 ± 4.93 | +18.7% (5/5) | 7411.91 ± 34.21 → 6013.87 ± 5.34 | 445.48 ± 3.97 → 397.89 ± 0.86 | — |
| Motorola instructions | 100.10 ± 0.21 | 77.51 ± 0.08 | +22.4% (8/8) | 88.51 ± 0.31 → 65.92 ± 0.18 | 25.09 ± 0.16 → 24.79 ± 0.03 | 8.84 ± 0.04 |
| Motorola macros | 92.76 ± 0.38 | 72.49 ± 0.56 | +21.9% (8/8) | 80.77 ± 0.32 → 60.92 ± 0.21 | 24.97 ± 0.06 → 25.12 ± 0.03 | 7.59 ± 0.15 |
| 6502 macros | 56.20 ± 0.06 | 53.31 ± 0.26 | +5.2% (8/8) | 44.47 ± 0.17 → 41.47 ± 0.16 | 25.09 ± 0.11 → 25.12 ± 0.05 | — |
| Statement expansion | 35.38 ± 0.43 | 33.60 ± 0.50 | +6.0% (7/8) | 24.15 ± 0.16 → 21.90 ± 0.29 | 21.95 ± 0.11 → 22.08 ± 0.03 | — |
| Imported operands | 94.08 ± 0.88 | 81.21 ± 0.42 | +12.8% (8/8) | 86.35 ± 0.94 → 74.22 ± 0.32 | 24.68 ± 0.09 → 24.48 ± 0.06 | — |
| 2,561 relocations | 68.52 ± 0.38 | 61.51 ± 0.54 | +10.2% (8/8) | 61.14 ± 0.33 → 53.59 ± 0.13 | 23.84 ± 0.04 → 23.85 ± 0.05 | — |
| 8,192 instructions | 115.81 ± 0.83 | 105.24 ± 1.03 | +8.8% (8/8) | 103.56 ± 0.95 → 93.77 ± 0.55 | 30.22 ± 0.09 → 29.80 ± 0.23 | 14.47 ± 0.15 |
| Scoped symbols | 68.35 ± 0.22 | 65.25 ± 0.07 | +4.4% (7/8) | 57.45 ± 0.39 → 54.37 ± 0.27 | 25.43 ± 0.05 → 25.18 ± 0.03 | — |
| 32 MiB raw binary | 51.41 ± 0.86 | 51.04 ± 1.09 | +0.6% (4/8) | 28.67 ± 0.21 → 28.96 ± 0.14 | 61.08 ± 0.07 → 61.09 ± 0.02 | 10.02 ± 0.12 |
| 64 MiB Hunk includes | 73.23 ± 2.03 | 72.51 ± 1.03 | +0.2% (5/8) | 44.21 ± 0.20 → 44.14 ± 0.29 | 157.36 ± 0.05 → 157.27 ± 0.02 | — |
| One NOP | 29.89 ± 1.49 | 29.14 ± 1.02 | +1.5% (4/8) | 13.82 ± 0.16 → 13.86 ± 0.14 | 21.06 ± 0.04 → 20.96 ± 0.01 | 3.02 ± 0.12 |
| 6502 | 32.30 ± 0.13 | 31.70 ± 0.59 | +2.2% (6/8) | 21.01 ± 0.08 → 20.27 ± 0.10 | 22.31 ± 0.02 → 22.23 ± 0.04 | — |
| Z80 | 33.40 ± 0.23 | 33.49 ± 0.42 | -0.1% (4/8) | 22.62 ± 0.23 → 22.26 ± 0.24 | 22.92 ± 0.08 → 22.81 ± 0.01 | — |

The original ApolloInvaders uses `--cpu 68080 --syntax mot` and
`--syntax-optimizations vasm-speed`. The converted input starts with
the existing opForge source. Both comparisons use vasm on the original
source. The load images agree across 26 hunks and 1,732 relocations.
The opForge output must also match its own reference byte for byte.
The self-build measures Rust assembling the AmigaOS sources on macOS.

### VM-only with the explicit package

| Input | Start ms | End ms | Reduction | CPU ms | Peak MiB | vasm ms |
| --- | --- | --- | --- | --- | --- | --- |
| Converted | 281.22 ± 2.13 | 258.25 ± 1.95 | +8.4% (8/8) | 263.75 ± 1.14 → 239.21 ± 1.26 | 385.11 ± 0.11 → 385.79 ± 0.16 | 72.75 ± 0.76 |
| Self-build | 7351.62 ± 17.04 | 5988.08 ± 13.03 | +18.4% (5/5) | 7342.77 ± 16.58 → 5978.11 ± 13.64 | 445.19 ± 4.83 → 386.06 ± 11.92 | — |
| 6502 macros | 56.19 ± 0.06 | 53.22 ± 0.68 | +5.3% (8/8) | 44.78 ± 0.09 → 41.54 ± 0.48 | 24.68 ± 0.02 → 24.53 ± 0.16 | — |
| Statement expansion | 35.38 ± 0.38 | 33.32 ± 0.17 | +6.5% (7/8) | 23.95 ± 0.28 → 21.62 ± 0.15 | 21.58 ± 0.05 → 21.44 ± 0.05 | — |
| Imported operands | 92.59 ± 0.67 | 81.25 ± 0.87 | +12.2% (8/8) | 85.62 ± 0.50 → 73.55 ± 0.46 | 23.91 ± 0.09 → 24.02 ± 0.04 | — |
| 2,561 relocations | 68.54 ± 0.52 | 60.63 ± 0.61 | +11.6% (8/8) | 61.02 ± 0.08 → 53.40 ± 0.13 | 23.02 ± 0.12 → 23.12 ± 0.07 | — |
| 8,192 instructions | 114.04 ± 0.82 | 104.20 ± 0.96 | +8.3% (8/8) | 102.62 ± 0.85 → 92.09 ± 0.93 | 28.95 ± 0.03 → 29.06 ± 0.12 | 14.47 ± 0.15 |
| Scoped symbols | 69.41 ± 0.08 | 66.20 ± 0.16 | +4.9% (8/8) | 57.92 ± 0.27 → 54.33 ± 0.27 | 24.84 ± 0.02 → 24.90 ± 0.11 | — |
| 32 MiB raw binary | 51.26 ± 0.81 | 51.11 ± 0.55 | +0.3% (4/8) | 28.53 ± 0.21 → 28.69 ± 0.22 | 60.45 ± 0.04 → 60.46 ± 0.05 | 10.02 ± 0.12 |
| 64 MiB Hunk includes | 74.96 ± 2.12 | 74.31 ± 1.41 | +0.5% (6/8) | 44.27 ± 0.38 → 44.03 ± 0.18 | 156.73 ± 0.02 → 156.68 ± 0.06 | — |
| One NOP | 29.31 ± 0.29 | 28.87 ± 0.94 | +0.5% (4/8) | 13.94 ± 0.13 → 13.69 ± 0.36 | 20.31 ± 0.03 → 20.27 ± 0.09 | 3.02 ± 0.12 |
| 6502 | 31.23 ± 0.56 | 31.25 ± 0.16 | +0.6% (5/8) | 20.31 ± 0.11 → 19.70 ± 0.12 | 21.88 ± 0.03 → 21.70 ± 0.08 | — |
| Z80 | 32.98 ± 0.31 | 32.43 ± 0.02 | +2.0% (6/8) | 21.60 ± 0.22 → 20.75 ± 0.15 | 21.98 ± 0.05 → 21.69 ± 0.04 | — |

VM-only continues to reject the original game with `asm402` at line 59
in both package configurations. The exit code and diagnostic streams
match the starting build. The VM-only comparison therefore uses the
converted source.

Five small cases had slightly longer paired times in the main series.
A separate check ran both builds from the same path for 32 pairs.
The Desktop fill, parse-cache and Z80 cases and the VM-only uncached
parse all ran faster in that check. The VM-only HEX and S-record case
split evenly, with a paired increase of 0.05 ± 2.51 ms. For one instruction
the additional package modes varied by less than 0.6 ms
in either direction. These small differences do not establish a speedup
or a slowdown.

### Costs inside successive layout passes

Separate diagnostic runs enabled phase and execution profiling. Each
build had six measured rounds and the self-build had three. The rows
below come from the instrumented launches. The tables above use normal
release launches. Totals for retries cover all stabilization episodes.

| Input | Build | Retry calls | Initial layout ms | All retries ms | Final assembly ms |
| --- | --- | --- | --- | --- | --- |
| Motorola | `a3f470b3` | 5 | 237.10 ± 1.15 | 582.37 ± 1.58 | 124.45 ± 0.85 |
| Motorola | `5d1f40e5` | 5 | 209.34 ± 0.74 | 449.27 ± 1.70 | 95.53 ± 0.50 |
| Motorola | `f6da1103` | 5 | 204.54 ± 0.65 | 400.74 ± 4.70 | 86.38 ± 0.26 |
| Converted | `a3f470b3` | 0 | 160.97 ± 0.63 | — | 59.97 ± 0.28 |
| Converted | `5d1f40e5` | 0 | 161.88 ± 0.29 | — | 58.17 ± 0.39 |
| Converted | `f6da1103` | 0 | 156.55 ± 0.19 | — | 48.57 ± 0.21 |
| Self-build | `a3f470b3` | 4 | 2570.05 ± 2.82 | 3657.06 ± 3.54 | 773.94 ± 0.17 |
| Self-build | `5d1f40e5` | 4 | 2553.74 ± 3.93 | 3619.92 ± 4.69 | 754.47 ± 2.85 |
| Self-build | `f6da1103` | 4 | 2335.72 ± 7.80 | 2790.75 ± 0.37 | 560.92 ± 0.65 |

The third and fourth retries on the original game each change only one
instruction size, yet move 1,486 and 1,495 symbol entries. The fifth
confirms stability. The converted source requires no retry. The self-build
runs two layout sequences with two retries each, for four retries in all.

### Allocation traffic and verification

An instrumented Desktop build counted allocations separately from
resizes. The request column reports the decrease in cumulative byte
requests, including resizes. Peak live storage counts bytes held at
the same time. Resident memory in the release measurements also
includes executable pages and storage retained by the allocator.

| Input | Allocations | MiB of requests saved | Peak live MiB |
| --- | --- | --- | --- |
| Motorola | 21,179,926 → 10,890,870 | +402.88 | 404.57 → 404.57 |
| Converted | 4,029,005 → 3,281,728 | +24.31 | 434.21 → 434.21 |
| Self-build | 111,821,392 → 89,165,372 | +858.82 | 280.82 → 280.82 |
| Motorola macros | 1,922,623 → 1,083,516 | +28.48 | 12.77 → 12.75 |
| Statement expansion | 441,073 → 353,474 | +6.04 | 10.27 → 10.27 |
| Imported operands | 1,305,109 → 1,152,192 | +5.04 | 11.40 → 11.40 |
| 2,561 relocations | 1,335,778 → 1,104,005 | +6.94 | 10.66 → 10.66 |
| 8,192 instructions | 2,238,652 → 1,964,162 | +6.21 | 15.66 → 15.66 |

Desktop executable size changed by +48 bytes and VM-only by
+64 bytes. All 742 CLI comparisons and 1,177,557 layout trace lines
across 17 workloads matched. An independent build restored the repeated
typed provenance queries at the original call sites and checked each
answer. Across 23 workloads, adding the removed 271,418 VM calls and
558,220 steps back to the retained work recovered the baseline counters
by phase, program, position and opcode. Host exports matched for all
421 sources, 20 support packages and both executables.

### Cumulative change across four passes

A separate series interleaved all six release builds on the same inputs.
The two final columns of build measurements separate the source changes
from the work prompted by the new profile. Values are elapsed ms across
five measured rounds and four for the self-build. The reduction is
relative to `bcd8318b`.

| Input | `bcd8318b` | `92e50dc2` | `521e44c4` | `a3f470b3` | `5d1f40e5` | `f6da1103` | Reduction | vasm |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Motorola | 1965.90 ± 0.79 | 1469.34 ± 0.13 | 1099.13 ± 2.76 | 990.61 ± 1.09 | 795.28 ± 0.35 | 737.36 ± 2.99 | +62.5% (5/5) | 72.62 ± 0.34 |
| Converted | 593.16 ± 0.67 | 439.50 ± 0.45 | 312.01 ± 0.50 | 281.46 ± 0.86 | 271.91 ± 0.64 | 260.17 ± 0.19 | +56.2% (5/5) | 72.31 ± 0.65 |
| Self-build | 21218.40 ± 36.43 | 13711.25 ± 17.67 | 9402.25 ± 11.36 | 7411.51 ± 6.92 | 7245.61 ± 10.66 | 6033.03 ± 6.48 | +71.6% (4/4) | — |
| Imported operands | 333.24 ± 0.42 | 233.95 ± 1.56 | 117.77 ± 1.11 | 92.33 ± 0.10 | 92.07 ± 0.94 | 81.52 ± 0.59 | +75.5% (5/5) | — |
| 8,192 instructions | 298.55 ± 0.57 | 201.95 ± 0.61 | 122.18 ± 0.66 | 115.81 ± 0.19 | 112.27 ± 0.29 | 105.62 ± 0.04 | +64.6% (5/5) | 14.73 ± 0.10 |
| Motorola macros | 213.09 ± 0.38 | 152.68 ± 0.08 | 95.91 ± 0.44 | 92.20 ± 0.42 | 76.41 ± 0.14 | 73.23 ± 0.59 | +65.5% (5/5) | 7.92 ± 0.13 |

## AmigaOS expression execution and source preparation

These runs compare the same 68020 multi-CPU release configuration on an
A6000. The columns give the original build (`5f3c35e8`), the expression
VM change (`f21478b3`) and both changes (`0f6e1857`). Each value is the
median elapsed time in seconds ± median absolute deviation across three
runs. Project order rotated within each release, as did the order of the
instruction, data and import tests. We ran the macro test separately.
Positive percentages give the reduction from the original median. The
clock resolves 0.02 seconds. A single tick provides little evidence of a gain.

| A6000 workload | Original | VM cursor and steps | Source checks | Total saved |
| --- | ---: | ---: | ---: | ---: |
| Fixed cold self-build, 240 modules | 277.96 ± 0.22 | 273.82 ± 0.00 | 270.46 ± 0.02 | +2.70% |
| ApolloInvaders, Motorola | 73.76 ± 0.06 | 73.36 ± 0.06 | 72.82 ± 0.20 | +1.27% |
| ApolloInvaders, converted | 52.54 ± 0.20 | 52.18 ± 0.28 | 52.00 ± 0.02 | +1.03% |
| 16,384 instructions | 11.24 ± 0.00 | 11.14 ± 0.00 | 10.92 ± 0.00 | +2.85% |
| 8,192 data directives | 14.08 ± 0.02 | 13.80 ± 0.00 | 13.60 ± 0.00 | +3.41% |
| 2,048 import-heavy lines | 7.06 ± 0.00 | 6.92 ± 0.00 | 6.88 ± 0.02 | +2.55% |
| 512 macro calls and 1,024 splices | 7.02 ± 0.00 | 6.96 ± 0.00 | 6.94 ± 0.00 | +1.14% |

The assembler's `Finished` time excludes transfer, result retrieval and
output checks. The board does not report CPU time separately. Both
ApolloInvaders sources used 330 assets and matched the BLAKE2s digest
of the 147,704,096-byte Rust Hunk. Each cold self-build rebuilt all 240
modules and matched the fixed 514,204-byte Rust reference byte for byte.
The smaller cases also matched independently specified bytes.

The [native execution contract](../architecture/native-runtime-boundary-contract-v0_1.md#requests-callbacks-and-storage)
keeps the same EXVM grammar, opcode accounting and public results. An
isolated arithmetic test ran 16 expressions 8,192 times. Its median
AmigaCtl job time fell from 17.18 to 13.04 seconds with the cursor in
a register and to 12.82 seconds with the shared step counter as well.
That 25.4% reduction concerns the component test. Whole programs spend
most of their time elsewhere. The [source checks](../architecture/native-runtime-boundary-contract-v0_1.md#source-records-and-captured-templates)
avoid saving registers for absent template work and share the parsed
directive head between error handling and splicing.

### Space and output checks

The multi-CPU executable shrank from 1,606,212 to 1,606,096 bytes.
The external-package executable shrank from 515,536 to 515,420 bytes.
Separate phase measurements used an emulated 68020 with 8 MiB total
and installed Workbench with a plain background. Cold peak owned
storage fell from 5,130,120 to 5,130,104 bytes. Linked storage fell
from 604,588 to 604,480 bytes. The 65,536-byte stack and the operating
system are separate. No owned storage remained after the measured runs.

The cold self-build matched across all three revisions on fixed inputs.
Changing one input produced the same new Hunk on all three. Each warm
build reproduced that changed Hunk. All 240 stored objects matched.
Each revision also assembled its own current source against a fresh Rust
reference, rebuilding 240 modules cold, two after changing one input and
zero on a warm build. The physical and emulated self-build trees differ.

The separate positive packed-range test still rejects the same input
on 68020 and 6502 as it did at `5f3c35e8`. Rust accepts that case.
The 12 expected range rejections remain separate from this discrepancy.

## AmigaOS symbol lookup and operand preparation on the A6000

The merged build `7c0f59ea` is the starting point. Each column includes
the changes to its left. Times are medians in seconds for three fresh jobs per
build. Each job used the uninstrumented multi-CPU executable. We rotated the
three projects and the five smaller cases separately.

| A6000 workload | Merged | Query path | Import routes | Package roles | Operand plans |
| --- | ---: | ---: | ---: | ---: | ---: |
| 240 modules, fixed cold build | 270.44 | 269.32 | 267.96 | 263.06 | 261.20 |
| ApolloInvaders, Motorola | 73.14 | 73.36 | 73.64 | 70.60 | 70.34 |
| ApolloInvaders, converted | 52.18 | 52.52 | 52.22 | 50.98 | 51.02 |
| 2,048 import-heavy lines | 6.90 | 6.82 | 6.84 | 4.06 | 4.06 |
| 16,384 local symbol references | 11.66 | 11.66 | 11.64 | 6.12 | 6.14 |
| 16,384 instructions | 10.92 | 11.06 | 11.02 | 11.06 | 10.80 |
| 8,192 data directives | 13.62 | 13.58 | 13.54 | 8.34 | 8.30 |
| 512 macro calls, 1,024 splices | 6.96 | 6.96 | 6.92 | 5.76 | 5.80 |

- `42dc3eb3` passes the original query path from the binder to the provider.
  A remapped target can have a different identity.
- `c82500b0` reuses a complete import path without splitting it again when
  no alias matched. It avoids rewriting an already explicit lexical entry.
  These first two changes helped the self-build but cost 0.50 seconds on
  Motorola and 0.10 seconds on the instruction control in this series.
- `a4e3d6c7` caches the most recent package directive ID and role per scope.
  We measured it together with `cf6870fb`, which keeps existing names
  readable relative to their owner when source IDs run out.
  The local and imported name cases repeat data directives. Their timings
  include directive classification as well as symbol resolution.
- `eff5c61b` defers name capture until a statement needs it. The
  [operand service](../architecture/operand-source-forms.md#host-and-native-responsibility)
  can rule out an instruction ID before constructing a full request.
  The adapter still checks bounded operand spans and separators.

### Repeating the endpoints

We repeated every workload twice with the final executable first and the
merged build second. The table includes all five runs per endpoint, with
median absolute deviation after ±. The clock resolves 0.02 seconds. Compare
small differences with the spread. Time comes from the assembler's `Finished`
line, excluding transfer and output verification. CPU time was unavailable.

| A6000 workload | Merged, s | Final, s | Seconds saved | Time saved |
| --- | ---: | ---: | ---: | ---: |
| 240 modules, fixed cold build | 270.46 ± 0.10 | 261.20 ± 0.78 | +9.26 | +3.42% |
| ApolloInvaders, Motorola | 73.22 ± 0.16 | 70.56 ± 0.14 | +2.66 | +3.63% |
| ApolloInvaders, converted | 52.18 ± 0.04 | 51.02 ± 0.10 | +1.16 | +2.22% |
| 2,048 import-heavy lines | 6.88 ± 0.02 | 4.08 ± 0.02 | +2.80 | +40.70% |
| 16,384 local symbol references | 11.66 ± 0.02 | 6.14 ± 0.02 | +5.52 | +47.34% |
| 16,384 instructions | 10.96 ± 0.06 | 10.80 ± 0.02 | +0.16 | +1.46% |
| 8,192 data directives | 13.64 ± 0.02 | 8.32 ± 0.02 | +5.32 | +39.00% |
| 512 macro calls, 1,024 splices | 6.96 ± 0.00 | 5.80 ± 0.00 | +1.16 | +16.67% |

All 152 timed jobs passed output verification. Each cold self-build on the
A6000 rebuilt all 240 modules on the same input tree
and reproduced the 514,204-byte Rust reference. Both ApolloInvaders builds
matched the BLAKE2s digest of the complete 147,704,096-byte Rust Hunk. Each
smaller case matched Rust and independently specified bytes.

A separate 8 MiB emulator run recorded 53,279 cache hits in 58,486 package
role lookups (91.1%). Each scope keeps one ID and one role in four bytes. A package
attachment invalidates both as a pair. With the final operand changes, PRVM
ruled out a match for 126,861 of 126,871 mnemonic probes. The adapter scanned
203,207 raw operand spans. These are counts from diagnostic self-builds.

The multi-CPU executable grew from 1,606,096 to 1,606,180 bytes. The external
package executable grew from 515,420 to 515,504 bytes. The 8 MiB cold
self-build used 5,130,120 peak owned bytes, 16 more than the starting build.
Linked storage plus peak owned memory grew by 104 bytes to 5,734,688 bytes.
The operating system and 65,536-byte stack are separate. No owned storage
remained after the measured runs.

The emulator rebuilt 240 modules cold, two after changing one source file
and none on the warm run. On fixed inputs all five builds produced identical
cold, changed and warm outputs across versions. All 240 stored objects and
normalized dependency records matched. The emulated fixed tree differs from
the physical test tree.

The [identity growth test](../../native/motorola68000/amigaos/tests/assembler/scope_identity_growth.asm)
now passes at 74 MiB, including rejection after the last ID. It returned 20
on the merged build. With 8 MiB the full 62,848-name stress case still
returns 20 on both builds. A smaller test using the last two IDs checks
owner-relative hits and misses at 8 MiB. The two positive packed-range cases
described above also retain their original failures.

## AmigaOS instruction selection, binding and layout

The [A6000 comparison](amigaos-selection-and-layout.md) follows the
instruction selector, lexical table, tokenizer, source translation and
sizing changes from the preceding build. It separates release timings
from diagnostic counts and emulator memory measurements.
