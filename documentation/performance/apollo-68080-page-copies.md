# Apollo host page copies on Core 13083

The [earlier scalar trials](apollo-68080-readers.md) used Core 13062.
This experiment starts from the [guarded release](apollo-68080-package-growth.md#guarded-release-on-the-a6000)
at `01a63df7b46e930e56035b9227f6e2fa651ebf34` on the isolated optimization
branch. Its original fetched decoder base remains
`43ae3d679beed988d3857d052208fd3bf3a768dd`. No later decoder work is
part of this comparison.

**Experimental status.** The two selected loops won all 32 isolated
pairs on Core 13083. The [disk commands](#disk-comparison-through-epoch-101)
gave no repeatable end-to-end win above variation. A follow-up
[disk test of indexed lookup](#indexed-lookup-on-a6000-disk) held the
copy loops fixed. All self-build outputs matched. Repeated warm
builds saved a median 0.21 s across six pairs. The lookup remains
a separate trial.

## Baseline on 31 December 2026

Use Rust and Cargo 1.100.1, the locked release builder and three embedded
packages. The following commands take new output directories.

```sh
cargo build --locked --release -p cli --bin opforge
cargo build --locked --release -p asm --example build_native_packages
target/release/examples/build_native_packages --out-dir /tmp/of-13083-020 \
  --standalone --embed 68020 --embed 68080 --embed 6502
target/release/examples/build_native_packages --out-dir /tmp/of-13083-080 \
  --standalone --embed 68020 --embed 68080 --embed 6502 -D OPFORGE_NATIVE_68080
```

| Host | File bytes | Entry + code | Data | BSS | RELOC32 | SHA-256 |
| --- | ---: | ---: | ---: | ---: | ---: | --- |
| 68020 | 1,477,264 | 20 + 484,000 | 966,204 | 97,868 | 6,721 | `92509d3b146fb04bfdbde57f3c05f51fdab11a2fac82f6eb8a576584f2628007` |
| 68080 | 1,477,324 | 20 + 484,020 | 966,240 | 97,868 | 6,722 | `bc646f3dab218d12d1271dde370459f79c3efa4bf8e3f30b61367daf5e256a30` |

Both profiles share the VM and storage paths at baseline. The additional
60 bytes cover the existing Apollo startup check. The benchmark uses
the 68080 host with its normal startup check. The assembled program's
`--cpu 68080` selects the package independently.

The A6000 used AmigaCtl 11, Exec 51.3 and operator-confirmed ApolloOS
9.9.21b and EXP48.28. Epoch 94 started with a two-file round trip,
then `ApolloControl CO` job `0000005e00000019` returned 13083. Job
`0000005e00000029` checked 341 paths including all 330 assets
(147,173,361 bytes), ownership records and the entire saved reference.
All timed inputs, CLI images, caches and outputs resided on Development:.
Each invocation used a fresh drawer and a 65,536-byte stack. Command
times use two 50 Hz stamps around the CLI, including startup and exit.
Staging and independent comparison run outside those stamps. The internal
clocks are shown separately in seconds.

| ApolloInvaders | Assembly job | Comparison job | Prepare | Link | Finished | Command |
| --- | --- | --- | ---: | ---: | ---: | ---: |
| Converted | `0000005e00000057` | `0000005e0000006a` | 14.54 | 27.02 | 46.00 | 46.12 |
| Motorola | `0000005e00000084` | `0000005e00000099` | 26.86 | 32.60 | 66.16 | 66.28 |

The enclosing Shell took 46.16 s and 66.30 s respectively. Use the
command stamps above consistently for games, self-builds and controls.

The live Rust CLI, SHA-256
`98dd610c659efe6d5a427f4780ef62c63d5db4983e080591a8de56124b51ab24`,
rebuilt both inputs. Motorola uses `--syntax mot --syntax-optimizations vasm-speed`
with the project module root and converted input uses `--syntax opforge`.
Both include the same asset directory. Each disk comparison matched through
EOF, including all 147,704,096 bytes, 26 Hunks and 1,732 relocations.
The output SHA-256 is
`c4f90899b53cbe079c548702122aae9808bee081d028deab9d0b0a2f909e83d0`.

Control job `0000005e000000b4` matched all eight fresh Rust results
byte for byte. The two small 68020 and 6502 commands took 0.54 and 0.48 s.
Instructions, data, macro bodies, local symbols, imports and forms took
13.44, 9.62, 6.48, 6.98, 4.64 and 19.20 s respectively.
These first observations establish a baseline. Each has one sample.

## Where bytes move

A private 68020 diagnostic counted bytes at the page append and Hunk
copy loops in a 74 MiB FS-UAE guest. Both games completed and matched
the live Rust output. Disabling the counters reproduced the ordinary
image above exactly. The counts measure work on that guest. The
A6000 can keep more pages resident.

| Counter | Converted | Motorola |
| --- | ---: | ---: |
| Page append bytes | 150,867,544 | 150,913,914 |
| Complete 32-byte groups in append | 4,696,648 | 4,696,635 |
| Artifact copy bytes | 147,696,518 | 147,696,518 |
| Complete 32-byte groups in artifact copy | 4,615,376 | 4,615,376 |
| Bytes in the incremental and package fingerprint loop | 2,215,436 | 2,227,138 |

Over 99% of bytes in the first two copies fall in complete groups.
A separate diagnostic counted 15,962,608 and 29,190,204 bytes across
the sampled fixed clear sites. The [text distribution](apollo-68080-package-growth.md#additional-searches-and-text-work)
also limits the opportunity for 16-byte ASCII work. The memory-to-memory
form of `VMOVE16` needs no live V or upper D register across a task switch.
Neither the operating system's upper-register preservation nor any
upper-address form is assumed.

Test the two existing 32-byte loops first. Keep both scalar tails, page
ownership, leases, output order and the Hunk format fixed. Reject a change
if real commands fail to improve beyond variation, even when the isolated
copy runs faster.

## A6000 instruction and loop checks

AmigaCtl changed epochs after the controls and before the next submission.
Treat this as a crash between workloads. The last terminal job matched.
The new two-file preflight, `ApolloControl CO` job `0000005f00000019` and
disk check `0000005f00000026` confirmed the same core and complete inputs.

On that session, job `0000005f0000006e` ran the baseline on the fixed
414-file self-build input. Both outputs matched all 514,204 bytes of the
fresh Rust Hunk, including 6,668 relocations. Its SHA-256 was
`ebc13e3020429c807103184036a39c22d59001d765f3d5e91bbd2c8105e07417`.

| Command | Reused | Rebuilt | Prepare | Link | Finished | Command seconds |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| `--no-env --rebuild src` | 0 | 240 | 0.52 | 1.52 | 283.54 | 283.68 |
| `--no-env src` | 240 | 0 | 0.50 | 1.26 | 9.62 | 9.78 |

Job `0000005f00000051` tested postincrement memory-to-memory
`VMOVE16 (a3)+,(a1)+` (`0EDB 5419`) and `VMOVE16 (a5)+,(a1)+`
(`0EDD 5419`). Independent host expectations matched all 1,024 records.
Each form covered all 256 pairs of source and destination alignments
twice. The probe checked the buffers and guards, both 16-byte advances
and all 32 initial CCR values across the matrix. Each observed CCR
was unchanged. The production loop overwrites flags with `subq.l`
before its branch. These observations apply to these forms on this core.

Job `0000005f0000005e` measured 16 interleaved pairs per loop with a
709,379 Hz E-clock. Each sample copied 2 MiB in disjoint spans, with
full buffer verification outside the timer. The scalar loop uses eight
`move.l` instructions per group and Apollo uses two `VMOVE16` instructions.
Every pair favored Apollo. Times in milliseconds include the loop control.

| Span | Scalar median (range) | Apollo median (range) |
| --- | ---: | ---: |
| Append, 4 KiB | 13.209 (12.837–13.746) | 7.425 (7.047–7.763) |
| Replay, 32 KiB | 13.067 (12.853–20.360) | 7.394 (6.827–7.697) |

## Link and self-host checks

The first experiment at `2872a493ae5d96a5fcf9cc2a4526c98f460a2505`
selected the CPU for whole consumers. The 68020 bootstrap built the
generic image twice, then deferred providers on the Apollo switch and
failed at `block_index.asm`. The selection also changed the extension
word of an unrelated multiply in artifact listing. That image was
excluded from board tests.

At `b8c0e3d0938b125151ff38fda4d09f494d0e2e54` the selected provider
wraps just the two moves in a local CPU change. The generic standalone
and library trees reproduced every baseline byte. Only the Apollo CLI
in the standalone build and the Apollo library in the default build
changed. The CLI has 484,004 code bytes plus its 20-byte entry and
totals 1,477,308 bytes, SHA-256
`a0e0d9b05edf46815b956c8c3d82e406e10ff7b4785d54a8500ffaffe255bedc`.
The library shrank from 507,960 to 507,944 bytes. Neither change adds
storage or a runtime test. With both groups replaced, an independent
reconstruction of the CLI accounted for every byte. All 6,722 relocation
sites and targets mapped to their expected positions, 31 relative
branches kept their destinations and one table displacement continued
to select `writeHunk`. The two shorter groups explain the 16-byte saving.

The mixed source is still a blocker. In the 74 MiB 68020 guest the current
bootstrap assembled the generic image and reused all 241 private modules.
For the Apollo switch it compiled the provider but deferred the containing
`paged_store` module. In two attempts 47 modules were deferred out of the
177 reached. Both attempts failed in `assembler/modules/incremental_inputs.i`
at line 186 with status 20. The second reused 130 private modules. A small
caller alone produced the right Hunk by shared replay, which misses this
failure in the full program.

A separate diagnostic used opForge to assemble each 8-byte group from
the same 68080 provider, then included the two binary files from 68020
segments. The 68020 bootstrap rebuilt exactly the same Apollo Hunk as
the release builder both with `-D OPFORGE_NATIVE_68080` and with the
value `0`. Both warm attempts failed in `frontend.asm` with 127 reused
and 36 rebuilt modules. No production build uses this route. Measurements
of the linked image on a fixed input cannot qualify its own source tree.

## Boundary checks and repeated commands

The A6000 changed epochs again between completed jobs. Job
`0000006000000019` reconfirmed Core 13083 and `0000006000000026`
rechecked the assets and reference. The second Motorola command took
64.60 s and the converted one 46.54 s. Assembly and independent comparison
jobs were `0000006000000054` and `0000006000000069` for Motorola,
`0000006000000083` and `0000006000000096` for converted. Both comparisons
agreed through EOF. Both normalized logs matched the initial pair.

Another between-job epoch change preserved the last comparison receipt.
After a two-file preflight and CO `0000006100000019`, job
`0000006100000026` checked 36,864 copies. The Hunk included each complete
loop through its scalar tail exactly as linked in the two release images.
The test exercised all pairs of alignments modulo 16 at lengths 0–65,
95–97 and 127–129, on both paths. Each case compared all 384 bytes of
the source, destination and guards with the scalar result. The host also
checked the 442,368-byte record stream for order, both postincrements and
both final condition codes. All matched.

The first disk controls for the localized image, job `0000006100000036`,
matched all eight complete artifacts and normalized logs. Job
`000000610000004e` then used the same fixed input and reference as
`0000005f0000006e`. Both 514,204-byte outputs, all 240 module names and
the normalized logs matched. The first cold command took 286.60 s versus
283.68 s at baseline. Warm took 9.78 s in both. The sum of the 240
per-module cold times rose from 226.80 to 229.32 s. The difference on any
one module was at most 0.20 s. This single pair cannot establish a cause.

## Separating source selection from instruction execution

The [native admission check](../../native/motorola68000/amigaos/assembler/modules/admission.asm)
accepts exact package CPU resets for private objects. A switch to a
different package can instead require shared replay. A second issue
appeared with independent provider modules. After switching back, the
generic provider could still have a valid cached object, while the
full-profile test requires a fresh build of every switched module.

A private diagnostic used one module name, explicit conditional imports
of the appropriate segment under a common alias and no package change
inside a consumer. The live Rust opForge assembled each 68080 group as
an eight-byte flat binary from its original instructions. A script
rendered those bytes as two longwords per segment. The three Rust builds
from 427 inputs reproduced the generic and localized Apollo Hunks exactly,
including the Apollo selection when the define has value zero.

In the 74 MiB 68020 guest, a single directory and cache passed the existing
[eight-phase self-host test](../../crates/opforge-asm/src/tests/native_68080_selfhost.rs).
Each of the generic, Apollo, defined-zero and back-to-generic profiles
rebuilt all 241 modules and reused all 241 on its immediate repeat.
The generic bootstrap did all the work. This diagnostic establishes that
the linked result can survive profile switching with a stable provider.
It does not qualify the direct source at `b8c0e3d0` or execute Apollo code
on the emulator.

Two fresh 68020 game builds and the Hunk stream test also passed in
FS-UAE, as did the incremental selector test and the Apollo startup
rejection on a 68020. Separate memory telemetry builds reached 34,176,072
owned bytes for converted and 34,584,248 for Motorola in the guest.
Both returned to zero with no allocation failures. Disabling debug
contracts restored the exact release bytes for each tested host.

## Reproducible build checkpoint

At `e54b26e3a6a8fe3b86229e23da162c311d91d3a9` the build uses a stable
[copy provider](../../native/motorola68000/amigaos/platform/copy_span.asm)
for both imports. The caller selects its segment as `copyGroup`.
For a defined `OPFORGE_NATIVE_68080`, the
[package builder](../../crates/opforge-asm/examples/build_native_packages.rs)
assembles [moves.asm](../../native/motorola68000/host/moves.asm) with
`.cpu 68080`. It compares the resulting 16 bytes, rendered as four
longwords in two segments, with the
[bootstrap include](../../native/motorola68000/amigaos/platform/copy_span_68080.i).
This keeps a foreign CPU transition out of the private object compiler.
The same include is available to the on-device assembler without Rust.
If the include is stale, the builder fails and writes a proposed
replacement in the new output's `build` directory for review. It never
updates the source tree. No comparison, dispatch, new call, upper
register or vector state is added at runtime.

The checked include matters. A stable provider with two binary
`.incbin` payloads instead reproduced the right cold image but failed
in `frontend.asm` with status 20 on both Apollo repeats. The diagnostic
showed 127 reused and 36 rebuilt before the failure. The selected
source include passed all eight phases, including both defined-zero
commands, with 241 fresh modules on each switch and 241 hits per repeat.

The release builder SHA-256 was
`60f15c535111f1466624b68cf63a22fa0da651096f6743d1e0cb3502aac806f2`.
Both complete generic output trees matched the baseline. Both Apollo
output trees matched `b8c0e3d0` exactly, including packages, binaries
and manifests. A separate defined-zero standalone build also matched
the measured Apollo CLI. All 428 self-build inputs from the committed
source and the embedded catalog matched the guest input set. The host
check for stale generated code is reproducible with

```sh
cargo test --locked -p asm --example build_native_packages
```

Six live Rust builds used `--dependencies` and `-l` on both revisions
of the sources, once per profile and once with the define set to zero.
After removing each working directory prefix, the two original profiles
listed the same 426 files. In the new build the generic profile adds
only `src/platform/copy_span.asm`. The Apollo profile also adds
`src/platform/copy_span_68080.i`. Every dependency matched its staged
digest. For each revision the defined-zero and Apollo listings matched
exactly, as did their ordered dependencies. Comparing generic builds
across revisions, listing order and source lines changed. The 133,664
address and payload entries and all 28,779 ordered symbol rows matched.

Twelve additional serial 68020 guest tests passed, including profile and
incremental selection, allocation failures, pager behavior, diagnostics,
binary includes, Hunk and conditional listings, implicit dependencies
and explicit disk source order. The Make dependency files above come
from the Rust CLI. The native CLI does not offer `--dependencies`.

The measured games and fixed self-build use the original `b8c0e3d0`
binary. A live self-host exercise requires the new source set. Keep
those two input populations separate in comparisons.

## Comparing the order of game commands

The second build in a session can take longer. In epoch 99 the baseline
ran first on converted input and took 45.38 s against 46.36 s. In epoch
100 the candidate ran first on Motorola input and took 63.82 s against
65.90 s. Even preparation moved by 0.78 s and 0.90 s respectively.
Both versions produced the same Hunk through EOF and the same normalized
log on each input.

Keep every verified release observation in the descriptive statistics.
For the paired comparison use only sessions that ran both images on
the same input. Report baseline minus candidate seconds for each order
separately, then give those two means equal weight. Positive time saved
favors the candidate. A difference between unpaired medians alone is
insufficient to justify the extra build steps.

## Disk comparison through epoch 101

There were 57 successful A6000 jobs from epoch 94 through the final
Motorola comparison in epoch 101. Of those, 25 jobs ran 90 timed
release commands. Each epoch had a two-file preflight and a new
`ApolloControl CO` reading of 13083. Game sessions also verified the
shared input pool and full reference before assembly. Each release
used the same embedded packages, volume and command options. The
baseline included the Apollo startup check. The candidate changed
only the two copy loops and consequent addresses.

Values below are elapsed command seconds. Each cell gives the median
and, where repeated, the full range. The groups have different sample
counts because interruptions limited the series.

| Workload | Baseline | VMOVE16 | Samples per build, baseline / VMOVE16 |
|---|---:|---:|---:|
| ApolloInvaders converted | 46.33 (45.38–50.58) | 46.36 (44.46–48.46) | 4 / 3 |
| ApolloInvaders Motorola | 66.09 (64.60–66.54) | 65.02 (63.82–66.40) | 4 / 3 |
| Fixed cold | 283.68 | 286.60 | 1 / 1 |
| Fixed warm | 9.78 | 9.78 | 1 / 1 |
| Small 68020 | 0.54 (0.52–0.54) | 0.53 (0.52–0.56) | 5 / 4 |
| Small 6502 | 0.48 (0.46–0.50) | 0.48 (0.48–0.48) | 5 / 4 |
| Instructions | 13.16 (13.02–13.44) | 13.06 (12.90–13.28) | 5 / 4 |
| Data | 9.62 (9.46–9.66) | 9.66 (9.34–9.70) | 5 / 4 |
| Macros | 6.40 (6.32–6.48) | 6.39 (6.36–6.42) | 5 / 4 |
| Symbols | 7.08 (6.94–7.14) | 7.18 (7.08–7.30) | 5 / 4 |
| Imports | 4.54 (4.48–4.64) | 4.57 (4.54–4.68) | 5 / 4 |
| Operand forms | 19.44 (19.20–19.58) | 19.39 (19.36–19.50) | 5 / 4 |

All 14 game outputs matched the same 147,704,096-byte Rust Hunk through
EOF. Each of the 72 control outputs and four fixed self-build outputs
also matched its full Rust reference. Logs agreed by workload after
removing elapsed times. The user-visible `Finished` median on converted
input was 46.12 s for baseline and 46.24 s with VMOVE16. The earlier
[65.62 s regression](apollo-68080-package-growth.md#what-the-game-comparison-can-tell-us)
preceded the shared lookup and operand changes. The guarded generic
release already recorded 46.06 s on Core 13062 before this experiment.

| Input | Epoch | First | Baseline job | VMOVE16 job | Total saved, s | Preparation saved, s | Link saved, s |
|---|---:|---|---|---|---:|---:|---:|
| Converted | 99 | Baseline | `0000006300000054` | `0000006300000081` | −0.98 | −0.78 | 0.00 |
| Converted | 100 | VMOVE16 | `00000064000000e4` | `00000064000000b6` | +2.12 | +1.54 | +0.60 |
| Motorola | 100 | VMOVE16 | `0000006400000083` | `0000006400000054` | +2.08 | +0.90 | +1.34 |
| Motorola | 101 | Baseline | `0000006500000054` | `0000006500000084` | +0.14 | −1.08 | +1.30 |

Equal weight per order gives +0.57 s on converted and +1.11 s on
Motorola. These estimates depend on one pair per order. Changing
order moved the observed difference by 3.10 s and 1.94 s respectively.
Motorola linking improved in both pairs, but preparation also moved
by around a second. Treat this as a reason to repeat the comparison.
The isolated loop gains alone do not establish an end-to-end win.

### Unacknowledged self-build

The final verified comparison was `0000006500000099`. A status read at
18:35:01 UTC returned that exact successful receipt, still in epoch
101. At 18:35:17 UTC the host recorded the intent for a cold and warm
self-build of the 428-file tree at `e54b26e3`. The build request and
three subsequent information requests timed out. No job ID, return
code, output or timing was received. The server acknowledges a fixture
only after starting the worker. A [later check](#indexed-lookup-on-a6000-disk)
found a new epoch and no recoverable result. Whether the worker
started remains unknown.

The original 2,344,100-byte transfer contained the three embedded
packages twice. A smaller offline fixture references each package's
exact bytes inside the bootstrap during unpacking. The C unpacker
reconstructed every byte of the same 430 files, including the timer
and bootstrap, from both payloads. The 1,935,796-byte version
subsequently succeeded in epoch 105. An earlier 2,342,148-byte
transfer succeeded on Core 13062. No size threshold has been
established.

### Other checks

The full workspace Rust gate passed with 4,369 tests passed and
993 ignored. The audit reported one allowed warning for `registry`,
RUSTSEC-2025-0026. The native porting gate and 159 workflow tests passed.
A further five serial 68020 guest tests passed, including Exec library
assembly, loading the library from disk, Hunk debug records and linking.

A separate disk kit uses the measured images, the 428-file input set
and the same two 50 Hz stamps as the hardware runner. Its 68020 host
assembled the Apollo image twice on a fresh 72 MiB guest. Both Hunks
matched the 1,477,308-byte Rust reference exactly, first with 241 modules
rebuilt and then 241 reused. The checker accepted both full captures.
It rejected a bit change, truncation, an extra byte, wrong cache counts,
a repeated cache record, an incomplete log, a short timestamp, a
nonzero exit code and a stale warm log used for the cold phase. These
are checks of the kit and its 68020 host only.

## Self-build copy traffic

A separate FS-UAE setup counted complete 32-byte groups in three
loops. Its private configurations request 72 MiB (2 MiB chip, 4 + 2 MiB
fast and 64 MiB Zorro III). The game and standard cache tests above use
the 74 MiB profile (2 + 8 + 64). The two configurations were previously
reported together. The fixed input is the 414-file comparison above.
The current input is the 428-file tree at `e54b26e3`, targeting the
Apollo host.
The executing host in both cases was an instrumented **68020** binary.
Disabling the counters reproduced the 1,477,264-byte generic release.
Both phases matched the full Rust outputs. Cache counts were exact.

| Workload | Append and artifact bytes in groups | Other page read bytes in groups | Peak owned bytes |
|---|---:|---:|---:|
| Fixed cold | 41,906,848 | 191,244,320 | 44,372,536 |
| Fixed warm | 152,096 | 4,081,760 | 4,663,512 |
| Current cold | 45,801,536 | 195,649,248 | 45,213,272 |
| Current warm | 3,496,832 | 4,161,600 | 6,864,248 |

The four captures reported zero live owned bytes after cleanup and
zero allocation failures. The two game commands each moved about
298 MB through the changed loops. The fixed cold command moved only
42 MB there and over four times as much through `paged_store.copy`.
These are logical byte counts. They do not measure physical RAM or
disk bandwidth on the A6000.

For scale, divide each difference between isolated median loop times
by 2,097,152 bytes. This gives 2.758 ns per byte for append and
2.705 ns per byte for replay. Multiplying each rate by its respective
guest group count and 32 gives about 0.814 s for either game, 0.116 s
for fixed cold and 0.00042 s for fixed warm. The current source gives
0.126 s cold and 0.0095 s warm. This calculation assumes the isolated
copy rates and guest traffic carry over. It ignores per-call costs,
cache state and storage. These are estimates of scale only. Both warm
values fall below one 20 ms command clock tick, and the estimated game
effect is smaller than the observed change with command order.

### Follow-up trials outside the release

The current cold build made 8,506,406 calls to the pager's `locate`.
Only 931,658 entered binary search. Of 8,136,156 pins, none needed
to clip a partially retired row or reload an absent page on this
guest. A scratch variant saves D5–D7 on search and clipping, and A4
on clipping and reload. The public calls preserve the same registers.
The counted path frequencies imply 246,883,200 fewer bytes of register
saves and restores during that cold build. This estimate excludes
instruction fetch, cache effects and other stack accesses.

A second change uses the same postincrement A3-to-A1 copy group in
`paged_store.copy` after the range check. The matched scalar version
uses the same register allocation and narrower save lists. The two
generic builds matched byte for byte. The two Apollo builds differed
by eight bytes in length. Reconstructing the latter from the former
accounted for every byte, including 12 branch adjustments and all
6,722 relocations. The checks on Core 13083 covered this instruction
form at the original sites. The new call context still needs hardware
qualification.

In a fresh 68020 guest the original pager, narrower saves and combined
scalar changes each passed the ownership and allocation-failure probes.
Each also passed 74,507 copy checks across a sealed and an active row.
These include all source and destination residues modulo 16, lengths
0–96, repeated cached reads, a retired interval and exact or crossing
ends. The probe checked D0, Z, D1–D7, A0–A6, SP, copied bytes,
destination guards and the absence of leaked leases.

## Prepared page controls

The original private disk test expected five published objects from
a chain of ten files. It failed with ten on both the untouched 68020
release and an experimental lookup build. Each filler reset the CPU
and included a file through a macro. Private replay can now publish
that payload too. Both builds and the separate pager trial agreed on
all ten object files. The cache validation markers depend on the tool
image and are checked separately.

The [fixture pair](../../crates/opforge-asm/src/tests/native_module_prepared_pages.rs)
at `7038c380c049ec0bd3e8792fa1461e6105625b5a` now checks both paths.

- The original chain must publish five 32,768-byte payloads and five
  four-byte suppliers. Check every payload exactly once.
- For interleaved eviction, the root orders independent fillers and
  suppliers. Only the suppliers reset the CPU. Five pages cross the
  four-page cache, but only the five suppliers publish objects.

Both tests require zero objects with `--reference-modules` and complete
Rust binary and Hunk parity in both modes. The binary is 163,861 bytes.
The 163,900-byte Hunk has SHA-256
`f925965f024949e1514cf5e2d58095a3589649375f102b1849b664fc39105b0d`.
In the 74 MiB 68020 diagnostic runs, the reference and indexed builds
each recorded five reads and five shared markers for eviction, ten of
each for the full chain and none in reference mode. The uninstrumented
generic release and the scalar pager trial also passed both controls
in both modes on the maintained 8 MiB FS-UAE profile. These are fixture
results. They establish neither peak process footprint nor general
8 MiB self-build fit.

Another old assertion expected zero objects for a small active include
with an explicit processor reset. The generic release and lookup trial
each published one. At `65341b45797127372407a3ba6209dea091443bb4`
the [same fixture file](../../crates/opforge-asm/src/tests/native_module_prepared_pages.rs)
retains the original source and adds one case without the provider
reset. The active include must use the invocation directory, where
the payload is `7A`, instead of the root copy containing `99`.
With the reset it publishes exactly one block containing `7A 6B`.
Without it the test requires zero objects. All twelve private guest
comparisons produced `7A 6B 00 00 00 00 55` and the same 84-byte Rust
Hunk. The two instrumented hosts also passed both cases in ordinary
and reference mode. No admission rule was changed.

## Indexed dependency lookup

The page counts pointed to another way to reduce reads. Both private
compilation and cache reuse need the root module's lexical identity.
The existing helper scans the flag array and then reads candidate
entries and spellings. A separate trial asks the existing lexical
index for the ordinary binding at the root, with insertion disabled.
It checks the one-based index against the scope count and requires
the module flag. Aliases can point to remapped targets, so using the
target's identity here would be wrong. The trial leaves the scratch
layout unchanged and reduces the 68020 executable by 116 bytes.

In an isolated guest check the original and trial helpers used the
same real scope and publication routines. An independent spelling
model predicted every identity and scope count for 3,182 operations.
The check covered 272 module declarations, 521 ordinary bindings,
1,056 hits and 1,333 misses. In 525 misses a non-module identity was
present. Names included folded case, forward and reverse prefix order
and lengths up to 255 bytes. Both implementations preserved D2–D7,
A0–A6 and SP, and returned the expected status and NZVC. The two
25,456-byte observations matched the model through EOF.

The following counts are from four successful instrumented self-builds
of the same 428 files, targeting the Apollo host on the private 72 MiB
68020 guest. In each phase there were 1,404 requests and 1,404 hits.
Disabling the counters reproduced the respective release image.

| Operation | Cold reference | Cold indexed | Warm reference | Warm indexed |
|---|---:|---:|---:|---:|
| Module flag checks | 142,662 | 1,404 | 142,662 | 1,404 |
| Lexical entry reads | 5,560,989 | 5,448,391 | 125,041 | 12,443 |
| Name reads through the pager | 813,164 | 806,081 | 10,995 | 3,912 |
| Bytes in page reads | 229,002,931 | 224,720,088 | 4,791,208 | 508,365 |
| Complete 32-byte groups | 6,114,039 | 5,996,603 | 130,050 | 12,614 |
| Peak owned bytes | 45,213,272 | 45,213,272 | 6,864,248 | 6,864,248 |

The original scan accounted for the difference of 112,598 entry
reads per phase. These avoided reads overlap with the opportunity
for a third vector loop. Do not add the two estimates. Both the
indexed and scalar pager trials also matched the live Rust release
on both ApolloInvaders inputs in the 74 MiB guest. The
[A6000 follow-up](#indexed-lookup-on-a6000-disk) measured the indexed
lookup only. The scalar pager change remains unmeasured on hardware.

### Matched 68020 guest builds

Three private guest sessions timed the uninstrumented 68020 hosts on the
same 428-file input at `e54b26e3`. Each host assembled the Apollo profile
once cold and six times warm. The hosts had separate caches, renamed
to the same working path outside the timed command. An earlier setup
shared the directory between hosts. Switching executables invalidated
the cache as designed, so it supplied no warm timings. All 42 retained
commands produced the exact 1,477,308-byte Hunk and matching normalized
logs. Each had 241 rebuilds or 241 hits.

| Guest trial | Cold reference / trial, s | Warm reference, s | Warm trial, s | Median paired saving, s |
|---|---:|---:|---:|---:|
| Indexed, first order | 147.32 / 145.98 | 7.23 (7.04–7.26) | 7.01 (6.88–7.14) | 0.16 |
| Indexed, reversed | 145.72 / 145.72 | 7.12 (7.10–7.14) | 6.93 (6.90–6.98) | 0.19 |
| Narrow saves and scalar read group | 145.28 / 144.96 | 7.12 (7.10–7.14) | 7.10 (7.06–7.12) | 0.02 |

Each session had three warm pairs per order. All 12 indexed pairs were
faster, by 0.10–0.30 s. The median paired saving was 0.18 s (2.53%),
0.19 s with the reference first and 0.17 s with the trial first.
The cold results include a tie. The pager difference was one 50 Hz tick
at the warm median. Neither comparison establishes an A6000 speedup.

An independent count at the macro calls attributed 2,140,534 cold
reads to `VIEW_READ` and 1,516,702 to `IMPORT_ENTRY`. The two sums
matched the counters in their respective macro bodies. The import
proxy search alone issued 664,742 of those calls. These counts do
not measure time spent exclusively in the search. They explain why
avoiding the dependency scan matters more on the warm path.

A rebuild from independent patches reproduced all eight trial images
and both lookup probes. The third-site component harness reproduced
every byte of the 142-byte scalar procedure and 134-byte Apollo
procedure, including the branch to `pin`. The 68020 control passed
74,507 checks. Both Apollo binaries rejected that guest with exit
status 20 before the tested procedures. The third site needs its own
execution check on hardware.

### Signed PC fields during module publication

The next existing disk control expected the worker to fall back for
a branch across alignment or another owner. The unchanged and indexed
hosts both published it. This expectation came from `e844df7d`,
before `409655fb` introduced a [signed displacement range proof](../plans/native-fragment-preparation.md).
The [fixture](../../crates/opforge-asm/src/tests/native_module_cancellation.rs)
now checks the stored signed field and relocation as well as the final
instruction. It still requires fallback for an unanchored PC.

A mandatory two-byte dependency moves the worker. For a DBRA before
eight-byte alignment, the possible displacement is the addend plus
two through nine. Both test links fit at their actual addresses.
The compiler can publish the one whose entire interval fits.

| Target | Maximum displacement | Stored | Final | Published objects |
|---|---:|---|---|---:|
| Aligned label | 9 | 0006 | 0004 | 2 |
| Label + 32,758 | 32,767 | 7FFC | 7FFA | 2 |
| Label + 32,759 | 32,768 | — | 7FFB | 1 |

The one object on fallback belongs to the dependency. Reference mode
publishes none. An independent guest batch compared seven inputs
across six paths, including an offset alignment where the displacement
grew from two to eight. All 42 matched the Rust binary and Hunk.
The worker objects also agreed byte for byte wherever published.
An earlier attempt with ambiguous output ordering supplied no results.
No production module acceptance or linker rule changed.

On the indexed diagnostic image all six maintained cases passed
with and without private modules. In ordinary mode the four bounded
cases each read two objects. The two fallback cases each read one.
Reference mode read none. All twelve runs ended with zero live owned
bytes and equal allocation and free totals.

### Final guest checks

With tests at `1f6de146b2f6db9cf4c6d588c21b76d9383b2d83`, the full
[private disk suite](../../crates/opforge-asm/src/tests/native_module_pipeline.rs)
passed on the 74 MiB 68020 guest using the indexed host, SHA-256
`0ea877c6e962551e9d904f594a35c2148a8f62357af2fa8692f5d290762db3c7`.
Each of 91 inputs matched the fresh Rust binary and Hunk in both modes.
All 182 runs had a complete protocol and exit status zero. Twelve
had no separate host interval. None was used for timing. Another
72 MiB session compared 53 of the inputs on the unmodified host,
the indexed host and reference modules. All 159 outputs matched
and all 53 pairs of object inventories agreed.

The indexed and scalar pager hosts also passed the eight cache phases
on their own 428-file input sets. Both switched from generic to Apollo
to defined-zero to generic. Each profile change rebuilt every module
and its repeat reused every module. The final Rust, native porting and
workflow gates passed with the same counts and audit warning as above.

The two measured copy sites remain a branch checkpoint. The narrower
saves, third vector copy and root lookup patches were kept outside
the release. The following comparison isolates the root lookup.
It does not settle the earlier question of the two copy loops' cost.

## Indexed lookup on A6000 disk

On 1 January 2027 UTC the board responded in epoch 102. The latest
successful job was still `0000006500000099`. A read-only check
(`0000006600000026`) found no directory for the unacknowledged
self-build. No result or timing could be recovered.

The first new indexed attempt, `0000006600000051`, lost contact
during cold assembly. In epoch 103 the matching stale marker was
released. Job `0000006700000033` recovered a 6,939-byte log with
71 assembled modules and the start of module 72. There was no end
stamp, executable or warm phase. Exclude this attempt. The log
locates the last recorded work but cannot identify the cause.

### Matched disk inputs

Each session passed a two-file preflight and returned Core 13083
from `ApolloControl CO`. The A6000 ran AmigaCtl 11 and Exec 51.3
with operator-confirmed ApolloOS 9.9.21b and EXP48.28. Both release
hosts used `OPFORGE_NATIVE_68080` at build time, including the same
two page copies. The only source difference was the shared lookup
in `assembler/modules/producer_helpers.i`. No runtime selector was
added. The SHA-256 values identify the exact inputs.

| Item | Bytes | SHA-256 |
|---|---:|---|
| Reference host | 1,477,308 | `a0e0d9b05edf46815b956c8c3d82e406e10ff7b4785d54a8500ffaffe255bedc` |
| Indexed host | 1,477,192 | `47a377e9030412255c72ab3cb95e352f5d0608619eaf441b12c672355f461c1d` |
| Lookup patch | 1,813 | `7ef4ac99079695a11a92a75b59aaad91cd63b703a6f21c1d85062bda3b1c7a91` |

Both hosts assembled the same 428 files from
`e54b26e3a6a8fe3b86229e23da162c311d91d3a9`, including identical
6502, 68020 and 68080 embedded packages. Therefore the expected
output in **both** cases was the reference host. This differs from
the earlier 240-module workload. Each private disk directory held
its own executable, inputs, logs, output and cache. The cold command
used `--no-env --rebuild src -D OPFORGE_NATIVE_68080`. The warm
command omitted `--rebuild`. Cold means a fresh module build. The
test did not flush filesystem caches.

The 50 Hz command stamps exclude staging and verification. Keep
the adjacent warm phase separate from the alternating series.

| Host | Job | Cold, s | First warm, s | Rebuilt cold | Reused warm |
|---|---|---:|---:|---:|---:|
| Reference | `0000006900000029` | 293.38 | 10.18 | 241 | 241 |
| Indexed | `0000006800000029` | 295.54 | 10.14 | 241 | 241 |

Only one cold build per host completed, in different sessions.
The indexed host took 2.16 s longer. The first warm difference was
two ticks. Neither observation establishes a repeatable change.

Job `000000690000005f` rechecked both sets of files and executables,
then ran six alternating pairs on the existing disk caches. All 12
commands reused 241 modules and rebuilt zero. Each output matched
its complete cold Hunk. All 16 self-build logs agreed by phase after
removing elapsed times.

| First host | Reference, s | Indexed, s | Saved, s |
|---|---:|---:|---:|
| Reference | 9.88 | 10.38 | −0.50 |
| Indexed | 9.92 | 9.76 | +0.16 |
| Indexed | 9.90 | 9.68 | +0.22 |
| Reference | 10.12 | 9.64 | +0.48 |
| Reference | 9.92 | 9.72 | +0.20 |
| Indexed | 9.88 | 9.62 | +0.26 |

Warm medians were 9.91 s and 9.70 s. The median paired saving was
0.21 s (2.1%), with five wins in six pairs. The medians by order
were 0.20 s with reference first and 0.22 s with indexed first.
This is evidence for a small warm benefit in one session.

### ApolloInvaders and controls

Both game sources were assembled afresh with the same Rust CLI
(SHA-256 `98dd610c659efe6d5a427f4780ef62c63d5db4983e080591a8de56124b51ab24`).
They produced the same 147,704,096-byte Hunk with 26 segments and
1,732 relocations, SHA-256
`c4f90899b53cbe079c548702122aae9808bee081d028deab9d0b0a2f909e83d0`.
Each game session rechecked all 330 assets and the full reference
on disk. A separate job compared each new output with that reference
through EOF. All eight controls per host also matched their complete
Rust outputs. The normalized logs agreed for each workload.

The two calls to `findGlobalModule` are in the dependency loops
of [initialization](../../native/motorola68000/amigaos/assembler/modules/producer.asm)
and [cache reuse](../../native/motorola68000/amigaos/assembler/modules/producer_cached.i).
On Motorola input the game log reported one module rebuilt
(`compat.mot`). On converted input it reported zero rebuilt. Both
reported zero reused. These games check for regressions with little
module work. They do not reproduce the self-build's dependency load.

The first two sessions ran different inputs in opposite order.
The next two sessions used the same game input for both hosts.
Each entry below gives the assembly job ID and command time.
All eight comparisons succeeded.

| Epoch | First job | First host and input | Seconds | Second job | Second host and input | Seconds |
|---|---|---|---:|---|---|---:|
| 103 | `000000670000006e` | Indexed converted | 45.42 | `000000670000009b` | Indexed Motorola | 65.58 |
| 106 | `0000006a00000054` | Reference Motorola | 63.98 | `0000006a00000084` | Reference converted | 46.26 |
| 107 | `0000006b00000054` | Reference converted | 44.50 | `0000006b00000081` | Indexed converted | 45.10 |
| 108 | `0000006c00000054` | Indexed Motorola | 64.94 | `0000006c00000083` | Reference Motorola | 66.24 |

Each host ran first once and second once on each input. Compare
positions across sessions by subtracting indexed seconds from
reference seconds. Positive numbers favor the index.

| Game | Reference median, s | Indexed median, s | Saved when both first, s | Saved when both second, s |
|---|---:|---:|---:|---:|
| Motorola | 65.11 | 65.26 | −0.96 | +0.66 |
| Converted | 45.38 | 45.26 | −0.92 | +1.16 |

Both comparisons change sign with position. With two samples per
host per game and different epochs, neither game shows a clear
benefit or regression. The earlier 65.62 s converted observation
used a different release.

The two self-build jobs started with identical free fast memory
(1,471,655,584 bytes). At equal game positions it differed by at
most 88 bytes between hosts. These are launch snapshots. Peak
owned memory was measured separately on the 68020 guest above.

Across epochs 102–108, 34 successful jobs yielded 40 verified
commands including controls. The final comparison was
`0000006c00000098`. The unacknowledged submission and interrupted
cold build are excluded. Repeated changes of epoch limited the
number of safe long runs. Only the repeated warm commands reached
five pairs. Keep the index experimental pending independent warm
sessions and more cold pairs.
