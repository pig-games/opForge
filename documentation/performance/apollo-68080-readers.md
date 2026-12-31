# Apollo host scalar reader experiment

The scalar reader trials below have ended. Subsequent host work uses
the [compact package and ordered lookup](apollo-68080-package-growth.md)
as its reference. The `OPFORGE_NATIVE_68080` switch remains a build-time
choice independent of the assembly input. The shared preparation changes
run on an ordinary 68020.

## Pinned baseline, 30 December 2026

The optimization branch starts at `43ae3d679beed988d3857d052208fd3bf3a768dd`,
the fetched tip of `origin/codex/current-68080-decoder-recovery`. At this
revision the profile only adds the CPU check and its diagnostic. Both
executables contain the same VM implementation. The [experiment
plan](../plans/native-68080-optimizations.md) sets the order of work.

The A6000 reported Core 13062 through `ApolloControl CO`. The hardware
handoff identified EXP48.28 and ApolloOS 9.9.21b. Exec reported 51.3
and attention flags 42111. The paired AmigaCtl 10 trusted fixture session
used epoch 55. Each of two fresh 8 KiB preflight files matched on two
independent downloads. The transfer probes read back both bootstraps and
all 414 fixed source files in a private RAM directory.
The earlier [qualification matrix](../../scripts/hardware/68080/core13062.md)
covers different executables.

### Fixed self-build

| Release host | Job | Cold, seconds | Warm, seconds | Cold rebuilt | Warm reused |
| --- | --- | ---: | ---: | ---: | ---: |
| 68020 | `000000370000047b` | 268.72 | 7.96 | 240 | 240 |
| 68080 startup check | `00000037000004a4` | 267.00 | 7.98 | 240 | 240 |

These are single observations. They establish neither a median nor a
speedup. Timings use the CLI's `Finished` interval, excluding transfer,
staging and verification. Each host used its own fresh source copy, a
65,536-byte Shell stack, `--no-env --rebuild src` and then `--no-env src`
with the same objects. The workload carried no host define. Removing
the first output after verification forced the warm build to emit a
new file. Cold reused zero modules and warm rebuilt zero.

Each invocation returned zero and produced fresh start and completion
records tied to its run. All four 514,204-byte Hunks matched the current
release Rust oracle byte for byte, including relocations. The SHA-256
was `ebc13e3020429c807103184036a39c22d59001d765f3d5e91bbd2c8105e07417`.
This is the frozen performance corpus, separate from a self-build of
candidate sources. Its 414-file manifest SHA-256 was
`8b9bad84cd16c3768f23f6257bb11cda0992595b2e18d93b9bdb34b674552404`
over a compact, key-sorted JSON mapping of `new-self/src/` paths to
lowercase SHA-256 strings.

### Reproducing the bootstraps

Build at the pinned revision in a fresh output directory with Rust
1.100.1, Cargo 1.100.1 and the locked workspace. The standalone
executables embed the same three packages from a 20-package catalog.

```sh
cargo build --release --locked -p cli --bin opforge
cargo build --release --locked -p asm --example build_native_packages
target/release/examples/build_native_packages --out-dir /tmp/of-base020 \
  --standalone --embed 68020 --embed 68080 --embed 6502
target/release/examples/build_native_packages --out-dir /tmp/of-base080 \
  --standalone --embed 68020 --embed 68080 --embed 6502 -D OPFORGE_NATIVE_68080
```

| Host | File bytes | Entry + code | Data | BSS | RELOC32 sites |
| --- | ---: | ---: | ---: | ---: | ---: |
| 68020 | 3,014,440 | 482,352 | 2,505,044 | 97,828 | 6,722 |
| 68080 startup check | 3,014,500 | 482,372 | 2,505,080 | 97,828 | 6,723 |

The catalog SHA-256 was `918540fa1ba4a6b063af485e4b8bab7ff99f5c47ffe6c11ec94d19e7416a86f3`.
The executable SHA-256 values were
`ee6d62ae3ba557d0dca6a39807a8a8cee17189e581ac496b037127b75ddfb1b9`
and `04ccd6841b3d9c59db4e29f16440a0509a6a6e0b8f7cc2c4332803bc4d5d3575`,
respectively. The default library build also succeeded in both profiles.
Its runtime library was identical. Static allocations above exclude owned
heap. Owned-memory measurements require a separate instrumented run.

### Game input compatibility

The historical Motorola and converted ApolloInvaders inputs each contain
143 retired AMMX instructions and four superseded floating-point forms.
The pinned Rust assembler rejects both. Keep these originals as diagnostic
controls. Do not compare current-ISA build times with historical game medians.

Two separate assembly-only workloads replace those 147 lines apiece with
accepted forms, retaining the 330 original binary inputs (147,173,361 bytes).
The replacements exercise current instruction selection and do not claim
gameplay or arithmetic equivalence. Neither game is run. With a 68080 target
the Motorola `vasm-speed` and converted opForge sources both assemble under
Rust to the same 147,704,096-byte Hunk with SHA-256
`c4f90899b53cbe079c548702122aae9808bee081d028deab9d0b0a2f909e83d0`.
The [first A6000 game baseline](#real-game-inputs-and-interrupted-job)
uses these same two assembly workloads.

## First scalar candidate, Core 13062

After the owner reported a reboot, the server identified epoch 57. A new
`ApolloControl CO` returned 13062 (job `0000003900000019`). The owner
confirmed the configuration was unchanged. All observations below use
the new boot, fresh transfer checks and a separate RAM workspace.

The reader implementation and its direct tests are preserved at
`001fff911b12af15244cbd649b087d9b4e7aad8c`. In that checkout,
`vm/exprvm/values_runtime.asm` binds the same alias at assembly time.
Both implementations share the
width check and short-read path. Neither adds a runtime selection or an
indirect call. The candidate replaces 19 local BSR.W sites with direct JSR
imports. The shared change adds 40 code bytes and 19 relocations to the
ordinary executable. Selecting Apollo instead of its corresponding baseline
adds 36 code bytes and 19 relocations. Data and BSS sizes stay fixed within
each profile. Rebuilding the generic host after adding the Apollo provider
reproduced the entire generic wide-load Hunk.

| Candidate | File bytes | SHA-256 |
| --- | ---: | --- |
| 68020 wide loads | 3,014,556 | `a703111c41ec3f1b994f8213490bed0ab7252117aede2663e792a7e43ef7bcd5` |
| 68080 MOVZ and MOVEX | 3,014,612 | `8bd00b595d6960c900ae31f4c412997cc5477d219416df6ccb54beffa755fb8b` |

### Contract observations

The probe in `tests/exprvm/reader_probe.asm`
varies the starting byte through 0–255, the bound from one byte behind
the cursor through five ahead, the incoming X bit and the width. The
sequential model in `crates/opforge-asm/src/tests/native_68080_readers.rs`
predicts the status, partial result, preserved D2, XNZVC, cursor and limit.
A three-byte prefix of a long leaves the third byte in D1. A two-byte
prefix leaves the low word. Completing a word clears X. Both A6000 jobs
`0000003900000026` and `0000003900000033` returned all 10,752 observations
exactly (258,048 bytes, SHA-256
`046b3c84535bfa0ef35dd11c98c6e0fd73e2478010fce15e531c59b1cfabc833`).
A 68020 FS-UAE guest independently matched the generic observations.

Job `0000003900000094` checked 19,584 further observations using 272 starts,
four bounds and two CCR seeds. It covered MOVZ.B and MOVEX.W/L from
(A4)+ to D1, MOVZ.W from (A2)+ to D2, both EXVM byte sequences and three
EXVM target sequences. A target outside the program fails after consuming
a complete word. A short target consumes nothing. MOVZ.B zero-extends
before setting N, so the EXVM comparison includes TST.B to restore byte
flags. The 391,680 returned bytes matched the independent model (SHA-256
`0508602219b9b3dbb94a79677750eb9f8109a7116c25c8f569634037007bfe2a`).

### Isolated reader time

Job `00000039000000a1` used timer.device ReadEClock (709,379 Hz) around
each loop. The six rounds cover all orders of the three variants. Two-way
comparisons alternate. Each sample traverses 256 consecutive operands
8,192 times, cycling start offsets 0–15 over repeated 0–255 input.
Every sample returned the expected 32-bit sum. Times include call, status
branch where applicable, sum and loop overhead. Entries are median
nanoseconds per operation with minimum and maximum.

| Operation | Pinned reader | Ordinary wide load | Apollo |
| --- | ---: | ---: | ---: |
| ExprVM byte | 75.14 (75.07–75.35) | 75.20 (75.13–77.60) | 75.68 (75.10–77.70) |
| ExprVM LE16 | 224.28 (223.95–231.56) | 117.60 (117.50–118.08) | 117.75 (117.55–118.45) |
| ExprVM LE32 | 522.24 (521.69–522.52) | 139.09 (138.99–139.96) | 107.21 (107.01–108.15) |
| EXVM byte | 43.29 (43.24–43.40) | same | 54.13 (53.99–54.77) |
| EXVM target | 128.36 (128.24–130.58) | same | MOVEX.W 128.35 (128.10–133.45), MOVZ.W 128.70 (128.22–132.77) |

Leave EXVM unchanged. The shared reader removes nested byte calls for
complete words and longs. Only MOVEX.L has a clear additional isolated
gain. The candidate remains experimental. A mixed-CPU warm-cache repeat
failed with exit 20 after successful cold output. The first instrumented
fixed build also failed, in source replay. Its counters and elapsed time
are excluded. No end-to-end gain has been established.

### Selection and cache follow-up

In the first checkpoint (`90dd6e723d234a5bf4161275b99bb107b58aeffb`),
the caller imported its provider through an include. In the small mixed-CPU
graph the second Apollo assembly failed at the end of the deferred caller.
Eliminating the exported status aliases did not fix that failure. Moving
the two conditional imports into the caller did. Keep the matching probe
imports checked against the real selector. Rebuilding both bootstraps,
both direct probes and the two external-package self-host targets gave
the same Hunk bytes as before this source change.

A 68020 guest used the ordinary bootstrap to build six fresh outputs from
one source graph and one store. Each Hunk and exit record matched the live
Rust proofs. The caller selected the reader at assembly time. Per-module
progress and aggregate cache counters agreed in all six phases.

| Profile assembled | Two ordinary modules | Reader and caller | Reused | Rebuilt |
| --- | --- | --- | ---: | ---: |
| Generic cold | Assembled | Assembled | 0 | 4 |
| Generic repeat | Reused | Reused | 4 | 0 |
| Apollo | Assembled | Deferred | 0 | 2 |
| Apollo repeat | Reused | Deferred | 2 | 0 |
| Generic again | Assembled | Reused | 2 | 2 |
| Generic repeat | Reused | Reused | 4 | 0 |

The [native pipeline](../plans/native-source-execution.md#sequential-pipeline-activation)
defers a foreign CPU directive to shared replay. Those two deferred modules
publish no private objects. Their generic objects remain eligible on the
switch back. The two ordinary modules have a profile-dependent constant
and an imported reference. The test checks their actual values in every
Hunk. The larger impact of deferred compilation needs a fresh self-build
on the A6000. This test never executes the selected 68080 code on FS-UAE.

## First release comparison and stop condition

Commit `001fff911b12af15244cbd649b087d9b4e7aad8c` built the same two
candidate Hunks as the first checkpoint. After a service restart and new
transfer checks, `ApolloControl CO` returned 13062 in epoch 59
(job `0000003b00000015`). Use the times below only to identify completed
runs. There are too few samples for a speed claim.

Jobs `0000003b00000079` and `0000003b0000008c` ran the baseline with its
startup check and then the candidate with the Apollo reader. The executables,
input sources, and independently rebuilt reference outputs were checked
by digest. Each job returned all eight complete binaries and fresh status
records. All 16 outputs matched Rust byte for byte. Progress logs matched
after removing times. The 68020 and 6502 cases exercised both host builds
on other targets.

| Control | Baseline seconds | Candidate seconds |
| --- | ---: | ---: |
| Small 68020 | 0.52 | 0.54 |
| Small 6502 | 0.48 | 0.46 |
| Instructions | 11.78 | 11.92 |
| Data | 8.80 | 8.86 |
| Macro bodies | 6.32 | 6.28 |
| Local symbols | 6.56 | 6.56 |
| Imports | 4.40 | 4.40 |
| Instruction forms | 16.92 | 17.20 |

Job `0000003b0000009f` completed the fixed build on the startup-check
baseline in 264.70 s cold and 7.94 s warm. All 240 modules rebuilt cold
and all were reused warm. Both 514,204-byte Hunks matched the frozen
workload's live Rust output, including relocations.

**Do not use the candidate as a bootstrap.** On the same fixed input,
job `0000003b000000c7` stopped with a Software Failure requester identifying
the candidate and exception `0x8000000A` (Line A). The owner rebooted.
There is no terminal receipt, valid timing or accepted output for this
run. An earlier unmodified baseline job `00000039000000df` also lacked a
terminal receipt. Its cause is unknown. Treat the two failures separately.

Regenerating the candidate with a listing and labels reproduced its entire
Hunk. All 19 JSR sites have a RELOC32 to the expected code entry (five
byte, ten word and four long). The three new instruction words begin at
code offsets `$B802` (`0E1C 1016`), `$B820` (`0E5C 1010`) and `$B83E`
(`0E9C 1010`). None starts with a Line-A opcode. The dialog alone does
not identify the faulting loaded segment or the cause. The isolated
observations cannot establish correctness of the complete executable.
Keep this experiment out of an integration build.

### Independent 68020 checks

A disposable 8 MiB Shell guest with a 65,536-byte stack ran both generic
release bootstraps on the same pinned source export, using external CPU
packages. The cold phase rebuilt all 240 modules. A one-character change
to the progress text rebuilt two and reused 238. The unchanged final
phase reused 240. All six 518,364-byte Hunks matched the live Rust oracles
for the corresponding inputs. Logs matched with elapsed times removed.

The 240 current OIC3 records agreed on module names and generations, object
sizes, 616 source records and 1,400 dependency references. The comparison
retained each source owner, path, length and guard, and each dependency's
ordinal, generation and object name. It ignored filesystem timestamps and
unused fixed-width padding. Every dependency pointed at the expected object
generation. A separate generic self-build of the candidate export rebuilt
241 modules cold and reused 241 warm. Both outputs matched Rust.
The EXVM one-step and postfix suite matched all 128 cases, including
truncated programs. These checks cover 68020 execution only.

Separate memory-instrumented builds ran all three phases on the pinned
export. Both matched the release outputs, module counts and dependency
records. The table shows identical values for the two generic builds.
Neither build reported allocation failures, residual live ownership or
telemetry errors. The counters exclude memory outside opForge's allocator.

| Phase | Peak owned bytes | Cumulative bytes allocated |
| --- | ---: | ---: |
| Cold | 5,463,104 | 271,439,792 |
| One source changed | 5,429,312 | 43,666,568 |
| Warm | 2,428,008 | 29,707,160 |

### A6000 control counts

The qualification handoff reported Core 13062 from `ApolloControl CO`
job `0000003d0000001a`. A separate two-file preflight on epoch 61
preceded job `0000003d000000cd`. That job ran the pinned 68020 bootstrap
sources with the gated memory and hotspot observers and six additional
`HOTSPOT_COUNT` counters. With all observers disabled, this source built
the exact pinned 68020 executable. The instrumented executable's SHA-256
was `356782025f8f08baec27ac0716bcb5938cda339f191fd3a6a051016d0e8f65d5`.
All eight fresh outputs (152,088 bytes) matched Rust. Every memory record
reported zero live bytes on exit and zero allocation failures. The
sampling period was 128, seed zero, E-clock 709,379 Hz. No instrumented
time contributes to a release comparison.

| Input | EXVM byte | Opcode | Target | ExprVM byte | LE16 | LE32 | Peak owned bytes |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Small 68020 | 3,675 | 2,787 | 1,313 | 145 | 26 | 0 | 515,920 |
| Small 6502 | 3,675 | 2,787 | 1,313 | 145 | 26 | 0 | 515,920 |
| Instructions | 1,024,125 | 778,335 | 368,685 | 49,160 | 2 | 0 | 2,909,048 |
| Data | 1,536,125 | 1,167,455 | 553,005 | 81,928 | 8,194 | 0 | 2,153,336 |
| Macro bodies | 257,504 | 195,699 | 92,698 | 11,852 | 1,038 | 6 | 2,172,216 |
| Local symbols | 2,163,813 | 1,639,255 | 770,453 | 131,104 | 32,770 | 0 | 2,055,544 |
| Imports | 1,082,469 | 820,055 | 385,429 | 65,568 | 16,386 | 0 | 1,334,936 |
| Instruction forms | 1,170,557 | 887,903 | 419,373 | 101,384 | 18,434 | 9,216 | 4,613,240 |

The EXVM byte counter includes opcode reads. Each opcode is counted after
a successful fetch. Target entries include the bounds check. ExprVM counts
helper entries, including nested calls in the original implementation.
Do not sum overlapping columns. Across these controls the LE32 reader
ran 9,222 times. This provides little opportunity for a measurable benefit
from the Apollo long load. EXVM fetched 5,494,276 opcodes and checked
2,592,269 targets. Expression compilation ranked first by estimated
exclusive time on the local-symbol and import controls. The next scalar
comparison therefore measures dispatch and target validation together.

## EXVM dispatch and target checks

After a connection interruption the server reported epoch 62. The last
job from epoch 61 still had a successful terminal record. A new
`ApolloControl CO` (job `0000003e00000015`) returned 13062, Exec still
reported 51.3 and a fresh pair of 8 KiB transfer tests passed. EXP and
ApolloOS release labels remain the last operator report.

Job `0000003e0000003b` ran four release versions of the actual EXVM
compiler in separate probe Hunks. The pinned control used the untouched
`43ae3d67` runtime. The first change expands the bounded target read at
its three direct users. The second keeps the relative handler table and
uses the full unsigned byte range, directing every unused slot to the
existing program error. The Apollo probe then replaces `MOVE.W` and
`ROR.W` with `MOVEX.W (A2)+,D2` at each of those sites, retaining the
initial clear. Comparing with a 68080-assembled control showed exactly
those three replacements in the whole Hunk.

ReadEClock at 709,379 Hz bracketed 96 repetitions of 32 expressions
per sample. Each interval includes harness setup for individual calls,
the complete EXVM execution and packing every result. It excludes
launch, an untimed correctness batch and file I/O. Eight rounds ran
each variant once, rotating the order and reversing the sequence
for the second half. All timings below are microseconds per expression.

| Version | Hunk bytes | Median | Minimum | Maximum |
| --- | ---: | ---: | ---: | ---: |
| Pinned 68020 | 193,648 | 104.94 | 104.70 | 105.54 |
| Inline targets | 193,676 | 102.50 | 102.39 | 105.74 |
| Inline targets and 256 slots | 193,952 | 99.05 | 98.77 | 102.89 |
| Same table with MOVEX.W | 193,952 | 98.98 | 98.83 | 99.49 |

Each invocation returned all 537 untimed and 3,072 timed results. All
4,006,272 bytes across 32 invocations matched Rust. Coverage included
the 228 undefined opcodes, exhausted budgets, truncated transfers, targets
at and beyond the limit, postfix programs, string boundaries, syntax and
structure fields. Each ordinary 68020 probe also matched all 125,196
bytes in a fresh FS-UAE guest.

Both shared changes together reduced the median by 5.61% and beat the
pinned implementation in all eight rounds. The Apollo substitution won
five of eight comparisons against that version, with a median difference
of only 0.07 µs. Leave it out. Only the shared version merits a full
release comparison. This result measures the compiler in isolation.

The shared trial restores the pinned ExprVM, removes the two reader
providers and their 19 import sites, and retains the six-phase
[profile cache proof](../../crates/opforge-asm/src/tests/native_68080_incremental.rs)
using the existing test-only conditional imports. The standalone
68020 host grows by 304 bytes to 3,014,744 bytes
(`e6cafb67b902ae540fd839919abb800af9f9b0cfbf6c57e0a3eb57dbe868fc5f`).
The 68080 profile grows by the same amount to 3,014,804 bytes
(`b061af4bf1d124733ffa10cf093e98c2683839c845b9b3423e6c00b4d6d46336`).
The only profile difference remains the original startup code. All 20
external packages match the pinned build in both configurations.

## Shared EXVM release trial

The measured implementation is `17fc76e68cf1dda7a6b6f2ef9f24496c63ba195e`.
The [extra call-limit tests](../../crates/opforge-asm/src/tests/native_exvm_calls.rs)
in `4c5254f6c254c9d312cff26ec9900db15afc4e9e` leave the executables unchanged.
Both arms here use the 68020 profile. The candidate adds 304 bytes of
code, increasing the loaded allocation from 3,085,224 to 3,085,528 bytes.
Both have 6,722 relocations, 2,505,044 data bytes and 97,828 BSS bytes.

### Single A6000 observations

| Workload | Epoch | Pinned, s | Trial, s |
| --- | ---: | ---: | ---: |
| Fixed cold self-build | 62 | 265.42 | 265.96 |
| Same objects, fresh warm output | 62 | 7.98 | 8.02 |
| Instructions | 63 | 11.86 | 12.32 |
| Data | 63 | 8.84 | 9.04 |
| Macro bodies | 63 | 6.24 | 6.32 |
| Instruction forms | 63 | 17.12 | 17.58 |
| Local symbols | 63 | 6.54 | 6.54 |
| Imports | 63 | 4.40 | 4.30 |
| Small 6502 guard | 63 | 0.48 | 0.46 |
| Small 68020 guard | 63 | 0.52 | 0.52 |

Jobs `0000003e00000083` and `0000003e000000ab` returned four exact
514,204-byte Rust Hunks, each cold run rebuilding all 240 modules and
each warm run reusing all 240. A subsequent transfer was interrupted.
After a fresh preflight and Core 13062 check (`0000003f00000018`),
jobs `0000003f00000075` and `0000003f00000088` returned eight exact
control files each, totalling 152,088 bytes per host. The summed CLI
times were 56.00 and 57.08 seconds. These single pairs do not establish
an end-to-end benefit. The epochs measure different workloads and
must remain separate.

### Real game inputs and interrupted job

After a second interruption during transfer (`0000003f00000185`, no
assembler launch), local recovery and the AmigaCtl 11 update, two fresh
8 KiB files passed two readbacks each before and after the Core 13062
check (`0000004200000019`). Exec still reported 51.3. The server reported
epoch 66. A read-only survey found all 330 assets on the card. Job
`0000004200000076` checked each file against the host size and BLAKE2s
during the card read and again from its private RAM copy.

Pinned job `00000042000000b2` took 85.70 seconds for Motorola and
65.48 seconds for the converted source. Both reported exit zero and
fresh completion. A separate verifier read every byte of each Hunk on
the A6000. Both lengths and BLAKE2s digests matched the entire Rust
oracle, including 1,732 relocations. The digest was
`e425a692a7089f1321678034621cdf72729a9a448ff04fef2e2dcf59f1439bf1`.
The CLI times exclude this reread.

The connection dropped during trial job `00000042000000f5`. On epoch
67 the server reported the same job ID and fixture digest with no
worker. The 57-byte log contained only the startup line. No phase was
verified. The first assembly and its subsequent file check cannot be
distinguished from that evidence. Releasing the stale marker by exact
ID preserved the log and returned `released`, code −1. Latest status
was then idle. Exclude the whole trial. The cause remains unknown.
This host contains neither the earlier ExprVM trial nor Apollo-only
instructions. Keep this interruption separate from the Line-A alert.

### Ordinary 68020 guest

In the 8 MiB profile all 14 phases returned fresh start, completion and
exit records and exact Rust output. Release and instrumented hosts
assembled the fixed 240-module input cold, after one edit and warm.
The 518,364-byte Hunks and timing-normalized logs matched within each
pair. The edit rebuilt two modules. The last run reused all 240. All
four stores agreed on the normalized module records, including 1,400
dependency references and 616 source records. A separate cold and warm
build of the trial sources matched the 518,668-byte candidate oracle.

| Fixed input | Peak owned bytes in both arms | Total allocated bytes in each |
| --- | ---: | ---: |
| Cold | 5,463,104 | 271,439,792 |
| One edit | 5,429,312 | 43,666,568 |
| Warm | 2,428,008 | 29,707,160 |

The instrumented builds freed all owned bytes. The two game assemblies
also passed byte-for-byte comparison in a 74 MiB 68020 guest with
`cpu_speed = max`. The two earlier default-speed timeouts supply no
results. These emulator runs support 68020 correctness only.

## Shared predicate and call checks

The replacement at `1686f4de8a2065bc8ea66eb9d7d0415a63caea95` removes
the dense dispatch table. It retains the bounded LE16 helper. A target
needs two remaining bytes, so the cursor must be strictly below end − 1.
The successful opcode read guarantees that end − 1 exists. A peek fetches
and charges its successor exactly once. A conditional jump uses the usual
target validation on both outcomes. Other bytes go to the complete opcode
decoder, including reserved values.

Short call stacks cannot contain 17 prior entries for the same target.
Check the absolute limit first and count matching entries only when the
stack can reach that threshold. A repeated predicate at a validated token
cursor needs only its kind. Only a cache miss spills the selector. A miss
can now use four more stack bytes for a nested return address.

### Why these checks

The existing hotspot macros counted the following events on a separate
diagnostic build. A comparison is one test against an active call target.
The full scan column sums stack lengths. Each measurement had exact output.

| Workload and job | Calls | Full scan | Actual comparisons | Token hits / reads |
| --- | ---: | ---: | ---: | ---: |
| Eight controls, `00000043000000bc` | 847,678 | 5,946,422 | 409 | 1,883,562 / 1,997,922 |
| Fixed cold, `0000004400000085` | 2,158,193 | 15,665,384 | 399,286 | 4,950,971 / 5,255,582 |
| Fixed warm, same job | 9,085 | 67,103 | 0 | 21,379 / 22,823 |

Core 13062 was read again on epochs 67 and 68 in jobs
`0000004300000023` and `0000004400000018`. Each probe compared four
release Hunks in eight balanced rounds. The timed loop used 96 passes
over 32 expressions. Each invocation also returned the untimed contract
cases. All output records were compared byte for byte. Times are
microseconds per expression from the 709,379 Hz EClock. Compare rows
within a job. Each job has its own layout and untimed inputs.

| Job and checks per invocation | Kernel | Median | Min–max | Median absolute deviation |
| --- | --- | ---: | ---: | ---: |
| `0000004300000070`, 567 | Pinned | 105.10 | 105.01–105.85 | 0.07 |
| Same | Skip impossible scans | 92.04 | 91.98–95.96 | 0.06 |
| `0000004300000080`, 640 | Same scan guard | 91.79 | 91.66–93.20 | 0.10 |
| Same | Also reuse cached kind | 87.87 | 87.76–96.27 | 0.09 |
| Same | Also MOVZ.B and MOVEX.W | 87.84 | 87.70–88.40 | 0.10 |
| `000000440000004b`, 639 | Scan guard and cached kind | 90.24 | 90.07–102.65 | 0.10 |
| Same | Also fetch after peek | 81.19 | 81.03–83.49 | 0.08 |
| Same | Also shorten target and return checks | 80.31 | 80.20–80.79 | 0.10 |
| `00000044000000b8`, 800 | Shared version | 82.93 | 78.90–91.03 | 4.01 |
| Same | Only change the host CPU check | 79.54 | 78.91–87.90 | 0.60 |
| Same | DBNE.L and DBRA.L at conditionals | 81.49 | 78.07–86.84 | 3.38 |
| Same | Also at jump, call and return | 83.11 | 78.09–87.15 | 3.81 |

Job `000000430000003c` verified 19,584 load and target observations.
MOVZ.B cleared N for high bytes. A separate raw D7 counter test
(`0000004400000078`) verified all 3,072 records for DBRA and DBNE,
both widths, both directions, 12 counter values and all 32 initial CCRs.
The VM test included budgets spanning 16 and 32 bits. Neither the load
substitutions nor the long counters provided a reliable additional gain.
Keep both out of the selected implementation.

### Release measurements

The shared change adds 12 bytes of code. The ordinary executable is
3,014,452 bytes with 6,722 relocations, 2,505,044 bytes of data and
97,828 bytes of BSS. Its SHA-256 is
`87ba5593130b0498525b6c21b6233a5296ccae3ce8904241413b5673c4cbbf2e`.
The 68080 build is 3,014,512 bytes with SHA-256
`1a21647e9f98fd703520a2606500c396d7818528c9b5540d03bf05cd94cc576a`.
The existing startup check accounts for the difference between profiles.
All 20 external packages matched the pinned build in both profiles.

Jobs `00000044000000d8` and `00000044000000e7` took 55.36 and 54.52 s
summed across the eight controls. Each output and timing-normalized log
matched. The next connection failed before a self-build submission.
The server epoch changed and the previous private RAM stamp was absent.
Neither the epoch 67 to 68 transition nor this one had a witnessed reset.
Keep the single pair separate from subsequent runs.

### Interrupted fixed self-build

On epoch 69 both two-file preflights passed and job
`0000004500000018` returned Core 13062. Job `0000004500000059`
checked the 414 fixed files by length and digest while reading the SD
card and again from private RAM. Job `0000004500000076` ran the pinned
generic release. The cold and warm times were 263.10 and 7.98 s.
Both 514,204-byte outputs matched the live Rust file. The cold pass
assembled 240 modules and the warm pass reused all 240.

Job `000000450000008c` used the ordinary 68020 candidate from
`1686f4de`. The last confirmed running status was at 210.62 s.
After a connection refusal the server reported epoch 70. Its stale
job marker matched the original ID and fixture digest. AmigaCtl 11
confirmed the absent worker, released only that marker with code −1
and returned to idle. The retained 83-byte log contains the startup
and cold Shell markers. The latter precedes the call into AmigaDOS.
There is no return, verified phase, fault location or timing for this
candidate. The interruption prevents a paired comparison. Exclude this
executable from further A6000 runs pending investigation.

The [predicate batch](../../crates/opforge-asm/src/tests/native_exvm_predicates.rs)
pins 97 native boundary cases. The live Rust check distinguishes two
existing differences in error precedence on malformed programs. At
four exhausted peeks with no next byte, Rust reports a missing End and
native charges the fetch first. At five deep call boundaries native
reaches its own depth limit before Rust exhausts the step budget. These
are separate from the eight success cases, whose expected postfix comes
from the live Rust expression parser.

## Disposition of the host trials

The package work uses the EXVM implementation from
`43ae3d679beed988d3857d052208fd3bf3a768dd`. The last eight-byte trial
did not establish a repeatable advantage in complete builds. Its measurements
remain below for comparison. No trial code or run-time selection is needed
to use the [new package layout](apollo-68080-package-growth.md).

## Isolating the recursion check

The shared 68020 trial at `132ff3c8ad15ac3c07853628659265c9520fb511`
keeps just the eight-byte comparison and branch in EXVM's CALL handler.
The existing loop rejects a call on finding 17 prior frames for that
target. Up to 16 total frames, even a stack made entirely of matches
cannot trigger that error. The trial skips the loop only in that case.
Target validation, the 512-frame bound, frame writes and the step budget
remain in place. At 17 frames or more it still counts matching targets.
The predicate and opcode paths are the pinned versions.

An independent linked-image check followed the branch to the original
frame write and enumerated all 131,071 match patterns at depths 0–16.
The release 68020 Hunk grew to 3,014,448 bytes, SHA-256
`349de7a072e277a9db8976fecf02ff473f20bda94b01dc923f2d61bf4976b15e`.
The 68080 profile yielded 3,014,508 bytes, SHA-256
`2e90fbbe3be1ccf68bd6c0e1407e48e39688c5e2778e8625fa61b81c337c7cda`.
Both retained the pinned data and BSS sizes and the same 20 external
packages. All profile decisions are made at assembly time. The eight
bytes implement the algorithm in both profiles.

### Isolated A6000 comparison

On epoch 70, after a fresh transfer check, job `000000460000002a`
reported Core 13062. AmigaCtl 11 reported Exec 51.3. EXP48.28 and
ApolloOS 9.9.21b are from the last operator report. Two eight-pair
jobs exchanged the order of the arms. Each invocation checked 664
boundary and expression cases and ran 96 repetitions of 32 timed
expressions. Both jobs returned all expected records. Times are
microseconds per expression from the E-clock. MAD is the median
absolute deviation within that arm and job.

| Job | Arm | Median | Range | MAD | Faster pairs for trial |
| --- | --- | ---: | ---: | ---: | ---: |
| `0000004600000050` | Pinned | 109.442 | 107.922–340.338 | 1.490 | |
| Same | Trial | 96.270 | 94.197–221.869 | 1.986 | 7/8 |
| `0000004600000060` | Pinned | 105.448 | 105.263–105.939 | 0.048 | |
| Same | Trial | 92.287 | 92.171–92.471 | 0.100 | 8/8 |

The second job's median fell by 12.5%. The first job was much noisier.
These measurements isolate a shared EXVM change. An end-to-end benefit
requires separate release measurements.

### Game results and the interrupted baseline

Job `0000004600000097` matched all 330 files and 147,173,361 bytes
from the SD volume and again from private RAM. Both fresh Desktop
assemblies produced the same Hunk as the [earlier game
comparison](#game-input-compatibility). The A6000 used a fresh workspace
and 65,536-byte Shell stack for each assembly. Each invocation verified
the tool, start and completion records, zero return, output size and
BLAKE2s over the complete file, then reclaimed its own scratch.

| Converted, epoch 70 | Job | Prepare, s | Link, s | Finished, s | Job with verification, s |
| --- | --- | ---: | ---: | ---: | ---: |
| Pinned 68020 | `00000046000000b4` | 55.18 | 6.56 | 65.62 | 267.28 |
| Eight-byte trial | `00000046000000c9` | 54.80 | 6.58 | 65.20 | 267.30 |

Both output digests covered 147,704,096 bytes including the relocations.
The logs agreed after removing times. The 0.42 s reduction in the
assembler's own interval is a single comparison. It does not establish a
repeatable gain or distinguish an order effect.

The next job, `00000046000000de`, ran the **pinned 68020 baseline** on
Motorola syntax. The last confirmed active sample was at 60.20 s.
The next status read timed out and the operator reported a crash.
The server subsequently reported epoch 71, the same job ID and fixture
digest, and no worker. Releasing just that stale job returned code −1
and restored idle. The retained 82 bytes contain startup and the
pre-launch Shell marker. There is no return marker or verified
output. The 69-byte result length is consistent with the header alone.
Do not treat the later elapsed value on the abandoned marker as a
timing. The trial did not run on the Motorola input.

### What the interruptions establish

| Observation | Evidence and limits |
| --- | --- |
| Epoch 57 pinned startup-check job | Lost completion. No confirmed fault location. |
| Epoch 59 reader trial | Line-A requester named the task. The photograph lacks a reliable complete PC and segment base. |
| Epoch 62 transfer | Submission interrupted. No accepted job ID in the host records. |
| Epoch 63 transfer | Reboot reported during a copy and verification fixture with no assembler command. |
| Epoch 66 game trial | Startup only. Neither assembly nor the subsequent file check has a completion record. |
| Epochs 67 to 68 and 68 to 69 | Service epoch changes observed between jobs. No witnessed reset in either interval. |
| Epoch 69 self-build trial and epoch 70 pinned game | Both logs end before the Shell return marker. Startup, assembly and the assembler's own I/O remain indistinguishable. Neither log establishes that the separate output reread began. |
| Epoch 72 to 73 | The disk copy finished. The service became unavailable before game submission. No witnessed reset. |
| Epoch 73 to 74 | The pinned disk run returned zero. Its separate verifier had reread 80 MiB when progress stopped. The operator saw an automatic restart without an alert and could not distinguish a desktop restart from a full reboot. The recovered file matched every section of the Rust output. Exclude the interrupted job from timing statistics. |
| Epoch 74 to 75 | The historical Motorola assembly had exited. The fifth readback job `0000004a000003d5` returned success, an 84-byte log and a 115-byte result. The host verified both before losing contact. The next epoch reported that same ID and fixture as abandoned with zero log bytes. No sixth job had been submitted. |
| Epoch 75 to 76 | The indexed game completed. Readback job 17, `0000004b000002ba`, had been accepted. After the crash the daemon no longer knew that job and reported the verified job 16 as abandoned. Only that exact stale marker was released. All 18 sections passed in epoch 76. |
| Epoch 76 to 77 | A read-only check of the assets and saved files finished in `0000004c0000029b`. The next identity request failed before staging. Epoch 77 retained that successful terminal job. The earlier [one-bit output difference](apollo-68080-package-growth.md#excluded-game-output) persisted. |
| Epoch 77 to 78 | Cold self-build `0000004d000001ea` was interrupted during assembly. The last status showed 121.40 s elapsed. The guarded release preserved the wrapper log. A read-only recovery in `0000004e0000002e` found 7,837 bytes of assembler output with 79 assembled modules and the start of module 80, `opforge.assembler.symbols.imports`. There was no exit code, final Hunk or warm launch. Exclude both phases. |
| Epoch 78 to 79 | Motorola assembly `0000004e000001f2` had returned zero. The separate comparison job `0000004e00000208` was running at 8.10 s. After the crash the daemon retained the previous successful assembly and twice reported the comparison as unknown. No marker needed release. After the reference and inputs were rechecked, job `0000004f000001ba` compared both saved Hunks through EOF. |
| Epoch 79 to 80 | Cold self-build `0000004f000001d2` used the same three-target executable as the two verified games. The last running status showed 193.04 s elapsed. Recovery job `000000500000002e` found 3,045 bytes of assembler output with 34 assembled modules and the start of `opforge.assembler.values.values`. The exit marker, final Hunk and warm launch were absent. All 428 input files and the ownership marker matched after the crash. Exclude both phases. |
| Epoch 80 to 86 | The fixed disk self-build and its full verification finished before the first of the planned idle windows below. Each window retained the preceding job's exact successful record. |

Both recovered self-build logs agree through their last lines with the
completed 68020 guest log after replacing elapsed times. This places both
interruptions inside the assembler command. A log prefix recovered after
a crash can omit buffered output. The last line does not identify a
faulting operation or distinguish computation from file access.

The last healthy host observations for the changes to epochs 78, 79 and
80 were 23:00:25.987, 23:18:36.715 and 23:36:38.290 UTC. Those gaps
were 18 minutes 11 seconds and 18 minutes 2 seconds. They bracket different
operations, including a separate file comparison in the middle. They do
not establish an exact reboot period.

In the series beginning with epoch 72, the gaps between the last healthy
job status observations for the first eight losses were approximately 18,
36, 54, 36, 18, 18 and 18 minutes. This pattern was recognized after the
fact. During the predicted windows neither agent launched jobs or
polled the A6000. The table shows UTC observations, beginning
on 30 December and continuing on 31 December 2026. The first interval
starts at completion of receipt collection. Subsequent intervals start
with a separate status check.

| Epoch change | Last observation | Next observation | Unchanged terminal job |
|---|---:|---:|---|
| 80 to 81 | 23:51:28.540 | 23:56:13.818 | `000000500000007e` |
| 81 to 82 | 00:11:12.530 | 00:14:02.966 | `00000051000000bd` |
| 82 to 83 | 00:28:50.610 | 00:32:18.656 | `00000052000000c4` |
| 83 to 84 | 00:47:04.110 | 00:50:23.500 | `00000053000000c4` |
| 84 to 85 | 01:03:53.570 | 01:13:37.035 | `00000054000000ac` |
| 85 to 86 | 01:22:25.211 | 01:26:29.261 | `000000550000006b` |

Every listed window saw an epoch change. Apart from the epoch, only
reported free fast memory varied. The disk free counts stayed the same
within each pair. The observations rule out an active test job as a
necessary condition for these crashes. They do not time the events to
the second, identify their cause or establish that a crash occurs every
18 minutes.
Keep a buffer around the projected windows and recheck the core, files
and last terminal job before resuming.

In epoch 86, `0000005600000029` completed the disk and reference
check. At 01:31:38 UTC a submission of the `b670d689` reference build
stopped replying before returning an ID. The exact 1,493,865-byte
fixture was verified locally. Neither the 180-second submission timeout
nor five subsequent identity timeouts through 06:08 UTC establish a
launch or a new epoch. Exclude that attempt. This interruption began
outside the projected interval.

A later Smart Filesystem requester on `DH19` reported block 10452.
It expected `4E444320` (node container) and found `4F424A43` (object
container). The public ApolloOS [block reader](https://github.com/ApolloTeam-dev/ApolloOS/blob/d08427416c7ce7676b06941d3a8994c9d05d69db/rom/filesys/SFS/FS/filesystemmain.c#L3877-L3938)
tests type before checksum and block address. See its [node](https://github.com/ApolloTeam-dev/ApolloOS/blob/d08427416c7ce7676b06941d3a8994c9d05d69db/rom/filesys/SFS/FS/nodes.h#L21)
and [object](https://github.com/ApolloTeam-dev/ApolloOS/blob/d08427416c7ce7676b06941d3a8994c9d05d69db/rom/filesys/SFS/FS/objects.h#L10) definitions.
The installed filesystem binary was not identified. The operator
confirmed that `DH19` is `Development:`, the benchmark volume, and
that dismissing the requester restored control without a reboot.
The time it first appeared is unknown. This is a separate filesystem
incident. It cannot identify a stalled job, explain earlier resets
or establish that previously checked files still match. At the
operator's request the retry used the existing verified disk reference.
The converted build and its full output comparison completed in epoch
86. Further disk timings appear in the [package study](apollo-68080-package-growth.md#guarded-release-on-the-a6000).

The pre-launch marker precedes the input/output handle check and
`SystemTagList`. It cannot establish that the assembler gained control.
Do not attribute all incidents to one executable or to one hardware cause.

The operator confirmed that an unexpected epoch change indicates a crash
on this installation. Count these incidents even when nobody saw the
transition. An epoch alone does not distinguish a Workbench restart from
a full reboot or identify a faulting instruction. The operator restarted
the machine for a software update before the epoch 72 check. Exclude
that known restart from the fault count.

After the guarded release of the rolled-back marker, the
[historical disk result](apollo-68080-package-growth.md#disk-observations-on-the-a6000)
matched the Rust reference across all 18 sections.
