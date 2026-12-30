# Apollo host scalar reader experiment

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
A6000 timings for these workloads remain open.

## First scalar candidate, Core 13062

After the owner reported a reboot, the server identified epoch 57. A new
`ApolloControl CO` returned 13062 (job `0000003900000019`). The owner
confirmed the configuration was unchanged. All observations below use
the new boot, fresh transfer checks and a separate RAM workspace.

The [reader selection](../../native/motorola68000/amigaos/vm/exprvm/values_runtime.asm)
binds the same alias at assembly time. Both implementations share the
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

The [reader probe](../../native/motorola68000/amigaos/tests/exprvm/reader_probe.asm)
varies the starting byte through 0–255, the bound from one byte behind
the cursor through five ahead, the incoming X bit and the width. The
[sequential model](../../crates/opforge-asm/src/tests/native_68080_readers.rs)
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
| ExprVM LE16 | 224.28 (223.95–231.57) | 117.60 (117.50–118.08) | 117.75 (117.55–118.45) |
| ExprVM LE32 | 522.24 (521.69–522.52) | 139.09 (138.99–139.96) | 107.21 (107.01–108.15) |
| EXVM byte | 43.29 (43.24–43.40) | same | 54.13 (53.99–54.77) |
| EXVM target | 128.36 (128.24–130.58) | same | MOVEX.W 128.35 (128.10–133.45), MOVZ.W 128.70 (128.22–132.78) |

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
