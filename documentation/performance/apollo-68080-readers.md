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
