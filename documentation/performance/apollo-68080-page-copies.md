# Apollo host page copies on Core 13083

The [earlier scalar trials](apollo-68080-readers.md) used Core 13062.
This experiment starts from the [guarded release](apollo-68080-package-growth.md#guarded-release-on-the-a6000)
at `01a63df7b46e930e56035b9227f6e2fa651ebf34` on the isolated optimization
branch. Its original fetched decoder base remains
`43ae3d679beed988d3857d052208fd3bf3a768dd`. No later decoder work is
part of this comparison.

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
| Converted | `0000005e00000057` | `0000005e0000006a` | 14.54 | 27.02 | 46.00 | 46.16 |
| Motorola | `0000005e00000084` | `0000005e00000099` | 26.86 | 32.60 | 66.16 | 66.30 |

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
