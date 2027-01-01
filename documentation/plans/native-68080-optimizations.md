# AmigaOS host optimization on Apollo 68080

This experiment is independent of 1.0 qualification. It changes how the
host runs the assembler. The target dialect, generated program, bytecode,
VM contracts and public ABI stay fixed. See the [pinned baseline and
fixed inputs](../performance/apollo-68080-readers.md) and the
[Core 13083 page copy experiment](../performance/apollo-68080-page-copies.md).

Keep instructions available on the 68020 in shared code, including
sequences that an Apollo host can fuse. Use conditional `.use` only for
implementations requiring 68080 instructions. Both arms bind the same
alias and ABI. The host choice is independent of the assembly target.
Adaptive storage remains shared across AmigaOS hosts.

## CLI defines and conditional imports

Use repeatable `-D NAME[=VAL]` (`--define`) for build selection. The standard
Rust and Native CLIs accept it. The native package builder forwards the
option to the standard Rust assembler configuration and records it in
`manifest.json` as `assembly_defines`. `OPFORGE_NATIVE_68080` selects the host
profile. Project `.cpu`, `--cpu`, and the selected target package
continue to control the assembled program.
[Standard CLI options](../../crates/opforge-cli-core/src/cli.rs)
· [Native package builder](../../crates/opforge-asm/examples/build_native_packages.rs)

| Build define | Executable | Implementation selection |
| --- | --- | --- |
| `OPFORGE_NATIVE_68080` omitted | 68020-compatible AmigaOS Hunk | Uses the shared VM implementation. |
| `-D OPFORGE_NATIVE_68080` | 68080 AmigaOS Hunk | Keeps the Shell startup check. The current EXVM trial also uses shared instructions. |

The host build and on-device self-host command use the same define.

```sh
cargo run -p asm --example build_native_packages -- \
  --out-dir /tmp/opforge-native-68080 -D OPFORGE_NATIVE_68080
opforge -D OPFORGE_NATIVE_68080 src --rebuild
```

The selector uses `.ifdef`, so omitting the define selects the generic build.
An explicit `-D OPFORGE_NATIVE_68080=0` still defines the symbol and selects
the 68080 build.

Compare scalar and AMMX candidates in temporary benchmark builds. Choose the
implementation per operation using release workload timings on the same
hardware. A selected AMMX routine can use a scalar path below a measured
crossover and handle partial tails exactly. Keep benchmark alternatives in test
harnesses or Git history.

Native carries the define list through module discovery and includes it in
the incremental configuration identity. Verify that alternating profile
builds against one store invalidates affected objects and that an unchanged
repeat build reuses its own objects.
[Native options](../../native/motorola68000/amigaos/cli/arguments.asm)
· [Incremental identity](../../native/motorola68000/amigaos/assembler/modules/incremental_key.i)

Select implementations at a stable import. The retired ExprVM experiment
at `001fff911b12af15244cbd649b087d9b4e7aad8c` used the same alias
and call sites with both CPU packages present.

```asm
.ifdef OPFORGE_NATIVE_68080
    .use opforge.vm.exprvm.readers_68080 as reader
.else
    .use opforge.vm.exprvm.readers as reader
.endif
```

Choose modules at existing call boundaries first. Keep the same public exports,
register and CCR contracts, layouts, diagnostics and ownership rules. Share
contracts and genuinely common source within the owning subsystem. Put the
conditional imports directly in the consuming module. The experiment with
those imports in an include failed a warm replay. Check both selections
against the same incremental store. For a private loop without an existing
import, select its owning module or leave it alone until a coherent seam exists.
The 68080 instruction patch should leave the generic executable's code, data,
BSS and relocations identical to the baseline with the same shared features,
including standard `-D` support and any integrated storage changes. Measure the
generic footprint of those shared changes independently.

Keep Apollo instructions in the selected 68080 implementation modules and
preserve the existing import boundaries and native source inventory. Qualify
same-alias conditional selection in Rust and Native before relying on it for
the product. Build both arms, use an absent inactive provider and a present
inactive provider with its own distinctive export and transitive dependency,
and inspect the active graph, stored objects and linked output. The static
boundary checker should still inspect both possible imports.
[Static boundary contract](../architecture/native-runtime-boundary-contract-v0_1.md)

The `68080` profile can use a single 68020-safe startup check before any
enhanced instruction. Use `ExecBase.AttnFlags` bit 10 where supported and return
a clear diagnostic on an unsupported host. Keep that check, its diagnostic,
and all CPU-specific code and state out of the generic executable. The
experimental library and its callers must match the host. A caller entering
an engine directly must satisfy its CPU precondition before entry. There is
no per-call CPU check, indirect dispatch or runtime fallback. An
attention flag alone gives no guarantee about OS preservation of high data
or vector registers. Verify the actual task switch, callback and library
boundaries before relying on any additional state. Do not change supervisor
or floating-point control state.

## Host selection and shared growth copies

[Shared memory growth][generic-memory] copies disjoint live allocations
in adjacent longword pairs and handles the final zero to seven bytes
individually. Both builds use the same loop. The original host-specific
copy used only ordinary instructions, so its separate module was removed.
The caller still owns allocation, publication and freeing.

The [host selector test](../../crates/opforge-asm/src/tests/native_68080_profile.rs)
supplies a test-only provider with `dbra.l` to exercise a real 68080 form.
On a 68020 FS-UAE guest the generic assembler built both import choices
with the other provider absent. Both matched the Rust reference. The
68080 executable returned exit 20 with the CPU diagnostic on that guest.
The [growth probe](../../native/motorola68000/amigaos/tests/assembler/memory_growth_probe.asm)
checks exact prefixes and zeroed spare storage across 19 counts, including
a copy of more than 65,536 eight-byte groups.

The original eight-byte AMMX copy trial used a retired instruction set.
Its measurements still help set priorities. One older 8 MiB workload spent
2.81 s in the entire allocation, copy and free scope. The 74 MiB profile
measured 0.35 s of emission copy and zero fill.
[See sizing and emission measurements](native-performance-diagnosis.md#inside-sizing-and-emission)

### Shared candidate filtering

The frozen 68020 package has 2,826 of 3,436 rows with none of the four
predicates tested by the candidate loop. Each sizing and emission pass
called the filter helpers 1.43 million times. Static row counts establish
an opportunity. The executed distribution determines the gain.

First test skipping the exclusion, operand-form and tuple-class helpers
when their corresponding row fields are zero. Preserve validation and guard
order for active predicates. Name-uniqueness can be skipped more broadly
only when the validated package demand index confirms absence for the
mnemonic and qualifier. Missing name observations cannot establish absence.
Keep the checked path for unindexed and malformed cases. This experiment
applies across host CPUs and can be measured independently of the 68080
profile. Reusing a selected recipe between passes has a larger semantic
surface because layout, operand values, fixups and package state can change.

### Ordinary 68020 code on an Apollo host, 17 December 2026

The [December PRM, page 103][dec-fuse] lists exact adjacent sequences the
68080 can combine into one operation. This can benefit the **default**
68020 host executable. Leave instruction order in assembled user programs
alone. Keep 68080-only forms behind the separate host build selection.

A source scan at `7d9edde5` covered 227 assembly files under `assembler`,
`vm` and `platform`, excluding filenames containing `68080`. It found
1,523 adjacent zero-and-load shapes (`moveq #0,Dn` followed by a byte or
word move into that register), 352 register copy and ALU/shift shapes,
41 immediate left shifts followed by indexed uses, and 521 pointer loads
followed by use of that address. These are static candidates. The scan
didn't expand macros, resolve conditional assembly or count executions.

**Keep existing pairs together.** Examples include the word result in
`encoding.findRegisterClass`, the register copy and shift in
`assembly.moduleEntries`, and the two long clears in
`assembly.initialize`. The unrolled 32-byte blocks in
`platform.paged_store` already put eight longword moves together.
[Independent issue][dec-issue] has different requirements from fusion.
Schedule unrelated register work between a pointer load and its use,
without splitting a documented pair or breaking a flag dependency.
No padding instructions are needed.

### Tested on both hosts

The [measurements](../performance/vm-efficiency.md#ordinary-68020-host-instructions-17-december-2026)
cover three cumulative changes to the common executable.

1. **Disjoint growth copies.** [Memory growth][generic-memory] uses
   paired moves only between separate live allocations. A [fused
   copy][dec-overlap] can fetch both longwords before either store.
   Keep the group count 32 bits because a block can exceed 65,536 groups.
2. **Address scheduling.** In [ExprVM][generic-values], `scalarValues`
   loads the base and shifts the index before calling `push`. The
   intervening depth checks and stack address calculation preserve A2
   and D6. The actual loads still require a successful push. This separates
   index production and address use, a documented [pipeline hazard][dec-bubble].
3. **Bounded loop closure.** [Assembly initialization][generic-assembly]
   rejects symbol counts outside 1 through 65,536. Subtracting one before
   `clearSymbols` lets [DBRA][dec-loop] count down the low word, even at
   the maximum. The next call, [parameters.load][generic-parameters],
   takes A0 alone and returns status in D0 and CCR. The loop removes one
   instruction per iteration after the first. Its encoded size is unchanged.

Neither instruction counts nor emulator timings establish actual fusion on
hardware. Use repeated comparisons on the same core before claiming a gain.

[generic-parameters]: ../../native/motorola68000/amigaos/assembler/symbols/parameters.asm
[generic-memory]: ../../native/motorola68000/amigaos/platform/memory.asm
[generic-values]: ../../native/motorola68000/amigaos/vm/exprvm/values_runtime.asm
[generic-assembly]: ../../native/motorola68000/amigaos/assembler/layout/assembly.asm
[dec-fuse]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/5e513a4399fb0e47927a4904584ae28a0d6ba838/core/cpu-68080/prm/instruction-fusing.md
[dec-issue]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/5e513a4399fb0e47927a4904584ae28a0d6ba838/core/cpu-68080/superscalar-issue.md
[dec-overlap]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/5e513a4399fb0e47927a4904584ae28a0d6ba838/core/pitfalls/fused-copy-overlap.md
[dec-bubble]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/5e513a4399fb0e47927a4904584ae28a0d6ba838/core/pitfalls/alu-to-ea-bubble.md
[dec-loop]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/5e513a4399fb0e47927a4904584ae28a0d6ba838/core/best-practices/close-loops-with-dbra.md

## Optimization candidates

1. **Bounded reads.** Count opcode, argument and branch target reads in
   [EXVM](../../native/motorola68000/amigaos/vm/exvm/runtime.asm) and byte,
   word and long reads in [ExprVM][generic-values]. Keep the existing paired
   zero-and-load as a control. Compare unaligned 68020 word and long loads
   plus byte reversal with current MOVZ.B/W and MOVEX.W/L forms. MOVEX.W
   leaves the upper half intact. MOVZ.B has different negative-flag behavior
   from MOVE.B. EXVM exposes byte flags, whereas ExprVM returns status flags.
   A failed EXVM target bounds check consumes nothing. An in-range read of
   an invalid offset consumes two bytes. A truncated ExprVM read consumes
   its entire prefix. Check the surviving value, cursor and all five CCR
   bits at each length, including odd addresses. Keep opcode and step limits
   in their owners. Try MOVIW.L, MOVE3Q or DBcc.L only where the actual
   operation and result flags fit.
2. **Register lifetime.** After a measured scalar checkpoint, identify
   spills in one hot execution module. Give a small set of D8–D31 registers
   a documented lifetime and restore every borrowed register on each exit.
   Check BANK with the chosen data registers and low address registers,
   separate high and low sentinels, nested calls, reentry and real task
   switches. End extended lifetimes before callbacks and OS calls unless
   preservation is proven. Compare contiguous DATASTM/DATALDM with the
   existing save list. A repeat of n transfers n+1 four-byte registers,
   wrapping modulo 32. It cannot replace a mixed MOVEM list in general.
3. **Text.** Measure lengths and first mismatches before selecting one
   bounded leaf such as TKVM case normalization. On the current core,
   V0–V31 are 128-bit registers separate from D0–D31. Candidate ASCII
   range masks can use SPLATB, vector Boolean operations and unsigned
   saturating VADDUS.B and VSUBUS.B. Qualify the reduction explicitly.
   Check every byte, all 65,536 pairs, offsets 0–15, lengths around each
   16-byte boundary, early mismatches, tails, high bytes, punctuation,
   case policy, pointer deltas and guard bytes. Extend to identifier or
   statement scans only after a leaf wins and preserve per-byte work limits.
4. **Paired records.** Measure serialization in
   [module interfaces](../../native/motorola68000/amigaos/assembler/modules/interface_store.asm),
   token capture and [encoding](../../native/motorola68000/amigaos/assembler/layout/encoding.asm).
   Compare paired scalar moves and MOVEM with the appropriate MOVE2.B/W/L
   or data-register lists. Exclude MOVE2 predecrement. Qualify flags,
   address widths and both register destinations for each form and core.
   Schedule instructions or consider prefetch only at measured bottlenecks.

### AMMX memory operands

Require 16 proven readable source bytes per vector transfer. For VMOVE16C
the unsigned count limits eligible writes only. A postincrement still
advances 16 at zero. The BM and WM masks can skip meaningful bytes.
Keep exact scalar tails, canaries and overlap handling. Start with low
address registers and plain indirect addressing. Avoid disputed direct
indexed VMOVE forms. Test VMOVE16, VLOADM/VSTOREM and CLR8/16 only if
exclusive copy or fill time justifies the work. [The earlier growth
measurements](../performance/vm-efficiency.md#cost-of-growing-native-blocks-18-december-2026)
found only 20 ms of raw copy intervals in a 77 s build.

## CPU-independent adaptive storage

The 8 MiB Workbench self-build is a fit target. The current 6.5 MiB process
budget leaves room for a 1.5 MiB OS on that setup. The pipeline meets it with
bounded scratch and disk-backed module objects. Among the explicit limits are
a 128 KiB prepared-record cache (four 32 KiB pages) and a 64 KiB module-interface
window. The module object transport opens and closes a file for each disk
range read. On any host with enough free memory, retaining useful data can
avoid those transfers and reuse already validated bytes.
[Current memory budget](native-performance-diagnosis.md#self-builds-and-owned-memory)
· [Shared scratch pager](../../native/motorola68000/amigaos/platform/paged_store.asm)
· [Module interface window](../../native/motorola68000/amigaos/assembler/modules/interface_store.asm)
· [Object range I/O](../../native/motorola68000/amigaos/assembler/modules/object_store.asm)

Use one storage policy by default in the generic and 68080 executables. The
shared storage owners get a per-build budget for optional retention based on
`AvailMem(MEMF_FAST)` after startup. Revisit it at major phase boundaries or
when growing the budget. Leave headroom for mandatory allocations, temporary
growth overlap and other tasks. Allocate optional storage lazily from Fast RAM
and release bytes when their owners finish. Prefer small chunks, and query
`AvailMem(MEMF_FAST | MEMF_LARGEST)` for larger contiguous allocations. These
queries are advisory because other tasks can allocate between the query and
the request. Fall back to the bounded path when headroom is insufficient, Fast
RAM is absent or an optional allocation fails. If pressure appears later,
reclaim unpinned optional storage and retry the essential allocation.
[Exec AvailMem][availmem] · [Exec AllocMem][allocmem]

Measure scratch reads and writes and module-range refills to choose the first
trial. The registry's payload counters cover final emission. Count interface
range reads separately in diagnostic builds. [Registry I/O paths](../../native/motorola68000/amigaos/assembler/modules/registry.asm)

1. **Keep scratch pages resident until they need backing.** Grow the cache of
   prepared records and related lexical/capture data in bounded chunks. Keep
   eligible private pages in memory and write them to the same scratch backing
   when required by the owner or when reclaiming dirty pages. Increasing cache
   capacity alone leaves the current seal-time writes in place. Preserve dense
   offsets, pin and retirement checks, and publication order. If a spill fails,
   keep the dirty owner intact and follow the existing I/O failure path.
   [Capture storage and retirement](native-lazy-preparation.md)
2. **Retain complete immutable interfaces within the build.** Publish a
   retained interface by registry module ID using the validated bytes already
   available during registry admission. The first 64 KiB can use ordinary RAM.
   Spare Fast RAM allows retention up to 3 MiB. When there is insufficient
   space or allocation fails, the reader uses its existing bounded window.
   The registry owns each retained block until release. The final emitter
   reads each selected payload at most once.
   [Stored interfaces](native-module-interfaces.md)
   · [Module object lifecycle](native-fragment-preparation.md)

Keep package, object and VM bounds intact. Available RAM affects where data is
kept during a build. Preserve `.ofi` reuse as available memory changes across
runs of the same executable and source configuration. Compare temporary builds
that differ only in storage policy on the same CPU. Run the generic candidate
on both the established 8 MiB Workbench setup and a non-68080 setup with ample
Fast RAM. Repeat the same comparison on the A6000. Require fresh cold and warm
parity against Rust, byte equality for the final Hunk and `.ofm` files, and
correct `.ofi` publication and reuse. Exercise the bounded fallback with scarce
or fragmented Fast RAM and injected allocation failure. Record available Fast
RAM, largest block, peak retained bytes, scratch spills, range reads, cache
hits and release elapsed time. Retain each storage change when the reduced work
yields a reproducible release improvement and preserves the 8 MiB fit target.

### Module-at-a-time storage experiment

Keep `.ofm` as the unit of publication, read and retention. It already holds
one module's relocatable payload and a separate, pointer-free import interface.
The ordinary writer sends the entire object range in one DOS write request
and retries a short write. Make the bounded disk path efficient by aligning
publication, reads and retirement with module ownership. Extra RAM can keep
the same blocks resident. The expensive question on a small machine is whether
discovery needs to retain raw capture for the whole selected program before
publishing any objects.

First test the existing format with a compact configured schedule and one
active module body. Acquire, compile, publish and retire each eligible module
in dependency order. Reuse the existing publication and retirement boundaries
from the resident streaming path where they apply to disk builds. Keep the
current source path for cases requiring shared replay. Consumers should be able
to read an import-interface block by offset,
look up a provider-local symbol through its numeric index and release the
block after processing its consumers. With room, retain the interface or its
complete object. Compare any extra source reads or tokenization with the
scratch traffic removed. Preserve declaration-order effects, relocations and
exact cold and warm output on 8 MiB. Count interface loads by provider and
measure how often the same block crosses the disk boundary.
[Object publication](native-fragment-preparation.md)
· [Stored interface and identities](native-module-interfaces.md)

### Numeric qualified names

Native's live lexical registry interns each distinct ASCII-folded name
component and shares common prefixes in a table keyed by
`(parent path ID, component ID)`. For example,
`opforge.assembler.prepare` and `opforge.assembler.symbols` share the node for
`opforge.assembler`. A lexical name points to its final path node, and the
resolver reads the numeric binding directly from the final path. An unqualified
name starts from its resolved owner path, and ancestor checks can reuse its
leaf component. Internal
component and path IDs are 32-bit because a scope can need more nodes than its
65,535 lexical entries. Measure their counts before choosing a stored width.

Each component stores one lowercase string. A shared bit mask records the
uppercase positions needed to recover the spelling selected by each lexical
binding. The reader reconstructs dotted text for boundaries including the
current `.ofm` writer and diagnostics. Encoding names retain a separate binding
namespace, and case-sensitive layout names retain their own representation.
Consumer aliases, lexical precedence and the difference between an authored
qualifier and an implicit module prefix belong to bindings.

A stored dictionary can extend this representation to `.ofm`. Test a
contiguous dictionary, path index and metadata block. Persist object-local IDs
and translate when a provider enters a build. Measure name resolution, retained
memory and DOS transfers independently of module acquisition and retirement.
Listings can render normalized symbol names from the dictionary. Where a
diagnostic needs authored case, a physical source span can recover it. Generated
names and imported objects also need a spelling when no physical span exists.
Keep their presentation policy with the diagnostic or stored interface.

For stepwise lookup, keep each parent's children together in component order.
An authored qualified name can walk from its first component to its last.
When a caller already knows the parent path ID, it can start with the next
component. Test a direct comparison for a single child and a binary search
for a larger range. Frozen object directories can sort those ranges during
publication. Measure mutable scope insertion separately. Use the same
component resolution and binding rules when timing search policies.
[Prefix and leaf layout counts](native-performance-diagnosis.md#numeric-lexical-paths)

## Core features and limits

Use the [current instruction forms](../opForge-reference-manual.md#68080-instruction-forms)
and [package programs](../../crates/opforge-families/src/m68080/package_programs.rs)
to identify candidate encodings. The [hardware matrix](../../scripts/hardware/68080/README.md)
records the behavior of particular binaries and boards. Qualify each new
form against independently chosen results on the named core.

- [Core 13020](../../scripts/hardware/68080/core13020.md#scalar-transfers)
  recorded scalar extension and endian transfers with specific registers
  and effective addresses. Recheck a different destination, cursor or EA.
- [Core 13035](../../scripts/hardware/68080/core13035.md) added banked ALU
  and register-list controls. The list count, wrap and transfer direction
  matter independently of the instruction size.
- [Core 13062](../../scripts/hardware/68080/core13062.md) used EXP48.28 and
  ApolloOS 9.9.21b. Of 15 self-checks, 13 passed. There were 69 additional
  observation captures and nine programs left out. The host assembler for
  those probes was 9a20a143fb5a52f35ca8e419576e5235a79021d9.
  SPLATL immediate and guarded MOVE3Q writes improved. Gunnar confirmed
  MOVE3Q memory destinations, and the full postincrement for VMOVE16C
  even at zero. The upper_address_ea and texture_banked failures remain
  open. Do not adjust documented fields to hide an observed discrepancy.

Exclude retired 64-bit AMMX, old F2 FPU forms and planned instructions.
Avoid TEX/REX, upper-address VMOVE or FC FPU operands and the MAC
accumulators. Reading the accumulators clears hidden state that cannot
be fully restored. Keep expression arithmetic integer and leave FPCR
untouched. Recheck affected forms on every new core or OS combination.

## Implementation and acceptance

1. Build both profiles with the same toolchain, inputs and package set.
   Record the exact base SHA, effective defines, executable and component
   identities separately from the workload's target. Test inactive imports,
   alternate the profiles against one incremental store and verify warm hits.
   Compare the generic Hunk, including all relocations, with the same shared
   code before adding the Apollo arm. Report shared costs separately.
2. Measure release builds on the same board under ordinary multitasking.
   Interleave at least five runs per configuration where feasible. Report
   raw values, median, spread, executable and owned-memory changes. Separate
   isolated E-clock measurements and instrumented counts from elapsed
   assembly times. Use cold and warm frozen self-builds, both game syntax
   variants, instruction, data, macro, symbol and import workloads and a
   small project. Label changed inputs separately from historical results.
3. Require fresh starts, completion, exits, complete artifacts and live
   Rust oracles. Check bytes, Hunk relocations, normalized dependencies
   and listings, diagnostics, truncations and malformed programs. Verify
   the 68020 build on FS-UAE. Execute new 68080 forms and a fresh candidate
   self-host on hardware. Stop at an unqualified behavior. Keep only
   repeatable end-to-end improvements above noise without material regressions.
   Preserve losing candidates in Git history rather than runtime switches.

See the [comparison runner](../../scripts/performance/run_a6000_comparison.py),
[self-host runner](../../scripts/performance/run_a6000_selfhost.py),
[hotspot macros](../../native/motorola68000/amigaos/debug/hotspot_telemetry.i)
and [native proof contract](../../agents/rules/native-rust-parity-porting.md).

[allocmem]: https://developer.amigaos3.net/autodocs/exec.library/AllocMem.html
[availmem]: https://developer.amigaos3.net/autodocs/exec.library/AvailMem.html
