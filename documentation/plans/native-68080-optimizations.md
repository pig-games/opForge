# Native opForge 68080 optimization proposal

Select optimized implementation modules with conditional `.use` at their import
sites. Each arm binds the same alias and ABI, so existing calls stay direct. The
standard CLI define `-D OPFORGE_NATIVE_68080` selects the 68080 implementation modules. With the symbol undefined, the 68080
instruction work should leave the generic executable byte for byte identical
to a baseline with the same shared native features. Adaptive storage is a
separate change for all supported AmigaOS hosts. It uses available memory to
avoid scratch I/O and repeated module reads.

## CLI defines and conditional imports

Use repeatable `-D NAME[=VAL]` (`--define`) for build selection. The standard
Rust and Native CLIs accept it. The native package builder forwards the
option to the standard Rust assembler configuration and records it in
`manifest.json` as `assembly_defines`. `OPFORGE_NATIVE_68080` selects the host instruction
implementations. Project `.cpu`, `--cpu`, and the selected BS52 package
continue to control the assembled program.
[Standard CLI options](../../crates/opforge-cli-core/src/cli.rs)
· [Native package builder](../../crates/opforge-asm/examples/build_native_packages.rs)

| Build define | Executable | Implementation selection |
| --- | --- | --- |
| `OPFORGE_NATIVE_68080` omitted | 68020-compatible AmigaOS Hunk | Current modules and direct call sites. |
| `-D OPFORGE_NATIVE_68080` | 68080 AmigaOS Hunk | Selects the measured implementation for each optimized operation. |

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

For example, the [TKVM runtime](../../native/motorola68000/amigaos/vm/tkvm/runtime.asm)
already imports a scanner and calls `scanner.scanIdentifierToken` directly. A
qualified 68080 scanner would be selected at that import site. The runtime
already uses `.ifdef` around a debug `.use`.

```asm
.ifdef OPFORGE_NATIVE_68080
    .use opforge.vm.tkvm.scanner_68080 as scanner
.else
    .use opforge.vm.tkvm.scanner as scanner
.endif
```

Choose modules at existing call boundaries first. Keep the same public exports,
register and CCR contracts, layouts, diagnostics and ownership rules. Share
contracts and genuinely common source within the owning subsystem. Where several
consumers need the same selection, share a small include containing the `.use`
arms and alias. For example, block reservation has multiple consumers and must
use one consistent implementation. For a private loop without an existing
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
and all CPU-specific code and state out of `generic`. If the selected routines
use extended registers, qualify task-context handling for the deployed OS and
core. ApolloOS saves those registers on task switches. ROM-patched AmigaOS
relies on the task's Apollo bit (SR bit 11). Use the documented task-context
mechanism for the chosen OS and verify preservation across real task switches.
Keep vectors within leaf routines,
honor the full register contract, and keep extended values out of OS and
callback boundaries. Scope any change to task state to the optimized build.
[CPU detection][detect] · [Apollo bit and task context][apollo-bit]

## First implementation checkpoint

The baseline is `a8245c41`. It includes numeric binding, adaptive capture,
the capture replay changes and the lexical Fast RAM reserve. The first
opt-in kernel copies disjoint block growth with paired longword moves after
aligning the destination. The caller still owns allocation, publication and
freeing. Generic growth expands its original byte loop in place. The
generic Hunk matches the baseline byte for byte at 430,612 bytes. The
68080 Hunk is 430,744 bytes and checks the Exec CPU flag at launch. Its
copy uses a 32-bit subtract and branch. On 68020 FS-UAE, the unchanged
generic assembler built each import selection with the other provider
absent. Both results matched fresh Rust Hunks. The 68080 executable returned
exit 20 with the CPU diagnostic on the same emulator. Physical copy
correctness, crossover and elapsed-time measurements are pending.

The initial AMMX trial exposed missing support for the tested postincrement
`LOAD` and `STORE` forms and SR instructions used to manage Apollo task
context. The `DBRA.L` trial also needs an independent hardware check of the
displacement base. These remain separate from the paired-move trial.
Apollo reports alignment penalties on Core 12841 and different write
combining on Core 13000+. Use the physical core revision when comparing the
scalar and AMMX kernels. The block-growth trial establishes the build seam.
An older profile bounded the whole allocation, copy and free scope at 2.81 s
on its 8 MiB workload. The recent 74 MiB profile measured only 0.35 s of
emission copy and zero fill.
[Apollo copy measurements and revision notes][align]
· [Sizing and emission profile](native-performance-diagnosis.md#inside-sizing-and-emission)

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

Test these changes individually, in order of likely reach.

1. **Disjoint growth copies.** In [memory.grow][generic-memory], both
   allocations are alive when the default byte loop runs. Try two adjacent
   `move.l (a0)+,(a1)+` per eight occupied bytes with a bounded byte tail.
   The 68020 accepts unaligned longword accesses. Preserve zero-length and
   failure handling. Keep a full-width group count or chunk it, since
   growth can exceed 65,536 groups. Test every remainder and compare
   aggregate copied bytes with time in growth. Do not extend the loop
   to overlap-sensitive copies. A [fused copy][dec-overlap] can fetch both
   longwords before either store.
2. **Hide address dependencies in [ExprVM][generic-values].** In
   `scalarValues`, try moving the load of `Frame.Values` into A2 and
   the shift of D6 before the call to `push`. The intervening depth checks
   and stack address calculation currently preserve both registers.
   Keep the cell loads after successful admission. Recheck that contract
   and the error path when testing. This separates the index producer from
   its first use, a documented [pipeline hazard][dec-bubble]. In this
   checkout the Desktop 68020 probe accepts `move.l (a1,d1.l*4),a3` but
   rejects the same form into D3. Verify both assemblers before considering
   scaled indexing in those loads.
3. **Bounded loop closure.** [Assembly initialization][generic-assembly]
   already rejects symbol counts outside 1 through 65,536. Try one
   `subq.l #1,d0` before `clearSymbols`, then `dbra d0,clearSymbols`.
   [DBRA][dec-loop] uses the low word on the 68020. The exit counter and
   flags differ. The next call, [parameters.load][generic-parameters],
   takes A0 alone and returns status in D0 and CCR. The original loop
   ends with `bne.w`. The PRM lists short branch forms for decrement
   fusion. Both isolated kernels assembled to 16 bytes including RTS.
   Counter arithmetic matched all 65,536 admitted counts. The proposed
   loop removes one instruction per iteration after the first. Verify
   the existing rejection of zero and oversized counts in a native trial.

Use clean, reverse-order A6000 game and self-build comparisons to assess
speed. Use FS-UAE to verify equivalent results and the 8 MiB path. Neither
the source counts nor emulator timings establish actual fusion on hardware.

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

1. **Bulk copy and fill.** Start at `platform.memory.reserve*`, whose private
   `grow` copies occupied bytes into a disjoint new allocation. Measure that
   separately from allocation and free. Prepared-record copying and capture
   copying are follow-up sites if their measured byte counts justify a variant
   of the owning module. Use the symbol store's `storage.grow` tail clear for
   the initial fill trial and preserve its transactional publication boundary.
   Compare the current loop, a scalar `DBRA` loop with adjacent longword moves,
   and AMMX `LOAD`/`STORE` in
   eight-byte chunks. For clears and uniform fills, initialize a full 64-bit
   register and reuse it with `STORE`. Peel to an eight-byte-aligned destination,
   use exact scalar tails and retain a short-span scalar path within the 68080
   implementation. Test source alignment separately. Use the disjoint path
   only where ownership proves it. Keep allocation failure, publication and
   existing telemetry behavior intact. Apollo measured 3.2–3.5 bytes/cycle for
   aligned AMMX copy on Core 12841, with fused scalar quad moves also a contender.
   Those are copy-kernel measurements on Apollo's workload.
   [Block growth](../../native/motorola68000/amigaos/platform/memory.asm)
   · [Symbol storage](../../native/motorola68000/amigaos/assembler/symbols/storage.asm)
   · [Capture and prepared copying](../../native/motorola68000/amigaos/assembler/prepare/frontend.asm)
   · [Apollo copy measurements][align] · [AMMX fills][ammx]
   · [Fused copy overlap][overlap]

2. **Compact scalar hot loops.** In the selected modules, keep pointers in
   address registers with sequential postincrement and counters in data
   registers. Keep compatible `MOVE`+ALU and `MOVEQ`+byte/word load pairs
   adjacent, interleave independent work, and preserve short straight-line
   loops. Try `DBRA` for bounded counts and `DBRA.L` where a 32-bit count is
   genuinely needed. Check initial zero, the 65,536 boundary, displacement
   encoding and CCR at exit. Where it shrinks verified hot code, compare
   `EXTUB`/`EXTUW` for unsigned extraction and `ADDIW`/`CMPIW`/`MOVIW` for
   sign-extended word immediates. Profile direct entry points and predictable
   branch layout before changing a VM dispatcher. Consider `Bcc.S+` when it reduces
   a measured hot loop's footprint, and one-instruction `Bcc.S` predication
   only for the documented instruction and addressing shapes. Evaluate cold
   execution and trained loops on the actual core. Apollo's reported V4 results
   use two active pipes and a usual 16-byte issue group.
   [Loop closure][dbra] · [Pairing and fusion][issue]
   · [Branch prediction and predication][branches] · [Code placement][placement]
   · [Measured integer ISA notes][isa]

3. **AMMX identifier scanning and name comparison.** Compare an improved
   scalar scanner with a bounded eight-byte identifier fast path. Use byte
   comparisons and bitwise masks to recognize legal ASCII lanes, then set the
   lowercase bit only for `A`–`Z`. Advance a full block only when every lane
   qualifies and both spans have eight accessible bytes. Let the scalar tail
   find the first delimiter and handle the trailing prime, source offsets,
   capacity failure and cursor rollback. Use the same principle on longer
   already-bounded symbol or import name comparisons, preserving ASCII folding,
   early mismatches and alias precedence. AMMX compare results live in registers.
   Reduce the mask explicitly before branching. Measure name lengths and the
   first mismatch position distribution before choosing a threshold. Keep the
   current symbol hash and incremental fingerprints exact. The name hash uses
   a dependent multiply-by-33 recurrence, so a cheaper scalar fold or exact
   shift/add scheduling is a more direct first experiment there.
   [Identifier scanner](../../native/motorola68000/amigaos/vm/tkvm/scanner.asm)
   · [Name hash and comparison](../../native/motorola68000/amigaos/assembler/symbols/scope_lookup.i)
   · [Import resolution](../../native/motorola68000/amigaos/assembler/symbols/imports.asm)
   · [AMMX lane behavior][lanes]

4. **Cache behavior and exact byte transforms.** Favor sequential walks over
   dense prepared records and small working sets for lookup data. Consider
   `TOUCH` only for a measured random-access miss when the address is proven
   in range and known far enough ahead to overlap independent work. Use only
   the documented verified brief-indexed form. Automatic stream prefetch
   already handles sequential access. Consider `MOVE2` or `PERM` for a measured
   fixed-field packing loop, and AMMX `VPERM` for actual byte shuffles such as
   bulk hex output if it becomes significant. Verify exact emitted bytes and
   keep relocation, record formats and package validation in their current
   owners. Keep `MOVE16` as a benchmark control on aligned spans. Apollo's
   measured aligned AMMX and fused scalar copies already match or beat it.
   [Cache behavior][cache] · [TOUCH limits][touch] · [MOVE2][move2]
   · [PERM][perm] · [VPERM][vperm] · [Copy measurements][align]

### AMMX memory operands

Use a direct memory source when one AMMX operation consumes the vector.
For example, `PADDUSB (a0)+,d1,d2` combines the source access and arithmetic
in one instruction. Check the full operand extent before a postincrement
access. In the identifier scanner, compare loading once into a register
when both classification and case folding need the same bytes.

Use a memory destination when the instruction supports it and its transform
matches the required output. `PACK3216 d2,d3,(a1)+` writes RGB565 directly.
For exact byte copies, compare paired scalar moves with AMMX `LOAD`/`STORE`.
Keep the exact byte and tail checks for each candidate.
[Direct AMMX operands][direct-ammx] · [PACK3216 reference][pack3216]

## CPU-independent adaptive storage

The 8 MiB Workbench self-build is a fit target. The current 6.5 MiB process
budget leaves room for a 1.5 MiB OS on that setup. The pipeline meets it with
bounded scratch and disk-backed module objects. Among the explicit limits are
a 128 KiB prepared-record cache (four 32 KiB pages) and a 64 KiB module-interface
window. The module object transport opens and closes a file for each disk
range read. On any host with enough free memory, retaining useful data can
avoid those transfers and reuse already validated bytes.
[Current memory budget](native-performance-diagnosis.md#memory-budget-and-measured-limits)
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

- **Extended registers.** E and B registers and `BANK` can reduce spills or
  support a three-operand operation in a proven hot leaf. Defer them until a
  measured spill bottleneck warrants the extra encodings and context work.
  The selected AMMX leaves should use fully initialized vector registers,
  avoid direct PC-relative AMMX operands initially, and test cold and trained
  passes. Apollo records upper-half corruption after some scalar writes and
  revision-dependent `BANK` failures. Use `LEA` followed by address-register
  indirect AMMX access for constants when needed.
  [Upper halves][upper] · [PC-relative operands][pc-relative]
  · [BANK pitfalls][bank] · [Core revisions][bugs]
- **Exact arithmetic and optional hardware.** Keep ExprVM arithmetic integer
  and preserve all 64-bit wrapping, division and error semantics. The AMMX
  arithmetic lanes suit byte and word transforms, and the optional FPU has
  precision, rounding and task-context constraints. Quad AMMX logic and
  `LSLQ`/`LSRQ` could help a measured bit-packing loop. Their modulo-64 shift
  counts and explicit register packing need an exact comparison with the
  scalar operation. Apollo documents no native quad integer add/sub on the
  measured cores. SAGA graphics, audio and DMA address a different workload.
  Keep assembler loops in ordinary process memory using the existing AmigaOS
  file and allocation services. Leave legacy Line-A shortcuts such as `CLR.Q`
  and `MOVZ` out of the V4 implementation because the PRM limits them to older cores.
  [ExprVM arithmetic](../../native/motorola68000/amigaos/vm/exprvm/i64_math.asm)
  · [AMMX lane limits][ammx] · [Quad shifts][shifts]
  · [Measured integer ISA notes][isa] · [FPU context precision][fpu]
  · [CLR.Q][clr] · [MOVZ][movz]
- **Other 680x0 hosts.** Reuse CLI defines, conditional imports and the stable ABI
  when an independently measured 68040 or 68060 implementation is useful. An
  aligned `MOVE16` bulk copy or CPU-specific instruction ordering could use the
  same owners and tests. Each CPU define selects its implementation at build
  time. The generic host floor stays 68020. Measure on the intended processor
  and use that processor's alignment, instruction and pipeline rules.
  [Apollo comparison with 68060][core]

## Implementation and acceptance

Adaptive storage can be developed and qualified independently of the CLI define
and instruction changes.

1. **Prove the selection and build.** Compare native `-D` against the Rust CLI
   on the frozen generic baseline. Start with a small real `.use` seam and
   test graph selection with the define present and absent. Assemble the small
   68080 module with opForge's current package and compare encodings with the
   PRM and an independent assembler where applicable. Follow with a mixed-CPU
   self-host smoke. The
   product entry currently selects 68020 and the A6000 export/runner currently
   assumes a 68020 source entry and a single self-host package. Verify that the
   build can assemble and link the selected `.cpu 68080` module. Carry the
   actual source CPU/package set and exact release define options in proof
   manifests. Bind the host oracle and the native command to the same selection
   and retain existing command validation and proof safeguards. Compare the
   default Hunk byte for byte with the frozen baseline with the same shared
   features, including relocations and static memory.
   [Product entry](../../native/motorola68000/amigaos/main.asm)
   · [A6000 self-host runner](../../scripts/performance/run_a6000_selfhost.py)
2. **Measure bulk operations before widening scope.** Use existing block-grow,
   capture/prepared-copy, tokenizer and lookup telemetry to attribute work on
   a frozen self-host workload. Add diagnostic-only length bins where existing
   totals cannot show the distribution. Add focused hardware
   differential cases for lengths around each cutoff, source/destination
   offsets, zero-length operations, exact buffer ends, overlap where allowed,
   and preserved registers and CCR. For text include mixed case, high bytes,
   trailing primes, malformed inputs and capacity failures. Compare the generic
   baseline with temporary scalar and AMMX implementations on the same A6000.
   Hold the other operations fixed during each comparison. Record board, core,
   ROM/OS, executable identity, tested implementation, clock and memory
   conditions. Use CCC and pipe counts in bounded diagnostic runs, handle CCC
   wrap, and time release
   builds separately with ordinary multitasking. Include repeated alternating
   cold and warm runs.
   [Apollo counters][counters] · [Native hotspot telemetry](../../native/motorola68000/amigaos/debug/hotspot_telemetry.i)
3. **Qualify the combined `68080` build.** Retain an optimization when the
   release workload shows a repeatable gain exceeding paired run noise, with no
   material warm or small-project regression. Compare the combined build with
   `generic` on the same frozen workload with the same storage policy to
   verify the instruction gains hold together.
   Report executable size, static reservation, stack and memory deltas. A
   separate candidate-source self-host compares its full Hunk against
   live Rust, with a fresh challenge, completed guest run and explicit exit.
   Validate the default on the established non-68080 FS-UAE setup, and use
   physical 68080 runs for AMMX correctness and timing. Extend the existing
   comparison manifests to bind the executable build identity and effective
   defines independently of the workload's assembly target and package identity.
   Preserve exact oracle, completion and output safeguards. If the scalar loop
   wins the copy trial, retain it for copy and test AMMX fill independently
   before moving into text.
   [Performance baseline](native-performance-diagnosis.md)
   · [Frozen-workload runner](../../scripts/performance/run_a6000_comparison.py)
   · [Native parity contract](../../agents/rules/native-rust-parity-porting.md)

Apollo source links identify the reviewed reference revisions. The hardware results
above apply to the revisions named in those sources. The opForge speedups,
break-even lengths and supported 68080 core/OS combinations remain to be measured.
[Apollo 68080 knowledge base index](https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/cpu-68080/index.md)

[align]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/ba0cd60ada73e393e09cb6e87f32c704ec327802/core/best-practices/align-copy-destination.md
[allocmem]: https://developer.amigaos3.net/autodocs/exec.library/AllocMem.html
[ammx]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/best-practices/ammx-where-it-wins.md
[apollo-bit]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/cpu-68080/prm/apollo-bit.md
[availmem]: https://developer.amigaos3.net/autodocs/exec.library/AvailMem.html
[bank]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/pitfalls/bank-prefix-pitfalls.md
[branches]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/cpu-68080/branches-and-prediction.md
[bugs]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/cpu-68080/core-bugs-by-revision.md
[cache]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/cpu-68080/caches-and-memory.md
[clr]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/cpu-68080/prm/integer/clr-q.md
[core]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/cpu-68080/core-at-a-glance.md
[counters]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/cpu-68080/performance-counters.md
[dbra]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/best-practices/close-loops-with-dbra.md
[detect]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/os/best-practices/detect-68080-and-fpu-at-run-time.md
[fpu]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/pitfalls/fpu-47-bit-context-save.md
[issue]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/cpu-68080/superscalar-issue.md
[isa]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/cpu-68080/isa-notes-measured.md
[lanes]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/cpu-68080/prm/ammx-unit.md
[move2]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/cpu-68080/prm/integer/move2.md
[movz]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/cpu-68080/prm/integer/movz.md
[overlap]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/pitfalls/fused-copy-overlap.md
[pc-relative]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/pitfalls/ammx-pc-relative-source.md
[perm]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/cpu-68080/prm/integer/perm.md
[placement]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/best-practices/code-size-and-placement.md
[shifts]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/cpu-68080/prm/ammx/lsdq.md
[touch]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/pitfalls/touch-misuse.md
[upper]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/pitfalls/ammx-upper-32-bits.md
[vperm]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/fc6621e6cc5c733e462ddfca22901d3630954e5d/core/cpu-68080/prm/ammx/vperm.md
[direct-ammx]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/ba0cd60ada73e393e09cb6e87f32c704ec327802/core/pitfalls/ammx-separate-load-and-store.md
[pack3216]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/ba0cd60ada73e393e09cb6e87f32c704ec327802/core/cpu-68080/prm/ammx/pack3216.md
