# Native performance and memory status

## I/O by storage owner

The `c2c0b6c9` baseline used the frozen 348-file native self-build and the
same external package throughout (`fnv1a64:213444690ffbb2c4`). An unrestricted
FS-UAE 68020 with 74 MiB total RAM ran `opforge src --rebuild` followed by
`opforge src` under installed Workbench 47.2. Both phases completed the fresh
guest protocol, exited zero and matched the 427,472-byte live Rust Hunk.
Cold built all 222 `.ofm` objects, totaling 2,967,908 bytes. Warm reused all 222.

The counters cover selected logical DOS reads and writes. They count completed
transfers and bytes, independent of filesystem cache hits and physical media.

| Baseline path | Cold read calls / bytes | Cold write calls / bytes | Warm read calls / bytes |
| --- | ---: | ---: | ---: |
| Lexical name scratch | 90,667 / 2,968,792,291 | 290 / 2,163,604 | 0 / 0 |
| Tokenized source scratch | 2,397 / 73,843,384 | 1,521 / 45,893,452 | 0 / 0 |
| Prepared-record scratch | 0 / 0 | 4 / 53,328 | 0 / 0 |
| Stored interface ranges | 31,606 / 581,463,640 | | 9,071 / 127,234,676 |
| Whole object reads | 211 / 2,779,652 | | 211 / 2,779,652 |

- **Lexical names.** Name IDs lead to byte offsets in 32 KiB pages containing
  complete dotted names. Exact comparison after hash and length checks fetches
  the bytes and folds ASCII case. Name composition and export preparation fetch
  names too. Cycling the bounded windows repeatedly reads the same small
  working set. [Lexical lookup](../../native/motorola68000/amigaos/assembler/symbols/scope_lookup.i)
  · [Numeric qualified names](native-68080-optimizations.md#numeric-qualified-names)
- **Stored interfaces.** An interface reader keeps one selected provider and one
  64 KiB window. Changing providers invalidates that window. A window miss beyond
  the retained registry prefix opens the `.ofm`, checks the exact file length,
  seeks, reads the range and closes the file. All 222 interfaces fit individually
  within one window. Their median size is 6,564 bytes, the largest is 53,160 bytes
  and all together occupy 2,101,220 bytes, of which their name arenas occupy
  1,253,595 bytes. The warm cost therefore comes from
  repeatedly loading provider interfaces through the single-provider window.
  [Interface window](../../native/motorola68000/amigaos/assembler/modules/interface_store.asm)
  · [Stored object reads](../../native/motorola68000/amigaos/assembler/modules/object_store.asm)
- **Tokenized source.** Discovery can capture many source bodies before the sealed
  schedule starts publishing objects. The scratch store carries tokenized lines
  and provenance until those modules replay and retire their ranges. Earlier
  retirement can trade temporary writes and rereads for additional visits to the
  original source. [Source scheduling](../../native/motorola68000/amigaos/assembler/source/program.asm)
  · [Module-at-a-time experiment](native-68080-optimizations.md#module-at-a-time-storage-experiment)

Splitting the baseline's serialized export, member, binding and output-symbol
names on dots gives 27,538 named rows and 7,512 distinct ASCII-folded
components. The per-object maxima are 366 components and 619 prefix nodes.
The deepest path has seven components. Of the distinct folded
components, 3,503 have more than one observed casing. These counts describe
stored interfaces and provide a size test for component IDs; live frontend
names and representation overhead need separate measurement.

With the same frozen source, packages, emulator profile and diagnostic
defines, adaptive lexical storage reduced cold name scratch reads from
90,667 calls and 2,968,792,291 bytes to zero. Cold name scratch writes fell
from 290 calls and 2,163,604 bytes to 224 calls and 2,688 bytes. Source and
prepared scratch, stored-interface ranges and whole-object reads had identical
counts in both runs. Warm name scratch remained at zero reads and two writes
totaling 24 bytes. Both runs produced byte-identical cold and warm Hunks and
the same 222 `.ofm` files. Cold took 271 and 254 guest seconds, respectively,
in these instrumented runs. These timings are individual emulator observations.

The adaptive build also passed a separate release self-build on an unrestricted
FS-UAE 68020 with 8 MiB total RAM, installed Workbench 47.2, a 64 KiB stack and
default disk capture. Its own 348-file source (`fnv1a64:c3462352afa68320`) rebuilt
all 222 objects in 264 guest seconds. The unchanged build reused all 222 in
8 guest seconds. Both exited zero, matched the live 427,724-byte Rust Hunk
(`fnv1a64:845dec5eb4aedb6f`) and left scratch empty. The pager and injected
allocation-failure controls passed on the same memory profile.

## Whole stored interfaces

The disk registry can retain complete `OFMA` blocks when it receives the
validated `.ofm` image on publication or warm admission. A consumer can borrow
that block by numeric module ID. This replaces repeat range transfers for a
retained object. The bounded allowance is 64 KiB of interfaces across the
registry. Spare Fast RAM allows up to 3 MiB. Other interfaces use the existing
range reader. [Registry and reader contract](native-module-interfaces.md#bounded-consumer-access)

The instrumented comparison used the same frozen 348-file workload and external
packages as the lexical-storage study. The reference already includes adaptive
lexical storage. Both 8 MiB runs used an unrestricted FS-UAE 68020, installed
Workbench 47.2, a 64 KiB stack and default disk capture.

| 8 MiB logical interface transfers | Reference | Whole-block retention |
| --- | ---: | ---: |
| Cold calls | 31,606 | 27,891 |
| Cold bytes | 581,463,640 | 567,292,808 |
| Warm calls | 9,071 | 8,335 |
| Warm bytes | 127,234,676 | 124,082,732 |

Both runs rebuilt 222 cold objects and reused 222 warm objects. Cold and warm
Hunks matched live Rust, all 222 `.ofm` files matched byte for byte across the
comparison, and temporary scratch was empty at completion. All other measured
transfer counts were identical. Tracked cold heap peaks were both 4,947,568
bytes. Warm tracked peak increased from 2,085,272 to 2,150,792 bytes. The guest
clock reported 279 and 263 seconds cold and 9 seconds for both warm runs.
These elapsed times are individual instrumented emulator observations.

The 74 MiB comparison uses the prior adaptive lexical-storage measurement
as its reference, with identical probe gates, source workload, packages and
boot settings. Whole-block retention reduced cold interface range reads from
31,606 calls and 581,463,640 bytes to zero. Warm fell from 9,071 calls and
127,234,676 bytes to zero. The 222 objects and both output Hunks matched the
reference byte for byte. Tracked cold heap peak went from 4,947,568 to
6,532,048 bytes, and warm from 2,085,272 to 4,083,944 bytes. Guest time was
254 and 234 seconds cold, and 8 and 7 seconds warm.

The candidate also self-built its own 348-file release source
(`fnv1a64:0fd01bb2131d82e6`) on 8 MiB. The cold build rebuilt all 222 objects
in 263 guest seconds. The warm build reused all 222 in 9 guest seconds. Both
phases exited zero, matched the live 428,008-byte Rust Hunk
(`fnv1a64:ba515f137c11305e`) and left scratch empty.

## Numeric lexical paths

At `5c2de552`, native kept folded name components and casing masks separately
from its resident path nodes. Ordinary lexical lookup compared path IDs. The
`.ofm` writer used the text reader to reconstruct the preserved spelling.
[Lexical storage contract](native-module-interfaces.md#bounded-consumer-access)

The candidate's own 349-file release source (`fnv1a64:c86817d9091842b9`) passed
on the maintained 8 MiB FS-UAE 68020 with installed Workbench 47.2, a 64 KiB
stack, external packages and default disk capture. The cold build rebuilt
223 modules in 304 guest seconds. The warm build reused all 223 in 9 seconds.
Both exited zero, matched the live 429,416-byte Rust Hunk
(`fnv1a64:b6e14bf3583d441f`) and left scratch empty. Focused native probes
passed for case folding, name prefixes, shared aliases, text-page growth,
and pager allocation failure.

The matched 8 MiB comparison used the previous whole-interface checkpoint
(`7b761f7a`) and the same frozen 348-file workload, external packages, probe
defines and FS-UAE settings. Both variants matched the live 427,472-byte
Rust Hunk and produced byte-identical `.ofm` files for all 222 modules.

| 8 MiB metric | Whole-interface checkpoint | Numeric lexical paths |
| --- | ---: | ---: |
| Cold guest time | 263 s | 301 s |
| Warm guest time | 9 s | 9 s |
| Cold name scratch reads | 90,667 / 2,968,792,291 B | 0 / 0 B |
| Cold name scratch writes | 290 / 2,163,604 B | 225 / 35,445 B |
| Cold tracked heap peak | 4,947,568 B | 5,111,200 B |
| Warm tracked heap peak | 2,150,792 B | 2,163,104 B |

Source scratch and object transfer counts were identical. The binding and
raw-record stage grew from 156.22 to 187.60 seconds at the same call count.
The current binding path hashes the entire name to enter its lexical hash
chain and then resolves the individual components for ID comparison.
Owner-qualified callers can also reconstruct dotted prefixes before lookup.
The instrumentation times the stage as a whole and does not isolate those
individual operations. FS-UAE mounts scratch through the host filesystem,
so the guest transfer savings and the observed cold timing regression quantify
different costs.

The physical A6000 ran the same instrumented executables and frozen inputs
as the two 8 MiB emulator runs. Both hardware variants matched the 427,472-byte
Rust oracle, rebuilt all 222 objects cold and reused all 222 warm.

| A6000 metric | Whole-interface checkpoint | Numeric lexical paths |
| --- | ---: | ---: |
| Cold guest time | 406 s | 446 s |
| Warm guest time | 10 s | 10 s |
| Cold binding and raw records | 241.66 s | 277.55 s |
| Cold tracked heap peak | 6,532,048 B | 6,609,920 B |
| Warm tracked heap peak | 4,084,056 B | 4,096,368 B |

Both hardware variants had zero name and interface reads. They each wrote
2,688 bytes of names cold and 24 bytes warm, in 224 and two calls respectively.
Binding and raw records accounted for about 36 of the extra 40 cold seconds.
These timings are from one instrumented pair on the installed hardware. Both
builds already use adaptive storage, so this pair measures the change in name
representation at the available RAM, with zero remaining reads in those two
categories.

An offline count over the same 222 stored objects compared separate
prefix-first and leaf-first tries per object. The 27,538 stored export,
member, binding and output-symbol names produced 20,711 prefix-first nodes
and 89,905 leaf-first nodes. With already-resolved components, a model using
binary search in each child range averaged 2.37 comparisons per step in
prefix order and 1.96 in leaf order. In prefix order, 53.8% of steps had one
child. These counts describe the stored corpus and exclude component text
resolution, insertion and elapsed time.

## Prepared module dependency IDs

Fresh compilation already has the provider IDs in object-local dependency
order. The registry retains that directory at publication. Warm admission
resolves each stored dependency filename once before checking cached imports.
Forwarded exports, stored templates and the linker consume the numeric
directory. The frozen workload has 743 dependency entries and 1,942 imports
across 222 modules. The packed directory and module offsets/counts account for
4,748 bytes before allocation rounding.
[Interface contract](native-module-interfaces.md#bounded-consumer-access)

The candidate's 349-file release source (`fnv1a64:a9cc66972a676dbe`)
self-built on the same 8 MiB Workbench setup. Cold rebuilt 223 modules in
300 guest seconds. Warm reused all 223 in 9 seconds. Both phases exited
zero, matched the live 429,504-byte Rust Hunk (`fnv1a64:3120a99c545a2f54`)
and left scratch empty.

On the frozen 348-file workload, the instrumented 8 MiB run took 302 seconds
cold and 9 warm, compared with 301 and 9 at `5c2de552`. The 3,867 linker
import-cache misses in each phase use the prepared numeric directory. The
scratch and object transfer counts and bytes were identical, including
27,891 ranged object reads cold and 8,335 warm. Both Hunks matched live Rust,
and all 222 `.ofm` files matched the reference byte for byte. Cold tracked
peak was 5,111,200 bytes in both runs. Warm increased from 2,163,104 to
2,167,456 bytes. The pair shows no measurable runtime improvement at
one-second guest clock resolution.

## Single-pass lexical binding

At `eb9f772c`, source preparation folds each component while reading it and
uses the finished path to fetch its binding ID. The preparer starts from the
known owner path for unqualified names and reuses the resolved leaf for
ordinary ancestor searches. The packed records carry the selected IDs into
later stages. The stored dependency and entity IDs serve the same purpose
across module boundaries. [Lexical storage contract](native-module-interfaces.md#bounded-consumer-access)

The instrumented comparison used the same frozen source, configuration and
8 MiB FS-UAE setup as the preceding preparation change. Both variants matched
the 427,472-byte live Rust Hunk and produced the same 222 `.ofm` files.
Cold rebuilt all 222 and warm reused all 222. All measured scratch and object
transfer counts and bytes were identical.

| 8 MiB metric | Previous preparation | Single component walk |
| --- | ---: | ---: |
| Cold guest time | 302 s | 289 s |
| Warm guest time | 9 s | 9 s |
| Cold binding and raw records | 188.32 s | 178.48 s |
| Cold tracked heap peak | 5,111,200 B | 5,078,160 B |
| Warm tracked heap peak | 2,167,456 B | 2,166,936 B |

This recovered 13 seconds of the gap with the older 263-second
whole-interface checkpoint on the same emulator workload. The matched pair
isolates the lexical representation change after dependency preparation.

The 348-file release self-built in 292 seconds cold and 9 seconds warm on
the same 8 MiB setup. It rebuilt and reused all 222 objects, respectively.
Both phases matched the live 429,592-byte Rust Hunk
(`fnv1a64:6178f0c6e9f52ec0`) and left scratch empty.

## Main-branch comparison and preparation costs

The 8 MiB main-branch rerun used the light diagnostic build of `c2c0b6c9`,
the same frozen 348 source files, external package and telemetry gates as the
single-path run. Both completed fresh cold and warm phases, matched live Rust
and produced the same 222 `.ofm` files byte for byte. These timings represent
one sample per revision on the common FS-UAE Workbench setup.

| Cold metric | Main | Whole-interface checkpoint | Single component walk |
| --- | ---: | ---: | ---: |
| Guest time | 276 s | 263 s | 289 s |
| Binding and raw records | 164.28 s | 156.22 s | 178.48 s |
| Lexical scratch reads | 90,667 / 2,968,792,291 B | 90,667 / 2,968,792,291 B | 0 / 0 B |
| Object range reads | 31,606 / 581,463,640 B | 27,891 / 567,292,808 B | 27,891 / 567,292,808 B |

Warm guest time was 9 seconds in each run. Main and the current build counted
the same 356,514 entries into binding and raw-record work. Its 14.20-second
increase accounts for the net 13-second cold regression against main.
The EClock stage includes packed record construction, declaration and operand
preparation, and the work called by those stages. The transfer counters measure
DOS traffic through selected owners, including repeat visits to the same
scratch pages. The emulator's host-backed volume can serve those pages from
memory. Relative to the whole-interface checkpoint, 21.72 seconds of the
26-second gap appear across individual module timers.

Layout and linking reuse the prepared identities. The cold source binder
still reads and verifies components for each textual occurrence. Consumer
preparation can also route an import by its registered prefix and search the
selected interface for a public spelling.
[Path parser](../../native/motorola68000/amigaos/assembler/symbols/name_paths.asm)
· [Provider resolution](../../native/motorola68000/amigaos/assembler/modules/provider.asm)

A separate sampled diagnostic run of the current build matched Rust, all 222
objects and the transfer counters of the light run. The estimates below scale
one sampled run by its observed invocation counts. Inclusive measurements can
overlap and the diagnostic wall time includes the extra instrumentation.

| Cold routine | Calls | Estimated inclusive time |
| --- | ---: | ---: |
| Import resolution | 341,850 | 62.7 s |
| Instruction name-observation demand | 157,110 | 33.4 s |
| Provider resolution | 269,180 | 27.3 s |
| Interface window refill | 27,891 | 17.9 s |
| Lexical lookup | 768,654 | 15.1 s |
| Provider prefix search | 269,180 | 3.4 s |

The instruction demand routine made 109,287 full scans of the 3,436-row
68020 candidate table, visiting 375,510,132 rows. The actual package has
13 name-uniqueness projections across five mnemonic/qualifier keys. This
loop also ran on main before the package index below.

## Package-owned instruction demand

Native preparation derives a sparse operand mask from each full CPU package
when the driver loads it. The key is the package pointer, mnemonic ID and
qualifier. The mask unions name-uniqueness roles across all candidate forms.
Ordinary preparation and template capture share the index and still observe
the actual operands at each source occurrence. `.cpu` activates the selected
package's table. The driver drops the borrows before retiring the full packages.

The index reserves 580 bytes of BSS for eight packages with up to 16 nonzero
keys each. A package that exceeds either bound or fails projection validation
uses the checked row scan. This preserves the former per-mnemonic validation
behavior. The standard build derives the index from the existing package format.
[Implementation](../../native/motorola68000/amigaos/assembler/prepare/name_observations.asm)

The lightly instrumented 8 MiB benchmark used the frozen 348-file workload
and external packages from the main-branch comparison. On the
whole-interface branch, cold time fell from 263 to 238 guest seconds and
binding and raw-record time fell from 156.22 to 129.03 seconds. Main took
276 seconds on these inputs. Warm took 9 seconds in each run. The instrumented
before-and-after pair recorded identical DOS transfer counts and byte totals,
an identical 4,947,568-byte cold tracked heap peak, and 222 matching objects.
Both phases matched the 427,472-byte live Rust Hunk.

On the single-component binder, the same package index lowered cold time from
289 to 262 seconds and binding and raw-record time from 178.48 to 149.74
seconds. Warm time was 9 seconds. The before-and-after pair again recorded
identical DOS transfer counts and byte totals, an identical 5,078,160-byte
tracked cold heap peak, and 222 matching objects. Both phases matched the same
live Rust Hunk. The indexed single-component binder was 24 seconds behind the
indexed whole-interface branch, with 20.71 seconds of the gap in binding and
raw records.

The uninstrumented release from the whole-interface branch self-built its own
348-file source on the same 8 MiB FS-UAE configuration. Cold took 237 guest
seconds and rebuilt all 222 objects. Warm took 9 seconds and reused all 222.
Both phases exited zero, left scratch empty and matched the live 428,460-byte
Rust Hunk (`fnv1a64:a068106af269b0ea`). The source manifest was
`fnv1a64:2ec3493be485d532`.

### Matched A6000 comparison

One cold/warm pair per revision ran on the same physical A6000, with about
1.57 GB free at entry. The bundle shared 348 frozen source files, the external
68020 package and common dictionary, disk capture and the light telemetry
defines used in the 8 MiB FS-UAE comparison. The common input fingerprint was
`c7188e6223928cfef1fac145f539829b41ae368fbfbefb23553ee8702ac0dba1`.
Every cold run rebuilt 222 objects and every warm run reused all 222. The
captured Hunks matched the 427,472-byte Rust oracle in both phases on all
four revisions. The captured `.ofm` sets also matched byte for byte, including
the numeric-consumer run against its exact FS-UAE bundle.

| Physical A6000 metric | Main `c2c0b6c9` | Whole-interface `a54b9030` | Numeric binder `83d9bdc5` | Numeric consumers `a901f240` |
| --- | ---: | ---: | ---: | ---: |
| Cold guest elapsed | 550 s | 351 s | 388 s | 367 s |
| Warm guest elapsed | 27 s | 10 s | 10 s | 14 s |
| Cold binding and raw records | 309.09 s | 192.04 s | 220.31 s | 196.18 s |
| Warm binding and raw records | 7.52 s | 5.06 s | 5.11 s | 6.82 s |
| Cold source I/O and other | 185.03 s | 116.25 s | 124.74 s | 124.35 s |
| Cold lexical scratch reads | 90,667 / 2,968,792,291 B | 0 / 0 B | 0 / 0 B | 0 / 0 B |
| Cold interface range reads | 31,606 / 581,463,640 B | 0 / 0 B | 0 / 0 B | 0 / 0 B |
| Warm interface range reads | 9,071 / 127,234,676 B | 0 / 0 B | 0 / 0 B | 0 / 0 B |

Whole-interface took 199 fewer cold seconds than main, a 36% reduction.
The three optimized revisions recorded identical transfer counts and byte totals
for all measured owners in both phases, including 211 whole-interface reads
in each phase. Cold capture made 2,397 reads totaling 73,843,384 bytes and
1,521 writes totaling 45,893,452 bytes. The numeric binder took 37 more cold
seconds than whole-interface, with 28.27 seconds in binding and raw records
and another 8.49 seconds in the source I/O and other stage. Numeric consumers
recovered 21 cold seconds and 24.13 seconds in binding compared with that binder.
Against whole-interface, the 16-second cold gap includes 4.14 seconds in
binding and 8.10 in source I/O and other work. Warm is four seconds longer,
including 1.76 seconds in binding and 0.99 in module discovery, with the same
stage entry counts. The stage clocks cover the work in those regions and the
transfer totals count logical DOS traffic. Each hardware comparison has one
sample per revision.

### Paired profiles of the optimized branches

The sampled pair used `a54b9030` and `83d9bdc5` with the same frozen workload,
8 MiB FS-UAE setup and 128-call sample period at seed zero. Both diagnostic
overlays used matching scope boundaries where the branches share code. Loop
body work counters and provider opportunity probes were removed from both
profiles. Both overlays produced byte-identical release Hunks with probes
disabled. The two fresh profiles matched the live Rust Hunk, each other and
the light runs' 222 objects. Cold rebuilt all 222 objects, warm reused all 222,
and the measured DOS transfer totals matched the corresponding light runs.

| Cold stage | Whole-interface | Numeric binder | Numeric minus whole-interface |
| --- | ---: | ---: | ---: |
| Light guest elapsed | 238 s | 262 s | 24 s |
| Sampled guest elapsed | 262 s | 285 s | 23 s |
| Light binding and raw records | 129.03 s | 149.74 s | 20.72 s |
| Sampled binding and raw records | 147.43 s | 169.96 s | 22.53 s |

Both profiled warm builds took 9 seconds. The profile below reports E-clock
estimates extrapolated from sampled invocations. Inclusive rows can overlap.
A routine's self estimate subtracts timed children, including forced child
windows, and still includes uninstrumented callees and some observer costs.

| Cold sampled scope | Whole-interface | Numeric binder | Numeric minus whole-interface |
| --- | ---: | ---: | ---: |
| Import resolution, inclusive | 57.45 s | 77.85 s | +20.41 s |
| Import resolution, self | 19.36 s | 16.84 s | −2.51 s |
| Import resolution, timed children | 38.09 s | 61.01 s | +22.92 s |
| Spelling copy, inclusive | 31.28 s | 39.38 s | +8.10 s |
| Spelling copy, self | 20.80 s | 39.38 s | +18.59 s |
| Ordinary scope lookup, inclusive | 23.57 s | 23.36 s | −0.21 s |
| Import route table lookup | 1.02 s | 0.95 s | −0.07 s |
| Scratch page reads, all owners | 10.34 s | 0.74 s | −9.59 s |

Both variants entered import resolution 341,850 times and probed its route
cache 331,007 times. The increased import time sits below the resolver. The
numeric build called `copyName` 3,122,511 times, down from 3,862,534, but its
sampled self cost rose from about 5.4 to 12.6 microseconds per call. The flat
spelling store copies one span. The path store walks back through the name's
components, copies the selected spans, inserts separators and reapplies the
case mask. Qualified import routing reconstructs the input spelling before
checking its route cache. Its alias and registered full-path searches also
materialize spellings through `entryName` and `entryLeaf`. These copies are
performed while binding textual source, including names that already have
interned IDs.
[Spelling reconstruction](../../native/motorola68000/amigaos/assembler/symbols/name_paths.asm)
· [Import resolution](../../native/motorola68000/amigaos/assembler/symbols/imports.asm)

The numeric build also entered the component parser 1,076,268 times, with a
51.84-second inclusive estimate across its callers. Ordinary lexical scope
lookup as a whole stayed flat. The sampled import and global spelling-copy
totals overlap.

### Import-resolution call sites

A second matched sampled pair timed separate call sites inside `resolveMode`
on the same revisions, workload and 8 MiB setup. Both builds produced the
same 222 objects and matched the Rust Hunk. Additional timers increased
observer work. The import-resolution gap in this pair was 20.16 seconds.

| Cold sampled call site | Calls on each branch | Whole-interface | Numeric binder | Increase |
| --- | ---: | ---: | ---: | ---: |
| Copy query before route lookup | 341,850 | 3.99 s | 5.00 s | 1.00 s |
| Fetch and extract alias candidate leaf | 742,216 | 11.55 s | 19.16 s | 7.60 s |
| Fetch selected alias target name | 78,583 | 1.98 s | 1.50 s | −0.48 s |
| Fetch full module-path candidate name | 512,628 | 6.26 s | 10.50 s | 4.24 s |
| Global bind after routing | 269,309 | 31.94 s | 35.98 s | 4.04 s |
| Struct-member binding | 61,718 | 5.73 s | 10.56 s | 4.83 s |
| Route table probe | 331,007 | 1.10 s | 1.06 s | −0.04 s |

The four spelling sites account for an estimated 12.36 extra seconds. For
each alias candidate, `entryLeaf` first reads a complete name through
`entryName`, then scans for the last dot. For each registered module-path
candidate, the string router reads a complete name before checking its length
and prefix. The flat store copies a contiguous span. The numeric store at
`83d9bdc5` walks its component tree and restores case for each of those reads.
The timed children of the alias and full-path fetches account for 11.66 of
their 11.84 extra seconds. The fetch routines' own time changed by 0.18 seconds.
The route table caches the route; its hits still enter downstream binding.
Independent call-site sampling makes the subtotals approximate. Warm issued
only 11 import resolutions on either branch.

### Numeric qualified import routing

The ordinary qualified resolver now tests aliases against a component ID and
registered module names against ancestor path IDs. The route table uses the
immutable lexical identity, owner and import generation. An unclaimed
admission can return using those IDs. Accepted routes that call the current
binder or provider still materialize its contiguous input spelling. Completed
template claim checks use their existing relative textual route.
[Import routing](../../native/motorola68000/amigaos/assembler/symbols/imports.asm)

On the frozen 348-file, 8 MiB comparison against `83d9bdc5`, cold guest time
fell from 262 to 245 seconds. Binding and raw records fell from 149.74 to
138.34 seconds at 356,514 stage entries in both runs. Warm took 9 seconds.
The measured DOS transfer groups matched, cold and warm matched live Rust,
and all 222 `.ofm` images were identical. The targeted native route probe
passed its alias precedence, repeated route and invalidation checks.

The uninstrumented candidate self-built its own 348-file source on 8 MiB in
241 seconds cold and 9 seconds warm. It rebuilt and reused 222 objects,
respectively. Both phases exited zero, matched the live 430,504-byte Rust Hunk
(`fnv1a64:6adda53ce0e3d9a6`), and left scratch empty.

### Retained source spellings

The lexical store keeps one contiguous span per distinct original spelling.
Components can point into those spans. Text consumers read retained bytes
without walking the path or restoring case. Numeric paths remain the lookup
key. The existing `.ofm` and output formats still take spelling bytes.
[Lexical storage contract](native-module-interfaces.md#bounded-consumer-access)

On 8 MiB, a trial with the former configuration budget failed to allocate the
202,144-byte planner snapshot during cold and warm. The final modules were
reusable, but the cold run left no `schedule.ofs` for warm acquisition. The
warm run read 3,377,864 capture scratch bytes and spent 16.83 seconds in binding
and raw records. The prior 9-second warm run read zero capture scratch bytes
and spent 3.37 seconds in that region. Both runs entered that region 1,460 times.
The saved schedule's 202,142-byte planner payload rounds up to that failed
request. Its remaining bytes hold the source stamps and schedule envelope.

With a 256 KiB configuration spelling budget on 8 MiB, the frozen workload
took 253 seconds cold and 9 seconds warm, versus 245 and 9 at `244ba959`.
Cold binding and raw records took 140.94 seconds, versus 138.34. The build
retained its acquisition schedule, recorded zero failed allocations, and
matched the baseline's 222 `.ofm` files. The tracked cold and warm peaks
were 5,929,872 and 2,178,712 bytes. The larger payload and smaller resident
window added 153,950 cold lexical scratch reads. The 32-bit byte counter
reported 746,563,472 for those reads.
Warm lexical and capture scratch reads stayed at zero. The frozen comparison
records guest results from the completed run recovered after a desktop restart.

The same implementation self-built its own source with exact Rust parity, but
took 23 seconds warm and left no acquisition schedule. The planner now checks
the graph before retiring configuration and allocates the saved plan afterward.
The publication rows and acquisition's capture regions and origins are still
available at that boundary. The focused incremental test verifies warm reuse,
dependency edits, and recovery from a damaged schedule.

With that lifetime change, the uninstrumented release self-built on 8 MiB in
252 seconds cold and 9 seconds warm. It rebuilt and reused 222 objects,
respectively, kept `schedule.ofs`, and left scratch empty. Both runs matched
the live 430,420-byte Rust Hunk (`fnv1a64:a35d7a09e3fe7a54`).

The final frozen comparison took 254 seconds cold and 9 seconds warm, with
141.74 and 3.38 seconds in the binding region. It matched the 222 baseline
objects and the live Rust Hunk. Aggregate cold scratch reads remained
156,347 calls and warm reads stayed at zero. The tracked cold heap peak
fell from 5,929,872 to 5,460,280 bytes after shifting the schedule allocation.

### Numeric global and member lookup

The binding index now supplies existing global origins directly. Alias paths
and struct-member candidates reuse their component IDs under the selected
parent. The provider prefix directory indexes registered module path IDs,
which lets absent prefixes return before fetching any spelling. The provider
uses spelling bytes at the existing stored export directory boundary.
[Consumer contract](native-module-interfaces.md#bounded-consumer-access)

The 8 MiB FS-UAE comparison ran the same 348 frozen files, external 68020
package, disk capture and light telemetry. Both phases matched the live
427,472-byte Rust Hunk and all three revisions produced the same 222 `.ofm`
files. Each cold run rebuilt 222 objects and each warm run reused 222.

| Metric | Whole-interface `a54b9030` | Previous numeric `918abd7c` | Numeric consumers |
| --- | ---: | ---: | ---: |
| Cold guest time | 238 s | 254 s | 230 s |
| Cold binding and raw records | 129.03 s | 141.74 s | 125.17 s |
| Cold scratch read calls | 93,064 | 156,347 | 85,881 |
| Cold tracked heap peak | 4,947,568 B | 5,460,280 B | 5,460,280 B |
| Warm guest time | 9 s | 9 s | 9 s |

The scratch byte counters are 32-bit totals and can wrap on this workload.
The read call counts give a direct comparison at this scale. The candidate
kept the acquisition schedule and performed zero warm scratch reads.
The exact A6000 bundle, with per-owner transfer counters, ran in 229 / 9
seconds on 8 MiB FS-UAE. On the physical A6000 it ran in 367 / 14 seconds.

The uninstrumented release self-built its own 347-file source on the same
8 MiB setup in 226 seconds cold and 9 seconds warm. It rebuilt and reused
all 222 objects, respectively. Both phases matched the live 430,496-byte
Rust Hunk (`fnv1a64:233b05f6d96d8d0b`). The source manifest was
`fnv1a64:c99bafed0a043c81`.

### Adaptive source capture

Disk capture retains live source pages in spare Fast RAM above the existing
8 MiB headroom. Retirement releases a page once its last live range is gone.
The pager spills a live page when more buffers are needed and an optional
allocation misses. [Capture policy](native-lazy-preparation.md#capture-acquisition-and-retirement)

The matched 74 MiB FS-UAE pair used an unrestricted 68020, the same 348 frozen
sources, external 68020 package and per-owner telemetry as the A6000 bundle.
Both builds rebuilt 222 objects cold and reused all 222 warm. The four Hunks
matched the live 427,472-byte Rust output and the 222 stored objects matched
byte for byte across the pair.

| Metric | Bounded capture `a901f240` | Adaptive capture |
| --- | ---: | ---: |
| Cold guest time | 207 s | 202 s |
| Warm guest time | 7 s | 6 s |
| Cold capture read calls / bytes | 2,397 / 73,843,384 | 0 / 0 |
| Cold capture write calls / bytes | 1,521 / 45,893,452 | 0 / 0 |
| Warm capture write calls / bytes | 6 / 170,480 | 0 / 0 |
| Cold tracked heap peak | 6,971,888 B | 54,588,072 B |

At 8 MiB the same frozen workload matched the previous 229 s cold and 9 s
warm observation. Capture reads and writes matched in both phases, as did
the 5,460,296-byte cold and 2,180,760-byte warm tracked peaks. Hunk and
stored object output matched the 74 MiB pair.

The uninstrumented release self-built its own 347-file source on the 8 MiB
setup in 227 s cold and 9 s warm. It rebuilt all 222 objects and then reused
all 222. Both phases produced the same 430,528-byte Hunk as the bootstrap
and the live Rust build (`fnv1a64:d101668d5232decc`) and left scratch empty.
The source manifest was `fnv1a64:069accd76a3ae74c`. Pager coverage passed at
8 and 74 MiB, and the 8 MiB allocation-failure control passed.

At 26 MiB total RAM, the same bounded and adaptive executables took 203 and
204 s cold, respectively, and 6 s warm. FS-UAE reported 24 MiB of installed
Fast RAM. Adaptive capture reduced cold capture reads from 2,397 calls and
73,843,384 bytes to 1,355 calls and 40,942,680 bytes. Capture writes fell
from 1,521 calls and 45,893,452 bytes to 1,355 calls and 40,942,680 bytes.
Lexical reads rose from zero to 994 calls and 32,548,616 bytes, offsetting
most of the read savings. Interface-range reads stayed at zero. Cold
tracked peak rose from 6,971,888 to 16,961,864 bytes. Both builds
produced exact Hunks and the same 222 objects as the 74 MiB pair.

On the physical A6000, the matched bundle ran in 379 s cold and 14 s warm
with bounded capture (`a901f240`) and 351 s cold and 15 s warm with adaptive
capture (`f2cf86b6`). Cold capture traffic fell from 3,918 DOS transfers
and 119,736,836 bytes to zero. Warm capture writes fell from six to zero.
Both builds matched the 427,472-byte Rust Hunk, rebuilt 222 modules cold and
reused all 222 warm. Peak tracked cold allocation rose from 6,971,888 to
54,588,072 bytes. The earlier bounded A6000 run took 367 s cold.

Each timed comparison consists of one cold and warm run per build. The
guest clock resolves whole seconds. Capture counts measure logical transfers.

### Capture replay

The region lookup remembers the directory row found by an ordered scan.
A higher offset inside that region can reuse the row. Appending a record
invalidates the hint because nested acquisition can extend an earlier
region. Offsets at or below the saved scan offset use the ordered scan,
including file disambiguation for empty regions.

The frontend reuses the validated record within the existing page pin
(`dd48a83f`). Replay still checks the full record and the enclosing source
span before handing off the borrowed record.

The 348 frozen source files and external package match the adaptive-only
controls above. Each new build ran one cold and one warm phase per profile.

| FS-UAE profile | Adaptive only `f2cf86b6` cold / warm | Region hint `81dca3d0` cold / warm | Hint and one validation `dd48a83f` cold / warm |
| --- | ---: | ---: | ---: |
| 8 MiB | 229 / 9 s | 224 / 8 s | 225 / 9 s |
| 74 MiB | 202 / 6 s | 195 / 7 s | 196 / 6 s |

The hint reduced the cold source I/O and other processing stage by 5.11 s
at 8 MiB and 5.44 s at 74 MiB. Removing the second validation reduced
that stage by another 0.23 and 0.15 s, respectively, with one second
more elapsed cold in each observation. Tracked peak allocation and
measured capture and metadata transfer counts matched across all three
builds on each memory profile. Every run produced the exact 427,472-byte
Rust Hunk and the same 222 `.ofm` objects. Warm reused all 222.

The uninstrumented `dd48a83f` release self-built on 8 MiB in 219 s cold
and 9 s warm. It rebuilt and then reused all 222 objects and left scratch
empty. Both outputs matched the 430,568-byte bootstrap and live Rust Hunk
(`fnv1a64:c292489cf8c7aa50`). The source manifest was
`fnv1a64:ff920c6ed0aa0b0c`.

### Fast RAM for lexical spellings

Capture checks an additional Fast RAM reserve before enabling adaptive
growth and before each optional page allocation. The driver leaves three
lexical spelling store ceilings, covering the configuration, root and
private-module frontends. Lexical pages remain allocated on demand.

A fresh 26 MiB FS-UAE control used `dd48a83f`. The extra-reserve builds
changed only the growth policy on that revision. All used the same frozen
sources, external package and telemetry as the replay comparisons. Each
row records one cold and warm pair.

| Extra lexical reserve | Cold / warm | Cold lexical reads, calls / bytes | Cold capture reads and writes, bytes each | All cold scratch transfer bytes |
| --- | ---: | ---: | ---: | ---: |
| 0 MiB | 207 / 6 s | 994 / 32,548,616 | 40,942,680 | 115,243,040 |
| 1 MiB | 199 / 6 s | 218 / 7,138,665 | 41,976,872 | 91,770,594 |
| 2 MiB | 198 / 6 s | 42 / 1,375,319 | 43,178,564 | 88,410,632 |
| 3 MiB | 197 / 7 s | 0 / 0 | 44,284,120 | 88,624,256 |

The selected 3 MiB reserve eliminated lexical rereads and reduced cold
tracked peak from 16,961,864 to 14,348,984 bytes. It moved 213,624 more
scratch bytes than the 2 MiB trial. All four pairs matched the live Rust
Hunk, produced the same 222 module objects and reused all 222 warm.

At 74 MiB, a fresh matched FS-UAE pair took 195 s cold and 6 s warm
with `dd48a83f` and 193 s cold and 6 s warm with the 3 MiB reserve
(`6e3babc4`). Capture reads, capture writes and lexical reads stayed at
zero. Peak capture payload capacity was 49,840,128 bytes in both cold
runs. Peak tracked cold allocation was 54,588,072 B without the reserve
and 54,588,088 B with it. Both builds matched the Rust Hunk and the same
222 module objects. This single pair shows no observed slowdown at 74 MiB.

The uninstrumented 8 MiB release self-built in 218 s cold and 9 s warm.
It rebuilt and then reused all 222 modules and left scratch empty. Both
outputs matched the 430,612-byte bootstrap and live Rust Hunk
(`fnv1a64:a21bfc41d96b04a4`). The source manifest was
`fnv1a64:0c5ad6d8d183bb7f`.

### Time in the assembly engine

The same frozen 348-file workload ran on unrestricted 68020 FS-UAE with
74 MiB total RAM and the `6e3babc4` executable as the baseline. A temporary
diagnostic overlay reused the existing MEMD E-clock detail scopes. The
probe-disabled executable matched the release bootstrap byte for byte.
Cold rebuilt 222 module objects and warm reused all 222. Both outputs
matched the 427,472-byte live Rust Hunk and all 222 objects matched the
baseline. The timed pair took 193 s cold and 6 s warm.

| Measured scope | Cold | Warm |
| --- | ---: | ---: |
| Shared engine sizing and layout | 15.330 s | 0.072 s |
| Shared engine final emission | 17.630 s | 0.689 s |
| **Sizing and emission combined** | **32.960 s** | **0.761 s** |
| Assembly session release | 0.009 s | 0.0001 s |
| Private module object construction after emission | 1.393 s | 0 s |
| Module publication and persistence | 0.286 s | 0.265 s |
| Final Hunk artifact writing | 0.015 s | 0.014 s |

The cold engine ran once for every private module and once for the root.
Warm ran the root alone. The existing 50 Hz driver clock measured the
root assembly and link interval at 0.78 s cold and 0.76 s warm. That
interval overlaps the root's sizing and emission above. The driver calls
private module assembly during source preparation, so its preparation
clock includes the private backend work. The separate root section
selection sizing path had zero calls in this workload.

#### Inside sizing and emission

A temporary assembly-only overlay collected exact coarse E-clock intervals
and independently sampled one in 64 calls on the same frozen 74 MiB
workload. The lighter sampler added 2.91 s to the measured cold assembly
engine and the whole pair took 199 s cold and 6 s warm. An earlier, heavier
sampler raised the engine time to 47.90 s. Both samplers reported the same
call counts. Both runs matched the fresh Rust Hunk and all 222 control
module objects. The probe-disabled executable matched the release bootstrap.

| Exact cold interval with light probes | Sizing | Emission |
| --- | ---: | ---: |
| Initialization, including symbol seeding and initial inventory scans | 1.48 s | 0 s |
| Pass and sweep setup | 0.49 s | 0.54 s |
| Traversal of prepared records | 14.59 s | 18.76 s |
| Pass and sweep completion | 0.01 s | <0.01 s |
| Total of timed intervals | **16.57 s** | **19.30 s** |

| Sampled cold interval with light probes | Sizing | Emission |
| --- | ---: | ---: |
| Instruction selection and encoding | 9.56 s | 9.82 s |
| Record controls and symbol-scope observation | 2.37 s | 4.49 s |
| Instruction operand-reference scan for Hunk output | 0 s | 1.02 s |
| Instruction relocation and position-proof handling | 0.31 s | 0.91 s |
| Byte routing and emission bookkeeping | 0.48 s | 1.20 s |
| Actual byte copying and zero fill, within byte routing | 0 s | 0.35 s |

Both passes called the instruction encoder 108,698 times. Each made
1,425,180 candidate-filter calls, attempted 348,274 rows, and made 560,821
operand-projection and VM-input preparation calls. The same search is
performed again during emission. The package recipe VM itself accounted
for an estimated 1.43 s in sizing and 1.54 s in emission, including about
8,100 replay calls for already compiled objects in the latter. The encoder
estimates include operand preparation, predicate checks, and recipe
execution. Independently scaled timings for the short nested helpers can
sum higher than the parent interval. The counts describe the repeated
work and the broader scopes support the timing comparison.

Emission adds before/after symbol-scope observation and records relocation
and position proofs. The emitted-byte callback that maps output to private
module spans accounted for about 0.70 s within byte routing. Actual copy
and zero fill took about 0.31–0.35 s across the two samplers. The previous
coarse run placed the final Hunk file write at 0.015 s outside the assembly
engine. Warm reuse exercised the encoder just twice per pass. The root
still replayed all 222 object records and executed 8,130 profiled recipe VM
calls in emission, compared with six during sizing.

## Current parity-branch self-build

At `a7eea569`, the full `opforge src` cold and warm builds pass on the
unrestricted FS-UAE 68020 with 8 MiB total RAM, installed Workbench 47.2 with
a plain backdrop, and a 64 KiB guest stack. The release uses its external BS42
68020 package (347,978 bytes, `fnv1a64:28702af4ca23c52d`) and default disk
capture. The 336-file source totals 3,335,470 bytes with manifest digest
`fnv1a64:2d709758bfce1a7b`.

| Build | Guest seconds | Rebuilt objects | Reused objects |
| --- | ---: | ---: | ---: |
| Forced cold rebuild | 286 | 199 | 0 |
| Immediate warm build | 129 | 0 | 199 |

Both phases completed the fresh guest protocol and exited zero. Each
387,664-byte executable matches the live Rust artifact and the bootstrap,
SHA-256 `603f68b02719d4c6bdcaf65991c9c5c9f346a62f0c9076fcf68c9cae8d3df42d`.
The harness reported an empty capture scratch directory after completion.

The full 8 MiB build passed at `3b051784` and exited 20 at its direct
child, `68c89e0b`. The checkpoint began validating output descriptors
during assembly. Private module compilation supplied a synthetic Hunk
descriptor with an empty destination, so validation failed and
section-bearing modules deferred to shared replay. The same checkpoint
introduced `RULE_BYTES = $-Rules` in `numeric_literals`, which independently
required a proof that the span survives relocation. A separate instrumented
run recorded a failed 512 KiB allocation while growing a 256 KiB block
during preparation.

`1f355e30` gives private layout the shared declaration order and leaves
output descriptor validation with the artifact planner. `a7eea569` uses
the private compiler's fragment and alignment evidence to prove invariant
declaration spans. The restored cold build compiled `numeric_literals`
and its importer `output_metadata` into objects. The warm build reused
both through the ordinary module cache.

The isolated backport `e7238e76` applies the section-order fix and the
`$-label` proof directly to the 306-file checkpoint. On the same installed
Workbench memory profile, cold took 216.70 s and built 185 objects. Warm
took 89.06 s and reused all 185. Both phases exited zero with fresh guest
completion, left capture scratch empty, and matched the live 349,564-byte
Rust Hunk and the release bootstrap. The historical workflow inventory
and ownership checks reported the same findings before and after the
backport.

## Configuration spelling window

`a21e7dc3` lets the module-order configuration session keep up to 1 MiB of
spelling pages through its existing pager. Publication releases this session
before compiling private modules. The other lexical sessions use their 64 KiB
limit.

The matched workload used the frozen 324-file source
(`fnv1a64:1cf1bd6873b29408`), the same external BS42 package
(`fnv1a64:28702af4ca23c52d`), and unrestricted FS-UAE 68020 with 8 MiB RAM,
a Shell boot and 64 KiB stack. The one-instruction edit adds a `nop` to
`opforge.cli.target.select`.

The final variant also includes the closing-record check described under
[fragment lookup](#fragment-lookup-after-a-section-reopens).

| Build | `9f72ca0f` guest seconds | `a21e7dc3` guest seconds | `b6516718` guest seconds | Rebuilt / reused |
| --- | ---: | ---: | ---: | ---: |
| Empty cache | 232.06 | 223.86 | 218.50 | 208 / 0 |
| Unchanged before edit | 26.00 | 22.00 | 21.52 | 0 / 208 |
| One instruction edited | 27.00 | 22.76 | 22.30 | 2 / 206 |
| Unchanged after edit | 26.06 | 21.84 | 21.36 | 0 / 208 |

All phases exited zero with fresh completion markers and matched their live
367,932-byte Rust Hunk. The edit rebuilt only `opforge.cli.target` and
`opforge.cli.entry`. The edited phase reached the first module progress
message in 15.21, 11.21, and 11.00 host seconds, respectively. Each column
reports one observation per phase.

The candidate's own 336-file source (`fnv1a64:664eccbf34d0270a`) passed a separate
full cold and warm self-build on 8 MiB installed Workbench. Cold took 284
guest seconds and rebuilt 199 objects. Warm took 119 seconds and
reused all 199 objects with no rebuilds. Both exited zero, matched the
live 387,680-byte Rust executable and left capture scratch empty.

## Reusing a sealed discovery schedule

The frozen 324-file Shell case above now persists the eligible discovery plan
in `build/ofm/schedule.ofs`. The project entry still runs live, and the ordinary
per-module cache validates each object and its dependencies before publication.
A changed candidate set, file stamp, or included source sends the build through
ordinary discovery, including per-module configuration reuse.

| Frozen build, 8 MiB FS-UAE | Prior parity, seconds | Saved schedule, seconds | Rebuilt / reused |
| --- | ---: | ---: | ---: |
| Empty cache | 218.50 | 225.32 | 208 / 0 |
| Unchanged | 21.52 | 11.32 | 0 / 208 |
| Add one instruction to `cli.target` | 22.30 | 22.74 | 2 / 206 |
| Unchanged after edit | 21.36 | 11.28 | 0 / 208 |

The control uses the native source of `f91a1188`. Each table cell is one
completed build. Fresh-boot comparisons using copies of primed caches took
22.32 versus 22.56 seconds to add the instruction again, and 22.40 versus
22.34 seconds to remove it. Each edit rebuilt only `opforge.cli.target` and
`opforge.cli.entry`. Two additional multi-invocation control trials stalled
before guest completion and are excluded from the comparison.

After removing only the saved schedule, the unchanged build took 21.66
seconds. With the regenerated schedule, the same build took 11.44 seconds
on a fresh boot. Both reused all 208 objects. The 322,415-byte schedule cut
time to the first module progress message to 0.50–0.51 host seconds on the
four-phase run. The remaining warm time includes 5.16 guest seconds in the
final assembly and artifact-writing interval. The external-package bootstrap grew
by 2,828 bytes, from 387,688 to 390,516 bytes.

The successful builds used an unrestricted 68020, 2 MiB chip plus 6 MiB fast
RAM, a 64 KiB guest stack and the external BS42 package. Each recorded a fresh
completion marker and exit zero. Every Hunk matched the corresponding fresh
367,932-byte Rust output byte for byte. The original and edited SHA-256 values
were `8233205151205f34270dec3c43d2498ad84c42e70680c5e2869b350e84dae98b`
and `a670c5804db894130f2e1352a8be15b952c50feb2a0f7d84a320fb250f2ffa68`.
The focused native tests cover a torn schedule, torn module metadata, edited
and newly shadowing includes, changed module candidates, configuration fallback,
and template origin identities.

## Listing formatter object reuse

The 338-file release self-build at `409af942` replayed four modules on
every unchanged build. The five entry points in `output.listing_text` load
PC-relative addresses across its listing header. Both header rows have the
same byte width, so their combined length is even. Removing the redundant
alignment after the header keeps the entry points and their targets in the
same fragment. The header bytes and routine addresses stay the same.

| Full self-build, 8 MiB FS-UAE | Before | After | Objects rebuilt / reused after |
| --- | ---: | ---: | ---: |
| Empty cache | 242.38 s | 235.38 s | 219 / 0 |
| Unchanged | 26.30 s | 12.52 s | 0 / 219 |
| One instruction added to `cli.target` | 38.90 s | 25.32 s | 2 / 217 |

All 219 imported modules produced objects on the cold build. The warm
build reused all of them, including `output.listing_text`, `output.artifacts`,
`assembler.driver` and `cli.entry`. The edit rebuilt `cli.target` and its
importer `cli.entry`. The next unchanged build reused all 219 objects in
12.42 s.

Both revisions used the same external BS42 package and the unrestricted
68020 Shell profile with 2 MiB chip RAM, 6 MiB fast RAM and a 64 KiB stack.
The clean 390,516-byte Hunk and the edited 390,520-byte Hunk each matched
the corresponding fresh Rust output and their pre-change bytes. Timings
are individual guest measurements. The cold comparison uses runs with the
host build jobs finished.

## Reuse of resolved module imports

On the frozen 338-source self-build at `3f3490ed`, fresh 8 MiB FS-UAE
guests took 12.54–12.56 s warm. About 0.58 s elapsed before the first
module, 2.63 s while processing the 219 cached modules, 0.45 s replaying
the root, 3.33 s completing preparation and 5.56 s linking and writing
the Hunk. A registry-local table reduced the link phase to 1.54–1.56 s.
On identical inputs, the probe ran in 7.88 s warm and reduced the
one-instruction `cli.target` edit from 25.14 to 20.64 s. In a separate
control, removing the optional configuration programs saved 0.32 s warm
and raised the edit from 23.20 to 54.84 s.

Section selection and linking share the existing interface resolver.
After it validates an import, the registry can reuse its provider module,
fragment and offset for the lifetime of that registry. Both the consumer
and import ordinal must match. Current placement comes from each assembly
pass. The 512-entry table is allocated on first use (10 KiB) and released
with the registry. A collision replaces a slot only after successful
resolution. Allocation failure uses the ordinary resolver. Memory progress
event 459 records hit and miss counts when telemetry is enabled.

| Integrated full self-build, FS-UAE 68020, 8 MiB | Seconds | Objects rebuilt / reused |
| --- | ---: | ---: |
| Empty cache | 234.14 | 219 / 0 |
| Unchanged, twice after cold in the same boot | 7.52 / 7.52 | 0 / 219 |
| Add one instruction to `cli.target` | 20.56 | 2 / 217 |
| Unchanged after edit | 7.66 | 0 / 219 |
| Remove the instruction | 20.48 | 2 / 217 |
| Unchanged after reversal | 7.58 | 0 / 219 |

The integrated source reproduced its own bootstrap Hunk. Both source
states matched fresh Rust executables byte for byte. The forward and
reverse edits rebuilt `cli.target` and `cli.entry`. Every run deleted the
previous output and required fresh guest completion with exit zero.
One early same-boot prototype invocation stalled during linking. The
integrated cold/warm/repeat sequence exercised that sequence to completion.

A fresh check at `5c5a895c` used installed Workbench 47.2 with the plain
backdrop, 8 MiB total RAM, a 64 KiB stack, and default disk capture. On
338 source files the forced cold build took 235.40 s and rebuilt 219
objects. The immediate warm build took 7.64 s and reused all 219,
including `numeric_literals` and `output_metadata`. Both completed the
fresh guest protocol, exited zero, matched the live 390,680-byte Rust
Hunk and reproduced the release bootstrap.

## BS43 release self-build

The sequential CPU slice passes the complete 339-file self-build on FS-UAE
68020 with 8 MiB, installed Workbench 47.2, a plain backdrop and a 64 KiB stack.
The external BS43 package and disk capture follow the ordinary release path.
Cold took 241.88 s and built 219 objects. Warm took 7.70 s and reused all 219.
Both phases exited zero, left capture scratch empty and matched the live
392,208-byte Rust Hunk and the bootstrap. The tested source manifest is
`fnv1a64:a3d68a63c6956637`. Two subsequent formatter changes produced
byte-identical host bootstraps and external packages.

The direct-literal acquisition fix was tested on source manifest
`fnv1a64:0a70a48448952e4e` with the same 8 MiB guest configuration.
Both phases matched the live 392,320-byte Rust Hunk and the bootstrap.
Cold built 219 objects in 321.02 s and warm reused all 219 in 19.22 s.
Host validation ran concurrently, so these times qualify completion and
object reuse on 8 MiB and are unsuitable for a performance comparison.

The placed-listing fix passed the same 8 MiB self-build on manifest
`fnv1a64:cbb5b8351b45f216`. Cold built all 219 objects in 242.40 s.
Warm reused all 219 in 7.70 s. Both matched the live 392,568-byte Rust
Hunk and the bootstrap.

The named-constant acquisition fix passed on manifest
`fnv1a64:13759a989f6114c9`. At 8 MiB, cold built 219 objects in
245.60 s and warm reused all 219 in 7.96 s. Both phases matched the live
392,608-byte Rust Hunk and the bootstrap.

The unused-macro listing fix passed on manifest
`fnv1a64:53724bd63ad4dd56`. At 8 MiB, cold built 219 objects in
240.64 s and warm reused all 219 in 7.84 s. Both phases matched the live
392,632-byte Rust Hunk and the bootstrap.

The repeated-loop listing fix passed on manifest
`fnv1a64:12a8ac11ea43e133`. At 8 MiB, cold built 219 objects in
239.22 s and warm reused all 219 in 7.80 s. Both phases matched the live
393,060-byte Rust Hunk and the bootstrap.

The expanded macro listing fix passed on manifest
`fnv1a64:73059f413cc857ab` with 340 source files. At 8 MiB, cold built
219 objects in 242.52 s and warm reused all 219 in 7.84 s. Both phases
matched the live 394,068-byte Rust Hunk and the bootstrap. Workspace
validation overlapped the start of the cold phase.

The inactive-loop listing fix passed on manifest
`fnv1a64:49bce17f9da8f679`. At 8 MiB, cold built 219 objects in 245.54 s
and warm reused all 219 in 7.84 s. Both phases matched the live
394,304-byte Rust Hunk and the bootstrap. Workspace validation overlapped
the start of the cold phase.

The expanded segment listing fix passed on manifest
`fnv1a64:b6bdb1c30bbfa613`. At 8 MiB, cold built 219 objects in 259.42 s
and warm reused all 219 in 8.02 s. Both phases matched the live
394,568-byte Rust Hunk and the bootstrap. Host tests and compilation
overlapped the cold phase.

The expanded statement listing fix passed on manifest
`fnv1a64:8d55309ce9f0fd6b`. At 8 MiB, cold built 219 objects in 385.32 s
and warm reused all 219 in 8.34 s. Both phases matched the live
394,528-byte Rust Hunk and the bootstrap. The next slice's workspace
validation ran concurrently with the cold phase.

The deferred conditional loop listing fix passed on manifest
`fnv1a64:b699d38d1baa9d3c`. At 8 MiB, cold built 219 objects in 240.76 s
and warm reused all 219 in 7.74 s. Both phases matched the live
394,720-byte Rust Hunk and the bootstrap.

The scoped loop listing fix passed on manifest
`fnv1a64:40ed8e4283554e51`. At 8 MiB, cold built 219 objects in 247.22 s
and warm reused all 219 in 8.08 s. Both phases matched the live
394,644-byte Rust Hunk and the bootstrap. Host workspace tests and the
next slice's candidate compilation overlapped the cold phase.

The Hunk listing fix passed on manifest
`fnv1a64:c52cb60f6d821ff7`. At 8 MiB, cold built 219 objects in 249.10 s
and warm reused all 219 in 7.88 s. Both phases matched the live
394,724-byte Rust Hunk and the bootstrap. Host workspace tests and the
next slice's candidate compilation overlapped the cold phase.

The template include listing fix passed on manifest
`fnv1a64:1decb9fdff960e6e`. At 8 MiB, cold built 219 objects in 241.94 s
and warm reused all 219 in 7.72 s. Both phases matched the live
394,756-byte Rust Hunk and the bootstrap. Host workspace tests and the
next slice's candidate compilation overlapped the cold phase.

The conditional include listing fix passed on manifest
`fnv1a64:70debd5c9096cf0c`. At 8 MiB, cold built 219 objects in 241.90 s
and warm reused all 219 in 7.64 s. Both phases matched the live
395,100-byte Rust Hunk and the bootstrap. Host workspace tests overlapped
the cold phase.

The unscoped source-acquiring loop listing fix passed on manifest
`fnv1a64:a97082ee0059cf77`. At 8 MiB, cold built 219 objects in 245.84 s
and warm reused all 219 in 7.60 s. Both phases matched the live
395,272-byte Rust Hunk and the bootstrap. Host workspace tests and the
next slice's candidate compilation overlapped the cold phase.

The iterable and scoped source-acquiring loop listing fix passed on
manifest `fnv1a64:224bd470819db5f4`. At 8 MiB, cold built 219 objects in
247.64 s and warm reused all 219 in 7.94 s. Both phases matched the live
395,336-byte Rust Hunk and the bootstrap. Host workspace tests and the
next slice's candidate compilation overlapped the cold phase.

The direct template source-acquiring loop listing fix passed on
manifest `fnv1a64:7190dcea8909557f`. At 8 MiB, cold built 219 objects in
247.26 s and warm reused all 219 in 7.72 s. Both phases matched the live
395,412-byte Rust Hunk and the bootstrap. Host workspace tests and the
next slice's candidate compilation overlapped the cold phase.

The authored listing count fix passed on manifest
`fnv1a64:83646e260459df2d`. At 8 MiB, cold built 219 objects in 244.26 s
and warm reused all 219 in 7.82 s. Both phases matched the live
395,972-byte Rust Hunk and the bootstrap. Host workspace tests and the
next slice's candidate compilation overlapped the cold phase.

The labeled section boundary listing fix passed on manifest
`fnv1a64:e09264cfe7c66fcc`. At 8 MiB, cold built 219 objects in 242.42 s
and warm reused all 219 in 7.72 s. Both phases matched the live
396,168-byte Rust Hunk and the bootstrap. Host workspace tests and
compilation for the next fix overlapped the cold phase.

The shared data `.fill` fix passed on manifest
`fnv1a64:a2e8c4885a837073`. At 8 MiB, cold built 219 objects in 372.38 s
and warm reused all 219 in 8.04 s. Both phases matched the live
396,792-byte Rust Hunk and the bootstrap. Host compilation and workspace
tests overlapped the cold run.

The 65C02 bit-branch package fix passed with external 68020 package
`fnv1a64:223f9cd2d0d11c46` and the same source manifest
`fnv1a64:a2e8c4885a837073`. At 8 MiB, cold built 219 objects in 344.44 s
and warm reused all 219 in 7.84 s. Both phases matched the live
396,792-byte Rust Hunk and the bootstrap. Host compilation and workspace
tests overlapped the cold run.

The wide `.res` fix passed on manifest `fnv1a64:1994e97b4b07ae74`.
At 8 MiB, cold built 219 objects in 248.32 s and warm reused all 219 in
7.86 s. Both phases matched the live 396,784-byte Rust Hunk and the
bootstrap. Host compilation for the following slice overlapped the cold
run.

The MOS bracket and flat-prefix fix passed on manifest
`fnv1a64:04aca6b4f0da124b`. At 8 MiB, cold built 219 objects in 382.48 s
and warm reused all 219 in 8.12 s. Both phases matched the live
396,968-byte Rust Hunk and the bootstrap. Host compilation and workspace
tests overlapped the cold run.

The 45GS02 PHW immediate fix passed with external 68020 package
`fnv1a64:34cdd47faeadd452` and source manifest
`fnv1a64:04aca6b4f0da124b`. At 8 MiB, cold built 219 objects in 370.82 s
and warm reused all 219 in 8.16 s. Both phases matched the live
396,968-byte Rust Hunk and the bootstrap. Host compilation and workspace
tests overlapped the cold run.

The MOS stack-mode and lexical named-operand fix passed on manifest
`fnv1a64:09fd0fcf4cfc9634`. At 8 MiB, cold built 219 objects in 402.64 s,
and warm reused all 219 in 15.92 s. Both phases matched the live
397,000-byte Rust Hunk and the bootstrap. Host compilation and workspace
tests overlapped both phases.

The fixed relative-word fix passed with external 68020 package
`fnv1a64:b2e2cb092e9a3097` and source manifest
`fnv1a64:09fd0fcf4cfc9634`. At 8 MiB, cold built 219 objects in 248.18 s,
and warm reused all 219 in 7.82 s. Both phases matched the live
397,000-byte Rust Hunk and the bootstrap. Host workspace tests ran during
the cold phase.

The 65816 PEI fix passed with external 68020 package
`fnv1a64:b2e2cb092e9a3097` and source manifest
`fnv1a64:09fd0fcf4cfc9634`. At 8 MiB, cold built 219 objects in 255.72 s
and warm reused all 219 in 8.34 s. Both phases matched the live 397,000-byte
Rust Hunk and the bootstrap. Host workspace tests overlapped the cold phase.

The fixed 65816 long-address fix passed with external 68020 package
`fnv1a64:45b40baffe8cb87d` and source manifest
`fnv1a64:dc49869a1fc4af88`. At 8 MiB, cold built 219 objects in 249.98 s
and warm reused all 219 in 7.98 s. Both phases matched the live 397,024-byte
Rust Hunk and the bootstrap. Host workspace tests overlapped both phases.

The Rust 45GS02 branch layout fix passed a fresh run with the same
external 68020 package and source manifest as the fixed long-address
check. At 8 MiB, cold built 219 objects in 255.30 s and warm reused
all 219 in 7.96 s. Both phases matched the live 397,024-byte Rust Hunk
and the bootstrap. Host baseline tests overlapped the native run.

The native 45GS02 adaptive branch fix passed with external 68020 package
`fnv1a64:db7c5bb6f068a353` and source manifest
`fnv1a64:9b91710f1e3c220c`. At 8 MiB, cold built 219 objects in 256.66 s
and warm reused all 219 in 7.92 s. Both phases matched the live 397,296-byte
Rust Hunk and the bootstrap. Host workspace tests overlapped the native run.

The grouped scalar operand repair passed with the same external 68020 package
and source manifest `fnv1a64:3313d4d674175b84`. At 8 MiB, cold built 219
objects in 256.12 s and warm reused all 219 in 8.20 s. Both phases matched
the live 397,332-byte Rust Hunk and the bootstrap. Host workspace tests
overlapped the native run.

The template visibility repair passed with the same external 68020 package
and source manifest `fnv1a64:2a70c398e71d86e3`. At 8 MiB, cold built 219
objects in 255.34 s and warm reused all 219 in 8.04 s. Both phases matched
the live 397,624-byte Rust Hunk and the bootstrap.

The wildcard lexical binding repair passed with the same external 68020
package and source manifest `fnv1a64:25a553aec506547e`. At 8 MiB, cold built
219 objects in 253.66 s and warm reused all 219 in 7.94 s. Both phases
matched the live 397,796-byte Rust Hunk and the bootstrap.

The 65816 immediate-width state repair passed with external 68020 package
`fnv1a64:a96f95f3a2ab950c` and source manifest
`fnv1a64:17e48730084a52bb`. At 8 MiB, cold built 219 objects in 257.08 s
and warm reused all 219 in 8.02 s. Both phases matched the live 399,172-byte
Rust Hunk and the bootstrap.

The 65816 block-move package repair passed the same 8 MiB self-build with the
identical 68020 package and source manifest. Cold built all 219 objects in
256.04 s and warm reused all 219 in 11.20 s. Both 399,172-byte executables
matched the live Rust Hunk and the bootstrap.

The file-derived module repair passed with external 68020 package
`fnv1a64:a96f95f3a2ab950c` and source manifest
`fnv1a64:ed25694c288fff39`. At 8 MiB, cold built 219 objects in 263.30 s
and warm reused all 219 in 8.22 s. Both 399,176-byte executables matched the
live Rust Hunk and the bootstrap.

The 65816 default-data-bank selector repair passed a separate 8 MiB self-build
with the same 68020 package and source manifest. Cold built 219 objects in
275.84 s and warm reused all 219 in 8.24 s. Both 399,176-byte executables
matched the live Rust Hunk and the bootstrap.

The authored warning-listing repair passed with external 68020 package
`fnv1a64:a96f95f3a2ab950c` and source manifest
`fnv1a64:30209db112959621`. At 8 MiB, cold built 219 objects in 255.46 s
and warm reused all 219 in 8.26 s. Both 401,352-byte executables matched
the live Rust Hunk and the bootstrap. The ownership annotations changed
the manifest to `fnv1a64:b13aee3ae8356511`. Both host executables
remained byte-identical.

## Earlier performance qualification

This performance/simplification phase is **closed for now**. No optimization or
parity work starts from the deferred ideas below without a new assignment.
Chronology, abandoned designs and older raw investigations are in Git.

The maintained implementation at `46b11dcd` is 117,177 native production lines
across 284 `.asm`/`.i` files excluding debug/tests. It uses one preparation path,
sparse unbound configuration in `.ofi`, persistent `.ofm` objects, a resident
lexical hash/link bridge and resident semantic entries. Names retain independent
64 KiB backing. No temporary paging probes, experiment switches or duplicate
reference executors remain in production. Supported library/reference behavior,
including `--reference-modules`, is intentional and remains.

This phase qualified its 297-file current-source self-host (2,885,225 B),
`fnv1a64:6414dc7f0c707e29`; external BS41 m68020 package 344,482 B,
`fnv1a64:409b3467dcaa74f7`. Cold/edited/warm completes in **176/29/22 seconds**.
Cold reproduces the complete **333,796-byte** bootstrap and live Rust output.
Edited rebuilds three modules/reuses 192; warm reuses all 195; each output matches
its own fresh Rust oracle. These own-source times are qualification, not the
identical-input speed comparison below. The eight-second goal is not reached.

Environment: unrestricted 68020, **8 MiB total RAM**, installed Workbench/startup
utilities with plain backdrop, **64 KiB stack**, external packages, default disk
capture and one `build/ofm` directory. No current physical A6000 timing, resident
capture or embedded-package self-build qualification is inferred.

## Comparison rules and resource limits

Release timings and instrumented heap/work counters are separate runs. Each
comparison keeps source bytes, package, command, edit and oracle inputs identical.
The edit adds one byte to the private progress string. Guest elapsed resolution
is one second; one pair is an observation, not a precision estimate. Small mixed
differences do not establish speedups. Never add gains across different inputs.

All positive native claims require fresh case-bound completion, explicit zero
exit and complete live Rust equality; timeouts, partial output or launcher success
are not proof. See the [native parity contract](../../agents/rules/native-rust-parity-porting.md).
The latest phase also passes six focused native tests/seven guest controls,
including the 12,000-entry resource probe, binary/Hunk output, colliding buckets,
imported struct members, canonical binding, import routing and name retirement.
Boundary/inventory, instrumentation/proof ownership, formatting and workflow guards
pass. This does not qualify every ignored test or full language/CPU/output parity;
[product status](native-runtime-reset.md) owns those gaps.

Budget: **6.5 MiB process / 1.5 MiB AmigaOS**. Heap is tracked ownership, not total
process peak. The largest latest accounted floor is **3,859,656 B**: instrumented
linked reservation + tracked peak + stack; package allocation is already in heap.
The remaining 2,956,088 B must cover untracked allocator/DOS/loader costs and is
not a measured complete-process margin. Success proves this 8 MiB desktop case,
not arbitrary desktop workloads or 2 MiB fit. All latest accounting phases end
at zero ownership, balance allocations/frees and report no allocation/profile error.

## Resident semantic entries

`46b11dcd` removes Entry disk attachment in `lexical.configure`; the shared pager's
existing RAM chunks preserve append, copied access, proxy links, declarations,
logical limits and retirement. Names remain backed. There is no new cache or
executor. Production falls **117,181→117,177 lines (−4)**; release bytes
333,820→333,796; linked reservation 379,848→379,828 B.

Frozen 297-file / 2,885,191-byte input and unchanged package:

| Full build | Reference | RAM entries | Difference |
| --- | ---: | ---: | ---: |
| Cold release seconds | 204 | 180 | −24 s / 11.8% |
| Edited release seconds | 41 | 30 | −11 s / 26.8% |
| Warm release seconds | 29 | 23 | −6 s / 20.7% |
| Cold tracked peak, bytes | 3,239,128 | 3,398,336 | +159,208 B |
| Edited/warm tracked peak, bytes | 2,964,160 | 3,357,376 | +393,216 B |

The configuration table has **12,645 entries / 455,220 logical bytes**. Before
this change, each edited/warm build read **2,104,305,840 B / 64,234 transfers** and
wrote **79,049,952 B / 2,414 transfers** for those entries. All Entry transport,
evictions and reloads now fall to **zero**. Name traffic is exactly unchanged:
811,648,780 B / 24,785 reads, 491,227 B / 16 writes per edited/warm build.

Warm transport boundaries measured 6.81 s Entry / 2.52 s Name; edited measured
10.33/2.58 s. They include fixed passive clock overhead and variation, not precise
release savings. Exclusive frozen probes reuse existing MEMD fields, clocks and
64-bit byte totals; other detail gates are off and disabled output is byte-identical.
Total cold gain also includes private-owner effects, not just configuration I/O.
Existing progress reports show driver reassembly 10.78→7.38 s, linking about 4.7 s.

The configuration Entry payload grows **64→448 KiB**; maximum simultaneous Entry
payload across owners **96→480 KiB**. Name payload stays <=64 KiB. Cumulative
allocations rise 1,277,952 B cold, 524,288 B edited and 393,216 B warm. These are
not peak deltas. All are freed. Independent lifetime peaks explain why cold peak
rises by less than the configuration-owner capacity increase.

Whole 36-byte rows pack 910 per 32 KiB RAM chunk, without flat-array resize
copies. The 65,535-entry logical limit allows **2,392,064 B payload per owner**,
plus directory metadata. This deliberately replaces the old fixed Entry cap;
not every maximum-sized pair of scopes is promised to fit. The resource probe
checks exact 14-chunk/458,752-byte residency for 12,000 entries, dense bases/live
extents, no backing, bounded names, alias/update behavior and cleanup.

Frozen reference/candidate sources, actors, schema, raw captures and comparisons:
`/private/tmp/opforge-entry-paging-plmLNb/` (`comparison.json`, `*-summary.json`,
`selfhost-proof.json`, `diagnostic/schema.json`). The reference is preserved
outside the repository; probes are absent from maintained source.

## Resident name index

`bff22e71` reuses the eight-byte lexical bridge: folded u16 hash and u16 bucket
link replace a redundant semantic-entry offset; the name-pager offset remains.
Checked `identity * 36` locates dense Entry rows. Stable splitting and both lookup
consumers use resident links; unrelated proxy chains keep payload `Entry.Next`.
No ordinary-lookup hash filter or additional resident table was added.

Frozen 297-file / 2,884,517-byte input, same BS41 package:

| Measure | Reference | Resident bridge |
| --- | ---: | ---: |
| Cold/edited/warm release seconds | 206/42/31 | 192/37/27 |
| Cold/edited/warm tracked peak, bytes | 3,239,392 / 2,964,160 / 2,964,160 | Unchanged |
| All bucket-growth diagnostic seconds | 6.284 / 3.877 / 3.557 | 0.119 / 0.0257 / 0.0211 |
| Growth pager reads/writes | About 1.15 GB in configuration per edited/warm build | Zero |

Growth counts/visited identities are unchanged: six configuration growths revisit
16,128 entries; this is not a live-entry count. The change adds 35 production
lines / 52 file bytes, removes 296 B scratch and reduces linked reservation 224 B.
Full updated-source self-host passed separately at 196/38/28 s, exact 333,820 B.
Receipts: `/private/tmp/opforge-resident-index-S64MY3/`; initial growth attribution
at `/private/tmp/opforge-bucket-growth-BxyJKN/`. A rejected overflowing diagnostic
was not used as proof; accepted counting covered only real growth intervals.

## BS44 release self-build

The source-ordered state directive change passed a fresh full cold and warm
self-build with external BS44 packages and default disk capture. The FS-UAE
68020 guest used 8 MiB, installed Workbench 47.2 and a 64 KiB stack. Cold built
all 220 objects in 249.24 s. Warm reused all 220 in 8.18 s. Each phase
completed with exit zero and left capture scratch empty. Both 403,896-byte
Hunks matched the live Rust output and the bootstrap byte for byte. The
343-file source manifest is `fnv1a64:a13df5972014c7b8`. Host tests overlapped
the cold run, so these times establish completion and reuse on 8 MiB.

The explicit `,l` selector change passed a fresh cold and warm build with the
same manifest. Cold built all 220 objects in 288.94 s and warm reused them in
8.34 s. Both 403,896-byte outputs again matched the bootstrap and live Rust.
Host validation and prototype builds overlapped the cold run.

The physical loop-listing change passed on source manifest
`fnv1a64:955125a179d724a9`. Cold built 220 objects in 261.50 s and warm
reused all 220 in 8.10 s. Both 404,492-byte outputs matched the bootstrap
and live Rust, with empty capture scratch. Workspace validation overlapped
the cold run.

## BS45 release self-build

The contextual addressing change passed a fresh full cold and warm self-build
with external BS45 packages, default disk capture and the same 8 MiB guest.
Cold built all 220 objects in 281.74 s. Warm reused all 220 in 8.38 s.
Both phases completed with exit zero, released capture scratch and matched
the 404,940-byte bootstrap and live Rust Hunk. The 343-file source manifest
is `fnv1a64:f0a394182263124c`. Host checks overlapped the cold run. An export
with the final compact selector writer produced an identical bootstrap,
live Rust Hunk and 68020 package.

The generated-loop listing change passed the same fresh 8 MiB proof. Cold
built all 220 objects in 260.20 s. Warm reused all 220 in 8.22 s. Both
phases matched the 405,080-byte bootstrap and live Rust Hunk, with empty
capture scratch. The 343-file source manifest is
`fnv1a64:90df3ce973f5e613`.

Retaining warning context from skipped physical loops passed a fresh
full cold and warm self-build in the same 8 MiB guest. Cold rebuilt
all 220 objects in 270.14 s. Warm reused all 220 in 8.34 s. Both
phases matched the 405,264-byte bootstrap and live Rust Hunk, with
empty capture scratch. The source manifest is `fnv1a64:19cd7f6bd844c96a`.

Physical runtime include warning context passed a fresh 8 MiB full
self-build. Cold rebuilt 220 objects in 265.74 s. Warm reused all
220 in 8.30 s. Both phases matched the 406,108-byte bootstrap and
live Rust Hunk, with empty capture scratch. The source manifest is
`fnv1a64:578763c8e6fa12fd`.

Template preparation in retained match arms passed the full 8 MiB cold
and warm self-build. Cold rebuilt all 220 objects in 288.34 s and
warm reused all 220 in 8.36 s. Both phases matched the 406,164-byte
bootstrap and live Rust Hunk, with empty capture scratch. The source
manifest is `fnv1a64:cf63d3635a3ae5fa`.

Preparation inside ordinary conditional template arms passed the same
fresh 8 MiB proof. Cold rebuilt 220 objects in 275.78 s. Warm reused
all 220 in 8.42 s. Both phases matched the 406,228-byte bootstrap
and live Rust Hunk, with empty capture scratch. The source manifest
is `fnv1a64:1ea1833b60657307`.

Runtime macro warning context passed the fresh 8 MiB cold and warm
self-build. Cold rebuilt 220 objects in 274.64 s and warm reused all
220 in 11.88 s. Both phases matched the 407,728-byte bootstrap and
live Rust Hunk, with empty capture scratch. Host tests overlapped
the run. The 344-file source manifest is `fnv1a64:032e3caf8a666d3b`.

Runtime segment and typed statement warning context passed the fresh
8 MiB cold and warm self-build. Cold rebuilt 220 objects in 256.78 s
and warm reused all 220 in 9.60 s. Both phases matched the
407,856-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:2ec4f9a7d97a96e2`.

Labeled runtime segment and statement context passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 397.24 s
and warm reused all 220 in 18.66 s. Both phases matched the
407,884-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:9db6ea610b21d391`. Host qualification overlapped this run.

68000 absolute member selection passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 404.26 s
and warm reused all 220 in 8.16 s. Both phases matched the
407,900-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:7033622c45667878`.

Warning context after includes in authored templates passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 331.88 s
and warm reused all 220 in 8.12 s. Both phases matched the
408,292-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:1998942b88e19663`.

Inactive namespace ownership and listing context passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 400.42 s
and warm reused all 220 in 16.56 s. Both phases matched the
408,516-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:3ddfa3f25eed72f9`. Host qualification overlapped this run.

Same-module qualified template routing passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 439.84 s
and warm reused all 220 in 13.34 s. Both phases matched the
408,976-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:44e08414f5a8e921`. Host qualification overlapped this run.

Motorola MOVEP selector ordering passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 417.80 s
and warm reused all 220 in 8.04 s. Both phases matched the
408,976-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:44e08414f5a8e921`. Host qualification overlapped this run.

Motorola PC-indexed fixup selection passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 417.36 s
and warm reused all 220 in 8.48 s. Both phases matched the
408,976-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:44e08414f5a8e921`. Host qualification overlapped this run.

68080 immediate-word range selection passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 444.80 s
and warm reused all 220 in 9.26 s. Both phases matched the
408,976-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:44e08414f5a8e921`.
Host qualification overlapped this run.

68080 register-index projections passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 438.70 s
and warm reused all 220 in 8.66 s. Both phases matched the
409,132-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:7216c11b5c123b2b`.
Host qualification overlapped this run.

68080 TEX expression paths passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 475.50 s
and warm reused all 220 in 17.56 s. Both phases matched the
409,424-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:7c0d5cd1be068cb1`.
Host qualification overlapped this run.

Unused qualified template import collisions passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 490.40 s
and warm reused all 220 in 13.04 s. Both phases matched the
410,232-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:ff938b48e6fbc4a1`.
Host qualification overlapped this run.

Authored generated skipped warning context passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 261.22 s
and warm reused all 220 in 9.92 s. Both phases matched the
410,556-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:44c65b655391a7e5`.

Labeled inactive namespace delimiters passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 246.88 s
and warm reused all 220 in 7.98 s. Both phases matched the
410,628-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:e6170e20db249afb`.

Deferred operand-named namespace delimiters passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 243.20 s
and warm reused all 220 in 7.90 s. Both phases matched the
410,704-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:a0ce43c0be6761d8`.

68080 immediate PERM and STOREM3 passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 451.00 s
and warm reused all 220 in 19.18 s. Both phases matched the
410,704-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:a0ce43c0be6761d8`.
Host qualification overlapped this run.

Intel-family byte loads and dialect-specific jumps passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 279.92 s
and warm reused all 220 in 11.14 s. Both phases matched the
410,704-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:a0ce43c0be6761d8`.
Other host qualification overlapped part of this run.

Zilog word and wrapped (HL) loads passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 399.10 s
and warm reused all 220 in 17.82 s. Both phases matched the
410,704-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:a0ce43c0be6761d8`.
Host qualification overlapped this run.

Z80 zero-displacement IX and IY loads passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 312.76 s
and warm reused all 220 in 13.80 s. Both phases matched the
410,704-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:a0ce43c0be6761d8`.
Host qualification overlapped this run.

Motorola 6809 and 6309 inherent and immediate modes passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 309.76 s
and warm reused all 220 in 8.40 s. Both phases matched the
410,704-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:a0ce43c0be6761d8`.
Host qualification overlapped this run.

Motorola 6809 and 6309 signed short and long branches passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 364.40 s
and warm reused all 220 in 8.46 s. Both phases matched the
410,704-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:a0ce43c0be6761d8`.
Host qualification overlapped this run.

Motorola 6809 and 6309 transfer and exchange pairs passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 395.32 s
and warm reused all 220 in 8.44 s. Both phases matched the
410,704-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:a0ce43c0be6761d8`.
Host qualification overlapped this run.

Z80 signed index displacements passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 256.22 s
and warm reused all 220 in 8.16 s. Both phases matched the
411,680-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:e7be7bfe01b2da2f`.

Motorola 68080 four-operand VPERM passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 321.68 s
and warm reused all 220 in 8.32 s. Both phases matched the
411,820-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:45dc3721d4ece331`.
Host qualification overlapped this run.

Motorola 6809 and 6309 stack register lists passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 365.22 s
and warm reused all 220 in 8.26 s. Both phases matched the
412,376-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:d0bf9f3a3279e626`.
Host qualification overlapped this run.

Intel-family ADD catalog passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 374.56 s
and warm reused all 220 in 8.32 s. Both phases matched the
412,376-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:d0bf9f3a3279e626`.
Host qualification overlapped this run.

Z80 absolute word LD package passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 272.12 s
and warm reused all 220 in 8.56 s. Both phases matched the
412,968-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:8e0fd58cec11cec1`.
Workspace qualification overlapped this run.

Per-family portable runtime package exports passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 369.08 s
and warm reused all 220 in 8.44 s. Both phases matched the
412,968-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:8e0fd58cec11cec1`.
Workspace qualification overlapped this run.

Motorola 6809 and 6309 signed five-bit indexed offsets passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 258.32 s
and warm reused all 220 in 8.20 s. Both phases matched the
413,252-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:2cb7f28903afa7e9`.
Workspace qualification overlapped this run.

Automatic family package loading passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 449.30 s
and warm reused all 220 in 20.04 s. Both phases matched the
413,912-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:8386b467085567f8`.
Workspace tests and host package qualification overlapped this run.

CPU support directory and per-CPU loading passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 220 objects in 358.42 s
and warm reused all 220 in 8.46 s. Both phases matched the
414,076-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:101cf193b5c50505`.
Workspace qualification overlapped this run.

Native shared family dictionaries passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 221 objects in 398.90 s
and warm reused all 221 in 9.02 s. Both phases matched the
415,332-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:ebffed3c94a5e763`.
The workspace suite overlapped this run. The warm build reused the package loader and its dependent modules.

Motorola 6809 and 6309 wider signed indexed offsets passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 221 objects in 271.62 s
and warm reused all 221 in 8.66 s. Both phases matched the
415,332-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:ebffed3c94a5e763`.

Selected and wildcard template-import collisions passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 221 objects in 272.22 s
and warm reused all 221 in 8.76 s. Both phases matched the
415,704-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:46b927796aeb7178`.

Deferred label-prefixed namespaces passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 221 objects in 269.88 s
and warm reused all 221 in 8.78 s. Both phases matched the
416,496-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:d499baaaa33c85de`.

Attached Motorola branch qualifiers passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 221 objects in 297.60 s
and warm reused all 221 in 8.62 s. Both phases matched the
416,844-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:e5e214e7b5768c9c`.

Motorola 68080 LEA operand-shape ordering passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 221 objects in 281.32 s
and warm reused all 221 in 8.78 s. Both phases matched the
416,844-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:e5e214e7b5768c9c`.

Z80 and 8085 immediate subtract passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 221 objects in 269.54 s
and warm reused all 221 in 8.72 s. Both phases matched the
416,844-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:e5e214e7b5768c9c`.

Z80 IX and IY stack instructions passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 221 objects in 271.10 s
and warm reused all 221 in 8.72 s. Both phases matched the
416,844-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:e5e214e7b5768c9c`.

Z80 unprefixed INC and DEC passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 221 objects in 311.84 s
and warm reused all 221 in 8.86 s. Both phases matched the
416,844-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:e5e214e7b5768c9c`.
The workspace suite overlapped the cold run.

Z80 immediate AND and the shared Intel byte-immediate encoder passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 221 objects in 316.56 s
and warm reused all 221 in 8.78 s. Both phases matched the
416,844-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:e5e214e7b5768c9c`.
The workspace suite overlapped the cold run.

Z80 and Intel 8085 byte-immediate ALU forms passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 221 objects in 313.12 s
and warm reused all 221 in 8.92 s. Both phases matched the
416,844-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:e5e214e7b5768c9c`.
The workspace suite overlapped the cold run.

Z80 table-backed register, exchange and implied forms passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 221 objects in 306.92 s
and warm reused all 221 in 8.88 s. Both phases matched the
416,844-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:e5e214e7b5768c9c`.
The workspace suite overlapped the cold run.

Z80 indexed-memory and half-index operand forms passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 221 objects in 303.80 s
and warm reused all 221 in 8.66 s. Both phases matched the
416,844-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:e5e214e7b5768c9c`.
The workspace suite overlapped the cold run.

The Z80 jump and Intel-family port I/O catalog changes passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 221 objects in 272.70 s
and warm reused all 221 in 11.26 s. Both phases matched the
416,844-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:e5e214e7b5768c9c`.
Forty focused native cases verified exact outputs and expected rejections across Z80 and 8085. The workspace passed 3,863 tests with 881 ignored.

The Z80 CB and interrupt mode changes passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 221 objects in 438.58 s
and warm reused all 221 in 9.08 s. Both phases matched the
416,884-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:1da8ef01191cfe30`.
The clean workspace rerun passed 3,865 tests with 884 ignored. All 26 focused native cases completed, and both unchanged Z80 examples matched live Rust and their stored HEX references.

The mapped Z80 control instruction changes passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 221 objects in 304.12 s
and warm reused all 221 in 8.54 s. Both phases matched the
416,884-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:1da8ef01191cfe30`.
Thirty-six focused native cases passed, and all 48 unchanged Intel-family cases matched live Rust or completed with their expected rejection. The workspace passed 3,865 tests with 885 ignored.

The Motorola 6809 and 6309 auto-index changes passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 221 objects in 269.66 s
and warm reused all 221 in 8.52 s. Both phases matched the
417,344-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:3d4795d032faa65a`.
All 34 focused cases and the unchanged 68000 addressing matrix passed. The workspace passed 3,865 tests with 886 ignored.

The remaining Motorola 680x indexed addressing changes passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 221 objects in 269.20 s
and warm reused all 221 in 8.58 s. Both phases matched the
417,448-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:d9f05e779c240b7b`.
All 68 focused cases passed, and all five unchanged 680x examples matched Rust and their stored HEX references. The workspace passed 3,865 tests with 888 ignored.

The portable Zilog source adapter passed the fresh 8 MiB cold and
warm self-build. Cold rebuilt 221 objects in 257.28 s
and warm reused all 221 in 8.56 s. Both phases matched the
417,448-byte bootstrap and live Rust Hunk with empty capture scratch.
The source manifest is `fnv1a64:d9f05e779c240b7b`.
The workspace passed 3,867 tests with 888 ignored. All four isolated VM-only CLI package tests and all 136 native CPU-family outcomes passed. The opcore audit completed 50 exact outputs and 36 expected rejections. Its strict reference check reported five missing comparable partial artifacts.

## Lean configuration captures

`cc7e9c75` keeps source geometry, tokens and lexemes while omitting unused line
recipes and copied spelling from `.ofi` CFP records through existing `LINE_ABSENT`.
Body-incomplete installation and ordinary late-miss acquisition remain. No extra
format, cache, reader, scheduler or switch was added. See the
[configuration contract](native-incremental-preparation.md).

Frozen 297-file / 2,883,812-byte input, same BS41 package:

| Measure | Reference | Lean CFP |
| --- | ---: | ---: |
| Cold/edited/warm release seconds | 204/43/33 | 202/44/32 |
| Cold tracked peak, bytes | 3,239,392 | 3,239,392 |
| Edited tracked peak, bytes | 3,036,752 | 2,964,160 |
| Warm tracked peak, bytes | 2,972,352 | 2,964,160 |
| CFP bytes, 195 programs | 5,333,744 | 3,076,628 |

The deterministic saving is **2,257,116 B / 42.3%** of CFP payload, not an
established runtime gain. All 21,379 records retain exact token/lexeme/geometry
content; all 195 `.ofm` files remain byte-identical. Allocation traffic falls
8,590,064 / 5,022,128 / 4,703,520 B cold/edited/warm. Net cost is +26 production
lines / 80 file bytes. Own-source proof was separately 200/42/31 s, 333,768 B.
Receipts: `/private/tmp/opforge-cfp-tails-u9oempzd/`.

## Configuration binding and rejected replay shortcuts

Historical boundary diagnostics measured 18.51 s warm in `configureBinding`:
about 9.2 s selected-record name callbacks, 5.3 s schema handling including its
binding, and the remainder in spans/controls/evaluation. These are nested,
probe-bearing boundaries before the storage fixes above, not current additive
costs. Classification was about 0.39 s. Direct binding processed 8,195 rows /
13,814 callbacks; packing/head selection about 0.2–0.4 s and normalization 0.1 s.
The latest pre-RAM Entry diagnostic still attributed 19.89 s warm to the broader
binding/raw-record stage, not ordinary name lookup alone.

A broad configuration bypass cannot restore source-order imports, declaration
ownership, unavailable values, aliases and acquisition effects from final exports.
Early CFP admission is not final object admission. An independent 195-CFP check
qualified **zero whole declarations, schemas or binder callbacks** for omission;
only seven terminal literal evaluations were structural candidates. No useful
runtime saving was proved. Close both the broad replay/restart proposal and its
tiny terminal substitute. The withdrawn 8–13 s forecast is not a current estimate.

Prepared configuration rows would retain contextual binding while adding roughly
650–1,250 production lines to remove the small packing share. That proposal and
the estimated 0.5–1.5 s owner-side name-comparison alternative were declined.
General evaluated-state reuse was estimated at 1,800–2,800 lines before integration
and lacks a demonstrated net simplification. No such implementation remains.
The [configuration reference](native-incremental-preparation.md#closed-alternatives)
keeps the semantic constraints; Git retains the discarded specifications.

## Fragment lookup after a section reopens

A standalone label at the start of a reopened data section can share the final
PC of an earlier fragment. The private module compiler selected that earlier
fragment and refused `$-DirectiveOperandProgram` in `prepare.frontend`.
Fragment lookup now checks the label's source record against the fragment's
closing record. Equality remains valid for a label on the closing record itself.

The 336-file release self-build ran with ordinary disk-backed capture, a
65,536-byte stack and the 68020 8 MiB installed Workbench profile. Each release
assembled its own sources with `opforge src`. The package bytes were identical.
The guest clock measured one cold build and one unchanged build for each revision.

| Revision | Cold | Unchanged | Objects created cold and reused warm |
| --- | ---: | ---: | ---: |
| Configuration window (`a21e7dc3`) | 284 s | 119 s | 199 |
| Closing-record check (`b6516718`) | 234 s | 38 s | 215 |

Both phases at `b6516718` produced the 387,688-byte Hunk byte-for-byte against
the live Rust assembly. The unchanged build reused `frontend` and 15 additional
modules. Shared preparation on that build fell from 64.60 s to 9.90 s.
`output.listing_text`, `output.artifacts`, `driver` and `cli.entry` still
deferred. The release runs establish fit in 8 MiB. Peak usage was unmeasured.

## Qualified simplification comparisons

These older matched workloads retain each change's separate resource result;
**they are not a cumulative speed series or current source totals**. Small mixed
single-pair timing changes below are not established optimizations. Exact older input identities/receipts are recoverable with
`git show 46b11dcd:documentation/plans/native-performance-diagnosis.md`.
Contracts and remaining review scope live in [code review disposition](native-code-review.md),
[structural decisions](native-structural-evolution.md), and their specialized notes.

| Change | Matched release observation | Retained result |
| --- | --- | --- |
| Sole module preparation (`5f8a484c`) | Cold/edited/warm 207/43/36→200/43/32 s | −967 production lines; removed 472 `.bcp` files / 12,968,608 B; cold peak 3,300,416→3,241,776 B, incremental peaks unchanged. |
| Admission-owned readers | Cold/warm 182/48→186/48 s | −133 native lines, −516 file bytes, unchanged heap; immutable geometry admitted once, dynamic checks retained. |
| Reference-selector retirement | Byte-identical 327,852 B executable | −32 native lines, three obsolete controls removed; no runtime/heap saving claimed. |
| Sole streamed Hunk serializer (`b2656f42` reference) | Cold/warm 186/50→183/49 s | −118 production lines, −324 file/linked bytes, unchanged heap; no repeatable speed gain. |
| Instruction-result handoff (`cf13e33f` reference) | Cold/warm 188/50→187/49 s | 115,547→115,390 production lines; −1,032 file bytes, −724 linked bytes, unchanged heap. Ten queries/mirrored proof state removed. |
| Shared package admission/setup (`a5dbb7fc` reference) | Cold/warm 193/51→188/49 s | −249 production lines, −836 file / −816 linked bytes, unchanged heap; no validation cache added. |
| Direct raw recipe capture (`9f6a6eba` reference) | Cold/warm 186/49→189/50 s | −159 production lines; capture storage −747,732 B; allocations −5.07/4.39 MB cold/warm; no speed gain. |
| Preparation-value owner | Cold/warm 190/53→189/53 s | +988 file / +864 linked bytes; unchanged heap/allocations; ownership improvement only. |
| Controller phases | Repeated cold/warm 192/53, 200/54, 190/53; repeat 193/54, 196/54, 197/59 s | Unchanged heap; +52/+144 file bytes; no speed gain established. |
| Compiler result / copied reads / preview policy | One serial series 188/52→192/52→197/55→204/58 s | File deltas −148/+88/−68 B, unchanged heap. Final aligned preview later measured 190/53→190/52; variability prevents causal timing claims. |
| Named owner contracts | Byte-identical output/package | No runtime or storage change. Seven-item quality pass totals +497 physical production lines; improved ownership is not a code-size/speed claim. |
| VM contract consolidation | Cold/warm 187/51→188/53 s | −1,588 package / −1,584 heap / −52 executable bytes; current v1 per VM. |
| Exact projection arrays | Cold/warm 189/54→192/51 s | Package 478,010→346,070 B; peak −131,944 B; executable unchanged. All 16 generated package contents equivalent. |
| ValueVM v1 | Cold/warm 186/51→186/51 s | Same heap, −32 executable/linked bytes. |
| Acquisition packet and aligned DOS FIB | Cold/warm 186/51→187/51 s | Same heap, −76 file / −340 linked bytes; both word-aligned stack residues checked. |

The `.bcp` projection/recovery intermediates are superseded by sole preparation;
their older cold penalties and extra buffers are not current behavior. The rejected
completed-build freshness shortcut is also absent. The last broad Rust assembler
batch passed 1,944 tests; it is historical coverage, not a fresh full-suite run
for this storage phase. Existing macro/source/CPU/output gaps remain in product status.

## Flat m68k root preparation

On the 5,482-line flat workload (4,633 instructions), the native CLI previously
prepared the selected project root privately, deferred it, then replayed it in
the shared frontend. Using the scheduler's root selection reduced both replay
and `processRecord` calls from 10,964 to 5,482. Both builds tokenized 5,482
lines and made three layout sweeps. Three interleaved release runs per build
on an unrestricted FS-UAE 68020 with 8 MiB and a Shell boot gave median guest
times of 8.629 s before and 5.718 s after. Every output matched the live Rust
result (12,362 bytes).

Two diagnostic runs, sampling every 64th call with different phase seeds, put
`processRecord` at 2.86–2.91 s inclusive. Its largest measured child path was
`observeInstructionNames` at 1.65–1.70 s. Within it, `nameObservations.demand`
took 1.37–1.41 s walking the package's 3,436 candidate rows for instruction heads.
The operand-surface service took about 0.11 s across 8,460 calls. These nested
estimates describe the flat workload. The encoder already uses package-owned
candidate ranges. Their cursor and active-package lifetime need review before
sharing that lookup with preparation.

## Maintained implementation decisions

- Stored dependency interfaces and disk module payloads use ordinary per-module
  reuse, one SourceProgram publication order and one root completion driver.
  Unsupported private-module forms keep their genuine shared fallback.
- One finalized flat interface closes values/templates/statements into `.ofm`;
  consumers demand numeric entities through bounded windows, not duplicate whole
  semantic tables. Final Hunk output borrows sections and streams metadata through
  the existing 4 KiB buffer; it allocates no second complete output.
- Package-owned candidate-range search retains stable selection/order semantics.
  Earlier matched cold time 237.70→201.74 s; inspected rows 378.1M→11.49M, same heap.
- Fixed-width lexical copies, bounded import/provider prefix routes, same-owner
  binding-plan reuse, settled-false candidate-plan suppression and object-header
  reuse stay. Historical proofs are scoped, not added to the current gains.
  Same-owner installs measured 182.54→169.02 s cold with +8 B peak; header reuse
  299.902→275.574 s with unchanged 4,604,064 B peak on an older 265-file workload.
- Explicit-input keys and sparse source-origin guards replace lexical journals,
  ambient snapshots, dirty subscriptions and parent chains. Ordinary guards,
  timestamp/size freshness, source order, placement and failure ownership remain.
- One shared pager owns capture/prepared/name/entry storage mechanics. Only names
  have the lexical disk cap; resident Entries replace the former two-page churn.
  Capture uses a 512 KiB base and can retain live pages in spare Fast RAM.
  Prepared records retain their 128 KiB budget.

## Numeric sealing capacity (S2)

The older 190-module inventory found 840,776 B eligible for retirement, but its
conservative seal peak 4,415,840 B was already below global peak 4,498,368 B.
Local retirement therefore did not prove a global peak reduction. Numeric
workspace now retires after canonical exports/addresses/nominals finalize;
values and closed templates live through one flat OFMA write into final OFMI.
Only explicit standalone Facets requests copy the tail. Failed detach/seal paths
retain cleanup ownership. Do not restore a separately serialized interface image.

The old private prepared-page control produced zero objects where five were
expected on both actors. It remains unqualified and supplies no valid private-path
performance comparison.

## Enduring earlier decisions

These bounded historical results remain useful; different inputs/machines are
not a single performance series. Git is the archive for retired implementation.

| Decision | Scoped evidence and disposition |
| --- | --- |
| Stored interfaces | Peak 6,814,688→4,604,064 B; median release 202.576→299.425 s on an older expanded-memory input. Header reuse recovered part of the cost; those runs alone did not prove 8 MiB fit. |
| Closed-cohort warm bypass | Historical 280-file pair: 56.28→8.06 s warm, cold 227.00/228.24 s. Retired for simplicity; keep ordinary `.ofm` reuse and the [design reference](native-structural-evolution.md#warm-start-optimization-retained-as-a-design-reference), not a second scheduler. |
| Public-name and entity/member indexes | Public-name pair 277.572→284.816 s, peak +384 B; numeric binary search neutral. Removed; synthetic counts alone did not justify them. |
| Async object writing | 280.360→279.953 s (0.15%), +3,074 B accounted cost. Retired; no worker without a new demonstrated hardware opportunity. |
| Capture spelling dictionary / numeric interner | Dictionary +30.54 s / ~38 kB; interner runtime-neutral / ~266 kB cold peak. Not promoted; moving IDs upstream must actually remove conversions and overlap. |
| Completed binding/result/pending-only caches | Historical scan ceiling ~1.38 s did not justify invalidation/closure machinery. Unimplemented. |
| Lexical journal replacement | Older metadata 353,768→280,253 B, including 1,225 B sparse origin guards. Explicit keys/current origins retained. |
| Earlier shared-pager consolidation | Historical cold/warm 161/49→200/55 s; cold heap 3,524,400→3,415,744 B. A synthetic permuted read counted 37,000 faults / 1,212,120,000 B for 92,400 logical B. Resident Entries now address that owner; old 128 KiB-cap proposal is superseded, not queued. |
| Import bucket mask | Always use the owner mask; stale 255-mask bug stays fixed with collision/visibility regressions. Current growth is not a fixed 1,024-bucket policy. |
| Opaque assets | Raw bytes independent of text encoding; printable-asset pair 17.115→12.298 s, no-asset control flat. Not a full-build forecast. |
| Record-clear removal / header compaction | A6000 clear-elision pair 117→117 s; no resolved gain. Separate header compaction 64→56 B reduced expanded-memory peak 48,127,880→46,997,384 B. See [earlier measurements](../performance/vm-efficiency.md). |

## Deferred work and qualification limits

The current phase stops here. Reaching eight seconds is still an open objective,
not an active implementation plan. Private progress-string edits still rebuild
the driver; comparing exact old/new public interfaces may eventually avoid that
work, but compile-time values, templates, mappings, transitive providers and
persisted origins need proof. No new invalidation policy is selected.

Schema literal re-evaluation and duplicate typed schema arenas are unmeasured
ideas, not established savings. More macro-only observers and broad configuration
bypass machinery remain closed. Existing library/reference routes are supported
behavior, not obsolete experimental selectors.

This phase does not establish full language/family/output parity, arbitrary
Workbench fit, resident/embedded-package self-builds, current physical A6000 speed
or 2 MiB fit. Follow [product status](native-runtime-reset.md), the
[FS-UAE guide](../../agents/rules/fs-uae.md), and the
[deferred quality assessment](native-structural-evolution.md#deferred-adversarial-decisions)
when selecting new work. No source code or new optimization is authorized by
these notes.

## A6000 release baseline with numeric template lookup

The qualified same-module template fallback composes existing lexical paths
and looks up the result in the active binding namespace. This removes the
text composition on this fallback while preserving declaration and owner checks.

On 27 November 2026 the quiet A6000 Shell pair assembled the same 348-file
self-host input with external packages and `-D OPFORGE_NATIVE_68080`.

| Build | Cold | Warm |
| --- | ---: | ---: |
| Scalar control | 289 s | 9 s |
| Numeric template lookup | 284 s | 10 s |

Both builds matched the live Rust Hunk oracle, and all 222 OFMs matched
between builds. Guest clocks had one-second resolution. The promoted build
uses the scalar 68080 block-copy implementation. The AMMX scanner and the
later cache-admission experiments remain in their experiment branches.
The measured bootstrap SHA-256 was
`c49d61c52601390a23bafed6819efe5eccf10de4806bb8593163fd0a28d2488f`.

## Native Hunk relocation range reuse

The fragment linker already locates the contiguous relocation range in each
validated OFMI image. Hunk fixup emission now walks that borrowed range
directly. The image layout and fixup resolution are unchanged.
[Object lifetime](native-fragment-preparation.md#ofm-lifecycle)

A matched FS-UAE 68020 comparison used 8 MiB total RAM, Workbench 47.2, a
64 KiB stack, default disk capture and `-D OPFORGE_LINK_HUNK_SERVICES`.
Both executables assembled the same candidate source and external package and
archive files. The reference executable was built from `752c041c`.

| Build | Cold / warm guest elapsed | Cold / warm root link |
| --- | ---: | ---: |
| Reference | 236 / 10 s | 1.96 / 1.94 s |
| Borrowed relocation range | 234 / 9 s | 1.80 / 1.84 s |

Both cold builds rebuilt all 231 objects and both warm builds reused all 231.
The four 464,124-byte Hunks matched live Rust, and the stored OFMs matched
between builds. Guest elapsed time is reported to the second. The subsecond
root-link measurement isolates the phase affected by this change.

### Private module instruction selection

A separate instrumented 8 MiB run on the same workload sampled every 128th
encoder call and candidate attempt. Its Hunk and all OFMs matched the release
runs. Private assembly took 38.92 s over 231 calls. Sizing and emission each
selected 112,929 instructions, visited 2,675,371 candidate rows and tried
359,478 recipes, of which 246,549 rejected the operands.

The sampled emission encoder expanded to 12.34 s. About 5.98 s was outside
recipe attempts and 1.93 s was spent on failed attempts. Their sum, about 8 s,
is a ceiling on what skipping the second candidate search could remove in
this profile. The outside-recipe time also includes operand handling and
instrumentation. A whole-module signature that included the selected row, PC,
width and unresolved status matched for six modules. The reuse rate for
individual instructions still needs measurement. Warm OFM reuse ran zero
private assembly and instruction-selection calls.

## December 12, 2026 • Native acquisition and private replay

### Comparison workload

The unmodified executable at `a668f243` did not complete its own source in
the 600 s guest window. This is a failed run, excluded from the timings.
Two input changes let both executables assemble the same program. Starting
from the external-package `export_compact_self_host_bundle` at that revision,
apply these edits **only to a copy of the input tree**.

1. In `src/assembler/prepare/frontend_structured_layout.i`, replace the three
   occurrences of `StructuredUnsetEnd-StructuredUnset` with
   `STRUCTURED_UNSET_BYTES`. Immediately after the `StructuredUnsetEnd` label
   define `STRUCTURED_UNSET_BYTES = StructuredUnsetEnd-StructuredUnset`.
2. In `src/assembler/source/acquisition_capture.i`, replace the first argument
   of `.CAPTURE_APPEND` (`State.Captures+captures.State.Line(a6)`) with
   `0(a4)`. The register already addresses that line.

These 380 source files total 4,055,455 bytes. Live Rust produces the original
472,696-byte Hunk byte for byte (`fnv1a64:3b70094a14aa4dc5`). The branch
handles adjusted symbol differences directly in private instructions after
proving the cancellation and fragment ownership. The shorter macro argument
keeps the call inside the existing argument limit.

### Method

Use the [full comparison test](../../crates/opforge-asm/src/tests/native_full_selfhost_comparison.rs)
and a fresh schema 1 case per run. Set `OPFORGE_FULL_COMPARISON_CASE` to its
JSON path. Use the same frozen inputs, CPU archive, common dictionary and
Rust oracle for both images. Set `input_command` to `src`, `incremental`
and `default_capture` to true and `capture_mode` to `disk`. The external
release images have no bootstrap defines. Run the ignored test serially
with the [FS-UAE settings](../../agents/rules/fs-uae.md), profile
`68020-8m` (2 MiB Chip and 6 MiB Fast) and a 65,536-byte guest stack.
The measurements use the guest CLI's final `Finished` line in each phase.
They exclude boot, Rust assembly and host-side collection.

Require fresh guest completion, exit zero, byte equality with live Rust,
235 cold rebuilds, 235 warm reuses and an empty capture scratch directory.
Compare the stored OFMs individually by filename and contents. Measure
owned heap separately with `OPFORGE_DEBUG_CONTRACTS`,
`OPFORGE_MEMORY_TELEMETRY` and `OPFORGE_MEMORY_TELEMETRY_LOCAL_EXPORT`.
Peak owned heap excludes the executable, stack and OS. Cumulative allocation
counts bytes allocated over time, including replacements.

The local A4000 test template reported Kickstart 47.96 and Workbench 47.2.
With the OS running and the 64 KiB stack selected, the pre-launch guest
snapshot showed 7,456,576 bytes free, including 5,385,920 bytes of Fast RAM.
Use the combined free total for a rough budget. Neither loader overhead nor
fragmentation is tracked and the peak may need Chip RAM.

### Release measurements on the frozen workload

| Image | Cold seconds | Warm seconds | Linked reservation (bytes) |
| --- | ---: | ---: | ---: |
| Baseline `a668f243` | 250.12, 248.36 | 10.50, 10.42 | 535,588 |
| Compact fragment storage `916dabb5` | 229.28 | 10.56 | 536,264 |
| Direct emitter, 1 MiB base `7004b7b1` | 225.36 | 10.38 | 536,180 |
| Direct emitter, 512 KiB base `2bcb8e4b` | 226.60, 222.90 | 10.18, 10.20 | 536,180 |
| Direct schedule observation `5e629339` | 224.82, 221.24 | 10.56, 10.10 | 536,104 |

The average of two cold runs fell from 249.24 to 223.03 s (10.5%). Warm
time moved from 10.46 to 10.33 s. These small samples do not establish a
material warm speedup. At the direct emitter checkpoint the 1 MiB timing fell
within the range of the two 512 KiB runs. The smaller budget may increase
disk writes on physical storage.
There is no physical A6000 measurement here.

The new PRVM path stores eight bytes per fragment, down from 32, and expands
only when a caller needs full rows. Body capture avoids repeated admission
scans. Statement and instruction selection skip redundant work while retaining
the package's rules, ordering and diagnostic checks. See
[raw recipe capture](native-code-review.md#raw-recipe-capture).

| Instrumented measurement | Baseline | Final `5e629339` |
| --- | ---: | ---: |
| Cold peak owned bytes | 5,593,336 | 5,069,048 |
| Warm peak owned bytes | 2,274,848 | 2,228,640 |
| Cold cumulative allocation (bytes) | 271,539,624 | 256,117,040 |
| Warm cumulative allocation (bytes) | 28,726,056 | 28,458,304 |
| Cold binding and raw record preparation (s) | 139.97 | 122.42 |

All four instrumented phases released all owned bytes. Deducting the
instrumented linked reservation (541,376 bytes) and cold peak from the
pre-launch free total leaves 1,846,152 bytes before loader and other
untracked overhead. This is a budget estimate. The base budget
accounts for the 524,288-byte reduction in cold peak. The earlier compact
storage trial with the 1 MiB budget still peaked at 5,593,336 bytes.
A shortcut for head admission produced different objects despite an exact
linked Hunk and was discarded. Extra import routing state and a separate
ordinary-line shortcut also failed to justify their costs.

### Self-host and controls

With the schedule copy removed and the first acquisition observation restored
(`5e629339`), two fresh runs built the branch's **unmodified** 380-file source
export, digest `fnv1a64:3ea637dfc3bcfa30`. Both rebuilt all 235 objects and
reused all 235 warm. The objects were identical between runs. Cold and warm
Hunks matched both the bootstrap and live Rust at 473,220 bytes. Elapsed times
were 222.70 / 10.40 s and 222.26 / 10.52 s. These use different source from
the frozen comparison.

Two smaller 68020 controls used a root calling one public routine in a second
module. For each index `i` from 0 through 1,535 the routine loads
`(17 * i) % 127` into D0 with `moveq`, then emits `add.l d0,d1`,
`eor.l d1,d2` and `move.l d2,(a0)+`. It ends with `rts`. The expanded and
one-macro-call-per-index variants both produced the same 12,372-byte Hunk.
Comparing `a668f243` with `2bcb8e4b`, cold time moved from 4.18 to 3.42 s
for expanded source and 3.68 to 3.44 s for macro calls. Each control reused
its single identical module warm in 0.16 s. These are single-run checks.

Two self-host attempts at `2bcb8e4b` stopped near root linking, one warm and
one cold. A separate dictionary prototype stopped during private assembly
and was excluded from the branch. Two instrumented runs of `5e629339` also
timed out in different modules before a fresh run of the same image
completed under the same settings. None of the timeouts established
completion or contributed timings. The differing stop locations do not
establish a common cause.

## December 12, 2026 • Follow-up on private replay

The starting point is `be2967c0`. Use the [same comparison method](#method)
and frozen workload above for engine trials. Use the actual source tree of
each revision for self-builds. The two comparisons answer different questions.

### Release source and measurement

Five debug include files now select their enabled implementations before the
assembler reads those definitions. Release builds still see the public macro
signatures and the same branch behavior. This removes repeated source work
from opForge's own build. It has no effect on the speed of the resulting
release executable on other inputs. Both `a4b54c6d` and `c045b7b7` produced
the same 473,220-byte release Hunk as the starting point
(`fnv1a64:c9b9bace6b543e71`, 536,104 bytes reserved).

The evaluator counter previously charged seven unrelated bookkeeping sites
in symbol, geometry and output loops. On the frozen workload the two
instrumented runs reported 2,523,169 and 278,288 calls across the correction.
Both compiled 127,143 expressions into 514,951 program bytes. The counter
change measures evaluator entries more accurately. It gives no evidence that
execution skipped any evaluations.

### Where time remains

Two temporary builds used the existing MEMD detail slots around different
calls. Each disabled build matched its corresponding release image. The
first used the starting engine. The second used the corrected page and
lexical-policy experiment with the counter fix. All frozen inputs, objects
and configuration rows matched. The calls below may nest. Do not add them
or subtract one profile from the other.

| Probe | Cold calls | Guest seconds |
| --- | ---: | ---: |
| Private module replay callback | 235 | 120.624 |
| Frontend completion | 235 | 13.537 |
| Layout traversal | 705 | 32.658 |
| Configuration parts | 1,297 | 11.785 |
| Configuration program construction | 235 | 3.497 |
| Incremental save | 235 | 3.879 |
| Package dictionary configuration | 237 | 0.607 |
| Stability setup | 470 | 0.998 |

Warm incremental lookup took 2.450 s across 235 calls. Private replay,
completion and traversal ran zero times warm. A dictionary redesign or a
different cache encoding has limited upside on this workload. A larger cold
gain would require removing repeated work inside replay while preserving
scope, import and template side effects. Traversal involves separate sizing
and emission decisions. A signature match on a few modules does not prove
that a selection is safe to reuse.

### Checking the cache

After checking guest completion, the Rust oracle and identical inputs, run
the [cache comparator](../../scripts/performance/compare_native_cache.py)
on the retained directories from each pair.

```sh
python3 scripts/performance/compare_native_cache.py --expected 235 \
  "$reference/result/build/ofm" "$candidate/result/build/ofm"
```

The comparator checks the full object bytes and the configuration row bytes
inside each OIC3 marker. The keys include build-specific data. This check
excludes those keys and does not replace the live proof or the wire-format
tests. The frozen workload has 4,349,188 row bytes. An early page experiment
overwrote a live root identifier with a page offset. It produced the right
Hunk and all the right objects while losing every configuration program.
That run was excluded. The corrected versions retained all the row bytes.

### Frozen workload trials

| Release experiment | Cold seconds | Warm seconds | Linked bytes reserved |
| --- | ---: | ---: | ---: |
| Previous two successful controls | 224.82, 221.24 | 10.56, 10.10 | 536,104 |
| Page batching and borrowed head tokens, corrected | 232.38 | 10.90 | 536,228 |
| Also classify ordinary rows and copy longwords | 225.32 | 10.70 | 536,308 |
| Address dense resident semantic entries directly | 224.00 | 10.56 | 536,180 |
| Also represent short spellings exactly in their key | 224.88 | 10.82 | 536,272 |
| Skip unused template role query after admission | 225.96 | 10.70 | 536,116 |
| Fast allocation hits and 16-byte relocation loop | 224.22 | 10.50 | 536,116 |

Every listed trial passed the full comparison and cache checks. These are
single observations per experiment. None demonstrated a material improvement
over the two earlier controls. All six changes were removed. Two further
runs of the original control with identical case specifications timed out
at 600 s, in the driver after 234 modules and in scopes after 98 modules.
Neither reached guest completion. Their cause is unresolved. There is no
fresh paired estimate for the discarded engine variants.

### Self-builds and owned memory

Each release image assembled its own unmodified 380-file export with the
external packages. The starting source digest was `fnv1a64:3ea637dfc3bcfa30`
(4,065,314 bytes). The new digest was `fnv1a64:f15bd66c0ef58436`
(4,034,288 bytes). The first two starting runs are the self-host controls
above. The third is a fresh repeat of that exact case. The intermediate
include change alone measured 214.58 s cold and 10.46 s warm.

| Self-build | Starting source | New source |
| --- | ---: | ---: |
| Cold release seconds | 222.70, 222.26, 222.68 | 216.02, 205.18, 210.20 |
| Warm release seconds | 10.40, 10.52, 10.26 | 10.60, 10.28, 10.38 |
| Configuration rows (bytes) | 4,357,456 | 3,889,272 |
| Cold peak owned bytes | 4,937,976 | 4,914,216 |
| Warm peak owned bytes | 2,227,816 | 2,207,216 |
| Cold cumulative allocation (bytes) | 256,607,144 | 246,655,208 |
| Warm cumulative allocation (bytes) | 28,468,136 | 28,021,888 |

The median cold time fell from 222.68 s to 210.20 s (5.6%). The spread
of 205.18–216.02 s on the new source limits precision. Warm medians
were 10.40 s and 10.38 s, indistinguishable for practical purposes.
The source change reduced the captured configuration volume by 10.7%.
Each instrumented build ran separately with no allocation failures and
zero live bytes after each phase. The cold peak fell by 23,760 bytes and
cumulative allocation by 9,951,936 bytes. These measurements cover the
assembler's tracked allocations. They exclude the loader, stack and OS.

Both releases rebuilt 235 objects cold and reused 235 warm. The resulting
Hunks matched live Rust and the bootstraps. Objects and configuration rows
matched across repeated runs of each input, including the instrumented run.
Source positions differ between the two exports, so comparing object bytes
across those different inputs would be misleading. The numbers describe
FS-UAE only. The physical A6000 was not measured.

### Qualification limits

The focused FS-UAE checks passed for the capture and hotspot observers,
snapshot wrapper, lexical names and bridge allocation failure, pager
components and allocation failure, memory budget, configuration fallback
and preparation reuse including a spanning include. The first fallback
attempt used an external-package image without its packages. The rerun
used the harness's normal embedded 68020 and 6502 image.

The separate [scope exhaustion probe](../../native/motorola68000/amigaos/tests/assembler/scope_identity_growth.asm)
returned 20 at 8 MiB on both revisions. The probe images were identical.
At 74 MiB the same image also returned 20. A diagnostic variant of
`scope_lookup.i` used read-only lookup after exhausting the identity range,
preserving existing bindings without interning the rejected spelling.
That variant passed at 74 MiB, consistent with path insertion preceding
the capacity check in `reserveIdentities`. It still returned 20 at 8 MiB.
The smaller profile failed much earlier, and the precise cause there
remains open. The variant is outside the measured changes. Successful
self-builds do not establish that full identity exhaustion works at 8 MiB.

## Full self-build with aligned signed fields

The 15 December 2026 run compared `2d16bda3` (native image identical to
`9834e112`) with `d55e3cf1`. Both exports have 404 source files and use
the same external 68020 package (`fnv1a64:e4837f7a7d1e8d0c`). The 8 MiB
target used 2 MiB chip and 4 + 2 MiB fast. The diagnostic profile used
2 MiB chip, 8 MiB fast and 64 MiB Zorro III. FS-UAE 3.1.66 ran an unrestricted
68020, installed Workbench 47.2 with a plain background, a 65,536-byte
guest stack, private modules and disk scratch. Each fresh guest ran
`opforge src --rebuild` then `opforge src` with the same bootstrap.

The previous release deferred `opforge.packages.source_profiles` and 31
dependents. At 8 MiB the build stopped during source acquisition. At
74 MiB the warm run stopped in `frontend.asm` after reusing 22 objects
and rebuilding 131. The [signed-field bounds](native-fragment-preparation.md)
let this module compile privately across alignment changes. The compiler
still defers cases where the entire displacement range cannot be proved.

| Fixed release and input | Cold seconds | Warm seconds |
| --- | ---: | ---: |
| 8 MiB, current | 226.24 | 10.96 |
| 8 MiB, previous | 224.60 | 10.82 |
| 74 MiB, current | 185.20 | 7.58 |
| 74 MiB, previous | 185.96 | 7.52 |

Each cold build produced 240 objects and each warm build reused all 240.
Both phases returned zero and matched the live Desktop output exactly.
On current input the 500,956-byte Hunk also matched the bootstrap. The
release and instrumented runs matched on all 240 objects and 4,012,768
configuration bytes for current input and 4,014,468 for previous input.

On current input at 8 MiB the separate instrumented build had 6,716,384
bytes free after guest stack setup and 6,132,104 at allocator entry. The
tracked peak was 5,105,712 bytes cold and 2,293,832 warm. Subtracting the
cold peak from entry availability leaves an estimated 1,026,392 bytes.
This estimate includes the cost of the running OS, stack and loaded image.
Fragmentation and additional OS allocations can reduce usable headroom.
Both phases recorded zero allocation failures, zero live bytes at exit and
clean [capture accounting](../architecture/native-instrumentation-framework.md).

For a separate matched comparison, each release ran `opforge src` once
in a fresh 74 MiB guest on the previous tree with empty caches. The old
release took 195.24 s and the fixed release 193.26 s. Both produced the
same 500,880-byte executable. A single pair cannot establish a speedup.
The old release provided no successful 8 MiB or warm time. These results
cover the external-package configuration under emulation only.
