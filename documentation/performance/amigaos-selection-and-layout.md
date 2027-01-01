# AmigaOS instruction selection, binding and layout

## A6000 results

The 240-module cold build took 18.14 seconds less on the A6000, a 6.9%
reduction. Motorola ApolloInvaders took 4.58 seconds less (6.5%) and the
converted source took 1.38 seconds less (2.7%). Both dialects produced
the same Hunk. All changes keep the 68020 target and the shared VM programs.

The comparison starts at `9dc547b2`. Each row includes the changes above
it. The first table shows median assembly seconds from three fresh A6000
runs of each project and the size of the multi-CPU executable. The second
table uses three runs at both endpoints and gives the full range in
parentheses. Negative percentages mean less elapsed time.

| Last commit included | Change | Cold build | Motorola | Converted | File bytes |
| --- | --- | ---: | ---: | ---: | ---: |
| `9dc547b2` | Starting build | 261.88 | 70.66 | 51.24 | 1,606,180 |
| `d854f73d` | Candidate ranges and registers | 258.30 | 70.66 | 51.36 | 1,606,432 |
| `74f4c627` | Lexical entries and paths | 257.42 | 69.92 | 51.44 | 1,606,520 |
| `e99ce610` | Token scanning and bounds | 256.54 | 70.06 | 51.10 | 1,606,324 |
| `3af35d72` | Direct token dispatch | 255.66 | 69.28 | 50.90 | 1,606,452 |
| `91fb2603` | Motorola operation lookup | 258.22 | 68.50 | 51.00 | 1,606,456 |
| `2007fd9d` | Shared instruction query | 256.42 | 68.98 | 52.00 | 1,606,508 |
| `f2059420` | Macro candidates | 256.06 | 68.90 | 51.48 | 1,606,576 |
| `734eafac` | Existing block capacity | 252.80 | 68.32 | 50.98 | 1,606,516 |
| `276f5402` | Text parser scratch and checks | 248.66 | 66.88 | 50.30 | 1,606,476 |
| `729ecfdc` | Width reuse | 247.74 | 66.48 | 50.10 | 1,606,468 |
| `08e8e969` | Control classification | 246.90 | 66.84 | 50.22 | 1,606,392 |
| `4426f54e` | Bounded tuple selection | 243.74 | 66.08 | 49.86 | 1,606,312 |

| Workload | Start, s | End, s | Time change |
| --- | ---: | ---: | ---: |
| 240 modules, cold | 261.88 (259.22–262.22) | 243.74 (243.46–243.76) | −6.9% |
| ApolloInvaders, Motorola | 70.66 (70.66–70.78) | 66.08 (65.82–66.10) | −6.5% |
| ApolloInvaders, converted | 51.24 (51.14–51.38) | 49.86 (49.56–49.90) | −2.7% |
| Mixed operands | 15.92 (15.92–15.92) | 14.76 (14.74–14.82) | −7.3% |
| Register instructions | 10.68 (10.68–10.76) | 9.80 (9.78–9.80) | −8.2% |
| Local references | 6.12 (6.10–6.14) | 5.90 (5.90–5.92) | −3.6% |
| Imported names | 4.04 (4.00–4.08) | 3.90 (3.88–3.92) | −3.5% |
| Numbers and strings | 9.96 (9.94–10.02) | 9.52 (9.52–9.60) | −4.4% |
| Data directives | 8.32 (8.26–8.36) | 7.94 (7.92–7.94) | −4.6% |
| Macro calls | 5.76 (5.74–5.80) | 5.38 (5.38–5.38) | −6.6% |

All timings use uninstrumented release builds. The assembler's `Finished` line
excludes transfer and result verification. The timer resolves 0.02 seconds.
AmigaCtl does not report process CPU time. The Motorola setting
`vasm-speed` selects opForge's source optimizations. AmigaCtl build 9
has no equivalent job for vasm. The [Desktop comparison with vasm](vm-efficiency.md#cumulative-change-across-four-passes)
uses a different machine and cannot establish the gap on the A6000.

Each revision uses the same three-run comparison here. Earlier
five-run checks ended at `08e8e969`. The final comparison has no
additional reverse-order repetitions. AmigaCtl restarted between the
primary runs for `91fb2603` and `2007fd9d`. Small differences across
sessions can reflect the restart as well as the code.

### Where the game spends time

| Revision | ApolloInvaders | Prepare | Link | Remaining | Total |
| --- | --- | ---: | ---: | ---: | ---: |
| `9dc547b2` | Motorola | 31.88 | 31.72 | 7.06 | 70.66 |
| `9dc547b2` | Converted | 21.28 | 26.28 | 3.72 | 51.24 |
| `3af35d72` | Motorola | 31.46 | 30.74 | 7.16 | 69.28 |
| `3af35d72` | Converted | 21.62 | 25.70 | 3.60 | 50.90 |
| `4426f54e` | Motorola | 31.44 | 29.20 | 5.40 | 66.08 |
| `4426f54e` | Converted | 21.36 | 24.78 | 3.60 | 49.86 |

These are median seconds at the start, after the tokenizer work and at
the end of the series. Each run's remaining time is the total minus the
two reported phases. The columns use independent medians, so they can
differ slightly from the total.

Median link time moved from 31.72 to 29.20 seconds for Motorola and
from 26.28 to 24.78 seconds for the converted source. Preparation and
linking together still take about 92% of the Motorola time and 93%
of the converted time. The remaining column includes work outside both
phases, so it cannot isolate the cost of translation.

## Which workloads benefit

The first column of times covers 1,024 calls to 16 different Motorola
macros. All times are medians in seconds. Both tables stop at
`08e8e969` and use three runs per cell.

| Revision | Macros | Plain | Sizing | Indexed plain | Indexed sizing | Branches | Aliases |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `9dc547b2` | 9.60 | 9.50 | 11.32 | 11.58 | 15.50 | 6.28 | 10.36 |
| `d854f73d` | 9.44 | 9.08 | 10.62 | 11.76 | 15.88 | 6.20 | 10.30 |
| `74f4c627` | 9.44 | 9.22 | 10.78 | 11.72 | 15.84 | 6.30 | 10.28 |
| `e99ce610` | 9.50 | 9.32 | 10.92 | 11.70 | 15.78 | 6.32 | 10.18 |
| `3af35d72` | 9.42 | 9.16 | 10.70 | 11.62 | 15.64 | 6.24 | 10.20 |
| `91fb2603` | 8.94 | 9.22 | 10.76 | 11.72 | 15.78 | 6.28 | 10.20 |
| `2007fd9d` | 8.58 | 9.28 | 10.90 | 11.56 | 15.44 | 6.28 | 10.28 |
| `f2059420` | 8.38 | 9.26 | 10.80 | 11.28 | 14.90 | 6.26 | 10.12 |
| `734eafac` | 8.38 | 9.20 | 10.78 | 11.04 | 14.50 | 6.24 | 10.06 |
| `276f5402` | 8.12 | 8.72 | 10.02 | 10.58 | 13.88 | 5.94 | 9.90 |
| `729ecfdc` | 8.14 | 8.74 | 9.76 | 10.54 | 12.90 | 5.98 | 9.84 |
| `08e8e969` | 8.12 | 8.62 | 9.60 | 10.90 | 13.44 | 5.92 | 9.86 |

Each simple pair assembles 12,288 instruction lines plus a leading NOP.
Each indexed pair uses 9,216 lines of tuple operands, masks and scaled
indices plus a leading NOP. The sizing variants put that NOP behind a
forward condition and produce the same bytes as their straight-line
counterparts. The branch control repeats a forward and backward jump
1,024 times. The aliases case reads 2,304 names from 24 modules.

| Commit | 1 macro | 16 macros | 96 macros | 6502 | Text |
| --- | ---: | ---: | ---: | ---: | ---: |
| `9dc547b2` | 7.16 | 7.34 | 8.42 | 13.36 | 5.24 |
| `3af35d72` | 7.08 | 7.26 | 8.26 | 13.10 | 5.24 |
| `91fb2603` | 6.68 | 6.88 | 7.88 | 13.10 | 5.26 |
| `2007fd9d` | 6.50 | 6.70 | 7.66 | 13.14 | 5.24 |
| `f2059420` | 6.50 | 6.54 | 6.84 | 13.18 | 5.26 |
| `734eafac` | 6.46 | 6.52 | 6.80 | 13.10 | 5.28 |
| `276f5402` | 6.28 | 6.32 | 6.62 | 12.36 | 4.96 |
| `729ecfdc` | 6.32 | 6.36 | 6.64 | 12.46 | 5.00 |
| `08e8e969` | 6.28 | 6.34 | 6.62 | 12.18 | 4.96 |

The three macro columns hold 768 calls and 3,072 instructions constant
and vary the number of available definitions. The 6502 control uses
14,336 instructions. The text control alternates two text directives
with a byte directive in 2,048 groups.

## What changed

The [native runtime contract](../architecture/native-runtime-boundary-contract-v0_1.md#instruction-candidate-selection)
describes the lookup keys and their lifetimes. Separate instrumented
68020 runs used the same frozen source tree and compared the assembled
Hunk with the uninstrumented Rust reference.

- The selector visited 6,635,230 candidate rows initially. It visited
  991,760 rows with the new index and inspected 1,612,122 while
  preparing starting positions. This removed 60.8% of the row
  visits across those two loops. Both runs made 261,412 selections
  and tried 898,942 rows. The VM still decides each instruction.
- The lexical path table supplied 1,164,982 of 1,664,949 import path
  requests (70.0%). It reuses canonical identities and lengths. It holds
  no page pointers or decisions about binding.
- The tokenizer read 8,922,985 source bytes, down from 16,349,140.
  Both runs executed 8,529,790 logical steps and produced 717,658 tokens
  with 3,093,891 lexeme bytes. The opcode and adjacent-pair counts agreed.

In a separate A6000 dispatch test, the median job time for 32,768 batches
of seven mixed tokenizer requests fell from 5.14 to 4.94 seconds. A second
relative dispatch table also took 5.14 seconds. Direct dispatch kept the
program end available for the two variable-length operations. The
[operand boundary tests](../../crates/opforge-asm/src/tests/native_tokenizer_branches.rs)
now cover a missing normalization flag and a missing composed-name suffix.
These malformed programs previously reported step exhaustion (7) instead
of the shared invalid-program result (6).

The allocator received 3,388,056 requests on the fixed tree. In 3,346,951
cases the existing block could already hold the requested bytes. Returning
before the full register save avoided 357.5 MiB of stack reads and writes
across those calls. Both versions grew blocks 41,105 times. Each allocated,
freed and copied the same amounts for the same sources. In six A6000
runs per version of a standalone test, 262,144 requests at each of
the three entry points took 0.40 seconds per job before the change
and 0.22 after it. These times include job overhead.

### Motorola source and macro expansion

A known branch or classic instruction can take the ordinary operand path
without another dictionary search. Equates and field declarations search
the relevant part of the existing rule table. In a Motorola ApolloInvaders
pilot based on `e99ce610`, this reduced the number of dictionary queries
from 7,532 to 2,939. The operation checks inspected 1,621,657
instruction row names, down from 7,978,059.

The translator now borrows the frontend's current dictionary while processing
a line. This costs a 12-byte temporary descriptor and 52 executable bytes.
It keeps the checks for spelling, entry role and an actual instruction row.
Before sharing, the remaining instruction queries alone examined 2,616,941
dictionary entries. With sharing, all dictionary clients together visited
206,275 nodes. Both versions recorded 1,621 hits and 1,318 misses for
instruction queries.

The macro lookup follows the existing definition index in declaration
order. It checks case and the full spelling after narrowing the search.
The game needed 28 exact template comparisons, down from 3,699.
With 96 user macros the number fell from 191,616 to 824 for the same
768 successful calls. These counts come from separate emulator runs.

The A6000 service restarted partway through testing. Before the restart,
the first three releases in the source translation comparison took 69.28,
68.50 and 67.90 seconds on Motorola ApolloInvaders. The shared dictionary
trial used the same executable bytes as `2007fd9d`. Its median rose from
67.90 to 68.98 seconds after the restart. The median link time alone rose
from 30.96 to 31.96 seconds. The 16-macro test took 9.42, 8.94 and 8.62
seconds before the restart and 8.58 seconds on the same last build after
it. Small differences across sessions are hard to attribute to the code.

In two pairs run in opposite orders before the restart, the operation
change appeared to cost 0.95 seconds on the self-build. After the restart the
two-run medians changed from 255.57 seconds to 254.58, reversing that
result. A separate trace found no Motorola translation calls on the
frozen self-build. The source change is justified by the Motorola tests.

### Layout after the tokenizer changes

A separate A6000 instrumented run of `3af35d72` made 38,653 calls to
the encoder on Motorola ApolloInvaders and 17,126 on the converted game.
The Motorola build needed three extra sizing passes. The existing width
table supplied 4,162 of the 25,689 sizing requests. The converted source
needed no extra sizing pass. The Motorola frontend checked 9,193 possible
macro names and selected no calls in this game. The macro stress cases
therefore measure a different workload.

A layout sweep also checks packed text grammar on ordinary records.
The Motorola game made 81,172 requests with no text match. Resetting
only the live fields avoided clearing 81.7 MiB of unused scratch space.
The low five bits of each ID select one of 32 bits in a register.
A bit already set triggers a full duplicate check. After a bounds check,
the 68020 can read the complete ID in one word even at an odd address.
All 106,091 validations still run. In a separate A6000 test with
131,072 ordinary requests per job, the initial median was 1.60 seconds.
Resetting fewer fields and speeding up duplicate checks together
reduced it to 0.59 seconds. In the word-read comparison the median was
0.58 seconds with the first two changes and 0.48 seconds with all three.
Every job checked the same 384-byte structured output.

The optional 256 KiB width table reuses a complete instruction extent
during sizing. A plain register tuple or a mask can now qualify, but
any attempted row can prevent reuse. A product that might evaluate an
expression, a symbol reference, a position-dependent result or a fixup
still blocks it. New tests vary the displacement and scale between
iterations of the same loop. Final emission always runs the encoder.

A 74 MiB 68020 emulator reproduced the initial 4,162 hits. Admitting the
additional structural cases gave 4,954 hits. Indexing the same slots at
eight-byte intervals raised that to 5,074, compared with 5,026 at 16
and 3,430 at 32. The complete offset and length still have to match.
The chosen spacing reduced encoder calls from 38,653 to 37,741 across
the same three retries. On the 8 MiB emulator this optional allocation
stays disabled and the Motorola build made 42,815 encoder calls.

On the A6000, `729ecfdc` reduced the median for the indexed sizing
case from 13.88 seconds to 12.90. Its straight-line control changed
from 10.58 to 10.54. The difference between the two medians fell from
3.30 seconds to 2.36. The simple pair went from 1.30 to 1.02 seconds.
The game medians moved less, and the ranges overlapped. The converted
game and the fixed self-build needed no extra sizing passes.

The statement walker used to classify every record twice to publish
labels before conditional guards. It now asks for a second classification
only when an active label needs publishing. On Motorola ApolloInvaders
the number of classifications fell from 184,828 to 94,514. The 2,100 additional
visits correspond to active labels. The truth tests, branch decisions
and number of passes stay with the existing VM and layout owners.

### Why the tuple reader changed

An earlier five-run comparison of `729ecfdc` and `08e8e969` found
little benefit on the game from classifying records once. Motorola went
from 66.86 to 66.84 seconds and converted from 50.10 to 50.28.
The indexed controls slowed down on the A6000. The emulated 68020
showed a small gain on the same inputs.

We repeated six inputs on the A6000 in both installation orders.
Each cell gives the median of four runs in seconds. Saving fewer
registers helped the indexed cases but lost time on the four other
inputs, so we dropped that change. We then tried reading tuple items
in one pass on both versions of the statement walker.

| Trial | Indexed with sizing | Indexed | Simple with sizing | Simple | Mixed | 6502 |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Width reuse | 12.94 | 10.58 | 9.78 | 8.74 | 15.03 | 12.49 |
| With control classification | 13.47 | 10.92 | 9.63 | 8.69 | 15.04 | 12.34 |
| Smaller register save | 13.12 | 10.72 | 9.75 | 8.81 | 15.18 | 12.46 |
| New reader on width reuse | 13.01 | 10.61 | 9.73 | 8.73 | 15.00 | 12.42 |
| New reader with classification | 12.83 | 10.51 | 9.49 | 8.60 | 14.84 | 12.22 |

We kept the new reader and control classification together. This
combination had the lowest median on all six inputs. Indexed sizing
took 12.82 to 12.88 seconds across its four runs, below the 12.92 to
13.06 seconds with width reuse alone. The mixed-operand median includes
one 17.16-second run. Its other three runs took 14.76 to 14.86 seconds.

The same reader made little difference with the earlier statement
walker. The reason for the change in link time on indexed operands
remains uncertain.

The [tuple reader](../../native/motorola68000/amigaos/assembler/prepare/tuples.asm)
now checks a displacement prefix once and uses the known lengths of
names and products. It scans every remaining item before returning a
selected span. A grouped scalar still goes through the nested parser.
The change removes 80 bytes from either executable.

A separate A6000 probe checked both readers on 8,057 inputs, plus
2,235 arity checks. It compared status, zero flag, registers and
returned bounds. Each of the two proposed builds passed 75 source
cases at 8 MiB and again at 74 MiB. Both reproduced the two game
outputs.

### What still requires a pass

The changed widths include branches and other PC-relative operands.
A later position can change an earlier choice. Literal operands and
fixed register structure cover only part of the work. More aggressive
reuse would need a way to prove that every value read by every attempted
candidate is unchanged. The [layout verification pass](vm-efficiency.md#why-the-verification-pass-remains)
still checks the complete result before emission.

## Memory and validation

The multi-package executable grew from 1,606,180 to 1,606,312 bytes.
The external-package executable grew from 515,504 to 515,636 bytes.
Both files grew by 132 bytes. Loaded code, data and uninitialized
storage grew by 1,120 bytes in each build.

On an 8 MiB emulated 68020 each revision built its own sources with
the instrumented external-package executable. Peak memory owned by
opForge during a cold build rose from 5,130,120 to 5,453,680 bytes.
Including the instrumented build’s linked storage, the total rose
from 5,734,688 to 6,059,300 bytes. The stack (65,536 bytes),
operating system and allocator overhead are separate. All the measured
tools released their owned storage.

The identity table crossed a capacity boundary at 16,384 names as
the sources grew. An earlier comparison through `08e8e969` held the
source tree constant in each column. Switching tools added 1,024
bytes on either tree. The final reader had the same peak on its own
sources as `08e8e969` had on its sources.

| Assembler | `9dc547b2` sources, bytes | `08e8e969` sources, bytes |
| --- | ---: | ---: |
| `9dc547b2` | 5,130,120 | 5,452,656 |
| `08e8e969` | 5,131,144 | 5,453,680 |

The release tables cover 795 distinct, completed AmigaCtl jobs.
They include the timed controls and 18 single checks of control
labels on 6502 and 68020. A separate comparison of register saves and
tuple readers used 122 more jobs. A diagnostic interrupted by a restart
had no completed output and is excluded. No diagnostic timing contributes
to the release tables.

The final executable completed three rounds of the three projects and
seven controls in the first two tables. Six additional controls ran
once. A second straight-line run completed with exit zero and an empty
log. Its 24,578-byte output matched the reference on retrieval. The
collector stopped at the missing timing. All seven observations stay
outside the tables.

The 240-module job rebuilt every module and matched the full 514,204-byte
Desktop Hunk. Both versions of ApolloInvaders used 330 assets. The A6000
read back each 147,704,096-byte output and matched the Desktop BLAKE2s digest
`4b8bde40502ad72e232afd2e415420a6173a36f95b36440890408dabb62e4af4`.
We compared the console output with timer values removed, including all
seven Motorola warnings. Each smaller case matched both Rust and
independently specified bytes.

On a separate frozen emulator tree all releases produced identical module
objects and normalized cache records. The checks with each revision's own
source used its fresh Rust reference. A cold build compiled 240 modules, a
single changed source required two rebuilds and a warm build reused all
240. The emulated and physical self-build trees differ.

The 8 MiB guest verified 53 layout cases, including 15 expected errors.
The M68K, MOS and core suites required matching bytes for 176 examples
and rejection for 79. Their corpus checks exclude CLI-selected listings
and exact comparisons with Desktop error wording. The earlier comparison
of `9dc547b2` with `08e8e969` also matched stdout and stderr in all
255 examples after removing timer values.

The final source tests recorded 639 exact outputs and 335 expected
rejections, including repeated cases. They covered Motorola profiles,
macro collisions, conditional labels, text and scalar expressions.
All 13 tokenizer tests passed. Across 64 CPU selection and switching
tests, 497 cases required exact artifacts and 313 required rejection.
An earlier run of `08e8e969` timed out before the start marker. A fresh
run of that entire group passed with unchanged settings.

The host assembler suite passed 2,133 tests with 970 opt-in tests
excluded from that count. A separate copy with the Desktop changes
through `65798e11` passed the same host suite and reproduced both
AmigaOS executables and the three project outputs byte for byte.

### Known differences

The following findings predate the reader change. These comparisons
ran through `08e8e969` and were kept separate from the final suite.

With the `68080` package and Motorola syntax, Desktop accepts a bare loop variable
as the indexed displacement in `move.l counter(a0,d0.w),d1`. AmigaOS
rejects this example. Both accept `move.l counter+0(a0,d0.w),d1`.
In 41 targeted examples, all four binaries under both memory
profiles rejected the same 27 cases that Desktop accepted. Twelve
produced exact bytes and two required rejection. This set was designed
to isolate the discrepancy, so its failure rate says little about
ordinary code.

The positive packed-range example failed on both 6502 and 68020 at
`hugeAscending[wideUnit]`. Both AmigaOS builds reported the
same line (43), message and exit code (20). A separate test with 62,848
names failed with 8 MiB and passed with 74 MiB on both versions.

## Repeating the measurements

Build each revision in a clean checkout with no prebuilt image override.
This [native test](../../crates/opforge-asm/src/tests/native_source_cases.rs)
creates a normal executable containing the 68020, 68080 and 6502 packages.

```sh
image_dir=$(mktemp -d)
OPFORGE_ITERABLE_SAVE_IMAGE="$image_dir/opforge" cargo test --release --locked \
  -p asm --lib fs_uae_smoke::native_source_cases::native_profile_host_assembles \
  -- --ignored --exact --test-threads=1
```

On the same A6000, use the same source trees and Desktop outputs for all
revisions. In AmigaCtl build 9 the three projects were `self-current`,
`bench-conv` and `bench-mot`. Verify the installed executable digest, use
fresh output directories and require guest completion with zero exit and a
matching artifact. Rotate the first project by one position for each of the
three rounds. The smaller controls ran in separate rotations.

[Earlier AmigaOS symbol and operand measurements](vm-efficiency.md#amigaos-symbol-lookup-and-operand-preparation-on-the-a6000)
cover the preceding batch.
