# Hardware characterization diagnostics

These are diagnostic fixtures, not qualification passes. They capture observed
registers, pointer deltas, and memory in `output.bin` after executing the
instructions under investigation. A zero return code and exact `OBS <name>`
log line indicate only that the data capture succeeded; they do not establish
the expected CPU semantics. A nonzero return, timeout, incomplete capture, or
digest mismatch is a failed capture. Do not retry an uncertain execution blindly.

Assemble each file using the exact candidate assembler, retain its source and
Hunk hashes, and run in a fresh isolated fixture working directory where
writing `output.bin` is authorized. Confirm the live core before execution.
Keep the original candidate and its qualification receipts separate.

Each output consists of big-endian unsigned 32-bit words. The order follows
the labels in the respective source.

* `texture_diagnostic`: 10 rows of 5 words (200 bytes), D1, D3, D11,
  D19, D27. Source texture bytes are $40 + offset (lower base) and
  $80 + offset (upper base). The read-only TEX matrix varies integer/fractional
  coordinates, WIDTH bits, destination banks and the upper address base.
  Only D2 is a supported WIDTH here. Keep the D10/D18/D26 bit patterns
  as literal historical controls outside the current execution set.
* `mac_diagnostic`: 12 rows of 4 words (192 bytes), first and second
  reads of ACC0, first and second reads of ACC1. Each row initializes both
  accumulators independently. The product patterns and equivalent shifts
  distinguish a readback slice issue, read-clear behavior, operation aliases,
  dual destinations and operand banking. No accumulator slice is assumed.
* `vmove_diagnostic`: 7 rows of 9 words (252 bytes), CCR, source pointer
  delta, destination pointer delta, leading canary, four payload longs,
  trailing canary. The cases cover zero count, saturation, upper count register,
  byte/word transparency, independent store mask and scaled LEA followed
  by an indirect copy. The older indexed VMOVE16 was outside the source list.
  Record observed bytes, including values inconsistent with expectations.

These fixtures must not replace the independently checked qualification probes
or be used to weaken their expected values. Diagnose discrepancies against
the confirmed decoder and current hardware, then update implementation or
test assumptions only with evidence.

## Accumulator reads and writes

`raw_acc.asm` is an unrun control. Its 16 rows distinguish a write
that has no effect from one that replaces or clears an existing value.
The [earlier direct-write trial](../core13020.md#raw-diagnostic-observations)
started with ACC0 clear. The predictions below use the
[Apollo MAC notes](https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/c6b8f898b0cf96128edded173359be99cabd4e2f/core/cpu-68080/prm/integer/mac.md#L58-L73)
and the measured MOVEC read direction.

**A read destroys accumulator state.** The current MAC programs save
the visible words in D5 and D6. MSAC can only put back those 32 bits.
Run in an isolated session where the eight overflow and eight precision
bits may be discarded. The earlier hardware results for `mac_diagnostic`,
`bank_controls` and `mac_accumulators` refer to their original binaries.

The 524-byte output has a leading `$A5A5A5A5`, 16 rows of 32 bytes, a
zero cursor delta and a trailing `$5A5A5A5A`. Each row contains the
zero-based row number, D0, D1, D2, two successive reads of ACC0 and
two of ACC1. The second reads should always be zero.

| Rows | Control | Predicted first reads |
| --- | --- | --- |
| 0 | Read after saving and clearing both accumulators | Both zero |
| 1–5 | With D1 = `$80000000`, `4C00 1C24` and `4C02 1C35` | D0 and D2 respectively, including `$7FFFFFFF` and `$80000000` |
| 6 | `4E7B 081C` and `4E7B 281D` after clear | Both zero |
| 7–10 | `4C00 1030` seeds both. No write, write to ACC0, write to ACC1, then write zero to both in separate rows | Both `$0282174A` if writes have no effect |
| 11 | Distinct visible words followed by distinct writes | `$11223344` and `$89ABCDEF` if writes have no effect |
| 12–13 | Add one `$01000000` or two `$00800000` products to `$FF000000` in ACC0 | With eight extra bits and per-product truncation, ACC0 gives 1 then 0. ACC1 gives 0 twice |
| 14–15 | Seed both equally. Read and reapply one visible word before the final carry | `$12345678` and `$12345679`, then `$81234568` and `$81234567` |

The last rows test loss of precision across a read and restore. They do
not expose the overflow bits. Assemble the whole program and retain the
literal control words and observed bytes even if a prediction differs.

## Bounded upper coordinates

Rebuild `texture_diagnostic`, `stride_controls`, `rex_controls`, `raw_tex`
and `raw_rex` with [texture_limits.i](texture_limits.i). The separate
`texture_banked` fixture has the same coordinate setup inline. Each saves
A11 and A12, sets them to 2.5 and 1.25 in 16.16 format, then restores
both. This bounds the [alternate Y source on Core 13035](../core13035.md#tex-and-rex-register-selection)
even if a run starts with unrelated register contents. The older binaries
did not initialize A12. Keep them for evidence only.

`texture_diagnostic` and `stride_controls` also save and restore D9, D17
and D25. They seed these registers with $192A3B4C, $40516273 and
$748596A7 so the high 24 bits of D1 can reveal the stride bank. The
seed values can change the captured bytes. The buffer layouts and
self-check expectations also apply to the [new coordinate words](#tex-and-rex-coordinate-bits).

The five older diagnostics include raw tests of reserved WIDTH bits.
Keep them out of current qualification. Start with the
[coordinate controls](#tex-and-rex-coordinate-bits) instead. For comparison,
the last A10 case in
`raw_tex` has X=6.5, A4=2.25, A12=1.25 and D5=6. Using A4 predicts
offset 18 ($92) and using A12 predicts offset 12 ($8C). The corresponding
`raw_rex` writes $34. Compare the entire payload and both guards. A new
target needs its own observations for these predictions.

## Follow-up captures

Keep `capture.i` beside these sources when assembling. For `vector_math`
and `vector_logic` include `vector_sources.i` in the same directory.
For `bank_integer` and `bank_eor` also keep `bank_pairs.i`. The shared writer
produces the same bytes as the standalone versions used for checkpoint 53.
See the [Core 13020](../core13020.md), [Core 13035](../core13035.md)
and [Core 13062](../core13062.md)
matrices for the observations on each configuration.

| Fixture | Bytes | Contents in order |
| --- | ---: | --- |
| bank_controls | 144 | MOVEX D17/D20/D9 and D1, independent D17/D20/D9 and D4, four MAC results, then six 16-byte blocks for D20 count, ordinary V17 store, STOREMASK, W and L indexed LEA with indirect VMOVE16, and displacement |
| address_controls | 104 | A0/A1/A8/A9 relative to v_lower after VMOVE then FPU, lower and upper vector blocks with trailing guards, lower and upper doubles with trailing guards, FP17 double |
| stride_controls | 64 | D13/D21/D29/D5, then twelve TEX results varying stride, base and coordinates |
| rex_controls | 272 | Lower then upper 128-byte payloads, each between four A5 and four 5A bytes. Run only after verifying the TEX bounds. |
| mulu_controls | 80 | Seven high/low pairs, D0/D2, banked high/low, D1/D3 |
| address_multiple | 80 | Two guarded pairs, both store deltas, then two sets of loaded A pair, D decoys and load delta |
| move3q_controls | 76 | Pointer delta, leading guard, 64-byte target, trailing guard |
| raw_m3mem | 11528 | Outer guard, 96 guarded memory writes with pointer deltas, CCR and D2, outer guard |
| raw_address | 544 | Eight rows of 17 longs. Initial A8−A0 and A9−A1, increments for A0/A1/A8/A9, guard, lower block, guard, upper block, guard. Each block contains 16 bytes. |
| raw_tex | 48 | D1/D17/D5/D21 seeds, four samples at X=3, one at X=4, D1 and D17 at X=5, then one at X=6 |
| raw_rex | 288 | Same four seed longs, followed by two guarded buffers as in rex_controls. Verify raw_tex and bounds first. |
| raw_fraction | 52 | Guard, five binary64 stores from immediate loads and arithmetic, guard and total pointer advance. The comments describe the literal operands. The instructions use raw words. |
| raw_vmove_index | 448 | Eight rows of 14 longs. CCR, D0.W, D2, D6, A2 and A0 relative to source, A1 relative to target, D3, guard, 16-byte target, guard. D0.W depends on relocation. |
| raw_vmove_sweep | 440 | Eleven rows of 10 longs. CCR, D3, A0 relative to source, A1 relative to its row target, guard, 16-byte target, guard. |

The two VMOVE16 controls use literal words. See the [row order and results](../core13020.md#indexed-vmove16).
Mode 110 returned data outside the expected source pattern and is outside
the supported source list. Keep these raw programs for offline comparison.

## MOVE3Q memory destinations

[raw_m3mem.asm](raw_m3mem.asm) uses INT 101 words and `capture.i`.
See the [Core 13062 table](../core13062.md#move3q-memory-destinations)
for the 12 destinations in capture order. Within each group the value
is −1, then 1 through 7. A leading $A5A5A5A5 and trailing $5A5A5A5A
surround 96 rows of 120 bytes each.

| Row offset | Bytes | Contents |
| ---: | ---: | --- |
| 0 | 4 | $A5 guard |
| 4 | 96 | Initial $CC bytes with one long overwritten |
| 100 | 4 | $5A guard |
| 104 | 16 | Four big-endian longs holding signed ΔA0, signed ΔA4, CCR and D2 |

A0 and A4 start at row offsets 52 and 36. A2 starts at 2, D2 at 4
and CCR at $15. Absolute-long slots point to offset 64 in their own
rows. Verify the relocation entry after each `$xx79` opcode before
running. Absolute-short numeric examples are for assembly checks only.

## Direct FPU operand controls

All four use the shared writer and raw words for the selectors under
test. See the [Core 13020 results](../core13020.md#direct-fpu-data-operands).
Each result array has a leading $A5A5A5A5 and trailing $5A5A5A5A.
Addresses depend on the Hunk load location. Compare the captured registers
with the same job's results. Only the read sweep includes register 7.
Do not extend the store controls to SP.

| Fixture | Bytes | Payload inside the guards |
| --- | ---: | --- |
| raw_fp_reads | 392 | Four 96-byte rows. D1, D9, D17, D25, A1, A9, (A1), (A9), then four FLOAD.L and four FMUL.L results as binary64. |
| raw_fp_selectors | 424 | D0–D31, A0–A7, then 32 FLOAD.L results as binary64 in candidate number order. |
| raw_fp_writes | 312 | Four 64-byte rows. The eight source longs from raw_fp_reads before and after each FSTORE.L. |
| raw_fp_single | 312 | Four 64-byte rows. D5, D13, D21, D29, A5, A13, binary64 results of FLOAD.S and FMUL.S, then the same six registers after FSTORE.S. |

The four-selector order is (A bit, EA mode) = (0,000), (0,001),
(1,000), (1,001). The two write fixtures append two 16-byte buffers
after the guarded array, each with its own leading and trailing guards.

## PC-relative FPU controls

Both captures have a leading $A5A5A5A5 and trailing $5A5A5A5A.
D1 is 1 and the indexed forms scale it by four. Check branch targets,
data addresses and output capacity before running a newly assembled Hunk.

* `fp_pc_pairs` (104 bytes) records four groups of six longs. Raw FLOAD.L,
  raw FADD.L, symbolic FLOAD.L and symbolic FADD.L each use forward d16
  and brief, then backward d16, brief, full word and full long. Each load
  should select $00030004. Each sum should be $00030006. A two-byte
  overshoot selects $00040005 and produces $00040007.
* `fp_pc_forward` (40 bytes) records two pairs of binary64 results.
  Raw then symbolic FLOAD.D with long base displacement and FADD.S with
  word base displacement should each give 1.5 then 1.75. Use a candidate
  that preserves both full extension widths on the first pass.

## Address lists and VMOVE count registers

* `raw_addr_repeat` (716 bytes) starts with SP, then five blocks of
  32 longs prefilled with $CC between $A5 and $5A guard longs. The lists
  start at A8, A14, A0, A0 and A0 with repeats 7, 3, 15, 16 and 31.
  Eight trailing longs hold two advances and three (initial A6, advance)
  pairs. A7 is read only. A6 in the list reflects the running cursor.
* `raw_addr_load` (136 bytes) records SP, then two rows of advance,
  A0, A1 and A8–A15. Three more rows hold A3 and advances for A2 and
  A10. The entire array has $A5 and $5A guard longs. A15 inputs use
  the saved SP value. The load lists exclude A7.
* `vmove_counts` (1040 bytes) records A1 after each sweep, then a
  guarded 1024-byte payload. Two sets of 32 consecutive 16-byte targets
  start filled with $CC. For Dn the input counts are n and 31−n.
  Each result should start with the first min(count,16) bytes of $01–$10.
* `raw_vstat` and `raw_vsign` (19,520 bytes each) test the
  [count width and sign](../core13062.md#vmove16c-count) with plain indirect
  and postincrement addressing respectively. Keep `vmove_sign.i` and
  `capture.i` alongside the sources. A leading $A5A5A5A5 precedes
  406 rows of 48 bytes each. Each row has a guard long, 16 target bytes
  initially $CC, a guard long, then six longs holding CCR, A0 advance,
  A1 advance, D3, D4 and D20. A $5A5A5A5A follows the last row, then
  the guarded 16-byte source. In each pair the first test uses D3 and
  the second D20. The plain copy uses 107 pairs, then `.BM` and `.WM`
  use 48 pairs each. Compare the untouched bytes as well as the copied
  bytes. Byte transparency excludes offsets 1 and 7, word transparency
  excludes 4 and 5. All offsets are zero-based.

## PC-relative AMMX controls

Each array has $A5 and $5A guard longs. D1 is 1 and scale is four.
Check the full branch span and all source addresses before execution.

* `vector_pc_pairs` (152 bytes) records nine 16-byte VAND results
  with V1 filled with $FF. The indirect baseline is followed by four
  raw and four symbolic reads in d16, brief, full word and full long
  order. Expect $01–$10. A two-byte overshoot reads $03–$12.
* `vector_pc_forward` (64 bytes) records VAND and VLOADM at $01–$10,
  SPLATL with four copies of $01020304, then D2 and A2 after DATALDM
  and ADDRLDM, each expected to contain $01020304.

## Upper address mode controls

Both arrays have $A5 and $5A guard longs. See the [results and exact
inputs](../core13020.md#upper-address-mode-comparison).

* `raw_ea_modes` (2088 bytes) has 20 rows of 104 bytes. The groups are
  VMOVE16, VMOVE8, FLOAD.D/FSTORE.D and VLOADM/VSTOREM. Each starts
  with lower indirect, then upper indirect, postincrement, predecrement
  and displaced source. Six longs record initial A10−A2 and A11−A3,
  then signed changes to A2, A3, A10 and A11. Five 16-byte blocks
  follow in guard, lower, guard, upper, guard order, initialized to $CC.
* `raw_fp_modes` (1028 bytes) has 15 rows of 68 bytes. Groups are .L,
  .S, .D, FADD.D with zero, and repeat 1 double transfers. Each uses
  low EA/low FP, high EA/low FP and high EA/high FP in order. The first
  four longs are A2 advance, final A3 relative to row start, A10 advance,
  and final A11 relative to row start. The lower and upper 16-byte
  destinations begin at row offsets 28 and 48. Subtract these offsets
  for the store advances. Bytes 16–27, 44–47 and 64–67 are guards.

## Arithmetic and counter controls

All sizes include the two four-byte guards ($A5A5A5A5 and $5A5A5A5A).
The output starts after the first guard and ends before the last.
The [Core 13020 results](../core13020.md#independent-arithmetic-controls)
identify the exact binaries, including the original raw counter controls.

* `vector_math` (584 bytes) has three groups of twelve 16-byte vectors.
  Operands are V16/V31/V8, V0/V15/V24 and (A0)/V31/V24. Each group
  records VADD, VSUB, VADDUS and VSUBUS in byte then word order, followed
  by VAVG.B. The last three vectors read back the inputs and the other
  destination bank. The memory input is reloaded into V0 for readback.
* `fp_math` (264 bytes) records FP24 and FP8 as binary64 after each of
  14 operations in source order. The last four doubles are FP1, FP2,
  FP17 and FP18. All input values have exact binary64 representations.
* `counter_edges` (152 bytes) has 18 pairs of D0 and path marker D1.
  Each unsuffixed mnemonic is followed by its long form. DBRA starts
  at 0, 1 and $10000. DBNE starts at $10000 with NE false then true.
  FDBNE tests 0, 1 and $10000 with FTST of zero, then $10000 with FTST
  of one. A branch to the intended word gives 3 and fall-through gives 15.
* `counter_banks` (128 bytes) has six rows of D7, D15, D23, D31 and D1.
  A short branch skips the landing pad before each backward test, so
  neither path can repeat the test. The first four cases use DBRA.L.
  The last two use DBNE.L D31 with NE false then true. D1 has the same
  meaning as in `counter_edges`.
* `counter_flags` (1768 bytes) has 110 rows of D7, D31, path (0 taken,
  1 fall-through) and CCR bits 4–0. Each spelling in the source uses
  $10, $01, $02, $04 and $08, in that order. Both paths sample CCR
  before setting the marker. D7 starts at $10000 and D31 at $40000.
  The last three groups select D31 with DBNE, DBNE.W and DBNE.L.
* `fp_conditions` (904 bytes) records 108 pairs of D7 and path (3 taken,
  15 fall-through), then FP1, FP2, FP17 and FP18 as doubles. Each FDBcc.L
  and FDBRA.L follows comparisons 8 vs 2, 2 vs 8 and 8 vs 8. The final
  nine rows use FDBGT, FDBLT.W and FDBEQ.L after FTST of 8, −1 and 0.

## AMMX register and memory controls

The [results](../core13020.md#condition-and-vector-controls) identify
the assembler and Hunks. Sizes include the same four-byte guards. All
vector slots contain 16 bytes, including those left partly untouched.

* `vector_logic` (584 bytes) uses the `vector_math` groups and readbacks.
  Each starts with BSEL into a destination filled with $5A. VAND, VOR,
  VEOR, VANDN, VNOR, VMUL88, VMULHW and VMULLW follow.
* `vector_bits` (392 bytes) takes V31 to V8, V15 to V24, then (A0) to
  V24. Each records VLSR1, VLSL1, C2P and P2C of the same original,
  then V0, V8, V15, V24 and V31 in order, omitting the destination.
* `vector_splat` (408 bytes) uses D7, D15, D23, D31, (A0) and immediate.
  Each records SPLATB, SPLATW, SPLATL and the opposite destination bank.
  V24 and V8 alternate as destination. The final four longs are the D
  sources in order. See [the immediate control](../core13020.md#splatl-immediate).
* `raw_splat` (1352 bytes) has 28 rows of V8, V24, D0, D1, D2 and D3.
  The first 16 vary the long immediate, destination, next two words and
  instruction alignment. Four byte, four word, two D7 and two indirect
  rows follow in source order. Each pair of MOVEQs updates D0 and D1.
  D2 and D3 start at −3 and −4. The long data would set them if executed.
* `vector_pixels` (216 bytes) records VMULA from V2 then (A0), PACKPIX
  from V17/V2 then V2/V17, both UNPACKPIX registers from V18 then (A0),
  and V0, V1, V2, V17 and V18. The two conversions use independent inputs.
* `vector_masks` (1448 bytes) has V17 and V1, 32 STOREMASK slots, V17
  and V1 again, then all 32 D mask registers. VMOVE16C.BM and .WM each
  have 19 slots for counts 0–17 and 31. All 32 D count registers follow.
  Plain indirect stores advance by a separate LEA. Unwritten bytes stay $CC.

## Conversions, MOVE2 and integer banks

The [matrix](../core13020.md#conversion-and-integer-controls) identifies
the exact Hunks. Sizes include the $A5 and $5A guards.

* `fp_round` (1112 bytes) has 46 rows of 24 bytes. FP18 then FP2 each
  receive 13 signed and 10 unsigned inputs. Rows contain the D1 and
  memory results, then the source and opposite bank as binary64.
* `move2_widths` (2120 bytes) has 48 rows of 44 bytes. The first 12
  bytes are a store slot and guard, initially $CC. Eight longs follow
  with CCR, A0 advance, D2, D3, D18, D27, A2 and A3. Each pair gets
  three loads (negative first, zero first, positive first) and one store.
* `raw_move2` (1288 bytes) has 40 rows of those same eight longs with
  no store slot. Each width uses A2/A3, A2/D27 and D18/A3. Each pair
  gets two register seeds with inputs in both orders. The last four
  rows use two sequential MOVEA.W instructions.
* `bank_integer` (5192 bytes) records 144 rows of D7, D15, D23, D31,
  D0, D8, D16, D24 and CCR. Each long operation uses all 16 combinations
  of the first and second groups of four registers. Bytes and words use
  D7→D8, D15→D16, D23→D24 and D31→D0. Each trial starts with CCR $13.
* `bank_single` (2568 bytes) has 128 rows of D7, D15, D23, D31 and CCR.
  Each unary operation or immediate value targets each register in turn.
* `bank_eor` (3464 bytes) has 96 rows in `bank_integer` format. Each
  width uses all 16 bank combinations, then the same pairs reversed.
  The original raw run predates support for the banked EOR spelling.

## Scalar transfers

`scalar_transfers` (2568 bytes) has 80 records between four $A5 and
four $5A bytes. Each record contains an eight-byte store slot initially
filled with $CC, then six longs for CCR, A0 advance, D7, D15, D23 and
D31. Each case resets all four registers and starts with CCR $13.

MOVS.B, MOVS.W, MOVZ.B, MOVZ.W, MOVEX.W and MOVEX.L each exercise
D7, D15, D23 and D31 in that order. Each register gets a load from
(A0)+, a store to (A0)+ and a copy to the next listed register with
wraparound. MOVEH.W follows with loads and stores only.
See the [hardware results](../core13020.md#scalar-transfers).

## Finite rounding

`fp_nearest` (1456 bytes) and `raw_round` (2656 bytes) each start with
the $A5 guard and a long FPCR readback. An ending FPCR readback and
the $5A guard follow the 24 or 44 records. Each 60-byte record has
six doubles, two singles and four bytes of $CC padding. The doubles
are FINT and FINTRZ with register input, then the same operations
from memory, then the original source and the opposite bank (−11.25).
The singles are FSTORE.S to a D register and to memory.

The source is FP17 in the first test and FP1 in the raw control.
Inputs are binary64 data in source order. The raw control samples
adjacent doubles at half-integers and fractions of one binary32 step
near 1, then repeats the magnitudes with the sign bit set.
See the [rounding observations](../core13020.md#finite-rounding).

## Banked MOVE through A0

`bank_memory` (3752 bytes) has 72 records of 52 bytes between the
outer guards. The first 24 bytes of each row contain two four-byte
slots at offsets 4 and 16, each surrounded by four bytes of $CC.
The initial values are $D356E29A and $3C9255E1. Seven longs follow
with CCR, final A0 and A8 offsets from the row start, then D7, D15,
D23 and D31. Each size (byte, word, long) uses these registers in turn.
Each register gets indirect, postincrement and predecrement trials,
load then store, resetting the data and pointers for each operation.
The predecrement trials start both pointers one operand width past
their slots. See the [MOVE results](../core13020.md#banked-move-through-a0).

## Banked ADD and CMP through A0

Keep `bank_alu.i` and `capture.i` beside both probes. Assemble from the
diagnostics directory with a local `build` directory. Run `raw_bank_read`
first. Check every pointer and buffer before running `raw_bank_write`.
Both programs emit the tested instructions as literal words.
The setup macro derives the A8 offset as the A0 offset plus 12, including
in predecrement trials. This keeps every macro within nine parameters.
The AmigaOS and host assemblers produce the same two Hunks as the
original hardware controls.

The [banked MOVE](#banked-move-through-a0) 52-byte record layout also
applies here. The read probe has 144 records (7,496 bytes including the
outer guards). The write probe has 72 records (3,752 bytes). Widths are
long, byte, word. Within each width, reads test ADD then CMP and writes
test ADD alone. Each instruction uses `(A0)`, `(A0)+`, `-(A0)` in order.
For each mode run both seeds, each with D7, D15, D23 and D31 in order.

| Seed | D7 | D15 | D23 | D31 | A0 slot | A8 slot | Initial CCR |
| --- | --- | --- | --- | --- | --- | --- | --- |
| 0 | 10120C10 | 40404040 | 90959091 | E055E0E0 | 40404040 | C0817253 | 13 |
| 1 | 4F5C6E77 | 92349193 | BF00BCC1 | 17A52020 | B0A39189 | 30515253 | 0C |

Values are hexadecimal. Each slot starts at its most significant byte.
Both pointers start one operand width past their slots for predecrement.
The predicted CMP flag pairs for A0 are `19/0B`, `14/09`, `12/00` and
`18/01` respectively. The pairs distinguish all four D registers and
both source buffers for every width. ADD writes only the selected low
register bits or the first 1, 2 or 4 bytes of the A0 slot.
The [Core 13020 captures](../core13020.md#banked-add-and-cmp-through-a0)
matched all 216 records, including the flag pairs and both pointer offsets.
The [Core 13035 captures](../core13035.md#banked-arithmetic-through-a0)
reproduced both outputs byte for byte.

## Banked SUB and logic through A0

All 504 [Core 13035 records](../core13035.md#banked-arithmetic-through-a0)
matched the independent predictions. These two controls remain unrun
on Core 13020. The decoder's INT 250 prefix extends
the data register through BB when reading memory and AA when writing it.
See the [decoder and BANK references](../core13020.md#banked-add-and-cmp-through-a0).

| Operation | Memory to Dn, INT rows B/W/L | Dn to memory, INT rows B/W/L | Example for D15 and (A0), long |
| --- | --- | --- | --- |
| SUB | 264/265/266 | 268/271/274 | `7101 9E90` read, `7104 9F90` write |
| AND | 293/294/295 | 297/300/303 | `7101 CE90` read, `7104 CF90` write |
| OR | 252/253/254 | 256/258/260 | `7101 8E90` read, `7104 8F90` write |
| EOR | — | 285/287/289 | `7104 BF90` write |

Build both sources with `bank_alu.i` and `capture.i` alongside them.
Check the entire read capture before starting the write probe.

| Program | Operation order within each width | Records | Output including outer guards |
| --- | --- | ---: | ---: |
| `raw_alu_read` | SUB, AND, OR | 216 | 11,240 bytes |
| `raw_alu_write` | SUB, AND, OR, EOR | 288 | 14,984 bytes |

Use the [ADD/CMP layout and seeds](#banked-add-and-cmp-through-a0)
with one change. The two A8 slots contain `BFBFBFBF` and `4F5C6E76`,
the complements of their A0 values. With the original slots, AND.B
into D7 and OR.B into D23 could give the same result for either address.
With these slots each pair of seeds distinguishes all eight combinations
of data register and address even without flags or pointer deltas.

Order is long, byte, word. Within each operation use `(A0)`, `(A0)+`,
`-(A0)`, then seeds 0 and 1 per mode, then D7, D15, D23, D31 per seed.
SUB subtracts the source from the destination and sets X and C on a
borrow. Check N, Z and signed overflow at the selected width. Logical
operations leave X unchanged, clear V and C, and set N and Z from the
result. Preserve the high bits of a partial register destination or
the remaining bytes of a partial memory destination. The unselected
registers, A8 slot, A8 offset and all guards must stay intact.

## TEX and REX coordinate bits

Apollo's [decoder workbook](http://www.apollo-core.com/ALPHA/decoder_cpu.ods)
retrieved on 30 December 2026 has SHA-256
`5e9fef2686b2e7c65cf0578bb6505c5a6e031c7af2f9c3a50da116b646904c68`.
AMMX rows 69/70 use mode `110`. The [earlier workbook](https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/b4b1a26af43cd9579454e152975d126acd87c3f1/sources/official/cpu-decoder/decoder_cpu.ods)
has mode `101`. The December workbook shows zeros at bits 15 and 3 of
the final word, while the [draft page](https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/main/core/cpu-68080/prm/ammx/tex.md)
sets both bits. The developer clarification and separate V4 report
resolve these fields as the high bits of Y and X. Each coordinate
selects A0–A15 independently. WIDTH uses D0–D7 only. The pixel
register retains its five bits.

Use `FE30 453F 3001` for `REX D5,(A0,A1,A3*D4)` and `FE30 453E 3001`
for its TEX counterpart. The V4 retest passed with `3001`. The
earlier `B009` encoded A9 and A11. It did not test A1 and A3.

The [historical captures](../core13062.md#texture-measurements) used
`C00B`, `B00C` and `B00D`. The corresponding lower pairs A3/A4, A4/A3
and A5/A3 now assemble as `4003`, `3004` and `3005`. Keep the old
sources and hashes with those receipts. Reassemble for a fresh run.

Build [raw_tex_xy](raw_tex_xy.asm) and [raw_rex_xy](raw_rex_xy.asm)
with [texture_xy.i](texture_xy.i) and [capture.i](capture.i). **Read first.**
Check the TEX job, exact Hunk, log, registers, offsets and guards on the
confirmed target. Hold REX on any discrepancy. Each trial has two fresh
guarded 256-byte buffers. The possible X and Y integer parts in A1/A9,
A3/A11 and the corresponding data registers are at most 15. D4, D12,
D20 and D28 hold 16, 13, 11 and 9. Even the independent bound
`15 + 15 × 16 = 255` lies inside the buffer. The largest offset over
the actual choices at any one point is 253.

For each point take one input snapshot, then four D5 trials using the
columns below in order. Only the final word changes. The columns
select A1/A3, A9/A3, A1/A11 and A9/A11. A9 = 9 and A11 = 11
in 16.16 format. Expected offsets are decimal.

| A1, A3 integer parts | `3001` | `3009` | `B001` | `B009` |
| --- | ---: | ---: | ---: | ---: |
| 0, 0 | 0 | 9 | 176 | 185 |
| 5, 2 | 37 | 41 | 181 | 185 |
| 15, 7 | 127 | 121 | 191 | 185 |
| 3, 15 | 243 | 249 | 179 | 185 |

Two final trials per point isolate D1 and D17 at `3001`. For TEX compare
`FE30 413E 3001` with `FE70 413E 3001`. REX uses `413F` instead.
With D1 = $0008007A and D17 = $000D007C, expect REX to store $7A
and $7C respectively. Check the full destination long on TEX.

Each 17,704-byte file has a $A5 guard long, 28 rows of 632 bytes and
a $5A guard long. Each row has two guarded buffers (A0 at +4 and
A8 at +268), D1–D5 and the three corresponding upper groups at +528,
A1/A3/A9/A11 at +608 and the two base offsets at +624. TEX uses byte
indices in A0 and indices plus 128 modulo 256 in A8. REX starts with
$CC and $DD. The [offline checker](../check_texture_xy.py) prints
prediction digests with no arguments. Supply a saved read capture first,
then both captures from the same target once both are available.

```sh
python3 scripts/hardware/68080/check_texture_xy.py --tex read/output.bin
python3 scripts/hardware/68080/check_texture_xy.py --tex read/output.bin --rex write/output.bin
```

## TEX and REX field controls

All three programs use `texture_fields.i` and `capture.i`. The two
`_axes` programs also use `texture_axes.i`. These historical matrices
exercise reserved WIDTH bits. D13/D21/D29 below identify the original
experimental fields. They are invalid as WIDTH operands. Preserve the
raw comparisons for assembly checks only.

Every result array begins and ends with $A5 and $5A guard longs. Each
register snapshot holds 24 big-endian longs. Read D1/D3/D4/D5, then the
same four numbers plus 8, 16 and 24. A3–A5 and A11–A13 follow. The last
two longs are the offsets of A2 and A10.

* `raw_tex_fields` (9,512 bytes) has three groups of 33 snapshots.
  The first is a baseline without TEX. Each of the next 32 uses fresh
  inputs. Iterate base A2 then A10, stride D5/D13/D21/D29, destination
  D1/D9/D17/D25 in the innermost loop. Offsets from the lower buffer
  are 0 and 128. Lower byte i equals i, upper byte i equals $80+i.
* `raw_tex_axes` and `raw_rex_axes` (17,672 bytes each) contain 48 rows
  of 368 bytes. Each row has two independent 128-byte buffers, each
  between $A5 and $5A guard longs, followed by one register snapshot.
  A2 and A10 start at row offsets 4 and 140. TEX reads the same byte
  patterns as above. REX starts with lower $CC and upper $DD. Check
  every byte, including the other buffer. Expect one write per row.

Rows 0–31 repeat the 32 combinations. Rows 32–39 vary one input field
at a time. Rows 40–41 swap X and Y. Rows 42–43 change D17's high bits
or low byte. Rows 44–47 change the low three data bits and cross the
banks in reverse order. The [observed field selection](../core13035.md#tex-and-rex-register-selection)
differs from reading all operands literally. Preserve both the direct
predictions and actual values when comparing another core.

For the [local FS-UAE comparison](../../../../agents/rules/fs-uae.md#guest-stack-for-native-cli-checks),
set `OPFORGE_FS_UAE_GUEST_STACK_BYTES=65536` when running
`native_m68080_texture_probes_fs_uae`. With the inherited guest stack,
the AmigaOS assembler rejected the multi-file `raw_tex_fields` during
preparation. This checks assembly only.

## Register-list controls

The six `raw_data_*` and `raw_vector_*` programs use `repeat_start.i`,
`repeat_data.i` or `repeat_vector.i`, `repeat_rows.i` and `capture.i`.
Assemble each entry separately. Inspect the two `_load` captures first,
then `_store` and finally `_pre`. Loads use (A0)+. Stores use (A1)+
or `-(A1)`. Each row reseeds all 32 registers and captures them individually.
Scalar registers D0–D7 use ordinary MOVE.L. The remaining setup and
readback transfers have a literal repeat of zero.

The [Core 13035 results](../core13035.md#data-and-vector-register-lists)
list the six executables and every test word. Rows use start/repeat
30/0, 31/1, 30/3, 30/16 and 30/31 in order. A register occupies 4 data
bytes or 16 vector bytes. Let B be the size of all 32 registers, 128
or 512 bytes. The file holds a four-byte $A5 guard, five rows and a
four-byte $5A guard, totalling 2,008 or 7,768 bytes.

| Row offset | Bytes | Contents |
| ---: | ---: | --- |
| 0 | 4 | Signed change to the tested address register |
| 4 | 4 | Advance during individual readback, expected B |
| 8 | B | Registers 0 through 31 after the transfer |
| 8 + B | 4 | $A5 guard |
| 12 + B | B | Lower window, initially $DD |
| 12 + 2B | B | Upper window, seeded memory in increasing index order |
| 12 + 3B | 4 | $5A guard |

Both A0 and A1 start at the upper window. A postincrement transfer
uses the beginning of that window. A predecrement store uses the end of
the lower one. Check the first selected register at the lowest address
and compare all unused bytes. A load must leave both windows unchanged.
A store must leave the entire register file unchanged.

The AmigaOS comparison is `native_m68080_repeat_probes_fs_uae` with
the same 65,536-byte guest stack. The seed macros take explicit loop
indices. Both assemblers reproduced the original A6000 executables
with this spelling.

## Independent texture predictions

`raw_tex_check.asm` and `raw_rex_check.asm` use `texture_check.i` and
`capture.i`. They test the [Core 13035 observations](../core13035.md#tex-and-rex-register-selection)
with different selectors, data and coordinates. The following predictions
were made before running these two programs. Retain the direct comparison
even when the second model fits. Keep the affected combinations unqualified.

Each 47,240-byte output has a four-byte $A5 guard, three groups of 41
rows and a four-byte $5A guard. Each group starts with an input snapshot
without TEX or REX. Cross A6 and A14 with strides D4, D12, D20 and D28
and data registers D6, D14, D22 and D30. For the last eight rows per
group, use the same bases and strides with D26, D18, D10 and D2 paired
in that order. All rows start with fresh data.

| Row offset | Bytes | Contents |
| ---: | ---: | --- |
| 0 | 136 | Four $A5, private 128-byte A6 buffer, four $5A |
| 136 | 136 | Four $A5, private 128-byte A14 buffer, four $5A |
| 272 | 80 | D2–D6, D10–D14, D18–D22 and D26–D30 |
| 352 | 24 | A3–A5 and A11–A13 |
| 376 | 8 | A6 and A14 relative to row start, expected 4 and 140 |

TEX buffers contain the byte indices 0–127 and 128–255. REX starts
with $CC and $DD respectively. Use the high word of each positive
16.16 coordinate. For the direct prediction use A5 + A3 × the written
stride and the written data register, preserving its upper 24 bits on TEX.
The second model uses D4 as stride and A3 or A11 as Y according to the
base bank. Its predicted offsets for the three groups are 18, 93 and 28
for A6 and 21, 15 and 64 for A14. TEX writes the encoded register and
merges high bits from the register selected by the stride bank and three
low data bits. REX takes its byte from D6 or D2.

These are the original predictions for seed 0, with offsets in decimal.
The words in this table and the hardware observations below belong to
the earlier `B00D` trials. The current controls emit `3005`. The expected
direct result for A5/A3 is unchanged. Check the [coordinate bits](#tex-and-rex-coordinate-bits)
first on a new core.

| Words | Direct | Model from the earlier captures |
| --- | --- | --- |
| `FEB6 463E B00D` | D6 = $2031421A | D6 = $2E3B4812 |
| `FF36 463E B00D` | D6 = $20314292 | D6 = $20314295 |
| `FE76 463F B00D` | A6+18 = $7A | A6+18 = $78 |
| `FE76 4A3F B00D` | A6+18 = $7F | A6+18 = $7C |

The models differ on 117 of the 120 operation rows in each program.
Across the three seeds, 216 combinations of X, Y and stride plus six
X-only alternatives have distinct offset triples. The largest offset
is 105. The D12/D20/D28 width fields are outside the current contract.
Keep both programs for offline comparison only.

On [Core 13035](../core13035.md#new-texture-registers-and-coordinates)
both captures matched the model from the earlier tests in full. Three
operations per program matched both predictions. REX wrote one byte at
each corresponding TEX address. The measurements belong to this build
and these raw words. The remaining texture question concerns pixel data.

SHA-256 of each complete prediction, including the input snapshots and guards.

| Program | Direct | Model from the earlier captures |
| --- | --- | --- |
| raw_tex_check | `8530e84ca33466df9a546e2edd3285ecc1ed7c923dc7d866c249322f2a75a1d0` | `a5b705a0310767e5e5ebeb9db5fb592f07c6821da87f71f941751e87b8d2aee3` |
| raw_rex_check | `caa8d30ebf5d25c27eb5b50078e291facd00899b02d84aed156a4e0349bea41a` | `1de063ae0a6bd559dd56adfa71c6968fee9cd15cd2106b953c726e5035f26bf1` |

The AmigaOS comparison `native_m68080_texture_probes_fs_uae` checks
seven complete diagnostics and a separate Hunk with 314 mnemonic
instructions. Of those, 58 match supported WIDTH fields in the raw
matrices. The other 256 cross both base banks, four coordinate pairs,
four legal widths and four pixel registers in both directions.

## Paired arithmetic and flags

Assemble `raw_product.asm` and `raw_divide.asm` separately with
`pair_ccr.i` and `capture.i`. The [Core 13035 observations](../core13035.md#vector-and-paired-arithmetic)
give the six instruction encodings. Each seed triple supplies D17, D26
and D19. The two trials use CCR $00 and $1F in that order. The capture
subroutine samples CCR immediately on entry.

| Program | Output bytes | Rows in execution order |
| --- | ---: | --- |
| raw_product | 3,128 | 30 MULS.L, 30 MULU.L |
| raw_divide | 5,624 | 44 DIVS.L, 28 DIVSL.L, 24 DIVU.L, 12 DIVUL.L |

Between four-byte $A5 and $5A guards, each 52-byte row holds 13
big-endian longs. Read CCR (masked with $1F), then D1–D3, D9–D11,
D17–D19 and D25–D27. Check both D26 and D19 and every unchanged register.
Products use the full 64 bits for N and Z. For division, predict N and Z
from the quotient, including zero with nonzero remainder. D26 supplies
the high dividend only for DIVS.L and DIVU.L. All divisor and quotient
combinations fit even if the corresponding register in another data
bank is selected.

## Finite predicate consumers

Assemble `raw_predicate.asm` with `capture.i`. The 1,552-byte output
contains a four-byte $A5 guard, FPCR, twelve 128-byte groups, FPCR again
and a four-byte $5A guard. Each group uses one binary64 seed pair from
the source. The [producer table](../core13035.md#finite-fpu-predicates)
lists the three FCMP forms in order down the first column, followed by
the three FTST forms down the third. A2 points at the FP1 seed.

Each producer has two eight-byte records, D1 then D2 as big-endian longs.
The first starts D1 at $A5C35A69 and executes FSNE before FBEQ. The
second starts at $5A96C3A5 and reverses the order. The final 32 bytes
of each group hold FP1, FP2, FP17 and FP18 as binary64 values. Compare
the zero signs as raw bits even when the predicates report equality.

Run `native_m68080_arithmetic_probes_fs_uae` with the same 65,536-byte
guest stack to check assembly of these three probes, `vector_math` and
a separate mnemonic control. The emulator does not execute the probes.
