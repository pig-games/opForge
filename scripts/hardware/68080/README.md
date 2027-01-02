# Current 68080 hardware behavioral probes

These are **execution tests**, not opcode or emulator qualification. The expected
values are independently chosen integer, vector, or IEEE-754 bit patterns, not
results from an assembler, an emulator, or the new CPU instructions themselves.

The [Core 13083 follow-up](core13083.md) covers 112 targeted trials.
A10/A11 worked for FLOAD.D and FSTORE.D. All 44 finite FSTORE.S inputs
rounded to nearest-even at both destinations. TEX and REX selected D17
independently of D1. VMOVE8 and VMOVE16 still selected A2/A3 for A10/A11.

The [Core 13062 matrix](core13062.md) covers 5,526 cases in 94 jobs on
EXP48.28 and ApolloOS 9.9.21b. Of 15 self-checks, 13 passed and two
failed. The other 79 jobs returned raw observations. All 1,152
[A4 postincrement loads](core13062.md#a4-postincrement-loads) matched
across every starting offset modulo 16. The [offline controls](a4/README.md)
check the opcodes, alignment and reader context. All 200
[register bank cases](core13062.md#register-banks) matched, including
144 integer, 24 AMMX and 32 FPU results. SPLATL immediate, all 96 guarded
[MOVE3Q memory writes](core13062.md#move3q-memory-destinations)
and short branches over MOVIW.L produced the expected results.
The [count probes](core13062.md#vmove16c-count) distinguish the unsigned
VMOVE16C byte limit from signed and narrower interpretations. Nine
programs stayed out. See the [earlier V4 comparison](core13062.md#follow-up-on-core-13073)
for the upper address, pixel and rounding results on Core 13073.
The A6000 totals exclude those reports.

The [fixed VMOVE source modes](https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/main/core/cpu-68080/prm/integer/move16.md)
are V0–V31, indirect, postincrement, predecrement, d16(An) and abs.L.
The fixed transfers in `vmove_masks`, `vmove_diagnostic` and `bank_controls`
now compute scaled addresses with LEA before the indirect transfer.
The raw indexed controls remain historical experiments outside these modes.

For freezes and reboots, [A6Load](a6load/README.md) compares memory
and disk workloads independently of opForge. Its offline report reader
also handles incomplete captures.

For a native CLI exception, use the [Line-A capture checklist and offline
mapper](line_a/README.md). It checks a saved alert against the original
executable and listing. Its simulations are separate from hardware results.

The [Core 13035 matrix](core13035.md) covers the A6000 with EXP48.28 and
ApolloOS 9.9.21b. All 720 banked arithmetic and logic records matched the
independent predictions. Seven additional controls reproduced the earlier
addressing, texture, SPLATL, MOVE2 and rounding observations.
Three [TEX and REX field controls](core13035.md#tex-and-rex-register-selection)
then separated the bank used for Y, the stride and the data register.
Two [further controls](core13035.md#new-texture-registers-and-coordinates)
reproduced that selection with different registers and coordinates.
All 120 TEX and 120 REX operations matched the model from the earlier
captures. Only six matched a direct reading of the written operands.
Those comparisons used the older coordinate words and included raw
WIDTH fields beyond D7. The pixel register still has five bits.
Six [register-list controls](core13035.md#data-and-vector-register-lists)
matched all 30 cases, including the high repeat bit, wraparound and
the order of predecrement stores.
The [arithmetic controls](core13035.md#vector-and-paired-arithmetic)
reproduced 584 vector bytes from Core 13020 and matched all 168 paired
integer records. All 144 [finite predicate pairs](core13035.md#finite-fpu-predicates)
agreed in both FSNE and FBEQ orders.
Across the two configurations, [ten identical executables](core13035.md#identical-executables-across-two-cores)
returned identical logs and 20,580 output bytes per core. The comparisons
include disputed behavior.

The [Core 13020 matrix](core13020.md) covers EXP48.26 with ApolloOS
9.9.19 beta and the [later ADD and CMP run](core13020.md#banked-add-and-cmp-through-a0)
on 9.9.20b. Both cores used the paired AmigaCtl build 10 trusted fixture
service. Keep preflight and job evidence separate for each session.

The separate CLI runner below targets UniCorn Core 13018 with ApolloOS 9.9.19, using
the operator-confirmed installed image filename. The prior 12991 receipts do not
qualify this core. Run only on a confirmed target, in an isolated CLI
session, one executable at a time. Never interpret a completed upload, emulator
result, launch, or timeout as a hardware pass.

| Probe | Independent checks |
| --- | --- |
| `fp_transfer_roundtrip` | FP15/FP31 isolation; low and upper register copies; exact 64-bit bits; +8 postincrement; scaled source and surrounding canaries |
| `fp_mul_high` | FP8 × FP16 → FP24, 2 × 3 = 6; expected nonzero FPU flags; output and canaries |
| `fp_storem_wrap` | FP31/FP0 wrap, +16; 32-register load starting FP7 and predecrement save from FP0, rotated data and 256-byte pointer updates; canaries |
| `vector_storem_wrap` | V31 and V0, independent values in both halves, +32 and canaries |
| `data_stm_wrap` | D31 and D0 wrap, A2/A3 store and A10/A11 load, independent 32-bit values, +8 and canaries |
| `long_arithmetic_single` | Banked single-register MULU/MULS and DIVU/DIVS, independent positive/negative 32-bit results, low-bank canaries and a live D0 across each divide |
| `long_arithmetic_pairs` | Banked signed and unsigned 64-bit multiplication, signed/unsigned 64/32 and 32/32 division; separate remainder and quotient, nonzero remainder-register input discriminates widths |
| `move2_banked` | D17 and D27 load/store, low D1/D3 canaries, +8 updates, scaled source with omitted zero displacement and displacement store without pointer updates |
| `texture_banked` | A2/A10 bases, D19 pixel, D2 width of 7, D18 decoy of 16, guarded texture buffers and expected offset 17 |
| `clear_blocks` | Unaligned CLR8/CLR16, 8/16-byte postincrement, preserved CCR and surrounding canaries |
| `mac_accumulators` | MAAC/MAAAC and MSAC/MSSAC equal-target equivalence, MASAC independent targets and read-clears; left/right shifts match independently scaled inputs |
| `vmove_masks` | COUNT=0 and saturation at 16, distinct low/high count register selectors, unaligned accesses, full postincrement, preserved CCR, byte/word transparency, ordinary V17 store and independent MSB-first store mask, scaled LEA then indirect copy with canaries |
| `vector_pair_lanes` | MERGEB/W/L interleave B before EA, V30:V31 output, UNPACKBUSW unsigned widening, PACKUSWB signed-word saturation and D-before-B byte order |
| `fp_data_banks` | Diagnostic raw-word probe: distinguish D1, D9, D17 and D25 inputs to FLOAD.L and a banked FMUL.L; five independent IEEE-754 results |
| `fp_pc_base` | Diagnostic raw-word probe: paired brief/full FLOAD.L PC-indexed instructions, format-word-relative base, guard values and single-word LEA control |
| `upper_address_ea` | Separate low and upper address operands point at valid guarded buffers; VMOVE16 and FLOAD/FSTORE roundtrip, pointer updates, upper-bank restoration |

TEX/REX use mode 110. The base, X and Y each select A0–A15. The final
word is `yyyy 0000 0000 xxxx`. WIDTH is D0–D7 and the pixel is D0–D31.
The [coordinate controls](diagnostics/README.md#tex-and-rex-coordinate-bits)
isolate bits 15 and 3, then D1 and D17. Historical captures through Core
13062 had both coordinate bits set. The earlier raw WIDTH experiments
use reserved fields and stay out of current qualification.

**Before another texture run**, rebuild `texture_banked` and the new
coordinate controls. Verify the read-only TEX controls on the new
target before any REX writes. The rebuilt fixture keeps the expected
offset and data checks, with A11 and A12 saved, bounded and restored
on both result paths. The original fixture and the
[five older diagnostics](diagnostics/README.md#bounded-upper-coordinates)
left A12 unspecified. Keep those binaries with their receipts. An old
REX could write outside the buffer.

The `vmove_masks` probe deliberately uses distinct D3/D6, D16/D1 and D20/D9
counts. CoreTester verified D2 with extension word $2419, demonstrating
the split count-register field (low nibble in bits 15:12, high bit in bit
11), rather than a contiguous five-bit index. The test additionally checks
the upper-register projection and counted writes on the target core.

**Reading an accumulator clears it.** Use the MAC probes only in
an isolated session where loss of the hidden accumulator bits is acceptable.
The current `mac_accumulators`, `mac_diagnostic` and `bank_controls` sources
save the visible values with MOVEC reads and use MSAC to put them back.
Their earlier hardware receipts belong to different binaries. See the
[raw accumulator control](diagnostics/README.md#accumulator-reads-and-writes)
for the limits of this sequence.

The original fp_data_banks probe tests the hypothesis that the EA field
extends to D31. Keep its failure and the five raw binary64 values as
evidence. The [Core 13020 follow-up](core13020.md#direct-fpu-data-operands)
identified D1 and A1 as the actual inputs. Use only D0–D7 for direct
data operands. The diagnostic candidates for D9 and D25 can overwrite A1
when used as raw FSTORE destinations.

The fp_pc_base raw words independently select the PC-relative EA format
word after both FPU opcode words. The [symbolic controls](core13020.md#symbolic-fpu-pc-relative-sources)
compare raw and assembled operands in matching layouts. Checkpoint 59
corrects the displaced reads and preserves explicit forward widths.

Assemble each fixture with the exact candidate opForge, then transfer the resulting
Hunk executable to a unique scratch directory. All fixtures declare their own
Hunk output. Record the assembler revision, executable SHA-256, exact core and OS,
and verify the transferred bytes before execution. Before running any instruction
probe, verify the transport with an independent short command and a deterministic
pair of 8 KiB RAM-only transfers with two independent readbacks each. The
runner retains the actual readback files beside the new receipt, including
on failure. A success is the exact line `PASS <fixture-name>`
and guest return code 0. `FAIL <fixture-name>`, a nonzero return code, a missing
receipt, wrong core, or incomplete capture is not a pass. Stop on the first failure
or incomplete result. Do not retry an uncertain execution blindly.

No hardware execution or hardware validation is implied by a host assembly test.
Do not execute the probes against an older core with different opcode definitions.

The additional trusted fixture `indexed_upper_compare` checks the computed
address $101C and unsigned equal, below and above comparisons with a D0 decoy.
It writes a PASS marker to `output.bin` in the job directory. Keep this probe
separate from the original sixteen and their manifest.

`banked_conditions` is another standalone trusted probe. Banked EOR
results drive DBcc, then a floating-point comparison drives FDBGT.L.
Signed and unsigned round-toward-zero stores check two exact inputs.
SPLATL and VLSR1 consume the signed result. STOREMASK uses the computed
D20 value. The probe checks the D register aliases, counters, pointer
advances, both halves of the shifted vector, masked bytes and guards
before reporting success. It requires the updated 68080 encoder.
Run it separately from the original manifest.

### Comparing the Mac and AmigaOS assemblers

The host check builds all 18 fixtures and 75 diagnostics. It redirects each
program's output to `out.bin` in a fresh directory and keeps the original
instructions, data and includes.

```sh
cargo test --locked -p asm --lib m68080_remaining_hardware_probes_assemble_as_complete_hunks
```

For the guest comparison, set up the [FS-UAE environment](../../../agents/rules/fs-uae.md#environment-and-invocation)
and a current AmigaOS CLI with the 68080 package embedded. Set
`OPFORGE_MACRO_IMAGE` to that CLI's absolute path. Run serially with the
[larger guest stack](../../../agents/rules/fs-uae.md#guest-stack-for-native-cli-checks).

```sh
OPFORGE_FS_UAE_GUEST_STACK_BYTES=65536 cargo test --locked -p asm --lib -- \
  --ignored --nocapture --test-threads=1 \
  native_m68080_bank_probe_hunks_fs_uae native_m68080_texture_probes_fs_uae \
  native_m68080_repeat_probes_fs_uae native_m68080_arithmetic_probes_fs_uae \
  native_m68080_vmove_count_probes_fs_uae native_m68080_move3q_memory_fs_uae \
  native_m68080_remaining_probe_hunks_fs_uae
```

The six focused groups check 24 diagnostics and their instruction controls.
The MOVE3Q group compares the full mnemonic and raw Hunks, tests address
widths separately and requires rejection of invalid operand combinations.
The VMOVE16C group checks both addressing modes and all 12 combinations
of mode, count register and transparency in a separate mnemonic program.
The arithmetic group also verifies short and word branches around
`MOVIW.L`, including the immediate sign, a second skipped instruction
and a memory destination. The words check the branch span only.
The remaining group discovers the other 69 programs in both directories.
Each positive case requires fresh guest completion, exit code zero and a complete
Hunk matching the Rust assembler byte for byte. FS-UAE runs the assembler
only. Keep the A6000 execution receipts separate.

### Legacy Core 13018 CLI runner

This runner uses a different transport with remote shell support and cannot
drive the paired Mac app. It requires the already-built Hunk files, not a
particular local assembler installation. Example (replace placeholders):

```sh
python3 scripts/hardware/68080/run_probes.py --host V4_ADDRESS \
    --image ACTUAL_UNICORN_r13018_IMAGE_FILENAME --os 9.9.19 \
    --candidate FULL_GIT_SHA --binary-dir build --manifest qualification-manifest.json --receipt new-receipt.json
```

To check the previously unstable transfer path without running any instruction
probe, use the same command with `--preflight-only` and omit `--binary-dir` and `--manifest`.
The receipt then says `preflight-passed`, not `passed`. All guest files are
under a unique `RAM:` scratch directory. Do not copy the candidate to a disk
until this succeeds; a disk integrity check is a separate operator-approved step.

Before any probe upload the runner verifies every local Hunk against the exact
candidate manifest, including the candidate SHA, core and OS, and records the
manifest's SHA-256. A valid Hunk header alone cannot establish candidate identity.

The image filename and OS release are operator assertions; the runner verifies
the live revision using `ApolloControl CO`. It records the actual system
information and byte-for-byte readbacks, and refuses to overwrite a receipt.
It does not power-cycle, retry, or remove scratch files. Mocked CLI tests can
be run without a V4 using
`python3 -m unittest discover -s scripts/hardware/68080 -p 'test_*.py'`.
