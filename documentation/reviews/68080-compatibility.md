# Apollo 68080 compatibility

**Historical comparison for Core 12895.** The status column below
describes the assembler at the time of this review. For current
encodings, see the [68080 instruction forms](../opForge-reference-manual.md#68080-instruction-forms).
For execution results, see [Core 13020](../../scripts/hardware/68080/core13020.md)
and [Core 13035](../../scripts/hardware/68080/core13035.md).

The original [November 2026 PRM] is the reference for the PRM forms below.
The [Core 12895 decoder] describes a development FPGA build and supplies
the development MOVE16 encodings. The retail V4 core to qualify is still open.
Record the board model and exact FPGA build with each result. See the
[impact audit] for the broader list.

| Form | November PRM | Core 12895 decoder | opForge status and hardware check |
| --- | --- | --- | --- |
| `STOREM`, `STOREILM`, `STOREM3` | `$05`, `$25`, `$26` in the second word | Same slots. Calls the latter two `STOREM2` and `STOREM3.W`. | Emits the PRM slots. Verify which lanes each mask selects and what the `STOREM3` mode selects. |
| `MOVE2.W (A1),.pair(D2,D3)` | `0E51 20D1` | `0E51 2403` for unbanked operands, inferred from the decoder | Emits `0E51 20D1`. The UniCorn hardware passed both directions at all three PRM sizes. |
| `MOVS` / `MOVZ`, `.B` and `.W` | Historical Line-A forms for Core 10280–10904 | `$0E00` / `$0E40` opcode families | Existing Line-A encoding. Core choice pending. |
| `PADDUSW` / `PSUBUSW` | Unsigned saturation in slots `$15` / `$17` | Signed word saturation in those slots | Existing unsigned mnemonics. Verify signed and unsigned boundaries on each target. |
| Direct three-operand FPU | Line-F coprocessor ID 6 | Overlapping 3DNOW format with different subformats | Direct `FADD`, `FSUB`, `FMUL`, `FDIV`, and `FSQRT` assemble. Existing overlapping BANK spellings keep their encoding. Execution needs core-specific qualification. |
| `REX` and variable-stride `TEX` | `(An,Ax,Ay*Dm)` forms from Core 12540 | Verify against the selected build | The assembler emits the PRM encodings. Execution on the UniCorn is pending. |
| `MOVEH` store | Word-sized register-to-memory transfer, with a postincrement example | The decoder lists a direction field | The CPU package accepts indirect, postincrement, and predecrement forms. Hardware execution is pending. |
| `MOVZ2`, `TOUCH`, historical `MOVEC` counters | PRM lists them and grays out some counters | `MOVZ2` and `TOUCH` marked planned | Existing encodings. The complete grayed MOVEC counter list is `BPC`, `BPW`, `DCH`, `DCM`, `STR`, `STC`, `STB`, and `MWR`. `IEP3` and `STH` still share `$00C`. |
| `FLOADI` / `FSTOREI` | Grayed in the PRM catalogue | Verify against the selected build | Existing encodings. Availability depends on core. |

## Hardware checks

### MOVE2

Build the [probe source](68080-probes/move2.asm) with the two instruction words
from the table. The first word selects the size and `(A1)`. The second selects
`D2:D3` and the direction. Each row gives the candidate second word for all three
layouts. The earlier opForge column records the previous encoding formula.
The current CPU package accepts all six November PRM forms shown below.

| Case | First word | Earlier opForge | November PRM | Core 12895, inferred |
| --- | --- | --- | --- | --- |
| Load byte | `0E11` | `20E1` | `20D1` | `2403` |
| Load word | `0E51` | `20E1` | `20D1` | `2403` |
| Load long | `0E91` | `20E1` | `20D1` | `2403` |
| Store byte | `0E11` | `28E1` | `28D1` | `2C03` |
| Store word | `0E51` | `28E1` | `28D1` | `2C03` |
| Store long | `0E91` | `28E1` | `28D1` | `2C03` |

A V4-A6000 UniCorn executed all six PRM cases with the expected register
values and memory writes. The byte and word loads preserved the upper
register bits. Both non-PRM word-load candidates returned with the register
sentinels intact. The captures did not record the exact FPGA build. Core
12895 and other operand combinations need their own hardware qualification.

For example, from the checkout root, build the PRM word-load candidate in a
scratch directory with the current PC edition. The probe emits one instruction
under test per executable.

```sh
cargo build -p cli --locked
opforge_cli="$PWD/target/debug/opforge"
probe_dir=$(mktemp -d)
cp documentation/reviews/68080-probes/move2.asm "$probe_dir/"
(
    cd "$probe_dir" || exit
    "$opforge_cli" -i move2.asm -D 'PROBE_OPCODE=$0E51' -D 'PROBE_EXTENSION=$20D1' -l=move2.lst
    mv move2 move2-prm-load-w
)
```

For a control, build with `$4E71` for both words (two NOPs). Run it from an
AmigaOS shell on the V4. The control prints `D2=7A6B5948`, `D3=C1D2E3F4`, and
`memory=11223344 [1234FEDC 56789ABC] 55667788`. Run each candidate separately
under a debugger or on a disposable session. An unsupported instruction can
fault. Capture the printed values or the exception and PC.

For a load, the first two memory elements are `12 34`, `1234 FEDC`, or
`1234FEDC 56789ABC` by size. Capture the full registers to see how partial-width
loads treat the upper bits. For a store, the expected eight buffer bytes are
`48 F4 FE DC 56 78 9A BC`, `59 48 E3 F4 56 78 9A BC`, or
`7A 6B 59 48 C1 D2 E3 F4`. Check both guard words as well. Record one row per
case and layout.

| Board and core | Case | Instruction words | D2 / D3 after | Guards and buffer after | Exception / PC |
| --- | --- | --- | --- | --- | --- |
| Pending | | | | | |

### Development MOVE16

The 68080 assembler accepts the following subset of the [Core 12895
integer decoder] with both address bank fields zero. `(An)` and
`(Am)` supply the decoder's `nEA` and `EA-B` fields in that order.
The spellings are opForge syntax. The decoder does not establish
operand behavior, the mask source, count units, or core availability
outside this development build.

| opForge form | Example | Words |
| --- | --- | --- |
| `MOVE16.AMMX` | `MOVE16.AMMX (A0),(A1)` | `0ED0 5411` |
| `MOVE16.BM` | `MOVE16.BM (A2),(A3)` | `0ED2 C413` |
| `MOVE16.WM` | `MOVE16.WM (A4),(A5)` | `0ED4 D415` |
| `MOV16COUNT` | `MOV16COUNT (A6),(A7),D3` | `04D6 1C17` |
| `MOV16COUNT.WM` | `MOV16COUNT.WM (A1),(A0),D7` | `0CD1 3C10` |

Plain `MOVE16 ($2000).L,(A1)` selects the classic `F619 0000 2000`
encoding.

### Masked stores

For `D0,D1,(A2)` with `D1=$01`, the PRM gives `FE12 0105` for
`STOREM` and `FE12 0125` for `STOREILM`. Load the full 64-bit `D0`
with `11 22 33 44 55 66 77 88` and reset the eight bytes at `A2` to
`AA` before each instruction. Look for one copied lane for `STOREM`
and its seven-lane complement for `STOREILM`. Record the actual bytes and
their ordering. For `STOREM3 D0,#1,(A2)` (`FE12 0126`), use alternating
zero and nonzero source and destination bytes with complementary zero positions
to distinguish which operand controls the write on that core.

[November 2026 PRM]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/f6f02178d73a05467c19d24c565039a06ed6054e/sources/official/AC68080PRM.odt
[Core 12895 decoder]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/093ea508ff65d7ce0b3e9921c5227b00823afb26/sources/official/cpu-decoder/decoder_cpu.ods
[impact audit]: opforge-68080-prm-impact-audit-2026-12-10.md
[Core 12895 integer decoder]: https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/093ea508ff65d7ce0b3e9921c5227b00823afb26/core/cpu-68080/decoder/int-0.md
