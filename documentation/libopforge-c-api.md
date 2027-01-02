# Desktop C API v1

Use the [public header](../crates/opforge-ffi/opforge.h) and library from the
same build. Recompile clients against this interface. The v1 request covers
file input, a root string and a virtual filesystem. The same request works
with `opforge_asm_assemble`, `opforge_asm_check` and `opforge_asm_session_create`.

Start with the [complete C example](../crates/opforge-ffi/examples/embed.c)
or the [embedding cookbook](libopforge-embedding-cookbook.md#7-embedding-from-c-or-c).
The example assembles Motorola source into a Hunk object in memory.

## Build and package

From the repository root on macOS or Linux, build and run the example with

```sh
make test-ffi-packaging
cc -std=c11 -Icrates/opforge-ffi crates/opforge-ffi/examples/embed.c \
  -Ltarget/release-ffi -lopforge -Wl,-rpath,"$PWD/target/release-ffi" -o target/embed
target/embed
```

From an MSVC developer prompt on Windows, use

```bat
cargo build -p ffi --profile release-ffi --locked --lib
cl /std:c11 /Icrates\opforge-ffi crates\opforge-ffi\examples\embed.c target\release-ffi\opforge.dll.lib /Fe:target\release-ffi\embed.exe
target\release-ffi\embed.exe
```

Ship `opforge.h` with the matching `libopforge.dylib`, `libopforge.so` or
`opforge.dll` from `target/release-ffi`. Include the import library on Windows
(use `opforge.lib` if that is the name emitted by your toolchain). Keep the
shared library on the loader's search path. On macOS the install name is
`@rpath/libopforge.dylib`. For an executable packaged beside the library, use
`-Wl,-rpath,@loader_path`. The default package stays shared.
For local static embedding, `make build-ffi-static` builds an archive in the
same profile. Pass the archive directly to the linker followed by the
platform libraries printed by rustc under `native-static-libs`.

Use `release-ffi` for both builds. Its unwind setting lets the FFI catch Rust
panics and return failures. The general release profile can abort the process.
Neither panic handling nor a size check can recover from invalid C pointers,
a callback that unwinds, or allocation failure.

## Single 68080 instructions

Use `libopforge::asm::encode_fragment(cpu, mode, source)` in Rust or
`opforge_asm_encode_fragment(cpu, mode, source, len)` in C. The CPU name
is a registry name. Only `68080` and its aliases are enabled for fragments.
The three modes are fixed, absolute and relaxable. Each Rust success is
an `InstructionFragment` with bytes, an optional fixup and a width mask.
The C report owns the same unpadded bytes until `opforge_asm_report_free`.
No existing request structure changes. The default Desktop build includes
the package needed for this operation. An unbundled build has no fallback.

```c
const char text[] = "add.l d1,d0";
opforge_asm_report *r = opforge_asm_encode_fragment("68080", OPFORGE_FRAGMENT_FIXED, text, sizeof text - 1);
opforge_fragment_view v = opforge_asm_report_fragment(r);
int ok = opforge_asm_report_status(r) == OPFORGE_STATUS_OK
      && v.state == OPFORGE_FRAGMENT_COMPLETE
      && v.len == 2 && v.data[0] == 0xd0 && v.data[1] == 0x81;
opforge_asm_report_free(r);
return ok ? 0 : 1;
```

Supply one ASCII instruction of 1–256 bytes without a terminating NUL.
Independent calls may run concurrently. No files are read or written.
Input in column one is an instruction. Locations refer to line 1 of the
supplied text, with one-based columns.

All three modes accept the same fixed instructions. The
built-in 68080 package checks the mnemonic. The 68k family checks that the
instruction is independent of its address. The selected encoder checks the
size and operand combination.

| Fixed form | Examples |
|---|---|
| No operands | `nop`, `rts` |
| D0–D7, A0–A7 and SP | `swap d5`, `exg d2,a3`, `eor.l d2,d0` |
| Address destination aliases | `move.l d0,a0`, `add.w d2,a1`, `lea.l (a0),a1` |
| Register lists | `movem.l d2-d4/a2-a3,-(sp)`, `movem.l (sp)+,d2-d4/a2-a3` |
| Register pairs | `mulu.l d0,d1:d2`, `divu.l 6(a3,d2.l*4),d6:d3`, `cas2.l d1:d2,d3:d4,(a0):(a1)` |
| Extended data registers in fixed forms | `add.l d8,d9`, `mulu.l d17,d31:d19` |
| V0–V31 in fixed 128-bit AMMX instructions | `vadd.b v0,v1,v2`, `vsub.b v0,v1,v2` |
| Address indirect | `not.l (a0)`, `cmp.l (a0),d7` |
| Postincrement and predecrement | `move.l (a1)+,-(sp)`, `vmove16 v2,(a1)+` |
| Signed literal displacement from An or SP | `lea -12(sp),a3`, `move.l 4(a0),-8(a1)`, `movea.l 8(sp),a0` |
| Address register plus scaled index | `move.l (a0,d0.l*4),d1`, `move.w d3,8(a1,d2.w*2)` |
| Memory through a pointer | `add.l ([8,sp]),d0`, `move.l d0,([4,sp],8)` |
| Index applied before reading the pointer | `move.l ([sp,d0.l*4],8),d0` |
| Index applied after reading the pointer | `move.l ([4,sp],d0.l*4),d0` |
| Integer immediate source | `move.l #12345,d0`, `add.l #2,d0`, `and.l #0xff,d0`, `lsl.l #2,d0`, `btst #7,d0` |

For A0–A7 and SP destinations, `move`, `add`, `sub` and `cmp` select
`movea`, `adda`, `suba` and `cmpa` respectively, subject to quick literal
selection below. Use word or long size. For example, `move.l d0,a0` and
`movea.l d0,a0` both produce `20 40`. The same rules apply to fixed,
indexed and relocatable operands. `lea.l` is an alias for `lea`.

A MOVEM list accepts D0–D7 and A0–A7 (including SP). Separate items with
`/` and use ascending ranges within one register class. Repeated registers
are invalid. For `d2-d4/a2-a3` the predecrement save mask is `38 30` and
the postincrement restore mask is `0C 1C`. The encoder handles the reversal.
For long multiplication, `d1:d2` names the high and low results. Use distinct
registers. D8–D31 (E0–E23) are available in supported fixed operations and
pairs. A8–A15 (B0–B7) are available for operations such as
`movex.l a8,d25` and `divsl.l (a8),d5:d6`. Use the package spelling
`.pair` for MOVE2, for example `move2.w (a8)+,.pair(d10,d25)`.
Extended data registers also work as integer loop counters. Keep extended
registers out of MOVEM masks, indexes and symbolic memory operands.
The current 68080 encoder rejects memory-indirect sources for long
multiply and divide.

Use one decimal or hexadecimal literal with an optional sign after `#`.
The fragment API accepts `0x`, `0X` and `$` hex prefixes. For unquoted GCC
inline assembly use `0x` or `0X` and avoid leading zeros on decimal
numbers. GAS can interpret `$10` as a symbol and `010` as octal.

Supported literal sources include moves, addition, subtraction, comparison,
AND, OR, EOR, shifts, rotates, bit operations, word and long multiplication
and division, and CHK.W. An omitted ordinary size defaults to word.
Immediate shift and rotate counts are 1–8. Static bit numbers use 0–255.
The encoder validates the size and destination.

The three modes make the same fixed choices as Apollo GAS for
these literals. `move.l` to Dn uses `moveq` for a signed byte, including
`#0xffffffff` for −1. Other destinations keep the immediate extension.
`add` and `sub` select quick forms for 1–8. For example, `add.l #2,d0`
returns `54 80` while `addi.l #2,d0` returns `06 80 00 00 00 02`.
Explicit `addi` and `subi` retain the requested width. A byte immediate
occupies a word with a zero high byte.

An ordinary `d16(An)` displacement must be between −32768 and 32767.
`0(a0)` retains the displacement word. Use `(a0)` for the shorter mode. Apollo GAS
uses `0.w(a0)` to force the same word. A fixed result has no fixup and
contains exactly the instruction bytes. For example, `move.l 4(a0),-8(a1)`
returns `23 68 00 04 FF F8`.

For an array in an address register, use `(An,Xn.L*4)`, `d(An,Xn.L*4)`
or `(d,An,Xn.L*4)`. For example, `move.l 8(a0,d0.l*4),d1` reads from
`a0 + 4*d0 + 8` and returns `22 30 0C 08`. A missing displacement or
a signed literal from −128 to 127 uses a brief extension. Larger signed
32-bit displacements use a full extension with a word or long displacement.
An index can be D0–D7, A0–A7 or SP with explicit `.W` or `.L` and an
optional multiplier of 1, 2, 4 or 8. A word index is sign-extended.

For a GCC `"m"` operand, `([4,sp],8)` first reads the pointer at `sp + 4`,
then accesses memory at that pointer plus 8. `move.l d0,([4,sp],8)` returns
`2F 80 01 62 00 04 00 08`. The fragment accepts `([bd,An],od)`, including
`([An])`, with one optional index. The base is A0–A7 or SP. Omit
either displacement with its comma. Zero or absent fields take no bytes.
Other literal displacements independently use a signed word or long, up to
the signed 32-bit limits. The same index registers, widths and scales apply.

- `([bd,An,Xn.L*scale],od)` indexes a table of pointers. For example,
  `([sp,d0.l*4],8)` reads a pointer from a table on the stack and accesses
  the longword at offset 8 from that pointer.
- `([bd,An],Xn.L*scale,od)` indexes relative to the loaded pointer.
  For example, `([4,sp],d0.l*4)` indexes an array of longwords.

Both operands of a scalar `move` can use either form. Each indexed or
memory-indirect address must be fixed. The API rejects symbols inside
the address, PC bases, unsized indexes and two indexes on one address.
The [symbolic modes](#symbolic-absolute-operands) allow one separate
absolute operand. This spelling support is local to the instruction API.

For single-result long multiplication, the current 68080 package leaves
the low six extension bits clear. `muls.l d1,d2` returns `4C 01 28 00`
and `mulu.l d1,d2` returns `4C 01 20 00`. Single-result `divu.l` and
`divs.l` repeat the quotient register in the remainder field. For example,
`divu.l #5,d2` emits `4C 7C 20 02 00 00 00 05`. A zero remainder field
would overwrite D0. Use `divul.l d1,d0:d2` to request that remainder.

The current 68080 package uses the V register file for 128-bit AMMX.
`vadd.b v0,v1,v2` returns `FE 00 12 10`. A vector register must be a
direct operand in a complete instruction. The fragment API rejects
vector operands with symbolic fixups and retired 64-bit spellings such
as `padd.b d0,d1,d2`, `psub.b d0,d1,d2` and `store d1,(a0)+`.

The fixed path excludes other indexed operands, absolute addresses,
symbols, arithmetic expressions, the location counter, PC-relative
operands and branches. All three modes exclude label
definitions, directives, macros, comments and multiple instructions.
Any unexpected output fixup or unrepresented relocation vetoes emission.
There is no origin parameter.

On failure the view is empty. Inspect the report message and
`opforge_diag_*` before freeing it. The view state distinguishes a detected
unresolved symbol, a layout dependency and a required fixup. Invalid input
or a form outside the subset can fail before reference analysis. No partial
bytes are available. Only assembly errors of kind `instruction` represent
source rejections eligible for a host retry. Stop on invalid requests,
`OPFORGE_FRAGMENT_INTERNAL_ERROR`, package or VM failures, ambiguous
resolution errors and panics. Never use message text to decide fallback.
The [Rust tests](../crates/opforge-lib/tests/instruction_fragment.rs)
and [C and C++ client](../crates/opforge-ffi/tests/desktop_client.c) exercise
these contracts.

### Symbolic absolute operands

Use `FragmentMode::Absolute` or `OPFORGE_FRAGMENT_ABSOLUTE` when the host can record a fixup.
These accept the self-contained forms above and one symbolic operand
when the encoder supplies a single absolute 32-bit field. Write `X` for
a memory address or `#X` for a long immediate source. The other operands
must be fixed. For `movem`, the register list supplies the mask.
For `move`, a fixed indexed or memory-indirect address can precede or
follow `X`. A long immediate `#X` can precede such a destination in
`move`, `add`, `sub`, `cmp`, `and`, `or` and `eor` instructions.

| Example | ABS32 byte offset | Instruction size |
|---|---:|---:|
| `move.l #X,d0`, `move.l X,d0`, `move.l d0,X` | 2 | 6 |
| `movea.l #X,a1`, `movea.l X,a1`, `lea X,a1` | 2 | 6 |
| `move.b d2,X`, `move.w X,d0`, `add.l X,d0`, `cmp.l X,d1` | 2 | 6 |
| `pea X`, `jsr X`, `jmp X` | 2 | 6 |
| `move.l X,12(a1)`, `move.l #X,-16(a0)` | 2 | 8 |
| `move.l 4(a0),X`, `movem.l d0-d3,X`, `cas.l d0,d1,X` | 4 | 8 |
| `move.l X,([4,sp],8)`, `move.l #X,([4,sp],8)` | 2 | 12 |
| `move.l 8(a0,d0.l*4),X` | 4 | 8 |
| `move.w ([4,sp],8),X` | 8 | 12 |
| `add.l #2,X` | 2 | 6 |
| `btst #7,X`, `move.b #-1,X` | 4 | 8 |
| `move.l #0,X`, `and.l #0xff,X` | 6 | 10 |

Use the returned offset even when the immediate contains zeros. A
symbolic immediate such as `move.l #X,d0` never selects `moveq`. Only the
host knows the final value of `X`.

The field stays four bytes wide even when transferring a byte or word, or referencing a nearby local symbol.
The host owns symbol resolution and relocation. To compare with ordinary
Apollo GAS, force absolute-long memory reads with a `.l` operand suffix
in the GAS reference to prevent PC-relative shortening.

Use a single case-sensitive ASCII symbol matching
`[A-Za-z_][A-Za-z0-9_]*` and avoid register names. One literal byte offset
is allowed as `name+N`, `name-N`, `N+name` or `-N+name`. The resulting
addend must fit in the signed 32-bit range (−2147483648 to 2147483647).
For example, Apollo GCC emits `#4+_Table` for `&Table[1]` when each
element is four bytes. The absolute API rejects symbol differences,
chained arithmetic, narrow symbolic immediates, PC-relative operands,
branches and multiple references, even two references to the same name.
Fixed mode rejects symbols. Both symbolic modes also preserve GCC names
such as `#.LC0` and `_count.1234` in a direct operand. The spelling
`movel` means `move.l`.

The Rust result is an `InstructionFragment` with unpadded `bytes` and an
optional `FragmentFixup::Absolute32Be`. In C, check status first. On
`OPFORGE_FRAGMENT_COMPLETE`, copy the final bytes as before. On
`OPFORGE_FRAGMENT_RELOCATABLE`, read the required fixup before releasing
the report. The host must keep both the bytes and the symbol if it defers
relocation. The following check illustrates the field for one instruction.

```c
const char text[] = "movem.l d0-d3,4+_Table";
opforge_asm_report *r = opforge_asm_encode_fragment("68080", OPFORGE_FRAGMENT_ABSOLUTE, text, sizeof text - 1);
opforge_fragment_view v = opforge_asm_report_fragment(r);
opforge_fragment_fixup_view f = opforge_asm_report_fragment_fixup(r);
int ok = opforge_asm_report_status(r) == OPFORGE_STATUS_OK
      && v.state == OPFORGE_FRAGMENT_RELOCATABLE && v.len == 8
      && v.data && !memcmp(v.data, "\x48\xf9\0\x0f\0\0\0\0", 8)
      && f.kind == OPFORGE_FIXUP_ABS32_BE && f.offset == 4 && f.addend == 4
      && f.symbol && strcmp(f.symbol, "_Table") == 0;
opforge_asm_report_free(r);
return ok ? 0 : 1;
```

Here the register mask `00 0F` precedes the field. In contrast,
`move.l 4+_Table,12(a1)` returns `23 79 00 00 00 00 00 0C` with the
displacement after the field. Always use `offset` relative to the
instruction start. Check `len >= 4` and `offset <= len - 4` before
accessing the four zero bytes. Preserve all other bytes. The `addend` holds
the two's-complement bits of the byte offset from the symbol (`0xfffffffc`
for −4). The VM must supply exactly one matching field or the call fails
without bytes. Pass the addend once to the host relocation mechanism.
For a resolved address, write the sum of address and addend modulo 2³²
in big-endian order with no PC adjustment.

Apollo GAS interns the symbol and records a normal fixup relative to its
current fragment. GAS owns the section, pending code labels, debug records,
relaxation and Hunk output. See `gas/README.opforge` in the companion
binutils checkout for the C and assembly probes. Other field kinds require
their own validation. Larger blocks also need a compiler length contract,
clobber rules and relaxation tests.

### PC-relative templates

Use `OPFORGE_FRAGMENT_RELAXABLE` or Rust's `FragmentMode::Relaxable` if
the host owns layout. This includes fixed and ABS32 forms. The other
modes reject PC-relative operands. A named PC-relative source such as
`lea .LC0+4(pc),a0` keeps the exact GCC name `.LC0` and addend 4.

`opforge_asm_report_fragment_widths` returns the Rust `widths` mask.
Test bits 1, 2 and 4 for byte, word and long fields. Zero means no field.
For ABS32, bit 2 authorizes changing the low effective address to d16(PC)
when placement allows it. A store or an immediate keeps the long field.
For a loop, bit 4 allows expansion through a long branch. The counter
width itself is independent of the displacement.

Write one symbolic `X(pc)` as the first or only operand. The same
case-sensitive symbol, alias and signed byte addend rules apply. The
package selects the encoding. Other operands must be fixed. Supported
examples include data and address loads, register masks, arithmetic,
comparisons, unary operations, `pea`, `jmp` and `jsr`.

A PC-relative result is `RELOCATABLE` with `OPFORGE_FIXUP_PC16_BE` (Rust
`FragmentFixup::PcRelative16Be`). Copy the template and symbol before
freeing the report. Both the field offset and provisional length matter.

| Example | Template bytes | PC16 byte offset | Signed addend |
|---|---|---:|---:|
| `lea _Table+4(pc),a0` | `41 FA 00 00` | 2 | 4 |
| `add.l _Table(pc),d2` | `D4 BA 00 00` | 2 | 0 |
| `jsr _Table(pc)` | `4E BA 00 00` | 2 | 0 |
| `movem.l _Table(pc),d1` | `4C FA 00 02 00 00` | 4 | 0 |
| `movem.l _Table-8(pc),d0-d3` | `4C FA 00 0F 00 00` | 4 | −8 |
| `move.l 4+_Table(pc),-12(a1)` | `23 7A 00 00 FF F4` | 2 | 4 |
| `move.w _Table(pc),0(a3)` | `37 7A 00 00 00 00` | 2 | 0 |

1. Check `len >= 2` and `offset <= len - 2` before accessing the two
   placeholder bytes. Preserve the register mask before the field or the
   destination displacement after it. Zero bytes alone cannot identify it.
2. Interpret the C addend as a signed 32-bit two's-complement value.
   After layout, compute `symbol_address + signed_addend - (instruction_address + offset)`
   using wide arithmetic. The PC base is the start of the effective
   address extension, after any register mask.
3. For −32768 through 32767 write the signed big-endian word at `offset`.
   Otherwise reject the instruction or widen it and repeat layout. Never
   truncate a displacement.

Strict Apollo GAS requires a non-weak target defined in the same section. Its
`PCREL1632` relaxation can change mode 7.2 to 7.3, replacing the word with
`01 70` and a signed 32-bit displacement. This adds four bytes. Move any
trailing word with the rest of the instruction. The long displacement
begins at `offset + 2` and the PC base stays at `instruction_address + offset`.
GAS checks the final range after relaxation. Indexed forms, a second
symbolic operand and forced displacement widths remain excluded.

### Integer branch templates

Only the relaxable entry point accepts `bra`, `bsr` and the
integer conditions `bhi bls bcc bcs bne beq bvc bvs bpl bmi bge blt bgt ble`.
The aliases `bhs` and `blo` mean `bcc` and `bcs`. Use one case-sensitive
[symbol and optional signed addend](#symbolic-absolute-operands).
Branch targets also accept `.L[A-Za-z0-9_]+` for host labels such as the
`.L2` generated by GCC `asm goto`. Define the label in the host assembler.
A numeric label such as `1f` or `12b` names the next or previous definition
of that number in the host. Write a decimal number from 0 to 2147483647
without leading zeros followed by lowercase `f` or `b`. The report preserves
this spelling. Bare numeric addresses remain invalid.

For `bne .L2-4`, the report returns `OPFORGE_FRAGMENT_RELOCATABLE`,
template `66 00 00 00`, kind `OPFORGE_FIXUP_BRANCH_BE` (Rust
`FragmentFixup::BranchBe`), offset 2, symbol `.L2` and addend `0xfffffffc`.
Copy both the bytes and the name before freeing the report. Hosts must
check the kind and reject unknown or unsupported fixups. A branch and
a `d16(PC)` operand can both have offset 2 but require different encodings.

Use the signed displacement `symbol_address + signed_addend - (instruction_address + 2)`.
Keep the opcode byte and the same PC base through every layout pass.

| Branch form | Total bytes | Encoding after the opcode byte |
|---|---:|---|
| Byte | 2 | Signed byte from −128 to 127, excluding 0 and −1 |
| Word | 4 | `00` then a signed 16-bit big-endian displacement |
| Long | 6 | `FF` then a signed 32-bit big-endian displacement |

Strict Apollo GAS requires a non-weak definition in the same section. Its
`BRANCHBWL` relaxer selects the size and rechecks the final range. For
example, a branch to the very next instruction would need a reserved
zero byte. The word form moves that label forward by two bytes and
`bra` becomes `60 00 00 02`. Never commit the provisional template as
final code.

### Fixed widths, floating-point branches and loops

All branch fixups use one host target and a signed 32-bit addend. These
additional kinds share the same borrowed C view. In the table, C names
omit the `OPFORGE_FIXUP_` prefix.

| C kind | Rust variant | Host action |
|---|---|---|
| `BRANCH_FIXED_BE` | `FixedBranchBe` | Keep the exact width for integer `.s`/`.b`, `.w`, `.l` and floating-point `.w`, `.l`. Replace the final `len - offset` bytes. The PC base is byte 2 even for a byte field at offset 1. Reject reserved byte values 0 and −1. |
| `BRANCH_WL_BE` | `WordLongBranchBe` | Unsized `FBcc` starts with a word at offset 2. To widen, set bit 6 of byte 1 and use a signed long at the same offset. |
| `COUNTER_BE` | `CounterBranchBe` | Unsized integer `DBcc` uses a word counter. A host may expand a distant loop using a short skip and a long branch. Recheck the long displacement from its own PC. |
| `COUNTER_FIXED_BE` | `FixedCounterBe` | Keep a 16-bit displacement for explicit `DBcc.w`/`.l` and every `FDBcc`. The suffix selects the counter width. |

For counters, the PC base is the reported displacement offset. This is
2 for a regular integer counter or 4 after a register bank prefix or
floating-point condition word. Check that the signed displacement is
even before preserving the template's low bit. For example, `dbra.l d0,1b`
returns `51 C8 00 01`. If the label marks that instruction, the displacement
is −2 and the final bytes are `51 C8 FF FF`. A fixed field must fit.
An expanded integer loop must still branch to an aligned displacement.

### Apollo A6000 hardware check

On 2026-12-27, six C probes built with Apollo GCC 6.5.0b, opForge-backed
GAS and the original Apollo linker ran on a physical A6000. At both `-O0`
and `-O2`, the scalar and combined probes stored 32 and returned 33. The
combined probes also executed `PADD.B D0,D1,D2` and verified independent
byte wraparound in the low 32 bits.

Two additional probes exercised the [symbolic long immediate](#symbolic-absolute-operands)
at `-O0` and `-O2`. GAS recorded a 32-bit absolute relocation for
`_External`, defined in a separate C translation unit. On the A6000,
both probes confirmed that the relocated pointer equaled `&External`
and read the expected value `0x13579BDF` through it. All six probes
exited with code 0. The exact FPGA build was not recorded. That test used
the earlier AMMX contract. The current package rejects the old spelling
and requires separate qualification of 128-bit vector execution.

See “A6000 hardware results” in `gas/README.opforge` in the companion
binutils checkout for the AmigaCtl job IDs and output words. These runs
exercise the instruction fragment API separately from the desktop
[Hunk link test](../crates/opforge-ffi/tests/fixtures/desktop/caller.c).

### Signed ABS32 addend verification

On 2026-12-28, the Apollo GCC C probes built with opForge `23db2e73` and
binutils `b0654a82` passed at `-O0` and `-O2` in FS-UAE and on a physical
A6000. GCC supplied `#4+_Table` and `#-4+_Table` to the [symbolic fragment
API](#symbolic-absolute-operands) through GAS. The probes checked that the
first address equaled `&Table[1]` and that adding four to the second
recovered the array base. All four runs exited with code 0 and wrote
`24 68 AC E0 13 57 9B DF` to `output.bin`.

FS-UAE emulated a 68040 with a 68040 caller linked to the 68080 probe
object. On the A6000, both C files and the link targeted the 68080.
See “Signed addend results” in the companion `gas/README.opforge` for
the relocation values, AmigaCtl job IDs and verification details.

### Symbolic memory verification

On 2026-12-28 the companion binutils C probes `memory.c` and
`memory-main.c` passed at `-O0` and `-O2`. The debug objects and linked
executables matched ordinary Apollo GAS byte for byte with fixed-width
operands. The probes checked pointer loads, address calculations and a
store that preserved both neighboring values. All four runs exited with
code 0 and wrote `11 22 33 44 55 66 77 88 AA 99 88 77`.

FS-UAE used the 68080 probe object with a 68040 caller and link.
The physical A6000 ran fully 68080 builds. See “Symbolic memory results”
in the companion `gas/README.opforge` for the AmigaCtl job IDs.

### PC-relative verification

On 2026-12-29 the Apollo GCC C probes in the companion binutils
`gas/testsuite/gas/m68k/opforge/pcrel.c` and `pcrel-main.c` passed at
`-O0` and `-O2`. GAS selected both four-byte and eight-byte instructions.
Debug objects and executables matched ordinary Apollo GAS byte for byte.
The 68080 probe ran in FS-UAE with a 68040 caller and link, and on the
physical A6000 with a 68080 caller and link. All four runs returned zero
and wrote `11 22 33 44 55 66 77 88`. See “PC-relative results” in
`gas/README.opforge` for the AmigaCtl job IDs.

On 2026-12-30 the companion `pcext.c` and `pcext-main.c` probes checked
near and distant `movem.l` register masks and `move.l` destination words,
plus a PC-relative `add.l`. Debug objects and executables matched stock
Apollo GAS at `-O0` and `-O2`. Both FS-UAE (68040 caller and link) and the
physical A6000 (68080 caller and link) returned zero and the same 28 bytes,
ending in `61 82 A3 C4`. See “PC-relative extension results” in
`gas/README.opforge` for the hardware scope and AmigaCtl job IDs.

### Integer branch verification

On 2026-12-30 the companion `branches.c` and `branches-main.c` C probes
matched the debug objects and linked executables from ordinary Apollo GAS
using its automatically sized `j` forms at `-O0` and `-O2`. The probes
tested both outcomes of a GCC `asm goto`, a backward byte branch, a word
branch and a long subroutine call with a `+2` addend.

At each optimization level the same 68080 probe object ran in FS-UAE
with a 68040 caller and link, and on a physical A6000 with a 68080
caller and link. All four runs returned zero and wrote
`11 22 33 44 55 66 77 88 00 00 00 08`. See “Integer branch results”
in the companion `gas/README.opforge` for the AmigaCtl job IDs.

### Fixed addressing verification

On 2026-12-29 the Apollo GCC probes `fixed.c` and `fixed-main.c` in the
companion binutils checkout matched stock GAS debug objects and linked
executables at `-O0` and `-O2`. They checked pointer updates, a register
operation, indirect memory access, positive and negative displacements
and both neighboring longwords. FS-UAE used the 68080 probe object with a
68040 caller and link. The physical A6000 ran fully 68080 builds.
All four runs exited with code 0 and wrote `55 66 77 88 EE 22 CC 44`.
See “Fixed addressing results” in `gas/README.opforge` for the AmigaCtl
job IDs.

### Absolute field verification

On 2026-12-29 the Apollo GCC probes `absolute.c` and `absolute-main.c`
matched stock GAS debug objects and executables at `-O0` and `-O2`.
They exercised an address on either side of a displacement, a register
mask before an address, and an absolute memory read in `add.l`. The
68080 probe object ran with a 68040 caller and link in FS-UAE and a
68080 caller and link on the physical A6000. All four runs exited with
code 0 and wrote `11 22 33 44 55 66 77 88 66 88 AA CC`. See “Absolute
field results” in the companion `gas/README.opforge` for AmigaCtl job IDs.

## Feature-parity checklist

The baseline is the public [Rust facade](../crates/opforge-lib/src/lib.rs)
and C header/implementation at `e1f6947c`. **Full** means the listed host
operation is available. **Partial** identifies the subset or restriction.
**Rust only** marks a deliberate boundary. The ABI exposes data and operations,
while Rust retains ownership of assembler semantics.

| Host operation | Baseline C | Desktop C v1 |
|---|---|---|
| Single 68080 instruction | Missing | Full for the bounded Rust fragment API, including fixed forms, one ABS32 field, a d16(PC) template with fixed extension words or a fixed or relaxable branch or loop |
| One-shot assembly, checks, reusable sessions | Full | Full, one grouped request |
| CPU, package path, VM/Rust/lockstep, iteration and macro limits, debug and tabs | Full | Full |
| Defines, include/module roots, output base | Full | Full |
| Source syntax and helper aliases | Missing | Full, opForge or Motorola and `HELPER=NAME` entries |
| Listing, hex, binary ranges, fill, go, titles, output paths and suppression | Partial | Full, including empty names for derived paths |
| Hunk executable, Hunk object, S-record | Missing | Full, independent name/selection fields |
| Labels and make dependencies | Partial | Full, including native text/JSON labels, VICE, ctags, append and phony targets |
| Root text and host output callbacks | Partial, one-shot | Full, including prepared execution and direct byte capture |
| Virtual sources, directories, modules, includes, binary assets | Missing | Full, provider callbacks with no implicit disk fallback |
| Prepared CPU/module, file snapshots, line origins and dependencies | Missing | Full for file/line inspection, defines, syntax and depth. Engine acquisition graphs and binary resource authority stay in Rust |
| Statement expansion preview | Missing | Full, one or several root lines per call |
| Diagnostic spans, notes, help, fixits, source, workflow errors | Partial | Full, including parser attachments and error categories |
| Completed symbols and active dependencies | Missing | Full, added to successful Rust reports and exposed as borrowed C data |
| Assembly source lines, runtime traces and lockstep details | Partial, counts | Full for report inspection, trace collection configurable |
| Portable core tokenization, expressions, module items, statement processing | Partial | Configured tokenize/parse/process and editor routing available. Partial AST projections |
| Builtin registry and capability queries | Partial | Full for builtin snapshots, target resolution, CPU selection by line and text/JSON reports. Raw transition vectors stay in Rust |
| Formatter | Missing | Full in-memory configuration, rendered text and warnings. Project file discovery, TOML and batch file writes stay in Rust |
| Custom processor models, mutable registries, preprocessor internals, typed Rust ASTs, builder lifetimes | Rust only | Rust only |

## Acceptance checks

Run `cargo test -p ffi --locked` with C and C++ compilers installed. The
[desktop clients](../crates/opforge-ffi/tests/desktop_clients.rs) compile and
run against the shared library, compare binary, S-record and both Hunk forms
byte for byte with the Rust facade and CLI, and exercise the
[virtual filesystem](../crates/opforge-ffi/tests/host_io.c). Separate tests
check header layouts, exports and recovery from a forced panic. The desktop
build matrix runs these checks on Linux, macOS and Windows. Rebuild with
`make build-ffi-release` after testing to exclude test-only panic hooks.

The [68k fixture](../crates/opforge-ffi/tests/fixtures/desktop/callable.s)
exports `_Answer`, references `_External` and contains two internal relocations.
The test checks the records even without a cross-compiler. Set
`OPFORGE_APOLLO_GCC` to the absolute path of `m68k-amigaos-gcc` to link the
object with [caller.c](../crates/opforge-ffi/tests/fixtures/desktop/caller.c).
The test also probes the ApolloCrossDev GCC 6.50 development installation
under the home directory. This is a freestanding link with `_main` as entry
and no startup files or libc. It checks the resulting Hunk header. It does
not execute the output, validate hardware behavior or assemble GCC-generated
assembly.
